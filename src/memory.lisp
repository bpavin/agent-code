(defpackage :agent-code/src/memory
  (:use :cl)
  (:nicknames :memory)
  (:import-from :agent-code/src/tool)
  (:import-from :agent-code/src/llm)
  (:export
   #:memory-tool
   #:+memory-tool-name+
   #:+memory-files+
   #:memory-directory
   #:memory-file-path
   #:read-memory-entries
   #:write-memory-entry
   #:replace-memory-entry
   #:remove-memory-entry
   #:list-memory
   #:search-memory
   #:read-memory
   #:update-memory-index))

(in-package :agent-code/src/memory)

;;; ---------------------------------------------------------------------------
;;; Configuration
;;; ---------------------------------------------------------------------------

(defparameter +memory-tool-name+ "memory")

(defparameter +memory-directory-name+ ".agent-code/memory"
  "Directory, relative to the project path, where the markdown memory files live.")

(defparameter +memory-files+
  '((:name "facts"
     :title "Facts"
     :description "Stable facts about this project: conventions, constraints, build and test commands, areas that must not be touched.")
    (:name "decisions"
     :title "Decisions"
     :description "Architectural and design decisions, together with the reasoning behind them.")
    (:name "procedures"
     :title "Procedures"
     :description "Repeatable step-by-step recipes for common tasks in this project.")
    (:name "notes"
     :title "Notes"
     :description "Free-form observations, session notes and open questions."))
  "Memory files managed by the memory tool.")

;;; ---------------------------------------------------------------------------
;;; Paths
;;; ---------------------------------------------------------------------------

(defun memory-file-spec (name)
  (or (find name +memory-files+
            :key (lambda (spec) (getf spec :name))
            :test #'string-equal)
      (error "Unknown memory file: ~A. Valid files are: ~{~A~^, ~}."
             name
             (mapcar (lambda (spec) (getf spec :name)) +memory-files+))))

(defun memory-directory (llm)
  "Absolute path of the memory directory for LLM's project, with a trailing slash."
  (let ((project-path (and llm (llm:project-path llm))))
    (unless project-path
      (error "Memory tool requires project-path to be set on the llm instance."))
    (format nil "~A/~A/" (string-right-trim "/" (string project-path)) +memory-directory-name+)))

(defun memory-file-path (llm file)
  "Absolute path of the markdown memory file FILE (e.g. \"facts\")."
  (format nil "~A~A.md" (memory-directory llm) (getf (memory-file-spec file) :name)))

(defun memory-index-path (llm)
  (format nil "~AMEMORY.md" (memory-directory llm)))

;;; ---------------------------------------------------------------------------
;;; Markdown entry parsing and rendering
;;;
;;; A memory file looks like this:
;;;
;;;   # Facts
;;;
;;;   Stable facts about this project: conventions, constraints, ...
;;;
;;;   ## ASDF package-inferred system
;;;   Tags: build, asdf
;;;
;;;   New source files are registered by package-inferred naming.
;;;
;;; Entries are delimited by level 2 headings. Entry bodies must not contain
;;; level 2 headings themselves.
;;; ---------------------------------------------------------------------------

(defun split-lines (text)
  (with-input-from-string (in text)
    (loop for line = (read-line in nil nil)
          while line
          collect line)))

(defun entry-heading-p (line)
  (and (>= (length line) 3)
       (string= "## " (subseq line 0 3))))

(defun tags-line-p (line)
  (and (>= (length line) 5)
       (string-equal "Tags:" (subseq line 0 5))))

(defun parse-entries (text)
  "Parse markdown TEXT into a list of (:title :tags :body) plists.
Entries are delimited by level 2 headings. Anything before the first heading
is ignored."
  (let ((entries '())
        (title nil)
        (tags nil)
        (body '())
        (expecting-tags-p nil))
    (flet ((flush ()
             (when title
               (push (list :title title
                           :tags tags
                           :body (string-trim '(#\Space #\Newline #\Tab)
                                              (format nil "~{~A~%~}" (reverse body))))
                     entries))))
      (dolist (line (split-lines text))
        (cond ((entry-heading-p line)
               (flush)
               (setf title (string-trim " " (subseq line 3))
                     tags nil
                     body '()
                     expecting-tags-p t))
              (expecting-tags-p
               (setf expecting-tags-p nil)
               (if (tags-line-p line)
                   (setf tags (string-trim " " (subseq line 5)))
                   (push line body)))
              (t
               (when title (push line body)))))
      (flush))
    (nreverse entries)))

(defun render-entry (entry)
  (with-output-to-string (out)
    (format out "## ~A~%" (getf entry :title))
    (format out "Tags: ~A~%~%" (or (getf entry :tags) ""))
    (format out "~A~%~%"
            (string-right-trim '(#\Newline #\Space #\Tab) (getf entry :body)))))

(defun render-file (file entries)
  (let ((spec (memory-file-spec file)))
    (with-output-to-string (out)
      (format out "# ~A~%~%" (getf spec :title))
      (format out "~A~%~%" (getf spec :description))
      (dolist (entry entries)
        (format out "~A" (render-entry entry))))))

;;; ---------------------------------------------------------------------------
;;; Storage
;;; ---------------------------------------------------------------------------

(defun read-memory-entries (llm file)
  "Return the list of entries stored in FILE. Empty list when the file does not exist."
  (let ((path (memory-file-path llm file)))
    (if (probe-file path)
        (parse-entries (alexandria:read-file-into-string path))
        '())))

(defun write-memory-entries (llm file entries)
  (let ((path (memory-file-path llm file)))
    (ensure-directories-exist path)
    (alexandria:write-string-into-file (render-file file entries) path
                                       :if-does-not-exist :create
                                       :if-exists :supersede)
    path))

(defun render-memory-index (llm)
  (with-output-to-string (out)
    (format out "# Project memory~%~%")
    (format out "Long-term memory for this project, maintained by the `memory` tool.~%")
    (format out "Each entry listed below is a level 2 heading inside its file.~%~%")
    (dolist (spec +memory-files+)
      (let* ((file (getf spec :name))
             (entries (read-memory-entries llm file)))
        (format out "## ~A.md~%~%" file)
        (format out "~A~%~%" (getf spec :description))
        (if entries
            (progn
              (dolist (entry entries)
                (format out "- ~A~%" (getf entry :title)))
              (terpri out))
            (format out "_No entries yet._~%~%"))))))

(defun update-memory-index (llm)
  "Regenerate MEMORY.md, the index of all memory files and their entry titles."
  (let ((path (memory-index-path llm)))
    (ensure-directories-exist path)
    (alexandria:write-string-into-file (render-memory-index llm) path
                                       :if-does-not-exist :create
                                       :if-exists :supersede)
    path))

;;; ---------------------------------------------------------------------------
;;; Operations
;;; ---------------------------------------------------------------------------

(defun write-memory-entry (llm file title body &key tags)
  "Append a new entry to FILE. Errors when an entry with the same TITLE already exists."
  (let ((entries (read-memory-entries llm file)))
    (when (find title entries :key (lambda (e) (getf e :title)) :test #'string-equal)
      (error "Entry '~A' already exists in ~A.md. Use REPLACE to update it." title file))
    (write-memory-entries llm file
                          (append entries
                                  (list (list :title title :tags tags :body body))))
    (update-memory-index llm)
    (format nil "Entry '~A' is written to ~A.md." title file)))

(defun replace-memory-entry (llm file title body &key tags)
  "Replace the body of an existing entry."
  (let* ((entries (read-memory-entries llm file))
         (found (find title entries :key (lambda (e) (getf e :title)) :test #'string-equal)))
    (unless found
      (error "Entry '~A' does not exist in ~A.md. Use APPEND to create it." title file))
    (write-memory-entries
     llm file
     (mapcar (lambda (entry)
               (if (string-equal title (getf entry :title))
                   (list :title (getf entry :title)
                         :tags (or tags (getf entry :tags))
                         :body body)
                   entry))
             entries))
    (update-memory-index llm)
    (format nil "Entry '~A' in ~A.md is updated." title file)))

(defun remove-memory-entry (llm file title)
  (let* ((entries (read-memory-entries llm file))
         (remaining (remove title entries
                            :key (lambda (e) (getf e :title))
                            :test #'string-equal)))
    (when (= (length entries) (length remaining))
      (error "Entry '~A' does not exist in ~A.md." title file))
    (write-memory-entries llm file remaining)
    (update-memory-index llm)
    (format nil "Entry '~A' is removed from ~A.md." title file)))

(defun list-memory (llm)
  (with-output-to-string (out)
    (format out "Memory directory: ~A~%~%" (memory-directory llm))
    (dolist (spec +memory-files+)
      (let* ((file (getf spec :name))
             (entries (read-memory-entries llm file)))
        (format out "~A.md (~D entries) - ~A~%" file (length entries) (getf spec :description))
        (dolist (entry entries)
          (format out "  - ~A~%" (getf entry :title)))
        (terpri out)))))

(defun read-memory (llm file &optional title)
  (unless file
    (error "File is required for the read operation."))
  (let ((path (memory-file-path llm file)))
    (if (null title)
        (if (probe-file path)
            (alexandria:read-file-into-string path)
            (format nil "Memory file ~A.md does not exist yet." file))
        (let ((entry (find title (read-memory-entries llm file)
                           :key (lambda (e) (getf e :title))
                           :test #'string-equal)))
          (if entry
              (render-entry entry)
              (format nil "Entry '~A' was not found in ~A.md." title file))))))

(defun search-memory (llm query)
  (unless query
    (error "Query is required for the search operation."))
  (let ((terms (remove "" (mapcar (lambda (term) (string-downcase (string-trim " " term)))
                                  (uiop:split-string query :separator " "))
                       :test #'string=))
        (results '()))
    (dolist (spec +memory-files+)
      (let ((file (getf spec :name)))
        (dolist (entry (read-memory-entries llm file))
          (let* ((haystack (string-downcase
                            (format nil "~A ~A ~A"
                                    (getf entry :title)
                                    (or (getf entry :tags) "")
                                    (getf entry :body))))
                 (score (count-if (lambda (term) (search term haystack)) terms)))
            (when (> score 0)
              (push (list :file file :score score :entry entry) results))))))
    (if (null results)
        (format nil "No memory entries matched: ~A" query)
        (with-output-to-string (out)
          (dolist (result (sort results #'> :key (lambda (r) (getf r :score))))
            (format out "~A.md :: ~A (score ~D)~%~A~%~%"
                    (getf result :file)
                    (getf (getf result :entry) :title)
                    (getf result :score)
                    (getf (getf result :entry) :body)))))))

;;; ---------------------------------------------------------------------------
;;; Tool
;;; ---------------------------------------------------------------------------

(defclass memory-tool (tool:tool)
  ((tool:name :initform +memory-tool-name+)
   (tool:description
    :initform "Long-term memory for this project. Stores knowledge as markdown files under .agent-code/memory/ so that it survives across sessions.
Use it to record project conventions, architectural decisions, build and test recipes and lessons learned, and to look them up before re-deriving something that is already known.")
   (tool:properties
    :initform
    '((:operation . ((:type . :string)
                     (:description . "Operation to perform. One of:
LIST: list memory files and the titles of their entries.
READ: read a whole memory file, or a single entry when :title is given.
SEARCH: find entries matching :query across all memory files.
APPEND: add a new entry. Requires :file, :title and :content.
REPLACE: overwrite an existing entry. Requires :file, :title and :content.
REMOVE: delete an entry. Requires :file and :title.")))
      (:file . ((:type . :string)
                (:description . "Memory file to operate on. One of: facts, decisions, procedures, notes.")))
      (:title . ((:type . :string)
                 (:description . "Short unique title of the entry. Required for append, replace, remove and single entry read.")))
      (:content . ((:type . :string)
                   (:description . "Markdown body of the entry. Required for append and replace.")))
      (:tags . ((:type . :string)
                (:description . "Comma separated tags for the entry. Optional, used by search.")))
      (:query . ((:type . :string)
                 (:description . "Space separated search terms. Required for search.")))))
   (tool:required :initform '(:operation)))
  (:documentation "Tool for reading and writing the project's long-term markdown memory."))

(defmethod tool:tool-execute ((tool memory-tool) args &rest options)
  (if (null args)
      (error "No arguments specified for memory tool."))

  (destructuring-bind (&key (llm nil)) options
    (unless llm
      (error "Memory tool requires an llm instance."))

    (let ((operation (tool:aget args :operation))
          (file (tool:aget args :file))
          (title (tool:aget args :title))
          (content (tool:aget args :content))
          (tags (tool:aget args :tags))
          (query (tool:aget args :query)))

      (unless operation
        (error "Operation is not specified."))

      (alexandria:switch (operation :test #'string-equal)
        ("list" (list-memory llm))
        ("read" (read-memory llm file title))
        ("search" (search-memory llm query))

        ("append"
         (unless file (error "File is required for append."))
         (unless title (error "Title is required for append."))
         (unless content (error "Content is required for append."))
         (write-memory-entry llm file title content :tags tags))

        ("replace"
         (unless file (error "File is required for replace."))
         (unless title (error "Title is required for replace."))
         (unless content (error "Content is required for replace."))
         (replace-memory-entry llm file title content :tags tags))

        ("remove"
         (unless file (error "File is required for remove."))
         (unless title (error "Title is required for remove."))
         (remove-memory-entry llm file title))

        (t (error "Invalid operation: ~A" operation))))))
