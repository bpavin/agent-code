(defpackage :agent-code/src/skill-tool
  (:use :cl)
  (:nicknames :skill-tool)
  (:import-from :alexandria
                #:read-file-into-string)
  (:import-from :agent-code/src/tool)
  (:export
   #:skill-tool
   #:refresh-skills
   #:parse-skill-file))

(in-package :agent-code/src/skill-tool)

(defparameter +base-description+
  "Load a skill's full instructions. Skills contain detailed procedures for specific tasks — call this tool to read a skill in full before doing the task it covers.")

(defparameter +no-skills-message+
  "No skills are available.")

(defclass skill-tool (tool:tool)
  ((tool:name :initform "skill")
   (tool:description :initform +base-description+
                     :documentation "Static instruction text plus a catalog of all discovered skills.")
   (tool:properties :initform nil)
   (tool:required :initform '(:name))
   (skills-dir :initarg :skills-dir
               :initform (merge-pathnames ".agents/skills/" (uiop:getcwd))
               :accessor skills-dir
               :documentation "Directory where skill markdown files are stored.")
   (skills :initform nil
           :accessor skills
           :documentation "List of plists (:name :description :path :content) of discovered skills."))
  (:documentation "Tool which loads full instructions of a skill defined in the project's .agents/skills directory."))

(defun trim-line (line)
  (string-trim '(#\Space #\Tab #\Return #\Newline) line))

(defun split-lines (text)
  (uiop:split-string text :separator '(#\Newline)))

(defun first-non-empty-line (lines)
  (find-if (lambda (line) (plusp (length (trim-line line)))) lines))

(defun parse-frontmatter (lines)
  "Parse frontmatter LINES (already without the opening `---`).
Returns (values name description body-lines closed-p)."
  (let ((name nil)
        (description nil))
    (do ((rest-lines lines (rest rest-lines)))
        ((null rest-lines)
         (values nil nil lines nil))
      (let ((line (first rest-lines)))
        (if (string= (trim-line line) "---")
            (return-from parse-frontmatter
              (values name description (rest rest-lines) t))
            (let ((separator (position #\: line)))
              (when separator
                (let ((key (string-downcase (trim-line (subseq line 0 separator))))
                      (value (trim-line (subseq line (1+ separator)))))
                  (cond ((string= key "name")
                         (setf name value))
                        ((string= key "description")
                         (setf description value)))))))))))

(defun parse-skill-file (path)
"File may start with a simple frontmatter delimited by lines containing only `---`.
Returns plist (:name :description :path :content)."
  (let* ((content (alexandria:read-file-into-string path))
         (lines (split-lines content))
         (name nil)
         (description nil)
         (body-lines lines))

    (when (and lines (string= (trim-line (first lines)) "---"))
      (multiple-value-bind (parsed-name parsed-description parsed-body closed-p)
          (parse-frontmatter (rest lines))
        (when closed-p
          (setf name parsed-name
                description parsed-description
                body-lines parsed-body))))

    (list :name (or (and name (plusp (length name)) name)
                    (pathname-name path))
          :description (or (and description (plusp (length description)) description)
                           (trim-line (or (first-non-empty-line body-lines) "")))
          :path path
          :content content)))

(defun discover-skills (dir)
  "Scan DIR for skill markdown files and return the list of parsed skills.
Returns nil when DIR does not exist."
  (if (and dir (uiop:directory-exists-p dir))
      (mapcar #'parse-skill-file
              (sort (directory (make-pathname :name :wild
                                              :type "md"
                                              :defaults dir))
                    #'string<
                    :key #'namestring))
      nil))

(defun skill-names (skill-list)
  (mapcar (lambda (skill) (getf skill :name)) skill-list))

(defun create-description (skill-list)
  "Static instruction text with a catalog of all discovered skills."
  (format nil "~A~%~%~A"
          +base-description+
          (if skill-list
              (format nil "Available skills:~%~{~A~%~}"
                      (mapcar (lambda (skill)
                                (format nil "- ~A — ~A"
                                        (getf skill :name)
                                        (getf skill :description)))
                              skill-list))
              +no-skills-message+)))

(defun create-properties (skill-list)
  (list
   (cons :name
         (list (cons :type :string)
               (cons :description
                     (if skill-list
                         (format nil "Name of the skill to load. Available skills: ~{~A~^, ~}"
                                 (skill-names skill-list))
                         "Name of the skill to load. No skills are currently available."))))))

(defun refresh-skills (this)
  "Re-scan the skills directory and rebuild the skills list, description and properties."
  (let ((skill-list (discover-skills (skills-dir this))))
    (setf (skills this) skill-list)
    (setf (tool:description this) (create-description skill-list))
    (setf (tool:properties this) (create-properties skill-list))
    skill-list))

(defmethod initialize-instance :after ((this skill-tool) &key)
  (refresh-skills this))

(defmethod tool:tool-execute ((tool skill-tool) args &rest options)
  (declare (ignore options))
  (refresh-skills tool)

  (if (null args)
      (error "No arguments specified."))

  (let ((requested-name (tool:aget args :name)))
    (if (null requested-name)
        (error "Skill name not specified."))

    (let ((skill (find-if (lambda (item)
                            (string-equal requested-name (getf item :name)))
                          (skills tool))))
      (if skill
          (getf skill :content)
          (format nil "Skill ~A was not found. Available skills: ~A"
                  requested-name
                  (if (skills tool)
                      (format nil "~{~A~^, ~}" (skill-names (skills tool)))
                      "none"))))))
