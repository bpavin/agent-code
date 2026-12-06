(defpackage :agent-code/src/main
  (:use #:cl)
  (:nicknames :agent-code)
  (:import-from :log4cl)
  (:import-from :dexador)
  (:import-from :rutils)
  (:import-from :serapeum)
  (:import-from :agent-code/src/llm)
  (:import-from :agent-code/src/api-provider)
  (:import-from :agent-code/src/tool)
  (:import-from :agent-code/src/mcp)
  (:import-from :agent-code/src/personas)
  (:import-from :agent-code/src/llm-response)
  (:export
   #:main
   #:ask
   #:init
   #:initial-analysis
   #:ask-analysis
   #:ask-implement
   #:create-session
   #:fork-session
   #:get-session-history
   #:clear-session-history))

(in-package :agent-code/src/main)

(defparameter *ctx* nil)

(defun main (project-path)
  (if (null lparallel:*kernel*)
      (setf lparallel:*kernel* (lparallel:make-kernel 12)))
  (init :project-path project-path))

(defun init (&key (project-path nil) (force-init-p t) (set-global-p t))
  (if (or force-init-p (null *ctx*))
      (let* ((project-summary
               (if (probe-file (format nil "~A/agent-code.md" project-path))
                   (alexandria:read-file-into-string
                    (format nil "~A/agent-code.md" project-path))))
             (new-llm (make-instance 'llm:llm
                      :project-path project-path
                      :project-summary project-summary
                      ;; :api-provider (make-instance 'api-provider:chat-completion-api-provider)
                      :api-provider (make-instance 'api-provider:responses-api-provider)
                      :mcps (list
                             ;; (make-instance 'mcp:mcp
                             ;;                     :name "deepwiki"
                             ;;                     :url "https://mcp.deepwiki.com/mcp")
                                  ;; (make-instance 'mcp:mcp
                                  ;;                :name "sequentialthinking"
                                  ;;                :url "https://remote.mcpservers.org/sequentialthinking/mcp")
                                  )
                      :tools-enabled-p t
                      :deep-thinking-p nil)))
        (when set-global-p
          (setf *ctx* new-llm))
        new-llm)))

(defun initial-analysis (&key (ctx *ctx*))
  (let* ((list-of-files (uiop:run-program (format nil "cd ~A && git ls-files --others --cached --exclude-standard"
                                                  (llm:project-path ctx))
                                          :output :string))
         (response (llm:send-query ctx personas:analyzing-persona
                                   (format nil "Analyse the project ~A. These are the files in the project: ~A"
                                           (llm:project-path ctx)
                                           list-of-files)
                                   nil)))
    (log:info "~%~A" response)))

(defun ask-analysis (query &key (ctx *ctx*))
  (handler-bind ((conditions:llm-condition
                   (lambda (e)
                     (log:info "~A" e))))
      (llm:send-query ctx personas:analyzing-persona query nil)))

(defun ask-implement (query &key (ctx *ctx*))
  (when (eql ctx *ctx*)
    (init :project-path (llm:project-path *ctx*)))
  (handler-bind ((conditions:llm-condition
                   (lambda (e)
                     (conditions:print-log e))))
    (iterative-code-validation query :ctx ctx)))

(defun ask (query &key (mode :coordinator) (ctx *ctx*))
  (handler-bind ((conditions:llm-condition
                   (lambda (e)
                     (conditions:print-log e))))
    (case mode
      (:base
       (let* ((persona personas:base-persona))
         (llm:send-query ctx persona query nil)))

      (:write
       (let* ((persona personas:writing-persona))
         (llm:send-query ctx persona query nil)))

      (:plan
       (let* ((persona personas:planning-persona))
         (llm:send-query ctx persona query nil)))

      (:implement
       (let* ((persona personas:coding-persona))
         (llm:send-query ctx persona query nil)))

      (:coordinator
       (let* ((persona personas:coordinator-persona))
         (llm:send-query ctx persona query nil))))))

(defun iterative-code-validation (query &key (ctx *ctx*) (max-iterations 5))
  "Orchestrates coding-validation loop with failure recovery."
  (block validation-loop
    (do ((i 1 (1+ i))
         (current-prompt query))
        ((> i max-iterations)
         (error "Validation failed after ~D iterations" max-iterations))

      (let* ((coder personas:coding-persona)
             (coder-response (llm:send-query (llm:create-subagent ctx coder) coder current-prompt nil))
             (validation-response (call-validator ctx current-prompt coder-response)))

        (when (eq (getf validation-response :status) :success)
          (return-from validation-loop (values coder-response validation-response)))

        (setf current-prompt
              (format nil "Validation failed (~A): ~A. Fix errors and retry."
                      i
                      (getf validation-response :details)))))))

(defun call-validator (llm prompt coder-response)
  (handler-bind ((conditions:tool-response
                   (lambda (e)
                     (log:info "Validation executed with result: ~A" (conditions:result e))
                     (return-from call-validator (conditions:result e)))))
    (let ((validator personas:validator-persona))
      (llm:send-query (llm:create-subagent llm validator)
                     validator
                     (format nil "Validate this implementation: ~A" prompt)
                     nil))))


(defun create-session (&key (project-path nil) (ctx *ctx*))
  "Create a new LLM instance with empty history, using CTX's config as template."
  (let ((new-llm (llm:clone-llm ctx)))
    (when project-path
      (setf (llm:project-path new-llm) project-path))
    new-llm))

(defun fork-session (source-llm request-id)
  "Create a new LLM instance with history truncated up to (including) the message with given request-id."
  (let ((new-llm (llm:clone-llm source-llm)))
    (setf (llm:history new-llm)
          (llm-response:find-history-upto (llm:history source-llm) request-id))
    new-llm))

(defun get-session-history (llm-instance)
  "Return the history of a given LLM instance."
  (llm:history llm-instance))

(defun clear-session-history (llm-instance)
  "Clear history of a given LLM instance."
  (llm:clear-history llm-instance))
