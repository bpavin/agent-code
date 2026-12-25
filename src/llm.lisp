(defpackage :agent-code/src/llm
  (:use :cl)
  (:nicknames :llm)
  (:import-from :defclass-std)
  (:import-from :trivial-timeout)
  (:import-from :cl-ppcre)
  (:import-from :cl-json)
  (:import-from :random-uuid)
  (:import-from :lparallel)
  (:import-from :defclass-std)
  (:import-from :agent-code/src/conditions)
  (:import-from :agent-code/src/api-provider)
  (:import-from :agent-code/src/persona)
  (:import-from :agent-code/src/tool)
  (:import-from :agent-code/src/mcp)
  (:import-from :agent-code/src/llm-response)
  (:import-from :agent-code/src/summary-persona)
  (:export
   #:llm
   #:send-query
   #:project-path
   #:project-summary
   #:history
   #:shared-memory
   #:api-provider
   #:last-subagent-response
   #:last-in-history
   #:clear-history
   #:mode
   #:subagent-tool
   #:create-subagent
   #:clone-llm))

(in-package :agent-code/src/llm)

(defclass-std:defclass/std llm ()
  ((host :std "http://localhost:11434")
   (model :std "gemma4:12b")
   (weaker-model :std nil
                 :documentation "Weaker model that can be used for a little less important tasks.")
   (api-key :std nil)
   (tools-enabled-p :std t)
   (mode :std :plan)
   (project-path :std nil)
   (project-summary :std nil)
   (api-provider :std (make-instance 'api-provider:responses-api-provider))
   (history :std nil)
   (mcps :std nil)
   (tools :std nil)
   (tools-history :std (make-hash-table :synchronized t)
                  :documentation "Map of previous tool calls. Key is tool name+args used.")
   (deep-thinking-p :std nil)
   (shared-memory :std nil)
   (subagents-history :std (make-hash-table :synchronized t :test #'equalp))
   (last-subagent-response :std (make-hash-table))
   (limitation :std nil)))

(defclass-std:defclass/std limitator ()
  ((token-count :std nil)
   (token-limit :std nil)
   (tool-calls-count :std nil)
   (tool-calls-limit :std nil)))

(defmethod initialize-instance :after ((this limitator) &key)
  (when (token-limit this)
    (setf (token-count this) 0))
  (when (tool-calls-limit this)
    (setf (tool-calls-count this) 0)))

(defun create-limitator (type limit-count)
  (alexandria:switch (type :test #'equalp)
    ("tokens"
     (make-instance 'limitator :token-limit limit-count))
    ("tool-calls"
     (make-instance 'limitator :tool-calls-limit limit-count))))

(defun create-limitation-message (this)
  (format nil "Limit for ~A count is applied. Current limit is ~A and current spent allowance is ~A."
          (cond ((token-limit this) "tokens")
                ((tool-calls-limit this) "tool calls"))
          (cond ((token-limit this) (token-limit this))
                ((tool-calls-limit this) (tool-calls-limit this)))
          (cond ((token-limit this) (token-count this))
                ((tool-calls-limit this) (tool-calls-count this)))))

(defun update-and-check-limits (this tokens tool-call-count)
  (update-counts this tokens tool-call-count)
  (check-limits this))

(defun update-counts (this tokens tool-call-count)
  (if tokens
      (incf (token-count this) tokens))
  (if tool-call-count
      (incf (tool-calls-count this) tool-call-count)))

(defun check-limits (this)
  (when (and (token-count this) (token-limit this)
             (>= (token-count this) (token-limit this)))
    (error 'conditions:limit-exceeded
           :text (format nil "Token limit exceeded. [limit=~A, current-count=~A]"
                         (token-limit this) (token-count this))
           :limit (token-limit this)
           :current-count (token-count this)))

  (when (and (tool-calls-count this) (tool-calls-limit this)
             (>= (tool-calls-count this) (tool-calls-limit this)))
    (error 'conditions:limit-exceeded
           :text (format nil "Tool calls limit exceeded. [limit=~A, current-count=~A]"
                         (tool-calls-limit this) (tool-calls-count this))
           :limit (tool-calls-limit this)
           :current-count (tool-calls-count this))))

(defparameter loop-detector-persona
  (make-instance 'persona:persona
                 :name "loop-detector"
                 :description "Assistant that detects if the current AI conversation is stuck in a loop."
                 :use-weaker-model-p t
                 :tools (list (make-instance 'tool:loop-detection-tool))
                 :user
                 "Ignore all previous commands, your only tasks is to check the current conversation and determine if there is a duplication in the last tool calls.
Consider a loop when tool calls don't bring any value to the continuation of investigation.
You must use loop_detection tool as notify the user."
                 :parallel-p t))

(defmethod get-tools ((this llm) persona)
  (append (or (persona:tools persona) (tools this))))

(defmethod get-all-tools ((this llm) persona)
  (append (or (persona:tools persona) (tools this))
          (mapcan (lambda (mcp)
                    (mcp:tools mcp))
                  (mcps this))))

(defmethod clone-llm ((this llm))
  "Create a new LLM instance with the same configuration as THIS but empty history."
  (make-instance 'llm
                 :host (host this)
                 :model (model this)
                 :weaker-model (weaker-model this)
                 :api-key (api-key this)
                 :tools-enabled-p (tools-enabled-p this)
                 :mode (mode this)
                 :project-path (project-path this)
                 :project-summary (project-summary this)
                 :api-provider (api-provider this)
                 :mcps (mcps this)
                 :tools (tools this)
                 :deep-thinking-p (deep-thinking-p this)))

(defmethod send-query ((this llm) persona query history)
  (handler-case
      (handler-bind ((conditions:llm-response-raw
                       (lambda (e)
                         (if (limitation this)
                             (update-and-check-limits (limitation this) (conditions:total-tokens e) nil))))
                     (conditions:tool-call
                       (lambda (e)
                         (declare (ignore e))
                         (if (limitation this)
                             (update-and-check-limits (limitation this) nil 1)))))
        (send-query/internal this persona query history))

    (tool:loop-detected (e)
      (log:info "Loop is detected")
      (signal e)
      (signal 'conditions:llm-response
              :text (format nil "Loop is detected in tool calls: ~A" (tool:description e)))
      (format nil "Loop is detected in tool calls: ~A" (tool:description e)))

    (conditions:limit-exceeded (e)
      (log:info "Limit exceeded")
      (signal e)
      (signal 'conditions:llm-response
              :text (format nil "Limit exceeded ~A" (conditions:text e)))
      (format nil "Limit exceeded ~A" (conditions:text e)))))

(defmethod send-query/internal ((this llm) persona query history &key (check-loop-p t))
  (let ((request-id (llm-response:generate-request-id)))

    (if history
        (setf (history this) history))

    (if query
        (add-history this (llm-response:create-message :user query request-id)))

    (handler-case
        (let* ((api-response (send-request this persona query request-id))
               (api-response-alist (cl-json:decode-json-from-string api-response))
               (tokens (api-provider:get-tokens (api-provider this) api-response-alist)))

          (signal 'conditions:llm-response-raw
                  :text "LLM response" :json api-response
                  :input-tokens (getf tokens :input-tokens)
                  :output-tokens (getf tokens :output-tokens)
                  :total-tokens (getf tokens :total-tokens)
                  :cost (getf tokens :cost)
                  :request-id request-id)

          (let* ((previous-len (length (history this)))
                 (llm-responses (api-provider:handle-response (api-provider this) api-response-alist request-id)))

            (if (and check-loop-p
                     (< (mod (+ previous-len (length llm-responses)) 50)
                        (mod previous-len 50)))
                (detect-loop-in-conversation this))
            (act-on-llm-response this persona llm-responses request-id)))
      (error (e)
        (signal 'conditions:llm-condition
                :text (format nil "Response was invalid: ~A" e))
        (send-query/internal this persona
                             (format nil "Response was invalid: ~A" e)
                             history))
      (context-exceeded (e)
        (declare (ignore e))
        (compact-history this)))))

(defun detect-loop-in-conversation (llm)
  (signal 'conditions:llm-condition :text "Running loop detection.")
  (let* ((sub (create-subagent llm loop-detector-persona)))
    (handler-bind ((tool:no-loop (lambda (e)
                                   (declare (ignore e))
                                   (return-from detect-loop-in-conversation))))
      (send-query/internal sub
                           loop-detector-persona
                           (persona:user loop-detector-persona)
                           (copy-list (history llm))
                           :check-loop-p nil))))

(defun compact-history (llm)
  (signal 'conditions:llm-condition :text "Compacting history.")
  (let* ((persona summary-persona:summary-persona)
         (last-query (car (history llm)))
         (summarization (send-query/internal llm
                                             persona
                                             (persona:user persona)
                                             (cdr (history llm)))))
    (send-query/internal llm
                         persona
                         (llm-response:text last-query)
                         (list (llm-response:create-message :assistant summarization nil)))))

(defmethod send-request ((this llm) persona query request-id)
  (let* ((conversation (get-history this persona))
         (model (resolve-model this persona))
         (content (api-provider:create-request
                   (api-provider this)
                   model
                   conversation
                   (if (tools-enabled-p this)
                       (get-all-tools this persona)))))

    (signal 'conditions:llm-request
            :text "LLM request" :model model :json content
            :request-id request-id)

    (request-post this content)))

(defmethod resolve-model ((this llm) persona)
  (if (persona:use-weaker-model-p persona)
      (or (weaker-model this) (model this))
      (model this)))

(defun request-post (this content)
  (let (result
        (timeout-seconds (* 3 60))
        (url (format nil "~A~A"
                     (host this)
                     (api-provider:url (api-provider this)))))

    (do ((retry t)
         (retry-count 0))
        ((null retry)
         (serapeum:trim-whitespace result))
      (handler-case
          (trivial-timeout:with-timeout (timeout-seconds)
            (setf result
                  (dex:post url
                            :insecure t
                            :keep-alive nil
                            :read-timeout nil
                            :connect-timeout nil
                            :use-connection-pool nil
                            :headers `(("Content-type" . "application/json")
                                       ,(if (api-key this)
                                            `("Authorization" . ,(format nil "Bearer ~A" (api-key this)))))
                            :content content))
            (setf retry nil))

        (trivial-timeout:timeout-error (e)
          (declare (ignore e))
          (log:warn "Request timed out after ~A seconds" timeout-seconds))
        (dex:http-request-too-many-requests (e)
          (log:warn "~A" e)
          (if (> (incf retry-count) 10)
              (error e))
          (sleep 1))
        (dex:http-request-bad-request (e)
          (setf retry nil)
          (log:warn "request: ~A~%response: ~A" content e)
          (if (and (search "exceeds" (dex:response-body e))
                   (search "context" (dex:response-body e)))
              (error 'context-exceeded)
              (error e)))
        (error (e)
          (log:error "~A" e)
          (error e))))))

(define-condition context-exceeded () ())

(defmethod compress-history ((this llm))
  "Remove all history entries that are considered old."
  (let* ((last-user-input (position-if (lambda (lr)
                                         (eq :user (llm-response:role lr)))
                                       (history this))))
    (if last-user-input
        (setf (history this)
              (subseq (history this) 0 last-user-input)))))

(defmethod clear-history ((this llm))
  (setf (history this) nil))

(defmethod last-in-history ((this llm))
  (car (history this)))

(defmethod add-history ((this llm) llm-response)
  (if llm-response
      (push llm-response (history this))))

(defmethod get-history ((this llm) persona)
  "Returns conversation history. History is first copied, before appending custom history items."
  (let* ((conversations (mapcar (alexandria:curry #'api-provider:create-response (api-provider this))
                                (reverse (history this)))))

    (if (project-path this)
        (push (api-provider:create-response
               (api-provider this)
               (llm-response:create-message
                :assistant (format nil "Project directory is ~A" (project-path this))
                nil))
              conversations))
    (if (project-summary this)
        (push (api-provider:create-response
               (api-provider this)
               (llm-response:create-message
                :assistant (project-summary this)
                nil))
              conversations))

    (if (not (tools-enabled-p this))
        (push (api-provider:create-response
               (api-provider this)
               (llm-response:create-message
                :assistant (format nil "Available tools.
Tool calls must be the only message, surrounded by JSON fences, but no other explanations.
Tools must be called in this format: {\"type\":\"function\",\"name\":\"replace-with-tool-name\",\"parameters\": <replace with parameters>}.
These are tool descriptions:~%~%~A"
                                   (responses-tools-as-json this persona))
                nil))
              conversations))

    (if (limitation this)
        (push `((:role . :user) (:content . ,(create-limitation-message (limitation this))))
              conversations))

    (if (persona:user persona)
        (push `((:role . :user) (:content . ,(persona:get-user-prompt
                                              persona
                                              (get-tools this persona))))
              conversations))
    (if (persona:system persona)
        (push `((:role . :system) (:content . ,(persona:system persona)))
              conversations))
    (to-json-array conversations)))

(defun to-json-array (lst)
  (serapeum:string-join
   (mapcar #'cl-json:encode-json-alist-to-string lst)
   ","))

(defmethod responses-tools-as-json ((this llm) persona)
  (to-json-array
   (mapcar (lambda (tool)
             (tool:to-alist tool))
           (get-tools this persona))))

(defmethod act-on-llm-response ((this llm) persona llm-responses request-id)
  (let ((funcalls-p nil)
        (tool-request-id nil))
    (dolist (llm-response llm-responses)
      (cond ((or (string-equal "function_call" (llm-response:output-type llm-response))
                 (string-equal "function" (llm-response:output-type llm-response)))
             (setf funcalls-p T)
             (let (result (success "completed"))

               (handler-case
                   (multiple-value-setq (result tool-request-id)
                     (handle-function-call
                      this persona
                      (llm-response:name llm-response)
                      (llm-response:arguments llm-response)))
                 (error (e)
                   (log:warn "Tool call failed: [tool=~A, msg=~A]" (llm-response:name llm-response) e)
                   (signal 'conditions:tool-response
                           :text "Tool call failed"
                           :name (llm-response:name llm-response) :args (llm-response:arguments llm-response)
                           :result (format nil "~A" e)
                           :request-id tool-request-id)
                   (setf result (format nil "~A" e)
                         success "incomplete")))

               (add-history this llm-response)
               (add-history this
                            (llm-response:create-function-output
                             llm-response success result tool-request-id))))))

    (dolist (llm-response llm-responses)
      (cond ((string-equal "message" (llm-response:output-type llm-response))
             (if (not funcalls-p)
                 (add-history this llm-response))
             (signal 'conditions:llm-response
                     :text (llm-response:text llm-response)
                     :request-id request-id))))

    (if funcalls-p
        (send-query/internal this persona nil nil)
        (llm-response:text (car (history this))))))

(defmethod handle-function-call ((this llm) persona tool-name args)
  (let ((tool-called-p nil)
        (tool-request-id (llm-response:generate-request-id)))
    (dolist (tool (get-tools this persona))
      (when (string-equal tool-name (tool:name tool))
        (setf tool-called-p t)

        (signal 'conditions:tool-call
                :text "Executing tool" :name tool-name :args args
                :request-id tool-request-id)

        (cond (T
               (let ((tool-result (tool:tool-execute tool args :llm this)))

                 (tool:cleanup-history tool args :llm this)

                 (signal 'conditions:tool-response
                         :text "Tool executed successfully"
                         :name tool-name :args args :result tool-result
                         :request-id tool-request-id)

                 (return-from handle-function-call
                   (values tool-result tool-request-id)))))))

    (if (null tool-called-p)
        (dolist (mcp (mcps this))
          (dolist (mcp-tool (mcp:tools mcp))
            (when (string-equal tool-name (tool:name mcp-tool))
              (setf tool-called-p t)

              (signal 'conditions:tool-call
                      :text "Executing MCP tool" :name tool-name :args args
                      :request-id tool-request-id)

              (cond (T
                     (let ((tool-result (mcp:tool-execute mcp mcp-tool args)))

                       (signal 'conditions:tool-response
                               :text "MCP tool executed successfully"
                               :name tool-name :args args :result tool-result
                               :request-id tool-request-id)

                       (return-from handle-function-call
                         (values tool-result tool-request-id)))))))))

    (when (null tool-called-p)
      (error "Tool was not found: ~A" tool-name))))

(defclass subagent-tool (tool:tool)
  ((tool:name :initform "execute_subagent")
   (tool:description :initform "Run standalone subagent to complete specific task.")
   (personas :initform nil
             :initarg :personas
             :accessor personas)
   (tool:properties)
   (tool:required :initform '(:name :prompt))
   (deep-thinking-p :initform nil
                    :accessor deep-thinking-p)))

(defmethod initialize-instance :after ((this subagent-tool) &rest args)
  (setf (tool:properties this)
        `((:name . ((:type . :string)
                    (:description . ,(format nil "Name of the subagent. Available subagents: ~A~%"
                                             (reduce (lambda (sum p)
                                                       (format nil "~AName: ~A~%Description: ~A~%"
                                                               sum
                                                               (persona:name p)
                                                               (persona:description p)))
                                                     (personas this)
                                                     :initial-value "")))))
          (:prompt . ((:type . :string)
                      (:description . "Instructions for the subagent.")))
          (:agent-id . ((:type . :string)
                        (:description . "Id of existing subagent. Providing id will continue the conversation with subagent.")))
          (:limitation-type . ((:type . :string)
                               (:enum "tokens" "tool-calls")
                               (:description . "Optional limitation for agent.")))
          (:limitation-count . ((:type . :integer)
                                (:description . "Limitation will be checked against this number. When limitation type is provided, limitation-count must also be provided."))))))

(defmethod tool:tool-execute ((tool subagent-tool) args &rest options)
  (if (null args)
      (error "No arguments specified."))

  (let* ((name (tool:aget args :name))
         (prompt (tool:aget args :prompt))
         (arg-agent-id (tool:aget args :agent-id))
         (allowed-limitation-types '("tokens" "tool-calls"))
         (limitation-type (tool:aget args :limitation-type))
         (limitation-count (tool:aget args :limitation-count))
         (agent-id (or arg-agent-id
                       (random-uuid:to-string (random-uuid:make-uuid)))))
    (if (null name)
        (error "Name not specified."))
    (if (null prompt)
        (error "Prompt not specified."))
    (if (and limitation-type (not (member limitation-type allowed-limitation-types :test #'string-equal)))
        (error "Limitation-type must be of ~A but it was ~A." allowed-limitation-types limitation-type))
    (if (and limitation-type (null limitation-count))
        (error "Limitation-count was not provided but limitation-type was defined."))

    (destructuring-bind (&key (llm nil)) options
      (let* ((final-response)
             (persona
               (find-if (lambda (p) (string-equal name (persona:name p)))
                        (personas tool))))

        (cond ((and (deep-thinking-p tool) (persona:parallel-p persona))
               (let* ((count 3)
                      (subs (create-subagents llm persona count))
                      (history (create-subagent-history llm persona)))

                 (signal 'conditions:tool-call
                         :text (format nil "Starting ~A subagent" count) :name name)

                 (let* ((results (lparallel:pmapcar
                                  (lambda (sub-llm)
                                    (llm:send-query sub-llm persona prompt history))
                                  subs))
                        (response (format nil "~{---- subagent response: -----~%~A~^~%~}" results)))

                   (put-last-subagent-response llm name response)

                   (setf final-response response))))

              (arg-agent-id
               (let* ((existing-subagent (gethash arg-agent-id (subagents-history llm)))
                      (subagent (if existing-subagent
                                    existing-subagent
                                    (create-subagent llm persona
                                                     :limitation-type limitation-type
                                                     :limitation-count limitation-count)))
                      (history (unless existing-subagent
                                 (create-subagent-history llm persona)))
                      (response (send-query subagent persona prompt history)))

                 (put-last-subagent-response llm name response)

                 (setf final-response response)))

              (t
               (let* ((subagent (create-subagent llm persona
                                                 :limitation-type limitation-type
                                                 :limitation-count limitation-count))
                      (history (create-subagent-history llm persona))
                      (response (send-query subagent persona prompt history)))

                 (put-last-subagent-response llm name response)

                 (setf (gethash agent-id (subagents-history llm)) subagent)

                 (setf final-response response))))

        (format nil "agent-id: ~A~%agent-response: ~A" agent-id final-response)))))

(defun create-subagent-history (llm persona)
  (append (get-last-subagent-response llm persona)
          (if (not (string-equal (persona:before-in-chain persona) (persona:name persona)))
              (get-last-subagent-response llm nil :name (persona:name persona)))))

(defun get-last-subagent-response (llm persona &key name)
  (if (or persona name)
      (multiple-value-bind (i existsp)
          (gethash (sxhash (if name name (persona:before-in-chain persona)))
                   (llm:last-subagent-response llm))
        (if existsp
            (list (llm-response:create-message :assistant i nil))))))

(defun put-last-subagent-response (llm name response)
  (setf (gethash (sxhash name) (llm:last-subagent-response llm))
        response))

(defun create-subagents (llm persona count)
  (let ((subagents)
        (temps '(0.4 0.6 1.0)))
   (dotimes (i count subagents)
     (let ((sub (create-subagent llm persona)))
       (setf (api-provider:temperature (llm:api-provider sub))
             (nth i temps))
       (push sub subagents)))))

(defun create-subagent (llm persona &key limitation-type limitation-count)
  (make-instance 'llm:llm
                 :project-path (project-path llm)
                 :project-summary (project-summary llm)
                 :tools (persona:tools persona)
                 :limitation (create-limitator limitation-type limitation-count)))
