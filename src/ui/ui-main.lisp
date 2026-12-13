;; ui-main.lisp — CLOG-based web UI for agent-code.
;; Uses separate ui-components and ui-session modules.

(defpackage :agent-code/src/ui/ui-main
  (:use :cl)
  (:nicknames :ui-main)
  (:import-from :agent-code/src/main
                #:*ctx* #:init #:ask
                #:fork-session)
  (:import-from :agent-code/src/conditions)
  (:import-from :agent-code/src/ui/ui-helpers)
  (:import-from :agent-code/src/ui/ui-components)
  (:import-from :agent-code/src/ui/ui-session)
  (:import-from :agent-code/src/ui/ui-css)
  (:import-from :bordeaux-threads
                #:make-thread)
  (:export #:start-ui #:stop-ui))

(in-package :agent-code/src/ui/ui-main)

;; ─── App Setup ───────────────────────────────────────────────────────────────

(defun make-app-component (body)
  "Create the full app UI inside the given CLOG body element."
  ;; Initialize session state in connection data (per-browser-instance)
  (ui-session:init-session-state body)

  ;; Inject CSS from ui-css module at runtime
  (handler-case
      (clog:create-child (clog:head-element (clog:html-document body))
                         (format nil "<style>~A</style>" ui-css:*chat-css*))
    (error (e)
      (format t "Warning: Could not load CSS: ~A~%" e)))

  ;; App container (flex container for sidebar + chat)
  (let ((app-container (clog:create-child body "<div class=\"app-container\"></div>")))

    ;; Create sidebar and chat components
    (let* ((sidebar (ui-components:make-session-sidebar-component app-container))
           (project-path-comp (ui-components:project-path-comp sidebar))
           (chat (ui-components:make-chat-component app-container))
           (app (make-instance 'ui-components:app-component
                               :body body
                               :sidebar sidebar
                               :chat chat)))

      ;; Project path set button handler
      (ui-components:set-project-path-handler
       project-path-comp
       (lambda (obj)
         (declare (ignore obj))
         (let ((path (ui-components:get-project-path project-path-comp)))
           (when (string/= path "")
             (handler-case
                 (progn
                   (init :project-path path)
                   (ui-components:update-project-path-display project-path-comp path)
                   (ui-components:add-message-bubble chat
                                                     (format nil "Project path set to: ~A" path)
                                                     :system))
               (error (e)
                 (ui-components:add-message-bubble chat
                                                   (format nil "Error setting project path: ~A" e)
                                                   :system)))))))

      ;; New session button handler
      (ui-components:set-new-btn-handler
       sidebar
       (lambda (obj)
         (declare (ignore obj))
         (let ((new-id (ui-session:create-new-session body)))
           (ui-components:refresh-buttons sidebar
                            (ui-session:get-sessions body)
                            (ui-session:get-current-session-id body)
                            (lambda (sid) (switch-to-session sid)))
           (switch-to-session new-id))))

      ;; Send button handler
      (ui-components:set-send-handler
       chat
       (lambda (obj)
         (declare (ignore obj))
         (send-message-handler app)))

      (setf *app* app)
      app)))

(defparameter *app* nil
  "The top-level app-component instance.")
(defparameter *clog-server* nil
  "CLOG web server instance.")

;; ─── Session Switching ───────────────────────────────────────────────────────

(defun switch-to-session (session-id)
  "Switch the UI to show the given session, repopulating messages from saved HTML."
  (let* ((app *app*)
         (body (ui-components:body app))
         (session (ui-session:get-session-by-id body session-id))
         (chat (ui-components:chat app))
         (sidebar (ui-components:sidebar app)))
    (when session
      ;; Update current session ID in connection data
      (ui-session:set-current-session-id body session-id)

      ;; Update header display
      (ui-components:set-session-name-display chat (getf session :name))

      ;; Highlight active button in sidebar
      (dolist (comp (ui-components:button-comps sidebar))
        (ui-components:set-active comp (string= (ui-components:session-id comp) session-id)))

      ;; Clear message area
      (ui-components:clear-messages chat)

      (repopulate-message-history session chat))

      ;; Re-enable input
      (ui-components:enable-chat-input chat)))

(defun repopulate-message-history (session chat)
  (let ((messages (reverse (getf session :messages))))
        (if messages
            (dolist (msg messages)
              (let ((msg-type (getf msg :type))
                    (msg-html (getf msg :html))
                    (req-id (getf msg :request-id)))
                (if (eq msg-type :condition)
                    ;; For conditions, add bubble and recreate fork button with click handler
                    (ui-components:add-message-bubble chat msg-html :condition :request-id req-id)
                    ;; For user/agent/system, just add the bubble
                    (let ((bubble (ui-components:add-message-bubble chat msg-html msg-type :request-id req-id)))
                      (create-fork-button bubble msg-type req-id)))))
            ;; No messages yet — show welcome message
            (ui-components:add-message-bubble chat
                          (format nil "Session: ~A (use the input below to start chatting)"
                                  (getf session :name))
                          :system))))

;; ─── Fork Handling ───────────────────────────────────────────────────────────

(defun handle-fork (request-id)
  "Fork the current session at the given request-id and switch to the new session."
  (let* ((app *app*)
         (body (ui-components:body app))
         (chat (ui-components:chat app))
         (sidebar (ui-components:sidebar app))
         (current-session (ui-session:get-session-by-id body (ui-session:get-current-session-id body))))
    (if (null current-session)
        (progn
          (add-message-and-save chat "Error: No active session to fork from." :system)
          (return-from handle-fork)))
    (let ((source-ctx (getf current-session :ctx)))
      (if (null source-ctx)
          (progn
            (add-message-and-save chat "Error: Current session has no LLM context." :system)
            (return-from handle-fork)))
      (handler-case
          (let* ((forked-ctx (agent-code:fork-session source-ctx request-id))
                 (session-id (ui-session:generate-session-id body))
                 (session-name (format nil "Fork ~A" (ui-session:get-next-session-id body)))
                 (messages (member request-id (getf current-session :messages)
                                   :key (lambda (msg) (getf msg :request-id))
                                   :test #'string-equal))
                 (sessions (ui-session:get-sessions body)))
            ;; Register forked session with empty messages list
            (push (list :id session-id :name session-name :ctx forked-ctx :messages messages)
                  sessions)
            (ui-session:set-sessions body sessions)
            ;; Update sidebar and switch
            (ui-components:refresh-buttons sidebar
                             (ui-session:get-sessions body)
                             (ui-session:get-current-session-id body)
                             (lambda (sid) (switch-to-session sid)))
            (switch-to-session session-id)
            (add-message-and-save chat
                                (format nil "Forked from request ~A. You can now continue the conversation from this point." request-id)
                                :system))
        (error (e)
          (add-message-and-save chat (format nil "Error forking session: ~A" e) :system))))))

;; ─── Message Helper ──────────────────────────────────────────────────────────

(defun add-message-and-save (chat text type &key current-session request-id)
  "Add a message bubble to the UI and save it to the current session for replay."
  (ui-components:add-message-bubble chat text type :request-id request-id)
  (let* ((clog-container (ui-components:container chat)))
   (ui-session:add-message-to-session clog-container
                                      (if current-session
                                          (getf current-session :id)
                                          (ui-session:get-current-session-id clog-container))
                                      request-id type text)))

(defun create-fork-button (bubble type request-id)
  (if (eq type :agent)
      (let ((btn (clog:create-button bubble :content "Fork here" :class "fork-button")))
        (setf (clog:attribute btn "data-request-id") (or request-id ""))
        (clog:set-on-click
         btn
         (lambda (target)
           (let ((request-id (clog:attribute target "data-request-id")))
             (when (and request-id (string/= request-id ""))
               (handle-fork request-id))))))))

;; ─── Send Message Handler ────────────────────────────────────────────────────

(defun send-message-handler (app)
  (let* ((body (ui-components:body app))
         (chat (ui-components:chat app))
         (text (ui-components:get-input-text chat)))
    (when (string= text "")
      (return-from send-message-handler))

    ;; Ensure we have a current session
    (unless (ui-session:get-current-session-id body)
      (let ((new-id (ui-session:create-new-session body :name "Main Session")))
        (ui-session:set-current-session-id body new-id)
        (ui-components:refresh-buttons (ui-components:sidebar app)
                                       (ui-session:get-sessions body)
                                       (ui-session:get-current-session-id body)
                                       (lambda (sid) (switch-to-session sid)))))

    (let ((current-session (ui-session:get-session-by-id body (ui-session:get-current-session-id body))))
      (ui-components:clear-chat-input chat)
      (add-message-and-save chat text :user)
      (ui-components:show-typing chat)
      (ui-components:disable-input chat)

      (bt:make-thread
       (lambda ()
         (handler-case
             (progn
               (unless *ctx*
                 (let* ((sidebar (ui-components:sidebar app))
                        (project-path-comp (ui-components:project-path-comp sidebar))
                        (project-path (ui-components:get-project-path project-path-comp)))
                   (if (and project-path (string/= project-path ""))
                       (init :project-path project-path)
                       (init))))
               (let ((session-ctx (getf current-session :ctx)))
                 (unless session-ctx
                   (setf session-ctx *ctx*)
                   (setf (getf current-session :ctx) *ctx*)))

               (let ((session-ctx (getf current-session :ctx)))
                 (handler-bind ((conditions:llm-condition
                                  (lambda (condition)
                                    (handle-llm-condition condition chat current-session))))
                   (let ((response (ask text :ctx session-ctx)))
                     (ui-components:hide-typing chat)
                     (ui-components:enable-chat-input chat)))))
           (error (e)
             (ui-components:hide-typing chat)
             (add-message-and-save chat (format nil "Error: ~A" e) :system)
             (ui-components:enable-chat-input chat))))
       :name "chat-agent-ask"))))

(defun handle-llm-condition (condition chat current-session)
  (let* ((request-id (ignore-errors (conditions:request-id condition)))
         (type (or (and (eq 'conditions:llm-response (type-of condition)) :agent)
                   :condition))
         (bubble (ui-components:add-message-bubble
                  chat
                  (ui-helpers:format-condition-short condition)
                  type)))
    (create-fork-button bubble type request-id)

    ;; Save the condition message to session for replay
    (let* ((clog-container (ui-components:container chat)))
      (ui-session:add-message-to-session clog-container
                                         (getf current-session :id)
                                         request-id
                                         type
                                         (ui-helpers:format-condition-short condition)))))

;; ─── Public API ──────────────────────────────────────────────────────────────────

(defun start-ui (&key (port 8080) (open-browser t))
  "Start the CLOG web-based chat UI on the given port."
  (setf *clog-server* (clog:initialize
                       #'make-app-component
                       :port port
                       :static-root (merge-pathnames "agent-code-ui/static/"
                                                     (asdf:system-source-directory :agent-code))))
  (when open-browser
    (clog:open-browser :url (format nil "http://localhost:~A/" port)))
  *clog-server*)

(defun stop-ui ()
  "Stop the CLOG web server and reset state."
  (when *clog-server*
    (setf *clog-server* nil))
  (setf *app* nil))
