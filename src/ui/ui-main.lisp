;; ui-main.lisp — CLOG-based web UI for agent-code.
;; Uses separate ui-components and ui-session modules.

(defpackage :agent-code/src/ui/ui-main
  (:use :cl)
  (:nicknames :ui-main)
  (:import-from :agent-code/src/main
                #:*ctx* #:init #:ask
                #:fork-session #:get-session-history)
  (:import-from :agent-code/src/conditions)
  (:import-from :agent-code/src/ui/ui-helpers)
  (:import-from :agent-code/src/llm-response)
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
  (setf ui-session:*sessions* nil)
  (setf ui-session:*current-session-id* nil)
  (setf ui-session:*next-session-id* 0)
  (setf ui-session:*message-request-ids* (make-hash-table :test 'eq))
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
           (chat (ui-components:make-chat-component app-container))
           (app (make-instance 'ui-components:app-component
                               :body body
                               :sidebar sidebar
                               :chat chat)))

      ;; New session button handler
      (ui-components:set-new-btn-handler
       sidebar
       (lambda (obj)
         (declare (ignore obj))
         (let ((new-id (ui-session:create-new-session)))
           (ui-components:refresh-buttons sidebar ui-session:*sessions* ui-session:*current-session-id*
                            (lambda (sid) (switch-to-session sid)))
           (switch-to-session new-id))))

      ;; Send button handler
      (ui-components:set-send-handler
       chat
       (lambda (obj)
         (declare (ignore obj))
         (send-message-handler app)))

      ;; Keyboard handler (Enter to send, Shift+Enter for newline)
      ;; (set-keyboard-handler chat
      ;;                       (lambda (obj event)
      ;;                         (declare (ignore obj))
      ;;                         (let ((key (clog:key-code event)))
      ;;                           (when (and (eql key 13)
      ;;                                      (not (clog:shift-key event)))
      ;;                             (clog:prevent-default event)
      ;;                             (send-message-handler app)))))

      (setf *app* app)
      app)))

(defparameter *app* nil
  "The top-level app-component instance.")
(defparameter *clog-server* nil
  "CLOG web server instance.")

;; ─── Session Switching ───────────────────────────────────────────────────────
(defun switch-to-session (session-id)
  "Switch the UI to show the given session, populating the message area from history."
  (setf ui-session:*current-session-id* session-id)
  (let* ((app *app*)
         (session (ui-session:get-session-by-id session-id))
         (chat (ui-components:chat app))
         (sidebar (ui-components:sidebar app)))
    (when session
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
  (let ((session-ctx (getf session :ctx)))
    (if session-ctx
        (let ((history (agent-code:get-session-history session-ctx)))
          (if history
              ;; Show each user and assistant message in chronological order
              (dolist (entry (reverse history))
                (let ((output-type (llm-response:output-type entry))
                      (msg-role (llm-response:role entry))
                      (msg-text (llm-response:text entry))
                      (req-id (llm-response:request-id entry)))
                  (cond
                    ((and (string= output-type "message")
                          (eq msg-role :user))
                     (ui-components:add-message-bubble chat msg-text :user :request-id req-id))
                    ((and (string= output-type "message")
                          (eq msg-role :assistant))
                     (ui-components:add-message-bubble chat msg-text :agent :request-id req-id)))))
              ;; No history yet — show welcome message
              (ui-components:add-message-bubble chat
                                                (format nil "Session: ~A (use the input below to start chatting)"
                                                        (getf session :name))
                                                :system))))
    ;; No context — show welcome message
    (ui-components:add-message-bubble chat
                                      (format nil "Session: ~A (use the input below to start chatting)"
                                              (getf session :name))
                                      :system)))

;; ─── Fork Handling ───────────────────────────────────────────────────────────

(defun handle-fork (request-id)
  "Fork the current session at the given request-id and switch to the new session."
  (let* ((app *app*)
         (chat (ui-components:chat app))
         (sidebar (ui-components:sidebar app))
         (current-session (ui-session:get-session-by-id ui-session:*current-session-id*)))
    (if (null current-session)
        (progn
          (ui-components:add-message-bubble chat "Error: No active session to fork from." :system)
          (return-from handle-fork)))
    (let ((source-ctx (getf current-session :ctx)))
      (if (null source-ctx)
          (progn
            (ui-components:add-message-bubble chat "Error: Current session has no LLM context." :system)
            (return-from handle-fork)))
      (handler-case
          (let ((forked-ctx (agent-code:fork-session source-ctx request-id))
                (session-id (ui-session:generate-session-id))
                (session-name (format nil "Fork ~A" (1- ui-session:*next-session-id*))))
            ;; Register forked session
            (push (list :id session-id :name session-name :ctx forked-ctx) ui-session:*sessions*)
            ;; Update sidebar and switch
            (ui-components:refresh-buttons sidebar ui-session:*sessions* ui-session:*current-session-id*
                             (lambda (sid) (switch-to-session sid)))
            (switch-to-session session-id)
            (ui-components:add-message-bubble chat
                                (format nil "Forked from request ~A. You can now continue the conversation from this point." request-id)
                                :system))
        (error (e)
          (ui-components:add-message-bubble chat (format nil "Error forking session: ~A" e) :system))))))

;; ─── Send Message Handler ────────────────────────────────────────────────────

(defun send-message-handler (app)
  (let* ((chat (ui-components:chat app))
         (text (ui-components:get-input-text chat)))
    (when (string= text "")
      (return-from send-message-handler))

    ;; Ensure we have a current session
    (unless ui-session:*current-session-id*
      (let ((new-id (ui-session:create-new-session :name "Main Session")))
        (setf ui-session:*current-session-id* new-id)
        (ui-components:refresh-buttons (ui-components:sidebar app) ui-session:*sessions* ui-session:*current-session-id*
                         (lambda (sid) (switch-to-session sid)))))

    (let ((current-session (ui-session:get-session-by-id ui-session:*current-session-id*)))
      (ui-components:clear-chat-input chat)
      (ui-components:add-message-bubble chat text :user)
      (ui-components:show-typing chat)
      (ui-components:disable-input chat)

      (bt:make-thread
       (lambda ()
         (handler-case
              (progn
                (unless *ctx*
                  (init))
                (let ((session-ctx (getf current-session :ctx)))
                  (unless session-ctx
                    (setf session-ctx *ctx*)
                    (setf (getf current-session :ctx) *ctx*)))

                (let ((session-ctx (getf current-session :ctx)))
                  (handler-bind ((conditions:llm-condition
                                  (lambda (condition)
                                    (handle-llm-condition condition chat))))
                    (let ((response (ask text :ctx session-ctx)))
                      (ui-components:hide-typing chat)
                      (ui-components:add-message-bubble chat response :agent)
                      (ui-components:enable-chat-input chat)))))
           (error (e)
             (ui-components:hide-typing chat)
             (ui-components:add-message-bubble chat (format nil "Error: ~A" e) :system)
             (ui-components:enable-chat-input chat))))
       :name "chat-agent-ask"))))

(defun handle-llm-condition (condition chat)
  (let* ((request-id (ignore-errors (conditions:request-id condition)))
         (bubble (ui-components:add-message-bubble
                  chat
                  (ui-helpers:format-condition-short condition request-id)
                  :condition))
         (btn (clog:create-button bubble :content "Fork here" :class "fork-button")))
    (setf (clog:attribute btn "data-request-id") (or request-id ""))
    (clog:set-on-click
     btn
     (lambda (target)
       (when (and target (string= (or (clog:attribute target "class") "") "fork-button"))
         (let ((request-id (clog:attribute target "data-request-id")))
           (when (and request-id (string/= request-id ""))
             (handle-fork request-id))))))
    ))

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
  (setf *app* nil
        ui-session:*sessions* nil
        ui-session:*current-session-id* nil
        ui-session:*message-request-ids* nil))
