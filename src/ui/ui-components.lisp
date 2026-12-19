(defpackage :agent-code/src/ui/ui-components
  (:use :cl)
  (:nicknames :ui-components)
  (:import-from :agent-code/src/ui/ui-helpers
                #:escape-html #:format-condition-short)
  (:export
   #:session-button-component
   #:session-sidebar-component
   #:chat-component
   #:app-component
   #:make-session-button-component
   #:make-session-sidebar-component
   #:make-chat-component
   #:button
   #:session-id
   #:session-name
   #:container
   #:new-btn
   #:button-comps
   #:session-name-display
   #:message-area
   #:typing-indicator
   #:input-elem
   #:send-btn
   #:body
   #:sidebar
   #:chat
   #:set-active
   #:update-name
   #:refresh-buttons
   #:set-new-btn-handler
   #:set-session-name-display
   #:add-message-bubble
   #:clear-messages
   #:set-instant-scroll
   #:show-typing
   #:hide-typing
   #:disable-input
   #:enable-chat-input
   #:get-input-text
   #:clear-chat-input
   #:set-send-handler
   #:project-path-input-component
   #:make-project-path-input-component
   #:get-project-path
   #:set-project-path-handler
   #:update-project-path-display
   #:project-path-comp
   #:set-keyboard-handler))

(in-package :agent-code/src/ui/ui-components)

;; ─── Session Button Component ────────────────────────────────────────────────

(defclass session-button-component ()
  ((button :initarg :button :reader button)
   (session-id :initarg :session-id :reader session-id)
   (session-name :initarg :session-name :accessor session-name)))

(defun make-session-button-component (parent session-id session-name active-p on-click-fn)
  (let ((btn (clog:create-child parent
                                (format nil "<button class=\"session-button~@[ active~]\" data-session-id=\"~A\">~A</button>"
                                        active-p session-id (escape-html session-name))
                                :clog-type 'clog:clog-button)))
    (clog:set-on-click btn on-click-fn)
    (make-instance 'session-button-component
                   :button btn
                   :session-id session-id
                   :session-name session-name)))

(defmethod set-active ((comp session-button-component) active-p)
  (setf (clog:css-class-name (button comp))
        (if active-p "session-button active" "session-button")))

(defmethod update-name ((comp session-button-component) new-name)
  (setf (session-name comp) new-name)
  (setf (clog:text (button comp)) new-name))

;; ─── Project Path Input Component ────────────────────────────────────────────

(defclass project-path-input-component ()
  ((container :initarg :container :reader container)
   (input-elem :initarg :input-elem :reader input-elem)
   (set-btn :initarg :set-btn :reader set-btn)
   (current-path-display :initarg :current-path-display :reader current-path-display)))

(defun make-project-path-input-component (parent)
  "Create a project path input section in the sidebar."
  (let* ((container (clog:create-child parent
                                       "<div class=\"project-path-section\"><div class=\"project-path-label\">Project Path</div></div>"))
         (input-row (clog:create-child container "<div class=\"project-path-input-row\"></div>"))
         (input-elem (clog:create-form-element input-row
                                               :text
                                               :class "project-path-input"
                                               :placeholder-value "Enter project path..."))
         (set-btn (clog:create-child input-row
                                     "<button class=\"project-path-set-btn\">Set</button>"
                                     :clog-type 'clog:clog-button))
         (current-path-display (clog:create-child container "<div class=\"project-path-current\">Not set</div>")))
    (make-instance 'project-path-input-component
                   :container container
                   :input-elem input-elem
                   :set-btn set-btn
                   :current-path-display current-path-display)))

(defmethod get-project-path ((comp project-path-input-component))
  "Get the trimmed text from the project path input."
  (string-trim '(#\Space #\Newline) (clog:text-value (input-elem comp))))

(defmethod set-project-path-handler ((comp project-path-input-component) handler)
  "Set the click handler for the Set button."
  (clog:set-on-click (set-btn comp) handler))

(defmethod update-project-path-display ((comp project-path-input-component) path)
  "Update the displayed current project path."
  (if path
      (setf (clog:text (current-path-display comp)) path)
      (setf (clog:text (current-path-display comp)) "Not set")))

;; ─── Session Sidebar Component ───────────────────────────────────────────────

(defclass session-sidebar-component ()
  ((container :initarg :container :reader container)
   (new-btn :initarg :new-btn :reader new-btn)
   (project-path-comp :initarg :project-path-comp :reader project-path-comp :initform nil)
   (button-comps :initform nil :accessor button-comps)))

(defun make-session-sidebar-component (parent)
  (let ((container (clog:create-child parent "<div class=\"session-sidebar\"></div>"))
        (new-btn nil)
        (project-path-comp nil))
    ;; Create project path input section at top of sidebar
    (setf project-path-comp (make-project-path-input-component container))
    ;; Add sessions heading
    (clog:create-child container "<h3>Sessions</h3>")
    ;; Create new session button
    (setf new-btn (clog:create-child container
                                     "<button class=\"new-session-button\">+ New Session</button>"
                                     :clog-type 'clog:clog-button))
    (make-instance 'session-sidebar-component
                   :container container
                   :new-btn new-btn
                   :project-path-comp project-path-comp)))

(defmethod refresh-buttons ((sidebar session-sidebar-component) sessions current-session-id switch-handler)
  (dolist (comp (button-comps sidebar))
    (clog:destroy (button comp)))
  (setf (button-comps sidebar) nil)
  (dolist (session (reverse sessions))
    (let* ((session-id (getf session :id))
           (session-name (getf session :name))
           (active-p (string= session-id current-session-id))
           (comp (make-session-button-component
                  (container sidebar) session-id session-name active-p
                  (lambda (obj)
                    (declare (ignore obj))
                    (funcall switch-handler session-id)))))
      (push comp (button-comps sidebar))))
  (setf (button-comps sidebar) (reverse (button-comps sidebar))))

(defmethod set-new-btn-handler ((sidebar session-sidebar-component) handler)
  (clog:set-on-click (new-btn sidebar) handler))

;; ─── Chat Component ──────────────────────────────────────────────────────────

(defclass chat-component ()
  ((container :initarg :container :reader container)
   (session-name-display :initarg :session-name-display :reader session-name-display)
   (message-area :initarg :message-area :reader message-area)
   (typing-indicator :initarg :typing-indicator :reader typing-indicator)
   (input-elem :initarg :input-elem :reader input-elem)
   (send-btn :initarg :send-btn :reader send-btn)))

(defun make-chat-component (parent)
  (let* ((container (clog:create-child parent "<div class=\"chat-container\"></div>"))
         (header (clog:create-child container "<div class=\"header\"></div>"))
         (session-name-display (clog:create-child header "<div class=\"session-name session-name-display\">No session selected</div>"))
         (message-area (clog:create-child container "<div class=\"message-area\"></div>"))
         (welcome-msg (clog:create-child message-area "<div></div>")))
    (setf (clog:css-class-name welcome-msg) "message system")
    (setf (clog:inner-html welcome-msg) "Welcome! Click '+ New Session' to start a new conversation, or fork from any message.")
    (let* ((typing-indicator (clog:create-child container
                                                "<div class=\"typing-indicator\"><span class=\"typing-dot\"></span><span class=\"typing-dot\"></span><span class=\"typing-dot\"></span></div>"))
           (input-area (clog:create-child container "<div class=\"input-area\"></div>"))
           (input-elem (clog:create-child input-area "<textarea class=\"chat-input\" placeholder=\"Type your message...\"></textarea>"
                        :clog-type 'clog:clog-text-area))
           (send-btn (clog:create-child input-area "<button class=\"send-button\">Send</button>"
                                        :clog-type 'clog:clog-button)))
      (make-instance 'chat-component
                     :container container
                     :session-name-display session-name-display
                     :message-area message-area
                     :typing-indicator typing-indicator
                     :input-elem input-elem
                     :send-btn send-btn))))

(defmethod set-session-name-display ((chat chat-component) name)
  (setf (clog:text (session-name-display chat)) (or name "No session")))

(defmethod add-message-bubble ((chat chat-component) text type &key request-id (scroll t))
  (let* ((class (ecase type
                  (:user "message user")
                  (:agent "message agent")
                  (:system "message system")
                  (:condition "message condition")))
         (msg-div (clog:create-child (message-area chat) "<div></div>"))
         (msg-pre (if (eq type :user)
                      (clog:create-child msg-div "<div></div>")
                      (clog:create-child msg-div "<pre></pre>"))))
    (setf (clog:css-class-name msg-pre) class)
    (setf (clog:inner-html msg-pre) text)
    (when request-id
      (setf (clog:attribute msg-pre "data-request-id") request-id))
    (when scroll
      (setf (clog:scroll-top (message-area chat))
            (clog:scroll-height (message-area chat))))
    msg-div))

(defmethod set-instant-scroll ((chat chat-component) enabled)
  "Enable or disable instant (non-animated) scrolling on the message area."
  (setf (clog:css-class-name (message-area chat))
        (if enabled
            "message-area instant-scroll"
            "message-area")))

(defmethod clear-messages ((chat chat-component))
  (clog:destroy-children (message-area chat)))


(defmethod show-typing ((chat chat-component))
  (setf (clog:css-class-name (typing-indicator chat)) "typing-indicator visible"))

(defmethod hide-typing ((chat chat-component))
  (setf (clog:css-class-name (typing-indicator chat)) "typing-indicator"))

(defmethod disable-input ((chat chat-component))
  (setf (clog:attribute (input-elem chat) "disabled") "disabled")
  (setf (clog:attribute (send-btn chat) "disabled") "disabled"))

(defmethod enable-chat-input ((chat chat-component))
  (clog:remove-attribute (input-elem chat) "disabled")
  (clog:remove-attribute (send-btn chat) "disabled")
  (clog:focus (input-elem chat)))

(defmethod get-input-text ((chat chat-component))
  (string-trim '(#\Space #\Newline) (clog:text-value (input-elem chat))))

(defmethod clear-chat-input ((chat chat-component))
  (setf (clog:text-value (input-elem chat)) ""))

(defmethod set-send-handler ((chat chat-component) handler)
  (clog:set-on-click (send-btn chat) handler))

(defmethod set-keyboard-handler ((chat chat-component) handler)
  (clog:set-on-key-down (input-elem chat) handler))

;; ─── App Component ───────────────────────────────────────────────────────────

(defclass app-component ()
  ((body :initarg :body :reader body)
   (sidebar :initarg :sidebar :reader sidebar)
   (chat :initarg :chat :reader chat)))
