(defpackage :agent-code/src/ui/ui-main
  (:use :cl
        :clog)
  (:nicknames :ui-main)
  (:import-from :agent-code/src/main
                #:*ctx*
                #:init
                #:ask)
  (:import-from :agent-code/src/conditions)
  (:import-from :bordeaux-threads
                #:make-thread)
  (:export
   #:start-ui
   #:stop-ui))

(in-package :agent-code/src/ui/ui-main)

;; ---------------------------------------------------------------------------
;; Global state
;; ---------------------------------------------------------------------------

(defparameter *clog-server* nil
  "Handle for the CLOG server instance.")

(defparameter *chat-body* nil
  "The CLOG body element of the chat window.")

(defparameter *message-area* nil
  "The scrollable div holding chat messages.")

(defparameter *typing-indicator* nil
  "The typing indicator element (a div).")

;; ---------------------------------------------------------------------------
;; CSS – dark theme
;; ---------------------------------------------------------------------------

(defparameter *chat-css*
  "
* {
  margin: 0;
  padding: 0;
  box-sizing: border-box;
}

html, body {
  height: 100%;
  background-color: #1e1e2e;
  color: #cdd6f4;
  font-family: 'Segoe UI', 'Helvetica Neue', Arial, sans-serif;
  overflow: hidden;
}

#chat-container {
  display: flex;
  flex-direction: column;
  height: 100vh;
  max-width: 900px;
  margin: 0 auto;
  background-color: #181825;
  border-left: 1px solid #313244;
  border-right: 1px solid #313244;
}

#header {
  flex-shrink: 0;
  padding: 16px 20px;
  background-color: #11111b;
  border-bottom: 1px solid #313244;
  text-align: center;
}

#header h1 {
  font-size: 18px;
  font-weight: 600;
  color: #cba6f7;
  margin-bottom: 2px;
}

#header p {
  font-size: 12px;
  color: #6c7086;
}

#message-area {
  flex: 1;
  overflow-y: auto;
  padding: 16px 20px;
  display: flex;
  flex-direction: column;
  gap: 12px;
}

#message-area::-webkit-scrollbar {
  width: 6px;
}

#message-area::-webkit-scrollbar-track {
  background: transparent;
}

#message-area::-webkit-scrollbar-thumb {
  background-color: #45475a;
  border-radius: 3px;
}

.message {
  max-width: 80%;
  padding: 10px 14px;
  border-radius: 12px;
  font-size: 14px;
  line-height: 1.5;
  word-wrap: break-word;
  white-space: pre-wrap;
}

.message.user {
  align-self: flex-end;
  background-color: #89b4fa;
  color: #1e1e2e;
  border-bottom-right-radius: 4px;
}

.message.agent {
  align-self: flex-start;
  background-color: #313244;
  color: #cdd6f4;
  border-bottom-left-radius: 4px;
}

.message.system {
  align-self: center;
  background-color: transparent;
  color: #6c7086;
  font-size: 12px;
  padding: 4px 8px;
}

.message.condition {
  align-self: flex-start;
  background-color: #1e1e2e;
  color: #6c7086;
  font-size: 11px;
  padding: 4px 10px;
  border-radius: 6px;
  border: 1px solid #313244;
  font-family: 'Consolas', 'Courier New', monospace;
  white-space: pre-wrap;
  word-wrap: break-word;
  max-width: 100%;
  opacity: 0.85;
  line-height: 1.4;
}

.message.condition.request {
  border-color: #f9e2af;
}

.message.condition.response {
  border-color: #89b4fa;
}

.message.condition.tool-call {
  border-color: #94e2d5;
}

.message.condition.tool-response {
  border-color: #a6e3a1;
}

.condition-details {
  margin-top: 4px;
}

.condition-details summary {
  cursor: pointer;
  color: #6c7086;
  font-size: 10px;
  user-select: none;
  padding: 1px 0;
  display: inline-block;
}

.condition-details summary:hover {
  color: #a6adc8;
}

.condition-details-content {
  max-height: 200px;
  overflow-y: auto;
  white-space: pre-wrap;
  word-wrap: break-word;
  font-size: 10px;
  color: #585b70;
  background-color: #11111b;
  border-radius: 4px;
  padding: 6px;
  margin-top: 4px;
  border: 1px solid #313244;
  font-family: 'Consolas', 'Courier New', monospace;
  line-height: 1.3;
}

#input-area {
  flex-shrink: 0;
  display: flex;
  gap: 8px;
  padding: 12px 20px;
  background-color: #11111b;
  border-top: 1px solid #313244;
}

#input-area textarea {
  flex: 1;
  resize: none;
  padding: 10px 14px;
  border: 1px solid #45475a;
  border-radius: 8px;
  background-color: #1e1e2e;
  color: #cdd6f4;
  font-family: inherit;
  font-size: 14px;
  line-height: 1.4;
  outline: none;
  min-height: 42px;
  max-height: 120px;
}

#input-area textarea:focus {
  border-color: #89b4fa;
}

#input-area button {
  flex-shrink: 0;
  padding: 10px 20px;
  border: none;
  border-radius: 8px;
  background-color: #89b4fa;
  color: #1e1e2e;
  font-weight: 600;
  font-size: 14px;
  cursor: pointer;
  transition: background-color 0.15s ease;
  align-self: flex-end;
}

#input-area button:hover {
  background-color: #b4d0fb;
}

#input-area button:disabled {
  opacity: 0.5;
  cursor: not-allowed;
}

.typing-indicator {
  align-self: flex-start;
  display: flex;
  gap: 4px;
  padding: 10px 14px;
  background-color: #313244;
  border-radius: 12px;
  border-bottom-left-radius: 4px;
}

.typing-indicator span {
  width: 8px;
  height: 8px;
  background-color: #6c7086;
  border-radius: 50%;
  animation: typing-bounce 1.4s infinite ease-in-out both;
}

.typing-indicator span:nth-child(1) { animation-delay: -0.32s; }
.typing-indicator span:nth-child(2) { animation-delay: -0.16s; }
.typing-indicator span:nth-child(3) { animation-delay:  0s;    }

@keyframes typing-bounce {
 0%, 80%, 100% {
    transform: scale(0.6);
    background-color: #6c7086;
  }
  40% {
    transform: scale(1.0);
    background-color: #89b4fa;
  }
}
")

(defun inject-css (body)
  (let ((style-elem (clog:create-child (clog:head-element (html-document body)) "<style></style>")))
    (setf (inner-html style-elem) *chat-css*)))

;; ---------------------------------------------------------------------------
;; Helper: escape HTML special characters
;; ---------------------------------------------------------------------------

(defun escape-html (str)
  "Escape HTML special characters in a string for safe display."
  (if (not str)
      ""
      (with-output-to-string (out)
        (loop for c across (princ-to-string str)
              do (case c
                   (#\& (write-string "&amp;" out))
                   (#\< (write-string "&lt;" out))
                   (#\> (write-string "&gt;" out))
                   (#\" (write-string "&quot;" out))
                   (t (write-char c out)))))))

;; ---------------------------------------------------------------------------
;; Helper: format a condition into HTML for real-time display
;; ---------------------------------------------------------------------------

(defun format-condition-short (c)
  "Format a condition into HTML for real-time display.
Returns an HTML string with optional collapsible details for tool args/results."
  (cond
    ((typep c 'conditions:llm-request)
     (format nil "▶ Request [~A]" (conditions:model c)))
    ((typep c 'conditions:llm-response)
     (let ((tokens (conditions:total-tokens c)))
       (if tokens
           (format nil "◀ Response (in:~A out:~A total:~A tokens cost:~A)"
                   (conditions:input-tokens c)
                   (conditions:output-tokens c)
                   tokens
                   (conditions:cost c))
           "◀ Response")))
    ((typep c 'conditions:tool-call)
     (format nil "⚡ Tool: ~A<details class=\"condition-details\"><summary>⤷args</summary><div class=\"condition-details-content\">~A</div></details>"
             (conditions:name c)
             (escape-html (conditions:args c))))
    ((typep c 'conditions:tool-response)
     (format nil "✔ Tool: ~A<details class=\"condition-details\"><summary>⤷result</summary><div class=\"condition-details-content\">~A</div></details>"
             (conditions:name c)
             (escape-html (conditions:result c))))
    (t
     (format nil "● ~A" (conditions:text c)))))

;; ---------------------------------------------------------------------------
;; Helper: add a message bubble to the chat area
;; ---------------------------------------------------------------------------

(defun add-message (text type)
  "Add a message bubble to the message area. TYPE is :user, :agent, :system, or :condition."
  (let* ((class (ecase type
                  (:user "message user")
                  (:agent "message agent")
                  (:system "message system")
                  (:condition "message condition")))
         (msg-div (clog:create-child *message-area* "<div></div>")))
    (setf (clog:css-class-name msg-div) class)
    (setf (clog:inner-html msg-div) text)
    ;; Scroll to bottom
    (setf (clog:scroll-top *message-area*)
          (clog:scroll-height *message-area*))
    msg-div))

;; ---------------------------------------------------------------------------
;; Helper: typing indicator
;; ---------------------------------------------------------------------------

(defun show-typing-indicator ()
  (when (and *message-area* (not *typing-indicator*))
    (let ((div (clog:create-child *message-area* "<div></div>")))
      (setf (clog:css-class-name div) "typing-indicator")
      (setf (inner-html div) "<span></span><span></span><span></span>")
      (setf *typing-indicator* div)
      ;; Scroll to bottom
      (setf (clog:scroll-top *message-area*)
            (clog:scroll-height *message-area*)))))

(defun hide-typing-indicator ()
  (when *typing-indicator*
    (clog:remove-from-dom *typing-indicator*)
    (setf *typing-indicator* nil)))

;; ---------------------------------------------------------------------------
;; Helper: send message handler (called on button click or Enter)
;; ---------------------------------------------------------------------------

(defun send-message-handler (input-elem)
  (let ((text (string-trim '(#\Space #\Newline) (clog:text-value input-elem))))
    (when (string= text "")
      (return-from send-message-handler))
    ;; Clear input
    (setf (clog:text-value input-elem) "")
    ;; Show user message
    (add-message text :user)
    ;; Show typing indicator
    (show-typing-indicator)
    ;; Disable input & button while processing
    (setf (clog:attribute input-elem "disabled") "disabled")
    ;; (let ((send-btn (clog:closest input-elem "[data-send-button]")))
    ;;   (when send-btn
    ;;     (setf (clog:attribute send-btn "disabled") "disabled")))
    ;; Process in background thread
    (bt:make-thread
     (lambda ()
       (handler-case
            (progn
              ;; Ensure LLM context is initialized
              (unless *ctx*
                (agent-code:init))
              ;; Call the agent – wrap with handler-bind to display conditions in real-time
              (handler-bind ((conditions:llm-condition
                               (lambda (c)
                                 (add-message (format-condition-short c) :condition))))
                (let ((response (agent-code:ask text)))
                  ;; Update UI back on the CLOG thread
                  (hide-typing-indicator)
                  (add-message response :agent)
                  ;; Re-enable input & button
                  (clog:remove-attribute input-elem "disabled")
                  ;; (let ((send-btn (clog:closest input-elem "[data-send-button]")))
                  ;;   (when send-btn
                  ;;     (setf (clog:attribute send-btn "disabled") nil)))
                  (clog:focus input-elem))))
         (error (e)
           ;; On error, show message and re-enable UI
           (clog:execute
            input-elem
            (lambda ()
              (hide-typing-indicator)
              (add-message (format nil "Error: ~A" e) :system)
              (setf (clog:attribute input-elem "disabled") nil)
              ;; (let ((send-btn (clog:closest input-elem "[data-send-button]")))
              ;;   (when send-btn
              ;;     (setf (clog:attribute send-btn "disabled") nil)))
              (clog:focus input-elem))))))
     :name "chat-agent-ask")))

;; ---------------------------------------------------------------------------
;; Main UI setup – called once per new browser connection
;; ---------------------------------------------------------------------------

(defun setup-chat-ui (body)
  "Create the full chat interface inside BODY."
  (setf *chat-body* body)

  ;; Inject dark-theme CSS
  (inject-css body)

  ;; Container
  (let ((container (clog:create-div body)))
    (setf (clog:attribute container "id") "chat-container")

    ;; Header
    (let ((header (clog:create-div container)))
      (setf (clog:attribute header "id") "header"))

    ;; Message area
    (let ((msg-area (clog:create-div container)))
      (setf (clog:attribute msg-area "id") "message-area")
      (setf *message-area* msg-area)

      ;; Welcome message
      (add-message "Welcome! Send a message to start chatting with the agent." :system))

    ;; Input area
    (let ((input-area (clog:create-div container)))
      (setf (clog:attribute input-area "id") "input-area")

      ;; Textarea
      (let ((input-elem (clog:create-text-area input-area)))
        (setf (clog:attribute input-elem "id") "chat-input")
        (setf (clog:attribute input-elem "placeholder") "Type your message... (Enter to send, Shift+Enter for newline)")
        (setf (clog:attribute input-elem "rows") "1")
        (clog:focus input-elem)

        ;; Keyboard handler: Enter sends, Shift+Enter inserts newline
        ;; (set-on-key-down input-elem
        ;;                  (lambda (obj data)
        ;;                    (declare (ignore obj))
        ;;                    (when (and (eql (clog: key-code data) 13)   ; Enter key
        ;;                               (not (shift-key-p data)))
        ;;                      (prevent-default data)
        ;;                      (send-message-handler input-elem))))

        ;; Send button
        (let ((send-btn (clog:create-button input-area :content "Send")))
          (setf (clog:attribute send-btn "data-send-button") "true")
          (clog:set-on-click send-btn
                             (lambda (obj)
                               (declare (ignore obj))
                               (send-message-handler input-elem))))))))

;; ---------------------------------------------------------------------------
;; Public API
;; ---------------------------------------------------------------------------

(defun start-ui (&key (port 8080) (open-browser-p t))
  "Start the CLOG web server and open the chat UI in the browser."
  (when *clog-server*
    (format t "UI server is already running.~%")
    (return-from start-ui))

  (setf *clog-server*
        (clog:initialize
         #'setup-chat-ui
         :port port
         :static-root (merge-pathnames #p"static/"
                                       (asdf:system-source-directory :agent-code-ui))))

  (when open-browser-p
    (clog:open-browser :url (format nil "http://localhost:~D" port)))

  (format t "Chat UI started at http://localhost:~D~%" port)
  *clog-server*)

(defun stop-ui ()
  "Stop the CLOG web server."
  (when *clog-server*
    (clog:shutdown)
    (setf *clog-server* nil)
    (setf *chat-body* nil)
    (setf *message-area* nil)
    (setf *typing-indicator* nil)
    (format t "Chat UI stopped.~%"))
  (values))
