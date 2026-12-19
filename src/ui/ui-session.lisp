(defpackage :agent-code/src/ui/ui-session
  (:use :cl)
  (:nicknames :ui-session)
  (:import-from :agent-code/src/main
                #:*ctx* #:create-session #:fork-session)
  (:export
   #:init-session-state
   #:get-sessions
   #:set-sessions
   #:get-current-session-id
   #:set-current-session-id
   #:get-next-session-id
   #:set-next-session-id
   #:get-message-request-ids
   #:set-message-request-ids
   #:get-history-visible-count
   #:set-history-visible-count
   #:get-history-loading
   #:set-history-loading
   #:get-hidden-messages
   #:set-hidden-messages
   #:get-scroll-restoring
   #:set-scroll-restoring
   #:generate-session-id
   #:create-new-session
   #:get-session-by-id
   #:get-session-name
   #:set-session-name
   #:add-message-to-session))

(in-package :agent-code/src/ui/ui-session)

;; ─── Connection Data Accessors ───────────────────────────────────────────────

(defun init-session-state (clog-obj)
  "Initialize session state in CLOG connection data."
  (setf (clog:connection-data-item clog-obj "sessions") nil)
  (setf (clog:connection-data-item clog-obj "current-session-id") nil)
  (setf (clog:connection-data-item clog-obj "next-session-id") 0)
  (setf (clog:connection-data-item clog-obj "message-request-ids") (make-hash-table :test 'eq))
  (setf (clog:connection-data-item clog-obj "history-visible-count") 0)
  (setf (clog:connection-data-item clog-obj "history-loading") nil)
  (setf (clog:connection-data-item clog-obj "hidden-messages") nil)
  (setf (clog:connection-data-item clog-obj "scroll-restoring") nil))


(defun get-sessions (clog-obj)
  (clog:connection-data-item clog-obj "sessions"))

(defun set-sessions (clog-obj sessions)
  (setf (clog:connection-data-item clog-obj "sessions") sessions))

(defun get-current-session-id (clog-obj)
  (clog:connection-data-item clog-obj "current-session-id"))

(defun set-current-session-id (clog-obj id)
  (setf (clog:connection-data-item clog-obj "current-session-id") id))

(defun get-next-session-id (clog-obj)
  (clog:connection-data-item clog-obj "next-session-id"))

(defun set-next-session-id (clog-obj n)
  (setf (clog:connection-data-item clog-obj "next-session-id") n))

(defun get-message-request-ids (clog-obj)
  (clog:connection-data-item clog-obj "message-request-ids"))

(defun set-message-request-ids (clog-obj ht)
  (setf (clog:connection-data-item clog-obj "message-request-ids") ht))

(defun get-history-visible-count (clog-obj)
  (clog:connection-data-item clog-obj "history-visible-count"))

(defun set-history-visible-count (clog-obj n)
  (setf (clog:connection-data-item clog-obj "history-visible-count") n))

(defun get-history-loading (clog-obj)
  (clog:connection-data-item clog-obj "history-loading"))

(defun set-history-loading (clog-obj loading)
  (setf (clog:connection-data-item clog-obj "history-loading") loading))

(defun get-hidden-messages (clog-obj)
  "The list of message bubble divs that are currently hidden in the message area.
The list is in chronological order, so the LAST element is the next bubble to
be revealed when the user scrolls to the top."
  (clog:connection-data-item clog-obj "hidden-messages"))

(defun set-hidden-messages (clog-obj bubbles)
  (setf (clog:connection-data-item clog-obj "hidden-messages") bubbles))

;; ─── Session Operations ──────────────────────────────────────────────────────

(defun generate-session-id (clog-obj)
  (let ((n (get-next-session-id clog-obj)))
    (set-next-session-id clog-obj (1+ n))
    (format nil "session-~A" n)))

(defun create-new-session (clog-obj &key (name "New Session") (ctx *ctx*))
  "Create a new session with a fresh LLM context (empty history)."
  (let* ((session-id (generate-session-id clog-obj))
         (new-ctx (if ctx (create-session :ctx ctx) nil))
         (sessions (get-sessions clog-obj)))
    (push (list :id session-id :name name :ctx new-ctx :messages nil)
          sessions)
    (set-sessions clog-obj sessions)
    session-id))

(defun get-session-by-id (clog-obj session-id)
  (find session-id (get-sessions clog-obj)
        :key (lambda (s) (getf s :id)) :test #'string=))

(defun get-session-name (clog-obj session-id)
  (let ((s (get-session-by-id clog-obj session-id)))
    (if s (getf s :name) "Unknown")))

(defun set-session-name (clog-obj session-id new-name)
  (let ((s (get-session-by-id clog-obj session-id)))
    (when s
      (setf (getf s :name) new-name))))

(defun add-message-to-session (clog-obj session-id request-id type html-text)
  "Save a message to the session's messages list for later replay.
Messages are stored newest-first as plists: (:request-id <string> :type <keyword> :html <string>)"
  (let ((session (get-session-by-id clog-obj session-id)))
    (when session
      (push (list :request-id request-id :type type :html html-text)
            (getf session :messages)))))
