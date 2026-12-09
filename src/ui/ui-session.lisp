(defpackage :agent-code/src/ui/ui-session
  (:use :cl)
  (:nicknames :ui-session)
  (:import-from :agent-code/src/main
                #:*ctx* #:create-session #:fork-session)
  (:export
   #:*sessions*
   #:*current-session-id*
   #:*next-session-id*
   #:*message-request-ids*
   #:generate-session-id
   #:create-new-session
   #:get-session-by-id
   #:get-session-name
   #:set-session-name
   #:add-message-to-session))

(in-package :agent-code/src/ui/ui-session)

(defparameter *sessions* nil
  "List of session plists: (:id <string> :name <string> :ctx <llm-inst>)")
(defparameter *current-session-id* nil
  "ID of the currently active session")
(defparameter *next-session-id* 0
  "Counter for generating unique session IDs")
(defparameter *message-request-ids* nil
  "Hash table: message-div-element -> request-id string")

(defun generate-session-id ()
  (prog1 (format nil "session-~A" *next-session-id*)
    (incf *next-session-id*)))

(defun create-new-session (&key (name "New Session") (ctx *ctx*))
  "Create a new session with a fresh LLM context (empty history)."
  (let ((session-id (generate-session-id))
        (new-ctx (if ctx
                     (create-session :ctx ctx)
                     nil)))
    (push (list :id session-id :name name :ctx new-ctx :messages nil) *sessions*)
    session-id))

(defun get-session-by-id (session-id)
  (find session-id *sessions* :key (lambda (s) (getf s :id)) :test #'string=))

(defun get-session-name (session-id)
  (let ((s (get-session-by-id session-id)))
    (if s (getf s :name) "Unknown")))

(defun set-session-name (session-id new-name)
  (let ((s (get-session-by-id session-id)))
    (when s
      (setf (getf s :name) new-name))))

(defun add-message-to-session (session-id request-id type html-text)
  "Save a message to the session's messages list for later replay.
Messages are stored newest-first as plists: (:request-id <string> :type <keyword> :html <string>)"
  (let ((session (get-session-by-id session-id)))
    (when session
      (push (list :request-id request-id :type type :html html-text)
            (getf session :messages)))))