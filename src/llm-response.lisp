(defpackage :agent-code/src/llm-response
  (:use :cl)
  (:nicknames :llm-response)
  (:import-from :defclass-std)
  (:export
   #:llm-response
   #:id
   #:output-type
   #:role
   #:text
   #:call-id
   #:name
   #:arguments
   #:status
   #:request-id
   #:generate-request-id
   #:create-message
   #:create-function-output
   #:find-responses-by-request-id
   #:find-history-upto
   #:find-history-index))

(in-package :agent-code/src/llm-response)

(defclass-std:defclass/std llm-response ()
  ((id)
   (output-type)
   (role)
   (text)
   (call-id)
   (name)
   (arguments)
   (status)
   (request-id)))

(defmethod print-object ((this llm-response) s)
  (print-unreadable-object (this s :type t :identity t)
    (format s "name=~A" (name this))))

(defun generate-request-id ()
  "Generate a unique request-id based on timestamp and random component."
  (format nil "req_~A_~A"
          (get-universal-time)
          (serapeum:random-in-range 0 10000)))

(defun create-message (role content request-id)
  (if (and role content (not (string-equal "" content)))
      (make-instance 'llm-response:llm-response
                     :output-type "message"
                     :role role
                     :text content
                     :request-id request-id)))

(defun create-function-output (llm-response-function-call success result request-id)
  (make-instance 'llm-response:llm-response
                 :output-type "function_call_output"
                 :call-id (llm-response:call-id llm-response-function-call)
                 :name (llm-response:name llm-response-function-call)
                 :arguments (llm-response:arguments llm-response-function-call)
                 :status success
                 :text result
                 :request-id request-id))

(defun find-responses-by-request-id (history request-id)
  "Find all llm-response objects in history with the given request-id."
  (loop for response in history
        when (string= (request-id response) request-id)
        collect response))

(defun find-history-upto (history request-id)
  "Return history entries from the beginning up to (and including) the entry with given request-id.
History is stored newest-first (LIFO), so we reverse to chronological order first."
  (let ((result nil)
        (found nil))
    (dolist (entry (reverse history))  ;; chronological order
      (push entry result)
      (when (string= (request-id entry) request-id)
        (setf found t)
        (return)))
    (if found
        (nreverse result)
        (error "find-history-upto: Request ID ~A not found in history" request-id))))

(defun find-history-index (history request-id)
  "Find the index (0-based from oldest) of the entry with given request-id."
  (let ((chronological (reverse history)))
    (position-if (lambda (r) (string= (request-id r) request-id))
                 chronological)))
