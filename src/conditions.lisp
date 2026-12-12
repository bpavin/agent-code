(defpackage :agent-code/src/conditions
  (:use :cl)
  (:nicknames :conditions)
  (:export
   #:llm-condition
   #:text
   #:request-id
   #:print-log

   #:llm-request
   #:llm-response
   #:llm-response-raw
   #:json
   #:input-tokens
   #:output-tokens
   #:total-tokens
   #:cost
   #:model

   #:tool-call
   #:tool-response
   #:name
   #:args
   #:result

   #:limit-exceeded
   #:limit
   #:current-count))

(in-package :agent-code/src/conditions)

(define-condition llm-condition ()
  ((text :initarg :text :reader text :initform nil)
   (request-id :initarg :request-id :reader request-id :initform nil)))

(defgeneric print-log (this))

(defmethod print-log ((this llm-condition))
  (log:info "~A" (text this)))

(define-condition llm-request (llm-condition)
  ((json :initarg :json :reader json :initform nil)
   (model :initarg :model :reader model :initform nil)))

(defmethod print-log ((this llm-request))
  (if (log:trace)
      (log:trace "~A [model=~A, request=~A]"
                 (if (text this) (text this))
                 (model this)
                 (json this))
      (log:info "~A [model=~A]"
                (if (text this) (text this))
                (model this))))

(define-condition llm-response (llm-condition)
  ())

(define-condition llm-response-raw (llm-condition)
  ((json :initarg :json :reader json :initform nil)
   (input-tokens :initarg :input-tokens :reader input-tokens :initform nil)
   (output-tokens :initarg :output-tokens :reader output-tokens :initform nil)
   (total-tokens :initarg :total-tokens :reader total-tokens :initform nil)
   (cost :initarg :cost :reader cost :initform nil)))

(defmethod print-log ((this llm-response-raw))
  (if (text this)
      (if (log:debug)
          (log:debug "~%~A" (json this))
          (log:info "~A~A"
                 (if (total-tokens this)
                     (format nil "[total-tokens=~A] " (total-tokens this))
                     "")
                 (if (text this) (text this))))))

(define-condition tool-call (llm-condition)
  ((name :initarg :name :reader name :initform nil)
   (args :initarg :args :reader args :initform nil)))

(defmethod print-log ((this tool-call))
  (log:info "~A name=~A args=~A"
            (if (text this) (text this)) (name this) (args this)))

(define-condition tool-response (llm-condition)
  ((name :initarg :name :reader name :initform nil)
   (args :initarg :args :reader args :initform nil)
   (result :initarg :result :reader result :initform nil)))

(defmethod print-log ((this tool-response))
  (if (log:debug)
      (log:debug "~A name=~A args=~A" (if (text this) (text this))
                 (name this) (args this))
      (log:info "~A name=~A" (if (text this) (text this)) (name this))))

(define-condition limit-exceeded (llm-condition)
  ((limit :initarg :limit :reader limit :initform nil)
   (current-count :initarg :current-count :reader current-count :initform nil)))
