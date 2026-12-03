(defpackage :agent-code/src/mcp
	(:use :cl)
    (:nicknames :mcp)
    (:import-from :cl-json)
    (:import-from :ironclad)
    (:import-from :jose)
    (:import-from :hunchentoot)
    (:import-from :clack)
    (:import-from :agent-code/src/tool)
	(:export
     #:mcp
     #:tools
     #:connect
     #:tool-execute))

(in-package :agent-code/src/mcp)

;; (declaim (optimize (speed 0) (space 0) (debug 3)))

(defclass-std:defclass/std mcp ()
    ((name :type string)
     (url :type string)
     (server-url :type string)
     (description :type string)
     (tools :type list)
     (session-id)
     (web-server)))

(defparameter *oauth-providers* (make-hash-table :test #'equalp))

(defun get-access-token (this)
  (let* ((v (gethash (server-url this) *oauth-providers*)))
    (alexandria:assoc-value v :access--token)))

(defclass-std:defclass/std oauth ()
  ((issuer)
   (access-token)
   (expires-in)
   (scopes)))

(defmethod initialize-instance :after ((this mcp) &rest args)
  (setf (server-url this)
        (subseq (url this) 0 (1+ (position #\/ (url this) :start (1+ (length "https://"))))))
  (connect this))

(defmethod connect ((this mcp))
  (initialize this))

(defmethod tools ((this mcp))
  (unless (slot-value this 'tools)
    (setf (tools this) (get-tools this)))
  (slot-value this 'tools))

(defmethod initialize ((this mcp))
  (log:info "Initializing connection to mcp server: ~A" (url this))
  (multiple-value-bind (response headers)
      (call-mcp this "initialize"
                `((:protocol-version . "2024-11-05")
                  (:client-info . ((:name . "client")
                                   (:version . "1.1")))
                  (:capabilities . ((:tools . ((:list-changed . t)))))))
    (declare (ignore response))
    (when headers
      (setf (session-id this) (gethash "mcp-session-id" headers)))))

(defmethod get-tools ((this mcp))
  (let* ((raw-alist (call-mcp this "tools/list"))
         (result-alist (alexandria:assoc-value raw-alist :result))
         (tools-alist (alexandria:assoc-value result-alist :tools))
         (tools))

    (dolist (tool-alist tools-alist tools)
      (let* ((schema-alist (alexandria:assoc-value tool-alist :input-schema))
             (tool (make-instance 'tool:tool
                                  :name (alexandria:assoc-value tool-alist :name)
                                  :description (alexandria:assoc-value tool-alist :description)
                                  :properties (alexandria:assoc-value schema-alist :properties)
                                  :required (alexandria:assoc-value schema-alist :required))))
        (push tool tools)))))

(defmethod tool-execute ((this mcp) tool args)
  (let* ((params `((:name . ,(tool:name tool))
                   (:arguments . ,args)))
         (raw-alist (call-mcp this "tools/call" params))
         (result-alist (alexandria:assoc-value raw-alist :result))
         (contents-alist (alexandria:assoc-value result-alist :content)))

    (dolist (content-alist contents-alist)
      (let* ((text (alexandria:assoc-value content-alist :text)))
        (return text)))))

(defmethod call-mcp ((this mcp) (method string) &optional params &rest options)
  "It is possible to pass HTTP headers for this one call by giving an alist as :headers keyword argument."
  (destructuring-bind (&key
                         (timeout 5000)
                         (headers nil)) options
    (let* ((version "2.0")
           (request-headers
             (append
              (list (cons :content-type "application/json")
                    (cons :accept "application/json, text/event-stream")
                    (cons :authorization (format nil "Bearer ~A" (get-access-token this)))
                    (cons :mcp--method method)
                    (if (session-id this) (cons "mcp-session-id" (session-id this))))
              headers))
           (json (cl-json:encode-json-alist-to-string
                  `((:jsonrpc . ,version)
                    (:id . 1)
                    (:method . ,method)
                    ,(if params `(:params . ,params))))))

      (log:info "MCP request ~A" json)

      (handler-case
       (multiple-value-bind (raw-response status response-headers)
           (dex:post (url this)
                     :content json :headers request-headers
                     :connect-timeout timeout :read-timeout timeout
                     :keep-alive nil
                     :use-connection-pool nil)
         (declare (ignore status))

         (log:info "MCP response ~A" raw-response)

         (alexandria:switch ((gethash "content-type" response-headers) :test #'string-equal)
           ("text/event-stream"
            (dolist (line (cl-ppcre:split "\\r\\n|\\n" raw-response))
              (let* ((data-prefix "data:"))
               (when (serapeum:string-prefix-p data-prefix line)
                 (let ((alist (cl-json:decode-json-from-string (subseq line (length data-prefix)))))
                   (return (values alist response-headers)))))))

           (t
            (let ((alist (cl-json:decode-json-from-string raw-response)))
              (values alist response-headers)))))
        (dex:http-request-unauthorized (e)
          (log:info "MCP not authorized ~A" e)
          (authenticate-mcp this (dex:response-headers e)))
        (dex:http-request-failed (e)
          (log:info "MCP returned error ~A" e))))))

(defun authenticate-mcp (this response-headers)
  (let* ((www-auth (gethash "www-authenticate" response-headers)))
    (cl-ppcre:do-register-groups (raw-metadata-url) ("Bearer resource_metadata=\"(.*?)\"" www-auth)
      (log:info "got resource_metadata url: ~A" raw-metadata-url)
      (multiple-value-bind (auth-server-host reg-endpoint code-challenge-method token-endpoint)
          (get-server-metadata raw-metadata-url)

        (when (gethash auth-server-host *oauth-providers*)
          (return (gethash auth-server-host *oauth-providers*)))

        (multiple-value-bind (verifier challenge) (generate-pkce)

          (let* ((client-info (register-client reg-endpoint))
                 (tmp (run-local-server this auth-server-host token-endpoint verifier client-info))
                 (auth (authorize auth-server-host code-challenge-method challenge client-info)))


            )))
      ))
  )

(defun get-server-metadata (raw-metadata-url)
  (let* ((metadata-url (cl-ppcre:regex-replace "/mcp$" raw-metadata-url ""))
         (raw (dex:get metadata-url))
         (alist (cl-json:decode-json-from-string raw))
         (auth-server-host (alexandria:assoc-value alist :resource))
         (auth-server-meta-raw
           (dex:get (format nil "~A.well-known/oauth-authorization-server" auth-server-host)))
         (auth-server-meta-alist (cl-json:decode-json-from-string auth-server-meta-raw))
         (issuer
           (alexandria:assoc-value auth-server-meta-alist :issuer))
         (code-challenge-methods
           (alexandria:assoc-value auth-server-meta-alist :code--challenge--methods--supported))
         (reg-endpoint
           (alexandria:assoc-value auth-server-meta-alist :registration--endpoint))
         (token-endpoint
           (alexandria:assoc-value auth-server-meta-alist :token--endpoint)))

    (unless (string-equal issuer auth-server-host)
      (error 'authorization-server-issuer-mismatch))

    (unless code-challenge-methods
      (error 'missing-code-challenge-methods-supported))

    (values auth-server-host
            reg-endpoint
            (first code-challenge-methods)
            token-endpoint)))

(defun register-client (url)
  (let* ((full-url (format nil "~A" url))
         (body
           (cl-json:encode-json-alist-to-string
            `((:client--name . "MCPClient")
              (:redirect--uris "http://localhost:5000/callback")
              (:grant--types "authorization_code" "refresh_token")
              (:response--types "code")
              (:token--endpoint--auth--method . "none")
              (:application--type . "native")))))

    (let* ((response (dex:post full-url :content body))
           (alist (cl-json:decode-json-from-string response)))
      (log:info "Registration response: ~A" alist)
      alist)))

(defun authorize (url code-challenge-method challenge client-info)
  (let* ((client-id (cdr (assoc :client--id client-info)))
         (response-type (first (alexandria:assoc-value client-info :response--types)))
         (scope (cdr (assoc :scope client-info)))
         (redirect-uri (cadr (assoc :redirect--uris client-info)))
         (query-path
           (quri:url-encode-params
            `(("response_type" . ,response-type)
              ("client_id" . ,client-id)
              ("scope" . ,scope)
              ("state" . "random_state")
              ("redirect_uri" . ,redirect-uri)
              ("code_challenge_method" . ,code-challenge-method)
              ("code_challenge" . ,challenge))))

         (raw-url (format nil "~Aauthorize?~A" url query-path))
         (full-url (escape-ands raw-url)))

    (log:info "Opening url in browser: ~A" full-url)
    (uiop:run-program (format nil "xdg-open ~A" full-url))))

(defun escape-ands (raw-url)
  (cl-ppcre:regex-replace-all "&" raw-url "\\\\&"))

(defun generate-pkce ()
  "Return CODE-VERIFIER and CODE-CHALLENGE."
  (let* ((verifier (base64url-encode (ironclad:random-data 32)))
         (challenge (generate-code-challenge verifier)))
    (values verifier challenge)))

(defun generate-code-challenge (verifier)
  "Generate an OAuth2 PKCE S256 code challenge."
  (let* ((bytes
           (ironclad:ascii-string-to-byte-array verifier))
         (hash
           (ironclad:digest-sequence :sha256 bytes)))
    (base64url-encode hash)))

(defun base64url-encode (octets)
  (jose/base64:base64url-encode octets))

(defun run-local-server (this auth-server-host token-endpoint verifier client-info)
  (setf (web-server this)
   (clack:clackup
    (lambda (env)
      (handle-request this auth-server-host token-endpoint verifier client-info env)))))

(defun stop-local-server (this)
  (when (web-server this)
    (log:info "Stopping local web-server")
    (clack:stop (web-server this))))

(defun handle-request (this auth-server-host token-endpoint verifier client-info env)
  (log:info "Handing request ~A" env)
  (let* ((path-info (getf env :path-info))
         (query-string (getf env :query-string)))
    (cond ((string-equal "/callback" path-info)
           (let* ((params (quri:url-decode-params query-string))
                  (code (alexandria:assoc-value params "code" :test #'string-equal))
                  (issuer (alexandria:assoc-value params "iss" :test #'string-equal)))
             (log:info "params ~A" params)

             (stop-local-server this)

             (let ((response (obtain-token auth-server-host token-endpoint code issuer verifier client-info)))

               (setf (gethash issuer *oauth-providers*) response)))))

    `(200 (:content-type "text/plain") ("Success."))))

(defun obtain-token (auth-server-host token-endpoint code issuer verifier client-info)
  (let* ((client-id (cdr (assoc :client--id client-info)))
         (scope (cdr (assoc :scope client-info)))
         (redirect-uri (first (alexandria:assoc-value client-info :redirect--uris)))

         (query-path
           (quri:url-encode-params
            `(("grant_type" . "authorization_code")
              ("code" . ,code)
              ("redirect_uri" . ,redirect-uri)
              ("client_id" . ,client-id)
              ("code_verifier" . ,verifier)
              ("scope" . ,scope)
              ("resource" . ,issuer)))))

    (log:info "Sending POST ~A ~A" token-endpoint query-path)
    (let* ((response (dex:post token-endpoint
                               :headers `(("content-type" . "application/x-www-form-urlencoded"))
                               :content
                               query-path)))

      (log:info "Response ~A" response)
      (cl-json:decode-json-from-string response))))
