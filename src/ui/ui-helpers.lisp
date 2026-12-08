(defpackage :agent-code/src/ui/ui-helpers
  (:use :cl)
  (:nicknames :ui-helpers)
  (:import-from :agent-code/src/conditions
                #:llm-request #:llm-response
                #:tool-call #:tool-response)
  (:export #:escape-html
           #:format-condition-short))

(in-package :agent-code/src/ui/ui-helpers)

(defun escape-html (text)
  (let ((str (if text (princ-to-string text) "")))
    (setf str (cl-ppcre:regex-replace-all "&" str "&amp;"))
    (setf str (cl-ppcre:regex-replace-all "<" str "&lt;"))
    (setf str (cl-ppcre:regex-replace-all ">" str "&gt;"))
    (setf str (cl-ppcre:regex-replace-all "\"" str "&quot;"))
    str))

(defun format-condition-short (c request-id)
  "Format a condition into HTML with fork button."
  (let ((fork-btn (format nil "<button class=\"fork-button\" data-request-id=\"~A\">Fork here</button>" (or request-id ""))))
    (cond
      ((typep c 'llm-request)
       (format nil "▶ Request [~A] ~A"
               (ignore-errors (slot-value c 'conditions::model))
               fork-btn))
      ((typep c 'llm-response)
       (let ((total (ignore-errors (slot-value c 'conditions::total-tokens)))
             (in (ignore-errors (slot-value c 'conditions::input-tokens)))
             (out (ignore-errors (slot-value c 'conditions::output-tokens))))
         (format nil "◀ Response~@[ (in:~A out:~A total:~A)~] ~A"
                 in out total fork-btn)))
      ((typep c 'tool-call)
       (format nil "⚡ Tool: ~A<details class=\"condition-details\"><summary>⤷args</summary><div class=\"condition-details-content\">~A</div></details> ~A"
               (ignore-errors (slot-value c 'conditions::name))
               (escape-html (ignore-errors (slot-value c 'conditions::args)))
               fork-btn))
      ((typep c 'tool-response)
       (format nil "✔ Tool: ~A<details class=\"condition-details\"><summary>⤷result</summary><div class=\"condition-details-content\">~A</div></details> ~A"
               (ignore-errors (slot-value c 'conditions::name))
               (escape-html (ignore-errors (slot-value c 'conditions::result)))
               fork-btn))
      (t
       (format nil "● ~A ~A"
               (ignore-errors (slot-value c 'conditions::text))
               fork-btn)))))