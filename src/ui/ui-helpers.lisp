(defpackage :agent-code/src/ui/ui-helpers
  (:use :cl)
  (:nicknames :ui-helpers)
  (:import-from :agent-code/src/conditions)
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

(defun format-condition-short (c)
  "Format a condition into HTML with fork button."
  (cond
    ((typep c 'conditions:llm-request)
     (format nil "▶ Request [~A]"
             (ignore-errors (slot-value c 'conditions::model))))
    ((typep c 'conditions:llm-response)
     (conditions:text c))
    ((typep c 'conditions:llm-response-raw)
     (let ((total (ignore-errors (slot-value c 'conditions::total-tokens)))
           (in (ignore-errors (slot-value c 'conditions::input-tokens)))
           (out (ignore-errors (slot-value c 'conditions::output-tokens)))
           (cost (ignore-errors (slot-value c 'conditions::cost))))
       (format nil "◀ Response~@[ (total:~A in:~A out:~A cost:~A)~]"
               total in out cost)))
    ((typep c 'conditions:tool-call)
     (format nil "⚡ Tool: ~A<details class=\"condition-details\" open><summary>⤷args</summary><div class=\"condition-details-content\">~A</div></details>"
             (ignore-errors (slot-value c 'conditions::name))
             (escape-html (ignore-errors (slot-value c 'conditions::args)))))
    ((typep c 'conditions:tool-response)
     (format nil "✔ Tool: ~A<details class=\"condition-details\"><summary>⤷result</summary><div class=\"condition-details-content\">~A</div></details>"
             (ignore-errors (slot-value c 'conditions::name))
             (escape-html (ignore-errors (slot-value c 'conditions::result)))))
    (t
     (format nil "● ~A"
             (ignore-errors (slot-value c 'conditions::text))))))
