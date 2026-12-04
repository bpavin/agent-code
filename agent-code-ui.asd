(defsystem "agent-code-ui"
  :version "0.0.1"
  :author ""
  :license ""
  :class :package-inferred-system
  :defsystem-depends-on (:asdf-package-system)
  :depends-on (#:agent-code
               #:clog
               "agent-code/src/ui/ui-main")
  :description ""
 ; :in-order-to ((test-op (test-op "agent-code/tests")))
  )
