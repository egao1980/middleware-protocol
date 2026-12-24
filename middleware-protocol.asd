(defsystem "middleware-protocol"
  :version "0.4.0"
  :description "Abstract handler middleware for any request/response type: one HANDLE generic function, middleware as mixin classes, run-time composition, request property bags, MAP-RESPONSE, ERROR-HANDLER"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("closer-mop" "bordeaux-threads")
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "util")
               (:file "conditions")
               (:file "response")
               (:file "handler")
               (:file "compose")
               (:file "request")
               (:file "errors"))
  :in-order-to ((test-op (test-op "middleware-protocol/tests"))))

(defsystem "middleware-protocol/tests"
  :depends-on ("middleware-protocol"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2")
               "bordeaux-threads"
               "closer-mop")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "conditions-test")
               (:file "handler-test")
               (:file "order-test")
               (:file "compose-test")
               (:file "dispatch-test")
               (:file "request-test")
               (:file "response-test")
               (:file "error-test")
               (:file "deferred-error-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))

(defsystem "middleware-protocol/bench"
  :description "Dispatch benchmark: HANDLE through N mixins against a closure chain (M2)"
  :depends-on ("middleware-protocol")
  :pathname "bench"
  :components ((:file "dispatch"))
  :perform (test-op (o c)
             (symbol-call :middleware-protocol/bench :run)))
