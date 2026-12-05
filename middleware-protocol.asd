(defsystem "middleware-protocol"
  :version "0.3.0"
  :description "Abstract handler middleware for any request/response type: one HANDLE generic function, middleware as mixin classes, run-time composition, request property bags, MAP-RESPONSE, ERROR-HANDLER"
  :author "egao1980"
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
               "rove"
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
               (:file "error-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
