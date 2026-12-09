(defsystem "middleware-backend-clack"
  :version "0.2.0"
  :description "middleware-protocol adapter for Clack apps: clack-request over the Clack env, clack-handler, clack-app, Clack streaming responses"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "middleware-protocol" "0.4.0"))
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "clack"))
  :in-order-to ((test-op (test-op "middleware-backend-clack/tests"))))

(defsystem "middleware-backend-clack/tests"
  :depends-on ("middleware-backend-clack"
               "rove")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "clack-test")
               (:file "response-test")
               (:file "request-test")
               (:file "error-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
