;;;; middleware-backend-clack: the Clack adapter of middleware-protocol.
;;;;
;;;; Moved from middleware-protocol 0.2.0 (system middleware-protocol/clack,
;;;; src/clack.lisp) with no behaviour change.

(defpackage #:middleware-backend-clack
  (:use #:cl #:middleware-protocol)
  (:nicknames #:stack-middleware-clack)
  (:documentation "middleware-protocol adapter for Clack apps (file header of clack.lisp).")
  (:export #:clack-request
           #:clack-request-env
           #:clack-handler
           #:clack-handler-app
           #:env-request
           #:clack-app))
