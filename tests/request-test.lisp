;;;; Request properties and a Clack streaming response (request.lisp, D6).

(in-package #:middleware-backend-clack/tests)

(deftest properties-reach-a-deferred-response
  (let* ((*observed* '())
         (handler (make-handler
                   '(m-context function-handler)
                   :function (lambda (request)
                               ;; The body runs later, when the server calls it.
                               (lambda (responder)
                                 (setf (request-property request :from-inner) :set-by-the-body)
                                 (funcall responder (list 200 '() '("body")))))))
         (response (handle handler (make-instance 'request))))
    (ok (functionp response))
    (ok (null *observed*) "nothing finished before the body runs")
    (run-streaming response)
    (ok (equal '(:set-by-the-body) *observed*)
        "FINISH-RESPONSE, run when the head is sent, sees what the body set")))

