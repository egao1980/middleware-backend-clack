;;;; Test support: a fake Clack responder and the M-CONTEXT layer (from middleware-protocol 0.2.0 tests/support.lisp and tests/request-test.lisp).

(in-package #:middleware-backend-clack/tests)

;;; A fake Clack server side

(defun run-streaming (response)
  "Call the Clack streaming RESPONSE like a server would.
→ (values head chunks closed writer): the list given to the responder, the body
chunks written through the writer, whether the writer was closed, and the writer
the responder returned (NIL when the head carried a body)."
  (let ((head nil) (chunks '()) (closed nil) (writer nil))
    (funcall response
             (lambda (list)
               (setf head list)
               (if (cddr list)
                   nil
                   (setf writer
                         (lambda (data &key start end close)
                           (declare (ignore start end))
                           (push data chunks)
                           (when close (setf closed t))
                           nil)))))
    (values head (reverse chunks) closed writer)))

(defun streaming-app-response (head &rest chunks)
  "A Clack streaming response that sends HEAD (status headers) then CHUNKS."
  (lambda (responder)
    (let ((writer (funcall responder head)))
      (loop for (chunk . more) on chunks
            do (funcall writer chunk :close (null more))))))

;;; Visibility: M-CONTEXT sets :FROM-OUTER before the primary and records what
;;; the inner layers left in :FROM-INNER when the response is finished.
(defvar *observed* nil)

(defclass m-context (handler) ())

(defmethod prepare-request ((handler m-context) (request request))
  (setf (request-property request :from-outer) :outer-value)
  (call-next-method))

(defmethod finish-response ((handler m-context) (request request) response)
  (push (request-property request :from-inner :absent) *observed*)
  (call-next-method))

