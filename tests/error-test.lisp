;;;; Errors in Clack streaming responses: MAP-RESPONSE-ERRORS on FUNCTION and
;;;; ERROR-HANDLER (clack.lisp, middleware-protocol 0.4.0 M2).

(in-package #:middleware-backend-clack/tests)

(define-condition body-error (error)
  ((tag :initarg :tag :initform nil :reader body-error-tag)))

(defmacro caught (form)
  "The condition FORM signals (a SERIOUS-CONDITION), or :NONE."
  `(handler-case (progn ,form :none)
     (serious-condition (c) c)))

(defun %env* ()
  (list :request-method :get :path-info "/" :headers (make-hash-table :test 'equal)))

(defun %app-handler (stream &rest initargs)
  "A Clack app over (ERROR-HANDLER CLACK-HANDLER) whose app answers STREAM."
  (clack-app (apply #'make-handler '(error-handler clack-handler)
                    :app (constantly stream)
                    initargs)))

(defun %fails-before-head (condition)
  (lambda (responder)
    (declare (ignore responder))
    (error condition)))

(deftest streaming-error-before-the-head-is-mapped
  (let* ((condition (make-condition 'body-error :tag :early))
         (seen nil)
         (app (%app-handler (%fails-before-head condition)
                            :error-function (lambda (request c)
                                              (setf seen (list request c))
                                              (list 500 '(:content-type "text/plain") '("failed")))))
         (response (funcall app (%env*))))
    (ok (functionp response) "still a streaming response")
    (ok (null seen) "nothing runs before the server calls it")
    (multiple-value-bind (head chunks) (run-streaming response)
      (ok (equal '(500 (:content-type "text/plain") ("failed")) head))
      (ok (null chunks)))
    (ok (typep (first seen) 'clack-request))
    (ok (eq condition (second seen)))))

(deftest streaming-error-after-the-head-propagates
  (let* ((condition (make-condition 'body-error))
         (calls 0)
         (app (%app-handler (lambda (responder)
                              (funcall (funcall responder (list 200 '())) "partial")
                              (error condition))
                            :error-function (lambda (request c)
                                              (declare (ignore request c))
                                              (incf calls)
                                              '(500 () ()))))
         (head nil))
    (ok (eq condition (caught (funcall (funcall app (%env*))
                                       (lambda (h)
                                         (setf head h)
                                         (lambda (data &key start end close)
                                           (declare (ignore data start end close))))))))
    (ok (equal '(200 ()) head) "the head went out unchanged")
    (ok (= 0 calls))))

(deftest-parametrize streaming-replacement-shapes
    ((replacement expected-head expected-chunks)
     :ids ("full" "head-only" "streaming")
     ('(500 () ("x")) '(500 () ("x")) '())
     ('(503 (:retry-after "1")) '(503 (:retry-after "1") ()) '())
     ((streaming-app-response (list 502 '()) "c1" "c2") '(502 ()) '("c1" "c2")))
  (let ((app (%app-handler (%fails-before-head (make-condition 'body-error))
                           :error-function (constantly replacement))))
    (multiple-value-bind (head chunks) (run-streaming (funcall app (%env*)))
      (ok (equal expected-head head))
      (ok (equal expected-chunks chunks)))))

;;; A layer whose head transformation fails: it runs inside the body, before
;;; the head reaches the server.
(defclass m-bad-head (handler) ())

(defmethod handle :around ((handler m-bad-head) request)
  (map-response (call-next-method)
                (lambda (head) (error 'body-error :tag (first head)))))

(deftest streaming-error-in-an-inner-head-transform-is-mapped
  (let* ((app (clack-app (make-handler '(error-handler m-bad-head clack-handler)
                                       :app (constantly (streaming-app-response (list 200 '()) "b"))
                                       :error-function (lambda (request c)
                                                         (declare (ignore request))
                                                         (list 500 '() (list (body-error-tag c))))))))
    (ok (equal '(500 () (200)) (run-streaming (funcall app (%env*)))))))

(deftest streaming-error-without-error-function-propagates
  (let* ((condition (make-condition 'body-error))
         (app (%app-handler (%fails-before-head condition))))
    (ok (eq condition (caught (run-streaming (funcall app (%env*))))))))

(deftest streaming-error-of-another-type-propagates
  (let* ((condition (make-condition 'body-error))
         (app (%app-handler (%fails-before-head condition)
                            :error-type 'type-error
                            :error-function (constantly '(500 () ())))))
    (ok (eq condition (caught (run-streaming (funcall app (%env*))))))))

(deftest streaming-replacement-errors-are-not-mapped-again
  (let* ((second (make-condition 'body-error :tag :second))
         (calls 0)
         (app (%app-handler (%fails-before-head (make-condition 'body-error))
                            :error-function (lambda (request c)
                                              (declare (ignore request c))
                                              (incf calls)
                                              (%fails-before-head second)))))
    (ok (eq second (caught (run-streaming (funcall app (%env*))))))
    (ok (= 1 calls))))

(deftest map-response-errors-streaming-is-lazy
  (let* ((runs 0) (calls 0)
         (mapped (map-response-errors (lambda (responder)
                                        (incf runs)
                                        (funcall responder (list 200 '() '())))
                                      (lambda (c) (incf calls) (values c t)))))
    (ok (functionp mapped))
    (ok (= 0 runs))
    (ok (equal '(200 () ()) (run-streaming mapped)))
    (ok (= 1 runs))
    (ok (= 0 calls))))
