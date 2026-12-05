;;;; MAP-RESPONSE on Clack streaming responses (clack.lisp, D7).

(in-package #:middleware-backend-clack/tests)

(defun %add-x (response)
  "The transformation under test: adds :X \"y\" to a Clack-style list."
  (destructuring-bind (status headers &rest rest) response
    (list* status (append headers (list :x "y")) rest)))

(defun %shape (id)
  "A response of shape ID whose immediate form is (200 (:a \"1\") …)."
  (ecase id
    (:streaming-writer (streaming-app-response (list 200 (list :a "1")) "b1" "b2"))
    (:streaming-full (lambda (responder)
                       (funcall responder (list 200 (list :a "1") (list "body")))))))

(defun %realize (response)
  "→ (values head chunks): RESPONSE as a server would end up sending it."
  (typecase response
    (function (multiple-value-bind (head chunks) (run-streaming response)
                (values head chunks)))
    (t (values response nil))))

(deftest-parametrize map-response-shapes
    ((shape expected-head expected-chunks)
     :ids ("streaming-writer" "streaming-full")
     (:streaming-writer '(200 (:a "1" :x "y")) '("b1" "b2"))
     (:streaming-full '(200 (:a "1" :x "y") ("body")) '()))
  (multiple-value-bind (head chunks) (%realize (map-response (%shape shape) #'%add-x))
    (ok (equal expected-head head))
    (ok (equal expected-chunks chunks))))

(deftest map-response-streaming-is-lazy
  (let* ((body-runs 0) (calls 0)
         (original (lambda (responder)
                     (incf body-runs)
                     (funcall (funcall responder (list 200 '())) "chunk" :close t)))
         (mapped (map-response original (lambda (head) (incf calls) (%add-x head)))))
    (ok (functionp mapped))
    (ok (not (eq original mapped)) "a new streaming function")
    (ok (= 0 body-runs) "the body has not run")
    (ok (= 0 calls) "FUNCTION has not been called")
    (multiple-value-bind (head chunks closed) (run-streaming mapped)
      (ok (equal '(200 (:x "y")) head))
      (ok (equal '("chunk") chunks) "chunks are not passed to FUNCTION")
      (ok closed)
      (ok (= 1 body-runs))
      (ok (= 1 calls)))))

(deftest map-response-streaming-returns-the-writer
  (let* ((the-writer (lambda (data &key start end close)
                       (declare (ignore data start end close))))
         (got-from-responder :unset)
         (mapped (map-response (lambda (responder)
                                 (setf got-from-responder (funcall responder (list 200 '()))))
                               #'identity)))
    (funcall mapped (lambda (head) (declare (ignore head)) the-writer))
    (ok (eq the-writer got-from-responder)
        "the app gets the server's writer unchanged")))

(deftest map-response-composes
  (let ((mapped (map-response (map-response (%shape :streaming-writer) #'%add-x)
                              (lambda (head)
                                (destructuring-bind (status headers &rest rest) head
                                  (list* (1+ status) headers rest))))))
    (ok (equal '(201 (:a "1" :x "y")) (%realize mapped))
        "the inner mapping applies first")))
