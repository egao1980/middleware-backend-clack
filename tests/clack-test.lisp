;;;; middleware-backend-clack: the Clack bridge (clack.lisp).

(in-package #:middleware-backend-clack/tests)

(defun %env (&rest overrides)
  "A Clack env for GET /hello, with OVERRIDES in front."
  (append overrides
          (list :request-method :get
                :script-name ""
                :path-info "/hello"
                :query-string "a=1"
                :server-name "localhost"
                :server-port 8080
                :remote-addr "127.0.0.1"
                :headers (make-hash-table :test 'equal))))

(defun %recording-app (box response)
  "A Clack app that stores its env in (car BOX) and answers RESPONSE."
  (lambda (env)
    (setf (car box) env)
    response))

(deftest clack-request-holds-the-env
  (let* ((env (%env))
         (request (make-instance 'clack-request :env env)))
    (ok (typep request 'request))
    (ok (eq env (clack-request-env request)))
    (setf (request-property request :session) :s)
    (ok (eq :s (request-property request :session)))
    (ok (null (getf (clack-request-env request) :session))
        "properties are not env keys")))

(deftest clack-handler-calls-the-app-with-the-env
  (let* ((box (list nil))
         (response (list 200 (list :content-type "text/plain") (list "hi")))
         (handler (make-instance 'clack-handler :app (%recording-app box response)))
         (env (%env))
         (request (make-instance 'clack-request :env env)))
    (ok (eq response (handle handler request)) "the app's response, unchanged")
    (let ((seen (car box)))
      (ok (eq request (getf seen :middleware.request)))
      (ok (eq request (env-request seen)))
      (loop for (key value) on env by #'cddr
            do (ok (eq value (getf seen key)) (format nil "env key ~S" key))))))

(deftest clack-handler-requires-app-and-a-clack-request
  (ok (equal '(200 () ())
             (handle (make-instance 'clack-handler :app (constantly '(200 () ())))
                     (make-instance 'clack-request :env (%env)))))
  (ok (signals (make-instance 'clack-handler) 'error))
  (ok (signals (handle (make-instance 'clack-handler :app (constantly '(200 () ())))
                       (make-instance 'request))
               'error)))

(deftest env-request-without-a-request
  (ok (null (env-request (%env)))))

(deftest clack-app-is-a-clack-app
  (let* ((box (list nil))
         (response (list 200 (list :content-type "text/plain") (list "hi")))
         (app (clack-app (make-instance 'clack-handler :app (%recording-app box response))))
         (env (%env)))
    (ok (functionp app))
    (ok (eq response (funcall app env)))
    (let ((request (env-request (car box))))
      (ok (typep request 'clack-request))
      (ok (eq env (clack-request-env request)) "a fresh request around the server's env"))
    (funcall app (%env))
    (ok (not (eq env (clack-request-env (env-request (car box))))) "one request per call")))

(defclass my-clack-request (clack-request) ())

(deftest clack-app-request-class
  (let* ((box (list nil))
         (app (clack-app (make-instance 'clack-handler :app (%recording-app box '(204 () ())))
                         :request-class 'my-clack-request)))
    (funcall app (%env))
    (ok (typep (env-request (car box)) 'my-clack-request))))

(deftest clack-app-over-a-function-handler
  (let ((app (clack-app (lambda (request)
                          (list 200 '() (list (getf (clack-request-env request) :path-info)))))))
    (ok (equal '(200 () ("/hello")) (funcall app (%env))))))

;;; A layer that rewrites the env installs a new plist.
(defclass m-strip-prefix (handler) ())

(defmethod prepare-request ((handler m-strip-prefix) (request clack-request))
  (let* ((env (clack-request-env request))
         (path (getf env :path-info)))
    (when (and (stringp path) (eql 0 (search "/api" path)))
      (setf (clack-request-env request)
            (list* :path-info (subseq path 4) :script-name "/api" env))))
  (call-next-method))

(deftest env-rewrite-by-a-layer
  (let* ((box (list nil))
         (app (clack-app (make-handler '(m-strip-prefix clack-handler)
                                       :app (%recording-app box '(200 () ())))))
         (env (%env :path-info "/api/items")))
    (funcall app env)
    (ok (equal "/items" (getf (car box) :path-info)))
    (ok (equal "/api" (getf (car box) :script-name)))
    (ok (equal "/api/items" (getf env :path-info)) "the server's env is not modified")))

(deftest inner-app-reads-request-properties
  (let* ((app (clack-app
               (make-handler '(m-context clack-handler)
                             :app (lambda (env)
                                    (let ((request (env-request env)))
                                      (list 200 '()
                                            (list (princ-to-string
                                                   (request-property request :from-outer)))))))))
         (*observed* '()))
    (ok (equal '(200 () ("OUTER-VALUE")) (funcall app (%env))))))

