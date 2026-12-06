;;;; middleware-backend-clack: Clack apps as handlers, handlers as Clack apps.
;;;;
;;;; The Clack app contract (http-server-protocol's): an app is
;;;; (lambda (env) → response). ENV is a property list with the normative Clack
;;;; keys (:REQUEST-METHOD :SCRIPT-NAME :PATH-INFO :QUERY-STRING :HEADERS
;;;; :RAW-BODY :REMOTE-ADDR …). A response is either immediate,
;;;; (status headers body) with HEADERS a property list, or a streaming
;;;; function (lambda (responder) …) that calls RESPONDER with (status headers)
;;;; to get a writer (writer data &key start end close), or with
;;;; (status headers body). This adapter depends on no Clack system: the
;;;; contract is plain data and functions.
;;;;
;;;; CLACK-REQUEST (subclass of REQUEST)
;;;;   Initarg :ENV, accessor CLACK-REQUEST-ENV. The env stays normative:
;;;;   middleware reads its keys, and a layer that changes the env installs a new
;;;;   property list with (setf clack-request-env) instead of modifying the one
;;;;   it got. The property bag (request.lisp) is separate from the env.
;;;;
;;;; CLACK-HANDLER (a terminal, subclass of HANDLER)
;;;;   Initarg :APP (a Clack app, any function designator, including one built
;;;;   with Lack), required: MAKE-INSTANCE without it signals an ERROR. Accessor
;;;;   CLACK-HANDLER-APP. Its primary method on HANDLE, for a CLACK-REQUEST, calls
;;;;   the app with
;;;;     (list* :middleware.request request (clack-request-env request))
;;;;   and returns the app's response unchanged (EQ): a list or a streaming
;;;;   function. Handling a request that is not a CLACK-REQUEST signals an ERROR
;;;;   (no applicable method).
;;;;
;;;; ENV-REQUEST env → request or NIL
;;;;   The request under :MIDDLEWARE.REQUEST in ENV, so a Clack app inside a
;;;;   CLACK-HANDLER reaches the request's properties (a session, the client
;;;;   address).
;;;;
;;;; CLACK-APP handler &key (request-class 'clack-request) → Clack app
;;;;   (lambda (env) (handle handler (make-instance request-class :env env))):
;;;;   a fresh request per call, and the response goes back to the server as
;;;;   HANDLE returned it. HANDLER may be any handler (a FUNCTION gets the
;;;;   CLACK-REQUEST). REQUEST-CLASS names CLACK-REQUEST or a subclass.
;;;;
;;;; MAP-RESPONSE on FUNCTION: the Clack streaming response.
;;;;   With this system loaded a FUNCTION response is a Clack streaming response;
;;;;   no other adapter may claim FUNCTION. The result is a new streaming
;;;;   function: when the server calls it with RESPONDER, it calls RESPONSE with
;;;;   a responder of its own that passes the list it gets ((status headers) or
;;;;   (status headers body)) through FUNCTION, gives FUNCTION's value to
;;;;   RESPONDER, and returns RESPONDER's value (the writer) unchanged. Nothing
;;;;   runs before the server calls it. Body chunks written through the writer
;;;;   are not passed to FUNCTION.
;;;;
;;;; MAP-RESPONSE-ERRORS on FUNCTION: the error path of a Clack streaming
;;;; response (0.2.0, middleware-protocol 0.4.0 M2).
;;;;   The result is a new streaming function. When the server calls it with
;;;;   RESPONDER, it calls RESPONSE with a responder of its own, inside a
;;;;   HANDLER-BIND on CONDITION. Until that responder is called (the head is
;;;;   not sent), each condition goes to FUNCTION before unwinding; when
;;;;   FUNCTION handles it, the stack unwinds to this streaming function and
;;;;   the replacement goes to RESPONDER instead:
;;;;     - a FUNCTION (a streaming response) is called with RESPONDER;
;;;;     - a (status headers) list is sent as (status headers ()), with no body;
;;;;     - anything else (a (status headers body) list) is given to RESPONDER.
;;;;   Conditions the replacement signals are not passed to FUNCTION. Once the
;;;;   head is sent (the responder was called, also when the server's responder
;;;;   then signals), FUNCTION is not called: conditions go on to the server.

(in-package #:middleware-backend-clack)

(defclass clack-request (request)
  ((%clack-env :initarg :env :initform nil :accessor clack-request-env))
  (:documentation "A request holding a Clack env (file header)."))

(defclass clack-handler (handler)
  ((%clack-app :initarg :app
               :initform (error "CLACK-HANDLER needs :APP")
               :accessor clack-handler-app))
  (:documentation "Terminal handler calling a Clack app (file header)."))

(defmethod handle ((handler clack-handler) (request clack-request))
  "The terminal: the app's response to the request's env, with the request under
:MIDDLEWARE.REQUEST (file header)."
  (funcall (clack-handler-app handler)
           (list* :middleware.request request (clack-request-env request))))

(defun env-request (env)
  "The request stored under :MIDDLEWARE.REQUEST in ENV, or NIL."
  (getf env :middleware.request))

(defun clack-app (handler &key (request-class 'clack-request))
  "A Clack app that handles each env with HANDLER (file header)."
  ;; Checked, not resolved: a class defined after this call still works by name.
  (check-type request-class (or symbol class))
  (lambda (env)
    (handle handler (make-instance request-class :env env))))

(defmethod map-response ((response function) transform)
  "A Clack streaming response whose head goes through TRANSFORM (file header)."
  (lambda (responder)
    (funcall response
             (lambda (head)
               ;; RESPONDER's value (the writer) goes back to the app unchanged.
               (funcall responder (funcall transform head))))))

(defun %send-replacement (replacement responder)
  "Give REPLACEMENT, an error-handler response, to the server's RESPONDER (file
header)."
  (typecase replacement
    (function (funcall replacement responder))
    (t (funcall responder
                (if (and (consp replacement) (consp (cdr replacement)) (null (cddr replacement)))
                    (list (first replacement) (second replacement) '())
                    replacement)))))

(defmethod map-response-errors ((response function) function)
  "A Clack streaming response whose conditions before its head go to FUNCTION (file
header)."
  (lambda (responder)
    (let ((head-sent nil))
      (multiple-value-bind (replacement replaced-p)
          (block produced
            (handler-bind
                ((condition
                   (lambda (condition)
                     (unless head-sent
                       (multiple-value-bind (replacement handled-p) (funcall function condition)
                         (when handled-p
                           (return-from produced (values replacement t))))))))
              (values (funcall response
                               (lambda (head)
                                 (setf head-sent t)
                                 (funcall responder head)))
                      nil)))
        ;; Outside the HANDLER-BIND: the replacement's conditions are its own.
        (if replaced-p
            (%send-replacement replacement responder)
            replacement)))))
