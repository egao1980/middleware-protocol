;;;; Test support: a trace of layer events, tracing mixins, request classes
;;;; and test conditions.

(in-package #:middleware-protocol/tests)

;;; Trace

(defvar *trace* nil
  "Events noted by the layers under test, most recent first.")

(defun note (event)
  (push event *trace*)
  event)

(defun call-traced (thunk)
  "→ (values trace result): the events THUNK noted, in order, and its value."
  (let ((*trace* '()))
    (let ((result (funcall thunk)))
      (values (reverse *trace*) result))))

(defmacro traced (&body body)
  `(call-traced (lambda () ,@body)))

;;; Tracing mixins: every method of the protocol notes (EVENT NAME).

(defmacro define-tracing-mixin (name &optional (superclasses '(handler)))
  `(progn
     (defclass ,name ,superclasses ())
     (defmethod handle :around ((handler ,name) request)
       (note (list :enter ',name))
       (multiple-value-prog1 (call-next-method)
         (note (list :exit ',name))))
     (defmethod handle :before ((handler ,name) request)
       (note (list :before ',name)))
     (defmethod handle :after ((handler ,name) request)
       (note (list :after ',name)))
     (defmethod prepare-request ((handler ,name) request)
       (note (list :prepare ',name))
       (call-next-method))
     (defmethod finish-response ((handler ,name) request response)
       (let ((response (call-next-method)))
         (note (list :finish ',name))
         response))))

(define-tracing-mixin m-outer)
(define-tracing-mixin m-middle)
(define-tracing-mixin m-inner)

(defparameter +tracing-mixins+ '(m-outer m-middle m-inner))

(defun tracing-names-in-precedence-order (handler)
  "The tracing mixins of HANDLER's class, in its class precedence list order."
  (remove-if-not (lambda (name) (member name +tracing-mixins+))
                 (mapcar #'class-name
                         (closer-mop:class-precedence-list (class-of handler)))))

(defun events-of (kind trace)
  "The names of the (KIND name) events of TRACE, in order."
  (loop for event in trace
        when (and (consp event) (eq (first event) kind))
          collect (second event)))

(defun primary (response)
  "A terminal function that notes :PRIMARY and answers RESPONSE."
  (lambda (request)
    (declare (ignore request))
    (note :primary)
    response))

;;; Request classes for dispatch

(defclass alpha-request (request) ())
(defclass beta-request (request) ())

;;; Conditions used by the tests

(define-condition test-error (error)
  ((tag :initarg :tag :initform nil :reader test-error-tag)))

(define-condition other-test-error (error) ())
