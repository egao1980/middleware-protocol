;;;; Conditions (CLHS 9).
;;;;
;;;; MIDDLEWARE-ERROR (ERROR) is the root of the protocol's own conditions.
;;;; Conditions signalled by handlers and middleware are NOT wrapped in it:
;;;; an inner condition reaches outer layers and the caller of HANDLE as the
;;;; same object (errors.lisp).
;;;;
;;;; INVALID-MIXINS (MIDDLEWARE-ERROR): HANDLER-CLASS / MAKE-HANDLER were given a
;;;; mixin list they cannot build a class from (compose.lisp). Slots: MIXINS (the
;;;; list as given), REASON (a string saying which rule it breaks). The report
;;;; names both, with *PRINT-CIRCLE* bound, so a circular list prints. Restart:
;;;; USE-VALUE with a replacement mixin list (compose.lisp).
;;;;
;;;; DECLINE-UNAVAILABLE (CONTROL-ERROR): DECLINE was called with no DECLINE
;;;; restart active (errors.lisp). Slot CONDITION: the condition DECLINE was
;;;; given, or NIL. The report says so.
;;;;
;;;; The restart DECLINE belongs to ERROR-HANDLER (errors.lisp).

(in-package #:middleware-protocol)

(define-condition middleware-error (error)
  ()
  (:documentation "Root of the conditions middleware-protocol itself signals."))

(define-condition invalid-mixins (middleware-error)
  ((mixins :initarg :mixins :initform nil :reader invalid-mixins-mixins)
   (reason :initarg :reason :initform "" :reader invalid-mixins-reason))
  (:report (lambda (condition stream)
             ;; MIXINS may be circular: that is one of the reasons.
             (let ((*print-circle* t))
               (format stream "Cannot build a handler class from the mixins ~S: ~A"
                       (invalid-mixins-mixins condition)
                       (invalid-mixins-reason condition)))))
  (:documentation "HANDLER-CLASS or MAKE-HANDLER got a mixin list they cannot build a class from."))

(define-condition decline-unavailable (control-error)
  ((condition :initarg :condition :initform nil :reader decline-unavailable-condition))
  (:report (lambda (condition stream)
             (format stream "DECLINE was called~@[ for ~S~] with no DECLINE restart active: ~
                             only HANDLE-ERROR, inside an ERROR-HANDLER, can decline."
                     (decline-unavailable-condition condition))))
  (:documentation "DECLINE was called with no DECLINE restart active."))
