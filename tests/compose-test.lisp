;;;; Run-time composition: HANDLER-CLASS, MAKE-HANDLER (compose.lisp, D3, D4).

(in-package #:middleware-protocol/tests)

(deftest handler-class-is-cached-per-mixin-list
  (let ((a (handler-class '(m-outer m-inner function-handler)))
        (b (handler-class '(m-outer m-inner function-handler)))
        (c (handler-class (list (find-class 'm-outer) 'm-inner (find-class 'function-handler))))
        (d (handler-class '(m-build-a function-handler))))
    (ok (eq a b) "same list, same class")
    (ok (eq a c) "class objects and symbols designate the same classes")
    (ok (not (eq a d)) "another order is another class")))

(deftest handler-class-direct-superclasses-and-precedence
  (let ((class (handler-class '(m-outer m-inner function-handler))))
    (ok (typep class 'standard-class))
    (ok (closer-mop:class-finalized-p class))
    (ok (equal '(m-outer m-inner function-handler)
               (mapcar #'class-name (closer-mop:class-direct-superclasses class))))
    (ok (equal '(m-outer m-inner function-handler handler)
               (subseq (mapcar #'class-name (closer-mop:class-precedence-list class)) 1 5)))))

(deftest handler-class-is-anonymous
  (let* ((class (handler-class '(m-middle function-handler)))
         (name (class-name class)))
    (ok (or (null name) (null (symbol-package name)))
        "its name is NIL or an uninterned symbol")))

(deftest make-handler-instance-and-initargs
  (let* ((report (lambda (request response seconds)
                   (declare (ignore request response seconds))))
         (handler (make-handler '(timing-handler error-handler function-handler)
                                :function #'identity
                                :timing-report report
                                :error-type 'test-error)))
    (ok (eq (class-of handler) (handler-class '(timing-handler error-handler function-handler))))
    (ok (typep handler 'timing-handler))
    (ok (typep handler 'error-handler))
    (ok (typep handler 'function-handler))
    (ok (typep handler 'handler))
    (ok (eq report (timing-handler-report handler)))
    (ok (eq 'test-error (error-handler-type handler)))
    (ok (eq #'identity (handler-function handler)))
    (ok (eq :x (handle handler :x)))))

(deftest make-handler-rejects-unknown-initargs
  (ok (typep (make-handler '(function-handler) :function #'identity) 'function-handler))
  (ok (signals (make-handler '(function-handler) :function #'identity :no-such-initarg 1)
               'error)))

;;; A mixin used by no other test, so its class is built here first.
(defclass m-fresh (handler) ())

(defmethod handle :around ((handler m-fresh) request)
  (list :fresh (call-next-method)))

(deftest make-handler-adds-no-methods
  (let ((before (mapcar (lambda (gf) (length (closer-mop:generic-function-methods gf)))
                        (list #'handle #'prepare-request #'finish-response #'map-response))))
    (let ((handler (make-handler '(m-fresh m-outer function-handler) :function (constantly :base))))
      (ok (equal '(:fresh :base) (let ((*trace* nil)) (handle handler :r)))))
    (ok (equal before
               (mapcar (lambda (gf) (length (closer-mop:generic-function-methods gf)))
                       (list #'handle #'prepare-request #'finish-response #'map-response))))))

(deftest-parametrize invalid-mixins-signalled
    ((mixins) :ids ("empty" "not-a-list" "improper" "unknown-name" "not-a-designator" "duplicate"
                    "duplicate-class-and-symbol")
     ('())
     ('m-outer)
     ('(m-outer . function-handler))
     ('(m-outer %no-such-class% function-handler))
     ('(m-outer 42 function-handler))
     ('(m-outer m-outer function-handler))
     (:class-and-symbol))
  (let ((mixins (if (eq mixins :class-and-symbol)
                    (list (find-class 'm-outer) 'm-outer 'function-handler)
                    mixins)))
    (ok (signals (handler-class mixins) 'invalid-mixins))
    (ok (signals (make-handler mixins :function #'identity) 'invalid-mixins))
    (let ((condition (handler-case (handler-class mixins)
                       (invalid-mixins (c) c))))
      (ok (eq mixins (invalid-mixins-mixins condition)))
      (ok (stringp (invalid-mixins-reason condition)))
      (ok (plusp (length (invalid-mixins-reason condition)))))))

(deftest inconsistent-precedence-signals-and-caches-nothing
  (ok (typep (handler-class '(m-outer handler)) 'class)
      "a subclass before its superclass is a consistent order")
  (ok (signals (handler-class '(handler m-outer)) 'error))
  (ok (signals (handler-class '(handler m-outer)) 'error) "the second call signals again"))

;;; Another mixin of its own, so the concurrent calls race on a new list.
(defclass m-concurrent (handler) ())

(deftest handler-class-is-thread-safe
  (let* ((mixins '(m-concurrent m-inner function-handler))
         ;; A worker returns its condition instead of dying with it: an
         ;; unhandled error in a thread would end the whole test process.
         (threads (loop repeat 8
                        collect (bt2:make-thread (lambda ()
                                                   (handler-case (handler-class mixins)
                                                     (error (c) c)))
                                                 :name "handler-class race")))
         (classes (mapcar #'bt2:join-thread threads)))
    (ok (every (lambda (class) (typep class 'class)) classes))
    (ok (every (lambda (class) (eq class (first classes))) classes))
    (ok (eq (first classes) (handler-class mixins)))))

(defclass m-redefined (handler) ())

(deftest methods-added-to-a-mixin-reach-existing-handlers
  (let ((handler (make-handler '(m-redefined function-handler) :function (constantly :base))))
    (ok (eq :base (handle handler :r)))
    (let ((method (defmethod handle :around ((handler m-redefined) request)
                    (list :redefined (call-next-method)))))
      (unwind-protect
           (ok (equal '(:redefined :base) (handle handler :r))
               "a method added to the mixin later applies to existing handlers")
        (remove-method #'handle method)))
    (ok (eq :base (handle handler :r)))))

(defclass m-reslotted (handler) ())

(deftest redefining-a-mixin-keeps-the-cached-class
  (let* ((class (handler-class '(m-reslotted function-handler)))
         (handler (make-instance class :function (constantly :base))))
    (eval '(defclass m-reslotted (handler)
            ((extra :initform :added))))
    (unwind-protect
         (progn
           (ok (eq class (handler-class '(m-reslotted function-handler)))
               "the cached class is still the one for this list")
           (ok (eq :added (slot-value handler 'extra))
               "the redefinition reached the cached class and its instances")
           (ok (eq :base (handle handler :r))))
      (eval '(defclass m-reslotted (handler) ())))))

(deftest combined-mixins-keep-their-own-slots
  ;; D4: slot names are symbols of the mixin's package, never shared, so the
  ;; slots of two mixins in one class do not merge.
  (let* ((terminal (lambda (request) (list :terminal request)))
         (on-error (lambda (request condition) (declare (ignore request condition)) :mapped))
         (report (lambda (request response seconds) (declare (ignore request response seconds))))
         (clock (constantly 0))
         (handler (make-handler '(timing-handler error-handler function-handler)
                                :function terminal
                                :error-function on-error
                                :error-type 'test-error
                                :timing-report report
                                :timing-clock clock)))
    (ok (eq terminal (handler-function handler)))
    (ok (eq on-error (error-handler-function handler)))
    (ok (eq 'test-error (error-handler-type handler)))
    (ok (eq report (timing-handler-report handler)))
    (ok (eq clock (timing-handler-clock handler)))
    (ok (equal '(:terminal :r) (handle handler :r)))
    (ok (= (length (closer-mop:class-slots (class-of handler)))
           (+ (length (closer-mop:class-slots (find-class 'timing-handler)))
              (length (closer-mop:class-slots (find-class 'error-handler)))
              (length (closer-mop:class-slots (find-class 'function-handler)))))
        "no two mixins share a slot")))

;;; USE-VALUE on INVALID-MIXINS (CLHS 9 style): retry with a replacement list.

(defun %with-replacement (replacement thunk)
  "Call THUNK, answering each INVALID-MIXINS with USE-VALUE REPLACEMENT.
→ (values result conditions-seen)."
  (let ((seen '()))
    (values (handler-bind ((invalid-mixins
                             (lambda (c)
                               (push c seen)
                               (ok (find-restart 'use-value c))
                               (use-value replacement c))))
              (funcall thunk))
            (nreverse seen))))

(deftest handler-class-use-value-retries
  (multiple-value-bind (class seen)
      (%with-replacement '(m-outer function-handler)
                         (lambda () (handler-class '(m-outer %no-such-class% function-handler))))
    (ok (eq class (handler-class '(m-outer function-handler))) "the cached class of the replacement")
    (ok (= 1 (length seen)))))

(deftest make-handler-use-value-retries
  (multiple-value-bind (handler seen)
      (%with-replacement '(function-handler)
                         (lambda () (make-handler '(m-outer m-outer function-handler)
                                                  :function (constantly :ok))))
    (ok (typep handler 'function-handler))
    (ok (eq :ok (handle handler :r)))
    (ok (= 1 (length seen)))))

(deftest use-value-replacement-is-checked-again
  ;; A bad replacement signals INVALID-MIXINS again, with its own restart.
  (let ((replacements (list '() '(function-handler))))
    (let ((class (handler-bind ((invalid-mixins
                                  (lambda (c) (use-value (pop replacements) c))))
                   (handler-class 'm-outer))))
      (ok (eq class (handler-class '(function-handler))))
      (ok (null replacements)))))

;;; Mixins of their own, so the lists below are never in the cache yet.
(defclass m-build-a (handler) ())
(defclass m-build-b (handler) ())

(deftest use-value-is-only-for-invalid-mixins
  (handler-bind ((test-error (lambda (c)
                               (ok (null (find-restart 'use-value c))
                                   "no USE-VALUE of HANDLER-CLASS for other errors"))))
    (ok (signals (let ((original (fdefinition 'middleware-protocol::%build-handler-class)))
                   (setf (fdefinition 'middleware-protocol::%build-handler-class)
                         (lambda (classes)
                           (declare (ignore classes))
                           (error 'test-error)))
                   (unwind-protect (handler-class '(m-inner m-outer function-handler))
                     (setf (fdefinition 'middleware-protocol::%build-handler-class) original)))
                 'test-error))))

(deftest build-error-is-signalled-without-the-lock
  ;; A handler that calls HANDLER-CLASS again must not find the cache lock held.
  (let ((original (fdefinition 'middleware-protocol::%build-handler-class))
        (inner nil))
    (handler-class '(m-outer function-handler)) ; cached before the build fails
    (setf (fdefinition 'middleware-protocol::%build-handler-class)
          (lambda (classes)
            (declare (ignore classes))
            (error 'test-error)))
    (unwind-protect
         (handler-case
             (handler-bind ((test-error
                              (lambda (c)
                                (declare (ignore c))
                                (setf inner (handler-class '(m-outer function-handler))))))
               (handler-class '(m-build-b function-handler)))
           (test-error () nil))
      (setf (fdefinition 'middleware-protocol::%build-handler-class) original))
    (ok (eq inner (handler-class '(m-outer function-handler))))
    (ok (typep (handler-class '(m-build-b function-handler)) 'class)
        "nothing was cached: the next call builds the class")))
