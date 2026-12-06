;;;; Errors in deferred responses: MAP-RESPONSE-ERRORS and ERROR-HANDLER
;;;; (response.lisp, errors.lisp, M2). The core has no deferred shape, so the
;;;; suite defines one: LATER, a response produced when REALIZE is called. Its
;;;; two methods are the reference for an adapter's shape.

(in-package #:middleware-protocol/tests)

(defstruct (later (:constructor later (thunk)))
  "A deferred response: THUNK, called by REALIZE, produces it."
  (thunk nil :type function))

;;; A deferred shape with no MAP-RESPONSE-ERRORS method: no error path (as
;;; every shape before 0.4.0).
(defstruct (bare-later (:constructor bare-later (thunk)))
  (thunk nil :type function))

(defun realize (response)
  "RESPONSE produced, as a server would: a LATER or BARE-LATER is run (its value
realized in turn), anything else is immediate."
  (typecase response
    (later (realize (funcall (later-thunk response))))
    (bare-later (realize (funcall (bare-later-thunk response))))
    (t response)))

(defmethod map-response ((response later) function)
  (later (lambda () (map-response (realize response) function))))

(defmethod map-response ((response bare-later) function)
  (bare-later (lambda () (map-response (realize response) function))))

(defmethod map-response-errors ((response later) function)
  (later (lambda ()
           (multiple-value-bind (value replaced-p)
               (block produced
                 (handler-bind
                     ((condition
                        (lambda (condition)
                          (multiple-value-bind (replacement handled-p)
                              (funcall function condition)
                            (when handled-p
                              (return-from produced (values replacement t)))))))
                   (values (realize response) nil)))
             ;; The replacement is produced outside the handler: its own
             ;; conditions are not passed to FUNCTION.
             (if replaced-p (realize value) value)))))

(defun %later-signals (condition)
  "A terminal function answering a LATER that signals CONDITION when realized."
  (lambda (request)
    (declare (ignore request))
    (later (lambda () (error condition)))))

(deftest map-response-errors-immediate-is-unchanged
  (let ((calls 0)
        (response (list 200 '() '("x"))))
    (ok (eq response (map-response-errors response (lambda (c) (incf calls) (values c t)))))
    (ok (= 0 calls))))

(deftest deferred-error-is-mapped-when-produced
  (let* ((condition (make-condition 'test-error :tag :later))
         (seen nil)
         (handler (make-handler '(error-handler function-handler)
                                :function (%later-signals condition)
                                :error-function (lambda (request c)
                                                  (setf seen (list request c))
                                                  (list 500 '() '("failed")))))
         (response (handle handler :req)))
    (ok (later-p response) "HANDLE returns a deferred response")
    (ok (null seen) "nothing is mapped before the response is produced")
    (ok (equal '(500 () ("failed")) (realize response)))
    (ok (equal (list :req condition) seen))))

(deftest deferred-error-without-an-error-path-propagates
  ;; The behaviour of 0.3.0 for every deferred shape.
  (let* ((condition (make-condition 'test-error))
         (handler (make-handler '(error-handler function-handler)
                                :function (lambda (request)
                                            (declare (ignore request))
                                            (bare-later (lambda () (error condition))))
                                :error-function (constantly :mapped)))
         (response (handle handler :r)))
    (ok (eq condition (caught (realize response))))))

(deftest deferred-handle-error-runs-before-unwinding
  (let* ((handler (make-handler '(error-handler function-handler)
                                :function (lambda (request)
                                            (declare (ignore request))
                                            (later (lambda ()
                                                     (unwind-protect
                                                          (restart-case (error 'test-error)
                                                            (use-value (value) (list :recovered value)))
                                                       (note :cleanup)))))
                                :error-function (lambda (request c)
                                                  (declare (ignore request))
                                                  (note :handle-error)
                                                  (use-value 42 c)))))
    (multiple-value-bind (trace response) (traced (realize (handle handler :r)))
      (ok (equal '(:recovered 42) response))
      (ok (equal '(:handle-error :cleanup) trace)))))

(deftest-parametrize deferred-error-type-selects-conditions
    ((error-type signalled mapped-p)
     :ids ("matching" "not-matching")
     ('test-error 'test-error t)
     ('test-error 'other-test-error nil))
  (let* ((condition (make-condition signalled))
         (handler (make-handler '(error-handler function-handler)
                                :function (%later-signals condition)
                                :error-type error-type
                                :error-function (constantly :mapped)))
         (response (handle handler :r)))
    (if mapped-p
        (ok (eq :mapped (realize response)))
        (ok (eq condition (caught (realize response)))))))

(deftest deferred-decline-reaches-the-outer-handler
  (let* ((condition (make-condition 'test-error))
         (inner (make-handler '(error-handler function-handler)
                              :function (%later-signals condition)
                              :error-function (lambda (request c)
                                                (declare (ignore request))
                                                (ok (find-restart 'decline c))
                                                (decline c))))
         (outer-saw nil)
         (outer (make-handler '(error-handler function-handler)
                              :function (lambda (request) (handle inner request))
                              :error-function (lambda (request c)
                                                (declare (ignore request))
                                                (setf outer-saw c)
                                                :outer-mapped))))
    (ok (eq condition (caught (realize (handle inner :r)))) "alone, the inner handler declines")
    (ok (eq :outer-mapped (realize (handle outer :r))))
    (ok (eq condition outer-saw) "the outer handler gets the same condition")))

(deftest deferred-errors-in-inner-hooks-are-mapped
  (let ((handler (make-handler '(error-handler m-wrap-a function-handler)
                               :function (lambda (request)
                                           (declare (ignore request))
                                           (later (constantly :base)))
                               :error-function (lambda (request c)
                                                 (declare (ignore request))
                                                 (list :mapped (test-error-tag c))))))
    (let ((method (defmethod finish-response :before ((handler m-wrap-a) request response)
                    (error 'test-error :tag :in-finish))))
      (unwind-protect
           (let ((response (handle handler :r)))
             (ok (later-p response) "the hook has not run yet")
             (ok (equal '(:mapped :in-finish) (realize response))))
        (remove-method #'finish-response method)))))

;;; An outer layer that maps every response on the way out (as timing does).
(defclass m-outer-map (handler) ())

(defmethod handle :around ((handler m-outer-map) request)
  (map-response (call-next-method) (lambda (response) (list :outer response))))

(deftest deferred-mapped-response-goes-through-outer-layers
  ;; As for an immediate error: the hooks belong to the failed response and do
  ;; not run for the mapped one; an outer :AROUND that maps responses sees it.
  (let* ((handler (make-handler '(m-outer-map error-handler m-inner function-handler)
                                :function (%later-signals (make-condition 'test-error))
                                :error-function (constantly :mapped))))
    (multiple-value-bind (trace response) (traced (realize (handle handler :r)))
      (ok (equal '(:outer :mapped) response))
      (ok (null (events-of :finish trace))))))

(deftest deferred-replacement-errors-are-not-handled-by-the-same-handler
  (let* ((second (make-condition 'other-test-error))
         (calls 0)
         (handler (make-handler '(error-handler function-handler)
                                :function (%later-signals (make-condition 'test-error))
                                :error-function (lambda (request c)
                                                  (declare (ignore request c))
                                                  (incf calls)
                                                  (later (lambda () (error second)))))))
    (ok (eq second (caught (realize (handle handler :r)))))
    (ok (= 1 calls))))

(deftest immediate-error-response-is-not-mapped-again
  ;; HANDLE-ERROR's response for an immediate error is deferred and fails: the
  ;; same ERROR-HANDLER does not see that failure.
  (let* ((second (make-condition 'other-test-error))
         (calls 0)
         (handler (make-handler '(error-handler function-handler)
                                :function (%signals (make-condition 'test-error))
                                :error-function (lambda (request c)
                                                  (declare (ignore request c))
                                                  (incf calls)
                                                  (later (lambda () (error second)))))))
    (ok (eq second (caught (realize (handle handler :r)))))
    (ok (= 1 calls))))
