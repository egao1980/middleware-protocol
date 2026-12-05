;;;; The condition tree (conditions.lisp).

(in-package #:middleware-protocol/tests)

(deftest condition-tree
  (ok (subtypep 'middleware-error 'error))
  (ok (subtypep 'invalid-mixins 'middleware-error)))

(deftest invalid-mixins-slots-and-report
  (let ((condition (make-condition 'invalid-mixins
                                   :mixins '(a a)
                                   :reason "A appears twice")))
    (ok (equal '(a a) (invalid-mixins-mixins condition)))
    (ok (equal "A appears twice" (invalid-mixins-reason condition)))
    (let ((report (princ-to-string condition)))
      (ok (search "A appears twice" report))
      (ok (search "(A A)" report)))))

(deftest invalid-mixins-report-prints-a-circular-list
  (let ((mixins (list 'm-outer 'function-handler)))
    (setf (cdr (last mixins)) mixins)
    (let ((condition (handler-case (handler-class mixins)
                       (invalid-mixins (c) c))))
      (ok (typep condition 'invalid-mixins))
      (ok (search "circular" (princ-to-string condition))
          "the report terminates and names the reason"))))

(deftest decline-unavailable-is-a-reported-control-error
  (ok (subtypep 'decline-unavailable 'control-error))
  (let* ((inner (make-condition 'test-error))
         (condition (make-condition 'decline-unavailable :condition inner))
         (report (princ-to-string condition)))
    (ok (eq inner (decline-unavailable-condition condition)))
    (ok (search "DECLINE" report))
    (ok (search "TEST-ERROR" report) "names the condition"))
  (ok (search "DECLINE" (princ-to-string (make-condition 'decline-unavailable)))))
