;;;; MAP-RESPONSE on immediate responses (response.lisp, D7). Deferred shapes
;;;; are tested in middleware-backend-clack and middleware-backend-blackbird.

(in-package #:middleware-protocol/tests)

(defun %add-x (response)
  "The transformation under test: adds :X \"y\" to a Clack-style list."
  (destructuring-bind (status headers &rest rest) response
    (list* status (append headers (list :x "y")) rest)))

(defun %shape (id)
  "A response of shape ID whose immediate form is (200 (:a \"1\") …)."
  (ecase id
    (:immediate (list 200 (list :a "1") (list "body")))))

(defun %realize (response)
  "→ (values head chunks): RESPONSE as a server would end up sending it."
  (values response nil))

(deftest-parametrize map-response-shapes
    ((shape expected-head expected-chunks)
     :ids ("immediate")
     (:immediate '(200 (:a "1" :x "y") ("body")) '()))
  (multiple-value-bind (head chunks) (%realize (map-response (%shape shape) #'%add-x))
    (ok (equal expected-head head))
    (ok (equal expected-chunks chunks))))

(deftest map-response-immediate-calls-once-now
  (let* ((calls 0)
         (response (list :r))
         (result (list :mapped)))
    (ok (eq result (map-response response (lambda (r)
                                            (incf calls)
                                            (ok (eq response r))
                                            result))))
    (ok (= 1 calls))))
