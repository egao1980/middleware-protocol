;;;; Dispatch benchmark (M2): the cost per layer of HANDLE through N mixins,
;;;; against a hand-written closure chain.
;;;;
;;;;   cl-repo test middleware-protocol/bench
;;;;
;;;; Three stacks of N layers over a terminal that returns a constant:
;;;;   * pass    N mixins whose :AROUND is (call-next-method);
;;;;   * map     N mixins whose :AROUND is (map-response (call-next-method) fn),
;;;;             the shape of a layer that transforms the response;
;;;;   * closure N closures (lambda (request) (funcall next request)), tail
;;;;             calls;
;;;;   * closure-map  N closures (lambda (request) (funcall fn (funcall next
;;;;             request))), the hand-written twin of map.
;;;; Each is timed over *ITERATIONS* calls, best of *ROUNDS*. The per-layer cost
;;;; is the least-squares slope of ns/call over N. Numbers depend on the
;;;; machine; the ratios are the result.

(defpackage #:middleware-protocol/bench
  (:use #:cl #:middleware-protocol)
  (:export #:run))

(in-package #:middleware-protocol/bench)

(defparameter *layers* '(0 1 2 4 8 16))
(defparameter *iterations* 1000000)
(defparameter *rounds* 5)

(defmacro define-layers (variable prefix count &body around-body)
  "COUNT mixin classes PREFIX-0 … with the :AROUND body AROUND-BODY, their names in
VARIABLE. A top-level PROGN, so each DEFCLASS is known when its method compiles."
  (let ((names (loop for i below count collect (intern (format nil "~A-~D" prefix i)))))
    `(progn
       ,@(loop for name in names
               collect `(defclass ,name (handler) ())
               collect `(defmethod handle :around ((handler ,name) request)
                          (declare (ignorable request))
                          ,@around-body))
       (defparameter ,variable ',names))))

(define-layers *pass-layers* "PASS" 16 (call-next-method))
(define-layers *map-layers* "MAP" 16 (map-response (call-next-method) #'identity))

(defun terminal (request)
  (declare (ignore request))
  :response)

(defun closure-chain (n &optional transform)
  "N closures, each calling the next, over TERMINAL. With TRANSFORM, each passes
the next one's value through it (no tail call, as a layer that maps)."
  (let ((next #'terminal))
    (dotimes (i n next)
      (setf next (let ((inner next))
                   (if transform
                       (lambda (request) (funcall transform (funcall inner request)))
                       (lambda (request) (funcall inner request))))))))

(defun ns-per-call (function)
  "Best of *ROUNDS* timings of *ITERATIONS* calls of FUNCTION (no arguments), in ns."
  (loop repeat *rounds*
        minimize (let ((start (get-internal-real-time)))
                   (dotimes (i *iterations*) (funcall function))
                   (/ (* 1d9 (- (get-internal-real-time) start))
                      internal-time-units-per-second
                      *iterations*))))

(defun slope (points)
  "Least-squares slope of POINTS, a list of (x . y)."
  (let* ((n (length points))
         (mx (/ (reduce #'+ points :key #'car) n))
         (my (/ (reduce #'+ points :key #'cdr) n)))
    (/ (reduce #'+ points :key (lambda (p) (* (- (car p) mx) (- (cdr p) my))))
       (reduce #'+ points :key (lambda (p) (expt (- (car p) mx) 2))))))

(defun measure (kind n)
  (let ((request :request))
    (ecase kind
      ((:closure :closure-map)
       (let ((chain (closure-chain n (and (eq kind :closure-map) #'identity))))
         (ns-per-call (lambda () (funcall chain request)))))
      ((:pass :map)
       (let ((handler (make-handler (append (subseq (if (eq kind :pass) *pass-layers* *map-layers*) 0 n)
                                            '(function-handler))
                                    :function #'terminal)))
         (handle handler request)       ; warm the effective-method cache
         (ns-per-call (lambda () (handle handler request))))))))

(defun run (&optional (stream *standard-output*))
  "Print the table and the per-layer slopes to STREAM; → plist of slopes in ns."
  (let ((rows (loop for n in *layers*
                    collect (list n (measure :pass n) (measure :map n)
                                  (measure :closure n) (measure :closure-map n)))))
    (format stream "~&~A ~A, ~:D calls, best of ~D~%"
            (lisp-implementation-type) (lisp-implementation-version) *iterations* *rounds*)
    (format stream "~&~6@A ~10@A ~10@A ~10@A ~12@A   (ns per call)~%"
            "layers" "pass" "map" "closure" "closure-map")
    (dolist (row rows)
      (format stream "~6D ~{~10,1F ~10,1F ~10,1F ~12,1F~}~%" (first row) (rest row)))
    (flet ((slope-of (column) (slope (mapcar (lambda (row) (cons (first row) (nth column row))) rows))))
      (let ((result (list :pass (slope-of 1) :map (slope-of 2) :closure (slope-of 3)
                          :closure-map (slope-of 4) :base (second (first rows)))))
        (format stream "~&per layer: pass ~,1F ns, map ~,1F ns, closure ~,1F ns, closure-map ~,1F ns; ~
                        HANDLE with no mixin ~,1F ns~%"
                (getf result :pass) (getf result :map) (getf result :closure)
                (getf result :closure-map) (getf result :base))
        result))))
