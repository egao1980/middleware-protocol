;;;; Internal helpers shared by several files. Nothing here is exported.

(in-package #:middleware-protocol)

(defun %list-shape (list)
  "How LIST ends: :PROPER (and its length as a second value), :DOTTED or :CIRCULAR.
A non-NIL atom is :DOTTED. Never signals, and terminates on a circular list (the
two pointers of CLHS LIST-LENGTH)."
  (do ((n 0 (+ n 2))
       (fast list (cddr fast))
       (slow list (cdr slow)))
      (nil)
    (cond ((null fast) (return (values :proper n)))
          ((atom fast) (return :dotted))
          ((null (cdr fast)) (return (values :proper (1+ n))))
          ((atom (cdr fast)) (return :dotted))
          ((and (eq fast slow) (plusp n)) (return :circular)))))
