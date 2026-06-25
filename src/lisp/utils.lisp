(defpackage utils
  (:use :cl)
  (:export #:list-of))

(deftype list-of (x)
  (let ((pred (gensym)))
    (setf (symbol-function pred) 
          #'(lambda (seq)
              (every #'(lambda (y) (typep y x)) seq)))
    `(and list (satisfies ,pred))))
