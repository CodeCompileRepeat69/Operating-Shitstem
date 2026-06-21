;;-*- mode: lisp; coding: utf-8 -*- |#
#|
  ╔════════════════════════════════════════════════════════════════════╗
  ║This file turns the parsed form into an intermidate representation. ║
  ╚════════════════════════════════════════════════════════════════════╝
|#

(defpackage compiler/ir1
  (:use :cl :compiler/parse))

(in-package :compiler/ir1)

(defparameter test-form '(defun * (&rest numbers)
                          (prog ((acc 0) (current numbers))
                           start
                             (%add-fixnum acc (car current))
                             (if (not (null (cdr current)))
                                 (setq current (cdr current))
                                 (go end))
                             (go restart)
                           end
                             (return acc))))

(defparameter test-parsed-form (compiler/parse:parse test-form))

(defun compile-form (form)
  (let ((body        (compiler/parse::body-of        form))
        (scope       (compiler/parse::scope-of       form))
        (lambda-list (compiler/parse::lambda-list-of form)))
    (let ((args     (compiler/parse::args-of     lambda-list))
          (optional (compiler/parse::optional-of lambda-list))
          (key      (compiler/parse::key-of      lambda-list))
          (keyp     (compiler/parse::keyp-of     lambda-list))
          (aux      (compiler/parse::aux-of      lambda-list))
          (rest     (compiler/parse::rest-of     lambda-list))
          (otherp   (compiler/parse::otherp-of   lambda-list))
          ) lambda-list
      (format t "LAMBDA-LIST: ~%~T ARGS: ~A~%~T OPTIONAL: ~A~%~T KEY: ~A~%~T KEYP: ~A~%~T AUX: ~A~%~T REST: ~A~%~T OTHERP: ~A~%~T"
              args optional key keyp aux rest otherp))    
    (loop :for i :in body
          :with counter := 0
          :with pad     := (floor (+ 1 (log (length body) 10)))
          :do (format t "~t~v,' d = ~a~%" pad counter i)
              (incf counter))
))
(compile-form test-parsed-form)


