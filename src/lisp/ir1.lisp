;;-*- mode: lisp; coding: utf-8 -*- |#
#|
  ╔════════════════════════════════════════════════════════════════════╗
  ║This file turns the parsed form into an intermidate representation. ║
  ╚════════════════════════════════════════════════════════════════════╝
|#

(defpackage compiler/ir1
  (:use :cl :compiler/parse :utils))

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

(defclass basic-block ()
  ((id           :type symbol                                 :initarg :id           :accessor id-of)
   (live-in      :type (or null (list-of compiler/parse:var)) :initarg :live-in      :accessor live-in-of)
   (start        :type fixnum                                 :initarg :start        :accessor start-of)
   (end          :type fixnum                                 :initarg :end          :accessor end-of)
   (insts        :type list                                   :initarg :insts        :accessor insts-of)
   (successors   :type (or list null)                         :initarg :successors   :accessor successors-of   :initform nil)
   (precedessors :type (or list null)                         :initarg :precedessors :accessor precedessors-of :initform nil)))

(defun make-exit-bb ()
  (make-instance 'basic-block
                 :id      (gensym "::EXIT")
                 :live-in nil
                 :start   0
                 :end     0
                 :insts   nil
                 :successors nil
                 :precedessors nil))

(defclass cfg ()
  ((blocks :type hash-table  :initarg :blocks :accessor blocks-of :initform (make-hash-table))
   (entry  :type basic-block :initarg :entry  :accessor entry-of)
   (exit   :type basic-block :initarg :exit   :accessor exit-of  :initform (make-exit-bb))))


(defgeneric build-cfg (who))

(defmethod build-cfg ((who cond-parse))
  (let ((clauses (clauses-of who))
        (cfg (make-instance 'cfg)))
    (loop :for (test code) :in clauses
          :collect (make-instance 'basic-block))))


(defmethod build-cfg ((who prog-parse))
  (declare (optimize (debug 3)
                     (speed 0)))
  (let* ((body      (instructions-of who))
         (n         (length body))
         (label-map (make-hash-table))
         (map-label (make-hash-table))
         (leaders   (make-hash-table))
         (blocks    (make-hash-table))
         (cfg       (make-instance 'cfg)))
    (loop :for i :below n
          :for form := (nth i body)
          :when (typep form 'tag)
            :do (setf (gethash form label-map) i
                      (gethash i    map-label) form))
    (labels ((mark (i) ;; leaders identification
               (when (<= 0 1 (1- n))
                 (setf (gethash i leaders) t))))
      (mark 0)
      (loop :for i :below n
            :for form := (nth i body)
            :do (typecase form
                  (tag          (mark i))
                  (go-parse     (when (gethash (tag-of form) label-map)
                                  (mark (gethash (tag-of form) label-map))))
                  (t nil))
                (when (or (typep form 'go-parse) (typep form 'return-parse))
                  (mark (1+ i))))
      (let ((i 0))  ;; building basic blocks
        (loop :while (< i n)
              :do (when (gethash i leaders)
                    (let ((start i)
                          (insts (nthcdr i body)))
                      (loop :while (and (< i n)
                                        (or (= i start)
                                            (not (gethash i leaders))))
                            :do (incf i))
                      (let ((bb (make-instance 'basic-block
                                               :id (name-of (gethash start map-label))
                                               :insts insts
                                               :start start
                                               :end i)))
                        (setf (gethash start blocks) bb)
                        (setf (gethash (id-of bb) (blocks-of cfg)) bb))))))
      (maphash
       (lambda (start-idx bb)
         (declare (optimize (debug 3)
                            (speed 0)))
         (let ((last (car (nthcdr (end-of bb) (insts-of bb)))))
           (typecase last
             (go-parse
              (let ((target-label (tag-of last)))
                (if (gethash target-label label-map)
                    (let* ((target-idx (gethash target-label label-map))
                           (target-bb  (gethash target-idx   blocks)))
                      (when target-bb
                        (pushnew target-bb (successors-of bb))
                        (pushnew bb        (precedessors-of target-bb))))
                    (progn
                      (pushnew (exit-of cfg) (successors-of bb))
                      (pushnew bb (precedessors-of (exit-of cfg)))))))
             (return-parse
              (pushnew :exit (successors-of bb)))
             (t
              (let ((next-idx (+ (end-of bb) start-idx)))
                (when (< next-idx n)
                  (let ((next-bb (gethash next-idx blocks)))
                    (if next-bb
                        (progn
                          (pushnew next-bb (successors-of bb))
                          (pushnew bb      (precedessors-of next-bb)))
                        (progn
                          (pushnew (exit-of cfg) (successors-of bb))
                          (pushnew bb            (precedessors-of (exit-of cfg))))))))))))
       blocks)
      (let ((entry-bb (gethash 0 blocks)))
        (setf (entry-of cfg) entry-bb)))
    cfg
    ))

(defun write-as-dot-bb (stream bb)
  (format stream "~a" (id-of bb))
  (format stream " [shape=record;label=\"{")
  (format stream "~a" (id-of bb))
  (loop :for inst :in (insts-of bb)
        :for i :below (end-of   bb)
        :do
           (when (= 0 i)
             (format stream "|"))
           (format stream "~a" inst)
           (if (< (1+ i) (end-of bb))
               (format stream "|")))
  (format stream "}\"];~%")
  (loop :for succ :in (successors-of bb)
        :do (write-as-dot-bb stream succ))

  (loop :for succ :in (successors-of bb)
        :do (format stream "~a -> ~a;~%"
                    (id-of bb)
                    (id-of succ))))




#|
BUILD-CFG PARSED CURRENT NODE
  PARSED IS NOT BRANCHING
  END OF NODE IS CDR OF CURRENT

BUILD-CFG PARSED CURRENT
  PARSED IS BRANCHING
  ERROR "BRANGHING IS GENERIC"

  PARSED IS COND
  CHILREN OF CURRENT ADD THE
  CFG-NODE WHERE
    BLOCK-NAME IS (GENSYM) AND
    START IS INSTS OF SRC-BLOCK OF CURRENT AND
    END   IS LAST INSTS OF SRC-BLOCK OF CURRENT AND
    LIVE-IN IS COMPUTE-LIVE-IN OF SELF

  PARSED IS PROG
  CHILDREN OF CURRENT ADD
  MAKE-CFG-NODES OF PARSED


|#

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



;; (defclass calling-convention () ())
;; (defclass register ()
;;   ((name :type symbol :initarg :name :accessor name-of)
;;    (str  :type sting  :initarg :str  :accessor str-of)
;;    (size :type fixnum :initarg :size :accessor size-of)))

;; (defclass register-allocator ()
;;   ((gp-reg    :type (list-of register) :initarg :gp-regs   :accessor gp-reg-of)
;;    (used-regs :type (list-of register) :initarg :used-regs :accessor user-regs-of)))

;; (defclass integer-register (register) ())
;; (defclass float-register   (register) ())
;; (defclass vector-register  (register) ())

;; (defclass x86-64-call-conv (calling-convention) ())

