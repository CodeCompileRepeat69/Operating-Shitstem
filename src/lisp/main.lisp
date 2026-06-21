(load "./compiler.lisp")

(in-package :cl-user)

(defun main (&aux obj)
  (let ((terminator (gensym))
        (objects    nil)
        (form       nil))
    (with-open-file (file #p"./input-file")
      (setf objects
            (loop :for form := (read file nil terminator)
                  :while (not (eq form terminator))
                  :do (print form)
                        (print (compiler/parse:parse form))
                  :collect (compiler/parse:parse form))))))

