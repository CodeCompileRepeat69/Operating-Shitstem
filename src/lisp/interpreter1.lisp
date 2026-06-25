(defpackage interpreter
  (:use :cl :compiler/parse))

(in-package :interpreter)

(defclass macro-fun () ())
(defclass macro-sym () ())

(defstruct (environment (:conc-name env-))
  (vars nil)
  (funs nil))

(defun get-var (var env &aux (indicator (gensym)) result)
  (setf result (getf (env-vars env) var indicator))
  (if (eq result indicator)
      (error "~Variable ~a not found~%" var)
      result))



(cl:defun myeval (form env)
  (cond
    ((numberp form) form)
    ((null    form) nil)
    ((stringp form) form)
    ((eq form t   ) t)
    ((symbolp form) (get-var form env))
    (t (case (car form)
         (quote  (cadr form))
         (cond   (evcond (cdr form) env))
         (car    (car  (myeval  (cadr form) env)))
         (cdr    (cdr  (myeval  (cdr  form) env)))
         (cons   (cons (myeval (cadr form) env) (myeval (caddr form) env)))
         (eq     (eq (myeval (cadr form) env) (myeval (caddr form) env)))
         (t      (my-apply (car form) (cdr form) env))))))

(defun evcond (clauses env)
  (let ((pred (car  (car clauses)))
        (then (cadr (car clauses))))
    (if (myeval pred env)
        (myeval then env)
        (evcond (cdr clauses) env))))

(defun my-apply (func args env)
  (cond
    ((symbolp func)          (myeval (cons (get-fun func) args) env))
    ((eq 'lambda (car func)) (myeval (caddr func)
                                     (make-scope
                                      :father env
                                      :vars (lambda-bind (cadar func) args env))))))

(declaim (optimize (debug 3)
                   (speed 0)))

(defun lambda-bind (list args env)
  (labels
      ((bind-positional (a b) (list (cons a (myeval b env))))
       (bind-optional   (a b) (print b )(list (cons a (myeval b env))))
       (find-karg (k a)
         (loop :for n :below (length a)
               :if (eq k (nth n a))
                 :if  (> (length a) (1+ n))
                   :do (return (nth (1+ n) a))))
       (bind-key (a b &aux karg)
         (setf karg (find-karg (getkey a) b))
         (if karg
             (list (cons (getkeyvar a) (myeval karg env)) (genkeybound a t))
             (list (cons (getkeyvar a) (myeval (getkeydefault a) env))
                   (genkeybound a nil))))
       (getkey (a)
         (intern (symbol-name (getkeyvar a)) (find-package :keyword)))
       (getkeyvar (a)
         (typecase a
           (symbol a)
           (cons (typecase (car a)
                   (symbol (car a))
                   (cons   (cadr a))))))
       (getkeydefault (a)
         (typecase a
           (symbol nil)
           (cons (myeval (cadr a) env))))
       (genkeybound (a res)
         (typecase a
           (symbol nil)
           (cons (if (caddr a)
                     (cons (caddr a) res))))))
    (let ((positionals nil)
          (optionals   nil)
          (keys        nil)
          (state      'positional)
          (result     nil))
      (loop :for bind :in list
            :when (case bind
                  (&optional (setf state '&optional) nil)
                  (&key      (setf state '&key)      nil)
                  (t                                 t))
              :if (eq state 'positional)
                :do (setf positionals (append positionals (list bind)))
            :else :if (eq state '&optional)
                    :do (setf optionals (append optionals (list bind)))
            :else :if (eq state '&key)
                    :do (setf keys (append keys (list bind))))
      (format t "~a := ~a~%" 'positionals positionals)
      (format t "~a := ~a~%" 'optionals   optionals  )
      (format t "~a := ~a~%" 'keys        keys       )
      (format t "~a := ~a~%" 'state       state      )
      (format t "~a := ~a~%" 'result      result     )
      (setf result (loop :for n :below (length positionals)
                         :for m :below (length args)
                         :if (< n m)
                             :do (error "Not enough arguments to satisfy lambda list")
                         :nconc (bind-positional (nth n positionals) (nth m args)))
            args (nthcdr (length positionals) args))
      (nconc result (loop :for i   :below (length optionals)
                          :while (or (not (keywordp (car args))))
                          :nconc (bind-optional (nth i optionals) (car args))
                          :do (setf args (cdr args))))
      (nconc result (loop :for key :in keys
                          :nconc (bind-key key args)))
      (remove nil result))))
