;; KEYWORDS DEFINE PROG LAMBDA RETURN IF COND EQ GO DECLARE CONS CAR CDR DECLAIM SET LET

(defpackage compiler
  (:use :cl))

(in-package :cl-user)
(in-package :compiler)

(defparameter lookup-keyword (make-hash-table))

(defun lookup-keyword (x)
  (gethash x lookup-keyword))

(defmacro register-keyword-lookup (name &body class)
  `(setf (gethash ',name lookup-keyword) ',(class-name (eval (car class)))))

(register-keyword-lookup define
  (defclass define-parse ()
    ((varname :type symbol
	      :initarg :varname
	      :accessor varname-of)
     (expr    :initarg :expr
	      :accessor expr-of))))

(register-keyword-lookup prog
  (defclass prog-parse ()
    ((init-list    :type cons
		   :initarg :initlist
		   :accessor initlist-of)
     (instructions :type cons
		   :initarg :instructions
		   :accessor instructions-of))))

(register-keyword-lookup lambda
  (defclass lambda-parse ()
    ((lambda-list :type cons
		  :initarg :lambda-list
		  :accessor lambda-list-of)
     (body        :type cons
		  :initarg :body
		  :accessor body-of))))

(register-keyword-lookup return
  (defclass return-parse ()
    ((expr :type (or cons symbol null)
	   :initarg :expr
	   :accessor expr-of))))

(register-keyword-lookup if
  (defclass if-parse ()
    ((condition :type (or cons symbol)
		:initarg :condition
		:accessor condition-of)
     (then      :type (or cons symbol)
		:initarg :then
		:accessor then-of)
     (else      :type (or null cons symbol)
		:initarg :else
		:accessor else-of))))

(register-keyword-lookup cond
  (defclass cond-parse ()
    ((clauses :type cons
	      :initarg :clauses
	      :accessor clauses-of))))

(defclass expression () ())

(defclass plain-symbol (expression)
  ((name :type symbol
	 :initarg :name
	 :accessor name-of)))

(defclass jumptag (plain-symbol) ())

(defclass call (expression)
  ((what :type plain-symbol
	 :initarg :what
	 :accessor what-of)
   (args :type cons
	 :initarg :args
	 :accessor args-of)))

(defun parse (form)
  (if (consp form)
      (if (lookup-keyword (car form))
	  (parse-form (lookup-keyword (car form)) form)
	  (parse-form form form))
      (parse-form form form)))

(define-condition unknown-special-form ()
  ((form :initarg form
	 :accessor form-of)))

(defgeneric parse-form (what form))

(defmethod parse-form ((what (eql 'lambda-parse)) form)
  (destructuring-bind (tag varlist . forms) form
    (declare (ignore tag what))
    (make-instance 'lambda-parse
		   :lambda-list (parse varlist)
		   :body forms)))

(defmethod parse-form ((what t) form)
  (format t "WHAT: ~A~%" what)
  (format t "FORM: ~a~%" form)
  (error 'unknown-special-form :form form))

(defmethod parse-form ((what (eql 'jumptag)) form)
  (make-instance 'jumptag :name form))

(defmethod parse-form ((what list) form)
  (make-instance 'call
		 :what (car form)
		 :args (mapcar #'parse (cdr form))))

(defmethod parse-form ((what symbol) form)
  (make-instance 'plain-symbol :name form))

(defmethod parse-form ((what number) form)
  what)

(defmethod parse-form ((what (eql 'define-parse)) form)
  (destructuring-bind (tag symbol expr) form
    (make-instance 'define-parse
		   :varname (parse symbol)
		   :expr    (parse expr))))

(defmethod parse-form ((what (eql 'if-parse)) form)
  (destructuring-bind (tag cond then else) form
    (declare (ignore tag))
    (format t "COND: ~a~%" cond)
    (setf cond (parse cond))
    (setf then (parse then))
    (setf else (unless else (parse else)))
    (make-instance 'if-parse
		   :condition cond
		   :then then
		   :else else)))

(defmethod parse-form ((what (eql 'return-parse)) form)
  (destructuring-bind (tag expr) form
    (declare (ignore tag))
    (make-instance 'return-parse :expr expr)))

(defun plain-symbol-to-jumptag (x)
  (if (typep x 'plain-symbol)
      (change-class x 'jumptag)
      x))

(defmethod parse-form ((what (eql 'prog-parse)) form)
  (let (vars insts)
    (setf vars (mapcar #'parse (cadr form)))
    (setf insts (mapcar #'plain-symbol-to-jumptag (mapcar #'parse (cddr form))))
    (make-instance 'prog-parse :initlist vars :instructions insts)))
