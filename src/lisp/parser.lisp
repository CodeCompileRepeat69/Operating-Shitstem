;;-*- mode: lisp; coding: utf-8 -*- |#
#|
  ╔════════════════════════════════════════════════════════════════╗
  ║This file defines defines the parser for the bootstap compiler. ║
  ╚════════════════════════════════════════════════════════════════╝
|#

(defpackage compiler/parse
  (:use :cl :utils)
  (:shadowing-import-from #:cl-user #:declaration)
  (:export #:declare-parse        #:prog-parse
           #:lambda-parse         #:var
           #:parse                #:return-parse
           #:cond-parse           #:invalid-declaration
           #:expression           #:plain-symbol
           #:tag                  #:call
           #:unknown-special-form #:declaration
           #:type-declaration     #:ignore-declaration
           #:inline-declaration   #:noinline-declaration
           #:values-declaration   #:return-list-declaration
           #:instructions-of      #:go-parse
           #:name-of              #:tag-of
           #:clauses-of))

(in-package :compiler/parse)

(defparameter lookup-keyword (make-hash-table)
  "Maps of symbols to class name of recognized special forms")

(defun lookup-keyword (x)
  "Looks for x into (:var lookup-keyword)"
  (gethash x lookup-keyword))

(defmacro register-keyword-lookup (name &body class)
  "Simple way to associate a symbol with the class representing a special form"
  `(setf (gethash ',name lookup-keyword) ',(class-name (eval (car class)))))

(defun get-current-scope () *current-scope*)

(defvar *current-scope* nil)

(defclass scope ()
  ((vars :type hash-table :initarg :vars  :accessor vars-of :initform (make-hash-table))
   (funs :type hash-table :initarg :funcs :accessor funs-of :initform (make-hash-table))
   (tags :type hash-table :initarg :tags  :accessor tags-of :initform (make-hash-table))
   (pare :type scope      :initarg :paren :accessor parn-of :initform (get-current-scope))))

(defparameter top-level-scope (make-instance 'scope))
(setf *current-scope* top-level-scope)

(defclass var ()
  ((name           :type symbol           :initarg :name           :accessor name-of          )
   (deduced-type   :type (or list symbol) :initarg :deduced-type   :accessor deduced-type-of  )
   (initialization :type t                :initarg :initialization :accessor initialization-of)))

(defclass fun ()
  ((name         :type symbol  :initarg :name         :accessor name-of)
   (macrop       :type boolean :initarg :macrop       :accessor macrop-of)
   (deduced-type :type list    :initarg :deduced-type :accessor deduced-type-of)))

(defclass tag () ((name :type symbol :initarg :name :accessor name-of)))

(defclass fwd-bind () ())

(defclass fwd-var (var fwd-bind) ())
(defclass fwd-fun (fun fwd-bind) ())
(defclass fwd-tag (tag fwd-bind) ())


(defun get-from-scope (scope symbol accessor)
  (let ((result (gethash symbol (funcall accessor scope))))
    (cond
      (result result)
      ((and (null result) (not (eq scope top-level-scope)))
       (get-from-scope (parn-of scope) symbol accessor))
      (t nil))))

(defun get-var (scope varname) (get-from-scope scope varname #'vars-of))
(defun get-fun (scope funname) (get-from-scope scope funname #'funs-of))
(defun get-tag (scope tagname) (get-from-scope scope tagname #'tags-of))

#+sbcl
(defun unforward-class (class)
  (car (sb-mop:class-direct-subclasses class)))

(defun add-to-scope (scope what where)
  (let ((res (get-from-scope scope what where)))
    (cond
      ((null res)           (setf (gethash (name-of what) (funcall where scope)) what))
      ((typep res 'fwd-bind) (change-class res (unforward-class (class-of res))))
      ((and res (null (gethash (name-of res) (funcall where scope))))
       (setf (gethash (name-of res) (funcall where scope)) what))
      ((and res (gethash (name-of res) (funcall where scope)))
       (error (format nil "MULTIPLE DEFINITIONS OF ~A INTO ~A WHERE IN SCOPE ~A~%"
                      what where scope))))))

(defun add-var (scope variable)
  (add-to-scope scope variable #'vars-of))

(defun add-fun (scope function)
  (add-to-scope scope function #'funs-of))

(defun add-tag (scope tag)
  (add-to-scope scope tag #'tags-of))

(defclass literal () ())
(defclass literal-number (literal) ((n   :type number :initarg :n   :accessor n-of)))
(defclass literal-string (literal) ((str :type string :initarg :str :accessor str-of)))

(defclass default-lambda-list ()
  ((args     :type (list-of var) :initarg :args     :accessor args-of     :initform nil)
   (optional :type (list-of var) :initarg :optional :accessor optional-of :initform nil)
   (key      :type (list-of var) :initarg :key      :accessor key-of      :initform nil)
   (keyp     :type (list-of var) :initarg :keyp     :accessor keyp-of     :initform nil)
   (aux      :type (list-of var) :initarg :aux      :accessor aux-of      :initform nil)
   (rest     :type (or var null) :initarg :rest     :accessor rest-of     :initform nil)
   (otherp   :type boolean       :initarg :otherp   :accessor otherp-of   :initform nil)))


(register-keyword-lookup declare
  (defclass declare-parse ()
    ((declarations :type cons :initarg :declaration :accessor declaration-of))
    (:documentation "Represents the special form DECLARE")))

(register-keyword-lookup defun
  (defclass defun-parse ()
    ((name           :type symbol :initarg :name           :accessor name-of)
     (lambda-list    :type list   :initarg :lambda-list    :accessor lambda-list-of)
     (lambda-literal :type list   :initarg :lambda-literal :accessor lambda-literal-of)
     (body           :type list   :initarg :body           :accessor body-of)
     (scope          :type scope  :initarg :scope          :accessor scope-of))))

(register-keyword-lookup prog
  (defclass prog-parse ()
    ((init-list    :type cons  :initarg :initlist      :accessor initlist-of)
     (instructions :type cons  :initarg :instructions  :accessor instructions-of)
     (scope        :type scope :initarg :scope         :accessor scope-of))
    (:documentation "Represents the special form PROG")))

(register-keyword-lookup lambda
  (defclass lambda-parse ()
    ((lambda-literal :type list                :initarg :lambda-literal :accessor lambda-literal-of)
     (lambda-list    :type default-lambda-list :initarg :lambda-list    :accessor lambda-list-of)
     (body           :type list                :initarg :body           :accessor body-of)
     (scope          :type scope               :initarg :scope          :accessor scope-of))
    (:documentation "Represents the special form LAMBDA")))

(register-keyword-lookup return
  (defclass return-parse ()
    ((expr :type (or cons symbol null) :initarg :expr :accessor expr-of))
    (:documentation "Represents the special form RETURN")))

(register-keyword-lookup cond
  (defclass cond-parse ()
    ((clauses :type list :initarg :clauses :accessor clauses-of))
    (:documentation "Represents the special form COND")))

(register-keyword-lookup quote
  (defclass quote-parse (literal)
    ((form :type (or cons symbol) :initarg :form :accessor form-of))
    (:documentation "Represents the special form QUOTE")))

(defclass go-parse ()
  ((tag :type tag :initarg :tag :accessor tag-of)))

(defclass expression ()
  ()
  (:documentation "Represents a generic lisp expression"))

(defclass call (expression)
  ((what :type fun  :initarg :what :accessor whatof)
   (args :type cons :initarg :args :accessor args-of))
  (:documentation "Represents a generic lisp expression that is a call"))

(defun parse (form)
  "External interface that parses the (:VAR FORM)"
  (if (consp form)
      (if (lookup-keyword (car form))
          (parse-form (lookup-keyword (car form)) form)
          (parse-form form form))
    (parse-form form form)))

(define-condition unknown-special-form ()
  ((form :initarg form :accessor form-of)))

(defgeneric parse-form (what form))

(defun parse-lambda-list (varlist &aux normals optionals rest key allow-other-keys aux current keyp)
  (labels
      ((optionalp (x) (or (and (consp x) (symbolp (car x))) (symbolp x)))
       (keyp    (x) (or (symbolp x)
                        (and (consp x)
                             (or (symbolp (car x))
                                 (and (consp (car x))
                                      (symbolp (caar x))
                                      (symbolp (cadar x)))))))
       (opt->var (x) (if (consp x)
                                (make-instance 'var :name (car x) :deduced-type nil :initialization (cadr x))
                                (make-instance 'var :name x)))
       (norm->var (x) (make-instance 'var :name x))
       (keyp->var (x) (if (and (consp x)
                               (or (consp (car x))  (symbolp x))
                               (or (null (cadr x))  (cadr x))
                               (or (null (caddr x)) (symbolp (caddr x))))
                          (make-instance 'compiler/parse::var :name (caddr x))))
       (key->var (x)
         (etypecase x
           (symbol (make-instance 'var :name x))
           (cons (typecase (car x)
                   (symbol (make-instance 'var :name (car x) :initialization (cadr x)))
                   (cons   (make-instance 'var :name (cadar x) :initialization (cadr x))))))))
    (dolist (var varlist)
      (case var
        (&optional         (setf current '&optional))
        (&rest             (setf current '&rest    ))
        (&key              (setf current '&key     ))
        (&aux              (setf current '&aux     ))
        (&allow-other-keys (setf allow-other-keys t))
        (otherwise (case current
                     (&optional (push var optionals))
                     (&rest     (push var rest     ))
                     (&key      (push var key      ))
                     (&aux      (push var aux      ))
                     (otherwise (push var normals  ))))))
    (assert (every #'symbolp   normals)   (normals)   "normals")
    (assert (every #'optionalp optionals) (optionals) "optionals")
    (assert (every #'keyp      key)       (key)       "keys")
    (assert (every #'optionalp aux)       (aux)       "aux")
    (setf     keyp (mapcan #'keyp->var key))
    (map-into normals   #'norm->var normals)
    (map-into optionals #'opt->var  optionals)
    (map-into key       #'key->var  key)
    (map-into aux       #'opt->var   aux)
    (make-instance 'default-lambda-list
                   :args     normals
                   :optional optionals
                   :key      key
                   :keyp     keyp
                   :aux      aux
                   :rest     (when rest (make-instance 'var :name rest))
                   :otherp   allow-other-keys)))

(defmethod parse-form ((what (eql 'cond-parse)) form)
  (let (clauses)
    (dolist (v (cdr form))
      (if (and (consp v) (< 1 (length v)))
          (setf clauses (append clauses (list v)))
          (error "invalid cond clause")))
    (dolist (clause clauses)
      (setf (car  clause)  (parse (car clause))
            (cadr clause)  (parse (cadr clause))))
    (make-instance 'cond-parse :clauses clauses)))

(defun lambda-list->-scope (lambda-list)
  (dolist (v (append (args-of     lambda-list)
                     (optional-of lambda-list)
                     (key-of      lambda-list)
                     (keyp-of     lambda-list)
                     (rest-of     lambda-list)
                     (aux-of      lambda-list)))
    (add-var *current-scope* v)))

(defmethod parse-form ((what (eql 'lambda-parse)) form)
  (destructuring-bind (tag varlist . forms) form
    (declare (ignore tag))
    (let* ((scope (make-instance 'scope))
           (*current-scope* scope)
           (lambda-list (parse-lambda-list varlist)))
      (lambda-list->-scope lambda-list)
      (make-instance 'lambda-parse
                     :lambda-list lambda-list
                     :body (mapcar #'parse forms)
                     :lambda-literal varlist
                     :scope scope))))

(defmethod parse-form ((what t) form)
           (format t "WHAT: ~A~%" what)
           (format t "FORM: ~a~%" form)
           (error 'unknown-special-form :form form))

(defmethod parse-form ((what (eql 'jumptag)) form)
  (let ((tag (make-instance 'tag :name form)))
    (add-tag *current-scope* tag)))

(defmethod parse-form ((what list) form)
  (let ((function (get-fun *current-scope* (car form))))
    (when (null function)
      (setf function (make-instance 'fwd-fun :name (car form)))
      (add-fun *current-scope* function))
    (make-instance 'call
                   :what function
                   :args (mapcar #'parse (cdr form)))))

(defmethod parse-form ((what symbol) form)
  (let ((var (get-var *current-scope* form)))
    (when (null var)
      (setf var (make-instance 'fwd-var :name form))
      (add-var *current-scope* var))
    (make-instance 'var :name var)))

(defmethod parse-form ((what number) form)
  what)

(defmethod parse-form ((what (eql 'defun-parse)) form)
  (let* ((name    (cadr  form))
         (arglist (caddr form))
         (body    (cdddr form))
         (scope   (make-instance 'scope))
         (*current-scope* scope))
    (add-fun top-level-scope (make-instance 'fun :name name))
    (make-instance 'defun-parse
                   :name           name
                   :lambda-list    (parse-lambda-list arglist)
                   :lambda-literal arglist
                   :body           (mapcar #'parse body)
                   :scope scope)
    ))

(defmethod parse-form ((what (eql 'quote-parse)) form)
  (make-instance 'quote-parse :form (cadr form)))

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

(defmethod parse-form ((what (eql 'prog-parse)) form)
  (let* ((scope (make-instance 'scope))
         (*current-scope* scope)
         (body nil))
    (mapc (lambda (x)
            (etypecase x
              (symbol (add-var scope (make-instance 'var :name x)))
              (cons   (add-var scope (make-instance 'var :name (car x)
                                                         :initialization (cadr x))))))
          (cadr form))
    (setf body (mapcar (lambda (x)
                         (if (symbolp x)
                             (parse-form 'jumptag x)
                             (if (eq (car x) 'go)
                                 (make-instance 'go-parse
                                                :tag (make-instance 'fwd-tag :name (cadr x)))
                                 (parse x))))
                       (cddr form)))
    (make-instance 'prog-parse
                   :scope scope
                   :instructions body
                   :initlist (cadr form))))

(defclass declaration-class () ())

(defclass type-declaration (declaration-class)
  ((type      :type (or cons symbol) :accessor declared-type-of :initarg :type)
   (variables :type list             :accessor variable-of      :initarg :variables)))

(defclass ignore-declaration (declaraton-class)
  ((vars :type list :accessor vars-of :initarg :vars)))

(defclass inline-declaration (declaraton-class)
  ((functions :type list :accessor functions-of :initarg :functions)))

(defclass noinline-declaration (declaraton-class)
  ((functions :type list :accessor functions-of :initarg :functions)))

(defclass values-declaration (declaraton-class) ())

(defclass return-list-declaration (declaraton-class) ())

(define-condition invalid-declaration ()
  ((what :accessor what-of :initarg :what)))

(defmethod parse-form ((what (eql 'declare-parse)) form)
  (labels
      ((parse-declaration (x)
         (case (car x)
           (type         (parse-type x))
           (inline       (parse-inline x))
           (notinline    (parse-noinline x))
           (values       (parse-values x))
           (:return-list (parse-return-list x))
           (ignore       (parse-ignore x))
           (otherwise (error "WHAT"))))
       (parse-type (x)
         (unless (every #'symbolp (cddr x))
           (error "MUST BE VARIABLE"))
         (make-instance 'type-declaration
                        :type (cadr x)
                        :variables (parse (cddr x))))
       (parse-inline (x)
         (unless (every #'symbolp (cdr x))
           (error "MUST BE SYMBOLS"))
         (make-instance 'inline-declaration
                        :functions (parse x)))
       (parse-noinline (x)
         (unless (every #'symbolp (cdr x))
           (error "MUST BE SYMBOLS"))
         (make-instance 'noinline-declaration
                        :functions (parse x)))
       (parse-values      (x) (declare (ignore x)) (make-instance 'values-declaration))
       (parse-return-list (x) (declare (ignore x)) (make-instance 'return-list-declaration))
       (parse-ignore      (x) (make-instance 'ignore-declaration :vars x)))
    (let ((decls (mapcar #'parse-declaration (cdr form))))
      (mapc (lambda (x)
              (unless (typep x 'declaration-class)
                (error 'invalid-declaration :what x)))
            decls)
      (make-instance 'declare-parse :declaration decls))))

