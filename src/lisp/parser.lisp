(deftype bind-type ()
  "Type of binding, things name can be associated with"
  `(member 'symbol 'function 'symbol-macro 'function-macro))

(defclass code-block ()
  ((insts :type cons ;; list of forms
	  :initarg :insts
	  :accessor insts))
  (:documentation "The type of a parsed block of code like PROG or LAMBDA"))

(defclass binding ()
  ((name :type symbol
	 :initarg :name
	 :accessor name)
   (id   :type fixnum
	 :initarg id
	 :accessor id)
   (type :type bind-type
	 :initarg :type
	 :accessor type))
  (:documentation "Type of a descibing a bound name"))

(defclass function-bind (binding)
  ((function-object :type function-object
		    :accessor function-object
		    :initarg function-object))
  (:default-initargs :type 'function
		     :name (gensym))
  (:documentation "Type of a binding containing a parsed function object"))

(defclass variable (binding)
  ((init	  :type (or cons symbol)
		  :initarg :init
		  :accessor init)
   (alloc-type	  :type alloc-type
		  :initarg :alloc-type
		  :accessor alloc-type)
   (declared-type :type (or symbol cons)
		  :initarg :declared-type
		  :accessor declared-type))
  (:default-initargs :type 'variable)
  (:documentation "Type of a binding for a function symbol"))

(defparameter *top-level-scope*
  (make-instance 'scope :bindings nil :father nil)
  "Father of all scopes")

(defclass scope ()
  ((bindings :type cons
	     :initarg :bindings
	     :accessor bindings)
   (max-id   :type fixnum
	     :accessor max-id)
   (father   :type (or null scope)
	     :initarg :father
	     :initform *top-level-scope*
	     :accessor father))
  (:documentation "A scope for bindings"))

(defmethod initialize-instance :after ((obj scope) &key bindings father)
  (if (not father)
      (setf (max-id obj) 0)
      (setf (max-id obj) (max-id father)))
  (dolist (var bindings)
    (setf (id var) (max-id obj))
    (incf (max-id obj))
    (print var))
  (incf (max-id obj)))

(defun compute-bindings (scope)
  (labels
      ((fetch-list (start next)
	 (print start)
	 (if (not next) start
	     (with-slots (father) next
	       (if (null father) start
		   (fetch-list (append start (bindings father)) father)))))
       (prune-1 (table vars)
	 (let ((pruned nil))
	   (dolist (var vars)
	     (if (null (gethash (name var) table))
		 (setf (gethash (name var) table) var)
		 (if (> (id var) (id (gethash (name var) table)))
		     (setf (gethash (name var) table) var))))
	   (maphash (lambda (k v) (push (list v) pruned)) table)
	   pruned))
       (prune (vars)
	 (if (not vars) nil
	     (prune-1 (make-hash-table) vars))))
    (let* ((fetched (fetch-list (bindings scope) scope))
	   (pruned  (prune fetched)))
      (list fetched pruned))))

(defclass jumpbody (code-block) ()
  (:documentation "A mixin to indicate a body codeblock with jumptags"))

(defclass alloc-type () ()
  (:documentation "Declared allocation for a variable"))

(defclass alloc-register (alloc-type)
  ((register :type register
	     :initarg :register
	     :accessor register))
  (:documentation "A type of allocation where a variables has a specific register allocated to it"))

(defstruct label
  (name   nil :type symbol))

(defclass prog-scope (scope jumpbody) ()
  (:documentation "The parsed representation of a parsed prog form"))

(defclass declare-block ()
  ((varible-decls :type cons
		  :initarg :variable-decls
		  :accessor variable-decls)
   (call-conv     :type symbol
		  :initarg :call-conv
		  :accessor call-conv))
  (:documentation "The parsed representation of a declare form")) 

(defparameter *table* (make-hash-table))

(defgeneric build (what form))

(deftype byte-width () '(member 1 2 3 4 8))
(defstruct operand)
(defstruct (destination (:include operand))
  (size 0 :type byte-width))

(defstruct (register (:include destination))
  (name t :type symbol)
  (code 0 :type (mod 8)))

(defparameter registers
  ((lambda ()
    (let ((hash-table (make-hash-table)))
      (mapc (lambda (x)
	      (setf (gethash (nth 0 x) hash-table)
		    (make-register :name (nth 0 x)
				   :size (nth 1 x)
				   :code (nth 2 x))))
	      '((%al 1 0) (%ax 2 0) (%eax 4 0) (%rax 8 0)
		(%cl 1 1) (%cx 2 1) (%ecx 4 1) (%rcx 8 1)
		(%dl 1 2) (%dx 2 2) (%edx 4 2) (%rdx 8 2)
		(%bl 1 3) (%bx 2 3) (%ebx 4 3) (%rbx 8 3)
		(%ah 1 4) (%sp 2 4) (%esp 4 4) (%rsp 8 4)
		(%ch 1 5) (%bp 2 5) (%ebp 4 5) (%rbp 8 5)
		(%dh 1 6) (%si 2 6) (%esi 4 6) (%rsi 8 6)
		(%bh 1 7) (%di 2 7) (%edi 4 7) (%rdi 8 7)))
      hash-table))))

(defun parse-type-declaration (decl)
  (let ((type      (cadr decl))
	(vars      (cddr decl)))
    (unless vars (signal 'empty-type-decl-var-list))
    (let ((result (mapcar (lambda (var) (list var :type type)) vars)))
      result)))

(defun parse-alloc-declaration (decl)
  (unless (consp decl) (error "NIGGER"))
  (case (caadr decl)
    (register
     (unless (gethash (cadadr decl) registers) (error 'unknown-register))
     (list (list
	    (caddr (cadr decl))
	    :alloc (make-instance 'alloc-register :register (gethash (car decl) registers)))))
    (t (error 'yet-to-implement))))


(defmethod build ((what (eql 'declare)) form)
  (let ((forms (cdr form))
	(type-decls  (list))
	(alloc-decls (list))
	(var-decls   (list)))
    (when (not forms) (error 'empty-declaration))
    (loop :for decl :in forms
	  :do (case (car decl)
		(type      (setf type-decls  (nconc (parse-type-declaration decl)  type-decls)))
		(alloc     (setf alloc-decls (nconc (parse-alloc-declaration decl) alloc-decls)))
		(inline    (error 'yet-to-implement))
		(call-conv (error 'yet-to-implement))
		(t         (error 'unknown-declaratio))))
    (print alloc-decls)
    (when (any-duplicate-p type-decls) (error 'duplicate-variable :variable *))
    (when (any-duplicate-p alloc-decls) (error 'duplicate-variable :variable *))
    (setf var-decls (merge-alists-of-conses type-decls alloc-decls))
    (make-instance 'declare-block
		   :variable-decls var-decls
		   :call-conv nil)))

(defun duplicate-p (symbol list)
  (declare (optimize (debug 3)
		     (speed 0)))
  "Checks if ALIST(list) has a duplicate KEY(symbol)"
  (labels ((count-symbol (lst acc)
	     (cond ((null lst) (> acc 1))
		   ((eq symbol (car lst)) (count-symbol (cdr lst) (+ 1 acc)))
		   (t (count-symbol (cdr lst) acc)))))
    (count-symbol list 0)))

(defun any-duplicate-p (alist)
  "Checks if ALIST has any duplicate key, returns duplicate key or nil"
  (loop :for (key . val) :in alist
	:if (duplicate-p key alist)
	  :return key
	:end))


(defun merge-alists-of-conses (&rest alists)
  (let ((result (list)))
    (loop :for alist :in alists
	  :do
	     (loop :for (key . val) :in alist
		   :do
		      (if (not (assoc key result))
			  (setf result (acons key val result))
			  (let ((place (assoc key result)))
			    (push val (cdr place))))))
    result))

(define-condition unknown-register         () ())
(define-condition yet-to-implement         () ())
(define-condition multi-type-decl-for-var  () ())
(define-condition empty-declaration        () ())
(define-condition empty-alloc-decl-list    () ())
(define-condition empty-type-decl-var-list () ())
(define-condition unknown-declaration      () ())
(define-condition unknown-parsable         () ())
(define-condition duplicate-variable ()
  ((variable :accessor variable
	     :initarg :variable)))

(defmethod parse ((what (eql 'prog)) form)
  (let* ((vars      (cadr form))
	 (var-names (mapcar (lambda (var) (if (consp var) (car var) var)) vars))
	 (insts (cddr form))
	 (decl nil))
    (dolist (var var-names) (when (duplicate-p var var-names) (error 'duplicate-variable :variable var)))
    (when (eq 'declare (car (nth 2 form)))
	  (setf decl (build (car (nth 2 form)) (nth 2 form)))
	  (setf insts (cdddr form)))
    (dolist (var (variable-decls decl)) (unless (member (car var) var-names) (error "WHAT")))
    (make-instance 'prog-scope
		   :bindings
		   (mapcar
		    (lambda (y)
		      (let ((x (if (consp y) (car y) y)))
			(make-instance 'variable
				       :name       x
				       :alloc-type (getf (cdr (assoc x (variable-decls decl))) :alloc)
				       :type       (getf (cdr (assoc x (variable-decls decl))) :type)
				       :init       (if (consp y) (cadr y)))))
		    vars)
		   :insts insts)))

(defmethod print-object ((object variable) stream)
  (format stream "(VARIABLE :NAME ~A :ALLOC-TYPE ~A :DECLARED-TYPE ~A :INIT ~A :ID ~A)"
	  (when (slot-boundp object 'name         ) (name object))
	  (when (slot-boundp object 'alloc-type   ) (alloc-type object))
	  (when (slot-boundp object 'declared-type) (declared-type object))
	  (when (slot-boundp object 'init         ) (init object))
	  (when (slot-boundp object 'id           ) (id object))))

(defgeneric parse (what form)
  (:documentation "Given a form, return it's parsed object representation"))

(defgeneric build-ir1 (parsed)
  (:documentation "Given a parsed form, create an IR1 tree"))

(defgeneric build-pre-gen (ir1)
  (:documentation "Given an IR1 tree, generate an assembly-like form"))

(defgeneric generate-code (pre-gen)
  (:documentation "Given a pre-generated assembly-like form create assembly"))
