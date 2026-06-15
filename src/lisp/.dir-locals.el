((nil .
  ((before-save-hook . whitespace-cleanup)))
 (lisp-mode
  (eval .
	(progn
	  (setf before-save-hook #'whitespace-cleanup)
	  (setf after-save-hook (lambda () (sly-load-file (buffer-name))))))))
