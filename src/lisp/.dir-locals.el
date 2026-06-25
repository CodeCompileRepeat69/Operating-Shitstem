((nil .
  ((before-save-hook . #'whitespace-cleanup)))
 (lisp-mode .
  ((before-save-hook . whitespace-cleanup)
   (after-save-hook .  (lambda () (sly-load-file (buffer-name)))))))
