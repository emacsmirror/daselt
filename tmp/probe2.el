;;; probe2.el --- Dump what eval-after-load stores -*- lexical-binding: t; -*-

(defvar probe--ran 0)
(let* ((feat 'probe-fake-feature)
       (thunk (lambda () (cl-incf probe--ran))))
  (setq features (delq feat features))
  (setq after-load-alist nil)
  (eval-after-load feat thunk)
  (let ((bucket (assq feat after-load-alist)))
    (message "bucket: %S" bucket)
    (dolist (elt (cdr bucket))
      (message "elt: %S type:%s eq-thunk:%s" elt (type-of elt) (eq elt thunk))
      (when (functionp elt)
        (message "  closure? %s compiled:%s" (closurep elt) (compiled-function-p elt)))))
  (message "eval-after-load source:")
  (message "%S" (symbol-function 'eval-after-load)))

;;; probe2.el ends here
