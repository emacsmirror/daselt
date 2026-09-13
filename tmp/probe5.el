;;; probe5.el --- Check layout specialness and C-vs-manual deferral env -*- lexical-binding: t; -*-

(require 'daselt-bind)
(require 'daselt-dirs)
(require 'daselt-coords)
(require 'daselt-base)

(message "xkb special: %s" (special-variable-p 'daselt-xkb-layout))
(message "dfk special: %s" (special-variable-p 'daselt-dfk-layout))
(message "dfk boundp: %s" (boundp 'daselt-dfk-layout))
(message "xkb boundp: %s" (boundp 'daselt-xkb-layout))
(message "features: %s" (mapcar #'symbol-name features))

(defvar daselt-eval-test--layout
  (list nil (list (list "a" "b" "c"))))

;; Reproduce the e2e test with a C-primitive registration to see if the
;; original mechanism hits the same layout error.
(let* ((feat (intern "probe-e2e-pkg-1"))
       (pkgroot (make-temp-file "probe-root" :dir))
       (pkgdir (progn (make-directory (expand-file-name (symbol-name feat) pkgroot) t)
                      (expand-file-name (symbol-name feat) pkgroot)))
       (dbl (expand-file-name (concat (symbol-name feat) ".dbl") pkgdir))
       (mapsym (intern (concat (symbol-name feat) "-mode-map")))
       (daselt-xkb-layout 'daselt-eval-test--layout))
  (setq features (delq feat features))
  (set mapsym (make-sparse-keymap))
  (with-temp-file dbl
    (insert (format "(%S (\"a\" . #'probe-e2e-cmd))\n" mapsym)))
  (defalias 'probe-e2e-cmd (lambda () (interactive)))
  (unwind-protect
      (progn
        ;; Save the current after-load machinery state.
        (let ((after-load-alist after-load-alist))
          (setq after-load-alist nil)
          (daselt-dirs-save-and-with-eval-apply-bindlists-in-file dbl)
          (message "bucket keys after save: %S"
                   (mapcar #'car after-load-alist))
          (message "keymap bound pre-load: %s"
                   (and (lookup-key (symbol-value mapsym) (kbd "a")) t))
          (setq after-load-alist after-load-alist)))
    ;; Load feature path.
    (let* ((dir (make-temp-file "probe-lib" :dir))
           (file (expand-file-name (concat (symbol-name feat) ".el") dir))
           (after-load-alist after-load-alist))
      (setq after-load-alist nil)
      (with-temp-file file (insert (format "(provide '%s)\n" feat)))
      (unwind-protect
          (condition-case err
              (let ((load-path (cons dir load-path)))
                (require feat nil t)
                (message "keymap bound post-load: %s"
                         (and (lookup-key (symbol-value mapsym) (kbd "a")) t)))
            (error (message "LOAD-ERR: %s" (error-message-string err))))
        (delete-directory dir 'recursive)
        (setq after-load-alist after-load-alist))))
  (makunbound mapsym)
  (fmakunbound 'probe-e2e-cmd)
  (delete-directory pkgroot 'recursive))

(message "PROBE-OK")

;;; probe5.el ends here
