;;; test/daselt-eval-test.el --- Tests for deferred package-config evaluation -*- lexical-binding: t; -*-

;; d-emacs must evaluate package-specific configurations *only after* the
;; package they target has been loaded.  This is implemented through
;; `with-eval-after-load' (via `daselt-bind-with-eval-unless-init'): a
;; configuration whose package is not yet loaded is registered in
;; `after-load-alist' and applied when the package is subsequently `require'd,
;; never at config-read time.
;;
;; These tests check that contract at both levels:
;;   * the primitive deferral (`daselt-bind-with-eval-unless-init'), and
;;   * the end-to-end `.dbl' path used by both the full and cached start-up
;;     paths (`daselt-dirs-save-and-with-eval-apply-bindlists-in-file').

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'daselt-bind)
(require 'daselt-dirs)
(require 'daselt-coords)
(require 'daselt-base)

;;;; State management helpers

(defvar daselt-eval-test--n 0
  "Counter used to mint unique package/feature names per test.")

(defun daselt-eval-test--feature ()
  "Return a fresh feature symbol that is guaranteed to be unloaded."
  (let ((sym (intern (format "daselt-eval-fake-%d"
                             (cl-incf daselt-eval-test--n)))))
    (setq features (delq sym features))
    sym))

(defun daselt-eval-test--load-feature (feature)
  "Actually load a throwaway library that (provide)s FEATURE.
The temp library file is removed afterwards; FEATURE ends up provided and any
`with-eval-after-load' forms registered for it have run."
  (let* ((dir (make-temp-file "daselt-eval-lib" :dir))
         (file (expand-file-name (concat (symbol-name feature) ".el") dir)))
    (with-temp-file file
      (insert (format "(provide '%s)\n" (symbol-name feature))))
    (unwind-protect
        (let ((load-path (cons dir load-path)))
          (require feature nil t))
      (delete-directory dir t))))

(defmacro daselt-eval-test--preserving-state (&rest body)
  "Run BODY, then restore `after-load-alist', `features' and `load-path'."
  (declare (indent 0) (debug t))
  `(let ((--ael after-load-alist)
         (--feats features)
         (--lp load-path))
     (unwind-protect
         (progn ,@body)
       (setq after-load-alist --ael
             features --feats
             load-path --lp))))

;;;; A minimal real layout so the bind-apply path can resolve key suffixes.
;; The coordinate machinery needs *some* layout to be bound; this one contains
;; the suffix "a" used by the end-to-end test below.

(defvar daselt-eval-test--layout
  (list nil (list (list "a" "b" "c")))
  "Minimal coordinatizable layout for the eval tests.")

;;;; Tests for the deferral primitive

(ert-deftest daselt-eval-deferred-until-load ()
  "A deferred form must NOT run until its feature is loaded.
Before load it is only registered in `after-load-alist'; loading the feature
fires it."
  (let ((feat (daselt-eval-test--feature))
        (ran nil)
        (fp (expand-file-name "pkg.dbl" (make-temp-file "daselt-eval" :dir))))
    (daselt-eval-test--preserving-state
      (should-not (featurep feat))
      (daselt-bind-with-eval-unless-init fp (lambda () (setq ran t)) feat)
      (should-not ran)
      (should (assq feat after-load-alist))
      (daselt-eval-test--load-feature feat)
      ;; Having fired, the deferred form has run.
      (should ran))))

(ert-deftest daselt-eval-init-directory-runs-immediately ()
  "A config file in a directory whose name contains `-init-' runs at once.
`with-eval-unless-init' inspects the containing directory name, so even for an
unloaded package such configs are applied immediately rather than deferred."
  (let* ((feat (daselt-eval-test--feature))
         (ran nil)
         ;; Temp dir name contains "-init-" (e.g. \"pkg-init-xXXXXXX\").
         (dir (make-temp-file "pkg-init-x" :dir))
         (fp (expand-file-name "pkg.dbl" dir)))
    (daselt-eval-test--preserving-state
      (unwind-protect
          (progn
            (should-not (featurep feat))
            (daselt-bind-with-eval-unless-init fp (lambda () (setq ran t)) feat)
            (should ran)
            (should-not (assq feat after-load-alist)))
        (delete-directory dir t)))))

(ert-deftest daselt-eval-already-loaded-runs-immediately ()
  "A form whose feature is already provided runs immediately."
  (let* ((feat (daselt-eval-test--feature))
         (ran nil)
         (fp (expand-file-name "pkg.dbl" (make-temp-file "daselt-eval" :dir))))
    (daselt-eval-test--preserving-state
      (provide feat)
      (should (featurep feat))
      (daselt-bind-with-eval-unless-init fp (lambda () (setq ran t)) feat)
      (should ran))))

;;;; `.del' files are loaded with eval-after-load too

(ert-deftest daselt-eval-del-file-deferred-until-package-load ()
  "A `.del' file must load only after its package feature is loaded.
The package feature is the containing directory's name.  `daselt-mode' loads
`.del' files through `daselt-dirs-with-eval-load-elc-or-lispcode-in-file', so
package-specific code in a `.del' is never evaluated before the package (and
its variables/keymaps) exists."
  (let* ((feat (daselt-eval-test--feature))
         (feat-name (symbol-name feat))
         ;; A package directory named after the feature, holding a `.del'.
         (root (make-temp-file "daselt-delroot" :dir))
         (pkgdir (progn (make-directory (expand-file-name feat-name root) t)
                        (expand-file-name feat-name root)))
         (delf (expand-file-name (concat feat-name ".del") pkgdir))
         (marker (intern (format "daselt-eval-del-%d-loaded"
                                 (cl-incf daselt-eval-test--n)))))
    (unwind-protect
        (progn
          (with-temp-file delf
            (insert (format "(set (quote %S) t)\n" marker)))
          (set marker nil)
          (daselt-eval-test--preserving-state
            (should-not (featurep feat))
            ;; Dispatch through the same function daselt-mode uses.
            (daselt-dirs-with-eval-load-elc-or-lispcode-in-file delf)
            ;; Not loaded yet; only registered for deferred load.
            (should-not (symbol-value marker))
            (should (assq feat after-load-alist))
            ;; Loading the package fires the deferred `.del' load.
            (daselt-eval-test--load-feature feat)
            (should (symbol-value marker))))
      (delete-directory root t))))

(ert-deftest daselt-eval-log-records-deferred-form ()
  "When `daselt-bind-eval-log' is set, deferred forms are recorded in it.
This log is what `daselt-mode' uses to tear down untriggered forms on exit."
  (let* ((feat (daselt-eval-test--feature))
         (log-sym (intern (format "daselt-eval-log-%d"
                                  (cl-incf daselt-eval-test--n))))
         (daselt-bind-eval-log log-sym)
         (fp (expand-file-name "pkg.dbl" (make-temp-file "daselt-eval" :dir))))
    (daselt-eval-test--preserving-state
      (set log-sym nil)
      (should-not (featurep feat))
      (daselt-bind-with-eval-unless-init fp (lambda () nil) feat)
      (should (alist-get feat (symbol-value log-sym))))))

;;;; End-to-end test through the real `.dbl' dispatch

(ert-deftest daselt-eval-dbl-config-deferred-until-package-load ()
  "A package's `.dbl' must be applied only after the package is loaded.
This is the headline guarantee: the bindlist is saved and a deferred
application is registered, but the target keymap is untouched until the
package's feature is loaded, at which point the binding (and the keymap
backup) appear."
  (let* ((pkg (format "daselt-eval-pkg-%d" (cl-incf daselt-eval-test--n)))
         (featsym (intern pkg))
         (pkgroot (make-temp-file "daselt-eval-root" :dir))
         (pkgdir (progn (make-directory (expand-file-name pkg pkgroot) t)
                        (expand-file-name pkg pkgroot)))
         (dbl (expand-file-name (concat pkg ".dbl") pkgdir))
         (mapsym (intern (concat pkg "-mode-map")))
         (cmdsym (intern (concat pkg "-cmd")))
         (bindlist-sym (intern (format "daselt-%s-bindlist" mapsym)))
         (backup-sym (intern (format "daselt-%s-backup" mapsym)))
         (daselt-xkb-layout 'daselt-eval-test--layout)
         (daselt-bind-translate-C-1-1--2-C-g t)
         (daselt-bind-replace-binding-strings-alist nil))
    (daselt-eval-test--preserving-state
      (unwind-protect
          (progn
            (set mapsym (make-sparse-keymap))
            (defalias cmdsym (lambda () (interactive)))
            (with-temp-file dbl
              (insert (format "(%S (\"a\" . #'%S))\n" mapsym cmdsym)))
            ;; Package not yet loaded.
            (should-not (featurep featsym))
            (daselt-dirs-save-and-with-eval-apply-bindlists-in-file dbl)
            ;; The config has been saved and a deferred application registered
            ;; for the package feature, but the keymap is still untouched.
            (should (boundp bindlist-sym))
            (should (assq featsym after-load-alist))
            (should-not (lookup-key (symbol-value mapsym) (kbd "a")))
            (should-not (boundp backup-sym))
            ;; Loading the package must trigger the deferred application.
            (daselt-eval-test--load-feature featsym)
            (should (lookup-key (symbol-value mapsym) (kbd "a")))
            (should (boundp backup-sym)))
        (delete-directory pkgroot t)
        (when (boundp mapsym) (makunbound mapsym))
        (when (fboundp cmdsym) (fmakunbound cmdsym))
        (when (boundp bindlist-sym) (makunbound bindlist-sym))
        (when (boundp backup-sym) (makunbound backup-sym))))))

(provide 'daselt-eval-test)
;;; daselt-eval-test.el ends here
