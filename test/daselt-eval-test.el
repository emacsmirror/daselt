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
;;   * the end-to-end path through the configuration object's
;;     bindlist entries (`daselt-configuration-apply-bindlist-entry').

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'daselt-bind)
(require 'daselt-configuration)
(require 'daselt-coords)
(require 'daselt-base)

;; Declare these as special so that `let'-bindings in the tests below
;; are dynamic even in the byte-compiled test file (the compiler does
;; not load the defining libraries, so without these declarations the
;; bindings would be lexical and invisible to the code under test).
(defvar daselt-xkb-layout)
(defvar daselt-bind-translate-C-1-1--2-C-g)
(defvar daselt-bind-replace-binding-strings-alist)
(defvar daselt-bind-eval-log)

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
  "Run BODY, then restore `after-load-alist', `features' and `load-path'.
Also restore Daselt's deferred-eval bookkeeping."
  (declare (indent 0) (debug t))
  `(let ((--ael after-load-alist)
         (--feats features)
         (--lp load-path)
         (--reg daselt-bind--deferred-registry)
         (--gen daselt-bind--eval-generation))
     (unwind-protect
         (progn ,@body)
       (setq after-load-alist --ael
             features --feats
             load-path --lp
             daselt-bind--deferred-registry --reg
             daselt-bind--eval-generation --gen))))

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

;;;; Compiled package code in the configuration object

(ert-deftest daselt-eval-embedded-code-effective-when-loaded ()
  "The compiled code of a loaded package applies at once.
The `.el' files of `mode-configs' are compiled and embedded by
`daselt-configuration-import-compiled-code'; applying the
configuration evaluates the code of every package whose feature
is loaded immediately, and defers the rest until its feature
loads."
  (let* ((pkg (intern (format "daselt-eval-code-%d"
                              (cl-incf daselt-eval-test--n))))
         (marker (intern (format "daselt-eval-code-%d-ran"
                                 daselt-eval-test--n)))
         (package (daselt-package-config :name pkg))
         (config (daselt-configuration)))
    (set marker nil)
    (daselt-configuration-update-package config package)
    (push (format "mode-configs/%s/%s.el" pkg pkg)
          (slot-value package 'lisp-files))
    (setf (slot-value config 'code)
          `((,(format "mode-configs/%s/%s.el" pkg pkg)
             . ((type . byte)
                (forms . ((set (quote ,marker) t)))))))
    (unwind-protect
        (progn
          (should-not (symbol-value marker))
          ;; Deferrred while the package's feature is unloaded...
          (should (= (daselt-configuration-eval-code config) 1))
          (should-not (symbol-value marker))
          (should (assq pkg after-load-alist))
          ;; ...and evaluated once the feature is provided.
          (provide pkg)
          (should (symbol-value marker)))
      (when (boundp marker) (makunbound marker))
      (setq features (delq pkg features)))))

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

;;;; Teardown safety of deferred forms

(ert-deftest daselt-eval-teardown-removes-only-daselt-forms ()
  "Teardown removes Daselt's deferred forms and leaves others alone.
A user `with-eval-after-load' form that merely mentions `daselt' in
its body must survive `daselt-bind--remove-from-after-load-alist'
\(the old teardown deleted every form whose disassembly contained the
string \"daselt\")."
  (let* ((feat (daselt-eval-test--feature))
         (daselt-ran 0)
         (user-ran nil)
         (fp (expand-file-name "pkg.dbl" (make-temp-file "daselt-eval" :dir))))
    (daselt-eval-test--preserving-state
      (daselt-bind-with-eval-unless-init
       fp (lambda () (cl-incf daselt-ran)) feat)
      ;; A user form whose body mentions "daselt".
      (with-eval-after-load feat
        (setq user-ran 'daselt-user-config))
      (should (assq feat after-load-alist))
      (daselt-bind--remove-from-after-load-alist)
      (should (= daselt-ran 0))
      ;; Loading the feature afterwards fires the user's form but not
      ;; Daselt's cancelled one.
      (daselt-eval-test--load-feature feat)
      (should (= daselt-ran 0))
      (should (eq user-ran 'daselt-user-config)))))

(ert-deftest daselt-eval-teardown-disables-leaked-forms ()
  "A deferred form that escapes identity removal must never run.
Lost bookkeeping is simulated by clearing the registry before
teardown; the generation gate must still disable the leaked thunk."
  (let* ((feat (daselt-eval-test--feature))
         (ran 0)
         (fp (expand-file-name "pkg.dbl" (make-temp-file "daselt-eval" :dir))))
    (daselt-eval-test--preserving-state
      (daselt-bind-with-eval-unless-init
       fp (lambda () (cl-incf ran)) feat)
      ;; Simulate lost bookkeeping: teardown can no longer find the
      ;; entry by identity.
      (setq daselt-bind--deferred-registry nil)
      (daselt-bind--remove-from-after-load-alist)
      (daselt-eval-test--load-feature feat)
      (should (= ran 0)))))

(ert-deftest daselt-eval-teardown-fresh-forms-still-run ()
  "After teardown, newly registered deferred forms run normally.
This pins the on/off/on toggle cycle of `daselt-mode'."
  (let* ((feat1 (daselt-eval-test--feature))
         (feat2 (daselt-eval-test--feature))
         (ran1 0)
         (ran2 0)
         (fp1 (expand-file-name "pkg1.dbl" (make-temp-file "daselt-eval" :dir)))
         (fp2 (expand-file-name "pkg2.dbl" (make-temp-file "daselt-eval" :dir))))
    (daselt-eval-test--preserving-state
      (daselt-bind-with-eval-unless-init
       fp1 (lambda () (cl-incf ran1)) feat1)
      (daselt-bind--remove-from-after-load-alist)
      (daselt-bind-with-eval-unless-init
       fp2 (lambda () (cl-incf ran2)) feat2)
      (daselt-eval-test--load-feature feat1)
      (should (= ran1 0))
      (daselt-eval-test--load-feature feat2)
      (should (= ran2 1)))))

(defvar daselt-eval-test-map nil)

(ert-deftest daselt-eval-reset-variables-restores-keymaps-in-place ()
  "Teardown undoes applied bindings in the original keymap object.
Minor mode alists hold the object itself, so it must be the same
object afterwards, without the bindings Daselt added (including
prefix chains created by multi-key bindings)."
  (let* ((map (make-sparse-keymap))
         (daselt-eval-test-map map)
         (daselt-bind--backed-up-variables nil)
         (daselt-bind-translate-keys nil))
    (define-key map "a" #'ignore)
    (unwind-protect
        (progn
          ;; Translating locations needs layout data; stub it to
          ;; return string locations as they are.
          (cl-letf (((symbol-function 'daselt-bind-string)
                     (lambda (bind &rest args)
                       (if args (list (car bind)) (format "%s" (car bind))))))
            (daselt-bind-apply-bindlist
             '(daselt-eval-test-map ("N e x t" . #'forward-char)
                                    ("a" . #'backward-char))))
          (should (keymapp (lookup-key map "N")))
          (daselt-configuration-reset-variables)
          (should (eq daselt-eval-test-map map))
          (should-not (lookup-key map "N"))
          (should (eq (lookup-key map "a") #'ignore))
          (should-not (boundp 'daselt-daselt-eval-test-map-backup)))
      (when (boundp 'daselt-daselt-eval-test-map-backup)
        (makunbound 'daselt-daselt-eval-test-map-backup)))))

(ert-deftest daselt-eval-reset-variables-only-restores-recorded-backups ()
  "`daselt-configuration-reset-variables' restores recorded backups only.
A user variable that merely matches the old `daselt-.*-backup'
apropos pattern must not be turned into a restore source."
  (let ((user-backup 'daselt-eval-user-backup)
        (orig 'daselt-eval-orig)
        (backup 'daselt-eval-daselt-orig-backup))
    (set user-backup 42)
    (set orig 1)
    (set backup 99)
    (push (cons backup orig) daselt-bind--backed-up-variables)
    (unwind-protect
        (progn
          (daselt-configuration-reset-variables)
          ;; The recorded backup restored its original...
          (should (= (symbol-value orig) 99))
          (should-not (boundp backup))
          ;; ...while the pattern-matching user variable is untouched.
          (should (boundp user-backup))
          (should (= (symbol-value user-backup) 42))
          (should-not (boundp 'daselt-eval-user)))
      (when (boundp user-backup) (makunbound user-backup))
      (when (boundp orig) (makunbound orig))
      (when (boundp backup) (makunbound backup))
      (when (boundp 'daselt-eval-user) (makunbound 'daselt-eval-user))
      (setq daselt-bind--backed-up-variables nil))))

;;;; End-to-end test through the configuration object

(ert-deftest daselt-eval-dbl-config-deferred-until-package-load ()
  "A package's bindlist entry must be applied only after the package is loaded.
This is the headline guarantee: the bindlist is saved and a deferred
application is registered, but the target keymap is untouched until the
package's feature is loaded, at which point the binding (and the keymap
backup) appear."
  (let* ((pkg (format "daselt-eval-pkg-%d" (cl-incf daselt-eval-test--n)))
         (featsym (intern pkg))
         (mapsym (intern (concat pkg "-mode-map")))
         (cmdsym (intern (concat pkg "-cmd")))
         (bindlist-sym (intern (format "daselt-%s-bindlist" mapsym)))
         (backup-sym (intern (format "daselt-%s-backup" mapsym)))
         (package (daselt-package-config :name featsym))
         (entry (daselt-config-entry
                 :form `(,mapsym ("a" . #',cmdsym))
                 :kind 'normal
                 :source-file (format "mode-configs/%s/%s.dbl" pkg pkg)))
         (daselt-xkb-layout 'daselt-eval-test--layout)
         (daselt-bind-translate-C-1-1--2-C-g t)
         (daselt-bind-replace-binding-strings-alist nil))
    (daselt-eval-test--preserving-state
      (unwind-protect
          (progn
            (set mapsym (make-sparse-keymap))
            (defalias cmdsym (lambda () (interactive)))
            ;; Package not yet loaded.
            (should-not (featurep featsym))
            (daselt-configuration-apply-bindlist-entry package entry t)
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
        (when (boundp mapsym) (makunbound mapsym))
        (when (fboundp cmdsym) (fmakunbound cmdsym))
        (when (boundp bindlist-sym) (makunbound bindlist-sym))
        (when (boundp backup-sym) (makunbound backup-sym))))))

(provide 'daselt-eval-test)
;;; daselt-eval-test.el ends here
