;;; test/daselt-load-test.el --- Smoke tests: d-emacs loads error-free -*- lexical-binding: t; -*-

;; These tests verify the first of d-emacs' core guarantees: that the package
;; and every one of its modules can be required without signalling an error.
;;
;; A full `daselt-mode' start-up is intentionally *not* exercised here because
;; it depends on resources that are not available in a batch/CI environment
;; (the system xkb layout at `/usr/share/X11/xkb/symbols/dxkb', the `redaselt'
;; shell script, an interactive `completing-read' for the layout, an X display,
;; etc.).  Instead we assert the strongest thing that *can* be guaranteed
;; portably: every feature loads and the public entry points are defined.

;;; Code:

(require 'ert)

;;;; Helpers

(defun daselt-load-test--load-each (features)
  "Require each of FEATURES, returning the list of any that failed to load.
A feature \"fails\" if `require' signals an error or if it is not present
afterwards."
  (let (failed)
    (dolist (feat features)
      (condition-case _err
          (require feat)
        (error (push feat failed)))
      (unless (featurep feat)
        (unless (memq feat failed)
          (push feat failed))))
    (nreverse failed)))

;;;; The list of modules that make up d-emacs.

(defconst daselt-load-test--modules
  '(daselt-base
    daselt-eieio
    daselt-coords
    daselt-xkb
    daselt-dfk
    daselt-bind
    daselt-dirs
    daselt-cache
    daselt-mode
    ;; `daselt-tri' and the umbrella `daselt' are not pulled in by the core
    ;; load chain, so we require them explicitly below.
    daselt-tri
    daselt)
  "Every module that ships with d-emacs.")

;;;; Tests

(ert-deftest daselt-load-all-modules ()
  "Every d-emacs module must `require' without signalling an error.
This is the foundational \"starts error-free\" guarantee."
  (let ((failed (daselt-load-test--load-each daselt-load-test--modules)))
    (should (null failed))))

(ert-deftest daselt-load-umbrella-provides-daselt ()
  "Requiring the umbrella `daselt' must (provide 'daselt)."
  (require 'daselt)
  (should (featurep 'daselt)))

(ert-deftest daselt-load-umbrella-pulls-in-core ()
  "The umbrella `daselt' must load the core modules it documents."
  (require 'daselt)
  (dolist (core '(daselt-base daselt-eieio daselt-coords daselt-xkb
                              daselt-dfk daselt-bind daselt-dirs
                              daselt-cache daselt-mode))
    (should (featurep core))))

(ert-deftest daselt-load-public-entry-points-bound ()
  "The user-facing entry points must be defined after loading d-emacs."
  (require 'daselt)
  (require 'daselt-mode)
  (should (fboundp 'daselt-mode))           ; the minor mode itself
  (should (commandp 'daselt-mode))
  (should (boundp 'daselt-mode-map))
  (should (keymapp daselt-mode-map)))

(ert-deftest daselt-load-pkg-configs-directory-predicate ()
  "`daselt-mode--pkg-configs-directory-test' must reject bad directories.
This predicate guards mode start-up, so it must be total and conservative."
  (require 'daselt-mode)
  (should-not (daselt-mode--pkg-configs-directory-test nil))
  (should-not (daselt-mode--pkg-configs-directory-test "/nonexistent-dir-xyz/"))
  ;; A directory that exists but lacks the `daselt-mode/' subdirectory.
  (let ((dir (make-temp-file "daselt-pkgtest" :dir)))
    (unwind-protect
        (should-not (daselt-mode--pkg-configs-directory-test dir))
      (delete-directory dir t))))

(provide 'daselt-load-test)
;;; daselt-load-test.el ends here
