;;; test/daselt-dirs-test.el --- Tests for daselt-dirs -*- lexical-binding: t; -*-

;; `daselt-dirs' provides the machinery that reads and acts on Daselt's
;; config files.  These tests cover the two primitives that every config
;; dispatcher is built on: per-sexp iteration over a file, and `.del' loading.

;;; Code:

(require 'ert)
(require 'daselt-dirs)
(require 'daselt-base)

;; Markers set by loaded code.  Declared special so that `setq' inside a
;; loaded file mutates the same cell the tests read.
(defvar daselt-dirs-test--loaded nil)
(defvar daselt-dirs-test--picked nil)

;;;; `daselt-dirs-act-on-sexps-in-file'

(ert-deftest daselt-dirs-act-on-sexps-collects ()
  "All top-level lists in the file are processed, results collected in order."
  (let ((f (make-temp-file "daselt-sexps" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file f
            (insert "(a 1)\n(b 2)\n(c 3)\n"))
          (should (equal
                   (daselt-dirs-act-on-sexps-in-file
                    f (lambda () (daselt-base-read-region)))
                   '((a 1) (b 2) (c 3)))))
      (delete-file f))))

(ert-deftest daselt-dirs-act-on-sexps-empty-file ()
  "An empty file yields no results."
  (let ((f (make-temp-file "daselt-empty" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file f (insert ""))
          (should-not
           (daselt-dirs-act-on-sexps-in-file
            f (lambda () (daselt-base-read-region)))))
      (delete-file f))))

;;;; `daselt-dirs-load-elc-or-lispcode-in-file'

(ert-deftest daselt-dirs-load-elc-or-lispcode-loads-source ()
  "With no `.elc', the `.del' source is loaded."
  (let ((f (make-temp-file "daselt-code" nil ".del")))
    (unwind-protect
        (progn
          (with-temp-file f (insert "(setq daselt-dirs-test--loaded 42)\n"))
          (let ((daselt-dirs-test--loaded nil))
            (daselt-dirs-load-elc-or-lispcode-in-file f)
            (should (eq daselt-dirs-test--loaded 42))))
      (delete-file f))))

(ert-deftest daselt-dirs-load-elc-or-lispcode-prefers-elc ()
  "When a byte-compiled `.elc' exists next to the `.del', it is preferred."
  (let* ((base (make-temp-name "/tmp/daselt-pref"))
         (delf (concat base ".del"))
         (elcf (concat (file-name-sans-extension delf) ".elc")))
    (unwind-protect
        (progn
          ;; Source that sets the `compiled' marker.  Compile it to a real
          ;; `.elc' using the same destination convention that
          ;; `daselt-dirs-load-elc-or-lispcode-in-file' looks for
          ;; (`<base>.elc', not `<base>.del.elc').
          (with-temp-file delf (insert "(setq daselt-dirs-test--picked 'compiled)\n"))
          (let ((byte-compile-dest-file-function
                 (lambda (fn) (concat (file-name-sans-extension fn) ".elc"))))
            (should (byte-compile-file delf)))
          (should (file-exists-p elcf))
          ;; Now make the source set a different marker, so loading the source
          ;; would yield `source' while the `.elc' yields `compiled'.
          (with-temp-file delf (insert "(setq daselt-dirs-test--picked 'source)\n"))
          (let ((daselt-dirs-test--picked nil))
            (daselt-dirs-load-elc-or-lispcode-in-file delf)
            (should (eq daselt-dirs-test--picked 'compiled))))
      (dolist (p (list delf elcf))
        (when (file-exists-p p) (delete-file p))))))

(provide 'daselt-dirs-test)
;;; daselt-dirs-test.el ends here
