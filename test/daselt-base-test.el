;;; test/daselt-base-test.el --- Tests for daselt-base -*- lexical-binding: t; -*-

;; `daselt-base' is the utility library the rest of d-emacs builds on.  These
;; tests cover the pure helpers (file-name utilities, symbol munging,
;; indexing, region reading) that the other modules rely on.

;;; Code:

(require 'ert)
(require 'daselt-base)

;;;; File-name utilities

(ert-deftest daselt-base-containing-directory-base-name ()
  "`containing-directory-base-name' returns the immediate parent dir name."
  (should (equal (daselt-base-containing-directory-base-name "/a/b/c.dbl")
                 "b"))
  (should (equal (daselt-base-containing-directory-base-name
                  "/x/y/pkg/special.dbl")
                 "pkg")))

;;;; Symbol construction

(ert-deftest daselt-base-intern-from-parts ()
  "`intern-from-parts' joins parts with `-' and interns the result."
  (should (eq (daselt-base-intern-from-parts "a" "b" "c")
              'a-b-c))
  (should (eq (daselt-base-intern-from-parts "daselt" "org-mode-map" "bindlist")
              'daselt-org-mode-map-bindlist)))

(ert-deftest daselt-base-namecore ()
  "`namecore' extracts the substring between a prefix and suffix."
  (should (equal (daselt-base-namecore 'daselt-xkb-main-layout
                                        "daselt-xkb-" "-layout")
                 "main"))
  ;; When the prefix matches, only the part after it is returned.
  (should (equal (daselt-base-namecore 'bar-foo "bar-")
                 "foo")))

;;;; Indexing

(ert-deftest daselt-base-cardinal ()
  "`cardinal' produces a range of integers."
  (should (equal (daselt-base-cardinal 0) nil))
  (should (equal (daselt-base-cardinal 3) '(0 1 2)))
  (should (equal (daselt-base-cardinal 3 t) '(1 2 3))))

(ert-deftest daselt-base-index ()
  "`index' pairs each element with its position."
  (should (equal (daselt-base-index '(a b)) '((0 . a) (1 . b))))
  (should (equal (daselt-base-index '(a b) t) '((1 . a) (2 . b)))))

;;;; Region reading

(ert-deftest daselt-base-read-region ()
  "`read-region' reads the marked region as a Lisp expression."
  (with-temp-buffer
    (insert "(global-map (\"a\" . find-file))\n")
    (goto-char (point-min))
    (mark-sexp)
    (should (equal (daselt-base-read-region)
                   '(global-map ("a" . find-file))))))

(provide 'daselt-base-test)
;;; daselt-base-test.el ends here
