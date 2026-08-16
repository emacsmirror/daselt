;;; test/daselt-bind-test.el --- Tests for daselt-bind -*- lexical-binding: t; -*-

;; `daselt-bind' reads, elaborates and applies key bindings expressed in
;; Daselt's coordinate notation.  These tests cover the binding/bindlist
;; predicates and `daselt-bind-head' -- the structural primitives that every
;; config-file dispatcher relies on.

;;; Code:

(require 'ert)
(require 'daselt-bind)

;;;; `daselt-bind-p'

(ert-deftest daselt-bind-p-suffix-binding ()
  "A (\"key\" . value) cons is a binding."
  (should (daselt-bind-p '("a" . find-file))))

(ert-deftest daselt-bind-p-coords-binding ()
  "A ((layer row col) . value) cons is a binding."
  (should (daselt-bind-p '((0 1 2) . find-file)))
  (should (daselt-bind-p '(("C-" . (4 0 -2)) . org-todo))))

(ert-deftest daselt-bind-p-rejects-non-bindings ()
  "Strings, nil and plain symbols are not bindings."
  (should-not (daselt-bind-p "a"))
  (should-not (daselt-bind-p nil))
  (should-not (daselt-bind-p 'global-map)))

;;;; `daselt-bind-head'

(ert-deftest daselt-bind-head-headed-bindlist ()
  "A bindlist whose first element isn't a binding reports it as the head."
  (should (eq (daselt-bind-head '(global-map ("a" . x)))
              'global-map)))

(ert-deftest daselt-bind-head-headless-bindlist ()
  "A bindlist that starts with a binding has no head."
  (should-not (daselt-bind-head '(("a" . x) ("b" . y)))))

(ert-deftest daselt-bind-head-double-headed ()
  "A bindlist may carry an eval-condition head before the keymap head."
  (should (equal (daselt-bind-head
                  '((C- (1 1 -2)) (global-map ("a" . x))))
                 '(C- (1 1 -2)))))

;;;; `daselt-bind-bindlist-p'

(ert-deftest daselt-bind-bindlist-p-cons ()
  "A list of (keymap bindings...) is recognised as a bindlist."
  (should (daselt-bind-bindlist-p
           '(global-map ("a" . find-file) ("b" . save-buffer)))))

(ert-deftest daselt-bind-bindlist-p-rejects-garbage ()
  "Non-bindlist data is rejected."
  (should-not (daselt-bind-bindlist-p "global-map"))
  (should-not (daselt-bind-bindlist-p nil)))

(ert-deftest daselt-bind-bindlist-p-eieio ()
  "An EIEIO `daselt-bindlist' object is recognised."
  (require 'daselt-eieio)
  (should (daselt-bind-bindlist-p (daselt-bindlist :keymap-name 'global-map))))

(provide 'daselt-bind-test)
;;; daselt-bind-test.el ends here
