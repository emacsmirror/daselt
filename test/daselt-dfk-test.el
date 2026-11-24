;;; test/daselt-dfk-test.el --- Tests for daselt-dfk -*- lexical-binding: t; -*-

;; `daselt-dfk' generates Dual-Function-Keys configurations from Daselt
;; coordinates.  These tests cover the pure "datum" helpers used to turn a
;; key signal or coordinate into a dfk layer token.

;;; Code:

(require 'ert)
(require 'daselt-dfk)

;;;; `daselt-dfk--datum-p'

(ert-deftest daselt-dfk-datum-p-strings ()
  "A signal string is a datum."
  (should (daselt-dfk--datum-p "a"))
  (should (daselt-dfk--datum-p "BackSpace")))

(ert-deftest daselt-dfk-datum-p-coordinates ()
  "A coordinate list is a datum."
  (should (daselt-dfk--datum-p '(0 1 2))))

(ert-deftest daselt-dfk-datum-p-list-of-coordinates ()
  "A list of coordinate lists is a datum."
  (should (daselt-dfk--datum-p '((0 1 2) (0 0 0)))))

(ert-deftest daselt-dfk-datum-p-nil ()
  "nil is not a datum."
  (should-not (daselt-dfk--datum-p nil)))

;;;; `daselt-dfk-datum-to-string'

(ert-deftest daselt-dfk-datum-to-string-passes-through-plain-signal ()
  "A plain signal string round-trips through `datum-to-string'."
  (should (equal (daselt-dfk-datum-to-string "a") "a")))

(ert-deftest daselt-dfk-datum-to-string-rejects-non-datum ()
  "A non-datum must signal an error rather than silently returning junk."
  (should-error (daselt-dfk-datum-to-string 'not-a-datum)))

(provide 'daselt-dfk-test)
;;; daselt-dfk-test.el ends here
