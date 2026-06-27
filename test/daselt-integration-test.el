;;; test/daselt-integration-test.el --- Integration tests for EIEIO in existing modules -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'daselt-eieio)
(require 'daselt-coords)
(require 'daselt-bind)

;; Tests for daselt-coords-p accepting EIEIO objects

(ert-deftest daselt-coords-p-accepts-eieio-object ()
  "Test that `daselt-coords-p' accepts a `daselt-coords' EIEIO object."
  (let ((c (daselt-coords :layer 1 :row 2 :col 3)))
    (should (daselt-coords-p c))))

(ert-deftest daselt-coords-p-accepts-plain-list ()
  "Test that `daselt-coords-p' still accepts plain lists."
  (should (daselt-coords-p (list 0 1 2)))
  (should (daselt-coords-p (list 1 -1 5)))
  (should-not (daselt-coords-p (list "a" "b"))))

;; Tests for daselt-bind-p accepting EIEIO objects

(ert-deftest daselt-bind-p-accepts-eieio-object ()
  "Test that `daselt-bind-p' accepts a `daselt-binding' EIEIO object."
  (let ((b (daselt-binding :suffix "a" :value 'find-file)))
    (should (daselt-bind-p b))))

(ert-deftest daselt-bind-p-accepts-cons-binding ()
  "Test that `daselt-bind-p' still accepts cons-based bindings."
  (should (daselt-bind-p (cons "a" 'find-file)))
  (should (daselt-bind-p (cons (list 0 1 2) 'find-file)))
  (should-not (daselt-bind-p "string"))
  (should-not (daselt-bind-p nil)))

;; Tests for daselt-bind-bindlist-p accepting EIEIO objects

(ert-deftest daselt-bind-bindlist-p-accepts-eieio-object ()
  "Test that `daselt-bind-bindlist-p' accepts a `daselt-bindlist' EIEIO object."
  (let ((bl (daselt-bindlist :keymap-name 'global-map)))
    (should (daselt-bind-bindlist-p bl))))

(ert-deftest daselt-bind-bindlist-p-accepts-cons-bindlist ()
  "Test that `daselt-bind-bindlist-p' still accepts list-based bindlists."
  (let ((bl (list 'global-map
                  (cons "a" 'find-file)
                  (cons "b" 'save-buffer))))
    (should (daselt-bind-bindlist-p bl))))

(provide 'daselt-integration-test)
;;; daselt-integration-test.el ends here
