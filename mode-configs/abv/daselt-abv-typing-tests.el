;;; daselt-abv-typing-tests.el --- Tests for daselt-abv-typing  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Alexander Praehauser

;; Author: Alexander Praehauser <ahprae@protonmail.com>
;; Keywords: abbrev

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Tests for `daselt-abv-typing': `abv-set-typings' specializations,
;; `daselt-abv--assign-one', `abv-typed-layout-type-root' and the
;; morph-typing/sequence-string methods.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'daselt-abv-tests--setup)
(require 'daselt-abv-typing)


;;;; Helpers

(defun daselt-abv-typing-tests--make-placevals ()
  "Return a small set of paired placevals for tests."
  '(((1 0 1) . "a") ((2 0 1) . "A")
    ((1 0 2) . "b") ((2 0 2) . "B")
    ((1 0 -1) . "c") ((2 0 -1) . "C")
    ((1 0 -2) . "d") ((2 0 -2) . "D")))


;;;; abv-set-typings (placevals list specialization)

(ert-deftest daselt-abv-set-typings-placevals-assigns-affixes ()
  "`abv-set-typings' (placevals, stats) assigns coords to affixes."
  (let* ((placevals (daselt-abv-typing-tests--make-placevals))
         (stats '(("ab" . 5) ("cd" . 3)))
         (table (make-hash-table :test 'equal))
         (layout daselt-abv--default-layout)
         (result (abv-set-typings placevals stats
                                  :table table
                                  :reset t
                                  :layout layout)))
    ;; Both affixes should have been assigned.
    (should (gethash "ab" table))
    (should (gethash "cd" table))
    ;; The result is an alist of (affix . coord).
    (should (consp result))
    ;; Each assigned coord is a triple.
    (should (= 3 (length (gethash "ab" table))))
    (should (= 3 (length (gethash "cd" table))))))

(ert-deftest daselt-abv-set-typings-placevals-reset-skip-existing ()
  "When RESET is nil, already-tabled affixes are skipped."
  (let* ((placevals (daselt-abv-typing-tests--make-placevals))
         (stats '(("ab" . 5)))
         (table (make-hash-table :test 'equal))
         (layout daselt-abv--default-layout))
    ;; Pre-populate.
    (puthash "ab" '(9 9 9) table)
    (let ((result (abv-set-typings placevals stats
                                   :table table
                                   :reset nil
                                   :layout layout)))
      ;; Result is empty; table unchanged for "ab".
      (should (null (alist-get "ab" result)))
      (should (equal '(9 9 9) (gethash "ab" table))))))


;;;; abv-typed-layout-morph-typing-string

(ert-deftest daselt-abv-morph-typing-string-nil-returns-empty ()
  "Nil typing returns the empty string."
  (let* ((lang (make-instance 'abv-language
                               :name "test"
                               :script (make-instance 'abv-script)
                               :morphs (make-instance 'abv-morph-data)))
         (layout daselt-abv--default-layout)
         (morph '("nothing-assigned-here" . root)))
    ;; With no graph in the layout, lookup yields nil -> "".
    (should (string= ""
                     (abv-typed-layout-morph-typing-string morph layout lang)))))

(ert-deftest daselt-abv-morph-typing-string-special-coords ()
  "Special coords (4 2 0) and (6 2 0) translate to Unicode separators."
  (let* ((lang (make-instance 'abv-language
                               :name "test"
                               :script (make-instance 'abv-script)
                               :morphs (make-instance 'abv-morph-data)))
         (layout daselt-abv--default-layout)
         (morph '("anything" . root))
         ;; Trick: bind `abv-typed-layout-morph-typing' via cl-labels.
         (orig-fn (symbol-function 'abv-typed-layout-morph-typing)))
    (unwind-protect
        (progn
          (fset 'abv-typed-layout-morph-typing
                (lambda (&rest _) (make-instance 'abv-rich-value :plain-value '(4 2 0))))
          (should (string= "␠" (abv-typed-layout-morph-typing-string morph layout lang)))
          (fset 'abv-typed-layout-morph-typing
                (lambda (&rest _) (make-instance 'abv-rich-value :plain-value '(6 2 0))))
          (should (string= "␟" (abv-typed-layout-morph-typing-string morph layout lang))))
      (fset 'abv-typed-layout-morph-typing orig-fn))))


;;;; abv-typed-layout-type-root

(ert-deftest daselt-abv-type-root-returns-existing-when-not-reset ()
  "Without :reset, an existing entry is returned as-is."
  (let* ((layout daselt-abv--default-layout)
         (table (make-hash-table :test 'equal))
         (existing '((1 0 1) (1 0 2))))
    (puthash "foo" existing table)
    (should (equal existing
                   (abv-typed-layout-type-root layout "foo" table)))))

(ert-deftest daselt-abv-type-root-types-short-root ()
  "Short (< 3 chars) roots produce a coordinate assignment on reset."
  (let* ((layout daselt-abv--default-layout)
         (table (make-hash-table :test 'equal)))
    (let ((result (abv-typed-layout-type-root layout "ab" table)))
      (should result)
      (should (listp result))
      ;; The assigned value is stored in the table.
      (should (equal result (gethash "ab" table))))))


;;;; abv-set-typings (layout method) requires LANGUAGE

(ert-deftest daselt-abv-set-typings-layout-errors-without-language ()
  "Calling `abv-set-typings' (layout, list) without LANGUAGE signals error."
  (let ((layout daselt-abv--default-layout))
    (should-error (abv-set-typings layout '(("ab" . 5)))
                  :type 'user-error)))


(provide 'daselt-abv-typing-tests)
;;; daselt-abv-typing-tests.el ends here
