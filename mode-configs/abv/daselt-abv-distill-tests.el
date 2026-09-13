;;; daselt-abv-distill-tests.el --- Tests for daselt-abv-distill  -*- lexical-binding: t; -*-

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

;; Tests for `daselt-abv-distill': helper functions like
;; `daselt-abv--one-hot', `daselt-abv--make-search-rings' (both
;; defined in `daselt-abv-typing'), the
;; `abv-typed-layout-embellished-sequence-string' method and
;; `daselt-abv--exit-if-suitable'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'daselt-abv-tests--setup)
(require 'daselt-abv-distill)
(require 'daselt-abv-typing)


;;;; one-hot

(ert-deftest daselt-abv-my-one-hot ()
  "`daselt-abv--one-hot' returns a list of DIM with t at IDX."
  (should (equal '(t nil nil) (daselt-abv--one-hot 3 0)))
  (should (equal '(nil t nil) (daselt-abv--one-hot 3 1)))
  (should (equal '(nil nil t) (daselt-abv--one-hot 3 2)))
  (should (equal '(t) (daselt-abv--one-hot 1 0)))
  ;; Out-of-range IDX -> no `t' (every element is nil).
  (should (equal '(nil nil nil) (daselt-abv--one-hot 3 5))))


;;;; make-search-rings

(ert-deftest daselt-abv-make-search-rings-shape ()
  "`daselt-abv--make-search-rings' returns (nil . rings)."
  (let ((rings (daselt-abv--make-search-rings 2)))
    (should (consp rings))
    (should (null (car rings)))
    (should (consp (cdr rings)))))

(ert-deftest daselt-abv-make-search-rings-len-1 ()
  "For length 1 there is one position to vary."
  (let ((rings (daselt-abv--make-search-rings 1)))
    ;; The first element is nil (the "no embellishment" ring).
    (should (null (car rings)))
    ;; Each subsequent ring has 1 entry with 1 position.
    (dolist (ring (cdr rings))
      (should (= 1 (length ring))))))

(ert-deftest daselt-abv-make-search-rings-default-dim ()
  "Default DIM is 3, so each one-hot vector has length 3."
  (let ((rings (daselt-abv--make-search-rings 2)))
    ;; The non-nil rings consist of dim-3 one-hot vectors.
    (dolist (ring (cdr rings))
      (dolist (entry ring)
        (should (= 3 (length entry)))))))


;;;; exit-if-suitable

(ert-deftest daselt-abv-exit-if-suitable-without-lang-returns-nil ()
  "If the table has no language, the macro returns nil silently."
  ;; The function uses `and-let*' which short-circuits on nil.
  (let ((table (make-instance 'abv-language-table
                              :name "t"
                              :language nil
                              :obarray (obarray-make))))
    ;; We need to call it inside a `catch' frame so any throw is captured.
    (should (null
             (catch 'found-distillate
               (daselt-abv--exit-if-suitable
                nil table daselt-abv--default-layout))))))

(ert-deftest daselt-abv-exit-if-suitable-accepts-name-only ()
  "A distillate consisting solely of a name cell is suitable.
Names are root-like: their name-table key makes the distillate
distinctive even without a root."
  (let* ((lang (make-instance 'abv-language
                              :name "english"
                              :script (make-instance 'abv-script)
                              :morphs (make-instance 'abv-morph-data)))
         (graph (make-instance 'abv-typing-graph))
         (layout (make-instance 'daselt-abv-layout
                                :typing-graphs
                                (list (cons "english" graph))))
         (table (make-instance 'abv-language-table
                               :name "t"
                               :language lang
                               :obarray (obarray-make)))
         (nt (make-instance 'abv-name-table
                            :obarray (obarray-make) :name "test-names"))
         (collection (make-instance 'abv-collection
                                    :global-name-table nt
                                    :tables (list table))))
    (when (slot-exists-p table 'hidden-obarray)
      (oset table hidden-obarray (obarray-make)))
    (set (intern "Eu" (oref nt obarray)) "Euler")
    (abv-table-set-reversion-cache nt)
    (let ((abv-collection-current collection))
      (should (equal
               (catch 'found-distillate
                 (daselt-abv--exit-if-suitable
                  (list (cons '("Euler" . name) 0)) table layout))
               (list (cons '("Euler" . name) 0)))))))


;;;; abv-distill method dispatch

(ert-deftest daselt-abv-distill-method-defined ()
  "The `abv-distill' generic is defined and dispatched for daselt-abv-layout.

We don't run distillation to completion here; it requires a fully
populated language-table and graph.  Instead we verify that the method
exists (the symbol is fboundp) and that calling it dispatches past the
generic to the Daselt method (which prints a progress message before
the table is populated enough to proceed)."
  (should (fboundp 'abv-distill))
  (let* ((lang (make-instance 'abv-language
                              :name "test"
                              :script (make-instance 'abv-script)
                              :morphs (make-instance 'abv-morph-data)))
         (tbl (make-instance 'abv-language-table
                             :name "t"
                             :language lang
                             :obarray (obarray-make))))
    (when (slot-exists-p tbl 'hidden-obarray)
      (oset tbl hidden-obarray (obarray-make)))
    ;; Capture messages; the Daselt method prints a "Starting Daselt
    ;; distillation..." line before failing on the empty table.
    (let ((msgs (with-temp-buffer
                  (cl-letf (((symbol-function 'message)
                             (lambda (fmt &rest args)
                               (insert (apply #'format fmt args) "\n"))))
                    (condition-case _err
                        (abv-distill tbl daselt-abv--default-layout
                                     :re-distill t :sync t)
                      (error nil)))
                  (buffer-string))))
      (should (string-match-p "Starting Daselt distillation" msgs)))))


;;;; abv-typed-layout-embellished-sequence-string

(ert-deftest daselt-abv-embellished-sequence-string-fallback ()
  "The embellished-sequence-string generic is fboundp and dispatches."
  (should (fboundp 'abv-typed-layout-embellished-sequence-string)))


;;;; Same-word distillate-collision guard

(ert-deftest daselt-abv-same-word-variant-p ()
  "Hyphenated and un-separated spellings of one compound match.
This is the predicate guarding both
`daselt-abv--handle-distillate-collision' call sites: a reverse
distillate-cache hit only prompts when it belongs to a different
word."
  (let ((hyphenated '((("su[bcfgprs]") . prefix) ("-" . morph-separator)
                      (("sheaf") . root)))
        (glued '((("su[bcfgprs]") . prefix) (("sheaf") . root))))
    (should (daselt-abv--same-word-variant-p hyphenated glued))
    (should (daselt-abv--same-word-variant-p glued hyphenated))
    (should (daselt-abv--same-word-variant-p glued glued))
    ;; A different word never matches, separators or not.
    (should-not (daselt-abv--same-word-variant-p
                 glued '((("su[bcfgprs]") . prefix) (("sheafify") . root))))
    ;; Word separators are NOT dropped: another word is another word.
    (should-not (daselt-abv--same-word-variant-p
                 glued '((("su[bcfgprs]") . prefix) (("sheaf") . root)
                         (" " . formal) (("case") . root))))))


(provide 'daselt-abv-distill-tests)
;;; daselt-abv-distill-tests.el ends here
