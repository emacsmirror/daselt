;;; daselt-abv-ergonomics-tests.el --- Tests for daselt-abv-ergonomics  -*- lexical-binding: t; -*-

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

;; Tests for `daselt-abv-ergonomics': ergonomic cost, hand/finger
;; predicates, candidate filtering/scoring and the reverse index.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'daselt-abv-tests--setup)
(require 'daselt-abv-ergonomics)

(defun daselt-abv-tests--approx-equal (a b &optional tolerance)
  "Return non-nil if A and B are within TOLERANCE (default 1e-9)."
  (let ((eps (or tolerance 1e-9)))
    (< (abs (- a b)) eps)))


;;;; Ergonomic cost

(ert-deftest daselt-abv-erg-score-home-row-cheapest ()
  "Home row on layer 1 has zero row and layer penalty."
  (let ((score (daselt-abv--erg-score '(1 0 1))))
    (should (numberp score))
    ;; row-pen=0, layer-pen=0, col-pen=1.0
    (should (= score 1.0))))

(ert-deftest daselt-abv-erg-score-monotonic-with-distance ()
  "Outer columns and layers cost more."
  (let ((home (daselt-abv--erg-score '(1 0 1)))
        (far-col (daselt-abv--erg-score '(1 0 5)))
        (off-row (daselt-abv--erg-score '(1 1 1)))
        (upper-layer (daselt-abv--erg-score '(2 0 1))))
    (should (< home far-col))
    (should (< home off-row))
    (should (< home upper-layer))))

(ert-deftest daselt-abv-erg-score-row-penalty ()
  "Non-zero row adds 0.6."
  (let ((home (daselt-abv--erg-score '(1 0 1)))
        (upper-row (daselt-abv--erg-score '(1 1 1)))
        (lower-row (daselt-abv--erg-score '(1 -1 1))))
    (should (< home upper-row))
    (should (< home lower-row))
    (should (daselt-abv-tests--approx-equal (- upper-row home) 0.6))))


;;;; Hand / finger / roll helpers

(ert-deftest daselt-abv-hand ()
  "`daselt-abv--hand' detects left/right column."
  (should (eq 'left (daselt-abv--hand '(1 0 -2))))
  (should (eq 'right (daselt-abv--hand '(1 0 3))))
  (should (null (daselt-abv--hand '(1 0 0)))))

(ert-deftest daselt-abv-cross-hand ()
  "`daselt-abv--cross-hand' is true for opposite hands."
  (should (daselt-abv--cross-hand '(1 0 -1) '(1 0 1)))
  (should-not (daselt-abv--cross-hand '(1 0 -1) '(1 0 -2)))
  (should-not (daselt-abv--cross-hand '(1 0 0) '(1 0 1))))

(ert-deftest daselt-abv-same-finger ()
  "`daselt-abv--same-finger' compares absolute column values."
  (should (daselt-abv--same-finger '(1 0 -2) '(1 0 2)))
  (should (daselt-abv--same-finger '(1 0 1) '(2 1 1)))
  (should-not (daselt-abv--same-finger '(1 0 1) '(1 0 2))))

(ert-deftest daselt-abv-pinky ()
  "`daselt-abv--pinky' is true for |col|>=5."
  (should (daselt-abv--pinky '(1 0 5)))
  (should (daselt-abv--pinky '(1 0 -5)))
  (should (daselt-abv--pinky '(1 0 6)))
  (should-not (daselt-abv--pinky '(1 0 4)))
  (should-not (daselt-abv--pinky '(1 0 0))))

(ert-deftest daselt-abv-hold-column-for-layer ()
  "`daselt-abv--hold-column-for-layer' returns known mappings."
  (should (= 1 (daselt-abv--hold-column-for-layer 2)))
  (should (= 6 (daselt-abv--hold-column-for-layer 3)))
  (should (= 6 (daselt-abv--hold-column-for-layer 7)))
  (should (= 6 (daselt-abv--hold-column-for-layer 8)))
  (should (= 4 (daselt-abv--hold-column-for-layer 5)))
  (should (= 3 (daselt-abv--hold-column-for-layer 6)))
  (should (null (daselt-abv--hold-column-for-layer 1)))
  (should (null (daselt-abv--hold-column-for-layer 99))))

(ert-deftest daselt-abv-hard-run-p-disallowed ()
  "`daselt-abv--hard-run-p' rejects same-layer hold across hands."
  ;; layer 2 hold column is 1; left+right hand on col ±1
  (should (daselt-abv--hard-run-p '((2 0 -1) (2 0 1))))
  ;; layer 1 has no hold column -> never a hard run
  (should-not (daselt-abv--hard-run-p '((1 0 -1) (1 0 1))))
  ;; length != 2 -> nil
  (should-not (daselt-abv--hard-run-p '((2 0 -1))))
  (should-not (daselt-abv--hard-run-p '((2 0 -1) (2 0 1) (2 0 -1))))
  ;; Different layers
  (should-not (daselt-abv--hard-run-p '((2 0 -1) (3 0 1)))))


;;;; Ergonomic score

(defun daselt-abv-erg-tests--make-weights ()
  "Build a fresh `abv-weights' instance for tests."
  (make-instance 'abv-weights))

(ert-deftest daselt-abv-ergonomic-score-rejects-hard-run ()
  "Hard runs return nil."
  (let* ((w (daselt-abv-erg-tests--make-weights))
         (seq '(((2 0 -1) . "a") ((2 0 1) . "s"))))
    (should (null (daselt-abv--ergonomic-score seq w)))))

(ert-deftest daselt-abv-ergonomic-score-single-coord ()
  "Single-coord seq returns the negated erg-score (no pair bonus)."
  (let* ((w (daselt-abv-erg-tests--make-weights))
         (seq '(((1 0 1) . "a")))
         (expected (- (daselt-abv--erg-score '(1 0 1)))))
    (should (daselt-abv-tests--approx-equal (daselt-abv--ergonomic-score seq w) expected))))

(ert-deftest daselt-abv-roll-same-hand-adjacent-columns ()
  "An inward same-hand, same-row, adjacent-column pair is a roll."
  (should (daselt-abv--roll '(1 0 1) '(1 0 2)))
  ;; Left hand: negative columns.
  (should (daselt-abv--roll '(1 0 -2) '(1 0 -1))))

(ert-deftest daselt-abv-roll-same-hand-different-row-no-error ()
  "Same-hand pairs with different rows return nil without erroring.
Regression: `(nth 1 2)' instead of `(nth 1 c2)' made every
same-hand pair signal `wrong-type-argument (listp 2)'."
  (should-not (daselt-abv--roll '(1 -1 -5) '(2 -1 -2)))
  (should-not (daselt-abv--roll '(1 0 -3) '(1 1 -2))))

(ert-deftest daselt-abv-ergonomic-score-same-hand-pair ()
  "Same-hand pairs score normally (no crash, roll bonus applies)."
  (let* ((w (daselt-abv-erg-tests--make-weights))
         (roll-seq '(((1 0 1) . "a") ((1 0 2) . "s")))
         (score (daselt-abv--ergonomic-score roll-seq w)))
    (should (numberp score))))

(ert-deftest daselt-abv-availability-score-without-default-layout ()
  "A nil `daselt-abv--default-layout' must not crash the score.
Regression: the global is only set after the dfk import; scoring
new roots in a bare environment signaled `slot-value (nil
layer-pairs)'."
  (let ((daselt-abv--default-layout nil)
        (layout (make-instance 'daselt-abv-layout))
        (table (make-hash-table :test 'equal)))
    (let ((score (daselt-abv--availability-score
                  layout '(((1 -1 -5) . "p") ((2 -1 -2) . "Q")) table)))
      (should (numberp score)))))

(ert-deftest daselt-abv-ergonomic-score-cross-hand-bonus ()
  "Cross-hand pairs get the alternation bonus.

Both sequences use opposite-hand coords, but one alternates and the
other doesn't."
  (let* ((w (daselt-abv-erg-tests--make-weights))
         ;; Both pairs are cross-hand; the second pair has higher column
         ;; penalties which the alternation bonus offsets.
         (seq-low-cross  '(((1 0 -1) . "a") ((1 0  1) . "s")))
         (seq-high-cross '(((1 0 -3) . "a") ((1 0  3) . "s"))))
    (let ((lc (daselt-abv--ergonomic-score seq-low-cross w))
          (hc (daselt-abv--ergonomic-score seq-high-cross w)))
      (should lc)
      (should hc)
      ;; Lower-column cross-hand scores higher than high-column one.
      (should (> lc hc)))))


;;;; Mnemonic score

(ert-deftest daselt-abv-mnemonic-score-no-freqs ()
  "Without letter-weights, rarity term is zero."
  (let* ((w (make-instance 'abv-weights :letter-weights nil))
         (indexed '((("a" . 0) (1 0 1) . "a"))))
    (let ((score (daselt-abv--mnemonic-score nil "a" indexed w)))
      (should (numberp score))
      ;; idx-term=1.0 (+1.0/(1+0+0)), start-bonus=2.0, rarity=0
      ;; score = 0.8 * 1 + 2.0 + 0 = 2.8
      (should (daselt-abv-tests--approx-equal score 2.8)))))

(ert-deftest daselt-abv-mnemonic-score-index-at-zero-bonus ()
  "Sequences starting at index 0 get a strong start bonus."
  (let* ((w (make-instance 'abv-weights :letter-weights nil))
         (indexed-at-0  '((("a" . 0) (1 0 1) . "a")))
         (indexed-at-1  '((("a" . 1) (1 0 1) . "a"))))
    (let ((s0 (daselt-abv--mnemonic-score nil "ab" indexed-at-0 w))
          (s1 (daselt-abv--mnemonic-score nil "ab" indexed-at-1 w)))
      (should (> s0 s1)))))


;;;; Letter score

(ert-deftest daselt-abv-letter-score-zero-for-unknown ()
  "`daselt-abv--letter-score' is 0 when no freq matches."
  (let* ((w (make-instance 'abv-weights :letter-weights nil))
         (seq '(((1 0 1) . "a"))))
    (should (= 0 (daselt-abv--letter-score seq w)))))


;;;; Shared affix & collision penalty

(ert-deftest daselt-abv-shared-affix-empty-matrix ()
  "`daselt-abv--shared-affix' returns 0 when the matrix is nil."
  (should (= 0 (daselt-abv--shared-affix nil "a" "b"))))

(ert-deftest daselt-abv-shared-affix-lookup-direct ()
  "`abv-corpus-shared-affix-lookup' reads ((B1 B2) . VALUE) alists."
  (let ((matrix '((("a" "b") . 5) (("a" "c") . 3))))
    (should (= 5 (abv-corpus-shared-affix-lookup matrix "a" "b")))
    (should (= 3 (abv-corpus-shared-affix-lookup matrix "a" "c")))
    (should (null (abv-corpus-shared-affix-lookup matrix "x" "y")))))

(ert-deftest daselt-abv-collision-penalty-nil-matrix ()
  "`daselt-abv--collision-penalty' is 0 when matrix is nil."
  (should (= 0 (daselt-abv--collision-penalty daselt-abv--default-layout
                                              "foo" nil nil nil))))


;;;; Reverse index, freedom checks, candidate filtering

(ert-deftest daselt-abv-build-reverse-index ()
  "`daselt-abv--build-reverse-index' groups roots by coords."
  (let ((tbl (make-hash-table :test 'equal)))
    (puthash "foo" '((1 0 1) (1 0 2)) tbl)
    (puthash "bar" '((1 0 1) (1 0 2)) tbl)
    (puthash "baz" '((1 0 3)) tbl)
    (let ((idx (daselt-abv--build-reverse-index tbl)))
      (should (= 2 (length (gethash '((1 0 1) (1 0 2)) idx))))
      (should (= 1 (length (gethash '((1 0 3)) idx)))))))

(ert-deftest daselt-abv-value-free-p-strict ()
  "`daselt-abv--value-free-p' returns t when coords are not in table."
  (let ((tbl (make-hash-table :test 'equal)))
    (puthash "foo" '((1 0 1)) tbl)
    (should-not (daselt-abv--value-free-p '((1 0 1)) tbl))
    (should (daselt-abv--value-free-p '((9 9 9)) tbl))))

(ert-deftest daselt-abv-value-free-p-count-mode ()
  "`daselt-abv--value-free-p' with t returns the count."
  (let ((tbl (make-hash-table :test 'equal)))
    (puthash "foo" '((1 0 1)) tbl)
    (puthash "bar" '((1 0 1)) tbl)
    (should (= 2 (daselt-abv--value-free-p '((1 0 1)) tbl t)))
    (should (= 0 (daselt-abv--value-free-p '((9 9 9)) tbl t)))))

(ert-deftest daselt-abv-value-free-p-overcount-threshold ()
  "`daselt-abv--value-free-p' with a number is <= test."
  (let ((tbl (make-hash-table :test 'equal)))
    (puthash "foo" '((1 0 1)) tbl)
    (puthash "bar" '((1 0 1)) tbl)
    (should (daselt-abv--value-free-p '((1 0 1)) tbl 2))
    (should (daselt-abv--value-free-p '((1 0 1)) tbl 5))
    (should-not (daselt-abv--value-free-p '((1 0 1)) tbl 1))))

(ert-deftest daselt-abv-value-free-p-uses-reverse-index ()
  "When reverse index is bound, it is consulted."
  (let ((daselt-abv--root-reverse-index
         (let ((h (make-hash-table :test 'equal)))
           (puthash '((1 0 1)) '("foo" "bar") h)
           h))
        (tbl (make-hash-table :test 'equal)))
    (should (= 2 (daselt-abv--value-free-p '((1 0 1)) tbl t)))
    (should-not (daselt-abv--value-free-p '((1 0 1)) tbl))
    (should (daselt-abv--value-free-p '((9 9 9)) tbl))))


;;;; Filter candidates

(ert-deftest daselt-abv-filter-candidates-no-separators-no-cue ()
  "Filtering with no separators or cue-table returns strictly free candidates."
  (let ((table (make-hash-table :test 'equal))
        (cands '(((("a" . 0) (1 0 1) . "a"))
                 ((("b" . 0) (1 0 1) . "b")))))
    ;; Both candidates have the same coords ((1 0 1)); once one is bound
    ;; the other is not strictly free.
    (puthash "x" '((1 0 1)) table)
    (should (null (daselt-abv--filter-candidates cands nil table nil)))))


(provide 'daselt-abv-ergonomics-tests)
;;; daselt-abv-ergonomics-tests.el ends here
