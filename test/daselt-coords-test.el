;;; test/daselt-coords-test.el --- Tests for daselt-coords -*- lexical-binding: t; -*-

;; `daselt-coords' implements Daselt's keyboard coordinate system and the
;; conversion between absolute and relative coordinates.  These tests cover
;; the coordinate predicate, the absolute<->relative round-trip, and layer
;; boundary calculation -- the pure pieces used throughout d-emacs.

;;; Code:

(require 'ert)
(require 'daselt-coords)
(require 'daselt-eieio)

;;;; Predicate

(ert-deftest daselt-coords-p-lists ()
  "`daselt-coords-p' accepts lists of numbers."
  (should (daselt-coords-p '(0 1 2)))
  (should (daselt-coords-p '(1 -1 5)))
  ;; A length-2 list is accepted (row/col only).
  (should (daselt-coords-p '(0 1))))

(ert-deftest daselt-coords-p-rejects-garbage ()
  "`daselt-coords-p' rejects non-coordinate data."
  (should-not (daselt-coords-p '("a" "b")))
  (should-not (daselt-coords-p "string")))

(ert-deftest daselt-coords-p-accepts-eieio ()
  "`daselt-coords-p' accepts a `daselt-coords' EIEIO object."
  (should (daselt-coords-p (daselt-coords :layer 1 :row 2 :col 3))))

;;;; Absolute <-> relative round-trip

(ert-deftest daselt-coords-abs-to-rel-known ()
  "Absolute -> relative conversion of a few keys on the home row."
  ;; abs-mid is (1 4.5); key at row 1, col 4 sits just left of the midpoint.
  (should (equal (daselt-coords-abs-to-rel '(1 1 4)) '(1 0 -1)))
  (should (equal (daselt-coords-abs-to-rel '(1 1 5)) '(1 0 1))))

(ert-deftest daselt-coords-abs-rel-roundtrip ()
  "rel-to-abs is a left inverse of abs-to-rel for valid home-row keys."
  (dolist (abs '((1 1 4) (1 1 5) (1 1 3) (1 1 6)))
    (should (equal (daselt-coords-rel-to-abs
                    (daselt-coords-abs-to-rel abs))
                   abs))))

;;;; Boundaries

(ert-deftest daselt-coords-boundaries ()
  "`boundaries' returns (minima . maxima) over a list of coords."
  (let ((b (daselt-coords-boundaries '((0 1 2) (0 3 4) (0 0 0)))))
    (should (equal (car b) '(0 0 0)))      ; minima
    (should (equal (cdr b) '(0 3 4)))))    ; maxima

(provide 'daselt-coords-test)
;;; daselt-coords-test.el ends here
