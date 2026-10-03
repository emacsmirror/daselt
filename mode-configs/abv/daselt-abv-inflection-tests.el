;;; daselt-abv-inflection-tests.el --- Tests for daselt-abv-inflection  -*- lexical-binding: t; -*-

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

;; Tests for `daselt-abv-inflection': pure decode helpers, verb
;; first/second-char info, `abv-layout-inflection-info' specializations,
;; word-type decoding and the conversion-method table.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'daselt-abv-tests--setup)
(require 'daselt-abv-inflection)


;;;; Coordinate-component decoders

(ert-deftest daselt-abv-number-from-layer ()
  "`number-from-layer' decodes singular/plural."
  (should (eq 'singular (daselt-abv--number-from-layer 1)))
  (should (eq 'singular (daselt-abv--number-from-layer 4)))
  (should (eq 'singular (daselt-abv--number-from-layer 5)))
  (should (eq 'singular (daselt-abv--number-from-layer 8)))
  (should (eq 'plural (daselt-abv--number-from-layer 2)))
  (should (eq 'plural (daselt-abv--number-from-layer 3)))
  (should (eq 'plural (daselt-abv--number-from-layer 6)))
  (should (eq 'plural (daselt-abv--number-from-layer 7))))

(ert-deftest daselt-abv-negate-from-layer ()
  "`negate-from-layer' decodes negation."
  (should (null (daselt-abv--negate-from-layer 1)))
  (should (null (daselt-abv--negate-from-layer 2)))
  (should (eq t (daselt-abv--negate-from-layer 5)))
  (should (eq t (daselt-abv--negate-from-layer 6)))
  ;; Layers outside known pairs return nil.
  (should (null (daselt-abv--negate-from-layer 3)))
  (should (null (daselt-abv--negate-from-layer 7))))

(ert-deftest daselt-abv-tense-from-col ()
  "`tense-from-col' decodes tense from the column."
  (should (eq 'past-participle (daselt-abv--tense-from-col -3)))
  (should (eq 'past (daselt-abv--tense-from-col -2)))
  (should (eq 'present (daselt-abv--tense-from-col -1)))
  (should (eq 'present (daselt-abv--tense-from-col 0)))
  (should (eq 'present (daselt-abv--tense-from-col 1)))
  (should (eq 'future (daselt-abv--tense-from-col 2)))
  (should (eq 'gerund (daselt-abv--tense-from-col 3)))
  (should (eq 'infinitive (daselt-abv--tense-from-col 4)))
  ;; Unknown columns return nil.
  (should (null (daselt-abv--tense-from-col -5)))
  (should (null (daselt-abv--tense-from-col 10))))

(ert-deftest daselt-abv-person-from-row ()
  "`person-from-row' decodes grammatical person."
  (should (= 1 (daselt-abv--person-from-row -1)))
  (should (= 3 (daselt-abv--person-from-row 0)))
  (should (= 2 (daselt-abv--person-from-row 1)))
  (should (null (daselt-abv--person-from-row 99))))

(ert-deftest daselt-abv-aspect-from-col ()
  "`aspect-from-col' decodes aspect."
  (should (eq 'perfect (daselt-abv--aspect-from-col -3)))
  (should (eq 'progressive (daselt-abv--aspect-from-col -2)))
  (should (eq 'perfect-progressive (daselt-abv--aspect-from-col 2)))
  (should (eq 'simple (daselt-abv--aspect-from-col 3)))
  (should (null (daselt-abv--aspect-from-col 0))))

(ert-deftest daselt-abv-mood-from-row ()
  "`mood-from-row' decodes mood."
  (should (eq 'subjunctive (daselt-abv--mood-from-row -1)))
  (should (eq 'indicative (daselt-abv--mood-from-row 0)))
  (should (eq 'imperative (daselt-abv--mood-from-row 1)))
  (should (null (daselt-abv--mood-from-row 99))))

(ert-deftest daselt-abv-voice-from-layer ()
  "`voice-from-layer' decodes voice (2 = passive)."
  (should (eq 'passive (daselt-abv--voice-from-layer 2)))
  (should (eq 'active (daselt-abv--voice-from-layer 1)))
  (should (eq 'active (daselt-abv--voice-from-layer 5))))

(ert-deftest daselt-abv-case-from-row ()
  "`case-from-row' decodes grammatical case."
  (should (eq 'genitive (daselt-abv--case-from-row -1)))
  (should (eq 'common (daselt-abv--case-from-row 0)))
  (should (eq 'common (daselt-abv--case-from-row 1))))

(ert-deftest daselt-abv-degree-from-row ()
  "`degree-from-row' decodes comparison degree."
  (should (eq 'positive (daselt-abv--degree-from-row -1)))
  (should (eq 'comparative (daselt-abv--degree-from-row 0)))
  (should (eq 'superlative (daselt-abv--degree-from-row 1)))
  (should (null (daselt-abv--degree-from-row 99))))

(ert-deftest daselt-abv-gender-from-col ()
  "`gender-from-col' decodes gender."
  (should (eq 'masculine (daselt-abv--gender-from-col -2)))
  (should (eq 'feminine (daselt-abv--gender-from-col -1)))
  (should (eq 'neuter (daselt-abv--gender-from-col 0)))
  (should (null (daselt-abv--gender-from-col 2))))


;;;; Verb character info

(ert-deftest daselt-abv-verb-first-char-info ()
  "`verb-first-char-info' returns tense/person/number/negate plist."
  (let ((info (daselt-abv--verb-first-char-info '(1 0 -2))))
    (should (eq 'past (plist-get info :tense)))
    (should (= 3 (plist-get info :person)))
    (should (eq 'singular (plist-get info :number)))
    (should (null (plist-get info :negate))))
  (let ((info (daselt-abv--verb-first-char-info '(5 1 2))))
    (should (eq 'future (plist-get info :tense)))
    (should (= 2 (plist-get info :person)))
    (should (eq 'singular (plist-get info :number)))
    (should (eq t (plist-get info :negate)))))

(ert-deftest daselt-abv-verb-second-char-info ()
  "`verb-second-char-info' returns mood/aspect/voice plist."
  (let ((info (daselt-abv--verb-second-char-info '(1 1 3))))
    (should (eq 'imperative (plist-get info :mood)))
    (should (eq 'simple (plist-get info :aspect)))
    (should (eq 'active (plist-get info :voice))))
  (let ((info (daselt-abv--verb-second-char-info '(2 -1 -3))))
    (should (eq 'subjunctive (plist-get info :mood)))
    (should (eq 'perfect (plist-get info :aspect)))
    (should (eq 'passive (plist-get info :voice)))))


;;;; abv-layout-inflection-info specializations

(ert-deftest daselt-abv-inflection-info-noun-empty-data ()
  "Empty DATA returns nil for noun inflection."
  (let ((layout daselt-abv--default-layout))
    (should (null (abv-layout-inflection-info layout 'noun "" nil)))))

(ert-deftest daselt-abv-inflection-info-adjective-empty-data ()
  "Empty DATA returns nil for adjective inflection."
  (let ((layout daselt-abv--default-layout))
    (should (null (abv-layout-inflection-info layout 'adjective "" nil)))))

(ert-deftest daselt-abv-inflection-info-adverb-empty-data ()
  "Empty DATA returns nil for adverb inflection."
  (let ((layout daselt-abv--default-layout))
    (should (null (abv-layout-inflection-info layout 'adverb "" nil)))))

(ert-deftest daselt-abv-inflection-info-determiner-empty-data ()
  "Empty DATA returns nil for determiner inflection."
  (let ((layout daselt-abv--default-layout))
    (should (null (abv-layout-inflection-info layout 'determiner "" nil)))))

(ert-deftest daselt-abv-inflection-info-verb-empty-data ()
  "Empty DATA returns nil for verb inflection."
  (let ((layout daselt-abv--default-layout))
    (should (null (abv-layout-inflection-info layout 'verb "" nil)))))


;;;; Word-type decoding

(ert-deftest daselt-abv-word-type-from-coord ()
  "`word-type-from-coord' decodes word type from column."
  (should (eq 'pronoun (daselt-abv--word-type-from-coord '(1 0 -3))))
  (should (eq 'verb (daselt-abv--word-type-from-coord '(1 0 -2))))
  (should (eq 'adjective (daselt-abv--word-type-from-coord '(1 0 -1))))
  ;; Column 0 has no word-type.
  (should (null (daselt-abv--word-type-from-coord '(1 0 0))))
  (should (eq 'adverb (daselt-abv--word-type-from-coord '(1 0 1))))
  (should (eq 'noun (daselt-abv--word-type-from-coord '(1 0 2))))
  (should (eq 'determiner (daselt-abv--word-type-from-coord '(1 0 3)))))

(ert-deftest daselt-abv-word-type-from-string-empty ()
  "`abv-layout-word-type-from-string' returns nil for empty string."
  (let ((layout daselt-abv--default-layout))
    (should (null (abv-layout-word-type-from-string layout "" nil)))))


;;;; Conversion-method table

(ert-deftest daselt-abv-conversion-method-table-known-entries ()
  "`daselt-abv--conversion-method-table' has the known source types."
  (let ((keys (mapcar #'car daselt-abv--conversion-method-table)))
    (should (member '(verb . noun) keys))
    (should (member '(noun . verb) keys))
    (should (member '(adjective . noun) keys))
    (should (member '(adjective . adverb) keys))))

(ert-deftest daselt-abv-conversion-method-from-coord-verb-to-noun ()
  "`conversion-method-from-coord' decodes suffixes for verb->noun.

The original implementation used `assq' on a table whose keys are
cons cells; `assq' compares by `eq', which never matched a freshly
consed pair.  It now compares with `equal', so decoding works."
  ;; to-type is noun -> col=2; row=0; higher lower layer 8 -> "-ion".
  (should (equal "-ion"
                 (daselt-abv--conversion-method-from-coord 'verb '(8 0 2)))))

(ert-deftest daselt-abv-conversion-method-from-coord-first-layer-default ()
  "First-layer keys request the word's stored conversion-default.
With CONVERSION-DEFAULT non-nil it is returned verbatim, even a
full word; without one nil is returned, so the expansion consults
the language's regex-matched conversion suffix
\(`abv-language-conversion-suffix-match') before the key's
position affix \(`daselt-abv--position-affix-from-coord')."
  ;; No stored default: first-layer keys decode no affix.
  (should (null (daselt-abv--conversion-method-from-coord 'verb '(1 0 2))))
  (should (null (daselt-abv--conversion-method-from-coord 'noun '(1 0 -2))))
  ;; Stored default: first-layer keys return it, even a full word.
  (should (equal "ramification"
                 (daselt-abv--conversion-method-from-coord
                  'verb '(1 0 2) "ramification")))
  (should (equal "-ion"
                 (daselt-abv--conversion-method-from-coord
                  'verb '(1 0 2) "-ion")))
  ;; Stored defaults do not override higher-layer explicit affixes.
  (should (equal "-ment"
                 (daselt-abv--conversion-method-from-coord
                  'verb '(8 -1 2) "-ion"))))

(ert-deftest daselt-abv-position-affix-from-coord ()
  "Position affixes decode for every layer, including layer 1.
`daselt-abv--position-affix-from-coord' ignores first-layer
conversion-default semantics; it is the last-resort fallback."
  ;; First-layer keys keep their position affix.
  (should (equal "-ion"
                 (daselt-abv--position-affix-from-coord 'verb '(1 0 2))))
  (should (equal "-ic"
                 (daselt-abv--position-affix-from-coord 'noun '(1 0 -1))))
  ;; Higher layers decode as the conversion method does.
  (should (equal "-ic"
                 (daselt-abv--position-affix-from-coord 'noun '(5 0 -1))))
  (should (equal "-less"
                 (daselt-abv--position-affix-from-coord 'noun '(2 0 -1))))
  ;; No word-type column and unknown from-type: no affix.
  (should (null (daselt-abv--position-affix-from-coord 'verb '(2 0 0))))
  (should (null (daselt-abv--position-affix-from-coord 'gerund '(1 0 2)))))

(ert-deftest daselt-abv-effective-conversion-method-chain ()
  "First-layer triggers resolve default > regex match > position affix.
The first-layer adjective key \"o\" (row 0, col -1) yields the
word's stored conversion-default when set, else the English
regex-matched suffix (doctor -> -al), else its position affix
\"-ic\"; higher-layer keys keep their explicit affix."
  (require 'abv-english)
  (skip-unless (and (boundp 'daselt-abv--default-layout)
                    daselt-abv--default-layout))
  (let* ((layout daselt-abv--default-layout)
         (syntax (make-instance 'abv-syntax))
         (language abv-english-default))
    ;; postdoctor: noun, no stored default; its ending matches the
    ;; doctor -> -al regex in `abv-english-conversion-methods'.
    (abv-syntax-put-word syntax "postdoctor" 'noun)
    (should (equal "-al"
                   (abv-syntax--effective-conversion-method
                    syntax "postdoctor" 'adjective layout "o" language)))
    ;; A stored conversion-default wins over the regex match.
    (abv-syntax-add-conversion-default syntax "postdoctor" 'adjective "-ary")
    (should (equal "-ary"
                   (abv-syntax--effective-conversion-method
                    syntax "postdoctor" 'adjective layout "o" language)))
    ;; No regex match and no default: the position affix applies.
    (abv-syntax-put-word syntax "adopt" 'verb)
    (should (equal "-ion"
                   (abv-syntax--effective-conversion-method
                    syntax "adopt" 'noun layout "t" language)))
    ;; Higher-layer keys keep their explicit affix regardless.
    (should (equal "-less"
                   (abv-syntax--effective-conversion-method
                    syntax "postdoctor" 'adjective layout "O" language)))))

(ert-deftest daselt-abv-conversion-method-from-coord-higher-layers ()
  "Higher-layer keys decode the default affixes by row and layer.
Lower higher-layer 5 row 0 -> \"-ic\"; upper higher-layer 2
row 0 -> \"-less\" for noun->adjective."
  (should (equal "-ic"
                 (daselt-abv--conversion-method-from-coord 'noun '(5 0 -1))))
  (should (equal "-less"
                 (daselt-abv--conversion-method-from-coord 'noun '(2 0 -1)))))

(ert-deftest daselt-abv-conversion-method-from-coord-no-to-type ()
  "When coord has no word-type, returns nil."
  (should (null (daselt-abv--conversion-method-from-coord 'verb '(2 0 0)))))

(ert-deftest daselt-abv-conversion-method-from-coord-unknown-from-type ()
  "Unknown from-type returns nil."
  (should (null (daselt-abv--conversion-method-from-coord 'gerund '(1 0 2)))))

(ert-deftest daselt-abv-conversion-method-from-string-empty ()
  "`abv-layout-conversion-method-from-string' returns nil for empty string."
  (let ((layout daselt-abv--default-layout))
    (should (null (abv-layout-conversion-method-from-string
                   layout "" nil 'verb)))))


(provide 'daselt-abv-inflection-tests)
;;; daselt-abv-inflection-tests.el ends here
