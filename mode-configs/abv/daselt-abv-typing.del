;;; daselt-abv-typing.del --- Daselt abv assignments and typings  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Alexander Praehauser

;; License: GPL-3+

;;; Commentary:

;; Assignment, typing-graph construction and morph-sequence string
;; rendering for the Daselt abv integration.  Implements
;; `daselt-abv--assign-one', `abv-typed-layout-type-root',
;; `abv-set-typings' specializations, the
;; `abv-typed-layout-morph-sequence-string',
;; `abv-typed-layout-exchange-characters-in-graph' and
;; `abv-typed-layout-morph-typing-string' methods.

;;; Code:

(require 'daselt-abv-layout)
(require 'daselt-abv-ergonomics)
(require 'abv-language-table)
(require 'abv-corpus-language-statistics)
(require 'abv-sublingual-table)

;;;; Assignment

(defun daselt-abv--typing-value-coords (v)
  "Return the coordinate list of an affix typing value V.
Affix typings are single coordinates; rich values wrapping them
are unwrapped via `abv-plain-value'."
  (let ((plain (if (and (fboundp 'abv-rich-value-p)
                        (abv-rich-value-p v))
                   (abv-plain-value v)
                 v)))
    (if (daselt-coords-p plain) (list plain) nil)))

(cl-defmethod abv-set-typings ((placevals list) (stats list)
                               &key separators table reset morphs letter-freq layout
                               taken-tables)
  "Set typings using PLACEVALS and STATS lists.

Assign affixes to the given placevals according to the sorted frequencies in
STATS. MORPHS overrides STATS if provided. If RESET is nil, skip affixes that
are already present in TABLE.

TAKEN-TABLES is a list of typing tables whose values count as
occupied coordinates: affixes typed here never land on a
coordinate already taken in another graph, e.g. the parent
language's."
  (let* ((affixes (or morphs (mapcar #'car stats)))
         (used-coords (make-hash-table :test 'equal))
         (counts (let ((ht (make-hash-table :test 'equal)))
                   (dolist (tt (delq nil (and taken-tables
                                              (ensure-list taken-tables))))
                     (when (hash-table-p tt)
                       (maphash (lambda (_k v)
                                  (dolist (coord (daselt-abv--typing-value-coords v))
                                    (puthash coord 1 ht)))
                                tt)))
                   ht))
         (placevals-without-separators (daselt-abv--filter-placevals-by-separators placevals separators))
         (univ-h (daselt-abv--placevals->coord-hash placevals-without-separators))
         (lower-paired-without-separators (daselt-abv--filter-to-paired placevals-without-separators))
         (paired-h (daselt-abv--placevals->coord-hash lower-paired-without-separators))
         (compl-h (daselt-abv--complement-hash univ-h paired-h))
         (sorted (if stats
                     (daselt-abv--sorted-affixes-by-frequency affixes stats)
                   affixes))
         (letter-base (daselt-abv--collect-letter-bases placevals))
         results)

    (dolist (afx sorted)
      (unless (and (not reset) (gethash afx table))
        (let* ((coord (daselt-abv--assign-one layout afx paired-h counts letter-base nil separators letter-freq)))
          (when (or (null coord) (gethash coord used-coords))
            (setq coord (daselt-abv--assign-one layout afx compl-h counts letter-base t separators letter-freq)))
          (when coord
            (puthash coord t used-coords)
            (puthash afx coord table)
            (push (cons afx coord) results)))))
    results))


(cl-defmethod abv-set-typings ((layout daselt-abv-layout) (stats list)
                               &key parse-data language morphs reset
                               &allow-other-keys)
  "Set incremental typings for LAYOUT using frequency STATS.

LANGUAGE selects the graph. MORPHS is a list of morph conses to type. This
method delegates to `daselt-abv-set-morph-typings' so roots and affixes use the
same audited argument order."
  (unless language
    (user-error "LANGUAGE is required for incremental Daselt typings"))
  (daselt-abv-set-morph-typings
   layout stats language morphs parse-data reset))

(defun daselt-abv-set-morph-typings (layout stats language morphs
                                            &optional parse-data reset)
  "Set Daselt typings for MORPHS using STATS and LANGUAGE.

This helper is the audited incremental interface for callers that want to avoid
rebuilding the complete typing graph. It updates affix tables with type-specific
frequency lists and types roots with `abv-typed-layout-type-root' using the
graph root table, the statistics shared-affix matrix and LANGUAGE. RESET
controls whether existing entries may be replaced.

For a sub-language the typings go into the language's own
graph (created on demand), and the parent language's graph tables
are handed to the affix and root assignment as taken, so new
typings avoid coordinates already used by the parent graph."
  (let* ((graph (abv-typed-layout-language-typing-graph layout language))
         (separators (and parse-data
                          (daselt-abv--parse-data-separators parse-data))))
    (unless graph
      (if (object-of-class-p language 'abv-sub-language)
          (setq graph (abv-sublingual-table--ensure-typing-graph
                       layout language))
        (user-error "No graph found for %s in %s"
                    (oref language name) (oref layout name))))
    (let* ((parent-graph (and (object-of-class-p language
                                                 'abv-sub-language)
                              (abv-sublingual-table--parent-typing-graph
                               layout language)))
           (affix-result nil)
           (root-result nil))
      (dolist (type '(prefix suffix infix))
        (and-let* ((placevals (slot-value
                               layout
                               (intern (concat (symbol-name type)
                                               "-placevals"))))
                   (table-symbol (intern (concat (symbol-name type)
                                                 "-table")))
                   (typing-table (and (slot-boundp graph table-symbol)
                                      (slot-value graph table-symbol)))
                   (frequency (cond
                               ((and (eieio-object-p stats)
                                     (object-of-class-p
                                      stats 'abv-corpus-language-statistics))
                                (slot-value
                                 stats
                                 (intern (concat (symbol-name type)
                                                 "-frequency"))))
                               ((listp stats) stats)
                               (t nil)))
                   (typed-morphs
                    (mapcar #'car
                            (cl-remove-if-not
                             (lambda (morph)
                               (and (eq (cdr morph) type)
                                    (or reset
                                        (not (abv-language-abstraction
                                              morph language)))))
                             morphs)))
                   (taken (and parent-graph
                               (slot-boundp parent-graph table-symbol)
                               (slot-value parent-graph table-symbol))))
          (push (cons type
                      (abv-set-typings
                       placevals
                       (daselt-abv--normalize-frequencies frequency)
                       :separators separators
                       :table typing-table
                       :morphs typed-morphs
                       :reset reset
                       :layout layout
                       :taken-tables (and taken (list taken))))
                affix-result)))
      (dolist (morph (cl-remove-if-not
                      (lambda (cell) (eq (cdr cell) 'root))
                      morphs))
        (push (cons (car morph)
                    (abv-typed-layout-type-root
                     layout (car morph) (oref graph root-table)
                     separators
                     (ignore-errors
                       (oref stats shared-affix-frequencies))
                     language nil
                     :reset reset
                     :taken-tables (and parent-graph
                                        (slot-boundp parent-graph
                                                     'root-table)
                                        (list (oref parent-graph
                                                    root-table)))))
              root-result))
      (cons (cons 'root (nreverse root-result))
            (nreverse affix-result)))))

(cl-defmethod abv-set-typings ((layout daselt-abv-layout)
                               (stats abv-corpus-language-statistics)
                               &key parse-data graph (sync t) (reset t)
                               language morphs &allow-other-keys)
  "Build a morph-sign-graph from STATS and add it to LAYOUT.

PARSE-DATA is an optional `abv-parse-data' instance; if provided, separators
listed in it are excluded from the placevals used for affix assignment.

When MORPHS is non-nil, update only those morphs in the existing graph.
Otherwise perform the full Daselt graph build."
  (if morphs
      (daselt-abv-set-morph-typings
       layout stats (or language (oref stats language))
       morphs parse-data reset)
    (let* ((lang (oref stats language))
           (lname (and lang (oref lang name)))
           (status-symbol (intern (format "abv-progress-set-graph-%s-%s"
                                          (oref layout name)
                                          lname)))
           (new-graph (abv-typing-graph :statistics-file (oref stats file)))
           (old-graph (alist-get (oref (oref stats language) name)
                                 (oref layout typing-graphs)
                                 nil nil #'string=))
           (graph (or graph
                      (if (not old-graph)
                          (progn
                            (object-add-to-list
                             layout 'typing-graphs
                             (cons lname new-graph))
                            new-graph)
                        (if reset
                            (setf (alist-get
                                   lname (oref layout typing-graphs)
                                   nil nil #'string=)
                                  new-graph)
                          (oset old-graph statistics-file stats)
                          old-graph))))
           (parse-data (or parse-data
                           (oref abv-collection-current parse-data))))
      (if sync
          (daselt-abv--set-typings-helper
           layout stats parse-data graph nil reset)
        (eval `(progn
                 (defvar ,status-symbol nil
                   ,(format "Progress for graph %s and language %s."
                            (oref layout name) lname))
                 (abv-run-in-background
                     ,status-symbol
                   (daselt-abv--set-typings-helper
                    ,layout ,stats ,parse-data
                    ,status-symbol ,graph ,reset))))))))

(defun daselt-abv--set-typings-helper (layout stats parse-data graph
                                              &optional status-symbol reset)
    "Helper for `abv-set-typings' to run in a thread.

This function encapsulates the core logic of building a morph-sign-graph from
STATS for LAYOUT. It promotes frequent three-letter words to cues and generates
deep structures for other roots.

PARSE-DATA is an optional `abv-parse-data' instance used for separator
information. If EMPTY-CACHE? is non-nil, relevant caches are cleared.
STATUS-SYMBOL is an optional progress tracker used by `abv-run-in-background'."
    (let* ((separators (if parse-data (daselt-abv--parse-data-separators parse-data)))
           (lang (oref stats language))
           (rf (ignore-errors (oref stats root-frequency)))
           (rwf (ignore-errors (oref stats root-word-frequency)))
           (cue-table (oref graph cue-table))
           (root-table (oref graph root-table))
           (ordered-3l (when (and (listp rwf) (> (length rwf) 0))
                         (let ((freq (abv-layout-alist->hash rwf)))
                           (cl-sort (cl-remove-if-not
                                     (lambda (r)
                                                     (or (and (= (length r) 3)
                                              (abv-language-word-p lang r))
                                         (save-match-data
                                                         (string-match (rx string-start
                                                             (group not-newline
                                                                    not-newline
                                                                    not-newline)
                                                             "\["
                                                             (+ (not "\]"))
                                                             "\]?"
                                                             string-end)
                                                         r))))
                                     (mapcar #'car rwf))
                                    (lambda (a b)
                                                    (let ((fa (gethash a freq 0)) (fb (gethash b freq 0)))
                                        (> fa fb)))))))
           (ordered (when (and (listp rf) (> (length rf) 0))
                      (cl-sort (copy-sequence rf)
                               (lambda (a b)
                                               (let ((ca (cdr a)) (cb (cdr b))
                                       (sa (car a)) (sb (car b)))
                                   (if (/= ca cb) (> ca cb)
                                     (if (/= (length sa) (length sb))
                                                                     (< (length sa) (length sb))
                                                     (> ca cb))))))))
           (weights (oref layout weights))
           (letter-freq (oref weights letter-weights)))

    (abv-refresh lang)
    (if reset (setq daselt-abv-untyped nil))

    (mapc (lambda (type)
                          (abv-set-typings type stats :separators separators :graph graph :letter-freq letter-freq :reset reset :layout layout))
          '(prefix suffix infix))

    (when status-symbol
      (setf (slot-value status-symbol 'target-count)
            (length ordered-3l))
      (setf (slot-value status-symbol 'current-type)
            "3-length words"))

    ;; Phase 1: Promote frequent 3-letter words to cues from root-word-frequency.
    (when ordered-3l
      (let ((budget (length (oref layout standalone-placevals))))
        (dolist (r ordered-3l)
          (when (< (hash-table-count cue-table) budget)
            (abv-plain-value
             (abv-typed-layout-type-root
              layout r root-table separators
              (oref stats shared-affix-frequencies)
              lang cue-table)))
          (when status-symbol
            (cl-incf (slot-value status-symbol 'current-count))))))

    ;; Phase 2: Generate deep structures for all remaining roots from root-frequency.
    (when ordered
      (dolist (cell ordered)
        (let ((root (car cell)))
          (unless (gethash root cue-table)
            (abv-typed-layout-type-root
             layout root root-table separators
             (oref stats shared-affix-frequencies) lang)))
        (when status-symbol
          (cl-incf (slot-value status-symbol 'current-count)))))
    graph))

;;;; Single-coordinate assignment helper

(defun daselt-abv--assign-one (layout affix preferred-hash counts-hash letter-base complementp
                                      &optional separators letter-freq)
  "Choose a coordinate for AFFIX and update COUNTS-HASH.

Search letters from rarest; prefer neighbors around letter bases across layer
order. If none are free, choose by usage then ergonomic. Return coordinate."
  (let* ((letters (daselt-abv--affix-letters affix))
         (letters-sorted (cl-stable-sort (copy-sequence letters) #'<
                                         :key (lambda (L)
                                                (if letter-freq
                                                    (alist-get
                                                     (string-to-char L) letter-freq 0)
                                                  (daselt-abv--letter-rarity L preferred-hash)))))
         (layers (daselt-abv--coord-layers-in-order complementp))
         (chosen-coord nil))
    (cl-loop for L in letters-sorted
             for base = (gethash L letter-base)
             unless (or (cl-member base separators
                                   :test (lambda (coords sep)
                                           (= (string-to-char
                                               (daselt-coords-binding
                                                coords))
                                              sep)))
                        (not (<= (gethash base counts-hash 0) 0)))
             do (setq chosen-coord base) (cl-return)
             when chosen-coord do (cl-return))
    (unless chosen-coord
      (cl-loop for L in letters-sorted
               for base = (gethash L letter-base)
               when base do
               (let ((cands (abv-layout-neighbors layout base :layers layers)))
                 (cl-loop for coord in cands
                          for found = (gethash coord preferred-hash)
                          when (and found
                                    (not (cl-member coord separators
                                                    :test (lambda (coords sep)
                                                            (= (string-to-char
                                                                (daselt-coords-binding
                                                                 coords))
                                                               sep))))
                                    (<= (gethash coord counts-hash 0) 0))
                          do (setq chosen-coord coord) (cl-return)))
               when chosen-coord do (cl-return)))
    (unless chosen-coord
      (let ((free (daselt-abv--free-candidates preferred-hash counts-hash)))
        (setq chosen-coord (if free (car (cl-sort free #'< :key #'daselt-abv--erg-score))
                             (daselt-abv--choose-fallback preferred-hash counts-hash)))))
    (cl-incf (gethash chosen-coord counts-hash 0))
    chosen-coord))


;;;; Root typing via ring-search

(cl-defmethod abv-typed-layout-type-root ((layout daselt-abv-layout)
                                          (root string) table
                                          &optional separators shared-matrix
                                          language cue-table &key reset
                                          taken-tables)
        "Compute deep structure for ROOT on LAYOUT using ring expansion.

This method enumerates base candidates, embellishes them, filters by valid
symbol sequences and relative freedom (uniqueness of values) in TABLE and
CUE-TABLE, and selects the best candidate by weighted score.

TAKEN-TABLES is a list of further root tables whose values count
as occupied: candidates landing on a deep structure already taken
there are filtered out, so typings generated for one graph avoid
structures used by another graph (e.g. the parent language's).

It stores and returns the chosen deep structure as a list of coordinate tuples
\(wrapped in an `abv-rich-value' if appropriate)."
        (let ((exists (gethash root table)))
    (if (and (not reset) exists)
                    exists
            (let* ((daselt-abv--root-reverse-index
                    (daselt-abv--build-taken-reverse-index table taken-tables))
             (wobj (or (and (slot-boundp layout 'weights) (oref layout weights))
                       (abv-weights)))
             (wordp (and language (abv-language-word-p language root)))
             (onep (or (< (length root) 3)
                       (and (< (length root) 4) wordp)
                       (save-match-data
                               (and (string-match (rx string-start (group not-newline
                                                                    not-newline
                                                                    not-newline)
                                                "\["
                                                (* (not "\]"))
                                                "\]?"
                                                string-end)
                                            root)
                              (abv-language-word-p language (match-string 1 root))))))
             (base-seqs (daselt-abv--string-combinations root (if onep 1 2) (if onep 1 2)))

             ;; Pre-calculate valid sequence set for fast lookup
             (valid-seqs (abv-layout-generate-symbol-sequence-cache layout (if onep "r" "rr")))
             (valid-set (let ((h (make-hash-table :test 'equal)))
                          (dolist (s valid-seqs) (puthash s t h))
                          h))
             (embellishment-search-rings
              (if onep
                              '(nil ((t nil nil)) ((nil t nil)) ((nil nil t)))
                      '(nil ((nil nil nil) (t nil nil))
                      ((t nil nil) (nil nil nil))
                      ((nil nil nil) (nil t nil))
                      ((nil t nil) (nil nil nil))
                      ((nil nil nil) (nil nil t))
                      ((nil nil t) (nil nil nil))))))
        (cl-flet ((do-search (overcount)
                          (or
                     ;; Ring search
                     (cl-loop for ring in (if overcount
                                                          (cdr embellishment-search-rings)
                                                  embellishment-search-rings)
                              for embellished = (daselt-abv--embellish base-seqs ring)
                              ;; Filter by validity (must be in valid-seqs cache)
                              for valid-cands = (cl-loop for c in embellished
                                                         when (gethash (daselt-abv--seq-placevals c) valid-set)
                                                         collect c)
                              ;; Filter by separators and freedom
                              for free-cands = (daselt-abv--filter-candidates valid-cands separators table cue-table overcount)
                              ;; Score
                              for best = (daselt-abv--score-candidates free-cands layout root table wobj shared-matrix)
                              when best return best)
                     ;; Fallback: search all valid sequences in cache
                     (let* ((all-free (daselt-abv--filter-candidates valid-seqs separators table cue-table overcount)))
                       (daselt-abv--score-candidates all-free layout root table wobj shared-matrix)))))

          (let* ((best-cand (or (do-search nil) (do-search t)))
                 (seq (car best-cand))) ; best-cand is (SEQ . SCORE)
            (if seq
                            (let* ((coords (daselt-abv--seq-coords seq)) ; Extract coords
                       (val-to-put (if wordp
                                                   (make-instance 'abv-rich-value
                                                      :plain-value coords
                                                      :property-plist '(:word? t))
                                     coords)))
                  (puthash root val-to-put table)
                  ;; Update reverse index
                  (when daselt-abv--root-reverse-index
                    (let ((coords-key (daselt-abv--value-coords val-to-put)))
                      (puthash coords-key
                               (cons root (gethash coords-key daselt-abv--root-reverse-index nil))
                               daselt-abv--root-reverse-index)))
                  (if cue-table (puthash root coords cue-table))
                  coords)
                ;; If failed, track untyped
                (unless cue-table (push root daselt-abv-untyped))
                nil)))))))

;;;; Sequence-string methods



;;;; Sequence-string methods

      (cl-defmethod abv-typed-layout-morph-sequence-string ((seq list) (layout daselt-abv-layout)
                                                      (language abv-language) &key not-cued)
      "Daselt method for `abv-typed-layout-morph-sequence-string'.

Can also handle coords and coord- and placeval-sequences in the LAYOUT's graph
for LANGUAGE.

If no typing can be found for a morph, uses the empty string."
      (let* ((graph (abv-typed-layout-language-typing-graph layout language))
         (parent-graph (and (object-of-class-p language
                                               'abv-sub-language)
                            (abv-sublingual-table--parent-typing-graph
                             layout language)))
         (in-cue (and (not not-cued)
                      (= 1 (length seq))
                      (= 3 (length (caar seq)))))
          (missing nil)
           (result (mapconcat
                    (lambda (morph)
                            (let* ((type (cdr morph))
                               (name-key (and (abv-morph--name-type-p type)
                                              (abv-name-lookup-key (car morph))))
                               (abs (if (or in-cue (cl-member type '(morph-separator formal)))
                                                (car morph)
                                          ;; Fall back to the raw form when
                                          ;; no abstraction exists: it (or
                                          ;; its plain twin) may still be
                                          ;; typed in a graph.
                                          (or (abv-language-abstraction morph language)
                                              (car morph))))
                             (typing (or
                                      ;; Name cells are typed by their
                                      ;; name-table abbreviation key,
                                      ;; which is already a rendered key
                                      ;; string; an unresolvable name
                                      ;; yields nil and fails the
                                      ;; sequence below like any
                                      ;; untypeable morph.
                                      name-key
                                      (abv-typed-layout--lookup-with-plain-twin
                                      abs type language
                                      ;; Own graph first; morphs typed only
                                      ;; in the parent language's graph
                                      ;; render through it, so a sequence
                                      ;; mixing own and parent typings is
                                      ;; never truncated.  The plain-twin
                                      ;; pass covers morphs whose stored
                                      ;; form is threaded (e.g. root
                                      ;; "fini" for plain "fine").
                                      (list graph parent-graph))))
                             (plain-typing (abv-plain-value typing)))
                      (cond
                       ((not typing)
                        ;; An untypeable morph must fail the whole
                        ;; sequence: a silently shortened string
                        ;; would be accepted as a distillate string
                        ;; and registered as garbage.
                        (setq missing t) "")
                       (t
                        (let ((rendered
                               (cond
                                ((stringp plain-typing) plain-typing)
                                ((daselt-coords-p plain-typing)
                                 (daselt-coords-binding plain-typing))
                                ((cl-every #'daselt-coords-p plain-typing)
                                 (mapconcat #'daselt-coords-binding plain-typing))
                                ((cl-every (lambda (plv)
                                             (and (consp plv)
                                                  (daselt-coords-p (car plv))))
                                           plain-typing)
                                 (mapconcat (lambda (plv)
                                              (daselt-coords-binding (car plv)))
                                            plain-typing))
                                (t ""))))
                          ;; A present typing whose binding renders
                          ;; to nothing (e.g. coordinates on a layer
                          ;; missing from the current keyboard
                          ;; layout) must fail the sequence too.
                          (when (string-empty-p rendered)
                            (setq missing t))
                          rendered)))))
                   seq)))
    ;; If no cued symbol has been found, try un-cued ones.
    (if (and (not missing)
             (daselt-base-string-exists-and-nonempty result))
                result
          (or (and in-cue
               (abv-typed-layout-morph-sequence-string seq layout language :not-cued t))
          (and (not missing) result)))))

(cl-defmethod abv-typed-layout-morph-sequence-string
    ((seq list) (layout daselt-abv-layout)
     (language abv-sub-language) &key not-cued)
  "Render SEQ from LANGUAGE's own graph, falling back to the parent's.
The sub-language owns its typing graph; when some morph of
SEQ is typed only in the parent language's graph, the parent
graph provides the missing pieces."
  (let ((own (cl-call-next-method)))
    (if (daselt-base-string-exists-and-nonempty own)
        own
      (or (when-let ((parent (oref language parent-language)))
            (ignore-errors
              (abv-typed-layout-morph-sequence-string seq layout parent
                                                      :not-cued not-cued)))
          own))))

(cl-defmethod abv-typed-layout-exchange-characters-in-graph
      ((_layout daselt-abv-layout) (graph abv-typing-graph) c1 c2 &key change-coordinates)
      "Exchange C1 and C2 in GRAPH's Daselt typing tables.

If CHANGE-COORDINATES is t, look up the coordinates that bind to C1 and C2 via
`daselt-bind--get-unique-layout-match', then swap them in all coordinate-valued
slots of GRAPH.

For string-valued slots such as `cue-table' and `morph-sequence-table', apply
the usual string character exchange via `abv--exchange-chars-in-string'.

Handle both single coordinates and lists of coordinates in values."
      (when change-coordinates
    (let* ((c1-str (char-to-string c1))
           (c2-str (char-to-string c2))
           (pv-c1 (daselt-bind--get-unique-layout-match c1-str))
           (pv-c2 (daselt-bind--get-unique-layout-match c2-str))
           (coord-c1 (and pv-c1 (car pv-c1)))
           (coord-c2 (and pv-c2 (car pv-c2))))
      (when (and coord-c1 coord-c2)
        (cl-labels
                    ((swap-coords (v)
                   "Swap COORD-C1 and COORD-C2 in value V."
                   (cond
                ((equal v coord-c1) coord-c2)
                ((equal v coord-c2) coord-c1)
                ((and (listp v) (not (abv-rich-value-p v)))
                 (mapcar #'swap-coords v))
                (t v))))
          ;; Coordinate-valued slots.
          (dolist (slot '(prefix-table suffix-table infix-table root-table
                                       separator-table))
            (when (slot-exists-p graph slot)
              (let ((table (slot-value graph slot)))
                (when (hash-table-p table)
                  (let ((entries nil))
                    (maphash
                     (lambda (k v)
                           (let* ((plain (abv-plain-value v))
                              (new-val (swap-coords plain)))
                         (unless (equal plain new-val)
                           (push (cons k new-val) entries))))
                     table)
                    (dolist (entry entries)
                      (puthash (car entry) (cdr entry) table)))))))))))

      ;; String-valued slots: use string character exchange.
      (dolist (slot '(cue-table morph-sequence-table))
    (when (slot-exists-p graph slot)
      (let ((table (slot-value graph slot)))
        (when (hash-table-p table)
          (let ((entries nil))
            (maphash
             (lambda (k v)
                   (when (stringp v)
                 (let ((new-v (abv--exchange-chars-in-string
                               v c1 c2)))
                   (unless (string= v new-v)
                     (push (cons k new-v) entries)))))
             table)
            (dolist (entry entries)
              (puthash (car entry) (cdr entry) table))))))))

(cl-defmethod abv-typed-layout-morph-typing-string ((morph cons)
                                                    (layout abv-typed-layout)
                                                    (language abv-language)
                                                    &key in-cue)
        "Return a string representation of the typing for MORPH.

Queries LAYOUT for the typing assigned to MORPH within LANGUAGE. If IN-CUE is
non-nil, assume it is inside a cue sequence. Special coordinates like (4 2 0)
and (6 2 0) are translated into printable Unicode separators."
        (let ((typing (abv-plain-value
                 (abv-typed-layout-morph-typing morph layout
                                                language :in-cue
                                                in-cue))))
    (if typing (cond ((equal typing '(4 2 0))
                      "␠")
                     ((equal typing '(6 2 0))
                      "␟")
                     ((daselt-coords-p typing)
                      (daselt-coords-binding typing))
                     ((and (daselt-coords-p (car typing))
                           (stringp (cdr typing)))
                      (daselt-coords-binding (car typing)))
                     (t (mapconcat (lambda (coords)
                                           (if (and (daselt-coords-p (car coords))
                                              (stringp (cdr coords)))
                                                     (daselt-coords-binding
                                          (car coords))
                                         (daselt-coords-binding
                                          coords)))
                                   typing)))
      "")))



(defun daselt-abv--taken-p (taken-strings)
  "Return a predicate that checks membership in TAKEN-STRINGS.

Works with both hash-tables and lists."
  (cond
   ((hash-table-p taken-strings)
    (lambda (s) (gethash s taken-strings)))
   ((listp taken-strings)
    (lambda (s) (cl-member s taken-strings :test #'string=)))
   (t (lambda (_) nil))))

(defun daselt-abv--one-hot (dim idx)
  "Return a list of length DIM with t at IDX and nil elsewhere."
  (cl-loop for k below dim collect (and (= k idx) t)))

(defun daselt-abv--make-search-rings (len &optional dim)
  "Return the rings for sequences of length LEN over DIM positions (default 3)."
  (let ((d (or dim 3)))
    (cons nil
          (cl-loop for j below d append
                   (cl-loop for i from (1- len) downto 0 collect
                            (cl-loop for k below len
                                     collect (if (= k i)
                                                 (daselt-abv--one-hot d j)
                                               (make-list d nil))))))))



(cl-defmethod abv-typed-layout-embellished-sequence-string :around
    ((seq list) (layout daselt-abv-layout) (table abv-language-table)
     &key taken-strings)
  "Fall back to the numbered default when the Daselt search fails.
The Daselt embellishment searches placeval rings and can come up
empty (e.g. for single-morph distillates whose base string is
taken); the generic numbered fallback then still produces a free
variant so typing-key generation never dead-ends."
  (or (condition-case nil
          (cl-call-next-method)
        (error nil))
      (abv-typed-layout--numbered-sequence-string
       seq layout table taken-strings)))

(cl-defmethod abv-typed-layout-embellished-sequence-string
  ((seq list) (layout daselt-abv-layout) (table abv-language-table)
   &key taken-strings)
  "Daselt method for `abv-typed-layout-embellished-sequence-string'.

Uses `daselt-abv--embellish' to generate variations of the typing string for SEQ
until one is found that is not already in TAKEN-STRINGS. TAKEN-STRINGS may be
either a hash-table or a list."
  (let* ((language (oref table language))
         (taken-p (daselt-abv--taken-p taken-strings))
         (indexed-coords
          (apply #'append
                 (cl-mapcar
                  (lambda (morph idx)
                    (let ((coords (abv-plain-value
                                   (abv-typed-layout-morph-typing morph layout language))))
                      (if (daselt-coords-p coords)
                          (list (cons idx coords))
                        (mapcar (lambda (coord) (cons idx coord))
                                coords))))
                  seq (daselt-base-cardinal (length seq)))))
         (base-coords (mapcar #'cdr indexed-coords))
         (base-string (apply #'concat
                             (mapcar #'daselt-coords-binding base-coords)))
         (base-chars (string-to-list base-string))
         (base-data
          (list (cl-mapcar
                 (lambda (char idx-coords)
                   (let ((idx (car idx-coords))
                         (coords (cdr idx-coords)))
                     (cons (cons char idx)
                           (cons coords (char-to-string char)))))
                 base-chars indexed-coords)))
         (base-length (length (car base-data)))
         (onep (and (= 1 base-length)
                    (= 1 (length (cddaar base-data)))))
         (embellishment-search-rings
          (daselt-abv--make-search-rings base-length))
         final-string)
    (unless onep
      (catch 'found-unique
        (let ((found-cands nil))
          (dolist (ring embellishment-search-rings)
            (let* ((embellished-typings
                    (daselt-abv--embellish base-data ring))
                   (embellished-strings
                    (mapcar
                     (lambda (typings)
                       (let ((pv-seq (mapcar #'cdr typings)))
                         (when (cl-every
                                (lambda (rpv)
                                  (and-let*
                                      ((meta (car rpv))
                                       (pv (cdr rpv))
                                       (idx (cdr meta))
                                       (orig (nth idx seq))
                                       (type (cdr orig))
                                       (slot-sym
                                        (if (memq type '(formal morph-separator))
                                            'separator-placevals
                                          (intern
                                           (concat (symbol-name type)
                                                   "-placevals"))))
                                       (type-pvs (slot-value layout slot-sym)))
                                    (member pv type-pvs)))
                                typings)
                           (mapconcat #'cdr pv-seq))))
                     embellished-typings)))
              (setq found-cands (append found-cands embellished-strings))
              (dolist (candidate embellished-strings)
                (when (and candidate (not (funcall taken-p candidate)))
                  (setq final-string candidate)
                  (throw 'found-unique t)))))
          (let ((i 0))
            (cl-loop
             do (dolist (candidate found-cands)
                  (let ((emb (format "%s\u241F%s" candidate (if (> i 0) i ""))))
                    (unless (funcall taken-p emb)
                      (setq final-string emb)
                      (throw 'found-unique t))))
             do (dolist (candidate found-cands)
                  (let ((emb (format "%s\u2420%s" candidate (if (> i 0) i ""))))
                    (unless (funcall taken-p emb)
                      (setq final-string emb)
                      (throw 'found-unique t))))
             do (cl-incf i)))))
      (or final-string
          (let* ((bs (mapconcat (lambda (dat) (cddar dat)) base-data))
                 (fallback (concat bs "\u241F")))
            (if (not (funcall taken-p fallback))
                fallback
              (let ((i 1))
                (cl-loop
                 do (let ((cand (format "%s\u241F%d" bs i)))
                      (unless (funcall taken-p cand)
                        (cl-return cand))
                      (cl-incf i))))))))))

(provide 'daselt-abv-typing)
;;; daselt-abv-typing.del ends here
