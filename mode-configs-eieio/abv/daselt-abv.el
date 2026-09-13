;;; daselt-abv.del --- Daselt's abv module  -*- lexical-binding: t; -*-

;;; Commentary:

;; This file defines the default `abv-layout' instance and Daselt-specific
;; assignment, deep generation, and typing measurement utilities.
;;
;; Purpose:
;; Bridges the `abv' typing graph and layout abstractions with the physical
;; and ergonomic realities of the Daselt keyboard layout coordinates.
;;
;; Features:
;; - Subclasses `abv-typed-layout' as `daselt-abv-layout' with custom
;;   slots for letter frequencies and assignment preferences.
;; - Defines physical ergonomic scoring heuristics (`daselt-abv--ergonomic-score',
;;   `daselt-abv--availability-score', and `daselt-abv--mnemonic-score') that
;;   penalize hard finger rolls, awkward layer jumps, and off-home usage.
;; - Provides ring-search algorithms (`daselt-abv--embellish') to dynamically
;;   generate fallback deep-structures when primary morphological combinations
;;   collide.
;; - Fully integrates with the distillation pipeline (multi-word variation
;;   generation) via `abv-distill' overloads.

;;; Code:
(require 'daselt-dirs)
(require 'abv-typed-layout)
(require 'abv-language)
(require 'cl-lib)
;; (require 'abv-english)
(require 'abv-corpus)
(require 'abv-layout)
(require 'abv-morph)
(require 'dash)
(require 'abv-weights)
(require 'abv-measure)
(require 'abv-english)
(require 'abv-german)
(require 'abv-corpus-language-statistics)

(defvar daselt-abv-untyped nil
  "List of root strings that failed to be assigned a typing during generation.")
(defvar daselt-abv-undistilled nil
  "List of rich morph sequences that failed to produce a valid distillate.")
(defclass daselt-abv-layout (abv-typed-layout)
  ((letter-frequency-alist :initarg :letter-frequency-alist :initform nil :type list)
   (prefer-first-up-to :initarg :prefer-first-up-to :type (or boolean number) :initform 100 :documentation "Prefer to use the first letter up to this number of already assigned one-symbol deep-structures.

Only used by `abv-typed-layout-type-root'."))
  "Daselt-specific ABV layout class.

This class inherits from `abv-typed-layout' but allows us to
specialize methods for Daselt behavior without affecting other layout
types.")

(defvar daselt-abv--placevals-cache (make-hash-table :test 'equal)
  "Cache for `daselt-abv--placevals-from-classes'.")

(defun daselt-abv--placevals-from-classes (classes)
  "Return a list of placevals matching syntactic CLASSES.

Filter the base placevals from `daselt-dfk-layout' to only include those whose
character belongs to one of the given syntactic CLASSES. Results are memoized by
CLASSES."
  (or (gethash classes daselt-abv--placevals-cache)
      (let ((result
             (let ((print-level nil) (print-length nil))
               (-filter (lambda (cons)
                          (and (= 1 (length (cdr cons)))
                               (let* ((char (string-to-char (cdr cons)))
                                      (syx (with-syntax-table org-mode-syntax-table (char-syntax char))))
                                 (cl-member syx classes :test #'=))))
                        (daselt-base-flatten-n-times
                         (cdr (daselt-coords-coordinatize-layout (symbol-value daselt-dfk-layout)))
                         2)))))
        (puthash classes result daselt-abv--placevals-cache)
        result)))

(defun daselt-abv--filter-to-paired (placevals)
  "Filter PLACEVALS to only those that form lower-upper layer pairs.

The filtering uses a predefined mapping of paired layers."
  (let* ((pairs '((1 . 2) (4 . 3) (5 . 6) (8 . 7))))
    (cl-remove-if-not (lambda (pv)
                        (pcase-let* ((`(,L ,r ,c) (car pv))
                                     (upper (cdr (assoc L pairs))))
                          (alist-get (list upper r c) placevals
                                     nil nil #'equal)))
                      placevals)))

(defun daselt-abv--generate-default-layout ()
  "Generate and return the default `daselt-abv-layout' instance.

Computes valid placevals, applies class filters and separator rules, sets up the
layer pairs, and calculates root, prefix, infix, and suffix placevals for
Daselt. Also sets the default save file location."
  (let* ((script (abv-script))
         (parse-data (abv-parse-data)))
    (cl-flet* ((get-signs (syms)
                 (cl-remove-duplicates
                  (apply #'append (mapcar (lambda (sym)
                                            (let ((signs (slot-value
                                                          (if (memq sym '(expansion-beginning-separator
                                                                          expansion-end-separator
                                                                          syntax-separator))
                                                              parse-data
                                                            script)
                                                          sym)))
                                              (if (atom signs)
                                                  (list signs)
                                                signs)))
                                          syms))))
               (remove-signs (syms placevals)
                 (cl-remove-if (lambda (pv)
                                 (let ((signs (get-signs syms)))
                                   (cl-member (string-to-char (cdr pv))
                                              signs
                                              :test #'=)))
                               placevals))
               (remove-positions (posns placevals)
                 (cl-remove-if (lambda (pv)
                                 (cl-member (car pv) posns :test #'equal))
                               placevals)))

      (let* ((candidate-placevals
              (cl-remove-if
               (lambda (cons) (< 1 (length (cdr cons))))
               (daselt-base-flatten-n-times
                (cdr (daselt-coords-coordinatize-layout
                      (symbol-value daselt-dfk-layout)))
                2)))
             (special-positions '((1 -1 -3) (1 -1 3) ; Separators for parsing
                                  (3 1 0) ; Major mode prefix
                                  (4 1 0) ; Capitalization prefix
                                  (5 1 0) ; Name prefix
                                  (6 1 0) ; Language prefix
                                  (7 1 0) ; Minor mode prefix
                                  (8 1 0) ; Function key
                                  (4 -1 -2) ; LaTeX math-mode
                                  (4 -1 2) ; Yasnippets
                                  ))
             (standard-placevals (remove-positions
                                  special-positions
                                  (remove-signs '(morph-separator-signs
                                                  word-separator-signs
                                                  line-separator-signs
                                                  opening-bracket-signs
                                                  closing-bracket-signs
                                                  quotation-signs
                                                  subsentence-separator-signs
                                                  sentence-separator-signs
                                                  expansion-beginning-separator
                                                  expansion-end-separator
                                                  syntax-separator)
                                                candidate-placevals)))
             (special-prefix-positions '((3 1 0) ; Major mode prefix
                                         (4 1 0) ; Capitalization prefix
                                         (5 1 0) ; Name prefix
                                         (6 1 0) ; Language prefix
                                         (7 1 0) ; Minor mode prefix
                                         (8 1 0) ; Function key
                                         ))
             (prefix-placevals (remove-positions special-prefix-positions standard-placevals))
             (suffix-placevals standard-placevals)
             (infix-placevals standard-placevals)
             (root-placevals prefix-placevals)
             (standalone-placevals prefix-placevals)
             (separator-placevals `(((4 2 0) . "␠") ((6 2 0) . "␟")))

             (layer-pairs '((1 . 2) (4 . 3) (5 . 6) (8 . 7)))
             (save-file
              (let ((dir (ignore-errors
                           (and (boundp 'daselt-mode-pkg-configs-directory)
                                (file-name-as-directory
                                 daselt-mode-pkg-configs-directory)))))
                (expand-file-name
                 (concat (or dir (file-name-as-directory user-emacs-directory))
                         "abv/save.el"))))

             (lower-paired-prefix-placevals (daselt-abv--filter-to-paired
                                             prefix-placevals))

             (lower-paired-suffix-placevals (daselt-abv--filter-to-paired
                                             suffix-placevals))
             (lower-paired-root-placevals (daselt-abv--filter-to-paired
                                           root-placevals)))
        (make-instance 'daselt-abv-layout
                       :name "daselt-default"
                       ;; :separators '(?- ?_ ?: ?. ?, ?! ?? ?' ?` ?\⟨ ?\⟩ ?\  ?\t ?\n)
                       :single-symbol-placevals standard-placevals
                       :layer-pairs layer-pairs
                       :save-file save-file
                       :prefix-placevals prefix-placevals
                       :lower-paired-prefix-placevals lower-paired-prefix-placevals
                       :suffix-placevals suffix-placevals
                       :lower-paired-suffix-placevals lower-paired-suffix-placevals
                       :infix-placevals infix-placevals
                       :root-placevals root-placevals
                       :lower-paired-root-placevals lower-paired-root-placevals
                       :standalone-placevals standalone-placevals
                       :separator-placevals separator-placevals
                       :standard-placevals standard-placevals
                       ;; :symbol-sequence-cache nil
                       :weights (abv-weights)
                       :prefer-first-up-to 100)))))


(defun daselt-abv--seq-placevals (seq)
  "Return plain placevals from SEQ.

SEQ can be a list of placevals (plain) or indexed placevals."
  (if (and seq (consp (car seq)) (stringp (cdar seq)))
      seq
    (mapcar #'cdr seq)))

(defvar daselt-abv--default-layout
  (daselt-abv--generate-default-layout)
  "Default abv layout instance preconfigured for Daselt.

The instance precomputes valid placevals, class filters, layer pairs and
save-file location. It is used by the assignment, visualization and
deep-generation functions.")

(cl-defmethod abv-layout-string ((_layout daselt-abv-layout) value)
  "Return the string corresponding to VALUE in the layout.

This is so layouts can use representations other than strings for typings. VALUE
can be anything, like Daselt-coordinates.

By default it is assumed to be a string, which is returned unchanged."
  (if (stringp value)
      value
    (if (daselt-coords-p value)
        (daselt-coords-binding value)
      (if (cl-every #'daselt-coords-p value)
          (mapconcat #'daselt-coords-binding value)))))

(defun daselt-abv--parse-data-separators (parse-data)
  "Return a list of separator characters from PARSE-DATA.

PARSE-DATA is an `abv-parse-data' instance. Return nil if PARSE-DATA is nil."
  (when parse-data
    (let (separators)
      ;; Add expansion separators if they are characters.
      (dolist (slot '(expansion-beginning-separator expansion-end-separator))
        (let ((val (ignore-errors (slot-value parse-data slot))))
          (when (characterp val)
            (push val separators))))
      (cl-remove-duplicates separators :test #'char-equal))))


(defun daselt-abv--filter-placevals-by-separators (placevals separators)
  "Filter placevals by separators."
  (if separators
      (cl-remove-if
       (lambda (pv)
         (cl-member pv separators
                    :test (lambda (pv sep)
                            (let ((val (cdr pv)))
                              (and (stringp val) (= (string-to-char val)
                                                    sep))))))
       placevals)
    placevals))



(defcustom daselt-abv-layout
  daselt-abv--default-layout
  "Layout to use for abv."
  :type 'object
  :group 'daselt-abv)

;; (unless abv-collection-current
;;   (setopt abv-collection-current (abv-layout-collection daselt-abv-layout)))

;; Specialization shims for daselt-abv-layout
(cl-defmethod abv-layout-ease ((_layout daselt-abv-layout) seq weights)
  "Compute ergonomic ease for SEQ using WEIGHTS for Daselt layouts.

This specialization currently delegates to the base method."
  (daselt-abv--ergonomic-score seq weights))

;;;; Helper functions used internally by methods and deep structure generation.
;;;; Availability and relative-freedom checks
;;;; Indexed sequence helpers

(defun daselt-abv--first-index-of-letter (root letter)
  "Return the 0-based first index of LETTER in ROOT, or length of ROOT.

LETTER is expected to be a one-character string. The search is case-insensitive.
If LETTER is not found, return the length of ROOT."
  (let ((low (and (stringp letter)
                  (= (length letter) 1)
                  (downcase letter))))
    (if low
        (or (cl-position (aref low 0) (downcase root) :test #'char-equal)
            (length root))
      (length root))))

(defun daselt-abv--index-plain-seq (root plain-seq)
  "Attach indices to PLAIN-SEQ using ROOT and return an indexed sequence.

Each element in PLAIN-SEQ is a placeval (COORD . BINDING). The result elements
are ((LETTER . INDEX) . PLACEVAL). LETTER is the lowercase one-character string
extracted from BINDING when possible, otherwise the downcased BINDING string.
INDEX is the first index of LETTER in ROOT; when absent, it is set to the length
of ROOT."
  (mapcar (lambda (pv)
            (pcase-let* ((`(,_coord . ,binding) pv)
                         (letter (if (daselt-abv--letter-p binding)
                                     (downcase binding)
                                   (if (stringp binding) (downcase binding) "")))
                         (idx (daselt-abv--first-index-of-letter root letter)))
              (cons (cons letter idx) pv)))
          plain-seq))




(defun daselt-abv--relatively-free-p (table root seq _onep wordp _language)
  "Return non-nil if SEQ is afree for ROOT considering TABLE.

When LANGUAGE is given and ROOT is a word of length 3, only collisions with
other three-letter words are considered for this check."
  (let* ((coord-seq (mapcar #'car seq))
         (len (length root)))
    (not (catch 'found
           (maphash
            (lambda (k v)
              (when (and (equal (mapcar #'car (abv-plain-value v)) coord-seq)
                         (or (not wordp) (/= len 3)
                             (let ((plain-k (abv-plain-value k)))
                               (and (= 3 (length plain-k))
                                    (cl-typep k 'abv-rich-value)))))
                (throw 'found t)))
            table)))))
(defun daselt-abv--string-combinations (string &optional min max)
  "Return sequences of indexed placevals for subsequences of STRING.

Use `daselt-base-powerlist', `string-to-list' and
`daselt-bind--get-unique-layout-match' to return sequences of indexed placevals
of symbols present in STRING, in their original order.

Each element in a returned sequence is a cons of the form ((LETTER . INDEX) .
  PLACEVAL) where PLACEVAL is the layout placeval derived from LETTER; INDEX is
  the 0-based index at which LETTER first appears in STRING. Sequences are
  ordered left-to-right as in STRING.

MIN and MAX bound the length of subsequences. MAX defaults to 2. This function
does not deduplicate equal sequences and does not filter by validity classes; it
only uses the layout bindings."
  (let* ((chars (string-to-list (or string "")))
         (min (or min 1))
         (max (or max 2))
         ;; map letter string -> first index
         (first-idx (let ((tbl (make-hash-table :test 'equal))
                          (i 0))
                      (dolist (ch chars tbl)
                        (let ((s (downcase (string ch))))
                          (unless (gethash s tbl)
                            (puthash s i tbl)))
                        (setq i (1+ i)))))
         (subs (cl-remove-if (lambda (xs) (< (length xs) min))
                             (daselt-base-powerlist chars nil max))))
    (cl-remove-if #'null
                  (mapcar (lambda (sub)
                            (let ((res (mapcar (lambda (ch)
                                                 (let* ((s (downcase (string ch)))
                                                        (pv (daselt-bind--get-unique-layout-match s)))
                                                   (and pv (cons (cons s (gethash s first-idx 0)) pv))))
                                               sub)))
                              (unless (cl-member nil res) res)))
                          subs))))
(defun daselt-abv--expand-seq-at (seq i j)
  "Expand SEQ at index I by varying j-th coordinate component.

The component J is 0 for layer, 1 for row, and 2 for column. Return a list of
new sequences."
  (let* ((elt (nth i seq))
         (meta (car elt))
         (pv (cdr elt))
         (coord (car pv))
         (L (nth 0 coord))
         (r (nth 1 coord))
         (c (nth 2 coord)))
    (pcase j
      (0 ; vary layer
       (cl-remove-if #'null
                     (mapcar (lambda (l2)
                               (let* ((coord2 (list l2 r c))
                                      (bnd (daselt-coords-binding coord2)))
                                 (when bnd
                                   (append (cl-subseq seq 0 i)
                                           (list (cons meta (cons coord2 bnd)))
                                           (nthcdr (1+ i) seq)))))
                             '(1 4 5 8 2 3 6 7))))
      (1 ; vary row
       (cl-remove-if #'null
                     (mapcar (lambda (r2)
                               (let* ((coord2 (list L r2 c))
                                      (bnd (daselt-coords-binding coord2)))
                                 (when bnd
                                   (append (cl-subseq seq 0 i)
                                           (list (cons meta (cons coord2 bnd)))
                                           (nthcdr (1+ i) seq)))))
                             '(-1 0 1))))
      (2 ; vary column
       (cl-remove-if #'null
                     (mapcar (lambda (c2)
                               (let* ((coord2 (list L r c2))
                                      (bnd (daselt-coords-binding coord2)))
                                 (when bnd
                                   (append (cl-subseq seq 0 i)
                                           (list (cons meta (cons coord2 bnd)))
                                           (nthcdr (1+ i) seq)))))
                             '(-5 -4 -3 -2 -1 1 2 3 4 5)))))))

(cl-defun daselt-abv--embellish (seqs directions)
  "Embellish indexed SEQS according to DIRECTIONS.

Each SEQ is a list of indexed placevals: ((LETTER . INDEX) . PLACEVAL)

Return sequences whose elements have been embellished by allowing the
coordinates of constituent placevals to be varied per DIRECTIONS. When new
placevals are created, they inherit the same (LETTER . INDEX) metadata from
their source element.

Algorithm: If no direction is provided, return SEQS. Otherwise, find the first
non-nil flag in DIRECTIONS at position (i, j). Expand each SEQ in SEQS by
varying the j-th coordinate of its i-th element. Recurse with the new set of
sequences and with the flag at (i, j) set to nil."
  ;; (unless (cl-every (lambda (seq)
  ;;                     (<= (length directions)
  ;;                         (length seq)))
  ;;                   seqs)
  ;;   (error "Sequences %s do not have enough morphs to embellish in directions %s" seqs directions))
  (if (null directions)
      seqs
    (let (found)
      (cl-loop for dir in directions for i from 0
               do (cl-loop for flag in dir for j from 0
                           do (when flag (setq found (list i j)) (cl-return)))
               when found do (cl-return))
      (if (not found)
          seqs
        (pcase-let* ((`(,i ,j) found)
                     (new-seqs (mapcan (lambda (seq) (daselt-abv--expand-seq-at seq i j))
                                       seqs))
                     (new-directions (let ((dirs (copy-tree directions)))
                                       (setf (nth j (nth i dirs)) nil)
                                       dirs)))
          (daselt-abv--embellish new-seqs new-directions))))))

(defun daselt-abv--placevals->coord-hash (placevals)
    "Return a hash mapping COORD -> BINDING for PLACEVALS alist."
    (let ((ht (make-hash-table :test 'equal)))
    (dolist (pv placevals ht)
      (puthash (car pv) (cdr pv) ht))))

(defun daselt-abv--keys (hash)
  "Return a list of keys of HASH."
  (let (ks) (maphash (lambda (k _v) (push k ks)) hash) ks))

(defun daselt-abv--letter-p (s)
  "Return non-nil if S is a single ASCII letter string."
  (and (stringp s) (= (length s) 1)
       (let ((c (aref s 0)))
         (or (and (<= ?a c) (<= c ?z)) (and (<= ?A c) (<= c ?Z))))))

(defun daselt-abv--down (s)
  "If S is a single-character string, return its lowercase; otherwise identity."
  (if (and (stringp s) (= (length s) 1)) (downcase s) s))

(defun daselt-abv--erg-score (coord)
  "Return a rough ergonomic cost (lower is better) for COORD.

The score penalizes off-home rows, outer columns, and harder-to-reach layers."
  (pcase-let ((`(,L ,row ,col) coord))
    (let* ((abscol (abs col))
           (row-pen (if (= row 0) 0.0 0.6))
           (col-pen (pcase abscol (1 1.0) (2 1.2) (3 1.5) (4 2.0) (5 3.0) (6 4.0) (_ 5.0)))
           (layer-pen (pcase L (1 0.0) ((or 2 4) 0.2) ((or 6 5) 0.4) ((or 7 3) 0.6) (8 0.8) (_ 1.0))))
      (+ row-pen col-pen layer-pen))))

(defun daselt-abv--coord-layers-in-order (complementp)
  "Return a list of layers in accessibility order; if COMPLEMENTP, start with 2."
  (if complementp '(2 1 4 6 5 7 3 8) '(1 2 4 6 5 7 3 8)))

(cl-defmethod abv-layout-neighbors (layout coords &key layers sortfun)
      "Return nearby coordinates around a daselt-coords triple.

Candidates are sorted by SORTFUN, or by same-column, same-row, same-layer
priority if SORTFUN is not provided. Lower layers in the layout's `layer-pairs'
come before upper layers and the layer order is induced by that of the slot's
layer pairs. Upper rows come before lower.

If LAYERS is given, restrict to those layers, otherwise use 1-8."
      (pcase-let ((`(,l ,r ,c) coords))
    (let* ((layers (or layers (daselt-base-cardinal 8 t)))
           (lower-layers (mapcar #'car (oref layout layer-pairs)))
           (upper-layers (mapcar #'cdr (oref layout layer-pairs)))
           (valid-rows (list r (1+ r) (1- r)))
           (valid-cols (list c (1+ c) (1- c)))
           (neighbors nil))
      (dolist (L layers)
        (dolist (row valid-rows)
          (when (and (<= (abs row) 1) (<= (abs c) 5))
            (cl-pushnew (list L row c) neighbors :test #'equal)))
        (dolist (col valid-cols)
          (when (and (<= (abs r) 1) (<= (abs col) 5))
            (cl-pushnew (list L r col) neighbors :test #'equal))))
      (setq neighbors (cl-remove-if (lambda (coord)
                                          (or (and (= 1 (nth 1 coord))
                                               (= 1 (abs (nth 2 coord))))
                                          (and (not (= 1 (nth 1 coord)))
                                               (= 0 (nth 2 coord)))))
                                    neighbors))
      (sort neighbors
            :lessp (or sortfun
                       (lambda (a b)
                             (pcase-let ((`(,layer1 ,row1 ,col1) a)
                                     (`(,layer2 ,row2 ,col2) b))
                           (cond ((and (= col1 c) (not (= col2 c)))
                                  t)
                                 ((and (= col2 c) (not (= col1 c)))
                                  nil)
                                 ((and (= row1 r) (not (= row2 r)))
                                  t)
                                 ((and (= row2 r) (not (= row1 r)))
                                  nil)
                                 ((and (= layer1 l) (not (= layer2 l)))
                                  t)
                                 ((and (= layer2 l) (not (= layer1 l)))
                                  nil)
                                 ((and (memql layer1 lower-layers)
                                       (not (memql layer2 lower-layers)))
                                  t)
                                 ((and (memql layer2 lower-layers)
                                       (not (memql layer1 lower-layers)))
                                  nil)
                                 ((or (and (cl-position layer1 lower-layers)
                                           (cl-position layer2 lower-layers)
                                           (< (cl-position layer1 lower-layers)
                                              (cl-position layer2 lower-layers)))
                                      (and (cl-position layer1 upper-layers)
                                           (cl-position layer2 upper-layers)
                                           (< (cl-position layer1 upper-layers)
                                              (cl-position layer2 upper-layers))))
                                  t)
                                 ((< row1 row2)
                                  t)))))))))

(defun daselt-abv--collect-letter-bases (placevals)
      "Map lowercase letter -> a preferred base coordinate from PLACEVALS.

Preference is for layer 1 if available; otherwise the coordinate with minimal
`daselt-abv--erg-score'."
      (let ((per-letter (make-hash-table :test 'equal)))
    (dolist (pv placevals)
      (let* ((coord (car pv)) (binding (daselt-abv--down (cdr pv))))
        (when (daselt-abv--letter-p binding)
          (push coord (gethash binding per-letter)))))
    (let ((out (make-hash-table :test 'equal)))
      (maphash
       (lambda (letter coords)
             (let* ((on-l1 (cl-find-if (lambda (cc) (= (car cc) 1)) coords))
                (best (or on-l1 (car (cl-sort (copy-sequence coords)
                                              (lambda (a b)
                                                    (< (daselt-abv--erg-score a)
                                                   (daselt-abv--erg-score b))))))))
           (puthash letter best out)))
       per-letter)
      out)))

(defun daselt-abv--affix-letters (affix)
  "Return a list of unique lowercase letter strings in AFFIX, in order,
excluding a letter that is among several within a [] bracket."
  (let ((seen (make-hash-table :test 'equal))
        (out '())
        (inside-brackets nil)
        (i 0))
    (while (< i (length affix))
      (let* ((ch (aref affix i))
             (s (downcase (string ch))))
        (cond
         ;; Check for opening bracket
         ((= ch ?\[) (setq inside-brackets t))
         ;; Check for closing bracket
         ((= ch ?\]) (setq inside-brackets nil))
         ;; Process letters if not inside brackets
         ((and (or (not inside-brackets)
                   (and (ignore-errors (= ?\[ (aref affix (1- i))))
                        (ignore-errors (= ?\] (aref affix (1+ i))))))
               (daselt-abv--letter-p s) (not (gethash s seen)))
          (puthash s t seen) (push s out))))
      (setq i (1+ i)))
    (nreverse out)))


(defun daselt-abv--letter-rarity (letter preferred-hash)
    "Return how many coordinates in PREFERRED-HASH bind to LETTER."
    (let ((n 0))
    (maphash (lambda (_coord binding)
                 (when (and (stringp binding) (string= (daselt-abv--down binding) letter))
                 (setq n (1+ n))))
             preferred-hash)
    n))

(defun daselt-abv--free-candidates (preferred-hash counts-hash)
  "Return coordinates not yet used in COUNTS-HASH."
  (cl-loop for coord in (daselt-abv--keys preferred-hash)
           unless (> (gethash coord counts-hash 0) 0)
           collect coord))

(defun daselt-abv--choose-fallback (preferred-hash counts-hash)
  "Choose a coordinate by minimal usage, then ergonomic cost."
  (let ((coords (daselt-abv--keys preferred-hash)))
    (car (cl-sort (copy-sequence coords)
                  (lambda (a b)
                    (let* ((ca (gethash a counts-hash 0)) (cb (gethash b counts-hash 0)))
                      (if (/= ca cb) (< ca cb)
                        (< (daselt-abv--erg-score a) (daselt-abv--erg-score b)))))))))

(defun daselt-abv--complement-hash (universe-hash subset-hash)
  "Return a hash of coords present in UNIVERSE-HASH but not in SUBSET-HASH."
  (let ((ht (make-hash-table :test 'equal)))
    (maphash (lambda (coord binding)
               (unless (gethash coord subset-hash) (puthash coord binding ht)))
             universe-hash)
    ht))

(defun daselt-abv--sorted-affixes-by-frequency (affixes freq-alist)
  "Sort AFFIXES by descending frequency using FREQ-ALIST; ties by length.

When frequencies and lengths are equal, sort lexicographically."
  (let* ((freq (abv-layout-alist->hash freq-alist))
         (pair (mapcar (lambda (a) (cons a (or (gethash a freq) 0))) affixes)))
    (mapcar #'car
            (cl-sort pair (lambda (a b)
                            (let ((fa (cdr a)) (fb (cdr b)))
                              (if (/= fa fb) (> fa fb)
                                (let ((la (length (car a))) (lb (length (car b))))
                                  (if (/= la lb) (< la lb) (string< (car a) (car b)))))))))))

(defun daselt-abv--ensure-hash-table (sym)
    "Ensure SYM is bound to a hash-table and return it.

If SYM is unbound, nil or not a hash-table, bind it to a fresh hash-table."
    (unless (and (boundp sym) (hash-table-p (symbol-value sym)))
    (set sym (make-hash-table :test 'equal)))
    (symbol-value sym))

(defun daselt-abv--normalize-frequencies (freqs)
  "Normalize FREQS to an alist of (STRING .

COUNT).

Accepted key shapes are: - string - (string), as produced by abv-corpus reducers
- symbol (its name is used)

Only positive integer counts are kept."
  (cl-loop for (k . v) in freqs
           for key = (cond
                      ((stringp k) k)
                      ((and (consp k) (stringp (car k))) (car k))
                      ((symbolp k) (symbol-name k))
                      (t nil))
           when (and key (integerp v) (> v 0))
           collect (cons key v)))

(defun daselt-abv--table->bindlist-var (table-sym)
  "Return the symbol to use for the bindlist variable from TABLE-SYM."
  (intern (replace-regexp-in-string "-table$" "-bindlist" (symbol-name table-sym))))


;; (cl-defmethod abv-compute-root-placevals ((layout daselt-abv-layout))
;;   "Return the valid root placevals for LAYOUT.

;; This method delegates to `daselt-abv--root-placevals' if available and is
;; used by higher-level root enumeration."
;;   (daselt-abv--root-placevals layout))

;; (cl-defmethod abv-layout-char-coords ((_layout abv-layout) sym)
;;   (car (daselt-bind--get-unique-layout-match (char-to-string sym))))

(defun daselt-abv-table->bindlist (table-sym)
  "Convert an affix table variable to a bindlist and define a companion var.

TABLE-SYM names a variable bound to a hash-table mapping affix string to
coordinate. Create and set a new variable whose name is TABLE-SYM with the
suffix \"-table\" replaced by \"-bindlist\" and whose value is a list of (COORDS
. AFFIX). Return the bindlist.

Interactively, prompt for a variable named like \"daselt-abv-*-table\"."
  (interactive
   (list (intern (completing-read "Affix table: " obarray
                                  (lambda (s)
                                    (and (string-match-p "^daselt-abv-.*-table$" (symbol-name s))
                                         (hash-table-p (symbol-value s))))
                                  t))))
  (unless (and (symbolp table-sym) (boundp table-sym) (hash-table-p (symbol-value table-sym)))
    (user-error "Table %s is not bound to a hash-table" table-sym))
  (let* ((tbl (symbol-value table-sym))
         (blist (cl-loop for k being the hash-keys of tbl using (hash-value v)
                         collect (cons v (if (stringp k) k (format "%s" k))))))
    (set (daselt-abv--table->bindlist-var table-sym) blist)
    blist))

;;;; Table assignment, visualization and lookup

;; (cl-defmethod abv-compute-root-placevals ((layout daselt-abv-layout))
;;   "Return the valid root placevals for LAYOUT (Daselt specialization)."
;;   (oref layout root-placevals))

;; (cl-defmethod abv-layout-visualize-layer ((layout daselt-abv-layout) table-id laycoord)
;;   "Visualize layer for Daselt layout by delegating to the base method."
;;   (cl-call-next-method))

;; (cl-defmethod abv-layout-lookup-affix ((layout daselt-abv-layout) table-id query)
;;   "Lookup in Daselt layout by delegating to the base method."
;;   (cl-call-next-method))

;; (cl-defmethod abv-layout-lookup-root ((layout daselt-abv-layout) root)
;;     "Lookup root in Daselt layout by delegating to the base method."
;;     (cl-call-next-method))

;;;; Root deep structure generation specialized for Daselt


(defun daselt-abv--seq-coords (seq)
  "Return list of coordinates from SEQ (plain or indexed)."
  (mapcar #'car (daselt-abv--seq-placevals seq)))

(defun daselt-abv--value-coords (val)
  "Return plain coordinates from VAL (which may be an abv-rich-value)."
  (if (cl-typep val 'abv-rich-value)
      (if (slot-boundp val 'plain-value)
          (slot-value val 'plain-value)
        nil)
    val))

(defvar daselt-abv--root-reverse-index nil
  "Reverse index for root-table: maps coords (as comparable list) to list of
root keys.

When non-nil, `daselt-abv--value-free-p' and `daselt-abv--collision-penalty' use
this for O(1) lookups instead of scanning the entire table. Bound dynamically by
`abv-typed-layout-type-root'.")

(defun daselt-abv--build-reverse-index (table)
  "Build a reverse index hash for TABLE (root-table).

Maps coordinate tuples (as comparable lists) to lists of root keys that share
that deep structure."
  (let ((idx (make-hash-table :test 'equal)))
    (maphash (lambda (k v)
               (let ((coords (daselt-abv--value-coords v)))
                 (when coords
                   (puthash coords (cons k (gethash coords idx nil)) idx))))
             table)
    idx))

(defun daselt-abv--value-free-p (coords table &optional overcount)
  "Return non-nil if COORDS are not present as a value in TABLE.

When OVERCOUNT is nil, return non-nil only if COORDS are strictly not present in
TABLE. When OVERCOUNT is a number, return non-nil if the number of occurrences
of COORDS in TABLE is less than or equal to OVERCOUNT. When OVERCOUNT is t,
return the count of occurrences of COORDS in TABLE.

This checks for exact matches of coordinate sequences against the values stored
in TABLE (which may be lists of coordinates or abv-rich-value objects).

When `daselt-abv--root-reverse-index' is non-nil, uses it for O(1) lookup
instead of scanning the entire table."
  (if daselt-abv--root-reverse-index
      (let ((count (length (gethash coords daselt-abv--root-reverse-index nil))))
        (if (numberp overcount)
            (<= count overcount)
          (if (eq overcount t)
              count
            (= count 0))))
    (if overcount
        (let ((count (cl-loop for v being the hash-values of table
                              count (equal coords (daselt-abv--value-coords v)))))
          (if (numberp overcount)
              (<= count overcount)
            count))
      (not (cl-loop for v being the hash-values of table
                    thereis (equal coords (daselt-abv--value-coords v)))))))
(defun daselt-abv--filter-candidates (cands separators table cue-table &optional overcount)
  "Filter CANDS by SEPARATORS and freedom in TABLE and CUE-TABLE.

If OVERCOUNT is nil, return a list of strictly free candidates. If OVERCOUNT is
t, calculate the minimum number of existing bindings for all candidates in
TABLE, and return only those candidates that have at most that many bindings.
CUE-TABLE entries are always checked for strict uniqueness."
  (let* ((min-bindings (if (eq overcount t)
                           (apply #'min
                                  (mapcar (lambda (c)
                                            (daselt-abv--value-free-p
                                             (daselt-abv--seq-coords c)
                                             table t))
                                          cands))
                         0))
         (threshold (if (eq overcount t) min-bindings 0)))
    (cl-loop for cand in cands
             for plain = (daselt-abv--seq-placevals cand)
             for coords = (daselt-abv--seq-coords cand)
             when (and
                   ;; Separator check
                   (not (and separators
                             (cl-some (lambda (pv)
                                        (cl-member (cdr pv) separators
                                                   :test (lambda (b s)
                                                           (and (stringp b)
                                                                (= (string-to-char b) s)))))
                                      plain)))
                   ;; Freedom checks
                   (daselt-abv--value-free-p coords table threshold)
                   (or (not cue-table)
                       (daselt-abv--value-free-p coords cue-table)))
             collect cand)))
(defun daselt-abv--score-candidates (cands layout root table wobj shared-matrix)
  "Score CANDS and return the best one (SEQ . SCORE)."
  (let ((scored (cl-loop for cand in cands
                         for score = (daselt-abv--score layout root cand table wobj shared-matrix)
                         when score
                         collect (cons cand score))))
    (car (cl-sort scored #'> :key #'cdr))))

(cl-defmethod abv-layout-visualize-layer ((_layout daselt-abv-layout) table-id laycoord)
  ;; Base method retained below for generic layouts.
  "Draw a visualization of TABLE-ID for the layer matching LAYCOORD.

TABLE-ID is one of prefix, suffix, infix or root. Ensure the companion bindlist
exists, filter its entries by LAYCOORD, and draw the placevals either in a
temporary buffer when called interactively or return an image when called
non-interactively."
  (let* ((table-sym (pcase table-id ('prefix 'daselt-abv-prefix-table)
                           ('suffix 'daselt-abv-suffix-table)
                           ('infix  'daselt-abv-infix-table)
                           ('root   'daselt-abv-root-table)
                           (_ (user-error "Unknown table-id %S" table-id)))))
    (when (and (symbolp table-sym) (boundp table-sym) (hash-table-p (symbol-value table-sym)))
      (unless (and (boundp (daselt-abv--table->bindlist-var table-sym))
                   (daselt-bind-bindlist-p (symbol-value (daselt-abv--table->bindlist-var table-sym))))
        (daselt-abv-table->bindlist table-sym))
      (let* ((blist (symbol-value (daselt-abv--table->bindlist-var table-sym)))
             (placevals (daselt-coords-placevals-matching-indexed-rx blist 0 laycoord))
             (drawer (if (called-interactively-p 'any)
                         #'daselt-coords-draw-placevals-in-temp-buffer
                       #'daselt-coords-draw-placevals)))
        (funcall drawer placevals nil nil current-prefix-arg)))))

(cl-defmethod abv-layout-lookup-affix ((_layout daselt-abv-layout) table-id query)
  "Lookup QUERY in TABLE-ID and echo its coordinate tuple.

TABLE-ID is one of prefix, suffix, infix or root. Return the coordinate (list
LAYER ROW COL) or nil when not found. When found, also message the mapping."
  (let* ((table-sym (pcase table-id ('prefix 'daselt-abv-prefix-table)
                           ('suffix 'daselt-abv-suffix-table)
                           ('infix  'daselt-abv-infix-table)
                           ('root   'daselt-abv-root-table)
                           (_ (user-error "Unknown table-id %S" table-id))))
         (tbl (and (boundp table-sym) (symbol-value table-sym)))
         (hit (and (hash-table-p tbl) (gethash query tbl))))
    (if hit
        (prog1 hit (message "%s => %S" query hit))
      (message "Not found in %S" table-id)
      nil)))

(cl-defmethod abv-layout-lookup-root ((_layout daselt-abv-layout) root)
  "Return the deep mapping for ROOT from LAYOUT's root-table.

The value is either a single placeval (for one-symbol assignments) or a list of
two placevals. Return nil if ROOT is not present."
  (let ((tbl (oref daselt-abv--default-layout root-table)))
    (and (hash-table-p tbl) (gethash root tbl))))



(defun daselt-abv--hand (coord)
  "Return the hand (left or right) used for COORD."
(let ((c (nth 2 coord))) (cond ((< c 0) 'left) ((> c 0) 'right) (t nil))))

(defun daselt-abv--cross-hand (c1 c2)
  "Return non-nil if C1 and C2 are typed with different hands."
  (let ((h1 (daselt-abv--hand c1)) (h2 (daselt-abv--hand c2))) (and h1 h2 (not
                                                                           (eq
                                                                            h1
                                                                            h2)))))

(defun daselt-abv--same-finger (c1 c2)
  "Return non-nil if C1 and C2 use the same finger (same column absolute value)."
  (= (abs (nth 2 c1)) (abs (nth 2 c2))))

(defun daselt-abv--pinky (c)
  "Return non-nil if coordinate C is typed with the pinky."
  (>= (abs (nth 2 c)) 5))

(defun daselt-abv--roll (c1 c2)
  "Return non-nil if C1 and C2 form an inward roll on the same hand and row."
  (and (eq (daselt-abv--hand c1) (daselt-abv--hand c2)) (= (nth 1 c1) (nth 1
                                                                           c2))
       (= 1 (abs (- (abs (nth 2 c1)) (abs (nth 2 c2)))))))

(defun daselt-abv--hold-column-for-layer (L)
  "Return the column index used to hold layer L, or nil if none."
  (pcase L (2 1) (3 6) (7 6) (8 6) (5 4) (6 3) (_ nil)))

(defun daselt-abv--hard-run-p (coords)
  "Return non-nil if COORDS form a hard same-layer run."
  (when (= (length coords) 2)
    (let* ((c1 (nth 0 coords)) (c2 (nth 1 coords))
           (L1 (nth 0 c1)) (L2 (nth 0 c2)))
      (when (= L1 L2)
        (let ((k (daselt-abv--hold-column-for-layer L1)))
          (when k
            (let ((sigs (list (and (= (abs (nth 2 c1)) k) (daselt-abv--hand c1))
                              (and (= (abs (nth 2 c2)) k) (daselt-abv--hand c2)))))
              (and (member 'left sigs) (member 'right sigs)))))))))

(cl-defun daselt-abv--ergonomic-score (seq wobj)
  "Compute the ergonomic subscore for SEQ under weights WOBJ.

SEQ is a list of placevals, each a cons (COORD . BINDING). COORD is the triple
\(LAYER ROW COL). The base value is the negative sum of `daselt-abv--erg-score'
over the coordinates.

Penalties and bonuses are then applied: - add penalty-pinky for each pinky
coordinate, - add penalty-row-jump for each non-home row, - add
penalty-same-finger when both coordinates use the same finger, - add
bonus-alternation when the hands alternate, - add bonus-roll when there is an
inward roll on the same hand and row.

All penalty and bonus slots are taken from WOBJ, an `abv-weights' instance. A
larger bonus increases the score; a larger penalty decreases it. If the
coordinates form a disallowed same-layer hold (`daselt-abv--hard-run-p'), return
nil to rule the candidate out."
  (let* ((coords (mapcar #'car seq)))
    (when (daselt-abv--hard-run-p coords) (cl-return-from daselt-abv--ergonomic-score nil))
    (let* ((base (- (apply #'+ (mapcar #'daselt-abv--erg-score coords))))
           (pen 0) (bon 0))
      (dolist (c coords)
        (when (daselt-abv--pinky c) (setq pen (+ pen (oref wobj penalty-pinky))))
        (unless (= (nth 1 c) 0) (setq pen (+ pen (oref wobj penalty-row-jump)))))
      (when (= (length coords) 2)
        (let ((c1 (nth 0 coords)) (c2 (nth 1 coords)))
          (when (daselt-abv--same-finger c1 c2) (setq pen (+ pen (oref wobj penalty-same-finger))))
          (when (daselt-abv--cross-hand c1 c2) (setq bon (+ bon (oref wobj bonus-alternation))))
          (when (daselt-abv--roll c1 c2) (setq bon (+ bon (oref wobj bonus-roll))))))
      (+ base (- pen) bon))))

(defun daselt-abv--availability-score (layout seq table)
  "Compute the availability subscore for SEQ on LAYOUT.

SEQ is the candidate deep structure (a list of placevals). The score favors
coordinates whose layer has a defined pair in LAYOUT's layer-pairs and slightly
penalizes reuse of the exact same deep structure already present in LAYOUT's
root-table.

The current implementation adds +0.1 if the starting coordinate has an available
upper-layer pair and subtracts 0.05 for each existing mapping equal to SEQ."
  (let* ((coord1 (car (car seq)))
         (L (nth 0 coord1)) (r (nth 1 coord1)) (c (nth 2 coord1))
         (pairs (slot-value daselt-abv--default-layout 'layer-pairs))
         (upper (cdr (assoc L pairs)))
         (pairedp (and upper
                       (assoc (list upper r c) (oref layout root-placevals) #'equal)))
         (deep seq)
         (cnt 0))
    (maphash (lambda (_k v) (when (equal v deep) (setq cnt (1+ cnt)))) table)
    (+ (if pairedp 0.1 0.0) (* -0.05 cnt))))

;;;; Collision avoidance via shared-affix penalty

(defun daselt-abv--shared-affix (matrix r1 r2)
  "Lookup shared-affix score between R1 and R2 in MATRIX alist."
  (or (abv-corpus-shared-affix-lookup matrix r1 r2)
      (abv-corpus-shared-affix-lookup matrix r2 r1)
      0))

(defun daselt-abv--collision-penalty (_layout root deep matrix table)
  "Sum shared-affix scores for ROOT with others bound to DEEP."
  (if (null matrix)
      0
    (if daselt-abv--root-reverse-index
        ;; Fast path: use reverse index to get only roots sharing this deep
        (let ((sum 0)
              (deep-key (if (cl-typep deep 'abv-rich-value)
                            (daselt-abv--value-coords deep)
                          deep))
              (roots (gethash deep-key daselt-abv--root-reverse-index nil)))
          (dolist (k roots sum)
            (let ((plain-k (abv-plain-value k)))
              (unless (string= plain-k root)
                (setq sum (+ sum (daselt-abv--shared-affix matrix root plain-k)))))))
      ;; Original path: scan entire table
      (let ((sum 0))
        (maphash (lambda (k v)
                   (let ((plain-k (abv-plain-value k)))
                     (when (and (not (string= plain-k root)) (equal v deep))
                       (setq sum (+ sum (daselt-abv--shared-affix matrix root plain-k))))))
                 table)
        sum))))

;; old duplicate removed
(defun daselt-abv--mnemonic-score (_layout _root indexed-seq weights)
  "Score INDEXED-SEQ for ROOT using mnemonic criteria.

INDEXED-SEQ is a list of indexed placevals where each element is ((LETTER .
 INDEX) . PLACEVAL).

The score combines two ideas: - smaller indices are better, especially when the
first element starts at index 0 in ROOT, which receives a large bonus; - letters
that are rarer (lower frequency) are preferred. Frequencies are looked up in the
LAYOUT's slot `letter-frequency-alist'.

When `letter-frequency-alist' is empty, the rarity term is skipped. If LETTER is
not found in the alist, treat it as very rare.

Return a real-valued score (higher is better)."
  (let* ((letter-weights (oref weights letter-weights))
         (use-freq (and (listp letter-weights) (> (length letter-weights) 0)))
         ;; Build a numeric rarity score where smaller frequency -> larger bonus.
         (freq-h (when use-freq (let ((ht (make-hash-table :test 'equal)))
                                  (dolist (kv letter-weights ht)
                                    (puthash (car kv) (cdr kv) ht)))))
         ;; indices of letters in the root
         (indices (mapcar (lambda (elt) (cdr (car elt))) indexed-seq))
         ;; Prefer early indices; use inverse with diminishing returns.
         (idx-term (apply #'+ (cl-mapcar (lambda (idx pos)
                                           (/ 1.0 (+ 1.0 idx (* 0.2 pos))))
                                         indices
                                         (number-sequence 0 (1- (length indices))))))
         ;; strong bonus for first element at index 0
         (start-bonus (if (and indices (= (car indices) 0)) 2.0 0.0))
         ;; rarity term: use -log(freq) with floor for unknowns
         (rarity-term (if (not use-freq)
                          0.0
                        (cl-loop for elt in indexed-seq
                                 for letter = (car (car elt))
                                 for freq = (or (and freq-h (gethash letter freq-h))
                                                0.0005)
                                 sum (- (log (max freq 1e-6)))))))
    ;; Calibrate: rarity should usually outweigh start-bonus when a rare
    ;; first letter like q/x/j competes with a frequent first letter, so
    ;; give rarity a larger coefficient.
    (+ (* 0.8 idx-term) start-bonus (* 1.2 rarity-term))))

(cl-defun daselt-abv--score (layout root seq table wobj shared-matrix)
  "Combine subscores for ROOT and SEQ using WOBJ and SHARED-MATRIX.

The total score S is:

  S = wE * ERG + wM * MN + wA * AV - C * COLL + SUM(1/L)/20

where: - ERG is from `daselt-abv--ergonomic-score' (on the plain, de-indexed
seq), - MN is from `daselt-abv--mnemonic-score' (on the indexed seq), - AV is
from `daselt-abv--availability-score' (on the plain seq), - COLL is the
collision value from `daselt-abv--collision-penalty'. - L runs over each letter.

SEQ can be a plain sequence (list of placevals) or an indexed sequence. Return
nil if ERG is nil, meaning the candidate is ergonomically invalid."
  (let* ((is-plain (and seq (consp (car seq)) (stringp (cdar seq))))
         (indexed-seq (if is-plain (daselt-abv--index-plain-seq root seq) seq))
         (plain (if is-plain seq (mapcar #'cdr indexed-seq)))
         (erg (daselt-abv--ergonomic-score plain wobj)))
    (when (null erg) (cl-return-from daselt-abv--score nil))
    (let* ((mn (daselt-abv--mnemonic-score layout root indexed-seq wobj))
           (av (daselt-abv--availability-score layout plain table))
           (wE (or (ignore-errors (oref wobj weight-ergonomic)) 1.0))
           (wM (or (ignore-errors (oref wobj weight-mnemonic)) 1.0))
           (wA (oref wobj weight-availability))
           (coll (daselt-abv--collision-penalty layout root plain shared-matrix table))
           (C (oref wobj root-collision-weight))
           (lS (daselt-abv--letter-score plain wobj)))
      (+ (* wE erg) (* wM mn) (* wA av) (* -1.0 C coll) lS))))

(defun daselt-abv--letter-score (seq wobj)
  "Calculate the frequency-based letter score for SEQ using WOBJ.

SEQ is a list of placevals. The score reflects the sum of inverse frequencies of
the base letters of the coordinates, normalized by 100."
  (let ((lW (oref wobj letter-weights)))
    (apply #'+ (mapcar (lambda (pv)
                         (let* ((place (car pv))
                                (base-letter (pcase-let ((`(,_l ,r ,c) place))
                                               (string-to-char (daselt-coords-binding `(1 ,r ,c)))))
                                (freq (alist-get base-letter lW)))
                           (if freq (/ (/ 1 freq) 100)
                             0)))
                       seq))))

;;;; Deep generation (updated)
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


(cl-defmethod abv-typed-layout-type-root ((layout daselt-abv-layout)
                                          (root string) table
                                          &optional separators shared-matrix
                                          language cue-table &key reset)
  "Compute deep structure for ROOT on LAYOUT using ring expansion.

This method enumerates base candidates, embellishes them, filters by valid
symbol sequences and relative freedom (uniqueness of values) in TABLE and
CUE-TABLE, and selects the best candidate by weighted score.

It stores and returns the chosen deep structure as a list of coordinate tuples
\(wrapped in an `abv-rich-value' if appropriate)."
  (let ((exists (gethash root table)))
    (if (and (not reset) exists)
        exists
      (let* ((daselt-abv--root-reverse-index (daselt-abv--build-reverse-index table))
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
             ;; (prefer-first-up-to (oref layout prefer-first-up-to))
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

(cl-defmethod abv-set-typings ((placevals list) (stats list)
                               &key separators table reset morphs letter-freq layout)
                        "Set typings using PLACEVALS and STATS lists.

Assign affixes to the given placevals according to the sorted frequencies in
STATS. MORPHS overrides STATS if provided. If RESET is nil, skip affixes that
are already present in TABLE."
                        (let* ((affixes (or morphs (mapcar #'car stats)))
         (used-coords (make-hash-table :test 'equal))
         (counts (make-hash-table :test 'equal))

         ;; Filter out separator characters.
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
controls whether existing entries may be replaced."
  (let* ((graph (abv-typed-layout-language-typing-graph layout language))
         (separators (and parse-data
                          (daselt-abv--parse-data-separators parse-data))))
    (unless graph
      (user-error "No graph found for %s in %s"
                  (oref language name) (oref layout name)))
    (let ((affix-result nil)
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
                               ((object-of-class-p
                                 stats 'abv-corpus-language-statistics)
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
                                        (not (abv-morph-abstraction
                                              morph language)))))
                             morphs))))
          (push (cons type
                      (abv-set-typings
                       placevals
                       (daselt-abv--normalize-frequencies frequency)
                       :separators separators
                       :table typing-table
                       :morphs typed-morphs
                       :reset reset
                       :layout layout))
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
                     :reset reset))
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


;; (defgroup daselt-abv-root nil
;;   "Root deep generation and measurement."
;;   :group 'daselt-abv)

;; (defcustom daselt-abv-root-enum-max 128
;;   "Maximum number of placevals to consider for root candidates."
;;   :type 'integer :group 'daselt-abv-root)

;;;; Root placevals validity helper

;; (or (oref layout root-placevals)
;;       (let* ((classes (slot-value layout 'root-classes))
;;              (special (slot-value layout 'special-placevals))
;;              (all (let ((print-level nil) (print-length nil))
;;                     (-filter
;;                      (lambda (cons)
;;                            (and (= 1 (length (cdr cons)))
;;                             (let* ((char (string-to-char (cdr cons)))
;;                                    (syx (with-syntax-table org-mode-syntax-table (char-syntax char))))
;;                               (cl-member syx classes :test #'=))))
;;                      (daselt-base-flatten-n-times
;;                       (cdr (daselt-coords-coordinatize-layout
;;                             (symbol-value daselt-dfk-layout))) 2))))
;;              (valid (cl-remove-if (lambda (cns) (cl-member (car cns) special :test #'equal)) all)))
;;         (oset layout root-placevals valid)
;;         valid))

;;;; Cue promotion (3-letter unique cues)

;; (cl-defmethod abv-typed-layout-promote-3letter-cues
;;     ((layout daselt-abv-layout) language roots freq-alist &optional budget)
;;     "Promote frequent three-letter words to one-symbol cues on LAYOUT.

;; LANGUAGE provides word knowledge via `abv-language-word-p'. ROOTS is a list of
;; root strings. FREQ-ALIST maps roots to counts and determines the processing
;; order. Up to BUDGET items are promoted. Return an alist of \(ROOT .
;; CUE-STRING)."
;;     (let* ((budget (or budget daselt-abv-three-letter-cue-budget))
;;          (freq (abv-layout-alist->hash freq-alist))
;;          (ordered (cl-sort (cl-remove-if-not
;;                             (lambda (r)
;;                                 (and (= (length r) 3)
;;                                    (abv-language-word-p language r)))
;;                             (copy-sequence roots))
;;                            (lambda (a b)
;;                                (let ((fa (gethash a freq 0)) (fb (gethash b freq 0)))
;;                                (if (/= fa fb) (> fa fb) (string< a b))))))
;;          (assigned 0)
;;          (report '())
;;          (cue-graph (ignore-errors (oref (cl-loop for graph in (oref layout typing-graphs)
;;                                                   if (eq (oref graph abv-language)
;;                                                          language)
;;                                                   return (oref graph cue-graph))
;;                                          cue-graph)))
;;          (cue-ht (if (hash-table-p cue-graph) cue-graph)))
;;     (cl-loop for r in ordered
;;              do (when (< assigned budget)
;;                   (let* ((deep (gethash r (oref layout root-table)))
;;                          (one (and (consp deep) (abv-placeval-p deep)))
;;                          (pv (if one deep (car (abv-layout-generate-symbol-sequence-cache layout "w"))))
;;                          (cue (and pv (cdr pv))))
;;                     (when (and cue (not (gethash cue cue-ht)))
;;                       (puthash r pv (oref layout root-table))
;;                       (puthash cue r cue-ht)
;;                       (push (cons r cue) report)
;;                       (setq assigned (1+ assigned)))
;;                     (when (and cue (gethash cue cue-ht))
;;                       (let ((alts (abv-layout-generate-symbol-sequence-cache layout "w"))
;;                             (found nil))
;;                         (dolist (alt alts)
;;                           (let ((c (cdr alt)))
;;                             (when (and (not found) (not (gethash c cue-ht)))
;;                               (puthash r alt (oref layout root-table))
;;                               (puthash c r cue-ht)
;;                               (push (cons r c) report)
;;                               (setq assigned (1+ assigned) found t))))))))
;;              finally return (nreverse report))))


;; (defun daselt-abv-derive-weights-from-pairs (&optional base-weights)
;;   "Derive an ergonomic/mnemonic weight split
;;                     from timing statistics.

;; Collect mean and standard deviation of recorded pair times in
;; `daselt-abv--pair-stats' and adjust the ergonomic weight :wE by a scaled z-score
;; around 120ms. The mnemonic weight :wM is set to 1 - :wE.

;; BASE-WEIGHTS is a plist (:wE :wM) used as a starting point. Return a plist with
;; the updated weights."
;;   (let* ((w (or base-weights '(:wE 0.6 :wM 0.4)))
;;          (wE (plist-get w :wE))
;;          (times '()))
;;     (maphash (lambda (_k v) (push (cdr v) times)) daselt-abv--pair-stats)
;;     (if (null times)
;;         w
;;       (let* ((mean (/ (apply #'+ times) (float (length times))))
;;              (var (/ (apply #'+ (mapcar (lambda (x) (let ((d (- x mean))) (* d d))) times))
;;                      (max 1.0 (1- (float (length times))))))
;;              (sd (sqrt (max var 1e-6)))
;;              (z (/ (- mean 120.0) (max sd 1e-6)))
;;              (k 0.05)
;;              (wE2 (max 0.0 (min 1.0 (+ wE (* k z)))))
;;              (wM2 (- 1.0 wE2)))
;;         (list :wE wE2 :wM wM2)))))


;;;; Distillation
(cl-defmethod abv-typed-layout-morph-sequence-string ((seq list) (layout daselt-abv-layout)
                                                      (language abv-language) &key not-cued)
                          "Daselt method for
                      `abv-typed-layout-morph-sequence-string'.

Can also handle coords and coord- and placeval-sequences in the LAYOUT's graph
for LANGUAGE.

If no typing can be found for a morph, uses the empty string."
                          (let* ((graph (abv-typed-layout-language-typing-graph layout language))
         (in-cue (and (not not-cued)
                      (= 1 (length seq)) ; Assume it's in the cue if it's a three-letter word sequence.
                      (= 3 (length (caar seq)))))
         (result (mapconcat (lambda (morph)
                                                      (let* ((type (cdr morph))
                                     (abs (if (or in-cue (cl-member type '(morph-separator formal))) ; There should be no abstractions for separators, we'll just use them as-is. Also none for cued sequences.

                                                                                              (car morph)
                                                                    (abv-morph-abstraction morph language)))
                                     (typing (abv-typed-layout-morph-typing abs type graph))
                                     (plain-typing (abv-plain-value typing)))
                                (if typing
                                                                                    (cond ((stringp plain-typing)
                                           plain-typing)
                                          ((daselt-coords-p plain-typing)
                                           (daselt-coords-binding plain-typing))
                                          ((cl-every #'daselt-coords-p plain-typing)
                                           (mapconcat #'daselt-coords-binding plain-typing))
                                          ((cl-every (lambda (plv)
                                                                               (and (consp plv)
                                                            (daselt-coords-p (car plv))))
                                                     plain-typing)
                                           (mapconcat (lambda (plv) (daselt-coords-binding (car plv)))
                                                      plain-typing)))
                                  ""))) ; Use empty string for untyped morphs
                            seq)))
    ;; If no cued symbol has been found, try un-cued ones.
    (if (daselt-base-string-exists-and-nonempty result)
                                                        result
                              (if in-cue
                                                          (abv-typed-layout-morph-sequence-string seq layout language :not-cued t)))))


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


;;;; Distillation helpers
;; (defun daselt-abv--word-co-atoms (table word-desc)
;;   "Return co-atoms for WORD-DESC in TABLE.

;; WORD-DESC is a plist as returned by `abv-language-table-sequence-words-layout'.
;; Co-atoms are obtained via `abv-language-table-morph-sequence-co-atoms' on the
;; word morph sequence.

;; The result is a list of rich values. `abv-plain-value' yields the co-atom morph
;; sequence and `abv-rich-value' its `:start' and `:end' properties in the
;; word-local coordinate system."
;;   (let ((word-morphs (plist-get word-desc :morphs)))
;;     (abv-language-table-morph-sequence-co-atoms word-morphs table)))


(defun daselt-abv--word-choice-first (word-desc choice-positions)
  "Return the first-choice morph and its global position for WORD-DESC.

If no choice position falls within the word's morph span, this falls back to the
very first morph of the word. The return value is a cons `(GLOBAL-POSITION .
MORPH)'."
  (let* ((word-positions (plist-get word-desc :morph-positions))
         (word-morphs (plist-get word-desc :morphs))
         (intersection (cl-intersection (copy-sequence word-positions)
                                        (copy-sequence choice-positions)))
         (best-pos (if intersection
                       (apply #'min intersection)
                     (car word-positions))))
    (cons best-pos (nth (cl-position best-pos word-positions) word-morphs))))



(defun daselt-abv--co-atom-word-candidates (word-desc co-atom-rv)
  "Generate candidate morph sequences for a word, anchored on a co-atom.

WORD-DESC describes the word's morph span. CO-ATOM-RV is a plain or rich value
for a co-atom within that word. If CO-ATOM-RV is a plain value, it is assumed to
match nowhere.

Returns a list of candidate subsequences for the word, ordered by the plan's
heuristics (extremal forms, outward-to-inward affix combinations). Uses
`abv-morph-powerlist' to enumerate affix sets."
  (let* ((word-morphs (plist-get word-desc :morphs))
         (co-seq (abv-plain-value co-atom-rv))
         (props (if (abv-rich-morph-sequence-p co-atom-rv)
                    (oref co-atom-rv property-plist)))
         (co-start (plist-get props :start))
         (co-end (plist-get props :end))
         (candidates '()))
    (if (and co-start co-end)
        (let* ((prefix-morphs (cl-subseq word-morphs 0 co-start))
               (suffix-morphs (cl-subseq word-morphs (1+ co-end)))
               ;; For powerlist, affixes should be ordered outward-to-inward.
               ;; Prefixes are already in this order. Suffixes must be reversed.
               (outer-prefixes prefix-morphs)
               (outer-suffixes (reverse suffix-morphs))
               (prefix-sets (cons nil (abv-morph-powerlist outer-prefixes)))
               (suffix-sets (cons nil (abv-morph-powerlist outer-suffixes)))
               (roots-in-co (cl-remove-if-not (lambda (m) (eq (cdr m) 'root))
                                              co-seq)))
          (dolist (pre-subset prefix-sets)
            (dolist (suf-subset suffix-sets)
              (let* ((suf-subset-ordered (reverse suf-subset)) ; Restore order
                     (affixed-form (append pre-subset co-seq suf-subset-ordered)))
                ;; Add the standard affixed form.
                (push affixed-form candidates)
                ;; Add the extremal-affixed form if it's different.
                (when (> (length roots-in-co) 1)
                  (let* ((first-root (car roots-in-co))
                         (last-root (car (last roots-in-co)))
                         (extremal-co (if (eq first-root last-root)
                                          (list first-root)
                                        (list first-root last-root)))
                         (extremal-form (append pre-subset extremal-co suf-subset-ordered)))
                    (unless (equal affixed-form extremal-form)
                      (push extremal-form candidates)))))))

          (nreverse candidates))
      (remq nil (abv-morph-powerlist word-morphs)))))

(defun daselt-abv--apply-word-variant (base-seq word-desc word-variant)
  "Return a new sequence by substituting WORD-VARIANT for a word in BASE-SEQ.

WORD-DESC describes the target word's position in BASE-SEQ."
  (let* ((positions (plist-get word-desc :morph-positions))
         (start (car positions))
         (end (car (last positions))))
    (append (cl-subseq base-seq 0 start)
            word-variant
            (cl-subseq base-seq (1+ end)))))

(cl-defun daselt-abv--exit-if-suitable (full-cand+pos table layout &key rep? max?
                                                      )
  "Throw found-distillate if FULL-CAND+POS is unique and suitable.

Evaluates against TABLE and LAYOUT. REP? indicates if the sequence is
representable, and MAX? indicates if a maximal check is required."
  (and-let* ((lang (oref table language))
             (full-cand (mapcar #'car (sort full-cand+pos :key #'cdr)))
             (cand-str (abv-typed-layout-morph-sequence-string full-cand layout lang))
             (seq-contains-root (cl-some (lambda (morph) (eq 'root (cdr morph))) full-cand))
             (seq-unique (abv-distillate-sequence-unique-p full-cand table))
             (str-unique-or-maximal
              (or (not rep?)
                  (let ((existing (gethash cand-str (oref (oref table caches)
                                                          reverse-distillate-strings-cache))))
                    (or (not existing)
                        max?))))
             (is-free (and seq-unique str-unique-or-maximal)))
    (throw 'found-distillate full-cand+pos)))



(cl-defun daselt-abv--try-cands
        (rseq choice table layout &key context variants continue rep?)
    "Recursively try candidate variations for RSEQ using CHOICE on LAYOUT.

TABLE is the `abv-language-table'. CONTEXT and VARIANTS track the ongoing
combination state. CONTINUE and REP? govern whether the algorithm should stop
after the first unique candidate or exhaust variations. Return a list of valid
morph sequence candidate variants."
    (let* ((binding-specs
          (mapcar
           (lambda (type)
               (eval
              `(if (cl-some (lambda (morph-idx)
                                (eq (quote ,type)
                                  (cdar morph-idx)))
                            (quote ,choice))
                       (cons (cl-remove-if-not
                          (lambda (morph-idx)
                              (eq (quote ,type)
                                (cdar morph-idx)))
                          (quote ,choice))
                         (quote ,type)))))
           '(formal morph-separator infix prefix suffix root)))
         (formal+pos+type (nth 0 binding-specs))
         (morph-separators+pos+type (nth 1 binding-specs))
         (infixes+pos+type (nth 2 binding-specs))
         (prefixes+pos+type (nth 3 binding-specs))
         (suffixes+pos+type (nth 4 binding-specs))
         (roots+pos+type (nth 5 binding-specs))
         (new-run-bindings
          (remq nil
                (mapcar
                 (lambda (affixes+pos+type)
                     (when affixes+pos+type
                     (let ((binds-of-type (abv-morph-powerlist (car affixes+pos+type))))
                       (if (eq 'root (cdr affixes+pos+type))
                               (remq nil binds-of-type)
                           binds-of-type))))
                 `(,formal+pos+type ,morph-separators+pos+type
                                    ,infixes+pos+type ,prefixes+pos+type
                                    ,(cons (nreverse
                                            (car suffixes+pos+type))
                                           (cdr suffixes+pos+type))
                                    ,roots+pos+type))))
         new-variants)

    (named-let recur ((runlist nil)
                      (run-bindings new-run-bindings)
                      (rep? rep?)
                      (max? (not continue)))

      (if run-bindings
              (let  ((possible-subsets (car run-bindings))
                 (future-variations (cdr run-bindings)))

            (cl-loop for type-subset in possible-subsets
                     do (let ((new-runlist (append runlist type-subset)))
                          (recur new-runlist future-variations rep? nil))
                     finally do (if max?
                                        (let ((new-runlist (append runlist (car (last possible-subsets)))))
                                      (recur new-runlist future-variations rep? t)))))

        (let* ((cand-seq runlist)
               (full-cand+pos (cl-union cand-seq context :test #'equal)))
          (when (and cand-seq (car cand-seq) (not (equal full-cand+pos context)))
            (daselt-abv--exit-if-suitable
             cand-seq table layout :rep? rep? :max? max?)
            (push (cl-union cand-seq context :test #'equal) new-variants)))))

    (if continue
            new-variants
        (if (abv-rich-morph-sequence-representable? rseq)
              (progn
              (setf (abv-rich-morph-sequence-representable? rseq)
                  nil)

              (named-let recur ((runlist nil)
                              (run-bindings new-run-bindings)
                              (rep? nil)
                              (variants variants))

              (if run-bindings
                      (let ((possible-subsets (car run-bindings))
                        (future-variations (cdr run-bindings)))

                    (dolist (type-subset possible-subsets)
                      (let ((new-runlist (append runlist type-subset)))
                        (recur new-runlist future-variations rep? variants))))

                (let* ((cand-seq runlist)
                       (full-cand+pos (cl-union cand-seq context :test #'equal))
                       (variants (push cand-seq variants)))

                  (daselt-abv--exit-if-suitable
                   full-cand+pos table layout
                   :rep? nil)

                  variants))))
        (error
         "Morph-sequence collision in %s, use\n
`abv-edit-morph-sequence-collisions' or similar"
         (or (ignore-errors (oref table name)) table)))))
    )


(defun daselt-abv--handle-distillate-collision (table layout caches seq
                                                      already-distillate lang)
  "Handle a collision where SEQ is already the distillate of ALREADY-DISTILLATE.

Prompt the user for action. Return non-nil if distillation for SEQ should be
skipped."
  (let ((choice (read-char-choice
                 (format "Sequence %s is already the distillate of %s. [q]uit, [a]nyway, [r]e-distill other? "
                         seq already-distillate)
                 '(?q ?a ?r)))
        (skip-distillation nil))
    (pcase choice
      (?q (setq skip-distillation t)
          (user-error "Distillation aborted"))
      (?a nil)
      (?r
       (setq skip-distillation nil)
       (let* ((oa (oref table obarray))
              (hoa (and (slot-boundp table 'hidden-obarray) (oref table hidden-obarray)))
              (seq2-sym (cl-some (lambda (oar)
                                   (and (obarrayp oar)
                                        (catch 'found
                                          (mapatoms (lambda (s)
                                                      (when (equal (get s :morph-sequence) already-distillate)
                                                        (throw 'found s)))
                                                    oar))))
                                 (list oa hoa)))
              (word-seq (and seq2-sym (get seq2-sym :word-sequence)))
              (comp-str (and seq2-sym (symbol-value seq2-sym)))
              (key-str (and seq2-sym (symbol-name seq2-sym)))
              (rseq2
               ;; (abv-language-table--find-rich-sequence
               ;;  already-distillate
               ;;  (oref caches table-rich-morph-sequence-cache))
               (make-abv-rich-morph-sequence
                :morph-sequence already-distillate
                :abstraction (abv-morph-sequence-abstraction already-distillate lang :refresh t)
                :representable? t
                :word-sequence word-seq
                :composite-string comp-str
                :key-string key-str)))
         (if rseq2
             (if (y-or-n-p "Reset typings and rebind symbols for the other sequence? ")
                 (abv-language-table-rebind-sequences table layout (list rseq2) :reset t)
               (abv-distill table layout :rseqs (list rseq2) :sync t :reset t))
           (message "Could not find rich sequence for %s" already-distillate))

         (remhash already-distillate (oref table distillate))
         (remhash seq (oref caches reverse-distillate-cache)))))
    skip-distillation))


(defun daselt-abv--find-distillate-candidate (rseq table layout
                                                   lang word-separator-regexp
                                                   sym seq rep? beginning-only directed-only)
                "Find and return the final distillation candidate for RSEQ.

This function handles both single-word and multi-word morph sequences."
                (if (= 1 (length seq))
                                  (mapcar (lambda (morph) (cons morph 0)) seq)
                  (let* ((words (abv-language-table-sequence-words-layout rseq table word-separator-regexp))
           (single-word? (or (not words) (= (length words) 1)))
           (choice (if single-word?
                                                   (abv-language-table-distillation-choice-sequence rseq table (unless single-word? words))))
           (sorted-words (and words (abv-language-table-sort-words words table)))
           (caches (oref table caches))
           (already-distillate (or (gethash (mapcar #'car choice) (oref caches reverse-distillate-cache))))
           skip-distillation)

      (when already-distillate
        (setq skip-distillation
              (daselt-abv--handle-distillate-collision
               table layout caches (mapcar #'car choice) already-distillate lang)))

      (unless skip-distillation
        (catch 'found-distillate
          (if single-word?
                                          (daselt-abv--try-cands rseq choice table layout :rep? rep?)
                          (let (prior-variants)
              (cl-loop for word-num from 0 to (1- (length sorted-words))
                       do (let* ((word-plist (nth word-num sorted-words))
                                 (word-morph-seq (plist-get word-plist :morphs))
                                 (word-string (plist-get word-plist :string))
                                 (word-beginning (car (plist-get word-plist :morph-positions)))
                                 (rich-word-morph-seq (make-abv-rich-morph-sequence
                                                       :morph-sequence word-morph-seq
                                                       :composite-string word-string
                                                       :word-sequence (list word-plist)))
                                 (word-dist (mapcar (lambda (cns)
                                                                    (cons (car cns) (+ word-beginning (cdr cns))))
                                                    (or (abv-language-table-get-distillate-sequence table word-morph-seq t)
                                                        (and (if (string-match-p
                                                                  (abv-rx-to-string lang (abv-script-combined-separator-rx lang '(ms)))
                                                                  word-string)
                                                                                             (if sym
                                                                                                 (error "Word \"%s\" in word-sequence of symbol \"%s\" contains a word-separator" word-string sym)
                                                                                 (error "Word \"%s\" contains a word-separator" word-string))
                                                               (abv-distill table layout :initial-level nil :sync t :beginning-only beginning-only :directed-only directed-only :re-distill nil :rseqs (list rich-word-morph-seq)))
                                                             (abv-language-table-get-distillate-sequence table word-morph-seq t)))))
                                 (firsts-of-others (mapcar (lambda (plist)
                                                                           (cons (car (plist-get plist :morphs))
                                                                   (car (plist-get plist :morph-positions))))
                                                           (cl-subseq sorted-words (1+ word-num)))))
                            (setq choice (append choice word-dist))
                            (setq prior-variants
                                  (if prior-variants
                                                                  (apply #'append
                                             (cl-loop for var in prior-variants
                                                      collect (daselt-abv--try-cands
                                                               rich-word-morph-seq word-dist table layout
                                                               :context (or var firsts-of-others)
                                                               :continue t :rep? rep?)))
                                    (daselt-abv--try-cands
                                     rich-word-morph-seq word-dist table layout
                                     :context firsts-of-others :continue t :rep? rep?))))
                       finally do (progn
                                                  (setq choice (append choice (remq nil (cl-mapcar (lambda (morph idx)
                                                                                                     (if (eq 'formal (cdr morph))
                                                                                                                       (cons morph idx)))
                                                                                     seq (daselt-base-cardinal (length seq))))))
                                                  (daselt-abv--try-cands rseq choice table layout :rep? rep?))))))))))

;; (cl-defun daselt-abv--try-cands (rseq choice table layout &key context variants continue runlist run-bindings rep?)

;;   (if choice
;;       (setq run-bindings
;;             (pcase-let
;;                 ((`(,formal+pos+type ,morph-separators+pos+type ,prefixes+pos+type ,infixes+pos+type ,suffixes+pos+type ,roots+pos+type)
;;                   (mapcar (lambda (type)
;;                             (eval `(if (cl-some (lambda (morph-idx)
;;                                                   (eq (quote ,type)
;;                                                       (cdar morph-idx)))
;;                                                 (quote ,choice))
;;                                        (cons (cl-remove-if-not (lambda (morph-idx)
;;                                                                  (eq (quote ,type)
;;                                                                      (cdar morph-idx)))
;;                                                                (quote ,choice))
;;                                              (quote ,type)))))
;;                           '(formal morph-separator infix prefix suffix root))))
;;               (remq nil
;;                     (mapcar (lambda (affixes+pos+type)
;;                               (if affixes+pos+type
;;                                   (eval `(abv-morph-powerlist (quote ,(car affixes+pos+type))))))
;;                             `(,formal+pos+type ,morph-separators+pos+type ,infixes+pos+type ,prefixes+pos+type
;;                                                ,(cons (nreverse (car suffixes+pos+type))
;;                                                       (cdr suffixes+pos+type)) ; Outside-in order for suffixes.
;;                                                ,roots+pos+type))))))
;;   (if run-bindings
;;       (let ((possible-subsets (car run-bindings))
;;             (future-variations (cdr run-bindings)))
;;         (dolist (type-subset possible-subsets)
;;           (let ((runlist (append runlist type-subset)))
;;             (daselt-abv--try-cands rseq nil table layout :context context :variants variants :continue continue :runlist runlist :run-bindings future-variations :rep? rep?))))

;;     (let ((cand-seq runlist))
;;       (when cand-seq (daselt-abv--exit-if-suitable cand-seq table layout :context context :rep? rep?)
;;             (push cand-seq variants)))

;;     ;; If this is part of a longer key, return the variants, else try if we set the sequence unrepresentable.
;;     (if choice ; Filters out calls that are not initial-level.
;;         (if continue variants
;;           (if (abv-rich-morph-sequence-representable? rseq)
;;               (progn (setf (abv-rich-morph-sequence-representable? rseq) nil)
;;                      (setq rep? nil)
;;                      (daselt-abv--try-cands rseq choice table layout :context context :variants variants :continue continue :rep? rep?))
;;             (error "Morph-sequence collision in %s, use
;;           `abv-edit-morph-sequence-collisions' or similar"
;;                    (or (ignore-errors (oref table name)) table))))))
;;   )



(cl-defmacro daselt-abv--run-unless-formal-separator-match (lang word-string sym &rest body)
                                          ;; Let's do a quick check here to ensure we don't land in an infinite recursion.
                                          `(if (string-match-p (abv-rx-to-string ,lang (abv-script-combined-separator-rx ,lang '(ms)))
                       ,word-string)
                                                                                       (if ,sym
                                                                                           (error "Word \"%s\" in word-sequence of symbol \"%s\" contains a word-separator" ,word-string ,(symbol-name sym))
         (error "Word \"%s\" contains a word-separator" ,word-string))
     ,@body))

(cl-defun daselt-abv--distill-helper (table layout &key status-symbol re-distill
                                            beginning-only directed-only rseqs
                                            (initial-level t) no-cache-refresh reset)
    "Helper for `abv-distill' to run in a thread.

This function encapsulates the core logic of the Daselt-specific distillation
algorithm. It processes all sequences in TABLE, generating distillates based on
multi-word variation.

RE-DISTILL, if non-nil, forces re-computation. STATUS-SYMBOL is an optional
progress tracker used by `abv-run-in-background'.

If RESET, reset the given RSEQS but don't clear out the previous distillate."
    (if initial-level (message "Starting Daselt distillation for table %s..." (oref table name)))

    (when (or re-distill (and reset (not rseqs)))
    (oset table distillate (make-hash-table :test 'equal))
    (setq daselt-abv-undistilled nil))

    (let* ((stats (abv-language-read-statistics table layout))
         (lang (oref table language))
         (script (oref lang script))
         (word-separator-regexp (abv-rx-to-string lang (abv-script-combined-separator-rx script '(ms))))
         (caches (if (and initial-level (not no-cache-refresh))
                             (abv-language-table-set-distillation-caches table layout :statistics stats :rseqs rseqs :re-distill re-distill :reset reset)
                       (oref table caches)))
         (new-rich (if (or (not rseqs)
                           (and initial-level (not no-cache-refresh)))
                               (oref caches new-rich-morph-sequence-cache)
                         rseqs))
         (overall-count (length new-rich))
         (current-count 0)
         distillate
         undistilled?)

    (when status-symbol
      (setf (slot-value status-symbol 'target-count) overall-count)
      (setf (slot-value status-symbol 'current-type) "distilling"))

    ;; 1. Partition sequences into representable and non-representable using the cue-table for 3-letter words.
    (cl-loop for current-count from 0 to (1- (length new-rich))
             do (let ((rseq (nth current-count new-rich)))
                  (when (and-let* ((abv-rich-morph-sequence-representable? rseq)
                                   (comp-str (abv-rich-morph-sequence-composite-string rseq))
                                   (seq (abv-rich-morph-sequence-morph-sequence rseq))
                                   (long-enough (>= (length comp-str) 3))))
                    (setf (abv-rich-morph-sequence-representable? rseq) t))))

    ;; 2. Process all sequences in a single, globally sorted pass.
    (dolist (rseq new-rich)

      (setq undistilled? nil)
      (let ((seq (abv-rich-morph-sequence-morph-sequence rseq)))
        (unless reset
          (setq distillate (abv-language-table-get-distillate-sequence table seq)))

        (or distillate ; If we already have a distillate, we can return immediately.
            (let* ((key (abv-rich-morph-sequence-key-string rseq))
                   (sym (and (stringp key)
                             (intern-soft key (oref table obarray))))
                   (final-candidate nil)
                   (rep? (abv-rich-morph-sequence-representable? rseq))
                   (already-distillate (or (gethash seq (oref caches reverse-distillate-cache))))
                   (skip-distillation nil))

              (when already-distillate
                (setq skip-distillation
                      (daselt-abv--handle-distillate-collision
                       table layout caches seq already-distillate lang)))

              (if skip-distillation
                          (progn
                        (push rseq daselt-abv-undistilled)
                        (setq undistilled? t))

                (setq final-candidate (daselt-abv--find-distillate-candidate
                                       rseq table layout lang word-separator-regexp
                                       sym seq rep? beginning-only directed-only))

                ;; 3. Get positions and register the distillate.
                (if final-candidate
                            (let ((positions (sort (mapcar #'cdr final-candidate))))
                      (abv-language-table-register-distillate
                       table (abv-rich-morph-sequence-morph-sequence rseq) positions layout rep? sym))
                  (push rseq daselt-abv-undistilled)
                  (setq undistilled? t))))))

      (when status-symbol
        (cl-incf (slot-value status-symbol 'current-count)))

      (cl-incf current-count)
      (if initial-level (message (if undistilled? " \"%s\" could not be distilled, %s of %s complete."
                                   "Distilled \"%s\", %s of %s complete.")
                                 (and (abv-rich-morph-sequence-composite-string rseq)
                                      (abv-rich-morph-sequence-composite-string rseq))
                                 current-count overall-count))

      (ignore (oset caches new-rich-morph-sequence-cache (cl-delete rseq (oref caches new-rich-morph-sequence-cache))))))

    (if initial-level (message "Daselt distillation complete for table %s." (oref table name)))

    (if rseqs
              (abv-language-table-get-distillate-sequence table (car rseqs))
        table))


(cl-defmethod abv-distill ((table abv-language-table) (layout daselt-abv-layout)
                           &key (sync t) re-distill (beginning-only t) (directed-only t) rseqs (initial-level t) no-cache-refresh reset)
      "Daselt-specific distillation algorithm using multi-word variation.

This method implements the oplax distillation strategy. It processes all
sequences in a stable, length-sorted order.

For multi-word sequences, it varies one word at a time (in importance order),
keeping other words fixed to their `first-choice' morph. Candidates are
generated for the active word using its co-atoms and affix combinations.
Uniqueness is always tested on the full candidate sequence.

Representable sequences must yield unique distillate strings, while
non-representable ones do not, though uniqueness is still preferred.

When SYNC is nil, this operation runs in the background."
      (if sync
              (daselt-abv--distill-helper table layout :rseqs rseqs :re-distill re-distill :beginning-only beginning-only :directed-only directed-only :initial-level initial-level :no-cache-refresh no-cache-refresh :reset reset)
        (let* ((lang (oref table language))
           (lname (and lang (oref lang name)))
           (status-symbol (intern (format "abv-progress-distill-%s-%s-%s"
                                          (oref table name)
                                          (oref layout name)
                                          lname))))
      (eval `(progn
                   (defvar ,status-symbol nil
                     ,(format "Progress status for distilling table %s with layout %s for language %s."
                          (oref table name)
                          (oref layout name)
                          lname))
                   (abv-run-in-background
                           ,status-symbol
                     (daselt-abv--distill-helper ,table ,layout :status-symbol ,status-symbol :beginning-only ,beginning-only :directed-only ,directed-only :reset ,reset)))))))

(defun my-one-hot (dim idx)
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
                                                 (my-one-hot d j)
                                               (make-list d nil))))))))


(cl-defmethod abv-typed-layout-embellished-sequence-string ((seq list)
                                                            (layout daselt-abv-layout)
                                                            (table abv-language-table)
                                                            &key taken-strings)
  "Daselt method for `abv-typed-layout-embellished-sequence-string'.

This method uses `daselt-abv--embellish' to systematically generate variations
of the typing string for SEQ until one is found that is not already in the
table's reverse distillate string cache."
  (let* ((language (oref table language))
         (indexed-coords (apply #'append (cl-mapcar (lambda (morph idx)
                                                      (let ((coords (abv-plain-value (abv-typed-layout-morph-typing morph layout language))))
                                                        (if (daselt-coords-p coords)
                                                            (list (cons idx coords))
                                                          (mapcar (lambda (coord) (cons idx coord))
                                                                  coords))))
                                                    seq (daselt-base-cardinal (length seq)))))
         (base-coords (mapcar #' cdr indexed-coords))
         (base-string (apply #'concat (mapcar (lambda (coords)
                                                (daselt-coords-binding coords))
                                              base-coords)))
         (base-chars (string-to-list base-string))
         (base-data (list (cl-mapcar (lambda (char idx-coords)
                                       (let ((idx (car idx-coords))
                                             (coords (cdr idx-coords)))
                                         (cons (cons char idx)
                                               (cons coords (char-to-string char)))))
                                     base-chars indexed-coords)))
         (base-length (length (car base-data)))
         (onep (and (= 1 base-length)
                    (= 1 (length (cddaar base-data))))) ; Both string and morph-sequence have length 1.
         (embellishment-search-rings
          (daselt-abv--make-search-rings base-length))
         ;; (valid-seqs (abv-layout-generate-symbol-sequence-cache
         ;;              layout ))
         final-string)

    (unless onep  ; If it should have a one-symbol abbrev, don't try to use another symbol, or it might mess up the relation to the cue-table.
      (catch 'found-unique
        (let ((found-cands nil))
          (dolist (ring embellishment-search-rings)
            (let* ((embellished-typings (daselt-abv--embellish base-data ring))
                   (embellished-strings (mapcar (lambda (typings)
                                                  (let* ((pv-seq (mapcar #'cdr typings)))
                                                    (when (cl-every (lambda (rpv) ; Let's filter out invalid embellishments by checking that each morph gets a right placeval.
                                                                      (and-let* ((meta (car rpv))
                                                                                 (pv (cdr rpv))
                                                                                 (idx (cdr meta))
                                                                                 (orig (nth idx seq))
                                                                                 (type (cdr orig))
                                                                                 (slot-sym (if (memq type `(formal morph-separator))
                                                                                               `separator-placevals
                                                                                             (intern (concat (symbol-name type) "-placevals"))))
                                                                                 (type-pvs (slot-value layout slot-sym)))
                                                                        (member pv type-pvs)))
                                                                    typings)
                                                      (mapconcat (lambda (pv)
                                                                   (cdr pv))
                                                                 pv-seq))))
                                                embellished-typings)))
              (setq found-cands (append found-cands embellished-strings))
              (dolist (candidate embellished-strings)
                (when (and candidate
                           (not (cl-member candidate taken-strings :test #'string=)))
                  (setq final-string candidate)
                  (throw 'found-unique t)))))

          ;; (if onep
          ;;     (dolist (candidate (abv-layout-generate-symbol-sequence-cache layout "r"))
          ;;       (when (not (cl-member candidate taken-strings :test #'string=))
          ;;         (setq final-string candidate)
          ;;         (throw 'found-unique t))))

          (let ((i 0)) ; Try by appending numbers.
            (cl-loop do (dolist (candidate found-cands)
                          (let ((emb-cand (format "%s␟%s" candidate (if (> i 0) i ""))))
                            (when (not (cl-member emb-cand taken-strings :test #'string=))
                              (setq final-string emb-cand)
                              (throw 'found-unique t))))
                     do (dolist (candidate found-cands)
                          (let ((emb-cand (format "%s␠%s" candidate (if (> i 0) i ""))))
                            (when (not (cl-member emb-cand taken-strings :test #'string=))
                              (setq final-string emb-cand)
                              (throw 'found-unique t))))
                     do (cl-incf i))))))

    (or final-string
        ;; Fallback: add a ␠-sign.
        (let* ((base-string (mapconcat (lambda (dat) (cddar dat))
                                       base-data))
               (fallback (concat base-string "␟")))
          (if (not (cl-member fallback taken-strings :test #'string=))
              fallback
            ;; Fallback: append a number after ␠.
            (let ((i 1))
              (cl-loop
               do (let* ((candidate (format "%s␟%d" base-string i)))
                    (when (not (cl-member candidate taken-strings :test #'string=))
                      (cl-return candidate))
                    (cl-incf i)))))))))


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

;;;; Inflection information decoding from syntax-data characters

(defun daselt-abv--char-coord (layout char)
  "Return the Daselt coordinate triple (LAYER ROW COL) for CHAR on LAYOUT.

Returns nil when CHAR has no placeval on LAYOUT."
  (when-let ((pv (abv-layout-char-placeval layout char)))
    (car pv)))

(defun daselt-abv--coord-layer (coord)
  "Return the layer component of Daselt coordinate COORD."
  (nth 0 coord))

(defun daselt-abv--coord-row (coord)
  "Return the row component of Daselt coordinate COORD."
  (nth 1 coord))

(defun daselt-abv--coord-col (coord)
  "Return the column component of Daselt coordinate COORD."
  (nth 2 coord))

(defun daselt-abv--lower-layer-p (layer)
  "Return non-nil if LAYER is a lower layer in a Daselt layer pair.

The layer pairs are (1 . 2), (4 . 3), (5 . 6), (8 . 7); lower layers are 1, 4,
5, 8."
  (memq layer '(1 4 5 8)))

(defun daselt-abv--number-from-layer (layer)
  "Decode grammatical number from LAYER.

Lower layers (1,4,5,8) denote singular; upper layers denote plural."
  (if (daselt-abv--lower-layer-p layer) 'singular 'plural))

(defun daselt-abv--negate-from-layer (layer)
  "Decode negation from LAYER.

Layer pair (1,2) means nil (no negation); pair (5,6) means t (negated). Returns
nil for other layers."
  (cond ((memq layer '(1 2)) nil)
        ((memq layer '(5 6)) t)))

(defun daselt-abv--tense-from-col (col)
  "Decode tense from column COL.

Columns -5,-4 encode far/near-past; -2 encodes past; -1,0,1 encode present; 2
encodes future; -3 past-participle, 3 gerund and 4 infinitive. Other columns
return nil."
  (cond ((= col -3) 'past-participle)
        ((= col -2) 'past)
        ((memq col '(-1 0 1)) 'present)
        ((= col 2) 'future)
        ((= col 3) 'gerund)
        ((= col 4) 'infinitive)))

(defun daselt-abv--person-from-row (row)
  "Decode grammatical person from row ROW.

Row -1 is first person, 0 is third, 1 is second."
  (cond ((= row -1) 1)
        ((= row 0) 3)
        ((= row 1) 2)))

(defun daselt-abv--aspect-from-col (col)
  "Decode aspect from column COL (absolute value 2 or 3).

Column -3 is perfect, -2 progressive, 2 perfect-progressive, 3 simple."
  (cond ((= col -3) 'perfect)
        ((= col -2) 'progressive)
        ((= col 2) 'perfect-progressive)
        ((= col 3) 'simple)))

(defun daselt-abv--mood-from-row (row)
  "Decode mood from row ROW.

Row -1 is subjunctive, 0 indicative, 1 imperative."
  (cond ((= row -1) 'subjunctive)
        ((= row 0) 'indicative)
        ((= row 1) 'imperative)))

(defun daselt-abv--voice-from-layer (layer)
  "Decode voice from LAYER.  Layer 2 denotes passive voice."
  (if (= layer 2) 'passive 'active))

(defun daselt-abv--case-from-row (row)
  "Decode grammatical case from row ROW.

Row 0 is common (default), -1 is genitive."
  (if (= row -1) 'genitive 'common))

(defun daselt-abv--degree-from-row (row)
  "Decode degree of comparison from row ROW.

Row -1 is positive, 0 comparative, 1 superlative."
  (cond ((= row -1) 'positive)
        ((= row 0) 'comparative)
        ((= row 1) 'superlative)))

(defun daselt-abv--gender-from-col (col)
  "Decode gender from column COL.

Column -2 is masculine, -1 feminine, 0 neuter."
  (cond ((= col -2) 'masculine)
        ((= col -1) 'feminine)
        ((= col 0) 'neuter)))

(defun daselt-abv--verb-first-char-info (coord)
  "Decode COORD into first-character verb inflection features.

Returns a plist with :tense, :person, :number, and :negate."
  (let* ((col (daselt-abv--coord-col coord))
         (row (daselt-abv--coord-row coord))
         (layer (daselt-abv--coord-layer coord)))
    `(:tense ,(daselt-abv--tense-from-col col)
             :person ,(daselt-abv--person-from-row row)
             :number ,(daselt-abv--number-from-layer layer)
             :negate ,(daselt-abv--negate-from-layer layer))))

(defun daselt-abv--verb-second-char-info (coord)
  "Decode COORD into second-character verb inflection features.

Returns a plist with :mood, :aspect, and :voice."
  (let* ((col (daselt-abv--coord-col coord))
         (row (daselt-abv--coord-row coord))
         (layer (daselt-abv--coord-layer coord)))
    `(:mood ,(daselt-abv--mood-from-row row)
            :aspect ,(daselt-abv--aspect-from-col col)
            :voice ,(daselt-abv--voice-from-layer layer))))

(cl-defmethod abv-layout-inflection-info ((layout daselt-abv-layout)
                                          (_type (eql 'verb)) data &optional _language)
  "Return verb inflection info from DATA on a Daselt layout.

DATA is a string of one or two characters from the syntax separator. The first
character encodes tense, person, number, and negate via its position on the
layout: - Column encodes tense: -2=past, -1/0/1=present, 2=future, ; -3
past-participle, 3 gerund and 4 infinitive. - Row encodes person: -1=1st, 0=3rd,
1=2nd. - Layer pair encodes negate: (1,2)=nil, (5,6)=t. - Lower layer in pair is
singular, upper is plural.

The optional second character encodes mood, aspect, and voice: - Column with
|col| 2-3 encodes aspect: -3=perfect, -2=progressive, 2=perfect-progressive,
3=simple. - Row encodes mood: -1=subjunctive, 0=indicative, 1=imperative. -
Layer 2 encodes passive voice, all others active."
  (let* ((chars (string-to-list (or data "")))
         (coord1 (and chars (daselt-abv--char-coord layout (car chars))))
         (coord2 (and (cdr chars)
                      (daselt-abv--char-coord layout (cadr chars))))
         (info1 (and coord1 (daselt-abv--verb-first-char-info coord1)))
         (info2 (and coord2 (daselt-abv--verb-second-char-info coord2))))
    (append info1 info2)))

(cl-defmethod abv-layout-inflection-info ((layout daselt-abv-layout)
                                          (_type (eql 'noun)) data &optional _language)
  "Return noun inflection info from DATA on a Daselt layout.

DATA is a string of one character. Its position encodes: - Layer pair determines
number: lower layer=singular, upper=plural. - Row determines case: 0=common,
-1=genitive."
  (let* ((chars (string-to-list (or data "")))
         (coord (and chars (daselt-abv--char-coord layout (car chars)))))
    (when coord
      `(:number ,(daselt-abv--number-from-layer
                  (daselt-abv--coord-layer coord))
                :case ,(daselt-abv--case-from-row
                        (daselt-abv--coord-row coord))))))

(cl-defmethod abv-layout-inflection-info ((layout daselt-abv-layout)
                                          (_type (eql 'adjective)) data &optional _language)
  "Return adjective inflection info from DATA on a Daselt layout.

DATA is a string of one character. Its row encodes degree of comparison:
-1=positive, 0=comparative, 1=superlative."
  (let* ((chars (string-to-list (or data "")))
         (coord (and chars (daselt-abv--char-coord layout (car chars)))))
    (when coord
      `(:degree ,(daselt-abv--degree-from-row
                  (daselt-abv--coord-row coord))))))

(cl-defmethod abv-layout-inflection-info ((layout daselt-abv-layout)
                                          (_type (eql 'adverb)) data &optional _language)
  "Return adverb inflection info from DATA on a Daselt layout.

DATA is a string of one character. Its row encodes degree of comparison:
-1=positive, 0=comparative, 1=superlative."
  (let* ((chars (string-to-list (or data "")))
         (coord (and chars (daselt-abv--char-coord layout (car chars)))))
    (when coord
      `(:degree ,(daselt-abv--degree-from-row
                  (daselt-abv--coord-row coord))))))

(cl-defmethod abv-layout-inflection-info ((layout daselt-abv-layout)
                                          (_type (eql 'pronoun)) data &optional _language)
              "Return pronoun inflection info from DATA on a Daselt layout.

DATA is a string of one or two characters. The first character encodes person
and number: - Row encodes person: -1=1st, 0=3rd, 1=2nd. - Layer pair determines
number: lower=singular, upper=plural.

The optional second character encodes gender and case: - Column encodes gender:
-2=masculine, -1=feminine, 0=neuter. - Row encodes case: -1=nominative,
0=objective, 1=possessive."
              (let* ((chars (string-to-list (or data "")))
         (coord1 (and chars (daselt-abv--char-coord layout (car chars))))
         (coord2 (and (cdr chars)
                      (daselt-abv--char-coord layout (cadr chars))))
         (info1 (when coord1
                  `(:person ,(daselt-abv--person-from-row
                              (daselt-abv--coord-row coord1))
                            :number ,(daselt-abv--number-from-layer
                                      (daselt-abv--coord-layer coord1)))))
         (info2 (when coord2
                  `(:gender ,(daselt-abv--gender-from-col
                              (daselt-abv--coord-col coord2))
                            :case ,(pcase (daselt-abv--coord-row coord2)
                                     (-1 'nominative)
                                     (0 'objective)
                                     (1 'possessive-determiner))))))
    (append info1 info2)))

(cl-defmethod abv-layout-inflection-info ((layout daselt-abv-layout)
                                          (_type (eql 'determiner)) data &optional _language)
                        "Return determiner inflection info from DATA on a Daselt
                        layout.

DATA is a string of one character. Its layer pair determines number: lower
layer=singular, upper=plural."
                        (let* ((chars (string-to-list (or data "")))
         (coord (and chars (daselt-abv--char-coord layout (car chars)))))
    (when coord
      `(:number ,(daselt-abv--number-from-layer
                  (daselt-abv--coord-layer coord))))))

;;;; Word-type mapping from single-character strings
(defun daselt-abv--word-type-from-coord (coord)
                          "Decode word type from Daselt coordinate COORD.

Row encodes the primary type: - Row -1 -> noun - Row 0 -> verb - Row 1 ->
adjective

Column modifier (when |col| > 1): - Col -2 -> adverb - Col 2 -> pronoun

Default (row-only, col in {-1,0,1}): row determines type."
                          (let* ((row (daselt-abv--coord-row coord))
         (col (daselt-abv--coord-col coord)))
    (cond
     ;; Column overrides for less common types
     ((= col -2) 'adverb)
     ((= col 2) 'pronoun)
     ;; Row-based primary types
     ((= row -1) 'noun)
     ((= row 0) 'verb)
     ((= row 1) 'adjective)
     (t nil))))

(cl-defmethod abv-layout-word-type-from-string ((layout daselt-abv-layout)
                                                  string &optional _language)
    "Decode word type from STRING on a Daselt layout.

STRING is one character. Its position determines the word type."
    (let* ((chars (string-to-list (or string ""))))
    (when chars
      (let ((coord (daselt-abv--char-coord layout (car chars))))
        (when coord
          (daselt-abv--word-type-from-coord coord))))))

(provide 'daselt-abv)
;;; daselt-abv.del ends here
