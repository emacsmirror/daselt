;;; daselt-abv-syntax-help.el --- Daselt syntax-help specializations  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Alexander Praehauser

;; License: GPL-3+

;;; Commentary:

;; Specializations of abv's syntax-helper generics for the Daselt
;; layout.  On Daselt, a syntax-trigger character's position encodes
;; grammatical features (see `daselt-abv-inflection'), so the trigger
;; legends are drawn as keyboard-layer grids: each key position is
;; labelled with the trigger character and the inflection, word type
;; or conversion method it selects.
;;
;; Implements the Daselt methods of
;; `abv-layout-inflection-trigger-groups',
;; `abv-layout-word-type-trigger-entries',
;; `abv-layout-conversion-trigger-entries',
;; `abv-layout-visualize-inflection-triggers',
;; `abv-layout-visualize-word-type-triggers' and
;; `abv-layout-visualize-conversion-triggers', plus the interactive
;; commands `daselt-abv-visualize-inflection-matrix',
;; `daselt-abv-visualize-word-type-matrix' and
;; `daselt-abv-visualize-conversion-matrix'.

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'daselt-abv-layout)
(require 'daselt-abv-inflection)
(require 'abv-syntax-help)

(declare-function daselt-base-with-max-buffer-maybe-return "daselt-base"
                  (bufname fun))
(declare-function daselt-coords-draw-placevals "daselt-coords"
                  (placevals &optional bounds runcoords org noupperrow))

;;;; Layout and placeval access

(defun daselt-abv-syntax-help--layout (&optional layout)
  "Return LAYOUT or the default Daselt layout.

Signal a `user-error' when no layout is available, i.e. neither
argument nor `daselt-abv--default-layout' after the dfk layout
has been imported."
  (or layout
      daselt-abv--default-layout
      (user-error "Daselt layout unavailable; import the dfk layout first")))

(defun daselt-abv-syntax-help--char-placevals (&optional layout)
  "Return LAYOUT's single-character placevals as ((L R C) . \"c\")."
  (cl-loop for pv in (oref (daselt-abv-syntax-help--layout layout)
                           single-symbol-placevals)
           when (and (stringp (cdr pv)) (= 1 (length (cdr pv))))
           collect pv))

(defun daselt-abv-syntax-help--decode-placevals (layout pred)
  "Return (COORD CHAR INFO) triples for char placevals on LAYOUT.

PRED takes a coordinate and returns the decoded info plist, or
nil to skip the position.  Only canonical positions are kept: a
character can sit on several coordinates (e.g. shifted layers),
but typing it decodes through `abv-layout-char-placeval', which
finds only the first, so the enumeration must match that."
  (cl-loop for pv in (daselt-abv-syntax-help--char-placevals layout)
           for coord = (car pv)
           for canon = (abv-layout-char-placeval
                        layout (string-to-char (cdr pv)))
           for info = (and canon
                           (equal (car canon) coord)
                           (funcall pred coord))
           when info collect (list coord (cdr pv) info)))

(defun daselt-abv-syntax-help--entries (layout pred)
  "Return (CHAR . INFO) entries for char placevals on LAYOUT.

PRED takes a coordinate and returns the decoded info, or nil to
skip the position."
  (mapcar (lambda (triple) (cons (nth 1 triple) (nth 2 triple)))
          (daselt-abv-syntax-help--decode-placevals layout pred)))

(defun daselt-abv-syntax-help--core-row-p (coord)
  "Return non-nil when COORD's row is one of the three core rows."
  (memq (daselt-abv--coord-row coord) '(-1 0 1)))

(defun daselt-abv-syntax-help--from-types ()
  "Return the source types of the Daselt conversion-method table."
  (delete-dups
   (mapcar (lambda (entry) (car (car entry)))
           daselt-abv--conversion-method-table)))

;;;; Enumeration specializations

(cl-defmethod abv-layout-inflection-trigger-groups
    ((layout daselt-abv-layout) word-type &optional _language)
  "Daselt inflection trigger groups for WORD-TYPE.

Each trigger character's coordinate encodes the features via the
decoders of `daselt-abv-inflection'.  Positions outside the three
core rows (where the row decoders are meaningless) are omitted."
  (pcase word-type
    (`verb
     (list
      (list :title
            "Verb char 1 — column: tense, row: person, layer: number/negation"
            :entries
            (daselt-abv-syntax-help--entries
             layout
             (lambda (coord)
               (let ((info (daselt-abv--verb-first-char-info coord)))
                 (and (plist-get info :tense)
                      (plist-get info :person)
                      info)))))
      (list :title
            "Verb char 2 (optional) — row: mood, column: aspect, layer: voice"
            :optional t
            :entries
            (daselt-abv-syntax-help--entries
             layout
             (lambda (coord)
               (let ((info (daselt-abv--verb-second-char-info coord)))
                 (and (plist-get info :mood)
                      (plist-get info :aspect)
                      info)))))))
    (`noun
     (list
      (list :title "Noun — layer: number, row: case"
            :entries
            (daselt-abv-syntax-help--entries
             layout
             (lambda (coord)
               (and (daselt-abv-syntax-help--core-row-p coord)
                    `(:number ,(daselt-abv--number-from-layer
                                (daselt-abv--coord-layer coord))
                              :case ,(daselt-abv--case-from-row
                                      (daselt-abv--coord-row coord)))))))))
    (`adjective
     (list
      (list :title "Adjective — row: degree"
            :entries
            (daselt-abv-syntax-help--entries
             layout
             (lambda (coord)
               (and (daselt-abv-syntax-help--core-row-p coord)
                    `(:degree ,(daselt-abv--degree-from-row
                                (daselt-abv--coord-row coord)))))))))
    (`adverb
     (list
      (list :title "Adverb — row: degree"
            :entries
            (daselt-abv-syntax-help--entries
             layout
             (lambda (coord)
               (and (daselt-abv-syntax-help--core-row-p coord)
                    `(:degree ,(daselt-abv--degree-from-row
                                (daselt-abv--coord-row coord)))))))))
    (`pronoun
     (list
      (list :title
            "Pronoun char 1 — row: person, layer: number"
            :entries
            (daselt-abv-syntax-help--entries
             layout
             (lambda (coord)
               (let ((person (daselt-abv--person-from-row
                              (daselt-abv--coord-row coord))))
                 (and person
                      `(:person ,person
                                :number ,(daselt-abv--number-from-layer
                                          (daselt-abv--coord-layer coord))))))))
      (list :title
            "Pronoun char 2 (optional) — column: gender, row: case"
            :optional t
            :entries
            (daselt-abv-syntax-help--entries
             layout
             (lambda (coord)
               (let ((gender (daselt-abv--gender-from-col
                              (daselt-abv--coord-col coord)))
                     (case (pcase (daselt-abv--coord-row coord)
                             (-1 'nominative)
                             (0 'objective)
                             (1 'possessive-determiner))))
                 (and gender case
                      `(:gender ,gender :case ,case))))))))
    (`determiner
     (list
      (list :title "Determiner — layer: number"
            :entries
            (daselt-abv-syntax-help--entries
             layout
             (lambda (coord)
               (and (daselt-abv-syntax-help--core-row-p coord)
                    `(:number ,(daselt-abv--number-from-layer
                                (daselt-abv--coord-layer coord)))))))))
    (_ nil)))

(cl-defmethod abv-layout-word-type-trigger-entries
    ((layout daselt-abv-layout) &optional _language)
  "Daselt word-type triggers: the trigger char's column gives the type."
  (daselt-abv-syntax-help--entries
   layout
   (lambda (coord) (daselt-abv--word-type-from-coord coord))))

(cl-defmethod abv-layout-conversion-trigger-entries
    ((layout daselt-abv-layout) &optional from-type _language)
  "Daselt conversion triggers from FROM-TYPE.

With FROM-TYPE nil, entries for every source type of
`daselt-abv--conversion-method-table' are returned; a trigger
character then appears once per source type that supports it.
Keys on higher layers carry their explicit affix from
`daselt-abv--conversion-method-table'; first-layer keys carry a
nil method — at expansion time the word's stored
conversion-default, then the language's regex-matched conversion
suffix, then the key's position affix apply (see
`abv-syntax--effective-conversion-method')."
  (let ((from-types (or (and from-type (list from-type))
                        (daselt-abv-syntax-help--from-types))))
    (apply #'append
           (mapcar
            (lambda (from)
              (daselt-abv-syntax-help--entries
               layout
               (lambda (coord)
                 (let* ((to (daselt-abv--word-type-from-coord coord))
                        (method (and to
                                     (daselt-abv--conversion-method-from-coord
                                      from coord))))
                   (and to
                        (assoc (cons from to)
                               daselt-abv--conversion-method-table
                               #'equal)
                        (cons to method))))))
            from-types))))

;;;; Grid visualization

(defun daselt-abv-syntax-help--entry-placevals (layout entries label-fn)
  "Return ((L R C) . LABEL) placevals for ENTRIES on LAYOUT.

LABEL-FN takes an entry (CHAR . INFO) and returns its cell label.
Entries' trigger strings are single characters here."
  (cl-loop for entry in entries
           for pv = (abv-layout-char-placeval
                     layout (string-to-char (car entry)))
           when pv collect (cons (car pv) (funcall label-fn entry))))

(defun daselt-abv-syntax-help--inflection-sections (layout groups)
  "Return (HEADING . PLACEVALS) sections for inflection GROUPS."
  (mapcar
   (lambda (group)
     (cons (or (plist-get group :title) "Triggers")
           (daselt-abv-syntax-help--entry-placevals
            layout (plist-get group :entries)
            (lambda (entry)
              (format "%s: %s" (car entry)
                      (abv-syntax-help-format-features (cdr entry)))))))
   groups))

(defun daselt-abv-syntax-help--conversion-label (layout entry from-type)
  "Return the grid label for a conversion ENTRY from FROM-TYPE.
Explicit higher-layer affixes label themselves; first-layer keys
label with \"default\" plus their position affix, which is the
last-resort fallback at expansion time."
  (let ((method (cdr (cdr entry))))
    (or method
        (let ((affix (abv-layout-position-affix-from-string
                      layout (car entry) nil from-type)))
          (if affix
              (format "default (%s)" affix)
            "default")))))

(defun daselt-abv-syntax-help--draw (title sections)
  "Insert TITLE and grid SECTIONS into the current buffer.

SECTIONS is a list of (HEADING . PLACEVALS); each section's
placevals are drawn with `daselt-coords-draw-placevals', which
recurses over layers with layer headers."
  (insert (format "* %s\n" title))
  (dolist (section sections)
    (insert (format "\n%s\n" (car section)))
    (daselt-coords-draw-placevals (cdr section))))

(defun daselt-abv-syntax-help--draw-temp (title sections)
  "Draw TITLE and grid SECTIONS in the maximized Daselt layout buffer."
  (daselt-base-with-max-buffer-maybe-return
   "*daselt-layout*"
   (lambda ()
     (org-mode)
     (insert (format "#+title: %s\n" title))
     (daselt-abv-syntax-help--draw title sections))))

(cl-defmethod abv-layout-visualize-inflection-triggers
    ((layout daselt-abv-layout) word-type &optional _language)
  "Draw Daselt key grids for WORD-TYPE's inflection triggers.

Inserts one grid section per trigger group into the current
buffer; each cell shows the trigger character and the features
its position encodes."
  (let ((sections (daselt-abv-syntax-help--inflection-sections
                   layout
                   (abv-layout-inflection-trigger-groups layout word-type))))
    (if (not sections)
        (prog1 nil
          (message "No inflection triggers for %s on %s"
                   word-type (oref layout name)))
      (daselt-abv-syntax-help--draw
       (format "Inflection triggers for %s" word-type) sections))))

(cl-defmethod abv-layout-visualize-word-type-triggers
    ((layout daselt-abv-layout) &optional _language)
  "Draw a Daselt key grid for the word-type triggers.

Each cell shows the trigger character typed after the word-type
separator and the word type its column encodes."
  (let ((entries (abv-layout-word-type-trigger-entries layout)))
    (if (not entries)
        (prog1 nil
          (message "No word-type triggers on %s" (oref layout name)))
      (daselt-abv-syntax-help--draw
       "Word-type triggers"
       (list
        (cons "Word type by column"
              (daselt-abv-syntax-help--entry-placevals
               layout entries
               (lambda (entry)
                 (format "%s: %s" (car entry)
                         (symbol-name (cdr entry)))))))))))

(cl-defmethod abv-layout-visualize-conversion-triggers
    ((layout daselt-abv-layout) &optional from-type _language)
  "Draw a Daselt key grid for conversion triggers from FROM-TYPE.

FROM-TYPE is required: the Daselt conversion grid labels each
position with the suffix selected for one source type at a time."
  (unless from-type
    (user-error "Daselt conversion grids need one FROM-TYPE at a time"))
  (let ((entries (abv-layout-conversion-trigger-entries layout from-type)))
    (if (not entries)
        (prog1 nil
          (message "No conversion triggers from %s on %s"
                   from-type (oref layout name)))
      (daselt-abv-syntax-help--draw
       (format "Conversion triggers from %s" from-type)
       (list
          (cons (format "Conversions from %s" from-type)
                (daselt-abv-syntax-help--entry-placevals
                 layout entries
                 (lambda (entry)
                   (format "%s: %s → %s" (car entry)
                           (daselt-abv-syntax-help--conversion-label
                            layout entry from-type)
                           (symbol-name (car (cdr entry))))))))))))

;;;; Interactive commands

;;;###autoload
(defun daselt-abv-visualize-inflection-matrix (word-type &optional plain)
  "Draw key grids for WORD-TYPE's inflection triggers on the Daselt layout.

With prefix argument PLAIN, show a plain org-table legend instead
of the key grids."
  (interactive
   (list (intern (completing-read "Word type: "
                                  (mapcar #'symbol-name
                                          abv-syntax-help-word-types)
                                  nil t))
         current-prefix-arg))
  (let ((layout (daselt-abv-syntax-help--layout)))
    (if plain
        (abv-syntax-help-plain-inflection-legend layout word-type)
      (daselt-abv-syntax-help--draw-temp
       (format "Inflection triggers for %s" word-type)
       (daselt-abv-syntax-help--inflection-sections
        layout
        (abv-layout-inflection-trigger-groups layout word-type))))))

;;;###autoload
(defun daselt-abv-visualize-word-type-matrix (&optional plain)
  "Draw a key grid of the word-type triggers on the Daselt layout.

With prefix argument PLAIN, show a plain org-table legend instead
of the key grid."
  (interactive (list current-prefix-arg))
  (let ((layout (daselt-abv-syntax-help--layout)))
    (if plain
        (abv-syntax-help-plain-word-type-legend layout)
      (daselt-abv-syntax-help--draw-temp
       "Word-type triggers"
       (list
        (cons "Word type by column"
              (daselt-abv-syntax-help--entry-placevals
               layout
               (abv-layout-word-type-trigger-entries layout)
               (lambda (entry)
                 (format "%s: %s" (car entry)
                         (symbol-name (cdr entry)))))))))))

;;;###autoload
(defun daselt-abv-visualize-conversion-matrix
    (from-type &optional plain)
  "Draw a key grid of conversion triggers from FROM-TYPE on the Daselt layout.

With prefix argument PLAIN, show a plain org-table legend instead
of the key grid."
  (interactive
   (list (intern (completing-read "Convert from word type: "
                                  (mapcar #'symbol-name
                                          (daselt-abv-syntax-help--from-types))
                                  nil t))
         current-prefix-arg))
  (let ((layout (daselt-abv-syntax-help--layout)))
    (if plain
        (abv-syntax-help-plain-conversion-legend layout from-type)
       (daselt-abv-syntax-help--draw-temp
        (format "Conversion triggers from %s" from-type)
        (list
         (cons (format "Conversions from %s" from-type)
               (daselt-abv-syntax-help--entry-placevals
                layout
                (abv-layout-conversion-trigger-entries layout from-type)
                (lambda (entry)
                  (format "%s: %s → %s" (car entry)
                          (daselt-abv-syntax-help--conversion-label
                           layout entry from-type)
                          (symbol-name (car (cdr entry))))))))))))

(provide 'daselt-abv-syntax-help)
;;; daselt-abv-syntax-help.el ends here
