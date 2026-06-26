;;; daselt-eieio.el --- EIEIO data structures for Daselt -*- lexical-binding: t; -*-

;; Copyright (C) 2025  Alexander Prähauser

;; Author: Alexander Prähauser <ahprae@protonmail.com>
;; Version: 1.0
;; Keywords: tools
;; URL: https://gitlab.com/nameiwillforget/d-emacs/

;; This file is part of Daselt.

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

;; This file defines EIEIO classes for Daselt's core data structures.
;; These classes replace the ad-hoc list-based data structures with
;; proper object-oriented abstractions.

;; The main classes are:

;; - `daselt-coords' — a keyboard coordinate (layer, row, column)
;; - `daselt-placeval' — a coordinate-value pair
;; - `daselt-layer' — a layer of key bindings (a grid of placevals)
;; - `daselt-layout' — a full keyboard layout (multiple layers)
;; - `daselt-binding' — a single key binding (key spec → value)
;; - `daselt-bindlist' — a list of bindings for a keymap

;;; Code:

(require 'eieio)
(require 'eieio-base)
(require 'cl-lib)
(require 'seq)


;;;; Coordinates

(defclass daselt-coords ()
  ((layer :initarg :layer
          :initform 0
          :type (or null integer)
          :documentation "Layer number (0-based).")
   (row :initarg :row
        :initform 0
        :type (or null integer)
        :documentation "Row number.")
   (col :initarg :col
        :initform 0
        :type (or null number)
        :documentation "Column number (can be fractional for midpoints."))
  (:documentation "A keyboard coordinate in Daselt's coordinate system.

A coordinate consists of a layer, row, and column.  The layer
identifies which keyboard layer the key is on (0 = base, 1 =
first shifted layer, etc.).  Row and column locate the key within
the layer's grid."))

(defun daselt-eieio-coords-p (obj)
  "Return non-nil if OBJ is a `daselt-coords' object or a coordinate list."
  (or (and (eieio-object-p obj) (object-of-class-p obj 'daselt-coords))
      (and (listp obj)
           (<= 2 (length obj))
           (cl-every (lambda (x) (or (numberp x) (null x))) obj))))

(cl-defmethod daselt-eieio-coords-to-list ((c daselt-coords))
  "Convert `daselt-coords' object C to a list (LAYER ROW COL)."
  (list (oref c layer) (oref c row) (oref c col)))

(cl-defgeneric daselt-eieio-coords-from-list (lst)
  "Create a `daselt-coords' object from list LST.")

(cl-defmethod daselt-eieio-coords-from-list ((lst list))
  "Create a `daselt-coords' object from list LST."
  (when (and lst (<= 2 (length lst)))
    (daselt-coords :layer (nth 0 lst)
                   :row (nth 1 lst)
                   :col (nth 2 lst))))


;;;; Placeval

(defclass daselt-placeval ()
  ((coords :initarg :coords
           :initform nil
           :documentation "Coordinate list or `daselt-coords' object.")
   (value :initarg :value
          :initform nil
          :documentation "The value bound at these coordinates."))
  (:documentation "A coordinate-value pair, used in layout layers."))

(cl-defmethod daselt-eieio-placeval-to-cons ((pv daselt-placeval))
  "Convert placeval PV to a cons (COORDS . VALUE)."
  (let ((c (oref pv coords)))
    (cons (if (and (eieio-object-p c) (object-of-class-p c 'daselt-coords))
              (daselt-eieio-coords-to-list c)
            c)
          (oref pv value))))

(cl-defgeneric daselt-eieio-placeval-from-cons (cons)
  "Create a `daselt-placeval' from a cons cell CONS.")

(cl-defmethod daselt-eieio-placeval-from-cons ((c cons))
  "Create a `daselt-placeval' from cons cell C."
  (daselt-placeval :coords (car c) :value (cdr c)))


;;;; Layer

(defclass daselt-layer ()
  ((number :initarg :number
           :initform 0
           :type integer
           :documentation "Layer number (0-based).")
   (rows :initarg :rows
         :initform nil
         :type list
         :documentation "List of rows, each row is a list of values (strings or nil)."))
  (:documentation "A layer in a keyboard layout.

A layer consists of a layer number and a grid of values (key
bindings).  Each row is a list of strings or nil, where each
string is the signal produced by pressing that key."))

(cl-defmethod daselt-eieio-layer-get-row ((layer daselt-layer) rownum)
  "Return row ROWNUM from LAYER, or nil if out of bounds."
  (nth rownum (oref layer rows)))

(cl-defmethod daselt-eieio-layer-set-row ((layer daselt-layer) rownum values)
  "Set row ROWNUM in LAYER to VALUES."
  (let ((rows (copy-tree (oref layer rows))))
    (while (<= (length rows) rownum)
      (setq rows (append rows (list nil))))
    (setcar (nthcdr rownum rows) values)
    (oset layer rows rows)))

(cl-defmethod daselt-eieio-layer-get-binding ((layer daselt-layer) row col)
  "Return the binding at ROW, COL in LAYER."
  (let ((rowdata (daselt-eieio-layer-get-row layer row)))
    (and rowdata
         (<= 0 col)
         (< col (length rowdata))
         (nth col rowdata))))


;;;; Layout

(defclass daselt-layout ()
  ((name :initarg :name
         :initform nil
         :type (or null string)
         :documentation "Name of the layout.")
   (layers :initarg :layers
           :initform nil
           :type list
           :documentation "List of `daselt-layer' objects."))
  (:documentation "A keyboard layout consisting of multiple layers."))

(cl-defmethod daselt-eieio-layout-get-layer ((layout daselt-layout) laynum)
  "Return the layer numbered LAYNUM from LAYOUT."
  (seq-find (lambda (layer)
              (= (oref layer number) laynum))
            (oref layout layers)))

(cl-defmethod daselt-eieio-layout-add-layer ((layout daselt-layout) layer)
  "Add LAYER to LAYOUT, replacing any existing layer with the same number."
  (let* ((existing (daselt-eieio-layout-get-layer layout (oref layer number)))
         (layers (if existing
                     (mapcar (lambda (l)
                               (if (= (oref l number) (oref layer number))
                                   layer
                                 l))
                             (oref layout layers))
                   (append (oref layout layers) (list layer)))))
    (oset layout layers layers)
    layout))


;;;; Binding

(defclass daselt-binding ()
  ((prefix :initarg :prefix
           :initform nil
           :type (or null string)
           :documentation "Modifier prefix string (e.g. \"C-M-\").")
   (suffix :initarg :suffix
           :initform nil
           :type (or null string)
           :documentation "Key suffix string (e.g. \"a\", \"<return>\").")
   (coords :initarg :coords
           :initform nil
           :type (or null list daselt-coords)
           :documentation "Coordinates matching this binding's key, or nil if unmatched.")
   (value :initarg :value
          :initform nil
          :documentation "The value bound to this key."))
  (:documentation "A single key binding in Daselt.

A binding associates a key location (described by prefix + suffix
and/or coordinates) with a value (usually a command symbol or
keymap)."))

(defun daselt-eieio-binding-p (obj)
  "Return non-nil if OBJ is a `daselt-binding' object."
  (object-of-class-p obj 'daselt-binding))

(cl-defmethod daselt-eieio-binding-to-cons ((b daselt-binding))
  "Convert binding B to a cons cell (LOCATION . VALUE).

LOCATION is the most specific available form: if coordinates
exist, a prefix-coords cons; otherwise a prefix-suffix cons; or
just a suffix string."
  (let ((prefix (oref b prefix))
        (suffix (oref b suffix))
        (coords (oref b coords))
        (value (oref b value)))
    (cond
     ;; Elaborate form: both prefix-suffix and coords
     ((and prefix suffix coords)
      (cons (cons (cons prefix suffix) coords) value))
     ;; Prefix-coords form
     ((and prefix coords (not suffix))
      (cons (cons prefix coords) value))
     ;; Prefix-suffix form
     ((and prefix suffix (not coords))
      (cons (cons prefix suffix) value))
     ;; Coords-only form
     ((and coords (not prefix) (not suffix))
      (cons coords value))
     ;; Suffix-only form
     ((and suffix (not prefix) (not coords))
      (cons suffix value))
     ;; Fallback
     (t (cons suffix value)))))


;;;; Bindlist

(defclass daselt-bindlist ()
  ((keymap-name :initarg :keymap-name
                :initform nil
                :type (or null symbol string)
                :documentation "Symbol naming the keymap these bindings target.")
   (eval-condition :initarg :eval-condition
                   :initform nil
                   :type (or null symbol string)
                   :documentation "Condition for deferred evaluation (for `with-eval-after-load').")
   (bindings :initarg :bindings
             :initform nil
             :type list
             :documentation "List of `daselt-binding' objects or raw cons cells."))
  (:documentation "A list of key bindings targeting a specific keymap.

A bindlist groups bindings together and optionally specifies which
keymap they should be applied to and under what evaluation
condition."))

(defun daselt-eieio-bindlist-p (obj)
  "Return non-nil if OBJ is a `daselt-bindlist' object."
  (and (eieio-object-p obj) (object-of-class-p obj 'daselt-bindlist)))

(cl-defmethod daselt-eieio-bindlist-add-binding ((bl daselt-bindlist) binding)
  "Add BINDING to bindlist BL."
  (oset bl bindings (append (oref bl bindings) (list binding)))
  bl)

(cl-defmethod daselt-eieio-bindlist-length ((bl daselt-bindlist))
  "Return the number of bindings in BL."
  (length (oref bl bindings)))


;;;; Daselt Configuration (for caching)

(defclass daselt-config ()
  ((name :initarg :name
         :initform nil
         :type (or null string)
         :documentation "Name for this configuration.")
   (xkb-layout :initarg :xkb-layout
               :initform nil
               :type (or null symbol)
               :documentation "The active xkb layout symbol.")
   (dfk-layout :initarg :dfk-layout
               :initform nil
               :type (or null daselt-layout)
               :documentation "The active dfk layout object.")
   (keyboard-layout-type :initarg :keyboard-layout-type
                         :initform "iso"
                         :type (or null string)
                         :documentation "Keyboard type: \"ansi\" or \"iso\".")
   (outside-mods :initarg :outside-mods
                 :initform nil
                 :type boolean
                 :documentation "Whether modifiers are placed outside the key layout.")
   (translate-keys :initarg :translate-keys
                   :initform t
                   :type boolean
                   :documentation "Whether key translations are active.")
   (bindlists :initarg :bindlists
              :initform nil
              :type list
              :documentation "List of saved bindlist objects.")
   (key-translations :initarg :key-translations
                     :initform nil
                     :type list
                     :documentation "Key translation alist.")
   (boundaries :initarg :boundaries
               :initform nil
               :type list
               :documentation "Layout boundaries for drawing."))
  (:documentation "A complete Daselt configuration, used for caching.

This object captures all the state needed to restore a Daselt
session: the active layouts, keyboard type, translations, and
saved bindlists."))


;;;; Provide
(provide 'daselt-eieio)
;;; daselt-eieio.el ends here
