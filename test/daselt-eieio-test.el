;;; test/daselt-eieio-test.el --- Tests for daselt-eieio -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'daselt-eieio)
(require 'daselt-dfk)

;; Coordinates

(ert-deftest daselt-eieio-coords-creation ()
  "Test creating a daselt-coords object."
  (let ((c (daselt-coords :layer 1 :row 2 :col 3)))
    (should (object-of-class-p c 'daselt-coords))
    (should (= (oref c layer) 1))
    (should (= (oref c row) 2))
    (should (= (oref c col) 3))))

(ert-deftest daselt-eieio-coords-defaults ()
  "Test default values of daselt-coords."
  (let ((c (daselt-coords)))
    (should (= (oref c layer) 0))
    (should (= (oref c row) 0))
    (should (= (oref c col) 0))))

(ert-deftest daselt-eieio-coords-to-list ()
  "Test converting coords object to list."
  (let ((c (daselt-coords :layer 2 :row -1 :col 5)))
    (should (equal (daselt-eieio-coords-to-list c) (list 2 -1 5)))))

(ert-deftest daselt-eieio-coords-from-list ()
  "Test creating coords from a list."
  (let ((c (daselt-eieio-coords-from-list (list 0 1 2))))
    (should (object-of-class-p c 'daselt-coords))
    (should (= (oref c layer) 0))
    (should (= (oref c row) 1))
    (should (= (oref c col) 2))))

(ert-deftest daselt-eieio-coords-from-list-nil ()
  "Test that nil returns nil from daselt-eieio-coords-from-list."
  (should-not (daselt-eieio-coords-from-list nil)))

(ert-deftest daselt-eieio-coords-p-object ()
  "Test daselt-eieio-coords-p with an object."
  (should (daselt-eieio-coords-p (daselt-coords :layer 0 :row 0 :col 0))))

(ert-deftest daselt-eieio-coords-p-list ()
  "Test daselt-eieio-coords-p with a list."
  (should (daselt-eieio-coords-p (list 1 2 3)))
  (should (daselt-eieio-coords-p (list 0 1))))

(ert-deftest daselt-eieio-coords-p-not-coords ()
  "Test daselt-eieio-coords-p returns nil for non-coords."
  (should-not (daselt-eieio-coords-p nil))
  (should-not (daselt-eieio-coords-p "string"))
  (should-not (daselt-eieio-coords-p (list 1 "a"))))

;; Placeval

(ert-deftest daselt-eieio-placeval-creation ()
  "Test creating a placeval."
  (let ((pv (daselt-placeval :coords (list 1 2 3) :value "a")))
    (should (object-of-class-p pv 'daselt-placeval))
    (should (equal (oref pv coords) (list 1 2 3)))
    (should (equal (oref pv value) "a"))))

(ert-deftest daselt-eieio-placeval-to-cons ()
  "Test converting placeval to cons."
  (let ((pv (daselt-placeval :coords (list 0 1 2) :value "x")))
    (should (equal (daselt-eieio-placeval-to-cons pv)
                   (cons (list 0 1 2) "x")))))

(ert-deftest daselt-eieio-placeval-to-cons-with-object ()
  "Test converting placeval with coords object to cons."
  (let* ((c (daselt-coords :layer 1 :row 0 :col 3))
         (pv (daselt-placeval :coords c :value "q")))
    (should (equal (daselt-eieio-placeval-to-cons pv)
                   (cons (list 1 0 3) "q")))))

(ert-deftest daselt-eieio-placeval-from-cons ()
  "Test creating placeval from cons."
  (let ((pv (daselt-eieio-placeval-from-cons (cons (list 2 1 0) "z"))))
    (should (object-of-class-p pv 'daselt-placeval))
    (should (equal (oref pv coords) (list 2 1 0)))
    (should (equal (oref pv value) "z"))))

;; Layer

(ert-deftest daselt-eieio-layer-creation ()
  "Test creating a layer."
  (let ((lay (daselt-layer :number 0 :rows (list (list "a" "b" "c") (list "d" "e" "f")))))
    (should (object-of-class-p lay 'daselt-layer))
    (should (= (oref lay number) 0))
    (should (= (length (oref lay rows)) 2))))

(ert-deftest daselt-eieio-layer-get-binding ()
  "Test getting a binding from a layer."
  (let ((lay (daselt-layer :number 0 :rows (list (list "a" "b" "c") (list "d" "e" "f")))))
    (should (equal (daselt-eieio-layer-get-binding lay 0 0) "a"))
    (should (equal (daselt-eieio-layer-get-binding lay 1 2) "f"))
    (should-not (daselt-eieio-layer-get-binding lay 5 0))))

(ert-deftest daselt-eieio-layer-set-row ()
  "Test setting a row in a layer."
  (let ((lay (daselt-layer :number 0)))
    (daselt-eieio-layer-set-row lay 0 (list "x" "y"))
    (should (equal (daselt-eieio-layer-get-row lay 0) (list "x" "y")))))

;; Layout

(ert-deftest daselt-eieio-layout-creation ()
  "Test creating a layout."
  (let ((lay1 (daselt-layer :number 0 :rows (list (list "a"))))
        (lay2 (daselt-layer :number 1 :rows (list (list "A"))))
        (layout (daselt-layout :name "test" :layers nil)))
    (daselt-eieio-layout-add-layer layout lay1)
    (daselt-eieio-layout-add-layer layout lay2)
    (should (object-of-class-p layout 'daselt-layout))
    (should (= (length (oref layout layers)) 2))))

(ert-deftest daselt-eieio-layout-get-layer ()
  "Test getting a layer by number."
  (let ((lay1 (daselt-layer :number 0 :rows (list (list "a"))))
        (lay2 (daselt-layer :number 1 :rows (list (list "A"))))
        (layout (daselt-layout :name "test" :layers nil)))
    (daselt-eieio-layout-add-layer layout lay1)
    (daselt-eieio-layout-add-layer layout lay2)
    (should (eq (daselt-eieio-layout-get-layer layout 1) lay2))
    (should (eq (daselt-eieio-layout-get-layer layout 0) lay1))
    (should-not (daselt-eieio-layout-get-layer layout 5))))

(ert-deftest daselt-eieio-layout-add-layer-replaces ()
  "Test that adding a layer with same number replaces."
  (let ((lay1 (daselt-layer :number 0 :rows (list (list "a"))))
        (lay1b (daselt-layer :number 0 :rows (list (list "z"))))
        (layout (daselt-layout :name "test" :layers nil)))
    (daselt-eieio-layout-add-layer layout lay1)
    (daselt-eieio-layout-add-layer layout lay1b)
    (should (= (length (oref layout layers)) 1))
    (should (eq (daselt-eieio-layout-get-layer layout 0) lay1b))))

;; Binding

(ert-deftest daselt-eieio-binding-creation ()
  "Test creating a binding."
  (let ((b (daselt-binding :prefix "C-" :suffix "a" :coords (list 0 1 2) :value 'find-file)))
    (should (object-of-class-p b 'daselt-binding))
    (should (equal (oref b prefix) "C-"))
    (should (equal (oref b suffix) "a"))
    (should (equal (oref b coords) (list 0 1 2)))
    (should (eq (oref b value) 'find-file))))

(ert-deftest daselt-eieio-binding-to-cons-suffix-only ()
  "Test converting a suffix-only binding to cons."
  (let ((b (daselt-binding :suffix "a" :value 'find-file)))
    (should (equal (daselt-eieio-binding-to-cons b)
                   (cons "a" 'find-file)))))

(ert-deftest daselt-eieio-binding-to-cons-coords-only ()
  "Test converting a coords-only binding to cons."
  (let ((b (daselt-binding :coords (list 0 1 2) :value 'find-file)))
    (should (equal (daselt-eieio-binding-to-cons b)
                   (cons (list 0 1 2) 'find-file)))))

(ert-deftest daselt-eieio-binding-to-cons-prefix-coords ()
  "Test converting a prefix-coords binding to cons."
  (let ((b (daselt-binding :prefix "M-" :coords (list 1 0 0) :value 'save-buffer)))
    (should (equal (daselt-eieio-binding-to-cons b)
                   (cons (cons "M-" (list 1 0 0)) 'save-buffer)))))

;; Bindlist

(ert-deftest daselt-eieio-bindlist-creation ()
  "Test creating a bindlist."
  (let ((bl (daselt-bindlist :keymap-name 'global-map :bindings nil)))
    (should (object-of-class-p bl 'daselt-bindlist))
    (should (eq (oref bl keymap-name) 'global-map))
    (should (eq (daselt-eieio-bindlist-length bl) 0))))

(ert-deftest daselt-eieio-bindlist-add-binding ()
  "Test adding bindings to a bindlist."
  (let ((bl (daselt-bindlist :keymap-name 'global-map))
        (b1 (daselt-binding :suffix "a" :value 'find-file))
        (b2 (daselt-binding :suffix "b" :value 'save-buffer)))
    (daselt-eieio-bindlist-add-binding bl b1)
    (daselt-eieio-bindlist-add-binding bl b2)
    (should (eq (daselt-eieio-bindlist-length bl) 2))))

(ert-deftest daselt-eieio-bindlist-p ()
  "Test the bindlist predicate."
  (let ((bl (daselt-bindlist)))
    (should (daselt-eieio-bindlist-p bl))
    (should-not (daselt-eieio-bindlist-p "string"))
    (should-not (daselt-eieio-bindlist-p nil))))

;; Config

(ert-deftest daselt-eieio-config-creation ()
  "Test creating a config object."
  (let ((cfg (daselt-config :name "test"
                            :keyboard-layout-type "iso"
                            :translate-keys t)))
    (should (object-of-class-p cfg 'daselt-config))
    (should (equal (oref cfg name) "test"))
    (should (equal (oref cfg keyboard-layout-type) "iso"))
    (should (eq (oref cfg translate-keys) t))))

(ert-deftest daselt-eieio-config-defaults ()
  "Test default values of config."
  (let ((cfg (daselt-config)))
    (should (equal (oref cfg keyboard-layout-type) "iso"))
    (should (eq (oref cfg translate-keys) t))
    (should (eq (oref cfg outside-mods) nil))))

(ert-deftest daselt-eieio-does-not-clobber-coords-p ()
  "Reloading `daselt-eieio' keeps `daselt-coords-p' accepting lists.
`defclass daselt-coords' defines a class predicate of the same
name that would clobber the list predicate of `daselt-coords.el'
depending on load order (e.g. with an old installed Daselt
providing `daselt-coords' already); plain coordinate lists like
\(2 3) must keep being accepted either way."
  (load (expand-file-name
         "daselt-eieio.el"
         (file-name-directory (locate-library "daselt-eieio"))))
  (should (daselt-coords-p '(2 3)))
  (should (daselt-coords-p (daselt-coords :layer 0 :row 1 :col 2)))
  (should-not (daselt-coords-p '("a" "b")))
  (should (daselt-dfk--datum-p '(2 3))))

(provide 'daselt-eieio-test)
;;; daselt-eieio-test.el ends here
