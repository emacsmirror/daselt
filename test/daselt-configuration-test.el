;;; daselt-configuration-test.el --- Tests for daselt-configuration  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Alexander Prähauser

;; Author: Alexander Prähauser <ahprae@protonmail.com>
;; License: GPL-3.0-or-later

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
;; Tests for the persistent `daselt-configuration' object: entry
;; kinds, import from a `mode-configs/' directory, save/load and
;; export round-trips, and the compiled-code fingerprint.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'daselt)
(require 'daselt-configuration)

(defvar daselt-config-test--layout)
(defvar daselt-xkb-layouts)

(defun daselt-config-test--make-tree (files)
  "Create a temporary pkg-configs directory holding FILES.
FILES is a list of (REL-PATH . CONTENTS).  Return the directory."
  (let ((dir (make-temp-file "daselt-config-test" :dir)))
    (dolist (file files)
      (let ((path (expand-file-name (car file) dir)))
        (make-directory (file-name-directory path) t)
        (with-temp-file path
          (insert (cdr file)))))
    dir))

;;;; Entry kinds

(ert-deftest daselt-config-kind-from-filename ()
  "Entry kinds mirror the filename modifiers of the old machinery."
  (should (eq (daselt-configuration--kind-from-filename
               "mode-configs/dired/dired.dbl") 'normal))
  (should (eq (daselt-configuration--kind-from-filename
               "mode-configs/dired/dired-special.dbl") 'special))
  (should (eq (daselt-configuration--kind-from-filename
               "mode-configs/dired/dired-user-defined.dbl") 'user-defined))
  (should (eq (daselt-configuration--kind-from-filename
               "mode-configs/dired-init/dired.dbl") 'init)))

;;;; Import

(ert-deftest daselt-config-import-reads-entries ()
  "Import fills the entry slots from the right file types."
  (let* ((dir (daselt-config-test--make-tree
               '(("somepkg/somepkg.dbl" . "((0 1 1) . #'forward-char)\n")
                 ("somepkg/somepkg.dcl" . "(some-var . 42)\n")
                 ("somepkg/somepkg.dal" . "(((some-fn) :around (some-advice)))\n")
                 ("somepkg/somepkg.el" . "(defun somepkg-fn () nil)\n")
                 ("otherpkg/otherpkg.dhl" . "(some-fn . some-hook)\n"))))
         (config (daselt-configuration))
         (daselt-emacs-dir dir))
    (daselt-configuration--import-directory config dir)
    (let ((pkg1 (daselt-configuration-find-package config 'somepkg))
          (pkg2 (daselt-configuration-find-package config 'otherpkg)))
      (should pkg1)
      (should pkg2)
      (should (= (length (oref pkg1 bindlists)) 1))
      (should (equal (oref (car (oref pkg1 bindlists)) form)
                     '((0 1 1) . #'forward-char)))
      (should (= (length (oref pkg1 constantlists)) 1))
      (should (= (length (oref pkg1 advicelists)) 1))
      (should (equal (oref pkg1 lisp-files) '("somepkg/somepkg.el")))
      (should (= (length (oref pkg2 hooklists)) 1))))
  ;; Restore the real value.
  (setq daselt-emacs-dir (file-name-directory
                          (locate-library "daselt.el"))))

(ert-deftest daselt-config-import-unwraps-eieio-files ()
  "`.deio'/`.dclo' object files are unwrapped into plain entries."
  (let* ((dir (daselt-config-test--make-tree
               '(("somepkg/somepkg.deio"
                  . "(daselt-persistent-bindlist :form ((0 1 1) . #'forward-char))\n"))))
         (config (daselt-configuration))
         (daselt-emacs-dir dir))
    (daselt-configuration--import-directory config dir)
    (let ((pkg (daselt-configuration-find-package config 'somepkg)))
      (should (= (length (oref pkg bindlists)) 1))
      (should (equal (oref (car (oref pkg bindlists)) form)
                     '((0 1 1) . #'forward-char)))))
  (setq daselt-emacs-dir (file-name-directory
                          (locate-library "daselt.el"))))

(ert-deftest daselt-config-import-forces-daselt-mode-enabled ()
  "Daselt's own package is always enabled after the import."
  (let* ((dir (daselt-config-test--make-tree
               '(("daselt-mode/daselt-mode.dbl" . "((0 1 1) . #'forward-char)\n"))))
         (config (daselt-configuration))
         (daselt-emacs-dir dir))
    (daselt-configuration--import-directory config dir)
    (should (oref (daselt-configuration-find-package config 'daselt-mode)
                  enabled)))
  (setq daselt-emacs-dir (file-name-directory
                          (locate-library "daselt.el"))))

;;;; Save and load

(ert-deftest daselt-config-save-load-round-trip ()
  "The configuration object survives a save/load round trip."
  (let* ((config (daselt-configuration
                  :name "test"
                  :keyboard-layout-type "ansi"))
         (pkg (daselt-package-config :name 'testpkg))
         (daselt-configuration-file
          (expand-file-name "daselt-config-test.el"
                            (make-temp-file "daselt-config" :dir))))
    (push (daselt-config-entry :form '((0 1 1) . #'forward-char)
                               :kind 'normal
                               :source-file "mode-configs/testpkg/testpkg.dbl")
          (slot-value pkg 'bindlists))
    (daselt-configuration-update-package config pkg)
    (unwind-protect
        (progn
          (daselt-configuration-save config)
          (let ((loaded (daselt-configuration-load)))
            (should (equal (oref loaded name) "test"))
            (should (equal (oref loaded keyboard-layout-type) "ansi"))
            (let ((pkg* (daselt-configuration-find-package loaded 'testpkg)))
              (should pkg*)
              (should (equal (oref (car (oref pkg* bindlists)) form)
                             '((0 1 1) . #'forward-char))))
            ;; Saving an unreadable file must not replace the old one.
            (should (file-exists-p daselt-configuration-file))))
      (when (file-name-directory daselt-configuration-file)
        (delete-directory (file-name-directory daselt-configuration-file)
                          t)))))

(ert-deftest daselt-config-constantlist-entry-sees-buffer-file-name ()
  "Constantlist value expressions may use `buffer-file-name'.
The old file-based processing evaluated them in the file's
buffer; the entry-based apply binds it to the entry's file."
  (let* ((pkg (daselt-package-config :name 'cfn-test-pkg))
         (entry (daselt-config-entry
                 :form '((cfn-test-var . (file-name-nondirectory
                                          (buffer-file-name))))
                 :kind 'init
                 :source-file "mode-configs/cfn-test-pkg/cfn.dcl")))
    (when (boundp 'cfn-test-var) (makunbound 'cfn-test-var))
    (unwind-protect
        (progn
          (daselt-configuration-apply-constantlist-entry pkg entry)
          (should (equal (symbol-value 'cfn-test-var) "cfn.dcl")))
      (when (boundp 'cfn-test-var) (makunbound 'cfn-test-var)))))

(ert-deftest daselt-config-entry-file-is-absolute ()
  "The entry file standing in for an entry is absolute.
Value expressions read sibling files through
\(file-name-directory (buffer-file-name)); a relative path would
resolve against `default-directory' and silently produce an
empty buffer, setting the constant to nil (avy-act did)."
  (let* ((pkg (daselt-package-config :name 'abs-test-pkg))
         (entry (daselt-config-entry
                 :form '((abs-test-var . 1))
                 :kind 'normal
                 :source-file "mode-configs/abs-test-pkg/abs.dcl"))
         (daselt-emacs-dir "/tmp/daselt-abs-test/"))
    (should (file-name-absolute-p
             (daselt-configuration--entry-file entry pkg)))
    (should (equal (daselt-configuration--entry-file entry pkg)
                   "/tmp/daselt-abs-test/mode-configs/abs-test-pkg/abs.dcl"))
    ;; Synthetic paths are absolute, too.
    (should (file-name-absolute-p
             (daselt-configuration--entry-file
              (daselt-config-entry :form '((v . 1))) pkg)))))

;;;; Export

(ert-deftest daselt-config-export-writes-entries ()
  "Export writes the entries back to their source files."
  (let* ((dir (make-temp-file "daselt-config-export" :dir))
         (config (daselt-configuration))
         (pkg (daselt-package-config :name 'somepkg)))
    (push (daselt-config-entry :form '((0 1 1) . #'forward-char)
                               :kind 'normal
                               :source-file "mode-configs/somepkg/somepkg.dbl")
          (slot-value pkg 'bindlists))
    (daselt-configuration-update-package config pkg)
    (let ((daselt-emacs-dir dir))
      (daselt-configuration-export config dir))
    (let ((file (expand-file-name "mode-configs/somepkg/somepkg.dbl" dir)))
      (should (file-exists-p file))
      (should (equal (daselt-configuration--read-forms-from-file file)
                     '(((0 1 1) . #'forward-char)))))))

(ert-deftest daselt-config-import-enables-new-packages ()
  "New packages are enabled by default, built-in ones included.
The old defaults (`featurep'/`package-installed-p') disabled
built-in packages like dired and site-lisp packages like abv,
whose entries then never applied."
  (let* ((dir (daselt-config-test--make-tree
               '(("dired/dired.dbl" . "((0 1 1) . #'forward-char)\n"))))
         (config (daselt-configuration))
         (daselt-emacs-dir dir))
    (daselt-configuration--import-directory config dir)
    (should (oref (daselt-configuration-find-package config 'dired)
                  enabled)))
  (setq daselt-emacs-dir (file-name-directory
                          (locate-library "daselt.el"))))

(ert-deftest daselt-config-import-keeps-toggled-enabled ()
  "Re-importing keeps the enabled flag of existing packages.
The user may toggle `enabled' through the ei interface; an import
over the same object must not reset it."
  (let* ((dir (daselt-config-test--make-tree
               '(("somepkg/somepkg.dbl" . "((0 1 1) . #'forward-char)\n"))))
         (config (daselt-configuration))
         (daselt-emacs-dir dir))
    (daselt-configuration--import-directory config dir)
    (setf (slot-value (daselt-configuration-find-package config 'somepkg)
                      'enabled)
          nil)
    (daselt-configuration--import-directory config dir)
    (should-not (oref (daselt-configuration-find-package config 'somepkg)
                      enabled)))
  (setq daselt-emacs-dir (file-name-directory
                          (locate-library "daselt.el"))))

;;;; Single-file import

(ert-deftest daselt-config-import-file-replaces-entries ()
  "Importing one file replaces its stale entries, keeps the others."
  (let* ((dir (daselt-config-test--make-tree
               '(("somepkg/somepkg.dbl" . "((0 1 1) . #'forward-char)\n")
                 ("somepkg/somepkg.dcl" . "(some-var . 42)\n"))))
         (daselt-emacs-dir dir)
         (daselt-configuration-file
          (expand-file-name "daselt-config-test.el" dir))
         (config (daselt-configuration)))
    (daselt-configuration--import-directory config dir)
    ;; Edit the dbl file and re-import only it.
    (with-temp-file (expand-file-name "somepkg/somepkg.dbl" dir)
      (insert "((1 0 0) . #'backward-char)\n"))
    (daselt-configuration-import-file
     (expand-file-name "somepkg/somepkg.dbl" dir) config)
    (let ((pkg (daselt-configuration-find-package config 'somepkg)))
      (should (= (length (oref pkg bindlists)) 1))
      (should (equal (oref (car (oref pkg bindlists)) form)
                     '((1 0 0) . #'backward-char)))
      (should (equal (oref (car (oref pkg bindlists)) source-file)
                     "somepkg/somepkg.dbl"))
      (should (= (length (oref pkg constantlists)) 1)))
    ;; The saved object carries the new entry.
    (let ((loaded (daselt-configuration-load)))
      (should (equal (oref (car (oref (daselt-configuration-find-package
                                       loaded 'somepkg)
                                      bindlists))
                           form)
                     '((1 0 0) . #'backward-char)))))
  (setq daselt-emacs-dir (file-name-directory
                          (locate-library "daselt.el"))))

(ert-deftest daselt-config-import-file-creates-package ()
  "Importing a file of an unknown package creates it enabled."
  (let* ((dir (daselt-config-test--make-tree
               '(("newpkg/newpkg.dbl" . "((0 1 1) . #'forward-char)\n"))))
         (daselt-emacs-dir dir)
         (daselt-configuration-file
          (expand-file-name "daselt-config-test.el" dir))
         (config (daselt-configuration)))
    (daselt-configuration-import-file
     (expand-file-name "newpkg/newpkg.dbl" dir) config)
    (let ((pkg (daselt-configuration-find-package config 'newpkg)))
      (should pkg)
      (should (oref pkg enabled))
      (should (= (length (oref pkg bindlists)) 1))))
  (setq daselt-emacs-dir (file-name-directory
                          (locate-library "daselt.el"))))

(ert-deftest daselt-config-import-file-keeps-toggled-enabled ()
  "Importing a file into a disabled package keeps it disabled."
  (let* ((dir (daselt-config-test--make-tree
               '(("somepkg/somepkg.dbl" . "((0 1 1) . #'forward-char)\n"))))
         (daselt-emacs-dir dir)
         (daselt-configuration-file
          (expand-file-name "daselt-config-test.el" dir))
         (config (daselt-configuration)))
    (daselt-configuration--import-directory config dir)
    (setf (slot-value (daselt-configuration-find-package config 'somepkg)
                      'enabled)
          nil)
    (daselt-configuration-import-file
     (expand-file-name "somepkg/somepkg.dbl" dir) config)
    (should-not (oref (daselt-configuration-find-package config 'somepkg)
                      enabled)))
  (setq daselt-emacs-dir (file-name-directory
                          (locate-library "daselt.el"))))

(ert-deftest daselt-config-import-file-applies-when-asked ()
  "APPLY non-nil applies the package; the default leaves it unapplied."
  (let* ((dir (daselt-config-test--make-tree
               '(("somepkg/somepkg.dbl" . "((0 1 1) . #'forward-char)\n"))))
         (daselt-emacs-dir dir)
         (daselt-configuration-file
          (expand-file-name "daselt-config-test.el" dir))
         (config (daselt-configuration))
         (applied nil))
    (cl-letf (((symbol-function 'daselt-configuration-apply-package)
               (lambda (pkg) (push (oref pkg name) applied))))
      (daselt-configuration-import-file
       (expand-file-name "somepkg/somepkg.dbl" dir) config)
      (should-not applied)
      (daselt-configuration-import-file
       (expand-file-name "somepkg/somepkg.dbl" dir) config t)
      (should (equal applied '(somepkg))))
    (setq daselt-emacs-dir (file-name-directory
                            (locate-library "daselt.el")))))

(ert-deftest daselt-config-import-file-ignores-visiting-buffer ()
  "Import reads the file from disk, not a stale visiting buffer.
`find-file-noselect' used to return a buffer visiting the file
without reverting, so unsaved or stale buffers shadowed the
on-disk content and imports silently read old forms."
  (let* ((dir (daselt-config-test--make-tree
               '(("somepkg/somepkg.dbl" . "((0 1 1) . #'forward-char)\n"))))
         (file (expand-file-name "somepkg/somepkg.dbl" dir))
         (daselt-emacs-dir dir)
         (daselt-configuration-file
          (expand-file-name "daselt-config-test.el" dir))
         (config (daselt-configuration)))
    ;; New content on disk.
    (with-temp-file file
      (insert "((1 0 0) . #'backward-char)\n"))
    ;; A buffer visiting FILE with stale, unsaved content.
    (let ((buf (find-file-noselect file)))
      (unwind-protect
          (progn
            (with-current-buffer buf
              (erase-buffer)
              (insert "((0 1 1) . #'forward-char)\n"))
            (daselt-configuration-import-file file config)
            (let ((pkg (daselt-configuration-find-package config 'somepkg)))
              (should (equal (oref (car (oref pkg bindlists)) form)
                             '((1 0 0) . #'backward-char)))))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf))))
  (setq daselt-emacs-dir (file-name-directory
                          (locate-library "daselt.el"))))

(ert-deftest daselt-config-import-file-rejects-directories ()
  "Importing a directory or stray extension is refused.
Completion frameworks like Icicles return directories on RET,
which used to import nothing and save a junk package named after
the parent directory."
  (let* ((dir (daselt-config-test--make-tree
               '(("somepkg/somepkg.dbl" . "((0 1 1) . #'forward-char)\n"))))
         (daselt-emacs-dir dir)
         (daselt-configuration-file
          (expand-file-name "daselt-config-test.el" dir))
         (config (daselt-configuration)))
    (should-error (daselt-configuration-import-file
                   (expand-file-name "somepkg" dir) config)
                  :type 'user-error)
    (should-error (daselt-configuration-import-file
                   (expand-file-name "somepkg/somepkg.dblc" dir) config)
                  :type 'user-error)
    ;; Refusal happens before any mutation.
    (should-not (daselt-configuration-find-package config 'mode-configs))
    (should-not (daselt-configuration-find-package config 'somepkg)))
  (setq daselt-emacs-dir (file-name-directory
                          (locate-library "daselt.el"))))

(ert-deftest daselt-config-import-default ()
  "The import default is the buffer's file when it is an entry file."
  (let* ((dir (make-temp-file "daselt-impdef" :dir))
         (file (expand-file-name "somepkg/somepkg.dbl" dir))
         ;; No entry files in the fallback tree.
         (daselt-emacs-dir dir))
    (make-directory (file-name-directory file) t)
    (with-temp-file file (insert "((0 1 1) . #'forward-char)\n"))
    (let ((buf (find-file-noselect file)))
      (unwind-protect
          (progn
            (with-current-buffer buf
              (should (equal (daselt-configuration--import-default)
                             file)))
            ;; A buffer whose file is not an entry file has no
            ;; default (and no fallback entry files exist here).
            (with-temp-buffer
              (setq buffer-file-name (expand-file-name "other.txt" dir))
              (should-not (daselt-configuration--import-default)))
            ;; Neither has a buffer without a file.
            (with-temp-buffer
              (should-not (daselt-configuration--import-default))))
        (kill-buffer buf)))
    ;; Without a buffer file, the most recently modified entry file
    ;; of `mode-configs/' is the default.
    (make-directory (expand-file-name "mode-configs/later" dir) t)
    (with-temp-file (expand-file-name "mode-configs/later/later.dbl" dir)
      (insert "((0 1 1) . #'forward-char)\n"))
    (with-temp-buffer
      (should (equal (daselt-configuration--import-default)
                     (expand-file-name "mode-configs/later/later.dbl"
                                       dir))))
    (delete-directory dir t)))

(ert-deftest daselt-config-resolve-import-choice ()
  "Directory results resolve to the default; bad files do not."
  (let* ((dir (make-temp-file "daselt-resolve" :dir))
         (dbl (expand-file-name "somepkg/somepkg.dbl" dir))
         (other (expand-file-name "other/other.dbl" dir))
         (txt (expand-file-name "note.txt" dir)))
    (make-directory (file-name-directory dbl) t)
    (make-directory (file-name-directory other) t)
    (with-temp-file dbl)
    (with-temp-file txt)
    ;; An importable pick passes through.
    (should (equal (daselt-configuration--resolve-import-choice
                    dbl dbl dir)
                   dbl))
    ;; Directory results (plain RET, erased minibuffer, Icicles
    ;; RET on a directory) resolve to the default.
    (should (equal (daselt-configuration--resolve-import-choice
                    dir dbl dir)
                   dbl))
    ;; But not without a default.
    (should-not (daselt-configuration--resolve-import-choice
                 dir nil dir))
    ;; A non-importable file never resolves.
    (should-not (daselt-configuration--resolve-import-choice
                 txt dbl dir))
    ;; Neither does a nonexistent file.
    (should-not (daselt-configuration--resolve-import-choice
                 (expand-file-name "nope.dbl" dir) dbl dir))
    (delete-directory dir t)))

;;;; Compiled code

(ert-deftest daselt-config-import-compiled-code-byte ()
  "Byte-compiled code is embedded and effective; stale code is detected."
  :tags '(:code)
  (let* ((dir (daselt-config-test--make-tree
               '(("somepkg/somepkg.el"
                  . "(defun daselt-config-test--fn () 42)\n"))))
         (el (expand-file-name "somepkg/somepkg.el" dir))
         (config (daselt-configuration))
         (pkg (daselt-package-config :name 'somepkg))
         (daselt-emacs-dir dir)
         (daselt-compile-type 'byte))
    (push "somepkg/somepkg.el" (slot-value pkg 'lisp-files))
    (daselt-configuration-update-package config pkg)
    (unwind-protect
        (progn
          (daselt-configuration-import-compiled-code config)
          ;; Code is embedded.
          (should (= (length (oref config code)) 1))
          ;; And current on this computer.
          (should (daselt-configuration-code-current-p config))
          ;; The package's feature is not loaded yet: the code is
          ;; registered for deferred evaluation...
          (should-not (fboundp 'daselt-config-test--fn))
          (daselt-configuration-eval-code config)
          (should (assq 'somepkg after-load-alist))
          ;; ...and evaluating it after the feature loads defines
          ;; the function.
          (provide 'somepkg)
          (should (fboundp 'daselt-config-test--fn))
          (should (= (daselt-config-test--fn) 42))
          ;; Changing the source makes the code stale.
          (with-temp-file el
            (insert "(defun daselt-config-test--fn () 43)\n"))
          (should-not (daselt-configuration-code-current-p config))
          ;; Pretending a different Emacs version also stales it.
          (with-temp-file el
            (insert "(defun daselt-config-test--fn () 42)\n"))
          (should (daselt-configuration-code-current-p config))
          (setf (cdr (assq 'emacs-version
                           (cdr (daselt-configuration--current-system-entry
                                 config))))
                "99.0")
          (should-not (daselt-configuration-code-current-p config)))
      (fmakunbound 'daselt-config-test--fn)
      (setq features (delq 'somepkg features))
      (delete-directory dir t))))

;;;; Edit buffers

(ert-deftest daselt-config-parse-bindlist-fields ()
  "Fields of an edit buffer parse back into bindings."
  (should (equal (daselt-configuration--parse-bindlist-fields
                  '(("(0 1 1)" . "(function forward-char)")
                    ("(1 -1 -5)" . "(2 3 4)")))
                 '(((0 1 1) . (function forward-char))
                   ((1 -1 -5) . (2 3 4)))))
  ;; Anything readable is accepted; `read' takes the first form.
  (should (equal (daselt-configuration--parse-bindlist-fields
                  '(("not a key" . "1")))
                 '((not . 1)))))

(ert-deftest daselt-config-edit-bindlist-round-trip ()
  "The bindlist edit buffer stores the edited form in the entry.
The recursive edit is mocked to change a value in the buffer."
  (let* ((entry (daselt-config-entry
                 :form '(some-map ("a" . #'some-cmd) ("b" . #'other-cmd))
                 :kind 'normal))
         (buffers nil))
    (cl-letf (((symbol-function 'recursive-edit)
               (lambda ()
                 (goto-char (point-min))
                 (when (re-search-forward "other-cmd" nil t)
                   (replace-match "new-cmd")))))
      (daselt-configuration-edit-bindlist entry))
    (should (equal (oref entry form)
                   '(some-map ("a" . #'some-cmd) ("b" . #'new-cmd))))))

(ert-deftest daselt-config-edit-bindlist-cancel-keeps-form ()
  "Cancelling the edit buffer leaves the entry's form unchanged."
  (let ((entry (daselt-config-entry
                :form '(some-map ("a" . #'some-cmd))
                :kind 'normal)))
    (cl-letf (((symbol-function 'recursive-edit)
               (lambda () (signal 'quit nil))))
      (daselt-configuration-edit-bindlist entry))
    (should (equal (oref entry form)
                   '(some-map ("a" . #'some-cmd))))))

(ert-deftest daselt-config-actions-include-config-operations ()
  "The configuration's action menu offers the whole-config actions."
  (let* ((labels (mapcar (lambda (action) (nth 1 action))
                          (ei-actions (daselt-configuration)))))
    (dolist (label '("Apply the configuration"
                      "Save the configuration"
                      "Export entries to their files"
                      "Import entries from a file"
                      "Re-import the compiled code"
                      "Edit in place"))
      (should (member label labels)))))

(ert-deftest daselt-config-navigate-call-interactively ()
  "The navigate command works without an explicit argument.
`M-x daselt-configuration-navigate' used to fail with
wrong-number-of-arguments because the interactive form did not
supply the CONFIG argument."
  (let* ((config (daselt-configuration :name "test"))
         (chosen nil))
    (cl-letf (((symbol-function 'daselt-configuration-load)
               (lambda () config))
              ((symbol-function 'daselt-configuration-import)
               (lambda (&optional _dir) config))
              ((symbol-function 'ei-choose)
               (lambda (c) (setq chosen c))))
      (call-interactively #'daselt-configuration-navigate))
    (should (eq chosen config))))

;;;; Entry-file mode

(ert-deftest daselt-config-entry-mode-derives-from-emacs-lisp ()
  "The entry-file mode derives from `emacs-lisp-mode' and inherits its map."
  (with-temp-buffer
    (daselt-configuration-entry-mode)
    (should (eq major-mode 'daselt-configuration-entry-mode))
    (should (derived-mode-p 'emacs-lisp-mode))
    ;; A binding of the parent map is reachable through the derived map.
    (should (eq (keymap-lookup daselt-configuration-entry-mode-map "C-M-x")
                'eval-defun))
    ;; The re-import binding is installed.
    (should (eq (keymap-lookup daselt-configuration-entry-mode-map "C-c C-i")
                'daselt-configuration-entry-import))))

(ert-deftest daselt-config-entry-mode-in-auto-mode-alist ()
  "Every entry extension selects the entry-file mode on `find-file'."
  (dolist (ext daselt-configuration-entry-extensions)
    (should (eq (cdr (cl-assoc (concat "\\." ext "\\'") auto-mode-alist
                                :test #'string=))
                'daselt-configuration-entry-mode)))
  (let ((file (make-temp-file "daselt-entry-mode" nil ".dbl")))
    (unwind-protect
        (with-current-buffer (find-file-noselect file)
          (should (eq major-mode 'daselt-configuration-entry-mode))
          (kill-buffer))
      (delete-file file))))

(ert-deftest daselt-config-entry-import-rejects-non-entry-file ()
  "`daselt-configuration-entry-import' refuses buffers without an entry file."
  (with-temp-buffer
    (should-error (daselt-configuration-entry-import)
                  :type 'user-error)))

;;;; Layout staleness

(ert-deftest daselt-config-layout-current-tracks-xkb-file ()
  "Layout data is stale once the dxkb file it came from changes."
  (let* ((daselt-configuration--layout-digest nil)
         (xkb (make-temp-file "dxkb"))
         (daselt-xkb-file xkb)
         (daselt-xkb-layouts '(daselt-config-test--layout))
         (daselt-config-test--layout '(old))
         (config (daselt-configuration)))
    (unwind-protect
        (progn
          (with-temp-file xkb (insert "old layout"))
          (should-not (daselt-configuration-layout-current-p config))
          ;; As if the layouts had been generated from this file.
          (setq daselt-configuration--layout-digest
                (daselt-configuration--xkb-digest))
          (daselt-configuration--capture-layout-data config)
          (should (daselt-configuration-layout-current-p config))
          (with-temp-file xkb (insert "new layout"))
          (should-not (daselt-configuration-layout-current-p config))
          ;; Without a readable dxkb file the data cannot be rebuilt.
          (delete-file xkb)
          (should (daselt-configuration-layout-current-p config)))
      (when (file-exists-p xkb) (delete-file xkb)))))

(ert-deftest daselt-config-capture-records-runtime-layout-provenance ()
  "Layouts parsed from an older dxkb file are not stamped as current."
  (let* ((xkb (make-temp-file "dxkb"))
         (daselt-xkb-file xkb)
         (daselt-xkb-layouts '(daselt-config-test--layout))
         (daselt-config-test--layout '(old))
         (daselt-configuration--layout-digest nil)
         (config (daselt-configuration)))
    (unwind-protect
        (progn
          (with-temp-file xkb (insert "old layout"))
          (setq daselt-configuration--layout-digest
                (daselt-configuration--xkb-digest))
          ;; The file changes but the layouts in memory do not.
          (with-temp-file xkb (insert "new layout"))
          (daselt-configuration--capture-layout-data config)
          (should-not (daselt-configuration-layout-current-p config)))
      (delete-file xkb))))

(ert-deftest daselt-config-import-regenerates-stale-layouts ()
  "Importing regenerates layouts that predate the dxkb file."
  (let* ((xkb (make-temp-file "dxkb"))
         (dir (make-temp-file "daselt-pkgs" t))
         (daselt-xkb-file xkb)
         (daselt-configuration-file (make-temp-file "daselt-config"))
         (daselt-xkb-layouts '(daselt-config-test--layout))
         (daselt-config-test--layout '(old))
         (daselt-configuration--layout-digest "stale")
         (generated nil))
    (unwind-protect
        (cl-letf (((symbol-function 'daselt-mode--full-generation)
                   (lambda ()
                     (setq generated t
                           daselt-config-test--layout '(new)
                           daselt-configuration--layout-digest
                           (daselt-configuration--xkb-digest))))
                  ((symbol-function 'daselt-configuration-import-compiled-code)
                   #'ignore))
          (with-temp-file xkb (insert "new layout"))
          (let ((config (daselt-configuration-import dir)))
            (should generated)
            (should (equal (alist-get 'daselt-config-test--layout
                                      (oref config layout-data))
                           '(new)))
            (should (daselt-configuration-layout-current-p config))))
      (delete-file xkb)
      (delete-file daselt-configuration-file)
      (delete-directory dir t))))

(provide 'daselt-configuration-test)

;;; daselt-configuration-test.el ends here
