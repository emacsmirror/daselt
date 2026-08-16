;;; daselt-nyxt.el --- Generate Nyxt bindings from a dbl file  -*- lexical-binding: t; -*-

;; Copyright (C) 2025  Alexander Prähauser

;; Author: Alexander Prähauser <ahprae@protonmail.com>
;; Keywords: tools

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

;; 

;;; Code:

(require 'daselt-base)
(require 'daselt-coords)
(require 'daselt-bind)

;; Automatically generated
(defvar daselt-xkb-layouts)

(defvar daselt-emacs-dir)
(defvar daselt-mode-quick-key-string)
(defcustom daselt-nyxt-bindlist-file
  (condition-case nil (concat daselt-emacs-dir "nyxt-configs/daselt-nyxt.dbl")
    (error nil))
  "The bindlist file from which the Tridactyl config is generated."
  :type  'directory
  :group 'daselt)

(defcustom daselt-nyxt-config-directory
  nil
  "The directory that the config should be written in."
  :type 'directory
  :group 'daselt)

(defun daselt-nyxt-generate-config (&optional filename)
  "Generate Daselt's Tridactyl config from the d-nyxt-bindlists file.

FILENAME should be the name of the file that is generated. It is `d-nyxt' by
default."
  (declare (ftype (function (&optional string) string)))
  (interactive)
  (let* ((print-level nil)
         (print-length nil)
         (filename (or filename "d-nyxt.lisp"))
         (buffer (find-file (concat daselt-nyxt-config-directory filename))))
    (delete-region (point-min) (point-max))
    (daselt-dirs-act-on-sexps-in-file
     daselt-nyxt-bindlist-file
     (lambda () (let* ((blist (daselt-base-read-region))
                  (strlist (cons (car blist)
                                 (mapcar (lambda (bind)
                                           (format "%S %s"
                                                   (daselt-bind-string bind)
                                                   (cdr bind)))
                                         (cdr blist)))))
             (set-buffer buffer)
             (insert (format "%s" (cons 'define-key strlist)))
             (set-buffer buffer)
             (save-buffer))))))

(defun daselt-nyxt-generate-all-configs ()
  "Execute `daselt-nyxt-generate-config' for each layout in `daselt-xkb-layouts'.

Add in layer 0 to each layout first, just to be sure."
  (declare (ftype (function () (list string))))
  (daselt-xkb-generate-layouts)
  (daselt-coords-for-layouts-in (lambda (layoutsym)
                                  (let ((namecore (daselt-base-namecore
                                                   layoutsym "daselt-dfk-" "-layout")))
                                    (daselt-nyxt-generate-config (concat "d-nyxt-" namecore))))
                                (mapcar (lambda (layoutsym) (eval `(daselt-dfk-import-layout ,layoutsym)))
                                        daselt-xkb-layouts)))

(provide 'daselt-nyxt)
;;; daselt-nyxt.el ends here
