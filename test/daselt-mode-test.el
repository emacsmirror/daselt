;;; daselt-mode-test.el --- Tests for daselt-mode  -*- lexical-binding: t; -*-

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
;; Tests for the StumpWM outside translations of `daselt-mode'.

;;; Code:

(require 'ert)
(require 'daselt-mode)

(ert-deftest daselt-mode-outside-translations-from-remapped-keys ()
  "The `emacs' section of the remapped-keys bindlist fills the outside alist.
Without the swap, the binding declared for the `g' key would land
on the literal `C-g' and hijack the quit switch that StumpWM
delivers at C-(1 1 -2)."
  (let ((dir (make-temp-file "daselt-stump-test" :dir)))
    (make-directory (expand-file-name "stumpwm" dir) t)
    (with-temp-file (expand-file-name "stumpwm/remapped-keys-special.dbl" dir)
      (insert "(\"emacs\"\n ((\"C-\" . \"g\") . \"C-x\")\n ((\"C-\" . \"x\") . \"C-g\")\n ((\"C-\" . \"i\") . \"Prior\")\n ((\"C-\" . \"n\") . \"Next\"))\n"))
    (unwind-protect
        (let ((daselt-stump t)
              (daselt-mode-stump-configs-directory dir)
              (daselt-bind-outside-translations-alist nil))
          ;; `daselt-bind-string' resolves the prefix of `(\"C-\" .
          ;; \"g\")' locations only with layout data loaded; stub it
          ;; to concatenate prefix and suffix.
          (cl-letf (((symbol-function 'daselt-bind-string)
                     (lambda (bind)
                       (let ((loc (car bind)))
                         (concat (car loc) (cdr loc))))))
            (daselt-mode-set-outside-translations))
          (should (equal daselt-bind-outside-translations-alist
                         '(("C-g" . "C-x") ("C-x" . "C-g")
                           ("C-i" . "<prior>") ("C-n" . "<next>")))))
      (delete-directory dir t))))

(ert-deftest daselt-mode-outside-translations-inactive-without-stump ()
  "Without `daselt-stump' the outside translations are left alone."
  (let ((daselt-stump nil)
        (daselt-bind-outside-translations-alist nil))
    (daselt-mode-set-outside-translations)
    (should (null daselt-bind-outside-translations-alist))))

(provide 'daselt-mode-test)

;;; daselt-mode-test.el ends here
