;;; daselt-cache.el --- Caching for Daselt configuration -*- lexical-binding: t; -*-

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

;; This file provides caching for the Daselt configuration.
;; When `daselt-mode' is enabled, the cache is loaded so that
;; the layout generation and configuration can be skipped if nothing
;; has changed.  When the configuration changes (e.g. the user picks
;; a different layout), the cache is updated.

;; The cache is stored as a Lisp file in
;; `daselt-cache-file' (default: `daselt-cache.el' in the
;; `daselt-emacs-dir').  It contains a serialized `daselt-config'
;; object plus the generated layout data.

;; Usage:
;; - `daselt-cache-save' — Save the current configuration to cache.
;; - `daselt-cache-load' — Load the cached configuration.
;; - `daselt-cache-valid-p' — Check if the cache is valid (fresh and
;;   matching the current source files).
;; - `daselt-cache-invalidate' — Invalidate the cache.

;;; Code:

(require 'eieio)
(require 'eieio-base)
(require 'daselt-eieio)
(require 'daselt-base)

;; Forward-declare variables we need from other modules
(defvar daselt-emacs-dir nil
  "Directory where Daselt's Emacs component is installed.")
(defvar daselt-xkb-layout nil)
(defvar daselt-xkb-file)
(defvar daselt-dfk-keyboard-layout-type nil
  "Keyboard layout type: \"ansi\" or \"iso\".")
(defvar daselt-dfk-outside-mods nil
  "Whether modifiers are placed outside the key layout.")
(defvar daselt-bind-translate-keys t
  "Whether key translations are active.")
(defvar daselt-bind-key-translations-alist nil
  "Key translation alist.")
(defvar daselt-bind-boundaries nil
  "Layout boundaries for drawing.")
(defvar daselt-dfk-layout nil
  "Symbol holding the dfk layout.")
(defvar daselt-dirs-pkg-configs-directory nil
  "Directory for package configuration files.")

;;;; Customs

(defgroup daselt-cache
  nil
  "Caching options for Daselt."
  :group 'daselt
  :prefix "daselt-cache-")

(defcustom daselt-cache-enabled
  t
  "If non-nil, cache the Daselt configuration between sessions.

When `daselt-mode' is enabled, it will try to load the cache
first, falling back to full generation if the cache is invalid."
  :type 'boolean
  :group 'daselt-cache)

(defcustom daselt-cache-file
  nil
  "File where the Daselt cache is stored.

If nil, defaults to `daselt-cache.el' in `daselt-emacs-dir'."
  :type '(choice file (const :tag "Use default location" nil))
  :group 'daselt-cache)

(defcustom daselt-cache-verbose
  nil
  "If non-nil, print messages about cache operations."
  :type 'boolean
  :group 'daselt-cache)

;;;; Internal variables

(defvar daselt-cache--data nil
  "The currently loaded cache data, or nil if not loaded.")

(defvar daselt-cache--source-hash nil
  "Hash of source files at cache time, for validity checking.")

;;;; Functions

(defun daselt-cache--get-cache-file ()
  "Return the cache file path."
  (or daselt-cache-file
      (concat (file-name-as-directory
               (or (when (boundp 'daselt-emacs-dir)
                     (default-value 'daselt-emacs-dir))
                   default-directory))
              "daselt-cache.el")))

(defun daselt-cache--compute-source-hash ()
  "Compute a hash of the source files that affect the cache.

This includes the xkb-file and the pkg-configs directory mtime."
  (let ((files nil))
    ;; xkb file
    (when (boundp 'daselt-xkb-file)
      (push daselt-xkb-file files))
    ;; pkg-configs directory
    (when (bound-and-true-p daselt-dirs-pkg-configs-directory)
      (push daselt-dirs-pkg-configs-directory files))
    ;; All .el files in the daselt directory
    (let ((daselt-dir (or (bound-and-true-p daselt-emacs-dir)
                          default-directory)))
      (dolist (f (directory-files daselt-dir t "\\.el\\'"))
        (push f files)))
    ;; Compute a combined hash
    (let ((hash (secure-hash 'md5 (mapconcat #'identity (sort files #'string<) "\n"))))
      ;; Add file mtimes
      (dolist (f files)
        (when (file-exists-p f)
          (setq hash (secure-hash 'md5 (concat hash (format "%s" (nth 5 (file-attributes f))))))))
      hash)))

(defun daselt-cache--collect-config ()
  "Collect the current Daselt configuration into a `daselt-config' object."
  (let ((config (daselt-config
                 :name "current"
                 :xkb-layout (when (boundp 'daselt-xkb-layout) daselt-xkb-layout)
                 :keyboard-layout-type (when (boundp 'daselt-dfk-keyboard-layout-type)
                                         daselt-dfk-keyboard-layout-type)
                 :outside-mods (when (boundp 'daselt-dfk-outside-mods)
                                 daselt-dfk-outside-mods)
                 :translate-keys (when (boundp 'daselt-bind-translate-keys)
                                   daselt-bind-translate-keys)
                 :key-translations (when (boundp 'daselt-bind-key-translations-alist)
                                     daselt-bind-key-translations-alist)
                 :boundaries (when (boundp 'daselt-bind-boundaries)
                               daselt-bind-boundaries))))
    ;; Collect saved bindlists (symbols ending in -bindlist)
    (when (fboundp 'daselt-base-filter-obarray)
      (let ((bindlist-symbs (daselt-base-filter-obarray
                             (lambda (sym)
                               (and (string-match-p "-bindlist\\'" (symbol-name sym))
                                    (boundp sym))))))
        (oset config bindlists
              (mapcar (lambda (sym)
                        (cons (symbol-name sym) (symbol-value sym)))
                      bindlist-symbs))))
    config))

(defun daselt-cache--collect-layout-data ()
  "Collect the generated layout data for caching."
  (let ((data nil))
    ;; Save the dfk layout if the variable holds a symbol with a value
    (when (and (boundp 'daselt-dfk-layout)
               (symbolp daselt-dfk-layout)
               (boundp daselt-dfk-layout)
               (symbol-value daselt-dfk-layout))
      (push (cons 'dfk-layout (symbol-value daselt-dfk-layout)) data))
    ;; Save xkb layouts
    (when (boundp 'daselt-xkb-layouts)
      (dolist (laysym daselt-xkb-layouts)
        (when (and (boundp laysym) (symbol-value laysym))
          (push (cons (symbol-name laysym) (symbol-value laysym)) data))))
    data))

(defun daselt-cache-save ()
  "Save the current Daselt configuration to the cache file."
  (interactive)
  (let* ((cache-file (daselt-cache--get-cache-file))
         (config (daselt-cache--collect-config))
         (layout-data (daselt-cache--collect-layout-data))
         (source-hash (daselt-cache--compute-source-hash))
         (print-level nil)
         (print-length nil))
    (with-temp-file cache-file
      (insert ";; Daselt cache file — auto-generated, do not edit by hand.\n")
      (insert ";; Created: " (format-time-string "%Y-%m-%d %H:%M:%S") "\n\n")
      (insert "(setq daselt-cache--data\n")
      (insert (format "  (list (cons 'config %S)\n" config))
      (insert (format "        (cons 'layout-data '%S)\n" layout-data))
      (insert (format "        (cons 'source-hash %S)\n" source-hash))
      (insert (format "        (cons 'timestamp %S)))\n" (float-time (current-time)))))
    (setq daselt-cache--source-hash source-hash)
    (when daselt-cache-verbose
      (message "Daselt cache saved to %s" cache-file))))

(defun daselt-cache-load ()
  "Load the cached Daselt configuration.

Returns the cache data if successful, nil otherwise."
  (interactive)
  (let ((cache-file (daselt-cache--get-cache-file)))
    (when (and daselt-cache-enabled
               (file-exists-p cache-file))
      (condition-case err
          (progn
            (load-file cache-file)
            (when daselt-cache-verbose
              (message "Daselt cache loaded from %s" cache-file))
            daselt-cache--data)
        (error
         (when daselt-cache-verbose
           (message "Daselt cache load failed: %s" (error-message-string err)))
         nil)))))

(defun daselt-cache-valid-p ()
  "Return non-nil if the cache exists and is valid.

A cache is valid if the source files haven't changed since the
cache was written."
  (let ((cache-file (daselt-cache--get-cache-file)))
    (and daselt-cache-enabled
         (file-exists-p cache-file)
         daselt-cache--data
         (let ((cached-hash (alist-get 'source-hash daselt-cache--data))
               (current-hash (daselt-cache--compute-source-hash)))
           (equal cached-hash current-hash)))))

(defun daselt-cache-apply ()
  "Apply the cached configuration to the current session.

This restores the configuration values from the cache."
  (when daselt-cache--data
    (let ((config (alist-get 'config daselt-cache--data)))
      (when config
        ;; Restore simple configuration values
        (when (oref config xkb-layout)
          (setq daselt-xkb-layout (oref config xkb-layout)))
        (when (oref config keyboard-layout-type)
          (setq daselt-dfk-keyboard-layout-type (oref config keyboard-layout-type)))
        (when (oref config outside-mods)
          (setq daselt-dfk-outside-mods (oref config outside-mods)))
        (when (oref config translate-keys)
          (setq daselt-bind-translate-keys (oref config translate-keys)))
        (when (oref config key-translations)
          (setq daselt-bind-key-translations-alist (oref config key-translations)))
        (when (oref config boundaries)
          (setq daselt-bind-boundaries (oref config boundaries)))

        ;; Restore bindlists
        (dolist (bl-pair (oref config bindlists))
          (let ((sym (intern (car bl-pair))))
            (set sym (cdr bl-pair))))

        ;; Restore layout data
        (let ((layout-data (alist-get 'layout-data daselt-cache--data)))
          (dolist (entry layout-data)
            (cond
             ;; dfk-layout is stored specially
             ((eq (car entry) 'dfk-layout)
              (when (boundp 'daselt-dfk-layout)
                (set daselt-dfk-layout (cdr entry))))
             ;; xkb layouts
             ((stringp (car entry))
              (set (intern (car entry)) (cdr entry)))))))
      t)))

(defun daselt-cache-invalidate ()
  "Invalidate the cache by deleting the cache file."
  (interactive)
  (let ((cache-file (daselt-cache--get-cache-file)))
    (when (file-exists-p cache-file)
      (delete-file cache-file)
      (when daselt-cache-verbose
        (message "Daselt cache invalidated: %s" cache-file))))
  (setq daselt-cache--data nil)
  (setq daselt-cache--source-hash nil))

(defun daselt-cache--on-config-change (&rest _)
  "Watcher function called when a configuration variable changes.

Saves the cache automatically."
  (when (bound-and-true-p daselt-mode)
    (daselt-cache-save)))

(defun daselt-cache-setup-watchers ()
  "Set up variable watchers for configuration variables.

When any watched variable changes, the cache is automatically updated."
  (dolist (var '(daselt-xkb-layout
                 daselt-dfk-keyboard-layout-type
                 daselt-dfk-outside-mods
                 daselt-bind-translate-keys
                 daselt-bind-key-translations-alist))
    (when (boundp var)
      (add-variable-watcher var #'daselt-cache--on-config-change))))

(defun daselt-cache-remove-watchers ()
  "Remove variable watchers set up by `daselt-cache-setup-watchers'."
  (dolist (var '(daselt-xkb-layout
                 daselt-dfk-keyboard-layout-type
                 daselt-dfk-outside-mods
                 daselt-bind-translate-keys
                 daselt-bind-key-translations-alist))
    (when (boundp var)
      (remove-variable-watcher var #'daselt-cache--on-config-change))))


;;;; Provide
(provide 'daselt-cache)
;;; daselt-cache.el ends here
