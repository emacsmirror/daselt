;;; daselt-cache.el --- Hook-based caching for Daselt configuration -*- lexical-binding: t; -*-

;; Copyright (C) 2025  Alexander Prähauser

;; Author: Alexander Prähauser <ahprae@protonmail.com>
;; Version: 2.0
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

;; This file provides hook-based caching for the Daselt configuration.
;;
;; Instead of hashing all files (which is fragile due to autosaves, etc.),
;; this uses Emacs' file-save hooks to incrementally update the cache.
;;
;; How it works:
;; 1. When a config file in mode-configs is saved, its contents are cached
;; 2. When daselt-mode starts, it loads cached contents instead of reading files
;; 3. The cache contains the raw contents + file metadata (modtime, size)
;; 4. Cache invalidation happens per-file based on actual file changes

;;; Code:

(require 'daselt-base)
(require 'daselt-eieio)
(require 'cl-lib)

;;;; Forward declarations

(defvar daselt-emacs-dir nil)
(defvar daselt-dirs-pkg-configs-directory nil)

;;;; Customs

(defgroup daselt-cache
  nil
  "Caching options for Daselt (v2)."
  :group 'daselt
  :prefix "daselt-cache-")

(defcustom daselt-cache-enabled
  t
  "If non-nil, cache the Daselt configuration between sessions."
  :type 'boolean
  :group 'daselt-cache)

(defcustom daselt-cache-file
  nil
  "File where the Daselt cache is stored.

If nil, defaults to `cache.el' in `daselt-emacs-dir'."
  :type '(choice file (const :tag "Use default location" nil))
  :group 'daselt-cache)

(defcustom daselt-cache-verbose
  nil
  "If non-nil, print messages about cache operations."
  :type 'boolean
  :group 'daselt-cache)

(defcustom daselt-cache-on-save
  t
  "If non-nil, update cache when config files are saved."
  :type 'boolean
  :group 'daselt-cache)

;;;; Internal variables

(defvar daselt-cache--data nil
  "The currently loaded cache data, or nil if not loaded.")

(defvar daselt-cache--hooks-installed nil
  "Whether cache update hooks are installed.")

;;;; File metadata tracking

(defun daselt-cache--file-metadata (filepath)
  "Get metadata for FILEPATH.
Returns (modtime . size)."
  (when (and filepath (file-exists-p filepath))
    (cons (file-attribute-modification-time (file-attributes filepath))
          (file-attribute-size (file-attributes filepath)))))

(defun daselt-cache--metadata-unchanged-p (filepath metadata)
  "Check if FILEPATH metadata matches cached METADATA.
Returns t if unchanged, nil otherwise."
  (let ((current-meta (daselt-cache--file-metadata filepath)))
    (and current-meta metadata
         (equal (car current-meta) (car metadata))
         (equal (cdr current-meta) (cdr metadata)))))

;;;; Cache file path

(defun daselt-cache--get-cache-file ()
  "Return the cache file path."
  (or daselt-cache-file
      (concat (file-name-as-directory
               (if (boundp 'daselt-emacs-dir)
                   (or daselt-emacs-dir default-directory)
                 default-directory))
              "cache.el")))

;;;; Core cache operations

(defun daselt-cache--initialize-data ()
  "Initialize empty cache data structure as an alist.
Return a freshly consed structure so callers may safely mutate its
entries (e.g. with `setcdr') without aliasing other cache instances."
  (list (cons 'config-files nil)
        (cons 'metadata nil)
        (cons 'timestamp (float-time (current-time)))))

(defun daselt-cache--update-file-entry (filepath contents)
  "Update or add a cache entry for FILEPATH with CONTENTS."
  (unless daselt-cache--data
    (setq daselt-cache--data (daselt-cache--initialize-data)))
  
  (let* ((files-alist (alist-get 'config-files daselt-cache--data))
         (metadata-alist (alist-get 'metadata daselt-cache--data))
         (meta (daselt-cache--file-metadata filepath)))
    
    ;; Update or add file contents.  Keys are filepath strings, so compare
    ;; with `equal' (not `eq').
    (setq files-alist
          (cl-remove-if (lambda (e) (equal (car e) filepath))
                        (copy-alist files-alist)))
    (push (cons filepath contents) files-alist)
    
    ;; Update or add metadata
    (setq metadata-alist
          (cl-remove-if (lambda (e) (equal (car e) filepath))
                        (copy-alist metadata-alist)))
    (push (cons filepath meta) metadata-alist)
    
    ;; Update cache data
    (setcdr (assq 'config-files daselt-cache--data) files-alist)
    (setcdr (assq 'metadata daselt-cache--data) metadata-alist)
    (setcdr (assq 'timestamp daselt-cache--data)
            (float-time (current-time)))))

(defun daselt-cache-save ()
  "Save the current cache data to the cache file."
  (interactive)
  (let* ((cache-file (daselt-cache--get-cache-file))
         (print-level nil)
         (print-length nil))
    (with-temp-file cache-file
      (insert ";; Daselt cache file v2 — auto-generated, do not edit by hand.\n")
      (insert ";; Created: " (format-time-string "%Y-%m-%d %H:%M:%S") "\n\n")
      (insert "(setq daselt-cache--data\n")
      (insert "  '(\n")
      (dolist (entry daselt-cache--data)
        (let ((key (car entry))
              (value (cdr entry)))
          ;; Skip metadata - it will be recomputed on load
          (unless (eq key 'metadata)
            ;; Quote the key and value separately  
            (insert (format "    (%s . %S)\n" key value)))))
      (insert "    ))\n"))
    (when daselt-cache-verbose
      (message "Daselt cache saved to %s" cache-file))))

(defun daselt-cache-load ()
  "Load the cached data from the cache file.

Returns the cache data if successful, nil otherwise."
  (interactive)
  (let ((cache-file (daselt-cache--get-cache-file)))
    (when (and daselt-cache-enabled
               (file-exists-p cache-file))
      (condition-case err
          (progn
            (load-file cache-file)
            ;; Initialize metadata entry if it doesn't exist
            (unless (assq 'metadata daselt-cache--data)
              (push (cons 'metadata nil) daselt-cache--data))
            (when daselt-cache-verbose
              (message "Daselt cache loaded from %s" cache-file))
            ;; Rebuild metadata from current files
            (daselt-cache--rebuild-metadata)
            daselt-cache--data)
        (error
         (display-warning 'daselt-cache
                          (format "Cache load failed: %s" (error-message-string err))
                          :warning)
         nil)))))

(defun daselt-cache--rebuild-metadata ()
  "Rebuild metadata for all cached files from the filesystem."
  (when daselt-cache--data
    (let* ((files-alist (alist-get 'config-files daselt-cache--data))
           (metadata-alist nil))
      (dolist (file-entry files-alist)
        (let ((filepath (car file-entry)))
          (when (file-exists-p filepath)
            (let ((meta (daselt-cache--file-metadata filepath)))
              (push (cons filepath meta) metadata-alist)))))
      (setcdr (assq 'metadata daselt-cache--data)
              (nreverse metadata-alist)))))

(defun daselt-cache-get-valid-files ()
  "Return alist of (filepath . contents) for valid cached files.

Valid files are those whose metadata matches the current filesystem state."
  (when daselt-cache--data
    (let* ((files-alist (alist-get 'config-files daselt-cache--data))
           (metadata-entry (assq 'metadata daselt-cache--data))
           (metadata-alist (and metadata-entry (cdr metadata-entry)))
           (valid-files nil))
      (dolist (file-entry files-alist)
        (let* ((filepath (car file-entry))
               (contents (cdr file-entry))
               (metadata (cdr (assoc filepath metadata-alist))))
          (when (and filepath
                     contents
                     (file-exists-p filepath)
                     metadata
                     (daselt-cache--metadata-unchanged-p filepath metadata))
            (push (cons filepath contents) valid-files))))
      (nreverse valid-files))))

;;;; Hook-based cache update

(defun daselt-cache--maybe-update-on-save ()
  "Update cache for the current buffer if it's a config file."
  (when (and daselt-cache-on-save
             daselt-cache-enabled
             daselt-dirs-pkg-configs-directory)
    (let ((filepath (buffer-file-name)))
      (when (and filepath
                 (string-prefix-p daselt-dirs-pkg-configs-directory filepath))
        (let* ((ext (file-name-extension filepath))
               (valid-extensions '("del" "dbl" "dbf" "dcl" "dal" "daf" "dhl")))
          (when (member ext valid-extensions)
            (when daselt-cache-verbose
              (message "Daselt: updating cache for %s" filepath))
            (with-current-buffer (current-buffer)
              (save-restriction
                (widen)
                (let ((contents (buffer-string)))
                  (daselt-cache--update-file-entry filepath contents)
                  (daselt-cache-save))))))))))

(defun daselt-cache--install-hooks ()
  "Install file-save hooks for cache updates."
  (unless daselt-cache--hooks-installed
    (add-hook 'after-save-hook #'daselt-cache--maybe-update-on-save)
    (setq daselt-cache--hooks-installed t)
    (when daselt-cache-verbose
      (message "Daselt: cache update hooks installed"))))

(defun daselt-cache--uninstall-hooks ()
  "Uninstall file-save hooks."
  (when daselt-cache--hooks-installed
    (remove-hook 'after-save-hook #'daselt-cache--maybe-update-on-save)
    (setq daselt-cache--hooks-installed nil)
    (when daselt-cache-verbose
      (message "Daselt: cache update hooks uninstalled"))))

;;;; Cache population

(defun daselt-cache-populate-from-directory (&optional dir)
  "Populate cache by reading all config files from DIR.
If DIR is nil, use `daselt-dirs-pkg-configs-directory'."
  (interactive)
  (let ((dir (or dir daselt-dirs-pkg-configs-directory))
        (extensions '("del" "dbl" "dbf" "dcl" "dal" "daf" "dhl")))
    (when dir
      (unless daselt-cache--data
        (setq daselt-cache--data (daselt-cache--initialize-data)))
      (dolist (ext extensions)
        (dolist (file (directory-files-recursively dir (concat "\\." ext "\\'")))
          (when (file-regular-p file)
            (when daselt-cache-verbose
              (message "Daselt: caching %s" file))
            (with-temp-buffer
              (insert-file-contents file)
              (daselt-cache--update-file-entry file (buffer-string))))))
      (daselt-cache-save)
      (when daselt-cache-verbose
        (message "Daselt: cache populated from %d files"
                 (length (alist-get 'config-files daselt-cache--data)))))))

;;;; Cache invalidation

(defun daselt-cache-invalidate-file (filepath)
  "Remove a single file from the cache."
  (interactive "fInvalidate cache for file: ")
  (when daselt-cache--data
    (let ((files-alist (alist-get 'config-files daselt-cache--data))
          (metadata-alist (alist-get 'metadata daselt-cache--data)))
      ;; Keys are filepath strings; compare with `equal' rather than `eq'.
      (setcdr (assq 'config-files daselt-cache--data)
              (cl-remove-if (lambda (e) (equal (car e) filepath))
                            files-alist))
      (setcdr (assq 'metadata daselt-cache--data)
              (cl-remove-if (lambda (e) (equal (car e) filepath))
                            metadata-alist))
      (daselt-cache-save)
      (when daselt-cache-verbose
        (message "Daselt: invalidated cache entry for %s" filepath)))))

(defun daselt-cache-invalidate ()
  "Invalidate the entire cache by deleting the cache file."
  (interactive)
  (let ((cache-file (daselt-cache--get-cache-file)))
    (when (file-exists-p cache-file)
      (delete-file cache-file)
      (when daselt-cache-verbose
        (message "Daselt cache invalidated: %s" cache-file))))
  (setq daselt-cache--data nil))

;;;; API for daselt-mode

(defun daselt-cache-valid-p ()
  "Return non-nil if the cache exists and is valid.

Valid means at least one config file's metadata matches the current filesystem state."
  (let ((cache-file (daselt-cache--get-cache-file)))
    (and daselt-cache-enabled
         (file-exists-p cache-file)
         daselt-cache--data
         (let ((valid-files (daselt-cache-get-valid-files)))
           ;; Cache is valid if at least one file is still valid
           (> (length valid-files) 0)))))

(defun daselt-cache-apply ()
  "Apply the cached configuration to the current session.

For v2, this is a no-op since we only cache file contents, not the
processed layout data. The layout is regenerated each time but uses
cached file contents."
  (when daselt-cache--data
    t))

(defun daselt-cache-get-config-files ()
  "Return cached config files.

This returns an alist of (filepath . contents) for all files that
are still valid (i.e., haven't been modified since caching)."
  (daselt-cache-get-valid-files))

(provide 'daselt-cache)
;;; daselt-cache.el ends here
