;;; convert-configs-to-eieio.el --- Convert .dbl/.dcl pkg-configs to .deio/.dclo -*- lexical-binding: t; -*-

;; Usage:
;;   emacs --batch -L <d-emacs-eieio-dir> \
;;        -l daselt-eieio.el \
;;        -l scripts/convert-configs-to-eieio.el \
;;        --eval '(daselt-convert-configs-to-eieio "mode-configs" "mode-configs-eieio")'

;;; Code:

(require 'cl-lib)
(require 'daselt-eieio)

(defun daselt-convert--read-top-level-sexps (filepath)
  "Read all top-level s-expressions from FILEPATH."
  (with-current-buffer (find-file-noselect filepath)
    (unwind-protect
        (save-excursion
          (goto-char (point-min))
          (let (forms)
            (condition-case nil
                (while t
                  (skip-chars-forward " \t\r\n")
                  (when (eq (char-after) ?\;)
                    (forward-comment 1))
                  (skip-chars-forward " \t\r\n")
                  (when (eobp) (signal 'end-of-file nil))
                  (push (read (current-buffer)) forms))
              (end-of-file))
            (nreverse forms)))
      (kill-buffer (current-buffer)))))

(defun daselt-convert--object-to-form (object)
  "Build a (CLASS :slot value ...) form for OBJECT suitable for read."
  (let ((class-sym (eieio-object-class object)))
    (cons class-sym
          (cl-mapcan
           (lambda (slot)
             (list (intern (format ":%s" slot))
                   (slot-value object slot)))
           (pcase class-sym
             ('daselt-persistent-bindlist '(form source-file))
             ('daselt-persistent-constantlist '(form source-file))
             (_ (error "Unsupported class: %S" class-sym)))))))

(defun daselt-convert--write-objects-file (filename objects source-file kind)
  "Write OBJECTS to FILENAME as an EIEIO object file."
  (let ((header-name (file-name-nondirectory filename)))
    (with-temp-file filename
      (insert (format ";;; %s --- EIEIO %s object  -*- lexical-binding: t; -*-\n"
                      header-name kind))
      (insert (format ";; Generated from %s by convert-configs-to-eieio.el.\n\n"
                      source-file))
      (dolist (obj objects)
        (insert (pp-to-string
                 (daselt-convert--object-to-form obj)))
        (insert "\n"))
      (insert ";;; " header-name " ends here\n"))))

(defun daselt-convert--file-relpath (src-root filepath)
  "Return FILEPATH relative to SRC-ROOT."
  (let ((root (file-name-as-directory (expand-file-name src-root))))
    (substring (expand-file-name filepath) (length root))))

;;;###autoload
(defun daselt-convert-configs-to-eieio (src-root dst-root)
  "Convert SRC-ROOT pkg-configs into a new DST-ROOT directory.
`.dbl' becomes `.deio', `.dcl' becomes `.dclo'; everything else
is copied verbatim.  Returns a plist of counts."
  (interactive "DSource mode-configs directory:
DDestination directory: ")
  (setq src-root (file-name-as-directory (expand-file-name src-root)))
  (setq dst-root (file-name-as-directory (expand-file-name dst-root)))
  (unless (file-directory-p src-root)
    (error "Source directory does not exist: %s" src-root))
  (when (file-exists-p dst-root)
    (delete-directory dst-root t))
  (make-directory dst-root t)
  (let ((dbl-count 0) (dcl-count 0) (copy-count 0) (errors nil))
    (dolist (entry (directory-files-recursively src-root ""))
      (let* ((relpath (daselt-convert--file-relpath src-root entry))
             (ext (file-name-extension entry))
             (basename (file-name-base entry))
             (dst-dir (file-name-directory (concat dst-root relpath))))
        (unless (file-directory-p dst-dir)
          (make-directory dst-dir t))
        (condition-case err
            (pcase ext
              ("dbl"
               (let* ((dst-file (concat dst-dir basename ".deio"))
                      (sexps (daselt-convert--read-top-level-sexps entry))
                      (objects (mapcar
                                (lambda (s)
                                  (daselt-eieio-persistent-bindlist-from-sexp s entry))
                                sexps)))
                 (daselt-convert--write-objects-file dst-file objects entry "bindlist")
                 (cl-incf dbl-count)
                 (message "  converted %s -> %s (%d sexp%s)"
                          relpath (file-name-nondirectory dst-file)
                          (length sexps)
                          (if (= 1 (length sexps)) "" "s"))))
              ("dcl"
               (let* ((dst-file (concat dst-dir basename ".dclo"))
                      (sexps (daselt-convert--read-top-level-sexps entry))
                      (objects (mapcar
                                (lambda (s)
                                  (daselt-eieio-persistent-constantlist-from-sexp s entry))
                                sexps)))
                 (daselt-convert--write-objects-file dst-file objects entry "constantlist")
                 (cl-incf dcl-count)
                 (message "  converted %s -> %s" relpath (file-name-nondirectory dst-file))))
              (_
               (let ((dst-file (concat dst-dir (file-name-nondirectory entry))))
                 (copy-file entry dst-file t)
                 (cl-incf copy-count))))
          (error
           (push (cons entry err) errors)
           (message "  ERROR converting %s: %S" relpath err)))))
    (message "\nConversion summary:")
    (message "  .dbl  -> .deio : %d file(s)" (or dbl-count 0))
    (message "  .dcl  -> .dclo : %d file(s)" (or dcl-count 0))
    (message "  copied verbatim: %d file(s)" (or copy-count 0))
    (message "  errors         : %d" (length errors))
    (list :dbl (or dbl-count 0)
          :dcl (or dcl-count 0)
          :copied (or copy-count 0)
          :errors (nreverse errors))))

(provide 'daselt-convert-configs-to-eieio)
;;; convert-configs-to-eieio.el ends here
