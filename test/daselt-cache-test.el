;;; test/daselt-cache-test.el --- Tests for daselt-cache (v2) -*- lexical-binding: t; -*-

;; Tests for the hook-based cache in `daselt-cache.el'.
;;
;; The cache stores the raw contents of configuration files together with
;; filesystem metadata (modtime + size).  Validity is decided per-file by
;; comparing the cached metadata against the live filesystem.  These tests
;; cover the cache data structure, save/load, the validity checks, and in
;; particular the requirement that d-emacs *loads a cache file when one
;; exists and is up to date* (and ignores it otherwise).

;;; Code:

(require 'ert)
(require 'daselt-cache)
(require 'daselt-eieio)

;;;; Helpers

(defconst daselt-cache-test--extensions
  '("del" "dbl" "dbf" "dcl" "dal" "daf" "dhl")
  "Config-file extensions recognised by the cache.")

(defun daselt-cache-test--make-file (dir name &optional contents)
  "Create file NAME in DIR with CONTENTS and return its absolute path.
Parent directories under DIR are created as needed."
  (let ((path (expand-file-name name dir)))
    (make-directory (file-name-directory path) t)
    (with-temp-file path
      (insert (or contents "(dummy)\n")))
    path))

(defmacro daselt-cache-test--with-sandbox (&rest body)
  "Run BODY with an isolated cache environment and clean up afterwards.

The cache functions write to their special variables with `setq'/`setcdr'
inside byte-compiled code, which bypasses dynamic `let'-bindings.  We
therefore isolate by saving the relevant globals, overwriting them with
fresh temp-dir-relative values, and restoring them in an unwind-protect."
  (declare (indent 0) (debug t))
  `(let* ((--dir (make-temp-file "daselt-cache-test" :dir))
          (--pkgdir (progn (make-directory
                              (expand-file-name "mode-configs" --dir) t)
                           (expand-file-name "mode-configs/" --dir)))
          (--saved-emacs-dir daselt-emacs-dir)
          (--saved-cache-file daselt-cache-file)
          (--saved-pkgdir daselt-dirs-pkg-configs-directory)
          (--saved-verbose daselt-cache-verbose)
          (--saved-data daselt-cache--data))
     (setq daselt-emacs-dir --dir
           daselt-cache-file (expand-file-name "cache.el" --dir)
           daselt-dirs-pkg-configs-directory --pkgdir
           daselt-cache-verbose nil
           daselt-cache--data nil)
     (unwind-protect
         (progn ,@body)
       (setq daselt-cache--data --saved-data
             daselt-emacs-dir --saved-emacs-dir
             daselt-cache-file --saved-cache-file
             daselt-dirs-pkg-configs-directory --saved-pkgdir
             daselt-cache-verbose --saved-verbose)
       (when (file-exists-p --dir)
         (delete-directory --dir t)))))

;;;; Cache file path

(ert-deftest daselt-cache-get-cache-file-default ()
  "Default cache file is `cache.el' inside `daselt-emacs-dir'."
  (let ((daselt-cache-file nil)
        (daselt-emacs-dir "/tmp/daselt-test/"))
    (should (equal (daselt-cache--get-cache-file) "/tmp/daselt-test/cache.el"))))

(ert-deftest daselt-cache-get-cache-file-custom ()
  "A custom `daselt-cache-file' is returned verbatim."
  (let ((daselt-cache-file "/custom/path/cache.el"))
    (should (equal (daselt-cache--get-cache-file) "/custom/path/cache.el"))))

;;;; Data structure

(ert-deftest daselt-cache-initialize-data-structure ()
  "An initialised cache has the documented alist keys."
  (let ((data (daselt-cache--initialize-data)))
    (should (equal (mapcar #'car data)
                   '(config-files metadata timestamp)))
    (should-not (alist-get 'config-files data))
    (should-not (alist-get 'metadata data))
    (should (numberp (alist-get 'timestamp data)))))

;;;; File metadata

(ert-deftest daselt-cache-file-metadata ()
  "Metadata is a (modtime . size) pair for an existing file, nil otherwise."
  (let ((dir (make-temp-file "daselt-meta" :dir)))
    (unwind-protect
        (let* ((f (daselt-cache-test--make-file dir "x.dbl" "abc"))
               (meta (daselt-cache--file-metadata f)))
          (should meta)
          (should (= (cdr meta) 3))             ; size
          (should (file-attribute-modification-time
                   (file-attributes f))))       ; modtime present
      (delete-directory dir t)))
  (should-not (daselt-cache--file-metadata "/nonexistent-file-xyz")))

(ert-deftest daselt-cache-metadata-unchanged-p ()
  "Metadata comparison detects unchanged vs. modified files."
  (let ((dir (make-temp-file "daselt-meta2" :dir)))
    (unwind-protect
        (let* ((f (daselt-cache-test--make-file dir "y.dbl" "original"))
               (meta (daselt-cache--file-metadata f)))
          (should (daselt-cache--metadata-unchanged-p f meta))
          (sleep-for 0 20)
          (with-temp-file f (insert "now much longer contents"))
          (should-not (daselt-cache--metadata-unchanged-p f meta)))
      (delete-directory dir t))))

;;;; update-file-entry

(ert-deftest daselt-cache-update-file-entry ()
  "Updating an entry records contents and metadata and refreshes the timestamp."
  (let ((dir (make-temp-file "daselt-entry" :dir)))
    (unwind-protect
        (let* ((f (daselt-cache-test--make-file dir "z.dbl" "(z)\n"))
               (before (float-time (current-time))))
          (setq daselt-cache--data nil)
          (daselt-cache--update-file-entry f "(z)\n")
          (should (equal (alist-get f (alist-get 'config-files daselt-cache--data)
                                    nil nil #'equal)
                         "(z)\n"))
          (should (alist-get f (alist-get 'metadata daselt-cache--data)
                             nil nil #'equal))
          (should (>= (alist-get 'timestamp daselt-cache--data) before)))
      (delete-directory dir t))))

;;;; save / load roundtrip

(ert-deftest daselt-cache-save-and-load-roundtrip ()
  "A saved cache must round-trip its config-files through load."
  (daselt-cache-test--with-sandbox
    (let ((f (daselt-cache-test--make-file
              daselt-dirs-pkg-configs-directory "foo.dbl" "(foo)\n")))
      (daselt-cache--update-file-entry f "(foo)\n")
      (daselt-cache-save)
      (should (file-exists-p daselt-cache-file))
      ;; Drop in-memory state and reload from disk.
      (setq daselt-cache--data nil)
      (should (daselt-cache-load))
      (let ((files (alist-get 'config-files daselt-cache--data)))
        (should (= (length files) 1))
        (should (equal (cdr (assoc f files)) "(foo)\n"))))))

;;;; The headline requirement: load a cache that exists and is up to date.

(ert-deftest daselt-cache-load-when-exists-and-up-to-date ()
  "A cache for an unmodified file must load and validate as current.
This directly checks the guarantee that d-emacs loads a cache file when
one exists and is still up to date."
  (daselt-cache-test--with-sandbox
    (let ((f (daselt-cache-test--make-file
              daselt-dirs-pkg-configs-directory "pkg/pkg.dbl"
              "(global-map (\"a\" . #'ignore))\n")))
      ;; Populate and persist the cache, then forget the in-memory data.
      (daselt-cache-populate-from-directory daselt-dirs-pkg-configs-directory)
      (daselt-cache-save)
      (setq daselt-cache--data nil)
      ;; On the next start-up the cache file exists and the file is unchanged.
      (should (file-exists-p daselt-cache-file))
      (should (daselt-cache-load))
      (should (daselt-cache-valid-p))
      (let ((valid (daselt-cache-get-config-files)))
        (should (= (length valid) 1))
        (should (equal (cdr (assoc f valid))
                       "(global-map (\"a\" . #'ignore))\n"))))))

(ert-deftest daselt-cache-load-disabled-returns-nil ()
  "With `daselt-cache-enabled' nil, load returns nil even if a file exists."
  (daselt-cache-test--with-sandbox
    (let ((daselt-cache-enabled nil))
      (daselt-cache-test--make-file
       daselt-dirs-pkg-configs-directory "x.dbl" "(x)\n")
      (daselt-cache-populate-from-directory daselt-dirs-pkg-configs-directory)
      (daselt-cache-save)
      (setq daselt-cache--data nil)
      (should-not (daselt-cache-load))
      (should-not (daselt-cache-valid-p)))))

;;;; Validity / staleness

(ert-deftest daselt-cache-valid-p-no-file ()
  "With no cache file present, `daselt-cache-valid-p' is nil."
  (daselt-cache-test--with-sandbox
    (should-not (daselt-cache-valid-p))))

(ert-deftest daselt-cache-invalid-when-source-file-modified ()
  "A source file changed after caching invalidates that cache entry."
  (daselt-cache-test--with-sandbox
    (let ((f (daselt-cache-test--make-file
              daselt-dirs-pkg-configs-directory "m.dbl" "(m)\n")))
      (daselt-cache-populate-from-directory daselt-dirs-pkg-configs-directory)
      ;; Mutate the source *without* re-saving the cache.
      (sleep-for 0 20)
      (with-temp-file f (insert "(m modified) extra\n"))
      (should-not (daselt-cache-valid-p))
      (should-not (assoc f (daselt-cache-get-config-files))))))

(ert-deftest daselt-cache-invalid-when-source-file-deleted ()
  "A deleted source file drops out of the valid set."
  (daselt-cache-test--with-sandbox
    (let ((f (daselt-cache-test--make-file
              daselt-dirs-pkg-configs-directory "d.dbl" "(d)\n")))
      (daselt-cache-populate-from-directory daselt-dirs-pkg-configs-directory)
      (delete-file f)
      (should-not (daselt-cache-valid-p))
      (should-not (daselt-cache-get-config-files)))))

(ert-deftest daselt-cache-valid-while-one-file-remains ()
  "The cache stays valid as long as at least one source file is unchanged."
  (daselt-cache-test--with-sandbox
    (let ((keep (daselt-cache-test--make-file
                 daselt-dirs-pkg-configs-directory "keep.dbl" "(k)\n"))
          (drop (daselt-cache-test--make-file
                 daselt-dirs-pkg-configs-directory "drop.dbl" "(d)\n")))
      (daselt-cache-populate-from-directory daselt-dirs-pkg-configs-directory)
      (delete-file drop)
      (should (daselt-cache-valid-p))
      (let ((valid (daselt-cache-get-config-files)))
        (should (assoc keep valid))
        (should-not (assoc drop valid))))))

;;;; populate-from-directory

(ert-deftest daselt-cache-populate-picks-up-all-types ()
  "`populate-from-directory' must cache every recognised config extension."
  (daselt-cache-test--with-sandbox
    (dolist (ext daselt-cache-test--extensions)
      (daselt-cache-test--make-file
       daselt-dirs-pkg-configs-directory (concat "pkg/file." ext)
       "(x)\n"))
    (daselt-cache-populate-from-directory daselt-dirs-pkg-configs-directory)
    (let ((n (length (alist-get 'config-files daselt-cache--data))))
      (should (= n (length daselt-cache-test--extensions))))))

(ert-deftest daselt-cache-populate-ignores-other-extensions ()
  "Files without a recognised extension must not be cached."
  (daselt-cache-test--with-sandbox
    (daselt-cache-test--make-file
     daselt-dirs-pkg-configs-directory "pkg/good.dbl" "(x)\n")
    (daselt-cache-test--make-file
     daselt-dirs-pkg-configs-directory "pkg/notes.org" "* notes\n")
    (daselt-cache-test--make-file
     daselt-dirs-pkg-configs-directory "pkg/readme.txt" "hi\n")
    (daselt-cache-populate-from-directory daselt-dirs-pkg-configs-directory)
    (let ((files (mapcar #'car (alist-get 'config-files daselt-cache--data))))
      (should (= (length files) 1))
      (should (cl-some (lambda (f) (string-suffix-p "good.dbl" f)) files)))))

;;;; invalidation

(ert-deftest daselt-cache-invalidate-clears-everything ()
  "`daselt-cache-invalidate' deletes the cache file and clears the data."
  (daselt-cache-test--with-sandbox
    (daselt-cache-test--make-file
     daselt-dirs-pkg-configs-directory "i.dbl" "(i)\n")
    (daselt-cache-populate-from-directory daselt-dirs-pkg-configs-directory)
    (daselt-cache-save)
    (should (file-exists-p daselt-cache-file))
    (daselt-cache-invalidate)
    (should-not (file-exists-p daselt-cache-file))
    (should-not daselt-cache--data)))

(ert-deftest daselt-cache-invalidate-file-removes-one ()
  "`daselt-cache-invalidate-file' removes a single entry, keeping the rest."
  (daselt-cache-test--with-sandbox
    (let ((a (daselt-cache-test--make-file
              daselt-dirs-pkg-configs-directory "a.dbl" "(a)\n"))
          (b (daselt-cache-test--make-file
              daselt-dirs-pkg-configs-directory "b.dbl" "(b)\n")))
      (daselt-cache-populate-from-directory daselt-dirs-pkg-configs-directory)
      (daselt-cache-invalidate-file a)
      (let ((files (mapcar #'car (alist-get 'config-files daselt-cache--data))))
        (should-not (assoc a (alist-get 'config-files daselt-cache--data)))
        (should (member b files))))))

;;;; Hooks

(ert-deftest daselt-cache-hooks-install-and-uninstall ()
  "Installing/uninstalling hooks must add and remove the after-save hook."
  (let ((daselt-cache--hooks-installed nil))
    (should-not (member 'daselt-cache--maybe-update-on-save
                        after-save-hook))
    (daselt-cache--install-hooks)
    (should (member 'daselt-cache--maybe-update-on-save after-save-hook))
    ;; Installing twice must not double-add.
    (daselt-cache--install-hooks)
    (should (= (cl-count 'daselt-cache--maybe-update-on-save
                         after-save-hook)
               1))
    (daselt-cache--uninstall-hooks)
    (should-not (member 'daselt-cache--maybe-update-on-save
                        after-save-hook))))

(provide 'daselt-cache-test)
;;; daselt-cache-test.el ends here
