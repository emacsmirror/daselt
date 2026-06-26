;;; test/daselt-cache-test.el --- Tests for daselt-cache -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'daselt-cache)
(require 'daselt-eieio)

(defvar daselt-cache-test-dir
  (make-temp-file "daselt-cache-test" :dir)
  "Temporary directory for cache tests.")

(defun daselt-cache-test--setup ()
  "Set up test environment."
  (setq daselt-cache-file (concat (file-name-as-directory daselt-cache-test-dir)
                                  "test-cache.el"))
  (setq daselt-cache--data nil))

(defun daselt-cache-test--teardown ()
  "Clean up after tests."
  (when (file-exists-p daselt-cache-file)
    (delete-file daselt-cache-file))
  (setq daselt-cache--data nil)
  (setq daselt-cache-file nil))

(ert-deftest daselt-cache-save-and-load ()
  "Test that a saved cache can be loaded."
  (daselt-cache-test--setup)
  (unwind-protect
      (let ((daselt-emacs-dir daselt-cache-test-dir))
        (daselt-cache-save)
        (should (file-exists-p daselt-cache-file))
        ;; Clear data and reload
        (setq daselt-cache--data nil)
        (daselt-cache-load)
        (should daselt-cache--data)
        ;; Check that config was saved
        (let ((config (alist-get 'config daselt-cache--data)))
          (should config)
          (should (object-of-class-p config 'daselt-config))))
    (daselt-cache-test--teardown)))

(ert-deftest daselt-cache-invalidate ()
  "Test that invalidation removes the cache file."
  (daselt-cache-test--setup)
  (unwind-protect
      (let ((daselt-emacs-dir daselt-cache-test-dir))
        (daselt-cache-save)
        (should (file-exists-p daselt-cache-file))
        (daselt-cache-invalidate)
        (should-not (file-exists-p daselt-cache-file))
        (should-not daselt-cache--data))
    (daselt-cache-test--teardown)))

(ert-deftest daselt-cache-valid-p-no-file ()
  "Test that daselt-cache-valid-p returns nil with no cache file."
  (daselt-cache-test--setup)
  (unwind-protect
      (let ((daselt-emacs-dir daselt-cache-test-dir))
        (should-not (daselt-cache-valid-p)))
    (daselt-cache-test--teardown)))

(ert-deftest daselt-cache-get-cache-file-default ()
  "Test default cache file location."
  (let ((daselt-cache-file nil)
        (daselt-emacs-dir "/tmp/daselt-test/"))
    (should (equal (daselt-cache--get-cache-file) "/tmp/daselt-test/daselt-cache.el"))))

(ert-deftest daselt-cache-get-cache-file-custom ()
  "Test custom cache file location."
  (let ((daselt-cache-file "/custom/path/cache.el"))
    (should (equal (daselt-cache--get-cache-file) "/custom/path/cache.el"))))

(provide 'daselt-cache-test)
;;; daselt-cache-test.el ends here
