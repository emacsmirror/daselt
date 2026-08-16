;;; minimal-init.el --- Test init for daselt-mode + EIEIO configs -*- lexical-binding: t; -*-

;; Minimal init that loads the d-emacs-eieio fork as the daselt
;; package and starts `daselt-mode' against a chosen mode-configs
;; directory.  Used both for smoke-testing (does daselt-mode come up
;; cleanly?) and for load-time benchmarking.

;; Usage:
;;   emacs --batch -l minimal-init.el \
;;        --eval '(daselt-test-run "mode-configs-eieio")'

(defvar daselt-test--fork-dir
  (or (getenv "DASELT_FORK_DIR")
      (file-name-directory (directory-file-name
                            (file-name-directory (or load-file-name
                                                     buffer-file-name
                                                     ".")))))
  "Directory holding the fork's daselt-*.el source files (with trailing slash).")

(defvar daselt-test--configs-dir nil
  "Mode-configs directory to point daselt-mode at.
Set via `daselt-test-run'.")

(defvar daselt-test--start-time nil)
(defvar daselt-test--mode-enabled-time nil)

(require 'cl-lib)

(defun daselt-test--load-source ()
  "Load the daselt source files from the fork directory, in order."
  (let ((default-directory daselt-test--fork-dir))
    (push default-directory load-path)
    (dolist (file '("daselt-eieio.el"
                    "daselt-base.el"
                    "daselt-cache.el"
                    "daselt-coords.el"
                    "daselt-xkb.el"
                    "daselt-dfk.el"
                    "daselt-bind.el"
                    "daselt-dirs.el"
                    "daselt-mode.el"
                    "daselt.el"))
      (let ((full (expand-file-name file daselt-test--fork-dir)))
        (message "  loading %s" file)
        (load full nil t)))))

(defun daselt-test--configure ()
  "Set up daselt options so the mode can start without prompts."
  ;; Point both copies of the variable at the requested configs dir.
  (setq daselt-test--configs-dir
        (expand-file-name daselt-test--configs-dir))
  (setq daselt-mode-pkg-configs-directory daselt-test--configs-dir)
  (setq daselt-dirs-pkg-configs-directory daselt-test--configs-dir)
  ;; Disable features that need an X server or external tools.
  (setq daselt-mode-redaselt nil)
  (setq daselt-mode-undaselt nil)
  ;; Point at the Daselt xkb file from the d-xkb checkout.
  (setq daselt-xkb-file
        (or (getenv "DASELT_XKB_FILE")
            "/home/alex/proj/d-ext/daselt/d-xkb/dxkb"))
  ;; Disable tutorial / prompts.
  (setq daselt-mode-show-tutorial nil)
  ;; Pick a layout ahead of time so the completing-read is skipped.
  (setq daselt-xkb-layout 'daselt-xkb-main-layout)
  (setq daselt-dfk-keyboard-layout-type "iso")
  ;; Disable the cache so we measure the full recursion every time.
  (setq daselt-cache-enabled nil)
  ;; Avoid spawning an external shell process.
  (setq daselt-mode-global-udevmon nil))

(defun daselt-test-run (configs-dir)
  "Load daselt from the fork, point it at CONFIGS-DIR, start the mode.
Prints timing and a small smoke-test report."
  (setq daselt-test--configs-dir configs-dir)
  (message "=== daselt EIEIO test init ===")
  (message "fork-dir: %s" daselt-test--fork-dir)
  (message "configs-dir: %s" (expand-file-name configs-dir))
  (let ((load-start (current-time)))
    (daselt-test--load-source)
    (let ((load-end (current-time)))
      (message "source load time: %.3fs"
               (float-time (time-subtract load-end load-start))))
    (daselt-test--configure)
    (message "enabling daselt-mode ...")
    (condition-case err
        (let ((mode-start (current-time)))
          (daselt-mode 1)
          (let ((mode-end (current-time)))
            (setq daselt-test--mode-enabled-time mode-end)
            (message "daselt-mode enabled in %.3fs"
                     (float-time (time-subtract mode-end mode-start)))
            (message "daselt-mode is %S" daselt-mode)
            ;; Smoke test: a few global daselt variables should be non-nil.
            (message "daselt-dfk-layout: %S" (and (boundp 'daselt-dfk-layout)
                                                  daselt-dfk-layout))
            (message "daselt-bind-boundaries: %S" (and (boundp 'daselt-bind-boundaries)
                                                       (length daselt-bind-boundaries)))
            (message "SMOKE-TEST: OK")))
      (error
       (message "DASELT-MODE ERROR: %S" err)
       (message "BACKTRACE:")
       (message "%s" (with-output-to-string (backtrace)))))))

(provide 'daselt-test-minimal-init)
;;; minimal-init.el ends here
