;;; benchmark-load.el --- Measure daselt-mode startup times -*- lexical-binding: t; -*-

;; Measures how long `daselt-mode' takes to start from the
;; persistent configuration object, compared with a full import
;; (first-run) path.  Usage:
;;
;;   emacs --batch -Q -l test/benchmark-load.el -f daselt-bench-run

(require 'cl-lib)

(defvar daselt-bench--fork-dir
  (or (getenv "DASELT_FORK_DIR")
      (file-name-directory (directory-file-name
                            (file-name-directory (or load-file-name
                                                     buffer-file-name
                                                     ".")))))
  "Directory holding the daselt-*.el source files.")

(defvar daselt-bench--iterations 3
  "Number of timing iterations per start path.")

(defun daselt-bench--load-source-once ()
  "Load the daselt source files from the fork directory."
  (let ((default-directory daselt-bench--fork-dir))
    (push default-directory load-path)
    (dolist (file '("daselt-eieio.el" "daselt-base.el"
                    "daselt-coords.el" "daselt-xkb.el" "daselt-dfk.el"
                    "daselt-bind.el" "daselt-configuration.el"
                    "daselt-mode.el" "daselt.el"))
      (load (expand-file-name file daselt-bench--fork-dir) nil t))))

(defun daselt-bench--measure-mode-startup ()
  "Return the seconds `daselt-mode' took to start from the configuration."
  (let ((daselt-mode-pkg-configs-directory
         (expand-file-name "mode-configs" daselt-bench--fork-dir))
        (daselt-mode-redaselt nil)
        (daselt-mode-undaselt nil)
        (daselt-mode-show-tutorial nil)
        (daselt-mode-globalize-daselt-mode-map nil)
        (daselt-mode-global-udevmon nil)
        (daselt-xkb-file
         (or (getenv "DASELT_XKB_FILE")
             "/home/alex/proj/d-ext/daselt/d-xkb/dxkb"))
        (daselt-xkb-layout 'daselt-xkb-main-layout)
        (daselt-dfk-keyboard-layout-type "iso")
        (daselt-configuration-file
         (expand-file-name "tmp/daselt-configuration-bench.el"
                           daselt-bench--fork-dir)))
    (let ((start (current-time)))
      (daselt-mode 1)
      (float-time (time-subtract (current-time) start)))))

(defun daselt-bench-run ()
  "Run the startup benchmarks and print the results."
  (daselt-bench--load-source-once)
  (message "First run: importing the configuration (full path)")
  (delete-file (expand-file-name "tmp/daselt-configuration-bench.el"
                                 daselt-bench--fork-dir)
               t)
  (let* ((times nil)
         (import-times
          (progn
            (dotimes (_ daselt-bench--iterations)
              (daselt-mode -1)
              (delete-file (expand-file-name "tmp/daselt-configuration-bench.el"
                                             daselt-bench--fork-dir)
                           t)
              (push (daselt-bench--measure-mode-startup) times))
            times)))
    (message "Full start (import):   %.2fs mean over %d runs"
             (/ (apply #'+ import-times) (length import-times))
             (length import-times)))
  (let* ((times nil)
         (fast-times
          (progn
            (dotimes (_ daselt-bench--iterations)
              (daselt-mode -1)
              (push (daselt-bench--measure-mode-startup) times))
            times)))
    (message "Fast start (config):   %.2fs mean over %d runs"
             (/ (apply #'+ fast-times) (length fast-times))
             (length fast-times))))

(provide 'daselt-benchmark-load)
;;; benchmark-load.el ends here
