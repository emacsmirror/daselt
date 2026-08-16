;;; benchmark-load.el --- Compare load-times of .dbl vs .deio configs -*- lexical-binding: t; -*-

(require 'cl-lib)

(defvar daselt-bench--fork-dir
  (or (getenv "DASELT_FORK_DIR")
      (file-name-directory (directory-file-name
                            (file-name-directory (or load-file-name
                                                     buffer-file-name
                                                     ".")))))
  "Fork directory holding the daselt-*.el source files.")

(defvar daselt-bench--iterations 3
  "Number of timing iterations per config dir.")

(defun daselt-bench--load-source-once ()
  "Load the daselt source files from the fork directory."
  (let ((default-directory daselt-bench--fork-dir))
    (push default-directory load-path)
    (dolist (file '("daselt-eieio.el" "daselt-base.el" "daselt-cache.el"
                    "daselt-coords.el" "daselt-xkb.el" "daselt-dfk.el"
                    "daselt-bind.el" "daselt-dirs.el" "daselt-mode.el" "daselt.el"))
      (load (expand-file-name file daselt-bench--fork-dir) nil t))))

(defun daselt-bench--measure-mode-startup (configs-dir)
  "Return the seconds daselt-mode took to start against CONFIGS-DIR."
  (let ((daselt-mode-pkg-configs-directory configs-dir)
        (daselt-dirs-pkg-configs-directory configs-dir)
        (daselt-mode-redaselt nil)
        (daselt-mode-undaselt nil)
        (daselt-mode-show-tutorial nil)
        (daselt-cache-enabled nil)
        (daselt-mode-globalize-daselt-mode-map nil)
        (daselt-mode-global-udevmon nil)
        (daselt-xkb-file
         (or (getenv "DASELT_XKB_FILE")
             "/home/alex/proj/d-ext/daselt/d-xkb/dxkb"))
        (daselt-xkb-layout 'daselt-xkb-main-layout)
        (daselt-dfk-keyboard-layout-type "iso"))
    (let ((start (current-time)))
      (condition-case err
          (progn
            (daselt-mode 1)
            (let ((elapsed (float-time (time-subtract (current-time) start))))
              (condition-case nil (daselt-mode -1) (error nil))
              elapsed))
        (error
         (message "  ERROR during startup: %S" err)
         nil)))))

(defun daselt-bench--stats (times)
  "Return (min median mean max) for the list of float TIMES."
  (let* ((sorted (sort (copy-sequence times) (lambda (a b) (< a b))))
         (n (length sorted))
         (median (if (cl-oddp n)
                     (nth (/ n 2) sorted)
                   (/ (+ (nth (/ n 2) sorted)
                         (nth (- (/ n 2) 1) sorted))
                      2.0)))
         (mean (/ (apply (function +) sorted) n 1.0)))
    (list (car sorted) median mean (car (last sorted)))))

(defun daselt-bench-run (old-dir new-dir iterations)
  "Run a benchmark comparing OLD-DIR (.dbl/.dcl) and NEW-DIR (.deio/.dclo)."
  (message "=== daselt load-time benchmark ===")
  (message "fork-dir: %s" daselt-bench--fork-dir)
  (message "old dir: %s" (expand-file-name old-dir))
  (message "new dir: %s" (expand-file-name new-dir))
  (message "iterations: %d" iterations)
  (let ((load-start (current-time)))
    (daselt-bench--load-source-once)
    (message "one-time source load: %.3fs"
             (float-time (time-subtract (current-time) load-start))))
  (let (old-times new-times)
    (message "\n--- old format (.dbl/.dcl) ---")
    (dotimes (i iterations)
      (let ((t1 (daselt-bench--measure-mode-startup old-dir)))
        (when t1 (push t1 old-times))
        (message "  iter %d: %.3fs" (+ i 1) (or t1 -1.0))))
    (message "\n--- new format (.deio/.dclo) ---")
    (dotimes (i iterations)
      (let ((t1 (daselt-bench--measure-mode-startup new-dir)))
        (when t1 (push t1 new-times))
        (message "  iter %d: %.3fs" (+ i 1) (or t1 -1.0))))
    (let* ((old-stats (daselt-bench--stats (nreverse old-times)))
           (new-stats (daselt-bench--stats (nreverse new-times)))
           (old-med (car (cdr old-stats)))
           (new-med (car (cdr new-stats)))
           (delta (- new-med old-med))
           (pct (if (> old-med 0) (* 100.0 (/ delta old-med)) 0.0)))
      (message "\n=== summary (%d iterations each) ===" iterations)
      (message "                     min      median   mean     max")
      (message "  old  (.dbl/.dcl):  %.3fs   %.3fs   %.3fs   %.3fs"
               (car old-stats) (car (cdr old-stats)) (car (cdr (cdr old-stats))) (car (cdr (cdr (cdr old-stats)))))
      (message "  new  (.deio/.dclo): %.3fs   %.3fs   %.3fs   %.3fs"
               (car new-stats) (car (cdr new-stats)) (car (cdr (cdr new-stats))) (car (cdr (cdr (cdr new-stats)))))
      (message "  median delta: %+.3fs (%+.1f%%)" delta pct))))

(provide 'daselt-bench-load)
;;; benchmark-load.el ends here
