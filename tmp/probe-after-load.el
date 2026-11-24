;;; probe-after-load.el --- Verify identity semantics of after-load-alist -*- lexical-binding: t; -*-

;; 1. A thunk passed to `eval-after-load' for an unloaded feature is
;;    stored in `after-load-alist' as the *exact same object* (eq).
;; 2. After the feature is provided (via `load'), the thunk has run and
;;    the bucket was removed by Emacs itself.
;; 3. `delq' with the exact object removes it without touching siblings.

(defvar probe--ran 0)
(defvar probe--user-ran 0)

(let* ((feat 'probe-fake-feature)
       (thunk (lambda () (cl-incf probe--ran)))
       (user-thunk (lambda () (cl-incf probe--user-ran))))
  (setq features (delq feat features))
  (setq after-load-alist nil)
  ;; Register both through the *function* `eval-after-load'.
  (eval-after-load feat thunk)
  (eval-after-load feat user-thunk)
  (let ((bucket (assq feat after-load-alist)))
    (unless bucket (error "PROBE-FAIL: no bucket"))
    (unless (memq thunk (cdr bucket))
      (error "PROBE-FAIL: exact object not stored"))
    ;; Identity removal: remove only daselt's thunk.
    (setcdr bucket (delq thunk (cdr bucket)))
    (unless (memq user-thunk (cdr bucket))
      (error "PROBE-FAIL: sibling entry damaged"))
    (when (memq thunk (cdr bucket))
      (error "PROBE-FAIL: delq failed")))
  ;; Re-add and let the feature load: entries must run + be cleaned up.
  (eval-after-load feat thunk)
  (let ((dir (make-temp-file "probe-lib" :dir))
        (file nil))
    (setq file (expand-file-name "probe-fake-feature.el" dir))
    (with-temp-file file (insert "(provide 'probe-fake-feature)\n"))
    (let ((load-path (cons dir load-path)))
      (require 'probe-fake-feature nil t))
    (delete-directory dir 'recursive))
  (unless (= probe--ran 1) (error "PROBE-FAIL: thunk did not run exactly once: %s" probe--ran))
  (when (assq feat after-load-alist)
    (error "PROBE-FAIL: bucket not consumed by Emacs"))
  ;; 4. String (library-name) condition: check where the entry lands.
  (setq features (delq 'probe-strfeat features))
  (let ((sthunk (lambda () (cl-incf probe--ran)))
        (bucket-key nil))
    (eval-after-load "probe-strfeat" sthunk)
    (setq bucket-key (car (cl-find-if (lambda (b) (memq sthunk (cdr b)))
                                      after-load-alist)))
    (message "PROBE-INFO: string cond stored under key: %S" bucket-key))
  (message "PROBE-OK"))

;;; probe-after-load.el ends here
