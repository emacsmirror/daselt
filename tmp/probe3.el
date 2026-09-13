;;; probe3.el --- Verify manual after-load-alist entries run exactly once -*- lexical-binding: t; -*-

(defvar probe--ran 0)

(defun probe--defer (feat thunk)
  "Store THUNK for FEAT in `after-load-alist' without wrapping."
  (if (featurep feat)
      (funcall thunk)
    (let ((bucket (assq feat after-load-alist)))
      (unless bucket
        (setq bucket (list feat))
        (push bucket after-load-alist))
      (nconc bucket (list thunk))
      thunk)))

(let ((feat 'probe-manual-feature))
  (setq features (delq feat features))
  (setq after-load-alist nil)
  (probe--defer feat (lambda () (cl-incf probe--ran)))
  (when (/= probe--ran 0) (error "PROBE-FAIL: ran before provide"))
  ;; Provide directly (no load).
  (provide feat)
  (unless (= probe--ran 1) (error "PROBE-FAIL: provide path ran %s times" probe--ran))
  (when (assq feat after-load-alist) (error "PROBE-FAIL: bucket survived provide")))

;; Now the load path: file that provides the feature.
(let* ((feat 'probe-load-feature)
       (dir (make-temp-file "probe-lib" :dir))
       (file (expand-file-name "probe-load-feature.el" dir)))
  (setq probe--ran 0)
  (setq features (delq feat features))
  (setq after-load-alist nil)
  (with-temp-file file (insert "(provide 'probe-load-feature)\n"))
  (unwind-protect
      (progn
        (probe--defer feat (lambda () (cl-incf probe--ran)))
        ;; Also register a C-path entry alongside ours, to test coexistence.
        (eval-after-load feat (lambda () (cl-incf probe--ran)))
        (let ((load-path (cons dir load-path)))
          (require 'probe-load-feature nil t))
        (unless (= probe--ran 2) (error "PROBE-FAIL: load path ran %s times (want 2)" probe--ran)))
    (delete-directory dir 'recursive)))

;; Identity removal leaves siblings intact (mix of our entries and C ones).
(let* ((feat 'probe-mix-feature)
       (ours-ran 0)
       (c-ran 0)
       (ours (lambda () (cl-incf ours-ran))))
  (setq features (delq feat features))
  (setq after-load-alist nil)
  (probe--defer feat ours)
  (probe--defer feat (lambda () (cl-incf ours-ran)))
  (eval-after-load feat (lambda () (cl-incf c-ran)))
  (let ((bucket (assq feat after-load-alist)))
    (setcdr bucket (delq ours (cdr bucket)))
    (unless (= (length (cdr bucket)) 2)
      (error "PROBE-FAIL: delq damaged bucket: %S" bucket))
    (provide feat)
    (unless (= ours-ran 1) (error "PROBE-FAIL: ours ran %s times (want 1)" ours-ran))
    (unless (= c-ran 1) (error "PROBE-FAIL: C entry ran %s times (want 1)" c-ran))))

(message "PROBE-OK"))

;;; probe3.el ends here
