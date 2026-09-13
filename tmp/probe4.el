;;; probe4.el --- Validate final defer/teardown design -*- lexical-binding: t; -*-

(defvar probe--gen 0)
(defvar probe--registry nil)

(defun probe--register (feature fun)
  "Register tracked, self-removing, generation-gated FUN for FEATURE."
  (if (and (symbolp feature) (featurep feature))
      (progn (funcall fun) nil)
    (let* ((gen probe--gen)
           (handle (cons t nil))           ; (ARMED . THUNK)
           (thunk (lambda ()
                    (when (and (car handle)
                               (= probe--gen gen))
                      (setcar handle nil)   ; run at most once, ever
                      (let ((bucket (assq feature after-load-alist)))
                        (when bucket
                          (setcdr bucket (delq (cdr handle) (cdr bucket)))
                          (unless (cdr bucket)
                            (setq after-load-alist
                                  (delq bucket after-load-alist)))))
                      (funcall fun)))))
      (setcdr handle thunk)
      (if (symbolp feature)
          (let ((bucket (assq feature after-load-alist)))
            (unless bucket
              (setq bucket (list feature))
              (push bucket after-load-alist))
            (nconc bucket (list thunk)))
        ;; Non-symbol conditions go through the C primitive; gate covers them.
        (eval-after-load feature thunk))
      (push (cons feature handle) probe--registry)
      thunk)))

(defun probe--teardown ()
  (dolist (entry probe--registry)
    (let* ((feature (car entry))
           (handle (cdr entry))
           (thunk (cdr handle)))
      (setcar handle nil)                  ; disarm no matter what
      (when (symbolp feature)
        (let ((bucket (assq feature after-load-alist)))
          (when bucket
            (setcdr bucket (delq thunk (cdr bucket)))
            (unless (cdr bucket)
              (setq after-load-alist (delq bucket after-load-alist))))))))
  (setq probe--registry nil)
  (cl-incf probe--gen))

(defun probe--fresh-feature (sym)
  (setq features (delq sym features))
  sym)

;; T1: provide path — runs once, cleans own bucket entry.
(let ((feat (probe--fresh-feature 'probe-t1))
      (ran 0))
  (setq after-load-alist nil probe--registry nil probe--gen 0)
  (probe--register feat (lambda () (cl-incf ran)))
  (when (/= ran 0) (error "T1-FAIL: ran early"))
  (provide feat)
  (unless (= ran 1) (error "T1-FAIL: ran %s times on provide" ran))
  (when (assq feat after-load-alist) (error "T1-FAIL: bucket survived")))

;; T2: load path — runs exactly once even though provide and
;; do-after-load-evaluation may both traverse the bucket.
(let* ((feat (probe--fresh-feature 'probe-t2))
       (dir (make-temp-file "probe-lib" :dir))
       (ran 0))
  (setq after-load-alist nil probe--registry nil)
  (with-temp-file (expand-file-name "probe-t2.el" dir)
    (insert "(provide 'probe-t2)\n"))
  (unwind-protect
      (progn
        (probe--register feat (lambda () (cl-incf ran)))
        (let ((load-path (cons dir load-path)))
          (require 'probe-t2 nil t))
        (unless (= ran 1) (error "T2-FAIL: ran %s times on load (want 1)" ran)))
    (delete-directory dir 'recursive)))

;; T3: teardown removes only our entries; user/C entries survive and fire.
;; C-registered forms need the load machinery, so fire via `require'.
(let* ((feat (probe--fresh-feature 'probe-t3))
       (dir (make-temp-file "probe-lib" :dir))
       (ours 0) (user 0))
  (setq after-load-alist nil probe--registry nil probe--gen 0)
  (with-temp-file (expand-file-name "probe-t3.el" dir)
    (insert "(provide 'probe-t3)\n"))
  (probe--register feat (lambda () (cl-incf ours)))
  (eval-after-load feat (lambda () (cl-incf user)))
  (probe--teardown)
  (when (/= ours 0) (error "T3-FAIL: ours ran at teardown"))
  (let ((load-path (cons dir load-path)))
    (require 'probe-t3 nil t))
  (delete-directory dir 'recursive)
  (unless (= ours 0) (error "T3-FAIL: ours ran after teardown"))
  (unless (= user 1) (error "T3-FAIL: user entry lost (%s runs)" user)))

;; T4: leaked entry (lost bookkeeping) is disabled by the generation gate.
(let ((feat (probe--fresh-feature 'probe-t4))
      (ran 0))
  (setq after-load-alist nil probe--registry nil probe--gen 0)
  (probe--register feat (lambda () (cl-incf ran)))
  (setq probe--registry nil)               ; simulate lost bookkeeping
  (probe--teardown)                        ; can only bump the generation
  (provide feat)
  (unless (= ran 0) (error "T4-FAIL: leaked entry ran")))

;; T5: entry whose body merely mentions "daselt" but was NOT registered
;; by us is never touched (the old disassembly approach deleted these).
(let* ((feat (probe--fresh-feature 'probe-t5))
       (dir (make-temp-file "probe-lib" :dir))
       (ran nil))
  (setq after-load-alist nil probe--registry nil probe--gen 0)
  (with-temp-file (expand-file-name "probe-t5.el" dir)
    (insert "(provide 'probe-t5)\n"))
  (with-eval-after-load feat (setq ran 'daselt-user-value))
  (probe--teardown)
  (let ((load-path (cons dir load-path)))
    (require 'probe-t5 nil t))
  (delete-directory dir 'recursive)
  (unless (eq ran 'daselt-user-value) (error "T5-FAIL: user form clobbered")))

;; T6: already-loaded feature runs immediately, registers nothing.
(let ((feat (probe--fresh-feature 'probe-t6))
      (ran 0))
  (setq after-load-alist nil probe--registry nil)
  (provide feat)
  (probe--register feat (lambda () (cl-incf ran)))
  (unless (= ran 1) (error "T6-FAIL: did not run immediately"))
  (when probe--registry (error "T6-FAIL: registered for loaded feature")))

(message "PROBE-OK")

;;; probe4.el ends here
