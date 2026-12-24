;;; omnidiff-bench.el --- Deterministic benchmark suite for omnidiff -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz | GPL-3.0-or-later

;;; Commentary:
;; Frozen end-to-end performance benchmark suite covering the six primary
;; user workflows of `omnidiff.el'.  Runs 5 iterations per metric, verifies
;; work-done invariants and error counts on every iteration, and prints
;; median, min..max range, GC count, and GC pause duration.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'text-property-search)
(require 'omnidiff)
(require 'omnidiff-inspect)
(require 'omnidiff-image)
(require 'omnidiff-container)

(defvar native-comp-enable-subr-trampolines)
(defconst omnidiff-bench--pkg-dir
  (let ((this (or load-file-name buffer-file-name)))
    (if this
        (file-name-directory (directory-file-name (file-name-directory (file-truename this))))
      default-directory))
  "Root directory of the `omnidiff.el' repository.")

(defun omnidiff-bench--median (xs)
  "Return numeric median of non-empty number list XS."
  (let* ((sorted (sort (copy-sequence xs) #'<))
         (n (length sorted))
         (mid (/ n 2)))
    (if (= (mod n 2) 1)
        (nth mid sorted)
      (* 0.5 (+ (nth (1- mid) sorted) (nth mid sorted))))))

(defun omnidiff-bench--count-headers (buf)
  "Count rendered `omnidiff-file-header' regions in BUF."
  (with-current-buffer buf
    (save-excursion
      (goto-char (point-min))
      (let ((n 0))
        (while (text-property-search-forward 'omnidiff-file-header)
          (setq n (1+ n)))
        n))))

(defun omnidiff-bench--has-face-in-region-p (buf beg end target-faces)
  "Return non-nil when BUF has any face from TARGET-FACES in [BEG, END)."
  (with-current-buffer buf
    (let ((pos (max (point-min) beg))
          (lim (min (point-max) end))
          (found nil))
      (while (and (< pos lim) (not found))
        (let ((f (get-text-property pos 'face)))
          (when (if (listp f)
                    (cl-some (lambda (x) (memq x target-faces)) f)
                  (memq f target-faces))
            (setq found t)))
        (setq pos (next-single-property-change pos 'face nil lim)))
      found)))

(defun omnidiff-bench--wait-until (pred &optional timeout-sec)
  "Wait until zero-arg PRED returns non-nil within TIMEOUT-SEC."
  (let ((deadline (+ (float-time) (or timeout-sec 30.0)))
        (res (funcall pred)))
    (while (and (null res) (< (float-time) deadline))
      (accept-process-output nil 0.002)
      (setq res (funcall pred)))
    res))

(defun omnidiff-bench--clear-runtime-caches ()
  "Clear any optional diff caches when measuring cold runs."
  (when (fboundp 'omnidiff-engine-clear-cache)
    (funcall 'omnidiff-engine-clear-cache)))

(defun omnidiff-bench--measure (name samples setup-fn run-fn)
  "Run RUN-FN SAMPLES times, returning metric plist for NAME.
SETUP-FN runs untimed before each sample; RUN-FN returns `(WORK . ERR)'."
  (let (times (total-gcs 0) (total-gc-ms 0.0) (total-work 0) (total-err 0))
    (dotimes (idx samples)
      (when setup-fn (funcall setup-fn idx))
      (garbage-collect)
      (let* ((gc0 gcs-done)
             (gct0 gc-elapsed)
             (t0 (float-time))
             (out (condition-case err
                      (funcall run-fn idx)
                    (error (princ (format "  [ERROR in %s sample %d]: %S\n" name idx err))
                           '(0 . 1))))
             (dt (* 1000.0 (- (float-time) t0)))
             (dgc (- gcs-done gc0))
             (dgct (* 1000.0 (- gc-elapsed gct0)))
             (work (or (car-safe out) 0))
             (errs (or (cdr-safe out) 0)))
        (when (<= work 0) (setq errs (1+ errs)))
        (push dt times)
        (cl-incf total-gcs dgc)
        (cl-incf total-gc-ms dgct)
        (cl-incf total-work work)
        (cl-incf total-err errs)))
    (setq times (nreverse times))
    (let ((med (omnidiff-bench--median times))
          (lo (apply #'min times))
          (hi (apply #'max times)))
      (princ (format "%-34s | p50 %9.3f ms | [%8.3f .. %9.3f] | GCs %2d (%5.1f ms) | work %6d | err %d\n"
                     name med lo hi total-gcs total-gc-ms total-work total-err))
      (list :name name :samples samples :median-ms med :min-ms lo :max-ms hi
            :gcs total-gcs :gc-ms total-gc-ms :work total-work :errors total-err))))

(defun omnidiff-bench-run-batch ()
  "Execute the full frozen benchmark suite in batch Emacs."
  (setq native-comp-enable-subr-trampolines nil)
  (let* ((pkg-dir omnidiff-bench--pkg-dir)
         (uptime-str (string-trim (shell-command-to-string "uptime")))
         (root (make-temp-file "omnidiff-bench-suite-" t))
         (results nil))
    (unwind-protect
        (progn
          (princ "================================================================================================================\n")
          (princ (format "OMNIDIFF FROZEN BENCHMARK HARNESS | Emacs %s | cores=%d\n" emacs-version (num-processors)))
          (princ (format "Host load: %s\n" uptime-str))
          (princ "================================================================================================================\n")

          ;; -------------------------------------------------------------------
          ;; Fixture 1: 5 real .el files from omnidiff.el with 1-line EOF edits
          ;; -------------------------------------------------------------------
          (let ((repo-self (expand-file-name "repo-self" root))
                (self-files '("omnidiff-dual.el" "omnidiff-image.el"
                              "omnidiff-engine.el" "omnidiff-git.el"
                              "omnidiff-render.el")))
            (make-directory repo-self t)
            (let ((default-directory repo-self))
              (call-process "git" nil nil nil "init" "-q" "-b" "main")
              (call-process "git" nil nil nil "config" "user.email" "bench@test.local")
              (call-process "git" nil nil nil "config" "user.name" "Bench")
              (dolist (f self-files)
                (copy-file (expand-file-name f pkg-dir) (expand-file-name f repo-self) t))
              (call-process "git" nil nil nil "add" ".")
              (call-process "git" nil nil nil "commit" "-q" "-m" "base")
              (dolist (f self-files)
                (let ((p (expand-file-name f repo-self)))
                  (with-temp-buffer
                    (insert-file-contents p)
                    (goto-char (point-max))
                    (forward-line -12)
                    (insert "(defvar omnidiff-bench--probe-var 1)\n")
                    (write-region (point-min) (point-max) p nil 'silent))))
              (let ((buf (get-buffer-create "*bench-m1*")))
                (set-window-buffer (selected-window) buf)
                ;; Warmup major mode once
                (omnidiff-run buf '("git" "--no-pager" "diff" "--ext-diff") "unstaged" repo-self 'minimal :auto-open nil)
                (omnidiff-bench--wait-until
                 (lambda () (with-current-buffer buf (null omnidiff--active-request))))
                ;; M1a: Cold 5-file diff
                (push (omnidiff-bench--measure
                       "M1a_self5_diff_cold_ms" 5
                       (lambda (idx)
                         (omnidiff-bench--clear-runtime-caches)
                         (let ((p (expand-file-name "omnidiff-render.el" repo-self)))
                           (with-temp-buffer
                             (insert-file-contents p)
                             (goto-char (point-max))
                             (when (search-backward "omnidiff-bench--probe-var" nil t)
                               (delete-region (line-beginning-position) (1+ (line-end-position))))
                             (forward-line -10)
                             (insert (format "(defvar omnidiff-bench--probe-var %d)\n" idx))
                             (write-region (point-min) (point-max) p nil 'silent))))
                       (lambda (idx)
                         (omnidiff-run buf '("git" "--no-pager" "diff" "--ext-diff")
                                       "unstaged" repo-self 'minimal :auto-open nil)
                         (let* ((probe (format "omnidiff-bench--probe-var %d" idx))
                                (ok (omnidiff-bench--wait-until
                                     (lambda ()
                                       (with-current-buffer buf
                                         (and (null omnidiff--active-request)
                                              (= (omnidiff-bench--count-headers buf) 5)
                                              omnidiff--diff
                                              (let ((f0 (car (omnidiff-diff-files omnidiff--diff))))
                                                (and f0 (omnidiff-file-json-diff f0)))
                                              (save-excursion
                                                (goto-char (point-min))
                                                (search-forward probe nil t)))))
                                     20.0))
                                (has-kw (and ok (omnidiff-bench--has-face-in-region-p
                                                 buf (point-min) (with-current-buffer buf (min (point-max) 6000))
                                                 '(font-lock-keyword-face)))))
                           (cons (if (and ok has-kw) 5 0) (if (and ok has-kw) 0 1)))))
                      results)
                ;; M1b: Incremental refresh (1 of 5 files edited, warm session cache)
                (push (omnidiff-bench--measure
                       "M1b_self5_refresh_warm_ms" 5
                       (lambda (idx)
                         (let ((p (expand-file-name "omnidiff-render.el" repo-self)))
                           (with-temp-buffer
                             (insert-file-contents p)
                             (goto-char (point-max))
                             (when (search-backward "omnidiff-bench--probe-var" nil t)
                               (delete-region (line-beginning-position) (1+ (line-end-position))))
                             (forward-line -10)
                             (insert (format "(defvar omnidiff-bench--probe-var %d)\n" (+ 100 idx)))
                             (write-region (point-min) (point-max) p nil 'silent))))
                       (lambda (idx)
                         (omnidiff-run buf '("git" "--no-pager" "diff" "--ext-diff")
                                       "unstaged" repo-self 'minimal :auto-open nil)
                         (let* ((probe (format "omnidiff-bench--probe-var %d" (+ 100 idx)))
                                (ok (omnidiff-bench--wait-until
                                     (lambda ()
                                       (with-current-buffer buf
                                         (and (null omnidiff--active-request)
                                              (= (omnidiff-bench--count-headers buf) 5)
                                              (save-excursion
                                                (goto-char (point-min))
                                                (search-forward probe nil t)))))
                                     20.0))
                                (has-kw (and ok (omnidiff-bench--has-face-in-region-p
                                                 buf (point-min) (with-current-buffer buf (min (point-max) 6000))
                                                 '(font-lock-keyword-face)))))
                           (cons (if (and ok has-kw) 5 0) (if (and ok has-kw) 0 1)))))
                      results)
                (kill-buffer buf))))

          ;; -------------------------------------------------------------------
          ;; Fixture 2: 250-file Python PR show + unfold-all interactive latency
          ;; -------------------------------------------------------------------
          (let ((repo-250 (expand-file-name "repo-250" root)))
            (make-directory (expand-file-name "src" repo-250) t)
            (let ((default-directory repo-250))
              (call-process "git" nil nil nil "init" "-q" "-b" "main")
              (call-process "git" nil nil nil "config" "user.email" "bench@test.local")
              (call-process "git" nil nil nil "config" "user.name" "Bench")
              (dotimes (f 250)
                (with-temp-file (expand-file-name (format "src/service_%03d.py" f) repo-250)
                  (dotimes (i 50)
                    (insert (format "def endpoint_%d_%d(request, session, timeout=%d):\n    data = session.query(request, %d)\n    if data:\n        return data\n    return None\n"
                                    f i i (* i 2))))))
              (call-process "git" nil nil nil "add" ".")
              (call-process "git" nil nil nil "commit" "-q" "-m" "init 250")
              (dotimes (f 250)
                (with-temp-file (expand-file-name (format "src/service_%03d.py" f) repo-250)
                  (dotimes (i 50)
                    (if (= i 45)
                        (insert (format "def endpoint_%d_%d(session, request, timeout=%d):\n    data = session.query_v2(request, %d)\n    if data is not None:\n        return data\n    return None\n"
                                        f i (* i 10) (* i 3)))
                      (insert (format "def endpoint_%d_%d(request, session, timeout=%d):\n    data = session.query(request, %d)\n    if data:\n        return data\n    return None\n"
                                      f i i (* i 2)))))))
              (call-process "git" nil nil nil "commit" "-a" "-q" "-m" "pr 250")
              (let ((buf (get-buffer-create "*bench-m2*")))
                (set-window-buffer (selected-window) buf)
                (push (omnidiff-bench--measure
                       "M2_pr250_interactive_unfold_ms" 5
                       (lambda (_idx)
                         (omnidiff-bench--clear-runtime-caches)
                         (with-current-buffer buf
                           (omnidiff-git-cancel-request)
                           (let ((inhibit-read-only t)) (erase-buffer))))
                       (lambda (_idx)
                         (omnidiff-run buf '("git" "--no-pager" "show" "--ext-diff" "HEAD")
                                       "HEAD" repo-250 'minimal :auto-open nil)
                         ;; Wait until all 250 headers are navigable AND first viewport files have semantic diffs
                         (let ((ready (omnidiff-bench--wait-until
                                       (lambda ()
                                         (and (= (omnidiff-bench--count-headers buf) 250)
                                              (with-current-buffer buf
                                                (and omnidiff--diff
                                                     (let ((files (omnidiff-diff-files omnidiff--diff)))
                                                       (and (>= (length files) 5)
                                                            (omnidiff-file-json-diff (nth 0 files))
                                                            (omnidiff-file-json-diff (nth 2 files))))))))
                                       30.0)))
                           (if (not ready)
                               '(0 . 1)
                             (with-current-buffer buf
                               (goto-char (point-min))
                               (set-window-start (selected-window) (point-min))
                               (omnidiff-toggle-fold-all)
                               (let ((has-py-face (omnidiff-bench--has-face-in-region-p
                                                   buf (point-min) (min (point-max) 5000)
                                                   '(font-lock-keyword-face font-lock-function-name-face)))
                                     (has-code (save-excursion
                                                 (goto-char (point-min))
                                                 (search-forward "query_v2" (min (point-max) 5000) t))))
                                 ;; Cancel any remaining offscreen background workers after interactive target met
                                 (omnidiff-git-cancel-request)
                                 (if (and has-py-face has-code)
                                     '(250 . 0)
                                   '(0 . 1))))))))
                      results)
                (kill-buffer buf))))

          ;; -------------------------------------------------------------------
          ;; Fixture 3: 6,000-line Elisp file with 1-line edit at L5941
          ;; -------------------------------------------------------------------
          (let ((fa (expand-file-name "big6000_a.el" root))
                (fb (expand-file-name "big6000_b.el" root)))
            (with-temp-file fa
              (dotimes (i 1000)
                (insert (format "(defun sample-fn-%04d (alpha beta gamma)\n  \"Docstring for function %d.\"\n  (let ((x (+ alpha (* beta %d))))\n    (if (> x gamma)\n        (- x gamma)\n      (+ x %d))))\n"
                                i i i (* i 2)))))
            (with-temp-file fb
              (insert-file-contents fa)
              (goto-char (point-min))
              (search-forward "(defun sample-fn-0990 (alpha beta gamma)")
              (replace-match "(defun sample-fn-0990 (beta alpha delta)"))
            (let* ((jd (omnidiff-engine-run-pair fa fb 'minimal))
                   (file (omnidiff-git-file-from-json "big6000.el" fa fb "big6000.el" jd nil nil nil nil fa fb)))
              (push (omnidiff-bench--measure
                     "M3_big6000_tail_plan_ms" 5
                     (lambda (_idx) (setf (omnidiff-file-json-render-plan file) nil))
                     (lambda (_idx)
                       (let* ((plan (omnidiff-render--build-json-plan file jd))
                              (hunks (omnidiff-json-render-plan-hunks plan))
                              (rows (and hunks (omnidiff-json-overview-hunk-rows (car hunks))))
                              (has-kw (cl-some
                                       (lambda (row)
                                         (when-let* ((c (omnidiff-json-aligned-row-right row))
                                                     (txt (omnidiff-json-line-cell-text c))
                                                     ((> (length txt) 3)))
                                           (eq (get-text-property 1 'face txt) 'font-lock-keyword-face)))
                                       rows)))
                         (if (and (= (length hunks) 1) has-kw)
                             (cons (length rows) 0)
                           '(0 . 1)))))
                    results)))

          ;; -------------------------------------------------------------------
          ;; Fixture 4: Dual 3,000-line GUI session (1,500 changes) cursor & link-map
          ;; -------------------------------------------------------------------
          (let ((fa (expand-file-name "dual3000_a.el" root))
                (fb (expand-file-name "dual3000_b.el" root))
                (omnidiff-dual-layout 'dual)
                (window-min-width 4))
            (with-temp-file fa
              (dotimes (i 3000)
                (insert (format "(defun fn-%04d (a b c) (+ a (* b %d) c))\n" i i))))
            (with-temp-file fb
              (dotimes (i 3000)
                (if (= (mod i 2) 0)
                    (insert (format "(defun fn-%04d (b a c) (* a (+ b %d) c))\n" i (* i 2)))
                  (insert (format "(defun fn-%04d (a b c) (+ a (* b %d) c))\n" i i)))))
            (let* ((jd (omnidiff-engine-run-pair fa fb 'minimal))
                   (last-svg nil))
              (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
                        ((symbol-function 'image-type-available-p) (lambda (_) t))
                        ((symbol-function 'define-fringe-bitmap) (lambda (&rest _) nil))
                        ((symbol-function 'fringe-bitmap-p) (lambda (_) t))
                        ((symbol-function 'window-body-width)
                         (let ((orig (symbol-function 'window-body-width)))
                           (lambda (&optional w px) (if px (* 8 (funcall orig w)) (funcall orig w)))))
                        ((symbol-function 'window-body-height)
                         (let ((orig (symbol-function 'window-body-height)))
                           (lambda (&optional w px) (if px (* 16 (funcall orig w)) (funcall orig w)))))
                        ((symbol-function 'window-body-pixel-edges) (lambda (&optional _) '(0 16 400 400)))
                        ((symbol-function 'frame-char-width) (lambda (&optional _) 8))
                        ((symbol-function 'frame-char-height) (lambda (&optional _) 16))
                        ((symbol-function 'create-image)
                         (lambda (data type &rest _) (setq last-svg data) (list 'image :type type :data data))))
                (setq omnidiff-dual--fringe-bitmap-defined t)
                (let* ((s (omnidiff-dual-open :before-path fa :after-path fb :json-diff jd :preset 'minimal))
                       (ab (omnidiff-dual-session-after-buf s)))
                  (unless (window-live-p (omnidiff-dual--session-bridge-win s))
                    (delete-other-windows)
                    (let* ((w1 (selected-window))
                           (w2 (split-window w1 30 'right))
                           (w3 (split-window w2 8 'right))
                           (bbuf (get-buffer-create " *bench-bridge*")))
                      (with-current-buffer bbuf (setq-local omnidiff-dual--session s))
                      (set-window-buffer w1 (omnidiff-dual-session-before-buf s))
                      (set-window-buffer w2 bbuf)
                      (set-window-buffer w3 ab)
                      (setf (omnidiff-dual--pane-win (omnidiff-dual--session-before-pane s)) w1
                            (omnidiff-dual--session-bridge-win s) w2
                            (omnidiff-dual--session-bridge-buf s) bbuf
                            (omnidiff-dual--pane-win (omnidiff-dual--session-after-pane s)) w3)))
                  (setf (omnidiff-dual--session-link-blocks s) (omnidiff-dual--build-link-blocks s))
                  (omnidiff-dual--update-link-map s t)
                  (push (omnidiff-bench--measure
                         "M4_dual3000_cursor100_ms" 5
                         (lambda (_idx)
                           (with-current-buffer ab
                             (goto-char (point-max))
                             (forward-line -120)
                             (set-window-start (omnidiff-dual--side-win s 'after) (point))
                             (set-window-point (omnidiff-dual--side-win s 'after) (point))
                             (omnidiff-dual--update-link-map s t)))
                         (lambda (_idx)
                           (with-current-buffer ab
                             (let ((awin (omnidiff-dual--side-win s 'after)))
                               (dotimes (_ 100)
                                 (forward-line 1)
                                 (when (eobp) (forward-line -100))
                                 (set-window-point awin (point))
                                 (omnidiff-dual--sync-focus-and-counterpart s nil nil)
                                 (omnidiff-dual--update-link-map s nil))))
                           (if (and (> (omnidiff-dual--session-stop-index s) 0)
                                    (stringp last-svg) (> (length last-svg) 60))
                               '(100 . 0)
                             '(0 . 1))))
                        results)
                  (omnidiff-dual-close s t)
                  (delete-other-windows)))))

          ;; -------------------------------------------------------------------
          ;; Fixture 5: Image Diff 1600x1000 spotlight-sbs & 60-step swipe drag
          ;; -------------------------------------------------------------------
          (let ((src1 (expand-file-name "docs/images/dual-semantic-viewer.png" pkg-dir))
                (src2 (expand-file-name "docs/images/dual-inspect.png" pkg-dir))
                (sbs1 (expand-file-name "sbs1.png" root))
                (sbs2 (expand-file-name "sbs2.png" root))
                (mbin (car (omnidiff-image--magick-convert-command))))
            (when (and mbin (file-exists-p src1) (file-exists-p src2))
              (call-process mbin nil nil nil src1 "-resize" "1600x1000!" sbs1)
              (call-process mbin nil nil nil src2 "-resize" "1600x1000!" sbs2)
              (let* ((jd2 (omnidiff-engine-run-pair sbs1 sbs2 'minimal))
                     (pic2 (omnidiff-json-diff-picture jd2))
                     (f2 (omnidiff-image-make-file-from-paths sbs1 sbs2 pic2 "sbs.png"))
                     (buf (get-buffer-create "*bench-m5*")))
                (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
                          ((symbol-function 'omnidiff-image--display-graphic-p) (lambda () t))
                          ((symbol-function 'image-type-available-p) (lambda (_) t))
                          ((symbol-function 'create-image)
                           (lambda (data type &rest _) (list 'image :type type :bytes (length data)))))
                  (with-current-buffer buf
                    (omnidiff-mode)
                    (set-window-buffer (selected-window) buf)
                    (let ((inhibit-read-only t))
                      (erase-buffer)
                      (omnidiff-image-begin-render)
                      (omnidiff-image-insert-body f2 pic2 t))
                    (goto-char (point-min))
                    (let ((ov2 (omnidiff-image-card-ov-at (point-min)))
                          (st2 (omnidiff-image--state-for f2)))
                      ;; M5a: 1600x1000 spotlight-sbs
                      (push (omnidiff-bench--measure
                             "M5a_image_spotlight_1600x1000_ms" 5
                             (lambda (_idx)
                               (clrhash omnidiff-image--magick-cache)
                               (clrhash omnidiff-image--slot-descs)
                               (setf (omnidiff-image--state-mode st2) 'diff
                                     (omnidiff-image--state-diff-style st2) 'spotlight-sbs))
                             (lambda (_idx)
                               (omnidiff-image--rerender-card ov2 t)
                               (while omnidiff-image--workers
                                 (accept-process-output nil 0.002))
                               (let ((txt (buffer-substring-no-properties (overlay-start ov2) (overlay-end ov2))))
                                 (if (and (string-search "spotlight 2-up" txt)
                                          (not (string-search "computing" txt)))
                                     '(1600000 . 0)
                                   '(0 . 1)))))
                            results)
                      ;; M5b: 60-step swipe curtain adjustment
                      (setf (omnidiff-image--state-mode st2) 'swipe
                            (omnidiff-image--state-swipe st2) 0.10)
                      (omnidiff-image--rerender-card ov2 t)
                      (push (omnidiff-bench--measure
                             "M5b_image_swipe60_ms" 5
                             (lambda (_idx)
                               (goto-char (overlay-start ov2))
                               (setf (omnidiff-image--state-swipe st2) 0.02))
                             (lambda (_idx)
                               (dotimes (_ 60)
                                 (omnidiff-image-adjust-increase t))
                               (let ((txt (buffer-substring-no-properties (overlay-start ov2) (overlay-end ov2))))
                                 (if (string-search "2:swipe 62%" txt)
                                     '(60 . 0)
                                   '(0 . 1)))))
                            results))))
                (kill-buffer buf))))

          ;; -------------------------------------------------------------------
          ;; Fixture 6: ZIP Archive single-member drilldown into Dual
          ;; -------------------------------------------------------------------
          (let ((z1 (expand-file-name "a.zip" root))
                (z2 (expand-file-name "b.zip" root)))
            (call-process "python3" nil nil nil "-c"
                          (format "import zipfile\nfor p,v in [(%S,'old'),(%S,'new')]:\n with zipfile.ZipFile(p,'w') as z:\n  for i in range(30): z.writestr(f'pkg/m_{i}.py', f'def f_{i}():\\n    return \"{v}_{i}\"\\n'*25)\n"
                                  z1 z2))
            (let* ((jd-z (omnidiff-engine-run-pair z1 z2 'minimal))
                   (zf (omnidiff-git-file-from-json "pkg.zip" z1 z2 "pkg.zip" jd-z nil nil nil nil z1 z2)))
              (push (omnidiff-bench--measure
                     "M6_archive_drilldown_ms" 5
                     (lambda (_idx) (omnidiff-bench--clear-runtime-caches))
                     (lambda (_idx)
                       (let* ((s (omnidiff--drilldown-archive-member zf "pkg/m_15.py" root nil))
                              (ab (and s (omnidiff-dual-session-after-buf s)))
                              (stops (and s (omnidiff-dual--session-stops s)))
                              (ok (and (buffer-live-p ab)
                                       (> (length stops) 0)
                                       (with-current-buffer ab
                                         (save-excursion
                                           (goto-char (point-min))
                                           (search-forward "new_15" nil t))))))
                         (when s (omnidiff-dual-close s t))
                         (if ok (cons (length stops) 0) '(0 . 1)))))
                    results)))

          (setq results (nreverse results))
          (let ((tot-err (cl-loop for r in results sum (plist-get r :errors)))
                (summary (make-hash-table :test #'equal)))
            (dolist (r results)
              (puthash (plist-get r :name) (plist-get r :median-ms) summary))
            (princ "----------------------------------------------------------------------------------------------------------------\n")
            (princ (format "BENCH_JSON: %s\n" (json-serialize summary)))
            (when (> tot-err 0)
              (error "Benchmark suite failed with %d errors" tot-err))))
      (ignore-errors (delete-directory root t)))))

(provide 'omnidiff-bench)
;;; omnidiff-bench.el ends here
