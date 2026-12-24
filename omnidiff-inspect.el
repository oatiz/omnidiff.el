;;; omnidiff-inspect.el --- Read-only token comparisons for Dual -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz
;; License: GPL-3.0-or-later

;;; Commentary:
;; Load only on explicit token navigation or inspection.  Hunk identity is
;; local to one diff.  Inferred context pairs and repeated substitutions
;; are presentation hints, never change stops, edit plans or symbol IDs.

;;; Code:

(require 'cl-lib)
(require 'omnidiff-dual)
(require 'omnidiff-syntax)

(defvar-local omnidiff-inspect--session nil)
(defvar-local omnidiff-inspect--side nil)
(defvar-local omnidiff-inspect--current nil)
(defvar-local omnidiff-inspect--skip nil)
(defvar-local omnidiff-inspect--expanded nil)
(defvar-local omnidiff-inspect--anchor-buf nil)
(defvar-local omnidiff-inspect--anchor-pos nil)

(defun omnidiff-inspect--buffer ()
  "Return active `*OmniDiff Inspect*' buffer for current buffer or session."
  (cond ((derived-mode-p 'omnidiff-inspect-mode) (current-buffer))
        ((when-let* ((s (omnidiff-dual-active-session))
                     (b (omnidiff-dual--session-inspect-buffer s))
                     (_ (buffer-live-p b)))
           b))
        (t (user-error "No active OmniDiff inspection"))))

(defun omnidiff-inspect--dismiss-inline (session)
  "Delete active inline inspection drawer overlay on SESSION if present."
  (when (omnidiff-dual--session-p session)
    (when-let* ((ov (omnidiff-dual--session-inspect-ov session)))
      (when (overlayp ov) (delete-overlay ov))
      (setf (omnidiff-dual--session-inspect-ov session) nil))))

(defun omnidiff-inspect-drawer-text (&optional session)
  "Return rendered inspection text for SESSION when open, or nil."
  (let* ((s (or session (omnidiff-dual-active-session)))
         (buf (and s (omnidiff-dual--session-inspect-buffer s))))
    (when (and (buffer-live-p buf)
               (or (let ((ov (omnidiff-dual--session-inspect-ov s)))
                     (and (overlayp ov) (overlay-buffer ov)))
                   (get-buffer-window buf t)))
      (with-current-buffer buf (buffer-string)))))

(defun omnidiff-inspect--sync-inline-overlay ()
  "Mount or update inline drawer overlay for current `*OmniDiff Inspect*' buffer."
  (when (and (eq omnidiff-dual-inspect-display 'inline)
             (omnidiff-dual--session-p omnidiff-inspect--session)
             (buffer-live-p omnidiff-inspect--anchor-buf))
    (let* ((s omnidiff-inspect--session)
           (body (string-trim-right (buffer-string)))
           (rule (propertize "  ────────────────────────────────────────────────────────"
                             'face 'shadow))
           (card (concat "\n" rule "\n" body "\n" rule))
           (old (omnidiff-dual--session-inspect-ov s)))
      (when (overlayp old) (delete-overlay old))
      (with-current-buffer omnidiff-inspect--anchor-buf
        (save-excursion
          (save-restriction
            (widen)
            (goto-char (omnidiff-dual--clamp
                        (or omnidiff-inspect--anchor-pos (point))
                        (point-min) (point-max)))
            (let ((eol (line-end-position)))
              (setf (omnidiff-dual--session-inspect-ov s)
                    (omnidiff-dual--make-overlay
                     omnidiff-inspect--anchor-buf eol eol
                     'inspect-drawer 45 'after-string card)))))))))

(defun omnidiff-inspect--other (side)
  (if (eq side 'before) 'after 'before))

(defun omnidiff-inspect--check (session)
  "Reject old coordinates after an edit, refresh or session change."
  (unless (and (memq session omnidiff-dual--sessions)
               (cl-every (lambda (side)
                           (let ((buf (omnidiff-dual--side-buf session side)))
                             (and (buffer-live-p buf)
                                  (eql (buffer-chars-modified-tick buf)
                                       (omnidiff-dual--side-lines-tick session side)))))
                         '(before after)))
    (user-error "Diff is out of date; refresh before inspecting tokens")))

(defun omnidiff-inspect--hunks (session side)
  "Return the raw ranges in source order, not coalesced revert stops."
  (omnidiff-inspect--check session)
  (let ((cache (or (omnidiff-dual--session-inspect-index session)
                   (setf (omnidiff-dual--session-inspect-index session) (make-hash-table :test #'eq)))))
    (or (gethash side cache)
        (let* ((diff (omnidiff-dual--session-json-diff session))
               (data (if (eq side 'before) (omnidiff-json-diff-before diff) (omnidiff-json-diff-after diff))))
          (puthash side (vconcat (and data (omnidiff-json-side-hunks data))) cache)))))

(defun omnidiff-inspect--row (hunk)
  (omnidiff-json-range-start-row (omnidiff-json-hunk-range hunk)))

(defun omnidiff-inspect--line (session side row)
  (omnidiff-dual-pane-line-string (omnidiff-dual--pane session side) row))

(defun omnidiff-inspect--span (session side range)
  "Return single-line RANGE's absolute character bounds, or nil."
  (let* ((row (omnidiff-json-range-start-row range))
         (starts (omnidiff-dual--side-line-starts session side)))
    (when-let* ((_ (= row (omnidiff-json-range-end-row range)))
                (line (omnidiff-inspect--line session side row))
                (_ (<= (omnidiff-json-range-end-col range) (string-bytes line)))
                (span (omnidiff-engine-range-row-char-span range row line t)))
      (cons (+ (aref starts row) (car span)) (+ (aref starts row) (cdr span))))))

(defun omnidiff-inspect--text (session side hunk)
  (when-let* ((span (omnidiff-inspect--span session side (omnidiff-json-hunk-range hunk))))
    (with-current-buffer (omnidiff-dual--side-buf session side)
      (save-restriction (widen) (buffer-substring-no-properties (car span) (cdr span))))))

(defun omnidiff-inspect--indexable-p (session side row)
  "Bound the cost of matching repeated edits on generated or minified lines."
  (let* ((starts (omnidiff-dual--side-line-starts session side)) (n (length starts)))
    (and (<= 0 row) (< row n)
         (<= (- (if (< (1+ row) n) (aref starts (1+ row))
                  (1+ (buffer-size (omnidiff-dual--side-buf session side))))
                (aref starts row)) 4096))))

(defun omnidiff-inspect--context-key (session side hunk)
  "Fingerprint unchanged context around a displaced single-line update."
  (when-let* ((ref (omnidiff-json-hunk-reference-line hunk)) (row (omnidiff-inspect--row hunk))
              (_ (and (< ref row) (omnidiff-inspect--indexable-p session side ref)))
              (header (omnidiff-inspect--line session side ref))
              (_ (not (string-blank-p header)))
              (line (omnidiff-inspect--line session side row))
              (span (omnidiff-engine-range-row-char-span
                     (omnidiff-json-hunk-range hunk) row line t)))
    (list header (- row ref) (substring line 0 (car span)) (substring line (cdr span)))))

(defun omnidiff-inspect--updates (session)
  "Index reciprocal updates and unique matching contexts once, on demand."
  (let ((cache (omnidiff-dual--session-inspect-index session)))
    (unless (gethash 'groups cache)
      (let ((by-range (make-hash-table :test #'equal)) (contexts (make-hash-table :test #'equal))
            (groups (make-hash-table :test #'equal)) (peers (make-hash-table :test #'eq)))
        (dolist (side '(before after))
          (cl-loop for h across (omnidiff-inspect--hunks session side)
                   for r = (omnidiff-json-hunk-range h)
                   when (and (eq (omnidiff-json-hunk-operation h) 'update)
                             (= (omnidiff-json-range-start-row r) (omnidiff-json-range-end-row r))
                             (omnidiff-inspect--indexable-p session side (omnidiff-inspect--row h)))
                   do (puthash (cons side r) h by-range)))
        (cl-labels ((pair (b a inferred)
                      (unless (or (gethash b peers) (gethash a peers))
                        (when-let* ((old (omnidiff-inspect--text session 'before b))
                                    (new (omnidiff-inspect--text session 'after a)))
                          (let ((key (cons old new)))
                            (puthash b (list a key inferred) peers)
                            (puthash a (list b key inferred) peers)
                            (unless (or (equal old new) (string-blank-p old) (string-blank-p new))
                              (push (cons b a) (gethash key groups))))))))
          (maphash (lambda (key b)
                     (when (eq (car key) 'before)
                       (when-let* ((to (omnidiff-dual--token-target session 'before b))
                                   (a (gethash (cons 'after to) by-range))
                                   (back (omnidiff-dual--token-target session 'after a))
                                   (_ (equal back (cdr key))))
                         (pair b a nil)))) by-range)
          (maphash (lambda (key h)
                     (unless (gethash h peers)
                       (when-let* ((side (car key)) (ctx (omnidiff-inspect--context-key session side h)))
                         (push (cons side h) (gethash ctx contexts))))) by-range)
          (maphash (lambda (_ entries)
                     (when (and (length= entries 2) (assq 'before entries) (assq 'after entries))
                       (pair (cdr (assq 'before entries)) (cdr (assq 'after entries)) t))) contexts))
        (puthash 'groups groups cache)
        (puthash 'peers peers cache)))
    (gethash 'peers cache)))

(defun omnidiff-inspect--wrapper (session side hunk)
  "Recognize a call only when removing both pieces restores the other line."
  (let* ((op (omnidiff-json-hunk-operation hunk)) (row (omnidiff-inspect--row hunk))
         (other (omnidiff-inspect--other side))
         (target (omnidiff-engine-map-row (omnidiff-dual--session-alignment session) side row))
         (line (omnidiff-inspect--line session other target)))
    (pcase (cl-loop for h across (omnidiff-inspect--hunks session side)
                    when (and (= row (omnidiff-inspect--row h))
                              (eq op (omnidiff-json-hunk-operation h)))
                    collect h)
      (`(,first ,last)
       (when-let* ((left (omnidiff-inspect--span session side (omnidiff-json-hunk-range first)))
                   (right (omnidiff-inspect--span session side (omnidiff-json-hunk-range last))))
         (with-current-buffer (omnidiff-dual--side-buf session side)
           (save-restriction
             (widen)
             (pcase-let ((`(,a . ,b) left) (`(,c . ,d) right))
               (when (and line (omnidiff-syntax-wrapper-p a b c d)
                          (equal line
                                 (concat (buffer-substring-no-properties
                                          (save-excursion (goto-char a) (pos-bol)) a)
                                         (buffer-substring-no-properties b c)
                                         (buffer-substring-no-properties
                                          d (save-excursion (goto-char d) (pos-eol))))))
                 (list first last (buffer-substring-no-properties b c)))))))))))

(defun omnidiff-inspect--argument (session side range)
  (when-let* ((span (omnidiff-inspect--span session side range)))
    (with-current-buffer (omnidiff-dual--side-buf session side)
      (save-restriction (widen) (omnidiff-syntax-argument-index (car span) (cdr span))))))

(defun omnidiff-inspect--locate (session side hunks direction)
  "Find the hunk at point, or step in DIRECTION, wrapping on this side."
  (unless (> (length hunks) 0) (user-error "No changed tokens on this side"))
  (let* ((rc (omnidiff-dual--point-to-row-byte-col
              (current-buffer) (omnidiff-dual--side-line-starts session side) (point)
              (omnidiff-dual--side-lines-tick session side)))
         (data (omnidiff-dual--session-json-diff session))
         (js (if (eq side 'before) (omnidiff-json-diff-before data) (omnidiff-json-diff-after data)))
         (hit (omnidiff-engine-hunk-at js (car rc) (cdr rc) (null direction))))
    (let ((n (length hunks)))
      (cond
       (hit
        (let* ((hr (omnidiff-json-hunk-range hit))
               (hsr (omnidiff-json-range-start-row hr)) (hsc (omnidiff-json-range-start-col hr))
               (her (omnidiff-json-range-end-row hr)) (hec (omnidiff-json-range-end-col hr))
               (lo 0) (hi n))
          (while (< lo hi)
            (let* ((m (/ (+ lo hi) 2))
                   (r (omnidiff-json-hunk-range (aref hunks m)))
                   (sr (omnidiff-json-range-start-row r)) (sc (omnidiff-json-range-start-col r))
                   (er (omnidiff-json-range-end-row r)))
              (if (or (< sr hsr)
                      (and (= sr hsr)
                           (or (< sc hsc)
                               (and (= sc hsc)
                                    (or (< er her)
                                        (and (= er her) (< (omnidiff-json-range-end-col r) hec)))))))
                  (setq lo (1+ m))
                (setq hi m))))
          (let ((pos (cl-loop for i from lo below n
                              for h = (aref hunks i)
                              if (eq h hit) return i
                              else do (let ((r (omnidiff-json-hunk-range h)))
                                        (when (or (> (omnidiff-json-range-start-row r) hsr)
                                                  (and (= (omnidiff-json-range-start-row r) hsr)
                                                       (> (omnidiff-json-range-start-col r) hsc)))
                                          (cl-return nil))))))
            (mod (+ (or pos (cl-position hit hunks)) (or direction 0)) n))))
       ((not direction) (user-error "No change on this line; use . or , to find a token"))
       (t
        (let ((lo 0) (hi n) (row (car rc)) (col (cdr rc)))
          (while (< lo hi)
            (let* ((m (/ (+ lo hi) 2))
                   (r (omnidiff-json-hunk-range (aref hunks m)))
                   (hr (omnidiff-json-range-start-row r)))
              (if (or (> hr row) (and (= hr row) (> (omnidiff-json-range-start-col r) col)))
                  (setq hi m)
                (setq lo (1+ m)))))
          (mod (+ (if (< lo n) lo 0) (if (< direction 0) -1 0)) n)))))))

(defun omnidiff-inspect--goto (session side index)
  (let* ((hunks (omnidiff-inspect--hunks session side)) (h (aref hunks index))
         (r (omnidiff-json-hunk-range h)) (buf (omnidiff-dual--side-buf session side))
         (pos (omnidiff-dual--row-byte-col-to-point buf (omnidiff-dual--side-line-starts session side)
                                                   (omnidiff-inspect--row h) (omnidiff-json-range-start-col r)
                                                   (omnidiff-dual--side-lines-tick session side))))
    (omnidiff-dual--focus-side session side)
    (with-current-buffer buf
      (goto-char pos)
      (setf (omnidiff-dual--session-last-jump session) nil)
      (omnidiff-dual--sync-focus-and-counterpart session)
      (message "%s token %d/%d · i: inspect%s" (omnidiff-json-hunk-operation h) (1+ index) (length hunks)
               (if (omnidiff-dual-session-editable-after-p session)
                   " · r reverts the whole change stop"
                 "")))))

(defun omnidiff-inspect--step (direction)
  (let* ((s (omnidiff-dual-active-session)) (side omnidiff-dual--side)
         (hunks (omnidiff-inspect--hunks s side)))
    (omnidiff-inspect--goto s side (omnidiff-inspect--locate s side hunks direction))))

;;;###autoload
(defun omnidiff-dual-next-token ()
  "Visit the next raw token on this side without changing revert granularity."
  (interactive) (omnidiff-inspect--step 1))

;;;###autoload
(defun omnidiff-dual-prev-token ()
  "Visit the preceding raw token on this side."
  (interactive) (omnidiff-inspect--step -1))

(defun omnidiff-inspect--example (session side row ranges &optional compact)
  "Return a source line with RANGES marked.  Omit side labels if COMPACT."
  (when-let* ((line (omnidiff-inspect--line session side row)))
    (dolist (r ranges)
      (when-let* ((span (omnidiff-engine-range-row-char-span r row line t)))
        (add-face-text-property (car span) (cdr span)
                                (if (eq side omnidiff-inspect--side) 'omnidiff-dual-token-active
                                  'omnidiff-dual-token-counterpart) nil line)))
    (concat (propertize (if compact (format "%5d  " (1+ row))
                          (format "  %-6s %5d   " (upcase (symbol-name side)) (1+ row))) 'face 'shadow)
            line)))

(defun omnidiff-inspect--aligned (session left right)
  "Align a short excerpt around LEFT and RIGHT without moving either source."
  (let* ((b (omnidiff-json-range-start-row left)) (a (omnidiff-json-range-start-row right))
         (start (- (min 3 b a)))
         (pairs (cl-loop for i from start below (+ start 5) collect
                         (cons (omnidiff-inspect--example
                                session 'before (+ b i) (when (zerop i) (list left)) t)
                               (omnidiff-inspect--example
                                session 'after (+ a i) (when (zerop i) (list right)) t))))
         (width (max 14 (- (/ (window-body-width) 2) 2)
                     (cl-loop for (l . _) in pairs maximize (string-width (or l "")))))
         (wide (and (not (cl-loop for (l . r) in pairs thereis (string-search "\t" (concat l r))))
                    (<= (+ width 4 (cl-loop for (_ . r) in pairs maximize (string-width (or r ""))))
                        (window-body-width)))))
    (if wide
        (dolist (pair (cons '("  BEFORE" . "  AFTER") pairs))
          (when (or (car pair) (cdr pair))
            (insert (or (car pair) "") (make-string (- width (string-width (or (car pair) ""))) ?\s)
                    (propertize "  │ " 'face 'shadow) (or (cdr pair) "") "\n")))
      (dolist (side '(before after))
        (insert (propertize (format "  %s\n" (upcase (symbol-name side))) 'face 'shadow))
        (dolist (pair pairs)
          (when-let* ((line (if (eq side 'before) (car pair) (cdr pair)))) (insert line "\n")))))))

(defun omnidiff-inspect--render ()
  "Describe this token in BEFORE to AFTER order, regardless of the origin pane."
  (let* ((s omnidiff-inspect--session) (side omnidiff-inspect--side)
         (hunks (omnidiff-inspect--hunks s side)) (h (aref hunks omnidiff-inspect--current))
         (op (omnidiff-json-hunk-operation h))
         (r (omnidiff-json-hunk-range h))
         (row (omnidiff-inspect--row h))
         (match (and (eq op 'update) (gethash h (omnidiff-inspect--updates s))))
         (group (and match (gethash (cadr match) (gethash 'groups (omnidiff-dual--session-inspect-index s)))))
         (wrapper (and (memq op '(insert delete)) (omnidiff-inspect--wrapper s side h)))
         (target (if match (omnidiff-json-hunk-range (car match))
                   (omnidiff-dual--token-target
                    s side h (omnidiff-dual--find-stop-at
                              s side row (omnidiff-json-range-start-col r)))))
         (peer (if wrapper (omnidiff-engine-map-row (omnidiff-dual--session-alignment s) side row)
                 (omnidiff-json-range-start-row target)))
         (left (if (eq side 'before) r target)) (right (if (eq side 'after) r target))
         (from (and (eq op 'move) (omnidiff-inspect--argument s 'before left)))
         (to (and from (omnidiff-inspect--argument s 'after right)))
         (inhibit-read-only t))
    (erase-buffer)
    (insert (propertize (format "  %s" (capitalize (symbol-name op))) 'face 'bold))
    (cond (wrapper (insert " outer call"))
          ((and to (/= from to))
           (insert (format " · %s · argument %d → %d" (omnidiff-inspect--text s side h) from to)))
          ((and (eq op 'move)
                (eq (omnidiff-json-diff-summary (omnidiff-dual--session-json-diff s))
                    'refactor-moved-only))
           (insert " only"))
          ((nth 2 match) (insert " · matching context, inferred"))
          ((and (eq op 'move) (not (omnidiff-engine-range-last-row target))) (insert " · target line only")))
    (insert (propertize (format "     %s token %d/%d\n"
                                (upcase (symbol-name side))
                                (1+ omnidiff-inspect--current)
                                (length hunks))
                        'face 'shadow))
    (cond
     ((and wrapper omnidiff-inspect--expanded)
      (insert "  Unchanged argument   " (propertize (nth 2 wrapper) 'face 'omnidiff-dual-token-related) "\n"))
     (omnidiff-inspect--expanded (omnidiff-inspect--aligned s left right))
     (t (dolist (which '(before after))
          (let* ((here (eq which side)) (line (if here row peer))
                 (ranges (cond ((and wrapper here)
                                (mapcar #'omnidiff-json-hunk-range
                                        (list (car wrapper) (cadr wrapper))))
                               (here (list r))
                               ((and (not wrapper) (omnidiff-engine-range-last-row target))
                                (list target)))))
            (when-let* ((example (omnidiff-inspect--example s which line ranges))) (insert example "\n"))))))
    (when (and (cdr group) (not omnidiff-inspect--skip))
      (insert (format "  %d identical substitutions · %s → %s   s: skip this pair\n"
                      (length group) (caadr match) (cdadr match))))
    (insert (propertize (concat "  n/p: token    TAB: " (if wrapper "toggle wrapper" "align context")
                                (if omnidiff-inspect--skip "    s: restore skipped pair" "")
                                "    RET: visit    i/q: close") 'face 'shadow))
    (goto-char (point-min))
    (omnidiff-inspect--sync-inline-overlay)
    (when-let* ((win (get-buffer-window (current-buffer)))
                (_ (eq (window-parameter win 'window-side) 'bottom)))
      (fit-window-to-buffer win (max 6 (min 15 (/ (frame-height) 2))) 5))))

(defun omnidiff-inspect--advance (step)
  (with-current-buffer (omnidiff-inspect--buffer)
    (let* ((s omnidiff-inspect--session) (hs (omnidiff-inspect--hunks s omnidiff-inspect--side))
           (peers (and omnidiff-inspect--skip (omnidiff-inspect--updates s)))
           (n (length hs))
           (next (cl-loop for k from 1 to n for i = (mod (+ omnidiff-inspect--current (* step k)) n)
                          unless (and peers
                                      (equal (cadr (gethash (aref hs i) peers))
                                             omnidiff-inspect--skip))
                          return i)))
      (unless next (user-error "All tokens match this substitution"))
      (setq omnidiff-inspect--current next omnidiff-inspect--expanded nil)
      (omnidiff-inspect--render))))

(defun omnidiff-inspect-next () "Preview the next token." (interactive) (omnidiff-inspect--advance 1))
(defun omnidiff-inspect-previous ()
  "Preview the preceding token."
  (interactive)
  (omnidiff-inspect--advance -1))
(defun omnidiff-inspect-expand () "Toggle local context or isolate the wrapped expression."
  (interactive)
  (with-current-buffer (omnidiff-inspect--buffer)
    (setq omnidiff-inspect--expanded (not omnidiff-inspect--expanded))
    (omnidiff-inspect--render)))

(defun omnidiff-inspect-skip ()
  "Temporarily skip one repeated substitution in this preview only."
  (interactive)
  (with-current-buffer (omnidiff-inspect--buffer)
    (let* ((s omnidiff-inspect--session) (hs (omnidiff-inspect--hunks s omnidiff-inspect--side)))
      (if omnidiff-inspect--skip
          (progn (setq omnidiff-inspect--skip nil) (omnidiff-inspect--render))
        (let ((key (cadr (gethash (aref hs omnidiff-inspect--current) (omnidiff-inspect--updates s)))))
          (unless (and key (cdr (gethash key (gethash 'groups (omnidiff-dual--session-inspect-index s)))))
            (user-error "Not a repeated substitution"))
          (setq omnidiff-inspect--skip key)
          (condition-case err (omnidiff-inspect--advance 1)
            (user-error (setq omnidiff-inspect--skip nil) (signal (car err) (cdr err)))))))))

(defun omnidiff-inspect-close () "Close the comparison without moving in either pane."
  (interactive)
  (let* ((buf (ignore-errors (omnidiff-inspect--buffer)))
         (s (or (and (buffer-live-p buf) (buffer-local-value 'omnidiff-inspect--session buf))
                (omnidiff-dual-active-session))))
    (when s (omnidiff-inspect--dismiss-inline s))
    (if (derived-mode-p 'omnidiff-inspect-mode)
        (quit-window t)
      (when-let* ((w (and (buffer-live-p buf) (get-buffer-window buf))))
        (quit-window t w)))))

(defun omnidiff-inspect-visit () "Close the preview and visit its current source token."
  (interactive)
  (pcase-let ((`(,s ,side ,i)
               (with-current-buffer (omnidiff-inspect--buffer)
                 (list omnidiff-inspect--session
                       omnidiff-inspect--side
                       omnidiff-inspect--current))))
    (omnidiff-inspect--check s)
    (omnidiff-inspect-close)
    (omnidiff-inspect--goto s side i)))

(defvar-keymap omnidiff-inspect-mode-map
  :parent special-mode-map
  "n" #'omnidiff-inspect-next "p" #'omnidiff-inspect-previous
  "TAB" #'omnidiff-inspect-expand "s" #'omnidiff-inspect-skip
  "RET" #'omnidiff-inspect-visit "q" #'omnidiff-inspect-close)

(defvar-keymap omnidiff-inspect-inline-map
  "n" #'omnidiff-inspect-next "p" #'omnidiff-inspect-previous
  "TAB" #'omnidiff-inspect-expand "<tab>" #'omnidiff-inspect-expand
  "s" #'omnidiff-inspect-skip
  "RET" #'omnidiff-inspect-visit "<return>" #'omnidiff-inspect-visit
  "i" #'omnidiff-inspect-close "q" #'omnidiff-inspect-close)

(defun omnidiff-inspect--resolve-target (s side)
  "Resolve `(TARGET-SIDE . HUNK-INDEX)' at point or active phantom anchor."
  (let* ((rc (omnidiff-dual--point-to-row-byte-col
              (current-buffer) (omnidiff-dual--side-line-starts s side) (point)
              (omnidiff-dual--side-lines-tick s side)))
         (pst (omnidiff-dual--phantom-match-p s side (car rc))))
    (if (and pst (not (omnidiff-engine-hunk-at
                       (omnidiff-dual--side-json s side) (car rc) (cdr rc) t)))
        (let* ((oside (omnidiff-change-stop-side pst))
               (orng (omnidiff-change-stop-range pst))
               (obuf (omnidiff-dual--side-buf s oside))
               (opos (omnidiff-dual--row-byte-col-to-point
                      obuf (omnidiff-dual--side-line-starts s oside)
                      (omnidiff-json-range-start-row orng)
                      (omnidiff-json-range-start-col orng)
                      (omnidiff-dual--side-lines-tick s oside)))
               (ohs (omnidiff-inspect--hunks s oside)))
          (cons oside (with-current-buffer obuf
                        (save-excursion
                          (goto-char opos)
                          (omnidiff-inspect--locate s oside ohs nil)))))
      (let ((hs (omnidiff-inspect--hunks s side)))
        (cons side (omnidiff-inspect--locate s side hs nil))))))

(define-derived-mode omnidiff-inspect-mode special-mode "OmniDiff Inspect"
  "Read-only preview.  A token is not a revert stop."
  (setq-local truncate-lines nil buffer-undo-list t))

;;;###autoload
(defun omnidiff-dual-inspect ()
  "Inspect the changed token at point without altering either source."
  (interactive)
  (let* ((s (omnidiff-dual--require-session))
         (side omnidiff-dual--side)
         (abuf (current-buffer))
         (apos (point))
         (existing (omnidiff-dual--session-inspect-ov s)))
    (if (and (eq omnidiff-dual-inspect-display 'inline)
             (overlayp existing) (eq (overlay-buffer existing) abuf)
             (= (overlay-start existing) (line-end-position)))
        (omnidiff-inspect-close)
      (pcase-let* ((`(,tside . ,i) (omnidiff-inspect--resolve-target s side))
                   (buf (omnidiff-dual--session-inspect-buffer s)))
        (unless (buffer-live-p buf)
          (setq buf (generate-new-buffer "*OmniDiff Inspect*"))
          (setf (omnidiff-dual--session-inspect-buffer s) buf))
        (with-current-buffer buf
          (omnidiff-inspect-mode)
          (setq omnidiff-inspect--session s
                omnidiff-inspect--side tside
                omnidiff-inspect--current i
                omnidiff-inspect--expanded nil
                omnidiff-inspect--anchor-buf abuf
                omnidiff-inspect--anchor-pos apos)
          (omnidiff-inspect--render))
        (if (eq omnidiff-dual-inspect-display 'inline)
            (set-transient-map
             omnidiff-inspect-inline-map
             (lambda ()
               (and (memq this-command '(omnidiff-inspect-next
                                         omnidiff-inspect-previous
                                         omnidiff-inspect-expand
                                         omnidiff-inspect-skip))
                    (let ((ov (omnidiff-dual--session-inspect-ov s)))
                      (and (overlayp ov) (overlay-buffer ov) t))))
             (lambda () (omnidiff-inspect--dismiss-inline s)))
          (select-window
           (display-buffer-in-side-window buf '((side . bottom) (window-height . 6)))))))))

(provide 'omnidiff-inspect)
;;; omnidiff-inspect.el ends here
