;;; omnidiff.el --- Native Emacs viewer for omnidiff content-aware diffs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz | GPL-3.0-or-later | https://github.com/oatiz/omnidiff.el
;; Author: oatiz <iamoatiz@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: vc, diff, tools

;;; Commentary:
;; Layer 4 facade: unified file checklist (`omnidiff-mode'), navigation,
;; review state, Dual source bridge, and standalone file/buffer/Git commands.
;; Magit, container drilldowns, and the terminal viewer are optional adapters.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'text-property-search)
(require 'transient)
(require 'omnidiff-theme)
(require 'omnidiff-engine)
(require 'omnidiff-dual)
(require 'omnidiff-render)
(require 'omnidiff-git)

(declare-function omnidiff-image-cleanup "omnidiff-image"
                  (&optional preserve-states-p))
(declare-function omnidiff-image-card-ov-at "omnidiff-image" (&optional pos))
(declare-function omnidiff-image-jump-at-point "omnidiff-image" ())
(autoload 'omnidiff-image-menu "omnidiff-image" nil t)
(autoload 'omnidiff-image-open-blob-other-window "omnidiff-image")
(autoload 'omnidiff-image-make-file-from-paths "omnidiff-image")
(autoload 'omnidiff-magit "omnidiff-magit" nil t)
(autoload 'omnidiff-magit-setup "omnidiff-magit" nil t)
(autoload 'omnidiff-open-in-tui "omnidiff-tui" nil t)
(autoload 'omnidiff--drilldown-archive-member "omnidiff-container")
(autoload 'omnidiff--drilldown-pdf-page "omnidiff-container")

(defcustom omnidiff-line-spacing 0.15
  "Buffer-local `line-spacing' used in `omnidiff-mode' buffers."
  :type '(choice (const :tag "Default" nil) number)
  :group 'omnidiff)

(defcustom omnidiff-archive-extract-max-bytes (* 64 1024 1024)
  "Max uncompressed bytes extracted per archive member drilldown (0 = none)."
  :type 'natnum
  :group 'omnidiff)

(defvar-local omnidiff--owned-tmpdirs nil
  "Temp dirs owned by this buffer.")

(defsubst omnidiff--nonempty-string-p (str)
  "Return non-nil when STR is a non-empty string."
  (and (stringp str) (not (string-empty-p str))))

(defsubst omnidiff--dev-null-p (path)
  "Return non-nil when PATH equals \"/dev/null\"."
  (string= path "/dev/null"))

(defun omnidiff--jump (prop dir)
  "Move to the next visible PROP boundary in direction DIR (> 0 forward)."
  (let* ((fwd (> dir 0))
         (m (save-excursion
              (when (get-text-property (point) prop)
                (if fwd
                    (goto-char (or (next-single-property-change (point) prop)
                                   (point-max)))
                  (when (and (> (point) (point-min))
                             (get-text-property (1- (point)) prop))
                    (goto-char (or (previous-single-property-change (point) prop)
                                   (point-min))))))
              (cl-loop for x = (if fwd
                                   (text-property-search-forward prop)
                                 (text-property-search-backward prop))
                       while x
                       unless (invisible-p (prop-match-beginning x))
                       return x))))
    (if (not m)
        (message "No %s %s"
                 (if fwd "next" "previous")
                 (if (eq prop 'omnidiff-hunk) "hunk" "file"))
      (goto-char (prop-match-beginning m))
      (beginning-of-line)
      (when (get-buffer-window (current-buffer))
        (recenter (if (eq prop 'omnidiff-file-header) 0 1))))))

(defun omnidiff--each-file-header (fn)
  "Call FN with the start position of each file card header in current buffer."
  (save-excursion
    (goto-char (point-min))
    (cl-loop for m = (text-property-search-forward 'omnidiff-file-header)
             while m
             do (funcall fn (prop-match-beginning m)))))

(defun omnidiff--card-end (hdr)
  "Return the exclusive end position of the file card starting at HDR."
  (or (save-excursion
        (goto-char (or (next-single-property-change hdr 'omnidiff-file-header)
                       (point-max)))
        (when-let* ((m (text-property-search-forward 'omnidiff-file-header)))
          (prop-match-beginning m)))
      (point-max)))

(defun omnidiff--set-overlay-folded (ov hidden &optional invis-spec accent-face)
  "Set OV fold visibility to HIDDEN under INVIS-SPEC and ACCENT-FACE mark."
  (when (and (not hidden) (overlay-get ov 'omnidiff-lazy-file))
    (omnidiff-render-materialize-file-overlay ov))
  (overlay-put ov 'invisible (and hidden (or invis-spec 'omnidiff-fold)))
  (when-let* ((fov (overlay-get ov 'omnidiff-fold-ov)))
    (overlay-put fov 'display
                 (when hidden
                   (propertize "▶" 'face (or accent-face 'omnidiff-file-accent))))))

(defun omnidiff--toggle-overlays (ovs)
  "Fold OVS if any is open, else unfold them; return non-nil when folded."
  (let* ((open (cl-some (lambda (ov) (not (overlay-get ov 'invisible))) ovs))
         (hdr (when open (omnidiff-render-file-header-pos-at (point)))))
    (if (or open (not (cl-some (lambda (ov) (overlay-get ov 'omnidiff-lazy-file))
                               ovs)))
        (dolist (ov ovs)
          (omnidiff--set-overlay-folded ov open))
      (let ((old-sz (- (point-max) (point-min))))
        (omnidiff-engine-with-silent-edit t (point-min) (point-max) (point-max) old-sz
          (omnidiff-render-call-with-batch-caches
           (lambda ()
             (dolist (ov ovs)
               (omnidiff--set-overlay-folded ov nil)))))))
    (when (and open hdr (invisible-p (point)))
      (goto-char hdr))
    open))

(defun omnidiff--find-file (rel)
  "Find `omnidiff-file' matching target path REL in `omnidiff--diff'."
  (and omnidiff--diff
       (cl-find rel (omnidiff-diff-files omnidiff--diff)
                :key #'omnidiff-file-target-path :test #'equal)))

(defun omnidiff--find-file-header-pos (target)
  "Return start position of the file header for TARGET in the current buffer."
  (let ((by-obj (omnidiff-file-p target)))
    (cl-block found
      (omnidiff--each-file-header
       (lambda (pos)
         (when (if by-obj
                   (eq (get-text-property pos 'omnidiff-file-obj) target)
                 (equal (get-text-property pos 'omnidiff-file) target))
           (cl-return-from found pos)))))))

(defun omnidiff--file-reviewed-p (target)
  "Return non-nil when TARGET is marked reviewed in this Overview buffer."
  (and (hash-table-p omnidiff--reviewed-files)
       (not (null (gethash (if (omnidiff-file-p target)
                               (omnidiff-file-target-path target)
                             target)
                           omnidiff--reviewed-files)))))

(defun omnidiff--set-file-reviewed (target reviewed-p)
  "Set reviewed state for TARGET to REVIEWED-P in this Overview buffer."
  (let* ((by-obj (omnidiff-file-p target))
         (file (if by-obj target (omnidiff--find-file target)))
         (key (if file (omnidiff-file-target-path file) target)))
    (when file
      (if reviewed-p
          (puthash key (omnidiff-engine-file-signature file)
                   (or (and (hash-table-p omnidiff--reviewed-files)
                            omnidiff--reviewed-files)
                       (setq omnidiff--reviewed-files
                             (make-hash-table :test #'equal))))
        (when (hash-table-p omnidiff--reviewed-files)
          (remhash key omnidiff--reviewed-files)
          (when (= (hash-table-count omnidiff--reviewed-files) 0)
            (setq omnidiff--reviewed-files nil))))
      (when-let* ((hdr (omnidiff--find-file-header-pos (if by-obj target key))))
        (omnidiff-render-set-file-reviewed-indicator hdr reviewed-p)
        (when-let* ((ov (get-text-property hdr 'omnidiff-body-ov)))
          (omnidiff--set-overlay-folded ov reviewed-p)))
      (force-mode-line-update)
      reviewed-p)))

(defun omnidiff--next-unreviewed (files cur-tgt)
  "Return next unreviewed `omnidiff-file' after CUR-TGT in FILES, or nil."
  (when-let* ((len (length files))
              (_ (> len 0))
              (vec (vconcat files)))
    (let ((cur (or (if (omnidiff-file-p cur-tgt)
                       (cl-position cur-tgt vec :test #'eq)
                     (cl-position cur-tgt vec
                                  :key #'omnidiff-file-target-path
                                  :test #'equal))
                   -1)))
      (cl-loop for step from 1 to len
               for cand = (aref vec (mod (+ cur step) len))
               for target = (omnidiff-file-target-path cand)
               when (and (omnidiff--nonempty-string-p target)
                         (not (omnidiff--file-reviewed-p target)))
               return cand))))

(transient-define-prefix omnidiff-overview-menu ()
  "Interactive command dispatch menu for `omnidiff-mode' Overview buffers."
  [:description
   (lambda ()
     (let ((rev (omnidiff-render-reviewed-count)))
       (format "OmniDiff Overview — %s (%d %s%s)"
               (or omnidiff--label "diff")
               omnidiff--file-count
               (if (= omnidiff--file-count 1) "file" "files")
               (if (> rev 0) (format ", %d reviewed" rev) ""))))
   ["Navigate & Fold"
    ("d" "Open file in Dual viewer" omnidiff-open-dual-at-point)
    ("R" "Toggle file reviewed" omnidiff-toggle-reviewed)
    ("RET" "Jump to source / drill member" omnidiff-jump-to-source)
    ("n" "Next hunk" omnidiff-next-hunk)
    ("p" "Previous hunk" omnidiff-prev-hunk)
    ("]" "Next file card" omnidiff-next-file)
    ("[" "Previous file card" omnidiff-prev-file)
    ("TAB" "Fold / unfold current" omnidiff-toggle-fold)
    ("S-TAB" "Fold / unfold all files" omnidiff-toggle-fold-all)
    ("F" "Fold / unfold trivial files" omnidiff-toggle-fold-trivial)]
   ["View"
    ("w" (lambda ()
           (format "Line wrap [%s]" (if truncate-lines "truncated" "wrapped")))
     omnidiff-toggle-wrap)]
   ["Diff Engine & Actions"
    ("m" (lambda () (format "Preset [%s]" (omnidiff-git-effective-preset)))
     omnidiff-cycle-preset)
    ("W" (lambda ()
           (format "--whole-updates [%s]"
                   (if (omnidiff-git-effective-whole-updates) "on" "off")))
     omnidiff-toggle-whole-updates)
    ("I" (lambda ()
           (format "--paint-reindent-moves [%s]"
                   (if (omnidiff-git-effective-paint-reindent-moves) "on" "off")))
     omnidiff-toggle-paint-reindent-moves)
    ("g" "Refresh diff" omnidiff-refresh)
    ("q" "Quit viewer" quit-window)]])

(defun omnidiff--cleanup-buffer ()
  "Cancel active requests, clean image state, and delete owned temp dirs."
  (omnidiff-git-cancel-request)
  (when (featurep 'omnidiff-image)
    (omnidiff-image-cleanup))
  (omnidiff-engine-delete-dirs
   (prog1 omnidiff--owned-tmpdirs
     (setq omnidiff--owned-tmpdirs nil))))

(defun omnidiff--restore-location (file old-ln new-ln side &optional fallback-ln)
  "Move point to rendered position matching FILE, OLD-LN, NEW-LN, and SIDE."
  (when-let* ((_ file)
              (fpos (omnidiff--find-file-header-pos file)))
    (goto-char fpos)
    (when-let* ((any (or new-ln old-ln fallback-ln))
                (_ (integerp any)))
      (when-let* ((ov (get-text-property fpos 'omnidiff-body-ov)))
        (when (overlay-get ov 'omnidiff-lazy-file)
          (omnidiff-render-materialize-file-overlay ov)))
      (let ((end (omnidiff--card-end fpos))
            best-pos (bt 99) (bd most-positive-fixnum))
        (save-excursion
          (goto-char fpos)
          (forward-line 1)
          (while (and (< (point) end) (not (and (= bt 0) (= bd 0))))
            (unless (get-text-property (point) 'omnidiff-hunk)
              (let* ((ro (get-text-property (point) 'omnidiff-old-line))
                     (rn (get-text-property (point) 'omnidiff-new-line))
                     (rl (get-text-property (point) 'omnidiff-line))
                     (do (and (integerp old-ln) (integerp ro) (abs (- ro old-ln))))
                     (dn (and (integerp new-ln) (integerp rn) (abs (- rn new-ln))))
                     (match (cond
                             ((and (eq side 'before) do) (cons 0 do))
                             ((and (eq side 'after) dn) (cons 0 dn))
                             ((and (eq side 'both) (or dn do)) (cons 0 (or dn do)))
                             (dn (cons 1 dn))
                             (do (cons 1 do))
                             ((integerp rl) (cons 2 (abs (- rl any)))))))
                (when (and match
                           (or (< (car match) bt)
                               (and (= (car match) bt) (< (cdr match) bd))))
                  (setq bt (car match) bd (cdr match) best-pos (point)))))
            (forward-line 1)))
        (when best-pos
          (goto-char best-pos)
          (beginning-of-line)
          (when (and (eq side 'after)
                     (not (eq (get-text-property (point) 'omnidiff-side) 'after)))
            (cl-loop with eol = (line-end-position)
                     for s = (point) then (next-single-property-change
                                           s 'omnidiff-side nil eol)
                     while (< s eol)
                     when (eq (get-text-property s 'omnidiff-side) 'after)
                     return (goto-char s)))
          (when (invisible-p (point))
            (let ((ov (get-text-property fpos 'omnidiff-body-ov)))
              (if (and ov (overlay-buffer ov) (overlay-get ov 'invisible))
                  (omnidiff--set-overlay-folded ov nil)
                (goto-char fpos)))
            (when (invisible-p (point))
              (goto-char fpos))))))))

(defun omnidiff--rerun (&rest opts)
  "Re-run the recorded Git diff command in the current buffer with OPTS."
  (let ((cmd (or (omnidiff-git-effective-command)
                 (user-error "No omnidiff command recorded for this buffer"))))
    (cl-flet ((opt (k d) (if (plist-member opts k) (plist-get opts k) d)))
      (omnidiff-run
       (current-buffer) cmd
       (omnidiff-git-effective-label)
       (omnidiff-git-effective-repo-dir)
       (opt :preset (omnidiff-git-effective-preset))
       :status-message (plist-get opts :msg)
       :preserve-state-p (plist-get opts :preserve-img)
       :navigation omnidiff--navigation
       :whole-updates (opt :whole (omnidiff-git-effective-whole-updates))
       :paint-reindent-moves
       (opt :reindent (omnidiff-git-effective-paint-reindent-moves))))))

(defun omnidiff--toggle-engine-option (kw flag cur)
  "Toggle boolean CLI option KW (displayed as FLAG) from CUR and re-run."
  (let ((next (not cur)))
    (omnidiff--rerun :preserve-img t kw next
                     :msg (format "Omnidiff %s: %s..." flag
                                  (if next "on" "off")))))

(defun omnidiff-next-hunk ()
  "Jump to next diff hunk."
  (interactive)
  (omnidiff-render-prepare-hunk-jump 1)
  (omnidiff--jump 'omnidiff-hunk 1))

(defun omnidiff-prev-hunk ()
  "Jump to previous diff hunk."
  (interactive)
  (omnidiff-render-prepare-hunk-jump -1)
  (omnidiff--jump 'omnidiff-hunk -1))

(defun omnidiff-next-file ()
  "Jump to next file card."
  (interactive)
  (omnidiff--jump 'omnidiff-file-header 1))

(defun omnidiff-prev-file ()
  "Jump to previous file card."
  (interactive)
  (omnidiff--jump 'omnidiff-file-header -1))

(defun omnidiff-toggle-fold ()
  "Toggle folding of the current file (on header) or current hunk (in body)."
  (interactive)
  (let* ((pt (point))
         (hov (or (get-text-property pt 'omnidiff-hunk-ov)
                  (cl-find-if (lambda (ov) (overlay-get ov 'omnidiff-hunk-ov))
                              (overlays-at pt))
                  (and (> pt (point-min))
                       (cl-find-if (lambda (ov)
                                     (and (overlay-get ov 'omnidiff-hunk-ov)
                                          (overlay-get ov 'invisible)))
                                   (overlays-at (1- pt)))))))
    (cl-flet ((flip (ov &optional spec face jump)
                (let ((hidden (not (overlay-get ov 'invisible))))
                  (omnidiff--set-overlay-folded ov hidden spec face)
                  (when (and hidden jump) (goto-char jump)))))
      (cond
       ((get-text-property pt 'omnidiff-file-header)
        (when-let* ((ov (get-text-property (line-beginning-position)
                                           'omnidiff-body-ov)))
          (flip ov)))
       (hov
        (flip hov 'omnidiff-hunk-fold 'omnidiff-hunk-accent
              (or (omnidiff-render-overlay-header-pos hov) (overlay-start hov))))
       ((when-let* ((hdr (omnidiff-render-file-header-pos-at pt))
                    (ov (get-text-property hdr 'omnidiff-body-ov)))
          (flip ov nil nil hdr)))))))

(defun omnidiff-toggle-fold-all ()
  "Toggle folding across all files in the omnidiff buffer."
  (interactive)
  (omnidiff--toggle-overlays
   (cl-remove-if-not (lambda (ov) (overlay-get ov 'omnidiff-file-body))
                     (overlays-in (point-min) (point-max)))))

(defun omnidiff-toggle-fold-trivial ()
  "Toggle folding of file cards with trivial semantic summaries."
  (interactive)
  (let ((triv '(whitespace-only comment-only refactor-moved-only no-changes))
        (tgts (make-hash-table :test #'equal))
        ovs)
    (when omnidiff--diff
      (dolist (f (omnidiff-diff-files omnidiff--diff))
        (when (memq (omnidiff-engine-file-summary f) triv)
          (puthash (omnidiff-file-target-path f) t tgts))))
    (omnidiff--each-file-header
     (lambda (pos)
       (when-let* ((ov (get-text-property pos 'omnidiff-body-ov)))
         (let ((obj (get-text-property pos 'omnidiff-file-obj))
               (rel (get-text-property pos 'omnidiff-file)))
           (when (if (omnidiff-file-p obj)
                     (memq (omnidiff-engine-file-summary obj) triv)
                   (and rel (gethash rel tgts)))
             (push ov ovs))))))
    (if (null ovs)
        (message "No trivial file cards to fold")
      (message "%s %d trivial %s"
               (if (omnidiff--toggle-overlays ovs) "Folded" "Unfolded")
               (length ovs)
               (if (= (length ovs) 1) "file" "files")))))

(defun omnidiff-toggle-reviewed ()
  "Toggle reviewed status for the file at point in Overview."
  (interactive)
  (let ((file (omnidiff--file-at-point)))
    (unless (and file (omnidiff--nonempty-string-p (omnidiff-file-target-path file)))
      (user-error "No file at point"))
    (let* ((tgt (omnidiff-file-target-path file))
           (new (not (omnidiff--file-reviewed-p tgt)))
           (files (and omnidiff--diff (omnidiff-diff-files omnidiff--diff)))
           (tot (cl-count-if
                 (lambda (f)
                   (omnidiff--nonempty-string-p (omnidiff-file-target-path f)))
                 files))
           (rc (progn
                 (omnidiff--set-file-reviewed file new)
                 (omnidiff-render-reviewed-count))))
      (cond
       ((not new)
        (message "Unmarked %s (%d/%d reviewed)" tgt rc tot))
       ((when-let* ((next (omnidiff--next-unreviewed files file)))
          (when-let* ((p (omnidiff--find-file-header-pos next)))
            (goto-char p))
          (message "Reviewed %s (%d/%d) — next: %s"
                   tgt rc tot (omnidiff-file-target-path next))))
       (t
        (when-let* ((hdr (omnidiff--find-file-header-pos file)))
          (when (invisible-p (point)) (goto-char hdr)))
        (message "All %d %s reviewed!" tot (if (= tot 1) "file" "files"))))
      new)))

(defun omnidiff-help ()
  "Open context-aware transient menu for `omnidiff-mode'."
  (interactive)
  (let ((img (and (featurep 'omnidiff-image) (omnidiff-image-card-ov-at))))
    (cond
     ((not noninteractive)
      (call-interactively (if img #'omnidiff-image-menu #'omnidiff-overview-menu)))
     (img
      (message (concat "Image: 1-3/i mode · b flip · h/l adjust · +/-/0 zoom"
                       " · r regions · o open · L load · q quit")))
     (t
      (message (concat "Overview: d Dual · R reviewed · n/p hunk · ]/[ file"
                       " · TAB fold · RET open · w wrap · g refresh · q quit"))))))

(defun omnidiff--jump-container-member (member cf)
  "Inspect container MEMBER belonging to container file CF."
  (let* ((cont (omnidiff-engine-file-container cf))
         (fam (and cont (omnidiff-json-container-family cont)))
         (key (omnidiff-json-container-member-key member))
         (dir (or omnidiff--repo-dir default-directory)))
    (pcase fam
      ('archives (omnidiff--drilldown-archive-member cf key dir omnidiff--command))
      ('documents (omnidiff--drilldown-pdf-page cf key dir omnidiff--command))
      (_
       (let ((detail (omnidiff-render-format-container-detail
                      (omnidiff-json-container-member-detail-kind member)
                      (omnidiff-json-container-member-detail member))))
         (message "%s member `%s' (%s)%s — M-x omnidiff-open-in-tui for native inspection"
                  (omnidiff-render-container-family-label fam)
                  key
                  (omnidiff-json-container-member-status member)
                  (if (omnidiff--nonempty-string-p detail)
                      (concat ": " detail)
                    "")))))
    t))

(defun omnidiff--jump-source-line ()
  "Visit the working-tree source line (or before-blob) at point."
  (let* ((pos (point))
         (rel (get-text-property pos 'omnidiff-file))
         (new-ln (get-text-property pos 'omnidiff-new-line))
         (old-ln (get-text-property pos 'omnidiff-old-line))
         (before-only (and (null new-ln)
                           (eq (get-text-property pos 'omnidiff-side) 'before)))
         (nearest-new
          (when-let* ((_ before-only)
                      (hdr (omnidiff-render-file-header-pos-at pos)))
            (save-excursion
              (goto-char hdr)
              (forward-line 1)
              (cl-loop with end = (omnidiff--card-end hdr)
                       with best = nil
                       with bd = most-positive-fixnum
                       while (< (point) end)
                       for nl = (get-text-property (point) 'omnidiff-new-line)
                       when (and (integerp nl) (< (abs (- (point) pos)) bd))
                       do (setq bd (abs (- (point) pos)) best nl)
                       do (forward-line 1)
                       finally return best))))
         (tln (or (and (integerp new-ln) new-ln)
                  (and before-only nearest-new)
                  (let ((fb (get-text-property pos 'omnidiff-line)))
                    (and (integerp fb) fb)))))
    (unless (omnidiff--nonempty-string-p rel)
      (user-error "No source file at point"))
    (let* ((dir (or omnidiff--repo-dir default-directory))
           (full (omnidiff-engine-expand-repo-path rel dir)))
      (if (not (file-exists-p full))
          (unless (when-let* ((entry (or (omnidiff--file-at-point)
                                         (omnidiff--find-file rel))))
                    (omnidiff-image-open-blob-other-window entry 'before dir))
            (user-error "File does not exist on disk: %s" rel))
        (find-file-other-window full)
        (when (integerp tln)
          (goto-char (point-min))
          (forward-line (1- tln))
          (recenter))
        (when (and before-only (integerp old-ln))
          (if nearest-new
              (message "Deleted line (old L%d); jumped to nearest line L%d"
                       old-ln nearest-new)
            (message "Old-side line L%d has no working-tree target" old-ln)))))))

(defun omnidiff-jump-to-source ()
  "Inspect container member, open Dual on text header, or visit source."
  (interactive)
  (cond
   ((when-let* ((m (get-text-property (point) 'omnidiff-container-member))
                (cf (get-text-property (point) 'omnidiff-container-file)))
      (omnidiff--jump-container-member m cf)))
   ((and (featurep 'omnidiff-image) (omnidiff-image-jump-at-point)))
   ((and (get-text-property (point) 'omnidiff-file-header)
         (when-let* ((f (omnidiff--file-at-point)))
           (omnidiff--file-text-dual-p f)))
    (omnidiff-open-dual-at-point))
   (t (omnidiff--jump-source-line))))

(defun omnidiff-open-dual-at-point ()
  "Open the Dual semantic source viewer for the file at point in Overview."
  (interactive)
  (let* ((file (or (omnidiff--file-at-point) (user-error "No file at point")))
         (hdr (get-text-property (point) 'omnidiff-file-header))
         (st (omnidiff-file-status file))
         (ss (unless hdr (get-text-property (point) 'omnidiff-side)))
         (so (unless hdr (get-text-property (point) 'omnidiff-old-line)))
         (sn (unless hdr (get-text-property (point) 'omnidiff-new-line)))
         (sl (unless hdr (get-text-property (point) 'omnidiff-line)))
         (side (cond ((eq st 'deleted) 'before)
                     ((eq st 'added) 'after)
                     ((and (eq ss 'before) (integerp so)) 'before)
                     ((integerp (or sn sl)) 'after)
                     ((integerp so) 'before))))
    (omnidiff--open-dual (current-buffer) file
                         :target-side side
                         :target-line (if (eq side 'before) (or so sl) (or sn sl)))))

(defun omnidiff-toggle-wrap ()
  "Toggle line truncation in the omnidiff buffer."
  (interactive)
  (setq truncate-lines (not truncate-lines))
  (message "Omnidiff line wrap: %s" (if truncate-lines "truncated" "wrapped")))

(defun omnidiff-refresh ()
  "Re-run the current omnidiff command in place, preserving image states."
  (interactive)
  (omnidiff--rerun :preserve-img t))

(defun omnidiff-cycle-preset ()
  "Cycle omnidiff verbosity preset (`minimal' -> `full' -> `default')."
  (interactive)
  (let ((next (pcase (omnidiff-git-effective-preset)
                ('minimal 'full)
                ('full 'default)
                (_ 'minimal))))
    (omnidiff--rerun :preset next :msg (format "Omnidiff preset: %s..." next))))

(defun omnidiff-toggle-whole-updates ()
  "Toggle `--whole-updates' for this omnidiff buffer and re-run."
  (interactive)
  (omnidiff--toggle-engine-option
   :whole "--whole-updates" (omnidiff-git-effective-whole-updates)))

(defun omnidiff-toggle-paint-reindent-moves ()
  "Toggle `--paint-reindent-moves' for this omnidiff buffer and re-run."
  (interactive)
  (omnidiff--toggle-engine-option
   :reindent "--paint-reindent-moves"
   (omnidiff-git-effective-paint-reindent-moves)))

(defun omnidiff--file-text-dual-p (file)
  "Return non-nil when `omnidiff-file' FILE is a non-binary text file."
  (let ((pic (omnidiff-engine-file-picture file)))
    (and (omnidiff--nonempty-string-p (omnidiff-file-target-path file))
         (not (omnidiff-file-too-large-p file))
         (null (omnidiff-engine-file-container file))
         (or (null pic) (omnidiff-picture-svg-p pic))
         (not (omnidiff-engine-file-binary-p file)))))

(defun omnidiff--file-at-point ()
  "Return the `omnidiff-file' at point in this Overview buffer, or nil."
  (let* ((hdr (omnidiff-render-file-header-pos-at (point)))
         (obj (or (get-text-property (point) 'omnidiff-file-obj)
                  (and hdr (get-text-property hdr 'omnidiff-file-obj)))))
    (if (omnidiff-file-p obj)
        obj
      (when omnidiff--diff
        (or (when-let* ((rel (or (get-text-property (point) 'omnidiff-file)
                                 (and hdr (get-text-property hdr 'omnidiff-file)))))
              (omnidiff--find-file rel))
            (car (omnidiff-diff-files omnidiff--diff)))))))

(defun omnidiff--worktree-after-path (file repo-dir &optional cmd)
  "Return working-tree path for FILE's AFTER side when applicable, else nil."
  (let* ((tgt (omnidiff-file-target-path file))
         (ec (or cmd omnidiff--command))
         (full (when (and repo-dir (omnidiff--nonempty-string-p tgt))
                 (omnidiff-engine-expand-repo-path tgt repo-dir))))
    (when (and (not (eq (omnidiff-file-status file) 'deleted))
               (not (equal (omnidiff-file-new-mode file) "120000"))
               full
               (not (file-symlink-p full))
               (file-regular-p full)
               (or (omnidiff-engine-unstaged-worktree-diff-p ec)
                   (equal (nth 2 ec) "ls-files")
                   (and (null (omnidiff-file-new-oid file))
                        (equal (nth 2 ec) "diff")
                        (not (member "--cached" ec))
                        (not (member "--staged" ec)))))
      full)))

(defun omnidiff--materialize-sides (file repo-dir tmpdir &optional cmd)
  "Materialize `(BEFORE-PATH . AFTER-PATH)' for FILE under TMPDIR."
  (cl-flet ((wsrc (tag path src)
              (let ((dest (omnidiff-git-blob-dest tag path tmpdir)))
                (with-temp-buffer
                  (insert src)
                  (let ((coding-system-for-write 'utf-8-unix)
                        (write-region-inhibit-fsync t))
                    (write-region (point-min) (point-max) dest nil 'silent)))
                dest)))
    (pcase-let* (((cl-struct omnidiff-file
                             status path target-path
                             (before-disk-path bd) (after-disk-path ad)
                             old-oid new-oid new-mode
                             (before-source bs) (after-source as))
                  file)
                 (wt (omnidiff--worktree-after-path file repo-dir cmd))
                 (fa (when (and repo-dir (omnidiff--nonempty-string-p target-path))
                       (omnidiff-engine-expand-repo-path target-path repo-dir))))
      (cons (cond ((eq status 'added) "/dev/null")
                  ((and (stringp bd) (file-exists-p bd)) bd)
                  ((omnidiff-git-cat-blob-to-file
                    old-oid path repo-dir tmpdir "before"))
                  ((stringp bs) (wsrc "before-src" path bs))
                  (t "/dev/null"))
            (cond ((eq status 'deleted) "/dev/null")
                  ((and (stringp ad) (file-exists-p ad)) ad)
                  (wt wt)
                  ((omnidiff-git-cat-blob-to-file
                    new-oid target-path repo-dir tmpdir "after"))
                  ((and fa (file-symlink-p fa))
                   (omnidiff-git-write-small-temp
                    (omnidiff-git-blob-dest "after-sym" target-path tmpdir)
                    (encode-coding-string (file-symlink-p fa) 'utf-8)))
                  ((and fa (not (equal new-mode "120000")) (file-regular-p fa)) fa)
                  ((stringp as) (wsrc "after-src" target-path as))
                  (t "/dev/null"))))))

(defun omnidiff--validate-text-dual-file (file)
  "Signal a `user-error' if FILE cannot be opened in the Dual text viewer."
  (let ((pic (omnidiff-engine-file-picture file))
        (tgt (omnidiff-file-target-path file)))
    (cond
     ((omnidiff-file-too-large-p file)
      (user-error "File exceeds blob size limit; use M-x omnidiff-open-in-tui"))
     ((omnidiff-engine-file-container file)
      (user-error "Cannot open container %s in Dual (use RET on a member)" tgt))
     ((and pic (not (omnidiff-picture-svg-p pic)))
      (user-error "Cannot open image %s in Dual (use image keys)" tgt))
     ((not (omnidiff--file-text-dual-p file))
      (user-error "Cannot open binary file %s in Dual" tgt)))))

(defun omnidiff--ensure-dual-sources (file repo-dir cmd preset whole reindent
                                           dirty ebuf add del wt)
  "Return `(JDIFF BEFORE-SRC AFTER-SRC)' for FILE, materializing if needed."
  (let ((jdiff (omnidiff-file-json-diff file))
        (b-src (omnidiff-file-before-source file))
        (a-src (omnidiff-file-after-source file)))
    (when (or (null jdiff) dirty
              (and (not add) (not (stringp b-src)))
              (and (not del) (not wt) (not (stringp a-src))))
      (omnidiff-engine-with-tmpdir (tmpdir nil "omnidiff-dual-mat-")
        (let* ((sides (omnidiff--materialize-sides file repo-dir tmpdir cmd))
               (bf (car sides))
               (af (if dirty
                       (omnidiff-engine-write-temp-for-buffer
                        ebuf tmpdir (omnidiff-file-target-path file))
                     (cdr sides)))
               (comp (omnidiff-engine-run-pair bf af preset nil whole reindent)))
          (cl-flet ((dec (p s)
                      (if (omnidiff--dev-null-p p)
                          ""
                        (omnidiff-engine-read-file-decoded
                         p (omnidiff-json-side-encoding s)))))
            (setq jdiff comp
                  b-src (dec bf (omnidiff-json-diff-before comp))
                  a-src (dec af (omnidiff-json-diff-after comp))))
          (unless dirty
            (setf (omnidiff-file-json-diff file) jdiff
                  (omnidiff-file-before-source file) b-src
                  (omnidiff-file-after-source file) a-src)))))
    (list jdiff b-src a-src)))

(defun omnidiff--dual-nav-callbacks (ov-buf file diff tfs idx total navigation deferred)
  "Build navigation and review callback plist connecting Dual back to OV-BUF."
  (let ((tgt (omnidiff-file-target-path file)))
    (cl-flet ((in-ov (fn)
                (when (buffer-live-p ov-buf)
                  (with-current-buffer ov-buf (funcall fn))))
              (step (d s)
                (cond
                 ((not (buffer-live-p ov-buf))
                  (message "Overview buffer is no longer open"))
                 ((<= total 1) (message "Only one text file in diff"))
                 (t (omnidiff--open-dual ov-buf (nth (mod (+ idx d) total) tfs)
                                         :reuse-session s)))))
      (append
       navigation
       (list :file-index (1+ idx) :file-total total
             :next-file (lambda (s) (step 1 s))
             :prev-file (lambda (s) (step -1 s))
             :open-overview
             (lambda (s)
               (omnidiff-dual-close s t)
               (unless (buffer-live-p ov-buf)
                 (user-error "Overview buffer is no longer open"))
               (if deferred
                   (omnidiff--present-overview ov-buf diff)
                 (pop-to-buffer ov-buf))
               (in-ov (lambda () (omnidiff--restore-location file nil nil nil nil))))
             :reviewed-p (lambda () (in-ov (lambda () (omnidiff--file-reviewed-p tgt))))
             :review-progress
             (lambda ()
               (in-ov (lambda ()
                        (cons (omnidiff-render-reviewed-count)
                              (if deferred total omnidiff--file-count)))))
             :toggle-reviewed
             (lambda ()
               (unless (buffer-live-p ov-buf)
                 (user-error "Overview buffer is no longer open"))
               (in-ov (lambda ()
                        (omnidiff--set-file-reviewed
                         file (not (omnidiff--file-reviewed-p tgt))))))
             :next-unreviewed
             (lambda (s)
               (when-let* ((nf (in-ov
                                (lambda ()
                                  (let ((cur-tfs
                                         (when omnidiff--diff
                                           (cl-remove-if-not
                                            #'omnidiff--file-text-dual-p
                                            (omnidiff-diff-files omnidiff--diff)))))
                                    (omnidiff--next-unreviewed cur-tfs file))))))
                 (omnidiff--open-dual ov-buf nf :reuse-session s)
                 nf)))))))

(cl-defun omnidiff--open-dual (ov-buf file &key reuse-session target-line
                                      target-side deferred)
  "Open FILE from Overview buffer OV-BUF in the native Dual source viewer."
  (omnidiff--validate-text-dual-file file)
  (pcase-let* ((`(,diff ,repo-dir ,cmd ,preset ,whole ,reindent)
                (with-current-buffer ov-buf
                  (list omnidiff--diff
                        (or omnidiff--repo-dir default-directory)
                        omnidiff--command
                        (omnidiff-git-effective-preset)
                        (omnidiff-git-effective-whole-updates)
                        (omnidiff-git-effective-paint-reindent-moves))))
               (navigation (when (buffer-live-p ov-buf)
                             (with-current-buffer ov-buf
                               (when omnidiff--navigation
                                 (funcall omnidiff--navigation file)))))
               (labels (plist-get navigation :labels))
               (tfs (when diff
                      (cl-remove-if-not #'omnidiff--file-text-dual-p
                                        (omnidiff-diff-files diff))))
               (idx (or (cl-position file tfs :test #'eq) 0))
               (total (max 1 (length tfs)))
               (tgt (omnidiff-file-target-path file))
               (st (omnidiff-file-status file))
               (add (eq st 'added))
               (del (eq st 'deleted))
               (wt (omnidiff--worktree-after-path file repo-dir cmd))
               (ebuf (when wt (find-buffer-visiting wt)))
               (dirty (and ebuf (buffer-modified-p ebuf)))
               (`(,jdiff ,b-src ,a-src)
                (omnidiff--ensure-dual-sources
                 file repo-dir cmd preset whole reindent dirty ebuf add del wt)))
    (omnidiff-dual-open
     :before-path (if add "/dev/null" (omnidiff-file-before-disk-path file))
     :after-path (if del "/dev/null" (or wt (omnidiff-file-after-disk-path file)))
     :before-source (unless add (or b-src ""))
     :after-source (unless del (or a-src ""))
     :after-buffer (when dirty ebuf)
     :before-label (cond (add "/dev/null")
                         (labels (format "%s: %s" (car labels)
                                         (omnidiff-file-path file)))
                         ((eq st 'renamed) (omnidiff-file-path file))
                         (t tgt))
     :after-label (cond (del "/dev/null")
                        (labels (format "%s: %s" (cdr labels) tgt))
                        (t tgt))
     :display-path tgt :json-diff jdiff :preset preset
     :whole-updates whole :paint-reindent-moves reindent
     :editable-after (and wt t)
     :initial-side target-side :reuse-session reuse-session
     :initial-line (when (and (integerp target-line) (> target-line 0))
                     target-line)
     :nav-callbacks (omnidiff--dual-nav-callbacks
                     ov-buf file diff tfs idx total navigation deferred))))

(defun omnidiff--present-overview (buffer diff &optional saved-loc)
  "Render DIFF only when BUFFER is actually requested as an Overview."
  (pop-to-buffer buffer)
  (with-current-buffer buffer
    (let ((kept (when (hash-table-p omnidiff--reviewed-files)
                  (let ((tbl (make-hash-table :test #'equal)) paths)
                    (dolist (f (omnidiff-diff-files diff))
                      (let* ((tp (omnidiff-file-target-path f))
                             (prev (gethash tp omnidiff--reviewed-files)))
                        (when (and prev
                                   (equal prev (omnidiff-engine-file-signature f)))
                          (puthash tp prev tbl)
                          (push tp paths))))
                    (setq omnidiff--reviewed-files
                          (when (> (hash-table-count tbl) 0) tbl))
                    (nreverse paths)))))
      (omnidiff-render-buffer diff kept))
    (when (car saved-loc)
      (apply #'omnidiff--restore-location saved-loc))
    (run-hooks 'omnidiff-after-diff-hook)))

(defun omnidiff-finalize-git-render (buffer diff saved-loc auto-open on-ready final-msg)
  "Dispatch an async Git result without rendering a hidden Overview."
  (when (and final-msg (equal (current-message) final-msg))
    (message nil))
  (let* ((files (omnidiff-diff-files diff))
         (first (car files)))
    (cond
     (on-ready (funcall on-ready buffer diff))
     ((and auto-open first (not (cdr files))
           (omnidiff--file-text-dual-p first)
           (omnidiff-file-json-diff first)
           (not (get-buffer-window buffer t)))
      (omnidiff--open-dual buffer first :deferred t))
     (t (omnidiff--present-overview buffer diff saved-loc)))))

(defun omnidiff--open-solo (file label dir &optional owned-tmpdir)
  "Render a single `omnidiff-file' FILE in a dedicated Overview buffer."
  (let ((buf (get-buffer-create (format "*omnidiff: %s*" label)))
        (diff (make-omnidiff-diff :files (list file))))
    (with-current-buffer buf
      (unless (derived-mode-p 'omnidiff-mode) (omnidiff-mode))
      (omnidiff--cleanup-buffer)
      (when owned-tmpdir (push owned-tmpdir omnidiff--owned-tmpdirs))
      (setq default-directory (or dir default-directory)
            omnidiff--command nil
            omnidiff--repo-dir (or dir default-directory)
            omnidiff--label label
            omnidiff--preset omnidiff-default-preset
            omnidiff--navigation nil
            omnidiff--diff diff
            omnidiff--reviewed-files nil))
    (pop-to-buffer buf)
    (with-current-buffer buf (omnidiff-render-buffer diff))
    buf))

(cl-defun omnidiff--open-pair (b-abs a-abs jdiff
                                     &key display-path before-label after-label
                                     dir preset
                                     (whole-updates omnidiff-whole-updates)
                                     (paint-reindent-moves
                                      omnidiff-paint-reindent-moves)
                                     editable-after force-editable owned-tmpdir
                                     after-buffer
                                     (dual-before-path 'auto)
                                     (dual-after-path 'auto)
                                     before-null-empty before-source after-source)
  "Open a computed file pair B-ABS / A-ABS with JDIFF in image, solo, or Dual."
  (let* ((bn (omnidiff--dev-null-p b-abs))
         (an (omnidiff--dev-null-p a-abs))
         (pic (omnidiff-json-diff-picture jdiff))
         (disp (or display-path
                   (if (and (not bn) (not an))
                       (format "%s vs %s"
                               (file-name-nondirectory b-abs)
                               (file-name-nondirectory a-abs))
                     (file-name-nondirectory (if bn a-abs b-abs))))))
    (cond
     (pic
      (omnidiff--open-solo
       (omnidiff-image-make-file-from-paths b-abs a-abs pic disp)
       disp dir owned-tmpdir))
     ((or (omnidiff-json-diff-container jdiff)
          (omnidiff-json-diff-binary-p jdiff))
      (omnidiff--open-solo
       (omnidiff-git-file-from-json
        disp b-abs a-abs disp jdiff nil nil nil nil
        (unless bn b-abs) (unless an a-abs))
       disp dir owned-tmpdir))
     (t
      (cl-flet ((dec (p s)
                  (omnidiff-engine-read-file-decoded
                   p (omnidiff-json-side-encoding s))))
        (let* ((b-src (cond (bn (when before-null-empty ""))
                            ((stringp before-source) before-source)
                            (t (dec b-abs (omnidiff-json-diff-before jdiff)))))
               (a-src (unless (or after-buffer an)
                        (if (stringp after-source)
                            after-source
                          (dec a-abs (omnidiff-json-diff-after jdiff)))))
               (bp (if (eq dual-before-path 'auto)
                       (if owned-tmpdir (when bn "/dev/null") b-abs)
                     dual-before-path))
               (ap (if (eq dual-after-path 'auto)
                       (if owned-tmpdir (when an "/dev/null") a-abs)
                     dual-after-path))
               (ed (or force-editable
                       (and editable-after ap
                            (not (omnidiff--dev-null-p ap))
                            (not (file-symlink-p ap))
                            (file-regular-p ap)
                            (file-writable-p ap))))
               (sess (omnidiff-dual-open
                      :before-path bp :after-path ap
                      :before-source b-src :after-source a-src
                      :after-buffer after-buffer
                      :before-label (or before-label
                                        (if bn "/dev/null"
                                          (file-name-nondirectory b-abs)))
                      :after-label (or after-label
                                       (if an "/dev/null"
                                         (file-name-nondirectory a-abs)))
                      :display-path disp :json-diff jdiff
                      :preset (or preset omnidiff-default-preset)
                      :whole-updates (and whole-updates t)
                      :paint-reindent-moves (and paint-reindent-moves t)
                      :editable-after ed)))
          (when owned-tmpdir
            (omnidiff-engine-delete-dirs (list owned-tmpdir)))
          sess))))))

(defvar-keymap omnidiff-mode-map
  :parent special-mode-map
  "d" #'omnidiff-open-dual-at-point
  "RET" #'omnidiff-jump-to-source
  "?" #'omnidiff-help
  "g" #'omnidiff-refresh
  "n" #'omnidiff-next-hunk
  "p" #'omnidiff-prev-hunk
  "]" #'omnidiff-next-file
  "[" #'omnidiff-prev-file
  "N" #'omnidiff-next-file
  "P" #'omnidiff-prev-file
  "TAB" #'omnidiff-toggle-fold
  "<backtab>" #'omnidiff-toggle-fold-all
  "F" #'omnidiff-toggle-fold-trivial
  "R" #'omnidiff-toggle-reviewed
  "m" #'omnidiff-cycle-preset
  "w" #'omnidiff-toggle-wrap
  "W" #'omnidiff-toggle-whole-updates
  "I" #'omnidiff-toggle-paint-reindent-moves)

;;;###autoload
(define-derived-mode omnidiff-mode special-mode "Omnidiff"
  "Major mode for viewing styled content-aware diffs from `omnidiff'."
  (buffer-disable-undo)
  (cursor-intangible-mode 1)
  (setq-local truncate-lines t
              line-spacing omnidiff-line-spacing
              cursor-in-non-selected-windows nil
              face-remapping-alist
              (assq-delete-all 'header-line face-remapping-alist))
  (face-remap-add-relative 'header-line 'omnidiff-header-line)
  (add-to-invisibility-spec 'omnidiff-fold)
  (add-to-invisibility-spec 'omnidiff-hunk-fold)
  (dolist (hook '(kill-buffer-hook change-major-mode-hook))
    (add-hook hook #'omnidiff--cleanup-buffer nil t)))

(defun omnidiff--ensure-mode ()
  "Activate `omnidiff-mode' in the current buffer if not already active."
  (unless (derived-mode-p 'omnidiff-mode)
    (omnidiff-mode)))

(defun omnidiff--read-rev ()
  "Prompt for a Git revision defaulting to HEAD."
  (read-string "Revision (default HEAD): " nil nil "HEAD"))

(defun omnidiff--run-git (buf-name subcmd args label files)
  "Launch `omnidiff-run' for Git SUBCMD and ARGS in BUF-NAME."
  (omnidiff-run
   (get-buffer-create buf-name)
   `("git" "--no-pager" ,subcmd "--ext-diff"
     ,@args ,@(when files (cons "--" files)))
   (if files (format "%s (%d files)" label (length files)) label)
   nil nil
   :auto-open (eq omnidiff-single-file-entry 'auto)))

(defun omnidiff--run-default-pair (before after)
  "Run `omnidiff-engine-run-pair' on BEFORE and AFTER using default options."
  (omnidiff-engine-run-pair before after omnidiff-default-preset nil
                            omnidiff-whole-updates
                            omnidiff-paint-reindent-moves))

;;;###autoload
(defun omnidiff-show (rev &optional files)
  "Review a Git revision REV, optionally restricted to FILES."
  (interactive (list (omnidiff--read-rev)))
  (unless rev (user-error "No revision specified"))
  (omnidiff--run-git (concat "*git show omnidiff " rev "*")
                     "show" (list rev) (format "show %s" rev) files))

;;;###autoload
(defun omnidiff-diff (&optional arg files)
  "Review a Git diff, or use the file and selection in a Magit buffer."
  (interactive
   (when (and current-prefix-arg (not (derived-mode-p 'magit-mode)))
     (let ((range (read-string "Git range (empty for unstaged): ")))
       (unless (string-empty-p range) (list range)))))
  (if (and (called-interactively-p 'interactive) (derived-mode-p 'magit-mode))
      (call-interactively #'omnidiff-magit)
    (omnidiff--run-git
     (concat "*git diff omnidiff" (if arg (concat " " arg) "") "*")
     "diff" (when arg (list arg))
     (pcase arg ('nil "unstaged") ("--cached" "staged") (_ arg))
     files)))

;;;###autoload
(defun omnidiff-files (before after)
  "Compare any two files BEFORE and AFTER on disk with `omnidiff'."
  (interactive
   (let* ((a (read-file-name
              "Before file: " nil buffer-file-name t
              (when buffer-file-name (file-name-nondirectory buffer-file-name)))))
     (list a (read-file-name
              (format "After file (compare %s with): " (file-name-nondirectory a))
              (file-name-directory a) nil t))))
  (cl-flet ((norm (p)
              (if (or (null p) (string-empty-p p) (omnidiff--dev-null-p p))
                  "/dev/null"
                (expand-file-name p))))
    (let* ((ba (norm before)) (aa (norm after))
           (bn (omnidiff--dev-null-p ba)) (an (omnidiff--dev-null-p aa)))
      (dolist (p (list (list "Before" before ba bn) (list "After" after aa an)))
        (unless (or (nth 3 p)
                    (and (file-exists-p (nth 2 p))
                         (not (file-directory-p (nth 2 p)))))
          (user-error "%s file does not exist or is a directory: %s"
                      (nth 0 p) (nth 1 p))))
      (let* ((abuf (unless an (find-buffer-visiting aa)))
             (dirty (and (buffer-live-p abuf) (buffer-modified-p abuf)))
             (snap (when dirty (make-temp-file "omnidiff-files-" t)))
             transferred)
        (unwind-protect
            (let* ((adiff (if dirty
                              (omnidiff-engine-write-temp-for-buffer abuf snap aa)
                            aa))
                   (bb (if bn "/dev/null" (file-name-nondirectory ba)))
                   (ab (if an "/dev/null" (file-name-nondirectory aa)))
                   (same (and (not bn) (not an) (string= bb ab)))
                   (res (omnidiff--open-pair
                         ba adiff (omnidiff--run-default-pair ba adiff)
                         :display-path (cond (bn ab) (an bb) (same ab)
                                             (t (format "%s vs %s" bb ab)))
                         :before-label (if same (abbreviate-file-name ba) bb)
                         :after-label (if same (abbreviate-file-name aa) ab)
                         :dir (or (file-name-directory (if an ba aa))
                                  default-directory)
                         :editable-after t :owned-tmpdir snap
                         :after-buffer (when dirty abuf)
                         :dual-before-path (if dirty ba 'auto)
                         :dual-after-path (if dirty aa 'auto))))
              (setq transferred t)
              res)
          (when (and (not transferred) snap)
            (omnidiff-engine-delete-dirs (list snap))))))))

;;;###autoload
(defun omnidiff-buffers (buf-before buf-after)
  "Compare two live Emacs buffers BUF-BEFORE and BUF-AFTER in Dual viewer."
  (interactive
   (let* ((cur (current-buffer))
          (other (other-buffer cur t)))
     (list (get-buffer (read-buffer "Before buffer: "
                                    (and other (buffer-name other)) t))
           (get-buffer (read-buffer "After buffer: " (buffer-name cur) t)))))
  (let ((b1 (if (bufferp buf-before) buf-before (get-buffer buf-before)))
        (b2 (if (bufferp buf-after) buf-after (get-buffer buf-after))))
    (unless (buffer-live-p b1)
      (user-error "Before buffer is not live: %S" buf-before))
    (unless (buffer-live-p b2)
      (user-error "After buffer is not live: %S" buf-after))
    (when (eq b1 b2)
      (user-error "Cannot compare buffer %s with itself" (buffer-name b1)))
    (omnidiff-engine-with-tmpdir (tmpdir nil "omnidiff-buffers-")
      (omnidiff-dual-open
       :before-buffer b1 :after-buffer b2
       :before-path (buffer-file-name b1) :after-path (buffer-file-name b2)
       :before-label (buffer-name b1) :after-label (buffer-name b2)
       :display-path (format "%s vs %s" (buffer-name b1) (buffer-name b2))
       :json-diff (omnidiff--run-default-pair
                   (omnidiff-engine-write-temp-for-buffer b1 tmpdir)
                   (omnidiff-engine-write-temp-for-buffer b2 tmpdir))
       :preset omnidiff-default-preset
       :whole-updates omnidiff-whole-updates
       :paint-reindent-moves omnidiff-paint-reindent-moves
       :editable-after (not (with-current-buffer b2 buffer-read-only))))))

;;;###autoload
(defun omnidiff-buffer-vs-head (&optional rev)
  "Compare current file buffer against Git revision REV (default \"HEAD\")."
  (interactive (list (if current-prefix-arg (omnidiff--read-rev) "HEAD")))
  (let* ((cur (current-buffer))
         (file (or (buffer-file-name)
                   (user-error "Current buffer is not visiting a file")))
         (root (or (omnidiff-git-toplevel (file-name-directory file))
                   (user-error "File is not inside a Git repository: %s" file)))
         (rel (file-relative-name (file-truename file) (file-truename root)))
         (target-rev (if (omnidiff--nonempty-string-p rev) rev "HEAD")))
    (omnidiff-engine-with-tmpdir (tmpdir keep "omnidiff-vs-rev-")
      (let* ((bf (or (omnidiff-git-show-to-file target-rev rel root tmpdir "before")
                     "/dev/null"))
             (af (if (and (not (buffer-modified-p cur)) (file-regular-p file))
                     file
                   (omnidiff-engine-write-temp-for-buffer cur tmpdir rel)))
             (res (omnidiff--open-pair
                   bf af (omnidiff--run-default-pair bf af)
                   :display-path rel
                   :before-label (if (omnidiff--dev-null-p bf)
                                     "/dev/null (new file)"
                                   (format "%s:%s" target-rev rel))
                   :after-label (format "%s (live)" rel)
                   :dir root :owned-tmpdir tmpdir :after-buffer cur
                   :force-editable t
                   :dual-before-path (when (omnidiff--dev-null-p bf) "/dev/null")
                   :dual-after-path file
                   :before-null-empty t)))
        (setq keep t)
        res))))

(setq omnidiff-git-ensure-mode-function #'omnidiff--ensure-mode
      omnidiff-git-finalize-render-function #'omnidiff-finalize-git-render)

(provide 'omnidiff)
;;; omnidiff.el ends here
