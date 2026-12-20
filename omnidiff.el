;;; omnidiff.el --- Native Emacs viewer for omnidiff content-aware diffs -*- lexical-binding: t; -*-
;; Copyright (C) 2026 oatiz | GPL-3.0-or-later | https://github.com/oatiz/omnidiff.el
;; Author: oatiz <iamoatiz@gmail.com> | Version: 0.1.0 | Package-Requires: ((emacs "30.1")) | Keywords: vc, diff, tools
;;; Commentary:
;; Unified file checklist and native Dual source review.  Magit and the
;; upstream terminal viewer are optional, independently loaded adapters.
;;; Code:

(require 'cl-lib)
(eval-when-compile
  (dolist (p '((om--f . "omnidiff-file-") (om--ef . "omnidiff-engine-file-") (om--pic . "omnidiff-picture-")
               (om--jc . "omnidiff-json-container-") (om--jcm . "omnidiff-json-container-member-")
               (om--jd . "omnidiff-json-diff-")))
    (let ((pfx (cdr p))) (defalias (car p) (cons 'macro (lambda (o s) (list (intern (concat pfx (symbol-name s))) o))))))
  (defmacro om--reqs (&rest ls) `(progn ,@(mapcar (lambda (l) `(require ',l)) ls)))
  (defmacro om--defcmds (&rest ss) `(progn ,@(mapcar (lambda (s) `(defun ,(car s) ,(cadr s) ,(nth 2 s) (interactive) ,@(nthcdr 3 s))) ss)))
  (defmacro om--defcustoms (&rest ss)
    `(progn ,@(mapcar (lambda (s) `(defcustom ,(car s) ,(cadr s) ,(nth 2 s) :type ',(nth 3 s) :group 'omnidiff)) ss)))
  (defmacro om--ge (s) `(,(intern (format "omnidiff-git-effective-%s" s))))
  (defmacro om--p (prop &optional pos) `(get-text-property ,(or pos '(point)) ',(intern (format "omnidiff-%s" prop))))
  (defmacro om--ov (ov prop) `(overlay-get ,ov ',(intern (format "omnidiff-%s" prop))))
  (defmacro om--nullp (p) `(string= ,p "/dev/null")) (defmacro om--nonempty (s) `(and (stringp ,s) (not (string-empty-p ,s)))))

(defmacro om--with-tmpdir (spec &rest body) (let ((d (car spec)) (k (cadr spec)))
  `(let ((,d (make-temp-file ,(nth 2 spec) t)) ,@(when k (list k)))
     (unwind-protect (progn ,@body) ,(if k `(unless ,k (om--rm-dirs (list ,d))) `(om--rm-dirs (list ,d)))))))
(om--reqs subr-x text-property-search transient omnidiff-theme omnidiff-engine omnidiff-dual omnidiff-render omnidiff-git)
(declare-function omnidiff-image-cleanup "omnidiff-image" (&optional preserve-states-p))
(declare-function omnidiff-image-card-ov-at "omnidiff-image" (&optional pos))
(declare-function omnidiff-image-jump-at-point "omnidiff-image" ())
(declare-function omnidiff-image-menu "omnidiff-image" ())
(autoload 'omnidiff-image-open-blob-other-window "omnidiff-image")
(autoload 'omnidiff-image-make-file-from-paths "omnidiff-image")
(autoload 'omnidiff-magit "omnidiff-magit" nil t)
(autoload 'omnidiff-magit-setup "omnidiff-magit" nil t)
(autoload 'omnidiff-open-in-tui "omnidiff-tui" nil t)
(autoload 'omnidiff--drilldown-archive-member "omnidiff-container")
(autoload 'omnidiff--drilldown-pdf-page "omnidiff-container")

;;; Customization & UI buffer state
(om--defcustoms
 (omnidiff-line-spacing 0.15 "Buffer-local `line-spacing' used in `omnidiff-mode' buffers." (choice (const :tag "Default" nil) number))
 (omnidiff-archive-extract-max-bytes (* 64 1024 1024) "Max uncompressed bytes extracted per archive member drilldown (0 = none)." natnum))
(defvar-local omnidiff--owned-tmpdirs nil "Temp dirs owned by this buffer.")

;;; Navigation, Folding & Multi-file review
(defun om--jump (prop dir)
  (let* ((fwd (> dir 0))
         (m (save-excursion (when (get-text-property (point) prop)
              (if fwd (goto-char (or (next-single-property-change (point) prop) (point-max)))
                  (when (and (> (point) (point-min)) (get-text-property (1- (point)) prop))
                    (goto-char (or (previous-single-property-change (point) prop) (point-min))))))
              (cl-loop for x = (if fwd (text-property-search-forward prop) (text-property-search-backward prop))
                       while x unless (invisible-p (prop-match-beginning x)) return x))))
    (if (not m) (message "No %s %s" (if fwd "next" "previous") (if (eq prop 'omnidiff-hunk) "hunk" "file"))
      (goto-char (prop-match-beginning m)) (beginning-of-line)
      (when (get-buffer-window (current-buffer)) (recenter (if (eq prop 'omnidiff-file-header) 0 1))))))
(defun om--each-hdr (fn) (save-excursion (goto-char (point-min))
  (cl-loop for m = (text-property-search-forward 'omnidiff-file-header) while m do (funcall fn (prop-match-beginning m)))))
(defun om--card-end (hdr) (or (save-excursion (goto-char (or (next-single-property-change hdr 'omnidiff-file-header) (point-max)))
                                (when-let* ((m (text-property-search-forward 'omnidiff-file-header))) (prop-match-beginning m))) (point-max)))
(defun omnidiff--set-overlay-folded (ov hidden &optional invis-spec accent-face)
  "Set OV fold visibility to HIDDEN under INVIS-SPEC and ACCENT-FACE mark."
  (when (and (not hidden) (om--ov ov lazy-file)) (omnidiff-render-materialize-file-overlay ov))
  (overlay-put ov 'invisible (and hidden (or invis-spec 'omnidiff-fold)))
  (when-let* ((fov (om--ov ov fold-ov))) (overlay-put fov 'display (when hidden (propertize "▶" 'face (or accent-face 'omnidiff-file-accent))))))
(defun om--toggle-ovs (ovs)
  (let* ((open (cl-some (lambda (ov) (not (overlay-get ov 'invisible))) ovs)) (hdr (when open (omnidiff-render-file-header-pos-at (point)))))
    (if (or open (not (cl-some (lambda (ov) (om--ov ov lazy-file)) ovs))) (dolist (ov ovs) (omnidiff--set-overlay-folded ov open))
      (let ((gc-cons-threshold most-positive-fixnum) (gc-cons-percentage 0.8) (old-sz (- (point-max) (point-min))))
        (unless inhibit-modification-hooks (run-hook-with-args 'before-change-functions (point-min) (point-max)))
        (unwind-protect (let ((inhibit-modification-hooks t))
                          (omnidiff-render-call-with-batch-caches (lambda () (dolist (ov ovs) (omnidiff--set-overlay-folded ov nil)))))
          (unless inhibit-modification-hooks (run-hook-with-args 'after-change-functions (point-min) (point-max) old-sz)))))
    (when (and open hdr (invisible-p (point))) (goto-char hdr)) open))
(defun om--find-file (rel) (and omnidiff--diff (cl-find rel (omnidiff-diff-files omnidiff--diff) :key #'omnidiff-file-target-path :test #'equal)))
(defun om--rev-sig (file) (pcase-let (((cl-struct omnidiff-file status path target-path old-mode new-mode old-oid new-oid
                          before-source after-source note added removed updated moved) file))
    (if (or (and old-oid new-oid) (and (eq status 'deleted) old-oid) (and (eq status 'added) new-oid))
        (list 'oid status path target-path old-oid new-oid old-mode new-mode)
      (cl-flet ((h (s) (secure-hash 'sha1 (if (stringp s) (encode-coding-string s 'utf-8) "")))
                (pi (i) (when i (list (omnidiff-picture-info-width i) (omnidiff-picture-info-height i) (omnidiff-picture-info-bytes i)))))
        (let ((pic (om--ef file picture)) (cont (om--ef file container)))
          (list 'content status path target-path old-oid new-oid old-mode new-mode (h before-source) (h after-source)
                (om--ef file binary-p) note (om--ef file summary) added removed updated moved
                (when pic (list (om--pic pic comparison) (om--pic pic changed-pixels) (om--pic pic total-pixels)
                                (pi (om--pic pic before)) (pi (om--pic pic after))))
                (when cont (mapcar (lambda (m) (cons (om--jcm m key) (om--jcm m status))) (om--jc cont members)))))))))
(defun omnidiff--find-file-header-pos (target)
  "Return start position of the file header for TARGET in the current buffer."
  (let ((by-obj (omnidiff-file-p target)))
    (cl-block found (om--each-hdr (lambda (pos) (when (if by-obj (eq (om--p file-obj pos) target) (equal (om--p file pos) target))
                                                  (cl-return-from found pos)))))))
(defun omnidiff--file-reviewed-p (target)
  "Return non-nil when TARGET is marked reviewed in this Overview buffer."
  (and (hash-table-p omnidiff--reviewed-files)
       (not (null (gethash (if (omnidiff-file-p target) (om--f target target-path) target) omnidiff--reviewed-files)))))
(defun omnidiff--set-file-reviewed (target reviewed-p)
  "Set reviewed state for TARGET to REVIEWED-P in this Overview buffer."
  (let* ((by-obj (omnidiff-file-p target)) (file (if by-obj target (om--find-file target))) (key (if file (om--f file target-path) target)))
    (when file
      (if reviewed-p (puthash key (om--rev-sig file) (or (and (hash-table-p omnidiff--reviewed-files) omnidiff--reviewed-files)
                                                         (setq omnidiff--reviewed-files (make-hash-table :test #'equal))))
        (when (hash-table-p omnidiff--reviewed-files) (remhash key omnidiff--reviewed-files)
              (when (= (hash-table-count omnidiff--reviewed-files) 0) (setq omnidiff--reviewed-files nil))))
      (when-let* ((hdr (omnidiff--find-file-header-pos (if by-obj target key))))
        (omnidiff-render-set-file-reviewed-indicator hdr reviewed-p) (when-let* ((ov (om--p body-ov hdr))) (omnidiff--set-overlay-folded ov reviewed-p)))
      (force-mode-line-update) reviewed-p)))
(defun om--next-unrev (files cur-tgt) (when-let* ((len (length files)) (_ (> len 0)) (vec (vconcat files)))
  (let ((cur (or (if (omnidiff-file-p cur-tgt) (cl-position cur-tgt vec :test #'eq)
                   (cl-position cur-tgt vec :key #'omnidiff-file-target-path :test #'equal)) -1)))
    (cl-loop for s from 1 to len for c = (aref vec (mod (+ cur s) len)) for ct = (om--f c target-path)
             when (and (om--nonempty ct) (not (omnidiff--file-reviewed-p ct))) return c))))

;;; View controls, cleanup & source jump
(transient-define-prefix omnidiff-overview-menu ()
  "Interactive command dispatch menu for `omnidiff-mode' Overview buffers."
  [:description (lambda () (let ((rev (omnidiff-render-reviewed-count)))
                             (format "OmniDiff Overview — %s (%d %s%s)" (or omnidiff--label "diff") omnidiff--file-count
                                     (if (= omnidiff--file-count 1) "file" "files") (if (> rev 0) (format ", %d reviewed" rev) ""))))
   ["Navigate & Fold" ("d" "Open file in Dual viewer" omnidiff-open-dual-at-point) ("R" "Toggle file reviewed" omnidiff-toggle-reviewed)
    ("RET" "Jump to source / drill member" omnidiff-jump-to-source) ("n" "Next hunk" omnidiff-next-hunk) ("p" "Previous hunk" omnidiff-prev-hunk)
    ("]" "Next file card" omnidiff-next-file) ("[" "Previous file card" omnidiff-prev-file) ("TAB" "Fold / unfold current" omnidiff-toggle-fold)
    ("S-TAB" "Fold / unfold all files" omnidiff-toggle-fold-all) ("F" "Fold / unfold trivial files" omnidiff-toggle-fold-trivial)]
   ["View"
    ("w" (lambda () (format "Line wrap [%s]" (if truncate-lines "truncated" "wrapped"))) omnidiff-toggle-wrap)]
   ["Diff Engine & Actions" ("m" (lambda () (format "Preset [%s]" (om--ge preset))) omnidiff-cycle-preset)
    ("W" (lambda () (format "--whole-updates [%s]" (if (om--ge whole-updates) "on" "off"))) omnidiff-toggle-whole-updates)
    ("I" (lambda () (format "--paint-reindent-moves [%s]" (if (om--ge paint-reindent-moves) "on" "off"))) omnidiff-toggle-paint-reindent-moves)
    ("g" "Refresh diff" omnidiff-refresh) ("q" "Quit viewer" quit-window)]])
(defun om--rm-dirs (dirs) (dolist (d dirs) (when (and (stringp d) (file-directory-p d)) (ignore-errors (delete-directory d t)))))
(defun om--cleanup-buf ()
  (omnidiff-git-cancel-request)
  (when (featurep 'omnidiff-image) (omnidiff-image-cleanup))
  (om--rm-dirs (prog1 omnidiff--owned-tmpdirs (setq omnidiff--owned-tmpdirs nil))))
(defun omnidiff--restore-location (file old-ln new-ln side &optional fallback-ln)
  "Move point to rendered position matching FILE, OLD-LN, NEW-LN, and SIDE."
  (when-let* ((_ file) (fpos (omnidiff--find-file-header-pos file))) (goto-char fpos)
    (when-let* ((any (or new-ln old-ln fallback-ln)) (_ (integerp any)))
      (when-let* ((ov (om--p body-ov fpos))) (when (om--ov ov lazy-file) (omnidiff-render-materialize-file-overlay ov)))
      (let ((end (om--card-end fpos)) best-pos (bt 99) (bd most-positive-fixnum))
        (save-excursion (goto-char fpos) (forward-line 1) (while (and (< (point) end) (not (and (= bt 0) (= bd 0))))
          (unless (om--p hunk) (let* ((ro (om--p old-line)) (rn (om--p new-line)) (rl (om--p line))
                                      (do (and (integerp old-ln) (integerp ro) (abs (- ro old-ln))))
                                      (dn (and (integerp new-ln) (integerp rn) (abs (- rn new-ln))))
                                      (m (cond ((and (eq side 'before) do) (cons 0 do)) ((and (eq side 'after) dn) (cons 0 dn))
                                               ((and (eq side 'both) (or dn do)) (cons 0 (or dn do)))
                                               (dn (cons 1 dn)) (do (cons 1 do)) ((integerp rl) (cons 2 (abs (- rl any)))))))
                                 (when (and m (or (< (car m) bt) (and (= (car m) bt) (< (cdr m) bd)))) (setq bt (car m) bd (cdr m) best-pos (point)))))
          (forward-line 1)))
        (when best-pos (goto-char best-pos) (beginning-of-line)
          (when (and (eq side 'after) (not (eq (om--p side) 'after)))
            (cl-loop with eol = (line-end-position) for s = (point) then (next-single-property-change s 'omnidiff-side nil eol)
                     while (< s eol) when (eq (om--p side s) 'after) return (goto-char s)))
          (when (invisible-p (point)) (let ((ov (om--p body-ov fpos)))
              (if (and ov (overlay-buffer ov) (overlay-get ov 'invisible)) (omnidiff--set-overlay-folded ov nil) (goto-char fpos)))
            (when (invisible-p (point)) (goto-char fpos))))))))
(defun om--rerun (&rest opts) (let ((cmd (or (om--ge command) (user-error "No omnidiff command recorded for this buffer"))))
    (cl-flet ((opt (k d) (if (plist-member opts k) (plist-get opts k) d)))
      (omnidiff-run (current-buffer) cmd (om--ge label) (om--ge repo-dir) (opt :preset (om--ge preset))
                    :status-message (plist-get opts :msg) :preserve-state-p (plist-get opts :preserve-img)
                    :navigation omnidiff--navigation
                    :whole-updates (opt :whole (om--ge whole-updates))
                    :paint-reindent-moves (opt :reindent (om--ge paint-reindent-moves))))))
(defun om--toggle-opt (kw flag cur) (let ((n (not cur))) (om--rerun :preserve-img t kw n :msg (format "Omnidiff %s: %s..." flag (if n "on" "off")))))
(om--defcmds (omnidiff-next-hunk () "Jump to next diff hunk." (om--jump 'omnidiff-hunk 1))
 (omnidiff-prev-hunk () "Jump to previous diff hunk." (om--jump 'omnidiff-hunk -1))
 (omnidiff-next-file () "Jump to next file card." (om--jump 'omnidiff-file-header 1))
 (omnidiff-prev-file () "Jump to previous file card." (om--jump 'omnidiff-file-header -1))
 (omnidiff-toggle-fold () "Toggle folding of the current file (on header) or current hunk (in body)."
  (let* ((p (point)) (hov (or (om--p hunk-ov p) (cl-find-if (lambda (ov) (om--ov ov hunk-ov)) (overlays-at p))
                              (and (> p (point-min)) (cl-find-if (lambda (ov) (and (om--ov ov hunk-ov) (overlay-get ov 'invisible))) (overlays-at (1- p)))))))
    (cl-flet ((flip (ov &optional spec face jump) (let ((h (not (overlay-get ov 'invisible))))
                                                    (omnidiff--set-overlay-folded ov h spec face) (when (and h jump) (goto-char jump)))))
      (cond ((om--p file-header p) (when-let* ((ov (om--p body-ov (line-beginning-position)))) (flip ov)))
            (hov (flip hov 'omnidiff-hunk-fold 'omnidiff-hunk-accent (or (omnidiff-render-overlay-header-pos hov) (overlay-start hov))))
            ((when-let* ((hdr (omnidiff-render-file-header-pos-at p)) (ov (om--p body-ov hdr))) (flip ov nil nil hdr)))))))
 (omnidiff-toggle-fold-all () "Toggle folding across all files in the omnidiff buffer."
  (om--toggle-ovs (cl-remove-if-not (lambda (ov) (om--ov ov file-body)) (overlays-in (point-min) (point-max)))))
 (omnidiff-toggle-fold-trivial () "Toggle folding of file cards with trivial semantic summaries."
  (let ((triv '(whitespace-only comment-only refactor-moved-only no-changes)) (tgts (make-hash-table :test #'equal)) ovs)
    (when omnidiff--diff (dolist (f (omnidiff-diff-files omnidiff--diff)) (when (memq (om--ef f summary) triv) (puthash (om--f f target-path) t tgts))))
    (om--each-hdr (lambda (pos) (when-let* ((ov (om--p body-ov pos)))
                                  (let ((obj (om--p file-obj pos)) (rel (om--p file pos)))
                                    (when (if (omnidiff-file-p obj) (memq (om--ef obj summary) triv) (and rel (gethash rel tgts))) (push ov ovs))))))
    (if (null ovs) (message "No trivial file cards to fold")
      (message "%s %d trivial %s" (if (om--toggle-ovs ovs) "Folded" "Unfolded") (length ovs) (if (= (length ovs) 1) "file" "files")))))
 (omnidiff-toggle-reviewed () "Toggle reviewed status for the file at point in Overview."
  (let ((file (omnidiff--file-at-point))) (unless (and file (om--nonempty (om--f file target-path))) (user-error "No file at point"))
    (let* ((tgt (om--f file target-path)) (new (not (omnidiff--file-reviewed-p tgt))) (files (and omnidiff--diff (omnidiff-diff-files omnidiff--diff)))
           (tot (cl-count-if (lambda (f) (om--nonempty (om--f f target-path))) files))
           (rc (progn (omnidiff--set-file-reviewed file new) (omnidiff-render-reviewed-count))))
      (cond ((not new) (message "Unmarked %s (%d/%d reviewed)" tgt rc tot))
            ((when-let* ((next (om--next-unrev files file))) (when-let* ((p (omnidiff--find-file-header-pos next))) (goto-char p))
               (message "Reviewed %s (%d/%d) — next: %s" tgt rc tot (om--f next target-path))))
            (t (when-let* ((hdr (omnidiff--find-file-header-pos file))) (when (invisible-p (point)) (goto-char hdr)))
               (message "All %d %s reviewed!" tot (if (= tot 1) "file" "files")))) new)))
 (omnidiff-help () "Open context-aware transient menu for `omnidiff-mode'." (let ((img (and (featurep 'omnidiff-image) (omnidiff-image-card-ov-at))))
  (cond ((not noninteractive) (call-interactively (if img #'omnidiff-image-menu #'omnidiff-overview-menu)))
          (img (message "Image: 1-3/i mode · b flip · h/l adjust · +/-/0 zoom · r regions · o open · L load · q quit"))
          (t (message "Overview: d Dual · R reviewed · n/p hunk · ]/[ file · TAB fold · RET open · w wrap · g refresh · q quit")))))
 (omnidiff-jump-to-source () "Inspect container member, open Dual on text header, or visit source."
  (cond ((when-let* ((m (om--p container-member)) (cf (om--p container-file)))
           (let* ((cont (om--ef cf container)) (fam (and cont (om--jc cont family))) (key (om--jcm m key)) (dir (or omnidiff--repo-dir default-directory)))
             (pcase fam ('archives (omnidiff--drilldown-archive-member cf key dir omnidiff--command))
                    ('documents (omnidiff--drilldown-pdf-page cf key dir omnidiff--command))
                    (_ (let ((d (omnidiff-render-format-container-detail (om--jcm m detail-kind) (om--jcm m detail))))
                         (message "%s member `%s' (%s)%s — M-x omnidiff-open-in-tui for native inspection"
                                  (omnidiff-render-container-family-label fam) key (om--jcm m status) (if (om--nonempty d) (concat ": " d) "")))))) t))
        ((and (featurep 'omnidiff-image) (omnidiff-image-jump-at-point)))
        ((and (om--p file-header) (when-let* ((f (omnidiff--file-at-point))) (omnidiff--file-text-dual-p f))) (omnidiff-open-dual-at-point))
        (t (let* ((pos (point)) (rel (om--p file pos)) (new-ln (om--p new-line pos)) (old-ln (om--p old-line pos))
                  (before-only (and (null new-ln) (eq (om--p side pos) 'before)))
                  (nearest-new (when-let* ((_ before-only) (hdr (omnidiff-render-file-header-pos-at pos)))
                                 (save-excursion (goto-char hdr) (forward-line 1)
                                   (cl-loop with end = (om--card-end hdr) with best = nil with bd = most-positive-fixnum
                                            while (< (point) end) for nl = (om--p new-line)
                                            when (and (integerp nl) (< (abs (- (point) pos)) bd)) do (setq bd (abs (- (point) pos)) best nl)
                                            do (forward-line 1) finally return best))))
                  (tln (or (and (integerp new-ln) new-ln) (and before-only nearest-new) (let ((fb (om--p line pos))) (and (integerp fb) fb)))))
             (unless (om--nonempty rel) (user-error "No source file at point"))
             (let* ((dir (or omnidiff--repo-dir default-directory)) (full (omnidiff-engine-expand-repo-path rel dir)))
               (if (not (file-exists-p full))
                   (unless (when-let* ((e (or (omnidiff--file-at-point) (om--find-file rel)))) (omnidiff-image-open-blob-other-window e 'before dir))
                     (user-error "File does not exist on disk: %s" rel))
                 (find-file-other-window full) (when (integerp tln) (goto-char (point-min)) (forward-line (1- tln)) (recenter))
                 (when (and before-only (integerp old-ln))
                   (if nearest-new (message "Deleted line (old L%d); jumped to nearest line L%d" old-ln nearest-new)
                     (message "Old-side line L%d has no working-tree target" old-ln)))))))))
 (omnidiff-open-dual-at-point () "Open the Dual semantic source viewer for the file at point in Overview."
  (let* ((file (or (omnidiff--file-at-point) (user-error "No file at point"))) (hdr (om--p file-header)) (st (om--f file status))
         (ss (unless hdr (om--p side))) (so (unless hdr (om--p old-line))) (sn (unless hdr (om--p new-line))) (sl (unless hdr (om--p line)))
         (side (cond ((eq st 'deleted) 'before) ((eq st 'added) 'after)
                     ((and (eq ss 'before) (integerp so)) 'before) ((integerp (or sn sl)) 'after) ((integerp so) 'before))))
    (om--open-dual (current-buffer) file :target-side side :target-line (if (eq side 'before) (or so sl) (or sn sl)))))
 (omnidiff-toggle-wrap () "Toggle line truncation in the omnidiff buffer."
  (setq truncate-lines (not truncate-lines)) (message "Omnidiff line wrap: %s" (if truncate-lines "truncated" "wrapped")))
 (omnidiff-refresh () "Re-run the current omnidiff command in place, preserving image states." (om--rerun :preserve-img t))
 (omnidiff-cycle-preset () "Cycle omnidiff verbosity preset (`minimal' -> `full' -> `default')."
  (let ((n (pcase (om--ge preset) ('minimal 'full) ('full 'default) (_ 'minimal)))) (om--rerun :preset n :msg (format "Omnidiff preset: %s..." n))))
 (omnidiff-toggle-whole-updates () "Toggle `--whole-updates' for this omnidiff buffer and re-run." (om--toggle-opt :whole "--whole-updates" (om--ge whole-updates)))
 (omnidiff-toggle-paint-reindent-moves () "Toggle `--paint-reindent-moves' for this omnidiff buffer and re-run."
  (om--toggle-opt :reindent "--paint-reindent-moves" (om--ge paint-reindent-moves))))

;;; Dual bridge and file materialization
(defun omnidiff--file-text-dual-p (file)
  "Return non-nil when `omnidiff-file' FILE is a non-binary text file."
  (let ((pic (om--ef file picture))) (and (om--nonempty (om--f file target-path)) (not (om--f file too-large-p))
                                         (null (om--ef file container)) (or (null pic) (om--pic pic svg-p)) (not (om--ef file binary-p)))))
(defun omnidiff--file-at-point ()
  "Return the `omnidiff-file' at point in this Overview buffer, or nil."
  (let* ((hdr (omnidiff-render-file-header-pos-at (point))) (obj (or (om--p file-obj) (and hdr (om--p file-obj hdr)))))
    (if (omnidiff-file-p obj) obj (when omnidiff--diff (or (when-let* ((rel (or (om--p file) (and hdr (om--p file hdr))))) (om--find-file rel))
                                                           (car (omnidiff-diff-files omnidiff--diff)))))))
(defun omnidiff--worktree-after-path (file repo-dir &optional cmd)
  "Return working-tree path for FILE's AFTER side when applicable, else nil."
  (let* ((tgt (om--f file target-path)) (ec (or cmd omnidiff--command))
         (full (when (and repo-dir (om--nonempty tgt)) (omnidiff-engine-expand-repo-path tgt repo-dir))))
    (when (and (not (eq (om--f file status) 'deleted)) (not (equal (om--f file new-mode) "120000"))
               full (not (file-symlink-p full)) (file-regular-p full)
               (or (omnidiff-engine-unstaged-worktree-diff-p ec)
                   (equal (nth 2 ec) "ls-files")
                   (and (null (om--f file new-oid)) (equal (nth 2 ec) "diff")
                        (not (member "--cached" ec)) (not (member "--staged" ec))))) full)))
(defun om--mat-sides (file repo-dir tmpdir &optional cmd)
  (cl-flet ((wsrc (tag path src) (let ((dest (omnidiff-git-blob-dest tag path tmpdir)))
                                   (with-temp-buffer (insert src) (let ((coding-system-for-write 'utf-8-unix) (write-region-inhibit-fsync t))
                                                                    (write-region (point-min) (point-max) dest nil 'silent))) dest)))
    (pcase-let* (((cl-struct omnidiff-file status path target-path (before-disk-path bd) (after-disk-path ad)
                             old-oid new-oid new-mode (before-source bs) (after-source as)) file)
                 (wt (omnidiff--worktree-after-path file repo-dir cmd))
                 (fa (when (and repo-dir (om--nonempty target-path)) (omnidiff-engine-expand-repo-path target-path repo-dir))))
      (cons (cond ((eq status 'added) "/dev/null") ((and (stringp bd) (file-exists-p bd)) bd)
                  ((omnidiff-git-cat-blob-to-file old-oid path repo-dir tmpdir "before")) ((stringp bs) (wsrc "before-src" path bs)) (t "/dev/null"))
            (cond ((eq status 'deleted) "/dev/null") ((and (stringp ad) (file-exists-p ad)) ad) (wt wt)
                  ((omnidiff-git-cat-blob-to-file new-oid target-path repo-dir tmpdir "after"))
                  ((and fa (file-symlink-p fa)) (omnidiff-git-write-small-temp (omnidiff-git-blob-dest "after-sym" target-path tmpdir)
                                                                               (encode-coding-string (file-symlink-p fa) 'utf-8)))
                  ((and fa (not (equal new-mode "120000")) (file-regular-p fa)) fa) ((stringp as) (wsrc "after-src" target-path as)) (t "/dev/null"))))))
(cl-defun om--open-dual (ov-buf file &key reuse-session target-line target-side deferred)
  (let ((pic (om--ef file picture)) (tgt (om--f file target-path)))
    (cond ((om--f file too-large-p) (user-error "File exceeds blob size limit; use M-x omnidiff-open-in-tui"))
          ((om--ef file container) (user-error "Cannot open container %s in Dual (use RET on a member)" tgt))
          ((and pic (not (om--pic pic svg-p))) (user-error "Cannot open image %s in Dual (use image keys)" tgt))
          ((not (omnidiff--file-text-dual-p file)) (user-error "Cannot open binary file %s in Dual" tgt)))
    (cl-flet ((tfs-of (d) (when d (cl-remove-if-not #'omnidiff--file-text-dual-p (omnidiff-diff-files d))))
              (in-ov (fn) (when (buffer-live-p ov-buf) (with-current-buffer ov-buf (funcall fn)))))
      (pcase-let* ((`(,diff ,repo-dir ,cmd ,preset ,whole ,reindent)
                    (with-current-buffer ov-buf (list omnidiff--diff (or omnidiff--repo-dir default-directory) omnidiff--command
                                                      (om--ge preset) (om--ge whole-updates) (om--ge paint-reindent-moves))))
                   (navigation (in-ov (lambda () (when omnidiff--navigation (funcall omnidiff--navigation file)))))
                   (labels (plist-get navigation :labels))
                   (tfs (tfs-of diff)) (idx (or (cl-position file tfs :test #'eq) 0)) (total (max 1 (length tfs)))
                   (st (om--f file status)) (add (eq st 'added)) (del (eq st 'deleted)) (wt (omnidiff--worktree-after-path file repo-dir cmd))
                   (ebuf (when wt (find-buffer-visiting wt))) (dirty (and ebuf (buffer-modified-p ebuf)))
                   (jdiff (om--f file json-diff)) (b-src (om--f file before-source)) (a-src (om--f file after-source)))
        (when (or (null jdiff) dirty (and (not add) (not (stringp b-src))) (and (not del) (not wt) (not (stringp a-src))))
          (om--with-tmpdir (tmpdir nil "omnidiff-dual-mat-")
            (let* ((sides (om--mat-sides file repo-dir tmpdir cmd)) (bf (car sides))
                   (af (if dirty (omnidiff-engine-write-temp-for-buffer ebuf tmpdir tgt) (cdr sides)))
                   (comp (omnidiff-engine-run-pair bf af preset nil whole reindent)))
              (cl-flet ((dec (p s) (if (om--nullp p) "" (omnidiff-engine-read-file-decoded p (omnidiff-json-side-encoding s)))))
                (setq jdiff comp b-src (dec bf (om--jd comp before)) a-src (dec af (om--jd comp after))))
              (unless dirty (setf (om--f file json-diff) jdiff (om--f file before-source) b-src (om--f file after-source) a-src)))))
        (cl-flet ((step (d s) (cond ((not (buffer-live-p ov-buf)) (message "Overview buffer is no longer open"))
                                    ((<= total 1) (message "Only one text file in diff"))
                                    (t (om--open-dual ov-buf (nth (mod (+ idx d) total) tfs) :reuse-session s)))))
          (omnidiff-dual-open
           :before-path (if add "/dev/null" (om--f file before-disk-path)) :after-path (if del "/dev/null" (or wt (om--f file after-disk-path)))
           :before-source (unless add (or b-src "")) :after-source (unless del (or a-src "")) :after-buffer (when dirty ebuf)
           :before-label (cond (add "/dev/null") (labels (format "%s: %s" (car labels) (om--f file path)))
                               ((eq st 'renamed) (om--f file path)) (t tgt))
           :after-label (cond (del "/dev/null") (labels (format "%s: %s" (cdr labels) tgt)) (t tgt))
           :display-path tgt :json-diff jdiff :preset preset :whole-updates whole :paint-reindent-moves reindent :editable-after (and wt t)
           :initial-side target-side :reuse-session reuse-session :initial-line (when (and (integerp target-line) (> target-line 0)) target-line)
           :nav-callbacks
           (append
            navigation
            (list :file-index (1+ idx) :file-total total
                  :next-file (lambda (s) (step 1 s)) :prev-file (lambda (s) (step -1 s))
                  :open-overview
                  (lambda (s)
                    (omnidiff-dual-close s t)
                    (unless (buffer-live-p ov-buf) (user-error "Overview buffer is no longer open"))
                    (if deferred (om--present-overview ov-buf diff) (pop-to-buffer ov-buf))
                    (in-ov (lambda () (omnidiff--restore-location file nil nil nil nil))))
                  :reviewed-p (lambda () (in-ov (lambda () (omnidiff--file-reviewed-p tgt))))
                  :review-progress
                  (lambda () (in-ov (lambda () (cons (omnidiff-render-reviewed-count)
                                                      (if deferred total omnidiff--file-count)))))
                  :toggle-reviewed
                  (lambda ()
                    (unless (buffer-live-p ov-buf) (user-error "Overview buffer is no longer open"))
                    (in-ov (lambda () (omnidiff--set-file-reviewed file (not (omnidiff--file-reviewed-p tgt))))))
                  :next-unreviewed
                  (lambda (s)
                    (when-let* ((nf (in-ov (lambda () (om--next-unrev (tfs-of omnidiff--diff) file)))))
                      (om--open-dual ov-buf nf :reuse-session s)
                      nf))))))))))

(defun om--present-overview (buffer diff &optional saved-loc)
  "Render DIFF only when BUFFER is actually requested as an Overview."
  (pop-to-buffer buffer)
  (with-current-buffer buffer
    (let ((kept (when (hash-table-p omnidiff--reviewed-files)
                  (let ((tbl (make-hash-table :test #'equal)) paths)
                    (dolist (f (omnidiff-diff-files diff))
                      (let* ((tp (om--f f target-path)) (prev (gethash tp omnidiff--reviewed-files)))
                        (when (and prev (equal prev (om--rev-sig f))) (puthash tp prev tbl) (push tp paths))))
                    (setq omnidiff--reviewed-files (when (> (hash-table-count tbl) 0) tbl))
                    (nreverse paths)))))
      (omnidiff-render-buffer diff kept))
    (when (car saved-loc) (apply #'omnidiff--restore-location saved-loc))
    (run-hooks 'omnidiff-after-diff-hook)))

(defun omnidiff-finalize-git-render (buffer diff saved-loc auto-open on-ready final-msg)
  "Dispatch an async Git result without rendering a hidden Overview."
  (when (and final-msg (equal (current-message) final-msg)) (message nil))
  (let* ((files (omnidiff-diff-files diff)) (first (car files)))
    (cond (on-ready (funcall on-ready buffer diff))
          ((and auto-open first (not (cdr files)) (omnidiff--file-text-dual-p first)
                (om--f first json-diff) (not (get-buffer-window buffer t)))
           (om--open-dual buffer first :deferred t))
          (t (om--present-overview buffer diff saved-loc)))))
(defun om--open-solo (file label dir &optional owned-tmpdir)
  (let ((buf (get-buffer-create (format "*omnidiff: %s*" label))) (diff (make-omnidiff-diff :files (list file))))
    (with-current-buffer buf
      (unless (derived-mode-p 'omnidiff-mode) (omnidiff-mode)) (om--cleanup-buf) (when owned-tmpdir (push owned-tmpdir omnidiff--owned-tmpdirs))
      (setq default-directory (or dir default-directory) omnidiff--command nil omnidiff--repo-dir (or dir default-directory)
            omnidiff--label label omnidiff--preset omnidiff-default-preset
            omnidiff--navigation nil omnidiff--diff diff omnidiff--reviewed-files nil))
    (pop-to-buffer buf) (with-current-buffer buf (omnidiff-render-buffer diff)) buf))
(cl-defun om--open-pair (b-abs a-abs jdiff &key display-path before-label after-label dir preset
                               (whole-updates omnidiff-whole-updates) (paint-reindent-moves omnidiff-paint-reindent-moves)
                               editable-after force-editable owned-tmpdir after-buffer (dual-before-path 'auto) (dual-after-path 'auto) before-null-empty)
  (let* ((bn (om--nullp b-abs)) (an (om--nullp a-abs)) (pic (om--jd jdiff picture))
         (disp (or display-path (if (and (not bn) (not an)) (format "%s vs %s" (file-name-nondirectory b-abs) (file-name-nondirectory a-abs))
                                  (file-name-nondirectory (if bn a-abs b-abs))))))
    (cond (pic (om--open-solo (omnidiff-image-make-file-from-paths b-abs a-abs pic disp) disp dir owned-tmpdir))
          ((or (om--jd jdiff container) (om--jd jdiff binary-p))
           (om--open-solo (omnidiff-git-file-from-json disp b-abs a-abs disp jdiff nil nil nil nil (unless bn b-abs) (unless an a-abs)) disp dir owned-tmpdir))
          (t (cl-flet ((dec (p s) (omnidiff-engine-read-file-decoded p (omnidiff-json-side-encoding s))))
               (let* ((b-src (if bn (when before-null-empty "") (dec b-abs (om--jd jdiff before))))
                      (a-src (unless (or after-buffer an) (dec a-abs (om--jd jdiff after))))
                      (bp (if (eq dual-before-path 'auto) (if owned-tmpdir (when bn "/dev/null") b-abs) dual-before-path))
                      (ap (if (eq dual-after-path 'auto) (if owned-tmpdir (when an "/dev/null") a-abs) dual-after-path))
                      (ed (or force-editable (and editable-after ap (not (om--nullp ap)) (not (file-symlink-p ap)) (file-regular-p ap) (file-writable-p ap))))
                      (sess (omnidiff-dual-open
                             :before-path bp :after-path ap :before-source b-src :after-source a-src :after-buffer after-buffer
                             :before-label (or before-label (if bn "/dev/null" (file-name-nondirectory b-abs)))
                             :after-label (or after-label (if an "/dev/null" (file-name-nondirectory a-abs)))
                             :display-path disp :json-diff jdiff :preset (or preset omnidiff-default-preset)
                             :whole-updates (and whole-updates t) :paint-reindent-moves (and paint-reindent-moves t)
                             :editable-after ed)))
                 (when owned-tmpdir (om--rm-dirs (list owned-tmpdir))) sess))))))

;;; Major mode & Git / Magit / standalone commands
(defvar-keymap omnidiff-mode-map :parent special-mode-map
  "d" #'omnidiff-open-dual-at-point "RET" #'omnidiff-jump-to-source "?" #'omnidiff-help "g" #'omnidiff-refresh
  "n" #'omnidiff-next-hunk "p" #'omnidiff-prev-hunk "]" #'omnidiff-next-file "[" #'omnidiff-prev-file
  "N" #'omnidiff-next-file "P" #'omnidiff-prev-file "TAB" #'omnidiff-toggle-fold "<backtab>" #'omnidiff-toggle-fold-all
  "F" #'omnidiff-toggle-fold-trivial "R" #'omnidiff-toggle-reviewed
  "m" #'omnidiff-cycle-preset "w" #'omnidiff-toggle-wrap
  "W" #'omnidiff-toggle-whole-updates "I" #'omnidiff-toggle-paint-reindent-moves)

;;;###autoload
(define-derived-mode omnidiff-mode special-mode "Omnidiff"
  "Major mode for viewing styled content-aware diffs from `omnidiff'."
  (buffer-disable-undo) (cursor-intangible-mode 1)
  (setq-local truncate-lines t line-spacing omnidiff-line-spacing cursor-in-non-selected-windows nil
              face-remapping-alist (assq-delete-all 'header-line face-remapping-alist))
  (face-remap-add-relative 'header-line 'omnidiff-header-line)
  (add-to-invisibility-spec 'omnidiff-fold) (add-to-invisibility-spec 'omnidiff-hunk-fold)
  (dolist (h '(kill-buffer-hook change-major-mode-hook)) (add-hook h #'om--cleanup-buf nil t)))

(defun om--read-rev ()
  (read-string "Revision (default HEAD): " nil nil "HEAD"))

(defun om--run-git (buf-name subcmd args label files)
  (omnidiff-run (get-buffer-create buf-name)
                `("git" "--no-pager" ,subcmd "--ext-diff" ,@args ,@(when files (cons "--" files)))
                (if files (format "%s (%d files)" label (length files)) label)
                nil nil :auto-open (eq omnidiff-single-file-entry 'auto)))

(defun om--def-pair (a b) (omnidiff-engine-run-pair a b omnidiff-default-preset nil omnidiff-whole-updates omnidiff-paint-reindent-moves))

;;;###autoload
(defun omnidiff-show (rev &optional files)
  "Review a Git revision REV, optionally restricted to FILES."
  (interactive (list (om--read-rev)))
  (unless rev (user-error "No revision specified"))
  (om--run-git (concat "*git show omnidiff " rev "*") "show" (list rev) (format "show %s" rev) files))

;;;###autoload
(defun omnidiff-diff (&optional arg files)
  "Review a Git diff, or use the file and selection in a Magit buffer."
  (interactive
   (when (and current-prefix-arg (not (derived-mode-p 'magit-mode)))
     (let ((range (read-string "Git range (empty for unstaged): ")))
       (unless (string-empty-p range) (list range)))))
  (if (and (called-interactively-p 'interactive) (derived-mode-p 'magit-mode))
      (call-interactively #'omnidiff-magit)
    (om--run-git (concat "*git diff omnidiff" (if arg (concat " " arg) "") "*")
                 "diff" (when arg (list arg))
                 (pcase arg ('nil "unstaged") ("--cached" "staged") (_ arg)) files)))

;;;###autoload
(defun omnidiff-files (before after)
  "Compare any two files BEFORE and AFTER on disk with `omnidiff'."
  (interactive (let* ((a (read-file-name "Before file: " nil buffer-file-name t (when buffer-file-name (file-name-nondirectory buffer-file-name)))))
                 (list a (read-file-name (format "After file (compare %s with): " (file-name-nondirectory a)) (file-name-directory a) nil t))))
  (cl-flet ((norm (p) (if (or (null p) (string-empty-p p) (om--nullp p)) "/dev/null" (expand-file-name p))))
    (let* ((ba (norm before)) (aa (norm after)) (bn (om--nullp ba)) (an (om--nullp aa)))
      (dolist (p (list (list "Before" before ba bn) (list "After" after aa an)))
        (unless (or (nth 3 p) (and (file-exists-p (nth 2 p)) (not (file-directory-p (nth 2 p)))))
          (user-error "%s file does not exist or is a directory: %s" (nth 0 p) (nth 1 p))))
      (let* ((abuf (unless an (find-buffer-visiting aa))) (dirty (and (buffer-live-p abuf) (buffer-modified-p abuf)))
             (snap (when dirty (make-temp-file "omnidiff-files-" t))) transferred)
        (unwind-protect (let* ((adiff (if dirty (omnidiff-engine-write-temp-for-buffer abuf snap aa) aa))
                               (bb (if bn "/dev/null" (file-name-nondirectory ba))) (ab (if an "/dev/null" (file-name-nondirectory aa)))
                               (same (and (not bn) (not an) (string= bb ab)))
                               (res (om--open-pair ba adiff (om--def-pair ba adiff)
                                                   :display-path (cond (bn ab) (an bb) (same ab) (t (format "%s vs %s" bb ab)))
                                                   :before-label (if same (abbreviate-file-name ba) bb) :after-label (if same (abbreviate-file-name aa) ab)
                                                   :dir (or (file-name-directory (if an ba aa)) default-directory) :editable-after t :owned-tmpdir snap
                                                   :after-buffer (when dirty abuf) :dual-before-path (if dirty ba 'auto) :dual-after-path (if dirty aa 'auto))))
                          (setq transferred t) res)
          (when (and (not transferred) snap) (om--rm-dirs (list snap))))))))

;;;###autoload
(defun omnidiff-buffers (buf-before buf-after)
  "Compare two live Emacs buffers BUF-BEFORE and BUF-AFTER in Dual viewer."
  (interactive (let* ((cur (current-buffer)) (other (other-buffer cur t)))
                 (list (get-buffer (read-buffer "Before buffer: " (and other (buffer-name other)) t))
                       (get-buffer (read-buffer "After buffer: " (buffer-name cur) t)))))
  (let ((b1 (if (bufferp buf-before) buf-before (get-buffer buf-before))) (b2 (if (bufferp buf-after) buf-after (get-buffer buf-after))))
    (unless (buffer-live-p b1) (user-error "Before buffer is not live: %S" buf-before))
    (unless (buffer-live-p b2) (user-error "After buffer is not live: %S" buf-after))
    (when (eq b1 b2) (user-error "Cannot compare buffer %s with itself" (buffer-name b1)))
    (om--with-tmpdir (tmpdir nil "omnidiff-buffers-") (omnidiff-dual-open
       :before-buffer b1 :after-buffer b2 :before-path (buffer-file-name b1) :after-path (buffer-file-name b2)
                          :before-label (buffer-name b1) :after-label (buffer-name b2) :display-path (format "%s vs %s" (buffer-name b1) (buffer-name b2))
                          :json-diff (om--def-pair (omnidiff-engine-write-temp-for-buffer b1 tmpdir) (omnidiff-engine-write-temp-for-buffer b2 tmpdir))
                          :preset omnidiff-default-preset :whole-updates omnidiff-whole-updates :paint-reindent-moves omnidiff-paint-reindent-moves
                          :editable-after (not (with-current-buffer b2 buffer-read-only))))))

;;;###autoload
(defun omnidiff-buffer-vs-head (&optional rev)
  "Compare current file buffer against Git revision REV (default \"HEAD\")."
  (interactive (list (if current-prefix-arg (om--read-rev) "HEAD")))
  (let* ((cur (current-buffer)) (file (or (buffer-file-name) (user-error "Current buffer is not visiting a file")))
         (root (or (omnidiff-git-toplevel (file-name-directory file)) (user-error "File is not inside a Git repository: %s" file)))
         (rel (file-relative-name (file-truename file) (file-truename root))) (target-rev (if (om--nonempty rev) rev "HEAD")))
    (om--with-tmpdir (tmpdir keep "omnidiff-vs-rev-")
      (let* ((bf (or (omnidiff-git-show-to-file target-rev rel root tmpdir "before") "/dev/null"))
             (af (if (and (not (buffer-modified-p cur)) (file-regular-p file)) file (omnidiff-engine-write-temp-for-buffer cur tmpdir rel)))
             (res (om--open-pair bf af (om--def-pair bf af) :display-path rel
                                 :before-label (if (om--nullp bf) "/dev/null (new file)" (format "%s:%s" target-rev rel))
                                 :after-label (format "%s (live)" rel) :dir root :owned-tmpdir tmpdir :after-buffer cur :force-editable t
                                 :dual-before-path (when (om--nullp bf) "/dev/null") :dual-after-path file :before-null-empty t)))
        (setq keep t) res))))

(provide 'omnidiff)
;;; omnidiff.el ends here
