;;; omnidiff-magit.el --- Semantic review from Magit -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz | GPL-3.0-or-later

;;; Commentary:
;; File sections request one path, not a rendered diff of the entire tree.
;; Keep section identities, not live section objects, across Magit refreshes.
;; Git is authoritative for staging.  Semantic ranges are never patches.

;;; Code:

(require 'omnidiff)
(require 'eieio)

(declare-function magit-toplevel "ext:magit-git" (&optional directory))
(declare-function magit-current-section "ext:magit-section" ())
(declare-function magit-section-ident "ext:magit-section" (section))
(declare-function magit-get-section "ext:magit-section" (ident &optional root))
(declare-function magit-section-show "ext:magit-section" (section))
(declare-function magit-region-values "ext:magit-section"
                  (&optional condition multiple))
(declare-function magit-diff-type "ext:magit-diff" (&optional section))
(declare-function magit-diff-scope "ext:magit-diff" (&optional section strict))
(declare-function magit-diff-arguments "ext:magit-diff" (&optional mode))
(declare-function magit-diff--dwim "ext:magit-diff" ())
(declare-function magit-diff-read-range-or-commit "ext:magit-diff"
                  (prompt &optional secondary-default mbase))
(declare-function magit-diff-hunk-line "ext:magit-diff" (section goto-from))
(declare-function magit-refresh "ext:magit-mode" ())
(declare-function magit-stage-files "ext:magit-apply" (files &optional force))
(declare-function magit-unstage-files "ext:magit-apply" (files))
(declare-function magit-git-string "ext:magit-git" (&rest args))
(declare-function magit-git-items "ext:magit-git" (&rest args))
(defvar magit-buffer-diff-range)
(defvar magit-buffer-diff-typearg)
(defvar magit-buffer-diff-files)
(defvar magit-buffer-log-files)
(defvar magit-buffer-log-args)
(defvar magit-revision-filter-files-on-follow)

(cl-defstruct (omnidiff-magit--review (:conc-name omnidiff-magit--review-))
  origin directory kind command label filters paths sections reviewed buffer
  (overview-p nil :type boolean))

(defun omnidiff-magit--revision (kind)
  "Resolve the revision behind a log, range, commit or stash section.
Only this fallback depends on Magit's private DWIM function."
  (cond
   (current-prefix-arg (magit-diff-read-range-or-commit "Range"))
   ((and (derived-mode-p 'magit-diff-mode)
         (not (derived-mode-p 'magit-revision-mode 'magit-stash-mode))
         (bound-and-true-p magit-buffer-diff-range))
    ;; A diff buffer can be labeled staged even when its base is not HEAD.
    (list 'comparison
          (bound-and-true-p magit-buffer-diff-typearg)
          magit-buffer-diff-range))
   ((memq kind '(unstaged staged untracked)) kind)
   (t (or (and (fboundp 'magit-diff--dwim) (magit-diff--dwim))
          (magit-diff-read-range-or-commit "Range/Commit")))))

(defun omnidiff-magit--filters ()
  "Keep the active transient or originating buffer's file selection."
  (or (and (memq transient-current-command '(magit-diff magit-diff-refresh))
           (cadr (magit-diff-arguments)))
      (if (derived-mode-p 'magit-log-mode)
          (and (or (bound-and-true-p magit-revision-filter-files-on-follow)
                   (not (member "--follow"
                                (bound-and-true-p magit-buffer-log-args))))
               (bound-and-true-p magit-buffer-log-files))
        (bound-and-true-p magit-buffer-diff-files))))

(defun omnidiff-magit--command (revision)
  "Return (KIND LABEL ARGV) without a path filter for REVISION."
  (pcase revision
    ('unstaged '(unstaged "unstaged" ("git" "--no-pager" "diff" "--ext-diff")))
    ('staged '(staged "staged"
                      ("git" "--no-pager" "diff" "--ext-diff" "--cached")))
    ('untracked
     '(untracked "untracked"
                 ("git" "--no-pager" "ls-files" "--others"
                  "--exclude-standard" "-z")))
    (`(comparison ,flag ,range)
     (unless (member flag '(nil "--cached" "--staged"))
       (user-error "Unsupported Magit comparison: %s" flag))
     (list 'range (if flag (format "%s to index" range) range)
           (append '("git" "--no-pager" "diff" "--ext-diff")
                   (when flag (list flag))
                   (list range))))
    (`(commit . ,rev)
     (list 'committed rev (list "git" "--no-pager" "show" "--ext-diff" rev)))
    (`(stash . ,rev)
     (list 'stash rev
           (list "git" "--no-pager" "diff" "--ext-diff" (concat rev "^") rev)))
    ((pred stringp)
     (list 'range revision
           (list "git" "--no-pager" "diff" "--ext-diff" revision)))
    (_ (user-error "Select a file, a group of changes, or a revision in Magit"))))

(defun omnidiff-magit--slot (section slot)
  "Read a Magit SECTION slot when supported by this section type."
  (when (and section (slot-exists-p section slot) (slot-boundp section slot))
    (slot-value section slot)))

(defun omnidiff-magit--section (review path)
  "Find PATH's current file section in REVIEW's origin buffer."
  (when-let* ((ident (gethash path (omnidiff-magit--review-sections review))))
    (magit-get-section ident)))

(defun omnidiff-magit--pathspecs (review paths)
  "Use literal file names, including the source of a rename if present."
  (with-current-buffer (omnidiff-magit--review-origin review)
    (let (names)
      (dolist (path paths)
        (let* ((file (omnidiff-magit--section review path))
               (source (omnidiff-magit--slot file 'source)))
          (when (stringp source) (push source names))
          (push path names)))
      (mapcar (lambda (name) (concat ":(literal)" name))
              (delete-dups (nreverse names))))))

(defun omnidiff-magit--refresh (review)
  "Refresh the originating Magit view, not a similarly named repository."
  (when (buffer-live-p (omnidiff-magit--review-origin review))
    (with-current-buffer (omnidiff-magit--review-origin review)
      (when (derived-mode-p 'magit-mode) (magit-refresh)))))

(defun omnidiff-magit--names (file)
  "Return deduplicated path list for FILE."
  (delete-dups (list (omnidiff-file-path file) (omnidiff-file-target-path file))))

(defun omnidiff-magit--index (names)
  "Return `git ls-files --stage -z' entries for NAMES."
  (apply #'magit-git-items "ls-files" "--stage" "-z" "--" names))

(defun omnidiff-magit--scope-current-p (file staged)
  "Check exact path sets, modes and object IDs, including rename endpoints.
Even a literal Git pathspec matches descendants of a replaced directory."
  (let* ((process-environment (cons "GIT_LITERAL_PATHSPECS=1" process-environment))
         (names (omnidiff-magit--names file))
         (old (omnidiff-file-path file))
         (new (omnidiff-file-target-path file))
         (old-id (omnidiff-file-old-oid file))
         (id (if staged (omnidiff-file-new-oid file) old-id))
         (mode (if staged
                   (omnidiff-file-new-mode file)
                 (omnidiff-file-old-mode file))))
    (and (equal (omnidiff-magit--index names)
                (when id
                  (list (format "%s %s 0\t%s" mode id (if staged new old)))))
         (if staged
             (equal (when (magit-git-string "rev-parse" "--verify" "--quiet" "HEAD")
                      (apply #'magit-git-items "ls-tree" "-rz" "HEAD" "--" names))
                    (when old-id
                      (list (format "%s blob %s\t%s"
                                    (omnidiff-file-old-mode file) old-id old))))
           (not (cl-some (lambda (name)
                           (or (file-directory-p name) (file-symlink-p name)))
                         names))))))

(defun omnidiff-magit--check-current (review file session)
  "Refuse to act on unsaved or outdated snapshots."
  (unless (buffer-live-p (omnidiff-magit--review-origin review))
    (user-error "Magit buffer was closed"))
  (let* ((path (omnidiff-file-target-path file))
         (kind (omnidiff-magit--review-kind review))
         (default-directory (omnidiff-magit--review-directory review))
         (buf (omnidiff-dual-session-after-buf session)))
    (unless (and (memq kind '(unstaged untracked staged))
                 (buffer-live-p buf)
                 (equal (file-truename (omnidiff-magit--review-directory review))
                        (with-current-buffer (omnidiff-magit--review-origin review)
                          (file-truename (magit-toplevel)))))
      (user-error "Not a current Magit working tree comparison"))
    (when (and (not (eq kind 'staged)) (buffer-modified-p buf))
      (user-error "Save the worktree buffer before staging or visiting its Git hunk"))
    (when (or (not (eql (omnidiff-dual--side-lines-tick session 'after)
                        (buffer-chars-modified-tick buf)))
              (and (buffer-file-name buf) (not (verify-visited-file-modtime buf)))
              (and (not (eq kind 'staged))
                   (eq (omnidiff-file-status file) 'deleted)
                   (file-exists-p (expand-file-name path default-directory)))
              (not (omnidiff-magit--scope-current-p file (eq kind 'staged))))
      (user-error "Comparison changed; reopen Semantic Diff from Magit"))))

(defun omnidiff-magit--confirm-file (stage names)
  "Make the full scope explicit before changing the index for NAMES."
  (yes-or-no-p (format "%s entire file %s? "
                       (if stage "Stage" "Unstage")
                       (string-join names " → "))))

(defun omnidiff-magit--stage (review file session)
  "Ask Magit to change the index for exactly this whole FILE."
  (require 'magit-apply)
  (let* ((stage (not (eq (omnidiff-magit--review-kind review) 'staged)))
         (names (omnidiff-magit--names file)))
    (omnidiff-magit--check-current review file session)
    (when (omnidiff-magit--confirm-file stage names)
      (omnidiff-magit--check-current review file session)
      (with-current-buffer (omnidiff-magit--review-origin review)
        (let* ((default-directory (omnidiff-magit--review-directory review))
               (process-environment
                (cons "GIT_LITERAL_PATHSPECS=1" process-environment))
               (before (omnidiff-magit--index names)))
          ;; Magit can report a failed Git command in its process buffer
          ;; and return the result of a hook rather than an exit status.
          (if stage (magit-stage-files names) (magit-unstage-files names))
          (when (equal before (omnidiff-magit--index names))
            (user-error "Index unchanged; check the Magit process log"))))
      (omnidiff-dual-close session t)
      (when-let* ((buf (omnidiff-magit--review-buffer review))
                  (_ (buffer-live-p buf)))
        (with-current-buffer buf (omnidiff-refresh))))))

(defun omnidiff-magit--line-at (hunk before line text)
  "Find source LINE containing TEXT in one Magit HUNK, or return nil."
  (when-let* ((n (car (omnidiff-magit--slot hunk (if before 'from-range 'to-range))))
              (_ (<= n line)))
    (save-excursion
      (goto-char (omnidiff-magit--slot hunk 'content))
      (let ((end (omnidiff-magit--slot hunk 'end))
            (sign (if before ?- ?+)))
        (catch 'match
          (while (and (< (point) end) (<= n line))
            (when (memq (char-after) (list ?\s sign))
              (when (and (= n line)
                         (equal text (buffer-substring-no-properties
                                      (1+ (pos-bol)) (pos-eol))))
                (throw 'match (point)))
              (cl-incf n))
            (forward-line))
          nil)))))

(defun omnidiff-magit--find-hunk (review path before line text)
  "Return a matching live Magit section and position, never a synthetic patch."
  (when-let* ((parent (omnidiff-magit--section review path)))
    (magit-section-show parent)
    (cl-loop for h in (omnidiff-magit--slot parent 'children)
             thereis (when-let* ((_ (eq (omnidiff-magit--slot h 'type) 'hunk))
                                 (pos (omnidiff-magit--line-at
                                       h before line text)))
                       (cons h pos)))))

(defun omnidiff-magit--hunk (review file session)
  "Hand a real Git hunk back to Magit.  Never manufacture a token patch."
  (omnidiff-magit--check-current review file session)
  (let* ((path (omnidiff-file-target-path file))
         (line (line-number-at-pos nil t))
         (before (eq omnidiff-dual--side 'before))
         (origin (omnidiff-magit--review-origin review))
         (text (buffer-substring-no-properties (pos-bol) (pos-eol))))
    (when (omnidiff-dual-session-mutated-p session)
      (omnidiff-magit--refresh review))
    (unless (with-current-buffer origin
              (omnidiff-magit--find-hunk review path before line text))
      (user-error "No matching Git hunk in Magit; select one there"))
    (omnidiff-dual-close session t)
    (pop-to-buffer origin)
    (when-let* ((found (omnidiff-magit--find-hunk review path before line text)))
      (magit-section-show (car found))
      (goto-char (cdr found))
      (message "Git hunk · %s in Magit applies to this hunk, not a token"
               (if (eq (omnidiff-magit--review-kind review) 'staged)
                   "u: unstage"
                 "s: stage")))))

(defun omnidiff-magit--actions (review file)
  "Expose only meaningful index operations for this comparison."
  (let ((kind (omnidiff-magit--review-kind review)))
    (when (and (memq kind '(staged unstaged untracked))
               (not (member (omnidiff-file-new-mode file) '("120000" "160000")))
               (not (member (omnidiff-file-old-mode file) '("120000" "160000"))))
      (append (list (if (eq kind 'staged) :unstage-file :stage-file)
                    (lambda (s) (omnidiff-magit--stage review file s)))
              (unless (eq kind 'untracked)
                (list :review-hunk
                      (lambda (s) (omnidiff-magit--hunk review file s))))))))

(defun omnidiff-magit--navigation (review buffer file direct)
  "Build callbacks for FILE.  Only DIRECT sessions need lazy file stepping."
  (append
   (omnidiff-magit--actions review file)
   (list :labels (pcase (omnidiff-magit--review-kind review)
                   ('unstaged '("Index" . "Worktree"))
                   ('staged '("HEAD" . "Index"))
                   ('untracked '("New file" . "Worktree")))
         :on-quit
         (lambda (s)
           (when (and direct
                      (not (omnidiff-magit--review-overview-p review))
                      (eq (omnidiff-magit--review-buffer review) buffer)
                      (buffer-live-p buffer))
             (setf (omnidiff-magit--review-buffer review) nil)
             (kill-buffer buffer))
           (when (omnidiff-dual-session-mutated-p s)
             (omnidiff-magit--refresh review))))
   (when direct
     (let* ((path (omnidiff-file-target-path file))
            (paths (omnidiff-magit--review-paths review))
            (index (or (cl-position path paths :test #'equal) 0))
            (total (length paths))
            (reviewed (omnidiff-magit--review-reviewed review)))
       (when (and (gethash path reviewed)
                  (not (equal (gethash path reviewed)
                              (omnidiff-engine-file-signature file))))
         (remhash path reviewed))
       (cl-labels ((step (s direction &optional unreviewed)
                     (when (and (not unreviewed) (= total 1))
                       (user-error "Only one file in this group"))
                     (cl-loop for i from 1 below total
                              for next = (nth (mod (+ index (* direction i)) total)
                                              paths)
                              unless (and unreviewed (gethash next reviewed))
                              return (progn
                                       (omnidiff-magit--run review next s)
                                       next))))
         (list :file-index (1+ index) :file-total total
               :refresh (lambda (s)
                          (omnidiff-magit--run
                           review path s (line-number-at-pos nil t)
                           omnidiff-dual--side))
               :next-file (lambda (s) (step s 1))
               :prev-file (lambda (s) (step s -1))
               :next-unreviewed (lambda (s) (step s 1 t))
               :reviewed-p (lambda () (gethash path reviewed))
               :toggle-reviewed
               (lambda ()
                 (if (gethash path reviewed)
                     (progn (remhash path reviewed) nil)
                   (puthash path (omnidiff-engine-file-signature file) reviewed)
                   t))
               :review-progress (lambda () (cons (hash-table-count reviewed) total))
               :open-overview (lambda (s)
                                (omnidiff-dual-close s t)
                                (omnidiff-magit--run review))))))))

(defun omnidiff-magit--run (review &optional path reuse line side)
  "Compute only PATH for direct review, or REVIEW's full filtered Overview."
  (unless (buffer-live-p (omnidiff-magit--review-origin review))
    (user-error "Magit buffer was closed"))
  (let* ((origin (omnidiff-magit--review-origin review))
         (root (omnidiff-magit--review-directory review))
         (filters (if path
                      (omnidiff-magit--pathspecs review (list path))
                    (omnidiff-magit--review-filters review)))
         (cmd (append (omnidiff-magit--review-command review)
                      (when filters (cons "--" filters))))
         (name (format "*OmniDiff %s: %s*"
                       (omnidiff-magit--review-label review)
                       (buffer-name origin)))
         (buf (if (and reuse (buffer-live-p (omnidiff-magit--review-buffer review)))
                  (omnidiff-magit--review-buffer review)
                (get-buffer-create (if path (concat " " name) name)))))
    (setf (omnidiff-magit--review-buffer review) buf)
    (omnidiff-run
     buf cmd (omnidiff-magit--review-label review) root
     (when reuse (omnidiff-dual--session-preset reuse))
     :whole-updates (if reuse
                        (omnidiff-dual--session-whole-updates reuse)
                      omnidiff-whole-updates)
     :paint-reindent-moves
     (if reuse
         (omnidiff-dual--session-paint-reindent-moves reuse)
       omnidiff-paint-reindent-moves)
     :navigation (lambda (file) (omnidiff-magit--navigation review buf file path))
     :on-ready
     (lambda (buffer diff)
       (let ((file (and path
                        (cl-find path (omnidiff-diff-files diff)
                                 :key #'omnidiff-file-target-path
                                 :test #'equal))))
         (cond
          ((or (not (buffer-live-p origin))
               (and reuse (not (memq reuse omnidiff-dual--sessions))))
           (kill-buffer buffer))
          ((and file (omnidiff-file-json-diff file)
                (omnidiff--file-text-dual-p file))
           (unless reuse (pop-to-buffer origin))
           (omnidiff--open-dual buffer file
                                :reuse-session reuse
                                :target-line line
                                :target-side side))
          ((and path (null file))
           (cond
            ((not reuse) (kill-buffer buffer))
            ((equal path (omnidiff-dual-session-display-path reuse))
             (omnidiff-dual-close reuse t)
             (omnidiff-magit--refresh review)))
           (message "No current changes for %s" path))
          (t
           (setf (omnidiff-magit--review-overview-p review) t)
           (when reuse
             (omnidiff-dual-close reuse t))
           (with-current-buffer buffer
             (when path (rename-buffer name t))
             (setq omnidiff--reviewed-files
                   (copy-hash-table (omnidiff-magit--review-reviewed review))))
           (omnidiff--present-overview buffer diff))))))))

;;;###autoload
(defun omnidiff-magit ()
  "Review the file, selected files, group or revision at point in Magit."
  (interactive)
  (unless (derived-mode-p 'magit-mode)
    (user-error "Run Semantic Diff from Magit"))
  (let* ((section (magit-current-section))
         (scope (magit-diff-scope))
         (kind (magit-diff-type))
         (file (pcase (omnidiff-magit--slot section 'type)
                 ('file section)
                 ('hunk (omnidiff-magit--slot section 'parent))))
         (path (and file (omnidiff-magit--slot file 'value)))
         (selected (and (eq scope 'files) (magit-region-values 'file t)))
         (filters (omnidiff-magit--filters))
         (single (and path (not selected) (not current-prefix-arg)
                      (or (null filters) (member path filters))
                      (not (directory-name-p path))))
         (hunk (memq scope '(region hunk hunks)))
         (before (and hunk (eq (char-after (pos-bol)) ?-)))
         (line (and hunk (magit-diff-hunk-line section before)))
         (group (if file (omnidiff-magit--slot file 'parent) section))
         (sections (make-hash-table :test #'equal))
         paths)
    (dolist (child (omnidiff-magit--slot group 'children))
      (when (eq (omnidiff-magit--slot child 'type) 'file)
        (let ((name (omnidiff-magit--slot child 'value)))
          (puthash name (magit-section-ident child) sections)
          (when (and (not (directory-name-p name))
                     (or (not filters) (member name filters)))
            (push name paths)))))
    (pcase-let* ((`(,type ,label ,command)
                  (omnidiff-magit--command (omnidiff-magit--revision kind)))
                 (review (make-omnidiff-magit--review
                          :origin (current-buffer)
                          :directory (magit-toplevel)
                          :kind type :command command :label label
                          :sections sections :filters filters
                          :paths (or (nreverse paths) (and path (list path)))
                          :reviewed (make-hash-table :test #'equal))))
      (when selected
        (setf (omnidiff-magit--review-filters review)
              (omnidiff-magit--pathspecs review selected)))
      (omnidiff-magit--run review (and single path) nil line
                           (when line (if before 'before 'after))))))

;;;###autoload
(defun omnidiff-magit-setup ()
  "Add a single Semantic Diff action to the Magit diff transient."
  (interactive)
  (with-eval-after-load 'magit-diff
    (unless (ignore-errors (transient-get-suffix 'magit-diff "D"))
      (transient-append-suffix 'magit-diff '(-1 -1)
        [("D" "Semantic Diff" omnidiff-magit)]))))

(provide 'omnidiff-magit)
;;; omnidiff-magit.el ends here
