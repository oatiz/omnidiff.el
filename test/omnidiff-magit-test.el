;;; omnidiff-magit-test.el --- Real Magit review workflows -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz
;; License: GPL-3.0-or-later

;;; Code:

(require 'omnidiff-test-helper)
(require 'omnidiff-magit)

(defmacro omnidiff-magit-test--with-status (repo origin &rest body)
  "Run BODY in a Magit status buffer ORIGIN for a temporary REPO."
  (declare (indent 2))
  `(progn
     (skip-unless (and (executable-find "git") (executable-find omnidiff-executable)
                       (require 'magit nil t)))
     (omnidiff-test--with-git-repo ,repo
       (save-window-excursion
         (omnidiff-test--with-buffer-cleanup
           ;; Two hunks in a.py, with different old/new line numbers in the second.
           (let ((gap (apply #'concat (make-list 8 "# context\n"))))
             (with-temp-file "a.py" (insert "first = 1\n" gap "value = 1\n"))
             (with-temp-file "b.py" (insert "b = 1\n"))
             (omnidiff-test--git ,repo "add" "a.py" "b.py")
             (omnidiff-test--git ,repo "commit" "-qm" "base")
             (with-temp-file "a.py" (insert "first = 2\nextra = 3\n" gap "value = 2\n"))
             (with-temp-file "b.py" (insert "b = 2\n")))
           (let ((,origin (magit-status-setup-buffer default-directory)))
             ,@body))))))

(defun omnidiff-magit-test--press (key)
  (call-interactively (key-binding (kbd key))))

(defun omnidiff-magit-test--wait-file (path)
  "Wait for Dual to select PATH and follow the selected window in batch."
  (should (omnidiff-test--wait-until
           (lambda ()
             (with-current-buffer (window-buffer)
               (when-let* ((s (omnidiff-dual-active-session)))
                 (equal path (omnidiff-dual-session-display-path s)))))))
  (set-buffer (window-buffer))
  (omnidiff-dual-active-session))

(defun omnidiff-magit-test--open (kind path &optional line)
  "Review PATH in the KIND section, optionally starting on a Git hunk LINE."
  ;; Magit populates collapsed groups such as Untracked files on demand.
  (magit-section-show (should (magit-get-section `((,kind) (status)))))
  (let ((file (should (magit-get-section `((file . ,path) (,kind) (status))))))
    (magit-section-goto file)
    (when line
      (magit-section-show file)
      (search-forward line)
      (should (eq (magit-diff-scope) 'hunk))))
  (omnidiff-magit)
  (omnidiff-magit-test--wait-file path))

(defun omnidiff-magit-test--confirm (repo key answer)
  "Answer just the file confirmation for KEY in temporary REPO."
  (let ((path (omnidiff-dual-session-display-path (omnidiff-dual-active-session))) asked)
    (cl-letf (((symbol-function 'omnidiff-magit--confirm-file)
               (lambda (stage names)
                 (should (file-equal-p repo (magit-toplevel)))
                 (should (eq stage (equal key "s")))
                 (should (equal names (list path)))
                 (setq asked t)
                 answer)))
      (omnidiff-magit-test--press key))
    (should asked)))

(ert-deftest omnidiff-magit-test/single-diff-suffix ()
  (omnidiff-magit-test--with-status repo _origin
    (let ((installed (ignore-errors (transient-get-suffix 'magit-diff "D"))))
      (unwind-protect
          (progn
            (omnidiff-magit-setup)
            (omnidiff-magit-setup)
            (should (equal (cl-loop for s in (transient-suffixes 'magit-diff)
                                    when (equal (oref s key) "D") collect (oref s command))
                           '(omnidiff-magit))))
        (unless installed (transient-remove-suffix 'magit-diff "D"))))))

(ert-deftest omnidiff-magit-test/hunk-lazy-next-and-quit ()
  (omnidiff-magit-test--with-status repo origin
    (let* (computed rendered
           (build (symbol-function 'omnidiff-git-file-from-json))
           (render (symbol-function 'omnidiff-render-buffer)))
      (cl-letf (((symbol-function 'omnidiff-git-file-from-json)
                 (lambda (path &rest args)
                   (push path computed)
                   (apply build path args)))
                ((symbol-function 'omnidiff-render-buffer)
                 (lambda (&rest args)
                   (setq rendered t)
                   (apply render args))))
        (let ((s (omnidiff-magit-test--open 'unstaged "a.py" "-value = 1")))
          (should (eq (current-buffer) (omnidiff-dual-session-before-buf s)))
          (should (= (line-number-at-pos) 10)))
        (should (equal computed '("a.py")))
        (omnidiff-magit-test--press "]")
        (omnidiff-magit-test--wait-file "b.py")
        (should (equal computed '("b.py" "a.py")))
        (should-not rendered)
        (omnidiff-magit-test--press "q")
        (should (eq (window-buffer) origin))))))

(ert-deftest omnidiff-magit-test/explicit-overview-includes-both-files ()
  (omnidiff-magit-test--with-status repo _origin
    (let* (overview
           (omnidiff-after-diff-hook (list (lambda () (setq overview (current-buffer))))))
      (omnidiff-magit-test--open 'unstaged "a.py")
      (should-not overview)
      (omnidiff-magit-test--press "O")
      (should (omnidiff-test--wait-until (lambda () overview)))
      (should (eq (window-buffer) overview))
      (with-current-buffer overview
        (should (derived-mode-p 'omnidiff-mode))
        (should (omnidiff--find-file-header-pos "a.py"))
        (should (omnidiff--find-file-header-pos "b.py"))))))

(ert-deftest omnidiff-magit-test/selection-restricts-overview ()
  "Selecting two file sections must not compute the third file."
  (omnidiff-magit-test--with-status repo _origin
    (with-temp-file "c.py" (insert "c = 1\n"))
    (omnidiff-test--git repo "add" "c.py")
    (with-temp-file "c.py" (insert "c = 2\n"))
    (magit-refresh)
    (let* (overview (transient-mark-mode t)
           (omnidiff-after-diff-hook (list (lambda () (setq overview (current-buffer))))))
      (magit-section-goto (magit-get-section '((file . "a.py") (unstaged) (status))))
      (push-mark (point) t t)
      (magit-section-goto (magit-get-section '((file . "b.py") (unstaged) (status))))
      (should (eq (magit-diff-scope) 'files))
      (omnidiff-magit)
      (should (omnidiff-test--wait-until (lambda () overview)))
      (with-current-buffer overview
        (should (equal (mapcar #'omnidiff-file-target-path (omnidiff-diff-files omnidiff--diff))
                       '("a.py" "b.py")))))))

(ert-deftest omnidiff-magit-test/stale-index-does-not-stage ()
  "Do not silently overwrite index changes made outside the review."
  (omnidiff-magit-test--with-status repo _origin
    (omnidiff-magit-test--open 'unstaged "a.py")
    (omnidiff-test--git repo "add" "a.py")
    (cl-letf (((symbol-function 'omnidiff-magit--confirm-file) (lambda (&rest args) (ert-fail args))))
      (should-error (omnidiff-magit-test--press "s") :type 'user-error))
    (should (equal (omnidiff-test--git repo "diff" "--cached" "--name-only") "a.py"))
    (should (omnidiff-dual-active-session))))

(ert-deftest omnidiff-magit-test/deleted-path-now-directory ()
  "A literal path can also name a subtree.  Never unstage that subtree."
  (omnidiff-magit-test--with-status repo _origin
    (delete-file "a.py")
    (make-directory "a.py")
    (with-temp-file "a.py/extra.py" (insert "unrelated = True\n"))
    (omnidiff-test--git repo "add" "-A" "--" "a.py")
    (magit-refresh)
    (let ((index (omnidiff-test--git repo "ls-files" "--stage")))
      (omnidiff-magit-test--open 'staged "a.py")
      (cl-letf (((symbol-function 'omnidiff-magit--confirm-file) (lambda (&rest args) (ert-fail args))))
        (should-error (omnidiff-magit-test--press "U") :type 'user-error))
      (should (equal index (omnidiff-test--git repo "ls-files" "--stage"))))))

(ert-deftest omnidiff-magit-test/rename-source-repopulated ()
  (omnidiff-magit-test--with-status repo _origin
    (omnidiff-test--git repo "mv" "a.py" "moved.py")
    (magit-refresh)
    (omnidiff-magit-test--open 'staged "moved.py")
    (with-temp-file "a.py" (insert "other = True\n"))
    (omnidiff-test--git repo "add" "a.py")
    (let ((index (omnidiff-test--git repo "ls-files" "--stage")))
      (cl-letf (((symbol-function 'omnidiff-magit--confirm-file) (lambda (&rest args) (ert-fail args))))
        (should-error (omnidiff-magit-test--press "U") :type 'user-error))
      (should (equal index (omnidiff-test--git repo "ls-files" "--stage"))))))

(ert-deftest omnidiff-magit-test/explicit-index-comparison-base ()
  (omnidiff-magit-test--with-status repo _origin
    (omnidiff-test--git repo "add" "a.py")
    (omnidiff-test--git repo "commit" "-qm" "second")
    (with-temp-file "a.py" (insert "third = True\n"))
    (omnidiff-test--git repo "add" "a.py")
    (magit-diff-staged "HEAD^")
    (goto-char (point-min))
    (search-forward "a.py")
    (omnidiff-magit)
    (let ((s (omnidiff-magit-test--wait-file "a.py")))
      (with-current-buffer (omnidiff-dual-session-before-buf s)
        (should (string-prefix-p "first = 1" (buffer-string))))
      (with-current-buffer (omnidiff-dual-session-after-buf s)
        (should (equal "third = True\n" (buffer-string))))
      (should-error (omnidiff-magit-test--press "U") :type 'user-error))))

(ert-deftest omnidiff-magit-test/status-group-file-filter ()
  (omnidiff-magit-test--with-status repo _origin
    (setq-local magit-buffer-diff-files '("b.py"))
    (magit-section-goto (magit-get-section '((unstaged) (status))))
    (let* (overview (omnidiff-after-diff-hook (list (lambda () (setq overview (current-buffer))))))
      (omnidiff-magit)
      (should (omnidiff-test--wait-until (lambda () overview)))
      (with-current-buffer overview
        (should (equal (mapcar #'omnidiff-file-target-path (omnidiff-diff-files omnidiff--diff)) '("b.py")))))))

(ert-deftest omnidiff-magit-test/revision-is-read-only ()
  (omnidiff-magit-test--with-status repo _origin
    (magit-show-commit "HEAD")
    (goto-char (point-min))
    (search-forward "a.py")
    (omnidiff-magit)
    (let ((s (omnidiff-magit-test--wait-file "a.py")))
      (should-not (omnidiff-dual-session-editable-after-p s))
      (should-error (omnidiff-magit-test--press "s") :type 'user-error)
      (should-error (omnidiff-magit-test--press "U") :type 'user-error)
      (should-error (omnidiff-magit-test--press "C-c h") :type 'user-error))))

(ert-deftest omnidiff-magit-test/confirm-whole-file-stage-and-unstage ()
  (omnidiff-magit-test--with-status repo origin
    (let (changes)
      (add-hook 'magit-before-change-functions
                (lambda (files _task) (push files changes)) nil t)
      (omnidiff-magit-test--open 'unstaged "a.py")
      (omnidiff-magit-test--confirm repo "s" nil)
      (should (equal (omnidiff-test--git repo "diff" "--cached" "--name-only") ""))
      (omnidiff-magit-test--confirm repo "s" t)
      (should (eq (window-buffer) origin))
      (should (equal (omnidiff-test--git repo "diff" "--cached" "--name-only") "a.py"))
      (should (equal (omnidiff-test--git repo "diff" "--name-only") "b.py"))
      (omnidiff-magit-test--open 'staged "a.py")
      (omnidiff-magit-test--confirm repo "U" nil)
      (should (equal (omnidiff-test--git repo "diff" "--cached" "--name-only") "a.py"))
      (omnidiff-magit-test--confirm repo "U" t)
      (should (eq (window-buffer) origin))
      (should (equal (omnidiff-test--git repo "diff" "--cached" "--name-only") ""))
      (should (equal changes '(("a.py") ("a.py")))))))

(ert-deftest omnidiff-magit-test/unsaved-worktree-refuses-stage-and-handoff ()
  (omnidiff-magit-test--with-status repo _origin
    (with-current-buffer (find-file-noselect "a.py")
      (goto-char (point-max))
      (insert "unsaved = True\n"))
    (omnidiff-magit-test--open 'unstaged "a.py" "+extra = 3")
    (cl-letf (((symbol-function 'omnidiff-magit--confirm-file) (lambda (&rest args) (ert-fail args))))
      (should-error (omnidiff-magit-test--press "s") :type 'user-error)
      (should-error (omnidiff-magit-test--press "C-c h") :type 'user-error))
    (should (omnidiff-dual-active-session))
    (should (equal (omnidiff-test--git repo "diff" "--cached" "--name-only") ""))))

(ert-deftest omnidiff-magit-test/handoff-follows-current-line-without-mutation ()
  (omnidiff-magit-test--with-status repo origin
    (let ((diff (omnidiff-test--git repo "diff"))
          (s (omnidiff-magit-test--open 'unstaged "a.py" "+extra = 3")))
      (should (eq (current-buffer) (omnidiff-dual-session-after-buf s)))
      (should (= (line-number-at-pos) 2))
      (search-forward "value = 2")
      (omnidiff-magit-test--press "C-c h")
      (should (eq (window-buffer) origin))
      (should (eq (magit-diff-scope) 'hunk))
      (should (equal (magit-file-at-point) "a.py"))
      (should (looking-at-p "[+]value = 2$"))
      (should (= (magit-diff-hunk-line (magit-current-section) nil) 11))
      (should (equal (omnidiff-test--git repo "diff") diff))
      (should (equal (omnidiff-test--git repo "diff" "--cached") "")))))

(ert-deftest omnidiff-magit-test/untracked-file-stage-without-git-hunk ()
  (omnidiff-magit-test--with-status repo _origin
    (with-temp-file "new.py" (insert "new = True\n"))
    (magit-refresh)
    (omnidiff-magit-test--open 'untracked "new.py")
    (should-error (omnidiff-magit-test--press "C-c h") :type 'user-error)
    (omnidiff-magit-test--confirm repo "s" t)
    (should (equal (omnidiff-test--git repo "diff" "--cached" "--name-only") "new.py"))))

(provide 'omnidiff-magit-test)
;;; omnidiff-magit-test.el ends here
