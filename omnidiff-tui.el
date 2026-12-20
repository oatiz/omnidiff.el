;;; omnidiff-tui.el --- Optional native terminal viewer -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz | GPL-3.0-or-later

;;; Commentary:
;; Loaded only by M-x omnidiff-open-in-tui.  This is independent of
;; reviewing source in an ordinary Emacs terminal frame.

;;; Code:

(require 'omnidiff)
(declare-function vterm "ext:vterm" (&optional arg))
(declare-function eat-make "ext:eat" (name program &optional startfile &rest switches))
(declare-function eat "ext:eat" (&optional program arg))
(declare-function term-mode "term" ())
(declare-function term-exec "term" (buffer name command startfile switches))
(declare-function term-char-mode "term" ())
(defvar vterm-shell)

(defcustom omnidiff-tui-launcher 'auto
  "Terminal backend used by `omnidiff-open-in-tui'.
`auto' prefers `eat', then `vterm', then `ansi-term'.  A function is called
as `(FN ARGV BUFFER-NAME DIR)'; temp files live with its returned buffer or
else until the caller buffer is killed or Emacs exits."
  :group 'omnidiff
  :type '(choice (const :tag "Auto (eat -> vterm -> ansi-term)" auto) (const :tag "Eat" eat)
          (const :tag "Vterm" vterm) (const :tag "Built-in ansi-term" ansi-term) (function :tag "Custom launcher function")))
(defvar-local omnidiff--tui-tmpdirs nil "Temp dirs owned by a TUI or caller.")
(defvar omnidiff--ext-tui-tmpdirs nil "Temp dirs kept for async external TUIs.")

(defun om--cleanup-tui () (let ((ds (prog1 omnidiff--tui-tmpdirs (setq omnidiff--tui-tmpdirs nil))))
  (dolist (d ds) (setq omnidiff--ext-tui-tmpdirs (delete d omnidiff--ext-tui-tmpdirs))) (om--rm-dirs ds)))
(defun om--cleanup-ext-tui () (om--rm-dirs (prog1 omnidiff--ext-tui-tmpdirs (setq omnidiff--ext-tui-tmpdirs nil))))

(defun om--tui-pair (bf af label dir &optional tmpdir)
  (let* ((bin (or (executable-find omnidiff-executable) (user-error "Cannot find %s in exec-path" omnidiff-executable)))
         (argv (list bin "--mode" "tui" "--" bf af)) (lbl (or label "diff")) (buf-name (format "*omnidiff tui: %s*" lbl))
         (base-clean (format "omnidiff tui: %s" lbl)) (default-directory (or dir default-directory)) (caller (current-buffer))
         (launcher (if (eq omnidiff-tui-launcher 'auto)
                       (cond ((or (fboundp 'eat-make) (require 'eat nil t)) 'eat) ((or (fboundp 'vterm) (require 'vterm nil t)) 'vterm) (t 'ansi-term))
                     omnidiff-tui-launcher))
         (custom-p (and (not (memq launcher '(eat vterm ansi-term))) (functionp launcher))) tui-buf keep)
    (cl-flet ((attach (b) (with-current-buffer b (push tmpdir omnidiff--tui-tmpdirs) (add-hook 'kill-buffer-hook #'om--cleanup-tui nil t)))
              (cmd-str () (mapconcat #'shell-quote-argument argv " ")))
      (unwind-protect (progn (setq tui-buf (cond
        ((eq launcher 'eat) (unless (or (fboundp 'eat-make) (require 'eat nil t) (fboundp 'eat)) (user-error "Package `eat' is not installed"))
         (if (not (fboundp 'eat-make)) (eat (cmd-str))
           (let ((c (replace-regexp-in-string "\\`\\*\\(.*?\\)\\*\\(<[0-9]+>\\)?\\'" "\\1\\2" (generate-new-buffer-name buf-name))))
             (cl-loop for n from 2 while (get-buffer (format "*%s*" c)) do (setq c (format "%s<%d>" base-clean n)))
             (let ((b (apply #'eat-make c (car argv) nil (cdr argv)))) (when (buffer-live-p b) (pop-to-buffer b)) b))))
        ((eq launcher 'vterm) (unless (or (fboundp 'vterm) (require 'vterm nil t)) (user-error "Package `vterm' is not installed"))
         (let ((vterm-shell (cmd-str))) (vterm (generate-new-buffer-name buf-name))))
        (custom-p (funcall launcher argv buf-name default-directory))
        (t (require 'term) (let ((b (generate-new-buffer buf-name)))
                             (with-current-buffer b (setq default-directory (or dir default-directory))
                               (term-mode) (term-exec b buf-name (car argv) nil (cdr argv)) (term-char-mode)) (pop-to-buffer b) b))))
        (when tmpdir (cond ((buffer-live-p tui-buf) (attach tui-buf) (setq keep t))
                           (custom-p (when (buffer-live-p caller) (attach caller)) (push tmpdir omnidiff--ext-tui-tmpdirs)
                                     (add-hook 'kill-emacs-hook #'om--cleanup-ext-tui) (setq keep t)))) tui-buf)
        (when (and tmpdir (not keep)) (om--rm-dirs (list tmpdir)))))))

;;;###autoload
(defun omnidiff-open-in-tui ()
  "Inspect the current Dual snapshots or Overview file in a terminal."
  (interactive)
  (let* ((session (omnidiff-dual-active-session))
         (file (and (not session) (derived-mode-p 'omnidiff-mode) (omnidiff--file-at-point)))
         (dir (or (and file omnidiff--repo-dir) default-directory)))
    (unless (or session (and file (not (string-empty-p (omnidiff-file-target-path file)))))
      (user-error "No OmniDiff file here"))
    (let ((tmpdir (make-temp-file "omnidiff-tui-" t)) keep)
      (unwind-protect
          (let ((sides (if session (omnidiff-dual-session-snapshot-paths session tmpdir)
                         (om--mat-sides file dir tmpdir omnidiff--command))))
            (setq keep (or file (nth 2 sides)))
            (om--tui-pair (car sides) (if session (cadr sides) (cdr sides))
                          (if session (omnidiff-dual-session-display-path session)
                            (omnidiff-file-target-path file))
                          dir (and keep tmpdir)))
        (unless keep (om--rm-dirs (list tmpdir)))))))

(provide 'omnidiff-tui)
;;; omnidiff-tui.el ends here
