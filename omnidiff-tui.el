;;; omnidiff-tui.el --- Optional native terminal viewer -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz | GPL-3.0-or-later

;;; Commentary:
;; Loaded only by M-x omnidiff-open-in-tui.  This is independent of
;; reviewing source in an ordinary Emacs terminal frame.

;;; Code:

(require 'omnidiff)
(declare-function vterm "ext:vterm" (&optional arg))
(declare-function eat-make "ext:eat"
                  (name program &optional startfile &rest switches))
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
  :type '(choice (const :tag "Auto (eat -> vterm -> ansi-term)" auto)
                 (const :tag "Eat" eat)
                 (const :tag "Vterm" vterm)
                 (const :tag "Built-in ansi-term" ansi-term)
                 (function :tag "Custom launcher function")))

(defvar-local omnidiff--tui-tmpdirs nil
  "Temp dirs owned by a TUI or caller.")

(defvar omnidiff--ext-tui-tmpdirs nil
  "Temp dirs kept for async external TUIs.")

(defun omnidiff-tui--cleanup ()
  "Delete temp dirs owned by the current TUI or caller buffer."
  (let ((dirs (prog1 omnidiff--tui-tmpdirs
                (setq omnidiff--tui-tmpdirs nil))))
    (dolist (dir dirs)
      (setq omnidiff--ext-tui-tmpdirs (delete dir omnidiff--ext-tui-tmpdirs)))
    (omnidiff-engine-delete-dirs dirs)))

(defun omnidiff-tui--cleanup-external ()
  "Delete temp dirs retained for external TUI processes on Emacs exit."
  (omnidiff-engine-delete-dirs
   (prog1 omnidiff--ext-tui-tmpdirs
     (setq omnidiff--ext-tui-tmpdirs nil))))

(defun omnidiff-tui--resolve-launcher ()
  "Resolve `omnidiff-tui-launcher' into a concrete backend symbol or function."
  (if (eq omnidiff-tui-launcher 'auto)
      (cond ((or (fboundp 'eat-make) (require 'eat nil t)) 'eat)
            ((or (fboundp 'vterm) (require 'vterm nil t)) 'vterm)
            (t 'ansi-term))
    omnidiff-tui-launcher))

(defun omnidiff-tui--launch-eat (argv buf-name base-clean)
  "Launch `omnidiff' ARGV inside an `eat' terminal buffer named BUF-NAME."
  (unless (or (fboundp 'eat-make) (require 'eat nil t) (fboundp 'eat))
    (user-error "Package `eat' is not installed"))
  (if (not (fboundp 'eat-make))
      (eat (mapconcat #'shell-quote-argument argv " "))
    (let ((clean (replace-regexp-in-string
                  "\\`\\*\\(.*?\\)\\*\\(<[0-9]+>\\)?\\'" "\\1\\2"
                  (generate-new-buffer-name buf-name))))
      (cl-loop for n from 2
               while (get-buffer (format "*%s*" clean))
               do (setq clean (format "%s<%d>" base-clean n)))
      (let ((buf (apply #'eat-make clean (car argv) nil (cdr argv))))
        (when (buffer-live-p buf) (pop-to-buffer buf))
        buf))))

(defun omnidiff-tui--open-pair (bf af label dir &optional tmpdir)
  "Open `omnidiff --mode tui' comparing BF and AF in a terminal buffer."
  (let* ((bin (or (executable-find omnidiff-executable)
                  (user-error "Cannot find %s in exec-path" omnidiff-executable)))
         (argv (list bin "--mode" "tui" "--" bf af))
         (lbl (or label "diff"))
         (buf-name (format "*omnidiff tui: %s*" lbl))
         (base-clean (format "omnidiff tui: %s" lbl))
         (default-directory (or dir default-directory))
         (caller (current-buffer))
         (launcher (omnidiff-tui--resolve-launcher))
         (custom-p (and (not (memq launcher '(eat vterm ansi-term)))
                        (functionp launcher)))
         tui-buf keep)
    (cl-flet ((attach (buf)
                (with-current-buffer buf
                  (push tmpdir omnidiff--tui-tmpdirs)
                  (add-hook 'kill-buffer-hook #'omnidiff-tui--cleanup nil t))))
      (unwind-protect
          (progn
            (setq tui-buf
                  (cond
                   ((eq launcher 'eat)
                    (omnidiff-tui--launch-eat argv buf-name base-clean))
                   ((eq launcher 'vterm)
                    (unless (or (fboundp 'vterm) (require 'vterm nil t))
                      (user-error "Package `vterm' is not installed"))
                    (let ((vterm-shell (mapconcat #'shell-quote-argument argv " ")))
                      (vterm (generate-new-buffer-name buf-name))))
                   (custom-p
                    (funcall launcher argv buf-name default-directory))
                   (t
                    (require 'term)
                    (let ((buf (generate-new-buffer buf-name)))
                      (with-current-buffer buf
                        (setq default-directory (or dir default-directory))
                        (term-mode)
                        (term-exec buf buf-name (car argv) nil (cdr argv))
                        (term-char-mode))
                      (pop-to-buffer buf)
                      buf))))
            (when tmpdir
              (cond
               ((buffer-live-p tui-buf)
                (attach tui-buf)
                (setq keep t))
               (custom-p
                (when (buffer-live-p caller) (attach caller))
                (push tmpdir omnidiff--ext-tui-tmpdirs)
                (add-hook 'kill-emacs-hook #'omnidiff-tui--cleanup-external)
                (setq keep t))))
            tui-buf)
        (when (and tmpdir (not keep))
          (omnidiff-engine-delete-dirs (list tmpdir)))))))

;;;###autoload
(defun omnidiff-open-in-tui ()
  "Inspect the current Dual snapshots or Overview file in a terminal."
  (interactive)
  (let* ((session (omnidiff-dual-active-session))
         (file (and (not session)
                    (derived-mode-p 'omnidiff-mode)
                    (omnidiff--file-at-point)))
         (dir (or (and file omnidiff--repo-dir) default-directory)))
    (unless (or session
                (and file (not (string-empty-p (omnidiff-file-target-path file)))))
      (user-error "No OmniDiff file here"))
    (omnidiff-engine-with-tmpdir (tmpdir keep "omnidiff-tui-")
      (let ((sides (if session
                       (omnidiff-dual-session-snapshot-paths session tmpdir)
                     (omnidiff--materialize-sides file dir tmpdir
                                                  omnidiff--command))))
        (setq keep (or file (nth 2 sides)))
        (omnidiff-tui--open-pair
         (car sides)
         (if session (cadr sides) (cdr sides))
         (if session
             (omnidiff-dual-session-display-path session)
           (omnidiff-file-target-path file))
         dir (and keep tmpdir))))))

(provide 'omnidiff-tui)
;;; omnidiff-tui.el ends here
