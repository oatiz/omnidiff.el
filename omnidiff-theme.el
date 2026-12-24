;;; omnidiff-theme.el --- Faces and theme integration for omnidiff -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Universal light/dark theme adaptation and semantic faces for `omnidiff'.

;;; Code:

(require 'cl-lib)
(require 'diff-mode)

(declare-function modus-themes-get-color-value "ext:modus-themes" (color &optional overrides theme))
(declare-function modus-themes-get-current-theme "ext:modus-themes" ())

(defgroup omnidiff nil
  "Content-aware Git diffs rendered with `omnidiff'."
  :group 'diff
  :prefix "omnidiff-")

(defun omnidiff-theme--set-option (sym val)
  "Set customize option SYM to VAL and re-apply the active theme palette."
  (set-default sym val)
  (when (featurep 'omnidiff-theme)
    (omnidiff-apply-theme)))

(defcustom omnidiff-color-scheme 'omni-semantic
  "Color palette style: `omni-semantic', `calm-modus', or `neutral-paper'."
  :type '(choice (const omni-semantic)
                 (const calm-modus)
                 (const neutral-paper))
  :group 'omnidiff
  :set #'omnidiff-theme--set-option)

(defcustom omnidiff-custom-palette nil
  "Alist of `(KEY . HEX)' overrides over the resolved theme palette."
  :type '(alist :key-type (choice (const insert-bg)
                                  (const delete-bg)
                                  (const update-bg)
                                  (const move-bg)
                                  (const gutter-insert)
                                  (const gutter-delete)
                                  (const gutter-update)
                                  (const gutter-move)
                                  (const overlay-fg)
                                  (const accent)
                                  (const border))
                :value-type (choice (const nil) string))
  :group 'omnidiff
  :set #'omnidiff-theme--set-option)

(defcustom omnidiff-dual-overlay-foreground 'preserve-syntax
  "Foreground strategy in token highlights (`preserve-syntax' or `uniform')."
  :type '(choice (const preserve-syntax)
                 (const uniform))
  :group 'omnidiff
  :set #'omnidiff-theme--set-option)

(defcustom omnidiff-ui-font-height nil
  "Optional `:height' for `omnidiff-ui' chrome (nil, float, or 1/10pt int)."
  :type '(choice (const nil) float integer)
  :group 'omnidiff
  :set #'omnidiff-theme--set-option)

(defface omnidiff-ui '((t))
  "Base chrome face for `omnidiff' UI elements."
  :group 'omnidiff)

(defface omnidiff-header-line
  '((t :inherit (omnidiff-ui header-line)))
  "Header-line face in Overview buffers."
  :group 'omnidiff)

(defface omnidiff-header-badge
  '((t :inherit (omnidiff-ui highlight) :weight bold))
  "Header badge face."
  :group 'omnidiff)

(defface omnidiff-summary-badge
  '((t :inherit omnidiff-header-badge))
  "Semantic summary badge."
  :group 'omnidiff)

(defface omnidiff-header-file
  '((t :inherit (omnidiff-ui header-line) :weight semi-bold))
  "Sticky current-file name in the Overview header line."
  :group 'omnidiff)

(defface omnidiff-file-header
  '((t :inherit (omnidiff-ui header-line) :weight bold :extend t))
  "File card header banner."
  :group 'omnidiff)

(defface omnidiff-file-accent
  '((t :inherit omnidiff-file-header))
  "File card disclosure indicator and accent bar."
  :group 'omnidiff)

(defface omnidiff-stat-added
  '((t :inherit (omnidiff-file-header success) :weight semi-bold))
  "Added count in file headers."
  :group 'omnidiff)

(defface omnidiff-stat-removed
  '((t :inherit (omnidiff-file-header error) :weight semi-bold))
  "Removed count in file headers."
  :group 'omnidiff)

(defface omnidiff-stat-changed
  '((t :inherit (omnidiff-file-header warning) :weight semi-bold))
  "Updated count in file headers."
  :group 'omnidiff)

(defface omnidiff-stat-moved
  '((t :inherit (omnidiff-file-header shadow) :weight semi-bold))
  "Moved count in file headers."
  :group 'omnidiff)

(defface omnidiff-stat-index
  '((t :inherit (omnidiff-file-header shadow) :weight normal))
  "File index counter."
  :group 'omnidiff)

(defface omnidiff-file-status-added
  '((t :inherit (omnidiff-file-header diff-added)))
  "Added file badge."
  :group 'omnidiff)

(defface omnidiff-file-status-deleted
  '((t :inherit (omnidiff-file-header diff-removed)))
  "Deleted file badge."
  :group 'omnidiff)

(defface omnidiff-file-status-renamed
  '((t :inherit (omnidiff-file-header warning)))
  "Renamed file badge."
  :group 'omnidiff)

(defface omnidiff-hunk-header
  '((t :inherit (omnidiff-ui header-line) :weight semi-bold :extend t))
  "Hunk header."
  :group 'omnidiff)

(defface omnidiff-hunk-accent
  '((t :inherit omnidiff-hunk-header :weight bold))
  "Hunk disclosure."
  :group 'omnidiff)

(defface omnidiff-hunk-meta
  '((t :inherit (omnidiff-hunk-header shadow) :weight normal))
  "Hunk metadata."
  :group 'omnidiff)

(defface omnidiff-hunk-stat-added
  '((t :inherit (omnidiff-hunk-header success) :weight semi-bold))
  "Added count in hunk headers."
  :group 'omnidiff)

(defface omnidiff-hunk-stat-removed
  '((t :inherit (omnidiff-hunk-header error) :weight semi-bold))
  "Removed count in hunk headers."
  :group 'omnidiff)

(defface omnidiff-hunk-stat-changed
  '((t :inherit (omnidiff-hunk-header warning) :weight semi-bold))
  "Updated count in hunk headers."
  :group 'omnidiff)

(defface omnidiff-hunk-stat-moved
  '((t :inherit (omnidiff-hunk-header shadow) :weight semi-bold))
  "Moved count in hunk headers."
  :group 'omnidiff)

(defface omnidiff-side-bar
  '((t :inherit (omnidiff-ui shadow) :extend t))
  "BEFORE/AFTER label strip."
  :group 'omnidiff)

(defface omnidiff-side-before
  '((t :inherit (omnidiff-ui diff-removed) :weight semi-bold))
  "BEFORE pill."
  :group 'omnidiff)

(defface omnidiff-side-after
  '((t :inherit (omnidiff-ui diff-added) :weight semi-bold))
  "AFTER pill."
  :group 'omnidiff)

(defface omnidiff-gap
  '((t :inherit (omnidiff-ui shadow) :slant italic :extend t))
  "Collapsed unchanged band."
  :group 'omnidiff)

(defface omnidiff-lineno
  '((t :inherit (omnidiff-ui shadow)))
  "Context line number."
  :group 'omnidiff)

(defface omnidiff-lineno-added
  '((t :inherit (omnidiff-lineno success)))
  "Added line-number gutter."
  :group 'omnidiff)

(defface omnidiff-lineno-removed
  '((t :inherit (omnidiff-lineno error)))
  "Removed line-number gutter."
  :group 'omnidiff)

(defface omnidiff-lineno-changed
  '((t :inherit (omnidiff-lineno warning)))
  "Updated line-number gutter."
  :group 'omnidiff)

(defface omnidiff-lineno-moved
  '((t :inherit omnidiff-lineno))
  "Moved line-number gutter."
  :group 'omnidiff)

(defface omnidiff-moved-indicator
  '((t :foreground "grey50"))
  "Moved rail marker."
  :group 'omnidiff)

(defface omnidiff-commit-hash
  '((t :weight bold))
  "Commit hash."
  :group 'omnidiff)

(defface omnidiff-commit-meta
  '((t :inherit shadow))
  "Commit metadata."
  :group 'omnidiff)

(defface omnidiff-image-bar
  '((t :inherit (omnidiff-ui header-line) :extend t))
  "Image toolbar strip."
  :group 'omnidiff)

(defface omnidiff-image-mode-active
  '((t :inherit (omnidiff-ui highlight) :weight bold))
  "Active image mode."
  :group 'omnidiff)

(defface omnidiff-image-mode-inactive
  '((t :inherit (omnidiff-ui shadow)))
  "Inactive image mode."
  :group 'omnidiff)

(defface omnidiff-image-meta
  '((t :inherit (omnidiff-ui shadow)))
  "Image metadata."
  :group 'omnidiff)

(defface omnidiff-image-stat-delta
  '((t :inherit omnidiff-stat-changed))
  "Image delta badge."
  :group 'omnidiff)

(defface omnidiff-image-divider
  '((t :inherit omnidiff-file-accent :weight bold))
  "Swipe divider."
  :group 'omnidiff)

(defface omnidiff-image-frame
  '((t :inherit shadow))
  "Image frame border."
  :group 'omnidiff)

(defface omnidiff-image-diff-highlight
  '((t :foreground "magenta"))
  "Pixel-diff highlight."
  :group 'omnidiff)

(defface omnidiff-dual-token-insert
  '((t :underline t))
  "Inserted source token."
  :group 'omnidiff)

(defface omnidiff-dual-token-delete
  '((t :underline t :strike-through t))
  "Deleted source token."
  :group 'omnidiff)

(defface omnidiff-dual-token-update
  '((t :underline (:style dots)))
  "Updated source token."
  :group 'omnidiff)

(defface omnidiff-dual-token-move
  '((t :underline (:style dashes)))
  "Moved source token."
  :group 'omnidiff)

(defface omnidiff-dual-token-active
  '((t :box (:line-width -1) :underline (:style double-line)))
  "Focused Dual token."
  :group 'omnidiff)

(defface omnidiff-dual-token-counterpart
  '((t :box (:line-width -1)))
  "Focused token's Dual counterpart."
  :group 'omnidiff)

(defface omnidiff-dual-token-related
  '((t :underline (:style double-line)))
  "Related Dual token."
  :group 'omnidiff)

(defface omnidiff-dual-header-before
  '((t :inherit omnidiff-side-before))
  "Active BEFORE pane header pill."
  :group 'omnidiff)

(defface omnidiff-dual-header-after
  '((t :inherit omnidiff-side-after))
  "Active AFTER pane header pill."
  :group 'omnidiff)

(defface omnidiff-dual-header-meta
  '((t :inherit (omnidiff-ui shadow)))
  "Dual pane header metadata."
  :group 'omnidiff)

(defface omnidiff-dual-header-before-inactive
  '((t :inherit (omnidiff-ui shadow)))
  "Inactive BEFORE pane header pill."
  :group 'omnidiff)

(defface omnidiff-dual-header-after-inactive
  '((t :inherit (omnidiff-ui shadow)))
  "Inactive AFTER pane header pill."
  :group 'omnidiff)

(defface omnidiff-dual-header-file
  '((t :inherit omnidiff-ui :weight semi-bold))
  "Dual pane header file label."
  :group 'omnidiff)

(defface omnidiff-dual-header-badge
  '((t :inherit omnidiff-summary-badge))
  "Dual pane header badge."
  :group 'omnidiff)

(defface omnidiff-dual-fold-banner
  '((t :inherit omnidiff-gap :extend t))
  "Collapsed unchanged banner in Dual panes."
  :group 'omnidiff)

(defface omnidiff-dual-gutter-insert
  '((t :inherit (omnidiff-ui success) :weight bold))
  "Dual fringe bar for insertions."
  :group 'omnidiff)

(defface omnidiff-dual-gutter-delete
  '((t :inherit (omnidiff-ui error) :weight bold))
  "Dual fringe bar for deletions."
  :group 'omnidiff)

(defface omnidiff-dual-gutter-update
  '((t :inherit (omnidiff-ui warning) :weight bold))
  "Dual fringe bar for updates."
  :group 'omnidiff)

(defface omnidiff-dual-gutter-move
  '((t :inherit (omnidiff-ui shadow) :weight bold))
  "Dual fringe bar for moves."
  :group 'omnidiff)

(defface omnidiff-container-member-changed
  '((t :inherit (omnidiff-ui warning) :weight semi-bold))
  "Changed member indicator in container cards."
  :group 'omnidiff)

(defface omnidiff-container-member-added
  '((t :inherit (omnidiff-ui success) :weight semi-bold))
  "Added member indicator in container cards."
  :group 'omnidiff)

(defface omnidiff-container-member-removed
  '((t :inherit (omnidiff-ui error) :weight semi-bold))
  "Removed member indicator in container cards."
  :group 'omnidiff)

(defvar omnidiff-theme--revision 0)
(defvar omnidiff-theme--last-applied-key nil)
(defvar omnidiff-theme--semantic-colors-cache nil)
(defvar omnidiff-theme-after-apply-hook nil
  "Normal hook run after `omnidiff-apply-theme' updates palette faces.")

(defconst omnidiff-theme--semantic-color-keys
  '(:insert-bg :delete-bg :update-bg :move-bg
    :overlay-fg :bg-main :bg-chrome :bg-card :border :fg-main :fg-dim
    :accent :gutter-insert :gutter-delete :gutter-update :gutter-move
    :link-insert-bg :link-delete-bg :link-update-bg :link-move-bg
    :link-insert-border :link-delete-border :link-update-border :link-move-border))

(defun omnidiff-theme-revision ()
  "Return current theme revision counter."
  omnidiff-theme--revision)

(defun omnidiff-theme-op-priority (op)
  "Return precedence rank for diff operation OP (higher wins)."
  (pcase op
    ('update 3)
    ((or 'insert 'delete) 2)
    ('move 1)
    (_ 0)))

(defun omnidiff-theme-dual-token-face (op)
  "Return the token face shared by Overview and Dual for diff operation OP."
  (pcase op
    ('insert 'omnidiff-dual-token-insert)
    ('delete 'omnidiff-dual-token-delete)
    ('move 'omnidiff-dual-token-move)
    (_ 'omnidiff-dual-token-update)))

(defun omnidiff-theme--parse-hex (hex)
  "Parse `#rrggbb' string HEX into `(R G B)' integers in 0..255, or nil."
  (when (and (stringp hex)
             (string-match
              "\\`#\\([0-9a-fA-F]\\{2\\}\\)\\([0-9a-fA-F]\\{2\\}\\)\\([0-9a-fA-F]\\{2\\}\\)\\'"
              hex))
    (list (string-to-number (match-string 1 hex) 16)
          (string-to-number (match-string 2 hex) 16)
          (string-to-number (match-string 3 hex) 16))))

(defun omnidiff-theme-color-hex (color)
  "Convert Emacs color name or hex string COLOR to `#rrggbb', or nil."
  (when (and (stringp color)
             (not (string-empty-p color))
             (not (string= color "unspecified"))
             (not (string-prefix-p "unspecified-" color)))
    (if (omnidiff-theme--parse-hex color)
        (downcase color)
      (when-let* ((rgb (ignore-errors (color-name-to-rgb color))))
        (apply #'format "#%02x%02x%02x"
               (mapcar (lambda (c) (round (* 255.0 (max 0.0 (min 1.0 c)))))
                       rgb))))))

(defun omnidiff-theme--blend-hex (c1 c2 ratio)
  "Blend hex colors C1 and C2 by RATIO (0.0 keeps C1, 1.0 yields C2)."
  (let ((a (omnidiff-theme--parse-hex c1))
        (b (omnidiff-theme--parse-hex c2)))
    (if (and a b)
        (apply #'format "#%02x%02x%02x"
               (cl-mapcar (lambda (x y)
                            (round (+ (* (- 1.0 ratio) x) (* ratio y))))
                          a b))
      c1)))

(defun omnidiff-theme-dark-color-p (color)
  "Return non-nil when COLOR is dark (Rec. 709 relative luma < 128)."
  (pcase (or (omnidiff-theme--parse-hex color)
             (when-let* ((h (omnidiff-theme-color-hex color)))
               (omnidiff-theme--parse-hex h)))
    (`(,r ,g ,b) (< (+ (* 0.2126 r) (* 0.7152 g) (* 0.0722 b)) 128.0))
    (_ (eq (frame-parameter nil 'background-mode) 'dark))))

(defun omnidiff-theme--color-distance (c1 c2)
  "Return L1 RGB Manhattan distance between `#rrggbb' colors C1 and C2."
  (let ((a (omnidiff-theme--parse-hex c1))
        (b (omnidiff-theme--parse-hex c2)))
    (when (and a b)
      (cl-loop for x in a for y in b sum (abs (- x y))))))

(defun omnidiff-theme--face-hex (face attr)
  "Resolve FACE attribute ATTR (`:foreground' or `:background') to `#rrggbb'."
  (when (facep face)
    (omnidiff-theme-color-hex
     (pcase attr
       (:foreground (face-foreground face nil t))
       (:background (face-background face nil t))
       (_ (face-attribute face attr nil t))))))

(cl-defstruct (omnidiff-theme--base (:copier nil))
  dark-p bg-main bg-dim bg-inactive bg-active bg-card bg-chrome border
  fg-main fg-dim accent blue-cooler accent-green accent-red accent-yellow
  nuances)

(defun omnidiff-theme--modus-base ()
  "Extract `omnidiff-theme--base' directly from the active Modus theme."
  (cl-flet ((col (name &optional fallback)
              (or (omnidiff-theme-color-hex
                   (modus-themes-get-color-value name t))
                  fallback))
            (blend (a b r) (omnidiff-theme--blend-hex a b r)))
    (let* ((frame-dark (eq (frame-parameter nil 'background-mode) 'dark))
           (bg (col 'bg-main (if frame-dark "#1e1e2e" "#ffffff")))
           (dk (omnidiff-theme-dark-color-p bg))
           (fg (col 'fg-main (if dk "#e2e4ec" "#1f2328")))
           (dim (col 'bg-dim (blend bg fg 0.06)))
           (inact (col 'bg-inactive (blend bg fg 0.08)))
           (tab-cur (col 'bg-tab-current inact))
           (af (col 'bg-added-faint (if dk "#0c2b1f" "#e0f6e0")))
           (ar (col 'bg-added-refine (if dk "#1a4834" "#bae0ba")))
           (fa (col 'fg-added (if dk "#50d890" "#1a7f37")))
           (rf (col 'bg-removed-faint (if dk "#2f171d" "#ffe8e8")))
           (rr (col 'bg-removed-refine (if dk "#592832" "#f5c2c2")))
           (fr (col 'fg-removed (if dk "#f06875" "#cf222e")))
           (cf (col 'bg-changed-faint (if dk "#2b2414" "#fff3d0")))
           (cr (col 'bg-changed-refine (if dk "#4f4222" "#ebd080")))
           (fc (col 'fg-changed (if dk "#e5c07b" "#9a6700")))
           (bc (col 'blue-cooler (if dk "#61afef" "#0969da")))
           (bbn (col 'bg-blue-nuanced (if dk "#12154a" "#e8ebfa")))
           (bmn (col 'bg-magenta-nuanced))
           (ind-fb (col 'magenta-cooler (if dk "#b4a7f0" "#5c4bb8"))))
      (make-omnidiff-theme--base
       :dark-p dk :bg-main bg :bg-dim dim :bg-inactive inact
       :bg-active (col 'bg-active (blend bg fg 0.14))
       :bg-card (if (equal tab-cur bg) inact tab-cur)
       :bg-chrome (if (equal tab-cur bg) dim (col 'bg-tab-bar dim))
       :border (col 'border (blend bg fg 0.22))
       :fg-main fg :fg-dim (col 'fg-dim (blend fg bg 0.45))
       :accent (col 'blue-warmer bc) :blue-cooler bc
       :accent-green (col 'green (col 'green-cooler fa))
       :accent-red (col 'red (col 'red-warmer fr))
       :accent-yellow (col 'yellow (col 'yellow-warmer fc))
       :nuances (list :bg-added-faint af :fg-added fa
                      :bg-removed-faint rf :fg-removed fr
                      :bg-changed-faint cf :bg-changed-refine cr
                      :fg-changed fc
                      :green-faint (col 'green-faint fa)
                      :red-faint (col 'red-faint fr)
                      :yellow-faint (col 'yellow-faint fc)
                      :indigo (col 'indigo ind-fb)
                      :bg-green-nuanced (col 'bg-green-nuanced af)
                      :bg-sage (col 'bg-sage ar)
                      :bg-plum (if bmn (blend rr bmn 0.45) (blend rr dim 0.42))
                      :bg-ochre (col 'bg-ochre cr)
                      :bg-lavender (col 'bg-lavender bbn)
                      :raw-moved bbn)))))

(defun omnidiff-theme--probe-accent (probe-p faces fallback bg fg dark &optional avoid)
  "Pick first distinct vibrant foreground from FACES when PROBE-P, else FALLBACK."
  (ignore dark)
  (or (when probe-p
        (cl-loop for f in faces
                 for h = (omnidiff-theme--face-hex f :foreground)
                 for rgb = (and h (omnidiff-theme--parse-hex h))
                 when (and rgb
                           (>= (- (apply #'max rgb) (apply #'min rgb)) 30)
                           (>= (or (omnidiff-theme--color-distance h bg) 0) 60)
                           (>= (or (omnidiff-theme--color-distance h fg) 0) 35)
                           (cl-every (lambda (other)
                                       (>= (or (omnidiff-theme--color-distance h other) 0) 70))
                                     avoid))
                 return h))
      fallback))

(defun omnidiff-theme--generic-base (&optional background-mode)
  "Probe active Emacs faces to construct a generic `omnidiff-theme--base'."
  (let* ((fmode (or (frame-parameter nil 'background-mode) 'light))
         (rdark (eq (or background-mode fmode) 'dark))
         (rich (>= (or (display-color-cells) 0) 88))
         (raw-bg (when (and rich (or (null background-mode) (eq background-mode fmode)))
                   (omnidiff-theme--face-hex 'default :background)))
         (probe (and rich
                     (or (null background-mode)
                         (and (eq background-mode fmode)
                              (or (null raw-bg)
                                  (eq (omnidiff-theme-dark-color-p raw-bg) rdark))))))
         (bg (or (and probe raw-bg) (if rdark "#1e1e2e" "#ffffff")))
         (dark (if background-mode rdark (omnidiff-theme-dark-color-p bg)))
         (fg (or (and probe (omnidiff-theme--face-hex 'default :foreground))
                 (if dark "#e2e4ec" "#1f2328")))
         (sh (when probe (omnidiff-theme--face-hex 'shadow :foreground)))
         (fg-dim (if (and sh
                          (>= (or (omnidiff-theme--color-distance sh bg) 0) 40)
                          (>= (or (omnidiff-theme--color-distance sh fg) 0) 25))
                     sh
                   (omnidiff-theme--blend-hex fg bg 0.45))))
    (cl-flet ((bl (r) (omnidiff-theme--blend-hex bg fg r))
              (surf (faces fb)
                (or (when probe
                      (cl-loop for f in faces
                               for h = (omnidiff-theme--face-hex f :background)
                               for d = (and h (omnidiff-theme--color-distance h bg))
                               when (and h (eq (omnidiff-theme-dark-color-p h) dark) (<= 12 d 110))
                               return h))
                    fb)))
      (let* ((accent (omnidiff-theme--probe-accent
                      probe '(link font-lock-keyword-face highlight)
                      (if dark "#61afef" "#0969da") bg fg dark))
             (green (omnidiff-theme--probe-accent
                     probe '(success diff-added)
                     (if dark "#50d890" "#1a7f37") bg fg dark))
             (red (omnidiff-theme--probe-accent
                   probe '(error diff-removed)
                   (if dark "#f06875" "#cf222e") bg fg dark (list green)))
             (yellow (omnidiff-theme--probe-accent
                      probe '(warning diff-changed)
                      (if dark "#e5c07b" "#9a6700") bg fg dark (list green red)))
             (cyan (omnidiff-theme--probe-accent
                    probe '(font-lock-constant-face link)
                    (if dark "#61afef" "#0969da") bg fg dark (list green red yellow))))
        (make-omnidiff-theme--base
         :dark-p dark :bg-main bg
         :bg-dim (bl (if dark 0.06 0.05)) :bg-inactive (bl 0.08)
         :bg-active (bl (if dark 0.15 0.13))
         :bg-card (surf '(header-line mode-line-inactive mode-line)
                        (bl (if dark 0.10 0.07)))
         :bg-chrome (surf '(fringe) (bl (if dark 0.04 0.03)))
         :border (bl (if dark 0.24 0.20))
         :fg-main fg :fg-dim fg-dim :accent accent :blue-cooler cyan
         :accent-green green :accent-red red :accent-yellow yellow)))))

(defun omnidiff-theme--derive-nuances (base)
  "Derive normalized intermediate surface and paper tones from BASE."
  (pcase-let (((cl-struct omnidiff-theme--base
                          dark-p bg-main fg-main fg-dim
                          accent-green accent-red accent-yellow nuances)
               base))
    (cl-flet ((bl (a b r) (omnidiff-theme--blend-hex a b r))
              (nu (k fb) (or (plist-get nuances k) fb)))
      (let* ((grey (if dark-p "#9aa0a6" "#6e7781"))
             (indigo (nu :indigo (if dark-p "#b4a7f0" "#5c4bb8")))
             (faint-mix (if dark-p 0.80 0.88))
             (refine-mix (if dark-p 0.62 0.76))
             (light-mix (if dark-p 0.25 0.10))
             (paper-mix (if dark-p 0.32 0.22)))
        (list :grey grey
              :indigo indigo
              :bg-af (nu :bg-added-faint (bl accent-green bg-main faint-mix))
              :fg-a (nu :fg-added accent-green)
              :bg-rf (nu :bg-removed-faint (bl accent-red bg-main faint-mix))
              :fg-r (nu :fg-removed accent-red)
              :bg-cf (nu :bg-changed-faint (bl accent-yellow bg-main faint-mix))
              :bg-cr (nu :bg-changed-refine (bl accent-yellow bg-main refine-mix))
              :fg-c (nu :fg-changed accent-yellow)
              :gf (nu :green-faint (bl accent-green fg-main light-mix))
              :rf (nu :red-faint (bl accent-red fg-main light-mix))
              :yf (nu :yellow-faint (bl accent-yellow fg-main light-mix))
              :bg-gn (nu :bg-green-nuanced (bl accent-green bg-main (if dark-p 0.78 0.90)))
              :bg-sage (nu :bg-sage (bl (bl accent-green fg-dim 0.30) bg-main (if dark-p 0.76 0.80)))
              :bg-plum (nu :bg-plum (bl (bl accent-red indigo 0.30) bg-main (if dark-p 0.74 0.78)))
              :bg-ochre (nu :bg-ochre (bl (bl accent-yellow fg-dim 0.28) bg-main (if dark-p 0.78 0.80)))
              :bg-lav (nu :bg-lavender (bl indigo bg-main (if dark-p 0.74 0.82)))
              :raw-mov (nu :raw-moved (bl grey bg-main (if dark-p 0.82 0.90)))
              :pg (bl accent-green fg-dim paper-mix)
              :pr (bl accent-red fg-dim paper-mix)
              :py (bl accent-yellow fg-dim paper-mix)
              :pgr (bl fg-dim bg-main (if dark-p 0.20 0.15)))))))

(defun omnidiff-theme--resolve-op-tones (base tones scheme)
  "Resolve token and gutter operation colors from BASE, TONES, and SCHEME."
  (pcase-let* (((cl-struct omnidiff-theme--base
                           dark-p bg-main fg-main fg-dim
                           accent-green accent-red accent-yellow nuances)
                base)
               (calm (eq scheme 'calm-modus))
               (neut (eq scheme 'neutral-paper))
               (nbg (if dark-p 0.74 0.82)))
    (cl-flet ((bl (a b r) (omnidiff-theme--blend-hex a b r))
              (tn (k) (plist-get tones k))
              (cu (k fb)
                (or (when-let* ((v (cdr (assq k omnidiff-custom-palette))))
                      (omnidiff-theme-color-hex v))
                    fb))
              (sc (omni calm-v neut-v)
                (cond (calm calm-v) (neut neut-v) (t omni))))
      (let ((grey (tn :grey))
            (indigo (tn :indigo))
            (pg (tn :pg)) (pr (tn :pr)) (py (tn :py)) (pgr (tn :pgr)))
        (list :ins-bg (cu 'insert-bg
                          (sc (bl accent-green bg-main (if dark-p 0.68 0.74))
                              (tn :bg-sage) (bl pg bg-main nbg)))
              :del-bg (cu 'delete-bg
                          (sc (bl accent-red bg-main (if dark-p 0.68 0.74))
                              (tn :bg-plum) (bl pr bg-main nbg)))
              :upd-bg (cu 'update-bg
                          (sc (bl (if dark-p (bl accent-yellow fg-main 0.14) accent-yellow)
                                  bg-main (if dark-p 0.72 0.74))
                              (if (and dark-p (plist-get nuances :bg-ochre))
                                  (bl (tn :bg-ochre) bg-main 0.22)
                                (tn :bg-ochre))
                              (bl py bg-main nbg)))
              :mov-bg (cu 'move-bg
                          (sc (bl grey bg-main (if dark-p 0.72 0.76))
                              (tn :bg-lav) (bl pgr bg-main nbg)))
              :gi (cu 'gutter-insert
                      (if neut pg (if dark-p (bl accent-green fg-main 0.15) accent-green)))
              :gd (cu 'gutter-delete
                      (if neut pr (if dark-p (bl accent-red fg-main 0.15) accent-red)))
              :gu (cu 'gutter-update
                      (if neut py (if dark-p (bl accent-yellow fg-main 0.12) accent-yellow)))
              :gm (cu 'gutter-move
                      (sc grey (if dark-p (bl indigo fg-dim 0.20) indigo) pgr)))))))

(defun omnidiff-theme--resolve-palette (base scheme)
  "Resolve semantic color plist from `omnidiff-theme--base' BASE and SCHEME."
  (pcase-let* (((cl-struct omnidiff-theme--base
                           dark-p bg-main bg-dim bg-inactive bg-active bg-card
                           bg-chrome border fg-main fg-dim accent blue-cooler
                           accent-green accent-red accent-yellow)
                base)
               (tones (omnidiff-theme--derive-nuances base))
               (ops (omnidiff-theme--resolve-op-tones base tones scheme))
               (calm (eq scheme 'calm-modus))
               (neut (eq scheme 'neutral-paper)))
    (cl-flet ((bl (a b r) (omnidiff-theme--blend-hex a b r))
              (tn (k) (plist-get tones k))
              (op (k) (plist-get ops k))
              (cu (k fb)
                (or (when-let* ((v (cdr (assq k omnidiff-custom-palette))))
                      (omnidiff-theme-color-hex v))
                    fb))
              (sc (omni calm-v neut-v)
                (cond (calm calm-v) (neut neut-v) (t omni))))
      (let* ((border (cu 'border border))
             (accent (cu 'accent accent))
             (grey (tn :grey))
             (indigo (tn :indigo))
             (pg (tn :pg)) (pr (tn :pr)) (py (tn :py)) (pgr (tn :pgr))
             (lbg (if dark-p 0.88 0.93))
             (lkm (if dark-p 0.72 0.62))
             (lbm (if dark-p 0.48 0.50))
             (ins-bg (op :ins-bg)) (del-bg (op :del-bg))
             (upd-bg (op :upd-bg)) (mov-bg (op :mov-bg))
             (gi (op :gi)) (gd (op :gd)) (gu (op :gu)) (gm (op :gm)))
        (list :dark-p dark-p :bg-main bg-main :bg-active bg-active
              :bg-card bg-card :bg-chrome bg-chrome
              :bg-hunk (if dark-p bg-inactive bg-dim)
              :border border
              :hunk-border (if dark-p (bl bg-active border 0.50) border)
              :accent accent
              :hunk-accent (if dark-p (bl accent fg-dim 0.25) accent)
              :fg-main fg-main :fg-dim fg-dim :blue-cooler blue-cooler
              :add-bg (sc (bl accent-green bg-main lbg)
                          (if dark-p (bl (tn :bg-gn) bg-main 0.38) (tn :bg-af))
                          (bl pg bg-main lbg))
              :add-gut-fg (if calm
                              (cu 'gutter-insert
                                  (if dark-p (bl (tn :gf) fg-dim 0.30) (tn :fg-a)))
                            gi)
              :rem-bg (sc (bl accent-red bg-main lbg)
                          (if dark-p (bl (tn :bg-rf) bg-main 0.40) (tn :bg-rf))
                          (bl pr bg-main lbg))
              :rem-gut-fg (if calm
                              (cu 'gutter-delete
                                  (if dark-p (bl (tn :rf) fg-dim 0.30) (tn :fg-r)))
                            gd)
              :chg-bg (sc (bl accent-yellow bg-main lbg)
                          (if dark-p (bl (tn :bg-cf) bg-main 0.35) (tn :bg-cf))
                          (bl py bg-main lbg))
              :chg-ref-bg (if calm (if dark-p (tn :bg-ochre) (tn :bg-cr)) upd-bg)
              :chg-gut-fg (if calm
                              (cu 'gutter-update
                                  (if dark-p (bl (tn :yf) fg-dim 0.25) (tn :fg-c)))
                            gu)
              :mov-bg (sc (bl grey bg-main (if dark-p 0.86 0.92))
                          (if dark-p (bl (tn :bg-lav) bg-main 0.72) (tn :raw-mov))
                          (bl pgr bg-main (if dark-p 0.85 0.90)))
              :mov-gut-fg gm
              :side-before-bg (if dark-p (bl (tn :bg-rf) bg-dim 0.35) (tn :bg-rf))
              :side-after-bg (if dark-p (bl (tn :bg-gn) bg-dim 0.35) (tn :bg-af))
              :stat-add-fg (if neut pg (if dark-p (tn :gf) (tn :fg-a)))
              :stat-rem-fg (if neut pr (if dark-p (tn :rf) (tn :fg-r)))
              :stat-chg-fg (if neut py (if dark-p (tn :yf) (tn :fg-c)))
              :stat-mov-fg (if calm indigo gm)
              :insert-bg ins-bg :delete-bg del-bg
              :update-bg upd-bg :move-bg mov-bg
              :overlay-fg (cu 'overlay-fg fg-main)
              :gutter-insert gi :gutter-delete gd
              :gutter-update gu :gutter-move gm
              :link-insert-bg (bl ins-bg bg-main lkm)
              :link-delete-bg (bl del-bg bg-main lkm)
              :link-update-bg (bl upd-bg bg-main lkm)
              :link-move-bg (bl mov-bg bg-main (if dark-p 0.74 0.64))
              :link-insert-border (bl gi bg-main lbm)
              :link-delete-border (bl gd bg-main lbm)
              :link-update-border (bl gu bg-main lbm)
              :link-move-border (bl gm bg-main (if dark-p 0.52 0.58)))))))

(defconst omnidiff-theme--header-bar-table
  '((omnidiff-header-line :bg-main :fg-dim nil)
    (omnidiff-header-badge :bg-card :accent bold)
    (omnidiff-header-file :bg-main :fg-main semi-bold)
    (omnidiff-dual-header-before :side-before-bg :gutter-delete semi-bold)
    (omnidiff-dual-header-after :side-after-bg :gutter-insert semi-bold)
    (omnidiff-dual-header-meta :bg-chrome :fg-dim nil)
    (omnidiff-dual-header-before-inactive :bg-chrome :rem-gut-fg normal)
    (omnidiff-dual-header-after-inactive :bg-chrome :add-gut-fg normal)
    (omnidiff-dual-header-file :bg-chrome :fg-main semi-bold)
    (omnidiff-dual-header-badge :bg-card :accent semi-bold)))

(defconst omnidiff-theme--surface-table
  '((omnidiff-side-bar :bg-main :fg-dim nil t)
    (omnidiff-gap :bg-chrome :fg-dim italic t)
    (omnidiff-image-bar :bg-chrome :fg-dim nil t)
    (omnidiff-lineno :bg-chrome :fg-dim nil nil)
    (omnidiff-lineno-added :add-bg :add-gut-fg nil nil)
    (omnidiff-lineno-removed :rem-bg :rem-gut-fg nil nil)
    (omnidiff-lineno-changed :chg-bg :chg-gut-fg nil nil)
    (omnidiff-lineno-moved :mov-bg :mov-gut-fg nil nil)
    (omnidiff-image-mode-inactive :bg-chrome :fg-dim nil nil)))

(defconst omnidiff-theme--stat-face-table
  '((omnidiff-stat-added omnidiff-file-header :stat-add-fg)
    (omnidiff-stat-removed omnidiff-file-header :stat-rem-fg)
    (omnidiff-stat-changed omnidiff-file-header :stat-chg-fg)
    (omnidiff-stat-moved omnidiff-file-header :stat-mov-fg)
    (omnidiff-hunk-stat-added omnidiff-hunk-header :stat-add-fg)
    (omnidiff-hunk-stat-removed omnidiff-hunk-header :stat-rem-fg)
    (omnidiff-hunk-stat-changed omnidiff-hunk-header :stat-chg-fg)
    (omnidiff-hunk-stat-moved omnidiff-hunk-header :stat-mov-fg)))

(defun omnidiff-theme--chrome-face-attrs (palette)
  "Build header, card, hunk, and gutter face attribute entries from PALETTE."
  (cl-flet ((g (k) (plist-get palette k)))
    (let ((ul `(:color ,(g :border) :position t))
          (box `(:line-width -1 :color ,(g :border)))
          (ren-bg (omnidiff-theme--blend-hex (g :chg-ref-bg) (g :bg-card) 0.55)))
      `(,@(cl-loop for (face bg fg weight) in omnidiff-theme--header-bar-table
                   collect `(,face :inherit omnidiff-ui
                                   :background ,(g bg) :foreground ,(g fg)
                                   ,@(and weight `(:weight ,weight))
                                   :underline ,ul))
        (omnidiff-file-header :inherit omnidiff-ui :background ,(g :bg-card)
                              :foreground ,(g :fg-main) :weight bold
                              :overline ,(g :bg-active) :extend t)
        (omnidiff-file-accent :inherit omnidiff-file-header :foreground ,(g :accent))
        (omnidiff-stat-index :inherit omnidiff-file-header
                             :foreground ,(g :fg-dim) :weight normal)
        (omnidiff-file-status-added :inherit omnidiff-file-header
                                    :background ,(g :side-after-bg)
                                    :foreground ,(g :add-gut-fg) :box ,box)
        (omnidiff-file-status-deleted :inherit omnidiff-file-header
                                      :background ,(g :side-before-bg)
                                      :foreground ,(g :rem-gut-fg) :box ,box)
        (omnidiff-file-status-renamed :inherit omnidiff-file-header
                                      :background ,ren-bg
                                      :foreground ,(g :chg-gut-fg) :box ,box)
        (omnidiff-hunk-header :inherit omnidiff-ui :background ,(g :bg-hunk)
                              :foreground ,(g :fg-main) :weight semi-bold
                              :overline ,(g :hunk-border) :extend t)
        (omnidiff-hunk-accent :inherit omnidiff-hunk-header
                              :foreground ,(g :hunk-accent) :weight bold)
        (omnidiff-hunk-meta :inherit omnidiff-hunk-header
                            :foreground ,(g :fg-dim) :weight normal)
        ,@(cl-loop for (face parent fg-key) in omnidiff-theme--stat-face-table
                   collect `(,face :inherit ,parent
                                   :foreground ,(g fg-key) :weight semi-bold))
        ,@(cl-loop for (face bg fg slant ext) in omnidiff-theme--surface-table
                   collect `(,face :inherit omnidiff-ui
                                   :background ,(g bg) :foreground ,(g fg)
                                   ,@(and slant `(:slant ,slant))
                                   ,@(and ext '(:extend t))))))))

(defun omnidiff-theme--token-mark-face-attrs (palette)
  "Build source-background-free operation token mark specs from PALETTE."
  (let ((ufg (when (eq omnidiff-dual-overlay-foreground 'uniform)
               (list :foreground (plist-get palette :overlay-fg))))
        (gi (plist-get palette :gutter-insert))
        (gd (plist-get palette :gutter-delete))
        (gu (plist-get palette :gutter-update))
        (gm (plist-get palette :gutter-move)))
    `((omnidiff-dual-token-insert :underline (:color ,gi :style line) ,@ufg)
      (omnidiff-dual-token-delete :underline (:color ,gd :style line)
                                  :strike-through ,gd ,@ufg)
      (omnidiff-dual-token-update :underline (:color ,gu :style dots) ,@ufg)
      (omnidiff-dual-token-move :underline (:color ,gm :style dashes) ,@ufg))))

(defun omnidiff-theme--face-color-attrs (palette)
  "Return `(FACE . ATTRS)' alist for all color-managed faces in PALETTE."
  (cl-flet ((g (k) (plist-get palette k)))
    (let ((fold-rule (omnidiff-theme--blend-hex (g :border) (g :bg-main) 0.35))
          (frame-fg (omnidiff-theme--blend-hex (g :border) (g :bg-main) 0.30))
          (rel-box (omnidiff-theme--blend-hex (g :accent) (g :bg-main) 0.55))
          (counterpart (if (equal (g :accent) (g :fg-dim)) (g :fg-main) (g :fg-dim)))
          (box `(:line-width -1 :color ,(g :border))))
      `(,@(omnidiff-theme--chrome-face-attrs palette)
        (omnidiff-side-before :inherit omnidiff-ui :background ,(g :side-before-bg)
                              :foreground ,(g :rem-gut-fg) :weight semi-bold)
        (omnidiff-side-after :inherit omnidiff-ui :background ,(g :side-after-bg)
                             :foreground ,(g :add-gut-fg) :weight semi-bold)
        (omnidiff-moved-indicator :foreground ,(g :mov-gut-fg))
        (omnidiff-commit-hash :foreground ,(g :blue-cooler) :weight bold)
        (omnidiff-commit-meta :foreground ,(g :fg-dim))
        (omnidiff-image-mode-active :inherit omnidiff-ui :background ,(g :bg-card)
                                    :foreground ,(g :accent) :weight bold)
        (omnidiff-image-meta :inherit omnidiff-ui :foreground ,(g :fg-dim))
        (omnidiff-image-divider :foreground ,(g :accent) :weight bold)
        (omnidiff-image-frame :foreground ,frame-fg)
        (omnidiff-image-diff-highlight :foreground ,(if (g :dark-p) "#e65c8e" "#c82d63"))
        ,@(omnidiff-theme--token-mark-face-attrs palette)
        (omnidiff-dual-token-active :box (:line-width -1 :color ,(g :accent)))
        (omnidiff-dual-token-counterpart :box (:line-width -1 :color ,counterpart))
        (omnidiff-dual-token-related :box (:line-width -1 :color ,rel-box))
        (omnidiff-dual-fold-banner :inherit omnidiff-ui :background ,(g :bg-chrome)
                                   :foreground ,(g :fg-dim) :slant italic
                                   :overline ,fold-rule
                                   :underline (:color ,fold-rule :position t)
                                   :extend t)
        ,@(cl-loop for (face key) in '((omnidiff-dual-gutter-insert :gutter-insert)
                                       (omnidiff-dual-gutter-delete :gutter-delete)
                                       (omnidiff-dual-gutter-update :gutter-update)
                                       (omnidiff-dual-gutter-move :gutter-move))
                   collect `(,face :inherit omnidiff-ui :foreground ,(g key) :weight bold))
        (omnidiff-summary-badge :inherit omnidiff-ui :background ,(g :bg-card)
                                :foreground ,(g :accent) :weight semi-bold :box ,box)
        ,@(cl-loop for (face key) in '((omnidiff-container-member-changed :gutter-update)
                                       (omnidiff-container-member-added :gutter-insert)
                                       (omnidiff-container-member-removed :gutter-delete))
                   collect `(,face :inherit omnidiff-ui
                                   :foreground ,(g key) :weight semi-bold))))))

(defun omnidiff-theme--face-specs (palette &optional light-palette)
  "Build `face-spec-set' display specifications for PALETTE and LIGHT-PALETTE."
  (let ((primary (omnidiff-theme--face-color-attrs palette))
        (light (and light-palette (omnidiff-theme--face-color-attrs light-palette))))
    (cons `(omnidiff-ui ((t ,@(when omnidiff-ui-font-height
                                (list :height omnidiff-ui-font-height)))))
          (cl-loop for e in primary
                   for le = (pop light)
                   for fb = (cdr (assq t (get (car e) 'face-defface-spec)))
                   ;; Even rich terminals lack boxes.  Limit font emphasis to fixed TTY cells.
                   for tty = (pcase (car e)
                               ('omnidiff-dual-token-active
                                '(:weight bold :underline (:style double-line)))
                               ('omnidiff-dual-token-counterpart
                                '(:slant italic :underline t))
                               ('omnidiff-dual-token-related fb))
                   for spec = (if light-palette
                                  (list (cons '((class color) (min-colors 88) (background dark))
                                              (cdr e))
                                        (cons '((class color) (min-colors 88) (background light))
                                              (cdr le))
                                        (cons t fb))
                                (list (cons '((class color) (min-colors 88)) (cdr e))
                                      (cons t fb)))
                   collect (list (car e)
                                 (if tty (cons (cons '((type tty)) tty) spec) spec))))))

(defun omnidiff-theme--active-modus-theme ()
  "Return active Modus theme symbol when topmost in `custom-enabled-themes'."
  (when (and (fboundp 'modus-themes-get-current-theme)
             (fboundp 'modus-themes-get-color-value))
    (when-let* ((cur (modus-themes-get-current-theme)))
      (when (or (null custom-enabled-themes)
                (eq (car custom-enabled-themes) cur))
        cur))))

(defun omnidiff-theme-semantic-colors ()
  "Return a fresh plist of theme-synchronized `#rrggbb' semantic colors."
  (let* ((modus (omnidiff-theme--active-modus-theme))
         (key (list omnidiff-theme--revision modus omnidiff-color-scheme
                    omnidiff-custom-palette
                    (frame-parameter nil 'background-mode)
                    (>= (or (display-color-cells) 0) 88))))
    (unless (and omnidiff-theme--semantic-colors-cache
                 (equal (car omnidiff-theme--semantic-colors-cache) key))
      (let* ((base (if modus
                       (omnidiff-theme--modus-base)
                     (omnidiff-theme--generic-base)))
             (pal (omnidiff-theme--resolve-palette base omnidiff-color-scheme))
             (res (cl-loop for k in omnidiff-theme--semantic-color-keys
                           nconc (list k (plist-get pal k)))))
        (setq omnidiff-theme--semantic-colors-cache (cons (copy-tree key) res))))
    (copy-sequence (cdr omnidiff-theme--semantic-colors-cache))))

(defun omnidiff-theme--on-first-rich-frame (frame)
  "Re-apply palette faces when the first >=88-color FRAME connects."
  (when (and (frame-live-p frame) (>= (or (display-color-cells frame) 0) 88))
    (remove-hook 'after-make-frame-functions #'omnidiff-theme--on-first-rich-frame)
    (with-selected-frame frame
      (omnidiff-apply-theme nil t))))

;;;###autoload
(defun omnidiff-apply-theme (&optional theme force)
  "Apply active theme palette faces for `omnidiff-mode'."
  (when (or (null theme) (memq theme custom-enabled-themes))
    (let* ((modus (omnidiff-theme--active-modus-theme))
           (use-modus (and modus (or (null theme) (eq theme modus))))
           (cells (or (display-color-cells) 0))
           (rich (>= cells 88))
           (key (list (copy-sequence custom-enabled-themes)
                      modus omnidiff-color-scheme
                      (copy-tree omnidiff-custom-palette)
                      omnidiff-dual-overlay-foreground
                      omnidiff-ui-font-height
                      (frame-parameter nil 'background-mode)
                      cells
                      (when rich
                        (list (omnidiff-theme--face-hex 'default :background)
                              (omnidiff-theme--face-hex 'default :foreground))))))
      (when (or force (not (equal key omnidiff-theme--last-applied-key)))
        (setq omnidiff-theme--last-applied-key key
              omnidiff-theme--revision (1+ omnidiff-theme--revision)
              omnidiff-theme--semantic-colors-cache nil)
        (if rich
            (remove-hook 'after-make-frame-functions #'omnidiff-theme--on-first-rich-frame)
          (add-hook 'after-make-frame-functions #'omnidiff-theme--on-first-rich-frame))
        (let ((specs (if (and (not use-modus) (or (not rich) (null custom-enabled-themes)))
                         (omnidiff-theme--face-specs
                          (omnidiff-theme--resolve-palette
                           (omnidiff-theme--generic-base 'dark) omnidiff-color-scheme)
                          (omnidiff-theme--resolve-palette
                           (omnidiff-theme--generic-base 'light) omnidiff-color-scheme))
                       (omnidiff-theme--face-specs
                        (omnidiff-theme--resolve-palette
                         (if use-modus
                             (omnidiff-theme--modus-base)
                           (omnidiff-theme--generic-base))
                         omnidiff-color-scheme)))))
          (dolist (entry specs)
            (face-spec-set (car entry) (cadr entry) 'face-defface-spec)))
        (run-hooks 'omnidiff-theme-after-apply-hook)
        t))))

(add-hook 'enable-theme-functions #'omnidiff-apply-theme)
(add-hook 'disable-theme-functions (lambda (_theme) (omnidiff-apply-theme)))
(add-hook 'modus-themes-after-load-theme-hook #'omnidiff-apply-theme)
(omnidiff-apply-theme)

(provide 'omnidiff-theme)
;;; omnidiff-theme.el ends here
