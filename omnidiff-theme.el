;;; omnidiff-theme.el --- Faces and theme integration for omnidiff -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz | GPL-3.0-or-later | https://github.com/oatiz/omnidiff.el

;;; Code:

(require 'cl-lib)
(require 'diff-mode)

(declare-function modus-themes-get-color-value "ext:modus-themes" (color &optional overrides theme))
(declare-function modus-themes-get-current-theme "ext:modus-themes" ())

(defgroup omnidiff nil "Content-aware Git diffs rendered with `omnidiff'."
  :group 'diff :prefix "omnidiff-")

(defun omnidiff-theme--set-option (sym val)
  (set-default sym val)
  (when (featurep 'omnidiff-theme) (omnidiff-apply-theme)))

(eval-when-compile
  (defmacro omnidiff-theme--defcustoms (&rest specs)
    (cons 'progn
          (mapcar (lambda (s)
                    (pcase-let ((`(,name ,init ,doc ,type) s))
                      `(defcustom ,name ,init ,doc :type ',type :group 'omnidiff
                         :set #'omnidiff-theme--set-option)))
                  specs)))
  (defmacro omnidiff-theme--deffaces (&rest specs)
    (cons 'progn
          (cl-loop for s in specs
                   if (eq (car s) :map)
                   nconc (pcase-let ((`(,_ ,fmt ,fn ,items) s))
                           (cl-loop for it in items
                                    collect `(defface ,(intern (format fmt (car it)))
                                               '((t . ,(apply fn (cdr it))))
                                               ,(format "%s face." (format fmt (car it)))
                                               :group 'omnidiff)))
                   else collect `(defface ,(intern (format "omnidiff-%s" (car s)))
                                   '((t . ,(cadr s))) ,(or (nth 2 s) (format "Face %s." (car s)))
                                   :group 'omnidiff)))))

(omnidiff-theme--defcustoms
 (omnidiff-color-scheme 'omni-semantic
  "Color palette style: `omni-semantic', `calm-modus', or `neutral-paper'."
  (choice (const omni-semantic) (const calm-modus) (const neutral-paper)))
 (omnidiff-custom-palette nil
  "Alist of `(KEY . HEX)' overrides over the resolved theme palette."
  (alist :key-type (choice (const insert-bg) (const delete-bg) (const update-bg) (const move-bg)
                           (const cross-highlight-bg) (const active-bg) (const overlay-fg)
                           (const gutter-insert) (const gutter-delete) (const gutter-update)
                           (const gutter-move) (const accent) (const border))
         :value-type (choice (const nil) string)))
 (omnidiff-dual-overlay-foreground 'preserve-syntax
  "Foreground strategy in token highlights (`preserve-syntax' or `uniform')."
  (choice (const preserve-syntax) (const uniform)))
 (omnidiff-ui-font-height nil
  "Optional `:height' for `omnidiff-ui' chrome (nil, float, or 1/10pt int)."
  (choice (const nil) float integer)))

(omnidiff-theme--deffaces
 (ui nil) (header-line (:inherit (omnidiff-ui header-line)))
 (header-badge (:inherit (omnidiff-ui highlight) :weight bold))
 (header-file (:inherit (omnidiff-ui header-line) :weight semi-bold))
 (file-header (:inherit (omnidiff-ui header-line) :weight bold :extend t))
 (file-accent (:inherit omnidiff-file-header))
 (:map "omnidiff-stat-%s" (lambda (f) `(:inherit (omnidiff-file-header ,f) :weight semi-bold))
       ((added success) (removed error) (changed warning) (moved shadow)))
 (stat-index (:inherit (omnidiff-file-header shadow) :weight normal) "File index counter.")
 (file-status-added (:inherit (omnidiff-file-header diff-added)) "Added file badge.")
 (file-status-deleted (:inherit (omnidiff-file-header diff-removed)) "Deleted file badge.")
 (file-status-renamed (:inherit (omnidiff-file-header warning)) "Renamed file badge.")
 (hunk-header (:inherit (omnidiff-ui header-line) :weight semi-bold :extend t) "Hunk header.")
 (hunk-accent (:inherit omnidiff-hunk-header :weight bold) "Hunk disclosure.")
 (hunk-meta (:inherit (omnidiff-hunk-header shadow) :weight normal) "Hunk metadata.")
 (:map "omnidiff-hunk-stat-%s" (lambda (f) `(:inherit (omnidiff-hunk-header ,f) :weight semi-bold))
       ((added success) (removed error) (changed warning) (moved shadow)))
 (side-bar (:inherit (omnidiff-ui shadow) :extend t) "BEFORE/AFTER label strip.")
 (side-before (:inherit (omnidiff-ui diff-removed) :weight semi-bold) "BEFORE pill.")
 (side-after (:inherit (omnidiff-ui diff-added) :weight semi-bold) "AFTER pill.")
 (gap (:inherit (omnidiff-ui shadow) :slant italic :extend t) "Collapsed unchanged band.")
 (lineno (:inherit (omnidiff-ui shadow)) "Context line number.")
 (:map "omnidiff-lineno-%s" (lambda (f) `(:inherit ,(if f `(omnidiff-lineno ,f) 'omnidiff-lineno)))
       ((added success) (removed error) (changed warning) (moved nil)))
 (moved-indicator (:foreground "grey50") "Moved rail marker.")
 (added (:inherit diff-added :extend t) "Inserted line.")
 (added-refine (:inherit diff-refine-added :weight medium) "Inserted span.")
 (removed (:inherit diff-removed :extend t) "Deleted line.")
 (removed-refine (:inherit diff-refine-removed :weight medium) "Deleted span.")
 (changed (:inherit diff-changed :extend t) "Updated line.")
 (changed-refine (:inherit diff-refine-changed :weight bold) "Updated span.")
 (moved (:extend t) "Moved line.")
 (commit-hash (:weight bold) "Commit hash.") (commit-meta (:inherit shadow) "Commit metadata.")
 (image-bar (:inherit (omnidiff-ui header-line) :extend t) "Image toolbar strip.")
 (image-mode-active (:inherit (omnidiff-ui highlight) :weight bold) "Active image mode.")
 (image-mode-inactive (:inherit (omnidiff-ui shadow)) "Inactive image mode.")
 (image-meta (:inherit (omnidiff-ui shadow)) "Image metadata.")
 (image-stat-delta (:inherit omnidiff-stat-changed) "Image delta badge.")
 (image-divider (:inherit omnidiff-file-accent :weight bold) "Swipe divider.")
 (image-frame (:inherit shadow) "Image frame border.")
 (image-diff-highlight (:foreground "magenta") "Pixel-diff highlight.")
 (token-insert (:inherit diff-refine-added) "Token insert.")
 (token-delete (:inherit diff-refine-removed) "Token delete.")
 (token-update (:inherit diff-refine-changed) "Token update.")
 (token-move (:underline t) "Token move.")
 (token-cross-highlight (:inherit highlight) "Counterpart highlight.")
 (token-active (:box (:line-width -1)) "Focused stop accent.")
 (:map "omnidiff-dual-header-%s" (lambda (a) a)
       ((before (:inherit omnidiff-side-before)) (after (:inherit omnidiff-side-after))
        (meta (:inherit (omnidiff-ui shadow))) (before-inactive (:inherit (omnidiff-ui shadow)))
        (after-inactive (:inherit (omnidiff-ui shadow))) (file (:inherit omnidiff-ui :weight semi-bold))
        (badge (:inherit omnidiff-summary-badge))))
 (dual-fold-banner (:inherit omnidiff-gap :extend t))
 (:map "omnidiff-dual-gutter-%s" (lambda (f) `(:inherit (omnidiff-ui ,f) :weight bold))
       ((insert success) (delete error) (update warning) (move shadow)))
 (:map "omnidiff-dual-link-%s" (lambda (f) `(:inherit ,f :extend t))
       ((insert omnidiff-added) (delete omnidiff-removed) (update omnidiff-changed) (move omnidiff-moved)))
 (summary-badge (:inherit omnidiff-header-badge) "Semantic summary badge.")
 (:map "omnidiff-container-member-%s" (lambda (f) `(:inherit (omnidiff-ui ,f) :weight semi-bold))
       ((changed warning) (added success) (removed error))))

(defvar omnidiff-theme--revision 0)
(defvar omnidiff-theme--last-applied-key nil)
(defvar omnidiff-theme--semantic-colors-cache nil)
(defvar omnidiff-theme-after-apply-hook nil
  "Normal hook run after `omnidiff-apply-theme' updates palette faces.")

(defconst omnidiff-theme--semantic-color-keys
  '(:insert-bg :delete-bg :update-bg :move-bg :cross-bg :active-bg
    :overlay-fg :bg-main :bg-chrome :bg-card :border :fg-main :fg-dim
    :accent :gutter-insert :gutter-delete :gutter-update :gutter-move
    :link-insert-bg :link-delete-bg :link-update-bg :link-move-bg
    :link-insert-border :link-delete-border :link-update-border :link-move-border))

(defun omnidiff-theme-revision () "Return current theme revision counter." omnidiff-theme--revision)

(defun omnidiff-theme-op-priority (op)
  "Return precedence rank for diff operation OP (higher wins)."
  (pcase op ('update 3) ((or 'insert 'delete) 2) ('move 1) (_ 0)))

(defun omnidiff-theme-token-face (op)
  "Return semantic token face symbol for diff operation OP."
  (pcase op ('insert 'omnidiff-token-insert) ('delete 'omnidiff-token-delete)
         ('move 'omnidiff-token-move) (_ 'omnidiff-token-update)))

(defun omnidiff-theme-link-face (op)
  "Return soft link-map block wash face symbol for diff operation OP."
  (pcase op ('insert 'omnidiff-dual-link-insert) ('delete 'omnidiff-dual-link-delete)
         ('move 'omnidiff-dual-link-move) (_ 'omnidiff-dual-link-update)))

(defun omnidiff-theme-cycle-color-scheme ()
  "Cycle `omnidiff-color-scheme', re-apply faces, and return the new scheme."
  (setq omnidiff-color-scheme
        (pcase omnidiff-color-scheme ('omni-semantic 'calm-modus)
               ('calm-modus 'neutral-paper) (_ 'omni-semantic)))
  (omnidiff-apply-theme)
  omnidiff-color-scheme)

;;; Color utilities

(defun omnidiff-theme--parse-hex (hex)
  (when (and (stringp hex)
             (string-match "\\`#\\([0-9a-fA-F]\\{2\\}\\)\\([0-9a-fA-F]\\{2\\}\\)\\([0-9a-fA-F]\\{2\\}\\)\\'"
                           hex))
    (mapcar (lambda (i) (string-to-number (match-string i hex) 16)) '(1 2 3))))

(defun omnidiff-theme-color-hex (color)
  "Convert Emacs color name or hex string COLOR to \"#rrggbb\", or nil."
  (when (and (stringp color) (not (string-empty-p color))
             (not (string= color "unspecified")) (not (string-prefix-p "unspecified-" color)))
    (if (omnidiff-theme--parse-hex color) (downcase color)
      (when-let* ((rgb (ignore-errors (color-name-to-rgb color))))
        (apply #'format "#%02x%02x%02x"
               (mapcar (lambda (c) (round (* 255.0 (max 0.0 (min 1.0 c))))) rgb))))))

(defun omnidiff-theme--blend-hex (c1 c2 ratio)
  (let ((a (omnidiff-theme--parse-hex c1)) (b (omnidiff-theme--parse-hex c2)))
    (if (and a b)
        (apply #'format "#%02x%02x%02x"
               (cl-mapcar (lambda (x y) (round (+ (* (- 1.0 ratio) x) (* ratio y)))) a b))
      c1)))

(defun omnidiff-theme-dark-color-p (color)
  "Return non-nil when COLOR is dark (Rec. 709 relative luma < 128)."
  (pcase (or (omnidiff-theme--parse-hex color)
             (when-let* ((h (omnidiff-theme-color-hex color))) (omnidiff-theme--parse-hex h)))
    (`(,r ,g ,b) (< (+ (* 0.2126 r) (* 0.7152 g) (* 0.0722 b)) 128.0))
    (_ (eq (frame-parameter nil 'background-mode) 'dark))))

(defun omnidiff-theme--color-distance (c1 c2)
  (let ((a (omnidiff-theme--parse-hex c1)) (b (omnidiff-theme--parse-hex c2)))
    (when (and a b) (cl-loop for x in a for y in b sum (abs (- x y))))))

(defun omnidiff-theme--face-hex (face attr)
  (when (facep face)
    (omnidiff-theme-color-hex
     (pcase attr (:foreground (face-foreground face nil t))
            (:background (face-background face nil t))
            (_ (face-attribute face attr nil t))))))

;;; Palette resolution

(cl-defstruct (omnidiff-theme--base (:copier nil))
  dark-p bg-main bg-dim bg-inactive bg-active bg-card bg-chrome border
  fg-main fg-dim accent blue-cooler accent-green accent-red accent-yellow nuances)

(defun omnidiff-theme--modus-base ()
  (cl-flet ((c (n &optional fb) (or (omnidiff-theme-color-hex (modus-themes-get-color-value n t)) fb))
            (bl (a b r) (omnidiff-theme--blend-hex a b r)))
    (let* ((bg (c 'bg-main (if (eq (frame-parameter nil 'background-mode) 'dark) "#1e1e2e" "#ffffff")))
           (dk (omnidiff-theme-dark-color-p bg))
           (dl (lambda (d l) (if dk d l)))
           (fg (c 'fg-main (funcall dl "#e2e4ec" "#1f2328")))
           (dim (c 'bg-dim (bl bg fg 0.06))) (inact (c 'bg-inactive (bl bg fg 0.08)))
           (tc (c 'bg-tab-current inact))
           (af (c 'bg-added-faint (funcall dl "#0c2b1f" "#e0f6e0")))
           (ar (c 'bg-added-refine (funcall dl "#1a4834" "#bae0ba")))
           (fa (c 'fg-added (funcall dl "#50d890" "#1a7f37")))
           (rf (c 'bg-removed-faint (funcall dl "#2f171d" "#ffe8e8")))
           (rr (c 'bg-removed-refine (funcall dl "#592832" "#f5c2c2")))
           (fr (c 'fg-removed (funcall dl "#f06875" "#cf222e")))
           (cf (c 'bg-changed-faint (funcall dl "#2b2414" "#fff3d0")))
           (cr (c 'bg-changed-refine (funcall dl "#4f4222" "#ebd080")))
           (fc (c 'fg-changed (funcall dl "#e5c07b" "#9a6700")))
           (yf (c 'yellow-faint fc)) (bc (c 'blue-cooler (funcall dl "#61afef" "#0969da")))
           (bbn (c 'bg-blue-nuanced (funcall dl "#12154a" "#e8ebfa"))) (bmn (c 'bg-magenta-nuanced)))
      (make-omnidiff-theme--base
       :dark-p dk :bg-main bg :bg-dim dim :bg-inactive inact :bg-active (c 'bg-active (bl bg fg 0.14))
       :bg-card (if (equal tc bg) inact tc) :bg-chrome (if (equal tc bg) dim (c 'bg-tab-bar dim))
       :border (c 'border (bl bg fg 0.22)) :fg-main fg :fg-dim (c 'fg-dim (bl fg bg 0.45))
       :accent (c 'blue-warmer bc) :blue-cooler bc :accent-green (c 'green (c 'green-cooler fa))
       :accent-red (c 'red (c 'red-warmer fr)) :accent-yellow (c 'yellow (c 'yellow-warmer fc))
       :nuances (list :bg-added-faint af :bg-added-refine ar :fg-added fa :bg-removed-faint rf
                      :bg-removed-refine rr :fg-removed fr :bg-changed-faint cf :bg-changed-refine cr
                      :fg-changed fc :green-faint (c 'green-faint fa) :red-faint (c 'red-faint fr)
                      :yellow-faint yf :indigo (c 'indigo (c 'magenta-cooler (funcall dl "#b4a7f0" "#5c4bb8")))
                      :bg-green-nuanced (c 'bg-green-nuanced af) :bg-sage (c 'bg-sage ar)
                      :bg-plum (if bmn (bl rr bmn 0.45) (bl rr dim 0.42))
                      :bg-ochre (c 'bg-ochre cr) :fg-ochre (c 'fg-ochre yf)
                      :bg-lavender (c 'bg-lavender bbn) :raw-moved bbn :accent-cyan (c 'cyan bc))))))

(defun omnidiff-theme--generic-base (&optional background-mode)
  (let* ((fmode (or (frame-parameter nil 'background-mode) 'light))
         (rdark (eq (or background-mode fmode) 'dark))
         (rich (>= (or (display-color-cells) 0) 88))
         (raw-bg (when (and rich (or (null background-mode) (eq background-mode fmode)))
                   (omnidiff-theme--face-hex 'default :background)))
         (probe (and rich (or (null background-mode)
                              (and (eq background-mode fmode)
                                   (or (null raw-bg) (eq (omnidiff-theme-dark-color-p raw-bg) rdark))))))
         (bg (or (and probe raw-bg) (if rdark "#1e1e2e" "#ffffff")))
         (dark (if background-mode rdark (omnidiff-theme-dark-color-p bg)))
         (fg (or (and probe (omnidiff-theme--face-hex 'default :foreground))
                 (if dark "#e2e4ec" "#1f2328")))
         (sh (when probe (omnidiff-theme--face-hex 'shadow :foreground)))
         (fg-dim (if (and sh (>= (or (omnidiff-theme--color-distance sh bg) 0) 40)
                          (>= (or (omnidiff-theme--color-distance sh fg) 0) 25))
                     sh (omnidiff-theme--blend-hex fg bg 0.45))))
    (cl-labels ((bl (r) (omnidiff-theme--blend-hex bg fg r))
                (surf (fs fb)
                  (or (when probe
                        (cl-loop for f in fs for h = (omnidiff-theme--face-hex f :background)
                                 for d = (and h (omnidiff-theme--color-distance h bg))
                                 when (and h (eq (omnidiff-theme-dark-color-p h) dark) (<= 12 d 110))
                                 return h))
                      fb))
                (acc (fs fb &optional avoid)
                  (or (when probe
                        (cl-loop for f in fs for h = (omnidiff-theme--face-hex f :foreground)
                                 for rgb = (and h (omnidiff-theme--parse-hex h))
                                 when (and rgb (>= (- (apply #'max rgb) (apply #'min rgb)) 30)
                                           (>= (or (omnidiff-theme--color-distance h bg) 0) 60)
                                           (>= (or (omnidiff-theme--color-distance h fg) 0) 35)
                                           (cl-every (lambda (o) (>= (or (omnidiff-theme--color-distance h o) 0) 70)) avoid))
                                 return h))
                      fb)))
      (let* ((accent (acc '(link font-lock-keyword-face highlight) (if dark "#61afef" "#0969da")))
             (green (acc '(success diff-added) (if dark "#50d890" "#1a7f37")))
             (red (acc '(error diff-removed) (if dark "#f06875" "#cf222e") (list green)))
             (yellow (acc '(warning diff-changed) (if dark "#e5c07b" "#9a6700") (list green red)))
             (cyan (acc '(font-lock-constant-face link) (if dark "#61afef" "#0969da") (list green red yellow))))
        (make-omnidiff-theme--base
         :dark-p dark :bg-main bg :bg-dim (bl (if dark 0.06 0.05)) :bg-inactive (bl 0.08)
         :bg-active (bl (if dark 0.15 0.13))
         :bg-card (surf '(header-line mode-line-inactive mode-line) (bl (if dark 0.10 0.07)))
         :bg-chrome (surf '(fringe) (bl (if dark 0.04 0.03))) :border (bl (if dark 0.24 0.20))
         :fg-main fg :fg-dim fg-dim :accent accent :blue-cooler cyan
         :accent-green green :accent-red red :accent-yellow yellow)))))

(defun omnidiff-theme--resolve-palette (base scheme)
  (pcase-let (((cl-struct omnidiff-theme--base
                          dark-p bg-main bg-dim bg-inactive bg-active bg-card bg-chrome
                          border fg-main fg-dim accent blue-cooler accent-green accent-red
                          accent-yellow nuances) base))
    (let* ((scheme (if (memq scheme '(omni-semantic calm-modus neutral-paper)) scheme 'omni-semantic))
           (omni (eq scheme 'omni-semantic)) (calm (eq scheme 'calm-modus)) (neut (eq scheme 'neutral-paper)))
      (cl-flet ((bl (a b r) (omnidiff-theme--blend-hex a b r))
                (cu (k fb) (or (when-let* ((v (cdr (assq k omnidiff-custom-palette))))
                                 (omnidiff-theme-color-hex v)) fb))
                (nu (k fb) (or (plist-get nuances k) fb))
                (dl (d l) (if dark-p d l))
                (sc (o c n) (cond (calm c) (neut n) (t o))))
        (let* ((border (cu 'border border)) (accent (cu 'accent accent))
               (cyan (nu :accent-cyan blue-cooler)) (grey (dl "#9aa0a6" "#6e7781"))
               (indigo (nu :indigo (dl "#b4a7f0" "#5c4bb8")))
               (fm (dl 0.80 0.88)) (rm (dl 0.62 0.76)) (lm (dl 0.25 0.10)) (pm (dl 0.32 0.22))
               (bg-af (nu :bg-added-faint (bl accent-green bg-main fm)))
               (bg-ar (nu :bg-added-refine (bl accent-green bg-main rm))) (fg-a (nu :fg-added accent-green))
               (bg-rf (nu :bg-removed-faint (bl accent-red bg-main fm)))
               (bg-rr (nu :bg-removed-refine (bl accent-red bg-main rm))) (fg-r (nu :fg-removed accent-red))
               (bg-cf (nu :bg-changed-faint (bl accent-yellow bg-main fm)))
               (bg-cr (nu :bg-changed-refine (bl accent-yellow bg-main rm))) (fg-c (nu :fg-changed accent-yellow))
               (gf (nu :green-faint (bl accent-green fg-main lm)))
               (rf (nu :red-faint (bl accent-red fg-main lm))) (yf (nu :yellow-faint (bl accent-yellow fg-main lm)))
               (bg-gn (nu :bg-green-nuanced (bl accent-green bg-main (dl 0.78 0.90))))
               (bg-sage (nu :bg-sage (bl (bl accent-green fg-dim 0.30) bg-main (dl 0.76 0.80))))
               (bg-plum (nu :bg-plum (bl (bl accent-red indigo 0.30) bg-main (dl 0.74 0.78))))
               (bg-ochre (nu :bg-ochre (bl (bl accent-yellow fg-dim 0.28) bg-main (dl 0.78 0.80))))
               (fg-ochre (nu :fg-ochre yf)) (bg-lav (nu :bg-lavender (bl indigo bg-main (dl 0.74 0.82))))
               (raw-mov (nu :raw-moved (bl grey bg-main (dl 0.82 0.90))))
               (fg-soft (bl fg-main fg-dim 0.16)) (pfg (bl fg-main fg-dim 0.22))
               (pg (bl accent-green fg-dim pm)) (pr (bl accent-red fg-dim pm)) (py (bl accent-yellow fg-dim pm))
               (pgr (bl fg-dim bg-main (dl 0.20 0.15))) (nbg (dl 0.74 0.82)) (lbg (dl 0.88 0.93))
               (ins-bg (cu 'insert-bg (sc (bl accent-green bg-main (dl 0.68 0.74)) bg-sage (bl pg bg-main nbg))))
               (del-bg (cu 'delete-bg (sc (bl accent-red bg-main (dl 0.68 0.74)) bg-plum (bl pr bg-main nbg))))
               (upd-bg (cu 'update-bg (sc (bl (if dark-p (bl accent-yellow fg-main 0.14) accent-yellow) bg-main (dl 0.72 0.74))
                                          (if (and dark-p (plist-get nuances :bg-ochre)) (bl bg-ochre bg-main 0.22) bg-ochre)
                                          (bl py bg-main nbg))))
               (mov-bg (cu 'move-bg (sc (bl grey bg-main (dl 0.72 0.76)) bg-lav (bl pgr bg-main nbg))))
               (x-bg (cu 'cross-highlight-bg (sc (bl cyan bg-main (dl 0.66 0.68))
                                                 (bl (bl cyan indigo 0.35) bg-main (dl 0.68 0.76))
                                                 (bl (bl cyan fg-dim 0.25) bg-main (dl 0.68 0.76)))))
               (act-bg (cu 'active-bg (bl accent bg-main (if omni (dl 0.68 0.82) (dl 0.74 0.86)))))
               (ov-fg (cu 'overlay-fg fg-main))
               (gi (cu 'gutter-insert (if neut pg (if dark-p (bl accent-green fg-main 0.15) accent-green))))
               (gd (cu 'gutter-delete (if neut pr (if dark-p (bl accent-red fg-main 0.15) accent-red))))
               (gu (cu 'gutter-update (if neut py (if dark-p (bl accent-yellow fg-main 0.12) accent-yellow))))
               (gm (cu 'gutter-move (sc grey (if dark-p (bl indigo fg-dim 0.20) indigo) pgr)))
               (lkm (dl 0.72 0.62)) (lbm (dl 0.48 0.50)))
          (list :dark-p dark-p :bg-main bg-main :bg-active bg-active :bg-card bg-card
                :bg-chrome bg-chrome :bg-hunk (dl bg-inactive bg-dim) :border border
                :hunk-border (if dark-p (bl bg-active border 0.50) border)
                :accent accent :hunk-accent (if dark-p (bl accent fg-dim 0.25) accent)
                :fg-main fg-main :fg-dim fg-dim :blue-cooler blue-cooler
                :add-bg (sc (bl accent-green bg-main lbg) (if dark-p (bl bg-gn bg-main 0.38) bg-af) (bl pg bg-main lbg))
                :add-fg (sc fg-main (if dark-p (bl fg-soft gf 0.45) fg-a) pfg)
                :add-ref-bg (if calm (dl bg-sage bg-ar) ins-bg)
                :add-gut-fg (if calm (cu 'gutter-insert (if dark-p (bl gf fg-dim 0.30) fg-a)) gi)
                :rem-bg (sc (bl accent-red bg-main lbg) (if dark-p (bl bg-rf bg-main 0.40) bg-rf) (bl pr bg-main lbg))
                :rem-fg (sc fg-main (if dark-p (bl fg-soft fg-r 0.45) fg-r) pfg)
                :rem-ref-bg (if calm (dl bg-plum bg-rr) del-bg)
                :rem-gut-fg (if calm (cu 'gutter-delete (if dark-p (bl rf fg-dim 0.30) fg-r)) gd)
                :chg-bg (sc (bl accent-yellow bg-main lbg) (if dark-p (bl bg-cf bg-main 0.35) bg-cf) (bl py bg-main lbg))
                :chg-fg (sc fg-main (if dark-p (bl fg-soft fg-ochre 0.55) fg-c) pfg)
                :chg-ref-bg (if calm (dl bg-ochre bg-cr) upd-bg)
                :chg-gut-fg (if calm (cu 'gutter-update (if dark-p (bl yf fg-dim 0.25) fg-c)) gu)
                :mov-bg (sc (bl grey bg-main (dl 0.86 0.92)) (if dark-p (bl bg-lav bg-main 0.72) raw-mov)
                            (bl pgr bg-main (dl 0.85 0.90)))
                :mov-fg (sc fg-soft (if dark-p (bl fg-main fg-dim 0.22) fg-main) pfg)
                :mov-gut-fg gm :ref-fg (sc ov-fg (if dark-p fg-soft fg-main) (bl fg-main fg-dim 0.08))
                :ref-weight (if calm 'semi-bold 'normal)
                :side-before-bg (if dark-p (bl bg-rf bg-dim 0.35) bg-rf)
                :side-after-bg (if dark-p (bl bg-gn bg-dim 0.35) bg-af)
                :stat-add-fg (if neut pg (dl gf fg-a)) :stat-rem-fg (if neut pr (dl rf fg-r))
                :stat-chg-fg (if neut py (dl yf fg-c)) :stat-mov-fg (if calm indigo gm)
                :insert-bg ins-bg :delete-bg del-bg :update-bg upd-bg :move-bg mov-bg
                :cross-bg x-bg :active-bg act-bg :overlay-fg ov-fg
                :gutter-insert gi :gutter-delete gd :gutter-update gu :gutter-move gm
                :link-insert-bg (bl ins-bg bg-main lkm) :link-delete-bg (bl del-bg bg-main lkm)
                :link-update-bg (bl upd-bg bg-main lkm) :link-move-bg (bl mov-bg bg-main (dl 0.74 0.64))
                :link-insert-border (bl gi bg-main lbm) :link-delete-border (bl gd bg-main lbm)
                :link-update-border (bl gu bg-main lbm) :link-move-border (bl gm bg-main (dl 0.52 0.58))))))))

(defun omnidiff-theme--face-color-attrs (p)
  (cl-flet ((g (k) (plist-get p k)))
    (let ((ufg (when (eq omnidiff-dual-overlay-foreground 'uniform) (list :foreground (g :overlay-fg))))
          (fr (omnidiff-theme--blend-hex (g :border) (g :bg-main) 0.35))
          (ul `(:color ,(g :border) :position t))
          (box `(:line-width -1 :color ,(g :border))))
      `(,@(cl-loop for (f bg fg w) in '((header-line :bg-main :fg-dim nil) (header-badge :bg-card :accent bold)
                                        (header-file :bg-main :fg-main semi-bold)
                                        (dual-header-before :side-before-bg :gutter-delete semi-bold)
                                        (dual-header-after :side-after-bg :gutter-insert semi-bold)
                                        (dual-header-meta :bg-chrome :fg-dim nil)
                                        (dual-header-before-inactive :bg-chrome :rem-gut-fg normal)
                                        (dual-header-after-inactive :bg-chrome :add-gut-fg normal)
                                        (dual-header-file :bg-chrome :fg-main semi-bold)
                                        (dual-header-badge :bg-card :accent semi-bold))
                   collect `(,(intern (format "omnidiff-%s" f)) :inherit omnidiff-ui :background ,(g bg)
                             :foreground ,(g fg) ,@(and w `(:weight ,w)) :underline ,ul))
        (omnidiff-file-header :inherit omnidiff-ui :background ,(g :bg-card) :foreground ,(g :fg-main) :weight bold :overline ,(g :bg-active) :extend t)
        (omnidiff-file-accent :inherit omnidiff-file-header :foreground ,(g :accent))
        (omnidiff-stat-index :inherit omnidiff-file-header :foreground ,(g :fg-dim) :weight normal)
        (omnidiff-file-status-added :inherit omnidiff-file-header :background ,(g :side-after-bg) :foreground ,(g :add-gut-fg) :box ,box)
        (omnidiff-file-status-deleted :inherit omnidiff-file-header :background ,(g :side-before-bg) :foreground ,(g :rem-gut-fg) :box ,box)
        (omnidiff-file-status-renamed :inherit omnidiff-file-header :background ,(omnidiff-theme--blend-hex (g :chg-ref-bg) (g :bg-card) 0.55) :foreground ,(g :chg-gut-fg) :box ,box)
        (omnidiff-hunk-header :inherit omnidiff-ui :background ,(g :bg-hunk) :foreground ,(g :fg-main) :weight semi-bold :overline ,(g :hunk-border) :extend t)
        (omnidiff-hunk-accent :inherit omnidiff-hunk-header :foreground ,(g :hunk-accent) :weight bold)
        (omnidiff-hunk-meta :inherit omnidiff-hunk-header :foreground ,(g :fg-dim) :weight normal)
        ,@(cl-loop for (pre inh) in '(("stat" omnidiff-file-header) ("hunk-stat" omnidiff-hunk-header))
                   nconc (cl-loop for (s k) in '(("added" :stat-add-fg) ("removed" :stat-rem-fg) ("changed" :stat-chg-fg) ("moved" :stat-mov-fg))
                                  collect `(,(intern (format "omnidiff-%s-%s" pre s)) :inherit ,inh :foreground ,(g k) :weight semi-bold)))
        ,@(cl-loop for (f bg fg ext) in '((side-bar :bg-main :fg-dim t) (gap :bg-chrome :fg-dim t)
                                          (image-bar :bg-chrome :fg-dim t) (lineno :bg-chrome :fg-dim nil)
                                          (lineno-added :add-bg :add-gut-fg nil) (lineno-removed :rem-bg :rem-gut-fg nil)
                                          (lineno-changed :chg-bg :chg-gut-fg nil) (lineno-moved :mov-bg :mov-gut-fg nil)
                                          (image-mode-inactive :bg-chrome :fg-dim nil))
                   collect `(,(intern (format "omnidiff-%s" f)) :inherit omnidiff-ui :background ,(g bg) :foreground ,(g fg)
                             ,@(and (eq f 'gap) '(:slant italic)) ,@(and ext '(:extend t))))
        (omnidiff-side-before :inherit omnidiff-ui :background ,(g :side-before-bg) :foreground ,(g :rem-gut-fg) :weight semi-bold)
        (omnidiff-side-after :inherit omnidiff-ui :background ,(g :side-after-bg) :foreground ,(g :add-gut-fg) :weight semi-bold)
        (omnidiff-moved-indicator :foreground ,(g :mov-gut-fg))
        ,@(cl-loop for (f bg fg) in '((added :add-bg :add-fg) (removed :rem-bg :rem-fg) (changed :chg-bg :chg-fg) (moved :mov-bg :mov-fg))
                   collect `(,(intern (format "omnidiff-%s" f)) :background ,(g bg) :foreground ,(g fg) :extend t))
        ,@(cl-loop for (f k) in '((added-refine :add-ref-bg) (removed-refine :rem-ref-bg) (changed-refine :chg-ref-bg))
                   collect `(,(intern (format "omnidiff-%s" f)) :background ,(g k) :foreground ,(g :ref-fg) :weight ,(g :ref-weight)))
        (omnidiff-commit-hash :foreground ,(g :blue-cooler) :weight bold) (omnidiff-commit-meta :foreground ,(g :fg-dim))
        (omnidiff-image-mode-active :inherit omnidiff-ui :background ,(g :bg-card) :foreground ,(g :accent) :weight bold)
        (omnidiff-image-meta :inherit omnidiff-ui :foreground ,(g :fg-dim)) (omnidiff-image-divider :foreground ,(g :accent) :weight bold)
        (omnidiff-image-frame :foreground ,(omnidiff-theme--blend-hex (g :border) (g :bg-main) 0.30))
        (omnidiff-image-diff-highlight :foreground ,(if (g :dark-p) "#e65c8e" "#c82d63"))
        ,@(cl-loop for (f k) in '((insert :insert-bg) (delete :delete-bg) (update :update-bg) (move :move-bg))
                   collect `(,(intern (format "omnidiff-token-%s" f)) :background ,(g k) ,@ufg))
        (omnidiff-token-cross-highlight :background ,(g :cross-bg) :underline (:color ,(g :blue-cooler) :style line) ,@ufg)
        (omnidiff-token-active :background ,(g :active-bg) :box (:line-width -1 :color ,(g :accent)) ,@ufg)
        (omnidiff-dual-fold-banner :inherit omnidiff-ui :background ,(g :bg-chrome) :foreground ,(g :fg-dim)
                                   :slant italic :overline ,fr :underline (:color ,fr :position t) :extend t)
        ,@(cl-loop for (f k) in '((insert :gutter-insert) (delete :gutter-delete) (update :gutter-update) (move :gutter-move))
                   collect `(,(intern (format "omnidiff-dual-gutter-%s" f)) :inherit omnidiff-ui :foreground ,(g k) :weight bold))
        ,@(cl-loop for (f k) in '((insert :link-insert-bg) (delete :link-delete-bg) (update :link-update-bg) (move :link-move-bg))
                   collect `(,(intern (format "omnidiff-dual-link-%s" f)) :background ,(g k) :extend t))
        (omnidiff-summary-badge :inherit omnidiff-ui :background ,(g :bg-card) :foreground ,(g :accent) :weight semi-bold :box ,box)
        ,@(cl-loop for (f k) in '((changed :gutter-update) (added :gutter-insert) (removed :gutter-delete))
                   collect `(,(intern (format "omnidiff-container-member-%s" f)) :inherit omnidiff-ui :foreground ,(g k) :weight semi-bold))))))

(defun omnidiff-theme--face-specs (p &optional light-palette)
  (let ((primary (omnidiff-theme--face-color-attrs p))
        (light (and light-palette (omnidiff-theme--face-color-attrs light-palette))))
    (cons `(omnidiff-ui ((t ,@(when omnidiff-ui-font-height (list :height omnidiff-ui-font-height)))))
          (cl-loop for e in primary for le = (pop light)
                   for fb = (cdr (assq t (get (car e) 'face-defface-spec)))
                   collect (list (car e)
                                 (if light-palette
                                     (list (cons '((class color) (min-colors 88) (background dark)) (cdr e))
                                           (cons '((class color) (min-colors 88) (background light)) (cdr le))
                                           (cons t fb))
                                   (list (cons '((class color) (min-colors 88)) (cdr e)) (cons t fb))))))))

(defun omnidiff-theme--active-modus-theme ()
  (when (and (fboundp 'modus-themes-get-current-theme) (fboundp 'modus-themes-get-color-value))
    (when-let* ((cur (modus-themes-get-current-theme)))
      (when (or (null custom-enabled-themes) (eq (car custom-enabled-themes) cur)) cur))))

(defun omnidiff-theme-semantic-colors ()
  "Return a fresh plist of theme-synchronized \"#rrggbb\" semantic colors."
  (let* ((modus (omnidiff-theme--active-modus-theme))
         (key (list omnidiff-theme--revision modus omnidiff-color-scheme
                    omnidiff-custom-palette (frame-parameter nil 'background-mode)
                    (>= (or (display-color-cells) 0) 88))))
    (unless (and omnidiff-theme--semantic-colors-cache
                 (equal (car omnidiff-theme--semantic-colors-cache) key))
      (let* ((pal (omnidiff-theme--resolve-palette
                   (if modus (omnidiff-theme--modus-base) (omnidiff-theme--generic-base))
                   omnidiff-color-scheme))
             (res (cl-loop for k in omnidiff-theme--semantic-color-keys nconc (list k (plist-get pal k)))))
        (setq omnidiff-theme--semantic-colors-cache (cons (copy-tree key) res))))
    (copy-sequence (cdr omnidiff-theme--semantic-colors-cache))))

(defun omnidiff-theme--on-first-rich-frame (frame)
  (when (and (frame-live-p frame) (>= (or (display-color-cells frame) 0) 88))
    (remove-hook 'after-make-frame-functions #'omnidiff-theme--on-first-rich-frame)
    (with-selected-frame frame (omnidiff-apply-theme nil t))))

;;;###autoload
(defun omnidiff-apply-theme (&optional theme force)
  "Apply active theme palette faces for `omnidiff-mode'."
  (when (or (null theme) (memq theme custom-enabled-themes))
    (let* ((modus (omnidiff-theme--active-modus-theme))
           (use-modus (and modus (or (null theme) (eq theme modus))))
           (cells (or (display-color-cells) 0)) (rich (>= cells 88))
           (key (list (copy-sequence custom-enabled-themes) modus omnidiff-color-scheme
                      (copy-tree omnidiff-custom-palette) omnidiff-dual-overlay-foreground
                      omnidiff-ui-font-height (frame-parameter nil 'background-mode) cells
                      (when rich (list (omnidiff-theme--face-hex 'default :background)
                                       (omnidiff-theme--face-hex 'default :foreground))))))
      (when (or force (not (equal key omnidiff-theme--last-applied-key)))
        (setq omnidiff-theme--last-applied-key key
              omnidiff-theme--revision (1+ omnidiff-theme--revision)
              omnidiff-theme--semantic-colors-cache nil)
        (if rich (remove-hook 'after-make-frame-functions #'omnidiff-theme--on-first-rich-frame)
          (add-hook 'after-make-frame-functions #'omnidiff-theme--on-first-rich-frame))
        (dolist (e (if (and (not use-modus) (or (not rich) (null custom-enabled-themes)))
                       (omnidiff-theme--face-specs
                        (omnidiff-theme--resolve-palette (omnidiff-theme--generic-base 'dark) omnidiff-color-scheme)
                        (omnidiff-theme--resolve-palette (omnidiff-theme--generic-base 'light) omnidiff-color-scheme))
                     (omnidiff-theme--face-specs
                      (omnidiff-theme--resolve-palette
                       (if use-modus (omnidiff-theme--modus-base) (omnidiff-theme--generic-base))
                       omnidiff-color-scheme))))
          (face-spec-set (car e) (cadr e) 'face-defface-spec))
        (run-hooks 'omnidiff-theme-after-apply-hook)
        t))))

(add-hook 'enable-theme-functions #'omnidiff-apply-theme)
(add-hook 'disable-theme-functions (lambda (_theme) (omnidiff-apply-theme)))
(add-hook 'modus-themes-after-load-theme-hook #'omnidiff-apply-theme)
(omnidiff-apply-theme)

(provide 'omnidiff-theme)
;;; omnidiff-theme.el ends here
