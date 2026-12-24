;;; omnidiff-dual.el --- Native dual semantic source viewer -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz
;; Author: oatiz <iamoatiz@gmail.com>
;; URL: https://github.com/oatiz/omnidiff.el
;; Keywords: vc, diff, tools
;; License: GPL-3.0-or-later

;;; Commentary:
;; Native dual semantic source viewer backed by `omnidiff-engine.el',
;; `omnidiff-theme.el', and `omnidiff-linkmap.el': semantic token overlays in
;; real source buffers, active focus, counterpart cross-highlight, fringe bars,
;; header-line minimap, live 3-pane SVG Bezier link map, unchanged-run folding,
;; live editing, and semantic change-stop revert.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'face-remap)
(require 'transient)
(require 'omnidiff-engine)
(require 'omnidiff-theme)
(require 'omnidiff-linkmap)
(require 'omnidiff-syntax)

(autoload 'omnidiff-dual-inspect "omnidiff-inspect" nil t)
(autoload 'omnidiff-dual-next-token "omnidiff-inspect" nil t)
(autoload 'omnidiff-dual-prev-token "omnidiff-inspect" nil t)

(declare-function define-fringe-bitmap "fringe" (bitmap bits &optional height width align))
(declare-function display-line-numbers-mode "display-line-numbers" (&optional arg))
(declare-function image-type-available-p "image" (type))
(declare-function create-image "image" (file-or-data &optional type data-p &rest props))
(declare-function tab-bar-new-tab "tab-bar" (&optional arg from-number))
(declare-function tab-bar-close-tab "tab-bar" (&optional arg to-index))
(declare-function tab-bar-tabs "tab-bar" (&optional frame))
(declare-function window-make-atom "window" (window))
(declare-function window-atom-root "window" (&optional window))
(declare-function omnidiff-inspect--dismiss-inline "omnidiff-inspect" (session))

(defvar display-line-numbers-mode)
(defvar delayed-mode-hooks)
(defvar tab-bar-mode)
(defvar major-mode-remap-alist)
(defvar enable-dir-local-variables)
(defvar rng-nxml-auto-validate-flag)
(defvar font-lock-mode-hook)
(defvar python-indent-guess-indent-offset)
(defvar vc-handled-backends)
(defvar after-change-major-mode-hook)

(defcustom omnidiff-dual-layout 'auto
  "Pane layout for the dual viewer: `auto', `dual', or `single'."
  :type '(choice (const :tag "Auto (width threshold)" auto)
                 (const :tag "Dual (side by side)" dual)
                 (const :tag "Single (one pane)" single))
  :group 'omnidiff)

(defcustom omnidiff-dual-min-width 100
  "Minimum frame width in columns for `auto' layout to show dual panes."
  :type 'natnum
  :group 'omnidiff)

(defcustom omnidiff-dual-show-minimap t
  "When non-nil, show a compact change-distribution minimap in the header."
  :type 'boolean
  :group 'omnidiff)

(defcustom omnidiff-dual-show-fringe t
  "When non-nil, show slim fringe colored bars on changed lines in GUI."
  :type 'boolean
  :group 'omnidiff)

(defcustom omnidiff-dual-show-link-map t
  "When non-nil, show an SVG link map with brackets between dual GUI panes."
  :type 'boolean
  :group 'omnidiff)

(defcustom omnidiff-dual-link-map-width 52
  "Target pixel width of the center SVG link-map bridge window."
  :type 'natnum
  :group 'omnidiff)

(defcustom omnidiff-dual-link-map-line-numbers 'inner
  "Line-number placement with link map: `inner', `outer', or `none'."
  :type '(choice (const :tag "Inner left side next to code (zero overlays)" inner)
                 (const :tag "Outer edges (right-margin overlays)" outer)
                 (const :tag "Hidden while link map is active" none))
  :group 'omnidiff)

(defcustom omnidiff-dual-hide-mode-line t
  "When non-nil, stow redundant per-pane bottom mode lines in Dual."
  :type 'boolean
  :group 'omnidiff)

(defcustom omnidiff-dual-inspect-display 'inline
  "How `omnidiff-dual-inspect' presents comparisons: `inline' or `window'."
  :type '(choice (const :tag "Inline virtual drawer below active line" inline)
                 (const :tag "Bottom side window" window))
  :group 'omnidiff)

(defcustom omnidiff-dual-virtualize-threshold 200
  "Line count above which `token' and `fringe' overlays are viewport-virtualized.
When nil, paint the entire buffer eagerly."
  :type '(choice (const :tag "Disable virtualization" nil)
                 (natnum :tag "Line count threshold"))
  :group 'omnidiff)

(defcustom omnidiff-dual-tty-center-gutter t
  "When non-nil, render semantic center margin indicators in TTY Dual panes."
  :type 'boolean
  :group 'omnidiff)

(defcustom omnidiff-dual-link-map-show-moves t
  "When non-nil, draw dashed Bezier arrows for `move' blocks."
  :type 'boolean
  :group 'omnidiff
  :set (lambda (sym val)
         (set-default sym val)
         (when (and (featurep 'omnidiff-dual)
                    (fboundp 'omnidiff-dual--refresh-link-maps))
           (omnidiff-dual--refresh-link-maps))))

(defcustom omnidiff-dual-link-map-min-move-bytes 6
  "Minimum non-whitespace byte span for single-line `move' arcs in the link map."
  :type 'natnum
  :group 'omnidiff
  :set (lambda (sym val)
         (set-default sym val)
         (when (and (featurep 'omnidiff-dual)
                    (fboundp 'omnidiff-dual--rebuild-link-maps))
           (omnidiff-dual--rebuild-link-maps))))

(defcustom omnidiff-dual-fold-unchanged nil
  "Initial folding policy for unchanged runs: nil, `auto', or t."
  :type '(choice (const :tag "Full source (unfolded)" nil)
                 (const :tag "Auto-fold large files" auto)
                 (const :tag "Always fold unchanged runs" t))
  :group 'omnidiff)

(defcustom omnidiff-dual-context-lines 5
  "Number of unchanged context lines kept visible around each changed hunk."
  :type 'natnum
  :group 'omnidiff)

(defcustom omnidiff-dual-auto-fold-lines 600
  "Line count threshold above which `auto' folding collapses unchanged runs."
  :type 'natnum
  :group 'omnidiff)

(defcustom omnidiff-dual-sync-scroll t
  "When non-nil, keep the counterpart line aligned in the opposite pane."
  :type 'boolean
  :group 'omnidiff)

(defcustom omnidiff-dual-highlight-counterpart t
  "When non-nil, highlight the counterpart range in the opposite pane."
  :type 'boolean
  :group 'omnidiff)

(defcustom omnidiff-dual-live-update 'on-save
  "When to recompute overlays while editing AFTER: nil, `on-save', or `idle'."
  :type '(choice (const :tag "Manual only" nil)
                 (const :tag "On save" on-save)
                 (const :tag "On idle and save" idle))
  :group 'omnidiff)

(defcustom omnidiff-dual-live-delay 0.35
  "Idle delay in seconds before recomputing overlays in `idle' live mode."
  :type 'number
  :group 'omnidiff)

(defcustom omnidiff-dual-window-setup 'current-frame
  "How `omnidiff-dual-open' arranges windows: `current-frame', `new-tab', or fn."
  :type '(choice (const :tag "Current frame" current-frame)
                 (const :tag "New tab-bar tab" new-tab)
                 (function :tag "Custom setup function"))
  :group 'omnidiff)

(defcustom omnidiff-dual-syntax-max-bytes (* 512 1024)
  "Maximum buffer size in bytes for automatic syntax highlighting."
  :type 'natnum
  :group 'omnidiff)

(defcustom omnidiff-dual-after-diff-hook nil
  "Normal hook run after a dual session finishes applying a diff."
  :type 'hook
  :group 'omnidiff)

(defcustom omnidiff-dual-mode-hook nil
  "Hook run after entering or leaving `omnidiff-dual-mode'."
  :type 'hook
  :group 'omnidiff)

(defcustom omnidiff-dual-edit-mode-hook nil
  "Hook run after entering or leaving `omnidiff-dual-edit-mode'."
  :type 'hook
  :group 'omnidiff)

(cl-defstruct (omnidiff-dual--pane (:copier nil))
  "Per-side pane runtime state."
  buf
  win
  (owns-buf-p nil :type boolean)
  path
  label
  line-starts
  lines-tick
  (has-bom nil :type boolean)
  (orig-state nil :type list)
  header-cache
  right-lineno-cache
  (ov-pool nil :type list)
  ov-range)

(cl-defstruct (omnidiff-dual--snapshot (:copier nil))
  "Generational diff snapshot swapped atomically on `omnidiff-dual--apply-diff'."
  json-diff
  alignment
  (stops nil :type list)
  (stop-index 0 :type integer)
  stop-index-cache
  minimap-cache
  inspect-index
  (fold-rev 0 :type integer)
  last-jump)

(cl-defstruct (omnidiff-dual--winrestore (:copier nil))
  "Window configuration and tab-bar state restored when closing a session."
  saved-winconf
  saved-winconf-tab
  (created-tab-p nil :type boolean)
  created-tab-frame
  created-tab-id)

(cl-defstruct (omnidiff-dual--focus (:copier nil))
  "Transient cursor, clause/token focus overlays, phantom anchor, and inspect state."
  (active-ovs nil :type list)
  (cross-ovs nil :type list)
  (clause-ovs nil :type list)
  phantom-ov
  phantom-state
  inspect-ov
  last-cursor-state
  sync-cache
  inspect-buffer)

(cl-defstruct (omnidiff-dual--prefs (:copier nil))
  "Session-scoped diff flags and view display toggles."
  (preset 'default :type symbol)
  (whole-updates nil :type boolean)
  (whole-words nil :type boolean)
  (paint-reindent-moves nil :type boolean)
  (layout 'auto :type symbol)
  (fold-unchanged nil :type boolean)
  (show-minimap t :type boolean)
  (show-syntax t :type boolean)
  (show-cross-highlight t :type boolean))

(cl-defstruct (omnidiff-dual--session
               (:copier nil)
               (:constructor omnidiff-dual--make-session-raw))
  "Runtime state for a dual semantic source viewer session."
  (id 0 :type integer)
  (before-pane (make-omnidiff-dual--pane))
  (after-pane (make-omnidiff-dual--pane))
  display-path
  (snapshot (make-omnidiff-dual--snapshot))
  (linkmap (make-omnidiff-linkmap--state))
  (winrestore (make-omnidiff-dual--winrestore))
  (focus (make-omnidiff-dual--focus))
  (prefs (make-omnidiff-dual--prefs))
  (active-side 'after :type symbol)
  tmpdir
  live-timer
  active-proc
  (request-seq 0 :type integer)
  (editable-after-p nil :type boolean)
  (editing-p nil :type boolean)
  (nav-callbacks nil :type list)
  (mutated-p nil :type boolean)
  (tearing-down-p nil :type boolean))

(cl-defun make-omnidiff-dual--session
    (&key (id 0)
          (before-pane (make-omnidiff-dual--pane))
          (after-pane (make-omnidiff-dual--pane))
          display-path
          json-diff alignment stops (stop-index 0)
          (preset 'default) whole-updates whole-words paint-reindent-moves
          (layout 'auto) (active-side 'after) fold-unchanged
          (show-minimap t) (show-syntax t) (show-cross-highlight t)
          (show-link-map t)
          editable-after-p editing-p nav-callbacks)
  "Construct an `omnidiff-dual--session' with initialized sub-structs."
  (omnidiff-dual--make-session-raw
   :id id
   :before-pane before-pane
   :after-pane after-pane
   :display-path display-path
   :snapshot (make-omnidiff-dual--snapshot
              :json-diff json-diff :alignment alignment
              :stops stops :stop-index stop-index)
   :linkmap (make-omnidiff-linkmap--state :show-p (and show-link-map t))
   :winrestore (make-omnidiff-dual--winrestore)
   :focus (make-omnidiff-dual--focus)
   :prefs (make-omnidiff-dual--prefs
           :preset preset
           :whole-updates (and whole-updates t)
           :whole-words (and whole-words t)
           :paint-reindent-moves (and paint-reindent-moves t)
           :layout layout
           :fold-unchanged (and fold-unchanged t)
           :show-minimap (and show-minimap t)
           :show-syntax (and show-syntax t)
           :show-cross-highlight (and show-cross-highlight t))
   :active-side active-side
   :editable-after-p (and editable-after-p t)
   :editing-p (and editing-p t)
   :nav-callbacks nav-callbacks))

(defsubst omnidiff-dual--session-json-diff (s)
  (omnidiff-dual--snapshot-json-diff (omnidiff-dual--session-snapshot s)))
(gv-define-setter omnidiff-dual--session-json-diff (v s)
  `(setf (omnidiff-dual--snapshot-json-diff (omnidiff-dual--session-snapshot ,s)) ,v))

(defsubst omnidiff-dual--session-alignment (s)
  (omnidiff-dual--snapshot-alignment (omnidiff-dual--session-snapshot s)))
(gv-define-setter omnidiff-dual--session-alignment (v s)
  `(setf (omnidiff-dual--snapshot-alignment (omnidiff-dual--session-snapshot ,s)) ,v))

(defsubst omnidiff-dual--session-stops (s)
  (omnidiff-dual--snapshot-stops (omnidiff-dual--session-snapshot s)))
(gv-define-setter omnidiff-dual--session-stops (v s)
  `(setf (omnidiff-dual--snapshot-stops (omnidiff-dual--session-snapshot ,s)) ,v))

(defsubst omnidiff-dual--session-stop-index (s)
  (omnidiff-dual--snapshot-stop-index (omnidiff-dual--session-snapshot s)))
(gv-define-setter omnidiff-dual--session-stop-index (v s)
  `(setf (omnidiff-dual--snapshot-stop-index (omnidiff-dual--session-snapshot ,s)) ,v))

(defsubst omnidiff-dual--session-stop-index-cache (s)
  (omnidiff-dual--snapshot-stop-index-cache (omnidiff-dual--session-snapshot s)))
(gv-define-setter omnidiff-dual--session-stop-index-cache (v s)
  `(setf (omnidiff-dual--snapshot-stop-index-cache (omnidiff-dual--session-snapshot ,s)) ,v))

(defsubst omnidiff-dual--session-minimap-cache (s)
  (omnidiff-dual--snapshot-minimap-cache (omnidiff-dual--session-snapshot s)))
(gv-define-setter omnidiff-dual--session-minimap-cache (v s)
  `(setf (omnidiff-dual--snapshot-minimap-cache (omnidiff-dual--session-snapshot ,s)) ,v))

(defsubst omnidiff-dual--session-inspect-index (s)
  (omnidiff-dual--snapshot-inspect-index (omnidiff-dual--session-snapshot s)))
(gv-define-setter omnidiff-dual--session-inspect-index (v s)
  `(setf (omnidiff-dual--snapshot-inspect-index (omnidiff-dual--session-snapshot ,s)) ,v))

(defsubst omnidiff-dual--session-fold-rev (s)
  (omnidiff-dual--snapshot-fold-rev (omnidiff-dual--session-snapshot s)))
(gv-define-setter omnidiff-dual--session-fold-rev (v s)
  `(setf (omnidiff-dual--snapshot-fold-rev (omnidiff-dual--session-snapshot ,s)) ,v))

(defsubst omnidiff-dual--session-last-jump (s)
  (omnidiff-dual--snapshot-last-jump (omnidiff-dual--session-snapshot s)))
(gv-define-setter omnidiff-dual--session-last-jump (v s)
  `(setf (omnidiff-dual--snapshot-last-jump (omnidiff-dual--session-snapshot ,s)) ,v))

(defsubst omnidiff-dual--session-show-link-map (s)
  (omnidiff-linkmap--state-show-p (omnidiff-dual--session-linkmap s)))
(gv-define-setter omnidiff-dual--session-show-link-map (v s)
  `(setf (omnidiff-linkmap--state-show-p (omnidiff-dual--session-linkmap ,s)) ,v))

(defsubst omnidiff-dual--session-bridge-buf (s)
  (omnidiff-linkmap--state-bridge-buf (omnidiff-dual--session-linkmap s)))
(gv-define-setter omnidiff-dual--session-bridge-buf (v s)
  `(setf (omnidiff-linkmap--state-bridge-buf (omnidiff-dual--session-linkmap ,s)) ,v))

(defsubst omnidiff-dual--session-bridge-win (s)
  (omnidiff-linkmap--state-bridge-win (omnidiff-dual--session-linkmap s)))
(gv-define-setter omnidiff-dual--session-bridge-win (v s)
  `(setf (omnidiff-linkmap--state-bridge-win (omnidiff-dual--session-linkmap ,s)) ,v))

(defsubst omnidiff-dual--session-link-blocks (s)
  (omnidiff-linkmap--state-blocks (omnidiff-dual--session-linkmap s)))
(gv-define-setter omnidiff-dual--session-link-blocks (v s)
  `(setf (omnidiff-linkmap--state-blocks (omnidiff-dual--session-linkmap ,s)) ,v))

(defsubst omnidiff-dual--session-link-map-timer (s)
  (omnidiff-linkmap--state-timer (omnidiff-dual--session-linkmap s)))
(gv-define-setter omnidiff-dual--session-link-map-timer (v s)
  `(setf (omnidiff-linkmap--state-timer (omnidiff-dual--session-linkmap ,s)) ,v))

(defsubst omnidiff-dual--session-link-map-hitboxes (s)
  (omnidiff-linkmap--state-hitboxes (omnidiff-dual--session-linkmap s)))
(gv-define-setter omnidiff-dual--session-link-map-hitboxes (v s)
  `(setf (omnidiff-linkmap--state-hitboxes (omnidiff-dual--session-linkmap ,s)) ,v))

(defsubst omnidiff-dual--session-link-map-w (s)
  (omnidiff-linkmap--state-width (omnidiff-dual--session-linkmap s)))
(gv-define-setter omnidiff-dual--session-link-map-w (v s)
  `(setf (omnidiff-linkmap--state-width (omnidiff-dual--session-linkmap ,s)) ,v))

(defsubst omnidiff-dual--session-link-map-h (s)
  (omnidiff-linkmap--state-height (omnidiff-dual--session-linkmap s)))
(gv-define-setter omnidiff-dual--session-link-map-h (v s)
  `(setf (omnidiff-linkmap--state-height (omnidiff-dual--session-linkmap ,s)) ,v))

(defsubst omnidiff-dual--session-active-ovs (s)
  (omnidiff-dual--focus-active-ovs (omnidiff-dual--session-focus s)))
(gv-define-setter omnidiff-dual--session-active-ovs (v s)
  `(setf (omnidiff-dual--focus-active-ovs (omnidiff-dual--session-focus ,s)) ,v))

(defsubst omnidiff-dual--session-cross-ovs (s)
  (omnidiff-dual--focus-cross-ovs (omnidiff-dual--session-focus s)))
(gv-define-setter omnidiff-dual--session-cross-ovs (v s)
  `(setf (omnidiff-dual--focus-cross-ovs (omnidiff-dual--session-focus ,s)) ,v))

(defsubst omnidiff-dual--session-clause-ovs (s)
  (omnidiff-dual--focus-clause-ovs (omnidiff-dual--session-focus s)))
(gv-define-setter omnidiff-dual--session-clause-ovs (v s)
  `(setf (omnidiff-dual--focus-clause-ovs (omnidiff-dual--session-focus ,s)) ,v))

(defsubst omnidiff-dual--session-last-cursor-state (s)
  (omnidiff-dual--focus-last-cursor-state (omnidiff-dual--session-focus s)))
(gv-define-setter omnidiff-dual--session-last-cursor-state (v s)
  `(setf (omnidiff-dual--focus-last-cursor-state (omnidiff-dual--session-focus ,s)) ,v))

(defsubst omnidiff-dual--session-sync-cache (s)
  (omnidiff-dual--focus-sync-cache (omnidiff-dual--session-focus s)))
(gv-define-setter omnidiff-dual--session-sync-cache (v s)
  `(setf (omnidiff-dual--focus-sync-cache (omnidiff-dual--session-focus ,s)) ,v))

(defsubst omnidiff-dual--session-inspect-buffer (s)
  (omnidiff-dual--focus-inspect-buffer (omnidiff-dual--session-focus s)))
(gv-define-setter omnidiff-dual--session-inspect-buffer (v s)
  `(setf (omnidiff-dual--focus-inspect-buffer (omnidiff-dual--session-focus ,s)) ,v))

(defsubst omnidiff-dual--session-inspect-ov (s)
  (omnidiff-dual--focus-inspect-ov (omnidiff-dual--session-focus s)))
(gv-define-setter omnidiff-dual--session-inspect-ov (v s)
  `(setf (omnidiff-dual--focus-inspect-ov (omnidiff-dual--session-focus ,s)) ,v))

(defsubst omnidiff-dual--session-preset (s)
  (omnidiff-dual--prefs-preset (omnidiff-dual--session-prefs s)))
(gv-define-setter omnidiff-dual--session-preset (v s)
  `(setf (omnidiff-dual--prefs-preset (omnidiff-dual--session-prefs ,s)) ,v))

(defsubst omnidiff-dual--session-whole-updates (s)
  (omnidiff-dual--prefs-whole-updates (omnidiff-dual--session-prefs s)))
(gv-define-setter omnidiff-dual--session-whole-updates (v s)
  `(setf (omnidiff-dual--prefs-whole-updates (omnidiff-dual--session-prefs ,s)) ,v))

(defsubst omnidiff-dual--session-whole-words (s)
  (omnidiff-dual--prefs-whole-words (omnidiff-dual--session-prefs s)))
(gv-define-setter omnidiff-dual--session-whole-words (v s)
  `(setf (omnidiff-dual--prefs-whole-words (omnidiff-dual--session-prefs ,s)) ,v))

(defsubst omnidiff-dual--session-paint-reindent-moves (s)
  (omnidiff-dual--prefs-paint-reindent-moves (omnidiff-dual--session-prefs s)))
(gv-define-setter omnidiff-dual--session-paint-reindent-moves (v s)
  `(setf (omnidiff-dual--prefs-paint-reindent-moves (omnidiff-dual--session-prefs ,s)) ,v))

(defsubst omnidiff-dual--session-layout (s)
  (omnidiff-dual--prefs-layout (omnidiff-dual--session-prefs s)))
(gv-define-setter omnidiff-dual--session-layout (v s)
  `(setf (omnidiff-dual--prefs-layout (omnidiff-dual--session-prefs ,s)) ,v))

(defsubst omnidiff-dual--session-fold-unchanged (s)
  (omnidiff-dual--prefs-fold-unchanged (omnidiff-dual--session-prefs s)))
(gv-define-setter omnidiff-dual--session-fold-unchanged (v s)
  `(setf (omnidiff-dual--prefs-fold-unchanged (omnidiff-dual--session-prefs ,s)) ,v))

(defsubst omnidiff-dual--session-show-minimap (s)
  (omnidiff-dual--prefs-show-minimap (omnidiff-dual--session-prefs s)))
(gv-define-setter omnidiff-dual--session-show-minimap (v s)
  `(setf (omnidiff-dual--prefs-show-minimap (omnidiff-dual--session-prefs ,s)) ,v))

(defsubst omnidiff-dual--session-show-syntax (s)
  (omnidiff-dual--prefs-show-syntax (omnidiff-dual--session-prefs s)))
(gv-define-setter omnidiff-dual--session-show-syntax (v s)
  `(setf (omnidiff-dual--prefs-show-syntax (omnidiff-dual--session-prefs ,s)) ,v))

(defsubst omnidiff-dual--session-show-cross-highlight (s)
  (omnidiff-dual--prefs-show-cross-highlight (omnidiff-dual--session-prefs s)))
(gv-define-setter omnidiff-dual--session-show-cross-highlight (v s)
  `(setf (omnidiff-dual--prefs-show-cross-highlight (omnidiff-dual--session-prefs ,s)) ,v))

(defvar omnidiff-dual--sessions nil
  "Active `omnidiff-dual--session' instances.")

(defvar omnidiff-dual--next-id 0
  "Monotonically increasing session ID counter.")

(defvar omnidiff-dual--in-post-command nil
  "Re-entrancy guard for `omnidiff-dual--post-command'.")

(defvar omnidiff-dual--fringe-bitmap-defined nil
  "Non-nil once per-operation fringe bitmaps are registered.")

(defvar omnidiff-dual--emulation-alist nil
  "Emulation keymap alist giving `omnidiff-dual-mode' review precedence.")

(defvar-local omnidiff-dual--session nil
  "Active dual session for the current buffer.")

(defvar-local omnidiff-dual--side nil
  "Pane side (`before' or `after') for the current buffer.")

;;;###autoload
(defun omnidiff-dual-active-session ()
  "Return the active `omnidiff-dual--session' for the current buffer, or nil."
  (when (and (omnidiff-dual--session-p omnidiff-dual--session)
             (memq omnidiff-dual--session omnidiff-dual--sessions))
    omnidiff-dual--session))

(defsubst omnidiff-dual--require-session ()
  "Return active dual session in current buffer, or signal `user-error'."
  (or (omnidiff-dual-active-session)
      (user-error "No active OmniDiff dual session in this buffer")))

(defsubst omnidiff-dual--other-side (side)
  "Return the opposite side of SIDE (`before' <-> `after')."
  (if (eq side 'before) 'after 'before))

(defsubst omnidiff-dual--clamp (val lo hi)
  "Clamp numeric VAL into [LO, HI]."
  (max lo (min hi val)))

(defsubst omnidiff-dual--pane (session side)
  "Return pane on SIDE for SESSION."
  (if (eq side 'before)
      (omnidiff-dual--session-before-pane session)
    (omnidiff-dual--session-after-pane session)))

(defsubst omnidiff-dual--side-json (session side)
  "Return `omnidiff-json-side' on SIDE for SESSION, or nil."
  (when-let* ((jd (omnidiff-dual--session-json-diff session)))
    (if (eq side 'before)
        (omnidiff-json-diff-before jd)
      (omnidiff-json-diff-after jd))))

(defun omnidiff-dual--stage-width (session)
  "Return total column width available to SESSION's window container."
  (let* ((bw (omnidiff-dual--pane-win (omnidiff-dual--session-before-pane session)))
         (aw (omnidiff-dual--pane-win (omnidiff-dual--session-after-pane session)))
         (mw (omnidiff-dual--session-bridge-win session))
         (ar (and (fboundp 'window-atom-root)
                  (or (and (window-live-p bw) (window-atom-root bw))
                      (and (window-live-p aw) (window-atom-root aw))))))
    (cond
     ((and ar (window-valid-p ar)) (window-total-width ar))
     ((and (window-live-p bw) (window-live-p aw) (not (eq bw aw)))
      (+ (window-total-width bw) (window-total-width aw)
         (if (and (window-live-p mw) (not (memq mw (list bw aw))))
             (window-total-width mw)
           0)))
     ((window-live-p bw) (window-total-width bw))
     ((window-live-p aw) (window-total-width aw))
     ((window-live-p (selected-window)) (window-total-width (selected-window)))
     (t (frame-width)))))

(defsubst omnidiff-dual--effective-layout (session)
  "Return effective layout (`dual' or `single') for SESSION."
  (pcase (omnidiff-dual--session-layout session)
    ('dual 'dual)
    ('single 'single)
    (_ (if (>= (omnidiff-dual--stage-width session) omnidiff-dual-min-width)
           'dual
         'single))))

(defsubst omnidiff-dual--link-map-active-p (session)
  "Return non-nil when SESSION has an active, capable GUI link-map bridge."
  (and (omnidiff-dual--session-p session)
       (omnidiff-dual--session-show-link-map session)
       (eq (omnidiff-dual--effective-layout session) 'dual)
       (omnidiff-dual--link-map-capable-p)
       (buffer-live-p (omnidiff-dual--session-bridge-buf session))))

(defun omnidiff-dual--make-keymap (bindings)
  "Build a sparse keymap from BINDINGS alist of `(KEY . COMMAND)'."
  (let ((map (make-sparse-keymap)))
    (dolist (binding bindings map)
      (define-key map
                  (if (stringp (car binding)) (kbd (car binding)) (car binding))
                  (cdr binding)))))

(defalias 'omnidiff-dual-session-p #'omnidiff-dual--session-p)
(defalias 'omnidiff-dual-session-display-path #'omnidiff-dual--session-display-path)
(defalias 'omnidiff-dual-session-mutated-p #'omnidiff-dual--session-mutated-p)
(defalias 'omnidiff-dual-session-editable-after-p #'omnidiff-dual--session-editable-after-p)
(defalias 'omnidiff-dual-session-editing-p #'omnidiff-dual--session-editing-p)

(defun omnidiff-dual-session-before-buf (session)
  "Return BEFORE buffer for SESSION."
  (omnidiff-dual--pane-buf (omnidiff-dual--session-before-pane session)))

(defun omnidiff-dual-session-before-path (session)
  "Return BEFORE file path for SESSION."
  (omnidiff-dual--pane-path (omnidiff-dual--session-before-pane session)))

(defun omnidiff-dual-session-before-label (session)
  "Return BEFORE display label for SESSION."
  (omnidiff-dual--pane-label (omnidiff-dual--session-before-pane session)))

(defun omnidiff-dual-session-after-buf (session)
  "Return AFTER buffer for SESSION."
  (omnidiff-dual--pane-buf (omnidiff-dual--session-after-pane session)))

(defun omnidiff-dual-session-after-path (session)
  "Return AFTER file path for SESSION."
  (omnidiff-dual--pane-path (omnidiff-dual--session-after-pane session)))

(defun omnidiff-dual-session-after-label (session)
  "Return AFTER display label for SESSION."
  (omnidiff-dual--pane-label (omnidiff-dual--session-after-pane session)))

(defun omnidiff-dual--side-buf (session side)
  "Return pane buffer on SIDE for SESSION."
  (omnidiff-dual--pane-buf (omnidiff-dual--pane session side)))

(defun omnidiff-dual--side-win (session side)
  "Return pane window on SIDE for SESSION."
  (omnidiff-dual--pane-win (omnidiff-dual--pane session side)))

(defun omnidiff-dual--side-line-starts (session side)
  "Return pane `line-starts' vector on SIDE for SESSION."
  (omnidiff-dual--pane-line-starts (omnidiff-dual--pane session side)))

(defun omnidiff-dual--side-lines-tick (session side)
  "Return pane `lines-tick' integer on SIDE for SESSION."
  (omnidiff-dual--pane-lines-tick (omnidiff-dual--pane session side)))

(defun omnidiff-dual-pane-line-string (pane row)
  "Return text of 0-based ROW in PANE without properties, or nil."
  (let ((buf (omnidiff-dual--pane-buf pane))
        (starts (omnidiff-dual--pane-line-starts pane)))
    (when (and (buffer-live-p buf) starts (>= row 0) (< row (length starts)))
      (with-current-buffer buf
        (save-restriction
          (widen)
          (let* ((slen (length starts))
                 (pmax (point-max))
                 (beg (aref starts row)))
            (when (<= beg pmax)
              (let ((end (min pmax (if (< (1+ row) slen)
                                       (1- (aref starts (1+ row)))
                                     pmax))))
                (buffer-substring-no-properties beg (max beg end))))))))))

(defun omnidiff-dual--starts-ok-p (buf starts tick &optional pmax)
  "Return non-nil when cached STARTS matches BUF's modified TICK and PMAX."
  (when (and (buffer-live-p buf) starts (> (length starts) 0))
    (let ((et (or tick
                  (when (and pmax (omnidiff-dual--session-p omnidiff-dual--session)
                             omnidiff-dual--side)
                    (let ((p (omnidiff-dual--pane omnidiff-dual--session omnidiff-dual--side)))
                      (when (eq starts (omnidiff-dual--pane-line-starts p))
                        (omnidiff-dual--pane-lines-tick p)))))))
      (and (integerp et)
           (= et (buffer-chars-modified-tick buf))
           (<= (aref starts (1- (length starts)))
               (or pmax (with-current-buffer buf (save-restriction (widen) (point-max)))))))))

(defun omnidiff-dual--logical-line-count (buf line-starts)
  "Return logical line count in BUF using LINE-STARTS."
  (let ((n (if line-starts (length line-starts) 0)))
    (if (or (<= n 0) (not (buffer-live-p buf)))
        0
      (with-current-buffer buf
        (save-restriction
          (widen)
          (cond ((= (point-min) (point-max)) 0)
                ((and (> n 1) (= (aref line-starts (1- n)) (point-max))) (1- n))
                (t n)))))))

(defsubst omnidiff-dual--pane-line-count (pane)
  "Return logical line count for PANE."
  (omnidiff-dual--logical-line-count
   (omnidiff-dual--pane-buf pane)
   (omnidiff-dual--pane-line-starts pane)))

(defun omnidiff-dual--buffer-lines (buf line-starts)
  "Extract a vector of 0-based line strings from BUF using LINE-STARTS."
  (with-current-buffer buf
    (save-restriction
      (widen)
      (let* ((slen (length line-starts))
             (pmax (point-max))
             (n (omnidiff-dual--logical-line-count buf line-starts))
             (vec (make-vector n "")))
        (dotimes (i n)
          (aset vec i
                (buffer-substring-no-properties
                 (aref line-starts i)
                 (if (< (1+ i) slen) (1- (aref line-starts (1+ i))) pmax))))
        vec))))

(defun omnidiff-dual--cancel-timer (session slot)
  "Cancel and clear live or link-map timer SLOT on SESSION."
  (if (eq slot 'live)
      (when-let* ((tm (omnidiff-dual--session-live-timer session)))
        (when (timerp tm) (cancel-timer tm))
        (setf (omnidiff-dual--session-live-timer session) nil))
    (when-let* ((tm (omnidiff-dual--session-link-map-timer session)))
      (when (timerp tm) (cancel-timer tm))
      (setf (omnidiff-dual--session-link-map-timer session) nil))))

(defun omnidiff-dual--point-to-row-byte-col (buf line-starts pos &optional tick)
  "Convert buffer POS in BUF to `(ROW . BYTE-COL)' (0-based)."
  (with-current-buffer buf
    (save-restriction
      (widen)
      (let* ((pmin (point-min))
             (pmax (point-max))
             (p (omnidiff-dual--clamp pos pmin pmax))
             (ok (omnidiff-dual--starts-ok-p buf line-starts tick pmax))
             (row (if ok
                      (omnidiff-linkmap-find-row line-starts p)
                    (1- (line-number-at-pos p t))))
             (beg (omnidiff-dual--clamp
                   (if (and ok (< row (length line-starts)))
                       (aref line-starts row)
                     (save-excursion (goto-char p) (line-beginning-position)))
                   pmin p)))
        (cons row (string-bytes (buffer-substring-no-properties beg p)))))))

(defun omnidiff-dual--row-byte-col-to-point (buf line-starts row byte-col &optional tick)
  "Convert 0-based (ROW, BYTE-COL) to a clamped buffer position in BUF."
  (with-current-buffer buf
    (save-restriction
      (widen)
      (let* ((pmin (point-min))
             (pmax (point-max))
             (bnds
              (if (omnidiff-dual--starts-ok-p buf line-starts tick pmax)
                  (let* ((n (length line-starts))
                         (r (omnidiff-dual--clamp (or row 0) 0 (1- n)))
                         (beg (omnidiff-dual--clamp (aref line-starts r) pmin pmax)))
                    (cons beg
                          (omnidiff-dual--clamp
                           (if (< (1+ r) n) (1- (aref line-starts (1+ r))) pmax)
                           beg pmax)))
                (save-excursion
                  (goto-char pmin)
                  (when (and (integerp row) (> row 0)) (forward-line row))
                  (let ((beg (omnidiff-dual--clamp (line-beginning-position) pmin pmax)))
                    (cons beg (omnidiff-dual--clamp (line-end-position) beg pmax))))))
             (rb (car bnds))
             (re (cdr bnds)))
        (omnidiff-dual--clamp
         (+ rb (omnidiff-engine-line-byte-to-char
                (buffer-substring-no-properties rb re) (or byte-col 0)))
         pmin (min pmax re))))))

(defun omnidiff-dual--invoke-callback (session key &optional missing-msg)
  "Invoke callback KEY from SESSION's `:nav-callbacks', or message MISSING-MSG."
  (let ((fn (plist-get (omnidiff-dual--session-nav-callbacks session) key)))
    (cond ((functionp fn)
           (if (eql (cdr-safe (func-arity fn)) 0)
               (funcall fn)
             (funcall fn session)))
          (missing-msg (message "%s" missing-msg)))))

(defun omnidiff-dual--review-action-p (session key)
  "Return non-nil when SESSION can run the read-only review action KEY."
  (and session
       (not (omnidiff-dual--session-editing-p session))
       (functionp (plist-get (omnidiff-dual--session-nav-callbacks session) key))))

(defun omnidiff-dual--review-action (key label)
  "Run read-only review callback KEY in current session, or error with LABEL."
  (let ((s (omnidiff-dual--require-session)))
    (unless (omnidiff-dual--review-action-p s key)
      (user-error "%s is unavailable in this view" label))
    (omnidiff-dual--invoke-callback s key)))

(defun omnidiff-dual--fringe-bitmap (op)
  "Return left-fringe bitmap symbol for diff operation OP."
  (or (nth 3 (assq op omnidiff-linkmap--op-meta)) 'omnidiff-dual-bar))

(defconst omnidiff-dual--fringe-table
  (cl-flet ((mk (side pfx)
              (cons (propertize " " 'display (list side (intern pfx) 'omnidiff-dual-gutter-update))
                    (mapcar (lambda (m)
                              (cons (car m)
                                    (propertize " " 'display
                                                (list side
                                                      (intern (format "%s-%s" pfx (car m)))
                                                      (nth 1 m)))))
                            omnidiff-linkmap--op-meta))))
    (cons (mk 'left-fringe "omnidiff-dual-bar")
          (mk 'right-fringe "omnidiff-dual-rbar")))
  "Cached left and right fringe indicator strings per diff operation.")

(defconst omnidiff-dual--tty-margin-table
  (cl-flet ((mk (side)
              (let ((spec (list 'margin side)))
                (mapcar (lambda (sp)
                          (cons (car sp)
                                (propertize
                                 " " 'display
                                 (list spec (propertize (cadr sp) 'face (nth 2 sp))))))
                        '((insert "+" omnidiff-dual-gutter-insert)
                          (delete "−" omnidiff-dual-gutter-delete)
                          (update "~" omnidiff-dual-gutter-update)
                          (move "⇄" omnidiff-dual-gutter-move))))))
    (cons (mk 'left-margin) (mk 'right-margin)))
  "Cached TTY left and right margin indicator strings per diff operation.")

(defconst omnidiff-dual--hunk-help-alist
  (mapcar (lambda (op)
            (cons op (format "%s · i: inspect · RET: counterpart" op)))
          '(insert delete update move))
  "Default tooltip text for semantic token overlays.")

(defun omnidiff-dual--make-overlay (buf beg end kind prio &rest props)
  "Create a tracked Dual overlay in BUF over [BEG, END) of KIND and PRIO."
  (let ((ov (make-overlay beg end buf)))
    (overlay-put ov 'priority prio)
    (overlay-put ov 'omnidiff-dual-ov t)
    (overlay-put ov 'omnidiff-dual-kind kind)
    (while props
      (overlay-put ov (pop props) (pop props)))
    ov))

(defun omnidiff-dual--clear-overlays (buf &optional kind)
  "Delete tracked Dual overlays in BUF matching KIND (or all if KIND is nil)."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (save-restriction
        (widen)
        (dolist (ov (overlays-in (point-min) (point-max)))
          (when (and (overlay-get ov 'omnidiff-dual-ov)
                     (or (null kind)
                         (if (listp kind)
                             (memq (overlay-get ov 'omnidiff-dual-kind) kind)
                           (eq (overlay-get ov 'omnidiff-dual-kind) kind))))
            (delete-overlay ov)))))))

(defun omnidiff-dual--ensure-pane-pool (pane)
  "Return `((ACTIVE-TOK . FREE-TOK) . (ACTIVE-FRG . FREE-FRG))' pool on PANE."
  (or (omnidiff-dual--pane-ov-pool pane)
      (setf (omnidiff-dual--pane-ov-pool pane)
            (cons (cons nil nil) (cons nil nil)))))

(defun omnidiff-dual--pool-begin (cell)
  "Recycle active overlays in pool CELL `(ACTIVE . FREE)' for a repaint pass."
  (setf (cdr cell) (nconc (car cell) (cdr cell))
        (car cell) nil))

(defun omnidiff-dual--pool-take (cell buf beg end kind prio)
  "Acquire or reuse a pooled overlay from CELL in BUF over [BEG, END)."
  (let ((ov (pop (cdr cell))))
    (if (overlayp ov)
        (progn
          (move-overlay ov beg end buf)
          (overlay-put ov 'priority prio))
      (setq ov (omnidiff-dual--make-overlay buf beg end kind prio)))
    (push ov (car cell))
    ov))

(defun omnidiff-dual--pool-end (cell)
  "Detach unused overlays remaining in `(cdr CELL)' and cap free list size."
  (let ((free (cdr cell))
        (kept 0)
        tail)
    (while free
      (let ((ov (car free)))
        (when (and (overlayp ov) (overlay-buffer ov))
          (delete-overlay ov))
        (setq kept (1+ kept))
        (when (= kept 512) (setq tail free)))
      (setq free (cdr free)))
    (when tail (setcdr tail nil))))

(defun omnidiff-dual--reset-pane-pool (pane)
  "Delete all pooled overlays and clear viewport tracking on PANE."
  (when pane
    (when-let* ((pool (omnidiff-dual--pane-ov-pool pane)))
      (dolist (ov (append (caar pool) (cdar pool) (cadr pool) (cddr pool)))
        (when (overlayp ov) (delete-overlay ov))))
    (setf (omnidiff-dual--pane-ov-pool pane) nil
          (omnidiff-dual--pane-ov-range pane) nil)))

(defun omnidiff-dual--clear-focus-overlays (session)
  "Delete active, clause, cross, and phantom focus overlays on SESSION."
  (let ((focus (omnidiff-dual--session-focus session)))
    (dolist (ov (append (omnidiff-dual--focus-active-ovs focus)
                        (omnidiff-dual--focus-cross-ovs focus)
                        (omnidiff-dual--focus-clause-ovs focus)))
      (when (overlayp ov) (delete-overlay ov)))
    (when-let* ((pov (omnidiff-dual--focus-phantom-ov focus)))
      (when (overlayp pov) (delete-overlay pov)))
    (when-let* ((iov (omnidiff-dual--focus-inspect-ov focus)))
      (when (overlayp iov) (delete-overlay iov)))
    (setf (omnidiff-dual--focus-active-ovs focus) nil
          (omnidiff-dual--focus-cross-ovs focus) nil
          (omnidiff-dual--focus-clause-ovs focus) nil
          (omnidiff-dual--focus-phantom-ov focus) nil
          (omnidiff-dual--focus-phantom-state focus) nil
          (omnidiff-dual--focus-inspect-ov focus) nil
          (omnidiff-dual--focus-sync-cache focus) nil)))

(defun omnidiff-dual--ensure-fringe-bitmaps ()
  "Register left and right fringe bitmaps for diff operations once in GUI."
  (when (and omnidiff-dual-show-fringe
             (display-graphic-p)
             (fboundp 'define-fringe-bitmap)
             (or (not omnidiff-dual--fringe-bitmap-defined)
                 (and (fboundp 'fringe-bitmap-p)
                      (not (fringe-bitmap-p 'omnidiff-dual-rbar-move)))))
    (ignore-errors
      (dolist (sp '(("" [#b11100000] [#b00000111])
                    ("-insert" [#b11100000] [#b00000111])
                    ("-delete" [#b11100000 #b11100000 #b11100000 0 0]
                     [#b00000111 #b00000111 #b00000111 0 0])
                    ("-update" [#b10100000] [#b00000101])
                    ("-move" [#b01000000 0] [#b00000010 0])))
        (define-fringe-bitmap (intern (concat "omnidiff-dual-bar" (car sp)))
                              (nth 1 sp) nil 8 '(top t))
        (define-fringe-bitmap (intern (concat "omnidiff-dual-rbar" (car sp)))
                              (nth 2 sp) nil 8 '(top t)))
      (setq omnidiff-dual--fringe-bitmap-defined t))))

(defun omnidiff-dual--paint-hunk-tokens
    (buf starts nr pmin pmax mb h lo hi tok-cell rops)
  "Paint pooled token overlays in BUF for hunk H clamped to rows LO..HI."
  (let* ((op (omnidiff-json-hunk-operation h))
         (rng (omnidiff-json-hunk-range h))
         (lr (omnidiff-engine-range-last-row rng nr)))
    (when (and lr (<= (omnidiff-json-range-start-row rng) hi) (<= lo lr))
      (let* ((sr (omnidiff-json-range-start-row rng))
             (sc (omnidiff-json-range-start-col rng))
             (er (omnidiff-json-range-end-row rng))
             (ec (omnidiff-json-range-end-col rng))
             (r0 (max sr lo))
             (r1 (min lr hi))
             (face (omnidiff-theme-dual-token-face op))
             (prio (if (eq op 'move) 9 10))
             (help (or (cdr (assq op omnidiff-dual--hunk-help-alist))
                       (format "%s · i: inspect · RET: counterpart" op)))
             (last-row -1)
             last-line)
        (cl-loop for r from r0 to r1
                 for rb = (aref starts r)
                 for re = (if (< (1+ r) nr) (1- (aref starts (1+ r))) pmax)
                 for b = (max pmin rb)
                 for e = (min pmax re)
                 when (and (<= rb pmax) (<= rb re) (< b e)) do
                 (let (c0 c1)
                   (if (and mb (= (- e b) (- (position-bytes e) (position-bytes b))))
                       (let ((len (- e b)))
                         (setq c0 (if (= r sr) (min len (max 0 sc)) 0)
                               c1 (if (< r er)
                                      (let ((p e))
                                        (while (and (> p b)
                                                    (let ((ch (char-before p)))
                                                      (or (eq ch ?\s) (<= ?\t ch ?\r))))
                                          (setq p (1- p)))
                                        (- p b))
                                    (min len (max 0 ec)))))
                     (let ((line (if (= r last-row)
                                     last-line
                                   (setq last-row r
                                         last-line (buffer-substring-no-properties b e)))))
                       (setq c0 (omnidiff-engine-line-byte-to-char line (if (= r sr) sc 0))
                             c1 (omnidiff-engine-line-byte-to-char
                                 line (if (< r er)
                                          (omnidiff-engine-paint-row-byte-len line)
                                        ec)))))
                   (when (< c0 c1)
                     (let ((ov (omnidiff-dual--pool-take
                                tok-cell buf (+ b c0) (+ b c1) 'token prio)))
                       (overlay-put ov 'face face)
                       (overlay-put ov 'omnidiff-dual-hunk h)
                       (overlay-put ov 'help-echo help)))))
        (when-let* ((_ rops)
                    (op-prio (omnidiff-theme-op-priority op)))
          (cl-loop for r from r0 to r1
                   for ri = (- r lo)
                   for cur = (aref rops ri)
                   when (or (null cur) (> op-prio (omnidiff-theme-op-priority cur)))
                   do (aset rops ri op)))))))

(defun omnidiff-dual--gutter-mode (session side)
  "Return gutter rendering mode symbol for SIDE of SESSION, or nil."
  (when omnidiff-dual-show-fringe
    (if (display-graphic-p)
        (when omnidiff-dual--fringe-bitmap-defined
          (let ((act (omnidiff-dual--link-map-active-p session))
                (ln omnidiff-dual-link-map-line-numbers))
            (cond ((and (eq side 'after) act (eq ln 'inner)) nil)
                  ((and (eq side 'after) act (memq ln '(outer none))) 'gui-right)
                  (t 'gui-left))))
      (when omnidiff-dual-tty-center-gutter
        (if (and (eq side 'before)
                 (eq (omnidiff-dual--effective-layout session) 'dual))
            'tty-right
          'tty-left)))))

(defun omnidiff-dual--apply-gutter-overlays (gmode buf starts pmin pmax lo rops frg-cell)
  "Install pooled fringe or TTY margin overlays in BUF for ROPS starting at LO."
  (when (and gmode rops)
    (let ((table (pcase gmode
                   ('gui-right (cdr omnidiff-dual--fringe-table))
                   ('gui-left (car omnidiff-dual--fringe-table))
                   ('tty-right (cdr omnidiff-dual--tty-margin-table))
                   ('tty-left (car omnidiff-dual--tty-margin-table))))
          (tty-p (memq gmode '(tty-left tty-right))))
      (dotimes (i (length rops))
        (when-let* ((op (aref rops i))
                    (pos (aref starts (+ lo i)))
                    (_ (<= pmin pos pmax))
                    (str (if tty-p
                             (cdr (assq op table))
                           (or (cdr (assq op (cdr table))) (car table)))))
          (let ((ov (omnidiff-dual--pool-take frg-cell buf pos pos 'fringe 5)))
            (overlay-put ov 'before-string str)))))))

(defun omnidiff-dual--step-visible-rows (buf starts nr row delta folds-p)
  "Step ROW by DELTA visible lines in BUF, skipping folded spans when FOLDS-P."
  (if (or (not folds-p) (= delta 0))
      (omnidiff-dual--clamp (+ row delta) 0 (1- nr))
    (with-current-buffer buf
      (save-restriction
        (widen)
        (let ((r (omnidiff-dual--clamp row 0 (1- nr)))
              (rem (abs delta)))
          (if (> delta 0)
              (while (and (> rem 0) (< r (1- nr)))
                (let* ((pos (aref starts r))
                       (ov (omnidiff-dual--fold-overlay-at pos))
                       (end (and ov (overlay-end ov))))
                  (setq r (if (and end (> end pos))
                              (min (1- nr)
                                   (max (1+ r)
                                        (1- (omnidiff-engine-bsearch-upper starts end))))
                            (1+ r))
                        rem (1- rem))))
            (while (and (> rem 0) (> r 0))
              (setq r (1- r))
              (let* ((pos (aref starts r))
                     (ov (omnidiff-dual--fold-overlay-at pos))
                     (beg (and ov (overlay-start ov))))
                (when (and beg (< beg pos))
                  (setq r (max 0 (1- (omnidiff-engine-bsearch-upper starts beg))))))
              (setq rem (1- rem))))
          r)))))

(defun omnidiff-dual--viewport-row-bounds (session pane buf starts nr)
  "Return `(REQ-LO REQ-HI PAINT-LO PAINT-HI FULL-P)' row window for PANE."
  (if (or (<= nr 0)
          (null omnidiff-dual-virtualize-threshold)
          (<= nr (max 1 omnidiff-dual-virtualize-threshold)))
      (list 0 (max 0 (1- nr)) 0 (max 0 (1- nr)) t)
    (let* ((w0 (omnidiff-dual--pane-win pane))
           (win (if (and (window-live-p w0) (eq (window-buffer w0) buf))
                    w0
                  (get-buffer-window buf)))
           (wh (max 40 (if (window-live-p win) (window-body-height win) 50)))
           (pt (if (window-live-p win)
                   (window-point win)
                 (with-current-buffer buf (point))))
           (ws (if (window-live-p win) (window-start win) pt))
           (ws-r (omnidiff-dual--clamp
                  (1- (omnidiff-engine-bsearch-upper starts ws)) 0 (1- nr)))
           (pt-r (omnidiff-dual--clamp
                  (1- (omnidiff-engine-bsearch-upper starts pt)) 0 (1- nr)))
           (folds (omnidiff-dual--session-fold-unchanged session))
           (req-lo (min ws-r (omnidiff-dual--step-visible-rows
                              buf starts nr pt-r (- (/ wh 2)) folds)))
           (req-hi (max (omnidiff-dual--step-visible-rows buf starts nr ws-r wh folds)
                        (omnidiff-dual--step-visible-rows buf starts nr pt-r wh folds)))
           (plo (omnidiff-dual--step-visible-rows buf starts nr req-lo (- wh) folds))
           (phi (omnidiff-dual--step-visible-rows buf starts nr req-hi wh folds)))
      (list req-lo req-hi plo phi (and (= plo 0) (= phi (1- nr)))))))

(defun omnidiff-dual--apply-side-overlays (session side &optional force)
  "Synchronize pooled semantic token and gutter overlays on SIDE for SESSION."
  (let* ((pane (omnidiff-dual--pane session side))
         (buf (omnidiff-dual--pane-buf pane))
         (starts (omnidiff-dual--pane-line-starts pane)))
    (when (buffer-live-p buf)
      (omnidiff-dual--ensure-fringe-bitmaps)
      (let* ((js (omnidiff-dual--side-json session side))
             (nr (if starts (length starts) 0))
             (frev (omnidiff-dual--session-fold-rev session))
             (gmode (omnidiff-dual--gutter-mode session side))
             (cur (omnidiff-dual--pane-ov-range pane))
             (hit-meta (and (not force) cur
                            (eql (nth 2 cur) frev)
                            (eq (nth 3 cur) gmode))))
        (unless (and hit-meta (eq (car cur) 'full))
          (pcase-let ((`(,rlo ,rhi ,plo ,phi ,full-p)
                       (omnidiff-dual--viewport-row-bounds session pane buf starts nr)))
            (unless (and hit-meta (integerp (car cur))
                         (<= (car cur) rlo) (<= rhi (nth 1 cur)))
              (let* ((pool (omnidiff-dual--ensure-pane-pool pane))
                     (tcell (car pool))
                     (fcell (cdr pool))
                     (span (if (> nr 0) (1+ (- phi plo)) 0))
                     (rops (and gmode (> span 0) (make-vector span nil))))
                (omnidiff-dual--pool-begin tcell)
                (omnidiff-dual--pool-begin fcell)
                (with-current-buffer buf
                  (save-restriction
                    (widen)
                    (let ((pmin (point-min))
                          (pmax (point-max))
                          (mb enable-multibyte-characters))
                      (when (and js (omnidiff-json-side-hunks js) (> nr 0))
                        (pcase-let* ((`(,vec . ,pm) (omnidiff-engine--side-index js))
                                     (nh (length vec))
                                     (k (omnidiff-engine-bsearch-lower pm plo)))
                          (while (and (< k nh)
                                      (<= (omnidiff-json-range-start-row
                                           (omnidiff-json-hunk-range (aref vec k)))
                                          phi))
                            (omnidiff-dual--paint-hunk-tokens
                             buf starts nr pmin pmax mb
                             (aref vec k) plo phi tcell rops)
                            (setq k (1+ k)))))
                      (omnidiff-dual--apply-gutter-overlays
                       gmode buf starts pmin pmax plo rops fcell))))
                (omnidiff-dual--pool-end tcell)
                (omnidiff-dual--pool-end fcell)
                (setf (omnidiff-dual--pane-ov-range pane)
                      (list (if full-p 'full plo) phi frev gmode))))))))))

(defun omnidiff-dual--sync-viewport-overlays (session &optional force)
  "Ensure both panes of SESSION have pooled overlays covering their viewports."
  (omnidiff-dual--apply-side-overlays session 'before force)
  (omnidiff-dual--apply-side-overlays session 'after force))

(defun omnidiff-dual--fold-overlay-at (pos)
  "Return the fold overlay covering POS in the current buffer, or nil."
  (cl-flet ((fold-p (ov)
              (and (overlay-get ov 'omnidiff-dual-ov)
                   (eq (overlay-get ov 'omnidiff-dual-kind) 'fold))))
    (or (cl-find-if #'fold-p (overlays-at pos))
        (when (> pos (point-min))
          (cl-find-if (lambda (ov) (and (fold-p ov) (= (overlay-end ov) pos)))
                      (overlays-at (1- pos)))))))

(defun omnidiff-dual--delete-fold-overlay (ov)
  "Delete fold overlay OV and its paired newline banner overlay."
  (when (overlayp ov)
    (let ((buf (overlay-buffer ov))
          (nl (overlay-get ov 'omnidiff-dual-fold-nl-ov)))
      (when (overlayp nl) (delete-overlay nl))
      (delete-overlay ov)
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when-let* ((s (omnidiff-dual-active-session)))
            (cl-incf (omnidiff-dual--session-fold-rev s))
            (omnidiff-dual--schedule-link-map-update s 0)))))))

(defun omnidiff-dual--expand-fold-at (pos)
  "Expand any fold overlay covering POS in the current buffer."
  (when-let* ((ov (omnidiff-dual--fold-overlay-at pos)))
    (omnidiff-dual--delete-fold-overlay ov)
    t))

(defun omnidiff-dual--mouse-expand-fold (event)
  "Expand fold banner clicked by EVENT."
  (interactive "e")
  (let* ((st (event-start event))
         (w (posn-window st))
         (pos (posn-point st)))
    (when (and (window-live-p w) (integerp pos))
      (select-window w)
      (with-current-buffer (window-buffer w)
        (goto-char pos)
        (when (omnidiff-dual--expand-fold-at pos)
          (message "Expanded fold"))))))

(defconst omnidiff-dual--fold-map
  (omnidiff-dual--make-keymap '(([mouse-1] . omnidiff-dual--mouse-expand-fold)))
  "Keymap making fold banners clickable to expand.")

(defun omnidiff-dual--compute-visible-rows (session side hunks n)
  "Return visibility boolean vector of length N for SIDE, or nil if no changes."
  (let* ((other (omnidiff-dual--other-side side))
         (align (omnidiff-dual--session-alignment session))
         (ohunks (when-let* ((oj (omnidiff-dual--side-json session other)))
                   (omnidiff-json-side-hunks oj)))
         (ctx omnidiff-dual-context-lines))
    (when (and (> n 2) (or hunks ohunks))
      (let ((vis (make-vector n nil))
            any)
        (cl-flet ((mark (r0 r1)
                    (setq any t)
                    (cl-loop for i from (max 0 (- r0 ctx)) to (min (1- n) (+ r1 ctx))
                             do (aset vis i t))))
          (dolist (h hunks)
            (when-let* ((r (omnidiff-json-hunk-range h))
                        (lr (omnidiff-engine-range-last-row r n)))
              (mark (omnidiff-json-range-start-row r) lr)))
          (when (and align ohunks)
            (let ((on (max 1 (omnidiff-dual--pane-line-count
                              (omnidiff-dual--pane session other)))))
              (dolist (h ohunks)
                (when-let* ((r (omnidiff-json-hunk-range h))
                            (lr (omnidiff-engine-range-last-row r on)))
                  (let ((m0 (omnidiff-engine-map-row
                             align other (omnidiff-json-range-start-row r)))
                        (m1 (omnidiff-engine-map-row align other lr)))
                    (mark (min m0 m1) (max m0 m1))))))))
        (when any vis)))))

(defun omnidiff-dual--fold-breadcrumb (hunks r1 ctx n starts slen pmax)
  "Find enclosing scope declaration string for folded run ending at R1."
  (cl-loop for h in hunks
           while (<= (omnidiff-json-range-start-row (omnidiff-json-hunk-range h))
                     (+ r1 ctx 1))
           for ref = (omnidiff-json-hunk-reference-line h)
           when (and (integerp ref) (>= ref 0) (<= ref r1) (< ref n))
           for txt = (string-trim
                      (buffer-substring-no-properties
                       (aref starts ref)
                       (if (< (1+ ref) slen) (1- (aref starts (1+ ref))) pmax)))
           unless (string-empty-p txt)
           return (if (> (length txt) 64) (concat (substring txt 0 61) "...") txt)))

(defun omnidiff-dual--install-fold-run (buf starts slen pmax r0 r1 decl)
  "Create fold and trailing-newline banner overlays in BUF for rows R0..R1."
  (let* ((cnt (1+ (- r1 r0)))
         (beg (aref starts r0))
         (end (if (< (1+ r1) slen) (aref starts (1+ r1)) pmax))
         (fend (if (and (> end beg) (eq (char-before end) ?\n)) (1- end) end))
         (banner (propertize
                  (format "  ··· %d unchanged lines ···%s"
                          cnt (if decl (format "  @ %s" decl) ""))
                  'face 'omnidiff-dual-fold-banner
                  'mouse-face 'highlight
                  'help-echo "Click or press RET to expand unchanged lines"
                  'keymap omnidiff-dual--fold-map))
         (ov (omnidiff-dual--make-overlay
              buf beg fend 'fold 40
              'invisible 'omnidiff-dual-fold
              'isearch-open-invisible #'omnidiff-dual--delete-fold-overlay
              'before-string banner)))
    (when (< fend end)
      (overlay-put ov 'omnidiff-dual-fold-nl-ov
                   (omnidiff-dual--make-overlay
                    buf fend end 'fold-nl 40 'face 'omnidiff-dual-fold-banner)))))

(defun omnidiff-dual--apply-side-folds (session side &optional skip-clear)
  "Apply or clear unchanged-run fold overlays on SIDE for SESSION."
  (let* ((pane (omnidiff-dual--pane session side))
         (buf (omnidiff-dual--pane-buf pane))
         (starts (omnidiff-dual--pane-line-starts pane))
         (tick (omnidiff-dual--pane-lines-tick pane)))
    (when (buffer-live-p buf)
      (unless skip-clear (omnidiff-dual--clear-overlays buf '(fold fold-nl)))
      (with-current-buffer buf
        (if (not (omnidiff-dual--session-fold-unchanged session))
            (when (listp buffer-invisibility-spec)
              (remove-from-invisibility-spec 'omnidiff-dual-fold))
          (when-let* ((_ (omnidiff-dual--starts-ok-p buf starts tick))
                      (n (omnidiff-dual--logical-line-count buf starts))
                      (js (omnidiff-dual--side-json session side)))
            (let* ((hunks (omnidiff-json-side-hunks js))
                   (vis (omnidiff-dual--compute-visible-rows session side hunks n)))
              (when vis
                (when (listp buffer-invisibility-spec)
                  (add-to-invisibility-spec 'omnidiff-dual-fold))
                (save-restriction
                  (widen)
                  (let ((row 0)
                        (slen (length starts))
                        (pmax (point-max))
                        (ctx omnidiff-dual-context-lines)
                        (cur hunks))
                    (while (< row n)
                      (if (aref vis row)
                          (setq row (1+ row))
                        (let ((r0 row))
                          (while (and (< row n) (not (aref vis row)))
                            (setq row (1+ row)))
                          (let ((r1 (1- row)))
                            (when (>= (1+ (- r1 r0)) 2)
                              (while (and cur
                                          (<= (omnidiff-json-range-start-row
                                               (omnidiff-json-hunk-range (car cur)))
                                              r1))
                                (setq cur (cdr cur)))
                              (omnidiff-dual--install-fold-run
                               buf starts slen pmax r0 r1
                               (omnidiff-dual--fold-breadcrumb
                                cur r1 ctx n starts slen pmax)))))))))))))))))

(defun omnidiff-dual--apply-folds (session &optional skip-clear)
  "Apply unchanged-run folds across both panes of SESSION."
  (dolist (side '(before after))
    (omnidiff-dual--apply-side-folds session side skip-clear)))

(defun omnidiff-dual--minimap-click (event)
  "Jump proportionally within the pane when clicking the header-line minimap."
  (interactive "e")
  (let* ((st (event-start event))
         (win (posn-window st))
         (buf (and (window-live-p win) (window-buffer win))))
    (when (buffer-live-p buf)
      (select-window win)
      (with-current-buffer buf
        (when-let* ((s (omnidiff-dual-active-session))
                    (side omnidiff-dual--side))
          (let* ((pane (omnidiff-dual--pane s side))
                 (starts (omnidiff-dual--pane-line-starts pane))
                 (tick (omnidiff-dual--pane-lines-tick pane))
                 (tot (max 1 (omnidiff-dual--logical-line-count buf starts)))
                 (xy (posn-object-x-y st))
                 (wh (posn-object-width-height st))
                 (ps (posn-string st))
                 (frac (cond
                        ((and (consp xy) (consp wh) (numberp (car xy))
                              (numberp (car wh)) (> (car wh) 0))
                         (/ (float (car xy)) (float (car wh))))
                        ((and (consp ps) (integerp (cdr ps)) (stringp (car ps))
                              (> (length (car ps)) 0))
                         (/ (float (cdr ps)) (float (length (car ps)))))
                        (t 0.5)))
                 (target-row (omnidiff-dual--clamp
                              (round (* (omnidiff-dual--clamp frac 0.0 1.0) (1- tot)))
                              0 (1- tot)))
                 (pos (omnidiff-dual--row-byte-col-to-point buf starts target-row 0 tick)))
            (setf (omnidiff-dual--session-active-side s) side)
            (omnidiff-dual--expand-fold-at pos)
            (goto-char pos)
            (ignore-errors (recenter))
            (omnidiff-dual--sync-focus-and-counterpart s nil t)))))))

(defconst omnidiff-dual--minimap-map
  (omnidiff-dual--make-keymap
   '(([header-line mouse-1] . omnidiff-dual--minimap-click)
     ([mouse-1] . omnidiff-dual--minimap-click)))
  "Keymap making the dual header-line minimap clickable to scrub/jump.")

(defun omnidiff-dual--build-minimap-cache (bh ah tot rev)
  "Build cached GUI SVG rect markup and TTY bucket vector for BH and AH."
  (let ((colors (omnidiff-theme-semantic-colors))
        (gb (make-vector 50 nil))
        (tb (make-vector 16 nil))
        (all-hunks (append bh ah))
        rects)
    (dolist (vec (list gb tb))
      (let ((nb (length vec)))
        (dolist (h all-hunks)
          (let* ((op (omnidiff-json-hunk-operation h))
                 (prio (omnidiff-theme-op-priority op))
                 (rng (omnidiff-json-hunk-range h))
                 (sr (omnidiff-json-range-start-row rng))
                 (lr (or (omnidiff-engine-range-last-row rng tot) sr))
                 (b0 (omnidiff-dual--clamp (/ (* sr nb) tot) 0 (1- nb)))
                 (b1 (omnidiff-dual--clamp (/ (* lr nb) tot) b0 (1- nb))))
            (cl-loop for bi from b0 to b1
                     for cell = (aref vec bi) do
                     (aset vec bi
                           (if (null cell)
                               (cons op 1)
                             (cons (if (> prio (omnidiff-theme-op-priority (car cell)))
                                       op
                                     (car cell))
                                   (1+ (cdr cell))))))))))
    (dotimes (i 50)
      (when-let* ((cell (aref gb i))
                  (fill (plist-get colors (or (nth 2 (assq (car cell) omnidiff-linkmap--op-meta))
                                              :accent))))
        (push (format "<rect x=\"%d\" y=\"1.5\" width=\"2\" height=\"7\" rx=\"0.5\" fill=\"%s\"/>"
                      (+ 2 (* i 2)) fill)
              rects)))
    (list :rev rev :total tot :b-hunks bh :a-hunks ah :colors colors
          :gui-rects (apply #'concat (nreverse rects))
          :tty-buckets tb :last-gui-p nil :last-cursor-bucket nil :rendered nil)))

(defun omnidiff-dual--minimap-cursor-row (session)
  "Return active 0-based cursor row for SESSION's minimap indicator."
  (let* ((active-side (omnidiff-dual--session-active-side session))
         (pane (omnidiff-dual--pane session active-side))
         (buf (omnidiff-dual--pane-buf pane)))
    (if (not (buffer-live-p buf))
        0
      (let* ((pt (with-current-buffer buf (point)))
             (focus (omnidiff-dual--session-focus session))
             (sc (omnidiff-dual--focus-sync-cache focus))
             (lcs (omnidiff-dual--focus-last-cursor-state focus))
             (cr (and sc (plist-get sc :row))))
        (if (and (integerp cr) (eq (car-safe lcs) active-side) (eql (cdr-safe lcs) pt))
            cr
          (car (omnidiff-dual--point-to-row-byte-col
                buf (omnidiff-dual--pane-line-starts pane)
                pt (omnidiff-dual--pane-lines-tick pane))))))))

(defun omnidiff-dual--format-minimap-tty (tty-buckets bkt)
  "Render 16-cell TTY minimap string from TTY-BUCKETS with cursor at BKT."
  (apply #'concat
         (cl-loop for i below 16
                  for cell = (aref tty-buckets i)
                  for bf = (if cell
                               (or (nth 1 (assq (car cell) omnidiff-linkmap--op-meta))
                                   'omnidiff-dual-gutter-update)
                             'omnidiff-dual-header-meta)
                  collect (propertize
                           (cond ((null cell) "·")
                                 ((>= (cdr cell) 2) "█")
                                 (t "▄"))
                           'face (if (= i bkt) (list :inherit bf :underline t) bf)))))

(defun omnidiff-dual--render-minimap (session)
  "Render cached SVG or TTY change-distribution minimap string for SESSION."
  (when (omnidiff-dual--session-show-minimap session)
    (let* ((jd (omnidiff-dual--session-json-diff session))
           (bh (and jd (omnidiff-json-side-hunks (omnidiff-json-diff-before jd))))
           (ah (and jd (omnidiff-json-side-hunks (omnidiff-json-diff-after jd))))
           (tot (max 1
                     (omnidiff-dual--pane-line-count (omnidiff-dual--session-before-pane session))
                     (omnidiff-dual--pane-line-count (omnidiff-dual--session-after-pane session))))
           (rev (omnidiff-theme-revision))
           (mc (omnidiff-dual--session-minimap-cache session))
           (cache (if (and mc (eql (plist-get mc :rev) rev) (eql (plist-get mc :total) tot)
                           (eq (plist-get mc :b-hunks) bh) (eq (plist-get mc :a-hunks) ah))
                      mc
                    (setf (omnidiff-dual--session-minimap-cache session)
                          (omnidiff-dual--build-minimap-cache bh ah tot rev))))
           (gui-p (and (display-graphic-p) (image-type-available-p 'svg)))
           (nb (if gui-p 50 16))
           (bkt (omnidiff-dual--clamp
                 (/ (* (omnidiff-dual--minimap-cursor-row session) nb) tot) 0 (1- nb))))
      (if (and (plist-get cache :rendered)
               (eq (plist-get cache :last-gui-p) gui-p)
               (eql (plist-get cache :last-cursor-bucket) bkt))
          (plist-get cache :rendered)
        (let* ((colors (plist-get cache :colors))
               (ren (propertize
                     (if gui-p " " (omnidiff-dual--format-minimap-tty
                                    (plist-get cache :tty-buckets) bkt))
                     'mouse-face 'highlight
                     'help-echo "Click minimap to jump to position in file"
                     'keymap omnidiff-dual--minimap-map)))
          (when gui-p
            (let ((svg (format
                        (concat "<svg xmlns=\"http://www.w3.org/2000/svg\" "
                                "width=\"104\" height=\"10\" viewBox=\"0 0 104 10\">"
                                "<rect x=\"0.5\" y=\"0.5\" width=\"103\" height=\"9\" "
                                "rx=\"3\" ry=\"3\" fill=\"%s\" stroke=\"%s\" stroke-width=\"1\"/>"
                                "%s<rect x=\"%d\" y=\"0.5\" width=\"3\" height=\"9\" "
                                "rx=\"1\" fill=\"%s\" fill-opacity=\"0.9\"/></svg>")
                        (or (plist-get colors :bg-chrome) "#262636")
                        (or (plist-get colors :border) "#4d4e5b")
                        (plist-get cache :gui-rects)
                        (+ 1 (* bkt 2))
                        (or (plist-get colors :accent) "#61afef"))))
              (add-text-properties
               0 1 (list 'face 'omnidiff-dual-header-meta
                         'display (create-image svg 'svg t :ascent 'center))
               ren)))
          (plist-put cache :last-gui-p gui-p)
          (plist-put cache :last-cursor-bucket bkt)
          (plist-put cache :rendered ren)
          ren)))))

(defun omnidiff-dual--range-inline-span (session side range)
  "Return `(BEG . END)' char bounds in SIDE buffer for single-line RANGE, or nil."
  (when range
    (let* ((pane (omnidiff-dual--pane session side))
           (starts (omnidiff-dual--pane-line-starts pane))
           (row (omnidiff-json-range-start-row range)))
      (when-let* ((_ (= row (omnidiff-json-range-end-row range)))
                  (_ (and starts (< row (length starts))))
                  (line (omnidiff-dual-pane-line-string pane row))
                  (_ (<= (omnidiff-json-range-end-col range) (string-bytes line)))
                  (sp (omnidiff-engine-range-row-char-span range row line t)))
        (cons (+ (aref starts row) (car sp)) (+ (aref starts row) (cdr sp)))))))

(defun omnidiff-dual--range-arg-index (session side range)
  "Return 1-based call argument index for single-line RANGE on SIDE, or nil."
  (when-let* ((sp (omnidiff-dual--range-inline-span session side range))
              (buf (omnidiff-dual--side-buf session side))
              (_ (buffer-live-p buf)))
    (with-current-buffer buf
      (save-restriction
        (widen)
        (ignore-errors (omnidiff-syntax-argument-index (car sp) (cdr sp)))))))

(defun omnidiff-dual--range-short-text (session side range max-chars)
  "Extract single-line trimmed snippet for RANGE on SIDE up to MAX-CHARS."
  (when-let* ((row (and range (omnidiff-json-range-start-row range)))
              (_ (= row (omnidiff-json-range-end-row range)))
              (line (omnidiff-dual-pane-line-string (omnidiff-dual--pane session side) row))
              (sp (omnidiff-engine-range-row-char-span range row line t)))
    (let ((s (string-trim (substring line (car sp) (cdr sp)))))
      (unless (string-empty-p s)
        (if (> (length s) max-chars)
            (concat (substring s 0 (max 1 (1- max-chars))) "…")
          s)))))

(defun omnidiff-dual--hud-summary (session)
  "Build O(1) persistent semantic HUD capsule string for SESSION, or nil."
  (let* ((focus (omnidiff-dual--session-focus session))
         (pstate (omnidiff-dual--focus-phantom-state focus))
         (sc (omnidiff-dual--focus-sync-cache focus))
         (arng (plist-get sc :active-range)))
    (cond
     (pstate
      (pcase-let* ((`(,st ,pside ,_r ,_exp ,_end ,inl) pstate)
                   (other (omnidiff-dual--other-side pside))
                   (rng (omnidiff-change-stop-range st))
                   (r0 (omnidiff-json-range-start-row rng))
                   (r1 (or (omnidiff-engine-range-last-row rng) r0))
                   (del-p (eq other 'before)))
        (if inl
            (format "%s%s %s L%d" (if del-p "−" "+")
                    (omnidiff-change-stop-operation st)
                    (upcase (symbol-name other)) (1+ r0))
          (format "%s%dL (%s L%s)" (if del-p "−" "+") (1+ (- r1 r0))
                  (upcase (symbol-name other))
                  (if (= r0 r1) (number-to-string (1+ r0))
                    (format "%d–%d" (1+ r0) (1+ r1)))))))
     (arng
      (let* ((side (or (plist-get sc :side) (omnidiff-dual--session-active-side session)))
             (row (or (plist-get sc :row) (omnidiff-json-range-start-row arng)))
             (crng (plist-get sc :cross-range))
             (clause (plist-get sc :clause-ranges))
             (ntok (1+ (length clause)))
             (hk (omnidiff-engine-hunk-at
                  (omnidiff-dual--side-json session side)
                  row (omnidiff-json-range-start-col arng))))
        (when hk
          (let* ((op (omnidiff-json-hunk-operation hk))
                 (b-rng (if (eq side 'before) arng crng))
                 (a-rng (if (eq side 'after) arng crng))
                 (det
                  (cond
                   ((eq op 'move)
                    (let* ((af (and b-rng (omnidiff-dual--range-arg-index session 'before b-rng)))
                           (at (and af a-rng (omnidiff-dual--range-arg-index session 'after a-rng)))
                           (mr (omnidiff-engine-map-row
                                (omnidiff-dual--session-alignment session) side row))
                           (tr (and crng (omnidiff-json-range-start-row crng))))
                      (string-join
                       (delq nil
                             (list (when (and af at (/= af at)) (format "arg %d→%d" af at))
                                   (when (and tr (/= tr mr)) (format "→L%d" (1+ tr)))))
                       " ")))
                   ((and (eq op 'update) b-rng a-rng)
                    (let ((ot (omnidiff-dual--range-short-text session 'before b-rng 11))
                          (nt (omnidiff-dual--range-short-text session 'after a-rng 11)))
                      (when (and ot nt (not (equal ot nt)))
                        (format "%s→%s" ot nt))))
                   ((and (memq op '(insert delete)) (= ntok 2) clause)
                    (let* ((s1 (omnidiff-dual--range-inline-span session side arng))
                           (s2 (omnidiff-dual--range-inline-span session side (car clause)))
                           (lo (if (and s1 s2 (< (car s2) (car s1))) s2 s1))
                           (hi (if (eq lo s2) s1 s2))
                           (buf (omnidiff-dual--side-buf session side)))
                      (when (and lo hi (buffer-live-p buf)
                                 (with-current-buffer buf
                                   (save-restriction
                                     (widen)
                                     (ignore-errors
                                       (omnidiff-syntax-wrapper-p
                                        (car lo) (cdr lo) (car hi) (cdr hi))))))
                        "outer call"))))))
            (string-join
             (delq nil (list (symbol-name op)
                             (and det (not (string-empty-p det)) det)
                             (when (> ntok 1) (format "%dtok" ntok))))
             " · "))))))))

(defun omnidiff-dual--header-before-parts (jd win-w single-p sum mm cnt)
  "Build `(PARTS . EXTRA-COLS)' for the BEFORE pane header line."
  (let* ((hm 'omnidiff-dual-header-meta)
         (hb 'omnidiff-dual-header-badge)
         (sp (propertize "  " 'face hm))
         (sep (propertize " · " 'face hm))
         (lang (and jd (or (omnidiff-json-side-language (omnidiff-json-diff-before jd))
                           (omnidiff-json-side-language (omnidiff-json-diff-after jd)))))
         parts
         (cols 10))
    (cl-flet ((am (p s)
                (push p parts) (push (propertize s 'face hm) parts)
                (cl-incf cols (+ (string-width p) (string-width s))))
              (ab (p s)
                (let ((b (concat " " s " ")))
                  (push p parts) (push (propertize b 'face hb) parts)
                  (cl-incf cols (+ (string-width p) (string-width b))))))
      (when (and lang (>= win-w 62)) (am sep lang))
      (when sum (ab sp sum))
      (when mm
        (push sp parts)
        (push mm parts)
        (cl-incf cols (+ 2 (if (display-graphic-p) 15 16))))
      (am sp cnt)
      (when single-p (am sep "single (o:flip)")))
    (cons (nreverse parts) cols)))

(defun omnidiff-dual--header-after-parts (session nav rev-p prog win-w single-p sum mm cnt hud)
  "Build `(PARTS . EXTRA-COLS)' for the AFTER pane header line."
  (let* ((hm 'omnidiff-dual-header-meta)
         (hb 'omnidiff-dual-header-badge)
         (sp (propertize "  " 'face hm))
         (sep (propertize " · " 'face hm))
         (sp1 (propertize " " 'face hm))
         (editing-p (omnidiff-dual--session-editing-p session))
         (editable-p (omnidiff-dual--session-editable-after-p session))
         (fi (plist-get nav :file-index))
         (ft (plist-get nav :file-total))
         (rc (or (car-safe prog) 0))
         (rt (or (cdr-safe prog) 0))
         (fstr (string-join
                (delq nil (list (when (and (integerp fi) (integerp ft) (> ft 0))
                                  (format "file %d/%d" fi ft))
                                (when (and (> rc 0) (> rt 0))
                                  (format "reviewed %d/%d" rc rt))))
                " · "))
         (pp (string-join
              (delq nil (list (symbol-name (or (omnidiff-dual--session-preset session) 'default))
                              (when (omnidiff-dual--session-whole-updates session) "+whole")
                              (when (omnidiff-dual--session-whole-words session) "+words")
                              (when (omnidiff-dual--session-paint-reindent-moves session)
                                "+reindent")))
              " "))
         parts
         (cols 10))
    (cl-flet ((am (p s)
                (push p parts) (push (propertize s 'face hm) parts)
                (cl-incf cols (+ (string-width p) (string-width s))))
              (ab (p s)
                (let ((b (concat " " s " ")))
                  (push p parts) (push (propertize b 'face hb) parts)
                  (cl-incf cols (+ (string-width p) (string-width b))))))
      (when rev-p (ab sp1 "✓"))
      (when editing-p (ab sp1 "EDIT"))
      (when (and hud (>= win-w 54)) (ab sp hud))
      (when (and sum single-p) (ab sp sum))
      (ab sp pp)
      (unless (string-empty-p fstr) (am sp fstr))
      (when (and mm single-p)
        (push sp parts)
        (push mm parts)
        (cl-incf cols (+ 2 (if (display-graphic-p) 15 16))))
      (when single-p (am sep (concat cnt " · o:flip")))
      (when (>= win-w 72)
        (am sp (cond (editing-p "M-n/p C-c r C-c C-c:review C-c ?")
                     (editable-p "n/p i:inspect RET r/u e ? q")
                     (t "n/p i:inspect RET z ? q")))))
    (cons (nreverse parts) cols)))

(defun omnidiff-dual--header-line ()
  "Build cached dynamic `header-line-format' string for the current dual pane."
  (when-let* ((session (omnidiff-dual-active-session))
              (side omnidiff-dual--side))
    (let* ((pane (omnidiff-dual--pane session side))
           (bp (eq side 'before))
           (win (get-buffer-window (current-buffer)))
           (win-w (if (window-live-p win) (window-body-width win) 80))
           (single-p (eq (omnidiff-dual--effective-layout session) 'single))
           (act-p (or single-p (eq side (omnidiff-dual--session-active-side session))))
           (jd (omnidiff-dual--session-json-diff session))
           (tstops (length (omnidiff-dual--session-stops session)))
           (sidx (omnidiff-dual--session-stop-index session))
           (raw-lbl (or (omnidiff-dual--pane-label pane)
                        (omnidiff-dual--session-display-path session)
                        (if bp "before" "after")))
           (other-lbl (omnidiff-dual--pane-label
                       (omnidiff-dual--pane session (omnidiff-dual--other-side side))))
           (eff-lbl (if (and bp (not single-p) (stringp other-lbl) (equal raw-lbl other-lbl))
                        "Baseline"
                      raw-lbl))
           (mm (when (or bp single-p) (omnidiff-dual--render-minimap session)))
           (mb (and mm (plist-get (omnidiff-dual--session-minimap-cache session)
                                  :last-cursor-bucket)))
           (hud (unless bp (omnidiff-dual--hud-summary session)))
           (nav (unless bp (omnidiff-dual--session-nav-callbacks session)))
           (rev-p (when-let* ((fn (plist-get nav :reviewed-p)))
                    (and (functionp fn) (ignore-errors (funcall fn)) t)))
           (prog (when-let* ((fn (plist-get nav :review-progress)))
                   (when (functionp fn) (ignore-errors (funcall fn)))))
           (key (nconc (list win-w (omnidiff-theme-revision) (display-graphic-p)
                             single-p act-p jd tstops sidx eff-lbl mb)
                       (unless bp
                         (list (omnidiff-dual--session-editing-p session)
                               (omnidiff-dual--session-editable-after-p session)
                               (omnidiff-dual--session-preset session)
                               (omnidiff-dual--session-whole-updates session)
                               (omnidiff-dual--session-whole-words session)
                               (omnidiff-dual--session-paint-reindent-moves session)
                               (plist-get nav :file-index) (plist-get nav :file-total)
                               rev-p prog hud))))
           (hc (omnidiff-dual--pane-header-cache pane)))
      (if (and hc (eq (cadr hc) mm) (equal (car hc) key))
          (nth 2 hc)
        (let* ((pf (if bp
                       (if act-p 'omnidiff-dual-header-before
                         'omnidiff-dual-header-before-inactive)
                     (if act-p 'omnidiff-dual-header-after
                       'omnidiff-dual-header-after-inactive)))
               (sum (and jd (omnidiff-engine-summary-label (omnidiff-json-diff-summary jd))))
               (cnt (if (> tstops 0)
                        (format "change %d/%d" (omnidiff-dual--clamp sidx 1 tstops) tstops)
                      "no changes"))
               (pc (if bp
                       (omnidiff-dual--header-before-parts jd win-w single-p sum mm cnt)
                     (omnidiff-dual--header-after-parts
                      session nav rev-p prog win-w single-p sum mm cnt hud)))
               (lbl (omnidiff-engine-truncate-path eff-lbl (max 14 (- win-w (cdr pc) 2))))
               (fmt (apply #'concat
                           (propertize (if bp " BEFORE " " AFTER  ") 'face pf)
                           (propertize (concat " " lbl)
                                       'face (if act-p 'omnidiff-dual-header-file
                                               'omnidiff-dual-header-meta))
                           (car pc))))
          (setf (omnidiff-dual--pane-header-cache pane) (list key mm fmt))
          fmt)))))

(defun omnidiff-dual--refresh-headers (session)
  "Invalidate cached header lines and trigger mode-line refresh on SESSION."
  (dolist (side '(before after))
    (let* ((pane (omnidiff-dual--pane session side))
           (buf (omnidiff-dual--pane-buf pane)))
      (setf (omnidiff-dual--pane-header-cache pane) nil)
      (when (buffer-live-p buf)
        (with-current-buffer buf (force-mode-line-update))))))

(defun omnidiff-dual--clear-right-lineno (session &optional buf)
  "Clear outer right-margin line-number overlays on SESSION's AFTER pane."
  (let* ((ap (omnidiff-dual--session-after-pane session))
         (rc (omnidiff-dual--pane-right-lineno-cache ap)))
    (setf (omnidiff-dual--pane-right-lineno-cache ap)
          (omnidiff-linkmap-clear-right-lineno rc (or buf (omnidiff-dual--pane-buf ap))))))

(defun omnidiff-dual--on-theme-apply ()
  "Invalidate cached minimap, right line numbers, and link-map SVG on theme change."
  (dolist (s omnidiff-dual--sessions)
    (omnidiff-dual--clear-right-lineno s (omnidiff-dual-session-after-buf s))
    (let ((lm (omnidiff-dual--session-linkmap s)))
      (setf (omnidiff-dual--session-minimap-cache s) nil
            (omnidiff-linkmap--state-viewport-key lm) nil
            (omnidiff-linkmap--state-base-cache lm) nil)
      (when-let* ((bb (omnidiff-linkmap--state-bridge-buf lm)))
        (when (buffer-live-p bb)
          (with-current-buffer bb (force-mode-line-update)))))
    (omnidiff-dual--schedule-link-map-update s 0)
    (omnidiff-dual--refresh-headers s)))

(add-hook 'omnidiff-theme-after-apply-hook #'omnidiff-dual--on-theme-apply)

(defun omnidiff-dual-link-map-window-p (window)
  "Return non-nil when WINDOW displays an active Dual link-map bridge."
  (and (window-live-p window)
       (when-let* ((b (window-buffer window))
                   (_ (buffer-live-p b))
                   (s (buffer-local-value 'omnidiff-dual--session b)))
         (and (omnidiff-dual--session-p s)
              (memq s omnidiff-dual--sessions)
              (eq b (omnidiff-dual--session-bridge-buf s))))))

(defun omnidiff-dual--build-link-blocks (session)
  "Build paired `omnidiff-dual--link-block' list for SESSION."
  (let* ((bp (omnidiff-dual--session-before-pane session))
         (ap (omnidiff-dual--session-after-pane session))
         (bj (omnidiff-dual--side-json session 'before))
         (aj (omnidiff-dual--side-json session 'after)))
    (omnidiff-linkmap-build-blocks
     (omnidiff-dual--session-stops session)
     (omnidiff-dual--session-alignment session)
     (and bj (omnidiff-json-side-hunks bj))
     (and aj (omnidiff-json-side-hunks aj))
     (omnidiff-dual--pane-line-count bp)
     (omnidiff-dual--pane-line-count ap)
     (lambda (row) (omnidiff-dual-pane-line-string bp row))
     (lambda (row) (omnidiff-dual-pane-line-string ap row))
     omnidiff-dual-link-map-min-move-bytes)))

(defun omnidiff-dual--prepare-link-map (session)
  "Build missing link blocks for a visible bridge and schedule its redraw."
  (when (omnidiff-dual--link-map-active-p session)
    (when (and (omnidiff-dual--session-stops session)
               (not (omnidiff-dual--session-link-blocks session)))
      (setf (omnidiff-dual--session-link-blocks session)
            (omnidiff-dual--build-link-blocks session)))
    (omnidiff-dual--schedule-link-map-update session 0)))

(defun omnidiff-dual--refresh-link-maps ()
  "Invalidate cached SVG viewport keys and redraw all active Dual link maps."
  (dolist (s omnidiff-dual--sessions)
    (let ((lm (omnidiff-dual--session-linkmap s)))
      (setf (omnidiff-linkmap--state-viewport-key lm) nil
            (omnidiff-linkmap--state-base-cache lm) nil))
    (omnidiff-dual--prepare-link-map s)))

(defun omnidiff-dual--rebuild-link-maps ()
  "Rebuild cached link blocks and redraw all active Dual link maps."
  (dolist (s omnidiff-dual--sessions)
    (let ((lm (omnidiff-dual--session-linkmap s)))
      (setf (omnidiff-linkmap--state-blocks lm) nil
            (omnidiff-linkmap--state-blocks-index lm) nil)))
  (omnidiff-dual--refresh-link-maps))

(defun omnidiff-dual--sync-pane-chrome (session)
  "Synchronize fringes, scroll bars, and line numbers across SESSION's panes."
  (let* ((bp (omnidiff-dual--session-before-pane session))
         (ap (omnidiff-dual--session-after-pane session))
         (bb (omnidiff-dual--pane-buf bp))
         (ab (omnidiff-dual--pane-buf ap))
         (bw (omnidiff-dual--pane-win bp))
         (aw (omnidiff-dual--pane-win ap))
         (act (omnidiff-dual--link-map-active-p session))
         (mode omnidiff-dual-link-map-line-numbers)
         (seamless (and act (memq mode '(outer none))))
         (outer (and act (eq mode 'outer)))
         (none (and act (eq mode 'none))))
    (cl-flet ((set-dln (buf on)
                (when (buffer-live-p buf)
                  (with-current-buffer buf
                    (unless (eq (and (bound-and-true-p display-line-numbers-mode) t)
                                (and on t))
                      (display-line-numbers-mode (if on 1 -1)))))))
      (if (not act)
          (progn
            (let ((tty-g (and (not (display-graphic-p))
                              omnidiff-dual-show-fringe
                              omnidiff-dual-tty-center-gutter))
                  (dual-p (eq (omnidiff-dual--effective-layout session) 'dual)))
              (dolist (w (list bw aw))
                (omnidiff-linkmap-set-win-chrome w nil nil nil nil nil t nil t))
              (when tty-g
                (if dual-p
                    (progn
                      (when (window-live-p bw)
                        (ignore-errors (set-window-margins bw nil 1)))
                      (when (window-live-p aw)
                        (ignore-errors (set-window-margins aw 1 nil))))
                  (dolist (w (list bw aw))
                    (when (window-live-p w)
                      (ignore-errors (set-window-margins w 1 nil)))))))
            (omnidiff-dual--clear-right-lineno session ab)
            (omnidiff-dual--clear-overlays bb 'right-lineno)
            (set-dln bb t)
            (set-dln ab t))
        (omnidiff-linkmap-set-win-chrome bw nil 0 nil nil 0 nil nil t)
        (set-dln bb (not none))
        (when (window-live-p aw)
          (if seamless
              (let ((fr (window-frame aw)))
                (ignore-errors
                  (set-window-fringes
                   aw 0
                   (omnidiff-dual--link-map-outer-right-fringe
                    (frame-parameter fr 'left-fringe)
                    (frame-parameter fr 'right-fringe))
                   outer)))
            (ignore-errors (set-window-fringes aw 0 nil nil)))
          (unless outer (ignore-errors (set-window-margins aw nil nil))))
        (set-dln ab (not seamless))
        (unless outer (omnidiff-dual--clear-right-lineno session ab))))))

(defun omnidiff-dual--link-map-click (event)
  "Jump to the change stop corresponding to the Bezier ribbon clicked by EVENT."
  (interactive "e")
  (let* ((st (event-start event))
         (win (posn-window st))
         (buf (and (window-live-p win) (window-buffer win))))
    (when-let* ((_ (buffer-live-p buf))
                (s (with-current-buffer buf omnidiff-dual--session))
                (_ (memq s omnidiff-dual--sessions))
                (xy (posn-object-x-y st))
                (x (car-safe xy))
                (y (cdr-safe xy))
                (_ (and (numberp x) (numberp y)))
                (lm (omnidiff-dual--session-linkmap s))
                (best-si (omnidiff-linkmap-hit-test
                          (omnidiff-linkmap--state-hitboxes lm)
                          (omnidiff-linkmap--state-width lm)
                          x y))
                (stop (omnidiff-dual--nth-stop s best-si)))
      (omnidiff-dual--goto-stop s stop t))))

(defconst omnidiff-dual--link-map-keymap
  (omnidiff-dual--make-keymap '(([mouse-1] . omnidiff-dual--link-map-click)))
  "Keymap making link-map SVG ribbons clickable.")

(defun omnidiff-dual--teardown-bridge (session)
  "Tear down SESSION's center link-map bridge window, buffer, and caches."
  (omnidiff-linkmap-teardown-state (omnidiff-dual--session-linkmap session)))

(defun omnidiff-dual--measure-pane-geometry (pane bridge-top)
  "Measure visible pixel geometry for PANE relative to BRIDGE-TOP."
  (let ((buf (omnidiff-dual--pane-buf pane))
        (starts (omnidiff-dual--pane-line-starts pane)))
    (omnidiff-linkmap-measure-pane-geom
     buf
     (omnidiff-dual--pane-win pane)
     starts
     (omnidiff-dual--logical-line-count buf starts)
     (and (buffer-live-p buf)
          (let ((s (buffer-local-value 'omnidiff-dual--session buf)))
            (and (omnidiff-dual--session-p s)
                 (omnidiff-dual--session-fold-unchanged s))))
     bridge-top
     #'omnidiff-dual--fold-overlay-at)))

(defun omnidiff-dual--pane-tick-ok-p (pane)
  "Return non-nil when PANE's cached `line-starts' tick is unset or current."
  (let ((tk (omnidiff-dual--pane-lines-tick pane)))
    (or (null tk)
        (omnidiff-dual--starts-ok-p
         (omnidiff-dual--pane-buf pane)
         (omnidiff-dual--pane-line-starts pane)
         tk))))

(defun omnidiff-dual--update-link-map (session &optional force)
  "Redraw SESSION's center SVG link map and outer line numbers if needed."
  (when (and (omnidiff-dual--session-p session)
             (memq session omnidiff-dual--sessions)
             (not (omnidiff-dual--session-tearing-down-p session)))
    (let* ((lm (omnidiff-dual--session-linkmap session))
           (bp (omnidiff-dual--session-before-pane session))
           (ap (omnidiff-dual--session-after-pane session))
           (ab (omnidiff-dual--pane-buf ap))
           (awin (omnidiff-dual--pane-win ap))
           (starts (omnidiff-dual--pane-line-starts ap))
           (tick (omnidiff-dual--pane-lines-tick ap))
           (fold-unchanged (omnidiff-dual--session-fold-unchanged session))
           (fold-rev (omnidiff-dual--session-fold-rev session))
           (active (omnidiff-dual--link-map-active-p session)))
      (if (not (and active (eq omnidiff-dual-link-map-line-numbers 'outer)
                    (buffer-live-p ab) (window-live-p awin)
                    (eq (window-buffer awin) ab)))
          (when (and (buffer-live-p ab) (omnidiff-dual--pane-right-lineno-cache ap))
            (omnidiff-dual--clear-right-lineno session ab))
        (let* ((pmax (with-current-buffer ab (point-max)))
               (ok (omnidiff-dual--starts-ok-p ab starts tick pmax))
               (tot (if ok
                        (omnidiff-dual--logical-line-count ab starts)
                      (with-current-buffer ab (line-number-at-pos pmax t)))))
          (setf (omnidiff-dual--pane-right-lineno-cache ap)
                (omnidiff-linkmap-sync-right-lineno
                 (omnidiff-dual--pane-right-lineno-cache ap)
                 ab awin starts ok tot fold-unchanged fold-rev
                 #'omnidiff-dual--fold-overlay-at))))
      (let ((bwin (omnidiff-linkmap--state-bridge-win lm))
            (bbuf (omnidiff-linkmap--state-bridge-buf lm)))
        (when (and active (omnidiff-dual--dual-visible-p session)
                   (window-live-p bwin) (buffer-live-p bbuf)
                   (eq (window-buffer bwin) bbuf))
          (omnidiff-linkmap-update-bridge
           lm
           (omnidiff-dual--pane-win bp) awin
           (omnidiff-dual--pane-buf bp) ab
           (omnidiff-dual--session-alignment session)
           fold-unchanged fold-rev
           (plist-get (omnidiff-dual--session-sync-cache session) :focus-index)
           omnidiff-dual-link-map-show-moves
           omnidiff-dual--link-map-keymap
           #'omnidiff-dual--measure-pane-geometry
           bp ap
           (omnidiff-dual--pane-tick-ok-p bp)
           (omnidiff-dual--pane-tick-ok-p ap)
           force))))))

(defun omnidiff-dual--schedule-link-map-update (session &optional delay)
  "Schedule a coalesced link-map redraw for SESSION after DELAY seconds."
  (when (and (omnidiff-dual--session-p session)
             (memq session omnidiff-dual--sessions)
             (not (omnidiff-dual--session-tearing-down-p session))
             (omnidiff-dual--link-map-active-p session)
             (null (omnidiff-dual--session-link-map-timer session)))
    (setf (omnidiff-dual--session-link-map-timer session)
          (run-with-timer
           (or delay 0) nil
           (lambda (s)
             (when (omnidiff-dual--session-p s)
               (setf (omnidiff-dual--session-link-map-timer s) nil)
               (omnidiff-dual--update-link-map s)))
           session))))

(defun omnidiff-dual--on-window-event (win &optional _new-start)
  "Schedule a link-map redraw when Dual window WIN scrolls or resizes."
  (when-let* ((_ (window-live-p win))
              (s (with-current-buffer (window-buffer win)
                   (omnidiff-dual-active-session))))
    (unless (omnidiff-dual--session-tearing-down-p s)
      (omnidiff-dual--sync-viewport-overlays s)
      (if (and (eq (omnidiff-dual--session-layout s) 'auto)
               (not (eq (eq (omnidiff-dual--effective-layout s) 'dual)
                        (and (omnidiff-dual--dual-visible-p s) t))))
          (run-with-timer 0 nil
                          (lambda (sess)
                            (when (and (memq sess omnidiff-dual--sessions)
                                       (not (omnidiff-dual--session-tearing-down-p sess)))
                              (omnidiff-dual--apply-layout sess)))
                          s)
        (when (omnidiff-dual--link-map-active-p s)
          (omnidiff-dual--schedule-link-map-update s 0))))))

(defun omnidiff-dual--on-pre-redisplay (win)
  "Detect pixel-scroll changes on WIN before redisplay and schedule redraw."
  (when-let* ((s (omnidiff-dual-active-session))
              (_ (and (window-live-p win)
                      (not (omnidiff-dual--session-tearing-down-p s))
                      (omnidiff-dual--link-map-active-p s)
                      (null (omnidiff-dual--session-link-map-timer s)))))
    (let* ((before-p (eq win (omnidiff-dual--side-win s 'before)))
           (after-p (and (not before-p) (eq win (omnidiff-dual--side-win s 'after)))))
      (when (or before-p after-p)
        (let ((vk (omnidiff-linkmap--state-viewport-key
                   (omnidiff-dual--session-linkmap s))))
          (when (or (not (omnidiff-linkmap--viewport-key-p vk))
                    (not (eql (window-start win)
                              (if before-p
                                  (omnidiff-linkmap--viewport-key-before-start vk)
                                (omnidiff-linkmap--viewport-key-after-start vk))))
                    (not (eql (window-vscroll win t)
                              (if before-p
                                  (omnidiff-linkmap--viewport-key-before-vscroll vk)
                                (omnidiff-linkmap--viewport-key-after-vscroll vk)))))
            (omnidiff-dual--schedule-link-map-update s 0.016)))))))

(defun omnidiff-dual--dual-visible-p (session)
  "Return non-nil when both panes of SESSION are visible."
  (let* ((bp (omnidiff-dual--session-before-pane session))
         (ap (omnidiff-dual--session-after-pane session))
         (bw (omnidiff-dual--pane-win bp))
         (aw (omnidiff-dual--pane-win ap))
         (bb (omnidiff-dual--pane-buf bp))
         (ab (omnidiff-dual--pane-buf ap)))
    (and (window-live-p bw) (window-live-p aw) (not (eq bw aw))
         (buffer-live-p bb) (buffer-live-p ab)
         (eq (window-buffer bw) bb) (eq (window-buffer aw) ab))))

(defun omnidiff-dual--ensure-bridge-buffer (session)
  "Return SESSION's live bridge buffer, creating and styling it if needed."
  (let* ((lm (omnidiff-dual--session-linkmap session))
         (bbuf (omnidiff-linkmap--state-bridge-buf lm)))
    (unless (buffer-live-p bbuf)
      (setq bbuf (generate-new-buffer
                  (format " *omnidiff-linkmap-%d*" (omnidiff-dual--session-id session))))
      (with-current-buffer bbuf
        (setq-local omnidiff-dual--session session))
      (omnidiff-linkmap-setup-bridge-buffer bbuf omnidiff-dual-hide-mode-line)
      (setf (omnidiff-linkmap--state-bridge-buf lm) bbuf))
    bbuf))

(defun omnidiff-dual--subtree-leaves (win)
  "Return list of live leaf windows under internal or leaf window WIN."
  (cond ((not (window-valid-p win)) nil)
        ((window-live-p win) (list win))
        (t (let ((ch (window-child win)) res)
             (while ch
               (setq res (nconc res (omnidiff-dual--subtree-leaves ch))
                     ch (window-next-sibling ch)))
             res))))

(defun omnidiff-dual--on-delete-other-windows (win)
  "Handle `delete-other-windows' (`C-x 1') gracefully on atomic stage WIN."
  (let* ((fr (window-frame win))
         (ar (and (fboundp 'window-atom-root) (window-atom-root win))))
    (cond
     ((and ar (not (eq ar win)) (not (eq ar (frame-root-window fr))))
      (delete-other-windows ar))
     ((memq this-command '(delete-other-windows delete-other-windows-vertically))
      (message "Dual stage already fills frame (q to quit)"))
     (t
      (when (window-valid-p ar)
        (set-window-parameter ar 'window-atom nil)
        (dolist (lw (omnidiff-dual--subtree-leaves ar))
          (set-window-parameter lw 'window-atom nil)
          (when (eq (window-parameter lw 'delete-other-windows)
                    #'omnidiff-dual--on-delete-other-windows)
            (set-window-parameter lw 'delete-other-windows nil))))
      (let ((ignore-window-parameters t))
        (delete-other-windows win))))))

(defun omnidiff-dual--dissolve-stage-atom (session)
  "Clear `window-atom' and soft dedication across SESSION's stage windows."
  (let* ((bw (omnidiff-dual--side-win session 'before))
         (aw (omnidiff-dual--side-win session 'after))
         (mw (omnidiff-dual--session-bridge-win session))
         (ar1 (and (fboundp 'window-atom-root) (window-live-p bw) (window-atom-root bw)))
         (ar2 (and (fboundp 'window-atom-root) (window-live-p aw) (window-atom-root aw))))
    (dolist (root (list ar1 ar2 (and (window-live-p bw) (window-parent bw))
                        (and (window-live-p aw) (window-parent aw))))
      (when (window-valid-p root)
        (set-window-parameter root 'window-atom nil)
        (dolist (lw (omnidiff-dual--subtree-leaves root))
          (set-window-parameter lw 'window-atom nil))))
    (dolist (w (list bw aw mw))
      (when (window-valid-p w)
        (set-window-parameter w 'window-atom nil)
        (when (eq (window-parameter w 'delete-other-windows)
                  #'omnidiff-dual--on-delete-other-windows)
          (set-window-parameter w 'delete-other-windows nil))
        (when (and (window-live-p w) (eq (window-dedicated-p w) 'omnidiff-dual))
          (set-window-dedicated-p w nil))))))

(defun omnidiff-dual--seal-stage-atom (session)
  "Mark SESSION's Dual panes soft-dedicated and seal them as an atomic window."
  (let* ((bw (omnidiff-dual--side-win session 'before))
         (aw (omnidiff-dual--side-win session 'after))
         (mw (omnidiff-dual--session-bridge-win session))
         (stage (delq nil (list (and (window-live-p bw) bw)
                                (and (window-live-p mw) mw)
                                (and (window-live-p aw) aw)))))
    (dolist (w (list bw aw))
      (when (and (window-live-p w) (not (eq (window-dedicated-p w) t)))
        (set-window-dedicated-p w 'omnidiff-dual)))
    (when (and (window-live-p bw) (window-live-p aw) (not (eq bw aw))
               (fboundp 'window-make-atom))
      (let ((p (window-parent bw))
            root)
        (while (and (window-valid-p p) (null root))
          (let ((leaves (omnidiff-dual--subtree-leaves p)))
            (if (cl-every (lambda (lw) (memq lw stage)) leaves)
                (when (and (memq bw leaves) (memq aw leaves))
                  (setq root p))
              (setq p nil)))
          (when (and p (null root)) (setq p (window-parent p))))
        (when (and (window-valid-p root) (window-child root))
          (ignore-errors (window-make-atom root))
          (dolist (w stage)
            (set-window-parameter w 'delete-other-windows
                                  #'omnidiff-dual--on-delete-other-windows)))))))

(defun omnidiff-dual--drop-sibling-pane (anchor bw aw)
  "Delete stale Dual sibling among BW and AW, preserving external windows."
  (dolist (w (list bw aw))
    (when (and (window-live-p w) (not (eq w anchor))
               (not (one-window-p t (window-frame w))))
      (ignore-errors (set-window-dedicated-p w nil))
      (ignore-errors (delete-window w)))))

(defun omnidiff-dual--layout-single (session anchor)
  "Configure ANCHOR to show only SESSION's active side."
  (let* ((bp (omnidiff-dual--session-before-pane session))
         (ap (omnidiff-dual--session-after-pane session))
         (bw (omnidiff-dual--pane-win bp))
         (aw (omnidiff-dual--pane-win ap))
         (side (omnidiff-dual--session-active-side session)))
    (omnidiff-dual--drop-sibling-pane anchor bw aw)
    (set-window-buffer anchor (omnidiff-dual--side-buf session side))
    (setf (omnidiff-dual--pane-win bp) (when (eq side 'before) anchor)
          (omnidiff-dual--pane-win ap) (when (eq side 'after) anchor))))

(defun omnidiff-dual--layout-dual-plain (session anchor)
  "Configure two side-by-side windows for SESSION starting from ANCHOR."
  (let* ((bp (omnidiff-dual--session-before-pane session))
         (ap (omnidiff-dual--session-after-pane session))
         (bb (omnidiff-dual--pane-buf bp))
         (ab (omnidiff-dual--pane-buf ap))
         (bw (omnidiff-dual--pane-win bp))
         (aw (omnidiff-dual--pane-win ap)))
    (if (and (window-live-p bw) (window-live-p aw) (not (eq bw aw)))
        (progn (set-window-buffer bw bb) (set-window-buffer aw ab))
      (select-window anchor)
      (omnidiff-dual--drop-sibling-pane anchor bw aw)
      (set-window-buffer anchor bb)
      (let ((right (let ((window-combination-limit t))
                     (ignore-errors (split-window-right)))))
        (if (window-live-p right)
            (progn
              (set-window-buffer right ab)
              (setf (omnidiff-dual--pane-win bp) anchor
                    (omnidiff-dual--pane-win ap) right))
          (omnidiff-dual--layout-single session anchor))))))

(defun omnidiff-dual--layout-dual-bridge (session anchor)
  "Configure 3-pane layout with center SVG link-map bridge for SESSION."
  (let* ((bp (omnidiff-dual--session-before-pane session))
         (ap (omnidiff-dual--session-after-pane session))
         (bb (omnidiff-dual--pane-buf bp))
         (ab (omnidiff-dual--pane-buf ap))
         (bw (omnidiff-dual--pane-win bp))
         (aw (omnidiff-dual--pane-win ap))
         (lm (omnidiff-dual--session-linkmap session))
         (bwin (omnidiff-linkmap--state-bridge-win lm))
         (bbuf (omnidiff-dual--ensure-bridge-buffer session)))
    (if (and (window-live-p bw) (window-live-p bwin) (window-live-p aw)
             (not (eq bw aw)) (not (eq bw bwin)) (not (eq bwin aw)))
        (progn
          (set-window-buffer bw bb)
          (omnidiff-linkmap-configure-bridge-window bwin bbuf)
          (set-window-buffer aw ab))
      (select-window anchor)
      (omnidiff-dual--drop-sibling-pane anchor bw aw)
      (set-window-buffer anchor bb)
      (let* ((fr (window-frame anchor))
             (cw (max 1 (frame-char-width fr)))
             (plan (omnidiff-dual--link-map-split-plan
                    (window-pixel-width anchor)
                    (max (* 2 cw) omnidiff-dual-link-map-width)
                    (frame-parameter fr 'right-divider-width)
                    (* (max 10 window-min-width) cw)))
             (window-resize-pixelwise t)
             (mid (and plan
                       (let ((window-combination-limit t))
                         (ignore-errors (split-window anchor (car plan) 'right t)))))
             (right (when (window-live-p mid)
                      (omnidiff-linkmap-set-win-chrome mid 0 0 0 0 0 nil 0 nil)
                      (ignore-errors (split-window mid (cdr plan) 'right t)))))
        (if (and (window-live-p mid) (window-live-p right))
            (progn
              (omnidiff-linkmap-configure-bridge-window mid bbuf)
              (set-window-buffer right ab)
              (setf (omnidiff-dual--pane-win bp) anchor
                    (omnidiff-linkmap--state-bridge-win lm) mid
                    (omnidiff-dual--pane-win ap) right))
          (when (window-live-p mid) (ignore-errors (delete-window mid)))
          (omnidiff-dual--teardown-bridge session)
          (omnidiff-dual--layout-dual-plain session anchor))))))

(defun omnidiff-dual--apply-layout (session)
  "Apply single, dual, or 3-pane bridge layout for SESSION."
  (let* ((bp (omnidiff-dual--session-before-pane session))
         (ap (omnidiff-dual--session-after-pane session))
         (bb (omnidiff-dual--pane-buf bp))
         (ab (omnidiff-dual--pane-buf ap))
         (bw (omnidiff-dual--pane-win bp))
         (aw (omnidiff-dual--pane-win ap))
         (eff (omnidiff-dual--effective-layout session))
         (want-br (and (omnidiff-dual--session-show-link-map session)
                       (eq eff 'dual)
                       (omnidiff-dual--link-map-capable-p)))
         (b-ws (when (and (window-live-p bw) (eq (window-buffer bw) bb)) (window-start bw)))
         (a-ws (when (and (window-live-p aw) (eq (window-buffer aw) ab)) (window-start aw)))
         (side (omnidiff-dual--session-active-side session))
         (anchor (cond ((and (eq side 'before) (window-live-p bw)) bw)
                       ((and (eq side 'after) (window-live-p aw)) aw)
                       ((window-live-p bw) bw)
                       ((window-live-p aw) aw)
                       (t (selected-window))))
         (lm (omnidiff-dual--session-linkmap session)))
    (setf (omnidiff-dual--session-sync-cache session) nil
          (omnidiff-linkmap--state-viewport-key lm) nil
          (omnidiff-linkmap--state-base-cache lm) nil)
    (omnidiff-dual--dissolve-stage-atom session)
    (unless want-br (omnidiff-dual--teardown-bridge session))
    (cond
     ((not (eq eff 'dual)) (omnidiff-dual--layout-single session anchor))
     (want-br (omnidiff-dual--layout-dual-bridge session anchor))
     (t (omnidiff-dual--layout-dual-plain session anchor)))
    (dolist (sp (list (list bp bb b-ws) (list ap ab a-ws)))
      (let ((w (omnidiff-dual--pane-win (car sp)))
            (ws (nth 2 sp)))
        (when (and ws (window-live-p w) (eq (window-buffer w) (cadr sp)))
          (set-window-start w ws t))))
    (omnidiff-dual--sync-pane-chrome session)
    (omnidiff-dual--seal-stage-atom session)
    (omnidiff-dual--sync-viewport-overlays session)
    (when-let* ((tw (or (omnidiff-dual--side-win session side) anchor)))
      (when (window-live-p tw) (select-window tw)))
    (omnidiff-dual--prepare-link-map session)))

(defun omnidiff-dual--focus-side (session side)
  "Focus SIDE (`before' or `after') for SESSION, switching pane or buffer."
  (setf (omnidiff-dual--session-active-side session) side)
  (when-let* ((buf (omnidiff-dual--side-buf session side))
              (_ (buffer-live-p buf)))
    (if (eq (omnidiff-dual--effective-layout session) 'dual)
        (let ((w (omnidiff-dual--side-win session side)))
          (if (and (window-live-p w) (eq (window-buffer w) buf))
              (select-window w)
            (omnidiff-dual--apply-layout session)))
      (let* ((bp (omnidiff-dual--session-before-pane session))
             (ap (omnidiff-dual--session-after-pane session))
             (bw (omnidiff-dual--pane-win bp))
             (aw (omnidiff-dual--pane-win ap)))
        (if (and (window-live-p bw) (window-live-p aw) (not (eq bw aw)))
            (omnidiff-dual--apply-layout session)
          (when-let* ((w (or (omnidiff-dual--side-win session side)
                             (omnidiff-dual--side-win session (omnidiff-dual--other-side side))
                             (selected-window)))
                      (_ (window-live-p w)))
            (set-window-buffer w buf)
            (setf (omnidiff-dual--pane-win bp) (when (eq side 'before) w)
                  (omnidiff-dual--pane-win ap) (when (eq side 'after) w))
            (omnidiff-dual--sync-pane-chrome session)
            (omnidiff-dual--sync-viewport-overlays session)
            (select-window w)))))))

(defun omnidiff-dual--build-side-stop-index (vec side)
  "Build `(STARTS PREFIX-MAX INDICES STOPS)' interval index for SIDE from VEC."
  (let (entries)
    (dotimes (i (length vec))
      (let* ((st (aref vec i))
             (r1 (when (eq (omnidiff-change-stop-side st) side)
                   (omnidiff-change-stop-range st)))
             (lr1 (when r1 (omnidiff-engine-range-last-row r1)))
             (r2 (when (eq (omnidiff-change-stop-counterpart-side st) side)
                   (omnidiff-change-stop-counterpart-range st)))
             (lr2 (when r2 (omnidiff-engine-range-last-row r2))))
        (when lr1 (push (list (omnidiff-json-range-start-row r1) lr1 i st) entries))
        (when (and lr2 (not lr1))
          (push (list (omnidiff-json-range-start-row r2) lr2 i st) entries))))
    (when entries
      (setq entries (sort entries
                          (lambda (a b)
                            (if (/= (car a) (car b))
                                (< (car a) (car b))
                              (< (nth 2 a) (nth 2 b))))))
      (let* ((m (length entries))
             (srs (make-vector m 0))
             (pmax (make-vector m 0))
             (idxs (make-vector m 0))
             (sts (make-vector m nil))
             (mx -1)
             (k 0))
        (dolist (e entries (list srs pmax idxs sts))
          (let ((sr (nth 0 e))
                (lr (nth 1 e)))
            (aset srs k sr)
            (setq mx (max mx lr))
            (aset pmax k mx)
            (aset idxs k (nth 2 e))
            (aset sts k (nth 3 e))
            (setq k (1+ k))))))))

(defun omnidiff-dual--ensure-stop-index (session)
  "Build or return cached per-side stop interval index for SESSION."
  (let ((stops (omnidiff-dual--session-stops session))
        (cache (omnidiff-dual--session-stop-index-cache session)))
    (if (and cache (eq (plist-get cache :source) stops))
        cache
      (let ((vec (vconcat stops)))
        (setf (omnidiff-dual--session-stop-index-cache session)
              (list :source stops
                    :vec vec
                    :before (omnidiff-dual--build-side-stop-index vec 'before)
                    :after (omnidiff-dual--build-side-stop-index vec 'after)))))))

(defun omnidiff-dual--nth-stop (session one-based-idx)
  "Return ONE-BASED-IDX `omnidiff-change-stop' in SESSION, or nil."
  (when (and (integerp one-based-idx) (> one-based-idx 0))
    (let ((vec (plist-get (omnidiff-dual--ensure-stop-index session) :vec)))
      (when (<= one-based-idx (length vec))
        (aref vec (1- one-based-idx))))))

(defun omnidiff-dual--stop-match-kind (st side row byte-col operation)
  "Return `'range', `'cp', or nil if stop ST matches (SIDE, ROW, BYTE-COL)."
  (when (or (not operation)
            (eq (eq operation 'move) (eq (omnidiff-change-stop-operation st) 'move)))
    (cond
     ((and (eq (omnidiff-change-stop-side st) side)
           (omnidiff-engine-range-contains-p (omnidiff-change-stop-range st) row byte-col))
      'range)
     ((and (eq (omnidiff-change-stop-counterpart-side st) side)
           (omnidiff-engine-range-contains-p
            (omnidiff-change-stop-counterpart-range st) row byte-col))
      'cp))))

(defun omnidiff-dual--phantom-match-p (session side row &optional operation)
  "Return active phantom stop on SESSION if anchored at (SIDE, ROW) for OPERATION."
  (pcase (omnidiff-dual--focus-phantom-state (omnidiff-dual--session-focus session))
    (`(,st ,pside ,prow . ,_)
     (when (and (omnidiff-change-stop-p st)
                (eq pside side)
                (eql prow row)
                (or (not operation)
                    (eq (eq operation 'move)
                        (eq (omnidiff-change-stop-operation st) 'move))))
       st))))

(defun omnidiff-dual--find-stop-at (session side row byte-col &optional operation)
  "Return the stop at (SIDE, ROW, BYTE-COL), or nil.
With OPERATION, distinguish moves from overlapping edits.  Leave the
explicit n/p stop order alone when no raw token is being visited."
  (when (omnidiff-dual--session-stops session)
    (let* ((ix (omnidiff-dual--ensure-stop-index session))
           (vec (plist-get ix :vec))
           (sidx (omnidiff-dual--session-stop-index session))
           (cur (and (integerp sidx) (> sidx 0) (<= sidx (length vec))
                     (aref vec (1- sidx))))
           (pst (omnidiff-dual--phantom-match-p session side row operation)))
      (if (and cur (or (eq cur pst)
                       (omnidiff-dual--stop-match-kind cur side row byte-col operation)))
          cur
        (or (when-let* ((side-ix (plist-get ix (if (eq side 'before) :before :after))))
              (pcase-let* ((`(,srs ,pmax ,idxs ,sts) side-ix)
                           (n (length srs))
                           (i (omnidiff-engine-bsearch-lower pmax row))
                           (best nil) (bp nil)
                           (bdr most-positive-fixnum)
                           (bdc most-positive-fixnum)
                           (bidx most-positive-fixnum))
                (while (and (< i n) (<= (aref srs i) row))
                  (let ((st (aref sts i)))
                    (when-let* ((k (omnidiff-dual--stop-match-kind
                                    st side row byte-col operation)))
                      (let* ((pp (eq k 'range))
                             (r (if pp (omnidiff-change-stop-range st)
                                  (omnidiff-change-stop-counterpart-range st)))
                             (dr (- (omnidiff-json-range-end-row r)
                                    (omnidiff-json-range-start-row r)))
                             (dc (- (omnidiff-json-range-end-col r)
                                    (omnidiff-json-range-start-col r)))
                             (oi (aref idxs i)))
                        (when (or (and pp (not bp))
                                  (and (eq pp bp)
                                       (or (< dr bdr)
                                           (and (= dr bdr)
                                                (or (< dc bdc)
                                                    (and (= dc bdc) (< oi bidx)))))))
                          (setq best st bp pp bdr dr bdc dc bidx oi)))))
                  (setq i (1+ i)))
                best))
            pst)))))

(defun omnidiff-dual--sync-other-window
    (session other-side target-pos &optional center-p prev-target-pos prev-screen-line)
  "Scroll and position OTHER-SIDE window at TARGET-POS when dual panes show."
  (when (and omnidiff-dual-sync-scroll
             (not (minibuffer-window-active-p (selected-window)))
             (omnidiff-dual--dual-visible-p session))
    (let* ((as (omnidiff-dual--other-side other-side))
           (ap (omnidiff-dual--pane session as))
           (op (omnidiff-dual--pane session other-side))
           (aw (omnidiff-dual--pane-win ap)) (ab (omnidiff-dual--pane-buf ap))
           (ast (omnidiff-dual--pane-line-starts ap)) (atk (omnidiff-dual--pane-lines-tick ap))
           (ow (omnidiff-dual--pane-win op)) (ob (omnidiff-dual--pane-buf op))
           (ost (omnidiff-dual--pane-line-starts op)) (otk (omnidiff-dual--pane-lines-tick op))
           (nofold (not (omnidiff-dual--session-fold-unchanged session))))
      (when (and (window-live-p aw) (window-live-p ow)
                 (buffer-live-p ob) (buffer-live-p ab) (not (eq aw ow)))
        (let ((sl (unless center-p
                    (if (and nofold (buffer-local-value 'truncate-lines ab)
                             (omnidiff-dual--starts-ok-p ab ast atk))
                        (max 0 (- (omnidiff-linkmap-find-row ast (window-point aw))
                                  (omnidiff-linkmap-find-row ast (window-start aw))))
                      (ignore-errors
                        (with-current-buffer ab
                          (max 0 (1- (count-screen-lines
                                      (window-start aw) (window-point aw) t aw)))))))))
          (unless (and (not center-p) (eql target-pos prev-target-pos)
                       (eql sl prev-screen-line) (eql (window-point ow) target-pos))
            (with-current-buffer ob (omnidiff-dual--expand-fold-at target-pos))
            (let* ((ml (unless center-p (max 0 (1- (window-body-height ow)))))
                   (eff-sl (unless center-p (min ml (or sl (/ ml 2))))))
              (if (and (not center-p) nofold (buffer-local-value 'truncate-lines ob)
                       (omnidiff-dual--starts-ok-p ob ost otk))
                  (let* ((drow (max 0 (- (omnidiff-linkmap-find-row ost target-pos) eff-sl)))
                         (dws (aref ost drow)))
                    (with-current-buffer ob (goto-char target-pos))
                    (unless (eql (window-start ow) dws) (set-window-start ow dws t))
                    (set-window-point ow target-pos))
                (save-selected-window
                  (select-window ow 'norecord)
                  (goto-char target-pos)
                  (ignore-errors (if center-p (recenter) (recenter eff-sl)))))))
          sl)))))

(defun omnidiff-dual--token-target (session side hunk &optional stop)
  "Return the opposite range for HUNK on SIDE, or an empty row anchor.
Use the same destination for focus, inspection and RET.  A coalesced
STOP supplies context, not the range to highlight."
  (let* ((other (omnidiff-dual--other-side side))
         (range (omnidiff-json-hunk-range hunk))
         (row (omnidiff-json-range-start-row range))
         (col (omnidiff-json-range-start-col range))
         (alignment (omnidiff-dual--session-alignment session))
         (move (eq (omnidiff-json-hunk-operation hunk) 'move))
         (target (or (and move (omnidiff-json-hunk-move-target hunk))
                     (cdr (omnidiff-engine-counterpart-at
                           (omnidiff-dual--session-json-diff session)
                           alignment side row col)))))
    (cond
     (move
      (if-let* ((r (omnidiff-linkmap-move-anchor
                    target (omnidiff-dual--pane-line-count
                            (omnidiff-dual--pane session other)))))
          (if (omnidiff-engine-range-last-row target)
              target
            (make-omnidiff-json-range
             :start-row r :end-row r
             :start-col (omnidiff-json-range-start-col target)
             :end-col (omnidiff-json-range-start-col target)))
        (let ((r (omnidiff-engine-map-row alignment side row)))
          (make-omnidiff-json-range :start-row r :end-row r))))
     ((and (not (omnidiff-engine-range-last-row target))
           stop
           (eq (omnidiff-json-hunk-operation hunk) 'update)
           (eq (omnidiff-change-stop-operation stop) 'update)
           (omnidiff-engine-range-last-row (omnidiff-change-stop-counterpart-range stop)))
      (let* ((primary (eq side (omnidiff-change-stop-side stop)))
             (src (if primary (omnidiff-change-stop-range stop)
                    (omnidiff-change-stop-counterpart-range stop)))
             (dst (if primary (omnidiff-change-stop-counterpart-range stop)
                    (omnidiff-change-stop-range stop)))
             (delta (- (omnidiff-json-range-start-row dst)
                       (omnidiff-json-range-start-row src)))
             (r (+ row delta)))
        (if-let* ((_ (= (+ delta (omnidiff-engine-range-last-row src))
                        (omnidiff-engine-range-last-row dst)))
                  (_ (omnidiff-engine-range-contains-p dst r col))
                  (peer (omnidiff-engine-hunk-at
                         (omnidiff-dual--side-json session other) r col))
                  (_ (eq (omnidiff-json-hunk-operation peer) 'update)))
            (omnidiff-json-hunk-range peer)
          target)))
     (t target))))

(defun omnidiff-dual--focus-row (range row)
  "Limit the focus box to ROW of RANGE, never a whole multi-line block."
  (when-let* ((last (omnidiff-engine-range-last-row range)))
    (let ((start (omnidiff-json-range-start-row range)))
      (if (= start last)
          range
        (let ((r (omnidiff-dual--clamp row start last)))
          (make-omnidiff-json-range
           :start-row r
           :start-col (if (= r start) (omnidiff-json-range-start-col range) 0)
           :end-row (min (1+ r) (omnidiff-json-range-end-row range))
           :end-col (if (= r (omnidiff-json-range-end-row range))
                        (omnidiff-json-range-end-col range)
                      0)))))))

(defun omnidiff-dual--target-at-row (session side hunk row stop)
  "Resolve HUNK's counterpart at ROW on SIDE, with STOP as context."
  (let* ((cp (omnidiff-dual--token-target session side hunk stop))
         (offset (- row (omnidiff-json-range-start-row (omnidiff-json-hunk-range hunk)))))
    (or (omnidiff-dual--focus-row cp (+ (omnidiff-json-range-start-row cp) offset)) cp)))

(defun omnidiff-dual--update-highlight-overlays
    (ovs same rng buf starts face prio kind tick)
  "Reuse OVS if SAME and live, otherwise replace with overlays for RNG in BUF."
  (if (and same (or (null rng) (and (consp ovs) (overlayp (car ovs)) (overlay-buffer (car ovs)))))
      ovs
    (dolist (ov ovs) (when (overlayp ov) (delete-overlay ov)))
    (when (and (buffer-live-p buf) starts rng (omnidiff-engine-range-last-row rng)
               (if (integerp tick)
                   (omnidiff-dual--starts-ok-p buf starts tick)
                 (and (> (length starts) 0)
                      (<= (aref starts (1- (length starts)))
                          (with-current-buffer buf (save-restriction (widen) (point-max)))))))
      (cl-loop for (beg . end) in (omnidiff-engine-range-to-buffer-regions rng starts buf)
               when (< beg end)
               collect (omnidiff-dual--make-overlay
                        buf beg end kind prio 'face face 'evaporate t)))))

(defun omnidiff-dual--update-range-list-overlays
    (ovs same rngs buf starts face prio kind tick)
  "Reuse OVS if SAME and live, otherwise replace with overlays for RNGS in BUF."
  (if (and same (or (null rngs)
                    (and (consp ovs) (overlayp (car ovs)) (overlay-buffer (car ovs)))))
      ovs
    (dolist (ov ovs) (when (overlayp ov) (delete-overlay ov)))
    (when (and (buffer-live-p buf) starts rngs
               (if (integerp tick)
                   (omnidiff-dual--starts-ok-p buf starts tick)
                 (and (> (length starts) 0)
                      (<= (aref starts (1- (length starts)))
                          (with-current-buffer buf (save-restriction (widen) (point-max)))))))
      (cl-loop for rng in rngs
               when (omnidiff-engine-range-last-row rng)
               nconc (cl-loop for (beg . end) in
                              (omnidiff-engine-range-to-buffer-regions rng starts buf)
                              when (< beg end)
                              collect (omnidiff-dual--make-overlay
                                       buf beg end kind prio 'face face 'evaporate t))))))

(defun omnidiff-dual--clause-sibling-ranges (session side stop arng)
  "Return sibling hunk ranges in STOP on SIDE excluding focused range ARNG."
  (when stop
    (let* ((srng (cond ((eq (omnidiff-change-stop-side stop) side)
                        (omnidiff-change-stop-range stop))
                       ((eq (omnidiff-change-stop-counterpart-side stop) side)
                        (omnidiff-change-stop-counterpart-range stop))))
           (slr (and srng (omnidiff-engine-range-last-row srng))))
      (when slr
        (let* ((ssr (omnidiff-json-range-start-row srng))
               (ssc (omnidiff-json-range-start-col srng))
               (ser (omnidiff-json-range-end-row srng))
               (sec (omnidiff-json-range-end-col srng))
               (mv (eq (omnidiff-change-stop-operation stop) 'move))
               (js (omnidiff-dual--side-json session side))
               res)
          (dolist (h (and js (omnidiff-json-side-hunks js)) (nreverse res))
            (let* ((hr (omnidiff-json-hunk-range h))
                   (hsr (omnidiff-json-range-start-row hr)))
              (when (and (<= hsr slr)
                         (eq (eq (omnidiff-json-hunk-operation h) 'move) mv))
                (when-let* ((hlr (omnidiff-engine-range-last-row hr)))
                  (when (and (>= hsr ssr) (<= hlr slr)
                             (or (> hsr ssr) (>= (omnidiff-json-range-start-col hr) ssc))
                             (or (< (omnidiff-json-range-end-row hr) ser)
                                 (and (= (omnidiff-json-range-end-row hr) ser)
                                      (<= (omnidiff-json-range-end-col hr) sec)))
                             (not (equal hr arng)))
                    (push hr res)))))))))))

(defun omnidiff-dual--anchor-slit-pos (session stop anchor-side)
  "Project opposite-only STOP onto `(ROW AT-END-P INLINE-P)' on ANCHOR-SIDE."
  (let* ((other (omnidiff-dual--other-side anchor-side))
         (align (omnidiff-dual--session-alignment session))
         (rng (omnidiff-change-stop-range stop))
         (sn (max 1 (omnidiff-dual--pane-line-count (omnidiff-dual--pane session other))))
         (dn (omnidiff-dual--pane-line-count (omnidiff-dual--pane session anchor-side)))
         (r0 (omnidiff-json-range-start-row rng))
         (r1 (or (omnidiff-engine-range-last-row rng sn) r0))
         dir)
    (when (and align (> dn 0))
      (cl-loop for r from r0 to r1
               for m = (omnidiff-engine-alignment-direct-anchor align other r)
               when (and (integerp m) (<= 0 m (1- dn)))
               do (setq dir m) (cl-return)))
    (cond
     (dir (list dir nil t))
     ((<= dn 0) (list 0 nil nil))
     ((null align) (list (omnidiff-dual--clamp r0 0 (1- dn)) nil nil))
     (t
      (let* ((bp (eq other 'before))
             (sur (omnidiff-engine-alignment-surrounding-anchors align other r0 r1))
             (pr (car sur)) (nx (cdr sur))
             (d0 (if pr (1+ (if bp (cdr pr) (car pr))) 0))
             (d1 (if nx (if bp (cdr nx) (car nx)) dn))
             (slit (if (>= d0 d1)
                       (omnidiff-dual--clamp d0 0 dn)
                     (let ((s0 (if pr (1+ (if bp (car pr) (cdr pr))) 0))
                           (s1 (if nx (if bp (car nx) (cdr nx)) sn)))
                       (omnidiff-dual--clamp
                        (+ d0 (round (* (float (max 0 (- r0 s0))) (- d1 d0))
                                     (max 1 (- s1 s0))))
                        d0 d1)))))
        (if (>= slit dn)
            (list (1- dn) t nil)
          (list (omnidiff-dual--clamp slit 0 (1- dn)) nil nil)))))))

(defun omnidiff-dual--format-phantom-banner (session pstate)
  "Format virtual anchor banner string for opposite-only PSTATE in SESSION."
  (pcase-let* ((`(,stop ,side ,_row ,expanded-p ,_at-end ,inline-p) pstate)
               (other (omnidiff-dual--other-side side))
               (opane (omnidiff-dual--pane session other))
               (on (max 1 (omnidiff-dual--pane-line-count opane)))
               (rng (omnidiff-change-stop-range stop))
               (op (omnidiff-change-stop-operation stop))
               (r0 (omnidiff-json-range-start-row rng))
               (r1 (or (omnidiff-engine-range-last-row rng on) r0))
               (cnt (1+ (- r1 r0)))
               (del-p (eq other 'before))
               (can-rev (and (omnidiff-dual--session-editable-after-p session)
                             (not (eq op 'move))))
               (line0 (or (omnidiff-dual-pane-line-string opane r0) ""))
               (raw-snip (if (and inline-p (= r0 r1))
                             (if-let* ((sp (omnidiff-engine-range-row-char-span
                                            rng r0 line0 t)))
                                 (substring line0 (car sp) (cdr sp))
                               (string-trim line0))
                           (string-trim line0)))
               (snip (if (> (length raw-snip) 44)
                         (concat (substring raw-snip 0 41) "…")
                       raw-snip))
               (hdr (propertize
                     (if inline-p
                         (format "  ··· %s %s on %s L%d%s ···  [RET: visit%s]"
                                 (if del-p "−" "+") op (upcase (symbol-name other)) (1+ r0)
                                 (if (string-empty-p snip) "" (concat ": " snip))
                                 (if can-rev " · r: restore" ""))
                       (format "  ··· %s%d %s %s (%s L%s)%s ···  [TAB: %s · RET: visit%s]"
                               (if del-p "−" "+") cnt
                               (if del-p "deleted" "inserted")
                               (if (= cnt 1) "line" "lines")
                               (upcase (symbol-name other))
                               (if (= r0 r1)
                                   (number-to-string (1+ r0))
                                 (format "%d–%d" (1+ r0) (1+ r1)))
                               (if (string-empty-p snip) "" (concat ": " snip))
                               (if expanded-p "hide" "peek")
                               (if can-rev " · r: restore" "")))
                     'face 'omnidiff-dual-fold-banner)))
    (if (not (and expanded-p (not inline-p)))
        hdr
      (let ((lface (if del-p 'omnidiff-lineno-removed 'omnidiff-lineno-added))
            (sign (if del-p "-" "+"))
            (lim (min r1 (+ r0 23)))
            lines)
        (cl-loop for r from r0 to lim
                 for txt = (or (omnidiff-dual-pane-line-string opane r) "")
                 do (push (concat (propertize (format "   %s %4d │ " sign (1+ r))
                                              'face lface)
                                  (propertize txt 'face 'shadow))
                          lines))
        (when (< lim r1)
          (push (propertize (format "     … %d more lines (RET to visit)" (- r1 lim))
                            'face 'omnidiff-dual-fold-banner)
                lines))
        (string-join (cons hdr (nreverse lines)) "\n")))))

(defun omnidiff-dual--sync-phantom-overlay (session focus prev-pstate pstate buf starts tick)
  "Install or clear inline phantom anchor overlay on FOCUS for PSTATE in BUF."
  (let ((ov (omnidiff-dual--focus-phantom-ov focus)))
    (unless (and (equal prev-pstate pstate)
                 (or (null pstate) (and (overlayp ov) (overlay-buffer ov))))
      (when (overlayp ov) (delete-overlay ov))
      (setf (omnidiff-dual--focus-phantom-ov focus)
            (when (and pstate (buffer-live-p buf)
                       (omnidiff-dual--starts-ok-p buf starts tick))
              (pcase-let* ((`(,_st ,_side ,row ,_exp ,at-end ,_inl) pstate)
                           (n (omnidiff-dual--logical-line-count buf starts))
                           (txt (omnidiff-dual--format-phantom-banner session pstate)))
                (with-current-buffer buf
                  (save-restriction
                    (widen)
                    (if (<= n 0)
                        (omnidiff-dual--make-overlay
                         buf (point-min) (point-min) 'phantom 35
                         'after-string (concat txt "\n"))
                      (let* ((r (omnidiff-dual--clamp row 0 (1- n)))
                             (b (omnidiff-dual--line-bounds buf starts n r r)))
                        (if at-end
                            (omnidiff-dual--make-overlay
                             buf (cdr b) (cdr b) 'phantom 35
                             'after-string (concat "\n" txt))
                          (omnidiff-dual--make-overlay
                           buf (car b) (car b) 'phantom 35
                           'before-string (concat txt "\n")))))))))))))

(defun omnidiff-dual--opposite-only-stop-p (stop active-side)
  "Return non-nil when STOP lives only on the opposite side of ACTIVE-SIDE."
  (and (omnidiff-change-stop-p stop)
       (not (eq (omnidiff-change-stop-side stop) active-side))
       (not (and (eq (omnidiff-change-stop-counterpart-side stop) active-side)
                 (omnidiff-engine-range-last-row
                  (omnidiff-change-stop-counterpart-range stop))))))

(defun omnidiff-dual--resolve-focus-at (session active-side row bcol explicit-stop)
  "Resolve focus plist at (ACTIVE-SIDE ROW BCOL) with monotonic scroll target."
  (let* ((focus (omnidiff-dual--session-focus session))
         (prev-ph (omnidiff-dual--focus-phantom-state focus))
         (opp-exp (and (omnidiff-dual--opposite-only-stop-p explicit-stop active-side)
                       explicit-stop))
         (hk (unless opp-exp
               (omnidiff-engine-hunk-at
                (omnidiff-dual--side-json session active-side) row bcol)))
         (kept-ph (when (and (not opp-exp) (not explicit-stop) (null hk)
                             (eq (nth 1 prev-ph) active-side)
                             (eql (nth 2 prev-ph) row)
                             (omnidiff-dual--opposite-only-stop-p (car prev-ph) active-side))
                    prev-ph))
         (pstate (cond
                  (opp-exp
                   (if (and (eq (car prev-ph) opp-exp)
                            (eq (nth 1 prev-ph) active-side)
                            (eql (nth 2 prev-ph) row))
                       prev-ph
                     (pcase-let ((`(,arow ,at-end ,inl)
                                  (omnidiff-dual--anchor-slit-pos
                                   session opp-exp active-side)))
                       (list opp-exp active-side arow nil at-end inl))))
                  (kept-ph kept-ph))))
    (if pstate
        (let* ((pst (car pstate))
               (prng (omnidiff-change-stop-range pst)))
          (list :idx (omnidiff-change-stop-index pst)
                :arng nil :clause nil :phantom pstate
                :crng (and (omnidiff-engine-range-last-row prng) prng)
                :srow (omnidiff-json-range-start-row prng)
                :scol (omnidiff-json-range-start-col prng)))
      (let* ((stop (or explicit-stop
                       (and hk (omnidiff-dual--find-stop-at
                                session active-side row bcol
                                (omnidiff-json-hunk-operation hk)))))
             (idx (and hk stop (omnidiff-change-stop-index stop)))
             (hr (and hk (omnidiff-json-hunk-range hk)))
             (arng (omnidiff-dual--focus-row hr row))
             (clause (and idx (omnidiff-dual--clause-sibling-ranges
                               session active-side stop arng)))
             (dest (and hk (omnidiff-dual--target-at-row
                            session active-side hk row stop)))
             (crng (and (omnidiff-engine-range-last-row dest) dest))
             (mapped (omnidiff-engine-map-row
                      (omnidiff-dual--session-alignment session) active-side row))
             (move-p (and hk (eq (omnidiff-json-hunk-operation hk) 'move)))
             (sync-d (and dest (or (not move-p)
                                   (= (omnidiff-json-range-start-row dest) mapped))))
             (srow (if sync-d (omnidiff-json-range-start-row dest) mapped))
             (scol (if sync-d (omnidiff-json-range-start-col dest) 0)))
        (list :idx idx :arng arng :clause clause :phantom nil
              :crng crng :srow srow :scol scol)))))

(defun omnidiff-dual--sync-focus-and-counterpart
    (session &optional explicit-stop center-p skip-other-scroll)
  "Update active overlay, counterpart cross-highlight, and sync-scroll."
  (let* ((active-side (omnidiff-dual--session-active-side session))
         (other (omnidiff-dual--other-side active-side))
         (pane (omnidiff-dual--pane session active-side))
         (opane (omnidiff-dual--pane session other))
         (buf (omnidiff-dual--pane-buf pane))
         (obuf (omnidiff-dual--pane-buf opane)))
    (when (and (omnidiff-dual--session-json-diff session)
               (omnidiff-dual--session-alignment session)
               (buffer-live-p buf) (buffer-live-p obuf))
      (let* ((focus (omnidiff-dual--session-focus session))
             (sc (omnidiff-dual--focus-sync-cache focus))
             (pside (plist-get sc :side))
             (pbol (plist-get sc :bol))
             (st (omnidiff-dual--pane-line-starts pane))
             (ost (omnidiff-dual--pane-line-starts opane))
             (tk (omnidiff-dual--pane-lines-tick pane))
             (otk (omnidiff-dual--pane-lines-tick opane))
             (pos (with-current-buffer buf (point)))
             (cbol (with-current-buffer buf (line-beginning-position)))
             (editing-p (omnidiff-dual--session-editing-p session)))
        (if (and editing-p (not (omnidiff-dual--starts-ok-p buf st tk))
                 (not explicit-stop) (not center-p) sc
                 (eq active-side pside) (integerp pbol) (= cbol pbol))
            (setf (omnidiff-dual--focus-last-cursor-state focus) (cons active-side pos))
          (let* ((rc (omnidiff-dual--point-to-row-byte-col buf st pos tk))
                 (row (car rc)) (bcol (cdr rc))
                 (prev-idx (omnidiff-dual--session-stop-index session))
                 (resolved (omnidiff-dual--resolve-focus-at
                            session active-side row bcol explicit-stop))
                 (idx (plist-get resolved :idx))
                 (arng (plist-get resolved :arng))
                 (clause (plist-get resolved :clause))
                 (pstate (plist-get resolved :phantom))
                 (prev-ph (omnidiff-dual--focus-phantom-state focus))
                 (ecross (and (omnidiff-dual--session-show-cross-highlight session)
                              (plist-get resolved :crng)))
                 (ptpos (plist-get sc :target-pos))
                 (psl (plist-get sc :screen-line))
                 (tpos ptpos)
                 (sl psl))
            (when idx (setf (omnidiff-dual--session-stop-index session) idx))
            (setf (omnidiff-dual--focus-phantom-state focus) pstate)
            (omnidiff-dual--sync-phantom-overlay
             session focus prev-ph pstate buf st tk)
            (setf (omnidiff-dual--focus-active-ovs focus)
                  (omnidiff-dual--update-highlight-overlays
                   (omnidiff-dual--focus-active-ovs focus)
                   (and sc (eq active-side pside) (equal arng (plist-get sc :active-range)))
                   arng buf st 'omnidiff-dual-token-active 25 'active tk)
                  (omnidiff-dual--focus-clause-ovs focus)
                  (omnidiff-dual--update-range-list-overlays
                   (omnidiff-dual--focus-clause-ovs focus)
                   (and sc (eq active-side pside)
                        (equal clause (plist-get sc :clause-ranges)))
                   clause buf st 'omnidiff-dual-token-related 20 'clause tk)
                  (omnidiff-dual--focus-cross-ovs focus)
                  (omnidiff-dual--update-highlight-overlays
                   (omnidiff-dual--focus-cross-ovs focus)
                   (and sc (eq other (plist-get sc :other-side))
                        (equal ecross (plist-get sc :cross-range)))
                   ecross obuf ost 'omnidiff-dual-token-counterpart 30 'cross otk))
            (unless (or skip-other-scroll
                        (and editing-p (not center-p) (not explicit-stop)
                             sc (eq active-side pside) (eql row (plist-get sc :row))))
              (setq tpos (omnidiff-dual--row-byte-col-to-point
                          obuf ost (plist-get resolved :srow) (plist-get resolved :scol) otk)
                    sl (omnidiff-dual--sync-other-window
                        session other tpos center-p
                        (when (eq active-side pside) ptpos)
                        (when (eq active-side pside) psl))))
            (omnidiff-dual--sync-viewport-overlays session)
            (omnidiff-dual--commit-focus-state
             session focus sc pside prev-idx active-side other
             pos row cbol idx arng clause ecross tpos sl)))))))

(defun omnidiff-dual--commit-focus-state
    (session focus prev-sc pside prev-idx active-side other
             pos row cbol idx arng clause ecross tpos sl)
  "Record updated focus cache on FOCUS and refresh headers and link map."
  (let* ((mc (omnidiff-dual--session-minimap-cache session))
         (cb (when mc
               (let ((nb (if (and (display-graphic-p) (image-type-available-p 'svg)) 50 16)))
                 (omnidiff-dual--clamp (/ (* row nb) (plist-get mc :total)) 0 (1- nb))))))
    (setf (omnidiff-dual--focus-last-cursor-state focus) (cons active-side pos)
          (omnidiff-dual--focus-sync-cache focus)
          (list :side active-side :other-side other :row row :bol cbol :bucket cb
                :focus-index idx :active-range arng :clause-ranges clause
                :cross-range ecross
                :target-pos tpos :screen-line sl))
    (when (or (null prev-sc)
              (not (eq active-side pside))
              (not (eql (omnidiff-dual--session-stop-index session) prev-idx))
              (not (eql cb (plist-get prev-sc :bucket)))
              (not (equal arng (plist-get prev-sc :active-range))))
      (omnidiff-dual--refresh-headers session))
    (when (omnidiff-dual--link-map-active-p session)
      (omnidiff-dual--schedule-link-map-update session 0))))

(defun omnidiff-dual--post-command ()
  "Sync focus, cross-highlight, and counterpart scroll from `post-command-hook'."
  (unless omnidiff-dual--in-post-command
    (let ((omnidiff-dual--in-post-command t))
      (ignore-errors
        (when-let* ((s (omnidiff-dual-active-session))
                    (side omnidiff-dual--side)
                    (_ (and (eq (current-buffer) (window-buffer (selected-window)))
                            (not (omnidiff-dual--session-tearing-down-p s))
                            (not (equal (cons side (point))
                                        (omnidiff-dual--session-last-cursor-state s))))))
          (setf (omnidiff-dual--session-active-side s) side)
          (omnidiff-dual--sync-focus-and-counterpart s nil nil))))))

(defsubst omnidiff-dual--string-has-bom-p (str)
  "Return non-nil when STR starts with a UTF-8 BOM character (U+FEFF)."
  (and (stringp str) (> (length str) 0) (= (aref str 0) #xfeff)))

(defsubst omnidiff-dual--strip-bom (str)
  "Return STR with any leading U+FEFF character removed."
  (if (omnidiff-dual--string-has-bom-p str) (substring str 1) str))

(defun omnidiff-dual--buffer-starts-with-bom-p (buf)
  "Return non-nil when BUF starts with U+FEFF."
  (and (buffer-live-p buf)
       (with-current-buffer buf
         (save-restriction (widen) (eql (char-after (point-min)) #xfeff)))))

(defun omnidiff-dual--real-file-p (path)
  "Return non-nil when PATH is an existing, readable regular file."
  (and (stringp path) (not (string-empty-p path))
       (not (string= path "/dev/null"))
       (file-regular-p path) (file-readable-p path)))

(defun omnidiff-dual--file-has-bom-p (path)
  "Return non-nil when file at PATH begins with a UTF-8/16/32 BOM."
  (when (omnidiff-dual--real-file-p path)
    (ignore-errors
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally path nil 0 4)
        (let ((n (buffer-size))
              (c1 (char-after 1))
              (c2 (char-after 2)))
          (or (and (>= n 3) (= c1 #xef) (= c2 #xbb) (= (char-after 3) #xbf))
              (and (>= n 2) (or (and (= c1 #xff) (= c2 #xfe))
                                (and (= c1 #xfe) (= c2 #xff))))
              (and (>= n 4) (= c1 0) (= c2 0)
                   (= (char-after 3) #xfe) (= (char-after 4) #xff))))))))

(defun omnidiff-dual--buf-bom-stripped-p (buf)
  "Return non-nil when BUF decoded a BOM coding system without literal U+FEFF."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (let ((cs buffer-file-coding-system))
        (and (symbolp cs) (coding-system-p cs)
             (or (coding-system-get cs :bom)
                 (string-match-p "with-signature" (symbol-name cs)))
             (not (eql (save-restriction (widen) (char-after (point-min))) #xfeff)))))))

(defvar omnidiff-dual--ts-remap-cache :uninitialized
  "Cached tree-sitter `major-mode-remap-alist' delta pairs.")

(defun omnidiff-dual--ts-remap-alist ()
  "Build `major-mode-remap-alist' entries from `omnidiff-engine-ts-mode-alist'."
  (when (eq omnidiff-dual--ts-remap-cache :uninitialized)
    (let (pairs)
      (dolist (entry omnidiff-engine-ts-mode-alist)
        (let* ((classic (car entry))
               (ts (omnidiff-engine-prefer-treesit-mode classic)))
          (unless (eq ts classic)
            (push (cons classic ts) pairs))))
      (setq omnidiff-dual--ts-remap-cache pairs)))
  (append omnidiff-dual--ts-remap-cache
          (and (boundp 'major-mode-remap-alist) major-mode-remap-alist)))

(defun omnidiff-dual--make-ephemeral-buffer (side disp content hint show-syntax)
  "Create read-only ephemeral buffer for SIDE showing CONTENT with syntax HINT."
  (let ((buf (generate-new-buffer
              (format "*omnidiff %s: %s*" (if (eq side 'before) "BEFORE" "AFTER") disp))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (insert (omnidiff-dual--strip-bom (or content ""))))
      (goto-char (point-min))
      (set-buffer-modified-p nil)
      (setq buffer-undo-list t)
      (when (and (stringp hint) (not (string-empty-p hint))
                 (not (string= hint "/dev/null"))
                 (<= (buffer-size) omnidiff-dual-syntax-max-bytes))
        (omnidiff-engine-with-quiet-mode-env
          (let ((buffer-file-name (expand-file-name hint))
                (major-mode-remap-alist (omnidiff-dual--ts-remap-alist)))
            (ignore-errors (delay-mode-hooks (set-auto-mode t)))
            (setq delayed-mode-hooks nil)
            (when (derived-mode-p 'image-mode 'archive-mode 'tar-mode 'doc-view-mode)
              (ignore-errors
                (delay-mode-hooks
                  (if (string-match-p "\\.svgz?\\'" hint)
                      (xml-mode)
                    (fundamental-mode))))
              (setq delayed-mode-hooks nil))))
        (when (and show-syntax (not (eq major-mode 'fundamental-mode)))
          (ignore-errors
            (font-lock-mode 1)
            (when noninteractive
              (font-lock-ensure (point-min) (min (point-max) 16384)))))))
    buf))

(defconst omnidiff-dual--pane-hooks
  '((post-command-hook . omnidiff-dual--post-command)
    (kill-buffer-hook . omnidiff-dual--on-kill-buffer)
    (change-major-mode-hook . omnidiff-dual--on-mode-change)
    (window-scroll-functions . omnidiff-dual--on-window-event)
    (window-size-change-functions . omnidiff-dual--on-window-event)
    (pre-redisplay-functions . omnidiff-dual--on-pre-redisplay))
  "Buffer-local hooks installed on attached Dual panes.")

(defun omnidiff-dual--detach-pane (pane &optional dying-buf keep-buffer)
  "Detach hooks, overlays, and visual chrome from PANE, restoring user state."
  (when pane
    (let ((b (omnidiff-dual--pane-buf pane))
          (win (omnidiff-dual--pane-win pane))
          (owns (omnidiff-dual--pane-owns-buf-p pane))
          (orig (omnidiff-dual--pane-orig-state pane)))
      (setf (omnidiff-dual--pane-buf pane) nil
            (omnidiff-dual--pane-orig-state pane) nil
            (omnidiff-dual--pane-header-cache pane) nil
            (omnidiff-dual--pane-right-lineno-cache pane) nil)
      (omnidiff-dual--reset-pane-pool pane)
      (when (and (window-live-p win) (eq (window-dedicated-p win) 'omnidiff-dual))
        (ignore-errors (set-window-dedicated-p win nil)))
      (when (and (window-valid-p win)
                 (eq (window-parameter win 'delete-other-windows)
                     #'omnidiff-dual--on-delete-other-windows))
        (set-window-parameter win 'delete-other-windows nil))
      (omnidiff-linkmap-set-win-chrome win nil nil nil nil nil t nil t)
      (when (buffer-live-p b)
        (with-current-buffer b
          (dolist (h omnidiff-dual--pane-hooks)
            (remove-hook (car h) (cdr h) t))
          (remove-hook 'after-save-hook #'omnidiff-dual--on-after-save t)
          (remove-hook 'after-change-functions #'omnidiff-dual--on-after-change t)
          (omnidiff-dual--clear-overlays b)
          (when (listp buffer-invisibility-spec)
            (remove-from-invisibility-spec 'omnidiff-dual-fold))
          (if (and owns (not keep-buffer) (not (eq b dying-buf)))
              (kill-buffer b)
            (when (bound-and-true-p omnidiff-dual-mode) (omnidiff-dual-mode -1))
            (when (bound-and-true-p omnidiff-dual-edit-mode) (omnidiff-dual-edit-mode -1))
            (setq buffer-read-only (plist-get orig :read-only))
            (when (and (not (plist-get orig :line-numbers))
                       (bound-and-true-p display-line-numbers-mode))
              (display-line-numbers-mode -1))
            (if (plist-get orig :header-line-local-p)
                (setq-local header-line-format (plist-get orig :header-line))
              (kill-local-variable 'header-line-format))
            (when (plist-member orig :mode-line-local-p)
              (if (plist-get orig :mode-line-local-p)
                  (setq-local mode-line-format (plist-get orig :mode-line))
                (kill-local-variable 'mode-line-format)))
            (dolist (c (list (plist-get orig :hl-remap-cookie)
                             (plist-get orig :hl-inactive-remap-cookie)))
              (when c (ignore-errors (face-remap-remove-relative c))))
            (unless (eq (and (plist-get orig :font-lock) t)
                        (and (bound-and-true-p font-lock-mode) t))
              (ignore-errors (font-lock-mode (if (plist-get orig :font-lock) 1 -1))))
            (setq-local omnidiff-dual--session nil
                        omnidiff-dual--side nil)))))))

(defun omnidiff-dual--ensure-tmpdir (session)
  "Return SESSION's temporary directory, creating it lazily if needed."
  (let ((dir (omnidiff-dual--session-tmpdir session)))
    (unless (and dir (file-directory-p dir))
      (setq dir (make-temp-file "omnidiff-dual-" t))
      (setf (omnidiff-dual--session-tmpdir session) dir))
    dir))

(defun omnidiff-dual--delete-temp-files (paths)
  "Delete temporary files in PATHS and any now-empty parent directories."
  (dolist (p paths)
    (when (and (stringp p) (file-exists-p p))
      (ignore-errors (delete-file p))
      (when-let* ((d (file-name-directory p)))
        (when (file-directory-p d)
          (ignore-errors (delete-directory d nil)))))))

(defun omnidiff-dual--resolve-goto-target (session stop keep-side-p)
  "Return `(SIDE ROW COL PHANTOM-STATE)' for visiting STOP in SESSION."
  (let* ((sside (omnidiff-change-stop-side stop))
         (srng (omnidiff-change-stop-range stop))
         (cpr (omnidiff-change-stop-counterpart-range stop))
         (cps (omnidiff-change-stop-counterpart-side stop))
         (editing (omnidiff-dual--session-editing-p session))
         (cur-side (if editing 'after (omnidiff-dual--session-active-side session)))
         (abuf (omnidiff-dual--side-buf session cur-side))
         (obuf (omnidiff-dual--side-buf session (omnidiff-dual--other-side cur-side)))
         (empty-anchor (and (not editing)
                            (buffer-live-p abuf) (= (buffer-size abuf) 0)
                            (buffer-live-p obuf) (> (buffer-size obuf) 0)))
         (lock-p (and (or keep-side-p editing) (not empty-anchor))))
    (cond
     ((or (not lock-p) (eq sside cur-side))
      (list sside
            (omnidiff-json-range-start-row srng)
            (omnidiff-json-range-start-col srng)
            nil))
     ((and (eq cps cur-side) (omnidiff-engine-range-last-row cpr))
      (list cur-side
            (omnidiff-json-range-start-row cpr)
            (omnidiff-json-range-start-col cpr)
            nil))
     (t
      (pcase-let ((`(,arow ,at-end ,inl)
                   (omnidiff-dual--anchor-slit-pos session stop cur-side)))
        (list cur-side arow 0 (list stop cur-side arow nil at-end inl)))))))

(defun omnidiff-dual--goto-stop (session stop &optional center-p keep-side-p)
  "Focus and move point to `omnidiff-change-stop' STOP in SESSION."
  (pcase-let* ((`(,side ,row ,col ,pstate)
                (omnidiff-dual--resolve-goto-target session stop keep-side-p))
               (pane (omnidiff-dual--pane session side))
               (buf (omnidiff-dual--pane-buf pane))
               (focus (omnidiff-dual--session-focus session)))
    (when (buffer-live-p buf)
      (setf (omnidiff-dual--session-stop-index session) (omnidiff-change-stop-index stop)
            (omnidiff-dual--focus-phantom-state focus) pstate)
      (omnidiff-dual--focus-side session side)
      (let ((pos (omnidiff-dual--row-byte-col-to-point
                  buf (omnidiff-dual--pane-line-starts pane)
                  row col (omnidiff-dual--pane-lines-tick pane))))
        (with-current-buffer buf
          (omnidiff-dual--expand-fold-at pos)
          (goto-char pos)
          (when center-p (ignore-errors (recenter)))))
      (omnidiff-dual--sync-focus-and-counterpart session stop center-p))))

(defun omnidiff-dual--clear-inspection (session)
  "Discard SESSION's read-only comparison buffer and cached token groups."
  (let ((buf (omnidiff-dual--session-inspect-buffer session))
        (iov (omnidiff-dual--session-inspect-ov session)))
    (when (overlayp iov) (delete-overlay iov))
    (setf (omnidiff-dual--session-inspect-buffer session) nil
          (omnidiff-dual--session-inspect-ov session) nil
          (omnidiff-dual--session-inspect-index session) nil)
    (when (buffer-live-p buf)
      (quit-windows-on buf nil t)
      (kill-buffer buf))))

(defun omnidiff-dual--shift-bom-range (r delta)
  "Shift row-0 byte columns of range R by DELTA when DELTA is non-zero."
  (when r
    (let ((s0 (omnidiff-json-range-start-row r))
          (e0 (omnidiff-json-range-end-row r)))
      (if (and (/= s0 0) (/= e0 0))
          r
        (make-omnidiff-json-range
         :start-row s0
         :start-col (if (= s0 0)
                        (max 0 (+ (omnidiff-json-range-start-col r) delta))
                      (omnidiff-json-range-start-col r))
         :end-row e0
         :end-col (if (= e0 0)
                      (max 0 (+ (omnidiff-json-range-end-col r) delta))
                    (omnidiff-json-range-end-col r)))))))

(defun omnidiff-dual--shift-bom-side (sj own-delta target-delta)
  "Adjust row-0 UTF-8 byte columns in `omnidiff-json-side' SJ for stripped BOM."
  (when sj
    (if (and (= own-delta 0) (= target-delta 0))
        sj
      (make-omnidiff-json-side
       :path (omnidiff-json-side-path sj)
       :language (omnidiff-json-side-language sj)
       :encoding (omnidiff-json-side-encoding sj)
       :hunks (cl-loop for h in (omnidiff-json-side-hunks sj)
                       for nr = (if (/= own-delta 0)
                                    (omnidiff-dual--shift-bom-range
                                     (omnidiff-json-hunk-range h) own-delta)
                                  (omnidiff-json-hunk-range h))
                       when (omnidiff-engine-range-last-row nr)
                       collect
                       (let* ((mt (omnidiff-json-hunk-move-target h))
                              (sh (when mt
                                    (if (/= target-delta 0)
                                        (omnidiff-dual--shift-bom-range mt target-delta)
                                      mt))))
                         (make-omnidiff-json-hunk
                          :operation (omnidiff-json-hunk-operation h)
                          :range nr
                          :move-target (when (and sh (omnidiff-engine-range-last-row sh)) sh)
                          :reference-line (omnidiff-json-hunk-reference-line h))))))))

(defun omnidiff-dual--adjust-diff-for-bom (json-diff bb ab b-diff-bom a-diff-bom)
  "Shift row-0 columns in JSON-DIFF by -3 where diff saw a BOM stripped in BUF."
  (when json-diff
    (let ((bs (if (and b-diff-bom (not (omnidiff-dual--buffer-starts-with-bom-p bb))) -3 0))
          (as (if (and a-diff-bom (not (omnidiff-dual--buffer-starts-with-bom-p ab))) -3 0)))
      (if (and (= bs 0) (= as 0))
          json-diff
        (make-omnidiff-json-diff
         :before (omnidiff-dual--shift-bom-side (omnidiff-json-diff-before json-diff) bs as)
         :after (omnidiff-dual--shift-bom-side (omnidiff-json-diff-after json-diff) as bs)
         :large-residual (omnidiff-json-diff-large-residual json-diff)
         :summary (omnidiff-json-diff-summary json-diff)
         :binary-p (omnidiff-json-diff-binary-p json-diff)
         :picture (omnidiff-json-diff-picture json-diff)
         :container (omnidiff-json-diff-container json-diff))))))

(defun omnidiff-dual--position-after-diff
    (session stops preserve-cursor initial-side initial-line)
  "Place point and focus appropriately after applying a new diff to SESSION."
  (cond
   (preserve-cursor
    (omnidiff-dual--sync-focus-and-counterpart session nil nil))
   ((and (integerp initial-line) (> initial-line 0))
    (let* ((ts (if (eq initial-side 'before) 'before 'after))
           (pane (omnidiff-dual--pane session ts))
           (buf (omnidiff-dual--pane-buf pane))
           (starts (omnidiff-dual--pane-line-starts pane)))
      (omnidiff-dual--focus-side session ts)
      (when (and (buffer-live-p buf) starts (> (length starts) 0))
        (let ((pos (omnidiff-dual--row-byte-col-to-point
                    buf starts (1- initial-line) 0
                    (omnidiff-dual--pane-lines-tick pane))))
          (with-current-buffer buf
            (omnidiff-dual--expand-fold-at pos)
            (goto-char pos)
            (ignore-errors (recenter)))))
      (omnidiff-dual--sync-focus-and-counterpart session nil t)))
   (stops
    (if (memq initial-side '(before after))
        (progn
          (setf (omnidiff-dual--session-active-side session) initial-side)
          (omnidiff-dual--goto-stop session (car stops) t t))
      (omnidiff-dual--goto-stop session (car stops) t nil)))
   (t
    (omnidiff-dual--clear-focus-overlays session)
    (omnidiff-dual--focus-side session (if (eq initial-side 'before) 'before 'after))
    (dolist (b (list (omnidiff-dual-session-after-buf session)
                     (omnidiff-dual-session-before-buf session)))
      (with-current-buffer b (goto-char (point-min))))
    (omnidiff-dual--refresh-headers session))))

(defun omnidiff-dual--apply-diff
    (session json-diff &optional preserve-cursor initial-side initial-line b-diff-bom a-diff-bom)
  "Install JSON-DIFF on SESSION, computing alignment, stops, and overlays."
  (omnidiff-dual--clear-inspection session)
  (let* ((bp (omnidiff-dual--session-before-pane session))
         (ap (omnidiff-dual--session-after-pane session))
         (bb (omnidiff-dual--pane-buf bp))
         (ab (omnidiff-dual--pane-buf ap))
         (jd0 (omnidiff-dual--adjust-diff-for-bom json-diff bb ab b-diff-bom a-diff-bom))
         (bs (if (omnidiff-dual--starts-ok-p bb (omnidiff-dual--pane-line-starts bp)
                                             (omnidiff-dual--pane-lines-tick bp))
                 (omnidiff-dual--pane-line-starts bp)
               (omnidiff-engine-buffer-line-offsets bb)))
         (as (if (omnidiff-dual--starts-ok-p ab (omnidiff-dual--pane-line-starts ap)
                                             (omnidiff-dual--pane-lines-tick ap))
                 (omnidiff-dual--pane-line-starts ap)
               (omnidiff-engine-buffer-line-offsets ab)))
         (bl (omnidiff-dual--buffer-lines bb bs))
         (al (omnidiff-dual--buffer-lines ab as))
         (jd (if (omnidiff-dual--session-whole-updates session)
                 jd0
               (omnidiff-engine-refine-multiline-updates jd0 bl al)))
         (align (omnidiff-engine-compute-alignment bl al jd))
         (stops (omnidiff-engine-build-change-stops jd align))
         (folds-p (not (and preserve-cursor (omnidiff-dual--session-editing-p session))))
         (ckinds (when folds-p '(fold fold-nl)))
         (old-snap (omnidiff-dual--session-snapshot session))
         (focus (omnidiff-dual--session-focus session))
         (lm (omnidiff-dual--session-linkmap session)))
    (setf (omnidiff-dual--pane-line-starts bp) bs
          (omnidiff-dual--pane-lines-tick bp) (buffer-chars-modified-tick bb)
          (omnidiff-dual--pane-ov-range bp) nil
          (omnidiff-dual--pane-line-starts ap) as
          (omnidiff-dual--pane-lines-tick ap) (buffer-chars-modified-tick ab)
          (omnidiff-dual--pane-ov-range ap) nil)
    (omnidiff-dual--clear-right-lineno session ab)
    (omnidiff-dual--clear-focus-overlays session)
    (setf (omnidiff-dual--session-snapshot session)
          (make-omnidiff-dual--snapshot
           :json-diff jd :alignment align :stops stops
           :stop-index (if preserve-cursor
                           (omnidiff-dual--snapshot-stop-index old-snap)
                         (if stops 1 0))
           :fold-rev (omnidiff-dual--snapshot-fold-rev old-snap))
          (omnidiff-dual--focus-last-cursor-state focus) nil
          (omnidiff-dual--focus-sync-cache focus) nil
          (omnidiff-linkmap--state-viewport-key lm) nil
          (omnidiff-linkmap--state-base-cache lm) nil
          (omnidiff-linkmap--state-blocks lm) nil
          (omnidiff-linkmap--state-blocks-index lm) nil
          (omnidiff-linkmap--state-hitboxes lm) nil)
    (unless preserve-cursor
      (setf (omnidiff-dual--session-fold-unchanged session)
            (pcase omnidiff-dual-fold-unchanged
              ('nil nil)
              ('auto (> (max (omnidiff-dual--pane-line-count bp)
                             (omnidiff-dual--pane-line-count ap))
                        omnidiff-dual-auto-fold-lines))
              (_ t))))
    (when folds-p
      (omnidiff-dual--clear-overlays bb ckinds)
      (omnidiff-dual--clear-overlays ab ckinds)
      (omnidiff-dual--apply-folds session t)
      (when preserve-cursor
        (when-let* ((abuf (omnidiff-dual--side-buf
                           session (omnidiff-dual--session-active-side session)))
                    (_ (buffer-live-p abuf)))
          (with-current-buffer abuf (omnidiff-dual--expand-fold-at (point))))))
    (omnidiff-dual--position-after-diff
     session stops preserve-cursor initial-side initial-line)
    (when (omnidiff-dual--link-map-active-p session)
      (omnidiff-dual--sync-pane-chrome session)
      (omnidiff-dual--prepare-link-map session))
    (omnidiff-dual--sync-viewport-overlays session)
    (run-hooks 'omnidiff-dual-after-diff-hook)))

(defun omnidiff-dual--snapshot-paths (session &optional tmpdir)
  "Return `(BEFORE-FILE AFTER-FILE TEMP-FILES B-BOM A-BOM)' for SESSION."
  (let* ((bp (omnidiff-dual--session-before-pane session))
         (ap (omnidiff-dual--session-after-pane session))
         (bb (omnidiff-dual--pane-buf bp)) (ab (omnidiff-dual--pane-buf ap))
         (bpath (omnidiff-dual--pane-path bp)) (apath (omnidiff-dual--pane-path ap))
         (bbom (omnidiff-dual--pane-has-bom bp)) (abom (omnidiff-dual--pane-has-bom ap))
         (hint (or (omnidiff-dual--session-display-path session) apath bpath "file"))
         (disk-ok-p (lambda (p b)
                      (and (stringp p)
                           (or (string= p "/dev/null")
                               (and (file-exists-p p)
                                    (or (not (buffer-live-p b))
                                        (not (buffer-modified-p b))))))))
         (bdok (funcall disk-ok-p bpath bb))
         (adok (funcall disk-ok-p apath ab))
         temps)
    (when (and bbom abom)
      (when (and (not adok) bdok (not (string= bpath "/dev/null"))
                 (buffer-live-p bb) (not (omnidiff-dual--buffer-starts-with-bom-p bb)))
        (setq bdok nil))
      (when (and (not bdok) adok (not (string= apath "/dev/null"))
                 (buffer-live-p ab) (not (omnidiff-dual--buffer-starts-with-bom-p ab)))
        (setq adok nil)))
    (cl-flet ((snap (buf path bom dok)
                (cond (dok (cons path (and (not (string= path "/dev/null")) bom)))
                      ((buffer-live-p buf)
                       (let ((f (omnidiff-engine-write-temp-for-buffer
                                 buf (or tmpdir (omnidiff-dual--ensure-tmpdir session)) hint)))
                         (push f temps)
                         (cons f (omnidiff-dual--buffer-starts-with-bom-p buf))))
                      (t (cons "/dev/null" nil)))))
      (condition-case err
          (let ((bs (snap bb bpath bbom bdok))
                (as (snap ab apath abom adok)))
            (list (car bs) (car as) temps (cdr bs) (cdr as)))
        (error (omnidiff-dual--delete-temp-files temps)
               (signal (car err) (cdr err)))))))

(defun omnidiff-dual-session-snapshot-paths (session &optional tmpdir)
  "Return `(BEFORE-FILE AFTER-FILE TEMP-FILES)' for invoking `omnidiff'."
  (seq-take (omnidiff-dual--snapshot-paths session tmpdir) 3))

(defun omnidiff-dual--refresh-async (session)
  "Asynchronously re-run `omnidiff --mode json' for SESSION preserving cursor."
  (let ((bb (omnidiff-dual-session-before-buf session))
        (ab (omnidiff-dual-session-after-buf session)))
    (when (and (memq session omnidiff-dual--sessions)
               (buffer-live-p bb) (buffer-live-p ab))
      (let ((seq (cl-incf (omnidiff-dual--session-request-seq session)))
            (bt (buffer-chars-modified-tick bb))
            (at (buffer-chars-modified-tick ab))
            (proc (omnidiff-dual--session-active-proc session)))
        (when (and proc (process-live-p proc)) (delete-process proc))
        (pcase-let* ((`(,bf ,af ,temps ,bbom ,abom)
                      (omnidiff-dual--snapshot-paths session)))
          (setf (omnidiff-dual--session-active-proc session)
                (condition-case err
                    (omnidiff-engine-run-pair-async
                     bf af
                     (lambda (nd)
                       (omnidiff-dual--delete-temp-files temps)
                       (when (and (memq session omnidiff-dual--sessions)
                                  (= seq (omnidiff-dual--session-request-seq session))
                                  (buffer-live-p bb) (buffer-live-p ab)
                                  (eq bb (omnidiff-dual-session-before-buf session))
                                  (eq ab (omnidiff-dual-session-after-buf session)))
                         (setf (omnidiff-dual--session-active-proc session) nil)
                         (if (and (= bt (buffer-chars-modified-tick bb))
                                  (= at (buffer-chars-modified-tick ab)))
                             (omnidiff-dual--apply-diff session nd t nil nil bbom abom)
                           (omnidiff-dual--refresh-async session))))
                     :preset (omnidiff-dual--session-preset session)
                     :whole-updates (omnidiff-dual--session-whole-updates session)
                     :whole-words (omnidiff-dual--session-whole-words session)
                     :paint-reindent-moves (omnidiff-dual--session-paint-reindent-moves session)
                     :error-callback
                     (lambda (msg)
                       (omnidiff-dual--delete-temp-files temps)
                       (when (and (memq session omnidiff-dual--sessions)
                                  (= seq (omnidiff-dual--session-request-seq session)))
                         (setf (omnidiff-dual--session-active-proc session) nil)
                         (message "OmniDiff refresh failed: %s" msg))))
                  (error (omnidiff-dual--delete-temp-files temps)
                         (signal (car err) (cdr err))))))))))

(defun omnidiff-dual--on-after-save ()
  "Track save mutation and recompute overlays for editable AFTER buffer."
  (when-let* ((s (omnidiff-dual-active-session))
              (_ (eq omnidiff-dual--side 'after)))
    (setf (omnidiff-dual--session-mutated-p s) t
          (omnidiff-dual--pane-has-bom (omnidiff-dual--session-after-pane s))
          (omnidiff-dual--buf-bom-stripped-p (current-buffer)))
    (when (memq omnidiff-dual-live-update '(on-save idle))
      (omnidiff-dual--cancel-timer s 'live)
      (omnidiff-dual--refresh-async s))))

(defun omnidiff-dual--on-after-change (beg _end _len)
  "Mark session mutated and schedule idle refresh after live edits at BEG."
  (when-let* ((s (omnidiff-dual-active-session)))
    (when (and (eq omnidiff-dual--side 'after) (omnidiff-dual--session-editing-p s))
      (when (omnidiff-dual--session-inspect-index s)
        (omnidiff-dual--clear-inspection s))
      (setf (omnidiff-dual--session-mutated-p s) t)
      (let ((sc (omnidiff-dual--session-sync-cache s)))
        (when (and sc (integerp (plist-get sc :bol)) (< beg (plist-get sc :bol)))
          (plist-put sc :bol nil)))
      (when (eq omnidiff-dual-live-update 'idle)
        (omnidiff-dual--cancel-timer s 'live)
        (setf (omnidiff-dual--session-live-timer s)
              (run-with-idle-timer
               (max 0.05 omnidiff-dual-live-delay) nil
               (lambda (sess)
                 (when (omnidiff-dual--session-p sess)
                   (setf (omnidiff-dual--session-live-timer sess) nil)
                   (when (and (memq sess omnidiff-dual--sessions)
                              (omnidiff-dual--session-editing-p sess)
                              (buffer-live-p (omnidiff-dual-session-before-buf sess))
                              (buffer-live-p (omnidiff-dual-session-after-buf sess)))
                     (omnidiff-dual--refresh-async sess))))
               s))))))

(defun omnidiff-dual--restore-windows (wr)
  "Restore saved window configuration or close created tab recorded in WR."
  (let* ((wconf (omnidiff-dual--winrestore-saved-winconf wr))
         (wtab (omnidiff-dual--winrestore-saved-winconf-tab wr))
         (wcf (and (window-configuration-p wconf) (window-configuration-frame wconf)))
         (marker (and wtab (cons 'omnidiff-dual-winconf-id wtab)))
         (same-tab t))
    (when (and marker (frame-live-p wcf) (bound-and-true-p tab-bar-mode))
      (ignore-errors
        (let* ((tabs (tab-bar-tabs wcf))
               (cur (assq 'current-tab tabs)))
          (setq same-tab (and cur (member marker (cdr cur)) t))
          (dolist (tab tabs)
            (setcdr tab (delete marker (cdr tab)))))))
    (cond
     ((omnidiff-dual--winrestore-created-tab-p wr)
      (let* ((cfr (omnidiff-dual--winrestore-created-tab-frame wr))
             (cid (omnidiff-dual--winrestore-created-tab-id wr))
             (fr (if (frame-live-p cfr) cfr (selected-frame))))
        (when (frame-live-p fr)
          (ignore-errors
            (let* ((tabs (tab-bar-tabs fr))
                   (idx (and cid
                             (cl-position-if
                              (lambda (tab)
                                (eql (alist-get 'omnidiff-dual-tab-id (cdr tab)) cid))
                              tabs))))
              (when (and idx (> (length tabs) 1))
                (with-selected-frame fr (tab-bar-close-tab (1+ idx)))))))))
     ((and (window-configuration-p wconf) (eq (selected-frame) wcf) same-tab)
      (ignore-errors (set-window-configuration wconf))))))

(defun omnidiff-dual--teardown (session &optional dying-buf restore-windows)
  "Tear down SESSION, releasing buffers, timers, processes, and temp dirs."
  (unless (omnidiff-dual--session-tearing-down-p session)
    (setf (omnidiff-dual--session-tearing-down-p session) t
          omnidiff-dual--sessions (delq session omnidiff-dual--sessions))
    (omnidiff-dual--clear-inspection session)
    (omnidiff-dual--cancel-timer session 'live)
    (omnidiff-dual--dissolve-stage-atom session)
    (omnidiff-dual--teardown-bridge session)
    (when-let* ((proc (omnidiff-dual--session-active-proc session)))
      (when (process-live-p proc) (delete-process proc))
      (setf (omnidiff-dual--session-active-proc session) nil))
    (omnidiff-dual--clear-focus-overlays session)
    (let ((td (omnidiff-dual--session-tmpdir session)))
      (omnidiff-dual--detach-pane (omnidiff-dual--session-before-pane session) dying-buf)
      (omnidiff-dual--detach-pane (omnidiff-dual--session-after-pane session) dying-buf)
      (setf (omnidiff-dual--session-tmpdir session) nil)
      (when (and td (file-directory-p td))
        (ignore-errors (delete-directory td t))))
    (when restore-windows
      (omnidiff-dual--restore-windows (omnidiff-dual--session-winrestore session)))
    (ignore-errors (omnidiff-dual--invoke-callback session :on-quit))))

(cl-defun omnidiff-dual-close (&optional session (restore-windows t))
  "Close dual SESSION cleanly."
  (when-let* ((ts (or session (omnidiff-dual-active-session))))
    (when (omnidiff-dual--session-p ts)
      (omnidiff-dual--teardown ts nil restore-windows))))

(defun omnidiff-dual--on-kill-buffer ()
  "Tear down active Dual session when one of its attached buffers is killed."
  (when-let* ((s (omnidiff-dual-active-session)))
    (unless (omnidiff-dual--session-tearing-down-p s)
      (omnidiff-dual--teardown s (current-buffer) nil))))

(defun omnidiff-dual--on-mode-change ()
  "Tear down active Dual session when an attached buffer changes major mode."
  (when-let* ((s (omnidiff-dual-active-session)))
    (unless (omnidiff-dual--session-tearing-down-p s)
      (omnidiff-dual--teardown s nil nil))))

(defun omnidiff-dual--step-change (session forward-p)
  "Jump to the next (FORWARD-P) or previous change stop in SESSION."
  (let ((stops (omnidiff-dual--session-stops session)))
    (if (null stops)
        (progn (message "No changes in this diff") nil)
      (let* ((len (length stops))
             (side (or omnidiff-dual--side (omnidiff-dual--session-active-side session)))
             (pane (omnidiff-dual--pane session side))
             (buf (omnidiff-dual--pane-buf pane))
             (align (omnidiff-dual--session-alignment session))
             (rc (omnidiff-dual--point-to-row-byte-col
                  buf (omnidiff-dual--pane-line-starts pane)
                  (with-current-buffer buf (point))
                  (omnidiff-dual--pane-lines-tick pane)))
             (cur (omnidiff-dual--find-stop-at session side (car rc) (cdr rc)))
             wrapped
             (tidx (if cur
                       (let ((i (omnidiff-change-stop-index cur)))
                         (if forward-p
                             (if (>= i len) (progn (setq wrapped 'first) 1) (1+ i))
                           (if (<= i 1) (progn (setq wrapped 'last) len) (1- i))))
                     (let* ((r (car rc)) (c (cdr rc))
                            (ck (if (eq side 'after)
                                    (list r (omnidiff-engine-map-row align 'after r) c)
                                  (list (omnidiff-engine-map-row align 'before r) r c)))
                            (ap (cl-position-if
                                 (lambda (st)
                                   (omnidiff-engine-stop-key-less-p
                                    ck (omnidiff-engine-stop-sort-key st align)))
                                 stops)))
                       (if forward-p
                           (if ap (1+ ap) (setq wrapped 'first) 1)
                         (cond ((null ap) len)
                               ((= ap 0) (setq wrapped 'last) len)
                               (t ap))))))
             (target (omnidiff-dual--nth-stop session tidx))
             (ft (plist-get (omnidiff-dual--session-nav-callbacks session) :file-total)))
        (setf (omnidiff-dual--session-active-side session) side
              (omnidiff-dual--session-last-jump session) nil)
        (omnidiff-dual--goto-stop session target t t)
        (when wrapped
          (message "Wrapped to %s change (%d/%d)%s"
                   (if (eq wrapped 'first) "first" "last") tidx len
                   (if (and (integerp ft) (> ft 1))
                       (if (eq wrapped 'first)
                           " — ] for next file"
                         " — [ for previous file")
                     "")))
        target))))

(defun omnidiff-dual-jump-counterpart ()
  "Expand fold banner at point, or jump to counterpart in the opposite pane."
  (interactive)
  (let ((s (omnidiff-dual--require-session)))
    (if (omnidiff-dual--expand-fold-at (point))
        (progn (message "Expanded fold") 'expanded-fold)
      (let* ((side (or omnidiff-dual--side (omnidiff-dual--session-active-side s)))
             (other (omnidiff-dual--other-side side))
             (p (omnidiff-dual--pane s side))
             (op (omnidiff-dual--pane s other))
             (ob (omnidiff-dual--pane-buf op))
             (ost (omnidiff-dual--pane-line-starts op))
             (otk (omnidiff-dual--pane-lines-tick op))
             (pos (point))
             (rc (omnidiff-dual--point-to-row-byte-col
                  (omnidiff-dual--pane-buf p)
                  (omnidiff-dual--pane-line-starts p)
                  pos
                  (omnidiff-dual--pane-lines-tick p)))
             (row (car rc)) (bcol (cdr rc))
             (focus (omnidiff-dual--session-focus s))
             (pstate (omnidiff-dual--focus-phantom-state focus))
             (ph-here (and pstate (eq (nth 1 pstate) side) (eql (nth 2 pstate) row)
                           pstate))
             (tab-p (or (memq last-input-event '(?\t tab))
                        (member (this-command-keys-vector) '([?\t] [tab]))))
             (hk (omnidiff-engine-hunk-at (omnidiff-dual--side-json s side) row bcol))
             (lj (omnidiff-dual--session-last-jump s))
             (ds other) dp (rec t))
        (if (and ph-here tab-p (not (nth 5 ph-here)))
            (let ((next-ph (list (nth 0 ph-here) side row
                                 (not (nth 3 ph-here))
                                 (nth 4 ph-here) (nth 5 ph-here))))
              (setf (omnidiff-dual--focus-phantom-state focus) next-ph)
              (omnidiff-dual--sync-phantom-overlay
               s focus ph-here next-ph
               (omnidiff-dual--pane-buf p)
               (omnidiff-dual--pane-line-starts p)
               (omnidiff-dual--pane-lines-tick p))
              'toggled-phantom)
          (cond
           ((and lj (eq side (nth 2 lj)) (= pos (nth 3 lj)))
            (setq ds (nth 0 lj) dp (nth 1 lj) rec nil))
           (ph-here
            (let ((pr (omnidiff-change-stop-range (car ph-here))))
              (setq dp (omnidiff-dual--row-byte-col-to-point
                        ob ost (omnidiff-json-range-start-row pr)
                        (omnidiff-json-range-start-col pr) otk))))
           (hk
            (let* ((stop (omnidiff-dual--find-stop-at
                          s side row bcol (omnidiff-json-hunk-operation hk)))
                   (cp (omnidiff-dual--target-at-row s side hk row stop)))
              (setq dp (omnidiff-dual--row-byte-col-to-point
                        ob ost (omnidiff-json-range-start-row cp)
                        (omnidiff-json-range-start-col cp) otk))))
           (t
            (setq dp (omnidiff-dual--row-byte-col-to-point
                      ob ost
                      (omnidiff-engine-map-row (omnidiff-dual--session-alignment s) side row)
                      0 otk))))
          (when (and dp (buffer-live-p (omnidiff-dual--side-buf s ds)))
            (setf (omnidiff-dual--session-last-jump s) (when rec (list side pos ds dp)))
            (omnidiff-dual--focus-side s ds)
            (with-current-buffer (omnidiff-dual--side-buf s ds)
              (omnidiff-dual--expand-fold-at dp)
              (goto-char dp)
              (ignore-errors (recenter)))
            (omnidiff-dual--sync-focus-and-counterpart s nil t t)
            (cons ds dp)))))))

(defun omnidiff-dual-switch-pane ()
  "Switch focus to the opposite pane (or flip side in single layout)."
  (interactive)
  (let* ((s (omnidiff-dual--require-session))
         (next (omnidiff-dual--other-side
                (or omnidiff-dual--side (omnidiff-dual--session-active-side s)))))
    (omnidiff-dual--focus-side s next)
    (omnidiff-dual--sync-focus-and-counterpart s nil nil)
    next))

(defun omnidiff-dual-next-change ()
  "Jump to the next semantic change stop across both panes."
  (interactive)
  (omnidiff-dual--step-change (omnidiff-dual--require-session) t))

(defun omnidiff-dual-prev-change ()
  "Jump to the previous semantic change stop across both panes."
  (interactive)
  (omnidiff-dual--step-change (omnidiff-dual--require-session) nil))

(defun omnidiff-dual-refresh ()
  "Refresh the current comparison, including Git revisions when linked."
  (interactive)
  (let ((s (omnidiff-dual--require-session)))
    (if (and (not (omnidiff-dual--session-editing-p s))
             (plist-get (omnidiff-dual--session-nav-callbacks s) :refresh))
        (omnidiff-dual--invoke-callback s :refresh)
      (omnidiff-dual--refresh-async s))))

(defun omnidiff-dual-quit ()
  "Close the current OmniDiff dual viewer session cleanly."
  (interactive)
  (omnidiff-dual-close (omnidiff-dual--require-session) t))

(defun omnidiff-dual-cycle-preset ()
  "Cycle verbosity preset (`minimal' -> `extended' -> `default') and recompute."
  (interactive)
  (let* ((s (omnidiff-dual--require-session))
         (next (pcase (omnidiff-dual--session-preset s)
                 ('minimal 'extended)
                 ((or 'extended 'full) 'default)
                 (_ 'minimal))))
    (setf (omnidiff-dual--session-preset s) next)
    (omnidiff-dual--refresh-headers s)
    (omnidiff-dual--refresh-async s)
    (message "OmniDiff preset: %s" next)
    next))

(defun omnidiff-dual-toggle-link-map-moves ()
  "Toggle visibility of `move' arcs in the SVG link map."
  (interactive)
  (setq omnidiff-dual-link-map-show-moves (not omnidiff-dual-link-map-show-moves))
  (omnidiff-dual--refresh-link-maps)
  (message "OmniDiff link map moves: %s"
           (if omnidiff-dual-link-map-show-moves "on" "off"))
  omnidiff-dual-link-map-show-moves)

(defun omnidiff-dual-next-file ()
  "Step to the next file via `:next-file' callback."
  (interactive)
  (omnidiff-dual--invoke-callback
   (omnidiff-dual--require-session) :next-file "No next file callback configured"))

(defun omnidiff-dual-prev-file ()
  "Step to the previous file via `:prev-file' callback."
  (interactive)
  (omnidiff-dual--invoke-callback
   (omnidiff-dual--require-session) :prev-file "No previous file callback configured"))

(defun omnidiff-dual-open-overview ()
  "Open multi-file overview via `:open-overview' callback."
  (interactive)
  (omnidiff-dual--invoke-callback
   (omnidiff-dual--require-session) :open-overview "No overview callback configured"))

(defun omnidiff-dual-stage-file ()
  "Stage the entire file via the session's `:stage-file' callback."
  (interactive)
  (omnidiff-dual--review-action :stage-file "Staging this file"))

(defun omnidiff-dual-unstage-file ()
  "Unstage the entire file via the session's `:unstage-file' callback."
  (interactive)
  (omnidiff-dual--review-action :unstage-file "Unstaging this file"))

(defun omnidiff-dual-review-hunk ()
  "Return to the corresponding Magit hunk for review, without staging."
  (interactive)
  (omnidiff-dual--review-action :review-hunk "Reviewing this hunk in Magit"))

(defun omnidiff-dual-toggle-fold ()
  "Toggle folding of unchanged line runs in both panes."
  (interactive)
  (let* ((s (omnidiff-dual--require-session))
         (next (not (omnidiff-dual--session-fold-unchanged s)))
         (lm (omnidiff-dual--session-linkmap s)))
    (setf (omnidiff-dual--session-fold-unchanged s) next
          (omnidiff-dual--session-sync-cache s) nil
          (omnidiff-linkmap--state-viewport-key lm) nil
          (omnidiff-linkmap--state-base-cache lm) nil)
    (cl-incf (omnidiff-dual--session-fold-rev s))
    (omnidiff-dual--apply-folds s)
    (when (omnidiff-dual--link-map-active-p s)
      (omnidiff-dual--schedule-link-map-update s 0))
    (message "OmniDiff unchanged folding: %s" (if next "on" "off"))
    next))

(defun omnidiff-dual-toggle-whole-updates ()
  "Toggle `--whole-updates' and recompute overlays."
  (interactive)
  (let* ((s (omnidiff-dual--require-session))
         (next (not (omnidiff-dual--session-whole-updates s))))
    (setf (omnidiff-dual--session-whole-updates s) next)
    (omnidiff-dual--refresh-headers s)
    (omnidiff-dual--refresh-async s)
    (message "OmniDiff --whole-updates: %s" (if next "on" "off"))
    next))

(defun omnidiff-dual-toggle-whole-words ()
  "Toggle `--whole-words' and recompute overlays."
  (interactive)
  (let* ((s (omnidiff-dual--require-session))
         (next (not (omnidiff-dual--session-whole-words s))))
    (setf (omnidiff-dual--session-whole-words s) next)
    (omnidiff-dual--refresh-headers s)
    (omnidiff-dual--refresh-async s)
    (message "OmniDiff --whole-words: %s" (if next "on" "off"))
    next))

(defun omnidiff-dual-toggle-paint-reindent-moves ()
  "Toggle `--paint-reindent-moves' and recompute."
  (interactive)
  (let* ((s (omnidiff-dual--require-session))
         (next (not (omnidiff-dual--session-paint-reindent-moves s))))
    (setf (omnidiff-dual--session-paint-reindent-moves s) next)
    (omnidiff-dual--refresh-headers s)
    (omnidiff-dual--refresh-async s)
    (message "OmniDiff --paint-reindent-moves: %s" (if next "on" "off"))
    next))

(defun omnidiff-dual-toggle-syntax ()
  "Toggle native `font-lock-mode' syntax highlighting on both panes."
  (interactive)
  (let* ((s (omnidiff-dual--require-session))
         (next (not (omnidiff-dual--session-show-syntax s))))
    (setf (omnidiff-dual--session-show-syntax s) next)
    (dolist (side '(before after))
      (let* ((pane (omnidiff-dual--pane s side))
             (buf (omnidiff-dual--pane-buf pane)))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (if next
                (when (or (not (omnidiff-dual--pane-owns-buf-p pane))
                          (<= (buffer-size) omnidiff-dual-syntax-max-bytes))
                  (ignore-errors
                    (font-lock-mode 1)
                    (when noninteractive (font-lock-ensure))))
              (ignore-errors (font-lock-mode -1) (font-lock-unfontify-buffer)))))))
    (message "OmniDiff syntax highlighting: %s" (if next "on" "off"))
    next))

(defun omnidiff-dual-toggle-counterpart-highlight ()
  "Toggle counterpart cross-highlight overlays."
  (interactive)
  (let* ((s (omnidiff-dual--require-session))
         (next (not (omnidiff-dual--session-show-cross-highlight s))))
    (setf (omnidiff-dual--session-show-cross-highlight s) next
          (omnidiff-dual--session-sync-cache s) nil)
    (omnidiff-dual--sync-focus-and-counterpart s nil nil)
    (message "OmniDiff counterpart highlight: %s" (if next "on" "off"))
    next))

(defun omnidiff-dual-toggle-minimap ()
  "Toggle the header-line change-distribution minimap."
  (interactive)
  (let* ((s (omnidiff-dual--require-session))
         (next (not (omnidiff-dual--session-show-minimap s))))
    (setf (omnidiff-dual--session-show-minimap s) next)
    (omnidiff-dual--refresh-headers s)
    (message "OmniDiff minimap: %s" (if next "on" "off"))
    next))

(defun omnidiff-dual-toggle-reviewed ()
  "Toggle reviewed status for the current file in the linked Overview buffer."
  (interactive)
  (let* ((s (omnidiff-dual--require-session))
         (nav (omnidiff-dual--session-nav-callbacks s)))
    (unless (functionp (plist-get nav :toggle-reviewed))
      (user-error "Review tracking requires a linked multi-file Overview session"))
    (let* ((disp (or (omnidiff-dual--session-display-path s) "file"))
           (st (omnidiff-dual--invoke-callback s :toggle-reviewed))
           (pfn (plist-get nav :review-progress))
           (prog (when (functionp pfn) (funcall pfn)))
           (rev (or (car-safe prog) 0))
           (tot (or (cdr-safe prog) 0)))
      (if st
          (let ((mv (when (functionp (plist-get nav :next-unreviewed))
                      (omnidiff-dual--invoke-callback s :next-unreviewed))))
            (omnidiff-dual--refresh-headers s)
            (cond (mv (message "Reviewed %s (%d/%d) · next: %s" disp rev tot
                               (if (stringp mv)
                                   mv
                                 (or (omnidiff-dual--session-display-path s) ""))))
                  ((< rev tot)
                   (message "Reviewed %s (%d/%d) · O: review remaining files in Overview"
                            disp rev tot))
                  (t (message "All files reviewed (%d/%d)" rev tot))))
        (omnidiff-dual--refresh-headers s)
        (message "Unmarked %s (%d/%d reviewed)" disp rev tot))
      st)))

(defun omnidiff-dual-toggle-link-map ()
  "Toggle the center SVG Bezier link map between dual panes."
  (interactive)
  (let* ((s (omnidiff-dual--require-session))
         (lm (omnidiff-dual--session-linkmap s))
         (next (not (omnidiff-linkmap--state-show-p lm))))
    (setf (omnidiff-linkmap--state-show-p lm) next
          (omnidiff-linkmap--state-viewport-key lm) nil
          (omnidiff-linkmap--state-base-cache lm) nil)
    (omnidiff-dual--apply-layout s)
    (omnidiff-dual--apply-side-overlays s 'after t)
    (message "OmniDiff link map: %s%s" (if next "on" "off")
             (cond ((not next) "")
                   ((not (omnidiff-dual--link-map-capable-p)) " (requires GUI with SVG)")
                   ((not (eq (omnidiff-dual--effective-layout s) 'dual))
                    " (active in dual layout)")
                   (t "")))
    next))

(defun omnidiff-dual-toggle-edit ()
  "Toggle live edit mode on the editable AFTER buffer."
  (interactive)
  (let* ((s (omnidiff-dual--require-session))
         (ab (omnidiff-dual-session-after-buf s)))
    (unless (and (omnidiff-dual--session-editable-after-p s) (buffer-live-p ab))
      (user-error "AFTER pane is not backed by an editable buffer"))
    (let ((on (not (omnidiff-dual--session-editing-p s))))
      (unless on (omnidiff-dual--cancel-timer s 'live))
      (setf (omnidiff-dual--session-editing-p s) on
            (omnidiff-dual--session-sync-cache s) nil)
      (when on (omnidiff-dual--focus-side s 'after))
      (with-current-buffer ab
        (if on
            (progn
              (omnidiff-dual-mode -1)
              (setq buffer-read-only nil)
              (omnidiff-dual-edit-mode 1)
              (add-hook 'after-save-hook #'omnidiff-dual--on-after-save nil t)
              (add-hook 'after-change-functions #'omnidiff-dual--on-after-change nil t))
          (remove-hook 'after-change-functions #'omnidiff-dual--on-after-change t)
          (omnidiff-dual-edit-mode -1)
          (setq buffer-read-only t)
          (omnidiff-dual-mode 1)))
      (omnidiff-dual--refresh-headers s)
      (unless on (omnidiff-dual--refresh-async s))
      (message "%s" (if on
                        "OmniDiff live edit mode (C-c C-c to return to review)"
                      "OmniDiff review mode"))
      on)))

(defun omnidiff-dual--line-bounds (buf starts n r0 r1)
  "Return `(BEG . END)' character bounds in BUF for rows R0..R1 without final NL."
  (let* ((beg (aref starts r0))
         (end (if (< (1+ r1) n)
                  (1- (aref starts (1+ r1)))
                (with-current-buffer buf
                  (save-restriction
                    (widen)
                    (let ((pm (point-max)))
                      (if (and (> pm beg) (eq (char-before pm) ?\n))
                          (1- pm)
                        pm)))))))
    (cons beg (max beg end))))

(defun omnidiff-dual--find-revert-stop (session side row bcol)
  "Find the change stop at (SIDE, ROW, BCOL), or nearest stop covering ROW."
  (or (omnidiff-dual--find-stop-at session side row bcol)
      (let (best
            (bd most-positive-fixnum))
        (dolist (st (omnidiff-dual--session-stops session) best)
          (let ((r (cond ((eq (omnidiff-change-stop-side st) side)
                          (omnidiff-change-stop-range st))
                         ((eq (omnidiff-change-stop-counterpart-side st) side)
                          (omnidiff-change-stop-counterpart-range st)))))
            (when-let* ((lr (omnidiff-engine-range-last-row r))
                        (sr (omnidiff-json-range-start-row r))
                        (_ (and (<= sr row) (<= row lr))))
              (let ((d (if (= sr row)
                           (abs (- (omnidiff-json-range-start-col r) bcol))
                         0)))
                (when (< d bd) (setq best st bd d)))))))))

(defun omnidiff-dual--plan-unpaired-revert (session stop bb ab bs as nb na)
  "Plan revert action for unpaired STOP without a non-empty counterpart range."
  (let* ((align (omnidiff-dual--session-alignment session))
         (sside (omnidiff-change-stop-side stop))
         (rng (omnidiff-change-stop-range stop))
         (cps (omnidiff-change-stop-counterpart-side stop))
         (aft (eq sside 'after))
         (sb (if aft ab bb))
         (ss (if aft as bs))
         (sn (if aft na nb))
         (dn (if aft nb na))
         (r0 (omnidiff-json-range-start-row rng))
         (r1 (or (omnidiff-engine-range-last-row rng sn) r0))
         (dir (when (and (= r0 r1) (or aft (eq cps 'after)))
                (omnidiff-engine-alignment-direct-anchor align sside r0))))
    (if (and (integerp dir) (< dir dn))
        (if aft
            (list :kind 'replace :a0 r0 :a1 r0 :b0 dir :b1 dir)
          (list :kind 'replace :a0 dir :a1 dir :b0 r0 :b1 r0))
      (pcase-let* ((`(,pr . ,nx)
                    (omnidiff-engine-alignment-surrounding-anchors align sside r0 r1))
                   (b0 (if pr (1+ (car pr)) 0))
                   (b1 (if nx (1- (car nx)) (1- nb)))
                   (a0 (if pr (1+ (cdr pr)) 0))
                   (a1 (if nx (1- (cdr nx)) (1- na)))
                   (s0 (if aft a0 b0)) (s1 (if aft a1 b1))
                   (d0 (if aft b0 a0)) (d1 (if aft b1 a1))
                   (pp (or (> (omnidiff-json-range-start-col rng) 0)
                           (and (= (omnidiff-json-range-end-row rng) r1)
                                (let ((b (omnidiff-dual--line-bounds sb ss sn r1 r1)))
                                  (< (omnidiff-json-range-end-col rng)
                                     (with-current-buffer sb
                                       (save-restriction
                                         (widen)
                                         (string-bytes
                                          (buffer-substring-no-properties (car b) (cdr b)))))))))))
        (cond
         ((and pp (<= d0 d1))
          (let* ((full (and (= s0 r0) (= s1 r1)))
                 (dm (unless full
                       (omnidiff-dual--clamp
                        (omnidiff-engine-map-row align sside r0) d0 d1)))
                 (o0 (if full d0 dm))
                 (o1 (if full d1 dm)))
            (if aft
                (list :kind 'replace :a0 r0 :a1 r1 :b0 o0 :b1 o1)
              (list :kind 'replace :a0 o0 :a1 o1 :b0 r0 :b1 r1))))
         ((and pp aft)
          (omnidiff-dual--plan-partial-after-revert session stop rng r0 r1))
         (pp
          (user-error "%s"
                      (concat "Cannot revert partial change on an unaligned/moved line "
                              "automatically (use e to edit)")))
         (aft (list :kind 'delete :a0 r0 :a1 r1))
         (t
          (let ((ir (cond ((<= na 0) 0)
                          ((> a0 a1) (if nx (cdr nx) na))
                          (t (omnidiff-dual--clamp
                              (+ a0 (round (* (float (max 0 (- r0 b0))) (1+ (- a1 a0)))
                                           (max 1 (1+ (- b1 b0)))))
                              a0 (if nx (cdr nx) na))))))
            (list :kind 'insert :insert-row ir :b0 r0 :b1 r1))))))))

(defun omnidiff-dual--plan-partial-after-revert (session stop rng r0 r1)
  "Plan partial single-line AFTER insert deletion, or refuse non-insert edits."
  (let (subs non-ins)
    (when (= r0 r1)
      (let ((sc (omnidiff-json-range-start-col rng))
            (ec (omnidiff-json-range-end-col rng)))
        (dolist (h (when-let* ((aj (omnidiff-dual--side-json session 'after)))
                     (omnidiff-json-side-hunks aj)))
          (let ((op (omnidiff-json-hunk-operation h))
                (hr (omnidiff-json-hunk-range h)))
            (when (and (not (eq op 'move))
                       (= (omnidiff-json-range-start-row hr) r0)
                       (= (omnidiff-json-range-end-row hr) r0)
                       (>= (omnidiff-json-range-start-col hr) sc)
                       (<= (omnidiff-json-range-end-col hr) ec))
              (if (eq op 'insert) (push hr subs) (setq non-ins t)))))))
    (if (and (= r0 r1) (eq (omnidiff-change-stop-operation stop) 'insert) (not non-ins))
        (list :kind 'delete-ranges :ranges (or (nreverse subs) (list rng)))
      (user-error "Cannot revert partial change on an unaligned/moved line automatically (use e to edit)"))))

(defun omnidiff-dual--span-revert-needed-p (session side r0 r1 rng)
  "Return `:surgical' if ROW R0..R1 has unrelated hunks cleanly outside RNG."
  (let ((js (omnidiff-dual--side-json session side))
        (sc (omnidiff-json-range-start-col rng))
        (ec (omnidiff-json-range-end-col rng))
        foreign overlap-move non-upd)
    (dolist (h (and js (omnidiff-json-side-hunks js)))
      (let* ((hr (omnidiff-json-hunk-range h))
             (hsr (omnidiff-json-range-start-row hr))
             (hlr (omnidiff-engine-range-last-row hr)))
        (when (and hlr (<= hsr r1) (<= r0 hlr))
          (let ((hsc (omnidiff-json-range-start-col hr))
                (hec (omnidiff-json-range-end-col hr))
                (op (omnidiff-json-hunk-operation h)))
            (cond
             ((eq op 'move)
              (setq foreign t)
              (when (or (/= r0 r1) (/= hsr hlr)
                        (and (< hsc ec) (< sc hec)))
                (setq overlap-move t)))
             ((or (< hsr r0) (> hlr r1) (< hsc sc) (> hec ec))
              (setq foreign t))
             ((not (eq op 'update))
              (setq non-upd t)))))))
    (cond (overlap-move :overlap-move)
          (foreign :surgical)
          (non-upd :has-ins-del))))

(defun omnidiff-dual--unpainted-surround-differs-p (session b0 br a0 ar)
  "Return non-nil when single-line text outside BR on B0 and AR on A0 differs."
  (let ((bl (omnidiff-dual-pane-line-string (omnidiff-dual--session-before-pane session) b0))
        (al (omnidiff-dual-pane-line-string (omnidiff-dual--session-after-pane session) a0)))
    (when (and bl al)
      (let ((bsp (omnidiff-engine-range-row-char-span br b0 bl t))
            (asp (omnidiff-engine-range-row-char-span ar a0 al t)))
        (and bsp asp
             (or (not (equal (substring bl 0 (car bsp)) (substring al 0 (car asp))))
                 (not (equal (substring bl (cdr bsp)) (substring al (cdr asp))))))))))

(defun omnidiff-dual--plan-revert (session stop bb ab bs as nb na)
  "Compute a pure revert plan plist for STOP against BEFORE/AFTER buffers."
  (let ((sside (omnidiff-change-stop-side stop))
        (rng (omnidiff-change-stop-range stop))
        (cpr (omnidiff-change-stop-counterpart-range stop)))
    (if (and cpr (omnidiff-engine-range-last-row cpr))
        (let* ((ar (if (eq sside 'after) rng cpr))
               (br (if (eq sside 'before) rng cpr))
               (a0 (omnidiff-json-range-start-row ar))
               (a1 (or (omnidiff-engine-range-last-row ar na) a0))
               (b0 (omnidiff-json-range-start-row br))
               (b1 (or (omnidiff-engine-range-last-row br nb) b0))
               (ak (omnidiff-dual--span-revert-needed-p session 'after a0 a1 ar))
               (bk (omnidiff-dual--span-revert-needed-p session 'before b0 b1 br)))
          (cond
           ((or (eq ak :overlap-move) (eq bk :overlap-move))
            (user-error "Cannot revert edit overlapping a moved span automatically (use e to edit)"))
           ((and (= a0 a1) (= b0 b1)
                 (= a0 (omnidiff-json-range-end-row ar))
                 (= b0 (omnidiff-json-range-end-row br))
                 (or (eq ak :surgical) (eq bk :surgical)
                     (and (not (eq ak :has-ins-del))
                          (not (eq bk :has-ins-del))
                          (omnidiff-dual--unpainted-surround-differs-p session b0 br a0 ar))))
            (list :kind 'replace-span :a-range ar :b-range br))
           (t
            (list :kind 'replace :a0 a0 :a1 a1 :b0 b0 :b1 b1))))
      (omnidiff-dual--plan-unpaired-revert session stop bb ab bs as nb na))))

(defun omnidiff-dual--apply-replace-span (plan bb ab bs as atk)
  "Replace exact byte span `:a-range' in AB with `:b-range' from BB."
  (let* ((ar (plist-get plan :a-range))
         (br (plist-get plan :b-range))
         (abeg (omnidiff-dual--row-byte-col-to-point
                ab as (omnidiff-json-range-start-row ar)
                (omnidiff-json-range-start-col ar) atk))
         (aend (omnidiff-dual--row-byte-col-to-point
                ab as (omnidiff-json-range-end-row ar)
                (omnidiff-json-range-end-col ar) atk))
         (bbeg (omnidiff-dual--row-byte-col-to-point
                bb bs (omnidiff-json-range-start-row br)
                (omnidiff-json-range-start-col br)))
         (bend (omnidiff-dual--row-byte-col-to-point
                bb bs (omnidiff-json-range-end-row br)
                (omnidiff-json-range-end-col br)))
         (rep (with-current-buffer bb
                (save-restriction
                  (widen)
                  (buffer-substring-no-properties bbeg (max bbeg bend))))))
    (omnidiff-dual--expand-fold-at abeg)
    (goto-char abeg)
    (delete-region abeg (max abeg aend))
    (insert rep)
    abeg))

(defun omnidiff-dual--apply-revert-plan (plan bb ab bs as atk nb na)
  "Execute revert PLAN on editable AFTER buffer AB using BEFORE text from BB."
  (let ((b-nl (with-current-buffer bb
                (save-restriction
                  (widen)
                  (and (> (point-max) (point-min)) (eq (char-before (point-max)) ?\n)))))
        (a-bstr (omnidiff-dual--buf-bom-stripped-p ab))
        edit-pos)
    (cl-flet ((btxt (b0 b1)
                (let* ((b (omnidiff-dual--line-bounds bb bs nb b0 b1))
                       (raw (with-current-buffer bb
                              (save-restriction
                                (widen)
                                (buffer-substring-no-properties (car b) (cdr b))))))
                  (if (and (= b0 0) a-bstr) (omnidiff-dual--strip-bom raw) raw))))
      (with-current-buffer ab
        (save-restriction
          (widen)
          (undo-boundary)
          (let ((inhibit-read-only t))
            (pcase (plist-get plan :kind)
              ('replace
               (let ((b (omnidiff-dual--line-bounds
                         ab as na (plist-get plan :a0) (plist-get plan :a1))))
                 (omnidiff-dual--expand-fold-at (car b))
                 (goto-char (car b))
                 (delete-region (car b) (cdr b))
                 (insert (btxt (plist-get plan :b0) (plist-get plan :b1)))
                 (setq edit-pos (car b))))
              ('replace-span
               (setq edit-pos (omnidiff-dual--apply-replace-span plan bb ab bs as atk)))
              ('delete
               (let* ((a0 (plist-get plan :a0))
                      (a1 (plist-get plan :a1))
                      (beg (aref as a0))
                      (dbeg beg)
                      (dend (cond ((< (1+ a1) na) (aref as (1+ a1)))
                                  ((= a0 0) (point-max))
                                  (t (unless (and (> nb 0) b-nl)
                                       (setq dbeg (max (point-min) (1- beg))))
                                     (point-max)))))
                 (omnidiff-dual--expand-fold-at dbeg)
                 (delete-region dbeg dend)
                 (setq edit-pos (min dbeg (point-max)))))
              ('delete-ranges
               (dolist (reg (sort
                             (cl-loop for r in (plist-get plan :ranges)
                                      for b = (omnidiff-dual--row-byte-col-to-point
                                               ab as (omnidiff-json-range-start-row r)
                                               (omnidiff-json-range-start-col r) atk)
                                      for e = (omnidiff-dual--row-byte-col-to-point
                                               ab as (omnidiff-json-range-end-row r)
                                               (omnidiff-json-range-end-col r) atk)
                                      when (< b e) collect (cons b e))
                             (lambda (x y) (> (car x) (car y)))))
                 (omnidiff-dual--expand-fold-at (car reg))
                 (delete-region (car reg) (cdr reg))
                 (setq edit-pos (car reg))))
              ('insert
               (let* ((b0 (plist-get plan :b0))
                      (b1 (plist-get plan :b1))
                      (irow (plist-get plan :insert-row))
                      (txt (btxt b0 b1))
                      (bnl (or (< (1+ b1) nb) b-nl)))
                 (cond
                  ((<= na 0)
                   (goto-char (point-min))
                   (setq edit-pos (point))
                   (insert txt)
                   (when bnl (insert "\n")))
                  ((< irow na)
                   (let ((pos (aref as irow)))
                     (omnidiff-dual--expand-fold-at pos)
                     (goto-char pos)
                     (setq edit-pos pos)
                     (insert txt "\n")))
                  (t
                   (goto-char (point-max))
                   (unless (and (> (point-max) (point-min))
                                (eq (char-before (point-max)) ?\n))
                     (insert "\n"))
                   (setq edit-pos (point))
                   (insert txt)
                   (when bnl (insert "\n"))))))))
          (undo-boundary)
          (when edit-pos
            (goto-char (omnidiff-dual--clamp edit-pos (point-min) (point-max)))))))))

(defun omnidiff-dual-revert-change ()
  "Revert the semantic change stop at point into the editable AFTER buffer."
  (interactive)
  (let* ((s (omnidiff-dual--require-session))
         (bp (omnidiff-dual--session-before-pane s))
         (ap (omnidiff-dual--session-after-pane s))
         (bb (omnidiff-dual--pane-buf bp)) (ab (omnidiff-dual--pane-buf ap))
         (bs (omnidiff-dual--pane-line-starts bp)) (as (omnidiff-dual--pane-line-starts ap))
         (btk (omnidiff-dual--pane-lines-tick bp)) (atk (omnidiff-dual--pane-lines-tick ap)))
    (unless (and (omnidiff-dual--session-editable-after-p s)
                 (buffer-live-p ab) (buffer-live-p bb))
      (user-error "AFTER pane is not backed by an editable buffer"))
    (when-let* ((proc (omnidiff-dual--session-active-proc s)))
      (when (process-live-p proc)
        (user-error "Diff refresh is in progress; wait a moment before reverting")))
    (unless (and (omnidiff-dual--starts-ok-p bb bs btk)
                 (omnidiff-dual--starts-ok-p ab as atk))
      (user-error "Diff is out of date; press g (or C-c C-r) to refresh before reverting"))
    (let* ((side (or omnidiff-dual--side (omnidiff-dual--session-active-side s)))
           (pane (omnidiff-dual--pane s side))
           (buf (omnidiff-dual--pane-buf pane))
           (rc (omnidiff-dual--point-to-row-byte-col
                buf (omnidiff-dual--pane-line-starts pane)
                (with-current-buffer buf (point))
                (omnidiff-dual--pane-lines-tick pane)))
           (row (car rc)) (bcol (cdr rc))
           (nb (omnidiff-dual--logical-line-count bb bs))
           (na (omnidiff-dual--logical-line-count ab as))
           (stop (omnidiff-dual--find-revert-stop s side row bcol)))
      (unless stop
        (user-error "No change stop at point (use n/p to jump to a change)"))
      (when (or (eq (omnidiff-change-stop-operation stop) 'move)
                (when-let* ((raw (omnidiff-engine-hunk-at
                                  (omnidiff-dual--side-json s side) row bcol)))
                  (eq (omnidiff-json-hunk-operation raw) 'move)))
        (user-error "%s"
                    (concat "Cannot revert a moved block automatically "
                            "(press RET to inspect counterpart, or e to edit)")))
      (let ((plan (omnidiff-dual--plan-revert s stop bb ab bs as nb na)))
        (omnidiff-dual--apply-revert-plan plan bb ab bs as atk nb na)
        (omnidiff-dual--cancel-timer s 'live)
        (setf (omnidiff-dual--session-mutated-p s) t
              (omnidiff-dual--session-last-jump s) nil)
        (omnidiff-dual--refresh-async s)
        (message "Reverted change %d/%d (%s)%s"
                 (omnidiff-change-stop-index stop)
                 (length (omnidiff-dual--session-stops s))
                 (omnidiff-change-stop-operation stop)
                 (if (omnidiff-dual--session-editing-p s) "" " — u to undo"))
        plan))))

(defun omnidiff-dual-undo ()
  "Undo the last edit or revert in the editable AFTER buffer and refresh."
  (interactive)
  (let* ((s (omnidiff-dual--require-session))
         (ab (omnidiff-dual-session-after-buf s)))
    (unless (and (omnidiff-dual--session-editable-after-p s) (buffer-live-p ab))
      (user-error "AFTER pane is not backed by an editable buffer"))
    (with-current-buffer ab
      (when (eq buffer-undo-list t)
        (user-error "Undo is disabled in AFTER buffer"))
      (omnidiff-dual--expand-fold-at (point))
      (let ((inhibit-read-only t)
            (last-command (if (eq last-command 'omnidiff-dual-undo) 'undo last-command)))
        (undo-only 1)))
    (omnidiff-dual--cancel-timer s 'live)
    (setf (omnidiff-dual--session-mutated-p s) t
          (omnidiff-dual--session-last-jump s) nil)
    (omnidiff-dual--refresh-async s)
    (message "Undid last change in AFTER buffer")
    t))

(defun omnidiff-dual--menu-toggle-desc (label getter)
  "Format transient toggle description LABEL with current on/off via GETTER."
  (let ((s (omnidiff-dual-active-session)))
    (format "%s [%s]" label (if (and s (funcall getter s)) "on" "off"))))

(transient-define-prefix omnidiff-dual-menu ()
  "Interactive command menu for OmniDiff Dual."
  [:description
   (lambda ()
     (if-let* ((s (omnidiff-dual-active-session)))
         (format "OmniDiff Dual — %s (%s%s)"
                 (or (omnidiff-dual--session-display-path s) "diff")
                 (omnidiff-dual--effective-layout s)
                 (if (omnidiff-dual--session-editing-p s) " · EDIT" ""))
       "OmniDiff Dual"))
   ["Navigate"
    ("n" "Next change" omnidiff-dual-next-change)
    ("p" "Previous change" omnidiff-dual-prev-change)
    ("RET" "Jump counterpart / expand fold" omnidiff-dual-jump-counterpart)
    ("." "Next token" omnidiff-dual-next-token)
    ("," "Previous token" omnidiff-dual-prev-token)
    ("i" "Inspect token pair" omnidiff-dual-inspect)
    ("o" "Switch / flip pane" omnidiff-dual-switch-pane)
    ("]" "Next file" omnidiff-dual-next-file)
    ("[" "Previous file" omnidiff-dual-prev-file)]
   ["View & Display"
    ("z" (lambda () (omnidiff-dual--menu-toggle-desc
                     "Fold unchanged" #'omnidiff-dual--session-fold-unchanged))
     omnidiff-dual-toggle-fold)
    ("S" (lambda () (omnidiff-dual--menu-toggle-desc
                     "Syntax highlight" #'omnidiff-dual--session-show-syntax))
     omnidiff-dual-toggle-syntax)
    ("H" (lambda () (omnidiff-dual--menu-toggle-desc
                     "Cross-highlight" #'omnidiff-dual--session-show-cross-highlight))
     omnidiff-dual-toggle-counterpart-highlight)
    ("M" (lambda () (omnidiff-dual--menu-toggle-desc
                     "Minimap" #'omnidiff-dual--session-show-minimap))
     omnidiff-dual-toggle-minimap)
    ("L" (lambda () (omnidiff-dual--menu-toggle-desc
                     "Link map" #'omnidiff-dual--session-show-link-map))
     omnidiff-dual-toggle-link-map)
    ("V" (lambda () (format "Link moves [%s]"
                            (if omnidiff-dual-link-map-show-moves "on" "off")))
     omnidiff-dual-toggle-link-map-moves)]
   ["Diff & Actions"
    ("m" (lambda () (format "Preset [%s]"
                            (let ((s (omnidiff-dual-active-session)))
                              (if s (omnidiff-dual--session-preset s) "default"))))
     omnidiff-dual-cycle-preset)
    ("W" (lambda () (omnidiff-dual--menu-toggle-desc
                     "--whole-updates" #'omnidiff-dual--session-whole-updates))
     omnidiff-dual-toggle-whole-updates)
    ("C-c w" (lambda () (omnidiff-dual--menu-toggle-desc
                         "--whole-words" #'omnidiff-dual--session-whole-words))
     omnidiff-dual-toggle-whole-words)
    ("I" (lambda () (omnidiff-dual--menu-toggle-desc
                     "--paint-reindent-moves" #'omnidiff-dual--session-paint-reindent-moves))
     omnidiff-dual-toggle-paint-reindent-moves)
    ("e" (lambda () (omnidiff-dual--menu-toggle-desc
                     "Live edit AFTER" #'omnidiff-dual--session-editing-p))
     omnidiff-dual-toggle-edit)
    ("r" "Revert change stop" omnidiff-dual-revert-change)
    ("u" "Undo in AFTER" omnidiff-dual-undo)
    ("s" "Stage file" omnidiff-dual-stage-file
     :if (lambda () (omnidiff-dual--review-action-p
                     (omnidiff-dual-active-session) :stage-file)))
    ("U" "Unstage file" omnidiff-dual-unstage-file
     :if (lambda () (omnidiff-dual--review-action-p
                     (omnidiff-dual-active-session) :unstage-file)))
    ("C-c h" "Review Magit hunk" omnidiff-dual-review-hunk
     :if (lambda () (omnidiff-dual--review-action-p
                     (omnidiff-dual-active-session) :review-hunk)))
    ("R" (lambda ()
           (format "Reviewed [%s]"
                   (if (when-let* ((s (omnidiff-dual-active-session))
                                   (fn (plist-get (omnidiff-dual--session-nav-callbacks s)
                                                  :reviewed-p)))
                         (and (functionp fn) (funcall fn)))
                       "on" "off")))
     omnidiff-dual-toggle-reviewed)
    ("O" "Return to Overview" omnidiff-dual-open-overview)
    ("g" "Refresh diff" omnidiff-dual-refresh)
    ("q" "Quit Dual session" omnidiff-dual-quit)]])

(defun omnidiff-dual-help ()
  "Open the interactive transient menu for OmniDiff Dual viewer."
  (interactive)
  (if (not noninteractive)
      (call-interactively #'omnidiff-dual-menu)
    (let ((s (omnidiff-dual-active-session)))
      (message "%s"
               (if (and s (omnidiff-dual--session-editing-p s))
                   (concat "Edit: M-n/M-p change | C-c RET counterpart/fold | C-c r revert | "
                           "C-c z fold | C-c C-c review | C-c C-r refresh | C-c C-q quit")
                 (concat "n/p change | ./, token | i inspect | RET/TAB counterpart/fold | "
                         "o pane | ]/[ file | O overview | R reviewed"
                         (when (omnidiff-dual--review-action-p s :stage-file) " | s stage file")
                         (when (omnidiff-dual--review-action-p s :unstage-file)
                           " | U unstage file")
                         (when (omnidiff-dual--review-action-p s :review-hunk)
                           " | C-c h Magit hunk")
                         " | r revert stop | u undo | z fold | m preset | W whole | I reindent | "
                         "S syntax | H x-hl | M minimap | L link | V moves | e edit | "
                         "g refresh | q quit"))))))

(defvar omnidiff-dual-mode-map
  (omnidiff-dual--make-keymap
   '(("n" . omnidiff-dual-next-change)
     ("p" . omnidiff-dual-prev-change)
     ("RET" . omnidiff-dual-jump-counterpart)
     ([return] . omnidiff-dual-jump-counterpart)
     ("TAB" . omnidiff-dual-jump-counterpart)
     ([tab] . omnidiff-dual-jump-counterpart)
     ("." . omnidiff-dual-next-token)
     ("," . omnidiff-dual-prev-token)
     ("i" . omnidiff-dual-inspect)
     ("o" . omnidiff-dual-switch-pane)
     ("]" . omnidiff-dual-next-file)
     ("[" . omnidiff-dual-prev-file)
     ("N" . omnidiff-dual-next-file)
     ("P" . omnidiff-dual-prev-file)
     ("O" . omnidiff-dual-open-overview)
     ("z" . omnidiff-dual-toggle-fold)
     ("m" . omnidiff-dual-cycle-preset)
     ("W" . omnidiff-dual-toggle-whole-updates)
     ("C-c w" . omnidiff-dual-toggle-whole-words)
     ("I" . omnidiff-dual-toggle-paint-reindent-moves)
     ("S" . omnidiff-dual-toggle-syntax)
     ("H" . omnidiff-dual-toggle-counterpart-highlight)
     ("M" . omnidiff-dual-toggle-minimap)
     ("L" . omnidiff-dual-toggle-link-map)
     ("V" . omnidiff-dual-toggle-link-map-moves)
     ("e" . omnidiff-dual-toggle-edit)
     ("r" . omnidiff-dual-revert-change)
     ("u" . omnidiff-dual-undo)
     ("s" . omnidiff-dual-stage-file)
     ("U" . omnidiff-dual-unstage-file)
     ("C-c h" . omnidiff-dual-review-hunk)
     ("R" . omnidiff-dual-toggle-reviewed)
     ("g" . omnidiff-dual-refresh)
     ("?" . omnidiff-dual-help)
     ("q" . omnidiff-dual-quit)))
  "Keymap for `omnidiff-dual-mode' (read-only semantic review).")

(define-minor-mode omnidiff-dual-mode
  "Minor mode for read-only semantic diff review in real source buffers."
  :lighter " OmniDiff"
  :keymap omnidiff-dual-mode-map
  :group 'omnidiff
  (when omnidiff-dual-mode
    (setq omnidiff-dual--emulation-alist
          `((omnidiff-dual-mode . ,omnidiff-dual-mode-map))
          emulation-mode-map-alists
          (cons 'omnidiff-dual--emulation-alist
                (delq 'omnidiff-dual--emulation-alist emulation-mode-map-alists)))))

(defvar omnidiff-dual-edit-mode-map
  (omnidiff-dual--make-keymap
   '(("M-n" . omnidiff-dual-next-change)
     ("M-p" . omnidiff-dual-prev-change)
     ("C-c RET" . omnidiff-dual-jump-counterpart)
     ("C-c r" . omnidiff-dual-revert-change)
     ("C-c z" . omnidiff-dual-toggle-fold)
     ("C-c ?" . omnidiff-dual-help)
     ("C-c C-c" . omnidiff-dual-toggle-edit)
     ("C-c C-r" . omnidiff-dual-refresh)
     ("C-c C-q" . omnidiff-dual-quit)))
  "Keymap for `omnidiff-dual-edit-mode' (live editing without key shadowing).")

(define-minor-mode omnidiff-dual-edit-mode
  "Minor mode for live-editing the AFTER worktree buffer."
  :lighter " OmniDiff[Edit]"
  :keymap omnidiff-dual-edit-mode-map
  :group 'omnidiff)

(defun omnidiff-dual--side-input-bom-p (src buf path sj)
  "Detect whether precomputed JSON side SJ saw a leading BOM."
  (cond
   ((stringp src) (omnidiff-dual--string-has-bom-p src))
   ((and (buffer-live-p buf) (omnidiff-dual--buf-bom-stripped-p buf))
    (when sj
      (let ((jp (omnidiff-json-side-path sj)))
        (or (omnidiff-dual--file-has-bom-p jp)
            (and (stringp jp) (not (string-empty-p jp))
                 (not (file-name-absolute-p jp))
                 (stringp path)
                 (equal (file-name-nondirectory jp) (file-name-nondirectory path))
                 (omnidiff-dual--file-has-bom-p path))))))
   (t (omnidiff-dual--file-has-bom-p path))))

(defun omnidiff-dual--buffer-needs-temp-p (buf path)
  "Return non-nil when BUF must be written to a temp file before diffing."
  (and (buffer-live-p buf)
       (or (null path) (not (file-exists-p path))
           (buffer-modified-p buf)
           (not (verify-visited-file-modtime buf)))))

(defun omnidiff-dual--resolve-input-diff
    (session before-path after-path before-source after-source before-buffer after-buffer
             b-hint a-hint disp-name json-diff preset whole-updates paint-reindent-moves
             &optional whole-words)
  "Return `(JSON-DIFF B-DIFF-BOM A-DIFF-BOM)' for `omnidiff-dual-open'."
  (if json-diff
      (list json-diff
            (omnidiff-dual--side-input-bom-p
             before-source before-buffer before-path (omnidiff-json-diff-before json-diff))
            (omnidiff-dual--side-input-bom-p
             after-source after-buffer after-path (omnidiff-json-diff-after json-diff)))
    (let (temps)
      (unwind-protect
          (cl-labels
              ((write-str (s hint)
                 (let ((f (with-temp-buffer
                            (insert (or s ""))
                            (omnidiff-engine-write-temp-for-buffer
                             (current-buffer) (omnidiff-dual--ensure-tmpdir session) hint))))
                   (push f temps)
                   f))
               (resolve-side (buf path src hint btmp other-stripped)
                 (let ((pok (and (stringp path)
                                 (or (string= path "/dev/null") (file-exists-p path)))))
                   (cond
                    (btmp
                     (let ((f (omnidiff-engine-write-temp-for-buffer
                               buf (omnidiff-dual--ensure-tmpdir session)
                               (or hint disp-name))))
                       (push f temps)
                       (cons f (omnidiff-dual--buffer-starts-with-bom-p buf))))
                    ((and pok (not (string= path "/dev/null")) other-stripped
                          (omnidiff-dual--file-has-bom-p path))
                     (cons (write-str
                            (omnidiff-dual--strip-bom
                             (or (and (stringp src) src)
                                 (omnidiff-engine-read-file-decoded path)))
                            (or hint disp-name))
                           nil))
                    (pok (cons path (omnidiff-dual--file-has-bom-p path)))
                    ((stringp src)
                     (let ((s (if (and other-stripped (omnidiff-dual--string-has-bom-p src))
                                  (omnidiff-dual--strip-bom src)
                                src)))
                       (cons (write-str s (or hint disp-name))
                             (omnidiff-dual--string-has-bom-p s))))
                    (t (cons "/dev/null" nil))))))
            (let* ((bt (omnidiff-dual--buffer-needs-temp-p before-buffer before-path))
                   (at (omnidiff-dual--buffer-needs-temp-p after-buffer after-path))
                   (bs (and bt (omnidiff-dual--buf-bom-stripped-p before-buffer)))
                   (as (and at (omnidiff-dual--buf-bom-stripped-p after-buffer)))
                   (br (resolve-side before-buffer before-path before-source b-hint bt as))
                   (ar (resolve-side after-buffer after-path after-source a-hint at bs)))
              (list (omnidiff-engine-run-pair
                     (car br) (car ar) preset nil whole-updates
                     paint-reindent-moves whole-words)
                    (cdr br) (cdr ar))))
        (omnidiff-dual--delete-temp-files temps)))))

(defun omnidiff-dual--resolve-display-name
    (display-path before-path after-path before-buffer after-buffer)
  "Pick concise display name for Dual headers and ephemeral buffer names."
  (cond
   ((and (stringp display-path) (not (string-empty-p display-path))) display-path)
   ((and (stringp after-path) (not (string-empty-p after-path))
         (not (string= after-path "/dev/null")))
    (file-name-nondirectory after-path))
   ((and (stringp before-path) (not (string-empty-p before-path))
         (not (string= before-path "/dev/null")))
    (file-name-nondirectory before-path))
   ((buffer-live-p after-buffer) (buffer-name after-buffer))
   ((buffer-live-p before-buffer) (buffer-name before-buffer))
   (t "diff")))

(defun omnidiff-dual--check-stale-after-cache (after-path after-source json-diff)
  "Check visiting AFTER-PATH buffer for drift against cached AFTER-SOURCE.
Return `(AFTER-BUFFER AFTER-SOURCE JSON-DIFF)'."
  (let* ((visiting (find-buffer-visiting after-path))
         (dirty (and visiting (buffer-modified-p visiting))))
    (if (not (or dirty (and json-diff (stringp after-source))))
        (list nil after-source json-diff)
      (let ((abuf (if dirty
                      visiting
                    (let ((python-indent-guess-indent-offset nil))
                      (find-file-noselect after-path)))))
        (if (and (not dirty)
                 (verify-visited-file-modtime abuf)
                 (let ((src (omnidiff-dual--strip-bom after-source)))
                   (with-current-buffer abuf
                     (save-restriction
                       (widen)
                       (let* ((pmin (point-min)) (pmax (point-max))
                              (bs (if (and (> pmax pmin) (eql (char-after pmin) #xfeff))
                                      (1+ pmin) pmin)))
                         (and (= (- pmax bs) (length src))
                              (= (- (position-bytes pmax) (position-bytes bs))
                                 (string-bytes src))
                              (equal src (buffer-substring-no-properties bs pmax))))))))
            (list abuf after-source json-diff)
          (list abuf nil nil))))))

(defun omnidiff-dual--acquire-side-buffer
    (side disp given-buf src path enc hint show-syntax editable editable-supplied-p)
  "Acquire `(BUF OWNS-P HAS-BOM CAN-EDIT-P)' for SIDE."
  (cond
   ((buffer-live-p given-buf)
    (list given-buf nil (omnidiff-dual--buf-bom-stripped-p given-buf)
          (when (eq side 'after) (if editable-supplied-p (and editable t) t))))
   ((and (eq side 'after) editable
         (omnidiff-dual--real-file-p path) (file-writable-p path))
    (let ((b (let ((python-indent-guess-indent-offset nil))
               (find-file-noselect path))))
      (list b nil (omnidiff-dual--buf-bom-stripped-p b) t)))
   (t
    (let ((txt (cond ((stringp src) src)
                     ((stringp path) (omnidiff-engine-read-file-decoded path enc))
                     (t ""))))
      (list (omnidiff-dual--make-ephemeral-buffer side disp txt hint show-syntax)
            t (omnidiff-dual--string-has-bom-p txt) nil)))))

(defun omnidiff-dual--install-pane (s side reusing old-pane same-buf buf owns path lbl hbom)
  "Install or update SIDE pane of session S with BUF, hooks, and modes."
  (if same-buf
      (progn
        (setf (omnidiff-dual--pane-path old-pane) path
              (omnidiff-dual--pane-label old-pane) lbl
              (omnidiff-dual--pane-has-bom old-pane) (and hbom t)
              (omnidiff-dual--pane-header-cache old-pane) nil)
        (omnidiff-dual--reset-pane-pool old-pane)
        (omnidiff-dual--clear-overlays buf)
        (with-current-buffer buf
          (when (eq side 'after)
            (remove-hook 'after-change-functions #'omnidiff-dual--on-after-change t)
            (if (omnidiff-dual--session-editable-after-p s)
                (add-hook 'after-save-hook #'omnidiff-dual--on-after-save nil t)
              (remove-hook 'after-save-hook #'omnidiff-dual--on-after-save t)))
          (setq buffer-read-only t)
          (omnidiff-dual-edit-mode -1)
          (omnidiff-dual-mode 1)))
    (let ((p (make-omnidiff-dual--pane
              :buf buf
              :win (when reusing (omnidiff-dual--pane-win old-pane))
              :owns-buf-p (and owns t)
              :path path :label lbl :has-bom (and hbom t))))
      (if (eq side 'before)
          (setf (omnidiff-dual--session-before-pane s) p)
        (setf (omnidiff-dual--session-after-pane s) p))
      (with-current-buffer buf
        (when (and (omnidiff-dual--session-p omnidiff-dual--session)
                   (not (eq omnidiff-dual--session s)))
          (save-current-buffer (omnidiff-dual--teardown omnidiff-dual--session nil nil)))
        (let ((ro buffer-read-only)
              (ln (bound-and-true-p display-line-numbers-mode))
              (hll (local-variable-p 'header-line-format))
              (hl header-line-format)
              (mll (local-variable-p 'mode-line-format))
              (ml mode-line-format)
              (fl (bound-and-true-p font-lock-mode))
              (hlc (face-remap-add-relative 'header-line 'omnidiff-dual-header-meta))
              (hlic (when (facep 'header-line-inactive)
                      (face-remap-add-relative 'header-line-inactive
                                               'omnidiff-dual-header-meta))))
          (setq-local omnidiff-dual--session s
                      omnidiff-dual--side side
                      header-line-format '(:eval (omnidiff-dual--header-line)))
          (when (and omnidiff-dual-hide-mode-line
                     (not (equal (default-value 'mode-line-format) "")))
            (setq-local mode-line-format nil))
          (unless ln (display-line-numbers-mode 1))
          (setf (omnidiff-dual--pane-orig-state p)
                (list :read-only ro :line-numbers ln
                      :header-line-local-p hll :header-line hl
                      :mode-line-local-p mll :mode-line ml
                      :font-lock fl :hl-remap-cookie hlc
                      :hl-inactive-remap-cookie hlic))
          (unless (omnidiff-dual--session-show-syntax s)
            (ignore-errors
              (when (bound-and-true-p font-lock-mode) (font-lock-mode -1))
              (font-lock-unfontify-buffer)))
          (setq buffer-read-only t)
          (omnidiff-dual-edit-mode -1)
          (omnidiff-dual-mode 1)
          (dolist (h omnidiff-dual--pane-hooks)
            (add-hook (car h) (cdr h) nil t))
          (when (and (eq side 'after) (omnidiff-dual--session-editable-after-p s))
            (add-hook 'after-save-hook #'omnidiff-dual--on-after-save nil t)))))))

(defun omnidiff-dual--setup-session-windows (s)
  "Record restore state and arrange windows/tabs for a newly opened session S."
  (let ((wr (omnidiff-dual--session-winrestore s))
        (id (omnidiff-dual--session-id s)))
    (setf (omnidiff-dual--winrestore-saved-winconf wr) (current-window-configuration))
    (when (and (not (eq omnidiff-dual-window-setup 'new-tab))
               (bound-and-true-p tab-bar-mode))
      (when-let* ((cur (assq 'current-tab (tab-bar-tabs (selected-frame)))))
        (setcdr cur (cons (cons 'omnidiff-dual-winconf-id id) (cdr cur)))
        (setf (omnidiff-dual--winrestore-saved-winconf-tab wr) id)))
    (cond
     ((eq omnidiff-dual-window-setup 'new-tab)
      (tab-bar-new-tab)
      (let* ((fr (selected-frame))
             (cur (assq 'current-tab (tab-bar-tabs fr))))
        (when cur (setcdr cur (cons (cons 'omnidiff-dual-tab-id id) (cdr cur))))
        (setf (omnidiff-dual--winrestore-created-tab-p wr) t
              (omnidiff-dual--winrestore-created-tab-frame wr) fr
              (omnidiff-dual--winrestore-created-tab-id wr) id))
      (omnidiff-dual--apply-layout s))
     ((functionp omnidiff-dual-window-setup)
      (let* ((bp (omnidiff-dual--session-before-pane s))
             (ap (omnidiff-dual--session-after-pane s))
             (b1 (omnidiff-dual--pane-buf bp))
             (a1 (omnidiff-dual--pane-buf ap))
             (res (funcall omnidiff-dual-window-setup b1 a1 s)))
        (if (and (consp res) (window-live-p (car res)) (window-live-p (cdr res)))
            (setf (omnidiff-dual--pane-win bp) (car res)
                  (omnidiff-dual--pane-win ap) (cdr res))
          (setf (omnidiff-dual--pane-win bp) (get-buffer-window b1)
                (omnidiff-dual--pane-win ap) (get-buffer-window a1)))
        (when-let* ((w (omnidiff-dual--side-win s (omnidiff-dual--session-active-side s))))
          (when (window-live-p w) (select-window w)))))
     (t (omnidiff-dual--apply-layout s)))))

(defun omnidiff-dual--kill-buffers (bufs)
  "Kill every live buffer in BUFS."
  (dolist (b bufs)
    (when (buffer-live-p b) (kill-buffer b))))

(defun omnidiff-dual--rollback-open (s reusing swapped dkills new-bb new-bo new-ab new-ao)
  "Roll back partially initialized session S on error during `omnidiff-dual-open'."
  (if (or (not reusing) swapped)
      (let ((wr (omnidiff-dual--session-winrestore s)))
        (when (or swapped
                  (omnidiff-dual-session-before-buf s)
                  (omnidiff-dual-session-after-buf s)
                  (omnidiff-dual--winrestore-created-tab-p wr)
                  (omnidiff-dual--winrestore-saved-winconf wr))
          (omnidiff-dual--teardown s nil t))
        (setq omnidiff-dual--sessions (delq s omnidiff-dual--sessions))
        (omnidiff-dual--kill-buffers
         (nconc dkills (list (when new-bo new-bb) (when new-ao new-ab))))
        (let ((d (omnidiff-dual--session-tmpdir s)))
          (setf (omnidiff-dual--session-tmpdir s) nil)
          (when (and d (file-directory-p d)) (ignore-errors (delete-directory d t)))))
    (omnidiff-dual--kill-buffers
     (list (when (and new-bo (not (eq new-bb (omnidiff-dual-session-before-buf s)))) new-bb)
           (when (and new-ao (not (eq new-ab (omnidiff-dual-session-after-buf s)))) new-ab)))))

(defun omnidiff-dual--prepare-reuse (s)
  "Cancel active async refresh work before swapping buffers on reused session S."
  (cl-incf (omnidiff-dual--session-request-seq s))
  (omnidiff-dual--cancel-timer s 'live)
  (when-let* ((p (omnidiff-dual--session-active-proc s)))
    (when (process-live-p p) (delete-process p))
    (setf (omnidiff-dual--session-active-proc s) nil))
  (omnidiff-dual--clear-focus-overlays s))

(defun omnidiff-dual--attach-open-panes
    (s reusing disp new-bb new-bo before-path before-label b-has-bom
       new-ab new-ao after-path after-label a-has-bom)
  "Swap panes onto session S, arrange windows, and return deferred kills list."
  (let* ((ob (omnidiff-dual--session-before-pane s))
         (oa (omnidiff-dual--session-after-pane s))
         (obb (omnidiff-dual--pane-buf ob))
         (oab (omnidiff-dual--pane-buf oa))
         (sb (and reusing (eq new-bb obb)))
         (sa (and reusing (eq new-ab oab)))
         dkills)
    (when reusing
      (dolist (sp (list (list sb ob obb new-ab) (list sa oa oab new-bb)))
        (unless (nth 0 sp)
          (when (and (omnidiff-dual--pane-owns-buf-p (nth 1 sp))
                     (buffer-live-p (nth 2 sp))
                     (not (eq (nth 2 sp) (nth 3 sp))))
            (push (nth 2 sp) dkills))
          (omnidiff-dual--detach-pane (nth 1 sp) nil t))))
    (omnidiff-dual--install-pane
     s 'before reusing ob sb new-bb new-bo before-path
     (or before-label (if (equal before-path "/dev/null") "/dev/null" disp))
     b-has-bom)
    (omnidiff-dual--install-pane
     s 'after reusing oa sa new-ab new-ao after-path
     (or after-label (if (equal after-path "/dev/null") "/dev/null" disp))
     a-has-bom)
    (if reusing
        (omnidiff-dual--apply-layout s)
      (omnidiff-dual--setup-session-windows s))
    dkills))

(defun omnidiff-dual--acquire-pair-buffers
    (s disp rdiff before-buffer before-source before-path b-hint
       after-buffer after-source after-path a-hint editable-after editable-after-supplied-p)
  "Acquire distinct BEFORE and AFTER buffers and metadata for session S."
  (let ((syn (omnidiff-dual--session-show-syntax s)))
    (pcase-let* ((`(,bb ,bo ,bhb ,_)
                  (omnidiff-dual--acquire-side-buffer
                   'before disp before-buffer before-source before-path
                   (and rdiff (omnidiff-json-side-encoding (omnidiff-json-diff-before rdiff)))
                   b-hint syn nil nil))
                 (`(,ab ,ao ,ahb ,can-ed)
                  (omnidiff-dual--acquire-side-buffer
                   'after disp after-buffer after-source after-path
                   (and rdiff (omnidiff-json-side-encoding (omnidiff-json-diff-after rdiff)))
                   a-hint syn editable-after editable-after-supplied-p)))
      (when (and (buffer-live-p bb) (eq bb ab))
        (setq bb (omnidiff-dual--make-ephemeral-buffer
                  'before disp
                  (with-current-buffer bb
                    (save-restriction
                      (widen)
                      (buffer-substring-no-properties (point-min) (point-max))))
                  b-hint syn)
              bo t))
      (list bb bo bhb ab ao ahb can-ed))))

;;;###autoload
(cl-defun omnidiff-dual-open
    (&key before-path after-path before-source after-source before-buffer after-buffer
          before-label after-label display-path json-diff preset
          (whole-updates omnidiff-whole-updates)
          (whole-words omnidiff-whole-words)
          (paint-reindent-moves omnidiff-paint-reindent-moves)
          (editable-after nil editable-after-supplied-p)
          initial-side initial-line nav-callbacks reuse-session)
  "Open or update a native Dual Semantic Source Viewer session."
  (let* ((reusing (and (omnidiff-dual--session-p reuse-session)
                       (memq reuse-session omnidiff-dual--sessions)))
         (s (if reusing reuse-session
              (make-omnidiff-dual--session
               :id (cl-incf omnidiff-dual--next-id)
               :layout omnidiff-dual-layout
               :show-minimap omnidiff-dual-show-minimap
               :show-syntax t
               :show-cross-highlight omnidiff-dual-highlight-counterpart
               :show-link-map omnidiff-dual-show-link-map)))
         (eff-preset (or preset 'default))
         (disp (omnidiff-dual--resolve-display-name
                display-path before-path after-path before-buffer after-buffer))
         (b-hint (omnidiff-engine-pick-path-hint before-path display-path after-path))
         (a-hint (omnidiff-engine-pick-path-hint after-path display-path before-path))
         new-bb new-bo new-ab new-ao swapped dkills committed)
    (when (and (null after-buffer) editable-after
               (omnidiff-dual--real-file-p after-path) (file-writable-p after-path))
      (pcase-let ((`(,abuf ,asrc ,ajdiff)
                   (omnidiff-dual--check-stale-after-cache
                    after-path after-source json-diff)))
        (setq after-buffer abuf after-source asrc json-diff ajdiff)))
    (unwind-protect
        (progn
          (when reusing (omnidiff-dual--prepare-reuse s))
          (pcase-let* ((`(,rdiff ,bbom ,abom)
                        (omnidiff-dual--resolve-input-diff
                         s before-path after-path before-source after-source
                         before-buffer after-buffer b-hint a-hint disp json-diff
                         eff-preset whole-updates paint-reindent-moves whole-words))
                       (`(,bb ,bo ,bhb ,ab ,ao ,ahb ,can-ed)
                        (omnidiff-dual--acquire-pair-buffers
                         s disp rdiff before-buffer before-source before-path b-hint
                         after-buffer after-source after-path a-hint
                         editable-after editable-after-supplied-p)))
            (setq new-bb bb new-bo bo new-ab ab new-ao ao)
            (setf (omnidiff-dual--session-display-path s) disp
                  (omnidiff-dual--session-preset s) eff-preset
                  (omnidiff-dual--session-whole-updates s) (and whole-updates t)
                  (omnidiff-dual--session-whole-words s) (and whole-words t)
                  (omnidiff-dual--session-paint-reindent-moves s) (and paint-reindent-moves t)
                  (omnidiff-dual--session-editable-after-p s) (and can-ed t)
                  (omnidiff-dual--session-editing-p s) nil
                  (omnidiff-dual--session-nav-callbacks s) nav-callbacks)
            (unless (memq s omnidiff-dual--sessions) (push s omnidiff-dual--sessions))
            (setq swapped t
                  dkills (omnidiff-dual--attach-open-panes
                          s reusing disp new-bb new-bo before-path before-label (or bhb bbom)
                          new-ab new-ao after-path after-label (or ahb abom)))
            (omnidiff-dual--apply-diff s rdiff nil initial-side initial-line bbom abom)
            (setq committed t)
            (omnidiff-dual--kill-buffers dkills)
            s))
      (unless committed
        (omnidiff-dual--rollback-open
         s reusing swapped dkills new-bb new-bo new-ab new-ao)))))

(provide 'omnidiff-dual)
;;; omnidiff-dual.el ends here
