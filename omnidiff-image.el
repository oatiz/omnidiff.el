;;; omnidiff-image.el --- Visual image diffing for omnidiff -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Compare images inline in `omnidiff-mode' with side-by-side, swipe, or
;; pixel diff.  Onion skin and blink are also available as commands.

;;; Code:

(require 'cl-lib)
(require 'image)
(require 'subr-x)
(require 'omnidiff-engine)
(require 'omnidiff-media)
(require 'omnidiff-theme)
(require 'transient)

(defvar omnidiff--repo-dir)
(defvar omnidiff--command)

(declare-function image-size "image.c" (spec &optional pixels frame))
(declare-function omnidiff-toggle-fold "omnidiff" ())
(declare-function omnidiff-git-executable "omnidiff-git" ())
(declare-function omnidiff-core-image-spotlight
                  "omnidiff-core" (b-bytes a-bytes style dark-p fuzz))
(declare-function omnidiff-core-image-mask
                  "omnidiff-core" (b-bytes a-bytes dark-p highlight-hex fuzz))

(defcustom omnidiff-image-enabled t
  "Enable inline visual image diffs in GUI frames."
  :type 'boolean
  :group 'omnidiff)

(defcustom omnidiff-image-default-mode 'swipe
  "Initial image comparison mode.
Fall back to side-by-side when unavailable."
  :type '(choice (const side-by-side) (const swipe) (const diff))
  :group 'omnidiff)

(defcustom omnidiff-image-diff-style 'spotlight-sbs
  "Visual style for `3:diff' pixel comparison."
  :type '(choice (const spotlight-sbs) (const spotlight) (const mask) (const delta))
  :group 'omnidiff)

(defcustom omnidiff-image-diff-gain 4.0
  "Default amplification factor for SVG difference preview."
  :type 'number
  :group 'omnidiff)

(defcustom omnidiff-image-diff-fuzz 0
  "Default percentage fuzz tolerance for ImageMagick `compare'."
  :type 'natnum
  :group 'omnidiff)

(defcustom omnidiff-image-backdrop 'auto
  "Default backdrop behind inline image previews."
  :type '(choice (const auto) (const checker) (const light) (const dark) (const none))
  :group 'omnidiff)

(defcustom omnidiff-image-max-height 0.65
  "Max image height in pixels (int) or window ratio (float)."
  :type '(choice float integer)
  :group 'omnidiff)

(defcustom omnidiff-image-external-viewer nil
  "Command string or argv list for external image viewer."
  :type '(choice (const nil) string (repeat string))
  :group 'omnidiff)

(cl-defstruct (omnidiff-image--state (:copier nil))
  "Per-file interactive display state for an image diff card."
  mode
  prev-mode
  swipe
  (opacity 0.5 :type float)
  diff-gain
  diff-fuzz
  diff-style
  zoom
  backdrop
  (blink-side 'after :type symbol)
  (show-regions nil :type boolean)
  (tty-hide-regions nil :type boolean)
  (region-idx 0 :type integer)
  (expand-identical nil :type boolean)
  (deferred nil :type boolean)
  (force-load nil :type boolean))

(cl-defstruct (omnidiff-image--side (:copier nil))
  "Resolved bytes, format, and dimensions for one side of an image diff."
  bytes
  key
  type
  mime
  lfs-p
  avail-p
  width
  height
  dim-kind)

(cl-defstruct (omnidiff-image--ctx (:copier nil))
  "Resolved display and capability context for an image diff card."
  status
  file
  pic
  state
  card-key
  repo-dir
  svg-p
  force-p
  before
  after
  has-alpha
  backdrop
  dual-expected
  compat
  svg-embed-p
  magick-p
  avail-modes)

(defconst omnidiff-image--png-magic
  (unibyte-string #x89 ?P ?N ?G #x0d #x0a #x1a #x0a)
  "8-byte PNG signature.")

(defconst omnidiff-image--spacer
  (propertize "\n" 'line-height 0.35 'cursor-intangible t)
  "Compact vertical padding line used above and below image blocks.")

(defconst omnidiff-image--indent
  (propertize "  " 'cursor-intangible t)
  "Two-space intangible indentation prefix for image rows.")

(defconst omnidiff-image--formats
  '((png  "image/png"     ".png"  ("png")        t)
    (jpeg "image/jpeg"    ".jpg"  ("jpg" "jpeg") t)
    (gif  "image/gif"     ".gif"  ("gif")        t)
    (webp "image/webp"    ".webp" ("webp")       t)
    (svg  "image/svg+xml" ".svg"  ("svg")        t)
    (tiff "image/tiff"    ".tiff" ("tif" "tiff") nil)
    (bmp  "image/bmp"     ".bmp"  ("bmp")        nil)
    (ico  "image/x-icon"  ".ico"  ("ico")        nil)
    (heic "image/heic"    ".heic" ("heic")       nil))
  "Table of `(TYPE MIME EXT EXTENSIONS SVG-EMBED-P)' entries.")

(defconst omnidiff-image--faces
  '((bar   . omnidiff-image-bar)
    (meta  . omnidiff-image-meta)
    (act   . omnidiff-image-mode-active)
    (inact . omnidiff-image-mode-inactive)
    (bef   . omnidiff-side-before)
    (aft   . omnidiff-side-after)
    (sbar  . omnidiff-side-bar)
    (gap   . omnidiff-gap)
    (delta . omnidiff-image-stat-delta)
    (idx   . omnidiff-stat-index)
    (add   . omnidiff-stat-added)
    (rem   . omnidiff-stat-removed))
  "Short face aliases used when building image card UI strings.")

(defvar omnidiff-image--ext-tmpdirs nil
  "Temp dirs created for external image viewers.")

(defvar omnidiff-image--magick-bins-cache nil
  "Cached `(EXEC-PATH COMPARE-ARGV . CONVERT-ARGV)' for ImageMagick.")

(defvar-local omnidiff-image--states nil
  "Card-key -> `omnidiff-image--state' table.")

(defvar-local omnidiff-image--bytes-cache nil
  "Source-key -> raw bytes table.")

(defvar-local omnidiff-image--b64-cache nil
  "Source-key -> base64 string table.")

(defvar-local omnidiff-image--img-cache nil
  "Descriptor cache for reuse.")

(defvar-local omnidiff-image--slot-descs nil
  "`(CARD . SLOT)' -> `(KEY . IMG)' table.")

(defvar-local omnidiff-image--magick-cache nil
  "Async ImageMagick diff cache.")

(defvar-local omnidiff-image--magick-keys nil
  "Per-card MRU list of ImageMagick diff cache keys.")

(defvar-local omnidiff-image--workers nil
  "Active `(PROC . TMPDIR)' magick workers.")

(defvar-local omnidiff-image--auto-count 0
  "Number of image cards auto-loaded in the current render pass.")

(defvar-local omnidiff-image--last-vp-w nil
  "Last observed viewport pixel width for resize debouncing.")

(defvar-local omnidiff-image--resize-timer nil
  "Debounce timer for resize reflow.")

(defvar-keymap omnidiff-image-header-map
  :doc "Keymap for image file/hunk headers (keeps horizontal motion free)."
  "i"           #'omnidiff-image-cycle-mode
  "b"           #'omnidiff-image-toggle-side
  "1"           #'omnidiff-image-mode-side-by-side
  "2"           #'omnidiff-image-mode-swipe
  "3"           #'omnidiff-image-mode-diff
  "DEL"         #'omnidiff-image-return-from-peek
  "<backspace>" #'omnidiff-image-return-from-peek
  "="           #'omnidiff-image-adjust-reset
  "+"           #'omnidiff-image-zoom-in
  "-"           #'omnidiff-image-zoom-out
  "0"           #'omnidiff-image-zoom-reset
  "t"           #'omnidiff-image-cycle-backdrop
  "s"           #'omnidiff-image-cycle-diff-style
  "r"           #'omnidiff-image-toggle-regions
  ">"           #'omnidiff-image-next-region
  "<"           #'omnidiff-image-prev-region
  "o"           #'omnidiff-image-open-side
  "x"           #'omnidiff-image-open-external
  "L"           #'omnidiff-image-force-load)

(defvar-keymap omnidiff-image-card-map
  :parent omnidiff-image-header-map
  :doc "Local keymap active on image diff card bodies in `omnidiff-mode'."
  "h"         #'omnidiff-image-adjust-decrease
  "l"         #'omnidiff-image-adjust-increase
  "<left>"    #'omnidiff-image-adjust-decrease
  "<right>"   #'omnidiff-image-adjust-increase
  "S-<left>"  #'omnidiff-image-adjust-fine-decrease
  "S-<right>" #'omnidiff-image-adjust-fine-increase
  ","         #'omnidiff-image-adjust-decrease
  "."         #'omnidiff-image-adjust-increase)

(defun omnidiff-image--git-program ()
  "Return the Git executable path for blob and LFS commands."
  (if (fboundp 'omnidiff-git-executable)
      (omnidiff-git-executable)
    "git"))

(defun omnidiff-image--propertize (str face &rest props)
  "Propertize STR with FACE (resolved via `omnidiff-image--faces') and PROPS."
  (apply #'propertize str
         'face (or (alist-get face omnidiff-image--faces) face)
         props))

(defun omnidiff-image--click-map (fn &optional down-p)
  "Build a card keymap binding mouse-1 (or down-mouse-1 if DOWN-P) to FN."
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map omnidiff-image-card-map)
    (define-key
     map (if down-p [down-mouse-1] [mouse-1])
     (if down-p
         fn
       (lambda (ev)
         (interactive "e")
         (if-let* ((ov (omnidiff-image-card-ov-at (posn-point (event-start ev)))))
             (goto-char (overlay-start ov))
           (mouse-set-point ev))
         (funcall fn))))
    map))

(defun omnidiff-image--button (str face fn &optional echo)
  "Return clickable propertized string STR with FACE, action FN, and ECHO."
  (apply #'omnidiff-image--propertize
         str face
         'mouse-face 'highlight
         'keymap (omnidiff-image--click-map fn)
         (when echo (list 'help-echo echo))))

(defun omnidiff-image--repo-dir ()
  "Return the active repository directory or `default-directory'."
  (or (and (boundp 'omnidiff--repo-dir) omnidiff--repo-dir)
      default-directory))

(defun omnidiff-image--ctx-side (ctx side)
  "Return the `omnidiff-image--side' for SIDE (`before' or `after') in CTX."
  (if (eq side 'before)
      (omnidiff-image--ctx-before ctx)
    (omnidiff-image--ctx-after ctx)))

(defun omnidiff-image--frame-face ()
  "Return box face spec framing an inline image preview."
  (list :box (list :line-width '(1 . 1)
                   :color (omnidiff-image--theme-hex 'frame))))

(defun omnidiff-image--compact-identical-p (pic state)
  "Return non-nil when identical PIC should render in compact mode per STATE."
  (and (eq (omnidiff-picture-comparison pic) 'identical)
       (not (omnidiff-image--state-expand-identical state))
       (null (omnidiff-image--state-mode state))))

(defun omnidiff-image--stop-resize-timer ()
  "Cancel and clear any pending resize reflow timer."
  (when (timerp omnidiff-image--resize-timer)
    (cancel-timer omnidiff-image--resize-timer))
  (setq omnidiff-image--resize-timer nil))

(defun omnidiff-image--flush-descriptors ()
  "Flush cached image descriptors and clear descriptor tables."
  (dolist (pair (list (cons omnidiff-image--img-cache #'identity)
                      (cons omnidiff-image--slot-descs #'cdr)))
    (when-let* ((ht (car pair)))
      (when (fboundp 'image-flush)
        (maphash (lambda (_ val)
                   (when-let* ((img (funcall (cdr pair) val)))
                     (ignore-errors (image-flush img))))
                 ht))
      (clrhash ht))))

(defun omnidiff-image--clear-failed-magick ()
  "Evict `failed' sentinel entries from `omnidiff-image--magick-cache'."
  (when omnidiff-image--magick-cache
    (let (keys)
      (maphash (lambda (k v)
                 (when (eq v 'failed)
                   (push k keys)))
               omnidiff-image--magick-cache)
      (dolist (k keys)
        (remhash k omnidiff-image--magick-cache)))))

(defun omnidiff-image--ensure-caches ()
  "Initialize buffer-local image state and caches if needed."
  (dolist (sym '(omnidiff-image--states
                 omnidiff-image--bytes-cache
                 omnidiff-image--b64-cache
                 omnidiff-image--img-cache
                 omnidiff-image--slot-descs
                 omnidiff-image--magick-cache
                 omnidiff-image--magick-keys))
    (unless (symbol-value sym)
      (set sym (make-hash-table :test #'equal)))))

(defun omnidiff-image--card-key (file)
  "Return revision-aware cache/state key for `omnidiff-file' FILE."
  (let ((tp (omnidiff-file-target-path file))
        (old-oid (omnidiff-file-old-oid file))
        (new-oid (omnidiff-file-new-oid file)))
    (if (or old-oid new-oid)
        (list tp old-oid new-oid)
      (list tp
            (omnidiff-file-before-disk-path file)
            (omnidiff-file-after-disk-path file)))))

(defun omnidiff-image--state-for (file)
  "Return or create the `omnidiff-image--state' for FILE."
  (omnidiff-image--ensure-caches)
  (let ((key (omnidiff-image--card-key file)))
    (or (gethash key omnidiff-image--states)
        (puthash key (make-omnidiff-image--state) omnidiff-image--states))))

(defun omnidiff-image--cancel-workers ()
  "Terminate in-flight async ImageMagick workers and remove their temp dirs."
  (let ((entries (prog1 omnidiff-image--workers
                   (setq omnidiff-image--workers nil))))
    (dolist (entry entries)
      (when (car entry)
        (set-process-sentinel (car entry) #'ignore)
        (when (process-live-p (car entry))
          (delete-process (car entry)))))
    (omnidiff-engine-delete-dirs (mapcar #'cdr entries))))

(defun omnidiff-image--descriptor-referenced-p (desc)
  "Return non-nil if image descriptor DESC is still referenced in caches."
  (cl-block found
    (dolist (pair (list (cons omnidiff-image--slot-descs #'cdr)
                        (cons omnidiff-image--img-cache #'identity)))
      (maphash (lambda (_ val)
                 (when (equal (funcall (cdr pair) val) desc)
                   (cl-return-from found t)))
               (car pair)))))

(defun omnidiff-image--cached-slot-desc (card-key slot desc-key make-fn)
  "Return cached descriptor for `(CARD-KEY . SLOT)' matching DESC-KEY."
  (omnidiff-image--ensure-caches)
  (let* ((sk (cons card-key slot))
         (entry (gethash sk omnidiff-image--slot-descs)))
    (if (and entry (equal (car entry) desc-key) (cdr entry))
        (cdr entry)
      (let ((img (funcall make-fn))
            (old (cdr entry)))
        (when img
          (puthash sk (cons desc-key img) omnidiff-image--slot-descs)
          (when (and old
                     (not (equal old img))
                     (fboundp 'image-flush)
                     (not (omnidiff-image--descriptor-referenced-p old)))
            (ignore-errors (image-flush old))))
        img))))

(defun omnidiff-image--put-magick-cache (card-key diff-key value)
  "Store VALUE for DIFF-KEY under bounded per-card ImageMagick cache CARD-KEY."
  (omnidiff-image--ensure-caches)
  (puthash diff-key value omnidiff-image--magick-cache)
  (when card-key
    (let ((mru (cons diff-key
                     (delete diff-key
                             (gethash card-key omnidiff-image--magick-keys)))))
      (when (> (length mru) 2)
        (dolist (old (nthcdr 2 mru))
          (remhash old omnidiff-image--magick-cache))
        (setcdr (nthcdr 1 mru) nil))
      (puthash card-key mru omnidiff-image--magick-keys)))
  value)

(defun omnidiff-image-cleanup (&optional preserve-states-p)
  "Release workers, timers, descriptors, and caches for current buffer."
  (omnidiff-image--cancel-workers)
  (omnidiff-image--stop-resize-timer)
  (omnidiff-image--flush-descriptors)
  (dolist (sym '(omnidiff-image--bytes-cache
                 omnidiff-image--b64-cache
                 omnidiff-image--magick-cache
                 omnidiff-image--magick-keys))
    (when (symbol-value sym)
      (clrhash (symbol-value sym))))
  (unless preserve-states-p
    (when omnidiff-image--states
      (clrhash omnidiff-image--states))))

(defun omnidiff-image-prune-states (files)
  "Drop saved states for cards absent from `omnidiff-file' list FILES."
  (when omnidiff-image--states
    (let ((live (make-hash-table :test #'equal))
          stale)
      (dolist (file files)
        (puthash (omnidiff-image--card-key file) t live))
      (maphash (lambda (k _)
                 (unless (gethash k live)
                   (push k stale)))
               omnidiff-image--states)
      (dolist (k stale)
        (remhash k omnidiff-image--states)))))

(defun omnidiff-image-begin-render ()
  "Reset per-render counters before rendering a buffer."
  (omnidiff-image--ensure-caches)
  (omnidiff-image--stop-resize-timer)
  (setq omnidiff-image--auto-count 0
        omnidiff-image--last-vp-w (car (omnidiff-image--viewport-px))))

(defun omnidiff-image-seed-blobs (blob-table)
  "Pre-populate `omnidiff-image--bytes-cache' from OID hash table BLOB-TABLE."
  (when (hash-table-p blob-table)
    (omnidiff-image--ensure-caches)
    (maphash (lambda (oid bs)
               (when (and (stringp oid) (stringp bs) (> (length bs) 0))
                 (puthash (cons 'oid oid) bs omnidiff-image--bytes-cache)))
             blob-table)))

(defun omnidiff-image--cleanup-ext-tmpdirs ()
  "Delete temporary directories created for external image viewers."
  (omnidiff-engine-delete-dirs
   (prog1 omnidiff-image--ext-tmpdirs
     (setq omnidiff-image--ext-tmpdirs nil))))

(add-hook 'kill-emacs-hook #'omnidiff-image--cleanup-ext-tmpdirs)

(defun omnidiff-image--format-int (n)
  "Format integer N with thousands separators."
  (let ((s (number-to-string n)))
    (while (string-match "\\`\\([0-9]+\\)\\([0-9]\\{3\\}\\)\\(?:,\\|\\'\\)" s)
      (setq s (replace-match "\\1,\\2" t nil s)))
    s))

(defun omnidiff-image--format-dim (w h kind disp-w)
  "Format dimensions W x H of KIND, noting zoom scale for display DISP-W."
  (let* ((base (pcase kind
                 ('unknown "size unknown")
                 ('viewbox (format "viewBox %d×%d" (round w) (round h)))
                 (_ (format "%d×%d" (round w) (round h)))))
         (pct (when (and (not (eq kind 'unknown)) (> w 0) disp-w (> disp-w 0))
                (round (* 100.0 (/ (float disp-w) w))))))
    (if (and pct (>= (abs (- pct 100)) 2))
        (format "%s (%d%%)" base pct)
      base)))

(defun omnidiff-image--format-info-dim (info)
  "Format `omnidiff-picture-info' INFO as format and dimensions, or nil."
  (let ((fmt (omnidiff-picture-info-format info))
        (w (omnidiff-picture-info-width info))
        (h (omnidiff-picture-info-height info)))
    (cond
     ((and (> w 0) (> h 0))
      (if (string-empty-p fmt)
          (format "%d×%d" w h)
        (format "%s %d×%d" fmt w h)))
     ((not (string-empty-p fmt)) fmt))))

(defun omnidiff-image--header-dim-stat (before after)
  "Format combined header dimension string for BEFORE and AFTER infos."
  (if (and before after)
      (let* ((bf (omnidiff-picture-info-format before))
             (af (omnidiff-picture-info-format after))
             (bw (omnidiff-picture-info-width before))
             (bh (omnidiff-picture-info-height before))
             (aw (omnidiff-picture-info-width after))
             (ah (omnidiff-picture-info-height after))
             (bd (and (> bw 0) (> bh 0)))
             (ad (and (> aw 0) (> ah 0)))
             (same-fmt (string= bf af))
             (same-dim (and bd ad (= bw aw) (= bh ah))))
        (cond
         (same-dim
          (format "%s %d×%d" (if same-fmt af (concat bf "→" af)) aw ah))
         ((and bd ad same-fmt)
          (format "%s %d×%d→%d×%d" af bw bh aw ah))
         ((and bd ad)
          (format "%s %d×%d→%s %d×%d" bf bw bh af aw ah))
         ((not (or bd ad))
          (when-let* ((xs (cl-remove-if #'string-empty-p
                                        (if same-fmt (list af) (list bf af)))))
            (string-join xs "→")))
         (t
          (when-let* ((xs (delq nil
                                (list (omnidiff-image--format-info-dim before)
                                      (omnidiff-image--format-info-dim after)))))
            (string-join xs "→")))))
    (when (or after before)
      (omnidiff-image--format-info-dim (or after before)))))

(defun omnidiff-image--header-delta-stat (pic)
  "Format propertized pixel-delta fragment for PIC, or nil."
  (let ((comp (omnidiff-picture-comparison pic))
        (pct (omnidiff-picture-changed-pct pic)))
    (cond
     ((and (numberp pct) (> pct 0.0))
      (omnidiff-image--propertize (format "%.1f%% Δ" pct) 'delta))
     ((eq comp 'identical)
      (omnidiff-image--propertize "identical" 'idx))
     ((memq comp '(resized resized-scaled))
      (omnidiff-image--propertize
       (if (eq comp 'resized) "resized" "scaled") 'delta))
     ((eq comp 'unknown)
      (let* ((raw (omnidiff-picture-raw-comparison pic))
             (short (when (and (stringp raw)
                               (not (string-empty-p raw))
                               (not (string= raw "unknown")))
                      (truncate-string-to-width raw 72 nil nil "…"))))
        (cond
         ((and short (string-prefix-p "animation:" short))
          (omnidiff-image--propertize short 'delta))
         (short
          (omnidiff-image--propertize (format "unverified · %s" short) 'idx))
         (t
          (omnidiff-image--propertize "unverified" 'idx))))))))

(defun omnidiff-image--header-size-stat (before after)
  "Format propertized byte-size stat fragment for BEFORE and AFTER infos."
  (let ((bs (and before (omnidiff-picture-info-bytes before)))
        (as (and after (omnidiff-picture-info-bytes after))))
    (cond
     ((and bs as (or (> bs 0) (> as 0)))
      (let ((d (- as bs)))
        (omnidiff-image--propertize
         (if (= d 0)
             (omnidiff-engine-format-bytes as)
           (format "%s%s" (if (> d 0) "+" "") (omnidiff-engine-format-bytes d)))
         'idx)))
     ((and as (> as 0))
      (omnidiff-image--propertize (omnidiff-engine-format-bytes as) 'add))
     ((and bs (> bs 0))
      (omnidiff-image--propertize (omnidiff-engine-format-bytes bs) 'rem)))))

(defun omnidiff-image-header-stats (file)
  "Return propertized stat fragments for FILE's header, or nil."
  (when-let* ((pic (omnidiff-engine-file-picture file))
              ((not (omnidiff-picture-svg-p pic))))
    (let* ((before (omnidiff-picture-before pic))
           (after (omnidiff-picture-after pic))
           (dim (omnidiff-image--header-dim-stat before after)))
      (delq nil
            (list (when dim (omnidiff-image--propertize dim 'idx))
                  (omnidiff-image--header-delta-stat pic)
                  (omnidiff-image--header-size-stat before after))))))

(defun omnidiff-image--detect-type (bytes &optional path)
  "Detect `(IMAGE-TYPE . MIME-STRING)' from unibyte BYTES and optional PATH."
  (when (and (stringp bytes) (> (length bytes) 0))
    (let ((len (length bytes)))
      (or (and (omnidiff-image-lfs-pointer-p bytes) '(lfs-pointer . nil))
          (when-let* ((hit (cl-find-if
                            (lambda (m) (string-prefix-p (car m) bytes))
                            `((,omnidiff-image--png-magic . png)
                              (,(unibyte-string #xff #xd8 #xff) . jpeg)
                              ("GIF87a" . gif)
                              ("GIF89a" . gif)
                              ("BM" . bmp)
                              (,(unibyte-string ?I ?I #x2a #x00) . tiff)
                              (,(unibyte-string ?M ?M #x00 #x2a) . tiff)
                              (,(unibyte-string #x00 #x00 #x01 #x00) . ico))))
                      (row (assq (cdr hit) omnidiff-image--formats)))
            (cons (car row) (cadr row)))
          (and (>= len 12)
               (string-prefix-p "RIFF" bytes)
               (string= (substring bytes 8 12) "WEBP")
               '(webp . "image/webp"))
          (and (>= len 12)
               (string= (substring bytes 4 8) "ftyp")
               (member (substring bytes 8 12)
                       '("heic" "heix" "mif1" "msf1" "hevc" "hevs"))
               '(heic . "image/heic"))
          (and (let ((case-fold-search t))
                 (or (string-match-p "<svg\\b" (substring bytes 0 (min 2048 len)))
                     (and path (omnidiff-media-svg-path-p path))))
               '(svg . "image/svg+xml"))
          (when-let* ((ext (and path (downcase (or (file-name-extension path) ""))))
                      (row (cl-find-if (lambda (e) (member ext (nth 3 e)))
                                       omnidiff-image--formats)))
            (cons (car row) (cadr row)))))))

(defun omnidiff-image--parse-svg-dimensions (bytes)
  "Extract `(WIDTH HEIGHT KIND)' from SVG BYTES, or nil if unspecified."
  (when (stringp bytes)
    (let ((head (substring bytes 0 (min 16384 (length bytes))))
          (case-fold-search t))
      (when (string-match "<svg\\b[^>]*>" head)
        (let* ((tag (match-string 0 head))
               (attr (lambda (re)
                       (when (string-match re tag)
                         (string-to-number (match-string 1 tag)))))
               (iw (funcall attr "[ \t\n\r]width=[\"']\\([0-9.]+\\)\\(?:px\\)?[\"']"))
               (ih (funcall attr "[ \t\n\r]height=[\"']\\([0-9.]+\\)\\(?:px\\)?[\"']"))
               (vb (when (string-match
                          (concat "[ \t\n\r]viewBox=[\"'][ \t\n\r]*[-0-9.]+"
                                  "[ \t\n\r,]+[-0-9.]+[ \t\n\r,]+\\([0-9.]+\\)"
                                  "[ \t\n\r,]+\\([0-9.]+\\)")
                          tag)
                     (cons (string-to-number (match-string 1 tag))
                           (string-to-number (match-string 2 tag))))))
          (cond
           ((and iw ih (> iw 0) (> ih 0))
            (list (float iw) (float ih) 'intrinsic))
           ((and vb (> (car vb) 0) (> (cdr vb) 0))
            (list (float (car vb)) (float (cdr vb)) 'viewbox))))))))

(defun omnidiff-image--disk-file-p (path)
  "Return PATH if it names an existing regular file other than `/dev/null'."
  (when (and (stringp path)
             (not (string-empty-p path))
             (not (string= path "/dev/null"))
             (file-regular-p path))
    path))

(defun omnidiff-image--too-large-p (size force-p)
  "Return non-nil if byte SIZE exceeds `omnidiff-image-max-bytes' unless FORCE-P."
  (and (not force-p)
       size
       (> omnidiff-image-max-bytes 0)
       (> size omnidiff-image-max-bytes)))

(defun omnidiff-image--file-side-spec (file side &optional dir)
  "Return `(OID DISK-PATH REL-PATH ABS-PATH)' for SIDE of `omnidiff-file' FILE."
  (let* ((before-p (eq side 'before))
         (rel (if before-p
                  (omnidiff-file-path file)
                (omnidiff-file-target-path file))))
    (list (if before-p (omnidiff-file-old-oid file) (omnidiff-file-new-oid file))
          (if before-p
              (omnidiff-file-before-disk-path file)
            (omnidiff-file-after-disk-path file))
          rel
          (when (and dir rel (not (string-empty-p rel)))
            (omnidiff-engine-expand-repo-path rel dir)))))

(defun omnidiff-image--smudge-lfs (raw dir force-p &optional oid path)
  "Smudge Git LFS pointer RAW under DIR if needed, respecting FORCE-P."
  (if (not (omnidiff-image-lfs-pointer-p raw))
      raw
    (cond
     ((omnidiff-image--too-large-p
       (omnidiff-image--lfs-pointer-declared-size raw) force-p)
      'too-large)
     ((and dir (or (not oid) path) (file-directory-p dir) (executable-find "git"))
      (let ((git (omnidiff-image--git-program))
            (default-directory dir)
            (coding-system-for-read 'no-conversion)
            (coding-system-for-write 'no-conversion))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (if (not (zerop (if oid
                              (call-process git nil '(t nil) nil
                                            "cat-file" "--filters"
                                            (concat "--path=" path) oid)
                            (call-process-region raw nil git nil '(t nil) nil
                                                 "lfs" "smudge"))))
              'lfs-pointer
            (let ((smudged (buffer-string)))
              (cond
               ((or (string-empty-p smudged)
                    (omnidiff-image-lfs-pointer-p smudged))
                'lfs-pointer)
               ((omnidiff-image--too-large-p (length smudged) force-p)
                'too-large)
               (t smudged)))))))
     (t 'lfs-pointer))))

(defun omnidiff-image--source-key (file side dir)
  "Return cache key identifying the bytes source for SIDE of FILE in DIR."
  (pcase-let* ((`(,oid ,disk _ ,abs) (omnidiff-image--file-side-spec file side dir))
               (valid-disk (omnidiff-image--disk-file-p disk))
               (path (cond (valid-disk (expand-file-name valid-disk))
                           ((eq side 'after) abs))))
    (cond
     (oid (cons 'oid oid))
     (path
      (let ((attrs (file-attributes (if valid-disk (file-truename path) path))))
        (list 'file path
              (and attrs (file-attribute-modification-time attrs))
              (and attrs (file-attribute-size attrs))))))))

(defun omnidiff-image--lfs-pointer-declared-size (raw)
  "Return declared integer byte size from Git LFS pointer RAW, or nil."
  (when (and (stringp raw)
             (let ((case-fold-search nil))
               (string-match "^size \\([0-9]+\\)\r?$" raw)))
    (string-to-number (match-string 1 raw))))

(defun omnidiff-image--smudge-disk-lfs-if-needed (raw dir force-p)
  "Smudge RAW if it is a Git LFS pointer read from disk under DIR."
  (omnidiff-image--smudge-lfs raw dir force-p))

(defun omnidiff-image--read-file-bytes (path force-p &optional lfs-dir)
  "Read regular file PATH, returning unibyte bytes or a status symbol."
  (if (not (omnidiff-image--disk-file-p path))
      'missing
    (let* ((abs (expand-file-name path))
           (size (file-attribute-size (file-attributes (file-truename abs)))))
      (if (omnidiff-image--too-large-p size force-p)
          'too-large
        (omnidiff-image--smudge-disk-lfs-if-needed
         (let ((file-name-handler-alist nil))
           (with-temp-buffer
             (set-buffer-multibyte nil)
             (insert-file-contents-literally abs)
             (buffer-string)))
         (or lfs-dir (file-name-directory abs))
         force-p)))))

(defun omnidiff-image--read-git-blob (oid path repo-dir force-p &optional known-bytes)
  "Read Git blob OID in REPO-DIR, returning bytes or a status symbol."
  (let* ((git (omnidiff-image--git-program))
         (default-directory repo-dir)
         (size (or (and (integerp known-bytes) (> known-bytes 0) known-bytes)
                   (with-temp-buffer
                     (when (zerop (call-process git nil '(t nil) nil
                                                "cat-file" "-s" oid))
                       (let ((n (string-to-number (string-trim (buffer-string)))))
                         (when (>= n 0) n)))))))
    (if (omnidiff-image--too-large-p size force-p)
        'too-large
      (let ((coding-system-for-read 'no-conversion))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (if (not (zerop (call-process git nil '(t nil) nil
                                        "cat-file" "blob" oid)))
              'missing
            (omnidiff-image--smudge-lfs (buffer-string) repo-dir force-p oid path)))))))

(defun omnidiff-image--collect-prefetch-oids (files)
  "Return `(OIDS . META-TABLE)' of uncached Git blob OIDs for FILES."
  (let ((meta (make-hash-table :test #'equal))
        (count 0)
        (limit (if (> omnidiff-image-auto-load-limit 0)
                   omnidiff-image-auto-load-limit
                 most-positive-fixnum))
        all-oids)
    (dolist (file files)
      (when-let* ((pic (omnidiff-image-file-picture file))
                  (fp (omnidiff-image--state-force-load
                       (omnidiff-image--state-for file)))
                  ((and (omnidiff-image-should-render-preview-p pic)
                        (or (< count limit) fp))))
        (setq count (1+ count))
        (dolist (side '(before after))
          (pcase-let* ((`(,oid _ ,rel _) (omnidiff-image--file-side-spec file side))
                       (info (if (eq side 'before)
                                 (omnidiff-picture-before pic)
                               (omnidiff-picture-after pic)))
                       (cached (and oid (gethash (cons 'oid oid)
                                                 omnidiff-image--bytes-cache))))
            (when (and oid (or (null cached) (and fp (eq cached 'too-large))))
              (let ((cur (gethash oid meta))
                    (nb (and info
                             (> (omnidiff-picture-info-bytes info) 0)
                             (omnidiff-picture-info-bytes info))))
                (unless cur (push oid all-oids))
                (puthash oid
                         (list (or (nth 0 cur) rel)
                               (or nb (nth 1 cur))
                               (or fp (nth 2 cur)))
                         meta)))))))
    (cons (nreverse all-oids) meta)))

(defun omnidiff-image--git-cat-file-batch (git flag oids unibyte-p handler)
  "Run `git cat-file FLAG' for OIDS and invoke HANDLER per header line."
  (when oids
    (with-temp-buffer
      (when unibyte-p (set-buffer-multibyte nil))
      (when (zerop (call-process-region
                    (concat (string-join oids "\n") "\n")
                    nil git nil '(t nil) nil "cat-file" flag))
        (goto-char (point-min))
        (dolist (oid oids)
          (when (< (point) (point-max))
            (let ((hdr (split-string
                        (buffer-substring-no-properties
                         (point) (line-end-position))
                        " ")))
              (forward-line 1)
              (funcall handler oid hdr))))))))

(defun omnidiff-image-prefetch-blobs (files repo-dir)
  "Batch-prefetch uncached Git image blobs for FILES in REPO-DIR."
  (when (and omnidiff-image-enabled
             repo-dir
             (omnidiff-image--display-graphic-p)
             (file-directory-p repo-dir))
    (omnidiff-image--ensure-caches)
    (pcase-let* ((`(,all-oids . ,meta)
                  (omnidiff-image--collect-prefetch-oids files)))
      (when all-oids
        (let ((git (omnidiff-image--git-program))
              (default-directory repo-dir)
              (cache omnidiff-image--bytes-cache)
              (skip (make-hash-table :test #'equal))
              (coding-system-for-read 'no-conversion)
              (coding-system-for-write 'no-conversion)
              unknown-oids fetch-oids)
          (dolist (oid all-oids)
            (pcase-let ((`(,_ ,known ,fp) (gethash oid meta)))
              (cond
               ((omnidiff-image--too-large-p known fp)
                (puthash (cons 'oid oid) 'too-large cache))
               ((and (not fp) (> omnidiff-image-max-bytes 0) (null known))
                (push oid unknown-oids)
                (push oid fetch-oids))
               (t (push oid fetch-oids)))))
          (omnidiff-image--git-cat-file-batch
           git "--batch-check" (nreverse unknown-oids) nil
           (lambda (oid hdr)
             (cond
              ((equal (nth 1 hdr) "missing")
               (puthash oid t skip))
              ((> (string-to-number (or (nth 2 hdr) "0")) omnidiff-image-max-bytes)
               (puthash (cons 'oid oid) 'too-large cache)
               (puthash oid t skip)))))
          (omnidiff-image--git-cat-file-batch
           git "--batch"
           (cl-remove-if (lambda (o) (gethash o skip)) (nreverse fetch-oids))
           t
           (lambda (oid hdr)
             (unless (equal (nth 1 hdr) "missing")
               (pcase-let* ((`(,rel _ ,fp) (gethash oid meta))
                            (sz (string-to-number (or (nth 2 hdr) "0")))
                            (end (min (point-max) (+ (point) sz)))
                            (val (if (omnidiff-image--too-large-p sz fp)
                                     'too-large
                                   (omnidiff-image--smudge-lfs
                                    (buffer-substring-no-properties (point) end)
                                    repo-dir fp oid rel))))
                 (puthash (cons 'oid oid) val cache)
                 (goto-char (min (point-max) (1+ end))))))))))))

(defun omnidiff-image--fetch-side-bytes (file pic side repo-dir force-p)
  "Load unibyte image bytes for SIDE (`before' or `after') of FILE."
  (unless (or (and (eq side 'before) (eq (omnidiff-file-status file) 'added))
              (and (eq side 'after) (eq (omnidiff-file-status file) 'deleted)))
    (omnidiff-image--ensure-caches)
    (pcase-let* ((`(,oid ,disk ,rel ,abs)
                  (omnidiff-image--file-side-spec file side repo-dir))
                 (dp (omnidiff-image--disk-file-p disk))
                 (info (when pic
                         (if (eq side 'before)
                             (omnidiff-picture-before pic)
                           (omnidiff-picture-after pic))))
                 (key (omnidiff-image--source-key file side repo-dir))
                 (cached (and key (gethash key omnidiff-image--bytes-cache))))
      (cond
       ((and (stringp cached) (> (length cached) 0))
        (if (not (omnidiff-image-lfs-pointer-p cached))
            cached
          (let ((smudged (if (and oid repo-dir)
                             (omnidiff-image--smudge-lfs cached repo-dir force-p oid rel)
                           (omnidiff-image--smudge-disk-lfs-if-needed
                            cached repo-dir force-p))))
            (when key (puthash key smudged omnidiff-image--bytes-cache))
            smudged)))
       ((or (eq cached 'lfs-pointer)
            (and (eq cached 'too-large) (not force-p)))
        cached)
       (t
        (let ((data (cond
                     ((and oid repo-dir)
                      (let ((blob (omnidiff-image--read-git-blob
                                   oid rel repo-dir force-p
                                   (and info (omnidiff-picture-info-bytes info)))))
                        (if (and (eq blob 'missing) (eq side 'after) (or dp abs))
                            (omnidiff-image--read-file-bytes (or dp abs) force-p repo-dir)
                          blob)))
                     ((and (null oid) dp)
                      (omnidiff-image--read-file-bytes dp force-p repo-dir))
                     ((and (eq side 'after) abs)
                      (omnidiff-image--read-file-bytes abs force-p repo-dir))
                     (t 'missing))))
          (when key (puthash key data omnidiff-image--bytes-cache))
          data))))))

(defun omnidiff-image--display-graphic-p ()
  "Return non-nil when the current buffer's target frame supports GUI images."
  (let ((win (or (get-buffer-window (current-buffer) t) (selected-window))))
    (display-graphic-p (if win (window-frame win) (selected-frame)))))

(defun omnidiff-image--viewport-px ()
  "Return `(AVAIL-WIDTH-PX . MAX-HEIGHT-PX)' for the narrowest visible window."
  (let* ((wins (or (get-buffer-window-list (current-buffer) nil t)
                   (list (selected-window))))
         (gui (omnidiff-image--display-graphic-p))
         (ww (cl-reduce #'min
                        (mapcar (lambda (w)
                                  (if (and gui w)
                                      (window-body-width w t)
                                    (* (or (and w (window-body-width w)) 120) 8)))
                                wins)))
         (wh (cl-reduce #'min
                        (mapcar (lambda (w)
                                  (if (and gui w)
                                      (window-body-height w t)
                                    (* (or (and w (window-body-height w)) 40) 16)))
                                wins))))
    (cons (max 80 (- ww 40))
          (max 120 (if (floatp omnidiff-image-max-height)
                       (round (* wh (max 0.2 (min 0.95 omnidiff-image-max-height))))
                     omnidiff-image-max-height)))))

(defun omnidiff-image--fit-size (src-w src-h max-w max-h &optional upscale zoom)
  "Compute `(DISP-W . DISP-H)' fitting SRC-W x SRC-H into MAX-W x MAX-H."
  (let ((w (float (if (and src-w (> src-w 0)) src-w 400)))
        (h (float (if (and src-h (> src-h 0)) src-h 300))))
    (if (and (numberp zoom) (> zoom 0.0))
        (let ((s (min (float zoom)
                      (/ 4096.0 (max 1.0 w))
                      (/ 4096.0 (max 1.0 h)))))
          (cons (max 1 (round (* w s))) (max 1 (round (* h s)))))
      (let* ((tiny (and upscale (< w 160.0) (< h 160.0)))
             (mw (max 1 (if tiny (min max-w 256) max-w)))
             (mh (max 1 (if tiny (min max-h 256) max-h)))
             (s (min (/ (float mw) w) (/ (float mh) h)))
             (eff (if upscale s (min 1.0 s))))
        (cons (max 1 (round (* w eff))) (max 1 (round (* h eff))))))))

(defun omnidiff-image--theme-hex (kind)
  "Return theme color hex or dark-mode boolean for KIND."
  (let* ((bg (omnidiff-theme-color-hex (face-background 'default nil t)))
         (dark (if bg
                   (omnidiff-theme-dark-color-p bg)
                 (eq (frame-parameter nil 'background-mode) 'dark))))
    (pcase kind
      ('dark dark)
      ('bg (or bg (if dark "#181a20" "#ffffff")))
      (_ (pcase-let ((`(,face ,dark-fb ,light-fb)
                      (pcase kind
                        ('accent '(omnidiff-file-accent "#61afef" "#2454a8"))
                        ('frame  '(omnidiff-image-frame "#3d4252" "#c8cbd4"))
                        (_       '(omnidiff-image-diff-highlight "#e65c8e" "#c82d63")))))
           (or (omnidiff-theme-color-hex (face-foreground face nil t))
               (if dark dark-fb light-fb)))))))

(defun omnidiff-image--svg-rect (w h fill &optional x y extra)
  "Return an SVG `<rect>' element of size W x H with FILL and optional X Y EXTRA."
  (format "<rect%s width=\"%s\" height=\"%s\" fill=\"%s\"%s/>"
          (if x (format " x=\"%s\" y=\"%s\"" x y) "")
          w h fill (or extra "")))

(defun omnidiff-image--region-cache-key (regs ridx w h &optional highlight)
  "Return cache key component for highlighted REGS overlay at RIDX on W x H."
  (when regs
    (list (length regs) ridx (or highlight (omnidiff-image--theme-hex 'diff)) w h)))

(defun omnidiff-image--backdrop-defs (backdrop dark-p)
  "Return `(SVG-DEFS . FILL-VALUE)' for BACKDROP in DARK-P theme."
  (pcase backdrop
    ('checker
     (let ((c1 (if dark-p "#1e2028" "#eff0f4"))
           (c2 (if dark-p "#272a34" "#ffffff")))
       (cons (concat "<defs><pattern id=\"chk\" width=\"16\" height=\"16\""
                     " patternUnits=\"userSpaceOnUse\">"
                     (omnidiff-image--svg-rect 16 16 c1)
                     (omnidiff-image--svg-rect 8 8 c2)
                     (omnidiff-image--svg-rect 8 8 c2 8 8)
                     "</pattern></defs>")
             "url(#chk)")))
    ('light '("" . "#f6f7fa"))
    ('dark  '("" . "#15171e"))
    (_ (cons "" (omnidiff-image--theme-hex 'bg)))))

(defun omnidiff-image--svg-embed-p (mime)
  "Return non-nil when MIME can be embedded as a data URI inside SVG."
  (and (image-type-available-p 'svg)
       (cl-some (lambda (row)
                  (and (nth 4 row) (equal (cadr row) mime)))
                omnidiff-image--formats)))

(defun omnidiff-image--svg-regions-markup (w h regs ridx src-w src-h)
  "Render SVG highlight rectangles for changed REGS scaled onto W x H."
  (when (and regs (> (or src-w w) 0) (> (or src-h h) 0))
    (let ((sx (/ (float w) (or src-w w)))
          (sy (/ (float h) (or src-h h)))
          (hi (omnidiff-image--theme-hex 'diff))
          (active (or ridx 0))
          (idx 0)
          parts)
      (dolist (reg regs)
        (let* ((rw (* (omnidiff-picture-region-width reg) sx))
               (rh (* (omnidiff-picture-region-height reg) sy))
               (bw (max 12.0 rw))
               (bh (max 12.0 rh))
               (x (max 1.0 (min (- w bw 1.0)
                                (- (* (omnidiff-picture-region-x reg) sx)
                                   (/ (- bw rw) 2.0)))))
               (y (max 1.0 (min (- h bh 1.0)
                                (- (* (omnidiff-picture-region-y reg) sy)
                                   (/ (- bh rh) 2.0)))))
               (geom (format "<rect x=\"%.1f\" y=\"%.1f\" width=\"%.1f\" height=\"%.1f\" fill=\"none\" "
                             x y bw bh)))
          (push (if (= idx active)
                    (concat geom "stroke=\"rgba(0,0,0,0.55)\" stroke-width=\"3.5\"/>"
                            geom (format "stroke=\"%s\" stroke-width=\"1.8\"/>" hi))
                  (format "%sstroke=\"%s\" stroke-width=\"1.2\" stroke-dasharray=\"4 2\" opacity=\"0.78\"/>"
                          geom hi))
                parts)
          (setq idx (1+ idx))))
      (apply #'concat (nreverse parts)))))

(defun omnidiff-image--wrap-svg (w h body &optional regs ridx src-w src-h viewbox)
  "Wrap BODY in an `<svg>' document of size W x H with optional REGS overlay."
  (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" height=\"%d\" viewBox=\"%s\">%s%s</svg>"
          w h (or viewbox (format "0 0 %d %d" w h)) body
          (or (omnidiff-image--svg-regions-markup w h regs ridx src-w src-h) "")))

(defun omnidiff-image--svg-image-tag (mime key bytes w h &optional pixelated)
  "Return an SVG `<image>' tag embedding BYTES (cached by KEY) at W x H."
  (omnidiff-image--ensure-caches)
  (let ((b64 (or (and key (gethash key omnidiff-image--b64-cache))
                 (let ((encoded (omnidiff-engine-base64-encode bytes)))
                   (when key (puthash key encoded omnidiff-image--b64-cache))
                   encoded))))
    (format "<image href=\"data:%s;base64,%s\" width=\"%d\" height=\"%d\" preserveAspectRatio=\"none\"%s/>"
            mime b64 w h
            (if pixelated " style=\"image-rendering: pixelated\"" ""))))

(defun omnidiff-image--view-descriptor
    (ck bytes type mime sw sh dw dh &optional exact ascent backdrop regs ridx card-key slot rw rh)
  "Create or retrieve a cached image descriptor for displaying BYTES at DW x DH."
  (let* ((asc (or ascent 'center))
         (pix (and (not (eq type 'svg)) (> sw 0) (> dw sw)))
         (use-svg (and (omnidiff-image--svg-embed-p mime)
                       (or (and backdrop (not (eq backdrop 'none))) regs pix))))
    (if (not use-svg)
        (when (and bytes type (image-type-available-p type))
          (omnidiff-image--ensure-caches)
          (let ((key (list 'native ck type dw dh exact asc)))
            (or (gethash key omnidiff-image--img-cache)
                (when-let* ((img (apply #'create-image bytes type t
                                        :scale 1 :ascent asc
                                        (if exact
                                            (list :width dw :height dh)
                                          (list :max-width dw :max-height dh)))))
                  (puthash key img omnidiff-image--img-cache)))))
      (let ((dark (omnidiff-image--theme-hex 'dark))
            (rxw (or rw sw))
            (rxh (or rh sh)))
        (omnidiff-image--cached-slot-desc
         (or card-key ck) (or slot 'view)
         (list 'svg-wrap ck mime dw dh asc backdrop dark pix
               (omnidiff-image--region-cache-key regs ridx rxw rxh))
         (lambda ()
           (pcase-let ((`(,defs . ,fill) (omnidiff-image--backdrop-defs backdrop dark)))
             (create-image
              (omnidiff-image--wrap-svg
               dw dh
               (concat defs
                       (if (and backdrop (not (eq backdrop 'none)))
                           (omnidiff-image--svg-rect dw dh fill)
                         "")
                       (omnidiff-image--svg-image-tag mime ck bytes dw dh pix))
               regs ridx rxw rxh)
              'svg t :scale 1 :ascent asc))))))))

(defun omnidiff-image--ctx-descriptor (ctx side dw dh &optional exact ascent regs ridx rw rh)
  "Create or retrieve display descriptor for SIDE in CTX at DW x DH."
  (let ((s (omnidiff-image--ctx-side ctx side)))
    (omnidiff-image--view-descriptor
     (omnidiff-image--side-key s)
     (omnidiff-image--side-bytes s)
     (omnidiff-image--side-type s)
     (omnidiff-image--side-mime s)
     (omnidiff-image--side-width s)
     (omnidiff-image--side-height s)
     dw dh exact ascent
     (omnidiff-image--ctx-backdrop ctx)
     regs ridx
     (omnidiff-image--ctx-card-key ctx)
     (if (eq side 'before) 'view-before 'view-after)
     rw rh)))

(defun omnidiff-image--divider-descriptor (kind height &optional width)
  "Return cached SVG divider descriptor of KIND (`pane' or `swipe')."
  (when (image-type-available-p 'svg)
    (omnidiff-image--ensure-caches)
    (let* ((h (max 1 height))
           (w (max 1 (or width 13)))
           (color (omnidiff-image--theme-hex (if (eq kind 'swipe) 'accent 'frame)))
           (key (list 'divider kind color w h)))
      (or (gethash key omnidiff-image--img-cache)
          (let ((body (pcase kind
                        ('pane (omnidiff-image--svg-rect 1 h color 6 0))
                        ((guard (>= w 3))
                         (concat (omnidiff-image--svg-rect 1 h "rgba(0,0,0,0.55)" 0 0)
                                 (omnidiff-image--svg-rect (- w 2) h "#ffffff" 1 0)
                                 (omnidiff-image--svg-rect 1 h "rgba(0,0,0,0.55)" (1- w) 0)
                                 (omnidiff-image--svg-rect
                                  w 18 color 0 (max 0 (- (/ h 2) 9)) " rx=\"1.5\"")))
                        (_ (omnidiff-image--svg-rect 1 h color)))))
            (when-let* ((img (create-image
                              (omnidiff-image--wrap-svg (if (eq kind 'pane) 13 w) h body)
                              'svg t :scale 1
                              :ascent (if (eq kind 'pane) 0 'center))))
              (puthash key img omnidiff-image--img-cache)))))))

(defun omnidiff-image--build-svg-onion
    (b-key b-bytes b-mime a-key a-bytes a-mime disp-w disp-h opacity backdrop dark-p
           &optional regions active-ridx src-w src-h)
  "Build an alpha-correct SVG onion-skin composite over an opaque BACKDROP."
  (pcase-let* ((`(,defs . ,fill) (omnidiff-image--backdrop-defs backdrop dark-p))
               (bg (omnidiff-image--svg-rect disp-w disp-h fill))
               (layer (lambda (mime key bytes)
                        (concat bg (omnidiff-image--svg-image-tag mime key bytes disp-w disp-h))))
               (body (cond
                      ((>= opacity 0.999) (funcall layer a-mime a-key a-bytes))
                      ((<= opacity 0.001) (funcall layer b-mime b-key b-bytes))
                      (t (format "<g>%s</g><g opacity=\"%.3f\">%s</g>"
                                 (funcall layer b-mime b-key b-bytes)
                                 opacity
                                 (funcall layer a-mime a-key a-bytes))))))
    (omnidiff-image--wrap-svg disp-w disp-h (concat defs body)
                              regions active-ridx src-w src-h)))

(defun omnidiff-image--build-svg-diff
    (b-key b-bytes b-mime a-key a-bytes a-mime disp-w disp-h gain
           &optional regions active-ridx src-w src-h)
  "Build an alpha-aware SVG difference preview in display coordinates."
  (let* ((g (max 1.0 (float (or gain 1.0))))
         (amp (> g 1.01))
         (gray (omnidiff-image--svg-rect disp-w disp-h "#808080"))
         (defs (if amp
                   (format
                    (concat "<defs><filter id=\"amp\" x=\"0\" y=\"0\" width=\"100%%\""
                            " height=\"100%%\" color-interpolation-filters=\"sRGB\">"
                            "<feColorMatrix type=\"matrix\" values=\""
                            "%.2f 0 0 0 0  0 %.2f 0 0 0  0 0 %.2f 0 0  0 0 0 1 0\"/>"
                            "</filter></defs>")
                    g g g)
                 "")))
    (omnidiff-image--wrap-svg
     disp-w disp-h
     (concat defs
             (omnidiff-image--svg-rect disp-w disp-h "#000000")
             (format "<g%s style=\"isolation: isolate\"><g style=\"isolation: isolate\">"
                     (if amp " filter=\"url(#amp)\"" ""))
             gray
             (omnidiff-image--svg-image-tag b-mime b-key b-bytes disp-w disp-h)
             "</g><g style=\"isolation: isolate; mix-blend-mode: difference\">"
             gray
             (omnidiff-image--svg-image-tag a-mime a-key a-bytes disp-w disp-h)
             "</g></g>")
     regions active-ridx src-w src-h)))

(defun omnidiff-image--build-svg-delta-desc
    (card-key b-key b-bytes b-mime a-key a-bytes a-mime disp-w disp-h gain
              regions active-ridx src-w src-h highlight)
  "Return cached built-in SVG RGB+alpha difference descriptor, or nil."
  (when (and (omnidiff-image--svg-embed-p b-mime)
             (omnidiff-image--svg-embed-p a-mime))
    (omnidiff-image--cached-slot-desc
     (or card-key b-key) 'svg-diff
     (list 'svg-diff b-key a-key disp-w disp-h gain
           (omnidiff-image--region-cache-key regions active-ridx src-w src-h highlight))
     (lambda ()
       (create-image
        (omnidiff-image--build-svg-diff
         b-key b-bytes b-mime a-key a-bytes a-mime
         disp-w disp-h gain regions active-ridx src-w src-h)
        'svg t :scale 1 :ascent 'center)))))

(defun omnidiff-image--magick-bins ()
  "Resolve and cache `(COMPARE-ARGV . CONVERT-ARGV)' for current `exec-path'."
  (if (and omnidiff-image--magick-bins-cache
           (equal (car omnidiff-image--magick-bins-cache) exec-path))
      (cdr omnidiff-image--magick-bins-cache)
    (let ((magick (executable-find "magick")))
      (cdr (setq omnidiff-image--magick-bins-cache
                 (cons (copy-sequence exec-path)
                       (cons (or (when magick (list magick "compare"))
                                 (when-let* ((bin (executable-find "compare")))
                                   (list bin)))
                             (or (when magick (list magick))
                                 (when-let* ((bin (executable-find "convert")))
                                   (list bin))))))))))

(defun omnidiff-image--magick-command ()
  "Return argv for ImageMagick `compare', or nil."
  (car (omnidiff-image--magick-bins)))

(defun omnidiff-image--magick-convert-command ()
  "Return argv for `magick'/`convert', or nil."
  (cdr (omnidiff-image--magick-bins)))

(defun omnidiff-image--diff-styles (magick-p &optional state)
  "Return available diff styles for MAGICK-P, or effective style for STATE."
  (let* ((core (and magick-p (omnidiff-engine-core-available-p)))
         (conv (and magick-p (or core (omnidiff-image--magick-convert-command))))
         (cmp (and magick-p (or core (omnidiff-image--magick-command))))
         (avail (delq nil (list (when conv 'spotlight-sbs)
                                (when conv 'spotlight)
                                (when cmp 'mask)
                                'delta))))
    (if (null state)
        avail
      (let ((pref (or (omnidiff-image--state-diff-style state)
                      omnidiff-image-diff-style)))
        (if (memq pref avail) pref (or (car avail) 'delta))))))

(defun omnidiff-image--write-binary (path bytes)
  "Write unibyte BYTES to PATH without coding conversion and return PATH."
  (let ((file-name-handler-alist nil)
        (write-region-inhibit-fsync t)
        (coding-system-for-write 'no-conversion))
    (write-region bytes nil path nil 'silent)
    path))

(defun omnidiff-image--read-png (path)
  "Read PNG file at PATH if present and valid, returning unibyte bytes or nil."
  (when (file-exists-p path)
    (let ((bs (omnidiff-image--read-file-bytes path t)))
      (when (and (stringp bs) (string-prefix-p omnidiff-image--png-magic bs))
        bs))))

(defun omnidiff-image--finish-magick-worker
    (proc entry buf tmpdir card-key diff-key expected-style expected-fuzz card-ov read-result-fn)
  "Handle completion of async ImageMagick worker PROC for DIFF-KEY."
  (unwind-protect
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when (memq entry omnidiff-image--workers)
            (setq omnidiff-image--workers (delq entry omnidiff-image--workers))
            (if (not (eq (process-status proc) 'exit))
                (when (and omnidiff-image--magick-cache
                           (eq (gethash diff-key omnidiff-image--magick-cache) 'pending))
                  (remhash diff-key omnidiff-image--magick-cache))
              (let ((res (funcall read-result-fn (process-exit-status proc) tmpdir)))
                (when omnidiff-image--magick-cache
                  (if res
                      (omnidiff-image--put-magick-cache card-key diff-key res)
                    (puthash diff-key 'failed omnidiff-image--magick-cache)))
                (when-let* ((card-ov)
                            ((overlay-buffer card-ov))
                            (st (omnidiff-image--state-for
                                 (overlay-get card-ov 'omnidiff-image-file)))
                            ((eq (or (omnidiff-image--state-mode st)
                                     omnidiff-image-default-mode)
                                 'diff))
                            ((eq (omnidiff-image--diff-styles t st) expected-style))
                            ((eql (or (omnidiff-image--state-diff-fuzz st)
                                      omnidiff-image-diff-fuzz)
                                  expected-fuzz)))
                  (omnidiff-image--rerender-card card-ov nil)))))))
    (omnidiff-engine-delete-dirs (list tmpdir))))

(defun omnidiff-image--spawn-magick-worker
    (proc-name tmp-prefix card-key diff-key expected-style expected-fuzz
               b-bytes b-type a-bytes a-type card-ov build-cmd-fn read-result-fn)
  "Spawn an async ImageMagick worker for DIFF-KEY and refresh CARD-OV."
  (let* ((buf (current-buffer))
         (tmpdir (make-temp-file tmp-prefix t))
         (fb (expand-file-name
              (concat "before" (or (nth 2 (assq b-type omnidiff-image--formats)) ".img"))
              tmpdir))
         (fa (expand-file-name
              (concat "after" (or (nth 2 (assq a-type omnidiff-image--formats)) ".img"))
              tmpdir))
         (cmd (funcall build-cmd-fn tmpdir fb fa))
         (entry (cons nil tmpdir)))
    (puthash diff-key 'pending omnidiff-image--magick-cache)
    (push entry omnidiff-image--workers)
    (condition-case nil
        (progn
          (omnidiff-image--write-binary fb b-bytes)
          (omnidiff-image--write-binary fa a-bytes)
          (setcar entry
                  (make-process
                   :name proc-name
                   :buffer nil
                   :command cmd
                   :connection-type 'pipe
                   :noquery t
                   :filter #'ignore
                   :sentinel
                   (lambda (p _ev)
                     (when (memq (process-status p) '(exit signal))
                       (omnidiff-image--finish-magick-worker
                        p entry buf tmpdir card-key diff-key
                        expected-style expected-fuzz card-ov read-result-fn))))))
      (error
       (setq omnidiff-image--workers (delq entry omnidiff-image--workers))
       (puthash diff-key 'failed omnidiff-image--magick-cache)
       (omnidiff-engine-delete-dirs (list tmpdir))))))

(defun omnidiff-image--start-magick-diff
    (card-key diff-key b-bytes b-type a-bytes a-type highlight fuzz card-ov)
  "Launch async ImageMagick `compare' for DIFF-KEY and refresh CARD-OV."
  (when-let* ((base (omnidiff-image--magick-command)))
    (let ((low (if (omnidiff-image--theme-hex 'dark)
                   "rgba(20,22,30,0.65)"
                 "rgba(246,247,250,0.72)"))
          (fuzz-args (when (and (integerp fuzz) (> fuzz 0))
                       (list "-fuzz" (format "%d%%" fuzz)))))
      (omnidiff-image--spawn-magick-worker
       "omnidiff-magick" "omnidiff-magick-" card-key diff-key 'mask fuzz
       b-bytes b-type a-bytes a-type card-ov
       (lambda (dir fb fa)
         (append base fuzz-args
                 (list "-highlight-color" highlight
                       "-lowlight-color" low
                       fb fa (expand-file-name "diff.png" dir))))
       (lambda (rc dir)
         (when (memq rc '(0 1))
           (omnidiff-image--read-png (expand-file-name "diff.png" dir))))))))

(defun omnidiff-image--spotlight-side-args (reg sbs dark-p)
  "Return ImageMagick CLI fragments styling spotlight register REG."
  `(,reg "-alpha" "off" "-colorspace" "Gray" "-colorspace" "sRGB"
    "-evaluate" "multiply" ,(if dark-p "0.68" "0.62")
    "-evaluate" "add" ,(if dark-p "3%" "34%")
    "(" ,reg "-alpha" "off" "-fill" ,(if dark-p "#f0a848" "#d97706")
    "-colorize" ,(if sbs "18%" (if dark-p "24%" "22%")) ")"
    "mpr:mask" "-compose" "Over" "-composite"
    "(" ,reg "-alpha" "extract" ")" "-compose" "CopyOpacity" "-composite"
    "-type" "TrueColorAlpha"
    "(" ,reg "-alpha" "opaque" "-fill" ,(if dark-p "#f5be6b" "#b45309")
    "-colorize" "100%"
    "(" "mpr:edge" "-evaluate" "multiply" ,(if dark-p "0.35" "0.40") ")"
    "-compose" "CopyOpacity" "-composite" ")" "-compose" "Over" "-composite"))

(defun omnidiff-image--start-magick-spotlight
    (card-key diff-key b-bytes b-type a-bytes a-type style dark-p fuzz card-ov)
  "Launch async ImageMagick spotlight diff for DIFF-KEY and refresh CARD-OV."
  (when-let* ((base (omnidiff-image--magick-convert-command)))
    (let* ((sbs (eq style 'spotlight-sbs))
           (thr (if (and (integerp fuzz) (> fuzz 0)) (format "%d%%" fuzz) "0.2%")))
      (omnidiff-image--spawn-magick-worker
       "omnidiff-magick-spot" "omnidiff-spot-" card-key diff-key style fuzz
       b-bytes b-type a-bytes a-type card-ov
       (lambda (dir fb fa)
         (append base
                 `(,fb "-alpha" "set" "-colorspace" "sRGB" "-write" "mpr:b" "+delete"
                   ,fa "-alpha" "set" "-colorspace" "sRGB" "-write" "mpr:a" "+delete"
                   "(" "mpr:b" "mpr:a" "-alpha" "off" "-compose" "Difference"
                   "-composite" "-channel" "RGB" "-separate" "+channel" ")"
                   "(" "(" "mpr:b" "-alpha" "extract" ")"
                   "(" "mpr:a" "-alpha" "extract" ")"
                   "-compose" "Difference" "-composite" ")"
                   "-evaluate-sequence" "max" "-threshold" ,thr
                   "-write" "mpr:mask" "+delete"
                   "mpr:mask" "(" "+clone" "-morphology" "Dilate" "Octagon:1" ")"
                   "+swap" "-compose" "MinusSrc" "-composite"
                   "-write" "mpr:edge" "+delete")
                 (when sbs
                   (append (omnidiff-image--spotlight-side-args "mpr:b" sbs dark-p)
                           (list "-write"
                                 (concat "PNG32:"
                                         (expand-file-name "spot-before.png" dir))
                                 "+delete")))
                 (omnidiff-image--spotlight-side-args "mpr:a" sbs dark-p)
                 (list (concat "PNG32:" (expand-file-name "spot-after.png" dir)))))
       (lambda (rc dir)
         (when (zerop rc)
           (let ((ab (omnidiff-image--read-png (expand-file-name "spot-after.png" dir)))
                 (bb (when sbs
                       (omnidiff-image--read-png
                        (expand-file-name "spot-before.png" dir)))))
             (when (and ab (or (not sbs) bb))
               (if sbs (cons bb ab) ab)))))))))

(defun omnidiff-image--mode-available-p (ctx mode)
  "Check MODE in CTX, including the two command-only comparisons."
  (pcase mode
    ('onion (and (omnidiff-image--ctx-compat ctx)
                 (omnidiff-image--ctx-svg-embed-p ctx)))
    ('blink (eq (omnidiff-image--ctx-status ctx) 'dual))
    (_ (memq mode (omnidiff-image--ctx-avail-modes ctx)))))

(defun omnidiff-image--effective-mode (ctx)
  "Return the effective comparison mode for a pair in CTX."
  (let ((mode (omnidiff-image--state-mode (omnidiff-image--ctx-state ctx))))
    (cond
     ((omnidiff-image--mode-available-p ctx mode) mode)
     ((memq omnidiff-image-default-mode (omnidiff-image--ctx-avail-modes ctx))
      omnidiff-image-default-mode)
     (t 'side-by-side))))

(defun omnidiff-image--region-grid-dims (pic bw bh aw ah)
  "Return `(GRID-W . GRID-H)' coordinate space for PIC's region boxes."
  (let ((scaled (and pic
                     (eq (omnidiff-picture-comparison pic) 'resized-scaled)
                     (> bw 0) (> bh 0) (> aw 0) (> ah 0))))
    (cons (max 1 (round (if scaled (min bw aw) (max bw aw))))
          (max 1 (round (if scaled (min bh ah) (max bh ah)))))))

(defun omnidiff-image--swipe-value (state pic region-w)
  "Return clamped swipe ratio in [0.0, 1.0] for STATE and PIC."
  (max 0.0 (min 1.0 (or (omnidiff-image--state-swipe state)
                        (omnidiff-image--default-swipe pic (or region-w 0))))))

(defun omnidiff-image--default-swipe (pic img-w)
  "Compute smart initial swipe split ratio for PIC of pixel width IMG-W."
  (if-let* ((reg (when (> img-w 0)
                   (cl-find-if
                    (lambda (r)
                      (let ((w (omnidiff-picture-region-width r)))
                        (and (> w 0) (< w (* 0.85 img-w)))))
                    (and pic (omnidiff-picture-regions pic))))))
      (max 0.15
           (min 0.85
                (/ (round (* (/ (+ (omnidiff-picture-region-x reg)
                                   (/ (float (omnidiff-picture-region-width reg)) 2.0))
                                img-w)
                             20.0))
                   20.0)))
    0.5))

(defun omnidiff-image--insert-toolbar (active avail state &optional frags pic img-w)
  "Insert card toolbar highlighting ACTIVE mode among AVAIL modes."
  (cl-flet ((chip (mode active-p)
              (let ((label (pcase mode
                             ('side-by-side "1:2-up")
                             ('diff "3:diff")
                             ('swipe
                              (if active-p
                                  (format "2:swipe %d%%"
                                          (round (* 100.0
                                                    (omnidiff-image--swipe-value
                                                     state pic img-w))))
                                "2:swipe")))))
                (omnidiff-image--button
                 (concat " " label " ")
                 (if active-p 'act 'inact)
                 (lambda () (omnidiff-image-set-mode mode))
                 (format "Switch image diff view to %s" mode)))))
    (let* ((wins (or (get-buffer-window-list (current-buffer) nil t)
                     (list (selected-window))))
           (cols (cl-reduce #'min
                            (mapcar (lambda (w) (or (and w (window-body-width w)) 100))
                                    wins)))
           (parts (delq nil frags)))
      (insert (omnidiff-image--propertize "  " 'bar)
              (cond
               ((>= cols 66)
                (mapconcat (lambda (m) (chip m (eq m active)))
                           avail (omnidiff-image--propertize " " 'bar)))
               ((memq active avail)
                (concat (chip active t) (omnidiff-image--propertize " (i)" 'bar)))
               (t
                (omnidiff-image--button " i:compare " 'inact #'omnidiff-image-cycle-mode)))
              (if parts
                  (concat (omnidiff-image--propertize "  ·  " 'bar)
                          (mapconcat #'identity parts (omnidiff-image--propertize " · " 'bar)))
                "")
              (omnidiff-image--propertize "\n" 'bar)))))

(defun omnidiff-image--image-span (img &optional fallback extra)
  "Return propertized single-char image display span for IMG or FALLBACK."
  (if img
      (apply #'propertize " "
             'display img
             'face (omnidiff-image--frame-face)
             'rear-nonsticky (if extra '(display face keymap) '(display face))
             'cursor-intangible t
             extra)
    (omnidiff-image--propertize (or fallback "[unable to render image]") 'gap)))

(defun omnidiff-image--insert-image-block (img &optional fallback extra)
  "Insert a padded image block for IMG (or FALLBACK) with optional EXTRA props."
  (insert omnidiff-image--spacer
          omnidiff-image--indent
          (omnidiff-image--image-span img fallback extra)
          "\n"
          omnidiff-image--spacer))

(defun omnidiff-image--insert-regions (pic indent &optional active-idx clickable)
  "Insert changed pixel region list for PIC prefixed by INDENT."
  (let ((regs (omnidiff-picture-regions pic))
        (total (omnidiff-picture-region-count pic))
        (idx 0))
    (when (or regs (> total 0))
      (insert (omnidiff-image--propertize
               (format "%sChanged regions (showing %s / %s):\n"
                       indent
                       (omnidiff-image--format-int (length regs))
                       (omnidiff-image--format-int total))
               'meta))
      (dolist (reg regs)
        (let* ((sel (and active-idx (= idx active-idx)))
               (i idx)
               (line (format "%s  %s%d×%d at (%d, %d)\n"
                             indent
                             (if sel "▸ " "  ")
                             (omnidiff-picture-region-width reg)
                             (omnidiff-picture-region-height reg)
                             (omnidiff-picture-region-x reg)
                             (omnidiff-picture-region-y reg))))
          (insert (if clickable
                      (omnidiff-image--button
                       line (if sel 'act 'meta)
                       (lambda () (omnidiff-image-select-region i)))
                    (omnidiff-image--propertize line 'meta)))
          (setq idx (1+ idx)))))))

(defun omnidiff-image--format-tty-bar (pct width)
  "Render a WIDTH-cell progress bar for PCT (0..100) with 1/8-block steps."
  (let* ((p (max 0.0 (min 100.0 (float (or pct 0.0)))))
         (eighths (let ((n (round (* width 8.0 (/ p 100.0)))))
                    (if (and (> p 0.0) (= n 0)) 1 n)))
         (full (/ eighths 8))
         (rem (% eighths 8))
         (part (and (> rem 0) (< full width))))
    (concat (make-string full ?█)
            (if part (char-to-string (aref " ▏▎▍▌▋▊▉█" rem)) "")
            (make-string (max 0 (- width full (if part 1 0))) ?░))))

(defun omnidiff-image--render-two-up (ctx avail-w max-h regs ridx &optional spot)
  "Insert side-by-side BEFORE/AFTER row for CTX, or SPOT PNG bytes pair."
  (let* ((pic (omnidiff-image--ctx-pic ctx))
         (state (omnidiff-image--ctx-state ctx))
         (card-key (omnidiff-image--ctx-card-key ctx))
         (backdrop (omnidiff-image--ctx-backdrop ctx))
         (before (omnidiff-image--ctx-before ctx))
         (after (omnidiff-image--ctx-after ctx))
         (bw (omnidiff-image--side-width before))
         (bh (omnidiff-image--side-height before))
         (aw (omnidiff-image--side-width after))
         (ah (omnidiff-image--side-height after))
         (svg-upscale (and (not spot) (omnidiff-image--ctx-svg-p ctx)))
         (zoom (omnidiff-image--state-zoom state))
         (rdims (omnidiff-image--region-grid-dims pic bw bh aw ah))
         (rw (car rdims))
         (rh (cdr rdims))
         (pane-w (max 1 (/ (- avail-w 32) 2)))
         (shared-scale
          (when (and (null zoom) (not svg-upscale)
                     (> bw 0) (> bh 0) (> aw 0) (> ah 0)
                     (<= (/ (float (max bw aw)) (min bw aw)) 4.0)
                     (<= (/ (float (max bh ah)) (min bh ah)) 4.0))
            (min 1.0 (/ (float pane-w) (max bw aw)) (/ (float max-h) (max bh ah)))))
         (fit-one (lambda (w h)
                    (if shared-scale
                        (cons (max 1 (round (* w shared-scale)))
                              (max 1 (round (* h shared-scale))))
                      (omnidiff-image--fit-size w h pane-w max-h svg-upscale zoom))))
         (bf (funcall fit-one bw bh))
         (af (funcall fit-one aw ah))
         (exact (or svg-upscale (and zoom t)))
         (make-img
          (lambda (side sw sh fit tag bs slot)
            (if spot
                (omnidiff-image--view-descriptor
                 (cons tag (nth 0 spot)) bs 'png "image/png"
                 sw sh (car fit) (cdr fit) exact 0 backdrop
                 regs ridx card-key slot rw rh)
              (omnidiff-image--ctx-descriptor
               ctx side (car fit) (cdr fit) exact 0 regs ridx rw rh))))
         (bi (funcall make-img 'before bw bh bf 'spot-b (nth 1 spot) 'view-before))
         (ai (funcall make-img 'after aw ah af 'spot-a (nth 2 spot) 'view-after))
         (bl (when (>= pane-w 160)
               (omnidiff-image--format-dim bw bh (omnidiff-image--side-dim-kind before) (car bf))))
         (al (when (>= pane-w 160)
               (omnidiff-image--format-dim aw ah (omnidiff-image--side-dim-kind after) (car af))))
         (gui (omnidiff-image--display-graphic-p))
         (bhdr (concat (omnidiff-image--propertize " BEFORE " 'bef)
                       (omnidiff-image--propertize (concat " " bl) 'sbar)))
         (col-x (+ (if gui (string-pixel-width "  ") 16)
                   (max (car bf)
                        (min pane-w (max (if gui
                                             (string-pixel-width bhdr)
                                           (* (length bhdr) 8))
                                         120)))
                   12))
         (div (omnidiff-image--divider-descriptor 'pane (max (cdr bf) (cdr af)))))
    (insert (omnidiff-image--propertize "  " 'sbar)
            bhdr
            (omnidiff-image--propertize " " 'sbar 'display `(space :align-to (,col-x)))
            (omnidiff-image--propertize " │ " 'sbar)
            (omnidiff-image--propertize " AFTER  " 'aft)
            (omnidiff-image--propertize (concat " " al "\n") 'sbar)
            omnidiff-image--spacer
            omnidiff-image--indent
            (omnidiff-image--image-span bi "[unable to render before]")
            (propertize " " 'display `(space :align-to (,col-x)) 'cursor-intangible t)
            (if div
                (propertize " " 'display div 'rear-nonsticky '(display) 'cursor-intangible t)
              (omnidiff-image--propertize " │ " 'omnidiff-lineno 'cursor-intangible t))
            (omnidiff-image--image-span ai "[unable to render after]")
            "\n"
            omnidiff-image--spacer)))

(defun omnidiff-image--diff-cache-ready-p (style val)
  "Return non-nil when cached ImageMagick/native diff VAL is ready for STYLE."
  (if (eq style 'spotlight-sbs)
      (and (consp val)
           (stringp (car val)) (> (length (car val)) 0)
           (stringp (cdr val)) (> (length (cdr val)) 0))
    (and (stringp val) (> (length val) 0))))

(defun omnidiff-image--try-native-diff (ctx style diff-key dark-p hi fuzz card-ov)
  "Compute STYLE pixel diff synchronously via `omnidiff-core' when available."
  (when (and card-ov (omnidiff-engine-core-available-p))
    (let* ((cmd (if (eq style 'mask)
                    (omnidiff-image--magick-command)
                  (omnidiff-image--magick-convert-command)))
           (bin (car-safe cmd))
           (b-bytes (omnidiff-image--side-bytes (omnidiff-image--ctx-before ctx)))
           (a-bytes (omnidiff-image--side-bytes (omnidiff-image--ctx-after ctx))))
      (unless (and (stringp bin)
                   (member (file-name-nondirectory bin) '("sh" "bash" "zsh")))
        (when-let* ((res (if (eq style 'mask)
                             (when (fboundp 'omnidiff-core-image-mask)
                               (omnidiff-core-image-mask b-bytes a-bytes dark-p hi fuzz))
                           (when (fboundp 'omnidiff-core-image-spotlight)
                             (omnidiff-core-image-spotlight
                              b-bytes a-bytes style dark-p fuzz)))))
          (omnidiff-image--put-magick-cache
           (omnidiff-image--ctx-card-key ctx) diff-key res)
          res)))))

(defun omnidiff-image--diff-toolbar (ctx legend cycle-p extras rw)
  "Insert the `3:diff' toolbar for CTX with clickable style LEGEND."
  (omnidiff-image--insert-toolbar
   'diff
   (omnidiff-image--ctx-avail-modes ctx)
   (omnidiff-image--ctx-state ctx)
   (cons (if cycle-p
             (omnidiff-image--button
              legend 'bar #'omnidiff-image-cycle-diff-style
              "Click or press `s' to cycle diff style")
           (omnidiff-image--propertize legend 'bar))
         extras)
   (omnidiff-image--ctx-pic ctx)
   rw))

(defun omnidiff-image--render-diff-delta
    (ctx dw dh gain regs ridx rw rh hi cycle-p extras &optional pending-label)
  "Render built-in SVG RGB+alpha delta diff (or pending placeholder) for CTX."
  (let* ((pic (omnidiff-image--ctx-pic ctx))
         (before (omnidiff-image--ctx-before ctx))
         (after (omnidiff-image--ctx-after ctx))
         (img (omnidiff-image--build-svg-delta-desc
               (omnidiff-image--ctx-card-key ctx)
               (omnidiff-image--side-key before)
               (omnidiff-image--side-bytes before)
               (omnidiff-image--side-mime before)
               (omnidiff-image--side-key after)
               (omnidiff-image--side-bytes after)
               (omnidiff-image--side-mime after)
               dw dh gain regs ridx rw rh hi))
         (scaled (if (eq (omnidiff-picture-comparison pic) 'resized-scaled) " · scaled" ""))
         (hint (if cycle-p " (s)" "")))
    (omnidiff-image--diff-toolbar
     ctx
     (or pending-label
         (if img
             (format "delta ×%.1f (RGB+α%s)%s" gain scaled hint)
           "unavailable"))
     cycle-p extras rw)
    (omnidiff-image--insert-image-block img "[pixel diff unavailable for this format]")))

(defun omnidiff-image--diff-card (ctx avail-w max-h extras regs ridx card-ov)
  "Render the `3:diff' mode body for CTX within AVAIL-W x MAX-H."
  (let* ((pic (omnidiff-image--ctx-pic ctx))
         (state (omnidiff-image--ctx-state ctx))
         (before (omnidiff-image--ctx-before ctx))
         (after (omnidiff-image--ctx-after ctx))
         (bw (omnidiff-image--side-width before))
         (bh (omnidiff-image--side-height before))
         (aw (omnidiff-image--side-width after))
         (ah (omnidiff-image--side-height after))
         (sw (max 1 (round (max bw aw))))
         (sh (max 1 (round (max bh ah))))
         (rdims (omnidiff-image--region-grid-dims pic bw bh aw ah))
         (rw (car rdims))
         (rh (cdr rdims))
         (zoom (omnidiff-image--state-zoom state))
         (fit (omnidiff-image--fit-size
               sw sh avail-w max-h (omnidiff-image--ctx-svg-p ctx) zoom))
         (dw (car fit))
         (dh (cdr fit))
         (dark (omnidiff-image--theme-hex 'dark))
         (hi (omnidiff-image--theme-hex 'diff))
         (fuzz (or (omnidiff-image--state-diff-fuzz state) omnidiff-image-diff-fuzz))
         (gain (or (omnidiff-image--state-diff-gain state) omnidiff-image-diff-gain))
         (magick-p (omnidiff-image--ctx-magick-p ctx))
         (cycle-p (> (length (omnidiff-image--diff-styles magick-p)) 1))
         (style (omnidiff-image--diff-styles magick-p state))
         (fuzz-txt (if (> fuzz 0) (format " · fuzz %d%%" fuzz) ""))
         (style-hint (if cycle-p " (s)" "")))
    (if (eq style 'delta)
        (omnidiff-image--render-diff-delta
         ctx dw dh gain regs ridx rw rh hi cycle-p extras)
      (let* ((b-key (omnidiff-image--side-key before))
             (a-key (omnidiff-image--side-key after))
             (dk (if (eq style 'mask)
                     (list 'magick b-key a-key dark hi fuzz)
                   (list style b-key a-key dark fuzz)))
             (cached (or (gethash dk omnidiff-image--magick-cache)
                         (omnidiff-image--try-native-diff
                          ctx style dk dark hi fuzz card-ov)))
             (ready (omnidiff-image--diff-cache-ready-p style cached)))
        (cond
         ((and ready (eq style 'spotlight-sbs))
          (omnidiff-image--diff-toolbar
           ctx (format "spotlight 2-up%s%s" fuzz-txt style-hint) cycle-p extras rw)
          (omnidiff-image--render-two-up
           ctx avail-w max-h regs ridx (list dk (car cached) (cdr cached))))
         (ready
          (let ((spot (eq style 'spotlight)))
            (omnidiff-image--diff-toolbar
             ctx
             (format "%s%s%s"
                     (if spot "spotlight" "mask (magick")
                     fuzz-txt
                     (if spot style-hint (concat ")" style-hint)))
             cycle-p extras rw)
            (omnidiff-image--insert-image-block
             (omnidiff-image--view-descriptor
              dk cached 'png "image/png" sw sh dw dh
              (and zoom t) 'center
              (if spot (omnidiff-image--ctx-backdrop ctx) 'none)
              regs ridx (omnidiff-image--ctx-card-key ctx) 'view-diff rw rh)
             "[pixel diff unavailable for this format]")))
         (t
          (when (and (null cached) card-ov)
            (let ((ck (omnidiff-image--ctx-card-key ctx))
                  (bb (omnidiff-image--side-bytes before))
                  (bt (omnidiff-image--side-type before))
                  (ab (omnidiff-image--side-bytes after))
                  (at (omnidiff-image--side-type after)))
              (if (eq style 'mask)
                  (omnidiff-image--start-magick-diff ck dk bb bt ab at hi fuzz card-ov)
                (omnidiff-image--start-magick-spotlight
                 ck dk bb bt ab at style dark fuzz card-ov))
              (setq cached (gethash dk omnidiff-image--magick-cache))))
          (omnidiff-image--render-diff-delta
           ctx dw dh gain regs ridx rw rh hi cycle-p extras
           (when (eq cached 'pending)
             (pcase style
               ('spotlight-sbs "spotlight 2-up · computing…")
               ('spotlight "spotlight · computing…")
               (_ (format "delta ×%.1f · loading pixel mask…" gain)))))))))))

(defun omnidiff-image--loupe-tile
    (card-key slot side sw sh cx cy cw ch tw th rx ry rw rh backdrop dark hi)
  "Build or fetch one SVG crop loupe descriptor for SIDE."
  (let ((ck (omnidiff-image--side-key side))
        (bs (omnidiff-image--side-bytes side))
        (mime (omnidiff-image--side-mime side)))
    (omnidiff-image--cached-slot-desc
     (or card-key ck) slot
     (list 'rcrop ck mime sw sh cx cy cw ch tw th rx ry rw rh backdrop dark hi)
     (lambda ()
       (pcase-let ((`(,defs . ,fill) (omnidiff-image--backdrop-defs backdrop dark))
                   (lw (max 0.5 (/ (float cw) (max 1 tw)))))
         (create-image
          (omnidiff-image--wrap-svg
           tw th
           (concat defs
                   (omnidiff-image--svg-rect cw ch fill cx cy)
                   (omnidiff-image--svg-image-tag mime ck bs sw sh t)
                   (omnidiff-image--svg-rect
                    rw rh "none" rx ry
                    (format " stroke=\"%s\" stroke-width=\"%.2f\" stroke-dasharray=\"%.2f %.2f\""
                            hi lw (* 3.0 lw) (* 2.0 lw))))
           nil nil nil nil (format "%d %d %d %d" cx cy cw ch))
          'svg t :scale 1 :ascent 0))))))

(defun omnidiff-image--insert-loupe (ctx sw sh avail-w)
  "Insert a 1:1/zoomed crop loupe pair for the active changed region in CTX."
  (let* ((pic (omnidiff-image--ctx-pic ctx))
         (state (omnidiff-image--ctx-state ctx))
         (before (omnidiff-image--ctx-before ctx))
         (after (omnidiff-image--ctx-after ctx))
         (regs (omnidiff-picture-regions pic))
         (total (omnidiff-picture-region-count pic)))
    (when (and regs (> sw 0) (> sh 0)
               (omnidiff-image--svg-embed-p (omnidiff-image--side-mime before))
               (omnidiff-image--svg-embed-p (omnidiff-image--side-mime after)))
      (let* ((listed (length regs))
             (idx (mod (max 0 (omnidiff-image--state-region-idx state)) listed))
             (reg (nth idx regs))
             (rx (omnidiff-picture-region-x reg))
             (ry (omnidiff-picture-region-y reg))
             (rw (max 1 (omnidiff-picture-region-width reg)))
             (rh (max 1 (omnidiff-picture-region-height reg)))
             (pad (max 12 (min 36 (/ (max rw rh) 2))))
             (cw (min sw (max 48 (+ rw (* 2 pad)))))
             (ch (min sh (max 48 (+ rh (* 2 pad)))))
             (cx (max 0 (min (- sw cw) (- (+ rx (/ rw 2)) (/ cw 2)))))
             (cy (max 0 (min (- sh ch) (- (+ ry (/ rh 2)) (/ ch 2)))))
             (mtw (min 220 (max 96 (/ (- avail-w 40) 2))))
             (z (cond
                 ((and (<= cw 48) (<= ch 48) (<= (* cw 4) mtw) (<= (* ch 4) 180)) 4.0)
                 ((and (<= cw 96) (<= ch 96) (<= (* cw 2) mtw) (<= (* ch 2) 180)) 2.0)
                 (t (min 1.0 (/ (float mtw) cw) (/ 180.0 ch)))))
             (tw (max 1 (round (* cw z))))
             (th (max 1 (round (* ch z))))
             (dark (omnidiff-image--theme-hex 'dark))
             (hi (omnidiff-image--theme-hex 'diff))
             (ck (omnidiff-image--ctx-card-key ctx))
             (bdp (omnidiff-image--ctx-backdrop ctx))
             (bt (omnidiff-image--loupe-tile
                  ck 'loupe-before before sw sh cx cy cw ch tw th rx ry rw rh bdp dark hi))
             (at (omnidiff-image--loupe-tile
                  ck 'loupe-after after sw sh cx cy cw ch tw th rx ry rw rh bdp dark hi)))
        (when (and bt at)
          (insert (omnidiff-image--propertize
                   (format "  Region %d/%d%s · %d×%d at (%d, %d) · %d%% loupe%s\n"
                           (1+ idx) listed
                           (if (> total listed)
                               (format " of %s" (omnidiff-image--format-int total))
                             "")
                           rw rh rx ry (round (* 100.0 z))
                           (if (> listed 1) " · </> step" ""))
                   'meta)
                  omnidiff-image--indent (omnidiff-image--image-span bt)
                  omnidiff-image--indent (omnidiff-image--image-span at)
                  "\n"))))))

(defun omnidiff-image--swipe-slice-geometry (split dw hw)
  "Return `(LEFT-W RIGHT-X RIGHT-W THREE-P)' for SPLIT on width DW, handle HW."
  (let* ((half (/ (/ (float hw) 2.0) (max 1 dw)))
         (lw (max 0.0 (- split half)))
         (rx (min 1.0 (+ split half)))
         (rw-s (max 0.0 (- 1.0 rx)))
         (three-p (and (> split 0.001) (< split 0.999)
                       (> lw 0.0005) (> rw-s 0.0005))))
    (list lw rx rw-s three-p)))

(defun omnidiff-image--build-swipe-row (split dw hw bi ai hdl dm span-fn)
  "Build propertized swipe curtain row string for SPLIT."
  (cond
   ((not (and bi ai))
    (omnidiff-image--propertize "[unable to render swipe view]" 'gap))
   ((<= split 0.001)
    (funcall span-fn " " ai))
   ((>= split 0.999)
    (funcall span-fn " " bi))
   (t
    (pcase-let ((`(,lw ,rx ,rw-s _)
                 (omnidiff-image--swipe-slice-geometry split dw hw)))
      (concat
       (when (> lw 0.0005)
         (funcall span-fn " " `((slice 0.0 0.0 ,lw 1.0) ,bi)))
       (if hdl
           (funcall span-fn "┃" hdl)
         (omnidiff-image--propertize
          "┃" 'omnidiff-image-divider
          'keymap dm
          'rear-nonsticky '(face keymap)
          'cursor-intangible t))
       (when (> rw-s 0.0005)
         (funcall span-fn " " `((slice ,rx 0.0 ,rw-s 1.0) ,ai))))))))

(defun omnidiff-image--render-identical-card (ctx avail-w max-h)
  "Render compact preview card for an identical image pair in CTX."
  (let* ((pic (omnidiff-image--ctx-pic ctx))
         (state (omnidiff-image--ctx-state ctx))
         (after (omnidiff-image--ctx-after ctx))
         (aw (omnidiff-image--side-width after))
         (ah (omnidiff-image--side-height after))
         (svg-p (omnidiff-image--ctx-svg-p ctx))
         (zoom (omnidiff-image--state-zoom state))
         (bi (omnidiff-picture-before pic))
         (ai (omnidiff-picture-after pic))
         (fit (omnidiff-image--fit-size aw ah avail-w max-h svg-p zoom))
         (sz (when (and bi ai)
               (let* ((bs (omnidiff-picture-info-bytes bi))
                      (as (omnidiff-picture-info-bytes ai))
                      (d (- as bs))
                      (dp (if (> bs 0)
                              (format ", %+.1f%%" (* 100.0 (/ (float d) bs)))
                            "")))
                 (format " · %s → %s (%s)"
                         (omnidiff-engine-format-bytes bs)
                         (omnidiff-engine-format-bytes as)
                         (if (= d 0)
                             "±0 B"
                           (format "%s%s%s"
                                   (if (> d 0) "+" "")
                                   (omnidiff-engine-format-bytes d)
                                   dp)))))))
    (insert (omnidiff-image--propertize "  " 'bar)
            (omnidiff-image--propertize " IDENTICAL " 'act)
            (omnidiff-image--propertize
             (format "  no pixel changed%s · %s  ·  "
                     (or sz "")
                     (omnidiff-image--format-dim
                      aw ah (omnidiff-image--side-dim-kind after) (car fit)))
             'bar)
            (omnidiff-image--button
             " i:compare " 'inact #'omnidiff-image-cycle-mode
             "Expand full comparison modes")
            (omnidiff-image--propertize "\n" 'bar))
    (omnidiff-image--insert-image-block
     (omnidiff-image--ctx-descriptor
      ctx 'after (car fit) (cdr fit) (or svg-p (and zoom t)) 'center))))

(defun omnidiff-image--card-toolbar-extras (ctx)
  "Return extra toolbar badge fragments (zoom, backdrop, regions) for CTX."
  (let* ((state (omnidiff-image--ctx-state ctx))
         (pic (omnidiff-image--ctx-pic ctx))
         (zoom (omnidiff-image--state-zoom state))
         (bd (omnidiff-image--state-backdrop state))
         (rc (omnidiff-picture-region-count pic)))
    (delq nil
          (list (when zoom
                  (omnidiff-image--propertize
                   (format "%d%%" (round (* 100.0 zoom))) 'bar))
                (when (and bd (not (eq bd 'auto)))
                  (omnidiff-image--propertize
                   (format "[%s]"
                           (or (alist-get (omnidiff-image--ctx-backdrop ctx)
                                          '((checker . "chk")
                                            (light . "lt")
                                            (dark . "dk")))
                               "raw"))
                   'bar))
                (when (> rc 0)
                  (omnidiff-image--propertize
                   (format "r:%s" (omnidiff-image--format-int rc))
                   (if (omnidiff-image--state-show-regions state) 'act 'bar)))))))

(defun omnidiff-image--render-blink-card (ctx avail-w max-h extras regs ridx rw rh)
  "Render `blink' A/B flip mode body for CTX."
  (let* ((state (omnidiff-image--ctx-state ctx))
         (before (omnidiff-image--ctx-before ctx))
         (after (omnidiff-image--ctx-after ctx))
         (bw (omnidiff-image--side-width before))
         (bh (omnidiff-image--side-height before))
         (aw (omnidiff-image--side-width after))
         (ah (omnidiff-image--side-height after))
         (bp (eq (omnidiff-image--state-blink-side state) 'before))
         (side-obj (if bp before after))
         (w (omnidiff-image--side-width side-obj))
         (h (omnidiff-image--side-height side-obj))
         (compat (omnidiff-image--ctx-compat ctx))
         (svg-p (omnidiff-image--ctx-svg-p ctx))
         (zoom (omnidiff-image--state-zoom state))
         (fit (omnidiff-image--fit-size
               (if compat (max bw aw) w)
               (if compat (max bh ah) h)
               avail-w max-h svg-p zoom)))
    (omnidiff-image--insert-toolbar
     'blink
     (omnidiff-image--ctx-avail-modes ctx)
     state
     (append (list (omnidiff-image--propertize
                    (if bp " BEFORE " " AFTER  ") (if bp 'bef 'aft))
                   (omnidiff-image--propertize
                    (omnidiff-image--format-dim
                     w h (omnidiff-image--side-dim-kind side-obj) (car fit))
                    'bar)
                   (omnidiff-image--propertize
                    (if (omnidiff-image--state-prev-mode state) "DEL back" "b:flip")
                    'bar))
             extras)
     (omnidiff-image--ctx-pic ctx) rw)
    (omnidiff-image--insert-image-block
     (omnidiff-image--ctx-descriptor
      ctx (if bp 'before 'after) (car fit) (cdr fit)
      (or compat svg-p (and zoom t)) 'center regs ridx rw rh)
     nil
     (list 'keymap (omnidiff-image--click-map #'omnidiff-image-toggle-side)
           'mouse-face nil
           'help-echo "Click or press b to flip BEFORE/AFTER"))))

(defun omnidiff-image--render-swipe-card (ctx avail-w max-h extras regs ridx rw rh card-ov)
  "Render `2:swipe' split-curtain mode body for CTX and arm fast-update state."
  (let* ((pic (omnidiff-image--ctx-pic ctx))
         (state (omnidiff-image--ctx-state ctx))
         (before (omnidiff-image--ctx-before ctx))
         (after (omnidiff-image--ctx-after ctx))
         (max-w (max (omnidiff-image--side-width before)
                     (omnidiff-image--side-width after)))
         (max-src-h (max (omnidiff-image--side-height before)
                         (omnidiff-image--side-height after)))
         (card-start (point))
         (fit (omnidiff-image--fit-size
               max-w max-src-h (- avail-w 6) max-h
               (omnidiff-image--ctx-svg-p ctx)
               (omnidiff-image--state-zoom state)))
         (dw (car fit))
         (dh (cdr fit))
         (split (omnidiff-image--swipe-value state pic rw))
         (bi (omnidiff-image--ctx-descriptor ctx 'before dw dh t 'center regs ridx rw rh))
         (ai (omnidiff-image--ctx-descriptor ctx 'after dw dh t 'center regs ridx rw rh))
         (hw (if (< dw 48) 1 3))
         (hdl (omnidiff-image--divider-descriptor 'swipe dh hw))
         (dm (omnidiff-image--click-map #'omnidiff-image-swipe-mouse-drag t))
         (frame (omnidiff-image--frame-face))
         (span (lambda (s disp)
                 (propertize s
                             'display disp
                             'face frame
                             'keymap dm
                             'help-echo "Click or drag to move swipe curtain"
                             'rear-nonsticky '(display face keymap)
                             'cursor-intangible t)))
         chip-beg chip-end)
    (omnidiff-image--insert-toolbar
     'swipe
     (omnidiff-image--ctx-avail-modes ctx)
     state
     (append (list (concat (omnidiff-image--propertize " BEFORE " 'bef)
                           (omnidiff-image--propertize " ◀┃▶ " 'bar)
                           (omnidiff-image--propertize " AFTER  " 'aft))
                   (omnidiff-image--propertize
                    (omnidiff-image--format-dim
                     max-w max-src-h (omnidiff-image--side-dim-kind after) dw)
                    'bar))
             extras)
     pic rw)
    (let ((tb-end (point)))
      (save-excursion
        (goto-char card-start)
        (when (re-search-forward " 2:swipe [0-9]+% " tb-end t)
          (setq chip-beg (match-beginning 0)
                chip-end (match-end 0)))))
    (insert omnidiff-image--spacer omnidiff-image--indent)
    (let ((row-start (point)))
      (insert (omnidiff-image--build-swipe-row split dw hw bi ai hdl dm span))
      (put-text-property row-start (point) 'omnidiff-swipe-geometry (cons row-start dw))
      (when (and card-ov bi ai chip-beg chip-end)
        (overlay-put
         card-ov 'omnidiff-image-swipe-fast
         (list :bi bi :ai ai :hdl hdl :dw dw :hw hw :dm dm :span-fn span :rw rw
               :chip-off (- chip-beg card-start) :chip-len (- chip-end chip-beg)
               :row-off (- row-start card-start) :row-len (- (point) row-start)
               :theme-rev (omnidiff-theme-revision) :avail-w avail-w))))
    (insert "\n" omnidiff-image--spacer)))

(defun omnidiff-image--render-onion-card (ctx avail-w max-h extras regs ridx rw rh)
  "Render `onion' alpha-blended overlay mode body for CTX."
  (let* ((state (omnidiff-image--ctx-state ctx))
         (before (omnidiff-image--ctx-before ctx))
         (after (omnidiff-image--ctx-after ctx))
         (op (max 0.0 (min 1.0 (omnidiff-image--state-opacity state))))
         (dark (omnidiff-image--theme-hex 'dark))
         (fit (omnidiff-image--fit-size
               (max 1 (round (max (omnidiff-image--side-width before)
                                  (omnidiff-image--side-width after))))
               (max 1 (round (max (omnidiff-image--side-height before)
                                  (omnidiff-image--side-height after))))
               avail-w max-h
               (omnidiff-image--ctx-svg-p ctx)
               (omnidiff-image--state-zoom state)))
         (dw (car fit))
         (dh (cdr fit))
         (bk (omnidiff-image--side-key before))
         (ak (omnidiff-image--side-key after))
         (bdp (omnidiff-image--ctx-backdrop ctx)))
    (omnidiff-image--insert-toolbar
     'onion
     (omnidiff-image--ctx-avail-modes ctx)
     state
     (cons (omnidiff-image--propertize
            (format "onion %d%% · BEFORE ◀ AFTER ▶" (round (* 100.0 op))) 'act)
           extras)
     (omnidiff-image--ctx-pic ctx) rw)
    (omnidiff-image--insert-image-block
     (omnidiff-image--cached-slot-desc
      (omnidiff-image--ctx-card-key ctx) 'onion
      (list 'onion bk ak dw dh op bdp dark
            (omnidiff-image--region-cache-key regs ridx rw rh))
      (lambda ()
        (create-image
         (omnidiff-image--build-svg-onion
          bk (omnidiff-image--side-bytes before) (omnidiff-image--side-mime before)
          ak (omnidiff-image--side-bytes after) (omnidiff-image--side-mime after)
          dw dh op bdp dark regs ridx rw rh)
         'svg t :scale 1 :ascent 'center)))
     "[unable to render onion-skin view]")))

(defun omnidiff-image--dual-card (ctx avail-w max-h card-ov)
  "Render a dual-sided image comparison card for CTX within AVAIL-W x MAX-H."
  (let* ((pic (omnidiff-image--ctx-pic ctx))
         (state (omnidiff-image--ctx-state ctx))
         (before (omnidiff-image--ctx-before ctx))
         (after (omnidiff-image--ctx-after ctx))
         (show-r (omnidiff-image--state-show-regions state))
         (regs (when (and show-r
                          (omnidiff-image--ctx-compat ctx)
                          (not (eq (omnidiff-picture-comparison pic) 'resized)))
                 (omnidiff-picture-regions pic)))
         (ridx (if regs
                   (mod (max 0 (omnidiff-image--state-region-idx state)) (length regs))
                 0))
         (rdims (omnidiff-image--region-grid-dims
                 pic
                 (omnidiff-image--side-width before)
                 (omnidiff-image--side-height before)
                 (omnidiff-image--side-width after)
                 (omnidiff-image--side-height after)))
         (rw (car rdims))
         (rh (cdr rdims)))
    (if (omnidiff-image--compact-identical-p pic state)
        (omnidiff-image--render-identical-card ctx avail-w max-h)
      (let ((mode (omnidiff-image--effective-mode ctx))
            (extras (omnidiff-image--card-toolbar-extras ctx)))
        (pcase mode
          ('side-by-side
           (omnidiff-image--insert-toolbar
            mode (omnidiff-image--ctx-avail-modes ctx) state extras pic rw)
           (omnidiff-image--render-two-up ctx avail-w max-h regs ridx))
          ('blink
           (omnidiff-image--render-blink-card ctx avail-w max-h extras regs ridx rw rh))
          ('swipe
           (omnidiff-image--render-swipe-card
            ctx avail-w max-h extras regs ridx rw rh card-ov))
          ('onion
           (omnidiff-image--render-onion-card ctx avail-w max-h extras regs ridx rw rh))
          ('diff
           (omnidiff-image--diff-card ctx avail-w max-h extras regs ridx card-ov)))))
    (when show-r
      (when regs (omnidiff-image--insert-loupe ctx rw rh avail-w))
      (omnidiff-image--insert-regions pic "  " ridx t))))

(defun omnidiff-image--probe-side (file pic side path dir force-p)
  "Load and classify SIDE (`before' or `after') into an `omnidiff-image--side'."
  (let* ((bytes (omnidiff-image--fetch-side-bytes file pic side dir force-p))
         (ok (and (stringp bytes) (> (length bytes) 0)))
         (tm (when ok (omnidiff-image--detect-type bytes path)))
         (type (car tm))
         (lfs-p (or (eq bytes 'lfs-pointer) (eq type 'lfs-pointer))))
    (make-omnidiff-image--side
     :bytes bytes
     :key (omnidiff-image--source-key file side dir)
     :type type
     :mime (cdr tm)
     :lfs-p lfs-p
     :avail-p (and type (not lfs-p) (image-type-available-p type)))))

(defun omnidiff-image--resolve-side-dims (info side)
  "Populate pixel dimensions and kind on `omnidiff-image--side' SIDE."
  (let* ((bytes (omnidiff-image--side-bytes side))
         (type (omnidiff-image--side-type side))
         (dims
          (or (when (and info
                         (> (omnidiff-picture-info-width info) 0)
                         (> (omnidiff-picture-info-height info) 0))
                (list (omnidiff-picture-info-width info)
                      (omnidiff-picture-info-height info)
                      'pixels))
              (when (eq type 'svg)
                (omnidiff-image--parse-svg-dimensions bytes))
              (when (and bytes type
                         (omnidiff-image--display-graphic-p)
                         (image-type-available-p type))
                (let* ((win (or (get-buffer-window (current-buffer) t) (selected-window)))
                       (fr (if win (window-frame win) (selected-frame)))
                       (img (and (display-graphic-p fr)
                                 (ignore-errors (create-image bytes type t)))))
                  (when img
                    (unwind-protect
                        (when-let* ((sz (and (fboundp 'image-size)
                                             (ignore-errors (image-size img t fr))))
                                    ((and (consp sz) (> (car sz) 0) (> (cdr sz) 0))))
                          (list (round (car sz)) (round (cdr sz)) 'pixels))
                      (when (fboundp 'image-flush)
                        (ignore-errors (image-flush img)))))))
              '(400 300 unknown))))
    (setf (omnidiff-image--side-width side) (nth 0 dims)
          (omnidiff-image--side-height side) (nth 1 dims)
          (omnidiff-image--side-dim-kind side) (nth 2 dims))
    side))

(defun omnidiff-image--pair-has-alpha-p (pic svg-p before after)
  "Return non-nil if BEFORE or AFTER side may contain transparency."
  (or svg-p
      (memq (omnidiff-image--side-type before) '(svg gif ico webp))
      (memq (omnidiff-image--side-type after) '(svg gif ico webp))
      (cl-some (lambda (bs)
                 (and (stringp bs)
                      (>= (length bs) 26)
                      (string-prefix-p omnidiff-image--png-magic bs)
                      (or (memq (aref bs 25) '(4 6))
                          (string-search "tRNS" (substring bs 0 (min 4096 (length bs)))))))
               (list (omnidiff-image--side-bytes before)
                     (omnidiff-image--side-bytes after)))
      (let ((case-fold-search t))
        (cl-some (lambda (info)
                   (when-let* ((color (and info (omnidiff-picture-info-color info))))
                     (string-match-p "rgba\\|\\`la[0-9]*\\'\\|alpha\\|graya" color)))
                 (list (omnidiff-picture-before pic)
                       (omnidiff-picture-after pic))))))

(defun omnidiff-image--pair-compat-p (pic svg-p before after)
  "Return non-nil when BEFORE and AFTER share compatible aspect geometry."
  (pcase (omnidiff-picture-comparison pic)
    ('resized nil)
    ('resized-scaled t)
    (_ (let ((bw (omnidiff-image--side-width before))
             (bh (omnidiff-image--side-height before))
             (aw (omnidiff-image--side-width after))
             (ah (omnidiff-image--side-height after)))
         (cond
          ((and (> bw 0) (> bh 0) (> aw 0) (> ah 0))
           (let ((rb (/ (float bw) bh))
                 (ra (/ (float aw) ah)))
             (<= (/ (abs (- rb ra)) (max rb ra)) 0.02)))
          (svg-p t))))))

(defun omnidiff-image--pair-magick-p (svg-p before after)
  "Return non-nil when pixel diff backend (native or ImageMagick) can run."
  (and (not svg-p)
       (not (eq (omnidiff-image--side-type before) 'svg))
       (not (eq (omnidiff-image--side-type after) 'svg))
       (> (omnidiff-image--side-width before) 0)
       (> (omnidiff-image--side-height before) 0)
       (= (omnidiff-image--side-width before) (omnidiff-image--side-width after))
       (= (omnidiff-image--side-height before) (omnidiff-image--side-height after))
       (or (omnidiff-engine-core-available-p)
           (omnidiff-image--magick-command)
           (omnidiff-image--magick-convert-command))
       t))

(defun omnidiff-image--resolve (file pic state &optional init-p)
  "Build resolved `omnidiff-image--ctx' for FILE, PIC, and STATE."
  (let* ((dir (omnidiff-image--repo-dir))
         (ck (omnidiff-image--card-key file))
         (svg-p (omnidiff-picture-svg-p pic))
         (gui (and omnidiff-image-enabled (omnidiff-image--display-graphic-p)))
         (fp (omnidiff-image--state-force-load state))
         (over (and gui (not fp)
                    (if init-p
                        (and (> omnidiff-image-auto-load-limit 0)
                             (>= omnidiff-image--auto-count omnidiff-image-auto-load-limit))
                      (omnidiff-image--state-deferred state)))))
    (if (or (not gui) over)
        (make-omnidiff-image--ctx
         :status (if gui 'deferred 'tty)
         :file file :pic pic :state state :card-key ck :repo-dir dir
         :svg-p svg-p :force-p fp)
      (let* ((before (omnidiff-image--probe-side
                      file pic 'before (omnidiff-file-path file) dir fp))
             (after (omnidiff-image--probe-side
                     file pic 'after (omnidiff-file-target-path file) dir fp))
             (bb (omnidiff-image--side-bytes before))
             (ab (omnidiff-image--side-bytes after))
             (b-ok (and (stringp bb) (> (length bb) 0)))
             (a-ok (and (stringp ab) (> (length ab) 0)))
             (st (cond
                  ((or (eq bb 'too-large) (eq ab 'too-large)) 'too-large)
                  ((and (omnidiff-image--side-avail-p before)
                        (omnidiff-image--side-avail-p after))
                   'dual)
                  ((omnidiff-image--side-avail-p after) 'after-only)
                  ((omnidiff-image--side-avail-p before) 'before-only)
                  ((or (omnidiff-image--side-lfs-p before)
                       (omnidiff-image--side-lfs-p after))
                   'lfs-pointer)
                  ((or b-ok a-ok) 'unsupported)
                  (t 'missing)))
             (dual (eq st 'dual))
             (alpha (omnidiff-image--pair-has-alpha-p pic svg-p before after))
             (bdp (or (omnidiff-image--state-backdrop state) omnidiff-image-backdrop)))
        (when (memq st '(dual before-only))
          (omnidiff-image--resolve-side-dims (omnidiff-picture-before pic) before))
        (when (memq st '(dual after-only))
          (omnidiff-image--resolve-side-dims (omnidiff-picture-after pic) after))
        (let* ((compat (and dual (omnidiff-image--pair-compat-p pic svg-p before after)))
               (se (and dual
                        (omnidiff-image--svg-embed-p (omnidiff-image--side-mime before))
                        (omnidiff-image--svg-embed-p (omnidiff-image--side-mime after))))
               (mp (and dual (omnidiff-image--pair-magick-p svg-p before after)))
               (dual-expected
                (and (not (memq (omnidiff-file-status file) '(added deleted)))
                     (or (omnidiff-picture-before pic)
                         (omnidiff-file-old-oid file)
                         (omnidiff-file-before-disk-path file))
                     (or (omnidiff-picture-after pic)
                         (omnidiff-file-new-oid file)
                         (omnidiff-file-after-disk-path file)))))
          (make-omnidiff-image--ctx
           :status st :file file :pic pic :state state :card-key ck :repo-dir dir
           :svg-p svg-p :force-p fp :before before :after after
           :has-alpha alpha
           :backdrop (if (eq bdp 'auto) (if alpha 'checker 'none) bdp)
           :dual-expected dual-expected
           :compat compat :svg-embed-p se :magick-p mp
           :avail-modes (when dual
                          (delq nil (list 'side-by-side
                                          (when compat 'swipe)
                                          (when (and compat (or se mp)) 'diff))))))))))

(defun omnidiff-image--render-single-side-card (ctx avail-w max-h)
  "Render a single-sided image preview (`before-only' or `after-only') for CTX."
  (let* ((bp (eq (omnidiff-image--ctx-status ctx) 'before-only))
         (side-sym (if bp 'before 'after))
         (side (omnidiff-image--ctx-side ctx side-sym))
         (other (omnidiff-image--ctx-side ctx (if bp 'after 'before)))
         (w (omnidiff-image--side-width side))
         (h (omnidiff-image--side-height side))
         (svg-p (omnidiff-image--ctx-svg-p ctx))
         (zoom (omnidiff-image--state-zoom (omnidiff-image--ctx-state ctx)))
         (fit (omnidiff-image--fit-size w h avail-w max-h svg-p zoom))
         (warn (when (omnidiff-image--ctx-dual-expected ctx)
                 (format "%s %s — showing %s only"
                         (if bp "AFTER" "BEFORE")
                         (if (and other (omnidiff-image--side-lfs-p other))
                             "is an unsmudged Git LFS pointer"
                           "unavailable")
                         (if bp "BEFORE" "AFTER")))))
    (insert (omnidiff-image--propertize "  " 'bar)
            (omnidiff-image--propertize (if bp " BEFORE " " AFTER  ") (if bp 'bef 'aft))
            (omnidiff-image--propertize
             (concat " " (omnidiff-image--format-dim
                          w h (omnidiff-image--side-dim-kind side) (car fit)))
             'bar)
            (if warn (omnidiff-image--propertize (concat "  ·  " warn) 'delta) "")
            (omnidiff-image--propertize "\n" 'bar))
    (omnidiff-image--insert-image-block
     (omnidiff-image--ctx-descriptor
      ctx side-sym (car fit) (cdr fit) (or svg-p (and zoom t)) 'center))))

(defun omnidiff-image--fallback-notice (status)
  "Return `(MESSAGE . CLICKABLE-P)' notice for non-graphical card STATUS."
  (pcase status
    ('tty '(nil . nil))
    ('deferred
     (cons (format "Preview deferred (> %d auto-loaded images) — click or press L to load (C-u L all)"
                   omnidiff-image-auto-load-limit)
           t))
    ('too-large
     (cons (format "Image exceeds %s auto-load limit — click or press L to load"
                   (omnidiff-engine-format-bytes omnidiff-image-max-bytes))
           t))
    ('lfs-pointer
     '("Git LFS image object is not materialized locally (run `git lfs pull')" . nil))
    ('unsupported
     '("Emacs build does not support rendering this image format (press x for external viewer)" . nil))
    (_ '("Image blob unavailable" . nil))))

(defun omnidiff-image--tty-delta-line (pic)
  "Format TTY delta summary text for PIC, or nil."
  (let ((pct (omnidiff-picture-changed-pct pic)))
    (pcase (omnidiff-picture-comparison pic)
      ('pixels
       (format "[%s] %.2f%% (%s / %s px)"
               (omnidiff-image--format-tty-bar pct 20)
               (or pct 0.0)
               (omnidiff-image--format-int (or (omnidiff-picture-changed-pixels pic) 0))
               (omnidiff-image--format-int (or (omnidiff-picture-total-pixels pic) 0))))
      ('identical "No pixels changed (metadata or compression only)")
      ('resized "Resized to a different aspect ratio (not compared pixel-by-pixel)")
      ('resized-scaled
       (format "Resized (same aspect ratio); %.2f%% pixels changed" (or pct 0.0)))
      ('unknown
       (let* ((raw (omnidiff-picture-raw-comparison pic))
              (ok (and (stringp raw)
                       (not (string-empty-p raw))
                       (not (string= raw "unknown")))))
         (cond
          ((and ok (string-prefix-p "animation:" raw)) raw)
          (ok (format "Pixel comparison unavailable (%s)" raw))
          (t "Pixel comparison unavailable")))))))

(defun omnidiff-image--render-fallback-card (ctx)
  "Render textual metadata and fallback notice for non-rendered CTX."
  (let ((pic (omnidiff-image--ctx-pic ctx))
        (state (omnidiff-image--ctx-state ctx)))
    (pcase-let ((`(,reason . ,clickable)
                 (omnidiff-image--fallback-notice (omnidiff-image--ctx-status ctx))))
      (dolist (row `((" BEFORE " bef ,(omnidiff-picture-before pic))
                     (" AFTER  " aft ,(omnidiff-picture-after pic))))
        (when-let* ((info (nth 2 row)))
          (let ((w (omnidiff-picture-info-width info))
                (h (omnidiff-picture-info-height info))
                (sz (omnidiff-picture-info-bytes info)))
            (insert (omnidiff-image--propertize "  " 'default)
                    (omnidiff-image--propertize (nth 0 row) (nth 1 row))
                    (omnidiff-image--propertize
                     (concat "  "
                             (string-join
                              (delq nil
                                    (list (omnidiff-picture-info-format info)
                                          (when (and (> w 0) (> h 0))
                                            (format "%d×%d" w h))
                                          (omnidiff-picture-info-color info)
                                          (when (> sz 0)
                                            (concat "· " (omnidiff-engine-format-bytes sz)))))
                              " ")
                             "\n")
                     'meta)))))
      (when-let* ((delta-line (omnidiff-image--tty-delta-line pic)))
        (insert (omnidiff-image--propertize (format "  Delta   %s\n" delta-line) 'meta)))
      (unless (and state (omnidiff-image--state-tty-hide-regions state))
        (omnidiff-image--insert-regions pic "  "))
      (when reason
        (insert (if clickable
                    (omnidiff-image--button
                     (format "  %s\n" reason) 'gap #'omnidiff-image-force-load
                     "Click or press L to load preview")
                  (omnidiff-image--propertize (format "  %s\n" reason) 'gap)))))))

(defun omnidiff-image--insert-card (file pic state card-ov &optional init-p)
  "Resolve and insert image card body for FILE and PIC into buffer."
  (when card-ov
    (overlay-put card-ov 'omnidiff-image-swipe-fast nil))
  (pcase-let* ((ctx (omnidiff-image--resolve file pic state init-p))
               (`(,avail-w . ,max-h) (omnidiff-image--viewport-px))
               (status (omnidiff-image--ctx-status ctx)))
    (when card-ov
      (overlay-put card-ov 'omnidiff-image-rendered-width avail-w)
      (overlay-put card-ov 'omnidiff-image-theme-rev (omnidiff-theme-revision)))
    (setf (omnidiff-image--state-deferred state) (eq status 'deferred))
    (when (and init-p
               (not (omnidiff-image--ctx-force-p ctx))
               (memq status '(dual after-only before-only)))
      (setq omnidiff-image--auto-count (1+ omnidiff-image--auto-count)))
    (pcase status
      ('dual (omnidiff-image--dual-card ctx avail-w max-h card-ov))
      ((or 'after-only 'before-only)
       (omnidiff-image--render-single-side-card ctx avail-w max-h))
      (_ (omnidiff-image--render-fallback-card ctx)))))

(defun omnidiff-image-card-ov-at (&optional pos)
  "Return the `omnidiff-image-ov' overlay enclosing POS (default point), or nil."
  (let ((p (or pos (point)))
        (find-ov (lambda (q)
                   (cl-find-if (lambda (ov) (overlay-get ov 'omnidiff-image-ov))
                               (overlays-at q)))))
    (or (get-text-property p 'omnidiff-image-ov)
        (funcall find-ov p)
        (and (> p (point-min)) (funcall find-ov (1- p))))))

(defun omnidiff-image--require-card-ov ()
  "Return the image card overlay at point, or signal a `user-error'."
  (or (omnidiff-image-card-ov-at)
      (user-error "Point is not on an image diff card")))

(defun omnidiff-image--apply-card-props (start end file card-ov)
  "Apply file, overlay, hunk-root, and default keymap properties to [START, END)."
  (add-text-properties start end
                       (list 'omnidiff-file (omnidiff-file-target-path file)
                             'omnidiff-image-ov card-ov))
  (when (and (< start end) (overlay-get card-ov 'omnidiff-image-hunk-root-p))
    (save-excursion
      (goto-char start)
      (put-text-property start (min end (1+ (line-end-position))) 'omnidiff-hunk t)))
  (let ((pos start) next)
    (while (< pos end)
      (setq next (next-single-property-change pos 'keymap nil end))
      (unless (get-text-property pos 'keymap)
        (put-text-property pos next 'keymap omnidiff-image-card-map))
      (setq pos next))))

(defun omnidiff-image--sync-enclosing-overlays (enc os oe ne user-action-p)
  "Expand enclosing file/hunk overlays in ENC over [OS, NE] and unfold if needed."
  (dolist (prop '(omnidiff-file-body omnidiff-hunk-ov))
    (when-let* ((ov (cl-find-if
                     (lambda (o)
                       (and (overlay-get o prop)
                            (<= (overlay-start o) os)
                            (>= (overlay-end o) oe)))
                     enc)))
      (move-overlay ov (min (overlay-start ov) os) (max (overlay-end ov) ne))
      (when (and user-action-p (overlay-get ov 'invisible))
        (overlay-put ov 'invisible nil)
        (when-let* ((fo (overlay-get ov 'omnidiff-fold-ov)))
          (overlay-put fo 'display nil))))))

(defun omnidiff-image--rerender-card (card-ov &optional user-action-p)
  "Re-render the image card owned by CARD-OV in place without losing folds."
  (when (and card-ov (overlay-buffer card-ov))
    (with-current-buffer (overlay-buffer card-ov)
      (let* ((file (overlay-get card-ov 'omnidiff-image-file))
             (pic (overlay-get card-ov 'omnidiff-image-picture))
             (os (overlay-start card-ov))
             (oe (overlay-end card-ov))
             (olen (- oe os))
             (rel (when (and (>= (point) os) (<= (point) oe))
                    (- (point) os)))
             (win (get-buffer-window (current-buffer) t))
             (ws (when win (window-start win)))
             (enc (overlays-in os (min (point-max) (1+ oe)))))
        (omnidiff-engine-with-silent-edit nil os oe (overlay-end card-ov) olen
          (save-excursion
            (goto-char oe)
            (omnidiff-image--insert-card
             file pic (omnidiff-image--state-for file) card-ov nil)
            (let ((ne (point)))
              (omnidiff-image--apply-card-props oe ne file card-ov)
              (move-overlay card-ov oe ne)
              (omnidiff-image--sync-enclosing-overlays enc os oe ne user-action-p)
              (delete-region os oe))))
        (when rel
          (let* ((ns (overlay-start card-ov))
                 (ne (overlay-end card-ov))
                 (tgt (min (max ns (+ ns rel)) (max ns (1- ne)))))
            (goto-char (if (get-text-property tgt 'cursor-intangible) ns tgt))))
        (when (and win ws)
          (set-window-start win ws t))))))

(defun omnidiff-image--unfold-card-at (pos)
  "Unfold any invisible file or hunk overlays covering POS."
  (dolist (ov (overlays-at pos))
    (when (and (or (overlay-get ov 'omnidiff-file-body)
                   (overlay-get ov 'omnidiff-hunk-ov))
               (overlay-get ov 'invisible))
      (overlay-put ov 'invisible nil)
      (when-let* ((fo (overlay-get ov 'omnidiff-fold-ov)))
        (overlay-put fo 'display nil)))))

(defun omnidiff-image--replace-swipe-chip (chip-beg chip-len new-chip)
  "Replace the swipe percentage chip at CHIP-BEG of length CHIP-LEN with NEW-CHIP."
  (set-text-properties 0 (length new-chip) (text-properties-at chip-beg) new-chip)
  (save-excursion
    (goto-char chip-beg)
    (insert new-chip)
    (delete-region (point) (+ (point) chip-len))))

(defun omnidiff-image--update-swipe-in-place (card-ov split &optional user-action-p)
  "Update swipe curtain on CARD-OV to SPLIT in O(1) without full rerender.
Return non-nil if updated in place, or nil to fall back to a full rerender."
  (when (and card-ov (overlay-buffer card-ov) (numberp split))
    (with-current-buffer (overlay-buffer card-ov)
      (when-let* ((fast (overlay-get card-ov 'omnidiff-image-swipe-fast))
                  ((eql (plist-get fast :theme-rev) (omnidiff-theme-revision)))
                  (win (get-buffer-window (current-buffer) t))
                  (wbw (window-body-width win t))
                  ((or (eql (plist-get fast :win-bw) wbw)
                       (and (eql (plist-get fast :avail-w)
                                 (car (omnidiff-image--viewport-px)))
                            (progn (plist-put fast :win-bw wbw) t)))))
        (let* ((os (overlay-start card-ov))
               (oe (overlay-end card-ov))
               (chip-off (plist-get fast :chip-off))
               (chip-len (plist-get fast :chip-len))
               (row-off (plist-get fast :row-off))
               (row-len (plist-get fast :row-len))
               (chip-beg (+ os chip-off))
               (chip-end (+ chip-beg chip-len))
               (row-beg (+ os row-off))
               (row-end (+ row-beg row-len))
               (old-chip (and (> chip-beg os) (< chip-end row-beg) (<= row-end oe)
                              (buffer-substring-no-properties chip-beg chip-end))))
          (when (and old-chip (string-prefix-p " 2:swipe " old-chip))
            (when (and user-action-p (invisible-p os))
              (omnidiff-image--unfold-card-at os))
            (pcase-let*
                ((bi (plist-get fast :bi))
                 (ai (plist-get fast :ai))
                 (hdl (plist-get fast :hdl))
                 (dw (plist-get fast :dw))
                 (hw (plist-get fast :hw))
                 (dm (plist-get fast :dm))
                 (span (plist-get fast :span-fn))
                 (new-chip (format " 2:swipe %d%% " (round (* 100.0 split))))
                 (chip-chg (not (string= new-chip old-chip)))
                 (dlen (if chip-chg (- (length new-chip) chip-len) 0))
                 (new-row-beg (+ row-beg dlen))
                 (`(,lw ,rx ,rw-s ,three-p)
                  (omnidiff-image--swipe-slice-geometry split dw hw))
                 (inhibit-read-only t)
                 (inhibit-modification-hooks t)
                 (buffer-undo-list t))
              (if (and three-p (= row-len 3))
                  (progn
                    (put-text-property row-beg (1+ row-beg)
                                       'display `((slice 0.0 0.0 ,lw 1.0) ,bi))
                    (put-text-property (+ row-beg 2) (+ row-beg 3)
                                       'display `((slice ,rx 0.0 ,rw-s 1.0) ,ai))
                    (when (/= dlen 0)
                      (put-text-property row-beg (+ row-beg 3)
                                         'omnidiff-swipe-geometry (cons new-row-beg dw)))
                    (when chip-chg
                      (omnidiff-image--replace-swipe-chip chip-beg chip-len new-chip))
                    (plist-put fast :row-len 3))
                (let* ((tpath (omnidiff-file-target-path
                               (overlay-get card-ov 'omnidiff-image-file)))
                       (new-row (omnidiff-image--build-swipe-row
                                 split dw hw bi ai hdl dm span))
                       (new-row-len (length new-row)))
                  (add-text-properties 0 new-row-len
                                       (list 'omnidiff-swipe-geometry (cons new-row-beg dw)
                                             'omnidiff-file tpath
                                             'omnidiff-image-ov card-ov)
                                       new-row)
                  (save-excursion
                    (goto-char row-beg)
                    (insert new-row)
                    (delete-region (point) (+ (point) row-len)))
                  (when chip-chg
                    (omnidiff-image--replace-swipe-chip chip-beg chip-len new-chip))
                  (plist-put fast :row-len new-row-len)))
              (set-buffer-modified-p nil)
              (when (and (>= (point) os)
                         (<= (point) (overlay-end card-ov))
                         (get-text-property (point) 'cursor-intangible))
                (goto-char os))
              (plist-put fast :chip-len (length new-chip))
              (plist-put fast :row-off (+ row-off dlen))
              t)))))))

(defun omnidiff-image--reflow-buffer (buf &optional theme-p)
  "Reflow visible or theme-stale image cards in BUF."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (unless theme-p
        (setq omnidiff-image--resize-timer nil))
      (let ((wins (get-buffer-window-list buf nil t))
            (cw (car (omnidiff-image--viewport-px)))
            (rev (omnidiff-theme-revision)))
        (when (and omnidiff-image-enabled
                   (omnidiff-image--display-graphic-p)
                   (or theme-p wins))
          (when wins
            (setq omnidiff-image--last-vp-w cw))
          (dolist (ov (save-restriction
                        (widen)
                        (cl-remove-if-not
                         (lambda (o) (overlay-get o 'omnidiff-image-ov))
                         (overlays-in (point-min) (point-max)))))
            (when-let* (((overlay-buffer ov))
                        (file (overlay-get ov 'omnidiff-image-file))
                        ((not (omnidiff-image--state-deferred
                               (omnidiff-image--state-for file))))
                        ((or theme-p
                             (not (eql (overlay-get ov 'omnidiff-image-theme-rev) rev))
                             (not (eql (overlay-get ov 'omnidiff-image-rendered-width) cw)))))
              (omnidiff-image--rerender-card ov nil))))))))

(defun omnidiff-image-on-window-resize (&optional _frame-or-win)
  "Debounced `window-size-change-functions' handler reflowing image cards."
  (when (and (derived-mode-p 'omnidiff-mode)
             omnidiff-image-enabled
             (omnidiff-image--display-graphic-p))
    (let ((cw (car (omnidiff-image--viewport-px))))
      (when (or (null omnidiff-image--last-vp-w)
                (> (abs (- cw omnidiff-image--last-vp-w)) 24))
        (omnidiff-image--stop-resize-timer)
        (setq omnidiff-image--resize-timer
              (run-with-idle-timer
               0.15 nil #'omnidiff-image--reflow-buffer (current-buffer)))))))

(defun omnidiff-image-on-theme-change ()
  "Invalidate theme-sensitive image caches and refresh all image cards."
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (and (derived-mode-p 'omnidiff-mode) omnidiff-image--img-cache)
          (omnidiff-image--flush-descriptors)
          (omnidiff-image--reflow-buffer buf t))))))

(add-hook 'omnidiff-theme-after-apply-hook #'omnidiff-image-on-theme-change)

(defun omnidiff-image--status-error-msg (status &optional dual-p dual-msg)
  "Return user-facing error message for card STATUS, or nil when actionable."
  (pcase status
    ('tty "Visual image commands require a graphical display")
    ('deferred "Preview deferred; press L to load")
    ('too-large
     (format "Image exceeds %s limit; press L to force load"
             (omnidiff-engine-format-bytes omnidiff-image-max-bytes)))
    ('lfs-pointer "Git LFS image object is not materialized locally")
    ('unsupported "Emacs build does not support rendering this image format")
    ('missing "Image blob unavailable")
    ('dual nil)
    (_ (when dual-p
         (or dual-msg "Comparison modes require both BEFORE and AFTER images")))))

(defun omnidiff-image--card-context (&optional dual-p dual-msg no-guard)
  "Return `(CARD-OV . CTX)' for the card at point, enforcing status guards."
  (let* ((ov (omnidiff-image--require-card-ov))
         (file (overlay-get ov 'omnidiff-image-file))
         (ctx (omnidiff-image--resolve
               file (overlay-get ov 'omnidiff-image-picture)
               (omnidiff-image--state-for file) nil)))
    (unless no-guard
      (when-let* ((msg (omnidiff-image--status-error-msg
                        (omnidiff-image--ctx-status ctx) dual-p dual-msg)))
        (user-error "%s" msg)))
    (cons ov ctx)))

(defun omnidiff-image--card-capabilities (card-ov)
  "Return a plist of image dimensions, numbered modes, and diff capabilities."
  (let* ((file (overlay-get card-ov 'omnidiff-image-file))
         (ctx (omnidiff-image--resolve
               file (overlay-get card-ov 'omnidiff-image-picture)
               (omnidiff-image--state-for file) nil))
         (before (omnidiff-image--ctx-before ctx))
         (after (omnidiff-image--ctx-after ctx))
         (status (omnidiff-image--ctx-status ctx)))
    (list :status status
          :dual (eq status 'dual)
          :compat (omnidiff-image--ctx-compat ctx)
          :magick (omnidiff-image--ctx-magick-p ctx)
          :bw (and before (omnidiff-image--side-width before))
          :bh (and before (omnidiff-image--side-height before))
          :aw (and after (omnidiff-image--side-width after))
          :ah (and after (omnidiff-image--side-height after))
          :modes (omnidiff-image--ctx-avail-modes ctx))))

(defun omnidiff-image-set-mode (mode)
  "Switch the image diff card at point to MODE."
  (pcase-let ((`(,ov . ,ctx) (omnidiff-image--card-context t)))
    (unless (omnidiff-image--mode-available-p ctx mode)
      (user-error "Image diff mode `%s' is unavailable for this image pair" mode))
    (when (eq mode 'diff)
      (omnidiff-image--clear-failed-magick))
    (let ((st (omnidiff-image--ctx-state ctx)))
      (setf (omnidiff-image--state-mode st) mode
            (omnidiff-image--state-prev-mode st) nil
            (omnidiff-image--state-expand-identical st) t))
    (omnidiff-image--rerender-card ov t)
    (message "Omnidiff image mode: %s" mode)))

(defun omnidiff-image--step-value (cur steps dir &optional eps)
  "Step CUR along ascending STEPS in direction DIR (+1/-1) with tolerance EPS."
  (let ((e (or eps 0)))
    (if (> dir 0)
        (or (cl-find-if (lambda (v) (> v (+ cur e))) steps)
            (car (last steps)))
      (or (cl-find-if (lambda (v) (< v (- cur e))) (reverse steps))
          (car steps)))))

(defun omnidiff-image--fast-swipe-card-p (ov)
  "Return `(FILE PIC STATE FAST)' when OV is ready for O(1) swipe updates."
  (when-let* ((fast (and ov (overlay-get ov 'omnidiff-image-swipe-fast)))
              (file (overlay-get ov 'omnidiff-image-file))
              (pic (overlay-get ov 'omnidiff-image-picture))
              (st (omnidiff-image--state-for file))
              ((and (not (omnidiff-image--compact-identical-p pic st))
                    (or (eq (omnidiff-image--state-mode st) 'swipe)
                        (and (null (omnidiff-image--state-mode st))
                             (eq omnidiff-image-default-mode 'swipe))))))
    (list file pic st fast)))

(defun omnidiff-image--clamp-percent (x)
  "Round X to nearest 0.01 step clamped to [0.0, 1.0]."
  (max 0.0 (min 1.0 (/ (round (* x 100.0)) 100.0))))

(defun omnidiff-image--adjust-parameter (sign &optional fine)
  "Adjust the active parameter on the image card at point by SIGN (+1 or -1)."
  (if-let* ((ov (and omnidiff-image-enabled
                     (omnidiff-image--display-graphic-p)
                     (omnidiff-image-card-ov-at)))
            (info (omnidiff-image--fast-swipe-card-p ov))
            (pic (nth 1 info))
            (st (nth 2 info))
            (fast (nth 3 info))
            (v (omnidiff-image--clamp-percent
                (+ (omnidiff-image--swipe-value st pic (plist-get fast :rw))
                   (* sign (if fine 0.01 0.05)))))
            ((omnidiff-image--update-swipe-in-place ov v t)))
      (let ((message-log-max nil))
        (setf (omnidiff-image--state-swipe st) v)
        (message "Omnidiff swipe split: %d%%" (round (* 100.0 v))))
    (pcase-let* ((arrow (memq (event-basic-type last-command-event) '(left right)))
                 (`(,ov . ,ctx) (omnidiff-image--card-context nil nil t))
                 (pic (omnidiff-image--ctx-pic ctx))
                 (st (omnidiff-image--ctx-state ctx))
                 (status (omnidiff-image--ctx-status ctx)))
      (cl-flet ((fallback (msg &optional err)
                  (cond
                   (arrow (if (< sign 0) (backward-char 1) (forward-char 1)))
                   (err (user-error "%s" msg))
                   (t (message "%s" msg)))))
        (if-let* ((msg (omnidiff-image--status-error-msg
                        status t "Adjustment requires both BEFORE and AFTER images")))
            (fallback msg (memq status '(after-only before-only)))
          (if (omnidiff-image--compact-identical-p pic st)
              (fallback "Identical image preview; press i to expand comparison modes")
            (pcase (omnidiff-image--effective-mode ctx)
              ('onion
               (let ((v (omnidiff-image--clamp-percent
                         (+ (omnidiff-image--state-opacity st)
                            (* sign (if fine 0.05 0.1))))))
                 (setf (omnidiff-image--state-opacity st) v)
                 (omnidiff-image--rerender-card ov t)
                 (message "Omnidiff onion opacity: %d%%" (round (* 100.0 v)))))
              ('swipe
               (let* ((before (omnidiff-image--ctx-before ctx))
                      (after (omnidiff-image--ctx-after ctx))
                      (rw (car (omnidiff-image--region-grid-dims
                                pic
                                (or (omnidiff-image--side-width before) 0)
                                (or (omnidiff-image--side-height before) 0)
                                (or (omnidiff-image--side-width after) 0)
                                (or (omnidiff-image--side-height after) 0))))
                      (v (omnidiff-image--clamp-percent
                          (+ (omnidiff-image--swipe-value st pic rw)
                             (* sign (if fine 0.01 0.05))))))
                 (setf (omnidiff-image--state-swipe st) v)
                 (unless (omnidiff-image--update-swipe-in-place ov v t)
                   (omnidiff-image--rerender-card ov t))
                 (message "Omnidiff swipe split: %d%%" (round (* 100.0 v)))))
              ('diff
               (if (eq (omnidiff-image--diff-styles
                        (omnidiff-image--ctx-magick-p ctx) st)
                       'delta)
                   (let ((next (omnidiff-image--step-value
                                (or (omnidiff-image--state-diff-gain st)
                                    omnidiff-image-diff-gain)
                                '(1.0 2.0 4.0 8.0 16.0) sign)))
                     (setf (omnidiff-image--state-diff-gain st) next)
                     (omnidiff-image--rerender-card ov t)
                     (message "Omnidiff SVG delta gain: ×%.1f" next))
                 (let ((next (omnidiff-image--step-value
                              (or (omnidiff-image--state-diff-fuzz st)
                                  omnidiff-image-diff-fuzz)
                              '(0 1 2 5 10 20) sign)))
                   (omnidiff-image--clear-failed-magick)
                   (setf (omnidiff-image--state-diff-fuzz st) next)
                   (omnidiff-image--rerender-card ov t)
                   (message "Omnidiff diff fuzz: %d%%" next))))
              (cur (fallback (format "Mode `%s' has no adjustable parameter" cur))))))))))

(defun omnidiff-image--step-zoom (dir)
  "Step zoom level on the image card at point in direction DIR (+1/-1)."
  (pcase-let* ((`(,ov . ,ctx) (omnidiff-image--card-context))
               (pic (omnidiff-image--ctx-pic ctx))
               (st (omnidiff-image--ctx-state ctx))
               (before (omnidiff-image--ctx-before ctx))
               (after (omnidiff-image--ctx-after ctx))
               (cur (or (omnidiff-image--state-zoom st)
                        (let* ((bi (omnidiff-picture-before pic))
                               (ai (omnidiff-picture-after pic))
                               (vp (omnidiff-image--viewport-px))
                               (w (max (or (and before (omnidiff-image--side-width before)) 0)
                                       (or (and after (omnidiff-image--side-width after)) 0)
                                       (if ai (omnidiff-picture-info-width ai) 0)
                                       (if bi (omnidiff-picture-info-width bi) 0)
                                       1))
                               (h (max (or (and before (omnidiff-image--side-height before)) 0)
                                       (or (and after (omnidiff-image--side-height after)) 0)
                                       (if ai (omnidiff-picture-info-height ai) 0)
                                       (if bi (omnidiff-picture-info-height bi) 0)
                                       1)))
                          (/ (float (car (omnidiff-image--fit-size
                                          w h (car vp) (cdr vp)
                                          (omnidiff-picture-svg-p pic) nil)))
                             w))))
               (next (omnidiff-image--step-value
                      cur '(0.25 0.5 0.75 1.0 1.5 2.0 3.0 4.0 6.0 8.0) dir 0.04)))
    (setf (omnidiff-image--state-zoom st) next)
    (omnidiff-image--rerender-card ov t)
    (message "Omnidiff image zoom: %d%% (0 to fit)" (round (* 100.0 next)))))

(defun omnidiff-image--posn-frame-x (posn ref-win)
  "Return frame-absolute pixel X coordinate for POSN on REF-WIN's frame."
  (when posn
    (let ((win (posn-window posn))
          (xy (posn-x-y posn))
          (rf (window-frame ref-win)))
      (when (consp xy)
        (cond
         ((and (windowp win) (eq (window-frame win) rf))
          (let ((area (posn-area posn)) mp)
            (cond
             ((null area) (+ (car (window-inside-pixel-edges win)) (car xy)))
             ((and (setq mp (mouse-pixel-position))
                   (eq (car mp) rf)
                   (numberp (cadr mp)))
              (cadr mp))
             ((memq area '(right-fringe right-margin vertical-scroll-bar vertical-line))
              (+ (nth 2 (window-inside-pixel-edges win)) (car xy)))
             (t (+ (car (window-pixel-edges win)) (car xy))))))
         ((eq win rf) (car xy)))))))

(defun omnidiff-image-select-region (idx)
  "Highlight changed region at zero-based IDX and show its 1:1 crop loupe."
  (pcase-let* ((`(,ov . ,ctx)
                (omnidiff-image--card-context
                 t "Region loupe requires both BEFORE and AFTER images"))
               (regs (omnidiff-picture-regions (omnidiff-image--ctx-pic ctx))))
    (unless regs
      (user-error "No listed changed regions for this image"))
    (let* ((i (mod idx (length regs)))
           (reg (nth i regs))
           (st (omnidiff-image--ctx-state ctx)))
      (setf (omnidiff-image--state-show-regions st) t
            (omnidiff-image--state-region-idx st) i)
      (omnidiff-image--rerender-card ov t)
      (message "Region %d/%d: %d×%d at (%d, %d)"
               (1+ i) (length regs)
               (omnidiff-picture-region-width reg)
               (omnidiff-picture-region-height reg)
               (omnidiff-picture-region-x reg)
               (omnidiff-picture-region-y reg)))))

(defun omnidiff-image-mode-side-by-side ()
  "Switch card to side-by-side mode."
  (interactive)
  (omnidiff-image-set-mode 'side-by-side))

(defun omnidiff-image-mode-swipe ()
  "Switch card to swipe split-curtain mode."
  (interactive)
  (omnidiff-image-set-mode 'swipe))

(defun omnidiff-image-mode-diff ()
  "Switch card to pixel-difference mode."
  (interactive)
  (omnidiff-image-set-mode 'diff))

(defun omnidiff-image-mode-onion ()
  "Switch card to onion-skin overlay mode."
  (interactive)
  (omnidiff-image-set-mode 'onion))

(defun omnidiff-image-mode-blink ()
  "Switch card to blink A/B toggle mode."
  (interactive)
  (omnidiff-image-set-mode 'blink))

(defun omnidiff-image-cycle-mode ()
  "Cycle through available side-by-side, swipe, and pixel diff views."
  (interactive)
  (pcase-let* ((`(,ov . ,ctx) (omnidiff-image--card-context t))
               (st (omnidiff-image--ctx-state ctx))
               (avail (omnidiff-image--ctx-avail-modes ctx)))
    (if (omnidiff-image--compact-identical-p (omnidiff-image--ctx-pic ctx) st)
        (progn
          (setf (omnidiff-image--state-expand-identical st) t)
          (omnidiff-image--rerender-card ov t)
          (message "Omnidiff image mode: %s" (omnidiff-image--effective-mode ctx)))
      (omnidiff-image-set-mode
       (or (cadr (memq (omnidiff-image--effective-mode ctx) avail))
           (car avail))))))

(defun omnidiff-image-cycle-diff-style ()
  "Cycle `3:diff' visual style (spotlight 2-up / spotlight / mask / delta)."
  (interactive)
  (pcase-let* ((`(,ov . ,ctx)
                (omnidiff-image--card-context
                 t "Pixel diff styles require both BEFORE and AFTER images"))
               (st (omnidiff-image--ctx-state ctx))
               (mp (omnidiff-image--ctx-magick-p ctx))
               (styles (omnidiff-image--diff-styles mp)))
    (unless (memq 'diff (omnidiff-image--ctx-avail-modes ctx))
      (user-error "Pixel diff mode is unavailable for this image pair"))
    (omnidiff-image--clear-failed-magick)
    (let* ((cur (omnidiff-image--diff-styles mp st))
           (next (if (and (eq (omnidiff-image--effective-mode ctx) 'diff)
                          (> (length styles) 1))
                     (or (cadr (memq cur styles)) (car styles))
                   cur)))
      (setf (omnidiff-image--state-mode st) 'diff
            (omnidiff-image--state-prev-mode st) nil
            (omnidiff-image--state-expand-identical st) t
            (omnidiff-image--state-diff-style st) next)
      (omnidiff-image--rerender-card ov t)
      (message "Omnidiff diff style: %s"
               (pcase next
                 ('spotlight-sbs "spotlight 2-up (side-by-side)")
                 ('spotlight "spotlight (single)")
                 ('mask "pixel mask (magick compare)")
                 ('delta "SVG RGB+alpha delta")
                 (_ (symbol-name next)))))))

(defun omnidiff-image-toggle-side ()
  "Flip between BEFORE and AFTER in place on the current image card."
  (interactive)
  (pcase-let* ((`(,ov . ,ctx)
                (omnidiff-image--card-context
                 t "Cannot flip sides on a single-sided image"))
               (st (omnidiff-image--ctx-state ctx))
               (cur (omnidiff-image--effective-mode ctx)))
    (unless (eq cur 'blink)
      (setf (omnidiff-image--state-prev-mode st) cur))
    (setf (omnidiff-image--state-mode st) 'blink
          (omnidiff-image--state-expand-identical st) t
          (omnidiff-image--state-blink-side st)
          (if (eq (omnidiff-image--state-blink-side st) 'before) 'after 'before))
    (omnidiff-image--rerender-card ov t)
    (message "Omnidiff image: %s%s"
             (upcase (symbol-name (omnidiff-image--state-blink-side st)))
             (if-let* ((prev (omnidiff-image--state-prev-mode st)))
                 (format " (DEL to return to %s)" prev)
               ""))))

(defun omnidiff-image-return-from-peek ()
  "Return from temporary `b' blink peek, or scroll down like `special-mode'."
  (interactive)
  (if-let* ((ov (omnidiff-image-card-ov-at))
            (st (omnidiff-image--state-for (overlay-get ov 'omnidiff-image-file)))
            (prev (omnidiff-image--state-prev-mode st)))
      (progn
        (setf (omnidiff-image--state-mode st) prev
              (omnidiff-image--state-prev-mode st) nil)
        (omnidiff-image--rerender-card ov t)
        (message "Omnidiff image mode: %s" prev))
    (call-interactively #'scroll-down-command)))

(defun omnidiff-image-adjust-decrease (&optional arg)
  "Decrease active parameter (ARG for fine)."
  (interactive "P")
  (omnidiff-image--adjust-parameter -1 arg))

(defun omnidiff-image-adjust-increase (&optional arg)
  "Increase active parameter (ARG for fine)."
  (interactive "P")
  (omnidiff-image--adjust-parameter 1 arg))

(defun omnidiff-image-adjust-fine-decrease ()
  "Finely decrease swipe or onion."
  (interactive)
  (omnidiff-image--adjust-parameter -1 t))

(defun omnidiff-image-adjust-fine-increase ()
  "Finely increase swipe or onion."
  (interactive)
  (omnidiff-image--adjust-parameter 1 t))

(defun omnidiff-image-adjust-reset ()
  "Reset active parameter for swipe (50%), onion (50%), or diff (default)."
  (interactive)
  (if-let* ((ov (and omnidiff-image-enabled
                     (omnidiff-image--display-graphic-p)
                     (omnidiff-image-card-ov-at)))
            (info (omnidiff-image--fast-swipe-card-p ov))
            (st (nth 2 info))
            ((omnidiff-image--update-swipe-in-place ov 0.5 t)))
      (progn
        (setf (omnidiff-image--state-swipe st) 0.5)
        (message "Omnidiff swipe split: 50%%"))
    (pcase-let* ((`(,ov . ,ctx)
                  (omnidiff-image--card-context
                   t "No adjustable parameter on a single-sided image"))
                 (st (omnidiff-image--ctx-state ctx)))
      (when (omnidiff-image--compact-identical-p (omnidiff-image--ctx-pic ctx) st)
        (user-error "Identical image preview; press i to expand comparison modes"))
      (pcase (omnidiff-image--effective-mode ctx)
        ('onion
         (setf (omnidiff-image--state-opacity st) 0.5)
         (omnidiff-image--rerender-card ov t)
         (message "Omnidiff onion opacity: 50%%"))
        ('swipe
         (setf (omnidiff-image--state-swipe st) 0.5)
         (unless (omnidiff-image--update-swipe-in-place ov 0.5 t)
           (omnidiff-image--rerender-card ov t))
         (message "Omnidiff swipe split: 50%%"))
        ('diff
         (omnidiff-image--clear-failed-magick)
         (setf (omnidiff-image--state-diff-gain st) nil
               (omnidiff-image--state-diff-fuzz st) nil)
         (omnidiff-image--rerender-card ov t)
         (message "Omnidiff diff parameters reset to default"))
        (cur (user-error "No adjustable parameter in `%s' mode" cur))))))

(defun omnidiff-image-zoom-in ()
  "Zoom in on the image diff card at point."
  (interactive)
  (omnidiff-image--step-zoom 1))

(defun omnidiff-image-zoom-out ()
  "Zoom out on the image diff card at point."
  (interactive)
  (omnidiff-image--step-zoom -1))

(defun omnidiff-image-zoom-reset ()
  "Reset zoom on the image diff card at point to fit-to-window."
  (interactive)
  (pcase-let ((`(,ov . ,ctx) (omnidiff-image--card-context)))
    (setf (omnidiff-image--state-zoom (omnidiff-image--ctx-state ctx)) nil)
    (omnidiff-image--rerender-card ov t)
    (message "Omnidiff image zoom: fit")))

(defun omnidiff-image-cycle-backdrop ()
  "Cycle backdrop (`auto' -> `checker' -> `light' -> `dark' -> `none')."
  (interactive)
  (pcase-let* ((`(,ov . ,ctx) (omnidiff-image--card-context))
               (st (omnidiff-image--ctx-state ctx))
               (cur (or (omnidiff-image--state-backdrop st) omnidiff-image-backdrop))
               (next (or (cadr (memq cur '(auto checker light dark none))) 'auto)))
    (setf (omnidiff-image--state-backdrop st) next)
    (omnidiff-image--rerender-card ov t)
    (message "Omnidiff image backdrop: %s" next)))

(defun omnidiff-image-toggle-regions ()
  "Toggle changed pixel region boxes, 1:1 crop loupe, and coordinates."
  (interactive)
  (pcase-let* ((`(,ov . ,ctx) (omnidiff-image--card-context nil nil t))
               (pic (omnidiff-image--ctx-pic ctx))
               (st (omnidiff-image--ctx-state ctx)))
    (unless (or (omnidiff-picture-regions pic) (> (omnidiff-picture-region-count pic) 0))
      (user-error "No changed pixel regions recorded for this image"))
    (if (eq (omnidiff-image--ctx-status ctx) 'dual)
        (setf (omnidiff-image--state-show-regions st)
              (not (omnidiff-image--state-show-regions st))
              (omnidiff-image--state-expand-identical st) t)
      (setf (omnidiff-image--state-tty-hide-regions st)
            (not (omnidiff-image--state-tty-hide-regions st))))
    (omnidiff-image--rerender-card ov t)))

(defun omnidiff-image-next-region ()
  "Select next changed pixel region."
  (interactive)
  (omnidiff-image-select-region
   (1+ (omnidiff-image--state-region-idx
        (omnidiff-image--ctx-state (cdr (omnidiff-image--card-context nil nil t)))))))

(defun omnidiff-image-prev-region ()
  "Select previous changed pixel region."
  (interactive)
  (omnidiff-image-select-region
   (1- (omnidiff-image--state-region-idx
        (omnidiff-image--ctx-state (cdr (omnidiff-image--card-context nil nil t)))))))

(defun omnidiff-image-force-load (&optional all-p)
  "Force-load oversized/deferred card at point, or all deferred cards if ALL-P."
  (interactive "P")
  (if all-p
      (let ((count 0))
        (dolist (ov (overlays-in (point-min) (point-max)))
          (when-let* (((overlay-get ov 'omnidiff-image-ov))
                      (st (omnidiff-image--state-for
                           (overlay-get ov 'omnidiff-image-file)))
                      ((omnidiff-image--state-deferred st)))
            (setf (omnidiff-image--state-force-load st) t
                  (omnidiff-image--state-deferred st) nil)
            (omnidiff-image--rerender-card ov t)
            (setq count (1+ count))))
        (message "Loaded %d deferred image %s" count (if (= count 1) "card" "cards")))
    (let* ((ov (omnidiff-image--require-card-ov))
           (st (omnidiff-image--state-for (overlay-get ov 'omnidiff-image-file))))
      (setf (omnidiff-image--state-force-load st) t
            (omnidiff-image--state-deferred st) nil)
      (omnidiff-image--rerender-card ov t))))

(defun omnidiff-image-swipe-mouse-drag (event)
  "Click or drag on a swipe image to position the BEFORE/AFTER curtain."
  (interactive "e")
  (let* ((start (event-start event))
         (win (posn-window start))
         (pt (posn-point start))
         (buf (and win (window-buffer win))))
    (when (and buf (integerp pt))
      (with-current-buffer buf
        (when-let* ((ov (omnidiff-image-card-ov-at pt))
                    (geom (get-text-property pt 'omnidiff-swipe-geometry))
                    (dw (and (> (cdr geom) 0) (cdr geom)))
                    (lx (omnidiff-image--posn-frame-x
                         (posn-at-point (car geom) win) win)))
          (let ((st (omnidiff-image--state-for (overlay-get ov 'omnidiff-image-file))))
            (cl-flet ((apply-x (mx)
                        (let ((q (omnidiff-image--clamp-percent
                                  (/ (float (- mx lx)) dw))))
                          (unless (eql q (omnidiff-image--state-swipe st))
                            (setf (omnidiff-image--state-swipe st) q)
                            (unless (omnidiff-image--update-swipe-in-place ov q t)
                              (omnidiff-image--rerender-card ov t))))))
              (goto-char (overlay-start ov))
              (when-let* ((mx (omnidiff-image--posn-frame-x start win)))
                (apply-x mx))
              (track-mouse
                (let ((ev (read-event)))
                  (while (mouse-movement-p ev)
                    (while (and (input-pending-p)
                                (let ((nx (read-event nil nil 0)))
                                  (cond
                                   ((mouse-movement-p nx) (setq ev nx) t)
                                   (nx (push nx unread-command-events) nil)))))
                    (when-let* ((mx (omnidiff-image--posn-frame-x (event-start ev) win)))
                      (apply-x mx))
                    (setq ev (read-event)))
                  (when (and ev
                             (not (memq (event-basic-type ev) '(mouse-1 drag-mouse-1))))
                    (push ev unread-command-events)))))))))))

(defun omnidiff-image-open-side ()
  "Open the exact compared image version (`before' or `after') in `image-mode'."
  (interactive)
  (let* ((ov (omnidiff-image--require-card-ov))
         (file (overlay-get ov 'omnidiff-image-file))
         (dir (omnidiff-image--repo-dir))
         (side (omnidiff-image--pick-side file (omnidiff-image--state-for file) t)))
    (pcase-let ((`(,oid ,disk _ _) (omnidiff-image--file-side-spec file side)))
      (unless (or (and (null oid) (omnidiff-image--open-disk-file disk side file dir))
                  (omnidiff-image-open-blob-other-window file side dir))
        (user-error "Unable to load %s image blob for %s"
                    side (omnidiff-file-target-path file))))))

(defun omnidiff-image-open-external ()
  "Export active image version(s) to temp files and open in system viewer."
  (interactive)
  (let* ((viewer (or (omnidiff-image--external-viewer-argv)
                     (user-error
                      "No external image viewer found; set `omnidiff-image-external-viewer'")))
         (ov (omnidiff-image--require-card-ov))
         (file (overlay-get ov 'omnidiff-image-file))
         (pic (overlay-get ov 'omnidiff-image-picture))
         (st (omnidiff-image--state-for file))
         (dir (omnidiff-image--repo-dir))
         (sides (pcase (omnidiff-file-status file)
                  ('deleted '(before))
                  ('added '(after))
                  (_ (if (eq (omnidiff-image--state-mode st) 'blink)
                         (list (omnidiff-image--state-blink-side st))
                       '(before after)))))
         (tmpdir (make-temp-file "omnidiff-ext-" t))
         paths)
    (push tmpdir omnidiff-image--ext-tmpdirs)
    (dolist (side sides)
      (when-let* ((bs (omnidiff-image--fetch-side-bytes file pic side dir t))
                  ((and (stringp bs) (> (length bs) 0))))
        (let* ((rel (nth 2 (omnidiff-image--file-side-spec file side)))
               (tm (omnidiff-image--detect-type bs rel))
               (ext (or (when tm (nth 2 (assq (car tm) omnidiff-image--formats)))
                        (file-name-extension rel t)
                        ".img"))
               (dest (expand-file-name
                      (format "%s-%s%s"
                              (file-name-sans-extension (file-name-nondirectory rel))
                              side ext)
                      tmpdir)))
          (omnidiff-image--write-binary dest bs)
          (push dest paths))))
    (setq paths (nreverse paths))
    (unless paths
      (user-error "No image data available to open externally"))
    (if (string= (file-name-nondirectory (car viewer)) "xdg-open")
        (dolist (p paths)
          (apply #'start-process "omnidiff-ext-viewer" nil (append viewer (list p))))
      (apply #'start-process "omnidiff-ext-viewer" nil (append viewer paths)))
    (message "Opened %s externally" (mapconcat #'file-name-nondirectory paths ", "))))

(defun omnidiff-image--open-disk-file (path side &optional file dir)
  "Open disk image PATH for SIDE, falling back to blob buffer for temp/LFS files."
  (when-let* ((valid (omnidiff-image--disk-file-p path)))
    (cond
     ((or (file-in-directory-p valid temporary-file-directory)
          (and (file-directory-p "/tmp") (file-in-directory-p valid "/tmp"))
          (let ((file-name-handler-alist nil))
            (omnidiff-image-lfs-pointer-p
             (ignore-errors
               (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert-file-contents-literally valid nil 0 512)
                 (buffer-string))))))
      (when file
        (omnidiff-image-open-blob-other-window file side dir)))
     ((eq side 'before) (find-file-read-only-other-window valid) t)
     (t (find-file-other-window valid) t))))

(defun omnidiff-image-open-blob-other-window (file side repo-dir)
  "Open SIDE (`before' or `after') image blob of FILE in a read-only buffer."
  (when-let* ((pic (omnidiff-image-file-picture file))
              (bs (omnidiff-image--fetch-side-bytes file pic side repo-dir t))
              ((and (stringp bs) (> (length bs) 0))))
    (let* ((oid (car (omnidiff-image--file-side-spec file side)))
           (rev (if oid
                    (substring oid 0 (min 7 (length oid)))
                  (if (eq side 'before) "disk" "worktree")))
           (buf (get-buffer-create
                 (format "*omnidiff image: %s (%s) [%s]*"
                         (omnidiff-file-target-path file) side rev))))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (set-buffer-multibyte nil)
          (insert bs)
          (set-buffer-modified-p nil))
        (ignore-errors (image-mode))
        (setq buffer-read-only t))
      (pop-to-buffer buf)
      t)))

(defun omnidiff-image--pick-side (file state &optional prompt)
  "Choose `before' or `after' side for FILE and STATE, optionally prompting."
  (pcase (omnidiff-file-status file)
    ('deleted 'before)
    ('added 'after)
    (_ (cond
        ((eq (omnidiff-image--state-mode state) 'blink)
         (omnidiff-image--state-blink-side state))
        (prompt
         (intern (completing-read
                  "Open image version: " '("after" "before") nil t nil nil "after")))
        (t 'after)))))

(defun omnidiff-image-jump-at-point ()
  "Handle `RET' on an image diff card, opening the exact compared version."
  (when-let* ((ov (omnidiff-image-card-ov-at))
              (file (overlay-get ov 'omnidiff-image-file))
              (pic (overlay-get ov 'omnidiff-image-picture))
              ((or (not (omnidiff-picture-svg-p pic))
                   (eq ov (get-text-property (point) 'omnidiff-image-ov)))))
    (let* ((dir (omnidiff-image--repo-dir))
           (side (omnidiff-image--pick-side file (omnidiff-image--state-for file) nil)))
      (pcase-let ((`(,oid ,disk _ ,full)
                   (omnidiff-image--file-side-spec file side dir)))
        (cond
         ((and (null oid) (omnidiff-image--disk-file-p disk))
          (omnidiff-image--open-disk-file disk side file dir))
         ((and (eq side 'after)
               (or (null oid)
                   (omnidiff-engine-unstaged-worktree-diff-p
                    (and (boundp 'omnidiff--command) omnidiff--command)))
               full
               (omnidiff-image--disk-file-p full))
          (omnidiff-image--open-disk-file full side file dir))
         ((omnidiff-image-open-blob-other-window file side dir) t)
         ((and full (omnidiff-image--open-disk-file full side nil dir)) t))))))

(defun omnidiff-image--external-viewer-argv ()
  "Return base argv list for opening an external image viewer, or nil."
  (let (bin)
    (cond
     ((consp omnidiff-image-external-viewer) omnidiff-image-external-viewer)
     ((and (stringp omnidiff-image-external-viewer)
           (not (string-empty-p omnidiff-image-external-viewer)))
      (list omnidiff-image-external-viewer))
     ((and (eq system-type 'darwin) (setq bin (executable-find "open")))
      (list bin))
     ((setq bin (executable-find "xdg-open"))
      (list bin)))))

(defun omnidiff-image-insert-body (file pic &optional hunk-root-p)
  "Insert interactive image diff body for FILE and PIC at point."
  (omnidiff-image--ensure-caches)
  (let ((st (omnidiff-image--state-for file))
        (start (point))
        (ov (make-overlay (point) (point))))
    (dolist (kv `((omnidiff-image-ov . t)
                  (omnidiff-ov . t)
                  (omnidiff-image-file . ,file)
                  (omnidiff-image-picture . ,pic)
                  (omnidiff-image-hunk-root-p . ,(and hunk-root-p t))))
      (overlay-put ov (car kv) (cdr kv)))
    (omnidiff-image--insert-card file pic st ov t)
    (move-overlay ov start (point))
    (omnidiff-image--apply-card-props start (point) file ov)
    ov))

(defun omnidiff-image-should-render-preview-p (pic)
  "Return non-nil when PIC should render a card in the current buffer."
  (if (omnidiff-picture-svg-p pic)
      (and omnidiff-image-enabled
           omnidiff-image-preview-svg
           (omnidiff-image--display-graphic-p)
           (image-type-available-p 'svg))
    t))

(defun omnidiff-image-make-file-from-paths
    (before-path after-path &optional picture display-path)
  "Construct an `omnidiff-file' for a standalone image pair on disk."
  (cl-flet ((norm (p)
              (when (and (stringp p)
                         (not (string-empty-p p))
                         (not (string= p "/dev/null")))
                (expand-file-name p))))
    (let* ((bd (norm before-path))
           (ad (norm after-path))
           (st (cond ((and (not bd) ad) 'added)
                     ((and bd (not ad)) 'deleted)
                     (t 'modified)))
           (disp (when (and (stringp display-path) (not (string-empty-p display-path)))
                   display-path))
           (pic (or picture
                    (let* ((svg (or (omnidiff-media-svg-path-p bd)
                                    (omnidiff-media-svg-path-p ad)
                                    (omnidiff-media-svg-path-p disp)))
                           (fmt (if svg "SVG" "")))
                      (make-omnidiff-picture
                       :before (when bd (make-omnidiff-picture-info :format fmt))
                       :after (when ad (make-omnidiff-picture-info :format fmt))
                       :comparison (cond ((memq st '(added deleted)) 'one-sided)
                                         (svg 'svg)
                                         (t 'unknown))
                       :svg-p svg)))))
      (make-omnidiff-file
       :path (or disp bd ad "")
       :target-path (or disp ad bd "")
       :status st
       :before-disk-path bd
       :after-disk-path ad
       :json-diff (make-omnidiff-json-diff :picture pic)))))

(transient-define-prefix omnidiff-image-menu ()
  "Interactive command dispatch menu for OmniDiff image diff cards."
  [:description
   (lambda ()
     (if-let* ((ov (omnidiff-image-card-ov-at))
               (file (overlay-get ov 'omnidiff-image-file))
               (st (omnidiff-image--state-for file)))
         (let ((z (omnidiff-image--state-zoom st)))
           (format "OmniDiff Image — %s [zoom:%s · backdrop:%s]"
                   (omnidiff-file-target-path file)
                   (if z (format "%d%%" (round (* 100.0 z))) "fit")
                   (or (omnidiff-image--state-backdrop st) omnidiff-image-backdrop)))
       "OmniDiff Image"))
   ["Comparison Mode"
    ("1" "Side-by-side" omnidiff-image-mode-side-by-side)
    ("2" "Swipe curtain" omnidiff-image-mode-swipe)
    ("3" "Pixel diff" omnidiff-image-mode-diff)
    ("i" "Cycle mode" omnidiff-image-cycle-mode)
    ("b" "Peek before / after" omnidiff-image-toggle-side)]
   ["Inspect & Tune"
    ("h" "Decrease parameter" omnidiff-image-adjust-decrease)
    ("l" "Increase parameter" omnidiff-image-adjust-increase)
    ("=" "Reset parameter" omnidiff-image-adjust-reset)
    ("+" "Zoom in" omnidiff-image-zoom-in)
    ("-" "Zoom out" omnidiff-image-zoom-out)
    ("0" "Zoom fit" omnidiff-image-zoom-reset)
    ("t" "Cycle backdrop" omnidiff-image-cycle-backdrop)
    ("s" "Cycle diff style (spotlight/mask/delta)" omnidiff-image-cycle-diff-style)
    ("r" "Toggle changed regions & loupe" omnidiff-image-toggle-regions)
    (">" "Next changed region" omnidiff-image-next-region)
    ("<" "Previous changed region" omnidiff-image-prev-region)]
   ["Open & Buffer"
    ("o" "Open exact revision in Emacs" omnidiff-image-open-side)
    ("x" "Open in external viewer" omnidiff-image-open-external)
    ("L" "Force-load deferred card" omnidiff-image-force-load)
    ("TAB" "Fold / unfold card" omnidiff-toggle-fold)
    ("q" "Quit viewer" quit-window)]])

(provide 'omnidiff-image)
;;; omnidiff-image.el ends here
