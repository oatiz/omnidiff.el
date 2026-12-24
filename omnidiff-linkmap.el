;;; omnidiff-linkmap.el --- GUI SVG Bezier link-map bridge for Dual -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz
;; Author: oatiz <iamoatiz@gmail.com>
;; URL: https://github.com/oatiz/omnidiff.el
;; Keywords: vc, diff, tools
;; License: GPL-3.0-or-later

;;; Commentary:
;; Layer 3.0 GUI SVG Bezier link-map bridge and outer right-margin line-number
;; rendering for `omnidiff-dual'.  Depends only on `cl-lib', `subr-x',
;; `face-remap', `omnidiff-engine', and `omnidiff-theme' so the module DAG
;; remains strictly one-way (`omnidiff-dual' -> `omnidiff-linkmap').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'face-remap)
(require 'omnidiff-engine)
(require 'omnidiff-theme)

(declare-function image-type-available-p "image" (type))
(declare-function create-image "image" (file-or-data &optional type data-p &rest props))

(cl-defstruct (omnidiff-dual--link-block (:copier nil))
  "Paired 0-based right-open row intervals connecting BEFORE and AFTER."
  (op 'update :type symbol)
  (b0 0 :type integer)
  (b1 0 :type integer)
  (a0 0 :type integer)
  (a1 0 :type integer)
  stop-index
  (stops nil :type list)
  (inline-p nil :type boolean)
  (b-touched-p nil :type boolean)
  (a-touched-p nil :type boolean))

(cl-defstruct (omnidiff-linkmap--viewport-key (:copier nil))
  "Named viewport invalidation key for the center SVG link-map bridge."
  (width 0 :type integer)
  (height 0 :type integer)
  before-start
  before-vscroll
  before-top
  after-start
  after-vscroll
  after-top
  bridge-top
  before-tick
  after-tick
  fold-unchanged
  (fold-rev 0 :type integer)
  stop-index
  theme-rev
  show-moves
  blocks)

(cl-defstruct (omnidiff-linkmap--state (:copier nil))
  "Bridge window, block cache, and SVG render state for one Dual session."
  (show-p t :type boolean)
  bridge-buf
  bridge-win
  (blocks nil :type list)
  blocks-index
  timer
  viewport-key
  base-cache
  (hitboxes nil :type list)
  (width 0 :type integer)
  (height 0 :type integer))

(defconst omnidiff-linkmap--op-meta
  (mapcar
   (lambda (entry)
     (let ((name (symbol-name (car entry))))
       (list (car entry)
             (intern (concat "omnidiff-dual-gutter-" name))
             (intern (concat ":gutter-" name))
             (intern (concat "omnidiff-dual-bar-" name))
             (intern (format ":link-%s-bg" name))
             (nth 1 entry)
             (intern (format ":link-%s-border" name))
             (nth 2 entry))))
   '((insert "#e0f6e0" "#5cb85c")
     (delete "#ffe8e8" "#d9534f")
     (update "#fff3d0" "#d4a72c")
     (move "#eceef2" "#8c959f")))
  "Operation visual metadata shared by link-map, fringe, and minimap chrome.")

(defvar omnidiff-linkmap--theme-colors-cache nil
  "Cached `(THEME-REV . SEMANTIC-COLORS-PLIST)' pair for fast redraws.")

(defsubst omnidiff-linkmap--clamp (val lo hi)
  "Clamp numeric VAL into [LO, HI]."
  (max lo (min hi val)))

(defsubst omnidiff-linkmap--semantic-colors-fast (theme-rev)
  "Return `omnidiff-theme-semantic-colors' cached by THEME-REV."
  (if (and omnidiff-linkmap--theme-colors-cache
           (eql (car omnidiff-linkmap--theme-colors-cache) theme-rev))
      (cdr omnidiff-linkmap--theme-colors-cache)
    (let ((colors (omnidiff-theme-semantic-colors)))
      (setq omnidiff-linkmap--theme-colors-cache (cons theme-rev colors))
      colors)))

(defun omnidiff-linkmap--op-colors (op colors)
  "Return `(BG . BORDER)' hex color cons for operation OP in COLORS."
  (let ((meta (or (assq op omnidiff-linkmap--op-meta)
                  (assq 'update omnidiff-linkmap--op-meta))))
    (cons (or (plist-get colors (nth 4 meta)) (nth 5 meta))
          (or (plist-get colors (nth 6 meta)) (nth 7 meta)))))

(defun omnidiff-linkmap--op-vivid (op colors fallback)
  "Return vivid accent color for operation OP from COLORS, or FALLBACK."
  (let ((meta (assq op omnidiff-linkmap--op-meta)))
    (or (and meta (plist-get colors (nth 2 meta))) fallback)))

(defun omnidiff-dual--link-map-capable-p ()
  "Return non-nil when display supports SVG link map."
  (and (display-graphic-p)
       (fboundp 'image-type-available-p)
       (image-type-available-p 'svg)))

(defun omnidiff-dual--link-map-bridge-metrics (win)
  "Return `(WIDTH HEIGHT BODY-TOP)' in pixels for bridge window WIN."
  (list (max 1 (1- (window-body-width win t)))
        (max 1 (window-body-height win t))
        (nth 1 (window-body-pixel-edges win))))

(defun omnidiff-dual--link-map-create-svg-image (svg)
  "Create a 1:1 SVG image descriptor from SVG markup string."
  (create-image svg 'svg t :scale 1 :ascent 0 :margin 0))

(defun omnidiff-dual--link-map-outer-right-fringe (l-def r-def)
  "Return AFTER right-fringe pixels derived from frame L-DEF and R-DEF."
  (let ((l (or l-def 8))
        (r (or r-def 8)))
    (unless (and (zerop l) (zerop r))
      (max 8 l r))))

(defun omnidiff-dual--link-map-split-plan (total-px target-bridge-px divider-w min-pane-px)
  "Return `(LEFT-PX . BRIDGE-PX)' split plan for 3-pane layout, or nil."
  (let* ((div (max 0 (or divider-w 0)))
         (bpx (+ target-bridge-px div)))
    (when (>= total-px (+ bpx div (* 2 min-pane-px)))
      (cons (/ (+ (- total-px bpx) div) 2) bpx))))

(defun omnidiff-dual--link-block-active-substop (blk stop-index)
  "Return `(IDX B0 B1 A0 A1)' sub-stop entry in BLK for STOP-INDEX, or nil."
  (when (and blk (integerp stop-index))
    (or (assq stop-index (omnidiff-dual--link-block-stops blk))
        (when (eql (omnidiff-dual--link-block-stop-index blk) stop-index)
          (list stop-index
                (omnidiff-dual--link-block-b0 blk)
                (omnidiff-dual--link-block-b1 blk)
                (omnidiff-dual--link-block-a0 blk)
                (omnidiff-dual--link-block-a1 blk))))))

(defun omnidiff-linkmap-move-anchor (range lines)
  "Return in-bounds start row of RANGE within LINES, even if end is inverted.
An unusable end is not evidence of a span.  Draw just the anchor and
never hand an inferred extent to the revert machinery."
  (when range
    (let ((sr (omnidiff-json-range-start-row range)))
      (when (and (<= 0 sr) (< sr lines))
        sr))))

(defun omnidiff-linkmap-find-row (starts pos)
  "Binary search sorted line-start vector STARTS for 0-based row of POS."
  (let ((lo 0)
        (hi (1- (length starts))))
    (while (< lo hi)
      (let ((mid (/ (+ lo hi 1) 2)))
        (if (<= (aref starts mid) pos)
            (setq lo mid)
          (setq hi (1- mid)))))
    lo))

(defsubst omnidiff-linkmap--vis-y (vis edge lh)
  "Extract top or bottom pixel Y from `pos-visible-in-window-p' tuple VIS."
  (if (eq edge 'top)
      (if (>= (length vis) 5)
          (- (nth 1 vis) (or (nth 2 vis) 0))
        (nth 1 vis))
    (if (>= (length vis) 5)
        (+ (nth 1 vis) (nth 4 vis) (or (nth 3 vis) 0))
      (+ (nth 1 vis) lh))))

(defun omnidiff-linkmap-effective-window-end
    (win ws pmax max-lines &optional starts safe fold-unchanged fold-at-fn)
  "Return visible end position in WIN, bounding uncomputed PMAX before redisplay."
  (let ((we (window-end win)))
    (if (and (integerp we) (> we ws) (< we pmax))
        we
      (let ((cap (max 8 (+ 3 (or max-lines 40)))))
        (if (and (not fold-unchanged) safe starts (> (length starts) 0))
            (let* ((slen (length starts))
                   (r0 (omnidiff-linkmap-find-row starts ws))
                   (r1 (min (1- slen) (+ r0 cap))))
              (if (< (1+ r1) slen) (aref starts (1+ r1)) pmax))
          (save-excursion
            (goto-char ws)
            (beginning-of-line)
            (let ((n 0))
              (while (and (< n cap) (< (point) pmax))
                (let* ((pos (point))
                       (fov (and fold-at-fn (funcall fold-at-fn pos)))
                       (af (and fov (min pmax (1+ (overlay-end fov))))))
                  (if af
                      (if (<= af pos)
                          (goto-char pmax)
                        (goto-char af)
                        (beginning-of-line))
                    (when (or (/= (forward-line 1) 0) (<= (point) pos))
                      (goto-char pmax))))
                (setq n (1+ n)))
              (min pmax (max ws (point))))))))))

(defun omnidiff-linkmap-measure-pane-geom
    (buf win starts line-count fold-unchanged bridge-top fold-at-fn)
  "Measure visible pixel geometry plist for BUF/WIN relative to BRIDGE-TOP."
  (when (and (buffer-live-p buf) (window-live-p win) starts (> (length starts) 0))
    (with-current-buffer buf
      (save-restriction
        (widen)
        (let* ((pmax (point-max))
               (slen (length starts))
               (hh (or (window-header-line-height win) 0))
               (y-off (- (nth 1 (window-body-pixel-edges win)) bridge-top hh))
               (wh (max 1 (window-body-height win t)))
               (ws (omnidiff-linkmap--clamp (window-start win) (point-min) pmax))
               (wlh (ignore-errors (window-line-height 0 win)))
               (lh (max 1 (or (when (and (consp wlh) (integerp (car wlh)) (> (car wlh) 0))
                                (car wlh))
                              (frame-char-height (window-frame win))
                              16)))
               (safe (<= (aref starts (1- slen)) pmax))
               (max-l (max (window-body-height win) (ceiling wh lh)))
               (we (omnidiff-linkmap--clamp
                    (omnidiff-linkmap-effective-window-end
                     win ws pmax max-l starts safe fold-unchanged fold-at-fn)
                    ws pmax))
               (trow (if safe
                         (omnidiff-linkmap-find-row starts ws)
                       (max 0 (1- (line-number-at-pos ws t)))))
               (bpos (if (> we ws) (1- we) ws))
               (brow (if safe
                         (omnidiff-linkmap-find-row starts bpos)
                       (max trow (1- (line-number-at-pos bpos t)))))
               (vws (unless noninteractive (pos-visible-in-window-p ws win t)))
               (ty (if (consp vws)
                       (omnidiff-linkmap--vis-y vws 'top lh)
                     (- hh (or (window-vscroll win t) 0))))
               (br (min (max 0 (1- line-count)) brow))
               (bvis (unless noninteractive
                       (pos-visible-in-window-p
                        (if (and safe (< br slen)) (aref starts br) bpos) win t)))
               (by (if (consp bvis)
                       (omnidiff-linkmap--vis-y bvis 'bot lh)
                     (+ hh wh))))
          (list :buf buf :win win :starts starts :starts-len slen :safe-starts safe
                :num-lines line-count :pmax pmax :y-off y-off :win-h wh :ws ws :we we
                :top-row trow :bot-row brow :top-y ty :bot-y-end by :line-h lh))))))

(defun omnidiff-dual--link-row-y (geom row edge)
  "Project 0-based ROW on EDGE (`top' or `bot') to pixel Y using GEOM."
  (let* ((n (plist-get geom :num-lines))
         (yo (plist-get geom :y-off))
         (tr (plist-get geom :top-row))
         (br (plist-get geom :bot-row))
         (ty (plist-get geom :top-y))
         (by (plist-get geom :bot-y-end))
         (lh (plist-get geom :line-h))
         (win (plist-get geom :win))
         (st (plist-get geom :starts))
         (slen (plist-get geom :starts-len))
         (safe (plist-get geom :safe-starts))
         (pmax (plist-get geom :pmax))
         (ws (plist-get geom :ws)))
    (cl-flet ((edge-y (base) (if (eq edge 'bot) (+ base lh) base)))
      (cond
       ((<= n 0) yo)
       ((< row tr) (edge-y (+ yo (- ty (* (min 250 (- tr row)) lh)))))
       ((> row br) (edge-y (+ yo (+ by (* (min 250 (- row (1+ br))) lh)))))
       (t
        (let* ((r (omnidiff-linkmap--clamp row 0 (1- n)))
               (pos (if (and safe (< r slen)) (aref st r) (min pmax ws)))
               (vis (unless noninteractive (pos-visible-in-window-p pos win t))))
          (if (null vis)
              (edge-y (+ yo (cond
                             ((< pos ws) (- ty (* (min 250 (max 1 (- tr r))) lh)))
                             (noninteractive (+ ty (* (max 0 (- r tr)) lh)))
                             (t (+ by (* (min 250 (max 0 (- r br))) lh))))))
            (let ((rtop (+ yo (omnidiff-linkmap--vis-y vis 'top lh))))
              (if (eq edge 'top)
                  rtop
                (let ((nv (when (and (< (1+ r) n) safe (< (1+ r) slen))
                            (pos-visible-in-window-p (aref st (1+ r)) win t))))
                  (if (consp nv)
                      (+ yo (omnidiff-linkmap--vis-y nv 'top lh))
                    (let* ((ep (if (and safe (< (1+ r) slen))
                                   (max pos (1- (aref st (1+ r))))
                                 pmax))
                           (ev (when (> ep pos) (pos-visible-in-window-p ep win t))))
                      (cond ((consp ev) (+ yo (omnidiff-linkmap--vis-y ev 'bot lh)))
                            ((>= (length vis) 5) (+ yo (omnidiff-linkmap--vis-y vis 'bot lh)))
                            (t (+ rtop lh)))))))))))))))

(defun omnidiff-linkmap--fold-banner-y (geom r0 r1 beg end)
  "Return `(Y0 . Y1)' pixel span for fold banner R0..R1 (BEG..END) in GEOM."
  (let ((win (plist-get geom :win))
        (yo (plist-get geom :y-off))
        (lh (plist-get geom :line-h))
        (tr (plist-get geom :top-row))
        (br (plist-get geom :bot-row)))
    (if (display-graphic-p)
        (let ((vbeg (pos-visible-in-window-p beg win t))
              (vend (pos-visible-in-window-p end win t)))
          (when (or (consp vbeg) (consp vend))
            (let* ((y0 (+ yo (omnidiff-linkmap--vis-y (or (and (consp vbeg) vbeg) vend) 'top lh)))
                   (y1 (max (+ y0 1.0)
                            (+ yo (omnidiff-linkmap--vis-y
                                   (or (and (consp vend) vend) vbeg) 'bot lh)))))
              (cons y0 y1))))
      (when (and (<= tr (1- r1)) (>= br r0))
        (let ((y0 (omnidiff-dual--link-row-y geom r0 'top)))
          (cons y0 (+ y0 lh)))))))

(defun omnidiff-linkmap--curve-weight (x)
  "Return the vertical weight at normalized horizontal coordinate X.
Both SVG control points lie at half width.  Invert the monotone
cubic x(t) before evaluating y(t), including on short portal arcs."
  (cond ((<= x 0) 0.0)
        ((>= x 1) 1.0)
        (t (let ((u (float x)))
             (dotimes (_ 4)
               (setq u (- u (/ (- (* u (+ 1.5 (* u (- u 1.5)))) x)
                               (+ 1.5 (* 3 u (1- u)))))))
             (* u u (- 3.0 (* 2.0 u)))))))

(defun omnidiff-linkmap--curve-distance (x y x0 x1 y0 y1 vertical)
  "Handle steep curves where a single rounded X pixel spans many Y pixels.
Measure along the nearer axis.  For horizontal distance invert the
Bezier's smoothstep y(t), then evaluate x(t)."
  (if (or (zerop vertical) (= y0 y1) (< y (min y0 y1)) (> y (max y0 y1)))
      vertical
    (let* ((v (/ (float (- y y0)) (- y1 y0)))
           (u (- 0.5 (sin (/ (asin (- 1.0 (* 2.0 v))) 3.0))))
           (at-y (+ x0 (* (- x1 x0) u (+ 1.5 (* u (- u 1.5)))))))
      (min vertical (abs (- x at-y))))))

(defun omnidiff-dual--portal-y (ports right-p up-p height)
  "Allocate an arrow slot from PORTS for one edge of a HEIGHT pixel map.
Keep the two directions in separate halves.  Return nil when full."
  (let* ((edge (cons right-p up-p))
         (slot (gethash edge ports 0))
         (inset (+ 8.0 (* 15.0 slot))))
    (when (<= inset (* 0.5 height))
      (puthash edge (1+ slot) ports)
      (if up-p inset (- height inset)))))

(defun omnidiff-linkmap-hit-test (hitboxes width x y)
  "Return best stop index matching click (X, Y) in HITBOXES over WIDTH."
  (when hitboxes
    (let ((fw (float (max 1 width)))
          best-si best-edist best-dist best-span)
      (dolist (hb hitboxes best-si)
        (pcase-let* ((`(,y-l0 ,y-l1 ,y-r0 ,y-r1 ,si . ,xb) hb)
                     (has-x (and (consp xb) (numberp (car xb)) (numberp (cadr xb))))
                     (x0 (and has-x (float (car xb))))
                     (x1 (and has-x (float (cadr xb)))))
          (when (and (integerp si)
                     (or (not has-x) (and (>= x (- x0 4.0)) (<= x (+ x1 4.0)))))
            (let* ((u (if has-x
                          (omnidiff-linkmap--clamp
                           (/ (- (float x) x0) (max 1.0 (- x1 x0))) 0.0 1.0)
                        (omnidiff-linkmap--clamp (/ (float x) fw) 0.0 1.0)))
                   (t0 (omnidiff-linkmap--curve-weight u))
                   (yt (+ (* (- 1.0 t0) y-l0) (* t0 y-r0)))
                   (yb (+ (* (- 1.0 t0) y-l1) (* t0 y-r1)))
                   (lo (min yt yb))
                   (hi (max yt yb))
                   (yed (cond ((< y lo) (- lo y)) ((> y hi) (- y hi)) (t 0.0)))
                   (cdist (omnidiff-linkmap--curve-distance
                           x y (or x0 0.0) (or x1 fw)
                           (if (< y lo) y-l0 y-l1)
                           (if (< y lo) y-r0 y-r1)
                           yed))
                   (edist (if has-x (max cdist (- x0 x) (- x x1)) cdist)))
              (when (<= edist 4.0)
                (let ((dist (abs (- y (* 0.5 (+ yt yb)))))
                      (span (abs (- yb yt))))
                  (when (or (null best-si)
                            (< edist best-edist)
                            (and (= edist best-edist)
                                 (or (< dist best-dist)
                                     (and (= dist best-dist) (< span best-span)))))
                    (setq best-si si best-edist edist
                          best-dist dist best-span span)))))))))))

(defun omnidiff-linkmap--range-rows (rng num-lines)
  "Return `(START-ROW . END-ROW-EXCL)' clamped to NUM-LINES for RNG, or nil."
  (when (and rng (> num-lines 0))
    (when-let* ((lr (omnidiff-engine-range-last-row rng num-lines)))
      (cons (omnidiff-linkmap--clamp (omnidiff-json-range-start-row rng) 0 lr)
            (1+ lr)))))

(defun omnidiff-linkmap--partial-move-p (line rng row min-move-bytes &optional tiny-only)
  "Return non-nil when single-line move RNG on ROW/LINE should be suppressed."
  (when line
    (let* ((full (omnidiff-engine-nonws-byte-count line))
           (sp (omnidiff-engine-range-row-char-span rng row line t))
           (mv (if sp (omnidiff-engine-nonws-byte-count line (car sp) (cdr sp)) 0)))
      (and (> full 0)
           (< mv full)
           (or (not tiny-only) (< mv min-move-bytes))))))

(defun omnidiff-linkmap--unpaired-span (alignment side sp sn dn)
  "Project unpaired row interval SP on SIDE (length SN) into opposite DN rows."
  (let (lo hi)
    (cl-loop for r from (car sp) below (cdr sp)
             for m = (omnidiff-engine-alignment-direct-anchor alignment side r)
             when (and m (>= m 0) (< m dn))
             do (setq lo (if lo (min lo m) m)
                      hi (if hi (max hi m) m)))
    (if lo
        (cons lo (1+ hi))
      (let ((slit
             (if (<= dn 0)
                 0
               (let ((bp (eq side 'before)))
                 (pcase-let* ((`(,pr . ,nx)
                               (omnidiff-engine-alignment-surrounding-anchors
                                alignment side (car sp) (max (car sp) (1- (cdr sp)))))
                              (d0 (if pr (1+ (if bp (cdr pr) (car pr))) 0))
                              (d1 (if nx (if bp (cdr nx) (car nx)) dn)))
                   (if (>= d0 d1)
                       (omnidiff-linkmap--clamp d0 0 dn)
                     (let ((s0 (if pr (1+ (if bp (car pr) (cdr pr))) 0))
                           (s1 (if nx (if bp (car nx) (cdr nx)) sn)))
                       (omnidiff-linkmap--clamp
                        (+ d0 (round (* (float (max 0 (- (car sp) s0))) (- d1 d0))
                                     (max 1 (- s1 s0))))
                        d0 d1))))))))
        (cons slit slit)))))

(defun omnidiff-linkmap--stop-to-block
    (stop alignment nb na b-line-fn a-line-fn min-move-bytes)
  "Convert one `omnidiff-change-stop' STOP to an `omnidiff-dual--link-block'."
  (let* ((op (omnidiff-change-stop-operation stop))
         (side (omnidiff-change-stop-side stop))
         (rng (omnidiff-change-stop-range stop))
         (cp (omnidiff-change-stop-counterpart-range stop))
         (other (if (eq side 'before) 'after 'before))
         (paired (and cp (omnidiff-engine-range-last-row cp)
                      (eq (omnidiff-change-stop-counterpart-side stop) other)))
         bsp asp btp atp)
    (cond
     (paired
      (setq bsp (omnidiff-linkmap--range-rows (if (eq side 'before) rng cp) nb)
            asp (omnidiff-linkmap--range-rows (if (eq side 'after) rng cp) na)
            btp t atp t))
     ((and (eq op 'move) cp)
      (when-let* ((r (omnidiff-linkmap-move-anchor cp (if (eq side 'before) na nb))))
        (if (eq side 'before)
            (setq bsp (omnidiff-linkmap--range-rows rng nb) btp t asp (cons r r))
          (setq asp (omnidiff-linkmap--range-rows rng na) atp t bsp (cons r r)))))
     ((eq side 'after)
      (when-let* ((as (omnidiff-linkmap--range-rows rng na)))
        (setq asp as bsp (omnidiff-linkmap--unpaired-span alignment 'after as na nb)
              btp nil atp t)))
     (t
      (when-let* ((bs (omnidiff-linkmap--range-rows rng nb)))
        (setq bsp bs asp (omnidiff-linkmap--unpaired-span alignment 'before bs nb na)
              btp t atp nil))))
    (when (and bsp asp (or (< (car bsp) (cdr bsp)) (< (car asp) (cdr asp))))
      (unless (and (eq op 'move)
                   (= (- (cdr bsp) (car bsp)) 1)
                   (= (- (cdr asp) (car asp)) 1)
                   (let* ((same-row (eql (omnidiff-engine-alignment-direct-anchor
                                          alignment 'before (car bsp))
                                         (car asp)))
                          (tiny (not same-row)))
                     (if paired
                         (and (omnidiff-linkmap--partial-move-p
                               (funcall b-line-fn (car bsp))
                               (if (eq side 'before) rng cp) (car bsp) min-move-bytes tiny)
                              (omnidiff-linkmap--partial-move-p
                               (funcall a-line-fn (car asp))
                               (if (eq side 'after) rng cp) (car asp) min-move-bytes tiny))
                       (omnidiff-linkmap--partial-move-p
                        (funcall (if (eq side 'before) b-line-fn a-line-fn)
                                 (if (eq side 'before) (car bsp) (car asp)))
                        rng (if (eq side 'before) (car bsp) (car asp))
                        min-move-bytes tiny))))
        (let ((idx (omnidiff-change-stop-index stop)))
          (make-omnidiff-dual--link-block
           :op op :b0 (car bsp) :b1 (cdr bsp) :a0 (car asp) :a1 (cdr asp)
           :stop-index idx
           :stops (list (list idx (car bsp) (cdr bsp) (car asp) (cdr asp)))
           :b-touched-p btp :a-touched-p atp))))))

(defun omnidiff-linkmap--block-less-p (x y)
  "Return non-nil when link block X sorts before Y by `(b0 a0 b1 a1)'."
  (cond ((/= (omnidiff-dual--link-block-b0 x) (omnidiff-dual--link-block-b0 y))
         (< (omnidiff-dual--link-block-b0 x) (omnidiff-dual--link-block-b0 y)))
        ((/= (omnidiff-dual--link-block-a0 x) (omnidiff-dual--link-block-a0 y))
         (< (omnidiff-dual--link-block-a0 x) (omnidiff-dual--link-block-a0 y)))
        ((/= (omnidiff-dual--link-block-b1 x) (omnidiff-dual--link-block-b1 y))
         (< (omnidiff-dual--link-block-b1 x) (omnidiff-dual--link-block-b1 y)))
        (t (< (omnidiff-dual--link-block-a1 x) (omnidiff-dual--link-block-a1 y)))))

(defun omnidiff-linkmap--pick-bound (prev-v cur-v prev-has cur-has fn)
  "Combine block bounds PREV-V and CUR-V preferring non-empty intervals."
  (cond ((and prev-has cur-has) (funcall fn prev-v cur-v))
        (prev-has prev-v)
        (cur-has cur-v)
        (t (funcall fn prev-v cur-v))))

(defun omnidiff-linkmap--merge-edit-blocks (edits)
  "Sort and coalesce overlapping, adjacent, or complementary edit blocks."
  (let ((sorted (sort (nreverse edits) #'omnidiff-linkmap--block-less-p))
        merged)
    (dolist (cur sorted (nreverse merged))
      (let ((prev (car merged)))
        (if (null prev)
            (push cur merged)
          (let* ((pop (omnidiff-dual--link-block-op prev))
                 (pb0 (omnidiff-dual--link-block-b0 prev))
                 (pb1 (omnidiff-dual--link-block-b1 prev))
                 (pa0 (omnidiff-dual--link-block-a0 prev))
                 (pa1 (omnidiff-dual--link-block-a1 prev))
                 (cop (omnidiff-dual--link-block-op cur))
                 (cb0 (omnidiff-dual--link-block-b0 cur))
                 (cb1 (omnidiff-dual--link-block-b1 cur))
                 (ca0 (omnidiff-dual--link-block-a0 cur))
                 (ca1 (omnidiff-dual--link-block-a1 cur))
                 (phb (< pb0 pb1)) (chb (< cb0 cb1))
                 (pha (< pa0 pa1)) (cha (< ca0 ca1)))
            (if (or (and phb chb (< cb0 pb1) (< pb0 cb1))
                    (and pha cha (< ca0 pa1) (< pa0 ca1))
                    (and (eq pop cop) (eq phb chb) (eq pha cha)
                         (= pb1 cb0) (= pa1 ca0))
                    (and phb (not pha) (not chb) cha
                         (<= pb0 cb0) (<= cb0 pb1) (<= ca0 pa0) (<= pa0 ca1))
                    (and (not phb) pha chb (not cha)
                         (<= cb0 pb0) (<= pb0 cb1) (<= pa0 ca0) (<= ca0 pa1)))
                (setf (omnidiff-dual--link-block-op prev)
                      (if (eq pop cop) pop 'update)
                      (omnidiff-dual--link-block-b0 prev)
                      (omnidiff-linkmap--pick-bound pb0 cb0 phb chb #'min)
                      (omnidiff-dual--link-block-b1 prev)
                      (omnidiff-linkmap--pick-bound pb1 cb1 phb chb #'max)
                      (omnidiff-dual--link-block-a0 prev)
                      (omnidiff-linkmap--pick-bound pa0 ca0 pha cha #'min)
                      (omnidiff-dual--link-block-a1 prev)
                      (omnidiff-linkmap--pick-bound pa1 ca1 pha cha #'max)
                      (omnidiff-dual--link-block-stops prev)
                      (append (omnidiff-dual--link-block-stops prev)
                              (omnidiff-dual--link-block-stops cur))
                      (omnidiff-dual--link-block-b-touched-p prev)
                      (or (omnidiff-dual--link-block-b-touched-p prev)
                          (omnidiff-dual--link-block-b-touched-p cur))
                      (omnidiff-dual--link-block-a-touched-p prev)
                      (or (omnidiff-dual--link-block-a-touched-p prev)
                          (omnidiff-dual--link-block-a-touched-p cur)))
              (push cur merged))))))))

(defun omnidiff-linkmap--index-inline-hunks (hunks need n)
  "Map each row in NEED hash table to non-move ranges from HUNKS covering it."
  (let ((tbl (make-hash-table :test #'eql))
        nkeys)
    (when (and hunks (> (hash-table-count need) 0))
      (maphash (lambda (k _) (push k nkeys)) need)
      (dolist (h hunks)
        (unless (eq (omnidiff-json-hunk-operation h) 'move)
          (when-let* ((rng (omnidiff-json-hunk-range h))
                      (lr (omnidiff-engine-range-last-row rng n))
                      (sr (omnidiff-json-range-start-row rng)))
            (if (<= (- lr sr) (length nkeys))
                (cl-loop for r from sr to lr
                         when (gethash r need)
                         do (push rng (gethash r tbl)))
              (dolist (r nkeys)
                (when (and (<= sr r) (<= r lr))
                  (push rng (gethash r tbl)))))))))
    tbl))

(defun omnidiff-linkmap--row-inline-p (line-fn tbl row)
  "Return non-nil when ROW in TBL has an inline edit leaving >= 4 intact bytes."
  (when-let* ((rngs (gethash row tbl))
              (line (funcall line-fn row)))
    (let* ((tot (omnidiff-engine-nonws-byte-count line))
           (spans (sort (cl-loop for rng in rngs
                                 for sp = (omnidiff-engine-range-row-char-span rng row line t)
                                 when sp collect sp)
                        (lambda (x y) (< (car x) (car y)))))
           (chg 0)
           cur-s cur-e)
      (dolist (sp spans)
        (if (null cur-s)
            (setq cur-s (car sp) cur-e (cdr sp))
          (if (<= (car sp) cur-e)
              (setq cur-e (max cur-e (cdr sp)))
            (cl-incf chg (omnidiff-engine-nonws-byte-count line cur-s cur-e))
            (setq cur-s (car sp) cur-e (cdr sp)))))
      (when cur-s
        (cl-incf chg (omnidiff-engine-nonws-byte-count line cur-s cur-e)))
      (and (>= (- tot chg) 4) (< chg (* 0.70 tot))))))

(defun omnidiff-linkmap--mark-inline-blocks
    (merged before-hunks after-hunks nb na b-line-fn a-line-fn)
  "Annotate single-line MERGED blocks with `inline-p' where edits are partial."
  (let ((b-need (make-hash-table :test #'eql))
        (a-need (make-hash-table :test #'eql)))
    (dolist (blk merged)
      (let ((btp (omnidiff-dual--link-block-b-touched-p blk))
            (atp (omnidiff-dual--link-block-a-touched-p blk)))
        (when (and (or btp atp)
                   (= (- (omnidiff-dual--link-block-b1 blk)
                         (omnidiff-dual--link-block-b0 blk))
                      1)
                   (= (- (omnidiff-dual--link-block-a1 blk)
                         (omnidiff-dual--link-block-a0 blk))
                      1))
          (when btp (puthash (omnidiff-dual--link-block-b0 blk) t b-need))
          (when atp (puthash (omnidiff-dual--link-block-a0 blk) t a-need)))))
    (when (or (> (hash-table-count b-need) 0) (> (hash-table-count a-need) 0))
      (let ((btbl (omnidiff-linkmap--index-inline-hunks before-hunks b-need nb))
            (atbl (omnidiff-linkmap--index-inline-hunks after-hunks a-need na)))
        (dolist (blk merged)
          (let ((btp (omnidiff-dual--link-block-b-touched-p blk))
                (atp (omnidiff-dual--link-block-a-touched-p blk)))
            (when (and (or btp atp)
                       (= (- (omnidiff-dual--link-block-b1 blk)
                             (omnidiff-dual--link-block-b0 blk))
                          1)
                       (= (- (omnidiff-dual--link-block-a1 blk)
                             (omnidiff-dual--link-block-a0 blk))
                          1)
                       (or (not btp)
                           (omnidiff-linkmap--row-inline-p
                            b-line-fn btbl (omnidiff-dual--link-block-b0 blk)))
                       (or (not atp)
                           (omnidiff-linkmap--row-inline-p
                            a-line-fn atbl (omnidiff-dual--link-block-a0 blk))))
              (setf (omnidiff-dual--link-block-inline-p blk) t))))))))

(defun omnidiff-linkmap-build-blocks
    (stops alignment before-hunks after-hunks nb na b-line-fn a-line-fn min-move-bytes)
  "Build sorted, coalesced `omnidiff-dual--link-block' list from diff STOPS."
  (let (edits moves)
    (when (and stops alignment)
      (dolist (stop stops)
        (when-let* ((blk (omnidiff-linkmap--stop-to-block
                          stop alignment nb na b-line-fn a-line-fn min-move-bytes)))
          (if (eq (omnidiff-dual--link-block-op blk) 'move)
              (push blk moves)
            (push blk edits)))))
    (let ((merged (omnidiff-linkmap--merge-edit-blocks edits)))
      (omnidiff-linkmap--mark-inline-blocks
       merged before-hunks after-hunks nb na b-line-fn a-line-fn)
      (nconc merged (nreverse moves)))))

(defun omnidiff-linkmap--ensure-blocks-index (state)
  "Build or reuse indexed monotone vectors and stop map on link-map STATE."
  (let ((blocks (omnidiff-linkmap--state-blocks state))
        (cached (omnidiff-linkmap--state-blocks-index state)))
    (if (and cached (eq (plist-get cached :source) blocks))
        cached
      (let ((s2b (make-hash-table :test #'eql))
            edits moves)
        (dolist (blk blocks)
          (when-let* ((si (omnidiff-dual--link-block-stop-index blk)))
            (puthash si blk s2b))
          (dolist (sub (omnidiff-dual--link-block-stops blk))
            (when (integerp (car sub))
              (puthash (car sub) blk s2b)))
          (if (eq (omnidiff-dual--link-block-op blk) 'move)
              (push blk moves)
            (push blk edits)))
        (let* ((evec (vconcat (nreverse edits)))
               (en (length evec))
               (b0v (make-vector en 0))
               (bpmax (make-vector en 0))
               (a0v (make-vector en 0))
               (apmax (make-vector en 0))
               (mono t) (pb0 -1) (pa0 -1) (mb1 -1) (ma1 -1))
          (dotimes (i en)
            (let* ((blk (aref evec i))
                   (b0 (omnidiff-dual--link-block-b0 blk))
                   (b1 (omnidiff-dual--link-block-b1 blk))
                   (a0 (omnidiff-dual--link-block-a0 blk))
                   (a1 (omnidiff-dual--link-block-a1 blk)))
              (when (or (< b0 pb0) (< a0 pa0)) (setq mono nil))
              (setq pb0 b0 pa0 a0 mb1 (max mb1 b1) ma1 (max ma1 a1))
              (aset b0v i b0) (aset bpmax i mb1)
              (aset a0v i a0) (aset apmax i ma1)))
          (setf (omnidiff-linkmap--state-blocks-index state)
                (list :source blocks :edits evec :b0 b0v :b-pmax bpmax
                      :a0 a0v :a-pmax apmax :mono-p mono
                      :moves (nreverse moves) :stop-to-blk s2b)))))))

(defsubst omnidiff-linkmap--bezier-d (y-l y-r cx w)
  "Format horizontal cubic Bezier SVG path from (0, Y-L) to (W, Y-R)."
  (format "M 0 %.1f C %.1f %.1f %.1f %.1f %d %.1f" y-l cx y-l cx y-r w y-r))

(defsubst omnidiff-linkmap--stroke-path (d stroke sw sop)
  "Format stroked SVG `<path>' element with path D, STROKE, SW, SOP."
  (format "<path d=\"%s\" fill=\"none\" stroke=\"%s\" stroke-width=\"%s\" stroke-opacity=\"%s\"/>"
          d stroke sw sop))

(defun omnidiff-linkmap--render-inline-block (blk ap w cx strk bg-main y-lm y-rm)
  "Render SVG thread and endpoint dots for an inline-edit link block BLK."
  (let ((btp (omnidiff-dual--link-block-b-touched-p blk))
        (atp (omnidiff-dual--link-block-a-touched-p blk))
        (sw (if ap "2.1" "1.35"))
        (sop (if ap "1" "0.58"))
        (rx (max 3 (- w 3))))
    (if (and btp atp)
        (let ((dr (if ap "2.7" "2.1"))
              (dop (if ap "1" "0.78")))
          (concat
           (omnidiff-linkmap--stroke-path
            (omnidiff-linkmap--bezier-d y-lm y-rm cx w) strk sw sop)
           (format "<circle cx=\"3\" cy=\"%.1f\" r=\"%s\" fill=\"%s\" fill-opacity=\"%s\"/>"
                   y-lm dr strk dop)
           (format "<circle cx=\"%d\" cy=\"%.1f\" r=\"%s\" fill=\"%s\" fill-opacity=\"%s\"/>"
                   rx y-rm dr strk dop)))
      (cl-flet ((dot (cxp cyp touched)
                  (if touched
                      (format "<circle cx=\"%d\" cy=\"%.1f\" r=\"%s\" fill=\"%s\" fill-opacity=\"%s\"/>"
                              cxp cyp (if ap "2.7" "2.1") strk (if ap "1" "0.78"))
                    (format (concat "<circle cx=\"%d\" cy=\"%.1f\" r=\"%s\" fill=\"%s\" "
                                    "stroke=\"%s\" stroke-width=\"%s\" stroke-opacity=\"%s\"/>")
                            cxp cyp (if ap "2.3" "1.8") bg-main strk
                            (if ap "1.5" "1.2") (if ap "1" "0.75")))))
        (concat (omnidiff-linkmap--stroke-path
                 (omnidiff-linkmap--bezier-d y-lm y-rm cx w) strk sw sop)
                (dot 3 y-lm btp)
                (dot rx y-rm atp))))))

(defun omnidiff-linkmap--render-side-bracket (left-p touched r0 r1 y0s y1s w ap strk)
  "Render edge bracket or slit tick on one side of an edit ribbon."
  (let ((bw (if ap 3.0 2.2))
        (bop (if ap "1" "0.68"))
        (tk (if ap 5.0 4.0))
        (wk (if ap 6.0 5.0)))
    (cond
     ((and touched (< r0 r1))
      (let ((px (if left-p "0" (format "%.1f" (max 0.0 (- w bw)))))
            (tx (if left-p "0" (format "%.1f" (max 0.0 (- w tk)))))
            (bh (max 1.2 (- y1s y0s))))
        (concat
         (format "<rect x=\"%s\" y=\"%.1f\" width=\"%.1f\" height=\"%.1f\" fill=\"%s\" fill-opacity=\"%s\"/>"
                 px y0s bw bh strk bop)
         (format "<rect x=\"%s\" y=\"%.1f\" width=\"%.1f\" height=\"1.2\" fill=\"%s\" fill-opacity=\"%s\"/>"
                 tx y0s tk strk bop)
         (format "<rect x=\"%s\" y=\"%.1f\" width=\"%.1f\" height=\"1.2\" fill=\"%s\" fill-opacity=\"%s\"/>"
                 tx (max y0s (- y1s 1.2)) tk strk bop))))
     ((= r0 r1)
      (let ((wx (if left-p "0" (format "%.1f" (max 0.0 (- w wk))))))
        (format "<rect x=\"%s\" y=\"%.1f\" width=\"%.1f\" height=\"1.6\" fill=\"%s\" fill-opacity=\"%s\"/>"
                wx (- y0s 0.8) wk strk bop)))
     (t ""))))

(defun omnidiff-linkmap--render-substop-spotlight (sub w cx vivid sy-fn bg ag)
  "Render spotlight ribbon for active sub-stop SUB inside a merged block."
  (pcase-let* ((`(,_ ,sb0 ,sb1 ,sa0 ,sa1) sub)
               (`(,s-l0 . ,s-l1) (funcall sy-fn bg sb0 sb1))
               (`(,s-r0 . ,s-r1) (funcall sy-fn ag sa0 sa1))
               (s-l0s (+ s-l0 0.5))
               (s-l1s (if (> s-l1 s-l0) (max s-l0s (- s-l1 0.5)) s-l0s))
               (s-r0s (+ s-r0 0.5))
               (s-r1s (if (> s-r1 s-r0) (max s-r0s (- s-r1 0.5)) s-r0s))
               (std (omnidiff-linkmap--bezier-d s-l0s s-r0s cx w))
               (sfd (format "%s L %d %.1f C %.1f %.1f %.1f %.1f 0 %.1f Z"
                            std w s-r1s cx s-r1s cx s-l1s s-l1s)))
    (concat
     (format "<path d=\"%s\" fill=\"%s\" fill-opacity=\"0.26\"/>" sfd vivid)
     (omnidiff-linkmap--stroke-path std vivid "1.4" "0.95")
     (if (and (= s-l0s s-l1s) (= s-r0s s-r1s))
         ""
       (omnidiff-linkmap--stroke-path
        (omnidiff-linkmap--bezier-d s-l1s s-r1s cx w) vivid "1.4" "0.95")))))

(defun omnidiff-linkmap--render-edit-block
    (blk ap sub w cx colors bg-main y-l0 y-l1 y-r0 y-r1 sy-fn bg ag)
  "Render SVG markup string for edit link block BLK (active when AP)."
  (let* ((op (omnidiff-dual--link-block-op blk))
         (pair (omnidiff-linkmap--op-colors op colors))
         (vivid (omnidiff-linkmap--op-vivid op colors (cdr pair)))
         (strk (if ap vivid (cdr pair))))
    (if (omnidiff-dual--link-block-inline-p blk)
        (omnidiff-linkmap--render-inline-block
         blk ap w cx strk bg-main (* 0.5 (+ y-l0 y-l1)) (* 0.5 (+ y-r0 y-r1)))
      (let* ((y-l0s (+ y-l0 0.5))
             (y-l1s (if (> y-l1 y-l0) (max y-l0s (- y-l1 0.5)) y-l0s))
             (y-r0s (+ y-r0 0.5))
             (y-r1s (if (> y-r1 y-r0) (max y-r0s (- y-r1 0.5)) y-r0s))
             (fop (if ap "0.88" "0.34"))
             (sw (if ap "1.6" "1"))
             (sop (if ap "0.98" "0.50"))
             (td (omnidiff-linkmap--bezier-d y-l0s y-r0s cx w))
             (fd (format "%s L %d %.1f C %.1f %.1f %.1f %.1f 0 %.1f Z"
                         td w y-r1s cx y-r1s cx y-l1s y-l1s))
             (base (concat
                    (format "<path d=\"%s\" fill=\"%s\" fill-opacity=\"%s\"/>" fd (car pair) fop)
                    (omnidiff-linkmap--stroke-path td strk sw sop)
                    (if (and (= y-l0s y-l1s) (= y-r0s y-r1s))
                        ""
                      (omnidiff-linkmap--stroke-path
                       (omnidiff-linkmap--bezier-d y-l1s y-r1s cx w) strk sw sop))))
             (core (if (and ap (> (length (omnidiff-dual--link-block-stops blk)) 1))
                       (omnidiff-linkmap--render-substop-spotlight sub w cx vivid sy-fn bg ag)
                     ""))
             (b-brkt (omnidiff-linkmap--render-side-bracket
                      t (omnidiff-dual--link-block-b-touched-p blk)
                      (omnidiff-dual--link-block-b0 blk) (omnidiff-dual--link-block-b1 blk)
                      y-l0s y-l1s w ap strk))
             (a-brkt (omnidiff-linkmap--render-side-bracket
                      nil (omnidiff-dual--link-block-a-touched-p blk)
                      (omnidiff-dual--link-block-a0 blk) (omnidiff-dual--link-block-a1 blk)
                      y-r0s y-r1s w ap strk)))
        (concat base core b-brkt a-brkt)))))

(defun omnidiff-linkmap--make-span-y-fn (bg ag)
  "Return closure `(G R0 R1) -> (Y0 . Y1)' caching row Y values for BG and AG."
  (let* ((bt (plist-get bg :top-row))
         (bb (plist-get bg :bot-row))
         (at (plist-get ag :top-row))
         (ab (plist-get ag :bot-row))
         (rmin (max 0 (- (min bt at) 8)))
         (rmax (+ (max bb ab) 8))
         (span (1+ (max 0 (- rmax rmin))))
         (b-ty (when (<= span 512) (make-vector span nil)))
         (b-by (when (<= span 512) (make-vector span nil)))
         (a-ty (when (<= span 512) (make-vector span nil)))
         (a-by (when (<= span 512) (make-vector span nil))))
    (cl-labels ((ry (g row edge)
                  (let* ((vec (if (eq g bg)
                                  (if (eq edge 'top) b-ty b-by)
                                (if (eq edge 'top) a-ty a-by)))
                         (off (- row rmin)))
                    (if (and vec (>= off 0) (< off (length vec)))
                        (or (aref vec off)
                            (aset vec off (omnidiff-dual--link-row-y g row edge)))
                      (omnidiff-dual--link-row-y g row edge)))))
      (lambda (g r0 r1)
        (let ((n (plist-get g :num-lines)))
          (if (< r0 r1)
              (let* ((s0 (omnidiff-linkmap--clamp r0 0 (max 0 (1- n))))
                     (s1 (omnidiff-linkmap--clamp (1- r1) s0 (max 0 (1- n))))
                     (y0 (ry g s0 'top)))
                (cons y0 (max y0 (ry g s1 'bot))))
            (let ((y (cond ((<= n 0) (plist-get g :y-off))
                           ((< r0 n) (ry g r0 'top))
                           (t (ry g (1- n) 'bot)))))
              (cons y y))))))))

(defun omnidiff-linkmap--collect-pane-folds (geom tick-ok-p fold-unchanged h)
  "Collect visible `(R0 R1 Y0 Y1)' fold banners from pane geometry GEOM."
  (when (and fold-unchanged tick-ok-p)
    (let ((buf (plist-get geom :buf))
          (win (plist-get geom :win))
          (st (plist-get geom :starts))
          (slen (plist-get geom :starts-len))
          (safe (plist-get geom :safe-starts))
          (ws (plist-get geom :ws))
          (we (plist-get geom :we))
          res)
      (when (and (buffer-live-p buf) (window-live-p win) safe (> slen 0))
        (with-current-buffer buf
          (save-restriction
            (widen)
            (dolist (ov (overlays-in (max (point-min) (1- ws))
                                     (min (point-max) (1+ we))))
              (when (and (overlay-get ov 'omnidiff-dual-ov)
                         (eq (overlay-get ov 'omnidiff-dual-kind) 'fold))
                (let* ((beg (overlay-start ov))
                       (end (overlay-end ov))
                       (r0 (omnidiff-linkmap-find-row st beg))
                       (r1 (1+ (omnidiff-linkmap-find-row st end))))
                  (when-let* ((ys (omnidiff-linkmap--fold-banner-y geom r0 r1 beg end)))
                    (let ((y0 (car ys))
                          (y1 (cdr ys)))
                      (when (and (>= y1 -2.0) (<= y0 (+ h 2.0)))
                        (push (list r0 r1 y0 y1) res)))))))))
        (sort res (lambda (x y) (< (car x) (car y))))))))

(defun omnidiff-linkmap--fold-snap (folds r0 r1)
  "Snap row range [R0, R1) to center Y of an enclosing fold banner in FOLDS."
  (when (and folds (< r0 r1))
    (cl-loop for (fr0 fr1 fy0 fy1) in folds
             when (and (<= fr0 r0) (<= r1 fr1))
             return (let ((ym (* 0.5 (+ fy0 fy1)))) (cons ym ym)))))

(defun omnidiff-linkmap--render-fold-bridges (bfolds afolds alignment w cx colors)
  "Render dashed fold-continuity bridges pairing BFOLDS with AFOLDS."
  (if (not (and bfolds afolds))
      ""
    (let ((used (make-hash-table :test #'eq))
          (fbg (or (plist-get colors :bg-chrome) "#262636"))
          (fbrd (or (plist-get colors :border) "#4d4e5b"))
          (fdot (or (plist-get colors :fg-dim) "#8c959f"))
          parts)
      (dolist (bf bfolds)
        (pcase-let* ((`(,br0 ,br1 ,by0 ,by1) bf)
                     (m0 (if alignment (omnidiff-engine-map-row alignment 'before br0) br0))
                     (m1 (if alignment
                             (omnidiff-engine-map-row alignment 'before (max br0 (1- br1)))
                           (max br0 (1- br1))))
                     (lo (min m0 m1))
                     (hi (max m0 m1))
                     (af (cl-find-if
                          (lambda (f)
                            (and (not (gethash f used))
                                 (<= lo (1- (nth 1 f)))
                                 (<= (nth 0 f) hi)))
                          afolds)))
          (when af
            (puthash af t used)
            (pcase-let* ((`(,_ ,_ ,ay0 ,ay1) af)
                         (y-l0s (+ by0 0.5))
                         (y-l1s (max y-l0s (- by1 0.5)))
                         (y-r0s (+ ay0 0.5))
                         (y-r1s (max y-r0s (- ay1 0.5)))
                         (y-lm (* 0.5 (+ y-l0s y-l1s)))
                         (y-rm (* 0.5 (+ y-r0s y-r1s)))
                         (td (omnidiff-linkmap--bezier-d y-l0s y-r0s cx w))
                         (bd (omnidiff-linkmap--bezier-d y-l1s y-r1s cx w))
                         (fd (format "%s L %d %.1f C %.1f %.1f %.1f %.1f 0 %.1f Z"
                                     td w y-r1s cx y-r1s cx y-l1s y-l1s))
                         (dots (cl-loop for dx in '(-6.0 0.0 6.0)
                                        for x = (+ cx dx)
                                        for u = (omnidiff-linkmap--clamp
                                                 (/ x (float (max 1 w))) 0.0 1.0)
                                        for t0 = (omnidiff-linkmap--curve-weight u)
                                        for ym = (+ (* (- 1.0 t0) y-lm) (* t0 y-rm))
                                        concat (format
                                                "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"1.1\" fill=\"%s\"/>"
                                                x ym fdot))))
              (push (concat
                     (format "<path d=\"%s\" fill=\"%s\" fill-opacity=\"0.72\"/>" fd fbg)
                     (format (concat "<path d=\"%s\" fill=\"none\" stroke=\"%s\" "
                                     "stroke-width=\"1\" stroke-dasharray=\"2 2\" stroke-opacity=\"0.65\"/>")
                             td fbrd)
                     (format (concat "<path d=\"%s\" fill=\"none\" stroke=\"%s\" "
                                     "stroke-width=\"1\" stroke-dasharray=\"2 2\" stroke-opacity=\"0.65\"/>")
                             bd fbrd)
                     dots)
                    parts)))))
      (apply #'concat (nreverse parts)))))

(defun omnidiff-linkmap--render-move-onscreen
    (blk m-lit strk sw sop w cx y-l0 y-l1 y-r0 y-r1 y-lm y-rm)
  "Return `(SVG . HITBOXES)' for move BLK with both ends visible on screen."
  (let* ((idx (omnidiff-dual--link-block-stop-index blk))
         (y-l0s (+ y-l0 0.5))
         (y-l1s (if (> y-l1 y-l0) (max y-l0s (- y-l1 0.5)) y-l0s))
         (y-r0s (+ y-r0 0.5))
         (y-r1s (if (> y-r1 y-r0) (max y-r0s (- y-r1 0.5)) y-r0s))
         (halo (if (and m-lit (or (> y-l1s y-l0s) (> y-r1s y-r0s)))
                   (let ((td (omnidiff-linkmap--bezier-d y-l0s y-r0s cx w)))
                     (format (concat "<path d=\"%s L %d %.1f C %.1f %.1f %.1f %.1f 0 %.1f Z\" "
                                     "fill=\"%s\" fill-opacity=\"0.16\"/>")
                             td w y-r1s cx y-r1s cx y-l1s y-l1s strk))
                 ""))
         (arc (format (concat "<path d=\"%s\" fill=\"none\" stroke=\"%s\" "
                              "stroke-width=\"%s\" stroke-dasharray=\"4 3\" stroke-opacity=\"%s\"/>")
                      (omnidiff-linkmap--bezier-d y-lm y-rm cx w) strk sw sop))
         (tx1 (max 0.0 (- w 1.5)))
         (tx0 (max 0.0 (- w 6.5)))
         (chev (format "<polygon points=\"%.1f,%.1f %.1f,%.1f %.1f,%.1f\" fill=\"%s\" fill-opacity=\"%s\"/>"
                       tx1 y-rm tx0 (- y-rm 3.0) tx0 (+ y-rm 3.0)
                       strk (if m-lit "0.92" "0.45"))))
    (cons (concat halo arc chev)
          (when (integerp idx) (list (list y-lm y-lm y-rm y-rm idx))))))

(defun omnidiff-linkmap--render-move-portal
    (blk m-lit strk sw sop w h ports l-on y-lm y-rm)
  "Return `(SVG . HITBOXES)' for move BLK with one off-screen portal end."
  (let ((up-p (< (if l-on y-rm y-lm) 0.0))
        (idx (omnidiff-dual--link-block-stop-index blk)))
    (when-let* ((yp (omnidiff-dual--portal-y ports l-on up-p h)))
      (let* ((xp (if l-on (max 0.0 (- w 7.0)) (min (float w) 7.0)))
             (cxp (if l-on (* 0.5 xp) (* 0.5 (+ xp w))))
             (cd (if l-on
                     (format "M 0 %.1f C %.1f %.1f %.1f %.1f %.1f %.1f"
                             y-lm cxp y-lm cxp yp xp yp)
                   (format "M %.1f %.1f C %.1f %.1f %.1f %.1f %d %.1f"
                           xp yp cxp yp cxp y-rm w y-rm)))
             (arc (format (concat "<path d=\"%s\" fill=\"none\" stroke=\"%s\" "
                                  "stroke-width=\"%s\" stroke-dasharray=\"4 3\" stroke-opacity=\"%s\"/>")
                          cd strk sw sop))
             (pts (if up-p
                      (format "%.1f,%.1f %.1f,%.1f %.1f,%.1f"
                              xp (- yp 4.0) (- xp 4.0) (+ yp 3.0) (+ xp 4.0) (+ yp 3.0))
                    (format "%.1f,%.1f %.1f,%.1f %.1f,%.1f"
                            xp (+ yp 4.0) (- xp 4.0) (- yp 3.0) (+ xp 4.0) (- yp 3.0))))
             (badge (format "<polygon points=\"%s\" fill=\"%s\" fill-opacity=\"%s\"/>"
                            pts strk (if m-lit "0.95" "0.60")))
             (lbl (if (and m-lit (>= w 40))
                      (let* ((row (if l-on
                                      (omnidiff-dual--link-block-a0 blk)
                                    (omnidiff-dual--link-block-b0 blk)))
                             (txt (format "%sL%d" (if up-p "↑" "↓") (1+ row)))
                             (tx (if l-on (- xp 6.0) (+ xp 6.0)))
                             (anc (if l-on "end" "start")))
                        (format (concat "<text x=\"%.1f\" y=\"%.1f\" text-anchor=\"%s\" "
                                        "font-size=\"9\" font-family=\"sans-serif\" "
                                        "fill=\"%s\" fill-opacity=\"0.95\">%s</text>")
                                tx (+ yp 3.0) anc strk txt))
                    ""))
             (hb (when (integerp idx)
                   (list (if l-on
                             (list y-lm y-lm (- yp 5.0) (+ yp 5.0) idx 0.0 xp)
                           (list (- yp 5.0) (+ yp 5.0) y-rm y-rm idx xp (float w)))
                         (list (- yp 6.0) (+ yp 6.0) (- yp 6.0) (+ yp 6.0) idx
                               (max 0.0 (- xp 6.0)) (min (float w) (+ xp 6.0)))))))
        (cons (concat arc badge lbl) hb)))))

(defun omnidiff-linkmap--render-moves
    (bix stop-index bfolds afolds bg ag sy-fn w h cx colors)
  "Render visible move arcs and portals, returning `(ML AML HAS-MOVES)'."
  (let* ((moves (plist-get bix :moves))
         (s2b (plist-get bix :stop-to-blk))
         (bt (plist-get bg :top-row))
         (bb (plist-get bg :bot-row))
         (at (plist-get ag :top-row))
         (ab (plist-get ag :bot-row))
         (ports (make-hash-table :test #'equal))
         (pair (omnidiff-linkmap--op-colors 'move colors))
         (vivid (omnidiff-linkmap--op-vivid 'move colors (cdr pair)))
         (focus (and stop-index (gethash stop-index s2b)))
         (mseq (if (and focus (eq (omnidiff-dual--link-block-op focus) 'move))
                   (cons focus (remq focus moves))
                 moves))
         ml aml has-moves)
    (dolist (blk mseq (list (nreverse ml) (nreverse aml) has-moves))
      (let* ((b0 (omnidiff-dual--link-block-b0 blk))
             (b1 (omnidiff-dual--link-block-b1 blk))
             (a0 (omnidiff-dual--link-block-a0 blk))
             (a1 (omnidiff-dual--link-block-a1 blk))
             (b-snap (omnidiff-linkmap--fold-snap bfolds b0 b1))
             (a-snap (omnidiff-linkmap--fold-snap afolds a0 a1)))
        (when (or b-snap a-snap
                  (not (or (and (< b1 bt) (< a1 at))
                           (and (> b0 (1+ bb)) (> a0 (1+ ab))))))
          (pcase-let* ((`(,y-l0 . ,y-l1) (or b-snap (funcall sy-fn bg b0 b1)))
                       (`(,y-r0 . ,y-r1) (or a-snap (funcall sy-fn ag a0 a1)))
                       (l-on (and (>= y-l1 -2.0) (<= y-l0 (+ h 2.0))))
                       (r-on (and (>= y-r1 -2.0) (<= y-r0 (+ h 2.0))))
                       (y-lm (if l-on
                                 (omnidiff-linkmap--clamp
                                  (* 0.5 (+ (max 0.0 y-l0) (min (float h) y-l1)))
                                  0.0 (float h))
                               (* 0.5 (+ y-l0 y-l1))))
                       (y-rm (if r-on
                                 (omnidiff-linkmap--clamp
                                  (* 0.5 (+ (max 0.0 y-r0) (min (float h) y-r1)))
                                  0.0 (float h))
                               (* 0.5 (+ y-r0 y-r1)))))
            (when (or l-on r-on)
              (setq has-moves t)
              (let* ((m-lit (omnidiff-dual--link-block-active-substop blk stop-index))
                     (strk (if m-lit vivid (cdr pair)))
                     (sw (if m-lit "1.8" "1.1"))
                     (sop (if m-lit "0.92" "0.28"))
                     (entry (if (and l-on r-on)
                                (omnidiff-linkmap--render-move-onscreen
                                 blk m-lit strk sw sop w cx y-l0 y-l1 y-r0 y-r1 y-lm y-rm)
                              (omnidiff-linkmap--render-move-portal
                               blk m-lit strk sw sop w h ports l-on y-lm y-rm))))
                (when entry
                  (if m-lit (push entry aml) (push entry ml)))))))))))

(defun omnidiff-linkmap--edit-block-hitboxes (blk y-l0 y-l1 y-r0 y-r1 sy-fn bg ag)
  "Compute hitbox list for edit block BLK spanning Y-L0..Y-L1 and Y-R0..Y-R1."
  (let ((bstops (omnidiff-dual--link-block-stops blk))
        (inl (omnidiff-dual--link-block-inline-p blk))
        (idx (omnidiff-dual--link-block-stop-index blk)))
    (if (> (length bstops) 1)
        (cl-loop for (sidx sb0 sb1 sa0 sa1) in bstops
                 when (integerp sidx)
                 collect
                 (pcase-let* ((`(,s-l0 . ,s-l1) (funcall sy-fn bg sb0 sb1))
                              (`(,s-r0 . ,s-r1) (funcall sy-fn ag sa0 sa1)))
                   (if inl
                       (list (* 0.5 (+ s-l0 s-l1)) (* 0.5 (+ s-l0 s-l1))
                             (* 0.5 (+ s-r0 s-r1)) (* 0.5 (+ s-r0 s-r1)) sidx)
                     (let* ((s-l0s (+ s-l0 0.5))
                            (s-l1s (if (> s-l1 s-l0) (max s-l0s (- s-l1 0.5)) s-l0s))
                            (s-r0s (+ s-r0 0.5))
                            (s-r1s (if (> s-r1 s-r0) (max s-r0s (- s-r1 0.5)) s-r0s)))
                       (list s-l0s s-l1s s-r0s s-r1s sidx)))))
      (when (integerp idx)
        (if inl
            (let ((y-lm (* 0.5 (+ y-l0 y-l1)))
                  (y-rm (* 0.5 (+ y-r0 y-r1))))
              (list (list y-lm y-lm y-rm y-rm idx)))
          (let* ((y-l0s (+ y-l0 0.5))
                 (y-l1s (if (> y-l1 y-l0) (max y-l0s (- y-l1 0.5)) y-l0s))
                 (y-r0s (+ y-r0 0.5))
                 (y-r1s (if (> y-r1 y-r0) (max y-r0s (- y-r1 0.5)) y-r0s)))
            (list (list y-l0s y-l1s y-r0s y-r1s idx))))))))

(defun omnidiff-linkmap--render-edits-slice
    (bix stop-index bg ag sy-fn w h cx colors bg-main)
  "Render visible edit blocks using O(log E + V) binary search when monotone."
  (let* ((evec (plist-get bix :edits))
         (en (length evec))
         (bt (plist-get bg :top-row))
         (bb (plist-get bg :bot-row))
         (at (plist-get ag :top-row))
         (ab (plist-get ag :bot-row))
         (lo 0)
         (hi en)
         (e-by-stop (make-hash-table :test #'eql))
         (vi 0)
         e-blks-l e-inact-l e-hbs-l e-ys-l al)
    (when (and (> en 0) (plist-get bix :mono-p))
      (setq lo (min (omnidiff-engine-bsearch-lower (plist-get bix :b-pmax) bt)
                    (omnidiff-engine-bsearch-lower (plist-get bix :a-pmax) at))
            hi (max (omnidiff-engine-bsearch-upper (plist-get bix :b0) (1+ bb))
                    (omnidiff-engine-bsearch-upper (plist-get bix :a0) (1+ ab)))))
    (cl-loop for i from lo below hi
             for blk = (aref evec i)
             for b0 = (omnidiff-dual--link-block-b0 blk)
             for b1 = (omnidiff-dual--link-block-b1 blk)
             for a0 = (omnidiff-dual--link-block-a0 blk)
             for a1 = (omnidiff-dual--link-block-a1 blk)
             unless (or (and (< b1 bt) (not (and (= b0 b1) (= b0 bt)))
                             (< a1 at) (not (and (= a0 a1) (= a0 at))))
                        (and (> b0 (1+ bb)) (> a0 (1+ ab))))
             do
             (pcase-let* ((`(,y-l0 . ,y-l1) (funcall sy-fn bg b0 b1))
                          (`(,y-r0 . ,y-r1) (funcall sy-fn ag a0 a1)))
               (unless (or (< (max y-l1 y-r1) -2)
                           (> (min y-l0 y-r0) (+ h 2))
                           (and (or (< y-l1 -2) (> y-l0 (+ h 2)))
                                (or (< y-r1 -2) (> y-r0 (+ h 2)))))
                 (let* ((sub (omnidiff-dual--link-block-active-substop blk stop-index))
                        (ap (and sub t))
                        (hbs (omnidiff-linkmap--edit-block-hitboxes
                              blk y-l0 y-l1 y-r0 y-r1 sy-fn bg ag))
                        (svg-s (omnidiff-linkmap--render-edit-block
                                blk ap sub w cx colors bg-main
                                y-l0 y-l1 y-r0 y-r1 sy-fn bg ag))
                        (idx (omnidiff-dual--link-block-stop-index blk)))
                   (when (integerp idx) (puthash idx vi e-by-stop))
                   (dolist (s (omnidiff-dual--link-block-stops blk))
                     (when (integerp (car s)) (puthash (car s) vi e-by-stop)))
                   (push blk e-blks-l)
                   (push (if ap nil svg-s) e-inact-l)
                   (push hbs e-hbs-l)
                   (push (list y-l0 y-l1 y-r0 y-r1) e-ys-l)
                   (when ap (push (cons svg-s hbs) al))
                   (setq vi (1+ vi))))))
    (list :e-blks (vconcat (nreverse e-blks-l))
          :e-inact (vconcat (nreverse e-inact-l))
          :e-hbs (vconcat (nreverse e-hbs-l))
          :e-ys (vconcat (nreverse e-ys-l))
          :e-by-stop e-by-stop
          :al-ord (nreverse al))))

(defun omnidiff-linkmap--install-bridge-svg
    (bridge-buf bridge-win w h bg-main body keymap)
  "Wrap BODY into an SVG document and display it inside BRIDGE-BUF/BRIDGE-WIN."
  (let* ((svg (format (concat "<svg xmlns=\"http://www.w3.org/2000/svg\" "
                              "width=\"%d\" height=\"%d\" viewBox=\"0 0 %d %d\">"
                              "<rect x=\"0\" y=\"0\" width=\"%d\" height=\"%d\" fill=\"%s\"/>"
                              "%s</svg>")
                      w h w h w h bg-main body))
         (img (omnidiff-dual--link-map-create-svg-image svg)))
    (with-current-buffer bridge-buf
      (let ((inhibit-read-only t)
            (inhibit-modification-hooks t))
        (erase-buffer)
        (insert (propertize " "
                            'display img
                            'keymap keymap
                            'help-echo "Click a ribbon to jump to that change"))
        (goto-char (point-min))))
    (set-window-start bridge-win 1 t)))

(defun omnidiff-linkmap--viewport-same-base-p
    (vk w h ws-b vs-b top-b ws-a vs-a top-a btop tick-b tick-a
        fold-unchanged fold-rev trev smv blocks)
  "Return non-nil when viewport key VK matches all non-stop viewport inputs."
  (and (omnidiff-linkmap--viewport-key-p vk)
       (eql (omnidiff-linkmap--viewport-key-width vk) w)
       (eql (omnidiff-linkmap--viewport-key-height vk) h)
       (eql (omnidiff-linkmap--viewport-key-before-start vk) ws-b)
       (eql (omnidiff-linkmap--viewport-key-before-vscroll vk) vs-b)
       (eql (omnidiff-linkmap--viewport-key-before-top vk) top-b)
       (eql (omnidiff-linkmap--viewport-key-after-start vk) ws-a)
       (eql (omnidiff-linkmap--viewport-key-after-vscroll vk) vs-a)
       (eql (omnidiff-linkmap--viewport-key-after-top vk) top-a)
       (eql (omnidiff-linkmap--viewport-key-bridge-top vk) btop)
       (eql (omnidiff-linkmap--viewport-key-before-tick vk) tick-b)
       (eql (omnidiff-linkmap--viewport-key-after-tick vk) tick-a)
       (eq (omnidiff-linkmap--viewport-key-fold-unchanged vk) fold-unchanged)
       (eql (omnidiff-linkmap--viewport-key-fold-rev vk) fold-rev)
       (eql (omnidiff-linkmap--viewport-key-theme-rev vk) trev)
       (eq (omnidiff-linkmap--viewport-key-show-moves vk) smv)
       (eq (omnidiff-linkmap--viewport-key-blocks vk) blocks)))

(defun omnidiff-linkmap--store-viewport-key
    (state w h ws-b vs-b top-b ws-a vs-a top-a btop tick-b tick-a
           fold-unchanged fold-rev stop-index trev smv blocks)
  "Update or allocate STATE's `omnidiff-linkmap--viewport-key' in place."
  (let ((vk (or (omnidiff-linkmap--state-viewport-key state)
                (setf (omnidiff-linkmap--state-viewport-key state)
                      (make-omnidiff-linkmap--viewport-key)))))
    (setf (omnidiff-linkmap--viewport-key-width vk) w
          (omnidiff-linkmap--viewport-key-height vk) h
          (omnidiff-linkmap--viewport-key-before-start vk) ws-b
          (omnidiff-linkmap--viewport-key-before-vscroll vk) vs-b
          (omnidiff-linkmap--viewport-key-before-top vk) top-b
          (omnidiff-linkmap--viewport-key-after-start vk) ws-a
          (omnidiff-linkmap--viewport-key-after-vscroll vk) vs-a
          (omnidiff-linkmap--viewport-key-after-top vk) top-a
          (omnidiff-linkmap--viewport-key-bridge-top vk) btop
          (omnidiff-linkmap--viewport-key-before-tick vk) tick-b
          (omnidiff-linkmap--viewport-key-after-tick vk) tick-a
          (omnidiff-linkmap--viewport-key-fold-unchanged vk) fold-unchanged
          (omnidiff-linkmap--viewport-key-fold-rev vk) fold-rev
          (omnidiff-linkmap--viewport-key-stop-index vk) stop-index
          (omnidiff-linkmap--viewport-key-theme-rev vk) trev
          (omnidiff-linkmap--viewport-key-show-moves vk) smv
          (omnidiff-linkmap--viewport-key-blocks vk) blocks)
    vk))

(defun omnidiff-linkmap--fast-swap-active (state bc stop-index w h keymap)
  "Re-render only the active edit block on top of cached inactive layers BC."
  (let* ((e-blks (plist-get bc :e-blks))
         (e-inact (plist-get bc :e-inact))
         (e-hbs (plist-get bc :e-hbs))
         (e-ys (plist-get bc :e-ys))
         (e-by-stop (plist-get bc :e-by-stop))
         (vlen (length e-blks))
         (colors (plist-get bc :colors))
         (bg-main (plist-get bc :bg-main))
         (cx (plist-get bc :cx))
         (bg (plist-get bc :bg))
         (ag (plist-get bc :ag))
         (sy-fn (plist-get bc :sy-fn))
         (act-pos (and stop-index (gethash stop-index e-by-stop)))
         (parts (list (plist-get bc :folds-svg) (plist-get bc :moves-svg)))
         hits)
    (dolist (hb (plist-get bc :moves-hits)) (push hb hits))
    (dotimes (i vlen)
      (unless (eql i act-pos)
        (let ((s (aref e-inact i)))
          (unless s
            (let ((ys (aref e-ys i)))
              (setq s (omnidiff-linkmap--render-edit-block
                       (aref e-blks i) nil nil w cx colors bg-main
                       (nth 0 ys) (nth 1 ys) (nth 2 ys) (nth 3 ys) sy-fn bg ag))
              (aset e-inact i s)))
          (push s parts))
        (dolist (hb (aref e-hbs i)) (push hb hits))))
    (when act-pos
      (let* ((blk (aref e-blks act-pos))
             (ys (aref e-ys act-pos))
             (sub (omnidiff-dual--link-block-active-substop blk stop-index)))
        (push (omnidiff-linkmap--render-edit-block
               blk t sub w cx colors bg-main
               (nth 0 ys) (nth 1 ys) (nth 2 ys) (nth 3 ys) sy-fn bg ag)
              parts)
        (dolist (hb (aref e-hbs act-pos)) (push hb hits))))
    (omnidiff-linkmap--install-bridge-svg
     (omnidiff-linkmap--state-bridge-buf state)
     (omnidiff-linkmap--state-bridge-win state)
     w h bg-main (apply #'concat (nreverse parts)) keymap)
    (setf (omnidiff-linkmap--viewport-key-stop-index
           (omnidiff-linkmap--state-viewport-key state))
          stop-index
          (omnidiff-linkmap--state-hitboxes state) hits
          (omnidiff-linkmap--state-width state) w
          (omnidiff-linkmap--state-height state) h)))

(defun omnidiff-linkmap--full-render
    (state bix bg ag alignment fold-unchanged stop-index trev smv w h keymap)
  "Render all folds, moves, and visible edits, updating STATE's base cache."
  (let* ((colors (omnidiff-linkmap--semantic-colors-fast trev))
         (cx (* 0.5 w))
         (bg-main (or (plist-get colors :bg-main) "#ffffff"))
         (sy-fn (omnidiff-linkmap--make-span-y-fn bg ag))
         (bfolds (omnidiff-linkmap--collect-pane-folds
                  bg (plist-get bg :tick-ok) fold-unchanged h))
         (afolds (omnidiff-linkmap--collect-pane-folds
                  ag (plist-get ag :tick-ok) fold-unchanged h))
         (folds-svg (omnidiff-linkmap--render-fold-bridges
                     bfolds afolds alignment w cx colors))
         (mv-res (if smv
                     (omnidiff-linkmap--render-moves
                      bix stop-index bfolds afolds bg ag sy-fn w h cx colors)
                   '(nil nil nil)))
         (ml-ord (nth 0 mv-res))
         (aml-ord (nth 1 mv-res))
         (has-moves (nth 2 mv-res))
         (ed-res (omnidiff-linkmap--render-edits-slice
                  bix stop-index bg ag sy-fn w h cx colors bg-main))
         (e-blks-v (plist-get ed-res :e-blks))
         (e-inact-v (plist-get ed-res :e-inact))
         (e-hbs-v (plist-get ed-res :e-hbs))
         (e-ys-v (plist-get ed-res :e-ys))
         (e-by-stop (plist-get ed-res :e-by-stop))
         (al-ord (plist-get ed-res :al-ord))
         (moves-svg (mapconcat #'car ml-ord ""))
         (moves-hits (let (mh)
                       (dolist (e ml-ord) (dolist (hb (cdr e)) (push hb mh)))
                       (nreverse mh)))
         (parts (list folds-svg moves-svg))
         hits)
    (dolist (hb moves-hits) (push hb hits))
    (dotimes (i (length e-inact-v))
      (when-let* ((s (aref e-inact-v i)))
        (push s parts)
        (dolist (hb (aref e-hbs-v i)) (push hb hits))))
    (dolist (e aml-ord)
      (push (car e) parts)
      (dolist (hb (cdr e)) (push hb hits)))
    (dolist (e al-ord)
      (push (car e) parts)
      (dolist (hb (cdr e)) (push hb hits)))
    (omnidiff-linkmap--install-bridge-svg
     (omnidiff-linkmap--state-bridge-buf state)
     (omnidiff-linkmap--state-bridge-win state)
     w h bg-main (apply #'concat (nreverse parts)) keymap)
    (setf (omnidiff-linkmap--state-hitboxes state) hits
          (omnidiff-linkmap--state-width state) w
          (omnidiff-linkmap--state-height state) h
          (omnidiff-linkmap--state-base-cache state)
          (list :folds-svg folds-svg :moves-svg moves-svg
                :moves-hits moves-hits :has-moves has-moves
                :e-blks e-blks-v :e-inact e-inact-v :e-hbs e-hbs-v
                :e-ys e-ys-v :e-by-stop e-by-stop
                :colors colors :bg-main bg-main :cx cx
                :bg bg :ag ag :sy-fn sy-fn))))

(defun omnidiff-linkmap-update-bridge
    (state bwin awin bbuf abuf alignment fold-unchanged fold-rev stop-index
           show-moves keymap measure-fn before-pane after-pane
           b-tick-ok a-tick-ok &optional force)
  "Update bridge SVG in STATE using two-layer fast path when viewport matches."
  (let* ((bridge-win (omnidiff-linkmap--state-bridge-win state))
         (m (omnidiff-dual--link-map-bridge-metrics bridge-win))
         (w (nth 0 m)) (h (nth 1 m)) (btop (nth 2 m))
         (ws-b (window-start bwin)) (vs-b (window-vscroll bwin t))
         (top-b (nth 1 (window-body-pixel-edges bwin)))
         (ws-a (window-start awin)) (vs-a (window-vscroll awin t))
         (top-a (nth 1 (window-body-pixel-edges awin)))
         (tick-b (buffer-chars-modified-tick bbuf))
         (tick-a (buffer-chars-modified-tick abuf))
         (trev (omnidiff-theme-revision))
         (blocks (omnidiff-linkmap--state-blocks state))
         (vk (omnidiff-linkmap--state-viewport-key state))
         (same-base (and (not force)
                         (omnidiff-linkmap--viewport-same-base-p
                          vk w h ws-b vs-b top-b ws-a vs-a top-a btop
                          tick-b tick-a fold-unchanged fold-rev trev show-moves blocks))))
    (unless (and same-base
                 (eql (omnidiff-linkmap--viewport-key-stop-index vk) stop-index))
      (let* ((bix (omnidiff-linkmap--ensure-blocks-index state))
             (s2b (plist-get bix :stop-to-blk))
             (bc (omnidiff-linkmap--state-base-cache state))
             (prev-si (and (omnidiff-linkmap--viewport-key-p vk)
                           (omnidiff-linkmap--viewport-key-stop-index vk)))
             (old-mv (and prev-si
                          (let ((b (gethash prev-si s2b)))
                            (and b (eq (omnidiff-dual--link-block-op b) 'move)))))
             (new-mv (and stop-index
                          (let ((b (gethash stop-index s2b)))
                            (and b (eq (omnidiff-dual--link-block-op b) 'move))))))
        (if (and same-base bc (not (and (plist-get bc :has-moves) (or old-mv new-mv))))
            (omnidiff-linkmap--fast-swap-active state bc stop-index w h keymap)
          (when-let* ((bg (funcall measure-fn before-pane btop))
                      (ag (funcall measure-fn after-pane btop)))
            (setq bg (plist-put (copy-sequence bg) :tick-ok b-tick-ok)
                  ag (plist-put (copy-sequence ag) :tick-ok a-tick-ok))
            (omnidiff-linkmap--full-render
             state bix bg ag alignment fold-unchanged stop-index
             trev show-moves w h keymap)
            (omnidiff-linkmap--store-viewport-key
             state w h ws-b vs-b top-b ws-a vs-a top-a btop
             tick-b tick-a fold-unchanged fold-rev stop-index
             trev show-moves blocks)))))))

(defun omnidiff-linkmap--right-lineno-str (fmt ln active-p)
  "Build right-margin display string for line number LN with format FMT."
  (propertize " " 'display
              (list '(margin right-margin)
                    (propertize (format fmt ln)
                                'face (if active-p 'line-number-current-line 'line-number)))))

(defun omnidiff-linkmap--make-right-lineno-ov (buf pos str)
  "Create one right-margin line-number overlay at POS in BUF."
  (let ((ov (make-overlay pos pos buf)))
    (overlay-put ov 'priority 3)
    (overlay-put ov 'omnidiff-dual-ov t)
    (overlay-put ov 'omnidiff-dual-kind 'right-lineno)
    (overlay-put ov 'before-string str)
    ov))

(defun omnidiff-linkmap-clear-right-lineno (cache buf)
  "Delete right-margin line-number overlays recorded in CACHE or BUF."
  (cond
   ((and (consp cache) (plist-member cache :ovs))
    (dolist (ov (plist-get cache :ovs))
      (when (overlayp ov) (delete-overlay ov))))
   ((buffer-live-p buf)
    (with-current-buffer buf
      (save-restriction
        (widen)
        (dolist (ov (overlays-in (point-min) (point-max)))
          (when (and (overlay-get ov 'omnidiff-dual-ov)
                     (eq (overlay-get ov 'omnidiff-dual-kind) 'right-lineno))
            (delete-overlay ov)))))))
  nil)

(defun omnidiff-linkmap--rebuild-right-lineno
    (rc buf ws we pmax starts ok dig mw cln btick fold-rev fold-at-fn)
  "Rebuild visible right-margin line-number overlays in BUF, returning cache."
  (omnidiff-linkmap-clear-right-lineno rc buf)
  (let* ((fmt (format " %%%dd " dig))
         (lim (min pmax (max ws we)))
         (enl (and (> pmax (point-min)) (eq (char-before pmax) ?\n)))
         (by-ln (or (and (consp rc)
                         (let ((h (plist-get rc :by-ln)))
                           (when (hash-table-p h) (clrhash h) h)))
                    (make-hash-table :test #'eql)))
         ovs)
    (save-excursion
      (goto-char (omnidiff-linkmap--clamp ws (point-min) pmax))
      (beginning-of-line)
      (cl-loop with ln = (if ok
                             (1+ (omnidiff-linkmap-find-row starts (point)))
                           (line-number-at-pos (point) t))
               while (<= (point) lim)
               for pos = (point)
               until (and enl (= pos pmax)) do
               (let ((ov (omnidiff-linkmap--make-right-lineno-ov
                          buf pos (omnidiff-linkmap--right-lineno-str fmt ln (= ln cln)))))
                 (push ov ovs)
                 (puthash ln ov by-ln))
               (if-let* ((fov (and fold-at-fn (funcall fold-at-fn pos)))
                         (af (min pmax (1+ (overlay-end fov)))))
                   (if (<= af pos)
                       (cl-return)
                     (goto-char af)
                     (beginning-of-line)
                     (setq ln (if ok
                                  (1+ (omnidiff-linkmap-find-row starts (point)))
                                (line-number-at-pos (point) t))))
                 (if (or (/= (forward-line 1) 0) (<= (point) pos))
                     (cl-return)
                   (setq ln (1+ ln))))))
    (list :buf buf :ws ws :we we :tick btick :fold-rev fold-rev :mw mw
          :active-ln cln :fmt fmt :ovs ovs :by-ln by-ln)))

(defun omnidiff-linkmap-sync-right-lineno
    (rc buf win starts ok total-lines fold-unchanged fold-rev fold-at-fn)
  "Synchronize outer right-margin line numbers in BUF/WIN, returning cache."
  (with-current-buffer buf
    (let* ((pmax (point-max))
           (tot (max 1 total-lines))
           (dig (max 2 (length (number-to-string tot))))
           (mw (+ dig 2))
           (cm (window-margins win))
           (ws (omnidiff-linkmap--clamp (window-start win) (point-min) pmax))
           (we (omnidiff-linkmap-effective-window-end
                win ws pmax (window-body-height win) starts ok fold-unchanged fold-at-fn))
           (wpt (omnidiff-linkmap--clamp (window-point win) (point-min) pmax))
           (cln (if ok (1+ (omnidiff-linkmap-find-row starts wpt))
                  (line-number-at-pos wpt t)))
           (btick (buffer-chars-modified-tick buf)))
      (unless (and (null (car-safe cm)) (eql (cdr-safe cm) mw))
        (set-window-margins win nil mw))
      (if (and rc (eq (plist-get rc :buf) buf)
               (eql (plist-get rc :ws) ws) (eql (plist-get rc :we) we)
               (eql (plist-get rc :tick) btick)
               (eql (plist-get rc :fold-rev) fold-rev)
               (eql (plist-get rc :mw) mw))
          (let ((prev-ln (plist-get rc :active-ln)))
            (unless (eql prev-ln cln)
              (let ((by-ln (plist-get rc :by-ln))
                    (fmt (plist-get rc :fmt)))
                (when-let* ((ov (and prev-ln (gethash prev-ln by-ln))))
                  (when (overlay-buffer ov)
                    (overlay-put ov 'before-string
                                 (omnidiff-linkmap--right-lineno-str fmt prev-ln nil))))
                (when-let* ((ov (gethash cln by-ln)))
                  (when (overlay-buffer ov)
                    (overlay-put ov 'before-string
                                 (omnidiff-linkmap--right-lineno-str fmt cln t))))
                (plist-put rc :active-ln cln)))
            rc)
        (omnidiff-linkmap--rebuild-right-lineno
         rc buf ws we pmax starts ok dig mw cln btick fold-rev fold-at-fn)))))

(defun omnidiff-linkmap-set-win-chrome
    (win lf rf &optional lm rm sb-w sb-type sb-h sb-ht)
  "Apply fringe, margin, and scroll-bar settings to live window WIN."
  (when (window-live-p win)
    (ignore-errors (set-window-fringes win lf rf (eq sb-type 'outside)))
    (ignore-errors (set-window-margins win lm rm))
    (unless (eq sb-type 'skip)
      (ignore-errors (set-window-scroll-bars win sb-w sb-type sb-h sb-ht)))))

(defun omnidiff-linkmap-configure-bridge-window (win buf)
  "Configure WIN as a dedicated, non-selectable bridge displaying BUF."
  (set-window-dedicated-p win nil)
  (set-window-buffer win buf)
  (set-window-dedicated-p win t)
  (set-window-parameter win 'no-other-window t)
  (omnidiff-linkmap-set-win-chrome win 0 0 0 0 0 nil 0 nil))

(defun omnidiff-linkmap--resolve-face-height (faces base-h)
  "Resolve integer face height from FACES, scaling floats against BASE-H."
  (or (cl-loop for f in faces
               when (facep f)
               for h = (face-attribute f :height nil t)
               if (integerp h) return h
               else if (and (floatp h) (integerp base-h))
               return (max 10 (round (* h base-h))))
      (and (integerp base-h) base-h)))

(defun omnidiff-linkmap-setup-bridge-buffer (buf &optional hide-mode-line)
  "Initialize visual chrome and face remappings on bridge buffer BUF."
  (with-current-buffer buf
    (let* ((bh (face-attribute 'default :height nil t))
           (hl (omnidiff-linkmap--resolve-face-height
                '(omnidiff-dual-header-meta header-line) bh))
           (dml (default-value 'mode-line-format)))
      (setq-local cursor-type nil
                  header-line-format " "
                  mode-line-format (cond ((null dml) nil)
                                         ((equal dml "") "")
                                         (hide-mode-line nil)
                                         (t " "))
                  window-size-fixed 'width
                  truncate-lines t
                  auto-hscroll-mode nil
                  show-trailing-whitespace nil
                  indicate-empty-lines nil
                  indicate-buffer-boundaries nil
                  left-fringe-width 0
                  right-fringe-width 0
                  line-spacing nil
                  buffer-undo-list t)
      (face-remap-add-relative 'default :height 10)
      (dolist (f '(header-line header-line-inactive))
        (when (facep f)
          (apply #'face-remap-add-relative f 'omnidiff-dual-header-meta
                 (when (integerp hl) (list :height hl)))))
      (dolist (sp '((mode-line (mode-line))
                    (mode-line-inactive (mode-line-inactive mode-line))))
        (when-let* ((h (omnidiff-linkmap--resolve-face-height (cadr sp) bh))
                    ((integerp h)))
          (face-remap-add-relative (car sp) :height h))))
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert " "))
    (setq buffer-read-only t)))

(defun omnidiff-linkmap-teardown-state (state)
  "Cancel timer, clear caches, delete bridge window, and kill bridge buffer."
  (when-let* ((tm (omnidiff-linkmap--state-timer state)))
    (when (timerp tm) (cancel-timer tm))
    (setf (omnidiff-linkmap--state-timer state) nil))
  (let ((bw (omnidiff-linkmap--state-bridge-win state))
        (bb (omnidiff-linkmap--state-bridge-buf state)))
    (setf (omnidiff-linkmap--state-bridge-win state) nil
          (omnidiff-linkmap--state-bridge-buf state) nil
          (omnidiff-linkmap--state-viewport-key state) nil
          (omnidiff-linkmap--state-base-cache state) nil
          (omnidiff-linkmap--state-hitboxes state) nil
          (omnidiff-linkmap--state-width state) 0
          (omnidiff-linkmap--state-height state) 0)
    (when (window-live-p bw)
      (ignore-errors (set-window-dedicated-p bw nil))
      (unless (one-window-p t (window-frame bw))
        (ignore-errors (delete-window bw))))
    (when (buffer-live-p bb)
      (kill-buffer bb))))

(provide 'omnidiff-linkmap)
;;; omnidiff-linkmap.el ends here
