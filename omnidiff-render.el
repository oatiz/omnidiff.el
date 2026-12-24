;;; omnidiff-render.el --- Unified Overview renderer for omnidiff -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz | GPL-3.0-or-later | https://github.com/oatiz/omnidiff.el

;;; Commentary:
;; Layer 3 unified Overview renderer: line alignment, declaration-scoped syntax
;; fontification, token highlight overlays, lazy/viewport-virtualized folding,
;; structured container cards, and incremental card replacement.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'text-property-search)
(require 'omnidiff-theme)
(require 'omnidiff-engine)
(require 'omnidiff-media)
(require 'omnidiff-git)

(defvar omnidiff-image-header-map)
(declare-function omnidiff-image-insert-body "omnidiff-image"
                  (file pic &optional hunk-root-p))
(declare-function omnidiff-image-header-stats "omnidiff-image" (file))
(declare-function omnidiff-image-should-render-preview-p "omnidiff-image" (pic))
(declare-function omnidiff-image-card-ov-at "omnidiff-image" (&optional pos))
(declare-function omnidiff-image-begin-render "omnidiff-image" ())
(declare-function omnidiff-image-cleanup "omnidiff-image" (&optional preserve-states-p))
(declare-function omnidiff-image-prune-states "omnidiff-image" (files))
(declare-function omnidiff-image-seed-blobs "omnidiff-image" (blob-table))
(declare-function omnidiff-image-on-window-resize "omnidiff-image"
                  (&optional frame-or-win))
(declare-function omnidiff-image-prefetch-blobs "omnidiff-image" (files repo-dir))
(declare-function omnidiff-toggle-fold "omnidiff" ())
(declare-function omnidiff-jump-to-source "omnidiff" ())
(defvar delayed-mode-hooks)
(defvar enable-dir-local-variables)
(defvar rng-nxml-auto-validate-flag)
(defvar font-lock-mode-hook)
(defvar python-indent-guess-indent-offset)
(defvar vc-handled-backends)
(defvar after-change-major-mode-hook)

(defcustom omnidiff-overview-syntax-highlight t
  "When non-nil, apply native `font-lock' highlighting in Overview."
  :type 'boolean
  :group 'omnidiff)

(defcustom omnidiff-syntax-highlight-max-bytes (* 512 1024)
  "Maximum source byte size eligible for Overview `font-lock' highlighting."
  :type 'natnum
  :group 'omnidiff)

(defcustom omnidiff-overview-context-lines 3
  "Number of unchanged context lines kept around changed rows in Overview."
  :type 'natnum
  :group 'omnidiff)

(defcustom omnidiff-overview-auto-fold-trivial nil
  "Auto-fold trivial file cards: nil, `whitespace-and-comments', or t."
  :type '(choice (const :tag "Never auto-fold" nil)
                 (const :tag "Whitespace and comments only" whitespace-and-comments)
                 (const :tag "All trivial summaries" t))
  :group 'omnidiff)

(defcustom omnidiff-overview-auto-fold-threshold 6
  "Auto-fold file cards when Overview has at least this many files, or nil."
  :type '(choice (const :tag "Never auto-fold by count" nil)
                 (natnum :tag "Minimum file count"))
  :group 'omnidiff)

(defcustom omnidiff-overview-tab-width 4
  "Tab stop width for expanding TAB characters in Overview, or nil."
  :type '(choice (const :tag "Use buffer tab-width" nil)
                 (integer :tag "Columns"))
  :group 'omnidiff)

(defvar-local omnidiff--file-count 0
  "Number of rendered non-empty file cards in the current Overview buffer.")

(defvar-local omnidiff-render--deferred-overlays nil
  "Unfolded file-body overlays awaiting viewport materialization.")

(define-hash-table-test 'omnidiff-render--props-equal
  #'equal-including-properties #'sxhash-equal-including-properties)

(defvar omnidiff-render--pixel-width-cache nil
  "Per-render `string-pixel-width' cache.")

(defvar omnidiff-render--hints-cache nil
  "Cached header-line hints `(KEY . ALIST)'.")

(defvar omnidiff-render--fontify-pool (make-hash-table :test #'eq)
  "Pool mapping major-mode symbols to persistent hidden fontification buffers.")

(defvar omnidiff-render--fontify-hint-source nil
  "Internal source tag for dynamic fontify hints.")

(defvar omnidiff-render--fontify-hint-raw nil
  "Internal raw-lines vector for dynamic fontify hints.")

(defvar omnidiff-render--fontify-hint-meta nil
  "Internal row-meta hash table for dynamic fontify hints.")

(defvar omnidiff-render-defer-offscreen-p nil
  "When non-nil, defer offscreen file-body materialization during bulk unfolds.")

(defvar omnidiff-render--eager-set nil
  "Hash table of file-body overlays materialized synchronously in a bulk unfold.")

(defvar omnidiff-render--in-batch-unfold nil
  "Non-nil while inside `omnidiff-render-call-with-batch-caches'.")

(defconst omnidiff-render-unfold-eager-threshold 12
  "Maximum lazy cards unfolded eagerly before viewport virtualization activates.")

(defconst omnidiff-render-viewport-eager-cards 6
  "Maximum viewport file cards materialized synchronously per batch.")

(cl-defstruct (omnidiff-op-style (:copier nil))
  "Pre-rendered gutter face and rail+sign string for an `(OP, MOVED-P)' pair."
  gutter-face
  rail-sign-str)

(cl-defstruct (omnidiff-header-span (:copier nil))
  "Buffer range and fold-triangle overlay for a rendered hunk header."
  start
  end
  fold-ov)

(cl-defstruct (omnidiff-json-span (:copier nil))
  "Character span within a rendered source line carrying a diff operation."
  (start 0 :type integer)
  (end 0 :type integer)
  (op 'update :type symbol))

(cl-defstruct (omnidiff-json-line-cell (:copier nil))
  "Rendered metadata and syntax-highlighted text for one side of a row."
  (row 0 :type integer)
  (line 1 :type integer)
  (text "" :type string)
  (op 'context :type symbol)
  (moved nil :type boolean)
  (spans nil :type list)
  move-ref
  ref-line)

(cl-defstruct (omnidiff-json-aligned-row (:copier nil))
  "Aligned before/after pair of `omnidiff-json-line-cell' entries."
  left
  right
  (changed-p nil :type boolean))

(cl-defstruct (omnidiff-json-overview-hunk (:copier nil))
  "Single contiguous Overview hunk with line range, stats, scope, and rows."
  start-line
  end-line
  gap-text
  scope
  (added 0 :type integer)
  (removed 0 :type integer)
  (updated 0 :type integer)
  (moved 0 :type integer)
  (rows nil :type list))

(cl-defstruct (omnidiff-json-row-meta (:copier nil))
  "Indexed per-row semantic metadata built from JSON hunks."
  (op nil :type symbol)
  (moved nil :type boolean)
  (spans nil :type list)
  move-ref
  ref-line)

(cl-defstruct (omnidiff-json-render-plan (:copier nil))
  "Cached unified Overview render plan for one `omnidiff-file'."
  (hunks nil :type list)
  (added 0 :type integer)
  (removed 0 :type integer)
  (updated 0 :type integer)
  (moved 0 :type integer)
  (max-line 0 :type integer))

(defmacro omnidiff-render--with-width-cache (reuse &rest body)
  "Bind `omnidiff-render--pixel-width-cache' around BODY, reusing if REUSE."
  (declare (indent 1))
  `(let ((omnidiff-render--pixel-width-cache
          (or (and ,reuse omnidiff-render--pixel-width-cache)
              (make-hash-table :test 'omnidiff-render--props-equal :size 64))))
     ,@body))

(defun omnidiff-render-reviewed-count ()
  "Return the number of reviewed files recorded in the current buffer."
  (if (hash-table-p omnidiff--reviewed-files)
      (hash-table-count omnidiff--reviewed-files)
    0))

(defun omnidiff-render-set-file-reviewed-indicator (header-pos reviewed-p)
  "Update the reviewed indicator overlay on the file header at HEADER-POS."
  (when-let* ((ov (and (integerp header-pos)
                       (get-text-property header-pos 'omnidiff-review-ov))))
    (when (overlay-buffer ov)
      (overlay-put ov 'before-string
                   (when reviewed-p
                     (propertize " ✓" 'face 'omnidiff-stat-added))))))

(defun omnidiff-render--collect-lazy-overlays (&optional unfolded-only)
  "Return lazy `omnidiff-file-body' overlays sorted by start position.
When UNFOLDED-ONLY is non-nil, include only visible overlays; otherwise folded."
  (let (res)
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when (and (overlay-get ov 'omnidiff-file-body)
                 (overlay-get ov 'omnidiff-lazy-file)
                 (if unfolded-only
                     (not (overlay-get ov 'invisible))
                   (overlay-get ov 'invisible)))
        (push ov res)))
    (sort res (lambda (a b) (< (overlay-start a) (overlay-start b))))))

(defun omnidiff-render--select-viewport-set (sorted-ovs win)
  "Return hash table of overlays near WIN's viewport and point from SORTED-OVS."
  (let* ((vec (vconcat sorted-ovs))
         (n (length vec))
         (set (make-hash-table :test #'eq
                               :size (+ omnidiff-render-viewport-eager-cards 4)))
         (wstart (if (window-live-p win) (window-start win) (point-min)))
         (pt (point)))
    (cl-flet ((add-around (anchor before after)
                (let ((lo 0) (hi n))
                  (while (< lo hi)
                    (let ((mid (/ (+ lo hi) 2)))
                      (if (< (overlay-end (aref vec mid)) anchor)
                          (setq lo (1+ mid))
                        (setq hi mid))))
                  (cl-loop for i from (max 0 (- lo before))
                           below (min n (+ lo after))
                           do (puthash (aref vec i) t set)))))
      (add-around wstart 1 omnidiff-render-viewport-eager-cards)
      (when (> (abs (- pt wstart)) 200)
        (add-around pt 1 3)))
    set))

(defun omnidiff-render-call-with-batch-caches (fn)
  "Invoke FN with a shared pixel-width cache for file and hunk headers."
  (omnidiff-render--with-width-cache t
    (if (or omnidiff-render--in-batch-unfold
            omnidiff-render-defer-offscreen-p
            (not (derived-mode-p 'omnidiff-mode)))
        (funcall fn)
      (let* ((win (get-buffer-window (current-buffer) t))
             (lazy-ovs (when win (omnidiff-render--collect-lazy-overlays nil)))
             (defer-p (and win (> (length lazy-ovs)
                                  omnidiff-render-unfold-eager-threshold)))
             (omnidiff-render--in-batch-unfold t)
             (omnidiff-render-defer-offscreen-p defer-p)
             (omnidiff-render--eager-set
              (when defer-p
                (omnidiff-render--select-viewport-set lazy-ovs win))))
        (funcall fn)))))

(defun omnidiff-render-unfold-overlays (ovs set-folded-fn)
  "Unfold file-body overlays OVS via SET-FOLDED-FN with viewport virtualization."
  (let* ((win (get-buffer-window (current-buffer) t))
         (lazy-ovs
          (sort (cl-loop for ov in ovs
                         when (and (overlayp ov) (overlay-buffer ov)
                                   (overlay-get ov 'omnidiff-lazy-file))
                         collect ov)
                (lambda (a b) (< (overlay-start a) (overlay-start b)))))
         (defer-p (and win (> (length lazy-ovs)
                              omnidiff-render-unfold-eager-threshold))))
    (omnidiff-render--with-width-cache t
      (let ((omnidiff-render--in-batch-unfold t)
            (omnidiff-render-defer-offscreen-p defer-p)
            (omnidiff-render--eager-set
             (when defer-p
               (omnidiff-render--select-viewport-set lazy-ovs win))))
        (dolist (ov ovs)
          (funcall set-folded-fn ov))))))

(defun omnidiff-render--string-pixel-width (str)
  "Return `string-pixel-width' of STR, using the per-render cache."
  (if omnidiff-render--pixel-width-cache
      (or (gethash str omnidiff-render--pixel-width-cache)
          (puthash str (string-pixel-width str)
                   omnidiff-render--pixel-width-cache))
    (string-pixel-width str)))

(defun omnidiff-render--right-margin-units (extra-px &optional frame)
  "Return right-edge padding in display units for GUI pixels EXTRA-PX."
  (cond ((<= extra-px 0) 0)
        ((display-graphic-p frame) extra-px)
        (t (max 1 (/ (+ extra-px 7) 8)))))

(defun omnidiff-render--right-align-px (str extra-px &optional frame)
  "Compute right-alignment offset for STR plus EXTRA-PX in FRAME."
  (+ (omnidiff-render--string-pixel-width str)
     (omnidiff-render--right-margin-units extra-px frame)))

(defsubst omnidiff-render--display-width (str)
  "Fast display column width for STR avoiding `string-width' on plain ASCII."
  (if (and (= (length str) (string-bytes str))
           (not (string-search "\t" str)))
      (length str)
    (string-width str)))

(defun omnidiff-render--insert-styled (&rest pairs)
  "Insert alternating `(STRING FACE ...)' PAIRS into the current buffer."
  (while pairs
    (let ((str (pop pairs))
          (face (pop pairs)))
      (when str
        (insert (if face (propertize str 'face face) str))))))

(defun omnidiff-render--make-overlay (beg end &rest props)
  "Create an `omnidiff-ov'-tagged overlay over BEG..END with PROPS."
  (let ((ov (make-overlay beg end)))
    (overlay-put ov 'omnidiff-ov t)
    (while props
      (overlay-put ov (pop props) (pop props)))
    ov))

(defun omnidiff-render--insert-triangle (face)
  "Insert a downward fold triangle with FACE and return its overlay."
  (let ((pos (point)))
    (insert (propertize "▼" 'face face))
    (omnidiff-render--make-overlay pos (point))))

(defun omnidiff-render--align-space (spec face)
  "Return a propertized alignment spacer using display SPEC and FACE."
  (propertize " " 'face face 'display (list 'space :align-to spec)))

(defun omnidiff-render--format-stats (added removed updated moved faces)
  "Return list of propertized non-zero stat badges for counts and FACES."
  (cl-loop for n in (list added removed updated moved)
           for prefix in '("+" "-" "~" ">")
           for face in faces
           when (> n 0)
           collect (propertize (format "%s%d" prefix n) 'face face)))

(defun omnidiff-render--display-path (path)
  "Escape ASCII control characters in PATH for single-line display."
  (if (not (string-match-p "[\x00-\x1f\x7f]" path))
      path
    (replace-regexp-in-string
     "[\x00-\x1f\x7f]"
     (lambda (s)
       (pcase (aref s 0)
         (?\n "\\n")
         (?\r "\\r")
         (?\t "\\t")
         (c (format "\\x%02x" c))))
     path t t)))

(defun omnidiff-render--insert-preamble (preamble)
  "Insert styled Git commit PREAMBLE text if non-blank."
  (when (and preamble (not (string-blank-p preamble)))
    (dolist (line (split-string (string-trim-right preamble) "\n"))
      (if (string-match "\\`\\(commit \\|Author:\\|Date:\\|Merge:\\)\\(.*\\)\\'" line)
          (omnidiff-render--insert-styled
           (match-string 1 line) 'omnidiff-commit-meta
           (match-string 2 line)
           (if (string= (match-string 1 line) "commit ")
               'omnidiff-commit-hash
             'default)
           "\n" nil)
        (insert line "\n")))
    (insert "\n")))

(defun omnidiff-render--mode-changed-p (file)
  "Return non-nil when FILE has a changed Git file mode on an existing file."
  (let ((old (omnidiff-file-old-mode file))
        (new (omnidiff-file-new-mode file)))
    (and old new
         (not (string= old new))
         (not (memq (omnidiff-file-status file) '(added deleted))))))

(defun omnidiff-render--binary-without-hunks-p (json-diff binary-p)
  "Return non-nil when BINARY-P is set and JSON-DIFF carries no hunks."
  (and binary-p
       (let* ((before (omnidiff-json-diff-before json-diff))
              (after (omnidiff-json-diff-after json-diff)))
         (not (or (and before (omnidiff-json-side-hunks before))
                  (and after (omnidiff-json-side-hunks after)))))))

(defconst omnidiff-render--op-styles
  (vconcat
   (cl-loop for mv in '(nil t)
            append
            (cl-loop for (op gf sign) in
                     '((insert omnidiff-lineno-added " + ")
                       (delete omnidiff-lineno-removed " - ")
                       (update omnidiff-lineno-changed " ~ ")
                       (move omnidiff-lineno-moved " > ")
                       (context omnidiff-lineno "   "))
                     for rail = (propertize
                                 (if (or mv (not (eq op 'context))) "┃" "│")
                                 'face (if (and mv (not (eq op 'move)))
                                           (list 'omnidiff-moved-indicator gf)
                                         gf))
                     collect (make-omnidiff-op-style
                              :gutter-face gf
                              :rail-sign-str (concat rail (propertize sign 'face gf))))))
  "Static table of the 10 `(OP, MOVED-P)' `omnidiff-op-style' entries.")

(defsubst omnidiff-render--op-style (op moved-p)
  "Return the static `omnidiff-op-style' for OP and MOVED-P."
  (aref omnidiff-render--op-styles
        (+ (if moved-p 5 0)
           (cl-ecase op
             (insert 0)
             (delete 1)
             (update 2)
             (move 3)
             (context 4)))))

(defun omnidiff-render--mouse-dispatch (event fn)
  "Select mouse EVENT's window and point, then invoke FN."
  (let* ((start (event-start event))
         (win (posn-window start))
         (pos (posn-point start)))
    (when (and (window-live-p win) (integerp pos))
      (select-window win)
      (goto-char pos)
      (funcall fn))))

(defun omnidiff-render--mouse-toggle-fold (event)
  "Toggle folding of the file or hunk header clicked by mouse EVENT."
  (interactive "e")
  (omnidiff-render--mouse-dispatch event #'omnidiff-toggle-fold))

(defun omnidiff-render--mouse-container-jump (event)
  "Inspect the container member row clicked by mouse EVENT."
  (interactive "e")
  (omnidiff-render--mouse-dispatch event #'omnidiff-jump-to-source))

(defconst omnidiff-render--fold-map
  (define-keymap "<mouse-1>" #'omnidiff-render--mouse-toggle-fold)
  "Mouse keymap for clickable file and hunk headers.")

(defvar omnidiff-render--img-fold-map nil
  "Mouse keymap extending `omnidiff-image-header-map' with click-to-fold.")

(defconst omnidiff-render--container-row-map
  (define-keymap "<mouse-1>" #'omnidiff-render--mouse-container-jump)
  "Mouse keymap for clickable container member rows.")

(defun omnidiff-render--truncate-path (path max-cols)
  "Truncate PATH (including `old → new' renames) to MAX-COLS columns."
  (cond
   ((or (<= max-cols 0) (<= (omnidiff-render--display-width path) max-cols))
    path)
   ((string-search " → " path)
    (let* ((sep (string-search " → " path))
           (avail (max 8 (- max-cols 3)))
           (rhs (substring path (+ sep 3)))
           (rw (min (omnidiff-render--display-width rhs)
                    (max 4 (/ (* avail 3) 5)))))
      (concat (omnidiff-engine-truncate-path (substring path 0 sep)
                                             (max 4 (- avail rw)))
              " → "
              (omnidiff-engine-truncate-path rhs rw))))
   (t (omnidiff-engine-truncate-path path max-cols))))

(defun omnidiff-render--insert-hunk-header (range-str ha hr hu hm gap scope idx total)
  "Insert a structured hunk header bar and return its `omnidiff-header-span'."
  (let* ((hstats (string-join
                  (omnidiff-render--format-stats
                   ha hr hu hm
                   '(omnidiff-hunk-stat-added omnidiff-hunk-stat-removed
                     omnidiff-hunk-stat-changed omnidiff-hunk-stat-moved))
                  (propertize " " 'face 'omnidiff-hunk-header)))
         (hidx (propertize (format "%d/%d" idx total) 'face 'omnidiff-hunk-meta))
         (hpx (omnidiff-render--right-align-px hidx 16))
         (start (progn (insert "\n") (point)))
         (fov (progn
                (insert (propertize "  " 'face 'omnidiff-hunk-header))
                (omnidiff-render--insert-triangle 'omnidiff-hunk-accent)))
         (stxt (when scope
                 (format "  · @ %d: %s"
                         (omnidiff-scope-item-line scope)
                         (truncate-string-to-width
                          (string-trim (omnidiff-scope-item-text scope))
                          60 nil nil "…")))))
    (omnidiff-render--insert-styled
     (concat " " range-str) 'omnidiff-hunk-header
     (unless (string-empty-p hstats) "   ") 'omnidiff-hunk-header
     (unless (string-empty-p hstats) hstats) nil
     (when (and gap (not (string-empty-p gap))) (concat "  · " gap))
     'omnidiff-hunk-meta
     stxt 'omnidiff-hunk-meta
     "  " 'omnidiff-hunk-header
     (omnidiff-render--align-space `(- right (,hpx)) 'omnidiff-hunk-header) nil
     hidx nil
     "\n" 'omnidiff-hunk-header)
    (make-omnidiff-header-span :start start :end (point) :fold-ov fov)))

(defun omnidiff-render--finish-hunk (hdr body-start start-line)
  "Attach navigation properties and folding overlay to rendered hunk HDR."
  (add-text-properties
   (omnidiff-header-span-start hdr) (omnidiff-header-span-end hdr)
   (list 'omnidiff-hunk t
         'omnidiff-line start-line
         'mouse-face 'highlight
         'keymap omnidiff-render--fold-map
         'help-echo "Click or press TAB to fold/unfold hunk"
         'omnidiff-hunk-ov
         (omnidiff-render--make-overlay
          body-start (point)
          'omnidiff-hunk-ov t
          'omnidiff-fold-ov (omnidiff-header-span-fold-ov hdr)
          'evaporate t))))

(defun omnidiff-render-split-source-lines (source)
  "Split decoded SOURCE string into a vector of logical 0-based lines."
  (if (or (null source) (string-empty-p source))
      []
    (vconcat (split-string (if (string-suffix-p "\n" source)
                               (substring source 0 -1)
                             source)
                           "\n"))))

(defun omnidiff-render-compute-json-file-stats (json-diff &optional before-lines after-lines)
  "Return file-level line stat plist for JSON-DIFF."
  (omnidiff-git-compute-json-file-stats json-diff before-lines after-lines))

(defun omnidiff-render--count-lines (source start end)
  "Count logical lines in SOURCE between START and END."
  (if (>= start end)
      0
    (let ((lim (if (= (aref source (1- end)) ?\n) (1- end) end))
          (pos start)
          (cnt 1))
      (while (and (setq pos (string-search "\n" source pos)) (< pos lim))
        (setq cnt (1+ cnt) pos (1+ pos)))
      cnt)))

(defun omnidiff-render--nth-line (source n)
  "Return 0-based line N from SOURCE without trailing newline, or nil."
  (when (and (stringp source) (>= n 0) (not (string-empty-p source)))
    (let* ((len (length source))
           (eff (if (= (aref source (1- len)) ?\n) (1- len) len))
           (pos 0)
           (r 0))
      (while (and (< r n) (setq pos (string-search "\n" source pos)))
        (setq pos (1+ pos) r (1+ r)))
      (when (and (= r n) (<= pos eff))
        (substring source pos
                   (min eff (or (string-search "\n" source pos) eff)))))))

(defun omnidiff-render--walk-lines (source start count)
  "Return offset in SOURCE after COUNT newlines from START, or nil."
  (let ((pos start)
        (rem (max 0 count)))
    (while (and (> rem 0) (setq pos (string-search "\n" source pos)))
      (setq pos (1+ pos) rem (1- rem)))
    (when (= rem 0) pos)))

(defun omnidiff-render--line-starts-to (source max-row)
  "Return vector of 0-based line start char offsets in SOURCE through MAX-ROW+1."
  (let ((starts (list 0))
        (pos 0)
        (r 0)
        (lim (1+ max-row)))
    (while (and (< r lim) (setq pos (string-search "\n" source pos)))
      (setq pos (1+ pos) r (1+ r))
      (push pos starts))
    (vconcat (nreverse starts))))

(defconst omnidiff-render--decl-start-regexp
  (concat "\\`\\(?:async[ \t]+\\)?"
          "\\(?:def\\|class\\|fn\\|pub\\|func\\|function\\|export\\|"
          "struct\\|enum\\|impl\\|trait\\|interface\\|type\\|const\\|"
          "let\\|var\\|namespace\\|module\\|package\\|static\\|inline\\)"
          "[ \t(]")
  "Regexp matching top-level declaration keywords for fontify slicing.")

(defun omnidiff-render--decl-at-p (source start limit)
  "Return non-nil if SOURCE at START before LIMIT begins a declaration."
  (and (< start limit)
       (let ((c (aref source start)))
         (or (= c ?\()
             (and (or (<= ?a c ?z) (<= ?A c ?Z))
                  (let ((eol (or (string-search "\n" source start) limit)))
                    (string-match-p
                     omnidiff-render--decl-start-regexp
                     (substring source start
                                (min eol (+ start 20) limit)))))))))

(defun omnidiff-render--prefix-lexical-safe-p (source limit &optional mode)
  "Return non-nil when SOURCE[0..LIMIT) leaves no unclosed multi-line literal."
  (let ((py-p (or (null mode)
                  (memq mode '(python-mode python-ts-mode elixir-mode julia-mode))))
        (c-blk-p
         (or (null mode)
             (not (memq mode
                        '(emacs-lisp-mode lisp-mode lisp-data-mode scheme-mode
                          clojure-mode python-mode python-ts-mode sh-mode
                          bash-mode yaml-mode yaml-ts-mode toml-ts-mode
                          conf-mode makefile-mode nxml-mode xml-mode))))))
    (and (or (not py-p)
             (cl-loop for delim in '("\"\"\"" "'''")
                      always
                      (let ((pos 0) (cnt 0))
                        (while (and (setq pos (string-search delim source pos))
                                    (< pos limit))
                          (let ((bs 0) (k (1- pos)))
                            (while (and (>= k 0) (= (aref source k) ?\\))
                              (setq bs (1+ bs) k (1- k)))
                            (when (zerop (logand bs 1)) (setq cnt (1+ cnt))))
                          (setq pos (+ pos 3)))
                        (zerop (logand cnt 1)))))
         (or (not c-blk-p)
             (let ((pos 0) (ok t))
               (while (and ok (setq pos (string-search "/*" source pos))
                           (< pos limit))
                 (let ((close (string-search "*/" source (+ pos 2))))
                   (if (and close (< (+ close 2) limit))
                       (setq pos (+ close 2))
                     (setq ok nil))))
               ok)))))

(defun omnidiff-render--pool-buffer (mode)
  "Return a live persistent fontification buffer initialized with MODE."
  (let ((buf (gethash mode omnidiff-render--fontify-pool)))
    (if (buffer-live-p buf)
        buf
      (let ((nb (generate-new-buffer (format " *omnidiff-fontify:%s*" mode)))
            ok)
        (with-current-buffer nb
          (buffer-disable-undo)
          (omnidiff-engine-with-quiet-mode-env
            (ignore-errors (delay-mode-hooks (funcall mode)))
            (setq delayed-mode-hooks nil)
            (when (and (not (eq major-mode 'fundamental-mode))
                       (not (derived-mode-p 'image-mode 'archive-mode 'tar-mode
                                            'doc-view-mode 'pdf-view-mode
                                            'hexl-mode)))
              (ignore-errors (font-lock-mode 1))
              (setq ok t))))
        (if ok
            (puthash mode nb omnidiff-render--fontify-pool)
          (when (buffer-live-p nb) (kill-buffer nb))
          nil)))))

(defun omnidiff-render--extract-face-line (beg end)
  "Copy current buffer text in BEG..END retaining only `face' properties."
  (let ((str (buffer-substring-no-properties beg end))
        (pos beg))
    (while (< pos end)
      (let ((nx (min end
                     (next-single-property-change pos 'face nil end)
                     (next-single-property-change pos 'font-lock-face nil end)))
            (face (or (get-text-property pos 'face)
                      (get-text-property pos 'font-lock-face))))
        (when face
          (put-text-property (- pos beg) (- nx beg) 'face face str))
        (setq pos nx)))
    str))

(defun omnidiff-render--fontify-whole (source)
  "Fontify entire SOURCE in the current pool buffer and return a line vector."
  (widen)
  (erase-buffer)
  (insert source)
  (ignore-errors (font-lock-ensure (point-min) (point-max)))
  (widen)
  (when (= (- (point-max) (point-min)) (length source))
    (let ((ep (if (string-suffix-p "\n" source) (1- (point-max)) (point-max)))
          (pos (point-min))
          lines)
      (goto-char pos)
      (while (search-forward "\n" ep t)
        (push (omnidiff-render--extract-face-line pos (1- (point))) lines)
        (setq pos (point)))
      (vconcat (nreverse (cons (omnidiff-render--extract-face-line pos ep)
                               lines))))))

(defun omnidiff-render--fontify-prefix (source sorted)
  "Fontify SOURCE prefix covering SORTED rows in the current pool buffer."
  (let* ((src-len (length source))
         (max-r (car (last sorted)))
         (end-idx (or (omnidiff-render--walk-lines source 0 (1+ max-r)) src-len))
         (chunk (if (= end-idx src-len) source (substring source 0 end-idx))))
    (widen)
    (erase-buffer)
    (insert chunk)
    (ignore-errors (font-lock-ensure (point-min) (point-max)))
    (widen)
    (when (= (- (point-max) (point-min)) (length chunk))
      (let ((tbl (make-hash-table :test #'eql :size (length sorted)))
            (cur 0))
        (goto-char (point-min))
        (dolist (row sorted tbl)
          (when (> row cur)
            (forward-line (- row cur))
            (setq cur row))
          (puthash row (omnidiff-render--extract-face-line
                        (point) (line-end-position))
                   tbl))))))

(defun omnidiff-render--compute-fontify-slices (source sorted meta lstarts mode)
  "Group SORTED rows into declaration-anchored merged `(ANCHOR HI ROWS)' slices."
  (let ((src-len (length source))
        (ns (length lstarts))
        ivs cur-lo cur-hi cur-rs slices merged)
    (dolist (r sorted)
      (if (and cur-hi (<= (- r cur-hi) 40))
          (progn (setq cur-hi r) (push r cur-rs))
        (when cur-rs (push (list cur-lo cur-hi (nreverse cur-rs)) ivs))
        (setq cur-lo r cur-hi r cur-rs (list r))))
    (when cur-rs (push (list cur-lo cur-hi (nreverse cur-rs)) ivs))
    (dolist (iv (nreverse ivs))
      (pcase-let* ((`(,r-lo ,r-hi ,iv-rs) iv)
                   (ref-min nil))
        (when meta
          (dolist (r iv-rs)
            (when-let* ((m (gethash r meta))
                        (rf (omnidiff-json-row-meta-ref-line m)))
              (when (and (integerp rf) (<= 0 rf r-lo))
                (setq ref-min (if ref-min (min ref-min rf) rf))))))
        (let ((anc
               (if ref-min
                   (max 0 (min ref-min (- r-lo 8)))
                 (or (cl-loop for r downfrom (min r-lo (1- ns))
                              to (max 0 (- r-lo 80))
                              for s0 = (aref lstarts r)
                              for s1 = (if (< (1+ r) ns)
                                           (1- (aref lstarts (1+ r)))
                                         src-len)
                              when (omnidiff-render--decl-at-p source s0 s1)
                              return r)
                     (max 0 (- r-lo 40))))))
          (when (and (> anc 0) (< anc ns)
                     (not (omnidiff-render--prefix-lexical-safe-p
                           source (aref lstarts anc) mode)))
            (setq anc 0))
          (push (list anc r-hi iv-rs) slices))))
    (dolist (sl (nreverse slices) (nreverse merged))
      (if (and merged (<= (car sl) (cadr (car merged))))
          (setf (cadr (car merged)) (max (cadr (car merged)) (cadr sl))
                (caddr (car merged)) (nconc (caddr (car merged)) (caddr sl)))
        (push sl merged)))))

(defun omnidiff-render--fontify-slices (source sorted meta mode)
  "Fontify declaration-scoped slices of SOURCE for SORTED rows."
  (let* ((src-len (length source))
         (max-r (car (last sorted)))
         (lstarts (omnidiff-render--line-starts-to source max-r))
         (ns (length lstarts))
         (slices (omnidiff-render--compute-fontify-slices
                  source sorted meta lstarts mode))
         (tbl (make-hash-table :test #'eql :size (length sorted))))
    (dolist (sl slices tbl)
      (pcase-let* ((`(,anc ,r-hi ,sl-rs) sl)
                   (beg-pos (if (< anc ns) (aref lstarts anc) src-len))
                   (end-pos (if (< (1+ r-hi) ns) (aref lstarts (1+ r-hi)) src-len))
                   (chunk (if (and (= beg-pos 0) (= end-pos src-len))
                              source
                            (substring source beg-pos end-pos))))
        (widen)
        (erase-buffer)
        (insert chunk)
        (ignore-errors (font-lock-ensure (point-min) (point-max)))
        (widen)
        (when (= (- (point-max) (point-min)) (length chunk))
          (let ((cur anc))
            (goto-char (point-min))
            (dolist (row sl-rs)
              (when (> row cur)
                (forward-line (- row cur))
                (setq cur row))
              (puthash row (omnidiff-render--extract-face-line
                            (point) (line-end-position))
                       tbl))))))))

(defun omnidiff-render--fontify-lines (source path-hint
                                              &optional needed-rows raw-lines row-meta)
  "Fontify SOURCE using PATH-HINT's major mode, optionally only NEEDED-ROWS.
Optional RAW-LINES and ROW-META supply pre-split lines and row metadata for
declaration-scoped window slicing on large files."
  (or (when (and (stringp source) (not (string-empty-p source))
                 omnidiff-overview-syntax-highlight
                 (<= (string-bytes source) omnidiff-syntax-highlight-max-bytes)
                 (stringp path-hint) (not (string-empty-p path-hint))
                 (not (string= path-hint "/dev/null")))
        (when-let* ((mode (omnidiff-engine-resolve-major-mode path-hint source))
                    (buf (omnidiff-render--pool-buffer mode)))
          (let* ((src-len (length source))
                 (raw (or raw-lines
                          (and (eq source omnidiff-render--fontify-hint-source)
                               omnidiff-render--fontify-hint-raw)))
                 (meta (or row-meta
                           (and (eq source omnidiff-render--fontify-hint-source)
                                omnidiff-render--fontify-hint-meta)))
                 (sorted (when needed-rows
                           (if (cl-loop for x on needed-rows
                                        always (or (null (cdr x))
                                                   (<= (car x) (cadr x))))
                               needed-rows
                             (sort (copy-sequence needed-rows) #'<)))))
            (with-current-buffer buf
              (omnidiff-engine-with-quiet-mode-env
                (let ((inhibit-read-only t))
                  (unwind-protect
                      (cond
                       ((null sorted) (omnidiff-render--fontify-whole source))
                       ((and (<= src-len 4096) (or (null raw) (<= (length raw) 120)))
                        (omnidiff-render--fontify-prefix source sorted))
                       (t (omnidiff-render--fontify-slices source sorted meta mode)))
                    (widen)
                    (erase-buffer))))))))
      (unless needed-rows (omnidiff-render-split-source-lines source))))

(defun omnidiff-render--make-json-cell (row raw-lines font-map row-meta
                                            &optional row-offset)
  "Construct an `omnidiff-json-line-cell' for 0-based ROW."
  (let* ((off (or row-offset 0))
         (orig (+ row off))
         (meta (and row-meta (gethash row row-meta)))
         (txt (or (and font-map (gethash row font-map)) (aref raw-lines row))))
    (if (null meta)
        (make-omnidiff-json-line-cell :row orig :line (1+ orig) :text txt)
      (make-omnidiff-json-line-cell
       :row orig :line (1+ orig) :text txt
       :op (or (omnidiff-json-row-meta-op meta) 'context)
       :moved (and (omnidiff-json-row-meta-moved meta) t)
       :spans (omnidiff-json-row-meta-spans meta)
       :move-ref (omnidiff-json-row-meta-move-ref meta)
       :ref-line (omnidiff-json-row-meta-ref-line meta)))))

(defun omnidiff-render--merge-row-spans (spans)
  "Sort and coalesce overlapping same-op SPANS by priority and start column."
  (let (res)
    (dolist (s (sort spans
                     (lambda (a b)
                       (let ((pa (omnidiff-theme-op-priority
                                  (omnidiff-json-span-op a)))
                             (pb (omnidiff-theme-op-priority
                                  (omnidiff-json-span-op b)))
                             (sa (omnidiff-json-span-start a))
                             (sb (omnidiff-json-span-start b)))
                         (if (/= pa pb)
                             (< pa pb)
                           (if (/= sa sb)
                               (< sa sb)
                             (< (omnidiff-json-span-end a)
                                (omnidiff-json-span-end b))))))))
      (let ((prev (car res)))
        (if (and prev
                 (eq (omnidiff-json-span-op prev) (omnidiff-json-span-op s))
                 (<= (omnidiff-json-span-start s) (omnidiff-json-span-end prev)))
            (setf (omnidiff-json-span-end prev)
                  (max (omnidiff-json-span-end prev)
                       (omnidiff-json-span-end s)))
          (push s res))))
    (nreverse res)))

(defun omnidiff-render--index-hunks (hunks raw-lines side-sym &optional row-offset)
  "Build row-index hash table mapping 0-based rows to `omnidiff-json-row-meta'."
  (when hunks
    (let* ((off (or row-offset 0))
           (n (length raw-lines))
           (arrow (if (eq side-sym 'before) "→" "←"))
           (tbl (make-hash-table :test #'eql
                                 :size (max 16 (* 2 (length hunks))))))
      (cl-flet ((ensure (r)
                  (or (gethash r tbl)
                      (puthash r (make-omnidiff-json-row-meta) tbl))))
        (dolist (hunk hunks)
          (pcase-let* (((cl-struct omnidiff-json-hunk
                                   operation range move-target reference-line)
                        hunk)
                       (prio (omnidiff-theme-op-priority operation))
                       (sr (omnidiff-json-range-start-row range))
                       (lr (omnidiff-engine-range-last-row range n)))
            (when lr
              (cl-loop for r from sr to lr
                       for m = (ensure r)
                       for cur = (omnidiff-json-row-meta-op m)
                       do (when (or (null cur)
                                    (> prio (omnidiff-theme-op-priority cur)))
                            (setf (omnidiff-json-row-meta-op m) operation))
                       (when (eq operation 'move)
                         (setf (omnidiff-json-row-meta-moved m) t)
                         (when (and (= r sr) move-target
                                    (null (omnidiff-json-row-meta-move-ref m)))
                           (setf (omnidiff-json-row-meta-move-ref m)
                                 (format "%s L%d" arrow
                                         (+ 1 off (omnidiff-json-range-start-row
                                                   move-target))))))
                       (when (and (integerp reference-line)
                                  (null (omnidiff-json-row-meta-ref-line m)))
                         (setf (omnidiff-json-row-meta-ref-line m)
                               reference-line))))
            (dolist (seg (omnidiff-engine-range-line-spans range raw-lines))
              (pcase-let ((`(,row ,sc ,ec) seg))
                (when (and (<= 0 row) (< row n) (< sc ec))
                  (push (make-omnidiff-json-span :start sc :end ec :op operation)
                        (omnidiff-json-row-meta-spans (ensure row)))))))))
      (maphash (lambda (_ meta)
                 (when-let* ((sp (omnidiff-json-row-meta-spans meta)))
                   (setf (omnidiff-json-row-meta-spans meta)
                         (omnidiff-render--merge-row-spans sp))))
               tbl)
      tbl)))

(defun omnidiff-render--compute-visible-rows (b-raw a-raw b-meta a-meta alignment)
  "Compute visible aligned row vectors and context intervals for Overview."
  (let* ((nb (length b-raw))
         (na (length a-raw))
         (anchors (omnidiff-line-alignment-anchors alignment))
         (cb 0) (ca 0)
         (m (+ (cl-loop for (b . a) in anchors
                        sum (+ (max 0 (- b cb) (- a ca))
                               (if (and (< b nb) (< a na)) 1 0))
                        do (setq cb (1+ b) ca (1+ a)))
               (max 0 (- nb cb) (- na ca)))))
    (when (> m 0)
      (let ((brs (make-vector m nil))
            (ars (make-vector m nil))
            (chg (make-bool-vector m nil))
            any (idx 0))
        (setq cb 0 ca 0)
        (cl-labels ((one (v r)
                      (aset v idx r) (aset chg idx t) (setq any t idx (1+ idx)))
                    (pair (br ar)
                      (aset brs idx br) (aset ars idx ar)
                      (when (or (and b-meta (gethash br b-meta))
                                (and a-meta (gethash ar a-meta))
                                (not (equal (aref b-raw br) (aref a-raw ar))))
                        (aset chg idx t) (setq any t))
                      (cl-incf idx))
                    (gap (xb xa)
                      (let ((p (min (max 0 (- xb cb)) (max 0 (- xa ca)))))
                        (dotimes (k p) (pair (+ cb k) (+ ca k)))
                        (cl-loop for br from (+ cb p) below xb do (one brs br))
                        (cl-loop for ar from (+ ca p) below xa do (one ars ar)))))
          (dolist (b anchors)
            (gap (car b) (cdr b))
            (when (and (< (car b) nb) (< (cdr b) na))
              (pair (car b) (cdr b)))
            (setq cb (1+ (car b)) ca (1+ (cdr b))))
          (gap nb na))
        (when any
          (let ((keep (make-bool-vector m nil))
                (ctx (max 0 omnidiff-overview-context-lines))
                ivs bv av (i 0) (skip 0))
            (dotimes (k m)
              (when (aref chg k)
                (cl-loop for j from (max 0 (- k ctx)) to (min (1- m) (+ k ctx))
                         do (aset keep j t))))
            (while (< i m)
              (if (not (aref keep i))
                  (setq skip (1+ skip) i (1+ i))
                (let ((hs i))
                  (while (and (< i m) (aref keep i))
                    (when-let* ((br (aref brs i))) (push br bv))
                    (when-let* ((ar (aref ars i))) (push ar av))
                    (cl-incf i))
                  (push (list hs i skip) ivs)
                  (setq skip 0))))
            (list brs ars chg (nreverse ivs) (nreverse bv) (nreverse av))))))))

(defun omnidiff-render--shift-hunks (hunks delta)
  "Return copies of HUNKS with row coordinates shifted down by DELTA."
  (if (or (null hunks) (= delta 0))
      hunks
    (cl-flet ((shift-r (r)
                (when r
                  (make-omnidiff-json-range
                   :start-row (- (omnidiff-json-range-start-row r) delta)
                   :start-col (omnidiff-json-range-start-col r)
                   :end-row (- (omnidiff-json-range-end-row r) delta)
                   :end-col (omnidiff-json-range-end-col r)))))
      (mapcar (lambda (h)
                (pcase-let (((cl-struct omnidiff-json-hunk
                                        operation range move-target reference-line)
                             h))
                  (make-omnidiff-json-hunk
                   :operation operation :range (shift-r range)
                   :move-target (shift-r move-target)
                   :reference-line reference-line)))
              hunks))))

(defun omnidiff-render--hunk-row-extents (b-hunks a-hunks)
  "Return `(MIN-ROW MAX-B MAX-A)' across B-HUNKS and A-HUNKS."
  (let ((min-row most-positive-fixnum) max-b max-a)
    (dolist (h b-hunks)
      (let ((r (omnidiff-json-hunk-range h))
            (mt (omnidiff-json-hunk-move-target h)))
        (setq min-row (min min-row (omnidiff-json-range-start-row r))
              max-b (if max-b
                        (max max-b (omnidiff-json-range-end-row r))
                      (omnidiff-json-range-end-row r)))
        (when mt
          (setq min-row (min min-row (omnidiff-json-range-start-row mt))
                max-a (if max-a
                          (max max-a (omnidiff-json-range-end-row mt))
                        (omnidiff-json-range-end-row mt))))))
    (dolist (h a-hunks)
      (let ((r (omnidiff-json-hunk-range h))
            (mt (omnidiff-json-hunk-move-target h)))
        (setq min-row (min min-row (omnidiff-json-range-start-row r))
              max-a (if max-a
                        (max max-a (omnidiff-json-range-end-row r))
                      (omnidiff-json-range-end-row r)))
        (when mt
          (setq min-row (min min-row (omnidiff-json-range-start-row mt))
                max-b (if max-b
                          (max max-b (omnidiff-json-range-end-row mt))
                        (omnidiff-json-range-end-row mt))))))
    (list min-row max-b max-a)))

(defun omnidiff-render--trim-bounds (b-src a-src b-hunks a-hunks ctx)
  "Compute `(PRE-LINES PRE-OFF B-SUF-OFF A-SUF-OFF SUF-LINES)' trim bounds or nil."
  (let ((blen (length b-src)) (alen (length a-src)))
    (when (and (> (min blen alen) 4096) (or b-hunks a-hunks))
      (pcase-let ((`(,min-row ,max-b ,max-a)
                   (omnidiff-render--hunk-row-extents b-hunks a-hunks)))
        (when (< min-row most-positive-fixnum)
          (let* ((cmp (compare-strings b-src 0 nil a-src 0 nil))
                 (cp (if (eq cmp t) blen (1- (abs cmp))))
                 (max-pre (max 0 (- min-row ctx 1)))
                 (lim (min cp (1- blen) (1- alen)))
                 (pre-lines 0) (pre-off 0))
            (when (and (> cp 1024) (> max-pre 0) (> lim 0))
              (let ((pos 0) (cnt 0) (off 0) d-cnt d-off
                    (d-lo (max 0 (- max-pre 40))))
                (while (and (< cnt max-pre)
                            (setq pos (string-search "\n" b-src pos))
                            (< pos lim))
                  (setq cnt (1+ cnt) off (1+ pos) pos off)
                  (when (and (>= cnt d-lo) (< off lim)
                             (omnidiff-render--decl-at-p b-src off lim))
                    (setq d-cnt cnt d-off off)))
                (if (and d-cnt (> d-cnt 0))
                    (setq pre-lines d-cnt pre-off d-off)
                  (setq pre-lines cnt pre-off off))))
            (let* ((b-off1 (omnidiff-render--walk-lines
                            b-src pre-off (- (+ (or max-b min-row) ctx 2) pre-lines)))
                   (a-off1 (omnidiff-render--walk-lines
                            a-src pre-off (- (+ (or max-a min-row) ctx 2) pre-lines)))
                   (b-suf blen) (a-suf alen) (suf-lines 0))
              (when (and b-off1 a-off1)
                (let ((slen (min (- blen b-off1) (- alen a-off1))))
                  (when (> slen 128)
                    (let ((bs (- blen slen)) (as (- alen slen)))
                      (when (and (> bs pre-off) (> as pre-off)
                                 (= (aref b-src (1- bs)) ?\n)
                                 (= (aref a-src (1- as)) ?\n)
                                 (eq (compare-strings b-src bs blen a-src as alen) t))
                        (setq b-suf bs a-suf as
                              suf-lines (omnidiff-render--count-lines
                                         b-src bs blen)))))))
              (when (or (> pre-lines 0) (> suf-lines 0))
                (list pre-lines pre-off b-suf a-suf suf-lines)))))))))

(defun omnidiff-render--read-plan-source (src disk-path enc)
  "Resolve source string SRC or decode DISK-PATH using ENC."
  (cond
   ((stringp src) src)
   ((and (stringp disk-path) (not (string-empty-p disk-path))
         (not (string= disk-path "/dev/null"))
         (file-readable-p disk-path) (not (file-directory-p disk-path)))
    (or (ignore-errors (omnidiff-engine-read-file-decoded disk-path enc)) ""))
   (t "")))

(defun omnidiff-render--try-trimmed-window (b-src a-src bs as ctx)
  "Attempt prefix/suffix window trimming; return state plist or nil."
  (when-let* ((trim (omnidiff-render--trim-bounds
                     b-src a-src
                     (omnidiff-json-side-hunks bs)
                     (omnidiff-json-side-hunks as)
                     ctx)))
    (pcase-let* ((`(,pl ,po ,b-suf ,a-suf ,sl) trim)
                 (bw-src (substring b-src po b-suf))
                 (aw-src (substring a-src po a-suf))
                 (bw-raw (omnidiff-render-split-source-lines bw-src))
                 (aw-raw (omnidiff-render-split-source-lines aw-src))
                 (b-sh (omnidiff-render--shift-hunks
                        (omnidiff-json-side-hunks bs) pl))
                 (a-sh (omnidiff-render--shift-hunks
                        (omnidiff-json-side-hunks as) pl))
                 (bm (omnidiff-render--index-hunks b-sh bw-raw 'before pl))
                 (am (omnidiff-render--index-hunks a-sh aw-raw 'after pl))
                 (nd-w (make-omnidiff-json-diff
                        :before (make-omnidiff-json-side
                                 :path (omnidiff-json-side-path bs) :hunks b-sh)
                        :after (make-omnidiff-json-side
                                :path (omnidiff-json-side-path as) :hunks a-sh)))
                 (wvis (omnidiff-render--compute-visible-rows
                        bw-raw aw-raw bm am
                        (omnidiff-engine-compute-alignment bw-raw aw-raw nd-w)))
                 (chg (and wvis (nth 2 wvis)))
                 (m (if chg (length chg) 0))
                 (edge-bad
                  (and chg
                       (or (and (> pl 0)
                                (cl-loop for k below (min m ctx)
                                         thereis (aref chg k)))
                           (and (> sl 0)
                                (cl-loop for k from (max 0 (- m ctx)) below m
                                         thereis (aref chg k)))))))
      (unless edge-bad
        (list :pre-lines pl :pre-off po :suf-lines sl
              :b-fsrc bw-src :a-fsrc aw-src
              :b-raw bw-raw :a-raw aw-raw
              :b-meta bm :a-meta am :vis wvis
              :max-line (max (+ pl (length bw-raw) sl)
                             (+ pl (length aw-raw) sl)))))))

(defun omnidiff-render--extract-hunk-scope (rows getter win-lines full-src
                                                 total-lines pre-lines)
  "Resolve enclosing `omnidiff-scope-item' for hunk ROWS via GETTER."
  (let (first-row ref-row)
    (dolist (row rows)
      (when-let* ((cell (funcall getter row)))
        (unless first-row (setq first-row (omnidiff-json-line-cell-row cell)))
        (when (and (null ref-row)
                   (integerp (omnidiff-json-line-cell-ref-line cell)))
          (setq ref-row (omnidiff-json-line-cell-ref-line cell)))))
    (when (and (integerp ref-row) (integerp first-row)
               (<= 0 ref-row) (< ref-row first-row) (< ref-row total-lines))
      (let* ((wi (- ref-row pre-lines))
             (raw-txt (if (and (<= 0 wi) (< wi (length win-lines)))
                          (aref win-lines wi)
                        (omnidiff-render--nth-line full-src ref-row)))
             (txt (and raw-txt (string-trim raw-txt))))
        (when (and txt (not (string-empty-p txt)))
          (make-omnidiff-scope-item :line (1+ ref-row) :text txt))))))

(defun omnidiff-render--fontify-plan-side (win-src full-src hint rows win-raw
                                                   win-meta pre-lines lex-safe)
  "Fontify needed ROWS for one side of a render plan."
  (when rows
    (if (or (> (string-bytes full-src) omnidiff-syntax-highlight-max-bytes)
            (and (> pre-lines 0) (not lex-safe)))
        (let* ((orig-rows (mapcar (lambda (r) (+ r pre-lines)) rows))
               (res (omnidiff-render--fontify-lines full-src hint orig-rows)))
          (when (hash-table-p res)
            (let ((mapped (make-hash-table :test #'eql
                                           :size (hash-table-count res))))
              (maphash (lambda (k v) (puthash (- k pre-lines) v mapped)) res)
              mapped)))
      (let ((omnidiff-render--fontify-hint-source win-src)
            (omnidiff-render--fontify-hint-raw win-raw)
            (omnidiff-render--fontify-hint-meta win-meta))
        (omnidiff-render--fontify-lines win-src hint rows)))))

(defun omnidiff-render--tally-cell-stats (cell vec)
  "Accumulate line range and op counters from CELL into 6-element VEC."
  (when cell
    (let ((ln (omnidiff-json-line-cell-line cell)))
      (aset vec 0 (if (aref vec 0) (min (aref vec 0) ln) ln))
      (aset vec 1 (if (aref vec 1) (max (aref vec 1) ln) ln)))
    (pcase (omnidiff-json-line-cell-op cell)
      ('insert (cl-incf (aref vec 2)))
      ('delete (cl-incf (aref vec 3)))
      ('update (cl-incf (aref vec 4))))
    (when (omnidiff-json-line-cell-moved cell)
      (cl-incf (aref vec 5)))))

(defun omnidiff-render--assemble-plan (vis b-raw a-raw b-meta a-meta bf af
                                           b-src a-src pre-lines suf-lines max-line)
  "Build `omnidiff-json-render-plan' from visible intervals and fontified maps."
  (pcase-let* ((`(,brs ,ars ,chg ,ivs _ _) vis)
               (b-total (+ pre-lines (length b-raw) suf-lines))
               (a-total (+ pre-lines (length a-raw) suf-lines))
               (hunks nil) (ta 0) (tr 0) (tlu 0) (tru 0) (tlm 0) (trm 0))
    (dolist (iv ivs)
      (pcase-let* ((`(,hs ,he ,skip) iv)
                   (eff-skip (if (null hunks) (+ pre-lines skip) skip))
                   (hrows nil)
                   (lc (vector nil nil 0 0 0 0))
                   (rc (vector nil nil 0 0 0 0)))
        (cl-loop for i from hs below he
                 for br = (aref brs i)
                 for ar = (aref ars i)
                 for left = (when br
                              (omnidiff-render--make-json-cell
                               br b-raw bf b-meta pre-lines))
                 for right = (when ar
                               (omnidiff-render--make-json-cell
                                ar a-raw af a-meta pre-lines))
                 do (omnidiff-render--tally-cell-stats left lc)
                 (omnidiff-render--tally-cell-stats right rc)
                 (push (make-omnidiff-json-aligned-row
                        :left left :right right
                        :changed-p (and (aref chg i) t))
                       hrows))
        (let ((ha (+ (aref lc 2) (aref rc 2)))
              (hr (+ (aref lc 3) (aref rc 3))))
          (setq hrows (nreverse hrows)
                ta (+ ta ha) tr (+ tr hr)
                tlu (+ tlu (aref lc 4)) tru (+ tru (aref rc 4))
                tlm (+ tlm (aref lc 5)) trm (+ trm (aref rc 5)))
          (push (make-omnidiff-json-overview-hunk
                 :start-line (or (aref rc 0) (aref lc 0))
                 :end-line (or (aref rc 1) (aref lc 1))
                 :gap-text (when (> eff-skip 0)
                             (format "%d unchanged %s" eff-skip
                                     (if (= eff-skip 1) "line" "lines")))
                 :scope (or (omnidiff-render--extract-hunk-scope
                             hrows #'omnidiff-json-aligned-row-right
                             a-raw a-src a-total pre-lines)
                            (omnidiff-render--extract-hunk-scope
                             hrows #'omnidiff-json-aligned-row-left
                             b-raw b-src b-total pre-lines))
                 :added ha :removed hr
                 :updated (max (aref lc 4) (aref rc 4))
                 :moved (max (aref lc 5) (aref rc 5))
                 :rows hrows)
                hunks))))
    (make-omnidiff-json-render-plan
     :hunks (nreverse hunks) :added ta :removed tr
     :updated (max tlu tru) :moved (max tlm trm) :max-line max-line)))

(defun omnidiff-render--build-json-plan (file json-diff)
  "Build an `omnidiff-json-render-plan' for FILE and JSON-DIFF."
  (pcase-let* (((cl-struct omnidiff-file
                           path target-path before-source after-source
                           before-disk-path after-disk-path)
                file)
               (bs (or (omnidiff-json-diff-before json-diff)
                       (make-omnidiff-json-side)))
               (as (or (omnidiff-json-diff-after json-diff)
                       (make-omnidiff-json-side)))
               (nd (if (and (omnidiff-json-diff-before json-diff)
                            (omnidiff-json-diff-after json-diff))
                       json-diff
                     (make-omnidiff-json-diff :before bs :after as)))
               (b-src (omnidiff-render--read-plan-source
                       before-source before-disk-path
                       (omnidiff-json-side-encoding bs)))
               (a-src (omnidiff-render--read-plan-source
                       after-source after-disk-path
                       (omnidiff-json-side-encoding as)))
               (b-hs (omnidiff-json-side-hunks bs))
               (a-hs (omnidiff-json-side-hunks as)))
    (if (and (null b-hs) (null a-hs) (string= b-src a-src))
        (make-omnidiff-json-render-plan
         :hunks nil :max-line (omnidiff-render--count-lines b-src 0 (length b-src)))
      (let* ((ctx (max 0 omnidiff-overview-context-lines))
             (tw (omnidiff-render--try-trimmed-window b-src a-src bs as ctx))
             (pre-lines (if tw (plist-get tw :pre-lines) 0))
             (pre-off (if tw (plist-get tw :pre-off) 0))
             (suf-lines (if tw (plist-get tw :suf-lines) 0))
             (b-fsrc (if tw (plist-get tw :b-fsrc) b-src))
             (a-fsrc (if tw (plist-get tw :a-fsrc) a-src))
             (b-raw (or (plist-get tw :b-raw)
                        (omnidiff-render-split-source-lines b-src)))
             (a-raw (or (plist-get tw :a-raw)
                        (omnidiff-render-split-source-lines a-src)))
             (max-line (or (plist-get tw :max-line)
                           (max (length b-raw) (length a-raw))))
             (b-meta (if tw (plist-get tw :b-meta)
                       (omnidiff-render--index-hunks b-hs b-raw 'before)))
             (a-meta (if tw (plist-get tw :a-meta)
                       (omnidiff-render--index-hunks a-hs a-raw 'after)))
             (vis (if tw (plist-get tw :vis)
                    (omnidiff-render--compute-visible-rows
                     b-raw a-raw b-meta a-meta
                     (omnidiff-engine-compute-alignment b-raw a-raw nd)))))
        (if (null vis)
            (make-omnidiff-json-render-plan :hunks nil :max-line max-line)
          (let* ((b-hint (omnidiff-engine-pick-path-hint
                          path target-path (omnidiff-json-side-path bs)))
                 (a-hint (omnidiff-engine-pick-path-hint
                          target-path path (omnidiff-json-side-path as)))
                 (b-mode (and (> pre-lines 0)
                              (omnidiff-engine-resolve-major-mode
                               (or b-hint a-hint "") b-src)))
                 (lex-safe (or (= pre-lines 0)
                               (omnidiff-render--prefix-lexical-safe-p
                                b-src pre-off b-mode)))
                 (bf (omnidiff-render--fontify-plan-side
                      b-fsrc b-src b-hint (nth 4 vis) b-raw b-meta
                      pre-lines lex-safe))
                 (af (omnidiff-render--fontify-plan-side
                      a-fsrc a-src a-hint (nth 5 vis) a-raw a-meta
                      pre-lines lex-safe)))
            (omnidiff-render--assemble-plan
             vis b-raw a-raw b-meta a-meta bf af
             b-src a-src pre-lines suf-lines max-line)))))))

(defun omnidiff-render--get-plan (file json-diff &optional cached-only)
  "Return cached or freshly computed `omnidiff-json-render-plan' for FILE."
  (let ((cached (omnidiff-file-json-render-plan file))
        (ckey (omnidiff-file-json-render-plan-key file))
        (key (list json-diff
                   (and omnidiff-overview-syntax-highlight t)
                   omnidiff-syntax-highlight-max-bytes
                   omnidiff-overview-context-lines
                   omnidiff-alignment-max-lines)))
    (cond
     ((and cached (consp ckey)
           (eq (car ckey) json-diff)
           (equal (cdr ckey) (cdr key)))
      cached)
     (cached-only nil)
     (t
      (let ((plan (omnidiff-render--build-json-plan file json-diff)))
        (setf (omnidiff-file-json-render-plan file) plan
              (omnidiff-file-json-render-plan-key file) key)
        plan)))))

(defun omnidiff-render--apply-source-token-spans (text spans)
  "Overlay token SPANS onto a fresh copy of source TEXT before tab expansion."
  (let* ((str (if (string-suffix-p "\r" text)
                  (substring text 0 -1)
                (copy-sequence text)))
         (len (length str)))
    (dolist (sp spans str)
      (let ((start (max 0 (omnidiff-json-span-start sp)))
            (end (min len (omnidiff-json-span-end sp))))
        (when (< start end)
          (add-face-text-property
           start end
           (omnidiff-theme-dual-token-face (omnidiff-json-span-op sp))
           nil str))))))

(defun omnidiff-render--expand-display-tabs (str)
  "Expand literal TAB characters in STR to face-preserving space runs."
  (if (not (string-search "\t" str))
      str
    (let ((len (length str))
          (tw (or (and (integerp omnidiff-overview-tab-width)
                       (> omnidiff-overview-tab-width 0)
                       omnidiff-overview-tab-width)
                  (and (integerp tab-width) (> tab-width 0) tab-width)
                  4))
          (pos 0) (col 0) parts)
      (while (< pos len)
        (if-let* ((tab (string-search "\t" str pos)))
            (let* ((seg (when (> tab pos) (substring str pos tab)))
                   (c (+ col (if seg (omnidiff-render--display-width seg) 0)))
                   (n (- tw (mod c tw)))
                   (sp (make-string n ?\s)))
              (when seg (push seg parts))
              (when-let* ((face (get-text-property tab 'face str)))
                (put-text-property 0 n 'face face sp))
              (push sp parts)
              (setq col (+ c n) pos (1+ tab)))
          (push (substring str pos) parts)
          (setq pos len)))
      (apply #'concat (nreverse parts)))))

(defun omnidiff-render--cell-text (cell)
  "Decorate changed spans on CELL's fontified source text and expand tabs."
  (omnidiff-render--expand-display-tabs
   (omnidiff-render--apply-source-token-spans
    (omnidiff-json-line-cell-text cell)
    (omnidiff-json-line-cell-spans cell))))

(defun omnidiff-render--row-props (old-line new-line)
  "Return text properties describing OLD-LINE and NEW-LINE source coordinates."
  (nconc (list 'omnidiff-line (or new-line old-line)
               'omnidiff-side (cond ((and old-line new-line) 'both)
                                    (new-line 'after)
                                    (old-line 'before)))
         (when old-line (list 'omnidiff-old-line old-line))
         (when new-line (list 'omnidiff-new-line new-line))))

(defun omnidiff-render--insert-hunk (hunk num-width idx total)
  "Insert unified HUNK, number IDX of TOTAL, with NUM-WIDTH digit gutters."
  (pcase-let* (((cl-struct omnidiff-json-overview-hunk
                           start-line end-line added removed updated moved
                           gap-text scope rows)
                hunk)
               (rstr (cond ((and start-line end-line (/= start-line end-line))
                            (format "L%d-%d" start-line end-line))
                           (start-line (format "L%d" start-line))
                           (t "hunk")))
               (hdr (omnidiff-render--insert-hunk-header
                     rstr added removed updated moved gap-text scope idx total))
               (body-start (point))
               (old-fmt (format " %%%dd" num-width))
               (new-fmt (format " %%%dd " num-width))
               (old-blank (make-string (1+ num-width) ?\s))
               (new-blank (make-string (+ num-width 2) ?\s))
               (pending nil))
    (cl-labels
        ((emit (cell old new fallback)
           (let* ((beg (point))
                  (op (omnidiff-json-line-cell-op cell))
                  (style (omnidiff-render--op-style
                          (if (eq op 'context) fallback op)
                          (omnidiff-json-line-cell-moved cell)))
                  (nums (concat (if old (format old-fmt old) old-blank)
                                (if new (format new-fmt new) new-blank))))
             (insert (propertize nums 'face (omnidiff-op-style-gutter-face style))
                     (omnidiff-op-style-rail-sign-str style)
                     (omnidiff-render--cell-text cell))
             (when-let* ((ref (omnidiff-json-line-cell-move-ref cell)))
               (insert (propertize (concat "  " ref)
                                   'face 'omnidiff-moved-indicator)))
             (insert "\n")
             (add-text-properties beg (point)
                                  (omnidiff-render--row-props old new))))
         (flush ()
           (setq pending (nreverse pending))
           (dolist (row pending)
             (when-let* ((left (omnidiff-json-aligned-row-left row)))
               (emit left (omnidiff-json-line-cell-line left) nil
                     (if (omnidiff-json-aligned-row-right row) 'update 'delete))))
           (dolist (row pending)
             (when-let* ((right (omnidiff-json-aligned-row-right row)))
               (emit right nil (omnidiff-json-line-cell-line right)
                     (if (omnidiff-json-aligned-row-left row) 'update 'insert))))
           (setq pending nil)))
      (dolist (row rows)
        (pcase-let (((cl-struct omnidiff-json-aligned-row left right changed-p) row))
          (if (and left right (not changed-p))
              (progn
                (flush)
                (emit right
                      (omnidiff-json-line-cell-line left)
                      (omnidiff-json-line-cell-line right)
                      'context))
            (push row pending))))
      (flush))
    (omnidiff-render--finish-hunk hdr body-start start-line)))

(defun omnidiff-render--insert-body (file num-width &optional json-plan hunk-offset)
  "Insert text hunks or diagnostic note body for FILE with NUM-WIDTH gutter."
  (pcase-let* (((cl-struct omnidiff-file old-mode new-mode json-diff note) file)
               (mchg (omnidiff-render--mode-changed-p file))
               (bin (omnidiff-engine-file-binary-p file))
               (slbl (omnidiff-engine-summary-label
                      (omnidiff-engine-file-summary file)))
               (plan (or json-plan
                         (and json-diff
                              (not (omnidiff-render--binary-without-hunks-p
                                    json-diff bin))
                              (omnidiff-render--get-plan file json-diff))))
               (hunks (and plan (omnidiff-json-render-plan-hunks plan)))
               (off (or hunk-offset 0))
               (nw (max num-width
                        (if plan
                            (length (number-to-string
                                     (max 1 (omnidiff-json-render-plan-max-line
                                             plan))))
                          0))))
    (cond
     (hunks
      (let ((tot (+ off (length hunks)))
            (idx off))
        (dolist (h hunks)
          (omnidiff-render--insert-hunk h nw (cl-incf idx) tot))))
     ((or note mchg bin (and json-diff slbl))
      (let ((msg (cond ((and mchg
                             (or (null note)
                                 (string= note "No changes - files are identical")))
                        (format "Mode changed: %s → %s" old-mode new-mode))
                       (note note)
                       (bin "Binary files differ")
                       (slbl (concat (upcase (substring slbl 0 1))
                                     (substring slbl 1)))
                       (t "No changes")))
            (ns (point)))
        (insert (propertize (concat (make-string (+ nw 2) ?\s) msg "\n")
                            'face 'omnidiff-gap))
        (put-text-property ns (min (1+ ns) (point)) 'omnidiff-hunk t))))))

(defun omnidiff-render--install-deferred-hooks ()
  "Install buffer-local hooks to materialize deferred overlays on demand."
  (add-hook 'window-scroll-functions #'omnidiff-render--on-window-scroll nil t)
  (add-hook 'post-command-hook #'omnidiff-render--on-post-command nil t)
  (add-hook 'isearch-mode-hook #'omnidiff-render--on-isearch nil t))

(defun omnidiff-render--clear-deferred-hooks ()
  "Remove buffer-local deferred materialization hooks when none remain."
  (setq omnidiff-render--deferred-overlays nil)
  (remove-hook 'window-scroll-functions #'omnidiff-render--on-window-scroll t)
  (remove-hook 'post-command-hook #'omnidiff-render--on-post-command t)
  (remove-hook 'isearch-mode-hook #'omnidiff-render--on-isearch t))

(defun omnidiff-render--prune-deferred ()
  "Prune stale deferred overlays and return the live sorted list."
  (let (live)
    (dolist (ov omnidiff-render--deferred-overlays)
      (cond ((or (not (overlayp ov))
                 (not (overlay-buffer ov))
                 (not (overlay-get ov 'omnidiff-lazy-file)))
             nil)
            ((overlay-get ov 'invisible)
             (overlay-put ov 'omnidiff-deferred-viewport nil))
            (t (push ov live))))
    (if live
        (setq omnidiff-render--deferred-overlays
              (sort live (lambda (a b) (< (overlay-start a) (overlay-start b)))))
      (omnidiff-render--clear-deferred-hooks)
      nil)))

(defun omnidiff-render--materialize-ov-list (ovs)
  "Materialize OVS synchronously in one batch without re-deferring."
  (when ovs
    (let ((omnidiff-render--in-batch-unfold t)
          (omnidiff-render-defer-offscreen-p nil)
          (omnidiff-render--eager-set nil))
      (omnidiff-render--with-width-cache t
        (dolist (ov ovs)
          (omnidiff-render-materialize-file-overlay ov))))
    (omnidiff-render--prune-deferred)))

(defun omnidiff-render-materialize-all-deferred ()
  "Materialize all remaining deferred unfolded overlays in current buffer."
  (when omnidiff-render--deferred-overlays
    (when-let* ((live (omnidiff-render--prune-deferred)))
      (omnidiff-render--materialize-ov-list live))))

(defun omnidiff-render--materialize-viewport (lo hi &optional prefer-end)
  "Materialize deferred overlays intersecting [LO, HI], capped to one batch.
When PREFER-END is non-nil, prioritize overlays nearest HI."
  (when-let* ((live (omnidiff-render--prune-deferred)))
    (let* ((hits (cl-remove-if-not
                  (lambda (ov)
                    (and (<= lo (overlay-end ov)) (<= (overlay-start ov) hi)))
                  live))
           (n (length hits))
           (cap (+ omnidiff-render-viewport-eager-cards 2))
           (batch (cond ((<= n cap) hits)
                        (prefer-end (nthcdr (- n cap) hits))
                        (t (cl-subseq hits 0 cap)))))
      (when batch
        (omnidiff-render--materialize-ov-list batch)))))

(defun omnidiff-render--on-window-scroll (win new-start)
  "Materialize deferred file cards scrolled near WIN starting at NEW-START."
  (let ((buf (and (window-live-p win) (window-buffer win))))
    (when (and (buffer-live-p buf)
               (buffer-local-value 'omnidiff-render--deferred-overlays buf))
      (with-current-buffer buf
        (let* ((est-end (or (ignore-errors (window-end win nil))
                            (+ new-start (* (max 20 (window-body-height win)) 80))))
               (lo (max (point-min) (- new-start 1200)))
               (hi (min (point-max) (+ (max new-start est-end) 2400))))
          (omnidiff-render--materialize-viewport lo hi))))))

(defun omnidiff-render--on-post-command ()
  "Materialize deferred file cards near point or the active window."
  (when omnidiff-render--deferred-overlays
    (let* ((pt (point))
           (win (get-buffer-window (current-buffer) t))
           (near-eof (<= (- (point-max) pt) 600)))
      (omnidiff-render--materialize-viewport
       (max (point-min) (- pt 1000)) (min (point-max) (+ pt 2000)) near-eof)
      (when (and omnidiff-render--deferred-overlays (window-live-p win))
        (let* ((ws (window-start win))
               (we (or (ignore-errors (window-end win nil)) (+ ws 2000))))
          (when (or (< pt ws) (> pt we))
            (omnidiff-render--materialize-viewport
             (max (point-min) (- ws 1000)) (min (point-max) (+ we 2000)))))))))

(defun omnidiff-render--on-isearch ()
  "Materialize all deferred file cards when incremental search starts."
  (omnidiff-render-materialize-all-deferred))

(defun omnidiff-render--materialize-for-nav (dir)
  "Materialize the next deferred card in direction DIR before hunk navigation."
  (when omnidiff-render--deferred-overlays
    (when-let* ((live (omnidiff-render--prune-deferred)))
      (let* ((pt (point))
             (fwd (> dir 0))
             (next-hunk
              (save-excursion
                (when (get-text-property pt 'omnidiff-hunk)
                  (if fwd
                      (goto-char (or (next-single-property-change
                                      pt 'omnidiff-hunk)
                                     (point-max)))
                    (when (and (> pt (point-min))
                               (get-text-property (1- pt) 'omnidiff-hunk))
                      (goto-char (or (previous-single-property-change
                                      pt 'omnidiff-hunk)
                                     (point-min))))))
                (cl-loop for m = (if fwd
                                     (text-property-search-forward 'omnidiff-hunk)
                                   (text-property-search-backward 'omnidiff-hunk))
                         while m
                         unless (invisible-p (prop-match-beginning m))
                         return (prop-match-beginning m))))
             (cands (if fwd
                        (cl-remove-if-not
                         (lambda (ov)
                           (and (> (overlay-end ov) pt)
                                (or (null next-hunk)
                                    (< (overlay-start ov) next-hunk))))
                         live)
                      (reverse
                       (cl-remove-if-not
                        (lambda (ov)
                          (and (< (overlay-start ov) pt)
                               (or (null next-hunk)
                                   (> (overlay-end ov) next-hunk))))
                        live)))))
        (when cands
          (omnidiff-render--materialize-ov-list
           (cl-subseq cands 0 (min 3 (length cands)))))))))

(defun omnidiff-render-prepare-hunk-jump (dir)
  "Materialize pending deferred cards in direction DIR before hunk navigation."
  (when omnidiff-render--deferred-overlays
    (omnidiff-render--materialize-for-nav dir)))

(defun omnidiff-render-materialize-file-overlay (ov)
  "Materialize deferred JSON body inside file-body overlay OV, if pending."
  (when-let* ((_ (and (overlayp ov) (overlay-buffer ov)))
              (file (overlay-get ov 'omnidiff-lazy-file)))
    (if (and omnidiff-render-defer-offscreen-p
             (not (and omnidiff-render--eager-set
                       (gethash ov omnidiff-render--eager-set))))
        (with-current-buffer (overlay-buffer ov)
          (unless (overlay-get ov 'omnidiff-deferred-viewport)
            (overlay-put ov 'omnidiff-deferred-viewport t)
            (unless omnidiff-render--deferred-overlays
              (omnidiff-render--install-deferred-hooks))
            (push ov omnidiff-render--deferred-overlays)))
      (let ((buf (overlay-buffer ov))
            (nw (or (overlay-get ov 'omnidiff-lazy-num-width) 4)))
        (overlay-put ov 'omnidiff-lazy-file nil)
        (overlay-put ov 'omnidiff-lazy-num-width nil)
        (overlay-put ov 'omnidiff-deferred-viewport nil)
        (with-current-buffer buf
          (let* ((start (overlay-start ov))
                 (tail (- (overlay-end ov) start))
                 (bend start))
            (omnidiff-render--with-width-cache t
              (omnidiff-engine-with-silent-edit t start start bend 0
                (save-excursion
                  (goto-char start)
                  (omnidiff-render--insert-body file nw)
                  (setq bend (point))
                  (add-text-properties
                   start bend
                   (list 'omnidiff-file (omnidiff-file-target-path file)
                         'omnidiff-file-obj file))
                  (move-overlay ov start (+ bend tail)))))))))))

(defun omnidiff-render-container-family-label (family)
  "Return human-readable label for container FAMILY symbol."
  (or (cdr (assq family '((archives . "Archive")
                          (documents . "Document")
                          (fonts . "Font")
                          (cursors . "Cursor")
                          (catalogs . "Catalog"))))
      (capitalize (string-replace "-" " " (symbol-name (or family 'container))))))

(defun omnidiff-render--container-counts (container)
  "Return `(CHANGED ADDED REMOVED UNCHANGED)' member counts for CONTAINER."
  (let ((chg 0) (add 0) (rem 0)
        (unc (omnidiff-json-container-unchanged container)))
    (dolist (m (omnidiff-json-container-members container) (list chg add rem unc))
      (pcase (omnidiff-json-container-member-status m)
        ('changed (cl-incf chg))
        ('added (cl-incf add))
        ('removed (cl-incf rem))
        ('same (cl-incf unc))))))

(defun omnidiff-render--format-picture-detail (pic)
  "Format human-readable summary string for `omnidiff-picture' PIC."
  (pcase-let* (((cl-struct omnidiff-picture
                           comparison before after changed-pct
                           region-count raw-comparison)
                pic)
               (pct (or changed-pct 0.0))
               (reg (format "%d %s" region-count
                            (if (= region-count 1) "region" "regions")))
               (dims (when (and before after)
                       (format "%d×%d → %d×%d"
                               (omnidiff-picture-info-width before)
                               (omnidiff-picture-info-height before)
                               (omnidiff-picture-info-width after)
                               (omnidiff-picture-info-height after)))))
    (pcase comparison
      ('identical "identical pixels")
      ('pixels (format "%.1f%% pixels changed (%s)" pct reg))
      ('resized-scaled
       (format "resized%s, %.1f%% changed (%s)"
               (if dims (concat " " dims) "") pct reg))
      ('resized (if dims (format "resized %s" dims) "resized"))
      ('one-sided
       (if-let* ((info (or after before)))
           (format "%s %d×%d"
                   (omnidiff-picture-info-format info)
                   (omnidiff-picture-info-width info)
                   (omnidiff-picture-info-height info))
         "image"))
      (_ (or raw-comparison "image changed")))))

(defun omnidiff-render-format-container-detail (kind detail)
  "Format human-readable member detail string from KIND and DETAIL."
  (cl-flet ((pg (k) (or (plist-get detail k) 0)))
    (pcase kind
      ((or 'picture 'content)
       (cond
        ((omnidiff-picture-p detail)
         (omnidiff-render--format-picture-detail detail))
        ((and (eq kind 'content) (omnidiff-json-container-p detail))
         (cl-destructuring-bind (c a r u)
             (omnidiff-render--container-counts detail)
           (format "%s: %d changed · %d added · %d removed · %d unchanged"
                   (omnidiff-render-container-family-label
                    (omnidiff-json-container-family detail))
                   c a r u)))))
      ('text
       (when (listp detail)
         (let* ((rem (pg :removed)) (add (pg :added))
                (bl (pg :before-lines)) (al (pg :after-lines))
                (ws (plist-get detail :whitespace))
                (wk (plist-get detail :words-kept))
                (hints (delq nil
                             (list (pcase ws
                                     ('trailing "trailing whitespace")
                                     ('anywhere "whitespace only"))
                                   (cond ((and wk (not ws)) "words kept")
                                         ((and (not wk) (not ws) (> bl 0)
                                               (= rem bl) (= add al))
                                          "rewritten"))))))
           (concat (format "-%d +%d lines" rem add)
                   (when hints (format " (%s)" (string-join hints ", ")))))))
      ('binary
       (when (listp detail)
         (format "%d -> %d bytes" (pg :before-bytes) (pg :after-bytes)))))))

(defun omnidiff-render--insert-container-card (file container counts idx total)
  "Insert a structured CONTAINER member diff card for FILE."
  (cl-flet ((side-label (s)
              (when s
                (pcase-let (((cl-struct omnidiff-json-container-side
                                        format members bytes)
                             s))
                  (format "%s (%d %s, %s)"
                          (if (string-empty-p format) "container" format)
                          members (if (= members 1) "member" "members")
                          (omnidiff-engine-format-bytes bytes))))))
    (pcase-let* (((cl-struct omnidiff-json-container
                             family before after members)
                  container)
                 (`(,chg ,add ,rem ,unc) counts)
                 (flbl (omnidiff-render-container-family-label family))
                 (bl (side-label before)) (al (side-label after))
                 (meta (cond ((and bl al) (format "%s → %s" bl al))
                             (al (format "added %s" al))
                             (bl (format "removed %s" bl))))
                 (hdr (omnidiff-render--insert-hunk-header
                       (format "%s diff" flbl) add rem chg 0 meta nil idx total))
                 (bs (point)))
      (omnidiff-render--insert-styled
       "  " nil flbl 'bold " · " 'omnidiff-commit-meta
       (format "%d changed" chg) 'omnidiff-container-member-changed
       " · " 'omnidiff-commit-meta
       (format "%d added" add) 'omnidiff-container-member-added
       " · " 'omnidiff-commit-meta
       (format "%d removed" rem) 'omnidiff-container-member-removed
       (format " · %d unchanged" unc) 'omnidiff-commit-meta "\n" nil)
      (dolist (m members)
        (pcase-let (((cl-struct omnidiff-json-container-member
                                key status detail-kind detail)
                     m))
          (unless (eq status 'same)
            (let* ((rs (point))
                   (det (omnidiff-render-format-container-detail
                         detail-kind detail))
                   (spec (or (cdr (assq status
                                        '((changed " ~ changed " .
                                                   omnidiff-container-member-changed)
                                          (added " + added   " .
                                                 omnidiff-container-member-added)
                                          (removed " - removed " .
                                                   omnidiff-container-member-removed))))
                             (cons (format " %s " status) 'omnidiff-commit-meta))))
              (omnidiff-render--insert-styled
               "  " nil (car spec) (cdr spec)
               (concat " " (omnidiff-render--display-path key)) nil
               (when (and det (not (string-empty-p det))) (concat "  · " det))
               'omnidiff-commit-meta "\n" nil)
              (add-text-properties
               rs (point)
               (list 'omnidiff-container-file file
                     'omnidiff-container-member m
                     'mouse-face 'highlight
                     'help-echo "Click or press RET to inspect member"
                     'keymap omnidiff-render--container-row-map))))))
      (omnidiff-render--insert-styled
       "  " nil "RET inspect member" 'omnidiff-commit-meta "\n" nil)
      (omnidiff-render--finish-hunk hdr bs nil))))

(defun omnidiff-render-trivial-summary-p (summary)
  "Return non-nil if SUMMARY should auto-fold."
  (pcase omnidiff-overview-auto-fold-trivial
    ('nil nil)
    ('whitespace-and-comments (memq summary '(whitespace-only comment-only)))
    (_ (memq summary '(whitespace-only comment-only refactor-moved-only no-changes)))))

(defun omnidiff-render--file-counts (file plan jok ccnts)
  "Return `(ADDED REMOVED UPDATED MOVED NUM-WIDTH)' for FILE card header."
  (pcase-let* (((cl-struct omnidiff-file
                           json-diff (added fa) (removed fr)
                           (updated fu) (moved fm) max-line
                           before-source after-source)
                file)
               (fzero (= 0 fa fr fu fm))
               (lazy-st
                (when (and fzero (null plan) jok)
                  (apply #'omnidiff-render-compute-json-file-stats json-diff
                         (mapcar (lambda (s)
                                   (when (stringp s)
                                     (if (string-empty-p s)
                                         0
                                       (+ (cl-count ?\n s)
                                          (if (= (aref s (1- (length s))) ?\n)
                                              0
                                            1)))))
                                 (list before-source after-source)))))
               (counts
                (cond
                 ((not fzero) (list fa fr fu fm))
                 (plan (list (omnidiff-json-render-plan-added plan)
                             (omnidiff-json-render-plan-removed plan)
                             (omnidiff-json-render-plan-updated plan)
                             (omnidiff-json-render-plan-moved plan)))
                 (lazy-st (mapcar (lambda (k) (plist-get lazy-st k))
                                  '(:added :removed :updated :moved)))
                 (ccnts (list (nth 1 ccnts) (nth 2 ccnts) (nth 0 ccnts) 0))
                 (t '(0 0 0 0))))
               (ml (max 1 max-line
                        (if plan (omnidiff-json-render-plan-max-line plan) 0)
                        (if lazy-st (plist-get lazy-st :max-line) 0)))
               (nw (max 4 (length (number-to-string ml)))))
    (append counts (list nw))))

(defun omnidiff-render--format-file-stats (file counts pic idx total)
  "Build right-aligned stat string for FILE header bar."
  (pcase-let* ((`(,add ,rem ,upd ,mov) counts)
               (status (omnidiff-file-status file))
               (badge (when-let* ((b (cdr (assq status
                                                '((added " NEW " .
                                                         omnidiff-file-status-added)
                                                  (deleted " DEL " .
                                                           omnidiff-file-status-deleted)
                                                  (renamed " REN " .
                                                           omnidiff-file-status-renamed))))))
                        (propertize (car b) 'face (cdr b)))))
    (string-join
     (delq nil
           (append
            (list badge)
            (and pic (omnidiff-image-header-stats file))
            (omnidiff-render--format-stats
             add rem upd mov
             '(omnidiff-stat-added omnidiff-stat-removed
               omnidiff-stat-changed omnidiff-stat-moved))
            (list (when (omnidiff-render--mode-changed-p file)
                    (propertize (format "%s→%s"
                                        (omnidiff-file-old-mode file)
                                        (omnidiff-file-new-mode file))
                                'face 'omnidiff-stat-index))
                  (when (integerp idx)
                    (propertize
                     (format (format "[%%%dd/%%d]"
                                     (length (number-to-string (max 1 total))))
                             idx total)
                     'face 'omnidiff-stat-index)))))
     (propertize "  " 'face 'omnidiff-file-header))))

(defun omnidiff-render--insert-file-card-body (file nw plan lazy rpic svg pic ctr ccnts)
  "Insert body content for FILE card and return image overlay if created."
  (let (img-ov)
    (cond
     (lazy nil)
     ((and rpic (not svg))
      (setq img-ov (omnidiff-image-insert-body file pic t)))
     (ctr
      (omnidiff-render--insert-container-card file ctr ccnts 1 1))
     (t
      (when svg
        (let* ((ps (point))
               (hdr (omnidiff-render--insert-hunk-header
                     "SVG preview" 0 0 0 0 nil nil 1
                     (1+ (if plan
                             (length (omnidiff-json-render-plan-hunks plan))
                           0))))
               (pbs (point))
               (cov (omnidiff-image-insert-body file pic)))
          (omnidiff-render--finish-hunk hdr pbs nil)
          (setq img-ov cov)
          (add-text-properties
           ps (omnidiff-header-span-end hdr)
           (list 'omnidiff-image-ov cov
                 'keymap omnidiff-render--img-fold-map))))
      (omnidiff-render--insert-body file nw plan (if svg 1 0))))
    img-ov))

(defun omnidiff-render--file-folded-p (target sum total folded-files)
  "Return non-nil when file TARGET with SUMMARY should start folded."
  (if (hash-table-p folded-files)
      (and (gethash target folded-files) t)
    (or (and (consp folded-files) (member target folded-files) t)
        (and (integerp omnidiff-overview-auto-fold-threshold)
             (> omnidiff-overview-auto-fold-threshold 0)
             (>= total omnidiff-overview-auto-fold-threshold))
        (omnidiff-render-trivial-summary-p sum))))

(defun omnidiff-render--insert-file-header (file target title stats slbl lres idx total)
  "Insert file card header bar and return `(HS HE FOLD-OV)'."
  (let* ((win (or (get-buffer-window (current-buffer) t) (selected-window)))
         (frame (if (window-live-p win) (window-frame win) (selected-frame)))
         (spx (omnidiff-render--right-align-px stats 16 frame))
         (cw (max 1 (frame-char-width frame)))
         (rm (if (display-graphic-p frame)
                 (max 1 (/ (+ 16 (1- cw)) cw))
               (omnidiff-render--right-margin-units 16 frame)))
         (rev-p (and (hash-table-p omnidiff--reviewed-files)
                     (gethash target omnidiff--reviewed-files) t))
         (shown (omnidiff-render--truncate-path
                 title
                 (max 16 (- (if (window-live-p win) (window-body-width win) 120)
                            6 rm (omnidiff-render--display-width stats)
                            (if slbl (+ 4 (omnidiff-render--display-width slbl)) 0)
                            (if lres 18 0) (if rev-p 2 0)))))
         (hs (point))
         (fov (progn
                (insert (propertize "▎ " 'face 'omnidiff-file-accent))
                (omnidiff-render--insert-triangle 'omnidiff-file-accent)))
         (rov (omnidiff-render--make-overlay
               (point) (point) 'before-string
               (when rev-p (propertize " ✓" 'face 'omnidiff-stat-added)))))
    (omnidiff-render--insert-styled
     (concat " " shown) 'omnidiff-file-header
     (when slbl "  ") 'omnidiff-file-header
     (when slbl (concat " " slbl " ")) 'omnidiff-summary-badge
     (when lres "  · large residual") 'omnidiff-stat-index
     "  " 'omnidiff-file-header
     (omnidiff-render--align-space `(- right (,spx)) 'omnidiff-file-header) nil
     stats nil "\n" 'omnidiff-file-header)
    (let ((he (point)))
      (add-text-properties
       hs he
       (list 'omnidiff-file-header t 'omnidiff-file target
             'omnidiff-file-obj file
             'omnidiff-file-label (when (integerp idx)
                                    (format "%s [%d/%d]" title idx total))
             'omnidiff-review-ov rov 'mouse-face 'highlight
             'keymap omnidiff-render--fold-map
             'help-echo (if (string= shown title)
                            "Click or press TAB to fold/unfold; RET/d for Dual"
                          (format "%s — TAB to fold/unfold; RET/d for Dual" title))))
      (list hs he fov))))

(defun omnidiff-render--file (file idx total &optional folded-files)
  "Insert one complete file card for FILE at index IDX of TOTAL."
  (when-let* ((pre (omnidiff-file-preamble file)))
    (omnidiff-render--insert-preamble pre))
  (pcase-let* (((cl-struct omnidiff-file path (target-path target)
                           status json-diff)
                file)
               (ctr (omnidiff-engine-file-container file))
               (sum (omnidiff-engine-file-summary file))
               (slbl (omnidiff-engine-summary-label sum))
               (lres (omnidiff-engine-file-large-residual file))
               (bin (omnidiff-engine-file-binary-p file))
               (pic (omnidiff-image-file-picture file))
               (rpic (and pic (omnidiff-image-should-render-preview-p pic)))
               (svg (and rpic (omnidiff-picture-svg-p pic)))
               (ccnts (when ctr (omnidiff-render--container-counts ctr)))
               (fold-p (omnidiff-render--file-folded-p
                        target sum total folded-files))
               (jok (and json-diff (null ctr) (not (and rpic (not svg)))
                         (not (omnidiff-render--binary-without-hunks-p
                               json-diff bin))))
               (lazy (and fold-p jok (not rpic)))
               (plan (when jok (omnidiff-render--get-plan file json-diff lazy)))
               (`(,add ,rem ,upd ,mov ,nw)
                (omnidiff-render--file-counts file plan jok ccnts))
               (title (if (eq status 'renamed)
                          (format "%s → %s"
                                  (omnidiff-render--display-path path)
                                  (omnidiff-render--display-path target))
                        (omnidiff-render--display-path path)))
               (stats (omnidiff-render--format-file-stats
                       file (list add rem upd mov) pic idx total))
               (`(,hs ,he ,fov)
                (omnidiff-render--insert-file-header
                 file target title stats slbl lres idx total))
               (bs (point))
               (img-ov (omnidiff-render--insert-file-card-body
                        file nw plan lazy rpic svg pic ctr ccnts)))
    (when img-ov
      (add-text-properties
       hs he (list 'omnidiff-image-ov img-ov
                   'keymap omnidiff-render--img-fold-map)))
    (add-text-properties
     bs (point) (list 'omnidiff-file target 'omnidiff-file-obj file))
    (insert "\n")
    (let ((ov (omnidiff-render--make-overlay
               bs (point) 'omnidiff-file-body t 'omnidiff-fold-ov fov
               'evaporate t
               'omnidiff-lazy-file (when lazy file)
               'omnidiff-lazy-num-width (when lazy nw)
               'invisible (when fold-p 'omnidiff-fold))))
      (when fold-p
        (overlay-put fov 'display (propertize "▶" 'face 'omnidiff-file-accent)))
      (put-text-property hs he 'omnidiff-body-ov ov))))

(defun omnidiff-render--ensure-image-setup ()
  "Load `omnidiff-image', initialize fold keymap, and start image rendering."
  (require 'omnidiff-image)
  (unless omnidiff-render--img-fold-map
    (setq omnidiff-render--img-fold-map
          (define-keymap :parent omnidiff-image-header-map
            "<mouse-1>" #'omnidiff-render--mouse-toggle-fold)))
  (unless (memq #'omnidiff-image-on-window-resize window-size-change-functions)
    (add-hook 'window-size-change-functions
              #'omnidiff-image-on-window-resize nil t))
  (omnidiff-image-begin-render))

(defun omnidiff-render-prepare-images (diff preserve-state seeded-blobs)
  "Clean up, prune, and seed image state in the current buffer before render."
  (when (featurep 'omnidiff-image)
    (omnidiff-image-cleanup preserve-state)
    (when preserve-state
      (omnidiff-image-prune-states (omnidiff-diff-files diff))))
  (when (and seeded-blobs (> (hash-table-count seeded-blobs) 0))
    (require 'omnidiff-image)
    (omnidiff-image-seed-blobs seeded-blobs)))

(defun omnidiff-render-collect-header-overlays (total-files)
  "Return a vector of length TOTAL-FILES holding each card's body overlay."
  (let ((headers (make-vector total-files nil))
        (i 0))
    (save-excursion
      (goto-char (point-min))
      (cl-loop for m = (text-property-search-forward 'omnidiff-file-header)
               while m
               do (aset headers i
                        (get-text-property (prop-match-beginning m)
                                           'omnidiff-body-ov))
               (cl-incf i)))
    headers))

(defun omnidiff-render--adopt-card-body-overlay (stable-body new-body header-start deferred-p)
  "Transfer bounds and fold state from NEW-BODY into persistent STABLE-BODY."
  (move-overlay stable-body (overlay-start new-body) (overlay-end new-body))
  (dolist (prop '(omnidiff-fold-ov omnidiff-lazy-file
                  omnidiff-lazy-num-width invisible))
    (overlay-put stable-body prop (overlay-get new-body prop)))
  (when deferred-p
    (overlay-put stable-body 'invisible nil)
    (overlay-put (overlay-get stable-body 'omnidiff-fold-ov) 'display nil))
  (put-text-property header-start (overlay-start stable-body)
                     'omnidiff-body-ov stable-body)
  (delete-overlay new-body))

(defun omnidiff-render-replace-card (body file index total reviews
                                          &optional image-blobs image-init-p)
  "Rebuild card at BODY overlay for FILE, preserving navigation and user folds.
Returns the updated IMAGE-INIT-P state."
  (let* ((start (omnidiff-render-overlay-header-pos body))
         (target (omnidiff-file-target-path file))
         (prev (and reviews (gethash target reviews)))
         (folds (make-hash-table :test #'equal))
         (deferred (overlay-get body 'omnidiff-deferred-viewport))
         (inhibit-read-only t)
         (inhibit-modification-hooks t)
         (buffer-undo-list t))
    (when (and prev (equal prev (omnidiff-engine-file-signature file)))
      (unless omnidiff--reviewed-files
        (setq omnidiff--reviewed-files (make-hash-table :test #'equal)))
      (puthash target prev omnidiff--reviewed-files))
    (when (or deferred
              (overlay-get body 'invisible)
              (and omnidiff--reviewed-files
                   (gethash target omnidiff--reviewed-files))
              (omnidiff-render-trivial-summary-p
               (omnidiff-engine-file-summary file)))
      (puthash target t folds))
    (when (omnidiff-image-file-picture file)
      (require 'omnidiff-image)
      (unless image-init-p
        (setq image-init-p t)
        (omnidiff-render--ensure-image-setup))
      (when (hash-table-p image-blobs)
        (omnidiff-image-seed-blobs image-blobs)
        (clrhash image-blobs)))
    ;; Insert first, then remove the old card.  Markers at the next header
    ;; (including window-start) thus remain attached to the next header.
    (let ((inside (and (<= start (point)) (< (point) (overlay-end body))
                       (- (point) start))))
      (save-excursion
        (goto-char start)
        (omnidiff-render--file file (1+ index) total folds)
        (let ((end (overlay-end body)))
          (remove-overlays (point) end 'omnidiff-ov t)
          (delete-region (point) end)))
      (let ((new (get-text-property start 'omnidiff-body-ov)))
        (omnidiff-render--adopt-card-body-overlay body new start deferred))
      (when inside
        (goto-char (min (+ start inside) (1- (overlay-end body)))))
      (set-buffer-modified-p nil)))
  image-init-p)

(defun omnidiff-render-overlay-header-pos (ov)
  "Return live start position of the header line owning fold overlay OV."
  (when-let* ((_ (and ov (overlay-buffer ov)))
              (fov (overlay-get ov 'omnidiff-fold-ov))
              (_ (overlay-buffer fov)))
    (save-excursion
      (goto-char (overlay-start fov))
      (line-beginning-position))))

(defun omnidiff-render-visible-pos (pos)
  "Advance POS past any invisible folded overlays."
  (while (and (< pos (point-max)) (invisible-p pos))
    (setq pos (next-single-char-property-change pos 'invisible)))
  pos)

(defun omnidiff-render-file-header-pos-at (&optional pos)
  "Return start position of the file header enclosing POS, or nil."
  (let ((p (or pos (point))))
    (cond
     ((>= p (point-max)) nil)
     ((get-text-property p 'omnidiff-file-header)
      (save-excursion (goto-char p) (line-beginning-position)))
     ((when-let* ((ov (cl-find-if
                       (lambda (o) (overlay-get o 'omnidiff-file-body))
                       (overlays-at p))))
        (omnidiff-render-overlay-header-pos ov)))
     (t
      (save-excursion
        (goto-char p)
        (when-let* ((m (text-property-search-backward 'omnidiff-file-header)))
          (prop-match-beginning m)))))))

(defun omnidiff-render--header-hints (&optional context)
  "Return cached `(HINTS-STRING . HINTS-PX)' for header-line CONTEXT."
  (let* ((ctx (or context 'default))
         (key (list (omnidiff-theme-revision) (selected-frame)
                    (display-graphic-p) (frame-char-width)
                    (face-font 'omnidiff-header-line)))
         (tbl (if (equal (car omnidiff-render--hints-cache) key)
                  (cdr omnidiff-render--hints-cache)
                (cdr (setq omnidiff-render--hints-cache (cons key nil))))))
    (or (cdr (assq ctx tbl))
        (let* ((hints (propertize
                       (pcase ctx
                         ('image "1-3 mode · RET open · ? help · q ")
                         ('container "RET inspect · TAB fold · ? help · q ")
                         ('standalone "n/p · TAB fold · w wrap · ? help · q ")
                         (_ "RET/d dual · TAB · R review · ? help · q "))
                       'face 'omnidiff-header-line))
               (entry (cons hints (omnidiff-render--right-align-px hints 8))))
          (setcdr omnidiff-render--hints-cache (cons (cons ctx entry) tbl))
          entry))))

(defun omnidiff-render-header-line ()
  "Build the fixed header-line with sticky current-file orientation."
  (let* ((preset (or omnidiff--preset
                     (and (boundp 'omnidiff-default-preset)
                          omnidiff-default-preset)
                     'minimal))
         (vs (omnidiff-render-visible-pos (window-start)))
         (th (omnidiff-render-file-header-pos-at vs))
         (flbl (and th (< th vs) (get-text-property th 'omnidiff-file-label)))
         (hp (omnidiff-render--header-hints
              (cond ((and (featurep 'omnidiff-image)
                          (omnidiff-image-card-ov-at))
                     'image)
                    ((or (get-text-property (point) 'omnidiff-container-member)
                         (get-text-property (point) 'omnidiff-container-file))
                     'container)
                    ((null omnidiff--command) 'standalone)
                    (t 'default))))
         (hints (car hp)) (hpx (cdr hp))
         (win (selected-window))
         (wcols (if (window-live-p win) (window-body-width win) 120))
         (hw (omnidiff-render--display-width hints))
         (show-h (>= wcols (+ hw 36)))
         (rc (omnidiff-render-reviewed-count))
         (rstr (if (and (> omnidiff--file-count 0) (> rc 0))
                   (format "  ·  reviewed %d/%d" rc omnidiff--file-count)
                 ""))
         (tail (if flbl
                   (format "  ·  %s%s  ·  [%s]"
                           (or omnidiff--label "diff") rstr preset)
                 (format "  %s  ·  %d %s%s  ·  [%s]"
                         (or omnidiff--label "diff") omnidiff--file-count
                         (if (= omnidiff--file-count 1) "file" "files")
                         rstr preset))))
    (concat
     (propertize " OMNIDIFF " 'face 'omnidiff-header-badge)
     (when flbl
       (concat
        (propertize "  " 'face 'omnidiff-header-line)
        (propertize
         (omnidiff-render--truncate-path
          flbl (max 16 (- wcols 14 (if show-h (+ hw 2) 0)
                          (omnidiff-render--display-width tail))))
         'face 'omnidiff-header-file)))
     (propertize tail 'face 'omnidiff-header-line)
     (when show-h
       (concat (propertize "  " 'face 'omnidiff-header-line)
               (omnidiff-render--align-space
                `(- right (,hpx)) 'omnidiff-header-line)
               hints)))))

(defun omnidiff-render-buffer (diff &optional folded-files)
  "Render parsed `omnidiff-diff' DIFF into the current `omnidiff-mode' buffer."
  (let* ((preamble (omnidiff-diff-preamble diff))
         (files (omnidiff-diff-files diff))
         (total (cl-count-if
                 (lambda (f)
                   (not (string-empty-p (or (omnidiff-file-target-path f) ""))))
                 files))
         (old-size (- (point-max) (point-min))))
    (omnidiff-render--clear-deferred-hooks)
    (omnidiff-render--with-width-cache nil
      (omnidiff-engine-with-silent-edit nil (point-min) (point-max) (point-max) old-size
        (remove-overlays (point-min) (point-max) 'omnidiff-ov t)
        (erase-buffer)
        (when (cl-some #'omnidiff-image-file-picture files)
          (omnidiff-render--ensure-image-setup)
          (omnidiff-image-prefetch-blobs files omnidiff--repo-dir))
        (setq omnidiff--file-count total)
        (omnidiff-render--insert-preamble preamble)
        (if (null files)
            (when (or (null preamble) (string-blank-p preamble))
              (insert (propertize "\n  No changes to display.\n"
                                  'face 'omnidiff-commit-meta)))
          (let ((idx 0))
            (dolist (file files)
              (let ((empty-p (string-empty-p
                              (or (omnidiff-file-target-path file) ""))))
                (unless empty-p (cl-incf idx))
                (omnidiff-render--file file (unless empty-p idx)
                                       total folded-files)))))))
    (setq-local header-line-format '(:eval (omnidiff-render-header-line)))
    (goto-char (point-min))))

(setq omnidiff-git-prepare-images-function #'omnidiff-render-prepare-images
      omnidiff-git-collect-headers-function #'omnidiff-render-collect-header-overlays
      omnidiff-git-replace-card-function #'omnidiff-render-replace-card)

(provide 'omnidiff-render)
;;; omnidiff-render.el ends here
