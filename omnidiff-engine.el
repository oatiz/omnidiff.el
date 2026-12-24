;;; omnidiff-engine.el --- JSON diff engine, alignment model, and shared runtime -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Core engine consuming `omnidiff --mode json' output (0.5.0+): domain structs,
;; UTF-8 byte-column mapping, Patience+LCS alignment, counterpart/change-stop
;; calculation, multi-line update refinement, sync/async CLI runners, and
;; shared foundation primitives (native core facade, binary search, temp dirs,
;; silent buffer edits, and sandboxed major-mode / tree-sitter resolution).

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)

(declare-function omnidiff-core-available-p "omnidiff-core" ())
(declare-function omnidiff-core-lcs "omnidiff-core" (vec-a vec-b &optional max-cells))
(declare-function omnidiff-core-base64 "omnidiff-core" (bytes))
(declare-function nxml-mode "nxml-mode" ())
(declare-function treesit-available-p "treesit" ())
(declare-function treesit-language-available-p "treesit" (language &optional detail))

(defvar delayed-mode-hooks)
(defvar enable-dir-local-variables)
(defvar rng-nxml-auto-validate-flag)
(defvar font-lock-mode-hook)
(defvar python-indent-guess-indent-offset)
(defvar vc-handled-backends)
(defvar after-change-major-mode-hook)
(defvar major-mode-remap-alist)

(defvar omnidiff-engine--core-probed nil
  "Non-nil once `omnidiff-engine' has probed optional `omnidiff-core'.")

(defun omnidiff-engine-core-available-p ()
  "Return non-nil when optional native `omnidiff-core' operations are loaded."
  (unless omnidiff-engine--core-probed
    (setq omnidiff-engine--core-probed t)
    (require 'omnidiff-core "omnidiff-core.el" t))
  (and (fboundp 'omnidiff-core-available-p)
       (omnidiff-core-available-p)))

(defun omnidiff-engine-base64-encode (bytes)
  "Base64-encode unibyte BYTES without line breaks, using native C when loaded."
  (if (and (omnidiff-engine-core-available-p)
           (fboundp 'omnidiff-core-base64)
           (stringp bytes)
           (not (multibyte-string-p bytes)))
      (omnidiff-core-base64 bytes)
    (base64-encode-string bytes t)))

(defsubst omnidiff-engine--clamp (val lo hi)
  "Clamp numeric VAL into [LO, HI]."
  (max lo (min hi val)))

(defsubst omnidiff-engine--sort-by-car (pairs)
  "Destructively sort alist PAIRS in ascending order of `car'."
  (sort pairs (lambda (x y) (< (car x) (car y)))))

(defun omnidiff-engine-bsearch-lower (vec target)
  "Return smallest index `i' in non-decreasing VEC with `VEC[i] >= TARGET'."
  (let ((lo 0)
        (hi (length vec)))
    (while (< lo hi)
      (let ((mid (/ (+ lo hi) 2)))
        (if (< (aref vec mid) target)
            (setq lo (1+ mid))
          (setq hi mid))))
    lo))

(defun omnidiff-engine-bsearch-upper (vec target)
  "Return smallest index `i' in non-decreasing VEC with `VEC[i] > TARGET'."
  (let ((lo 0)
        (hi (length vec)))
    (while (< lo hi)
      (let ((mid (/ (+ lo hi) 2)))
        (if (<= (aref vec mid) target)
            (setq lo (1+ mid))
          (setq hi mid))))
    lo))

(defun omnidiff-engine-delete-dirs (dirs)
  "Recursively delete existing temporary directory paths in DIRS."
  (dolist (dir dirs)
    (when (and (stringp dir) (file-directory-p dir))
      (ignore-errors (delete-directory dir t)))))

(defmacro omnidiff-engine-with-tmpdir (spec &rest body)
  "Create a temp dir per `(DIR-VAR KEEP-VAR PREFIX)' SPEC around BODY."
  (declare (indent 1))
  (let ((dir (nth 0 spec))
        (keep (nth 1 spec))
        (prefix (nth 2 spec)))
    `(let ((,dir (make-temp-file ,prefix t))
           ,@(when keep (list keep)))
       (unwind-protect
           (progn ,@body)
         ,(if keep
              `(unless ,keep (omnidiff-engine-delete-dirs (list ,dir)))
            `(omnidiff-engine-delete-dirs (list ,dir)))))))

(defmacro omnidiff-engine-with-silent-edit (respect-inhibit beg pre-end post-end old-len &rest body)
  "Execute read-only buffer mutation BODY with batched change hooks and high GC."
  (declare (indent 5))
  (let ((run-hooks (gensym "run-hooks")))
    `(let ((inhibit-read-only t)
           (gc-cons-threshold most-positive-fixnum)
           (gc-cons-percentage 0.8)
           (,run-hooks (or (not ,respect-inhibit) (not inhibit-modification-hooks))))
       (when ,run-hooks
         (run-hook-with-args 'before-change-functions ,beg ,pre-end))
       (unwind-protect
           (let ((inhibit-modification-hooks t))
             ,@body)
         (when ,run-hooks
           (run-hook-with-args 'after-change-functions ,beg ,post-end ,old-len))
         (set-buffer-modified-p nil)))))

(defconst omnidiff-engine-ts-mode-alist
  '((python-mode . (python . python-ts-mode))
    (js-mode . (javascript . js-ts-mode))
    (javascript-mode . (javascript . js-ts-mode))
    (js-json-mode . (json . json-ts-mode))
    (typescript-mode . (typescript . typescript-ts-mode))
    (json-mode . (json . json-ts-mode))
    (rust-mode . (rust . rust-ts-mode))
    (go-mode . (go . go-ts-mode))
    (c-mode . (c . c-ts-mode))
    (c++-mode . (cpp . c++-ts-mode))
    (css-mode . (css . css-ts-mode))
    (yaml-mode . (yaml . yaml-ts-mode))
    (bash-mode . (bash . bash-ts-mode))
    (sh-mode . (bash . bash-ts-mode)))
  "Alist mapping classic major modes to `(LANG . TS-MODE)' tree-sitter pairs.")

(defmacro omnidiff-engine-with-quiet-mode-env (&rest body)
  "Run BODY with mode hooks, local variables, VC, and noisy messages suppressed."
  (declare (indent 0))
  `(let ((change-major-mode-hook nil)
         (after-change-major-mode-hook nil)
         (font-lock-mode-hook nil)
         (inhibit-field-text-motion t)
         (inhibit-message t)
         (message-log-max nil)
         (enable-local-variables nil)
         (enable-dir-local-variables nil)
         (python-indent-guess-indent-offset nil)
         (vc-handled-backends nil)
         (rng-nxml-auto-validate-flag nil))
     ,@body))

(defun omnidiff-engine-prefer-treesit-mode (mode)
  "Return tree-sitter counterpart for major MODE when its grammar is ready."
  (let ((ts (and (fboundp 'treesit-available-p)
                 (treesit-available-p)
                 (alist-get mode omnidiff-engine-ts-mode-alist))))
    (if (and ts (treesit-language-available-p (car ts)) (fboundp (cdr ts)))
        (cdr ts)
      mode)))

(defcustom omnidiff-executable "omnidiff"
  "Executable name or path for the `omnidiff' CLI."
  :type 'string
  :group 'omnidiff)

(defcustom omnidiff-default-preset 'minimal
  "Default verbosity preset for `omnidiff' comparisons."
  :type '(choice (const minimal) (const extended) (const full) (const default))
  :group 'omnidiff)

(defcustom omnidiff-whole-updates nil
  "When non-nil, pass `--whole-updates' to `omnidiff --mode json'."
  :type 'boolean
  :group 'omnidiff)

(defcustom omnidiff-whole-words nil
  "When non-nil, pass `--whole-words' to `omnidiff --mode json'."
  :type 'boolean
  :group 'omnidiff)

(defcustom omnidiff-paint-reindent-moves nil
  "When non-nil, pass `--paint-reindent-moves' to `omnidiff --mode json'."
  :type 'boolean
  :group 'omnidiff)

(defcustom omnidiff-alignment-max-lines 8000
  "Maximum line count per side for full Patience/LCS line alignment.
Files exceeding this threshold fall back to prefix/suffix anchors."
  :type 'natnum
  :group 'omnidiff)

(defvar omnidiff-clear-cache-hook nil
  "Normal hook run by `omnidiff-engine-clear-cache' to flush subsystem caches.")

(defun omnidiff-engine-normalize-mode (mode)
  "Return Git MODE string if meaningful, else nil."
  (when (and (stringp mode) (not (member mode '("" "." "000000"))))
    mode))

(defun omnidiff-engine-normalize-oid (oid)
  "Return Git OID if it is a non-zero SHA-1/SHA-256 hex ID, else nil."
  (when (and (stringp oid)
             (memq (length oid) '(40 64))
             (string-match-p "\\`[0-9a-f]+\\'" oid)
             (not (string-match-p "\\`0+\\'" oid)))
    oid))

(cl-defstruct (omnidiff-scope-item (:copier nil))
  "Enclosing syntax scope anchor line (`@')."
  (line 0 :type integer)
  (text "" :type string))

(cl-defstruct (omnidiff-picture-info (:copier nil))
  "Format and dimension metadata for one side of a picture diff."
  (format "" :type string)
  (width 0 :type integer)
  (height 0 :type integer)
  color
  (bytes 0 :type integer))

(cl-defstruct (omnidiff-picture-region (:copier nil))
  "Bounding box of one changed pixel region reported by `omnidiff'."
  (x 0 :type integer)
  (y 0 :type integer)
  (width 0 :type integer)
  (height 0 :type integer))

(cl-defstruct (omnidiff-picture (:copier nil))
  "Structured picture diff metadata parsed from `omnidiff' output."
  before after
  (comparison 'one-sided :type symbol)
  raw-comparison changed-pct changed-pixels total-pixels
  (region-count 0 :type integer)
  (regions nil :type list)
  (svg-p nil :type boolean))

(cl-defstruct (omnidiff-file (:copier nil))
  "Parsed diff entry for one file."
  (path "" :type string)
  (target-path "" :type string)
  (status 'modified :type symbol)
  preamble old-mode new-mode old-oid new-oid note
  (too-large-p nil :type boolean)
  (added 0 :type integer)
  (removed 0 :type integer)
  (updated 0 :type integer)
  (moved 0 :type integer)
  (max-line 0 :type integer)
  json-diff before-source after-source
  before-disk-path after-disk-path
  json-render-plan json-render-plan-key)

(cl-defstruct (omnidiff-diff (:copier nil))
  "Top-level parsed `git --ext-diff' + `omnidiff' output."
  preamble
  (files nil :type list))

(cl-defstruct (omnidiff-json-range (:copier nil))
  "Right-open 0-based source range with UTF-8 byte columns."
  (start-row 0 :type integer)
  (start-col 0 :type integer)
  (end-row 0 :type integer)
  (end-col 0 :type integer))

(cl-defstruct (omnidiff-json-hunk (:copier nil))
  "Single changed range reported by `omnidiff --mode json' on one side."
  (operation 'update :type symbol)
  range move-target reference-line)

(cl-defstruct (omnidiff-json-side (:copier nil))
  "One side (`before' or `after') of a JSON diff with sorted hunks."
  (path "" :type string)
  language encoding
  (hunks nil :type list)
  hunk-vec prefix-max-row indexed-hunks)

(cl-defstruct (omnidiff-json-container-side (:copier nil))
  "Format and size metadata for one side of a container diff."
  (format "" :type string)
  (bytes 0 :type integer)
  (members 0 :type integer))

(cl-defstruct (omnidiff-json-container-member (:copier nil))
  "One changed, added, or removed member inside a container diff."
  (key "" :type string)
  (status 'changed :type symbol)
  detail-kind detail)

(cl-defstruct (omnidiff-json-container (:copier nil))
  "Structured diff for a container pair (archive, font, cursor, PDF)."
  (family 'archives :type symbol)
  before after
  (unchanged 0 :type integer)
  (members nil :type list))

(cl-defstruct (omnidiff-json-diff (:copier nil))
  "Top-level parsed result of `omnidiff --mode json'."
  before after
  (large-residual nil :type boolean)
  summary
  (binary-p nil :type boolean)
  picture container)

(cl-defstruct (omnidiff-change-stop (:copier nil))
  "Single navigable logical change stop across both sides of a diff."
  (index 1 :type integer)
  (side 'after :type symbol)
  (operation 'update :type symbol)
  range counterpart-side counterpart-range reference-line)

(cl-defstruct (omnidiff-line-alignment (:copier nil))
  "Bidirectional 0-based row mapping and monotonic anchors between files."
  before-to-after after-to-before
  (anchors nil :type list)
  (anchor-vec [] :type vector))

(cl-defstruct (omnidiff-engine--hunk-group (:copier nil))
  "Internal coalesced hunk cluster on one side for change stops."
  (operation 'update :type symbol)
  range move-target reference-line
  (start-row 0 :type integer)
  (last-row 0 :type integer))

(defun omnidiff-engine-file-picture (file)
  "Return `omnidiff-picture' for FILE, or nil."
  (when-let* ((jd (and file (omnidiff-file-json-diff file))))
    (omnidiff-json-diff-picture jd)))

(defun omnidiff-engine-file-summary (file)
  "Return summary symbol for FILE, or nil."
  (when-let* ((jd (and file (omnidiff-file-json-diff file))))
    (omnidiff-json-diff-summary jd)))

(defun omnidiff-engine-file-binary-p (file)
  "Return non-nil if FILE is a binary diff."
  (when-let* ((jd (and file (omnidiff-file-json-diff file))))
    (omnidiff-json-diff-binary-p jd)))

(defun omnidiff-engine-file-container (file)
  "Return `omnidiff-json-container' for FILE."
  (when-let* ((jd (and file (omnidiff-file-json-diff file))))
    (omnidiff-json-diff-container jd)))

(defun omnidiff-engine-file-large-residual (file)
  "Return non-nil if FILE hit large-residual."
  (when-let* ((jd (and file (omnidiff-file-json-diff file))))
    (omnidiff-json-diff-large-residual jd)))

(defun omnidiff-engine-file-signature (file)
  "Return revision/content signature tracking reviewed validity for FILE."
  (pcase-let (((cl-struct omnidiff-file
                          status path target-path old-mode new-mode
                          old-oid new-oid before-source after-source
                          note added removed updated moved)
               file))
    (if (or (and old-oid new-oid)
            (and (eq status 'deleted) old-oid)
            (and (eq status 'added) new-oid))
        (list 'oid status path target-path old-oid new-oid old-mode new-mode)
      (cl-flet ((hash-str (s)
                  (secure-hash 'sha1 (if (stringp s) (encode-coding-string s 'utf-8) "")))
                (pic-meta (info)
                  (when info
                    (list (omnidiff-picture-info-width info)
                          (omnidiff-picture-info-height info)
                          (omnidiff-picture-info-bytes info)))))
        (let ((pic (omnidiff-engine-file-picture file))
              (cont (omnidiff-engine-file-container file)))
          (list 'content status path target-path old-oid new-oid old-mode new-mode
                (hash-str before-source) (hash-str after-source)
                (omnidiff-engine-file-binary-p file) note
                (omnidiff-engine-file-summary file)
                added removed updated moved
                (when pic
                  (list (omnidiff-picture-comparison pic)
                        (omnidiff-picture-changed-pixels pic)
                        (omnidiff-picture-total-pixels pic)
                        (pic-meta (omnidiff-picture-before pic))
                        (pic-meta (omnidiff-picture-after pic))))
                (when cont
                  (mapcar (lambda (m)
                            (cons (omnidiff-json-container-member-key m)
                                  (omnidiff-json-container-member-status m)))
                          (omnidiff-json-container-members cont)))))))))

(defun omnidiff-engine--hunk-less-p (a b)
  "Return non-nil if `omnidiff-json-hunk' A precedes B by range."
  (pcase-let (((cl-struct omnidiff-json-range
                          (start-row a0) (start-col a1) (end-row a2) (end-col a3))
               (omnidiff-json-hunk-range a))
              ((cl-struct omnidiff-json-range
                          (start-row b0) (start-col b1) (end-row b2) (end-col b3))
               (omnidiff-json-hunk-range b)))
    (cond ((/= a0 b0) (< a0 b0))
          ((/= a1 b1) (< a1 b1))
          ((/= a2 b2) (< a2 b2))
          (t (< a3 b3)))))

(defsubst omnidiff-engine--ht-int (ht key)
  "Read integer KEY from hash table HT, defaulting to 0."
  (or (gethash key ht) 0))

(defsubst omnidiff-engine--ht-str (ht key)
  "Read string KEY from hash table HT, defaulting to empty string."
  (or (gethash key ht) ""))

(defsubst omnidiff-engine--kebab-sym (str default)
  "Intern snake_case STR as a kebab-case symbol, or return DEFAULT."
  (if (stringp str) (intern (string-replace "_" "-" str)) default))

(defun omnidiff-engine--parse-picture (ht)
  "Parse JSON picture hash table HT into `omnidiff-picture'."
  (let* ((cmp (gethash "comparison" ht))
         (kind (and (hash-table-p cmp) (gethash "kind" cmp)))
         (comparison 'unknown)
         raw-cmp pct cpix tpix (rcount 0) regs)
    (cl-labels
        ((pinfo (p)
           (when (hash-table-p p)
             (make-omnidiff-picture-info
              :format (omnidiff-engine--ht-str p "format")
              :color (gethash "color" p)
              :width (omnidiff-engine--ht-int p "width")
              :height (omnidiff-engine--ht-int p "height")
              :bytes (omnidiff-engine--ht-int p "bytes"))))
         (pstats (src changed-sym identical-sym)
           (let* ((rs (mapcar (lambda (r)
                                (make-omnidiff-picture-region
                                 :x (omnidiff-engine--ht-int r "x")
                                 :y (omnidiff-engine--ht-int r "y")
                                 :width (omnidiff-engine--ht-int r "width")
                                 :height (omnidiff-engine--ht-int r "height")))
                              (gethash "regions" src)))
                  (c (omnidiff-engine--ht-int src "changed_pixels"))
                  (tp (omnidiff-engine--ht-int src "total_pixels"))
                  (same-p (and (null rs) (zerop c))))
             (setq tpix tp
                   comparison (if same-p identical-sym changed-sym)
                   cpix (if same-p 0 c)
                   rcount (length rs)
                   regs rs
                   pct (if same-p 0.0 (* 100.0 (/ (float c) (max 1 tp))))))))
      (pcase kind
        ("one_sided" (setq comparison 'one-sided))
        ("pixels" (pstats cmp 'pixels 'identical))
        ("resized"
         (let ((sc (gethash "scaled" cmp)))
           (if (hash-table-p sc)
               (pstats sc 'resized-scaled 'resized-scaled)
             (setq comparison 'resized))))
        ("frames"
         (let ((chg 0) (add 0) (rem 0))
           (dolist (s (gethash "steps" cmp))
             (pcase (gethash "kind" s)
               ("changed" (cl-incf chg))
               ("inserted" (cl-incf add (or (gethash "frames" s) 1)))
               ("deleted" (cl-incf rem (or (gethash "frames" s) 1)))))
           (setq tpix (gethash "total_pixels" cmp)
                 raw-cmp (format "animation: %d changed, %d added, %d removed frames%s%s"
                                 chg add rem
                                 (if (eq (gethash "retimed" cmp) t) " (retimed)" "")
                                 (if (eq (gethash "faint" cmp) t) " (faint)" "")))))
        (_ (setq raw-cmp (if (stringp kind) kind "unknown"))))
      (make-omnidiff-picture
       :before (pinfo (gethash "before" ht))
       :after (pinfo (gethash "after" ht))
       :comparison comparison :raw-comparison raw-cmp
       :changed-pct pct :changed-pixels cpix :total-pixels tpix
       :region-count rcount :regions regs :svg-p nil))))

(defun omnidiff-engine--parse-container (ht)
  "Parse JSON container hash table HT into `omnidiff-json-container'."
  (cl-flet ((cside (s)
              (when (hash-table-p s)
                (make-omnidiff-json-container-side
                 :format (omnidiff-engine--ht-str s "format")
                 :bytes (omnidiff-engine--ht-int s "bytes")
                 :members (omnidiff-engine--ht-int s "members")))))
    (make-omnidiff-json-container
     :family (omnidiff-engine--kebab-sym (gethash "family" ht) 'archives)
     :unchanged (omnidiff-engine--ht-int ht "unchanged")
     :before (cside (gethash "before" ht))
     :after (cside (gethash "after" ht))
     :members
     (mapcar
      (lambda (m)
        (let ((raw (gethash "detail" m)) dk det)
          (when (hash-table-p raw)
            (pcase (gethash "kind" raw)
              ("picture"
               (setq dk 'picture det (omnidiff-engine--parse-picture raw)))
              ("content"
               (let ((c (gethash "content" raw)))
                 (setq dk 'content
                       det (when (hash-table-p c)
                             (pcase (gethash "kind" c)
                               ("picture" (omnidiff-engine--parse-picture c))
                               ("container" (omnidiff-engine--parse-container c)))))))
              ("text"
               (setq dk 'text
                     det (list :before-lines (omnidiff-engine--ht-int raw "before_lines")
                               :after-lines (omnidiff-engine--ht-int raw "after_lines")
                               :removed (omnidiff-engine--ht-int raw "removed")
                               :added (omnidiff-engine--ht-int raw "added")
                               :whitespace (pcase (gethash "whitespace" raw)
                                             ("trailing" 'trailing)
                                             ("anywhere" 'anywhere))
                               :words-kept (eq (gethash "words_kept" raw) t))))
              ("binary"
               (setq dk 'binary
                     det (list :before-bytes (omnidiff-engine--ht-int raw "before_bytes")
                               :after-bytes (omnidiff-engine--ht-int raw "after_bytes"))))))
          (make-omnidiff-json-container-member
           :key (omnidiff-engine--ht-str m "key")
           :status (omnidiff-engine--kebab-sym (gethash "status" m) 'changed)
           :detail-kind dk :detail det)))
      (gethash "members" ht)))))

(defun omnidiff-engine-parse-json (json-str)
  "Parse `omnidiff --mode json' string JSON-STR into `omnidiff-json-diff'."
  (let ((obj (json-parse-string json-str :object-type 'hash-table
                                :array-type 'list :null-object nil
                                :false-object :false)))
    (unless (hash-table-p obj)
      (error "Expected top-level JSON object from omnidiff"))
    (cl-labels
        ((prange (r)
           (unless (hash-table-p r)
             (error "Expected JSON range object, got: %S" r))
           (make-omnidiff-json-range
            :start-row (omnidiff-engine--ht-int r "start_row")
            :start-col (omnidiff-engine--ht-int r "start_column")
            :end-row (omnidiff-engine--ht-int r "end_row")
            :end-col (omnidiff-engine--ht-int r "end_column")))
         (phunk (h)
           (unless (hash-table-p h)
             (error "Expected JSON hunk object, got: %S" h))
           (let ((op (gethash "operation" h))
                 (mt (gethash "move_target" h))
                 (ref (gethash "reference_line" h)))
             (make-omnidiff-json-hunk
              :operation (or (cdr (assoc op '(("insert" . insert)
                                              ("delete" . delete)
                                              ("update" . update)
                                              ("move" . move))))
                             (error "Invalid omnidiff JSON hunk operation: %S" op))
              :range (prange (gethash "range" h))
              :move-target (when mt (prange mt))
              :reference-line (when (integerp ref) ref))))
         (pside (s)
           (unless (hash-table-p s)
             (error "Expected JSON side object, got: %S" s))
           (make-omnidiff-json-side
            :path (omnidiff-engine--ht-str s "path")
            :language (gethash "language" s)
            :encoding (gethash "encoding" s)
            :hunks (sort (mapcar #'phunk (gethash "hunks" s))
                         #'omnidiff-engine--hunk-less-p))))
      (let ((cht (gethash "content" obj))
            (pht (gethash "picture" obj))
            (sum (gethash "summary" obj))
            pic cont)
        (when (hash-table-p cht)
          (pcase (gethash "kind" cht)
            ("picture" (setq pic (omnidiff-engine--parse-picture cht)))
            ("container" (setq cont (omnidiff-engine--parse-container cht)))))
        (when (and (null pic) (hash-table-p pht))
          (setq pic (omnidiff-engine--parse-picture pht)))
        (make-omnidiff-json-diff
         :before (pside (gethash "before" obj))
         :after (pside (gethash "after" obj))
         :large-residual (eq (gethash "large_residual" obj) t)
         :binary-p (eq (gethash "binary" obj) t)
         :picture pic :container cont
         :summary (cond ((null sum) nil)
                        ((stringp sum) (omnidiff-engine--kebab-sym sum nil))
                        (t (error "Invalid omnidiff JSON summary: %S" sum))))))))

(defsubst omnidiff-engine--utf8-char-bytes (ch)
  "Return UTF-8 byte length of Emacs character CH."
  (cond ((< ch #x80) 1)
        ((< ch #x800) 2)
        ((< ch #x10000) 3)
        ((<= ch #x10ffff) 4)
        (t 1)))

(defsubst omnidiff-engine--unicode-ws-p (ch)
  "Return non-nil if CH has the Unicode White_Space property."
  (if (< ch 128)
      (or (eq ch ?\s) (<= ?\t ch ?\r))
    (or (memq ch '(#x0085 #x00a0 #x1680 #x2028 #x2029 #x202f #x205f #x3000))
        (<= #x2000 ch #x200a))))

(defun omnidiff-engine-nonws-byte-count (str &optional start end)
  "Return UTF-8 byte count of non-whitespace characters in STR[START..END)."
  (let ((i (or start 0))
        (lim (min (length str) (or end (length str))))
        (total 0))
    (while (< i lim)
      (let ((ch (aref str i)))
        (unless (omnidiff-engine--unicode-ws-p ch)
          (cl-incf total (omnidiff-engine--utf8-char-bytes ch))))
      (cl-incf i))
    total))

(defun omnidiff-engine-line-byte-to-char (line-str byte-col)
  "Convert 0-based UTF-8 BYTE-COL in LINE-STR to an Emacs char offset."
  (let ((len (length line-str)))
    (cond ((or (<= byte-col 0) (= len 0)) 0)
          ((= len (string-bytes line-str)) (min len byte-col))
          (t (let ((i 0) (b 0))
               (while (and (< i len)
                           (let ((n (+ b (omnidiff-engine--utf8-char-bytes
                                          (aref line-str i)))))
                             (when (<= n byte-col)
                               (setq b n i (1+ i))
                               (< b byte-col)))))
               i)))))

(defun omnidiff-engine-paint-row-byte-len (line-str)
  "Return UTF-8 byte length of LINE-STR after stripping trailing whitespace."
  (let* ((len (length line-str))
         (end len))
    (while (and (> end 0) (omnidiff-engine--unicode-ws-p (aref line-str (1- end))))
      (cl-decf end))
    (cond ((= end 0) 0)
          ((= len (string-bytes line-str)) end)
          (t (cl-loop for i below end
                      sum (omnidiff-engine--utf8-char-bytes (aref line-str i)))))))

(defsubst omnidiff-engine--effective-last-row (range)
  "Return inclusive last row of non-empty right-open RANGE without bounds clamp."
  (let ((sr (omnidiff-json-range-start-row range))
        (er (omnidiff-json-range-end-row range)))
    (if (and (> er sr) (= (omnidiff-json-range-end-col range) 0))
        (1- er)
      er)))

(defun omnidiff-engine-range-last-row (range &optional num-rows)
  "Return inclusive 0-based last row covered by RANGE, or nil if empty."
  (when range
    (pcase-let (((cl-struct omnidiff-json-range
                            (start-row sr) (start-col sc)
                            (end-row er) (end-col ec))
                 range))
      (when (and (>= sr 0)
                 (<= sr er)
                 (or (> er sr) (> ec sc))
                 (or (null num-rows) (and (> num-rows 0) (< sr num-rows))))
        (let* ((zero-end (and (> er sr) (= ec 0)))
               (last (if num-rows
                         (if zero-end (1- (min er num-rows)) (min er (1- num-rows)))
                       (if zero-end (1- er) er))))
          (when (>= last sr)
            last))))))

(defun omnidiff-engine-range-row-char-span (range row line &optional full-interior-p)
  "Return `(START-CHAR . END-CHAR)' for RANGE on ROW with text LINE, or nil.
When FULL-INTERIOR-P is non-nil, keep trailing whitespace on interior rows."
  (let* ((sr (omnidiff-json-range-start-row range))
         (er (omnidiff-json-range-end-row range))
         (s (if (= row sr)
                (omnidiff-engine-line-byte-to-char line (omnidiff-json-range-start-col range))
              0))
         (e (cond ((< row er)
                   (if full-interior-p
                       (length line)
                     (omnidiff-engine-line-byte-to-char
                      line (omnidiff-engine-paint-row-byte-len line))))
                  (t (omnidiff-engine-line-byte-to-char
                      line (omnidiff-json-range-end-col range))))))
    (when (< s e)
      (cons s e))))

(defun omnidiff-engine-range-line-spans (range lines-vec)
  "Split RANGE over LINES-VEC into `(ROW START-CHAR END-CHAR)' tuples."
  (when-let* ((lr (omnidiff-engine-range-last-row range (length lines-vec))))
    (cl-loop for r from (omnidiff-json-range-start-row range) to lr
             for sp = (omnidiff-engine-range-row-char-span range r (aref lines-vec r))
             when sp collect (list r (car sp) (cdr sp)))))

(defun omnidiff-engine-buffer-line-offsets (buf)
  "Return a vector of 0-based line-start buffer positions for BUF in O(N)."
  (with-current-buffer buf
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (let ((starts (list (point))))
          (while (search-forward "\n" nil t)
            (push (point) starts))
          (vconcat (nreverse starts)))))))

(defun omnidiff-engine-range-to-buffer-regions (range line-starts buf)
  "Convert RANGE to `(BEG . END)' regions in BUF using LINE-STARTS."
  (when-let* ((n (length line-starts))
              (lr (omnidiff-engine-range-last-row range n)))
    (pcase-let (((cl-struct omnidiff-json-range
                            (start-row sr) (start-col sc)
                            (end-row er) (end-col ec))
                 range))
      (with-current-buffer buf
        (save-restriction
          (widen)
          (let* ((pmin (point-min))
                 (pmax (point-max))
                 (mb enable-multibyte-characters)
                 (buf-ascii (and mb (= (- pmax pmin)
                                       (- (position-bytes pmax) (position-bytes pmin)))))
                 res)
            (cl-loop
             for r from sr to lr
             for rb = (aref line-starts r)
             for re = (if (< (1+ r) n) (1- (aref line-starts (1+ r))) pmax)
             for b = (max pmin rb)
             for e = (min pmax re)
             when (and (<= rb pmax) (<= rb re) (<= b e)) do
             (if (or buf-ascii
                     (and mb (= (- e b) (- (position-bytes e) (position-bytes b)))))
                 (let* ((len (- e b))
                        (beg (+ b (if (= r sr) (min len (max 0 sc)) 0)))
                        (end (if (< r er)
                                 (let ((p e))
                                   (while (and (> p b)
                                               (let ((ch (char-before p)))
                                                 (or (eq ch ?\s) (<= ?\t ch ?\r))))
                                     (setq p (1- p)))
                                   p)
                               (+ b (min len (max 0 ec))))))
                   (when (< beg end)
                     (push (cons beg end) res)))
               (when-let* ((sp (omnidiff-engine-range-row-char-span
                                range r (buffer-substring-no-properties b e))))
                 (push (cons (+ b (car sp)) (+ b (cdr sp))) res))))
            (nreverse res)))))))

(defun omnidiff-engine--lis (pairs)
  "Return the longest increasing subsequence of PAIRS by `cdr' in O(K log K)."
  (let ((k (length pairs)))
    (if (<= k 1)
        pairs
      (let ((pv (vconcat pairs))
            (tails (make-vector k 0))
            (tidxs (make-vector k 0))
            (prev (make-vector k -1))
            (sz 0))
        (dotimes (i k)
          (let* ((ai (cdr (aref pv i)))
                 (lo 0)
                 (hi sz))
            (while (< lo hi)
              (let ((m (/ (+ lo hi) 2)))
                (if (< (aref tails m) ai)
                    (setq lo (1+ m))
                  (setq hi m))))
            (aset prev i (if (> lo 0) (aref tidxs (1- lo)) -1))
            (aset tails lo ai)
            (aset tidxs lo i)
            (when (= lo sz)
              (cl-incf sz))))
        (cl-loop with res = nil
                 for c = (aref tidxs (1- sz)) then (aref prev c)
                 while (>= c 0)
                 do (push (aref pv c) res)
                 finally return res)))))

(defun omnidiff-engine--elisp-lcs (va vb &optional max-cells)
  "Pure-Elisp reference implementation of prefix/suffix + DP LCS on VA and VB."
  (let ((b0 0) (a0 0)
        (b1 (length va)) (a1 (length vb))
        pre suf mid)
    (while (and (< b0 b1) (< a0 a1) (equal (aref va b0) (aref vb a0)))
      (push (cons b0 a0) pre)
      (cl-incf b0)
      (cl-incf a0))
    (while (and (< b0 b1) (< a0 a1) (equal (aref va (1- b1)) (aref vb (1- a1))))
      (cl-decf b1)
      (cl-decf a1)
      (push (cons b1 a1) suf))
    (let ((bn (- b1 b0))
          (an (- a1 a0)))
      (when (and (> bn 0) (> an 0) (or (null max-cells) (<= (* bn an) max-cells)))
        (let* ((st (1+ an))
               (dp (make-vector (* (1+ bn) st) 0))
               (i 0) (j 0))
          (cl-loop for r downfrom (1- bn) to 0
                   for bv = (aref va (+ b0 r))
                   for ro = (* r st)
                   for no = (* (1+ r) st) do
                   (cl-loop for c downfrom (1- an) to 0 do
                            (aset dp (+ ro c)
                                  (if (equal bv (aref vb (+ a0 c)))
                                      (1+ (aref dp (+ no c 1)))
                                    (max (aref dp (+ no c))
                                         (aref dp (+ ro c 1)))))))
          (while (and (< i bn) (< j an))
            (cond ((equal (aref va (+ b0 i)) (aref vb (+ a0 j)))
                   (push (cons (+ b0 i) (+ a0 j)) mid)
                   (cl-incf i)
                   (cl-incf j))
                  ((>= (aref dp (+ (* (1+ i) st) j))
                       (aref dp (+ (* i st) (1+ j))))
                   (cl-incf i))
                  (t (cl-incf j))))
          (setq mid (nreverse mid)))))
    (nconc (nreverse pre) mid suf)))

(defun omnidiff-engine--lcs (va vb &optional max-cells)
  "Return matched `(I . J)' pairs between VA and VB via native C or Elisp LCS."
  (if (and (omnidiff-engine-core-available-p) (fboundp 'omnidiff-core-lcs))
      (omnidiff-core-lcs va vb max-cells)
    (omnidiff-engine--elisp-lcs va vb max-cells)))

(defun omnidiff-engine--match-anchors (bvec b-rows avec a-rows)
  "Compute strictly increasing `(BEFORE . AFTER)' anchors via Patience+LCS."
  (cl-flet ((index-unique (v rs lo hi)
              (let ((ht (make-hash-table :test #'equal :size (max 16 (- hi lo)))))
                (cl-loop for i from lo below hi
                         for l = (aref v (aref rs i))
                         do (puthash l (if (gethash l ht) :dup i) ht))
                ht)))
    (let (anc (stk (list (list 0 (length b-rows) 0 (length a-rows)))))
      (while stk
        (pcase-let ((`(,b0 ,b1 ,a0 ,a1) (pop stk)))
          (while (and (< b0 b1) (< a0 a1)
                      (equal (aref bvec (aref b-rows b0))
                             (aref avec (aref a-rows a0))))
            (push (cons (aref b-rows b0) (aref a-rows a0)) anc)
            (cl-incf b0)
            (cl-incf a0))
          (while (and (< b0 b1) (< a0 a1)
                      (equal (aref bvec (aref b-rows (1- b1)))
                             (aref avec (aref a-rows (1- a1)))))
            (cl-decf b1)
            (cl-decf a1)
            (push (cons (aref b-rows b1) (aref a-rows a1)) anc))
          (when (and (< b0 b1) (< a0 a1))
            (let* ((bn (- b1 b0))
                   (an (- a1 a0))
                   (bp (index-unique bvec b-rows b0 b1))
                   (ap (index-unique avec a-rows a0 a1))
                   (lis (omnidiff-engine--lis
                         (cl-loop for bi from b0 below b1
                                  for l = (aref bvec (aref b-rows bi))
                                  for ai = (and (integerp (gethash l bp)) (gethash l ap))
                                  when (integerp ai) collect (cons bi ai)))))
              (cond
               (lis
                (let ((pb b0) (pa a0))
                  (dolist (p lis)
                    (push (cons (aref b-rows (car p)) (aref a-rows (cdr p))) anc)
                    (when (and (< pb (car p)) (< pa (cdr p)))
                      (push (list pb (car p) pa (cdr p)) stk))
                    (setq pb (1+ (car p)) pa (1+ (cdr p))))
                  (when (and (< pb b1) (< pa a1))
                    (push (list pb b1 pa a1) stk))))
               ((<= (* bn an) 250000)
                (let ((sub-b (vconcat (cl-loop for i from b0 below b1
                                               collect (aref bvec (aref b-rows i)))))
                      (sub-a (vconcat (cl-loop for j from a0 below a1
                                               collect (aref avec (aref a-rows j))))))
                  (dolist (m (omnidiff-engine--lcs sub-b sub-a))
                    (push (cons (aref b-rows (+ b0 (car m)))
                                (aref a-rows (+ a0 (cdr m))))
                          anc))))
               (t
                (let ((win (max 64 (/ an 4)))
                      (nai a0)
                      (pos (make-hash-table :test #'equal :size (max 16 an))))
                  (cl-loop for ai downfrom (1- a1) to a0
                           for l = (aref avec (aref a-rows ai))
                           do (puthash l (cons ai (gethash l pos)) pos))
                  (cl-loop for bi from b0 below b1
                           while (< nai a1)
                           for br = (aref b-rows bi)
                           for l = (aref bvec br)
                           for cs = (gethash l pos) do
                           (while (and cs (< (car cs) nai))
                             (setq cs (cdr cs)))
                           (puthash l cs pos)
                           (when (and cs (<= (- (car cs) nai) win))
                             (push (cons br (aref a-rows (car cs))) anc)
                             (puthash l (cdr cs) pos)
                             (setq nai (1+ (car cs))))))))))))
      (omnidiff-engine--sort-by-car anc))))

(defun omnidiff-engine--refine-skeletons (anchors bvec avec b-hunks a-hunks)
  "Match partially edited lines with identical unpainted skeletons in gaps."
  (let ((nb (length bvec)) (na (length avec))
        b-sp a-sp b-sk a-sk extra (cb -1) (ca -1))
    (cl-flet ((row-spans (hs v)
                (let ((tbl (make-hash-table :test #'eql)))
                  (dolist (h hs)
                    (unless (eq (omnidiff-json-hunk-operation h) 'move)
                      (dolist (seg (omnidiff-engine-range-line-spans
                                    (omnidiff-json-hunk-range h) v))
                        (puthash (car seg)
                                 (cons (cons (cadr seg) (caddr seg))
                                       (gethash (car seg) tbl))
                                 tbl))))
                  (maphash (lambda (r sp)
                             (puthash r (omnidiff-engine--sort-by-car sp) tbl))
                           tbl)
                  tbl))
              (extract-skels (v sp out lo hi)
                (when-let* ((rows
                             (cl-loop
                              for r from (1+ lo) below hi
                              for l = (aref v r)
                              for s = (gethash r sp)
                              for sk = (if (null s)
                                           (string-trim l)
                                         (let ((len (length l)) (p 0) ps)
                                           (dolist (x s)
                                             (when (> (max p (car x)) p)
                                               (push (substring l p (car x)) ps))
                                             (setq p (max p (min len (cdr x)))))
                                           (when (< p len)
                                             (push (substring l p) ps))
                                           (string-trim (apply #'concat (nreverse ps)))))
                              when (>= (length sk) 2)
                              do (aset out r sk) and collect r)))
                  (vconcat rows))))
      (dolist (bd (append anchors (list (cons nb na))))
        (let ((nb1 (car bd)) (na1 (cdr bd)))
          (when (and (> (- nb1 cb) 1) (> (- na1 ca) 1))
            (unless b-sp
              (setq b-sp (row-spans b-hunks bvec)
                    a-sp (row-spans a-hunks avec)
                    b-sk (make-vector nb nil)
                    a-sk (make-vector na nil)))
            (when-let* ((br (extract-skels bvec b-sp b-sk cb nb1))
                        (ar (extract-skels avec a-sp a-sk ca na1)))
              (dolist (m (omnidiff-engine--match-anchors b-sk br a-sk ar))
                (push m extra))))
          (setq cb nb1 ca na1))))
    (if extra
        (omnidiff-engine--sort-by-car (nconc (copy-sequence anchors) extra))
      anchors)))

(defun omnidiff-engine--normalize-lines (lines)
  "Convert LINES (vector or list) to a vector without trailing `\\r'."
  (let ((src (if (vectorp lines) lines (vconcat lines)))
        out)
    (dotimes (i (length src))
      (let* ((s (aref src i))
             (n (length s)))
        (when (and (> n 0) (= (aref s (1- n)) ?\r))
          (unless out (setq out (copy-sequence src)))
          (aset out i (substring s 0 (1- n))))))
    (or out src)))

(defun omnidiff-engine-compute-alignment (before-lines after-lines json-diff)
  "Compute `omnidiff-line-alignment' between BEFORE-LINES and AFTER-LINES."
  (cl-labels
      ((mark-rows (hs n)
         (let ((mk (make-vector n nil)))
           (dolist (h hs)
             (when-let* ((r (omnidiff-json-hunk-range h))
                         (lr (omnidiff-engine-range-last-row r n)))
               (cl-loop for i from (omnidiff-json-range-start-row r) to lr
                        do (aset mk i t))))
           mk))
       (each-move (hs sl dl fn)
         (dolist (h hs)
           (when-let* ((dr (and (eq (omnidiff-json-hunk-operation h) 'move)
                                (omnidiff-json-hunk-move-target h)))
                       (sr (omnidiff-json-hunk-range h))
                       (s0 (omnidiff-json-range-start-row sr))
                       (s1 (omnidiff-engine-range-last-row sr sl))
                       (d0 (omnidiff-json-range-start-row dr))
                       (d1 (omnidiff-engine-range-last-row dr dl)))
             (let ((ss (- s1 s0))
                   (ds (- d1 d0)))
               (cl-loop for r from s0 to s1
                        for mapped = (if (= ss 0)
                                         d0
                                       (min d1 (+ d0 (round (* (float (- r s0)) ds) ss))))
                        do (funcall fn r mapped)))))))
    (let* ((bv (omnidiff-engine--normalize-lines before-lines))
           (av (omnidiff-engine--normalize-lines after-lines))
           (nb (length bv)) (na (length av))
           (b2a (make-vector nb nil))
           (a2b (make-vector na nil))
           (bhs (omnidiff-json-side-hunks (omnidiff-json-diff-before json-diff)))
           (ahs (omnidiff-json-side-hunks (omnidiff-json-diff-after json-diff)))
           anc)
      (cond
       ((or (= nb 0) (= na 0)) nil)
       ((and (null bhs) (null ahs) (= nb na))
        (setq anc (cl-loop for i below nb
                           when (equal (aref bv i) (aref av i))
                           collect (cons i i))))
       ((> (max nb na) omnidiff-alignment-max-lines)
        (let ((bm (mark-rows bhs nb))
              (am (mark-rows ahs na))
              pre suf (bi 0) (ai 0) (bj (1- nb)) (aj (1- na)))
          (while (and (< bi nb) (< ai na)
                      (not (aref bm bi)) (not (aref am ai))
                      (equal (aref bv bi) (aref av ai)))
            (push (cons bi ai) pre)
            (cl-incf bi)
            (cl-incf ai))
          (while (and (>= bj bi) (>= aj ai)
                      (not (aref bm bj)) (not (aref am aj))
                      (equal (aref bv bj) (aref av aj)))
            (push (cons bj aj) suf)
            (cl-decf bj)
            (cl-decf aj))
          (setq anc (nconc (nreverse pre) suf))))
       (t
        (let* ((bm (mark-rows bhs nb))
               (am (mark-rows ahs na))
               (br (vconcat (cl-loop for i below nb unless (aref bm i) collect i)))
               (ar (vconcat (cl-loop for i below na unless (aref am i) collect i)))
               (by-b (make-hash-table :test #'eql))
               mp)
          (cl-flet ((add (b a)
                      (when (and (<= 0 b (1- nb)) (<= 0 a (1- na)) (null (gethash b by-b)))
                        (puthash b a by-b))))
            (each-move bhs nb na #'add)
            (each-move ahs na nb (lambda (a b) (add b a))))
          (maphash (lambda (b a) (push (cons b a) mp)) by-b)
          (setq mp (omnidiff-engine--sort-by-car mp))
          (when (and (> (length br) 0) (> (length ar) 0))
            (setq anc (omnidiff-engine--match-anchors bv br av ar)))
          (when mp
            (let (ex (cb -1) (ca -1) (rem mp))
              (dolist (bd (append anc (list (cons nb na))))
                (let ((nb1 (car bd)) (na1 (cdr bd)) cs)
                  (while (and rem (<= (caar rem) cb))
                    (setq rem (cdr rem)))
                  (while (and rem (< (caar rem) nb1))
                    (when (< ca (cdar rem) na1)
                      (push (car rem) cs))
                    (setq rem (cdr rem)))
                  (dolist (p (omnidiff-engine--lis (nreverse cs)))
                    (push p ex))
                  (setq cb nb1 ca na1)))
              (when ex
                (setq anc (omnidiff-engine--sort-by-car
                           (nconc (copy-sequence anc) ex))))))
          (setq anc (omnidiff-engine--refine-skeletons anc bv av bhs ahs)))))
      (dolist (p anc)
        (aset b2a (car p) (cdr p))
        (aset a2b (cdr p) (car p)))
      (make-omnidiff-line-alignment
       :before-to-after b2a :after-to-before a2b
       :anchors anc :anchor-vec (vconcat anc)))))

(defun omnidiff-engine--anchor-bsearch (avec before-p target strict)
  "Return smallest index in AVEC with side row >= TARGET (or > if STRICT)."
  (let ((lo 0)
        (hi (length avec)))
    (while (< lo hi)
      (let* ((m (/ (+ lo hi) 2))
             (p (aref avec m))
             (s (if before-p (car p) (cdr p))))
        (if (if strict (<= s target) (< s target))
            (setq lo (1+ m))
          (setq hi m))))
    lo))

(defun omnidiff-engine-alignment-direct-anchor (alignment side row)
  "Return counterpart 0-based row if ROW on SIDE is directly anchored, or nil."
  (let* ((av (omnidiff-line-alignment-anchor-vec alignment))
         (bp (eq side 'before))
         (i (omnidiff-engine--anchor-bsearch av bp row nil)))
    (when (< i (length av))
      (let ((p (aref av i)))
        (when (= (if bp (car p) (cdr p)) row)
          (if bp (cdr p) (car p)))))))

(defun omnidiff-engine-alignment-surrounding-anchors (alignment side r0 &optional r1)
  "Return `(PREV . NEXT)' anchor pairs strictly surrounding [R0, R1] on SIDE."
  (let* ((av (omnidiff-line-alignment-anchor-vec alignment))
         (bp (eq side 'before))
         (i0 (omnidiff-engine--anchor-bsearch av bp r0 nil))
         (i1 (omnidiff-engine--anchor-bsearch av bp (or r1 r0) t)))
    (cons (when (> i0 0) (aref av (1- i0)))
          (when (< i1 (length av)) (aref av i1)))))

(defun omnidiff-engine-map-row (alignment side row)
  "Map 0-based ROW on SIDE (`before' or `after') to its counterpart row."
  (let* ((bp (eq side 'before))
         (vec (if bp
                  (omnidiff-line-alignment-before-to-after alignment)
                (omnidiff-line-alignment-after-to-before alignment)))
         (dl (length (if bp
                         (omnidiff-line-alignment-after-to-before alignment)
                       (omnidiff-line-alignment-before-to-after alignment))))
         (sl (length vec)))
    (if (<= dl 0)
        0
      (let* ((ms (max 0 (1- sl)))
             (md (1- dl))
             (cl (omnidiff-engine--clamp row 0 ms))
             (dir (and (< cl sl) (aref vec cl)))
             (av (omnidiff-line-alignment-anchor-vec alignment))
             (al (length av)))
        (cond
         ((integerp dir) (omnidiff-engine--clamp dir 0 md))
         ((= al 0)
          (if (<= ms 0)
              0
            (omnidiff-engine--clamp (round (* (float cl) md) ms) 0 md)))
         (t
          (let* ((sfn (if bp #'car #'cdr))
                 (dfn (if bp #'cdr #'car))
                 (lo (omnidiff-engine--anchor-bsearch av bp cl t))
                 (pr (when (> lo 0) (aref av (1- lo))))
                 (nx (when (< lo al) (aref av lo)))
                 (s0 (if pr (1+ (funcall sfn pr)) 0))
                 (d0 (if pr (1+ (funcall dfn pr)) 0))
                 (s1 (if nx (1- (funcall sfn nx)) ms))
                 (d1 (if nx (1- (funcall dfn nx)) md)))
            (cond ((> d0 d1)
                   (omnidiff-engine--clamp
                    (cond (nx (funcall dfn nx)) (pr (funcall dfn pr)) (t 0))
                    0 md))
                  ((<= s1 s0) (omnidiff-engine--clamp d0 0 md))
                  (t (let ((interp (+ d0 (round (* (float (- cl s0)) (- d1 d0))
                                                (- s1 s0)))))
                       (omnidiff-engine--clamp
                        (omnidiff-engine--clamp interp 0 md) d0 d1)))))))))))

(defsubst omnidiff-engine--pos-le-p (r1 c1 r2 c2)
  "Return non-nil when `(R1, C1)' is at or before `(R2, C2)'."
  (or (< r1 r2) (and (= r1 r2) (<= c1 c2))))

(defun omnidiff-engine-range-contains-p (range row col)
  "Return non-nil if right-open RANGE contains (ROW, COL)."
  (when range
    (pcase-let (((cl-struct omnidiff-json-range
                            (start-row sr) (start-col sc)
                            (end-row er) (end-col ec))
                 range))
      (and (omnidiff-engine--pos-le-p sr sc row col)
           (or (< row er) (and (= row er) (< col ec)))))))

(defun omnidiff-engine--prefix-max (vec fn)
  "Return running-maximum vector of `(funcall FN elem)' over VEC."
  (let* ((n (length vec))
         (pm (make-vector n 0))
         (mx most-negative-fixnum))
    (dotimes (i n)
      (aset pm i (setq mx (max mx (funcall fn (aref vec i))))))
    pm))

(defun omnidiff-engine--interval-index (bounds)
  "Return `(ORDER . PMAX)' interval index over non-nil `(LO . HI)' in BOUNDS."
  (when-let* ((idxs (cl-loop for i below (length bounds)
                             when (aref bounds i) collect i)))
    (let ((ord (vconcat
                (sort idxs
                      (lambda (i j)
                        (let ((li (car (aref bounds i)))
                              (lj (car (aref bounds j))))
                          (if (/= li lj) (< li lj) (< i j))))))))
      (cons ord (omnidiff-engine--prefix-max
                 ord (lambda (idx) (cdr (aref bounds idx))))))))

(defun omnidiff-engine--scan-interval-index (idx bounds lo hi fn)
  "Call FN on original indices in `(ORDER . PMAX)' IDX intersecting [LO, HI]."
  (when idx
    (let* ((ord (car idx))
           (pmax (cdr idx))
           (n (length ord))
           (k (omnidiff-engine-bsearch-lower pmax lo)))
      (while (and (< k n) (<= (car (aref bounds (aref ord k))) hi))
        (funcall fn (aref ord k))
        (cl-incf k)))))

(defun omnidiff-engine--side-index (side)
  "Ensure SIDE has cached `hunk-vec' and `prefix-max-row' for its `hunks'."
  (let ((hs (omnidiff-json-side-hunks side)))
    (if (and (omnidiff-json-side-hunk-vec side)
             (eq (omnidiff-json-side-indexed-hunks side) hs))
        (cons (omnidiff-json-side-hunk-vec side)
              (omnidiff-json-side-prefix-max-row side))
      (let* ((v (vconcat hs))
             (n (length v)))
        (when (cl-loop for i from 1 below n
                       thereis (omnidiff-engine--hunk-less-p (aref v i) (aref v (1- i))))
          (setq v (vconcat (sort (append v nil) #'omnidiff-engine--hunk-less-p))))
        (let ((pm (omnidiff-engine--prefix-max
                   v (lambda (h)
                       (omnidiff-engine--effective-last-row
                        (omnidiff-json-hunk-range h))))))
          (setf (omnidiff-json-side-hunk-vec side) v
                (omnidiff-json-side-prefix-max-row side) pm
                (omnidiff-json-side-indexed-hunks side) hs)
          (cons v pm))))))

(defun omnidiff-engine-hunk-at (side row col &optional fallback-on-row)
  "Return the most specific `omnidiff-json-hunk' in SIDE at (ROW, COL)."
  (when side
    (let ((bc (or col 0))
          exact (edr most-positive-fixnum) (edc most-positive-fixnum)
          on-row (odist most-positive-fixnum))
      (cl-flet ((consider (h)
                  (let* ((r (omnidiff-json-hunk-range h))
                         (sr (omnidiff-json-range-start-row r)))
                    (cond
                     ((omnidiff-engine-range-contains-p r row bc)
                      (let ((dr (- (omnidiff-json-range-end-row r) sr))
                            (dc (- (omnidiff-json-range-end-col r)
                                   (omnidiff-json-range-start-col r))))
                        (when (or (< dr edr) (and (= dr edr) (< dc edc)))
                          (setq exact h edr dr edc dc))))
                     ((and fallback-on-row (null exact))
                      (when-let* ((lr (omnidiff-engine-range-last-row r)))
                        (when (<= sr row lr)
                          (let ((d (if (= sr row)
                                       (abs (- (omnidiff-json-range-start-col r) bc))
                                     0)))
                            (when (< d odist)
                              (setq on-row h odist d))))))))))
        (cond
         ((and (omnidiff-json-side-p side) (omnidiff-json-side-hunks side))
          (pcase-let* ((`(,hv . ,pm) (omnidiff-engine--side-index side))
                       (n (length hv))
                       (i (omnidiff-engine-bsearch-lower pm row)))
            (while (and (< i n)
                        (<= (omnidiff-json-range-start-row
                             (omnidiff-json-hunk-range (aref hv i)))
                            row))
              (consider (aref hv i))
              (cl-incf i))))
         ((listp side)
          (cl-loop for h in side
                   while (<= (omnidiff-json-range-start-row
                              (omnidiff-json-hunk-range h))
                             row)
                   do (consider h)))))
      (or exact on-row))))

(defun omnidiff-engine--op-counterpart-priority (src-op dst-op)
  "Return numeric preference (lower is better) for pairing SRC-OP and DST-OP."
  (cond ((or (and (eq src-op 'update) (eq dst-op 'update))
             (and (eq src-op 'delete) (eq dst-op 'insert))
             (and (eq src-op 'insert) (eq dst-op 'delete))
             (and (eq src-op 'move) (eq dst-op 'move)))
         0)
        ((eq dst-op 'move) 3)
        ((or (eq src-op 'update) (eq dst-op 'update)) 1)
        (t 2)))

(defun omnidiff-engine--inline-updates (side row)
  "Return disjoint single-line updates on ROW, or nil if ambiguous."
  (pcase-let* ((`(,hs . ,pm) (omnidiff-engine--side-index side))
               (n (length hs))
               (i (omnidiff-engine-bsearch-lower pm row))
               (end 0)
               (result nil))
    (catch 'ambiguous
      (while (and (< i n)
                  (<= (omnidiff-json-range-start-row
                       (omnidiff-json-hunk-range (aref hs i)))
                      row))
        (let* ((h (aref hs i))
               (r (omnidiff-json-hunk-range h)))
          (when (and (eq (omnidiff-json-hunk-operation h) 'update)
                     (>= (omnidiff-engine--effective-last-row r) row))
            (unless (and (= row (omnidiff-json-range-start-row r)
                            (omnidiff-json-range-end-row r))
                         (<= end (omnidiff-json-range-start-col r)))
              (throw 'ambiguous nil))
            (setq end (omnidiff-json-range-end-col r))
            (push h result)))
        (cl-incf i))
      (nreverse result))))

(defun omnidiff-engine--ordered-update (src dst hunk row mapped)
  "Pair equal-count inline updates by order rather than nearest column."
  (when-let* ((from (omnidiff-engine--inline-updates src row))
              (_ (cdr from))
              (to (omnidiff-engine--inline-updates dst mapped))
              (_ (= (length from) (length to)))
              (index (cl-position hunk from :test #'eq)))
    (nth index to)))

(defun omnidiff-engine-counterpart-at (json-diff alignment side row byte-col)
  "Return `(OTHER-SIDE . COUNTERPART-RANGE)' for (ROW, BYTE-COL) on SIDE."
  (let* ((col (or byte-col 0))
         (bp (eq side 'before))
         (other (if bp 'after 'before))
         (src (if bp (omnidiff-json-diff-before json-diff)
                (omnidiff-json-diff-after json-diff)))
         (dst (if bp (omnidiff-json-diff-after json-diff)
                (omnidiff-json-diff-before json-diff)))
         (hk (omnidiff-engine-hunk-at src row col)))
    (cons
     other
     (cond
      ((and hk (eq (omnidiff-json-hunk-operation hk) 'move)
            (omnidiff-json-hunk-move-target hk))
       (omnidiff-json-hunk-move-target hk))
      (hk
       (let* ((sop (omnidiff-json-hunk-operation hk))
              (sr (omnidiff-json-hunk-range hk))
              (s0 (omnidiff-json-range-start-row sr))
              (s1 (omnidiff-engine--effective-last-row sr))
              (dv (if bp (omnidiff-line-alignment-after-to-before alignment)
                    (omnidiff-line-alignment-before-to-after alignment)))
              (dl (length dv))
              (mr (omnidiff-engine-map-row alignment side row))
              (m0 (omnidiff-engine-map-row alignment side s0))
              (m1 (omnidiff-engine-map-row alignment side s1))
              (lo (min mr m0 m1))
              (hi (max mr m0 m1))
              best (bp0 99) (brd most-positive-fixnum) (bcd most-positive-fixnum))
         (when (and dst (omnidiff-json-side-hunks dst))
           (pcase-let* ((`(,dhv . ,dpm) (omnidiff-engine--side-index dst))
                        (dn (length dhv))
                        (di (omnidiff-engine-bsearch-lower dpm lo)))
             (while (and (< di dn)
                         (<= (omnidiff-json-range-start-row
                              (omnidiff-json-hunk-range (aref dhv di)))
                             hi))
               (let* ((dh (aref dhv di))
                      (dr (omnidiff-json-hunk-range dh))
                      (d0 (omnidiff-json-range-start-row dr))
                      (d1 (omnidiff-engine--effective-last-row dr)))
                 (when (and (<= lo d1)
                            (cl-loop for r from (max lo d0) to (min hi d1)
                                     for bk = (and (<= 0 r (1- dl)) (aref dv r))
                                     thereis (or (null bk) (<= s0 bk s1))))
                   (let* ((p (omnidiff-engine--op-counterpart-priority
                              sop (omnidiff-json-hunk-operation dh)))
                          (rd (cond ((< mr d0) (- d0 mr))
                                    ((> mr d1) (- mr d1))
                                    (t 0)))
                          (cd (abs (- (omnidiff-json-range-start-col dr) col))))
                     (when (and (< p 3)
                                (or (< p bp0)
                                    (and (= p bp0) (< rd brd))
                                    (and (= p bp0) (= rd brd) (< cd bcd))))
                       (setq best dh bp0 p brd rd bcd cd)))))
               (cl-incf di))))
         (when (and best (eq sop 'update)
                    (eq (omnidiff-json-hunk-operation best) 'update)
                    (= row s0 s1))
           (setq best (or (omnidiff-engine--ordered-update src dst hk row mr) best)))
         (if best
             (omnidiff-json-hunk-range best)
           (make-omnidiff-json-range :start-row mr :end-row mr))))
      (t
       (let ((mr (omnidiff-engine-map-row alignment side row)))
         (make-omnidiff-json-range :start-row mr :end-row (1+ mr))))))))

(defun omnidiff-engine--coalesce-hunks (hunks anc-vec)
  "Coalesce sorted HUNKS into `(NON-MOVE-GROUPS . MOVE-GROUPS)'."
  (let ((al (length anc-vec)) non-m mv)
    (cl-flet ((union-range (r1 r2)
                (pcase-let (((cl-struct omnidiff-json-range
                                        (start-row s1r) (start-col s1c)
                                        (end-row e1r) (end-col e1c))
                             r1)
                            ((cl-struct omnidiff-json-range
                                        (start-row s2r) (start-col s2c)
                                        (end-row e2r) (end-col e2c))
                             r2))
                  (let ((sf (omnidiff-engine--pos-le-p s1r s1c s2r s2c))
                        (es (omnidiff-engine--pos-le-p e1r e1c e2r e2c)))
                    (make-omnidiff-json-range
                     :start-row (if sf s1r s2r) :start-col (if sf s1c s2c)
                     :end-row (if es e2r e1r) :end-col (if es e2c e1c))))))
      (dolist (h hunks)
        (let* ((op (omnidiff-json-hunk-operation h))
               (rng (omnidiff-json-hunk-range h))
               (mt (omnidiff-json-hunk-move-target h))
               (ref (omnidiff-json-hunk-reference-line h))
               (sr (omnidiff-json-range-start-row rng))
               (lr (omnidiff-engine--effective-last-row rng))
               (mp (eq op 'move))
               (prev (car (if mp mv non-m)))
               (plr (and prev (omnidiff-engine--hunk-group-last-row prev)))
               (pmt (and prev mp (omnidiff-engine--hunk-group-move-target prev))))
          (if (and prev
                   (if mp
                       (and (<= sr (1+ plr))
                            (if (and mt pmt)
                                (<= (omnidiff-json-range-start-row pmt)
                                    (omnidiff-json-range-start-row mt)
                                    (1+ (omnidiff-engine--effective-last-row pmt)))
                              (and (null mt) (null pmt))))
                     (or (<= sr plr)
                         (and (= sr (1+ plr))
                              (eq op (omnidiff-engine--hunk-group-operation prev))
                              (not (and (< plr al) (aref anc-vec plr)))
                              (not (and (< sr al) (aref anc-vec sr)))))))
              (progn
                (when (and (not mp) (eq op 'update))
                  (setf (omnidiff-engine--hunk-group-operation prev) 'update))
                (setf (omnidiff-engine--hunk-group-range prev)
                      (union-range (omnidiff-engine--hunk-group-range prev) rng)
                      (omnidiff-engine--hunk-group-last-row prev)
                      (max (omnidiff-engine--hunk-group-last-row prev) lr))
                (when (and mp mt pmt)
                  (setf (omnidiff-engine--hunk-group-move-target prev)
                        (union-range pmt mt)))
                (unless (omnidiff-engine--hunk-group-reference-line prev)
                  (setf (omnidiff-engine--hunk-group-reference-line prev) ref)))
            (let ((g (make-omnidiff-engine--hunk-group
                      :operation op :range rng :move-target (and mp mt)
                      :reference-line ref :start-row sr :last-row lr)))
              (if mp (push g mv) (push g non-m)))))))
    (cons (nreverse non-m) (nreverse mv))))

(defun omnidiff-engine-stop-sort-key (stop &optional alignment)
  "Return reading-order sort key `(AFTER-ROW BEFORE-ROW COL)' for STOP."
  (let* ((r (omnidiff-change-stop-range stop))
         (cp (omnidiff-change-stop-counterpart-range stop))
         (sr (omnidiff-json-range-start-row r))
         (sc (omnidiff-json-range-start-col r))
         (csr (when cp (omnidiff-json-range-start-row cp))))
    (if (eq (omnidiff-change-stop-side stop) 'after)
        (list sr (or csr (if alignment (omnidiff-engine-map-row alignment 'after sr) sr)) sc)
      (list (or csr (if alignment (omnidiff-engine-map-row alignment 'before sr) sr)) sr sc))))

(defun omnidiff-engine-stop-key-less-p (k1 k2)
  "Return non-nil if 3-element integer sort key K1 precedes K2."
  (cond ((/= (car k1) (car k2)) (< (car k1) (car k2)))
        ((/= (cadr k1) (cadr k2)) (< (cadr k1) (cadr k2)))
        (t (< (caddr k1) (caddr k2)))))

(defsubst omnidiff-engine--edit-groups-overlap-p (aap bp alo ahi a0 a1 b0 b1 ba)
  "Return non-nil when A and B edit bounds intersect under anchor flags AAP, BP."
  (let ((abv (and (<= alo b1) (<= b0 ahi)))
        (bav (and (<= (car ba) a1) (<= a0 (cdr ba)))))
    (cond ((and aap bp) (and abv bav))
          (aap abv)
          (bp bav)
          (t (or abv bav)))))

(defun omnidiff-engine--best-before-edit (ag aap ab b-edits bu bpm bap bm bidx)
  "Return best unmatched index in B-EDITS pairing with after group AG, or nil."
  (let ((nb (length b-edits)))
    (when (> nb 0)
      (let* ((aop (omnidiff-engine--hunk-group-operation ag))
             (a0 (omnidiff-engine--hunk-group-start-row ag))
             (a1 (omnidiff-engine--hunk-group-last-row ag))
             (alo (car ab)) (ahi (cdr ab))
             best (bp0 99) (bd most-positive-fixnum))
        (cl-flet ((consider (bi)
                    (unless (aref bu bi)
                      (let* ((bg (aref b-edits bi))
                             (b0 (omnidiff-engine--hunk-group-start-row bg))
                             (b1 (omnidiff-engine--hunk-group-last-row bg))
                             (ba (aref bm bi)))
                        (when (omnidiff-engine--edit-groups-overlap-p
                               aap (aref bap bi) alo ahi a0 a1 b0 b1 ba)
                          (let ((p (omnidiff-engine--op-counterpart-priority
                                    aop (omnidiff-engine--hunk-group-operation bg)))
                                (d (+ (abs (- alo b0)) (abs (- (car ba) a0)))))
                            (when (or (< p bp0)
                                      (and (= p bp0) (< d bd))
                                      (and (= p bp0) (= d bd)
                                           (or (null best) (< bi best))))
                              (setq best bi bp0 p bd d))))))))
          (let ((bi (omnidiff-engine-bsearch-lower bpm alo)))
            (while (and (< bi nb)
                        (<= (omnidiff-engine--hunk-group-start-row (aref b-edits bi)) ahi))
              (consider bi)
              (cl-incf bi)))
          (unless aap
            (omnidiff-engine--scan-interval-index bidx bm a0 a1 #'consider)))
        best))))

(defun omnidiff-engine--pair-edits (a-edits b-edits a-anc b-anc alignment)
  "Pair non-move edit groups in O((na+nb) log nb); return `(STOPS . BOXES)'."
  (cl-flet ((mapped-bounds (side g)
              (let ((m0 (omnidiff-engine-map-row
                         alignment side (omnidiff-engine--hunk-group-start-row g)))
                    (m1 (omnidiff-engine-map-row
                         alignment side (omnidiff-engine--hunk-group-last-row g))))
                (cons (min m0 m1) (max m0 m1))))
            (anchored-p (g vec)
              (cl-loop for r from (max 0 (omnidiff-engine--hunk-group-start-row g))
                       to (min (omnidiff-engine--hunk-group-last-row g) (1- (length vec)))
                       thereis (aref vec r))))
    (let* ((na (length a-edits))
           (nb (length b-edits))
           (bu (make-vector nb nil))
           (bm (vconcat (cl-loop for g across b-edits collect (mapped-bounds 'before g))))
           (bap (vconcat (cl-loop for g across b-edits collect (anchored-p g b-anc))))
           (bpm (omnidiff-engine--prefix-max b-edits #'omnidiff-engine--hunk-group-last-row))
           (bidx (when (and (> nb 0) (> na 0)) (omnidiff-engine--interval-index bm)))
           boxes stops)
      (dotimes (ai na)
        (let* ((ag (aref a-edits ai))
               (aop (omnidiff-engine--hunk-group-operation ag))
               (ar (omnidiff-engine--hunk-group-range ag))
               (aref0 (omnidiff-engine--hunk-group-reference-line ag))
               (a0 (omnidiff-engine--hunk-group-start-row ag))
               (a1 (omnidiff-engine--hunk-group-last-row ag))
               (aap (anchored-p ag a-anc))
               (ab (mapped-bounds 'after ag))
               (best (omnidiff-engine--best-before-edit
                      ag aap ab b-edits bu bpm bap bm bidx)))
          (if (null best)
              (push (make-omnidiff-change-stop
                     :side 'after :operation aop :range ar
                     :counterpart-side 'before :reference-line aref0)
                    stops)
            (let ((bg (aref b-edits best)))
              (aset bu best t)
              (push (list a0 a1
                          (omnidiff-engine--hunk-group-start-row bg)
                          (omnidiff-engine--hunk-group-last-row bg))
                    boxes)
              (push (make-omnidiff-change-stop
                     :side 'after :operation 'update :range ar
                     :counterpart-side 'before
                     :counterpart-range (omnidiff-engine--hunk-group-range bg)
                     :reference-line (or aref0 (omnidiff-engine--hunk-group-reference-line bg)))
                    stops)))))
      (dotimes (bi nb)
        (unless (aref bu bi)
          (let ((bg (aref b-edits bi)))
            (push (make-omnidiff-change-stop
                   :side 'before :operation (omnidiff-engine--hunk-group-operation bg)
                   :range (omnidiff-engine--hunk-group-range bg)
                   :counterpart-side 'after
                   :reference-line (omnidiff-engine--hunk-group-reference-line bg))
                  stops))))
      (cons (nreverse stops) (nreverse boxes)))))

(defun omnidiff-engine--pair-moves (a-moves b-moves boxes)
  "Pair move groups in O((na+nb) log (nb+P)), suppressing subsumed shifts."
  (let* ((na (length a-moves))
         (nb (length b-moves))
         (bu (make-vector nb nil))
         (bv (vconcat boxes))
         (np (length bv))
         (box-pm (omnidiff-engine--prefix-max bv #'cadr))
         (bm-pm (omnidiff-engine--prefix-max b-moves #'omnidiff-engine--hunk-group-last-row))
         (bmt (vconcat (cl-loop for g across b-moves
                                for mt = (omnidiff-engine--hunk-group-move-target g)
                                collect (when mt
                                          (cons (omnidiff-json-range-start-row mt)
                                                (omnidiff-engine--effective-last-row mt))))))
         (bidx (omnidiff-engine--interval-index bmt))
         stops)
    (cl-flet ((subsumed-p (a0 a1 b0 b1)
                (when (> np 0)
                  (cl-loop for i from (omnidiff-engine-bsearch-lower box-pm a1) below np
                           for (ea0 ea1 eb0 eb1) = (aref bv i)
                           while (<= ea0 a0)
                           thereis (and (<= a1 ea1) (<= eb0 b0) (<= b1 eb1))))))
      (dotimes (ai na)
        (let* ((ag (aref a-moves ai))
               (ar (omnidiff-engine--hunk-group-range ag))
               (amt (omnidiff-engine--hunk-group-move-target ag))
               (aref0 (omnidiff-engine--hunk-group-reference-line ag))
               (a0 (omnidiff-engine--hunk-group-start-row ag))
               (a1 (omnidiff-engine--hunk-group-last-row ag))
               (m0 (when amt (omnidiff-json-range-start-row amt)))
               (m1 (when amt (omnidiff-engine--effective-last-row amt)))
               best (bd most-positive-fixnum))
          (cl-flet ((consider (bi)
                      (unless (aref bu bi)
                        (let* ((bg (aref b-moves bi))
                               (b0 (omnidiff-engine--hunk-group-start-row bg))
                               (b1 (omnidiff-engine--hunk-group-last-row bg))
                               (bb (aref bmt bi)))
                          (when (or (and m0 m1 (<= m0 b1) (<= b0 m1))
                                    (and bb (<= (car bb) a1) (<= a0 (cdr bb))))
                            (let ((d (if m0 (abs (- m0 b0)) 0)))
                              (when (or (< d bd)
                                        (and (= d bd) (or (null best) (< bi best))))
                                (setq best bi bd d))))))))
            (when (and (> nb 0) m0 m1)
              (let ((bi (omnidiff-engine-bsearch-lower bm-pm m0)))
                (while (and (< bi nb)
                            (<= (omnidiff-engine--hunk-group-start-row (aref b-moves bi)) m1))
                  (consider bi)
                  (cl-incf bi))))
            (omnidiff-engine--scan-interval-index bidx bmt a0 a1 #'consider))
          (if best
              (let ((bg (aref b-moves best)))
                (aset bu best t)
                (unless (subsumed-p a0 a1
                                    (omnidiff-engine--hunk-group-start-row bg)
                                    (omnidiff-engine--hunk-group-last-row bg))
                  (push (make-omnidiff-change-stop
                         :side 'after :operation 'move :range ar
                         :counterpart-side 'before
                         :counterpart-range (omnidiff-engine--hunk-group-range bg)
                         :reference-line (or aref0
                                             (omnidiff-engine--hunk-group-reference-line bg)))
                        stops)))
            (unless (and m0 m1 (subsumed-p a0 a1 m0 m1))
              (push (make-omnidiff-change-stop
                     :side 'after :operation 'move :range ar
                     :counterpart-side 'before :counterpart-range amt
                     :reference-line aref0)
                    stops)))))
      (dotimes (bi nb)
        (unless (aref bu bi)
          (let ((bg (aref b-moves bi))
                (bb (aref bmt bi)))
            (unless (and bb (subsumed-p (car bb) (cdr bb)
                                        (omnidiff-engine--hunk-group-start-row bg)
                                        (omnidiff-engine--hunk-group-last-row bg)))
              (push (make-omnidiff-change-stop
                     :side 'before :operation 'move
                     :range (omnidiff-engine--hunk-group-range bg)
                     :counterpart-side 'after
                     :counterpart-range (omnidiff-engine--hunk-group-move-target bg)
                     :reference-line (omnidiff-engine--hunk-group-reference-line bg))
                    stops))))))
    (nreverse stops)))

(defun omnidiff-engine-build-change-stops (json-diff alignment)
  "Build an ordered list of `omnidiff-change-stop's for JSON-DIFF and ALIGNMENT."
  (let* ((nb (length (omnidiff-line-alignment-before-to-after alignment)))
         (na (length (omnidiff-line-alignment-after-to-before alignment)))
         (ba (make-vector nb nil))
         (aa (make-vector na nil)))
    (dolist (p (omnidiff-line-alignment-anchors alignment))
      (when (< (car p) nb) (aset ba (car p) t))
      (when (< (cdr p) na) (aset aa (cdr p) t)))
    (let* ((bs (omnidiff-engine--coalesce-hunks
                (omnidiff-json-side-hunks (omnidiff-json-diff-before json-diff)) ba))
           (as (omnidiff-engine--coalesce-hunks
                (omnidiff-json-side-hunks (omnidiff-json-diff-after json-diff)) aa))
           (er (omnidiff-engine--pair-edits
                (vconcat (car as)) (vconcat (car bs)) aa ba alignment))
           (all (nconc (car er)
                       (omnidiff-engine--pair-moves
                        (vconcat (cdr as)) (vconcat (cdr bs)) (cdr er))))
           (sorted (sort (mapcar (lambda (s)
                                   (cons (omnidiff-engine-stop-sort-key s alignment) s))
                                 all)
                         (lambda (x y)
                           (omnidiff-engine-stop-key-less-p (car x) (car y))))))
      (cl-loop for (_ . s) in sorted
               for idx from 1
               do (setf (omnidiff-change-stop-index s) idx)
               collect s))))

(defun omnidiff-engine--diff-tokens (b-row b-off b-str a-row a-off a-str ref-line)
  "Diff B-STR and A-STR at token granularity; return `(SCORE B-HUNKS A-HUNKS)'."
  (when (and (> (length b-str) 0) (> (length a-str) 0))
    (cl-labels
        ((word-p (ch)
           (if (< ch 128)
               (or (<= ?a ch ?z) (<= ?A ch ?Z) (<= ?0 ch ?9) (= ch ?_))
             (and (not (omnidiff-engine--unicode-ws-p ch))
                  (not (memq (get-char-code-property ch 'general-category)
                             '(Pc Pd Ps Pe Pi Pf Po))))))
         (tokenize (str)
           (let ((len (length str)) (i 0) (bp 0) ts)
             (while (< i len)
               (let* ((ch (aref str i))
                      (si i) (sb bp)
                      (k (cond ((omnidiff-engine--unicode-ws-p ch) 'ws)
                               ((word-p ch) 'word)
                               (t 'punct)))
                      (pred (pcase k
                              ('ws #'omnidiff-engine--unicode-ws-p)
                              ('word #'word-p))))
                 (cl-incf bp (omnidiff-engine--utf8-char-bytes ch))
                 (cl-incf i)
                 (when pred
                   (while (and (< i len) (funcall pred (aref str i)))
                     (cl-incf bp (omnidiff-engine--utf8-char-bytes (aref str i)))
                     (cl-incf i)))
                 (push (list (substring str si i) sb bp k) ts)))
             (vconcat (nreverse ts))))
         (nonws-len (ts)
           (cl-loop for tk across ts
                    unless (eq (nth 3 tk) 'ws)
                    sum (- (nth 2 tk) (nth 1 tk))))
         (mk-hunk (op row off ts i0 i1)
           (let ((sc (+ off (nth 1 (aref ts i0))))
                 (ec (+ off (nth 2 (aref ts (1- i1))))))
             (when (< sc ec)
               (make-omnidiff-json-hunk
                :operation op :reference-line ref-line
                :range (make-omnidiff-json-range
                        :start-row row :start-col sc
                        :end-row row :end-col ec))))))
      (let* ((bt (tokenize b-str))
             (at (tokenize a-str))
             (pairs (omnidiff-engine--lcs
                     (cl-map 'vector #'car bt) (cl-map 'vector #'car at) 40000))
             (bnw (nonws-len bt))
             (anw (nonws-len at))
             (m 0) hw)
        (dolist (p pairs)
          (let* ((tk (aref bt (car p)))
                 (k (nth 3 tk)))
            (unless (eq k 'ws)
              (cl-incf m (- (nth 2 tk) (nth 1 tk)))
              (when (eq k 'word) (setq hw t)))))
        (let ((den (max 1 bnw anw)))
          (when (and (> (+ bnw anw) 0)
                     (>= (* m 100) (* 30 den))
                     (or hw (>= (* m 100) (* 50 den))))
            (let (bh ah (bi 0) (ai 0))
              (dolist (bd (append pairs (list (cons (length bt) (length at)))))
                (let* ((nbi (car bd)) (nai (cdr bd))
                       (hb (< bi nbi)) (ha (< ai nai)))
                  (when hb
                    (when-let* ((h (mk-hunk (if ha 'update 'delete) b-row b-off bt bi nbi)))
                      (push h bh)))
                  (when ha
                    (when-let* ((h (mk-hunk (if hb 'update 'insert) a-row a-off at ai nai)))
                      (push h ah)))
                  (setq bi (1+ nbi) ai (1+ nai))))
              (list m (nreverse bh) (nreverse ah)))))))))

(defun omnidiff-engine--emit-slice-hunk (op base-row sub-vec off-vec i0 i1 ref-line)
  "Build a single OP hunk covering slice indices [I0, I1) in SUB-VEC."
  (when (< i0 i1)
    (let* ((r0 (+ base-row i0))
           (r1 (+ base-row (1- i1)))
           (sc (aref off-vec i0))
           (lb (string-bytes (aref sub-vec (1- i1)))))
      (unless (and (= lb 0) (= i0 (1- i1)) (> sc 0))
        (make-omnidiff-json-hunk
         :operation op :reference-line ref-line
         :range (make-omnidiff-json-range
                 :start-row r0 :start-col sc
                 :end-row (if (> lb 0) r1 (1+ r1))
                 :end-col (if (> lb 0) (+ (aref off-vec (1- i1)) lb) 0)))))))

(defun omnidiff-engine--pair-gap (b0 sub-b b-offs bi0 bi1 a0 sub-a a-offs ai0 ai1 ref-line
                                     &optional partial-end-p)
  "Refine mixed gap [BI0, BI1) x [AI0, AI1) to `(PAIRED B-HUNKS A-HUNKS)'."
  (let ((bn (- bi1 bi0))
        (an (- ai1 ai0))
        bh ah (paired 0))
    (cl-flet ((eb (op i0 i1)
                (when-let* ((h (omnidiff-engine--emit-slice-hunk
                                op b0 sub-b b-offs i0 i1 ref-line)))
                  (push h bh)))
              (ea (op i0 i1)
                (when-let* ((h (omnidiff-engine--emit-slice-hunk
                                op a0 sub-a a-offs i0 i1 ref-line)))
                  (push h ah)))
              (dtok (bi ai)
                (omnidiff-engine--diff-tokens
                 (+ b0 bi) (aref b-offs bi) (aref sub-b bi)
                 (+ a0 ai) (aref a-offs ai) (aref sub-a ai) ref-line)))
      (cond
       ((and (= bn 1) (= an 1)
             (or (and (= bi0 0) (= ai0 0) (> (aref b-offs 0) 0) (> (aref a-offs 0) 0))
                 (and partial-end-p
                      (= bi0 (1- (length sub-b)))
                      (= ai0 (1- (length sub-a))))))
        (setq paired 1)
        (if-let* ((d (dtok bi0 ai0)))
            (setq bh (nreverse (copy-sequence (nth 1 d)))
                  ah (nreverse (copy-sequence (nth 2 d))))
          (eb 'update bi0 bi1)
          (ea 'update ai0 ai1)))
       ((and (> bn 0) (> an 0) (<= bn 16) (<= an 16))
        (let* ((dfs (make-vector (* bn an) nil))
               (st (1+ an))
               (dp (make-vector (* (1+ bn) st) 0))
               (ch (make-vector (* (1+ bn) st) nil)))
          (dotimes (i bn)
            (dotimes (j an)
              (aset dfs (+ (* i an) j) (dtok (+ bi0 i) (+ ai0 j)))))
          (cl-loop for i downfrom (1- bn) to 0
                   for ro = (* i st)
                   for no = (* (1+ i) st) do
                   (cl-loop for j downfrom (1- an) to 0
                            for sb = (aref dp (+ no j))
                            for sa = (aref dp (+ ro j 1))
                            for best = (max sb sa)
                            for act = (if (>= sb sa) 'sb 'sa)
                            for d = (aref dfs (+ (* i an) j)) do
                            (when (and d (> (+ (car d) (aref dp (+ no j 1))) best))
                              (setq best (+ (car d) (aref dp (+ no j 1))) act 'm))
                            (aset dp (+ ro j) best)
                            (aset ch (+ ro j) act)))
          (let ((i 0) (j 0) ds is)
            (cl-flet ((flush ()
                        (when ds (eb 'delete (+ bi0 ds) (+ bi0 i)) (setq ds nil))
                        (when is (ea 'insert (+ ai0 is) (+ ai0 j)) (setq is nil))))
              (while (and (< i bn) (< j an))
                (pcase (aref ch (+ (* i st) j))
                  ('m
                   (flush)
                   (let ((d (aref dfs (+ (* i an) j))))
                     (cl-incf paired)
                     (dolist (h (nth 1 d)) (push h bh))
                     (dolist (h (nth 2 d)) (push h ah)))
                   (cl-incf i)
                   (cl-incf j))
                  ('sb (unless ds (setq ds i)) (cl-incf i))
                  (_ (unless is (setq is j)) (cl-incf j))))
              (when (< i bn) (unless ds (setq ds i)) (setq i bn))
              (when (< j an) (unless is (setq is j)) (setq j an))
              (flush)))))
       (t (eb 'delete bi0 bi1) (ea 'insert ai0 ai1))))
    (list paired (nreverse bh) (nreverse ah))))

(defun omnidiff-engine--refine-pair (bh ah bvec avec can-exp-start can-exp-end)
  "Refine paired multi-line `update' hunks BH and AH against BVEC and AVEC."
  (let* ((br (omnidiff-json-hunk-range bh))
         (ar (omnidiff-json-hunk-range ah))
         (b0 (omnidiff-json-range-start-row br))
         (b1 (omnidiff-engine-range-last-row br (length bvec)))
         (a0 (omnidiff-json-range-start-row ar))
         (a1 (omnidiff-engine-range-last-row ar (length avec))))
    (when (and b1 a1 (or (> b1 b0) (> a1 a0)))
      (cl-flet ((end-b (r r1 l)
                  (if (> (omnidiff-json-range-end-row r) r1)
                      (string-bytes l)
                    (min (string-bytes l) (omnidiff-json-range-end-col r))))
                (has-s (v lo hi s) (cl-find s v :start lo :end hi :test #'equal))
                (slice (v r0 len sc sc-c ec-c es ee)
                  (let ((sub (make-vector len ""))
                        (offs (make-vector len 0)))
                    (dotimes (i len)
                      (let* ((l (aref v (+ r0 i)))
                             (lo (if (and (= i 0) (not es)) sc-c 0))
                             (hi (if (and (= i (1- len)) (not ee)) ec-c (length l))))
                        (when (and (= i 0) (not es)) (aset offs 0 sc))
                        (aset sub i (if (<= lo hi) (substring l lo hi) ""))))
                    (cons sub offs))))
        (let* ((b0l (aref bvec b0)) (a0l (aref avec a0))
               (b1l (aref bvec b1)) (a1l (aref avec a1))
               (bsc (min (string-bytes b0l) (omnidiff-json-range-start-col br)))
               (asc (min (string-bytes a0l) (omnidiff-json-range-start-col ar)))
               (b0c (omnidiff-engine-line-byte-to-char b0l bsc))
               (a0c (omnidiff-engine-line-byte-to-char a0l asc))
               (b1c (omnidiff-engine-line-byte-to-char b1l (end-b br b1 b1l)))
               (a1c (omnidiff-engine-line-byte-to-char a1l (end-b ar a1 a1l)))
               (es (or (and (= bsc 0) (= asc 0))
                       (and can-exp-start
                            (equal (substring b0l 0 b0c) (substring a0l 0 a0c))
                            (or (has-s avec (1+ a0) (1+ a1) b0l)
                                (has-s bvec (1+ b0) (1+ b1) a0l)))))
               (ee (or (and (= b1c (length b1l)) (= a1c (length a1l)))
                       (and can-exp-end
                            (equal (substring b1l b1c) (substring a1l a1c))
                            (or (has-s avec a0 a1 b1l)
                                (has-s bvec b0 b1 a1l)))))
               (sbl (1+ (- b1 b0))) (sal (1+ (- a1 a0)))
               (bs (slice bvec b0 sbl bsc b0c b1c es ee))
               (as (slice avec a0 sal asc a0c a1c es ee))
               (ref (or (omnidiff-json-hunk-reference-line ah)
                        (omnidiff-json-hunk-reference-line bh)))
               (anc (omnidiff-engine--match-anchors
                     (car bs) (vconcat (number-sequence 0 (1- sbl)))
                     (car as) (vconcat (number-sequence 0 (1- sal)))))
               nb na (tp 0) (cbi 0) (cai 0))
          (dolist (bd (append anc (list (cons sbl sal))))
            (let ((nbi (car bd)) (nai (cdr bd)))
              (cond
               ((and (< cbi nbi) (= cai nai))
                (when-let* ((h (omnidiff-engine--emit-slice-hunk
                                'delete b0 (car bs) (cdr bs) cbi nbi ref)))
                  (push h nb)))
               ((and (= cbi nbi) (< cai nai))
                (when-let* ((h (omnidiff-engine--emit-slice-hunk
                                'insert a0 (car as) (cdr as) cai nai ref)))
                  (push h na)))
               ((and (< cbi nbi) (< cai nai))
                (pcase-let ((`(,pc ,gb ,ga)
                             (omnidiff-engine--pair-gap
                              b0 (car bs) (cdr bs) cbi nbi
                              a0 (car as) (cdr as) cai nai ref (not ee))))
                  (cl-incf tp pc)
                  (dolist (h gb) (push h nb))
                  (dolist (h ga) (push h na)))))
              (setq cbi (1+ nbi) cai (1+ nai))))
          (when (or anc (> tp 0))
            (cons (nreverse nb) (nreverse na))))))))

(defun omnidiff-engine--isolated-update-flags (hk hunks num-rows lines-vec)
  "Return `(CAN-EXP-START . CAN-EXP-END)' when update HK is row-isolated."
  (when-let* ((r (omnidiff-json-hunk-range hk))
              (r0 (omnidiff-json-range-start-row r))
              (r1 (omnidiff-engine-range-last-row r num-rows)))
    (cl-flet ((end-col (rng l)
                (if (> (omnidiff-json-range-end-row rng) l)
                    (string-bytes (aref lines-vec l))
                  (omnidiff-json-range-end-col rng))))
      (let ((sc (omnidiff-json-range-start-col r))
            (ec0 (end-col r r1))
            (ok t) (cs t) (ce t))
        (dolist (other hunks)
          (when (and ok (not (eq other hk))
                     (not (eq (omnidiff-json-hunk-operation other) 'move)))
            (let* ((orng (omnidiff-json-hunk-range other))
                   (o0 (omnidiff-json-range-start-row orng))
                   (o1 (omnidiff-engine-range-last-row orng num-rows)))
              (when (and o1 (<= o0 r1) (<= r0 o1))
                (cond ((and (= o1 r0) (<= (end-col orng o1) sc)) (setq cs nil))
                      ((and (= o0 r1) (>= (omnidiff-json-range-start-col orng) ec0))
                       (setq ce nil))
                      (t (setq ok nil)))))))
        (when ok (cons cs ce))))))

(defun omnidiff-engine--rebuild-refined-side (side hunks replacements)
  "Return copy of `omnidiff-json-side' SIDE with HUNKS spliced per REPLACEMENTS."
  (make-omnidiff-json-side
   :path (omnidiff-json-side-path side)
   :language (omnidiff-json-side-language side)
   :encoding (omnidiff-json-side-encoding side)
   :hunks (sort (mapcan (lambda (h)
                          (let ((rp (gethash h replacements :keep)))
                            (if (eq rp :keep) (list h) (copy-sequence rp))))
                        hunks)
                #'omnidiff-engine--hunk-less-p)))

(defun omnidiff-engine-refine-multiline-updates (json-diff before-lines after-lines)
  "Refine coarse paired multi-line `update' hunks in JSON-DIFF."
  (let* ((bs (and json-diff (omnidiff-json-diff-before json-diff)))
         (as (and json-diff (omnidiff-json-diff-after json-diff)))
         (bhs (and bs (omnidiff-json-side-hunks bs)))
         (ahs (and as (omnidiff-json-side-hunks as))))
    (if (not (and json-diff bhs ahs))
        json-diff
      (let* ((bv (omnidiff-engine--normalize-lines before-lines))
             (av (omnidiff-engine--normalize-lines after-lines))
             (nb (length bv))
             (na (length av)))
        (cl-flet ((any-multiline-p (hs n)
                    (cl-some (lambda (h)
                               (when (eq (omnidiff-json-hunk-operation h) 'update)
                                 (when-let* ((r (omnidiff-json-hunk-range h))
                                             (lr (omnidiff-engine-range-last-row r n)))
                                   (> lr (omnidiff-json-range-start-row r)))))
                             hs)))
          (if (not (and (> nb 0) (> na 0)
                        (<= (max nb na) omnidiff-alignment-max-lines)
                        (or (any-multiline-p bhs nb) (any-multiline-p ahs na))))
              json-diff
            (let ((aln (omnidiff-engine-compute-alignment bv av json-diff)))
              (cl-flet ((cands (sd hs n v)
                          (cl-loop for h in hs
                                   when (eq (omnidiff-json-hunk-operation h) 'update)
                                   for fl = (omnidiff-engine--isolated-update-flags h hs n v)
                                   when fl
                                   for r = (omnidiff-json-hunk-range h)
                                   for r0 = (omnidiff-json-range-start-row r)
                                   for r1 = (omnidiff-engine-range-last-row r n)
                                   for m0 = (omnidiff-engine-map-row aln sd r0)
                                   for m1 = (omnidiff-engine-map-row aln sd r1)
                                   collect (list h r0 r1 (min m0 m1) (max m0 m1)
                                                 (car fl) (cdr fl)))))
                (let ((bcs (cands 'before bhs nb bv))
                      (acs (cands 'after ahs na av))
                      (br (make-hash-table :test #'eq))
                      (ar (make-hash-table :test #'eq))
                      (bu (make-hash-table :test #'eq))
                      refined)
                  (dolist (ac acs)
                    (pcase-let ((`(,ah ,a0 ,a1 ,alo ,ahi ,ac0 ,ae0) ac)
                                (best nil) (bd most-positive-fixnum))
                      (dolist (bc bcs)
                        (pcase-let ((`(,bh ,b0 ,b1 ,blo ,bhi ,_ ,_) bc))
                          (when (and (not (gethash bh bu))
                                     (or (> b1 b0) (> a1 a0))
                                     (<= alo b1) (<= b0 ahi)
                                     (<= blo a1) (<= a0 bhi))
                            (let ((d (+ (abs (- alo b0)) (abs (- blo a0)))))
                              (when (< d bd) (setq best bc bd d))))))
                      (when best
                        (pcase-let ((`(,bh ,_ ,_ ,_ ,_ ,bc0 ,be0) best))
                          (puthash bh t bu)
                          (when-let* ((res (omnidiff-engine--refine-pair
                                            bh ah bv av (and bc0 ac0) (and be0 ae0))))
                            (puthash bh (car res) br)
                            (puthash ah (cdr res) ar)
                            (setq refined t))))))
                  (if (not refined)
                      json-diff
                    (make-omnidiff-json-diff
                     :before (omnidiff-engine--rebuild-refined-side bs bhs br)
                     :after (omnidiff-engine--rebuild-refined-side as ahs ar)
                     :large-residual (omnidiff-json-diff-large-residual json-diff)
                     :summary (omnidiff-json-diff-summary json-diff)
                     :binary-p (omnidiff-json-diff-binary-p json-diff)
                     :picture (omnidiff-json-diff-picture json-diff)
                     :container (omnidiff-json-diff-container json-diff))))))))))))

(defun omnidiff-engine-summary-label (summary)
  "Return a concise human-readable badge string for SUMMARY symbol, or nil."
  (cond ((null summary) nil)
        ((eq summary 'refactor-moved-only) "moved only")
        ((symbolp summary) (string-replace "-" " " (symbol-name summary)))))

(cl-defun omnidiff-engine-build-args (&optional (preset 'default)
                                                (whole-updates omnidiff-whole-updates)
                                                (paint-reindent-moves omnidiff-paint-reindent-moves)
                                                (whole-words omnidiff-whole-words))
  "Build CLI flag list for `omnidiff --mode json'."
  (nconc (list "--mode" "json")
         (pcase (or preset 'default)
           ('default nil)
           ('minimal (list "--minimal"))
           ('extended (list "--extended"))
           ('full (list "--full"))
           (other (error "Unknown omnidiff preset: %S" other)))
         (when whole-updates (list "--whole-updates"))
         (when whole-words (list "--whole-words"))
         (when paint-reindent-moves (list "--paint-reindent-moves"))))

(defconst omnidiff-engine-raw-byte-regexp (string ?\[ #x3fff80 ?- #x3fffff ?\])
  "Regexp matching Emacs raw-byte characters produced by invalid UTF-8.")

(defun omnidiff-engine-expand-repo-path (rel-path root)
  "Expand REL-PATH under ROOT without expanding a leading `~' as HOME."
  (expand-file-name
   (if (string-prefix-p "~" rel-path) (concat "./" rel-path) rel-path)
   root))

(defun omnidiff-engine-pick-path-hint (&rest candidates)
  "Return the first non-empty, non-`/dev/null' string in CANDIDATES."
  (cl-find-if (lambda (p) (and (stringp p) (not (member p '("" "/dev/null")))))
              candidates))

(defun omnidiff-engine-truncate-path (path max-cols)
  "Truncate PATH to at most MAX-COLS display columns, keeping trailing parts."
  (cond
   ((or (<= max-cols 0) (<= (string-width path) max-cols)) path)
   ((or (<= max-cols 4) (not (string-search "/" path)))
    (truncate-string-to-width path max-cols nil nil "…"))
   (t
    (let* ((ps (split-string path "/"))
           (acc (car (last ps)))
           (rest (nreverse (butlast ps))))
      (while (and rest (<= (+ 3 (string-width (car rest)) (string-width acc)) max-cols))
        (setq acc (concat (pop rest) "/" acc)))
      (let ((cand (concat "…/" acc)))
        (if (<= (string-width cand) max-cols)
            cand
          (truncate-string-to-width cand max-cols nil nil "…")))))))

(defun omnidiff-engine-format-bytes (bytes)
  "Format integer BYTES using IEC binary units (B, KiB, MiB, GiB)."
  (let ((a (abs bytes))
        (s (if (< bytes 0) "-" "")))
    (cond ((< a 1024) (format "%s%d B" s a))
          ((< a 1048576) (format "%s%.1f KiB" s (/ (float a) 1024.0)))
          ((< a 1073741824) (format "%s%.1f MiB" s (/ (float a) 1048576.0)))
          (t (format "%s%.1f GiB" s (/ (float a) 1073741824.0))))))

(defun omnidiff-engine-unstaged-worktree-diff-p (command)
  "Return non-nil when Git argv COMMAND is an unstaged working-tree diff."
  (and (consp command)
       (proper-list-p command)
       (equal (nth 0 command) "git")
       (equal (nth 2 command) "diff")
       (cl-loop for arg in (nthcdr 4 command)
                until (equal arg "--")
                never (or (not (stringp arg))
                          (member arg '("--cached" "--staged"))
                          (string-search ".." arg)
                          (not (string-prefix-p "-" arg))))))

(defun omnidiff-engine-decode-bytes (raw &optional encoding)
  "Decode unibyte string RAW matching `omnidiff --mode json' byte columns."
  (if (or (null raw) (string-empty-p raw))
      ""
    (cl-flet ((dec32 (be)
                (let* ((n (/ (length raw) 4))
                       (ch (make-vector n 0)))
                  (dotimes (i n)
                    (let* ((k (* i 4))
                           (b0 (aref raw k)) (b1 (aref raw (+ k 1)))
                           (b2 (aref raw (+ k 2))) (b3 (aref raw (+ k 3)))
                           (cp (if be
                                   (logior (ash b0 24) (ash b1 16) (ash b2 8) b3)
                                 (logior b0 (ash b1 8) (ash b2 16) (ash b3 24)))))
                      (aset ch i (if (and (<= cp #x10ffff) (not (<= #xd800 cp #xdfff)))
                                     cp
                                   #xfffd))))
                  (concat ch))))
      (let* ((len (length raw))
             (b0 (aref raw 0))
             (b1 (and (>= len 2) (aref raw 1)))
             (enc (or encoding
                      (cond ((and (>= len 4) (= b0 #xff) (= b1 #xfe)
                                  (= (aref raw 2) 0) (= (aref raw 3) 0))
                             "UTF-32LE")
                            ((and (>= len 4) (= b0 0) (= b1 0)
                                  (= (aref raw 2) #xfe) (= (aref raw 3) #xff))
                             "UTF-32BE")
                            ((and b1 (= b0 #xff) (= b1 #xfe)) "UTF-16LE")
                            ((and b1 (= b0 #xfe) (= b1 #xff)) "UTF-16BE"))))
             (txt (pcase enc
                    ("UTF-16LE" (decode-coding-string raw 'utf-16le-unix))
                    ("UTF-16BE" (decode-coding-string raw 'utf-16be-unix))
                    ("UTF-32LE" (dec32 nil))
                    ("UTF-32BE" (dec32 t))
                    (_ (let ((d (decode-coding-string raw 'utf-8-unix)))
                         (if (string-match-p omnidiff-engine-raw-byte-regexp d)
                             (decode-coding-string raw 'undecided)
                           d))))))
        (if (string-search "\r\n" txt)
            (string-replace "\r\n" "\n" txt)
          txt)))))

(defun omnidiff-engine-read-file-decoded (path &optional encoding)
  "Read file at PATH and return its decoded string (`\"\"' for `/dev/null')."
  (if (or (null path) (member path '("" "/dev/null")))
      ""
    (omnidiff-engine-decode-bytes
     (with-temp-buffer
       (set-buffer-multibyte nil)
       (insert-file-contents-literally path)
       (buffer-string))
     encoding)))

(defvar omnidiff-engine--bin-cache (make-hash-table :test #'equal)
  "Cache mapping `(RAW . EXEC-PATH)' to resolved `omnidiff' executable path.")

(defvar omnidiff-engine--sync-err-file nil
  "Reusable temp file path capturing stderr for synchronous `omnidiff' runs.")

(defvar omnidiff-engine--mode-cache (make-hash-table :test #'equal)
  "Cache mapping path/extension keys to resolved major-mode symbols or `none'.")

(defun omnidiff-engine--mode-cache-key (path-hint source)
  "Return cache key for resolving the major mode of PATH-HINT and SOURCE."
  (if (let ((case-fold-search t)) (string-match-p "\\.svgz?\\'" path-hint))
      'svg
    (let* ((base (file-name-nondirectory path-hint))
           (len (length base))
           (last-dot nil) (prev-dot nil) (i 0))
      (while (< i len)
        (when (= (aref base i) ?.)
          (setq prev-dot last-dot last-dot i))
        (setq i (1+ i)))
      (cond ((or (null last-dot) (= last-dot 0))
             (if (and (null last-dot) (string-prefix-p "#!" source))
                 (cons base (substring source 0
                                       (min (length source)
                                            (or (string-search "\n" source) 64))))
               base))
            ((string= base "CMakeLists.txt") base)
            ((and prev-dot (> prev-dot 0) (<= (- last-dot prev-dot) 7))
             (substring base prev-dot))
            (t (substring base last-dot))))))

(defun omnidiff-engine-resolve-major-mode (path-hint source)
  "Resolve and cache syntax-highlighting major mode for PATH-HINT and SOURCE."
  (let* ((key (omnidiff-engine--mode-cache-key path-hint source))
         (cached (gethash key omnidiff-engine--mode-cache)))
    (if cached
        (unless (eq cached 'none) cached)
      (let ((mode
             (if (eq key 'svg)
                 'nxml-mode
               (let ((probe (min (length source) 1024)))
                 (with-temp-buffer
                   (omnidiff-engine-with-quiet-mode-env
                     (let ((buffer-file-name
                            (omnidiff-engine-expand-repo-path
                             path-hint default-directory)))
                       (insert (if (= probe (length source))
                                   source
                                 (substring source 0 probe)))
                       (goto-char (point-min))
                       (ignore-errors (delay-mode-hooks (set-auto-mode t)))
                       (setq delayed-mode-hooks nil)
                       (widen)
                       (when (and (not (eq major-mode 'fundamental-mode))
                                  (= (- (point-max) (point-min)) probe)
                                  (not (derived-mode-p 'image-mode 'archive-mode
                                                       'tar-mode 'doc-view-mode
                                                       'pdf-view-mode 'hexl-mode)))
                         (omnidiff-engine-prefer-treesit-mode major-mode)))))))))
        (puthash key (or mode 'none) omnidiff-engine--mode-cache)
        mode))))

(defun omnidiff-engine--get-sync-err-file ()
  "Return path to a reusable writable stderr temp file, recreating if needed."
  (if (and (stringp omnidiff-engine--sync-err-file)
           (file-exists-p omnidiff-engine--sync-err-file)
           (file-writable-p omnidiff-engine--sync-err-file))
      omnidiff-engine--sync-err-file
    (setq omnidiff-engine--sync-err-file (make-temp-file "omnidiff-json-err-"))))

(defun omnidiff-engine-clear-cache ()
  "Clear cached executable paths, mode cache, stderr file, and subsystem caches."
  (clrhash omnidiff-engine--bin-cache)
  (clrhash omnidiff-engine--mode-cache)
  (when (stringp omnidiff-engine--sync-err-file)
    (when (file-exists-p omnidiff-engine--sync-err-file)
      (ignore-errors (delete-file omnidiff-engine--sync-err-file)))
    (setq omnidiff-engine--sync-err-file nil))
  (run-hooks 'omnidiff-clear-cache-hook))

(add-hook 'kill-emacs-hook #'omnidiff-engine-clear-cache)

(defun omnidiff-engine--cli-cmd (before after preset executable whole reindent &optional words)
  "Return `(BIN . ARGS)' for running `omnidiff --mode json' on BEFORE and AFTER."
  (let* ((raw (or executable omnidiff-executable "omnidiff"))
         (bin (if (file-name-directory raw)
                  (executable-find raw)
                (let* ((key (cons raw exec-path))
                       (cached (gethash key omnidiff-engine--bin-cache)))
                  (if (and (stringp cached) (file-executable-p cached))
                      cached
                    (let ((found (executable-find raw)))
                      (if found
                          (puthash (cons raw (copy-sequence exec-path))
                                   found omnidiff-engine--bin-cache)
                        (remhash key omnidiff-engine--bin-cache))
                      found))))))
    (unless bin
      (error "Cannot find omnidiff executable: %s" raw))
    (cons bin (nconc (omnidiff-engine-build-args preset whole reindent words)
                     (list "--" before after)))))

(cl-defun omnidiff-engine-run-pair (before-path after-path
                                    &optional (preset 'default) executable
                                    (whole-updates omnidiff-whole-updates)
                                    (paint-reindent-moves omnidiff-paint-reindent-moves)
                                    (whole-words omnidiff-whole-words))
  "Synchronously run `omnidiff --mode json' on BEFORE-PATH and AFTER-PATH."
  (pcase-let ((`(,bin . ,args)
               (omnidiff-engine--cli-cmd
                before-path after-path preset executable
                whole-updates paint-reindent-moves whole-words))
              (ef (omnidiff-engine--get-sync-err-file)))
    (with-temp-buffer
      (let* ((coding-system-for-read 'utf-8-unix)
             (st (apply #'call-process bin nil (list (current-buffer) ef) nil args)))
        (if (and (integerp st) (zerop st))
            (omnidiff-engine-parse-json (buffer-string))
          (let ((se (if (file-exists-p ef)
                        (prog1
                            (string-trim
                             (with-temp-buffer
                               (insert-file-contents ef)
                               (buffer-string)))
                          (ignore-errors
                            (let ((write-region-inhibit-fsync t))
                              (write-region "" nil ef nil 'silent))))
                      "")))
            (error "omnidiff exited with %s%s"
                   st (if (string-empty-p se) "" (concat ": " se)))))))))

(cl-defun omnidiff-engine-run-pair-async (before-path after-path callback
                                          &key (preset 'default) executable
                                          (whole-updates omnidiff-whole-updates)
                                          (whole-words omnidiff-whole-words)
                                          (paint-reindent-moves omnidiff-paint-reindent-moves)
                                          error-callback)
  "Asynchronously run `omnidiff --mode json' on BEFORE-PATH and AFTER-PATH."
  (let ((cmd (omnidiff-engine--cli-cmd
              before-path after-path preset executable
              whole-updates paint-reindent-moves whole-words))
        (ob (generate-new-buffer " *omnidiff-json-stdout*"))
        (eb (generate-new-buffer " *omnidiff-json-stderr*"))
        ep mp mdone edone done)
    (cl-labels
        ((bstr (b) (if (buffer-live-p b) (with-current-buffer b (buffer-string)) ""))
         (clean ()
           (when (and ep (process-live-p ep))
             (set-process-sentinel ep #'ignore)
             (delete-process ep))
           (dolist (b (list ob eb))
             (when (buffer-live-p b) (kill-buffer b))))
         (finish ()
           (when (and (not done) mdone)
             (let ((ok (and mp (eq (process-status mp) 'exit)
                            (zerop (process-exit-status mp)))))
               (when (or ok edone (null ep) (not (process-live-p ep)))
                 (setq done t)
                 (if ok
                     (let ((raw (bstr ob)))
                       (clean)
                       (condition-case pe
                           (funcall callback (omnidiff-engine-parse-json raw))
                         (error
                          (if error-callback
                              (funcall error-callback (error-message-string pe))
                            (signal (car pe) (cdr pe))))))
                   (let* ((se (string-trim (bstr eb)))
                          (msg (format "omnidiff exited with %s (%s)%s"
                                       (if mp (process-exit-status mp) "?")
                                       (if mp (process-status mp) 'unknown)
                                       (if (string-empty-p se) "" (concat ": " se)))))
                     (clean)
                     (if error-callback
                         (funcall error-callback msg)
                       (error "%s" msg)))))))))
      (condition-case err
          (setq ep (make-pipe-process
                    :name "omnidiff-json-stderr" :buffer eb
                    :coding 'utf-8-unix :noquery t
                    :sentinel (lambda (p _)
                                (unless (process-live-p p)
                                  (setq edone t)
                                  (finish))))
                mp (make-process
                    :name "omnidiff-json" :buffer ob :command cmd :stderr ep
                    :connection-type 'pipe :coding 'utf-8-unix :noquery t
                    :sentinel (lambda (p _)
                                (unless (process-live-p p)
                                  (setq mp p mdone t)
                                  (finish)))))
        (error (setq done t) (clean) (signal (car err) (cdr err)))))))

(defun omnidiff-engine-sanitize-filename-hint (name &optional fallback)
  "Extract a safe single filename component from NAME preserving extension."
  (let* ((case-fold-search nil)
         (norm (string-replace "\\" "/"
                               (replace-regexp-in-string
                                "<[0-9]+>\\'" "" (if (stringp name) name ""))))
         (base (file-name-nondirectory norm))
         (clean (replace-regexp-in-string "[^A-Za-z0-9._+-]" "_" base)))
    (cond ((or (member clean '("" "." "..")) (string-match-p "\\`_+\\'" clean))
           (or fallback "buffer"))
          ((string-prefix-p "~" clean) (concat "_" clean))
          (t clean))))

(defun omnidiff-engine-write-temp-for-buffer (buffer &optional tmpdir name-hint)
  "Write BUFFER contents to a UTF-8 Unix temp file and return its path."
  (let* ((base (omnidiff-engine-sanitize-filename-hint
                (or (and (stringp name-hint) (not (string-empty-p name-hint)) name-hint)
                    (buffer-file-name buffer)
                    (buffer-name buffer))))
         (ext (file-name-extension base t))
         (dest (if (and (null tmpdir) ext (not (string-empty-p ext)))
                   (make-temp-file "omnidiff-buf-" nil ext)
                 (when tmpdir (make-directory tmpdir t))
                 (let* ((pfx (if tmpdir (expand-file-name "buf-" tmpdir) "omnidiff-buf-"))
                        (sub (file-name-as-directory
                              (expand-file-name (make-temp-file pfx t))))
                        (cand (expand-file-name (concat "./" base) sub)))
                   (if (string-prefix-p sub cand)
                       cand
                     (expand-file-name "./buffer" sub))))))
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (let ((coding-system-for-write 'utf-8-unix)
              (write-region-inhibit-fsync t))
          (write-region (point-min) (point-max) dest nil 'silent))))
    dest))

(provide 'omnidiff-engine)
;;; omnidiff-engine.el ends here
