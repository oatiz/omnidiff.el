;;; omnidiff-engine.el --- JSON diff engine and alignment model -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz | GPL-3.0-or-later | https://github.com/oatiz/omnidiff.el

;;; Commentary:
;; Core engine consuming `omnidiff --mode json' output (0.5.0+): data structs,
;; UTF-8 byte-column mapping, Patience+LCS alignment, counterpart/change-stop
;; calculation, multi-line update refinement, and sync/async CLI runners.

;;; Code:

(require 'cl-lib) (require 'json) (require 'subr-x)

(eval-when-compile
  (defun oe--slots (xs)
    (mapcan (lambda (x) (pcase x
                          (`(:i . ,ns) (mapcar (lambda (n) `(,n 0 :type integer)) ns))
                          (`(:s . ,ns) (mapcar (lambda (n) `(,n "" :type string)) ns))
                          (`(:b . ,ns) (mapcar (lambda (n) `(,n nil :type boolean)) ns))
                          (`(:l . ,ns) (mapcar (lambda (n) `(,n nil :type list)) ns))
                          (`(:y ,n ,v) `((,n ,v :type symbol))) (_ (list x)))) xs))
  (defmacro oe--defstructs (&rest specs)
    (cons 'progn (mapcar (lambda (s) `(cl-defstruct (,(car s) (:copier nil)) ,(cadr s) ,@(oe--slots (cddr s)))) specs)))
  (dolist (sp '((oe--r "omnidiff-json-range-") (oe--h "omnidiff-json-hunk-") (oe--s "omnidiff-json-side-")
                (oe--jd "omnidiff-json-diff-") (oe--a "omnidiff-line-alignment-")
                (oe--g "omnidiff-engine--hunk-group-") (oe--st "omnidiff-change-stop-")))
    (eval `(defmacro ,(car sp) (o sl) `(,(intern (format "%s%s" ,(cadr sp) sl)) ,o))))
  (defmacro oe--r-let (r vars &rest body) (declare (indent 2))
    `(pcase-let (((cl-struct omnidiff-json-range (start-row ,(nth 0 vars)) (start-col ,(nth 1 vars))
                             (end-row ,(nth 2 vars)) (end-col ,(nth 3 vars))) ,r)) ,@body))
  (defmacro oe--mk-r (sr sc er ec) `(make-omnidiff-json-range :start-row ,sr :start-col ,sc :end-row ,er :end-col ,ec))
  (defmacro oe--mk-stop (s op r cs cr ref)
    `(make-omnidiff-change-stop :side ,s :operation ,op :range ,r :counterpart-side ,cs :counterpart-range ,cr :reference-line ,ref))
  (defmacro oe--clamp (v lo hi) `(max ,lo (min ,hi ,v)))
  (defmacro oe--sort-car (lst) `(sort ,lst (lambda (x y) (< (car x) (car y)))))
  (defmacro oe--g0 (h k) `(or (gethash ,k ,h) 0))
  (defmacro oe--gs (h k) `(or (gethash ,k ,h) ""))
  (defmacro oe--sym (s def) `(if (stringp ,s) (intern (string-replace "_" "-" ,s)) ,def))
  (defmacro oe--pos<= (r1 c1 r2 c2) `(or (< ,r1 ,r2) (and (= ,r1 ,r2) (<= ,c1 ,c2))))
  (defmacro oe--eff-last (range)
    (let ((r (gensym "r")) (sr (gensym "sr")) (er (gensym "er")))
      `(let* ((,r ,range) (,sr (oe--r ,r start-row)) (,er (oe--r ,r end-row))) (if (and (> ,er ,sr) (= (oe--r ,r end-col) 0)) (1- ,er) ,er))))
  (defmacro oe--scan (var vec pmax lo hi start-expr &rest body) (declare (indent 6))
    (let ((n (gensym "n")) (hv (gensym "hi")))
      `(let ((,n (length ,vec)) (,hv ,hi) (,var (oe--lb ,pmax ,lo)))
         (while (and (< ,var ,n) (<= ,start-expr ,hv)) ,@body (cl-incf ,var)))))
  (defmacro oe--scan-iv (idx bounds lo hi fn)
    (let ((ix (gensym "ix")) (ord (gensym "ord")) (k (gensym "k")))
      `(when-let* ((,ix ,idx))
         (let ((,ord (car ,ix))) (oe--scan ,k ,ord (cdr ,ix) ,lo ,hi (car (aref ,bounds (aref ,ord ,k))) (funcall ,fn (aref ,ord ,k))))))))

;;; Core diff model, structs & customization

(defun omnidiff-engine-normalize-mode (mode)
  "Return Git MODE string if meaningful, else nil."
  (when (and (stringp mode) (not (member mode '("" "." "000000")))) mode))
(defun omnidiff-engine-normalize-oid (oid)
  "Return Git OID if it is a non-zero SHA-1/SHA-256 hex ID, else nil."
  (when (and (stringp oid) (memq (length oid) '(40 64)) (string-match-p "\\`[0-9a-f]+\\'" oid) (not (string-match-p "\\`0+\\'" oid))) oid))

(oe--defstructs
 (omnidiff-scope-item "Enclosing syntax scope anchor line (`@')." (:i line) (:s text))
 (omnidiff-picture-info "Format and dimension metadata for one side of a picture diff." (:s format) (:i width height) color (:i bytes))
 (omnidiff-picture-region "Bounding box of one changed pixel region reported by `omnidiff'." (:i x y width height))
 (omnidiff-picture "Structured picture diff metadata parsed from `omnidiff' output."
  before after (:y comparison 'one-sided) raw-comparison changed-pct changed-pixels total-pixels (:i region-count) (:l regions) (:b svg-p))
 (omnidiff-file "Parsed diff entry for one file."
  (:s path target-path) (:y status 'modified) preamble old-mode new-mode old-oid new-oid note (:b too-large-p)
  (:i added removed updated moved max-line) json-diff before-source after-source before-disk-path after-disk-path
  json-render-plan json-render-plan-key)
 (omnidiff-diff "Top-level parsed `git --ext-diff' + `omnidiff' output." preamble (:l files))
 (omnidiff-json-range "Right-open 0-based source range with UTF-8 byte columns." (:i start-row start-col end-row end-col))
 (omnidiff-json-hunk "Single changed range reported by `omnidiff --mode json' on one side." (:y operation 'update) range move-target reference-line)
 (omnidiff-json-side "One side (`before' or `after') of a JSON diff with sorted hunks."
  (:s path) language encoding (:l hunks) hunk-vec prefix-max-row indexed-hunks)
 (omnidiff-json-container-side "Format and size metadata for one side of a container diff." (:s format) (:i bytes members))
 (omnidiff-json-container-member "One changed, added, or removed member inside a container diff." (:s key) (:y status 'changed) detail-kind detail)
 (omnidiff-json-container "Structured diff for a container pair (archive, font, cursor, PDF)." (:y family 'archives) before after (:i unchanged) (:l members))
 (omnidiff-json-diff "Top-level parsed result of `omnidiff --mode json'." before after (:b large-residual) summary (:b binary-p) picture container)
 (omnidiff-change-stop "Single navigable logical change stop across both sides of a diff."
  (index 1 :type integer) (:y side 'after) (:y operation 'update) range counterpart-side counterpart-range reference-line)
 (omnidiff-line-alignment "Bidirectional 0-based row mapping and monotonic anchors between files."
  before-to-after after-to-before (:l anchors) (anchor-vec [] :type vector))
 (omnidiff-engine--hunk-group "Internal coalesced hunk cluster on one side for change stops."
  (:y operation 'update) range move-target reference-line (:i start-row last-row)))

(cl-macrolet ((da (n g d) `(defun ,n (file) ,d (when-let* ((jd (and file (omnidiff-file-json-diff file)))) (,g jd)))))
  (da omnidiff-engine-file-picture omnidiff-json-diff-picture "Return `omnidiff-picture' for FILE, or nil.")
  (da omnidiff-engine-file-summary omnidiff-json-diff-summary "Return summary symbol for FILE, or nil.")
  (da omnidiff-engine-file-binary-p omnidiff-json-diff-binary-p "Return non-nil if FILE is a binary diff.")
  (da omnidiff-engine-file-container omnidiff-json-diff-container "Return `omnidiff-json-container' for FILE.")
  (da omnidiff-engine-file-large-residual omnidiff-json-diff-large-residual "Return non-nil if FILE hit large-residual."))

(defvar omnidiff-executable)
(defcustom omnidiff-whole-updates nil "When non-nil, pass `--whole-updates' to `omnidiff --mode json'." :type 'boolean :group 'omnidiff)
(defcustom omnidiff-paint-reindent-moves nil "When non-nil, pass `--paint-reindent-moves' to `omnidiff --mode json'." :type 'boolean :group 'omnidiff)
(defcustom omnidiff-alignment-max-lines 8000
  "Maximum line count per side for full Patience/LCS line alignment.
Files exceeding this threshold fall back to prefix/suffix anchors." :type 'natnum :group 'omnidiff)

;;; JSON parsing

(defun omnidiff-engine--hunk-less-p (a b)
  "Return non-nil if `omnidiff-json-hunk' A precedes B by range."
  (oe--r-let (oe--h a range) (a0 a1 a2 a3)
    (oe--r-let (oe--h b range) (b0 b1 b2 b3)
      (cond ((/= a0 b0) (< a0 b0)) ((/= a1 b1) (< a1 b1)) ((/= a2 b2) (< a2 b2)) (t (< a3 b3))))))

(defun oe--parse-pic (ht)
  "Parse JSON picture hash table HT into `omnidiff-picture'."
  (let* ((cmp (gethash "comparison" ht)) (kind (and (hash-table-p cmp) (gethash "kind" cmp)))
         (comparison 'unknown) raw-cmp pct cpix tpix (rcount 0) regs)
    (cl-labels
        ((pinfo (p) (when (hash-table-p p) (make-omnidiff-picture-info :format (oe--gs p "format") :color (gethash "color" p)
                                             :width (oe--g0 p "width") :height (oe--g0 p "height") :bytes (oe--g0 p "bytes"))))
         (pstats (src cs is)
           (let* ((rs (mapcar (lambda (r) (make-omnidiff-picture-region :x (oe--g0 r "x") :y (oe--g0 r "y")
                                            :width (oe--g0 r "width") :height (oe--g0 r "height"))) (gethash "regions" src)))
                  (c (oe--g0 src "changed_pixels")) (tp (oe--g0 src "total_pixels")) (id (and (null rs) (zerop c))))
             (setq tpix tp comparison (if id is cs) cpix (if id 0 c) rcount (length rs) regs rs pct (if id 0.0 (* 100.0 (/ (float c) (max 1 tp))))))))
      (pcase kind
        ("one_sided" (setq comparison 'one-sided)) ("pixels" (pstats cmp 'pixels 'identical))
        ("resized" (let ((sc (gethash "scaled" cmp))) (if (hash-table-p sc) (pstats sc 'resized-scaled 'resized-scaled) (setq comparison 'resized))))
        ("frames" (let ((chg 0) (add 0) (rem 0))
                    (dolist (s (gethash "steps" cmp))
                      (pcase (gethash "kind" s) ("changed" (cl-incf chg))
                             ("inserted" (cl-incf add (or (gethash "frames" s) 1))) ("deleted" (cl-incf rem (or (gethash "frames" s) 1)))))
                    (setq tpix (gethash "total_pixels" cmp)
                          raw-cmp (format "animation: %d changed, %d added, %d removed frames%s%s" chg add rem
                                          (if (eq (gethash "retimed" cmp) t) " (retimed)" "") (if (eq (gethash "faint" cmp) t) " (faint)" "")))))
        (_ (setq raw-cmp (if (stringp kind) kind "unknown"))))
      (make-omnidiff-picture :before (pinfo (gethash "before" ht)) :after (pinfo (gethash "after" ht)) :comparison comparison
        :raw-comparison raw-cmp :changed-pct pct :changed-pixels cpix :total-pixels tpix :region-count rcount :regions regs :svg-p nil))))

(defun oe--parse-cont (ht)
  "Parse JSON container hash table HT into `omnidiff-json-container'."
  (cl-flet ((cs (s) (when (hash-table-p s)
                      (make-omnidiff-json-container-side :format (oe--gs s "format") :bytes (oe--g0 s "bytes") :members (oe--g0 s "members")))))
    (make-omnidiff-json-container
     :family (oe--sym (gethash "family" ht) 'archives) :unchanged (oe--g0 ht "unchanged")
     :before (cs (gethash "before" ht)) :after (cs (gethash "after" ht))
     :members (mapcar (lambda (m)
                        (let ((raw (gethash "detail" m)) dk det)
                          (when (hash-table-p raw)
                            (pcase (gethash "kind" raw)
                              ("picture" (setq dk 'picture det (oe--parse-pic raw)))
                              ("content" (let ((c (gethash "content" raw)))
                                           (setq dk 'content det (when (hash-table-p c) (pcase (gethash "kind" c)
                                             ("picture" (oe--parse-pic c)) ("container" (oe--parse-cont c)))))))
                              ("text" (setq dk 'text det (list :before-lines (oe--g0 raw "before_lines") :after-lines (oe--g0 raw "after_lines")
                                                               :removed (oe--g0 raw "removed") :added (oe--g0 raw "added")
                                                               :whitespace (pcase (gethash "whitespace" raw) ("trailing" 'trailing) ("anywhere" 'anywhere))
                                                               :words-kept (eq (gethash "words_kept" raw) t))))
                              ("binary" (setq dk 'binary det (list :before-bytes (oe--g0 raw "before_bytes") :after-bytes (oe--g0 raw "after_bytes"))))))
                          (make-omnidiff-json-container-member :key (oe--gs m "key") :status (oe--sym (gethash "status" m) 'changed)
                            :detail-kind dk :detail det)))
                      (gethash "members" ht)))))

(defun omnidiff-engine-parse-json (json-str)
  "Parse `omnidiff --mode json' string JSON-STR into `omnidiff-json-diff'."
  (let ((obj (json-parse-string json-str :object-type 'hash-table :array-type 'list :null-object nil :false-object :false)))
    (unless (hash-table-p obj) (error "Expected top-level JSON object from omnidiff"))
    (cl-labels
        ((prange (r) (unless (hash-table-p r) (error "Expected JSON range object, got: %S" r))
           (oe--mk-r (oe--g0 r "start_row") (oe--g0 r "start_column") (oe--g0 r "end_row") (oe--g0 r "end_column")))
         (pside (s) (unless (hash-table-p s) (error "Expected JSON side object, got: %S" s))
           (make-omnidiff-json-side :path (oe--gs s "path") :language (gethash "language" s) :encoding (gethash "encoding" s)
             :hunks (sort (mapcar (lambda (h)
                                    (unless (hash-table-p h) (error "Expected JSON hunk object, got: %S" h))
                                    (let ((op (gethash "operation" h)) (mt (gethash "move_target" h)) (ref (gethash "reference_line" h)))
                                      (make-omnidiff-json-hunk
                                       :operation (or (cdr (assoc op '(("insert" . insert) ("delete" . delete) ("update" . update) ("move" . move))))
                                                      (error "Invalid omnidiff JSON hunk operation: %S" op))
                                       :range (prange (gethash "range" h)) :move-target (when mt (prange mt)) :reference-line (when (integerp ref) ref))))
                                  (gethash "hunks" s)) #'omnidiff-engine--hunk-less-p))))
      (let ((cht (gethash "content" obj)) (pht (gethash "picture" obj)) (sum (gethash "summary" obj)) pic cont)
        (when (hash-table-p cht) (pcase (gethash "kind" cht) ("picture" (setq pic (oe--parse-pic cht))) ("container" (setq cont (oe--parse-cont cht)))))
        (when (and (null pic) (hash-table-p pht)) (setq pic (oe--parse-pic pht)))
        (make-omnidiff-json-diff :before (pside (gethash "before" obj)) :after (pside (gethash "after" obj))
          :large-residual (eq (gethash "large_residual" obj) t) :binary-p (eq (gethash "binary" obj) t) :picture pic :container cont
          :summary (cond ((null sum) nil) ((stringp sum) (oe--sym sum nil)) (t (error "Invalid omnidiff JSON summary: %S" sum))))))))

;;; UTF-8 byte-offset <-> Emacs char & buffer position conversion

(defsubst oe--u8len (ch)
  "Return UTF-8 byte length of Emacs character CH."
  (cond ((< ch #x80) 1) ((< ch #x800) 2) ((< ch #x10000) 3) ((<= ch #x10ffff) 4) (t 1)))
(defsubst oe--ws-p (ch)
  "Return non-nil if CH has the Unicode White_Space property."
  (if (< ch 128) (or (eq ch ?\s) (<= ?\t ch ?\r)) (or (memq ch '(#x0085 #x00a0 #x1680 #x2028 #x2029 #x202f #x205f #x3000)) (<= #x2000 ch #x200a))))
(defun omnidiff-engine-line-byte-to-char (line-str byte-col)
  "Convert 0-based UTF-8 BYTE-COL in LINE-STR to an Emacs char offset."
  (let ((len (length line-str)))
    (cond ((or (<= byte-col 0) (= len 0)) 0) ((= len (string-bytes line-str)) (min len byte-col))
          (t (let ((i 0) (b 0))
               (while (and (< i len) (let ((n (+ b (oe--u8len (aref line-str i))))) (when (<= n byte-col) (setq b n i (1+ i)) (< b byte-col))))) i)))))
(defun omnidiff-engine-paint-row-byte-len (line-str)
  "Return UTF-8 byte length of LINE-STR after stripping trailing whitespace."
  (let* ((len (length line-str)) (end len))
    (while (and (> end 0) (oe--ws-p (aref line-str (1- end)))) (cl-decf end))
    (cond ((= end 0) 0) ((= len (string-bytes line-str)) end) (t (cl-loop for i below end sum (oe--u8len (aref line-str i)))))))
(defun omnidiff-engine-range-last-row (range &optional num-rows)
  "Return inclusive 0-based last row covered by RANGE, or nil if empty."
  (when range
    (oe--r-let range (sr sc er ec)
      (when (and (>= sr 0) (<= sr er) (or (> er sr) (> ec sc)) (or (null num-rows) (and (> num-rows 0) (< sr num-rows))))
        (let* ((ze (and (> er sr) (= ec 0))) (last (if num-rows (if ze (1- (min er num-rows)) (min er (1- num-rows))) (if ze (1- er) er))))
          (when (>= last sr) last))))))
(defun oe--row-span (range row line)
  "Return `(START-CHAR . END-CHAR)' for RANGE on ROW with text LINE, or nil."
  (let* ((s (omnidiff-engine-line-byte-to-char line (if (= row (oe--r range start-row)) (oe--r range start-col) 0)))
         (e (omnidiff-engine-line-byte-to-char line (if (< row (oe--r range end-row)) (omnidiff-engine-paint-row-byte-len line) (oe--r range end-col)))))
    (when (< s e) (cons s e))))
(defun omnidiff-engine-range-line-spans (range lines-vec)
  "Split RANGE over LINES-VEC into `(ROW START-CHAR END-CHAR)' tuples."
  (when-let* ((lr (omnidiff-engine-range-last-row range (length lines-vec))))
    (cl-loop for r from (oe--r range start-row) to lr for sp = (oe--row-span range r (aref lines-vec r)) when sp collect (list r (car sp) (cdr sp)))))
(defun omnidiff-engine-buffer-line-offsets (buf)
  "Return a vector of 0-based line-start buffer positions for BUF in O(N)."
  (with-current-buffer buf (save-excursion (save-restriction (widen) (goto-char (point-min))
    (let ((s (list (point)))) (while (search-forward "\n" nil t) (push (point) s)) (vconcat (nreverse s)))))))
(defun omnidiff-engine-range-to-buffer-regions (range line-starts buf)
  "Convert RANGE to `(BEG . END)' regions in BUF using LINE-STARTS."
  (when-let* ((n (length line-starts)) (lr (omnidiff-engine-range-last-row range n)))
    (with-current-buffer buf (save-restriction (widen)
      (let ((pmin (point-min)) (pmax (point-max)))
        (cl-loop for r from (oe--r range start-row) to lr
                 for rb = (aref line-starts r) for re = (if (< (1+ r) n) (1- (aref line-starts (1+ r))) pmax)
                 for b = (max pmin rb) for e = (min pmax re) when (and (<= rb pmax) (<= rb re) (<= b e))
                 for sp = (oe--row-span range r (buffer-substring-no-properties b e)) when sp collect (cons (+ b (car sp)) (+ b (cdr sp)))))))))

;;; Line alignment & change navigation model

(defun oe--lis (pairs)
  "Return the longest increasing subsequence of PAIRS by `cdr' in O(K log K)."
  (let ((k (length pairs)))
    (if (<= k 1) pairs
      (let ((pv (vconcat pairs)) (tai (make-vector k 0)) (ti (make-vector k 0)) (pr (make-vector k -1)) (sz 0))
        (dotimes (i k)
          (let ((ai (cdr (aref pv i))) (lo 0) (hi sz))
            (while (< lo hi) (let ((m (/ (+ lo hi) 2))) (if (< (aref tai m) ai) (setq lo (1+ m)) (setq hi m))))
            (aset pr i (if (> lo 0) (aref ti (1- lo)) -1)) (aset tai lo ai) (aset ti lo i) (when (= lo sz) (cl-incf sz))))
        (cl-loop with res = nil for c = (aref ti (1- sz)) then (aref pr c) while (>= c 0) do (push (aref pv c) res) finally return res)))))

(defun oe--lcs (va vb &optional max-cells)
  "Return matched `(I . J)' pairs between VA and VB via prefix/suffix + LCS."
  (let ((b0 0) (a0 0) (b1 (length va)) (a1 (length vb)) pre suf mid)
    (while (and (< b0 b1) (< a0 a1) (equal (aref va b0) (aref vb a0))) (push (cons b0 a0) pre) (cl-incf b0) (cl-incf a0))
    (while (and (< b0 b1) (< a0 a1) (equal (aref va (1- b1)) (aref vb (1- a1)))) (cl-decf b1) (cl-decf a1) (push (cons b1 a1) suf))
    (let ((bn (- b1 b0)) (an (- a1 a0)))
      (when (and (> bn 0) (> an 0) (or (null max-cells) (<= (* bn an) max-cells)))
        (let* ((st (1+ an)) (dp (make-vector (* (1+ bn) st) 0)) (i 0) (j 0))
          (cl-loop for r downfrom (1- bn) to 0 for bv = (aref va (+ b0 r)) for ro = (* r st) for no = (* (1+ r) st) do
                   (cl-loop for c downfrom (1- an) to 0 do
                            (aset dp (+ ro c) (if (equal bv (aref vb (+ a0 c))) (1+ (aref dp (+ no c 1))) (max (aref dp (+ no c)) (aref dp (+ ro c 1)))))))
          (while (and (< i bn) (< j an))
            (cond ((equal (aref va (+ b0 i)) (aref vb (+ a0 j))) (push (cons (+ b0 i) (+ a0 j)) mid) (cl-incf i) (cl-incf j))
                  ((>= (aref dp (+ (* (1+ i) st) j)) (aref dp (+ (* i st) (1+ j)))) (cl-incf i)) (t (cl-incf j))))
          (setq mid (nreverse mid)))))
    (nconc (nreverse pre) mid suf)))

(defun oe--match-anc (bvec b-rows avec a-rows)
  "Compute strictly increasing `(BEFORE . AFTER)' anchors via Patience+LCS."
  (cl-flet ((iuniq (v rs lo hi)
              (let ((ht (make-hash-table :test #'equal :size (max 16 (- hi lo)))))
                (cl-loop for i from lo below hi for l = (aref v (aref rs i)) do (puthash l (if (gethash l ht) :dup i) ht)) ht)))
    (let (anc (stk (list (list 0 (length b-rows) 0 (length a-rows)))))
      (while stk
        (pcase-let ((`(,b0 ,b1 ,a0 ,a1) (pop stk)))
          (while (and (< b0 b1) (< a0 a1) (equal (aref bvec (aref b-rows b0)) (aref avec (aref a-rows a0))))
            (push (cons (aref b-rows b0) (aref a-rows a0)) anc) (cl-incf b0) (cl-incf a0))
          (while (and (< b0 b1) (< a0 a1) (equal (aref bvec (aref b-rows (1- b1))) (aref avec (aref a-rows (1- a1)))))
            (cl-decf b1) (cl-decf a1) (push (cons (aref b-rows b1) (aref a-rows a1)) anc))
          (when (and (< b0 b1) (< a0 a1))
            (let* ((bn (- b1 b0)) (an (- a1 a0)) (bp (iuniq bvec b-rows b0 b1)) (ap (iuniq avec a-rows a0 a1))
                   (lis (oe--lis (cl-loop for bi from b0 below b1 for l = (aref bvec (aref b-rows bi))
                                          for ai = (and (integerp (gethash l bp)) (gethash l ap)) when (integerp ai) collect (cons bi ai)))))
              (cond
               (lis (let ((pb b0) (pa a0))
                      (dolist (p lis)
                        (push (cons (aref b-rows (car p)) (aref a-rows (cdr p))) anc)
                        (when (and (< pb (car p)) (< pa (cdr p))) (push (list pb (car p) pa (cdr p)) stk)) (setq pb (1+ (car p)) pa (1+ (cdr p))))
                      (when (and (< pb b1) (< pa a1)) (push (list pb b1 pa a1) stk))))
               ((<= (* bn an) 250000)
                (dolist (m (oe--lcs (vconcat (cl-loop for i from b0 below b1 collect (aref bvec (aref b-rows i))))
                                    (vconcat (cl-loop for j from a0 below a1 collect (aref avec (aref a-rows j))))))
                  (push (cons (aref b-rows (+ b0 (car m))) (aref a-rows (+ a0 (cdr m)))) anc)))
               (t (let ((win (max 64 (/ an 4))) (nai a0) (pos (make-hash-table :test #'equal :size (max 16 an))))
                    (cl-loop for ai downfrom (1- a1) to a0 for l = (aref avec (aref a-rows ai)) do (puthash l (cons ai (gethash l pos)) pos))
                    (cl-loop for bi from b0 below b1 while (< nai a1) for br = (aref b-rows bi) for l = (aref bvec br) for cs = (gethash l pos) do
                             (while (and cs (< (car cs) nai)) (setq cs (cdr cs))) (puthash l cs pos)
                             (when (and cs (<= (- (car cs) nai) win))
                               (push (cons br (aref a-rows (car cs))) anc) (puthash l (cdr cs) pos) (setq nai (1+ (car cs))))))))))))
      (oe--sort-car anc))))

(defun oe--refine-skels (anchors bvec avec b-hunks a-hunks)
  "Match partially edited lines with identical unpainted skeletons in gaps."
  (let ((nb (length bvec)) (na (length avec)) b-sp a-sp b-sk a-sk extra (cb -1) (ca -1))
    (cl-flet ((rspans (hs v)
                (let ((tbl (make-hash-table :test #'eql)))
                  (dolist (h hs) (unless (eq (oe--h h operation) 'move)
                    (dolist (seg (omnidiff-engine-range-line-spans (oe--h h range) v))
                      (puthash (car seg) (cons (cons (cadr seg) (caddr seg)) (gethash (car seg) tbl)) tbl))))
                  (maphash (lambda (r sp) (puthash r (oe--sort-car sp) tbl)) tbl) tbl))
              (skels (v sp out lo hi)
                (when-let* ((rows (cl-loop for r from (1+ lo) below hi for l = (aref v r) for s = (gethash r sp)
                                           for sk = (if (null s) (string-trim l)
                                                      (let ((len (length l)) (p 0) ps)
                                                        (dolist (x s) (when (> (max p (car x)) p) (push (substring l p (car x)) ps))
                                                          (setq p (max p (min len (cdr x)))))
                                                        (when (< p len) (push (substring l p) ps)) (string-trim (apply #'concat (nreverse ps)))))
                                           when (>= (length sk) 2) do (aset out r sk) and collect r))) (vconcat rows))))
      (dolist (bd (append anchors (list (cons nb na))))
        (let ((nb1 (car bd)) (na1 (cdr bd)))
          (when (and (> (- nb1 cb) 1) (> (- na1 ca) 1))
            (unless b-sp (setq b-sp (rspans b-hunks bvec) a-sp (rspans a-hunks avec) b-sk (make-vector nb nil) a-sk (make-vector na nil)))
            (when-let* ((br (skels bvec b-sp b-sk cb nb1)) (ar (skels avec a-sp a-sk ca na1)))
              (dolist (m (oe--match-anc b-sk br a-sk ar)) (push m extra))))
          (setq cb nb1 ca na1))))
    (if extra (oe--sort-car (nconc (copy-sequence anchors) extra)) anchors)))

(defun oe--norm-lines (lines)
  "Convert LINES (vector or list) to a vector without trailing `\\r'."
  (let ((src (if (vectorp lines) lines (vconcat lines))) out)
    (dotimes (i (length src))
      (let* ((s (aref src i)) (n (length s)))
        (when (and (> n 0) (= (aref s (1- n)) ?\r)) (unless out (setq out (copy-sequence src))) (aset out i (substring s 0 (1- n))))))
    (or out src)))

(defun omnidiff-engine-compute-alignment (before-lines after-lines json-diff)
  "Compute `omnidiff-line-alignment' between BEFORE-LINES and AFTER-LINES."
  (cl-labels ((mark-rows (hs n)
                (let ((mk (make-vector n nil)))
                  (dolist (h hs) (when-let* ((r (oe--h h range)) (lr (omnidiff-engine-range-last-row r n)))
                                   (cl-loop for i from (oe--r r start-row) to lr do (aset mk i t)))) mk))
              (each-move (hs sl dl fn)
                (dolist (h hs)
                  (when-let* ((dr (and (eq (oe--h h operation) 'move) (oe--h h move-target))) (sr (oe--h h range))
                              (s0 (oe--r sr start-row)) (s1 (omnidiff-engine-range-last-row sr sl))
                              (d0 (oe--r dr start-row)) (d1 (omnidiff-engine-range-last-row dr dl)))
                    (let ((ss (- s1 s0)) (ds (- d1 d0)))
                      (cl-loop for r from s0 to s1 do (funcall fn r (if (= ss 0) d0 (min d1 (+ d0 (round (* (float (- r s0)) ds) ss))))))))))
              (rec-moves (hs sl dl s2d d2s)
                (each-move hs sl dl (lambda (r m) (unless (aref s2d r) (aset s2d r m)) (unless (aref d2s m) (aset d2s m r))))))
    (let* ((bv (oe--norm-lines before-lines)) (av (oe--norm-lines after-lines)) (nb (length bv)) (na (length av))
           (b2a (make-vector nb nil)) (a2b (make-vector na nil))
           (bhs (oe--s (oe--jd json-diff before) hunks)) (ahs (oe--s (oe--jd json-diff after) hunks)) anc)
      (cond
       ((or (= nb 0) (= na 0)) nil)
       ((and (null bhs) (null ahs) (= nb na)) (setq anc (cl-loop for i below nb when (equal (aref bv i) (aref av i)) collect (cons i i))))
       ((> (max nb na) omnidiff-alignment-max-lines)
        (let ((bm (mark-rows bhs nb)) (am (mark-rows ahs na)) pre suf (bi 0) (ai 0) (bj (1- nb)) (aj (1- na)))
          (while (and (< bi nb) (< ai na) (not (aref bm bi)) (not (aref am ai)) (equal (aref bv bi) (aref av ai)))
            (push (cons bi ai) pre) (cl-incf bi) (cl-incf ai))
          (while (and (>= bj bi) (>= aj ai) (not (aref bm bj)) (not (aref am aj)) (equal (aref bv bj) (aref av aj)))
            (push (cons bj aj) suf) (cl-decf bj) (cl-decf aj)) (setq anc (nconc (nreverse pre) suf))))
       (t (let* ((bm (mark-rows bhs nb)) (am (mark-rows ahs na))
                 (br (vconcat (cl-loop for i below nb unless (aref bm i) collect i)))
                 (ar (vconcat (cl-loop for i below na unless (aref am i) collect i))) (by-b (make-hash-table :test #'eql)) mp)
            (cl-flet ((add (b a) (when (and (<= 0 b (1- nb)) (<= 0 a (1- na)) (null (gethash b by-b))) (puthash b a by-b))))
              (each-move bhs nb na #'add) (each-move ahs na nb (lambda (a b) (add b a))))
            (maphash (lambda (b a) (push (cons b a) mp)) by-b) (setq mp (oe--sort-car mp))
            (when (and (> (length br) 0) (> (length ar) 0)) (setq anc (oe--match-anc bv br av ar)))
            (when mp (let (ex (cb -1) (ca -1) (rem mp))
                       (dolist (bd (append anc (list (cons nb na))))
                         (let ((nb1 (car bd)) (na1 (cdr bd)) cs)
                           (while (and rem (<= (caar rem) cb)) (setq rem (cdr rem)))
                           (while (and rem (< (caar rem) nb1)) (when (< ca (cdar rem) na1) (push (car rem) cs)) (setq rem (cdr rem)))
                           (dolist (p (oe--lis (nreverse cs))) (push p ex)) (setq cb nb1 ca na1)))
                       (when ex (setq anc (oe--sort-car (nconc (copy-sequence anc) ex))))))
            (setq anc (oe--refine-skels anc bv av bhs ahs)))))
      (dolist (p anc) (aset b2a (car p) (cdr p)) (aset a2b (cdr p) (car p)))
      (rec-moves bhs nb na b2a a2b) (rec-moves ahs na nb a2b b2a)
      (make-omnidiff-line-alignment :before-to-after b2a :after-to-before a2b :anchors anc :anchor-vec (vconcat anc)))))

(defun oe--anc-bs (avec bp target strict)
  "Return smallest index in AVEC with side row >= TARGET (or > if STRICT)."
  (let ((lo 0) (hi (length avec)))
    (while (< lo hi) (let* ((m (/ (+ lo hi) 2)) (p (aref avec m)) (s (if bp (car p) (cdr p))))
                       (if (if strict (<= s target) (< s target)) (setq lo (1+ m)) (setq hi m)))) lo))
(defun omnidiff-engine-alignment-direct-anchor (alignment side row)
  "Return counterpart 0-based row if ROW on SIDE is directly anchored, or nil."
  (let* ((av (oe--a alignment anchor-vec)) (bp (eq side 'before)) (i (oe--anc-bs av bp row nil)))
    (when (< i (length av)) (let ((p (aref av i))) (when (= (if bp (car p) (cdr p)) row) (if bp (cdr p) (car p)))))))
(defun omnidiff-engine-alignment-surrounding-anchors (alignment side r0 &optional r1)
  "Return `(PREV . NEXT)' anchor pairs strictly surrounding [R0, R1] on SIDE."
  (let* ((av (oe--a alignment anchor-vec)) (bp (eq side 'before)) (i0 (oe--anc-bs av bp r0 nil)) (i1 (oe--anc-bs av bp (or r1 r0) t)))
    (cons (when (> i0 0) (aref av (1- i0))) (when (< i1 (length av)) (aref av i1)))))
(defun omnidiff-engine-map-row (alignment side row)
  "Map 0-based ROW on SIDE (`before' or `after') to its counterpart row."
  (let* ((bp (eq side 'before)) (vec (if bp (oe--a alignment before-to-after) (oe--a alignment after-to-before)))
         (dl (length (if bp (oe--a alignment after-to-before) (oe--a alignment before-to-after)))) (sl (length vec)))
    (if (<= dl 0) 0
      (let* ((ms (max 0 (1- sl))) (md (1- dl)) (cl (oe--clamp row 0 ms)) (dir (and (< cl sl) (aref vec cl)))
             (av (oe--a alignment anchor-vec)) (al (length av)))
        (cond ((integerp dir) (oe--clamp dir 0 md))
              ((= al 0) (if (<= ms 0) 0 (oe--clamp (round (* (float cl) md) ms) 0 md)))
              (t (let* ((sfn (if bp #'car #'cdr)) (dfn (if bp #'cdr #'car)) (lo (oe--anc-bs av bp cl t))
                        (pr (when (> lo 0) (aref av (1- lo)))) (nx (when (< lo al) (aref av lo)))
                        (s0 (if pr (1+ (funcall sfn pr)) 0)) (d0 (if pr (1+ (funcall dfn pr)) 0))
                        (s1 (if nx (1- (funcall sfn nx)) ms)) (d1 (if nx (1- (funcall dfn nx)) md)))
                   (cond ((> d0 d1) (oe--clamp (cond (nx (funcall dfn nx)) (pr (funcall dfn pr)) (t 0)) 0 md))
                         ((<= s1 s0) (oe--clamp d0 0 md))
                         (t (oe--clamp (oe--clamp (+ d0 (round (* (float (- cl s0)) (- d1 d0)) (- s1 s0))) 0 md) d0 d1))))))))))

;;; Hunk lookup, counterpart resolution & change stops

(defun omnidiff-engine-range-contains-p (range row col)
  "Return non-nil if right-open RANGE contains (ROW, COL)."
  (when range (oe--r-let range (sr sc er ec) (and (oe--pos<= sr sc row col) (or (< row er) (and (= row er) (< col ec)))))))
(defun oe--lb (vec target)
  "Return smallest index `i' in non-decreasing VEC with `VEC[i] >= TARGET'."
  (let ((lo 0) (hi (length vec))) (while (< lo hi) (let ((m (/ (+ lo hi) 2))) (if (< (aref vec m) target) (setq lo (1+ m)) (setq hi m)))) lo))
(defun oe--pmax (vec fn)
  "Return running-maximum vector of `(funcall FN elem)' over VEC."
  (let* ((n (length vec)) (pm (make-vector n 0)) (mx most-negative-fixnum)) (dotimes (i n) (aset pm i (setq mx (max mx (funcall fn (aref vec i)))))) pm))
(defun oe--iv-idx (bounds)
  "Return `(ORDER . PMAX)' interval index over non-nil `(LO . HI)' in BOUNDS."
  (when-let* ((idxs (cl-loop for i below (length bounds) when (aref bounds i) collect i)))
    (let ((ord (vconcat (sort idxs (lambda (i j) (let ((li (car (aref bounds i))) (lj (car (aref bounds j)))) (if (/= li lj) (< li lj) (< i j))))))))
      (cons ord (oe--pmax ord (lambda (idx) (cdr (aref bounds idx))))))))
(defun oe--side-idx (side)
  "Ensure SIDE has cached `hunk-vec' and `prefix-max-row' for its `hunks'."
  (let ((hs (oe--s side hunks)))
    (if (and (oe--s side hunk-vec) (eq (oe--s side indexed-hunks) hs)) (cons (oe--s side hunk-vec) (oe--s side prefix-max-row))
      (let* ((v (vconcat hs)) (n (length v)))
        (when (cl-loop for i from 1 below n thereis (omnidiff-engine--hunk-less-p (aref v i) (aref v (1- i))))
          (setq v (vconcat (sort (append v nil) #'omnidiff-engine--hunk-less-p))))
        (let ((pm (oe--pmax v (lambda (h) (oe--eff-last (oe--h h range))))))
          (setf (oe--s side hunk-vec) v (oe--s side prefix-max-row) pm (oe--s side indexed-hunks) hs) (cons v pm))))))

(defun omnidiff-engine-hunk-at (side row col &optional fallback-on-row)
  "Return the most specific `omnidiff-json-hunk' in SIDE at (ROW, COL)."
  (when side
    (let ((bc (or col 0)) exact (edr most-positive-fixnum) (edc most-positive-fixnum) on-row (odist most-positive-fixnum))
      (cl-flet ((consider (h)
                  (let* ((r (oe--h h range)) (sr (oe--r r start-row)))
                    (cond ((omnidiff-engine-range-contains-p r row bc)
                           (let ((dr (- (oe--r r end-row) sr)) (dc (- (oe--r r end-col) (oe--r r start-col))))
                             (when (or (< dr edr) (and (= dr edr) (< dc edc))) (setq exact h edr dr edc dc))))
                          ((and fallback-on-row (null exact))
                           (when-let* ((lr (omnidiff-engine-range-last-row r)))
                             (when (<= sr row lr) (let ((d (if (= sr row) (abs (- (oe--r r start-col) bc)) 0)))
                                                    (when (< d odist) (setq on-row h odist d))))))))))
        (cond ((and (omnidiff-json-side-p side) (oe--s side hunks))
               (pcase-let ((`(,hv . ,pm) (oe--side-idx side)))
                 (oe--scan i hv pm row row (oe--r (oe--h (aref hv i) range) start-row) (consider (aref hv i)))))
              ((listp side) (cl-loop for h in side while (<= (oe--r (oe--h h range) start-row) row) do (consider h)))))
      (or exact on-row))))

(defun omnidiff-engine--op-counterpart-priority (src-op dst-op)
  "Return numeric preference (lower is better) for pairing SRC-OP and DST-OP."
  (cond ((or (and (eq src-op 'update) (eq dst-op 'update)) (and (eq src-op 'delete) (eq dst-op 'insert))
             (and (eq src-op 'insert) (eq dst-op 'delete)) (and (eq src-op 'move) (eq dst-op 'move))) 0)
        ((eq dst-op 'move) 3) ((or (eq src-op 'update) (eq dst-op 'update)) 1) (t 2)))

(defun oe--inline-updates (side row)
  "Return disjoint single-line updates on ROW, or nil if ambiguous."
  (pcase-let* ((`(,hs . ,pm) (oe--side-idx side)) (end 0) (result nil))
    (catch 'ambiguous
      (oe--scan i hs pm row row (oe--r (oe--h (aref hs i) range) start-row)
        (let* ((h (aref hs i)) (r (oe--h h range)))
          (when (and (eq (oe--h h operation) 'update) (>= (oe--eff-last r) row))
            (unless (and (= row (oe--r r start-row) (oe--r r end-row)) (<= end (oe--r r start-col)))
              (throw 'ambiguous nil))
            (setq end (oe--r r end-col))
            (push h result))))
      (nreverse result))))

(defun oe--ordered-update (src dst hunk row mapped)
  "Pair equal-count inline updates by order rather than nearest column.
An earlier identifier may have shrunk enough that the closest byte
column points at the wrong token.  Explicit moves are never reordered."
  (when-let* ((from (oe--inline-updates src row)) (_ (cdr from))
              (to (oe--inline-updates dst mapped)) (_ (= (length from) (length to)))
              (index (cl-position hunk from :test #'eq)))
    (nth index to)))

(defun omnidiff-engine-counterpart-at (json-diff alignment side row byte-col)
  "Return `(OTHER-SIDE . COUNTERPART-RANGE)' for (ROW, BYTE-COL) on SIDE."
  (let* ((col (or byte-col 0)) (bp (eq side 'before)) (other (if bp 'after 'before))
         (src (if bp (oe--jd json-diff before) (oe--jd json-diff after)))
         (dst (if bp (oe--jd json-diff after) (oe--jd json-diff before))) (hk (omnidiff-engine-hunk-at src row col)))
    (cons other
          (cond
           ((and hk (eq (oe--h hk operation) 'move) (oe--h hk move-target)) (oe--h hk move-target))
           (hk (let* ((sop (oe--h hk operation)) (sr (oe--h hk range)) (s0 (oe--r sr start-row)) (s1 (oe--eff-last sr))
                      (dv (if bp (oe--a alignment after-to-before) (oe--a alignment before-to-after))) (dl (length dv))
                      (mr (omnidiff-engine-map-row alignment side row)) (m0 (omnidiff-engine-map-row alignment side s0))
                      (m1 (omnidiff-engine-map-row alignment side s1)) (lo (min mr m0 m1)) (hi (max mr m0 m1))
                      best (bp0 99) (brd most-positive-fixnum) (bcd most-positive-fixnum))
                 (when (and dst (oe--s dst hunks))
                   (pcase-let ((`(,dhv . ,dpm) (oe--side-idx dst)))
                     (oe--scan di dhv dpm lo hi (oe--r (oe--h (aref dhv di) range) start-row)
                       (let* ((dh (aref dhv di)) (dr (oe--h dh range)) (d0 (oe--r dr start-row)) (d1 (oe--eff-last dr)))
                         (when (and (<= lo d1) (cl-loop for r from (max lo d0) to (min hi d1)
                                                        for bk = (and (<= 0 r (1- dl)) (aref dv r)) thereis (or (null bk) (<= s0 bk s1))))
                           (let* ((p (omnidiff-engine--op-counterpart-priority sop (oe--h dh operation)))
                                  (rd (cond ((< mr d0) (- d0 mr)) ((> mr d1) (- mr d1)) (t 0))) (cd (abs (- (oe--r dr start-col) col))))
                             (when (and (< p 3) (or (< p bp0) (and (= p bp0) (< rd brd)) (and (= p bp0) (= rd brd) (< cd bcd))))
                               (setq best dh bp0 p brd rd bcd cd))))))))
                 (when (and best (eq sop 'update) (eq (oe--h best operation) 'update) (= row s0 s1))
                   (setq best (or (oe--ordered-update src dst hk row mr) best)))
                 (if best (oe--h best range) (oe--mk-r mr 0 mr 0))))
           (t (let ((mr (omnidiff-engine-map-row alignment side row))) (oe--mk-r mr 0 (1+ mr) 0)))))))

(defun oe--coalesce (hunks anc-vec)
  "Coalesce sorted HUNKS into `(NON-MOVE-GROUPS . MOVE-GROUPS)'."
  (let ((al (length anc-vec)) non-m mv)
    (cl-flet ((urange (r1 r2) (oe--r-let r1 (s1r s1c e1r e1c) (oe--r-let r2 (s2r s2c e2r e2c)
                (let ((sf (oe--pos<= s1r s1c s2r s2c)) (es (oe--pos<= e1r e1c e2r e2c)))
                  (oe--mk-r (if sf s1r s2r) (if sf s1c s2c) (if es e2r e1r) (if es e2c e1c)))))))
      (dolist (h hunks)
        (let* ((op (oe--h h operation)) (rng (oe--h h range)) (mt (oe--h h move-target)) (ref (oe--h h reference-line))
               (sr (oe--r rng start-row)) (lr (oe--eff-last rng)) (mp (eq op 'move))
               (prev (car (if mp mv non-m))) (plr (and prev (oe--g prev last-row))) (pmt (and prev mp (oe--g prev move-target))))
          (if (and prev (if mp (and (<= sr (1+ plr))
                                    (if (and mt pmt) (<= (oe--r pmt start-row) (oe--r mt start-row) (1+ (oe--eff-last pmt))) (and (null mt) (null pmt))))
                          (or (<= sr plr) (and (= sr (1+ plr)) (eq op (oe--g prev operation))
                                               (not (and (< plr al) (aref anc-vec plr))) (not (and (< sr al) (aref anc-vec sr)))))))
              (progn (when (and (not mp) (eq op 'update)) (setf (oe--g prev operation) 'update))
                     (setf (oe--g prev range) (urange (oe--g prev range) rng) (oe--g prev last-row) (max (oe--g prev last-row) lr))
                     (when (and mp mt pmt) (setf (oe--g prev move-target) (urange pmt mt)))
                     (unless (oe--g prev reference-line) (setf (oe--g prev reference-line) ref)))
            (let ((g (make-omnidiff-engine--hunk-group :operation op :range rng :move-target (and mp mt)
                                                       :reference-line ref :start-row sr :last-row lr)))
              (if mp (push g mv) (push g non-m)))))))
    (cons (nreverse non-m) (nreverse mv))))

(defun omnidiff-engine-stop-sort-key (stop &optional alignment)
  "Return reading-order sort key `(AFTER-ROW BEFORE-ROW COL)' for STOP."
  (let* ((r (oe--st stop range)) (cp (oe--st stop counterpart-range))
         (sr (oe--r r start-row)) (sc (oe--r r start-col)) (csr (when cp (oe--r cp start-row))))
    (if (eq (oe--st stop side) 'after)
        (list sr (or csr (if alignment (omnidiff-engine-map-row alignment 'after sr) sr)) sc)
      (list (or csr (if alignment (omnidiff-engine-map-row alignment 'before sr) sr)) sr sc))))
(defun omnidiff-engine-stop-key-less-p (k1 k2)
  "Return non-nil if 3-element integer sort key K1 precedes K2."
  (cond ((/= (car k1) (car k2)) (< (car k1) (car k2))) ((/= (cadr k1) (cadr k2)) (< (cadr k1) (cadr k2))) (t (< (caddr k1) (caddr k2)))))

(defun oe--pair-edits (a-edits b-edits a-anc b-anc alignment)
  "Pair non-move edit groups in O((na+nb) log nb); return `(STOPS . BOXES)'."
  (cl-flet ((mb (s g) (let ((m0 (omnidiff-engine-map-row alignment s (oe--g g start-row)))
                            (m1 (omnidiff-engine-map-row alignment s (oe--g g last-row)))) (cons (min m0 m1) (max m0 m1))))
            (ap (g v) (cl-loop for r from (max 0 (oe--g g start-row)) to (min (oe--g g last-row) (1- (length v))) thereis (aref v r))))
    (let* ((na (length a-edits)) (nb (length b-edits)) (bu (make-vector nb nil))
           (bm (vconcat (cl-loop for g across b-edits collect (mb 'before g))))
           (bap (vconcat (cl-loop for g across b-edits collect (ap g b-anc))))
           (bpm (oe--pmax b-edits #'omnidiff-engine--hunk-group-last-row))
           (bidx (when (and (> nb 0) (> na 0)) (oe--iv-idx bm))) boxes stops)
      (dotimes (ai na)
        (let* ((ag (aref a-edits ai)) (aop (oe--g ag operation)) (ar (oe--g ag range)) (aref0 (oe--g ag reference-line))
               (a0 (oe--g ag start-row)) (a1 (oe--g ag last-row)) (aap (ap ag a-anc)) (ab (mb 'after ag))
               (alo (car ab)) (ahi (cdr ab)) best (bp0 99) (bd most-positive-fixnum))
          (cl-flet ((consider (bi) (unless (aref bu bi)
                      (let* ((bg (aref b-edits bi)) (b0 (oe--g bg start-row)) (b1 (oe--g bg last-row)) (bp (aref bap bi))
                             (ba (aref bm bi)) (abv (and (<= alo b1) (<= b0 ahi))) (bav (and (<= (car ba) a1) (<= a0 (cdr ba)))))
                        (when (cond ((and aap bp) (and abv bav)) (aap abv) (bp bav) (t (or abv bav)))
                          (let ((p (omnidiff-engine--op-counterpart-priority aop (oe--g bg operation))) (d (+ (abs (- alo b0)) (abs (- (car ba) a0)))))
                            (when (or (< p bp0) (and (= p bp0) (< d bd)) (and (= p bp0) (= d bd) (or (null best) (< bi best))))
                              (setq best bi bp0 p bd d))))))))
            (when (> nb 0) (oe--scan bi b-edits bpm alo ahi (oe--g (aref b-edits bi) start-row) (consider bi))
                  (unless aap (oe--scan-iv bidx bm a0 a1 #'consider))))
          (if (null best) (push (oe--mk-stop 'after aop ar 'before nil aref0) stops)
            (let ((bg (aref b-edits best)))
              (aset bu best t) (push (list a0 a1 (oe--g bg start-row) (oe--g bg last-row)) boxes)
              (push (oe--mk-stop 'after 'update ar 'before (oe--g bg range) (or aref0 (oe--g bg reference-line))) stops)))))
      (dotimes (bi nb) (unless (aref bu bi) (let ((bg (aref b-edits bi)))
        (push (oe--mk-stop 'before (oe--g bg operation) (oe--g bg range) 'after nil (oe--g bg reference-line)) stops))))
      (cons (nreverse stops) (nreverse boxes)))))

(defun oe--pair-moves (a-moves b-moves boxes)
  "Pair move groups in O((na+nb) log (nb+P)), suppressing subsumed shifts."
  (let* ((na (length a-moves)) (nb (length b-moves)) (bu (make-vector nb nil))
         (bv (vconcat boxes)) (np (length bv)) (box-pm (oe--pmax bv #'cadr))
         (bm-pm (oe--pmax b-moves #'omnidiff-engine--hunk-group-last-row))
         (bmt (vconcat (cl-loop for g across b-moves for mt = (oe--g g move-target)
                                collect (when mt (cons (oe--r mt start-row) (oe--eff-last mt))))))
         (bidx (oe--iv-idx bmt)) stops)
    (cl-flet ((sub-p (a0 a1 b0 b1)
                (when (> np 0) (cl-loop for i from (oe--lb box-pm a1) below np for (ea0 ea1 eb0 eb1) = (aref bv i)
                                        while (<= ea0 a0) thereis (and (<= a1 ea1) (<= eb0 b0) (<= b1 eb1))))))
      (dotimes (ai na)
        (let* ((ag (aref a-moves ai)) (ar (oe--g ag range)) (amt (oe--g ag move-target)) (aref0 (oe--g ag reference-line))
               (a0 (oe--g ag start-row)) (a1 (oe--g ag last-row))
               (m0 (when amt (oe--r amt start-row))) (m1 (when amt (oe--eff-last amt))) best (bd most-positive-fixnum))
          (cl-flet ((consider (bi) (unless (aref bu bi)
                      (let* ((bg (aref b-moves bi)) (b0 (oe--g bg start-row)) (b1 (oe--g bg last-row)) (bb (aref bmt bi)))
                        (when (or (and m0 m1 (<= m0 b1) (<= b0 m1)) (and bb (<= (car bb) a1) (<= a0 (cdr bb))))
                          (let ((d (if m0 (abs (- m0 b0)) 0)))
                            (when (or (< d bd) (and (= d bd) (or (null best) (< bi best)))) (setq best bi bd d))))))))
            (when (and (> nb 0) m0 m1) (oe--scan bi b-moves bm-pm m0 m1 (oe--g (aref b-moves bi) start-row) (consider bi)))
            (oe--scan-iv bidx bmt a0 a1 #'consider))
          (if best (let ((bg (aref b-moves best))) (aset bu best t)
                     (unless (sub-p a0 a1 (oe--g bg start-row) (oe--g bg last-row))
                       (push (oe--mk-stop 'after 'move ar 'before (oe--g bg range) (or aref0 (oe--g bg reference-line))) stops)))
            (unless (and m0 m1 (sub-p a0 a1 m0 m1)) (push (oe--mk-stop 'after 'move ar 'before amt aref0) stops)))))
      (dotimes (bi nb) (unless (aref bu bi) (let ((bg (aref b-moves bi)) (bb (aref bmt bi)))
        (unless (and bb (sub-p (car bb) (cdr bb) (oe--g bg start-row) (oe--g bg last-row)))
          (push (oe--mk-stop 'before 'move (oe--g bg range) 'after (oe--g bg move-target) (oe--g bg reference-line)) stops))))))
    (nreverse stops)))

(defun omnidiff-engine-build-change-stops (json-diff alignment)
  "Build an ordered list of `omnidiff-change-stop's for JSON-DIFF and ALIGNMENT."
  (let* ((nb (length (oe--a alignment before-to-after))) (na (length (oe--a alignment after-to-before)))
         (ba (make-vector nb nil)) (aa (make-vector na nil)))
    (dolist (p (oe--a alignment anchors)) (when (< (car p) nb) (aset ba (car p) t)) (when (< (cdr p) na) (aset aa (cdr p) t)))
    (let* ((bs (oe--coalesce (oe--s (oe--jd json-diff before) hunks) ba)) (as (oe--coalesce (oe--s (oe--jd json-diff after) hunks) aa))
           (er (oe--pair-edits (vconcat (car as)) (vconcat (car bs)) aa ba alignment))
           (all (nconc (car er) (oe--pair-moves (vconcat (cdr as)) (vconcat (cdr bs)) (cdr er))))
           (sorted (sort (mapcar (lambda (s) (cons (omnidiff-engine-stop-sort-key s alignment) s)) all)
                         (lambda (x y) (omnidiff-engine-stop-key-less-p (car x) (car y))))))
      (cl-loop for (_ . s) in sorted for idx from 1 do (setf (oe--st s index) idx) collect s))))

;;; Coarse multi-line update refinement

(defun oe--diff-toks (b-row b-off b-str a-row a-off a-str ref-line)
  "Diff B-STR and A-STR at token granularity; return `(SCORE B-HUNKS A-HUNKS)'."
  (when (and (> (length b-str) 0) (> (length a-str) 0))
    (cl-labels
        ((word-p (ch) (if (< ch 128) (or (<= ?a ch ?z) (<= ?A ch ?Z) (<= ?0 ch ?9) (= ch ?_))
                        (and (not (oe--ws-p ch)) (not (memq (get-char-code-property ch 'general-category) '(Pc Pd Ps Pe Pi Pf Po))))))
         (tok (str) (let ((len (length str)) (i 0) (bp 0) ts)
                      (while (< i len)
                        (let* ((ch (aref str i)) (si i) (sb bp) (k (cond ((oe--ws-p ch) 'ws) ((word-p ch) 'word) (t 'punct)))
                               (pr (pcase k ('ws #'oe--ws-p) ('word #'word-p))))
                          (cl-incf bp (oe--u8len ch)) (cl-incf i)
                          (when pr (while (and (< i len) (funcall pr (aref str i))) (cl-incf bp (oe--u8len (aref str i))) (cl-incf i)))
                          (push (list (substring str si i) sb bp k) ts))) (vconcat (nreverse ts))))
         (nonws (ts) (cl-loop for tk across ts unless (eq (nth 3 tk) 'ws) sum (- (nth 2 tk) (nth 1 tk))))
         (mk-h (op row off ts i0 i1)
           (let ((sc (+ off (nth 1 (aref ts i0)))) (ec (+ off (nth 2 (aref ts (1- i1))))))
             (when (< sc ec) (make-omnidiff-json-hunk :operation op :reference-line ref-line :range (oe--mk-r row sc row ec))))))
      (let* ((bt (tok b-str)) (at (tok a-str)) (pairs (oe--lcs (cl-map 'vector #'car bt) (cl-map 'vector #'car at) 40000))
             (bnw (nonws bt)) (anw (nonws at)) (m 0) hw)
        (dolist (p pairs) (let* ((tk (aref bt (car p))) (k (nth 3 tk)))
                            (unless (eq k 'ws) (cl-incf m (- (nth 2 tk) (nth 1 tk))) (when (eq k 'word) (setq hw t)))))
        (let ((den (max 1 bnw anw)))
          (when (and (> (+ bnw anw) 0) (>= (* m 100) (* 30 den)) (or hw (>= (* m 100) (* 50 den))))
            (let (bh ah (bi 0) (ai 0))
              (dolist (bd (append pairs (list (cons (length bt) (length at)))))
                (let* ((nbi (car bd)) (nai (cdr bd)) (hb (< bi nbi)) (ha (< ai nai)))
                  (when hb (when-let* ((h (mk-h (if ha 'update 'delete) b-row b-off bt bi nbi))) (push h bh)))
                  (when ha (when-let* ((h (mk-h (if hb 'update 'insert) a-row a-off at ai nai))) (push h ah)))
                  (setq bi (1+ nbi) ai (1+ nai)))) (list m (nreverse bh) (nreverse ah)))))))))

(defun oe--emit-hunk (op base-row sub-vec off-vec i0 i1 ref-line)
  "Build a single OP hunk covering slice indices [I0, I1) in SUB-VEC."
  (when (< i0 i1)
    (let* ((r0 (+ base-row i0)) (r1 (+ base-row (1- i1))) (sc (aref off-vec i0)) (lb (string-bytes (aref sub-vec (1- i1)))))
      (unless (and (= lb 0) (= i0 (1- i1)) (> sc 0))
        (make-omnidiff-json-hunk :operation op :reference-line ref-line
          :range (oe--mk-r r0 sc (if (> lb 0) r1 (1+ r1)) (if (> lb 0) (+ (aref off-vec (1- i1)) lb) 0)))))))

(defun oe--pair-gap (b0 sub-b b-offs bi0 bi1 a0 sub-a a-offs ai0 ai1 ref-line &optional pend)
  "Refine mixed gap [BI0, BI1) x [AI0, AI1) to `(PAIRED B-HUNKS A-HUNKS)'."
  (let ((bn (- bi1 bi0)) (an (- ai1 ai0)) bh ah (paired 0))
    (cl-flet ((eb (op i0 i1) (when-let* ((h (oe--emit-hunk op b0 sub-b b-offs i0 i1 ref-line))) (push h bh)))
              (ea (op i0 i1) (when-let* ((h (oe--emit-hunk op a0 sub-a a-offs i0 i1 ref-line))) (push h ah)))
              (da (bi ai) (oe--diff-toks (+ b0 bi) (aref b-offs bi) (aref sub-b bi) (+ a0 ai) (aref a-offs ai) (aref sub-a ai) ref-line)))
      (cond
       ((and (= bn 1) (= an 1) (or (and (= bi0 0) (= ai0 0) (> (aref b-offs 0) 0) (> (aref a-offs 0) 0))
                                   (and pend (= bi0 (1- (length sub-b))) (= ai0 (1- (length sub-a))))))
        (setq paired 1)
        (if-let* ((d (da bi0 ai0))) (setq bh (nreverse (copy-sequence (nth 1 d))) ah (nreverse (copy-sequence (nth 2 d))))
          (eb 'update bi0 bi1) (ea 'update ai0 ai1)))
       ((and (> bn 0) (> an 0) (<= bn 16) (<= an 16))
        (let* ((dfs (make-vector (* bn an) nil)) (st (1+ an)) (dp (make-vector (* (1+ bn) st) 0)) (ch (make-vector (* (1+ bn) st) nil)))
          (dotimes (i bn) (dotimes (j an) (aset dfs (+ (* i an) j) (da (+ bi0 i) (+ ai0 j)))))
          (cl-loop for i downfrom (1- bn) to 0 for ro = (* i st) for no = (* (1+ i) st) do
                   (cl-loop for j downfrom (1- an) to 0 for sb = (aref dp (+ no j)) for sa = (aref dp (+ ro j 1))
                            for best = (max sb sa) for act = (if (>= sb sa) 'sb 'sa) for d = (aref dfs (+ (* i an) j)) do
                            (when (and d (> (+ (car d) (aref dp (+ no j 1))) best)) (setq best (+ (car d) (aref dp (+ no j 1))) act 'm))
                            (aset dp (+ ro j) best) (aset ch (+ ro j) act)))
          (let ((i 0) (j 0) ds is)
            (cl-flet ((fl () (when ds (eb 'delete (+ bi0 ds) (+ bi0 i)) (setq ds nil)) (when is (ea 'insert (+ ai0 is) (+ ai0 j)) (setq is nil))))
              (while (and (< i bn) (< j an))
                (pcase (aref ch (+ (* i st) j))
                  ('m (fl) (let ((d (aref dfs (+ (* i an) j))))
                             (cl-incf paired) (dolist (h (nth 1 d)) (push h bh)) (dolist (h (nth 2 d)) (push h ah))) (cl-incf i) (cl-incf j))
                  ('sb (unless ds (setq ds i)) (cl-incf i)) (_ (unless is (setq is j)) (cl-incf j))))
              (when (< i bn) (unless ds (setq ds i)) (setq i bn)) (when (< j an) (unless is (setq is j)) (setq j an)) (fl)))))
       (t (eb 'delete bi0 bi1) (ea 'insert ai0 ai1))))
    (list paired (nreverse bh) (nreverse ah))))

(defun oe--refine-pair (bh ah bvec avec can-exp-start can-exp-end)
  "Refine paired multi-line `update' hunks BH and AH against BVEC and AVEC."
  (let* ((br (oe--h bh range)) (ar (oe--h ah range)) (b0 (oe--r br start-row)) (b1 (omnidiff-engine-range-last-row br (length bvec)))
         (a0 (oe--r ar start-row)) (a1 (omnidiff-engine-range-last-row ar (length avec))))
    (when (and b1 a1 (or (> b1 b0) (> a1 a0)))
      (cl-flet ((end-b (r r1 l) (if (> (oe--r r end-row) r1) (string-bytes l) (min (string-bytes l) (oe--r r end-col))))
                (has-s (v lo hi s) (cl-find s v :start lo :end hi :test #'equal))
                (slice (v r0 len sc sc-c ec-c es ee)
                  (let ((sub (make-vector len "")) (offs (make-vector len 0)))
                    (dotimes (i len)
                      (let* ((l (aref v (+ r0 i))) (lo (if (and (= i 0) (not es)) sc-c 0)) (hi (if (and (= i (1- len)) (not ee)) ec-c (length l))))
                        (when (and (= i 0) (not es)) (aset offs 0 sc)) (aset sub i (if (<= lo hi) (substring l lo hi) "")))) (cons sub offs))))
        (let* ((b0l (aref bvec b0)) (a0l (aref avec a0)) (b1l (aref bvec b1)) (a1l (aref avec a1))
               (bsc (min (string-bytes b0l) (oe--r br start-col))) (asc (min (string-bytes a0l) (oe--r ar start-col)))
               (b0c (omnidiff-engine-line-byte-to-char b0l bsc)) (a0c (omnidiff-engine-line-byte-to-char a0l asc))
               (b1c (omnidiff-engine-line-byte-to-char b1l (end-b br b1 b1l))) (a1c (omnidiff-engine-line-byte-to-char a1l (end-b ar a1 a1l)))
               (es (or (and (= bsc 0) (= asc 0))
                       (and can-exp-start (equal (substring b0l 0 b0c) (substring a0l 0 a0c))
                            (or (has-s avec (1+ a0) (1+ a1) b0l) (has-s bvec (1+ b0) (1+ b1) a0l)))))
               (ee (or (and (= b1c (length b1l)) (= a1c (length a1l)))
                       (and can-exp-end (equal (substring b1l b1c) (substring a1l a1c))
                            (or (has-s avec a0 a1 b1l) (has-s bvec b0 b1 a1l)))))
               (sbl (1+ (- b1 b0))) (sal (1+ (- a1 a0))) (bs (slice bvec b0 sbl bsc b0c b1c es ee)) (as (slice avec a0 sal asc a0c a1c es ee))
               (ref (or (oe--h ah reference-line) (oe--h bh reference-line)))
               (anc (oe--match-anc (car bs) (vconcat (number-sequence 0 (1- sbl))) (car as) (vconcat (number-sequence 0 (1- sal)))))
               nb na (tp 0) (cbi 0) (cai 0))
          (dolist (bd (append anc (list (cons sbl sal))))
            (let ((nbi (car bd)) (nai (cdr bd)))
              (cond ((and (< cbi nbi) (= cai nai)) (when-let* ((h (oe--emit-hunk 'delete b0 (car bs) (cdr bs) cbi nbi ref))) (push h nb)))
                    ((and (= cbi nbi) (< cai nai)) (when-let* ((h (oe--emit-hunk 'insert a0 (car as) (cdr as) cai nai ref))) (push h na)))
                    ((and (< cbi nbi) (< cai nai))
                     (pcase-let ((`(,pc ,gb ,ga) (oe--pair-gap b0 (car bs) (cdr bs) cbi nbi a0 (car as) (cdr as) cai nai ref (not ee))))
                       (cl-incf tp pc) (dolist (h gb) (push h nb)) (dolist (h ga) (push h na)))))
              (setq cbi (1+ nbi) cai (1+ nai))))
          (when (or anc (> tp 0)) (cons (nreverse nb) (nreverse na))))))))

(defun omnidiff-engine-refine-multiline-updates (json-diff before-lines after-lines)
  "Refine coarse paired multi-line `update' hunks in JSON-DIFF."
  (cl-block nil
    (unless json-diff (cl-return nil))
    (let* ((bs (oe--jd json-diff before)) (as (oe--jd json-diff after)) (bhs (and bs (oe--s bs hunks))) (ahs (and as (oe--s as hunks))))
      (unless (and bhs ahs) (cl-return json-diff))
      (let* ((bv (oe--norm-lines before-lines)) (av (oe--norm-lines after-lines)) (nb (length bv)) (na (length av)))
        (cl-flet ((any-m (hs n) (cl-some (lambda (h) (when (eq (oe--h h operation) 'update)
                                                       (when-let* ((r (oe--h h range)) (lr (omnidiff-engine-range-last-row r n)))
                                                         (> lr (oe--r r start-row))))) hs))
                  (iso (hk hs n v)
                    (when-let* ((r (oe--h hk range)) (r0 (oe--r r start-row)) (r1 (omnidiff-engine-range-last-row r n)))
                      (cl-flet ((ec (rng l) (if (> (oe--r rng end-row) l) (string-bytes (aref v l)) (oe--r rng end-col))))
                        (let ((sc (oe--r r start-col)) (ec0 (ec r r1)) (ok t) (cs t) (ce t))
                          (dolist (o hs)
                            (when (and ok (not (eq o hk)) (not (eq (oe--h o operation) 'move)))
                              (let* ((orng (oe--h o range)) (o0 (oe--r orng start-row)) (o1 (omnidiff-engine-range-last-row orng n)))
                                (when (and o1 (<= o0 r1) (<= r0 o1))
                                  (cond ((and (= o1 r0) (<= (ec orng o1) sc)) (setq cs nil))
                                        ((and (= o0 r1) (>= (oe--r orng start-col) ec0)) (setq ce nil)) (t (setq ok nil)))))))
                          (when ok (cons cs ce)))))))
          (unless (and (> nb 0) (> na 0) (<= (max nb na) omnidiff-alignment-max-lines) (or (any-m bhs nb) (any-m ahs na))) (cl-return json-diff))
          (let ((aln (omnidiff-engine-compute-alignment bv av json-diff)))
            (cl-flet ((cands (sd hs n v)
                        (cl-loop for h in hs when (eq (oe--h h operation) 'update) for fl = (iso h hs n v) when fl
                                 for r = (oe--h h range) for r0 = (oe--r r start-row) for r1 = (omnidiff-engine-range-last-row r n)
                                 for m0 = (omnidiff-engine-map-row aln sd r0) for m1 = (omnidiff-engine-map-row aln sd r1)
                                 collect (list h r0 r1 (min m0 m1) (max m0 m1) (car fl) (cdr fl))))
                      (rebuild (sd hs repl)
                        (make-omnidiff-json-side :path (oe--s sd path) :language (oe--s sd language) :encoding (oe--s sd encoding)
                          :hunks (sort (mapcan (lambda (h) (let ((rp (gethash h repl :keep))) (if (eq rp :keep) (list h) (copy-sequence rp)))) hs)
                                       #'omnidiff-engine--hunk-less-p))))
              (let ((bcs (cands 'before bhs nb bv)) (acs (cands 'after ahs na av))
                    (br (make-hash-table :test #'eq)) (ar (make-hash-table :test #'eq)) (bu (make-hash-table :test #'eq)) ref)
                (dolist (ac acs)
                  (pcase-let ((`(,ah ,a0 ,a1 ,alo ,ahi ,ac0 ,ae0) ac) (best nil) (bd most-positive-fixnum))
                    (dolist (bc bcs) (pcase-let ((`(,bh ,b0 ,b1 ,blo ,bhi ,_ ,_) bc))
                      (when (and (not (gethash bh bu)) (or (> b1 b0) (> a1 a0)) (<= alo b1) (<= b0 ahi) (<= blo a1) (<= a0 bhi))
                        (let ((d (+ (abs (- alo b0)) (abs (- blo a0))))) (when (< d bd) (setq best bc bd d))))))
                    (when best (pcase-let ((`(,bh ,_ ,_ ,_ ,_ ,bc0 ,be0) best)) (puthash bh t bu)
                      (when-let* ((res (oe--refine-pair bh ah bv av (and bc0 ac0) (and be0 ae0))))
                        (puthash bh (car res) br) (puthash ah (cdr res) ar) (setq ref t))))))
                (if (not ref) json-diff
                  (make-omnidiff-json-diff :before (rebuild bs bhs br) :after (rebuild as ahs ar)
                    :large-residual (oe--jd json-diff large-residual) :summary (oe--jd json-diff summary)
                    :binary-p (oe--jd json-diff binary-p) :picture (oe--jd json-diff picture) :container (oe--jd json-diff container)))))))))))

(defun omnidiff-engine-summary-label (summary)
  "Return a concise human-readable badge string for SUMMARY symbol, or nil."
  (cond ((null summary) nil) ((eq summary 'refactor-moved-only) "moved only") ((symbolp summary) (string-replace "-" " " (symbol-name summary)))))

;;; CLI invocation, decoding & shared path/Git helpers

(cl-defun omnidiff-engine-build-args (&optional (preset 'default) (whole-updates omnidiff-whole-updates) (paint-reindent-moves omnidiff-paint-reindent-moves))
  "Build CLI flag list for `omnidiff --mode json'."
  (nconc (list "--mode" "json")
         (pcase (or preset 'default) ('default nil) ('minimal (list "--minimal")) ('full (list "--full")) (other (error "Unknown omnidiff preset: %S" other)))
         (when whole-updates (list "--whole-updates")) (when paint-reindent-moves (list "--paint-reindent-moves"))))
(defconst omnidiff-engine-raw-byte-regexp (string ?\[ #x3fff80 ?- #x3fffff ?\])
  "Regexp matching Emacs raw-byte characters produced by invalid UTF-8.")
(defun omnidiff-engine-expand-repo-path (rel-path root)
  "Expand REL-PATH under ROOT without expanding a leading `~' as HOME."
  (expand-file-name (if (string-prefix-p "~" rel-path) (concat "./" rel-path) rel-path) root))
(defun omnidiff-engine-pick-path-hint (&rest candidates)
  "Return the first non-empty, non-`/dev/null' string in CANDIDATES."
  (cl-find-if (lambda (p) (and (stringp p) (not (member p '("" "/dev/null"))))) candidates))
(defun omnidiff-engine-truncate-path (path max-cols)
  "Truncate PATH to at most MAX-COLS display columns, keeping trailing parts."
  (cond ((or (<= max-cols 0) (<= (string-width path) max-cols)) path)
        ((or (<= max-cols 4) (not (string-search "/" path))) (truncate-string-to-width path max-cols nil nil "…"))
        (t (let* ((ps (split-string path "/")) (acc (car (last ps))) (rest (nreverse (butlast ps))))
             (while (and rest (<= (+ 3 (string-width (car rest)) (string-width acc)) max-cols)) (setq acc (concat (pop rest) "/" acc)))
             (let ((c (concat "…/" acc))) (if (<= (string-width c) max-cols) c (truncate-string-to-width c max-cols nil nil "…")))))))
(defun omnidiff-engine-format-bytes (bytes)
  "Format integer BYTES using IEC binary units (B, KiB, MiB, GiB)."
  (let ((a (abs bytes)) (s (if (< bytes 0) "-" "")))
    (cond ((< a 1024) (format "%s%d B" s a)) ((< a 1048576) (format "%s%.1f KiB" s (/ (float a) 1024.0)))
          ((< a 1073741824) (format "%s%.1f MiB" s (/ (float a) 1048576.0))) (t (format "%s%.1f GiB" s (/ (float a) 1073741824.0))))))
(defun omnidiff-engine-unstaged-worktree-diff-p (command)
  "Return non-nil when Git argv COMMAND is an unstaged working-tree diff."
  (and (consp command) (proper-list-p command) (equal (nth 0 command) "git") (equal (nth 2 command) "diff")
       (cl-loop for arg in (nthcdr 4 command) until (equal arg "--")
                never (or (not (stringp arg)) (member arg '("--cached" "--staged")) (string-search ".." arg) (not (string-prefix-p "-" arg))))))

(defun omnidiff-engine-decode-bytes (raw &optional encoding)
  "Decode unibyte string RAW matching `omnidiff --mode json' byte columns."
  (if (or (null raw) (string-empty-p raw)) ""
    (cl-flet ((dec32 (be)
                (let* ((n (/ (length raw) 4)) (ch (make-vector n 0)))
                  (dotimes (i n)
                    (let* ((k (* i 4)) (b0 (aref raw k)) (b1 (aref raw (+ k 1))) (b2 (aref raw (+ k 2))) (b3 (aref raw (+ k 3)))
                           (cp (if be (logior (ash b0 24) (ash b1 16) (ash b2 8) b3) (logior b0 (ash b1 8) (ash b2 16) (ash b3 24)))))
                      (aset ch i (if (and (<= cp #x10ffff) (not (<= #xd800 cp #xdfff))) cp #xfffd)))) (concat ch))))
      (let* ((len (length raw)) (b0 (aref raw 0)) (b1 (and (>= len 2) (aref raw 1)))
             (enc (or encoding (cond ((and (>= len 4) (= b0 #xff) (= b1 #xfe) (= (aref raw 2) 0) (= (aref raw 3) 0)) "UTF-32LE")
                                     ((and (>= len 4) (= b0 0) (= b1 0) (= (aref raw 2) #xfe) (= (aref raw 3) #xff)) "UTF-32BE")
                                     ((and b1 (= b0 #xff) (= b1 #xfe)) "UTF-16LE") ((and b1 (= b0 #xfe) (= b1 #xff)) "UTF-16BE"))))
             (txt (pcase enc
                    ("UTF-16LE" (decode-coding-string raw 'utf-16le-unix)) ("UTF-16BE" (decode-coding-string raw 'utf-16be-unix))
                    ("UTF-32LE" (dec32 nil)) ("UTF-32BE" (dec32 t))
                    (_ (let ((d (decode-coding-string raw 'utf-8-unix)))
                         (if (string-match-p omnidiff-engine-raw-byte-regexp d) (decode-coding-string raw 'undecided) d))))))
        (if (string-search "\r\n" txt) (string-replace "\r\n" "\n" txt) txt)))))

(defun omnidiff-engine-read-file-decoded (path &optional encoding)
  "Read file at PATH and return its decoded string (`\"\"' for `/dev/null')."
  (if (or (null path) (member path '("" "/dev/null"))) ""
    (omnidiff-engine-decode-bytes (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally path) (buffer-string)) encoding)))
(defun oe--cli-cmd (before after preset executable whole reindent)
  "Return `(BIN . ARGS)' for running `omnidiff --mode json' on BEFORE and AFTER."
  (let* ((raw (or executable (and (boundp 'omnidiff-executable) omnidiff-executable) "omnidiff"))
         (bin (or (executable-find raw) (error "Cannot find omnidiff executable: %s" raw))))
    (cons bin (nconc (omnidiff-engine-build-args preset whole reindent) (list "--" before after)))))

(cl-defun omnidiff-engine-run-pair (before-path after-path &optional (preset 'default) executable
                                                (whole-updates omnidiff-whole-updates) (paint-reindent-moves omnidiff-paint-reindent-moves))
  "Synchronously run `omnidiff --mode json' on BEFORE-PATH and AFTER-PATH."
  (pcase-let ((`(,bin . ,args) (oe--cli-cmd before-path after-path preset executable whole-updates paint-reindent-moves))
              (ef (make-temp-file "omnidiff-json-err-")))
    (unwind-protect
        (with-temp-buffer
          (let* ((coding-system-for-read 'utf-8-unix) (st (apply #'call-process bin nil (list (current-buffer) ef) nil args)))
            (if (and (integerp st) (zerop st)) (omnidiff-engine-parse-json (buffer-string))
              (let ((se (string-trim (with-temp-buffer (insert-file-contents ef) (buffer-string)))))
                (error "omnidiff exited with %s%s" st (if (string-empty-p se) "" (concat ": " se)))))))
      (when (file-exists-p ef) (ignore-errors (delete-file ef))))))

(cl-defun omnidiff-engine-run-pair-async (before-path after-path callback &key (preset 'default) executable
                                                      (whole-updates omnidiff-whole-updates)
                                                      (paint-reindent-moves omnidiff-paint-reindent-moves) error-callback)
  "Asynchronously run `omnidiff --mode json' on BEFORE-PATH and AFTER-PATH."
  (let ((cmd (oe--cli-cmd before-path after-path preset executable whole-updates paint-reindent-moves))
        (ob (generate-new-buffer " *omnidiff-json-stdout*")) (eb (generate-new-buffer " *omnidiff-json-stderr*")) ep mp mdone edone done)
    (cl-labels
        ((bstr (b) (if (buffer-live-p b) (with-current-buffer b (buffer-string)) ""))
         (clean () (when (and ep (process-live-p ep)) (set-process-sentinel ep #'ignore) (delete-process ep))
           (dolist (b (list ob eb)) (when (buffer-live-p b) (kill-buffer b))))
         (finish ()
           (when (and (not done) mdone)
             (let ((ok (and mp (eq (process-status mp) 'exit) (zerop (process-exit-status mp)))))
               (when (or ok edone (null ep) (not (process-live-p ep)))
                 (setq done t)
                 (if ok (let ((raw (bstr ob))) (clean)
                          (condition-case pe (funcall callback (omnidiff-engine-parse-json raw))
                            (error (if error-callback (funcall error-callback (error-message-string pe)) (signal (car pe) (cdr pe))))))
                   (let* ((se (string-trim (bstr eb)))
                          (msg (format "omnidiff exited with %s (%s)%s" (if mp (process-exit-status mp) "?")
                                       (if mp (process-status mp) 'unknown) (if (string-empty-p se) "" (concat ": " se)))))
                     (clean) (if error-callback (funcall error-callback msg) (error "%s" msg)))))))))
      (condition-case err
          (setq ep (make-pipe-process :name "omnidiff-json-stderr" :buffer eb :coding 'utf-8-unix :noquery t
                                      :sentinel (lambda (p _) (unless (process-live-p p) (setq edone t) (finish))))
                mp (make-process :name "omnidiff-json" :buffer ob :command cmd :stderr ep :connection-type 'pipe :coding 'utf-8-unix :noquery t
                                 :sentinel (lambda (p _) (unless (process-live-p p) (setq mp p mdone t) (finish)))))
        (error (setq done t) (clean) (signal (car err) (cdr err)))))))

(defun omnidiff-engine-sanitize-filename-hint (name &optional fallback)
  "Extract a safe single filename component from NAME preserving extension."
  (let* ((case-fold-search nil)
         (base (file-name-nondirectory (string-replace "\\" "/" (replace-regexp-in-string "<[0-9]+>\\'" "" (if (stringp name) name "")))))
         (clean (replace-regexp-in-string "[^A-Za-z0-9._+-]" "_" base)))
    (cond ((or (member clean '("" "." "..")) (string-match-p "\\`_+\\'" clean)) (or fallback "buffer"))
          ((string-prefix-p "~" clean) (concat "_" clean)) (t clean))))

(defun omnidiff-engine-write-temp-for-buffer (buffer &optional tmpdir name-hint)
  "Write BUFFER contents to a UTF-8 Unix temp file and return its path."
  (let* ((base (omnidiff-engine-sanitize-filename-hint
                (or (and (stringp name-hint) (not (string-empty-p name-hint)) name-hint) (buffer-file-name buffer) (buffer-name buffer))))
         (ext (file-name-extension base t))
         (dest (if (and (null tmpdir) ext (not (string-empty-p ext))) (make-temp-file "omnidiff-buf-" nil ext)
                 (when tmpdir (make-directory tmpdir t))
                 (let* ((sub (file-name-as-directory (expand-file-name (make-temp-file (if tmpdir (expand-file-name "buf-" tmpdir) "omnidiff-buf-") t))))
                        (c (expand-file-name (concat "./" base) sub))) (if (string-prefix-p sub c) c (expand-file-name "./buffer" sub))))))
    (with-current-buffer buffer (save-restriction (widen)
      (let ((coding-system-for-write 'utf-8-unix) (write-region-inhibit-fsync t)) (write-region (point-min) (point-max) dest nil 'silent))))
    dest))

(provide 'omnidiff-engine)
;;; omnidiff-engine.el ends here
