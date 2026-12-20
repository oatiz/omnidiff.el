;;; omnidiff-git.el --- Async Git diff pipeline for omnidiff -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz | GPL-3.0-or-later | https://github.com/oatiz/omnidiff.el

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'omnidiff-engine)
(require 'omnidiff-media)
(declare-function omnidiff-image-cleanup "omnidiff-image" (&optional preserve-states-p))
(declare-function omnidiff-image-prune-states "omnidiff-image" (files))
(declare-function omnidiff-image-seed-blobs "omnidiff-image" (blob-table))
(require 'omnidiff-render)

(declare-function omnidiff-mode "omnidiff" ())
(declare-function omnidiff-finalize-git-render "omnidiff"
                  (buffer diff saved-loc auto-open on-ready final-msg))

(defconst omnidiff-git-file-sentinel "\x1cOMNIDIFF-FILE\x00")
(defconst omnidiff-git-mode-sentinel "\x1cOMNIDIFF-MODE\x00")
(defconst omnidiff-git-oid-sentinel "\x1cOMNIDIFF-OID\x00")
(defconst omnidiff-git-end-sentinel "\x1cOMNIDIFF-END\x00")

(eval-when-compile
  (defmacro omnidiff-g--defcustoms (&rest specs)
    (cons 'progn (mapcar (lambda (s) `(defcustom ,(car s) ,(cadr s) ,(nth 2 s) :type ',(nth 3 s) :group 'omnidiff)) specs)))
  (defmacro omnidiff-g--r (req slot) `(,(intern (format "omnidiff--request-%s" slot)) ,req))
  (defmacro omnidiff-g--rset (req &rest pairs)
    `(setf ,@(cl-loop for (k v) on pairs by #'cddr
                      nconc `((,(intern (format "omnidiff--request-%s" k)) ,req) ,v))))
  (defmacro omnidiff-g--def-effectives (&rest specs)
    (cons 'progn
          (mapcar (lambda (s)
                    (pcase-let ((`(,name ,slot ,doc . ,fb) s))
                      `(defun ,(intern (format "omnidiff-git-effective-%s" name)) ()
                         ,doc
                         (if-let* ((r (omnidiff-git-pending-request))) (omnidiff-g--r r ,slot) ,@fb))))
                  specs))))

(omnidiff-g--defcustoms
 (omnidiff-executable "omnidiff" "Executable name or path for `omnidiff'." string)
 (omnidiff-default-preset 'minimal "Default verbosity preset for `omnidiff-mode'."
                          (choice (const minimal) (const full) (const default)))
 (omnidiff-single-file-entry 'auto "Entry view strategy for `omnidiff-diff' and `omnidiff-show'."
                             (choice (const auto) (const overview)))
 (omnidiff-after-diff-hook nil "Hook run in Overview after `omnidiff-run' renders." hook)
 (omnidiff-max-parallel (min 12 (max 4 (num-processors))) "Max concurrent `omnidiff' workers (1 = serial)." natnum)
 (omnidiff-max-parallel-blob-bytes (* 32 1024 1024) "Max blob bytes buffered per `cat-file --batch'." natnum))

(cl-defstruct (omnidiff--request (:copier nil))
  (id 0) buffer proc stderr-proc workers tmpdir bin worker-flags command par-kind
  (label "diff") repo-dir (preset 'minimal)
  whole-updates paint-reindent-moves auto-open on-ready navigation
  last-msg failed-event err-chunks stderr-done cancelled preserve-state
  image-blobs preamble results queue (active 0) (done-jobs 0) (total-jobs 0)
  (done-files 0) (total-files 0) (last-progress-time 0.0)
  cat-overflow cat-rem-batches cat-entries cat-sha-targets cat-visual-shas
  cat-blob-files cat-seeded-cell (cat-visual-limit 0))

(cl-defstruct (omnidiff--git-entry (:copier nil))
  (status "") (old-mode "") (new-mode "") (old-sha "") (new-sha "") (path "") (new-path ""))

(defvar-local omnidiff--active-request nil)
(defvar-local omnidiff--request-id 0)
(defvar-local omnidiff--diff nil)
(defvar-local omnidiff--whole-updates nil)
(defvar-local omnidiff--paint-reindent-moves nil)
(defvar-local omnidiff--navigation nil
  "Optional function of FILE returning extra Dual navigation callbacks.")

;;; Request accessors & cancellation

(defun omnidiff-git-pending-request ()
  "Return active unfailed `omnidiff--request' for this buffer, or nil."
  (when (and omnidiff--active-request (null (omnidiff-g--r omnidiff--active-request failed-event)))
    omnidiff--active-request))

(omnidiff-g--def-effectives
 (command command "Return pending or committed Git command." omnidiff--command)
 (label label "Return pending or committed label." omnidiff--label)
 (repo-dir repo-dir "Return pending or committed repo dir." omnidiff--repo-dir)
 (preset preset "Return pending or committed preset." (or omnidiff--preset omnidiff-default-preset))
 (whole-updates whole-updates "Return pending or committed `--whole-updates' setting."
                (if (local-variable-p 'omnidiff--whole-updates) omnidiff--whole-updates omnidiff-whole-updates))
 (paint-reindent-moves paint-reindent-moves "Return pending or committed `--paint-reindent-moves' setting."
                       (if (local-variable-p 'omnidiff--paint-reindent-moves)
                           omnidiff--paint-reindent-moves omnidiff-paint-reindent-moves)))


(defun omnidiff--cleanup-request-resources (req)
  (let ((ws (omnidiff-g--r req workers)) (td (omnidiff-g--r req tmpdir)))
    (omnidiff-g--rset req workers nil tmpdir nil)
    (dolist (w ws) (when (and w (process-live-p w)) (delete-process w)))
    (when (and td (file-directory-p td)) (ignore-errors (delete-directory td t)))))

(defun omnidiff-git-cancel-request ()
  "Cancel any in-flight `omnidiff--request' owned by the current buffer."
  (when-let* ((req omnidiff--active-request))
    (omnidiff-g--rset req cancelled t)
    (setq omnidiff--active-request nil)
    (dolist (p (list (omnidiff-g--r req proc) (omnidiff-g--r req stderr-proc)))
      (when (and p (process-live-p p)) (delete-process p)))
    (omnidiff--cleanup-request-resources req)))

;;; Git paths, OIDs & blob helpers

(defun omnidiff-git-toplevel (&optional dir)
  "Return Git repository root directory for DIR, or nil."
  (let ((default-directory (or dir default-directory)))
    (with-temp-buffer
      (when (zerop (call-process "git" nil t nil "rev-parse" "--show-toplevel"))
        (let ((out (string-trim (buffer-string))))
          (unless (string-empty-p out) (file-name-as-directory out)))))))

(defun omnidiff--zero-oid-p (oid)
  "Return non-nil when OID is empty or all-zero."
  (or (null oid) (string-empty-p oid) (not (null (string-match-p "\\`0+\\'" oid)))))

(defun omnidiff-git-blob-dest (sha path tmpdir)
  "Return a temp path under TMPDIR for SHA preserving PATH's language hint."
  (let* ((clean (replace-regexp-in-string "[\\\\/\x00]" "_" (file-name-nondirectory (or path ""))))
         (safe (cond ((member clean '("" "." "..")) "blob")
                     ((string-prefix-p "~" clean) (concat "_" (substring clean 1))) (t clean)))
         (ext (file-name-extension safe t)))
    (if (and ext (not (string-empty-p ext)))
        (expand-file-name (concat "./" sha ext) tmpdir)
      (let ((sub (expand-file-name (concat "./" sha) tmpdir)))
        (make-directory sub t) (expand-file-name (concat "./" safe) sub)))))

(defun omnidiff-git-write-small-temp (dest content)
  "Write unibyte/UTF-8 string CONTENT to DEST without fsync or handlers."
  (let ((file-name-handler-alist nil) (write-region-inhibit-fsync t) (coding-system-for-write 'no-conversion))
    (write-region content nil dest nil 'silent) dest))

(defun omnidiff-g--run-to-file (repo-dir dest &rest args)
  (let ((default-directory repo-dir) (coding-system-for-read 'no-conversion))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (when (zerop (apply #'call-process "git" nil '(t nil) nil args))
        (omnidiff-git-write-small-temp dest (buffer-string))))))

(defun omnidiff-git-cat-blob-to-file (oid path repo-dir tmpdir tag)
  "Write Git blob OID from REPO-DIR into TMPDIR preserving PATH's hint."
  (when (and oid repo-dir (not (omnidiff--zero-oid-p oid)))
    (omnidiff-g--run-to-file repo-dir (omnidiff-git-blob-dest (concat tag "-" oid) path tmpdir)
                             "cat-file" "blob" oid)))

(defun omnidiff-git-show-to-file (rev relpath repo-dir tmpdir tag)
  "Write `REV:RELPATH' from Git REPO-DIR into TMPDIR preserving RELPATH's hint."
  (when (and rev relpath repo-dir)
    (omnidiff-g--run-to-file repo-dir (omnidiff-git-blob-dest tag relpath tmpdir)
                             "show" (concat rev ":" relpath))))

;;; `GIT_EXTERNAL_DIFF' wrapper & `--raw' parsing

(defun omnidiff--build-ext-diff-wrapper (bin flags &optional end-sentinel-p)
  "Build a `GIT_EXTERNAL_DIFF' shell command invoking BIN with FLAGS."
  (let ((cmd (mapconcat #'shell-quote-argument (cons bin flags) " ")))
    (concat "sh -c "
            (shell-quote-argument
             (concat
              "printf '\\034OMNIDIFF-FILE\\000%s\\000%s\\000%s\\000%s\\000' \"$1\" \"$2\" \"$5\" \"${8:-}\"; "
              "if [ -n \"$4\" ] && [ -n \"$7\" ] && [ \"$4\" != \"$7\" ] && [ \"$4\" != \".\" ] && [ \"$7\" != \".\" ]; then "
              "printf '\\034OMNIDIFF-MODE\\000%s\\000%s\\000' \"$4\" \"$7\"; fi; "
              "if [ \"${#3}\" -ge 40 ] || [ \"${#6}\" -ge 40 ]; then "
              "printf '\\034OMNIDIFF-OID\\000%s\\000%s\\000' \"$3\" \"$6\"; fi; "
              (if end-sentinel-p
                  (concat cmd " -- \"$@\"; rc=$?; printf '\\034OMNIDIFF-END\\000'; exit $rc")
                (concat "exec " cmd " -- \"$@\""))))
            " _")))

(defun omnidiff--git-parallel-spec (command)
  "Return `(KIND . RAW-GIT-COMMAND)' when COMMAND supports parallel diffing."
  (when (and (> omnidiff-max-parallel 1) (equal (nth 0 command) "git")
             (equal (nth 1 command) "--no-pager") (member (nth 2 command) '("diff" "show"))
             (equal (nth 3 command) "--ext-diff"))
    (let ((kind (intern (nth 2 command))) (rest (nthcdr 4 command)))
      (when (if (eq kind 'diff)
                (let (in-p)
                  (cl-every (lambda (a)
                              (or in-p (and (string= a "--") (setq in-p t))
                                  (member a '("--cached" "--staged"))
                                  (and (stringp a) (not (string-empty-p a)) (not (string-prefix-p "-" a)))))
                            rest))
              (or (null rest)
                  (and (stringp (car rest)) (not (string-empty-p (car rest)))
                       (not (string-prefix-p "-" (car rest))) (not (string-search ".." (car rest)))
                       (or (null (cdr rest)) (equal (cadr rest) "--")))))
        (cons kind (append (list "git" "--no-pager" (nth 2 command) "--raw" "--no-abbrev" "-z") rest))))))

(defun omnidiff--parse-raw-git-entries (raw kind)
  "Parse unibyte RAW `git --raw --no-abbrev -z' output for KIND (`diff'/`show')."
  (if (or (string-match-p "\\(?:\\`\\|[\n\0]\\)::[0-7]" raw)
          (and (eq kind 'show) (string-search "\0commit " raw)))
      'fallback-serial
    (let ((len (length raw)) (pos 0) preamble entries fallback)
      (when (eq kind 'show)
        (let* ((m (string-match
                   "\\(?:\\`\\|[\n\0]\\):[0-7]\\{6\\} [0-7]\\{6\\} \\(?:[0-9a-f]\\{64\\}\\|[0-9a-f]\\{40\\}\\) "
                   raw))
               (end (if m (let ((s (match-beginning 0))) (if (memq (aref raw s) '(?\n ?\0)) (1+ s) s)) len))
               (pre (string-trim-right (substring raw 0 end) "\0")))
          (setq pos end)
          (unless (string-empty-p pre) (setq preamble (decode-coding-string pre 'utf-8)))))
      (cl-flet ((next-nul () (when-let* ((n (string-search "\0" raw pos)))
                               (prog1 (substring raw pos n) (setq pos (1+ n)))))
                (oid-p (s) (and (stringp s) (memq (length s) '(40 64)) (string-match-p "\\`[0-9a-f]+\\'" s))))
        (while (and (< pos len) (not fallback))
          (while (and (< pos len) (memq (aref raw pos) '(?\n ?\0))) (cl-incf pos))
          (when (< pos len)
            (let ((meta (next-nul)))
              (if (or (null meta) (string-prefix-p "::" meta) (not (string-prefix-p ":" meta)))
                  (setq fallback t)
                (pcase-let ((`(,om ,nm ,os ,ns ,st) (split-string (substring meta 1) " ")))
                  (if (or (not (and om nm st (string-match-p "\\`[0-7]\\{6\\}\\'" om)
                                    (string-match-p "\\`[0-7]\\{6\\}\\'" nm)
                                    (oid-p os) (oid-p ns) (not (string-empty-p st))))
                          (equal st "U"))
                      (setq fallback t)
                    (let* ((pr (next-nul)) (path (and pr (decode-coding-string pr 'utf-8-unix))) (np path))
                      (cond ((null path) (setq fallback t))
                            ((and (memq (aref st 0) '(?R ?C))
                                  (not (when-let* ((r (next-nul))) (setq np (decode-coding-string r 'utf-8-unix)))))
                             (setq fallback t))
                            (t (push (make-omnidiff--git-entry
                                      :status st :old-mode om :new-mode nm :old-sha os :new-sha ns
                                      :path path :new-path np)
                                     entries)))))))))))
      (if fallback 'fallback-serial (cons preamble (nreverse entries))))))

;;; File construction & `cat-file --batch' helpers

(defun omnidiff-g--file-status (path of nf np)
  (let ((st (cond ((string= of "/dev/null") 'added) ((string= nf "/dev/null") 'deleted)
                  ((and (stringp np) (not (string-empty-p np)) (not (string= np path))) 'renamed)
                  (t 'modified))))
    (cons st (if (eq st 'renamed) np path))))

(defun omnidiff-g--make-error-file (path of nf np om nm oo no note &optional pre)
  (pcase-let ((`(,st . ,target) (omnidiff-g--file-status path of nf np)))
    (make-omnidiff-file
     :path path :target-path target :status st :preamble pre
     :old-mode (omnidiff-engine-normalize-mode om) :new-mode (omnidiff-engine-normalize-mode nm)
     :old-oid (omnidiff-engine-normalize-oid oo) :new-oid (omnidiff-engine-normalize-oid no) :note note)))

(defun omnidiff-git-file-from-json (path old-file new-file new-path json-diff
                                         &optional old-mode new-mode old-oid new-oid
                                         before-disk-path after-disk-path
                                         pre-before-src pre-after-src preamble)
  "Construct a full `omnidiff-file' from JSON-DIFF and file metadata."
  (pcase-let* ((`(,st . ,target) (omnidiff-g--file-status path old-file new-file new-path))
               (bin (omnidiff-json-diff-binary-p json-diff)) (pic (omnidiff-json-diff-picture json-diff))
               (ctr (omnidiff-json-diff-container json-diff))
               (rsrc (lambda (pre f side)
                       (unless bin
                         (or (and (stringp pre) pre)
                             (ignore-errors (omnidiff-engine-read-file-decoded
                                             f (and side (omnidiff-json-side-encoding side))))
                             ""))))
               (lcnt (lambda (s)
                       (if (or (null s) (string-empty-p s)) 0
                         (let ((n 0) (p 0))
                           (while (setq p (string-search "\n" s p)) (cl-incf n) (cl-incf p))
                           (if (eq (aref s (1- (length s))) ?\n) n (1+ n))))))
               (bsrc (funcall rsrc pre-before-src old-file (omnidiff-json-diff-before json-diff)))
               (asrc (funcall rsrc pre-after-src new-file (omnidiff-json-diff-after json-diff)))
               (add 0) (rem 0) (upd 0) (mov 0) (ml 0))
    (cond
     (ctr (dolist (m (omnidiff-json-container-members ctr))
            (pcase (omnidiff-json-container-member-status m)
              ('added (cl-incf add)) ('removed (cl-incf rem)) ('changed (cl-incf upd)))))
     ((not bin)
      (let ((s (omnidiff-render-compute-json-file-stats json-diff (funcall lcnt bsrc) (funcall lcnt asrc))))
        (setq add (plist-get s :added) rem (plist-get s :removed) upd (plist-get s :updated)
              mov (plist-get s :moved) ml (plist-get s :max-line)))))
    (make-omnidiff-file
     :path path :target-path target :status st :preamble preamble
     :old-mode (omnidiff-engine-normalize-mode old-mode) :new-mode (omnidiff-engine-normalize-mode new-mode)
     :old-oid (omnidiff-engine-normalize-oid old-oid) :new-oid (omnidiff-engine-normalize-oid new-oid)
     :json-diff json-diff :before-source bsrc :after-source asrc
     :before-disk-path before-disk-path :after-disk-path after-disk-path
     :note (cond ((and bin (null pic) (null ctr)) (format "Binary file %s differs" target))
                 ((and (eq (omnidiff-json-diff-summary json-diff) 'no-changes) (= 0 add rem upd mov))
                  "No changes - files are identical"))
     :added add :removed rem :updated upd :moved mov :max-line ml)))

(defun omnidiff-g--each-cat (cat-buf oids fn)
  (when (and cat-buf (buffer-live-p cat-buf) oids)
    (with-current-buffer cat-buf
      (goto-char (point-min))
      (dolist (oid oids)
        (when (< (point) (point-max))
          (let ((hdr (split-string (buffer-substring-no-properties (point) (line-end-position)) " ")))
            (forward-line 1)
            (unless (equal (nth 1 hdr) "missing")
              (let* ((sz (string-to-number (or (nth 2 hdr) "0")))
                     (s (point)) (e (min (point-max) (+ s sz))))
                (funcall fn oid s e sz) (goto-char (min (point-max) (1+ e)))))))))))

(defun omnidiff--parse-batch-check-sizes (raw)
  "Parse unibyte `git cat-file --batch-check' RAW into an `OID -> SIZE' table."
  (let ((sizes (make-hash-table :test #'equal)) (len (length raw)) (pos 0))
    (while (< pos len)
      (let* ((nl (or (string-search "\n" raw pos) len)) (cols (split-string (substring raw pos nl) " ")))
        (setq pos (1+ nl))
        (when (>= (length cols) 2)
          (puthash (nth 0 cols) (if (equal (nth 1 cols) "missing") 0 (string-to-number (or (nth 2 cols) "0"))) sizes))))
    sizes))

(defun omnidiff--partition-sha-batches (sha-list size-table max-bytes)
  "Partition SHA-LIST into batches within MAX-BYTES, or return `overflow'."
  (if (or (null max-bytes) (<= max-bytes 0))
      (when sha-list (list sha-list))
    (let (batches cur (cb 0) ovf)
      (dolist (sha sha-list)
        (unless ovf
          (let ((sz (or (gethash sha size-table) 0)))
            (cond ((> sz max-bytes) (setq ovf t))
                  ((and cur (> (+ cb sz) max-bytes)) (push (nreverse cur) batches) (setq cur (list sha) cb sz))
                  (t (push sha cur) (cl-incf cb sz))))))
      (if ovf 'overflow (when cur (push (nreverse cur) batches)) (nreverse batches)))))

(defun omnidiff-g--blob-key (sha path)
  (let* ((b (file-name-nondirectory path)) (ext (file-name-extension b t)))
    (cons sha (if (and ext (not (string-empty-p ext))) ext b))))

(defun omnidiff-g--sha-maps (entries)
  "Return `(SHAS TARGETS VISUAL)' tables for raw Git ENTRIES."
  (let ((tgts (make-hash-table :test #'equal)) (skeys (make-hash-table :test #'equal))
        (vis (make-hash-table :test #'equal)) (seen (make-hash-table :test #'equal)) shas)
    (dolist (e entries)
      (pcase-let* (((cl-struct omnidiff--git-entry old-sha old-mode path new-sha new-mode new-path) e)
                   (v (or (omnidiff-image-path-looks-visual-p path) (omnidiff-image-path-looks-visual-p new-path))))
        (dolist (sd (list (list old-sha old-mode path) (list new-sha new-mode new-path)))
          (pcase-let ((`(,s ,m ,pt) sd))
            (when (and (not (omnidiff--zero-oid-p s)) (not (equal m "160000")))
              (unless (gethash s seen) (puthash s t seen) (push s shas))
              (let ((k (omnidiff-g--blob-key s pt)))
                (unless (gethash k skeys)
                  (puthash k t skeys) (puthash s (cons (cons k pt) (gethash s tgts)) tgts)))
              (when v (puthash s t vis)))))))
    (list (nreverse shas) tgts vis)))

;;; Serial fallback blob reading & JSON parser

(defun omnidiff--batch-read-git-blobs (oids repo-dir &optional skipped-out)
  "Batch-read Git blob OIDS in REPO-DIR into `OID -> UNIBYTE' table."
  (let ((tbl (make-hash-table :test #'equal :size (max 16 (length oids)))))
    (when (and oids repo-dir (file-directory-p repo-dir))
      (let ((default-directory repo-dir) (coding-system-for-read 'no-conversion)
            (coding-system-for-write 'no-conversion) (max-b omnidiff-max-parallel-blob-bytes) (allowed oids))
        (cl-flet ((cat (flag lst fn)
                    (with-temp-buffer
                      (set-buffer-multibyte nil)
                      (when (zerop (call-process-region (concat (string-join lst "\n") "\n")
                                                        nil "git" nil '(t nil) nil "cat-file" flag))
                        (funcall fn) t))))
          (when (and (integerp max-b) (> max-b 0))
            (unless (cat "--batch-check" oids
                         (lambda ()
                           (let ((szs (omnidiff--parse-batch-check-sizes (buffer-string))) kept)
                             (dolist (o oids)
                               (let ((sz (gethash o szs)))
                                 (if (and (integerp sz) (> sz max-b))
                                     (when (hash-table-p skipped-out) (puthash o t skipped-out))
                                   (push o kept))))
                             (setq allowed (nreverse kept)))))
              (setq allowed nil)))
          (when allowed
            (cat "--batch" allowed
                 (lambda () (omnidiff-g--each-cat (current-buffer) allowed
                                                  (lambda (o s e _sz)
                                                    (puthash o (buffer-substring-no-properties s e) tbl)))))))))
    tbl))

(defun omnidiff--read-serial-side-source (oid mode rel-path raw-file encoding
                                              repo-dir blob-cache &optional skipped-oids)
  "Resolve decoded text source for one side of a serial JSON diff entry."
  (let ((noid (omnidiff-engine-normalize-oid oid)) (max-b omnidiff-max-parallel-blob-bytes))
    (cond
     ((or (null raw-file) (string= raw-file "/dev/null")) "")
     ((equal mode "160000") (format "Subproject commit %s\n" (or noid oid "")))
     ((and noid (hash-table-p skipped-oids) (gethash noid skipped-oids)) 'too-large)
     ((when-let* ((raw (and noid (gethash noid blob-cache)))) (omnidiff-engine-decode-bytes raw encoding)))
     ((and repo-dir rel-path (not (string-empty-p rel-path)))
      (let ((full (omnidiff-engine-expand-repo-path rel-path repo-dir)))
        (cond ((file-symlink-p full))
              ((file-regular-p full)
               (let ((sz (file-attribute-size (file-attributes full))))
                 (if (and (integerp max-b) (> max-b 0) (integerp sz) (> sz max-b)) 'too-large
                   (or (ignore-errors (omnidiff-engine-read-file-decoded full encoding)) ""))))
              (noid (format "Subproject commit %s\n" noid)) (t ""))))
     (t ""))))

(defun omnidiff--parse-serial-json-output (raw repo-dir)
  "Parse serial `GIT_EXTERNAL_DIFF' JSON output RAW in REPO-DIR."
  (let* ((sent omnidiff-git-file-sentinel) (slen (length sent))
         (ms omnidiff-git-mode-sentinel) (os omnidiff-git-oid-sentinel)
         (es omnidiff-git-end-sentinel) (elen (length es)) (first (string-search sent raw)))
    (if (null first)
        (make-omnidiff-diff :preamble raw :files nil)
      (let ((pre (substring raw 0 first)) (pos first) (len (length raw))
            ppre recs need (seen (make-hash-table :test #'equal)))
        (while pos
          (let ((cur (+ pos slen)))
            (cl-flet ((rnuls (n) (cl-loop repeat n for z = (string-search "\x00" raw cur)
                                          collect (prog1 (substring raw cur (or z len))
                                                    (setq cur (if z (1+ z) len))))))
              (cl-flet ((ropt (m) (let ((ml (length m)))
                                    (when (and (<= (+ cur ml) len) (string= (substring raw cur (+ cur ml)) m))
                                      (cl-incf cur ml) (rnuls 2)))))
                (pcase-let* ((`(,path ,of ,nf ,np) (rnuls 4)) (`(,om ,nm) (ropt ms)) (`(,oo ,no) (ropt os))
                             (nxt (string-search sent raw cur)) (em (string-search es raw cur))
                             (he (and em (or (null nxt) (< em nxt))))
                             (body (substring raw cur (if he em (or nxt len))))
                             (ae (when he (substring raw (+ em elen) (or nxt len))))
                             (rpre ppre) (jd nil) (err nil))
                  (setq ppre (when (and ae (not (string-blank-p ae))) (string-trim-left ae "[\n\r]+")))
                  (condition-case e (setq jd (omnidiff-engine-parse-json body))
                    (error (setq err (format "omnidiff parse error: %s" (error-message-string e)))))
                  (when (and jd (not (omnidiff-json-diff-binary-p jd)))
                    (dolist (pr (list (cons oo om) (cons no nm)))
                      (when-let* ((oid (omnidiff-engine-normalize-oid (car pr))))
                        (when (and (not (equal (cdr pr) "160000")) (not (gethash oid seen)))
                          (puthash oid t seen) (push oid need)))))
                  (push (list path of nf np om nm oo no jd err rpre) recs) (setq pos nxt))))))
        (let* ((skip (make-hash-table :test #'equal))
               (blobs (omnidiff--batch-read-git-blobs (nreverse need) repo-dir skip)) files)
          (dolist (r (nreverse recs))
            (pcase-let ((`(,path ,of ,nf ,np ,om ,nm ,oo ,no ,jd ,err ,rpre) r))
              (if (null jd)
                  (push (omnidiff-g--make-error-file path of nf np om nm oo no err rpre) files)
                (let* ((bin (omnidiff-json-diff-binary-p jd)) (tgt (cdr (omnidiff-g--file-status path of nf np)))
                       (br (unless bin (omnidiff--read-serial-side-source
                                        oo om path of (when-let* ((s (omnidiff-json-diff-before jd)))
                                                        (omnidiff-json-side-encoding s))
                                        repo-dir blobs skip)))
                       (ar (unless bin (omnidiff--read-serial-side-source
                                        no nm tgt nf (when-let* ((s (omnidiff-json-diff-after jd)))
                                                       (omnidiff-json-side-encoding s))
                                        repo-dir blobs skip)))
                       (big (or (eq br 'too-large) (eq ar 'too-large)))
                       (f (omnidiff-git-file-from-json path of nf np jd om nm oo no nil nil
                                                       (if big "" br) (if big "" ar) rpre)))
                  (when big
                    (let ((st (omnidiff-render-compute-json-file-stats jd)))
                      (setf (omnidiff-file-too-large-p f) t
                            (omnidiff-file-added f) (plist-get st :added) (omnidiff-file-removed f) (plist-get st :removed)
                            (omnidiff-file-updated f) (plist-get st :updated) (omnidiff-file-moved f) (plist-get st :moved)
                            (omnidiff-file-max-line f) (plist-get st :max-line)
                            (omnidiff-file-note f)
                            (format "File exceeds blob size limit (%s); use M-x omnidiff-open-in-tui"
                                    (omnidiff-engine-format-bytes omnidiff-max-parallel-blob-bytes)))))
                  (push f files)))))
          (when (and ppre (not (string-blank-p ppre)))
            (push (make-omnidiff-file :path "" :target-path "" :status 'modified
                                      :preamble ppre :note "No file changes in commit") files))
          (make-omnidiff-diff :preamble pre :files (nreverse files)))))))

;;; Parallel blob materialization & work preparation

(defun omnidiff--materialize-cat-batch (cat-buf batch-shas sha-targets visual-shas
                                                ensure-tmpdir image-blobs blob-files
                                                seeded-cell visual-limit)
  "Extract blobs in BATCH-SHAS from CAT-BUF onto disk in BLOB-FILES."
  (let ((file-name-handler-alist nil) (write-region-inhibit-fsync t) (coding-system-for-write 'no-conversion))
    (omnidiff-g--each-cat
     cat-buf batch-shas
     (lambda (sha s e _sz)
       (let ((len (- e s)))
         (when (and (gethash sha visual-shas) (hash-table-p image-blobs) (not (omnidiff--zero-oid-p sha))
                    (< (car seeded-cell) visual-limit) (not (gethash sha image-blobs)) (> len 0)
                    (or (<= omnidiff-image-max-bytes 0) (<= len omnidiff-image-max-bytes)))
           (let ((raw (buffer-substring-no-properties s e)))
             (unless (omnidiff-image-lfs-pointer-p raw)
               (puthash sha raw image-blobs) (setcar seeded-cell (1+ (car seeded-cell)))))))
       (dolist (kp (gethash sha sha-targets))
         (unless (gethash (car kp) blob-files)
           (let ((dest (omnidiff-git-blob-dest sha (cdr kp) (funcall ensure-tmpdir))))
             (write-region s e dest nil 'silent) (puthash (car kp) dest blob-files))))))))

(cl-defun omnidiff--prepare-parallel-work (cat-buf sha-list entries ensure-tmpdir dir
                                                   &optional image-blobs pre-blob-files)
  "Build `(RESULTS . JOBS)' for Git raw ENTRIES, materializing blobs as needed."
  (let ((bfiles (or pre-blob-files (make-hash-table :test #'equal :size (max 16 (length sha-list)))))
        (sfiles (make-hash-table :test #'equal)) (results (make-vector (length entries) nil)) jobs (idx 0))
    (when cat-buf
      (pcase-let ((`(,_ ,tgts ,vis) (omnidiff-g--sha-maps entries)))
        (omnidiff--materialize-cat-batch
         cat-buf sha-list tgts vis ensure-tmpdir image-blobs bfiles (list 0)
         (if (> omnidiff-image-auto-load-limit 0) (* 2 omnidiff-image-auto-load-limit) most-positive-fixnum))))
    (cl-flet ((sfile (sha)
                (or (gethash sha sfiles)
                    (puthash sha (omnidiff-git-write-small-temp
                                  (expand-file-name (concat "sub-" sha) (funcall ensure-tmpdir))
                                  (concat "Subproject commit " sha "\n")) sfiles))))
      (dolist (e entries)
        (pcase-let* (((cl-struct omnidiff--git-entry status old-mode new-mode old-sha new-sha path new-path) e)
                     (of (cond ((omnidiff--zero-oid-p old-sha) "/dev/null")
                               ((equal old-mode "160000") (sfile old-sha))
                               (t (or (gethash (omnidiff-g--blob-key old-sha path) bfiles) "/dev/null"))))
                     (nf (cond ((string-prefix-p "D" status) "/dev/null")
                               ((equal new-mode "160000") (sfile new-sha))
                               ((and (not (omnidiff--zero-oid-p new-sha))
                                     (gethash (omnidiff-g--blob-key new-sha new-path) bfiles)))
                               (t (let ((full (omnidiff-engine-expand-repo-path new-path dir)))
                                    (cond ((equal new-mode "120000")
                                           (omnidiff-git-write-small-temp
                                            (expand-file-name (format "sym-%d" idx) (funcall ensure-tmpdir))
                                            (encode-coding-string (or (file-symlink-p full) "") 'utf-8)))
                                          ((file-exists-p full) full) (t "/dev/null"))))))
                     (on (string= of "/dev/null")) (nn (string= nf "/dev/null"))
                     (base (list path of (if on "." old-sha) (if on "." old-mode)
                                 nf (if nn "." new-sha) (if nn "." new-mode)))
                     (args (if (and (> (length status) 0) (memq (aref status 0) '(?R ?C)))
                               (append base (list new-path (substring status 1))) base)))
          (push (list idx path of nf new-path args old-mode new-mode old-sha new-sha) jobs)
          (cl-incf idx))))
    (cons results (nreverse jobs))))

;;; Async pipeline stages

(defun omnidiff-g--current-p (req)
  (let ((buf (omnidiff-g--r req buffer)))
    (and (not (omnidiff-g--r req cancelled)) (buffer-live-p buf)
         (eq req (buffer-local-value 'omnidiff--active-request buf))
         (eql (omnidiff-g--r req id) (buffer-local-value 'omnidiff--request-id buf)))))

(defun omnidiff-g--tmpdir (req)
  (or (omnidiff-g--r req tmpdir) (setf (omnidiff-g--r req tmpdir) (make-temp-file "omnidiff-blobs-" t))))

(defun omnidiff-git--fail-request (req msg)
  "Abort REQ if still current, release resources, and report MSG."
  (when (omnidiff-g--current-p req)
    (omnidiff-g--rset req failed-event nil)
    (omnidiff--cleanup-request-resources req)
    (with-current-buffer (omnidiff-g--r req buffer) (setq omnidiff--active-request nil))
    (message "%s" msg)))

(defun omnidiff-g--report-failure (req)
  (when (and (omnidiff-g--current-p req) (omnidiff-g--r req failed-event) (omnidiff-g--r req stderr-done))
    (let ((diag (string-trim (apply #'concat (nreverse (omnidiff-g--r req err-chunks))))))
      (omnidiff-git--fail-request
       req (format "Omnidiff failed (%s)%s" (omnidiff-g--r req failed-event)
                   (if (string-empty-p diag) "" (concat ": " diag)))))))

(defun omnidiff-g--commit (req raw-or-diff)
  (omnidiff--cleanup-request-resources req)
  (when (omnidiff-g--current-p req)
    (let* ((buf (omnidiff-g--r req buffer)) (dir (omnidiff-g--r req repo-dir)) (cmd (omnidiff-g--r req command))
           (diff (if (omnidiff-diff-p raw-or-diff) raw-or-diff (omnidiff--parse-serial-json-output raw-or-diff dir)))
           (pres (omnidiff-g--r req preserve-state)) (seeded (omnidiff-g--r req image-blobs)) loc)
      (omnidiff-g--rset req image-blobs nil)
      (with-current-buffer buf
        (when pres
          (setq loc (mapcar (lambda (p) (get-text-property (point) p))
                            '(omnidiff-file omnidiff-old-line omnidiff-new-line omnidiff-side omnidiff-line))))
        (when (featurep 'omnidiff-image)
          (omnidiff-image-cleanup pres)
          (when pres (omnidiff-image-prune-states (omnidiff-diff-files diff))))
        (when (and seeded (> (hash-table-count seeded) 0))
          (require 'omnidiff-image)
          (omnidiff-image-seed-blobs seeded))
        (unless (or pres (and (equal dir omnidiff--repo-dir) (equal cmd omnidiff--command)))
          (setq omnidiff--reviewed-files nil))
        (setq omnidiff--active-request nil default-directory dir omnidiff--command cmd omnidiff--repo-dir dir
              omnidiff--label (omnidiff-g--r req label) omnidiff--preset (omnidiff-g--r req preset)
              omnidiff--whole-updates (omnidiff-g--r req whole-updates)
              omnidiff--paint-reindent-moves (omnidiff-g--r req paint-reindent-moves)
              omnidiff--navigation (omnidiff-g--r req navigation)
              omnidiff--diff diff))
      (omnidiff-finalize-git-render
       buf diff loc (omnidiff-g--r req auto-open)
       (omnidiff-g--r req on-ready) (omnidiff-g--r req last-msg)))))

(defun omnidiff-git--spawn-command (req cmd serial-p on-success)
  "Spawn Git CMD for REQ and invoke ON-SUCCESS with stdout on exit 0."
  (let* ((buf (omnidiff-g--r req buffer)) (default-directory (omnidiff-g--r req repo-dir))
         (wrap (when serial-p (omnidiff--build-ext-diff-wrapper (omnidiff-g--r req bin)
                                                                (omnidiff-g--r req worker-flags) t)))
         (process-environment (if wrap (cons (concat "GIT_EXTERNAL_DIFF=" wrap) process-environment)
                                process-environment))
         raw-c serr-c sproc proc ok)
    (omnidiff-g--rset req failed-event nil stderr-done nil err-chunks nil)
    (unwind-protect
        (progn
          (setq sproc (make-pipe-process
                       :name (concat (buffer-name buf) " stderr") :buffer nil :noquery t
                       :filter (lambda (p c) (when (and (not (omnidiff-g--r req cancelled))
                                                        (eq p (omnidiff-g--r req stderr-proc)))
                                               (push c serr-c)))
                       :sentinel (lambda (p _ev) (when (and (memq (process-status p) '(closed exit signal))
                                                            (eq p (omnidiff-g--r req stderr-proc)))
                                                   (omnidiff-g--rset req stderr-done t err-chunks serr-c)
                                                   (omnidiff-g--report-failure req))))
                proc (make-process
                      :name (buffer-name buf) :buffer nil :command cmd :connection-type 'pipe
                      :coding (if serial-p 'utf-8-unix 'binary) :stderr sproc :noquery t
                      :filter (lambda (_p c) (unless (omnidiff-g--r req cancelled) (push c raw-c)))
                      :sentinel
                      (lambda (p ev)
                        (when (memq (process-status p) '(exit signal))
                          (cond
                           ((not (and (omnidiff-g--current-p req) (eq p (omnidiff-g--r req proc))))
                            (when (process-live-p sproc) (delete-process sproc)) (omnidiff--cleanup-request-resources req))
                           ((and (eq (process-status p) 'exit) (zerop (process-exit-status p)))
                            (when (eq sproc (omnidiff-g--r req stderr-proc)) (omnidiff-g--rset req stderr-proc nil))
                            (when (process-live-p sproc) (delete-process sproc))
                            (condition-case err (funcall on-success (apply #'concat (nreverse raw-c)))
                              (error (omnidiff-git--fail-request req (format "Omnidiff failed: %s" (error-message-string err))))))
                           (t (omnidiff-g--rset req failed-event (string-trim ev) err-chunks serr-c)
                              (omnidiff-g--report-failure req)))))))
          (omnidiff-g--rset req proc proc stderr-proc sproc)
          (with-current-buffer buf (setq omnidiff--active-request req)) (setq ok t))
      (unless ok
        (omnidiff-g--rset req cancelled t)
        (dolist (p (list proc sproc)) (when (and p (process-live-p p)) (delete-process p)))
        (when (and (buffer-live-p buf) (eq req (buffer-local-value 'omnidiff--active-request buf)))
          (with-current-buffer buf (setq omnidiff--active-request nil)))
        (omnidiff--cleanup-request-resources req)))
    proc))

(defun omnidiff-g--spawn-worker (req name cmd coding filter on-exit err-ctx &optional stdin-lines)
  (let ((default-directory (omnidiff-g--r req repo-dir)) proc)
    (condition-case err
        (progn
          (setq proc (make-process
                      :name name :buffer nil :command cmd :connection-type 'pipe :coding coding :noquery t
                      :filter filter
                      :sentinel (lambda (p ev)
                                  (when (memq (process-status p) '(exit signal))
                                    (omnidiff-g--rset req workers (delq p (omnidiff-g--r req workers)))
                                    (funcall on-exit p ev)))))
          (push proc (omnidiff-g--r req workers))
          (when (and stdin-lines (process-live-p proc) (not (omnidiff-g--r req cat-overflow)))
            (process-send-string proc (concat (string-join stdin-lines "\n") "\n")))
          (when (and stdin-lines (process-live-p proc) (not (omnidiff-g--r req cat-overflow)))
            (process-send-eof proc))
          proc)
      (error (unless (omnidiff-g--r req cat-overflow)
               (when (and proc (process-live-p proc)) (delete-process proc))
               (omnidiff-git--fail-request req (format "Omnidiff failed to start %s: %s"
                                                       err-ctx (error-message-string err))))
             nil))))

(defun omnidiff-g--pump (req)
  (let ((max-w (max 1 omnidiff-max-parallel)) (bin (omnidiff-g--r req bin)) (flags (omnidiff-g--r req worker-flags)))
    (while (and (omnidiff-g--current-p req) (< (omnidiff-g--r req active) max-w) (omnidiff-g--r req queue))
      (let* ((job (pop (omnidiff-g--r req queue))) chunks)
        (when (omnidiff-g--spawn-worker
               req (format "omnidiff-%d" (nth 0 job)) (cons bin (append flags (cons "--" (nth 5 job))))
               'utf-8-unix (lambda (_p c) (unless (omnidiff-g--r req cancelled) (push c chunks)))
               (lambda (p ev)
                 (if (not (omnidiff-g--current-p req)) (omnidiff--cleanup-request-resources req)
                   (pcase-let* ((`(,ji ,jp ,jfa ,jfb ,jnew _ ,jom ,jnm ,jos ,jns) job) (res (omnidiff-g--r req results)))
                     (let ((gc-cons-threshold most-positive-fixnum) (gc-cons-percentage 0.8))
                       (aset res ji
                             (if (and (eq (process-status p) 'exit) (zerop (process-exit-status p)))
                                 (condition-case e
                                     (omnidiff-git-file-from-json
                                      jp jfa jfb jnew (omnidiff-engine-parse-json (apply #'concat (nreverse chunks)))
                                      jom jnm jos jns)
                                   (error (omnidiff-g--make-error-file
                                           jp jfa jfb jnew jom jnm jos jns
                                           (format "omnidiff parse error: %s" (error-message-string e)))))
                               (omnidiff-g--make-error-file
                                jp jfa jfb jnew jom jnm jos jns (format "omnidiff failed (%s)" (string-trim ev))))))
                     (cl-decf (omnidiff-g--r req active))
                     (cl-incf (omnidiff-g--r req done-jobs)) (cl-incf (omnidiff-g--r req done-files))
                     (if (= (omnidiff-g--r req done-jobs) (omnidiff-g--r req total-jobs))
                         (condition-case e
                             (omnidiff-g--commit req (make-omnidiff-diff :preamble (omnidiff-g--r req preamble)
                                                                         :files (append res nil)))
                           (error (omnidiff-git--fail-request req (format "Omnidiff render failed: %s"
                                                                          (error-message-string e)))))
                       (let ((now (float-time)) (tot (omnidiff-g--r req total-files)))
                         (when (and (>= tot 16) (>= (- now (omnidiff-g--r req last-progress-time)) 0.35))
                           (omnidiff-g--rset req last-progress-time now)
                           (let ((message-log-max nil)
                                 (m (format "Running omnidiff (%s): %d/%d..."
                                            (omnidiff-g--r req label) (omnidiff-g--r req done-files) tot)))
                             (omnidiff-g--rset req last-msg m) (message "%s" m))))
                       (omnidiff-g--pump req)))))
               "worker")
          (cl-incf (omnidiff-g--r req active)))))))

(defun omnidiff-git--launch-workers (req preamble results jobs)
  "Begin parallel worker execution for REQ over RESULTS and JOBS."
  (if (not (omnidiff-g--current-p req))
      (omnidiff--cleanup-request-resources req)
    (if (null jobs)
        (omnidiff-g--commit req (make-omnidiff-diff :preamble preamble :files (append results nil)))
      (let ((tf (length results)) (tj (length jobs)))
        (omnidiff-g--rset req preamble preamble results results queue jobs active 0 done-jobs 0
                          total-jobs tj done-files (- tf tj) total-files tf last-progress-time (float-time))
        (omnidiff-g--pump req)))))

(defun omnidiff-git--run-cat-batch (req batch wire-cap on-done)
  "Run `git cat-file --batch' for REQ on BATCH bounded by WIRE-CAP."
  (let ((cbuf (generate-new-buffer " *omnidiff-cat-file*")) (cbytes 0))
    (omnidiff-g--rset req cat-overflow nil)
    (with-current-buffer cbuf (set-buffer-multibyte nil))
    (unless (omnidiff-g--spawn-worker
             req "omnidiff cat-file" '("git" "cat-file" "--batch") 'binary
             (lambda (p c)
               (unless (or (omnidiff-g--r req cancelled) (omnidiff-g--r req cat-overflow))
                 (cl-incf cbytes (length c))
                 (if (and wire-cap (> wire-cap 0) (> cbytes wire-cap))
                     (progn (omnidiff-g--rset req cat-overflow t) (when (process-live-p p) (delete-process p)))
                   (when (buffer-live-p cbuf) (with-current-buffer cbuf (goto-char (point-max)) (insert c))))))
             (lambda (p _ev)
               (unwind-protect
                   (when (omnidiff-g--current-p req)
                     (condition-case e
                         (cond ((omnidiff-g--r req cat-overflow)
                                (when (buffer-live-p cbuf) (kill-buffer cbuf))
                                (omnidiff-git--spawn-command req (omnidiff-g--r req command) t
                                                             (lambda (r) (omnidiff-g--commit req r))))
                               ((and (eq (process-status p) 'exit) (zerop (process-exit-status p)))
                                (funcall on-done cbuf))
                               (t (omnidiff-git--fail-request
                                   req (format "Omnidiff failed (git cat-file exited with status %s)"
                                               (process-exit-status p)))))
                       (error (omnidiff-git--fail-request req (format "Omnidiff failed: %s" (error-message-string e))))))
                 (when (buffer-live-p cbuf) (kill-buffer cbuf))))
             "git cat-file" batch)
      (when (and (not (omnidiff-g--r req cat-overflow)) (buffer-live-p cbuf)) (kill-buffer cbuf)))))

(defun omnidiff-g--step-batches (req budget)
  (if-let* ((b (pop (omnidiff-g--r req cat-rem-batches))))
      (omnidiff-git--run-cat-batch
       req b (when (> budget 0) (+ budget (* 128 (length b))))
       (lambda (cb)
         (omnidiff--materialize-cat-batch
          cb b (omnidiff-g--r req cat-sha-targets) (omnidiff-g--r req cat-visual-shas)
          (lambda () (omnidiff-g--tmpdir req)) (omnidiff-g--r req image-blobs)
          (omnidiff-g--r req cat-blob-files) (omnidiff-g--r req cat-seeded-cell)
          (omnidiff-g--r req cat-visual-limit))
         (omnidiff-g--step-batches req budget)))
    (pcase-let ((`(,res . ,jobs)
                 (omnidiff--prepare-parallel-work
                  nil nil (omnidiff-g--r req cat-entries) (lambda () (omnidiff-g--tmpdir req))
                  (omnidiff-g--r req repo-dir) (omnidiff-g--r req image-blobs)
                  (omnidiff-g--r req cat-blob-files))))
      (omnidiff-git--launch-workers req (omnidiff-g--r req preamble) res jobs))))

(defun omnidiff-g--start-parallel (req raw-meta)
  (let ((parsed (omnidiff--parse-raw-git-entries raw-meta (omnidiff-g--r req par-kind))))
    (cond
     ((eq parsed 'fallback-serial)
      (omnidiff-git--spawn-command req (omnidiff-g--r req command) t (lambda (r) (omnidiff-g--commit req r))))
     ((null (cdr parsed))
      (omnidiff-g--commit req (make-omnidiff-diff :preamble (car parsed) :files nil)))
     (t
      (pcase-let* ((pre (car parsed)) (entries (cdr parsed)) (dir (omnidiff-g--r req repo-dir))
                   (budget omnidiff-max-parallel-blob-bytes)
                   (`(,shas ,tgts ,vis) (omnidiff-g--sha-maps entries))
                   (wt-big (and (integerp budget) (> budget 0) dir
                                (cl-some (lambda (e)
                                           (pcase-let (((cl-struct omnidiff--git-entry status new-mode new-sha new-path) e))
                                             (when (and (omnidiff--zero-oid-p new-sha) (not (string-prefix-p "D" status))
                                                        (not (member new-mode '("160000" "120000")))
                                                        (stringp new-path) (not (string-empty-p new-path)))
                                               (let ((full (omnidiff-engine-expand-repo-path new-path dir)))
                                                 (when (and (not (file-symlink-p full)) (file-regular-p full))
                                                   (let ((sz (file-attribute-size (file-attributes full))))
                                                     (and (integerp sz) (> sz budget))))))))
                                         entries))))
        (cl-flet ((run-batches (bs)
                    (unless (omnidiff-g--r req image-blobs)
                      (omnidiff-g--rset req image-blobs (make-hash-table :test #'equal)))
                    (omnidiff-g--rset
                     req cat-entries entries cat-rem-batches bs cat-sha-targets tgts cat-visual-shas vis
                     cat-blob-files (make-hash-table :test #'equal :size (max 16 (length shas)))
                     cat-seeded-cell (list 0)
                     cat-visual-limit (if (> omnidiff-image-auto-load-limit 0)
                                          (* 2 omnidiff-image-auto-load-limit) most-positive-fixnum))
                    (omnidiff-g--step-batches req (or budget 0))))
          (omnidiff-g--rset req preamble pre)
          (cond
           (wt-big (omnidiff-git--spawn-command req (omnidiff-g--r req command) t (lambda (r) (omnidiff-g--commit req r))))
           ((null shas)
            (pcase-let ((`(,res . ,jobs) (omnidiff--prepare-parallel-work
                                          nil nil entries (lambda () (omnidiff-g--tmpdir req)) dir)))
              (omnidiff-git--launch-workers req pre res jobs)))
           ((or (not (integerp budget)) (<= budget 0)) (run-batches (list shas)))
           (t
            (let (chunks)
              (omnidiff-g--spawn-worker
               req "omnidiff cat-file check" '("git" "cat-file" "--batch-check") 'binary
               (lambda (_p c) (unless (omnidiff-g--r req cancelled) (push c chunks)))
               (lambda (p _ev)
                 (when (omnidiff-g--current-p req)
                   (condition-case e
                       (if (and (eq (process-status p) 'exit) (zerop (process-exit-status p)))
                           (let ((bs (omnidiff--partition-sha-batches
                                      shas (omnidiff--parse-batch-check-sizes (apply #'concat (nreverse chunks)))
                                      budget)))
                             (if (eq bs 'overflow)
                                 (omnidiff-git--spawn-command req (omnidiff-g--r req command) t
                                                              (lambda (r) (omnidiff-g--commit req r)))
                               (run-batches bs)))
                         (omnidiff-git--fail-request
                          req (format "Omnidiff failed (git cat-file --batch-check exited with status %s)"
                                      (process-exit-status p))))
                     (error (omnidiff-git--fail-request req (format "Omnidiff failed: %s" (error-message-string e)))))))
               "git cat-file --batch-check" shas))))))))))

(defun omnidiff-g--untracked (request raw)
  "Compare the NUL-delimited untracked files in RAW against /dev/null.
Use the same bounded worker pool as an ordinary Git request."
  (let* ((dir (omnidiff-g--r request repo-dir))
         (entries
          (cl-loop for name in (split-string raw "\0" t)
                   for path = (decode-coding-string name 'utf-8-unix)
                   for full = (omnidiff-engine-expand-repo-path path dir)
                   when (or (file-symlink-p full) (file-regular-p full))
                   collect (make-omnidiff--git-entry
                            :status "A" :path path :new-path path :new-sha (make-string 40 ?0)
                            :new-mode (if (file-symlink-p full) "120000" "100644")))))
    (pcase-let ((`(,results . ,jobs)
                 (omnidiff--prepare-parallel-work
                  nil nil entries (lambda () (omnidiff-g--tmpdir request)) dir)))
      (omnidiff-git--launch-workers request nil results jobs))))

;;; Public async runner entrypoint

(cl-defun omnidiff-run (buffer command &optional label repo-dir preset
                               &key status-message preserve-state-p auto-open on-ready navigation
                               (whole-updates omnidiff-whole-updates)
                               (paint-reindent-moves omnidiff-paint-reindent-moves))
  "Run Git COMMAND with OmniDiff in BUFFER.
ON-READY may consume the resulting BUFFER and diff before presentation.
NAVIGATION supplies file-specific callbacks when opening Dual."
  (let* ((bin (or (executable-find omnidiff-executable)
                  (user-error "Cannot find %s in exec-path" omnidiff-executable)))
         (dir (or repo-dir (locate-dominating-file default-directory ".git") default-directory))
         (default-directory dir) (apreset (or preset omnidiff-default-preset))
         (awhole (and whole-updates t)) (areind (and paint-reindent-moves t))
         (alabel (or label "diff")) (flags (omnidiff-engine-build-args apreset awhole areind))
         (par (omnidiff--git-parallel-spec command))
         (smsg (or status-message (format "Running omnidiff (%s)..." alabel))) req)
    (with-current-buffer buffer
      (unless (derived-mode-p 'omnidiff-mode) (omnidiff-mode))
      (omnidiff-git-cancel-request)
      (setq req (make-omnidiff--request
                 :id (cl-incf omnidiff--request-id) :buffer buffer :bin bin :worker-flags flags
                 :command command :par-kind (car par) :label alabel :repo-dir dir
                 :preset apreset :whole-updates awhole :paint-reindent-moves areind
                 :auto-open auto-open :on-ready on-ready :navigation navigation
                 :last-msg smsg :preserve-state (and preserve-state-p t))))
    (prog1 (cond
            ((and (equal (car command) "git") (equal (nth 2 command) "ls-files"))
             (omnidiff-git--spawn-command req command nil (lambda (raw) (omnidiff-g--untracked req raw))))
            (par (omnidiff-git--spawn-command req (cdr par) nil (lambda (m) (omnidiff-g--start-parallel req m))))
            (t (omnidiff-git--spawn-command req command t (lambda (r) (omnidiff-g--commit req r)))))
      (message "%s" smsg))))

(provide 'omnidiff-git)
;;; omnidiff-git.el ends here
