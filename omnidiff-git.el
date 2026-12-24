;;; omnidiff-git.el --- Async Git diff pipeline for omnidiff -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz | GPL-3.0-or-later | https://github.com/oatiz/omnidiff.el

;;; Commentary:
;; Layer 2 asynchronous Git diff pipeline: raw entry parsing, pooled cat-file
;; pipes, bounded parallel worker scheduling, and serial fallback.  UI
;; presentation is delegated through hooks registered by higher layers.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'omnidiff-theme)
(require 'omnidiff-engine)
(require 'omnidiff-media)

(defconst omnidiff-git-file-sentinel "\x1cOMNIDIFF-FILE\x00")
(defconst omnidiff-git-mode-sentinel "\x1cOMNIDIFF-MODE\x00")
(defconst omnidiff-git-oid-sentinel "\x1cOMNIDIFF-OID\x00")
(defconst omnidiff-git-end-sentinel "\x1cOMNIDIFF-END\x00")

(defvar omnidiff-git-ensure-mode-function nil
  "Zero-arg function activating `omnidiff-mode' in the current buffer.")

(defvar omnidiff-git-prepare-images-function nil
  "Function `(DIFF PRESERVE-P SEEDED-BLOBS)' preparing image state before render.")

(defvar omnidiff-git-finalize-render-function nil
  "Function `(BUFFER DIFF SAVED-LOC AUTO-OPEN ON-READY FINAL-MSG)' rendering DIFF.")

(defvar omnidiff-git-collect-headers-function nil
  "Function `(TOTAL-FILES)' returning a vector of file-body overlays.")

(defvar omnidiff-git-replace-card-function nil
  "Function `(BODY-OV FILE INDEX TOTAL REVIEWS IMAGE-BLOBS IMAGE-INIT-P)'.
Replaces one rendered file card and returns the updated image-init flag.")

(defcustom omnidiff-single-file-entry 'auto
  "Entry view strategy for `omnidiff-diff' and `omnidiff-show'."
  :type '(choice (const auto) (const overview))
  :group 'omnidiff)

(defcustom omnidiff-after-diff-hook nil
  "Hook run in Overview after `omnidiff-run' renders."
  :type 'hook
  :group 'omnidiff)

(defcustom omnidiff-max-parallel (min 12 (max 4 (num-processors)))
  "Max concurrent `omnidiff' workers (1 = serial)."
  :type 'natnum
  :group 'omnidiff)

(defcustom omnidiff-max-parallel-blob-bytes (* 32 1024 1024)
  "Max blob bytes buffered per `cat-file --batch'."
  :type 'natnum
  :group 'omnidiff)

(cl-defstruct (omnidiff-git--options (:copier nil))
  "Immutable per-request options and callbacks."
  whole-updates
  paint-reindent-moves
  auto-open
  on-ready
  navigation
  preserve-state
  last-msg
  (parallelism (max 1 omnidiff-max-parallel))
  (budget omnidiff-max-parallel-blob-bytes))

(cl-defstruct (omnidiff-git--wave (:copier nil))
  "Parallel wave scheduling, blob cache, and incremental preview state."
  preamble
  results
  queue
  (active 0)
  pending
  background
  headers
  reviews
  (done-files 0)
  (total-files 0)
  (last-progress-time 0.0)
  sizes
  raw
  cache-context
  bg-timer
  image-blobs
  image-init
  (seeded 0)
  (image-bytes 0))

(cl-defstruct (omnidiff--request (:copier nil))
  "In-flight asynchronous Git diff request."
  (id 0)
  buffer
  proc
  stderr-proc
  workers
  tmpdir
  bin
  worker-flags
  command
  par-kind
  (label "diff")
  repo-dir
  (preset 'minimal)
  failed-event
  err-chunks
  stderr-done
  cancelled
  cat-overflow
  (opts (make-omnidiff-git--options))
  (wave (make-omnidiff-git--wave)))

(cl-defstruct (omnidiff--git-entry (:copier nil))
  "Parsed entry from `git --raw --no-abbrev -z' or untracked listing."
  (status "")
  (old-mode "")
  (new-mode "")
  (old-sha "")
  (new-sha "")
  (path "")
  (new-path "")
  index
  key
  worktree
  attributes)

(cl-defstruct (omnidiff-git--pipes (:copier nil))
  "Pooled persistent `git cat-file' processes for one repository."
  key
  check
  batch
  timer)

(defvar-local omnidiff--command nil
  "Git command vector that produced the current Overview buffer.")

(defvar-local omnidiff--repo-dir nil
  "Repository root directory for the current Overview buffer.")

(defvar-local omnidiff--label nil
  "Short display label for the current Overview buffer.")

(defvar-local omnidiff--preset nil
  "Active `omnidiff' verbosity preset for the current Overview buffer.")

(defvar-local omnidiff--whole-updates nil
  "Buffer-local `--whole-updates' setting for the current Overview buffer.")

(defvar-local omnidiff--paint-reindent-moves nil
  "Buffer-local `--paint-reindent-moves' setting for the current Overview buffer.")

(defvar-local omnidiff--navigation nil
  "Optional function of FILE returning extra Dual navigation callbacks.")

(defvar-local omnidiff--active-request nil
  "Currently executing `omnidiff--request' for this buffer, or nil.")

(defvar-local omnidiff--request-id 0
  "Monotonic counter distinguishing successive requests in this buffer.")

(defvar-local omnidiff--diff nil
  "Last committed `omnidiff-diff' in this Overview buffer.")

(defvar-local omnidiff--reviewed-files nil
  "Hash table mapping reviewed target paths to file signatures.")

(defun omnidiff-git-pending-request ()
  "Return active unfailed `omnidiff--request' for this buffer, or nil."
  (when (and omnidiff--active-request
             (null (omnidiff--request-failed-event omnidiff--active-request)))
    omnidiff--active-request))

(defun omnidiff-git-effective-command ()
  "Return pending or committed Git command."
  (if-let* ((req (omnidiff-git-pending-request)))
      (omnidiff--request-command req)
    omnidiff--command))

(defun omnidiff-git-effective-label ()
  "Return pending or committed label."
  (if-let* ((req (omnidiff-git-pending-request)))
      (omnidiff--request-label req)
    omnidiff--label))

(defun omnidiff-git-effective-repo-dir ()
  "Return pending or committed repo dir."
  (if-let* ((req (omnidiff-git-pending-request)))
      (omnidiff--request-repo-dir req)
    omnidiff--repo-dir))

(defun omnidiff-git-effective-preset ()
  "Return pending or committed preset."
  (if-let* ((req (omnidiff-git-pending-request)))
      (omnidiff--request-preset req)
    (or omnidiff--preset omnidiff-default-preset)))

(defun omnidiff-git-effective-whole-updates ()
  "Return pending or committed `--whole-updates' setting."
  (if-let* ((req (omnidiff-git-pending-request)))
      (omnidiff-git--options-whole-updates (omnidiff--request-opts req))
    (if (local-variable-p 'omnidiff--whole-updates)
        omnidiff--whole-updates
      omnidiff-whole-updates)))

(defun omnidiff-git-effective-paint-reindent-moves ()
  "Return pending or committed `--paint-reindent-moves' setting."
  (if-let* ((req (omnidiff-git-pending-request)))
      (omnidiff-git--options-paint-reindent-moves (omnidiff--request-opts req))
    (if (local-variable-p 'omnidiff--paint-reindent-moves)
        omnidiff--paint-reindent-moves
      omnidiff-paint-reindent-moves)))

(defun omnidiff--cleanup-request-resources (req)
  "Release worker processes, background timers, and temp dirs for REQ."
  (let* ((wave (omnidiff--request-wave req))
         (workers (omnidiff--request-workers req))
         (tmpdir (omnidiff--request-tmpdir req))
         (timer (omnidiff-git--wave-bg-timer wave)))
    (setf (omnidiff--request-workers req) nil
          (omnidiff--request-tmpdir req) nil
          (omnidiff-git--wave-raw wave) nil
          (omnidiff-git--wave-queue wave) nil
          (omnidiff-git--wave-pending wave) nil
          (omnidiff-git--wave-background wave) nil
          (omnidiff-git--wave-bg-timer wave) nil)
    (when (timerp timer)
      (cancel-timer timer))
    (dolist (worker workers)
      (when (and worker (process-live-p worker))
        (delete-process worker)))
    (when tmpdir
      (omnidiff-engine-delete-dirs (list tmpdir)))))

(defun omnidiff-git-cancel-request ()
  "Cancel any in-flight `omnidiff--request' owned by the current buffer."
  (when-let* ((req omnidiff--active-request))
    (setf (omnidiff--request-cancelled req) t)
    (setq omnidiff--active-request nil)
    (dolist (proc (list (omnidiff--request-proc req)
                        (omnidiff--request-stderr-proc req)))
      (when (and proc (process-live-p proc))
        (delete-process proc)))
    (omnidiff--cleanup-request-resources req)))

(defvar omnidiff-git--executable-cache nil
  "Cached `(EXEC-PATH . GIT-BINARY)' pair.")

(defvar omnidiff-git--semantic-cache (make-hash-table :test #'equal)
  "LRU-bounded cache mapping worker input keys to `omnidiff-file' structs.")

(defun omnidiff-git-executable ()
  "Resolve Git on the current `exec-path', bypassing Apple's launcher."
  (unless (and omnidiff-git--executable-cache
               (equal exec-path (car omnidiff-git--executable-cache)))
    (let ((found (executable-find "git"))
          (clt "/Library/Developer/CommandLineTools/usr/bin/git"))
      (setq omnidiff-git--executable-cache
            (cons (copy-sequence exec-path)
                  (if (and (eq system-type 'darwin)
                           (equal found "/usr/bin/git")
                           (file-executable-p clt))
                      clt
                    (or found "git"))))))
  (cdr omnidiff-git--executable-cache))

(defun omnidiff-git-toplevel (&optional dir)
  "Return Git repository root directory for DIR, or nil."
  (let ((default-directory (or dir default-directory)))
    (with-temp-buffer
      (when (zerop (call-process (omnidiff-git-executable) nil t nil
                                 "rev-parse" "--show-toplevel"))
        (let ((out (string-trim (buffer-string))))
          (unless (string-empty-p out)
            (file-name-as-directory out)))))))

(defun omnidiff--zero-oid-p (oid)
  "Return non-nil when OID is empty or all-zero."
  (or (null oid)
      (string-empty-p oid)
      (not (null (string-match-p "\\`0+\\'" oid)))))

(defun omnidiff-git-blob-dest (sha path tmpdir)
  "Return a temp path under TMPDIR for SHA preserving PATH's language hint."
  (let* ((clean (replace-regexp-in-string
                 "[\\\\/\x00]" "_" (file-name-nondirectory (or path ""))))
         (safe (cond ((member clean '("" "." "..")) "blob")
                     ((string-prefix-p "~" clean)
                      (concat "_" (substring clean 1)))
                     (t clean)))
         (ext (file-name-extension safe t)))
    (if (and ext (not (string-empty-p ext)))
        (expand-file-name (concat "./" sha ext) tmpdir)
      (let ((sub (expand-file-name (concat "./" sha) tmpdir)))
        (make-directory sub t)
        (expand-file-name (concat "./" safe) sub)))))

(defun omnidiff-git-write-small-temp (dest content)
  "Write unibyte/UTF-8 string CONTENT to DEST without fsync or handlers."
  (let ((file-name-handler-alist nil)
        (write-region-inhibit-fsync t)
        (coding-system-for-write 'no-conversion))
    (write-region content nil dest nil 'silent)
    dest))

(defun omnidiff-git--run-to-file (repo-dir dest &rest args)
  "Run Git ARGS in REPO-DIR and write raw stdout to DEST, returning DEST."
  (let ((default-directory repo-dir)
        (coding-system-for-read 'no-conversion))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (when (zerop (apply #'call-process (omnidiff-git-executable)
                          nil '(t nil) nil args))
        (omnidiff-git-write-small-temp dest (buffer-string))))))

(defun omnidiff-git-cat-blob-to-file (oid path repo-dir tmpdir tag)
  "Write Git blob OID from REPO-DIR into TMPDIR preserving PATH's hint."
  (when (and oid repo-dir (not (omnidiff--zero-oid-p oid)))
    (omnidiff-git--run-to-file
     repo-dir (omnidiff-git-blob-dest (concat tag "-" oid) path tmpdir)
     "cat-file" "blob" oid)))

(defun omnidiff-git-show-to-file (rev relpath repo-dir tmpdir tag)
  "Write `REV:RELPATH' from Git REPO-DIR into TMPDIR preserving RELPATH's hint."
  (when (and rev relpath repo-dir)
    (omnidiff-git--run-to-file
     repo-dir (omnidiff-git-blob-dest tag relpath tmpdir)
     "show" (concat rev ":" relpath))))

(defun omnidiff--build-ext-diff-wrapper (bin flags &optional end-sentinel-p)
  "Build a `GIT_EXTERNAL_DIFF' shell command invoking BIN with FLAGS."
  (let ((cmd (mapconcat #'shell-quote-argument (cons bin flags) " ")))
    (concat
     "sh -c "
     (shell-quote-argument
      (concat
       "printf '\\034OMNIDIFF-FILE\\000%s\\000%s\\000%s\\000%s\\000'"
       " \"$1\" \"$2\" \"$5\" \"${8:-}\"; "
       "if [ -n \"$4\" ] && [ -n \"$7\" ] && [ \"$4\" != \"$7\" ]"
       " && [ \"$4\" != \".\" ] && [ \"$7\" != \".\" ]; then "
       "printf '\\034OMNIDIFF-MODE\\000%s\\000%s\\000' \"$4\" \"$7\"; fi; "
       "if [ \"${#3}\" -ge 40 ] || [ \"${#6}\" -ge 40 ]; then "
       "printf '\\034OMNIDIFF-OID\\000%s\\000%s\\000' \"$3\" \"$6\"; fi; "
       (if end-sentinel-p
           (concat cmd " -- \"$@\"; rc=$?; printf '\\034OMNIDIFF-END\\000'; exit $rc")
         (concat "exec " cmd " -- \"$@\""))))
     " _")))

(defun omnidiff--git-parallel-spec (command)
  "Return `(KIND . RAW-GIT-COMMAND)' when COMMAND supports parallel diffing."
  (when (and (> omnidiff-max-parallel 1)
             (equal (nth 0 command) "git")
             (equal (nth 1 command) "--no-pager")
             (member (nth 2 command) '("diff" "show"))
             (equal (nth 3 command) "--ext-diff"))
    (let ((kind (intern (nth 2 command)))
          (rest (nthcdr 4 command)))
      (when (if (eq kind 'diff)
                (let (in-paths)
                  (cl-every
                   (lambda (arg)
                     (or in-paths
                         (and (string= arg "--") (setq in-paths t))
                         (member arg '("--cached" "--staged"))
                         (and (stringp arg)
                              (not (string-empty-p arg))
                              (not (string-prefix-p "-" arg)))))
                   rest))
              (or (null rest)
                  (and (stringp (car rest))
                       (not (string-empty-p (car rest)))
                       (not (string-prefix-p "-" (car rest)))
                       (not (string-search ".." (car rest)))
                       (or (null (cdr rest)) (equal (cadr rest) "--")))))
        (cons kind
              (append (list "git" "--no-pager" (nth 2 command)
                            "--raw" "--no-abbrev" "-z")
                      rest))))))

(defun omnidiff-git--extract-raw-preamble (raw)
  "Return `(PREAMBLE . POS)' splitting commit preamble from raw show output."
  (let* ((re (concat "\\(?:\\`\\|[\n\0]\\):[0-7]\\{6\\} [0-7]\\{6\\} "
                     "\\(?:[0-9a-f]\\{64\\}\\|[0-9a-f]\\{40\\}\\) "))
         (m (string-match re raw))
         (end (if m
                  (let ((s (match-beginning 0)))
                    (if (memq (aref raw s) '(?\n ?\0)) (1+ s) s))
                (length raw)))
         (pre (string-trim-right (substring raw 0 end) "\0")))
    (cons (unless (string-empty-p pre) (decode-coding-string pre 'utf-8))
          end)))

(defun omnidiff-git--valid-raw-oid-p (str)
  "Return non-nil when STR is a 40- or 64-char lowercase hex OID."
  (and (stringp str)
       (memq (length str) '(40 64))
       (string-match-p "\\`[0-9a-f]+\\'" str)))

(defun omnidiff--parse-raw-git-entries (raw kind)
  "Parse unibyte RAW `git --raw --no-abbrev -z' output for KIND (`diff'/`show')."
  (if (or (string-match-p "\\(?:\\`\\|[\n\0]\\)::[0-7]" raw)
          (and (eq kind 'show) (string-search "\0commit " raw)))
      'fallback-serial
    (let ((len (length raw)) (pos 0) preamble entries fallback)
      (when (eq kind 'show)
        (let ((split (omnidiff-git--extract-raw-preamble raw)))
          (setq preamble (car split) pos (cdr split))))
      (cl-flet ((next-nul ()
                  (when-let* ((n (string-search "\0" raw pos)))
                    (prog1 (substring raw pos n) (setq pos (1+ n))))))
        (while (and (< pos len) (not fallback))
          (while (and (< pos len) (memq (aref raw pos) '(?\n ?\0)))
            (cl-incf pos))
          (when (< pos len)
            (let ((meta (next-nul)))
              (if (or (null meta)
                      (string-prefix-p "::" meta)
                      (not (string-prefix-p ":" meta)))
                  (setq fallback t)
                (pcase-let ((`(,om ,nm ,os ,ns ,st)
                             (split-string (substring meta 1) " ")))
                  (if (or (not (and om nm st
                                    (string-match-p "\\`[0-7]\\{6\\}\\'" om)
                                    (string-match-p "\\`[0-7]\\{6\\}\\'" nm)
                                    (omnidiff-git--valid-raw-oid-p os)
                                    (omnidiff-git--valid-raw-oid-p ns)
                                    (not (string-empty-p st))))
                          (equal st "U"))
                      (setq fallback t)
                    (let* ((pr (next-nul))
                           (path (and pr (decode-coding-string pr 'utf-8-unix)))
                           (np path))
                      (cond
                       ((null path) (setq fallback t))
                       ((and (memq (aref st 0) '(?R ?C))
                             (not (when-let* ((r (next-nul)))
                                    (setq np (decode-coding-string r 'utf-8-unix)))))
                        (setq fallback t))
                       (t
                        (push (make-omnidiff--git-entry
                               :status st :old-mode om :new-mode nm
                               :old-sha os :new-sha ns :path path :new-path np)
                              entries)))))))))))
      (if fallback 'fallback-serial (cons preamble (nreverse entries))))))

(defun omnidiff-git--side-line-stats (side nrows)
  "Return `(INSERT DELETE UPDATE MOVE MAX-LINE)' counts for JSON SIDE."
  (let ((hunks (and side (omnidiff-json-side-hunks side))))
    (cond
     ((or (null hunks) (and nrows (<= nrows 0))) '(0 0 0 0 0))
     ((null (cdr hunks))
      (pcase-let* (((cl-struct omnidiff-json-hunk operation range) (car hunks))
                   (last (omnidiff-engine-range-last-row range nrows))
                   (cnt (if last
                            (1+ (- last (omnidiff-json-range-start-row range)))
                          0)))
        (list (if (eq operation 'insert) cnt 0)
              (if (eq operation 'delete) cnt 0)
              (if (eq operation 'update) cnt 0)
              (if (eq operation 'move) cnt 0)
              (if last (1+ last) 0))))
     (t
      (let ((ops (make-hash-table :test #'eql
                                  :size (max 16 (* 2 (length hunks)))))
            (mv (make-hash-table :test #'eql :size 16))
            (max-row -1) (ins 0) (del 0) (upd 0))
        (dolist (hunk hunks)
          (pcase-let* (((cl-struct omnidiff-json-hunk operation range) hunk)
                       (prio (omnidiff-theme-op-priority operation))
                       (last (omnidiff-engine-range-last-row range nrows)))
            (when last
              (setq max-row (max max-row last))
              (cl-loop for r from (omnidiff-json-range-start-row range) to last
                       for cur = (gethash r ops)
                       do (when (or (null cur)
                                    (> prio (omnidiff-theme-op-priority cur)))
                            (puthash r operation ops))
                       (when (eq operation 'move)
                         (puthash r t mv))))))
        (maphash (lambda (_ op)
                   (pcase op
                     ('insert (cl-incf ins))
                     ('delete (cl-incf del))
                     ('update (cl-incf upd))))
                 ops)
        (list ins del upd (hash-table-count mv)
              (if (>= max-row 0) (1+ max-row) 0)))))))

(defun omnidiff-git-compute-json-file-stats (json-diff &optional before-lines after-lines)
  "Return file-level line stat plist for JSON-DIFF."
  (if (null json-diff)
      (list :added 0 :removed 0 :updated 0 :moved 0
            :max-line (max (or before-lines 0) (or after-lines 0)))
    (cl-destructuring-bind (bi bd bu bm bmr)
        (omnidiff-git--side-line-stats (omnidiff-json-diff-before json-diff)
                                       before-lines)
      (cl-destructuring-bind (ai ad au am amr)
          (omnidiff-git--side-line-stats (omnidiff-json-diff-after json-diff)
                                         after-lines)
        (list :added (+ bi ai)
              :removed (+ bd ad)
              :updated (max bu au)
              :moved (max bm am)
              :max-line (max (or before-lines 0) (or after-lines 0) bmr amr))))))

(defun omnidiff-git--file-status (path old-file new-file new-path)
  "Return `(STATUS . TARGET-PATH)' derived from Git diff endpoints."
  (let ((st (cond ((string= old-file "/dev/null") 'added)
                  ((string= new-file "/dev/null") 'deleted)
                  ((and (stringp new-path)
                        (not (string-empty-p new-path))
                        (not (string= new-path path)))
                   'renamed)
                  (t 'modified))))
    (cons st (if (eq st 'renamed) new-path path))))

(defun omnidiff-git--make-error-file (path of nf np om nm oo no note &optional pre)
  "Create a placeholder `omnidiff-file' recording diagnostic NOTE."
  (pcase-let ((`(,st . ,target) (omnidiff-git--file-status path of nf np)))
    (make-omnidiff-file
     :path path :target-path target :status st :preamble pre
     :old-mode (omnidiff-engine-normalize-mode om)
     :new-mode (omnidiff-engine-normalize-mode nm)
     :old-oid (omnidiff-engine-normalize-oid oo)
     :new-oid (omnidiff-engine-normalize-oid no)
     :note note)))

(defun omnidiff-git--count-string-lines (str)
  "Return number of logical lines in STR."
  (if (or (null str) (string-empty-p str))
      0
    (let ((n 0) (p 0))
      (while (setq p (string-search "\n" str p))
        (cl-incf n)
        (cl-incf p))
      (if (eq (aref str (1- (length str))) ?\n) n (1+ n)))))

(defun omnidiff-git-file-from-json (path old-file new-file new-path json-diff
                                         &optional old-mode new-mode old-oid new-oid
                                         before-disk-path after-disk-path
                                         pre-before-src pre-after-src preamble)
  "Construct a full `omnidiff-file' from JSON-DIFF and file metadata."
  (pcase-let* ((`(,st . ,target)
                (omnidiff-git--file-status path old-file new-file new-path))
               (bin (omnidiff-json-diff-binary-p json-diff))
               (pic (omnidiff-json-diff-picture json-diff))
               (ctr (omnidiff-json-diff-container json-diff))
               (rsrc (lambda (pre f side)
                       (unless bin
                         (or (and (stringp pre) pre)
                             (ignore-errors
                               (omnidiff-engine-read-file-decoded
                                f (and side (omnidiff-json-side-encoding side))))
                             ""))))
               (bsrc (funcall rsrc pre-before-src old-file
                              (omnidiff-json-diff-before json-diff)))
               (asrc (funcall rsrc pre-after-src new-file
                              (omnidiff-json-diff-after json-diff)))
               (add 0) (rem 0) (upd 0) (mov 0) (ml 0))
    (cond
     (ctr
      (dolist (m (omnidiff-json-container-members ctr))
        (pcase (omnidiff-json-container-member-status m)
          ('added (cl-incf add))
          ('removed (cl-incf rem))
          ('changed (cl-incf upd)))))
     ((not bin)
      (let ((s (omnidiff-git-compute-json-file-stats
                json-diff
                (omnidiff-git--count-string-lines bsrc)
                (omnidiff-git--count-string-lines asrc))))
        (setq add (plist-get s :added)
              rem (plist-get s :removed)
              upd (plist-get s :updated)
              mov (plist-get s :moved)
              ml (plist-get s :max-line)))))
    (make-omnidiff-file
     :path path :target-path target :status st :preamble preamble
     :old-mode (omnidiff-engine-normalize-mode old-mode)
     :new-mode (omnidiff-engine-normalize-mode new-mode)
     :old-oid (omnidiff-engine-normalize-oid old-oid)
     :new-oid (omnidiff-engine-normalize-oid new-oid)
     :json-diff json-diff :before-source bsrc :after-source asrc
     :before-disk-path before-disk-path :after-disk-path after-disk-path
     :note (cond
            ((and bin (null pic) (null ctr))
             (format "Binary file %s differs" target))
            ((and (eq (omnidiff-json-diff-summary json-diff) 'no-changes)
                  (= 0 add rem upd mov))
             "No changes - files are identical"))
     :added add :removed rem :updated upd :moved mov :max-line ml)))

(defun omnidiff-git--each-cat (cat-buf oids fn)
  "Walk framed `git cat-file --batch' replies in CAT-BUF for OIDS, calling FN."
  (when (and cat-buf (buffer-live-p cat-buf) oids)
    (with-current-buffer cat-buf
      (goto-char (point-min))
      (dolist (oid oids)
        (when (< (point) (point-max))
          (let ((hdr (split-string
                      (buffer-substring-no-properties (point) (line-end-position))
                      " ")))
            (forward-line 1)
            (unless (equal (nth 1 hdr) "missing")
              (let* ((sz (string-to-number (or (nth 2 hdr) "0")))
                     (start (point))
                     (end (min (point-max) (+ start sz))))
                (funcall fn oid start end sz)
                (goto-char (min (point-max) (1+ end)))))))))))

(defun omnidiff--parse-batch-check-sizes (raw &optional omit-missing)
  "Parse RAW into an OID to size table.  With OMIT-MISSING skip absent IDs."
  (let ((sizes (make-hash-table :test #'equal))
        (len (length raw))
        (pos 0))
    (while (< pos len)
      (let* ((nl (or (string-search "\n" raw pos) len))
             (cols (split-string (substring raw pos nl) " ")))
        (setq pos (1+ nl))
        (when (and (>= (length cols) 2)
                   (not (and omit-missing (equal (nth 1 cols) "missing"))))
          (puthash (nth 0 cols)
                   (if (equal (nth 1 cols) "missing")
                       0
                     (string-to-number (or (nth 2 cols) "0")))
                   sizes))))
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
                  ((and cur (> (+ cb sz) max-bytes))
                   (push (nreverse cur) batches)
                   (setq cur (list sha) cb sz))
                  (t (push sha cur) (cl-incf cb sz))))))
      (if ovf
          'overflow
        (when cur (push (nreverse cur) batches))
        (nreverse batches)))))

(defun omnidiff-git--blob-key (sha path)
  "Return deduplication key `(SHA . EXT-OR-BASENAME)' for SHA at PATH."
  (let* ((base (file-name-nondirectory path))
         (ext (file-name-extension base t)))
    (cons sha (if (and ext (not (string-empty-p ext))) ext base))))

(defun omnidiff-git--sha-maps (entries)
  "Return `(SHAS TARGETS VISUAL)' tables for raw Git ENTRIES."
  (let ((tgts (make-hash-table :test #'equal))
        (skeys (make-hash-table :test #'equal))
        (vis (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal))
        shas)
    (dolist (entry entries)
      (pcase-let* (((cl-struct omnidiff--git-entry
                               old-sha old-mode path new-sha new-mode new-path)
                    entry)
                   (vis-p (or (omnidiff-image-path-looks-visual-p path)
                              (omnidiff-image-path-looks-visual-p new-path))))
        (dolist (side (list (list old-sha old-mode path)
                            (list new-sha new-mode new-path)))
          (pcase-let ((`(,sha ,mode ,pt) side))
            (when (and (not (omnidiff--zero-oid-p sha))
                       (not (equal mode "160000")))
              (unless (gethash sha seen)
                (puthash sha t seen)
                (push sha shas))
              (let ((k (omnidiff-git--blob-key sha pt)))
                (unless (gethash k skeys)
                  (puthash k t skeys)
                  (puthash sha (cons (cons k pt) (gethash sha tgts)) tgts)))
              (when vis-p
                (puthash sha t vis)))))))
    (list (nreverse shas) tgts vis)))

(defvar omnidiff-git--pipes nil
  "Most recently used first.  Each entry holds a repo key and its two pipes.")

(defun omnidiff-git--close-pipe (proc)
  "Delete PROC and kill its backing buffer if live."
  (when proc
    (when (process-live-p proc) (delete-process proc))
    (when-let* ((buf (process-buffer proc)) (_ (buffer-live-p buf)))
      (kill-buffer buf))))

(defun omnidiff-git--expire-pipes (pipes)
  "Evict PIPES from the pool, cancelling its idle timer and closing pipes."
  (setq omnidiff-git--pipes (delq pipes omnidiff-git--pipes))
  (when-let* ((timer (omnidiff-git--pipes-timer pipes)))
    (cancel-timer timer))
  (omnidiff-git--close-pipe (omnidiff-git--pipes-check pipes))
  (omnidiff-git--close-pipe (omnidiff-git--pipes-batch pipes)))

(defun omnidiff-git-clear-cache ()
  "Forget cached semantic files and Git paths and close all cat-file pipes."
  (interactive)
  (clrhash omnidiff-git--semantic-cache)
  (setq omnidiff-git--executable-cache nil)
  (mapc #'omnidiff-git--expire-pipes omnidiff-git--pipes))

(add-hook 'omnidiff-clear-cache-hook #'omnidiff-git-clear-cache)

(defun omnidiff-git--pipe (flag)
  "Return a live pooled `git cat-file FLAG' process for `default-directory'."
  (let* ((git (omnidiff-git-executable))
         (key (list (file-name-as-directory (expand-file-name default-directory))
                    git))
         (pair (or (cl-find key omnidiff-git--pipes
                            :key #'omnidiff-git--pipes-key :test #'equal)
                   (make-omnidiff-git--pipes :key key)))
         (check (equal flag "--batch-check"))
         (proc (if check
                   (omnidiff-git--pipes-check pair)
                 (omnidiff-git--pipes-batch pair))))
    (setq omnidiff-git--pipes (cons pair (delq pair omnidiff-git--pipes)))
    (when (> (length omnidiff-git--pipes) 8)
      (omnidiff-git--expire-pipes (car (last omnidiff-git--pipes))))
    (when-let* ((timer (omnidiff-git--pipes-timer pair)))
      (cancel-timer timer))
    (setf (omnidiff-git--pipes-timer pair)
          (run-at-time 30 nil #'omnidiff-git--expire-pipes pair))
    (unless (and proc (process-live-p proc) (buffer-live-p (process-buffer proc)))
      (omnidiff-git--close-pipe proc)
      (let ((buf (generate-new-buffer " *omnidiff-git-pipe*")))
        (with-current-buffer buf (set-buffer-multibyte nil))
        (unwind-protect
            (setq proc (make-process
                        :name (concat "omnidiff git " flag) :buffer buf
                        :command (list git "cat-file" flag) :noquery t
                        :connection-type 'pipe :coding 'no-conversion
                        :sentinel #'ignore))
          (unless (get-buffer-process buf) (kill-buffer buf))))
      (if check
          (setf (omnidiff-git--pipes-check pair) proc)
        (setf (omnidiff-git--pipes-batch pair) proc)))
    proc))

(define-error 'omnidiff-git-overflow "Git cat-file exceeded byte limit")

(defsubst omnidiff-git--poll-single-pipe (proc timeout-sec)
  "Accept output solely from PROC without running timers or unrelated filters."
  (accept-process-output proc timeout-sec nil 1))

(defun omnidiff-git--read-replies (proc oids bodies cap &optional payload-cap)
  "Check framing for OIDS in the current unibyte buffer, waiting for PROC.
With BODIES, enforce wire CAP and PAYLOAD-CAP and advance by byte count."
  (when (and cap (> cap 0) (> (buffer-size) cap))
    (signal 'omnidiff-git-overflow nil))
  (let ((deadline (+ (float-time) 5)) (pos (point-min)) (payload 0))
    (cl-labels ((receive ()
                  (when (and cap (> cap 0) (> (buffer-size) cap))
                    (signal 'omnidiff-git-overflow nil))
                  (unless (and proc (process-live-p proc)
                               (< (float-time) deadline))
                    (error "Incomplete git cat-file reply"))
                  (omnidiff-git--poll-single-pipe proc 0.1)
                  (when (and cap (> cap 0) (> (buffer-size) cap))
                    (signal 'omnidiff-git-overflow nil))))
      (dolist (oid oids)
        (while (not (progn (goto-char pos) (search-forward "\n" nil t)))
          (receive))
        (let ((line (split-string
                     (buffer-substring-no-properties pos (1- (point))) " ")))
          (setq pos (point))
          (unless (and (equal (car line) oid)
                       (or (equal (cdr line) '("missing"))
                           (and (= (length line) 3)
                                (string-match-p "\\`[0-9]+\\'" (nth 2 line)))))
            (error "Bad git cat-file header"))
          (when (and bodies (nth 2 line))
            (let ((sz (string-to-number (nth 2 line))))
              (cl-incf payload sz)
              (when (and payload-cap (> payload-cap 0) (> payload payload-cap))
                (signal 'omnidiff-git-overflow nil))
              (cl-incf pos sz)
              (when (and cap (> cap 0) (> pos cap))
                (signal 'omnidiff-git-overflow nil)))
            (while (>= pos (point-max)) (receive))
            (unless (eq (char-after pos) ?\n)
              (error "Bad git cat-file terminator"))
            (cl-incf pos))))
      (unless (= pos (point-max))
        (error "Unexpected git cat-file output")))))

(defun omnidiff-git--acquire-cat-proc (flag ephemeral-p)
  "Return a `git cat-file FLAG' process, pooled unless EPHEMERAL-P."
  (if (not ephemeral-p)
      (let ((proc (omnidiff-git--pipe flag)))
        (when (process-get proc 'busy)
          (error "Busy git pipe"))
        (process-put proc 'busy t)
        proc)
    (let ((buf (generate-new-buffer " *omnidiff-git-retry*")))
      (with-current-buffer buf (set-buffer-multibyte nil))
      (make-process
       :name (concat "omnidiff git retry " flag) :buffer buf
       :command (list (omnidiff-git-executable) "cat-file" flag)
       :noquery t :connection-type 'pipe :coding 'no-conversion
       :sentinel #'ignore))))

(defun omnidiff-git--cat (dir flag oids consume &optional cap payload-cap)
  "Pass one complete reply to CONSUME.  Retry a broken pipe once via fresh pipe."
  (let* ((default-directory dir)
         (input (concat (string-join oids "\n") "\n"))
         (bodies (equal flag "--batch"))
         proc ready)
    (dotimes (attempt 2)
      (unless ready
        (let ((ephem (> attempt 0)))
          (unwind-protect
              (condition-case nil
                  (progn
                    (setq proc (omnidiff-git--acquire-cat-proc flag ephem))
                    (with-current-buffer (process-buffer proc)
                      (erase-buffer)
                      (ignore-errors (process-send-string proc input))
                      (omnidiff-git--read-replies proc oids bodies cap payload-cap)
                      (setq ready (if ephem 'ephem 'pooled))))
                (omnidiff-git-overflow (signal 'omnidiff-git-overflow nil))
                (error (when (= attempt 1)
                         (error "Git cat-file %s failed" flag))))
            (unless ready
              (omnidiff-git--close-pipe proc)
              (setq proc nil))))))
    (with-current-buffer (process-buffer proc)
      (unwind-protect (funcall consume (current-buffer))
        (if (eq ready 'ephem)
            (omnidiff-git--close-pipe proc)
          (erase-buffer)
          (process-put proc 'busy nil))))))

(defun omnidiff-git--sizes (dir oids)
  "Query blob byte sizes for OIDS in DIR via `git cat-file --batch-check'."
  (when oids
    (let ((out (make-hash-table :test #'equal :size (max 16 (length oids))))
          (rem oids))
      (while rem
        (let (chunk (k 0))
          (while (and rem (< k 128))
            (push (pop rem) chunk)
            (setq k (1+ k)))
          (setq chunk (nreverse chunk))
          (omnidiff-git--cat
           dir "--batch-check" chunk
           (lambda (_)
             (let ((tbl (omnidiff--parse-batch-check-sizes (buffer-string) t)))
               (maphash (lambda (id sz) (puthash id sz out)) tbl))))))
      out)))

(defun omnidiff--batch-read-git-blobs (oids repo-dir &optional skipped-out)
  "Batch-read Git blob OIDS in REPO-DIR into `OID -> UNIBYTE' table."
  (let ((tbl (make-hash-table :test #'equal :size (max 16 (length oids)))))
    (when (and oids repo-dir (file-directory-p repo-dir))
      (let ((sizes (omnidiff-git--sizes repo-dir oids))
            (budget omnidiff-max-parallel-blob-bytes)
            fetch)
        (dolist (oid oids)
          (when-let* ((size (gethash oid sizes)))
            (if (and budget (> budget 0) (> size budget))
                (when skipped-out (puthash oid t skipped-out))
              (push oid fetch))))
        (dolist (batch (omnidiff--partition-sha-batches
                        (nreverse fetch) sizes budget))
          (omnidiff-git--cat
           repo-dir "--batch" batch
           (lambda (buf)
             (omnidiff-git--each-cat
              buf batch
              (lambda (oid s e _)
                (puthash oid (buffer-substring-no-properties s e) tbl))))
           (when (and budget (> budget 0)) (+ budget (* 128 (length batch))))
           (when (and budget (> budget 0)) budget)))))
    tbl))

(defun omnidiff--read-serial-side-source (oid mode rel-path raw-file encoding
                                              repo-dir blob-cache &optional skipped-oids)
  "Resolve decoded text source for one side of a serial JSON diff entry."
  (let ((noid (omnidiff-engine-normalize-oid oid))
        (max-b omnidiff-max-parallel-blob-bytes))
    (cond
     ((or (null raw-file) (string= raw-file "/dev/null")) "")
     ((equal mode "160000") (format "Subproject commit %s\n" (or noid oid "")))
     ((and noid (hash-table-p skipped-oids) (gethash noid skipped-oids)) 'too-large)
     ((when-let* ((raw (and noid (gethash noid blob-cache))))
        (omnidiff-engine-decode-bytes raw encoding)))
     ((and repo-dir rel-path (not (string-empty-p rel-path)))
      (let ((full (omnidiff-engine-expand-repo-path rel-path repo-dir)))
        (cond
         ((file-symlink-p full) nil)
         ((file-regular-p full)
          (let ((sz (file-attribute-size (file-attributes full))))
            (if (and (integerp max-b) (> max-b 0) (integerp sz) (> sz max-b))
                'too-large
              (or (ignore-errors
                    (omnidiff-engine-read-file-decoded full encoding))
                  ""))))
         (noid (format "Subproject commit %s\n" noid))
         (t ""))))
     (t ""))))

(defun omnidiff-git--scan-serial-records (raw start-pos)
  "Scan sentinel-framed serial JSON records in RAW starting at START-POS.
Return `(RECORDS NEED-OIDS TRAILING-PREAMBLE)'."
  (let* ((sent omnidiff-git-file-sentinel) (slen (length sent))
         (ms omnidiff-git-mode-sentinel) (os omnidiff-git-oid-sentinel)
         (es omnidiff-git-end-sentinel) (elen (length es))
         (pos start-pos) (len (length raw))
         (seen (make-hash-table :test #'equal))
         ppre recs need)
    (while pos
      (let ((cur (+ pos slen)))
        (cl-flet ((rnuls (n)
                    (cl-loop repeat n
                             for z = (string-search "\x00" raw cur)
                             collect (prog1 (substring raw cur (or z len))
                                       (setq cur (if z (1+ z) len))))))
          (cl-flet ((ropt (m)
                      (let ((ml (length m)))
                        (when (and (<= (+ cur ml) len)
                                   (string= (substring raw cur (+ cur ml)) m))
                          (cl-incf cur ml)
                          (rnuls 2)))))
            (pcase-let* ((`(,path ,of ,nf ,np) (rnuls 4))
                         (`(,om ,nm) (ropt ms))
                         (`(,oo ,no) (ropt os))
                         (nxt (string-search sent raw cur))
                         (em (string-search es raw cur))
                         (he (and em (or (null nxt) (< em nxt))))
                         (body (substring raw cur (if he em (or nxt len))))
                         (ae (when he (substring raw (+ em elen) (or nxt len))))
                         (rpre ppre) (jd nil) (err nil))
              (setq ppre (when (and ae (not (string-blank-p ae)))
                           (string-trim-left ae "[\n\r]+")))
              (condition-case e
                  (setq jd (omnidiff-engine-parse-json body))
                (error (setq err (format "omnidiff parse error: %s"
                                         (error-message-string e)))))
              (when (and jd (not (omnidiff-json-diff-binary-p jd)))
                (dolist (pr (list (cons oo om) (cons no nm)))
                  (when-let* ((oid (omnidiff-engine-normalize-oid (car pr))))
                    (when (and (not (equal (cdr pr) "160000"))
                               (not (gethash oid seen)))
                      (puthash oid t seen)
                      (push oid need)))))
              (push (list path of nf np om nm oo no jd err rpre) recs)
              (setq pos nxt))))))
    (list (nreverse recs) (nreverse need) ppre)))

(defun omnidiff-git--build-serial-file (rec repo-dir blobs skipped)
  "Construct an `omnidiff-file' from scanned serial record REC."
  (pcase-let ((`(,path ,of ,nf ,np ,om ,nm ,oo ,no ,jd ,err ,rpre) rec))
    (if (null jd)
        (omnidiff-git--make-error-file path of nf np om nm oo no err rpre)
      (let* ((bin (omnidiff-json-diff-binary-p jd))
             (tgt (cdr (omnidiff-git--file-status path of nf np)))
             (benc (when-let* ((s (omnidiff-json-diff-before jd)))
                     (omnidiff-json-side-encoding s)))
             (aenc (when-let* ((s (omnidiff-json-diff-after jd)))
                     (omnidiff-json-side-encoding s)))
             (br (unless bin
                   (omnidiff--read-serial-side-source
                    oo om path of benc repo-dir blobs skipped)))
             (ar (unless bin
                   (omnidiff--read-serial-side-source
                    no nm tgt nf aenc repo-dir blobs skipped)))
             (big (or (eq br 'too-large) (eq ar 'too-large)))
             (file (omnidiff-git-file-from-json
                    path of nf np jd om nm oo no nil nil
                    (if big "" br) (if big "" ar) rpre)))
        (when big
          (let ((st (omnidiff-git-compute-json-file-stats jd)))
            (setf (omnidiff-file-too-large-p file) t
                  (omnidiff-file-added file) (plist-get st :added)
                  (omnidiff-file-removed file) (plist-get st :removed)
                  (omnidiff-file-updated file) (plist-get st :updated)
                  (omnidiff-file-moved file) (plist-get st :moved)
                  (omnidiff-file-max-line file) (plist-get st :max-line)
                  (omnidiff-file-note file)
                  (format "File exceeds blob size limit (%s); use M-x omnidiff-open-in-tui"
                          (omnidiff-engine-format-bytes
                           omnidiff-max-parallel-blob-bytes)))))
        file))))

(defun omnidiff--parse-serial-json-output (raw repo-dir)
  "Parse serial `GIT_EXTERNAL_DIFF' JSON output RAW in REPO-DIR."
  (let ((first (string-search omnidiff-git-file-sentinel raw)))
    (if (null first)
        (make-omnidiff-diff :preamble raw :files nil)
      (pcase-let* ((pre (substring raw 0 first))
                   (`(,recs ,need ,ppre)
                    (omnidiff-git--scan-serial-records raw first))
                   (skip (make-hash-table :test #'equal))
                   (blobs (omnidiff--batch-read-git-blobs need repo-dir skip))
                   (files (mapcar (lambda (rec)
                                    (omnidiff-git--build-serial-file
                                     rec repo-dir blobs skip))
                                  recs)))
        (when (and ppre (not (string-blank-p ppre)))
          (setq files
                (append files
                        (list (make-omnidiff-file
                               :path "" :target-path "" :status 'modified
                               :preamble ppre
                               :note "No file changes in commit")))))
        (make-omnidiff-diff :preamble pre :files files)))))

(defun omnidiff--materialize-cat-batch (cat-buf batch-shas sha-targets visual-shas
                                                req blob-files)
  "Write checked BATCH-SHAS once and retain their bytes for REQ's decoders."
  (let* ((wave (omnidiff--request-wave req))
         (opts (omnidiff--request-opts req))
         (images (omnidiff-git--wave-image-blobs wave))
         (budget (omnidiff-git--options-budget opts))
         (limit (* 2 omnidiff-image-auto-load-limit)))
    (omnidiff-git--each-cat
     cat-buf batch-shas
     (lambda (sha s e len)
       (let ((raw (buffer-substring-no-properties s e)))
         (puthash sha raw (omnidiff-git--wave-raw wave))
         (when (and (gethash sha visual-shas)
                    (or (<= limit 0) (< (omnidiff-git--wave-seeded wave) limit))
                    (or (null budget) (<= budget 0)
                        (<= (+ len (omnidiff-git--wave-image-bytes wave)) budget))
                    (not (gethash sha images))
                    (> len 0)
                    (or (<= omnidiff-image-max-bytes 0)
                        (<= len omnidiff-image-max-bytes))
                    (not (omnidiff-image-lfs-pointer-p raw)))
           (puthash sha raw images)
           (cl-incf (omnidiff-git--wave-image-bytes wave) len)
           (cl-incf (omnidiff-git--wave-seeded wave)))
         (dolist (kp (gethash sha sha-targets))
           (let ((dest (omnidiff-git-blob-dest
                        sha (cdr kp) (omnidiff-git--tmpdir req))))
             (puthash (car kp) (omnidiff-git-write-small-temp dest raw)
                      blob-files)))
         (puthash sha len (omnidiff-git--wave-sizes wave)))))))

(defun omnidiff--prepare-parallel-work (req entries bfiles)
  "Build `(ENTRY . ARGV)' jobs from checked ENTRIES and materialized BFILES."
  (let ((sfiles (make-hash-table :test #'equal)) jobs)
    (cl-flet ((sfile (sha)
                (or (gethash sha sfiles)
                    (puthash sha
                             (omnidiff-git-write-small-temp
                              (expand-file-name (concat "sub-" sha)
                                                (omnidiff-git--tmpdir req))
                              (concat "Subproject commit " sha "\n"))
                             sfiles))))
      (dolist (entry entries)
        (pcase-let* (((cl-struct omnidiff--git-entry
                                 status old-mode new-mode old-sha new-sha
                                 path new-path index)
                      entry)
                     (of (cond ((omnidiff--zero-oid-p old-sha) "/dev/null")
                               ((equal old-mode "160000") (sfile old-sha))
                               (t (gethash (omnidiff-git--blob-key old-sha path)
                                           bfiles))))
                     (nf (cond
                          ((string-prefix-p "D" status) "/dev/null")
                          ((equal new-mode "160000") (sfile new-sha))
                          ((gethash (omnidiff-git--blob-key new-sha new-path)
                                    bfiles))
                          (t
                           (let ((full (omnidiff-engine-expand-repo-path
                                        new-path (omnidiff--request-repo-dir req))))
                             (cond
                              ((equal new-mode "120000")
                               (omnidiff-git-write-small-temp
                                (expand-file-name (format "sym-%d" index)
                                                  (omnidiff-git--tmpdir req))
                                (encode-coding-string
                                 (or (file-symlink-p full) "") 'utf-8)))
                              ((file-exists-p full) full)
                              (t "/dev/null"))))))
                     (on (equal of "/dev/null"))
                     (nn (equal nf "/dev/null"))
                     (args (list path of (if on "." old-sha) (if on "." old-mode)
                                 nf (if nn "." new-sha) (if nn "." new-mode))))
          (unless (and of nf)
            (error "Missing Git blob for %s" path))
          (when (memq (aref status 0) '(?R ?C))
            (setq args (append args (list new-path (substring status 1)))))
          (push (cons entry args) jobs))))
    (nreverse jobs)))

(defun omnidiff-git--current-p (req)
  "Return non-nil when REQ is still the live active request of its buffer."
  (let ((buf (omnidiff--request-buffer req)))
    (and (not (omnidiff--request-cancelled req))
         (buffer-live-p buf)
         (eq req (buffer-local-value 'omnidiff--active-request buf))
         (eql (omnidiff--request-id req)
              (buffer-local-value 'omnidiff--request-id buf)))))

(defun omnidiff-git--tmpdir (req)
  "Return REQ's temporary blob directory, creating it on first use."
  (or (omnidiff--request-tmpdir req)
      (setf (omnidiff--request-tmpdir req)
            (make-temp-file "omnidiff-blobs-" t))))

(defun omnidiff-git--update-card (req index file)
  "Delegate replacing rendered card INDEX with FILE in the current buffer."
  (let* ((wave (omnidiff--request-wave req))
         (headers (omnidiff-git--wave-headers wave)))
    (when (and omnidiff-git-replace-card-function
               (vectorp headers)
               (< index (length headers)))
      (let ((body (aref headers index)))
        (when (and (overlayp body) (overlay-buffer body))
          (setf (omnidiff-git--wave-image-init wave)
                (funcall omnidiff-git-replace-card-function
                         body file index
                         (omnidiff-git--wave-total-files wave)
                         (omnidiff-git--wave-reviews wave)
                         (omnidiff-git--wave-image-blobs wave)
                         (omnidiff-git--wave-image-init wave))))))))

(defun omnidiff-git--fail-request (req msg)
  "Abort REQ if still current, release resources, and report MSG."
  (when (omnidiff-git--current-p req)
    (let* ((wave (omnidiff--request-wave req))
           (headers (omnidiff-git--wave-headers wave))
           (results (omnidiff-git--wave-results wave))
           (buf (omnidiff--request-buffer req)))
      (setf (omnidiff--request-failed-event req) nil
            (omnidiff--request-cancelled req) t)
      (omnidiff--cleanup-request-resources req)
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when (and (vectorp headers) (vectorp results))
            (save-restriction
              (widen)
              (dotimes (i (min (length headers) (length results)))
                (let ((file (aref results i))
                      (ov (aref headers i)))
                  (when (and (omnidiff-file-p file)
                             (overlayp ov) (overlay-buffer ov)
                             (null (omnidiff-file-json-diff file))
                             (equal (omnidiff-file-note file) "Loading…"))
                    (setf (omnidiff-file-note file) msg)
                    (ignore-errors
                      (omnidiff-git--update-card req i file)))))))
          (setq omnidiff--active-request nil))))
    (message "%s" msg)))

(defun omnidiff-git--report-failure (req)
  "Report combined failure event and stderr once both process pipes finish."
  (when (and (omnidiff-git--current-p req)
             (omnidiff--request-failed-event req)
             (omnidiff--request-stderr-done req))
    (let ((diag (string-trim
                 (apply #'concat
                        (nreverse (omnidiff--request-err-chunks req))))))
      (omnidiff-git--fail-request
       req (format "Omnidiff failed (%s)%s"
                   (omnidiff--request-failed-event req)
                   (if (string-empty-p diag) "" (concat ": " diag)))))))

(defun omnidiff-git--commit (req raw-or-diff &optional preview)
  "Commit parsed RAW-OR-DIFF to REQ's buffer and dispatch presentation."
  (unless preview (omnidiff--cleanup-request-resources req))
  (when (omnidiff-git--current-p req)
    (let* ((buf (omnidiff--request-buffer req))
           (dir (omnidiff--request-repo-dir req))
           (cmd (omnidiff--request-command req))
           (opts (omnidiff--request-opts req))
           (wave (omnidiff--request-wave req))
           (diff (if (omnidiff-diff-p raw-or-diff)
                     raw-or-diff
                   (omnidiff--parse-serial-json-output raw-or-diff dir)))
           (pres (omnidiff-git--options-preserve-state opts))
           (seeded (omnidiff-git--wave-image-blobs wave))
           loc)
      (setf (omnidiff-git--wave-image-blobs wave)
            (when preview (make-hash-table :test #'equal)))
      (with-current-buffer buf
        (when pres
          (setq loc (mapcar (lambda (p) (get-text-property (point) p))
                            '(omnidiff-file omnidiff-old-line omnidiff-new-line
                              omnidiff-side omnidiff-line))))
        (when omnidiff-git-prepare-images-function
          (funcall omnidiff-git-prepare-images-function diff pres seeded))
        (unless (or pres (and (equal dir omnidiff--repo-dir)
                              (equal cmd omnidiff--command)))
          (setq omnidiff--reviewed-files nil))
        (when preview
          (setf (omnidiff-git--wave-reviews wave) omnidiff--reviewed-files
                (omnidiff-git--wave-image-init wave)
                (cl-some #'omnidiff-image-file-picture (omnidiff-diff-files diff))))
        (setq omnidiff--active-request (and preview req)
              default-directory dir
              omnidiff--command cmd
              omnidiff--repo-dir dir
              omnidiff--label (omnidiff--request-label req)
              omnidiff--preset (omnidiff--request-preset req)
              omnidiff--whole-updates (omnidiff-git--options-whole-updates opts)
              omnidiff--paint-reindent-moves
              (omnidiff-git--options-paint-reindent-moves opts)
              omnidiff--navigation (omnidiff-git--options-navigation opts)
              omnidiff--diff diff))
      (when omnidiff-git-finalize-render-function
        (if (not preview)
            (funcall omnidiff-git-finalize-render-function
                     buf diff loc
                     (omnidiff-git--options-auto-open opts)
                     (omnidiff-git--options-on-ready opts)
                     (omnidiff-git--options-last-msg opts))
          (with-current-buffer buf
            (let ((omnidiff-after-diff-hook nil))
              (funcall omnidiff-git-finalize-render-function
                       buf diff loc nil nil nil)
              (when omnidiff-git-collect-headers-function
                (setf (omnidiff-git--wave-headers wave)
                      (funcall omnidiff-git-collect-headers-function
                               (omnidiff-git--wave-total-files wave)))))))))))

(defun omnidiff-git--make-stderr-pipe (req buf err-cell)
  "Create stderr pipe process for REQ's command in BUF collecting into ERR-CELL."
  (make-pipe-process
   :name (concat (buffer-name buf) " stderr") :buffer nil :noquery t
   :filter (lambda (p chunk)
             (when (and (not (omnidiff--request-cancelled req))
                        (eq p (omnidiff--request-stderr-proc req)))
               (push chunk (car err-cell))))
   :sentinel (lambda (p _ev)
               (when (and (memq (process-status p) '(closed exit signal))
                          (eq p (omnidiff--request-stderr-proc req)))
                 (setf (omnidiff--request-stderr-done req) t
                       (omnidiff--request-err-chunks req) (car err-cell))
                 (omnidiff-git--report-failure req)))))

(defun omnidiff-git--cleanup-failed-spawn (req buf proc sproc)
  "Abort REQ and clean up PROC and SPROC after a failed spawn."
  (setf (omnidiff--request-cancelled req) t)
  (dolist (p (list proc sproc))
    (when (and p (process-live-p p)) (delete-process p)))
  (when (and (buffer-live-p buf)
             (eq req (buffer-local-value 'omnidiff--active-request buf)))
    (with-current-buffer buf (setq omnidiff--active-request nil)))
  (omnidiff--cleanup-request-resources req))

(defun omnidiff-git--spawn-command (req cmd serial-p on-success)
  "Spawn Git CMD for REQ and invoke ON-SUCCESS with stdout on exit 0."
  (let* ((buf (omnidiff--request-buffer req))
         (default-directory (omnidiff--request-repo-dir req))
         (wrap (when serial-p
                 (omnidiff--build-ext-diff-wrapper
                  (omnidiff--request-bin req)
                  (omnidiff--request-worker-flags req) t)))
         (process-environment
          (if wrap
              (cons (concat "GIT_EXTERNAL_DIFF=" wrap) process-environment)
            process-environment))
         (err-cell (list nil))
         raw-c sproc proc ok)
    (setf (omnidiff--request-failed-event req) nil
          (omnidiff--request-stderr-done req) nil
          (omnidiff--request-err-chunks req) nil)
    (unwind-protect
        (progn
          (setq sproc (omnidiff-git--make-stderr-pipe req buf err-cell)
                proc (make-process
                      :name (buffer-name buf) :buffer nil
                      :connection-type 'pipe
                      :command (if (equal (car cmd) "git")
                                   (cons (omnidiff-git-executable) (cdr cmd))
                                 cmd)
                      :coding (if serial-p 'utf-8-unix 'binary)
                      :stderr sproc :noquery t
                      :filter (lambda (_p chunk)
                                (unless (omnidiff--request-cancelled req)
                                  (push chunk raw-c)))
                      :sentinel
                      (lambda (p ev)
                        (when (memq (process-status p) '(exit signal))
                          (cond
                           ((not (and (omnidiff-git--current-p req)
                                      (eq p (omnidiff--request-proc req))))
                            (when (process-live-p sproc) (delete-process sproc))
                            (omnidiff--cleanup-request-resources req))
                           ((and (eq (process-status p) 'exit)
                                 (zerop (process-exit-status p)))
                            (when (eq sproc (omnidiff--request-stderr-proc req))
                              (setf (omnidiff--request-stderr-proc req) nil))
                            (when (process-live-p sproc) (delete-process sproc))
                            (condition-case err
                                (funcall on-success
                                         (apply #'concat (nreverse raw-c)))
                              (error
                               (omnidiff-git--fail-request
                                req (format "Omnidiff failed: %s"
                                            (error-message-string err))))))
                           (t
                            (setf (omnidiff--request-failed-event req)
                                  (string-trim ev)
                                  (omnidiff--request-err-chunks req)
                                  (car err-cell))
                            (omnidiff-git--report-failure req)))))))
          (setf (omnidiff--request-proc req) proc
                (omnidiff--request-stderr-proc req) sproc)
          (with-current-buffer buf (setq omnidiff--active-request req))
          (setq ok t))
      (unless ok
        (omnidiff-git--cleanup-failed-spawn req buf proc sproc)))
    proc))

(defun omnidiff-git--unchanged-p (path attrs)
  "Check that PATH is still the regular file inspected in ATTRS."
  (let ((now (file-attributes path)))
    (and now
         (null (file-attribute-type now))
         (equal (file-attribute-inode-number now)
                (file-attribute-inode-number attrs))
         (equal (file-attribute-size now) (file-attribute-size attrs))
         (equal (file-attribute-status-change-time now)
                (file-attribute-status-change-time attrs))
         (equal (file-attribute-modification-time now)
                (file-attribute-modification-time attrs)))))

(defun omnidiff-git--cache-key (req entry)
  "Identify the exact inputs to one worker.  Keep live bytes for decoding."
  (pcase-let* (((cl-struct omnidiff--git-entry
                           status path new-path old-mode new-mode
                           old-sha new-sha worktree attributes)
                entry)
               (wave (omnidiff--request-wave req))
               (ctx (omnidiff-git--wave-cache-context wave))
               (before (if (omnidiff--zero-oid-p old-sha)
                           'empty
                         (cons 'oid old-sha)))
               (after
                (cond
                 ((string-prefix-p "D" status) 'empty)
                 ((and (not worktree) (not (omnidiff--zero-oid-p new-sha)))
                  (cons 'oid new-sha))
                 ((and worktree (omnidiff-git--unchanged-p worktree attributes))
                  (let ((raw (with-temp-buffer
                               (set-buffer-multibyte nil)
                               (insert-file-contents-literally
                                worktree nil 0 (file-attribute-size attributes))
                               (buffer-string))))
                    (puthash worktree raw (omnidiff-git--wave-raw wave))
                    (cons 'sha1 (secure-hash 'sha1 raw)))))))
    (when (and ctx after
               (not (equal old-mode "120000"))
               (not (equal new-mode "120000")))
      (list status path new-path old-mode new-mode before after ctx))))

(defun omnidiff-git--worker-file (req job json)
  "Parse worker JSON for JOB in REQ into an `omnidiff-file' and cache it."
  (pcase-let* ((`(,entry . ,args) job)
               ((cl-struct omnidiff--git-entry
                           path new-path old-mode new-mode old-sha new-sha
                           worktree attributes key)
                entry)
               (jd (omnidiff-engine-parse-json json))
               (bytes (omnidiff-git--wave-raw (omnidiff--request-wave req)))
               (on-ready (omnidiff-git--options-on-ready
                          (omnidiff--request-opts req))))
    (when (and worktree (not (omnidiff-git--unchanged-p worktree attributes)))
      (error "%s changed during comparison; refresh the diff" new-path))
    (cl-flet ((source (file id side)
                (unless (omnidiff-json-diff-binary-p jd)
                  (if (equal file "/dev/null")
                      ""
                    (when-let* ((raw (gethash id bytes)))
                      (omnidiff-engine-decode-bytes
                       raw (and side (omnidiff-json-side-encoding side))))))))
      (let ((file (omnidiff-git-file-from-json
                   path (nth 1 args) (nth 4 args) new-path jd
                   old-mode new-mode old-sha new-sha nil nil
                   (source (nth 1 args) old-sha (omnidiff-json-diff-before jd))
                   (source (nth 4 args) (or worktree new-sha)
                           (omnidiff-json-diff-after jd)))))
        (when (and key (<= (+ (length (omnidiff-file-before-source file))
                              (length (omnidiff-file-after-source file)))
                           524288))
          (when (>= (hash-table-count omnidiff-git--semantic-cache) 256)
            (clrhash omnidiff-git--semantic-cache))
          (puthash key (if on-ready (copy-sequence file) file)
                   omnidiff-git--semantic-cache))
        file))))

(defun omnidiff-git--placeholder (entry note)
  "Build a placeholder `omnidiff-file' for ENTRY with diagnostic NOTE."
  (pcase-let (((cl-struct omnidiff--git-entry
                          status old-mode new-mode old-sha new-sha
                          path new-path)
               entry))
    (omnidiff-git--make-error-file
     path
     (if (omnidiff--zero-oid-p old-sha) "/dev/null" path)
     (if (string-prefix-p "D" status) "/dev/null" new-path)
     new-path old-mode new-mode old-sha new-sha note)))

(defsubst omnidiff-git--fill-placeholder-slot (placeholder completed-file)
  "Populate pre-allocated preview PLACEHOLDER struct in place with COMPLETED-FILE."
  (cl-replace placeholder completed-file))

(defun omnidiff-git--evict-raw-cache-if-over-budget (wave batch sizes budget)
  "Clear retained `raw' bytes on WAVE when adding BATCH would exceed BUDGET."
  (when (and budget (> budget 0)
             (> (+ (cl-loop for id in batch sum (gethash id sizes 0))
                   (cl-loop for raw being the hash-values of (omnidiff-git--wave-raw wave)
                            sum (length raw)))
                budget))
    (clrhash (omnidiff-git--wave-raw wave))))

(defun omnidiff-git--record (req entry file)
  "Store completed FILE for ENTRY in REQ and update preview card if shown."
  (let* ((wave (omnidiff--request-wave req))
         (idx (omnidiff--git-entry-index entry))
         (results (omnidiff-git--wave-results wave)))
    (if (not (omnidiff-git--wave-headers wave))
        (aset results idx file)
      (with-current-buffer (omnidiff--request-buffer req)
        (let ((placeholder (aref results idx)))
          (omnidiff-git--fill-placeholder-slot placeholder file)
          (save-restriction
            (widen)
            (omnidiff-git--update-card req idx placeholder)))))
    (cl-incf (omnidiff-git--wave-done-files wave))))

(defun omnidiff-git--finish (req)
  "Complete REQ by either committing the whole diff or ending preview streaming."
  (let ((wave (omnidiff--request-wave req))
        (opts (omnidiff--request-opts req)))
    (if (not (omnidiff-git--wave-headers wave))
        (omnidiff-git--commit
         req (make-omnidiff-diff
              :preamble (omnidiff-git--wave-preamble wave)
              :files (append (omnidiff-git--wave-results wave) nil)))
      (omnidiff--cleanup-request-resources req)
      (with-current-buffer (omnidiff--request-buffer req)
        (setq omnidiff--active-request nil)
        (when (equal (current-message) (omnidiff-git--options-last-msg opts))
          (message nil))
        (run-hooks 'omnidiff-after-diff-hook)))))

(defun omnidiff-git--serial (req)
  "Fall back to serial `GIT_EXTERNAL_DIFF' execution for REQ."
  (omnidiff-git--spawn-command
   req (omnidiff--request-command req) t
   (lambda (raw) (omnidiff-git--commit req raw))))

(defun omnidiff-git--run-cat-batch (req batch wire-cap on-done &optional payload-cap)
  "Fetch checked BATCH for REQ, falling back to serial on wire overflow."
  (condition-case nil
      (omnidiff-git--cat (omnidiff--request-repo-dir req) "--batch"
                         batch on-done wire-cap payload-cap)
    (omnidiff-git-overflow
     (setf (omnidiff--request-cat-overflow req) t)
     (when (omnidiff-git--current-p req)
       (omnidiff-git--serial req)))))

(defun omnidiff-git--take-wave (req)
  "Pop the next group of files whose source bytes fit together in memory."
  (let* ((wave (omnidiff--request-wave req))
         (opts (omnidiff--request-opts req))
         (sizes (omnidiff-git--wave-sizes wave))
         (budget (omnidiff-git--options-budget opts))
         (limit (if (omnidiff-git--wave-headers wave)
                    (omnidiff-git--options-parallelism opts)
                  (omnidiff-git--wave-total-files wave)))
         (bytes 0)
         batch)
    (while (and (> limit 0) (omnidiff-git--wave-pending wave))
      (pcase-let* ((entry (car (omnidiff-git--wave-pending wave)))
                   ((cl-struct omnidiff--git-entry old-sha new-sha attributes)
                    entry)
                   (size (+ (gethash old-sha sizes 0)
                            (gethash new-sha sizes 0)
                            (if attributes (file-attribute-size attributes) 0))))
        (if (and batch budget (> budget 0) (> (+ bytes size) budget))
            (setq limit 0)
          (push (pop (omnidiff-git--wave-pending wave)) batch)
          (cl-incf bytes size)
          (cl-decf limit))))
    (nreverse batch)))

(defun omnidiff-git--prepare-wave (req)
  "Satisfy cache hits and fetch blobs for the next pending wave of REQ."
  (let* ((wave (omnidiff--request-wave req))
         (opts (omnidiff--request-opts req))
         (budget (omnidiff-git--options-budget opts))
         (sizes (omnidiff-git--wave-sizes wave))
         (bfiles (make-hash-table :test #'equal))
         misses)
    (setf (omnidiff-git--wave-raw wave) (make-hash-table :test #'equal))
    (dolist (entry (omnidiff-git--take-wave req))
      (let* ((key (or (omnidiff--git-entry-key entry)
                      (omnidiff-git--cache-key req entry)))
             (hit (and key (gethash key omnidiff-git--semantic-cache))))
        (if hit
            (omnidiff-git--record req entry (copy-sequence hit))
          (setf (omnidiff--git-entry-key entry) key)
          (push entry misses))))
    (when misses
      (setq misses (nreverse misses))
      (pcase-let* ((`(,shas ,targets ,visual) (omnidiff-git--sha-maps misses))
                   (fetch (cl-remove-if-not (lambda (id) (gethash id sizes))
                                            shas))
                   (batches (omnidiff--partition-sha-batches
                             fetch sizes budget)))
        (while (and batches
                    (omnidiff-git--current-p req)
                    (not (omnidiff--request-cat-overflow req)))
          (let ((batch (pop batches)))
            (omnidiff-git--evict-raw-cache-if-over-budget wave batch sizes budget)
            (omnidiff-git--run-cat-batch
             req batch
             (when (and budget (> budget 0)) (+ budget (* 128 (length batch))))
             (lambda (buf)
               (when (omnidiff-git--current-p req)
                 (omnidiff--materialize-cat-batch
                  buf batch targets visual req bfiles)))
             (when (and budget (> budget 0)) budget))))
        (when (and (omnidiff-git--current-p req)
                   (not (omnidiff--request-cat-overflow req)))
          (setf (omnidiff-git--wave-queue wave)
                (omnidiff--prepare-parallel-work req misses bfiles)))))))

(defun omnidiff-git--worker-result (req job proc event chunks)
  "Convert a worker exit to a semantic file or a diagnostic card."
  (if (and (eq (process-status proc) 'exit) (zerop (process-exit-status proc)))
      (condition-case err
          (omnidiff-git--worker-file req job (apply #'concat (nreverse chunks)))
        (error
         (omnidiff-git--placeholder
          (car job)
          (format "omnidiff parse error: %s" (error-message-string err)))))
    (omnidiff-git--placeholder
     (car job) (format "omnidiff failed (%s)" (string-trim event)))))

(defun omnidiff-git--spawn-worker (req job)
  "Launch one async `omnidiff' worker process for JOB in REQ."
  (let* ((wave (omnidiff--request-wave req))
         (default-directory (omnidiff--request-repo-dir req))
         (entry (car job))
         (cmd (cons (omnidiff--request-bin req)
                    (append (omnidiff--request-worker-flags req)
                            (cons "--" (cdr job)))))
         chunks)
    (push
     (make-process
      :name (format "omnidiff-%d" (omnidiff--git-entry-index entry))
      :buffer nil :command cmd :connection-type 'pipe :coding 'utf-8-unix
      :noquery t
      :filter (lambda (_p chunk)
                (unless (omnidiff--request-cancelled req)
                  (push chunk chunks)))
      :sentinel
      (lambda (p ev)
        (when (memq (process-status p) '(exit signal))
          (setf (omnidiff--request-workers req)
                (delq p (omnidiff--request-workers req)))
          (if (not (omnidiff-git--current-p req))
              (omnidiff--cleanup-request-resources req)
            (condition-case err
                (let ((file (omnidiff-git--worker-result req job p ev chunks)))
                  (omnidiff-git--record req entry file)
                  (cl-decf (omnidiff-git--wave-active wave))
                  (omnidiff-git--pump req))
              (error
               (omnidiff-git--fail-request
                req (format "Omnidiff failed: %s"
                            (error-message-string err)))))))))
     (omnidiff--request-workers req))
    (cl-incf (omnidiff-git--wave-active wave))))

(defun omnidiff-git--maybe-report-progress (req)
  "Emit throttled progress message for large multi-file REQ."
  (let* ((wave (omnidiff--request-wave req))
         (opts (omnidiff--request-opts req))
         (now (float-time))
         (total (omnidiff-git--wave-total-files wave)))
    (when (and (>= total 16)
               (>= (- now (omnidiff-git--wave-last-progress-time wave)) 0.35))
      (let ((message-log-max nil)
            (msg (format "Running omnidiff (%s): %d/%d..."
                         (omnidiff--request-label req)
                         (omnidiff-git--wave-done-files wave)
                         total)))
        (setf (omnidiff-git--wave-last-progress-time wave) now
              (omnidiff-git--options-last-msg opts) msg)
        (message "%s" msg)))))

(defun omnidiff-git--schedule-background (req)
  "Commit initial preview cards and queue remaining background entries on timer."
  (let* ((wave (omnidiff--request-wave req))
         (diff (make-omnidiff-diff
                :preamble (omnidiff-git--wave-preamble wave)
                :files (append (omnidiff-git--wave-results wave) nil)))
         (bg (omnidiff-git--wave-background wave)))
    (setf (omnidiff-git--wave-background wave) nil)
    (omnidiff-git--commit req diff t)
    (setf (omnidiff-git--wave-bg-timer wave)
          (run-at-time
           0 nil
           (lambda ()
             (setf (omnidiff-git--wave-bg-timer wave) nil)
             (when (omnidiff-git--current-p req)
               (condition-case err
                   (if (and (omnidiff-git--preflight
                             req bg (omnidiff-git--wave-sizes wave))
                            (omnidiff--request-par-kind req))
                       (omnidiff-git--serial req)
                     (setf (omnidiff-git--wave-pending wave) bg)
                     (omnidiff-git--pump req))
                 (error
                  (omnidiff-git--fail-request
                   req (format "Omnidiff failed: %s"
                               (error-message-string err)))))))))))

(defun omnidiff-git--pump (req)
  "Drain cache hits iteratively.  Only advance waves after the last worker."
  (omnidiff-git--maybe-report-progress req)
  (let ((wave (omnidiff--request-wave req))
        (opts (omnidiff--request-opts req))
        yielded)
    (while (and (not yielded)
                (omnidiff-git--current-p req)
                (not (omnidiff--request-cat-overflow req))
                (zerop (omnidiff-git--wave-active wave))
                (null (omnidiff-git--wave-queue wave)))
      (setf (omnidiff-git--wave-raw wave) nil)
      (cond
       ((omnidiff-git--wave-pending wave)
        (omnidiff-git--prepare-wave req))
       ((omnidiff-git--wave-background wave)
        (omnidiff-git--schedule-background req)
        (setq yielded t))
       (t
        (omnidiff-git--finish req))))
    (while (and (omnidiff-git--current-p req)
                (omnidiff-git--wave-queue wave)
                (< (omnidiff-git--wave-active wave)
                   (omnidiff-git--options-parallelism opts)))
      (omnidiff-git--spawn-worker req (pop (omnidiff-git--wave-queue wave))))))

(defun omnidiff-git--launch-workers (req preamble entries sizes)
  "Start with viewport files, unless the caller needs a complete result."
  (let* ((wave (omnidiff--request-wave req))
         (opts (omnidiff--request-opts req))
         (total (length entries))
         (results (make-vector total nil))
         (preview (and (> total 16) (null (omnidiff-git--options-on-ready opts))))
         (first (min 6 (omnidiff-git--options-parallelism opts)))
         (saved (and preview (omnidiff-git--options-preserve-state opts)
                     (with-current-buffer (omnidiff--request-buffer req)
                       (get-text-property (point) 'omnidiff-file))))
         (bin (omnidiff--request-bin req))
         initial background)
    (setf (omnidiff-git--wave-preamble wave) preamble
          (omnidiff-git--wave-total-files wave) total
          (omnidiff-git--wave-results wave) results
          (omnidiff-git--wave-sizes wave) sizes
          (omnidiff-git--wave-image-blobs wave) (make-hash-table :test #'equal)
          (omnidiff-git--wave-last-progress-time wave) (float-time)
          (omnidiff-git--wave-cache-context wave)
          (unless (bound-and-true-p omnidiff-extra-args)
            (list (omnidiff--request-preset req)
                  (omnidiff-git--options-whole-updates opts)
                  (omnidiff-git--options-paint-reindent-moves opts)
                  (omnidiff--request-repo-dir req)
                  bin
                  (file-attribute-modification-time (file-attributes bin)))))
    (cl-loop for entry in entries for i from 0
             for key = (and preview (not (omnidiff--git-entry-worktree entry))
                            (omnidiff-git--cache-key req entry))
             for hit = (and key (gethash key omnidiff-git--semantic-cache))
             do (setf (omnidiff--git-entry-index entry) i
                      (omnidiff--git-entry-key entry) key)
             (cond
              (hit (omnidiff-git--record req entry (copy-sequence hit)))
              ((or (not preview) (< i first)
                   (equal saved (omnidiff--git-entry-new-path entry)))
               (push entry initial))
              (t
               (aset results i (omnidiff-git--placeholder entry "Loading…"))
               (push entry background))))
    (setf (omnidiff-git--wave-pending wave) (nreverse initial)
          (omnidiff-git--wave-background wave) (nreverse background))
    (omnidiff-git--pump req)))

(defun omnidiff-git--preflight (req entries sizes)
  "Populate SIZES and worktree metadata for ENTRIES; return non-nil on overflow."
  (let* ((dir (omnidiff--request-repo-dir req))
         (budget (omnidiff-git--options-budget (omnidiff--request-opts req)))
         (all-shas (car (omnidiff-git--sha-maps entries)))
         (shas (cl-remove-if (lambda (s) (gethash s sizes)) all-shas))
         (fresh (when shas (omnidiff-git--sizes dir shas)))
         overflow)
    (when fresh
      (maphash (lambda (id sz)
                 (puthash id sz sizes)
                 (when (and budget (> budget 0) (> sz budget))
                   (setq overflow t)))
               fresh))
    (when (and (not overflow) budget (> budget 0))
      (dolist (s all-shas)
        (when (> (gethash s sizes 0) budget)
          (setq overflow t))))
    (dolist (entry entries)
      (pcase-let (((cl-struct omnidiff--git-entry
                              new-mode new-sha status new-path)
                   entry))
        (when (and (not (gethash new-sha sizes))
                   (not (string-prefix-p "D" status))
                   (not (member new-mode '("120000" "160000"))))
          (let* ((path (omnidiff-engine-expand-repo-path new-path dir))
                 (attrs (file-attributes path)))
            (when (and attrs (null (file-attribute-type attrs))
                       (file-regular-p path))
              (if (and budget (> budget 0)
                       (> (file-attribute-size attrs) budget))
                  (setq overflow t)
                (setf (omnidiff--git-entry-worktree entry) path
                      (omnidiff--git-entry-attributes entry) attrs)))))))
    overflow))

(defun omnidiff-git--start-entries (req preamble entries)
  "Preflight viewport entries first for large previews, or all entries otherwise."
  (let* ((opts (omnidiff--request-opts req))
         (total (length entries))
         (preview (and (> total 16) (null (omnidiff-git--options-on-ready opts))))
         (first (min 6 (omnidiff-git--options-parallelism opts)))
         (saved (and preview (omnidiff-git--options-preserve-state opts)
                     (with-current-buffer (omnidiff--request-buffer req)
                       (get-text-property (point) 'omnidiff-file))))
         (check-entries
          (if (not preview)
              entries
            (cl-loop for entry in entries for i from 0
                     when (or (< i first)
                              (equal saved (omnidiff--git-entry-new-path entry)))
                     collect entry)))
         (sizes (make-hash-table :test #'equal :size (max 16 (* 2 total))))
         (budget (omnidiff-git--options-budget opts))
         (cmd (omnidiff--request-command req))
         (direct-wave0
          (and preview
               (or (null budget) (<= budget 0) (>= budget 1048576))
               (not (omnidiff-engine-unstaged-worktree-diff-p cmd))
               (not (equal (nth 2 cmd) "ls-files"))))
         (overflow (if direct-wave0
                       (progn
                         (dolist (s (car (omnidiff-git--sha-maps check-entries)))
                           (puthash s 1 sizes))
                         nil)
                     (omnidiff-git--preflight req check-entries sizes))))
    (when (omnidiff-git--current-p req)
      (if (and overflow (omnidiff--request-par-kind req))
          (omnidiff-git--serial req)
        (omnidiff-git--launch-workers req preamble entries sizes)))))

(defun omnidiff-git--start-parallel (req raw-meta)
  "Parse RAW-META and dispatch parallel workers or serial fallback for REQ."
  (let ((parsed (omnidiff--parse-raw-git-entries
                 raw-meta (omnidiff--request-par-kind req))))
    (if (eq parsed 'fallback-serial)
        (omnidiff-git--serial req)
      (omnidiff-git--start-entries req (car parsed) (cdr parsed)))))

(defun omnidiff-git--untracked (request raw)
  "Compare the NUL-delimited untracked files in RAW against /dev/null.
Use the same bounded worker pool as an ordinary Git request."
  (let* ((dir (omnidiff--request-repo-dir request))
         (entries
          (cl-loop for name in (split-string raw "\0" t)
                   for path = (decode-coding-string name 'utf-8-unix)
                   for full = (omnidiff-engine-expand-repo-path path dir)
                   when (or (file-symlink-p full) (file-regular-p full))
                   collect (make-omnidiff--git-entry
                            :status "A" :path path :new-path path
                            :new-sha (make-string 40 ?0)
                            :new-mode (if (file-symlink-p full)
                                          "120000"
                                        "100644")))))
    (omnidiff-git--start-entries request nil entries)))

(cl-defun omnidiff-run (buffer command &optional label repo-dir preset
                               &key status-message preserve-state-p auto-open
                               on-ready navigation
                               (whole-updates omnidiff-whole-updates)
                               (paint-reindent-moves omnidiff-paint-reindent-moves))
  "Run Git COMMAND with OmniDiff in BUFFER.
ON-READY may consume the resulting BUFFER and diff before presentation.
NAVIGATION supplies file-specific callbacks when opening Dual."
  (let* ((bin (or (executable-find omnidiff-executable)
                  (user-error "Cannot find %s in exec-path" omnidiff-executable)))
         (dir (or repo-dir
                  (locate-dominating-file default-directory ".git")
                  default-directory))
         (default-directory dir)
         (apreset (or preset omnidiff-default-preset))
         (awhole (and whole-updates t))
         (areind (and paint-reindent-moves t))
         (alabel (or label "diff"))
         (flags (omnidiff-engine-build-args apreset awhole areind))
         (par (omnidiff--git-parallel-spec command))
         (smsg (or status-message (format "Running omnidiff (%s)..." alabel)))
         req)
    (with-current-buffer buffer
      (when omnidiff-git-ensure-mode-function
        (funcall omnidiff-git-ensure-mode-function))
      (omnidiff-git-cancel-request)
      (setq req (make-omnidiff--request
                 :id (cl-incf omnidiff--request-id)
                 :buffer buffer :bin bin :worker-flags flags
                 :command command :par-kind (car par)
                 :label alabel :repo-dir dir :preset apreset
                 :opts (make-omnidiff-git--options
                        :whole-updates awhole
                        :paint-reindent-moves areind
                        :auto-open auto-open
                        :on-ready on-ready
                        :navigation navigation
                        :preserve-state (and preserve-state-p t)
                        :last-msg smsg))))
    (prog1
        (cond
         ((and (equal (car command) "git") (equal (nth 2 command) "ls-files"))
          (omnidiff-git--spawn-command
           req command nil (lambda (raw) (omnidiff-git--untracked req raw))))
         (par
          (omnidiff-git--spawn-command
           req (cdr par) nil (lambda (m) (omnidiff-git--start-parallel req m))))
         (t
          (omnidiff-git--spawn-command
           req command t (lambda (r) (omnidiff-git--commit req r)))))
      (message "%s" smsg))))

(provide 'omnidiff-git)
;;; omnidiff-git.el ends here
