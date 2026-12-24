;;; omnidiff-container.el --- On-demand archive and PDF inspection -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz | GPL-3.0-or-later

;;; Commentary:
;; Keep member extraction and page rendering out of ordinary source reviews.

;;; Code:

(require 'omnidiff)

(declare-function omnidiff-core-archive-extract "omnidiff-core"
                  (before-path after-path key max-bytes))

(defconst omnidiff--archive-extract-py
  (concat
   "import bz2,gzip,lzma,os,sys,tarfile,zipfile\n"
   "def norm(s):\n"
   " while s.startswith('./'): s=s[2:]\n"
   " return s.lstrip('/')\n"
   "def pick(xs,fn,k):\n"
   " nk=norm(k)\n"
   " return (next((x for x in xs if fn(x)==k),None)"
   " or next((x for x in xs if norm(fn(x))==nk),None))\n"
   "def dump(fp,dst,lim,sz=0):\n"
   " if lim>0 and sz>lim: sys.exit(3)\n"
   " n=0\n"
   " try:\n"
   "  with open(dst,'wb') as o:\n"
   "   while (c:=fp.read(65536)):\n"
   "    n+=len(c)\n"
   "    if lim>0 and n>lim: sys.exit(3)\n"
   "    o.write(c)\n"
   " except BaseException:\n"
   "  try: os.unlink(dst)\n"
   "  except OSError: pass\n"
   "  raise\n"
   "def ext(s,k,d,l):\n"
   " if not s or s=='/dev/null' or not os.path.isfile(s): return\n"
   " if zipfile.is_zipfile(s):\n"
   "  with zipfile.ZipFile(s) as z:\n"
   "   if (i:=pick(z.infolist(),lambda x:x.filename,k)) and not i.is_dir():\n"
   "    with z.open(i) as f: dump(f,d,l,i.file_size)\n"
   "  return\n"
   " try:\n"
   "  if tarfile.is_tarfile(s):\n"
   "   with tarfile.open(s,'r:*') as t:\n"
   "    m=pick(t.getmembers(),lambda x:x.name,k)\n"
   "    if m and m.isfile() and (f:=t.extractfile(m)):\n"
   "     with f: dump(f,d,l,m.size)\n"
   "   return\n"
   " except tarfile.TarError: pass\n"
   " with open(s,'rb') as f: h=f.read(6)\n"
   " op=(gzip.open if h[:2]==b'\\x1f\\x8b' else bz2.open if h[:3]==b'BZh' else\n"
   "     lzma.open if h==b'\\xfd7zXZ\\x00' or s.endswith(('.xz','.lzma')) else None)\n"
   " if op:\n"
   "  with op(s,'rb') as f: dump(f,d,l)\n"
   "a=sys.argv; l=int(a[6]) if len(a)>6 else 0\n"
   "ext(a[1],a[3],a[4],l); ext(a[2],a[3],a[5],l)\n")
  "Python 3 script extracting one archive member from BEFORE and AFTER files.")

(defun omnidiff-container--safe-member-paths (file key tmpdir)
  "Create and validate `(BEFORE-OUT AFTER-OUT)' extraction paths under TMPDIR."
  (let* ((hint (if (string= key "(content)")
                   (file-name-sans-extension
                    (file-name-nondirectory (omnidiff-file-target-path file)))
                 key))
         (clean (replace-regexp-in-string
                 "[\\\\/\x00]" "_" (omnidiff-engine-sanitize-filename-hint hint)))
         (base (cond ((member clean '("" "." "..")) "member")
                     ((string-prefix-p "~" clean)
                      (concat "_" (substring clean 1)))
                     (t clean))))
    (mapcar (lambda (side)
              (let* ((dir (expand-file-name side tmpdir))
                     (out (expand-file-name (concat "./" base) dir)))
                (make-directory dir t)
                (unless (and (string-prefix-p (file-name-as-directory dir) out)
                             (file-in-directory-p out dir))
                  (user-error "Refusing unsafe archive member path `%s'" key))
                out))
            '("before" "after"))))

(defun omnidiff-container--write-binary-file (bytes path)
  "Write unibyte string BYTES to PATH without conversion or fsync."
  (let ((coding-system-for-write 'no-conversion)
        (write-region-inhibit-fsync t)
        (file-name-handler-alist nil))
    (write-region bytes nil path nil 'silent)))

(defun omnidiff-container--too-large-error (key max-b)
  "Signal size-limit `user-error' for archive member KEY exceeding MAX-B."
  (user-error
   (concat "Archive member `%s' exceeds extraction size limit "
           "(%s; see `omnidiff-archive-extract-max-bytes') "
           "— use M-x omnidiff-open-in-tui")
   key (file-size-human-readable max-b)))

(defun omnidiff-container--extract-archive-native (native-res key bo ao)
  "Write NATIVE-RES bytes to BO/AO and return `(EB EA B-BYTES A-BYTES)'."
  (let ((b-bytes (car native-res))
        (a-bytes (cdr native-res)))
    (when (and (null b-bytes) (null a-bytes))
      (user-error "Could not extract member `%s' from archive" key))
    (when b-bytes (omnidiff-container--write-binary-file b-bytes bo))
    (when a-bytes (omnidiff-container--write-binary-file a-bytes ao))
    (list (if b-bytes bo "/dev/null")
          (if a-bytes ao "/dev/null")
          b-bytes a-bytes)))

(defun omnidiff-container--extract-archive-python (py sides key max-b bo ao)
  "Extract archive member KEY via Python 3 fallback; return `(EB EA)'."
  (let* ((exe (or py (executable-find "python3")
                  (user-error
                   (concat "python3 is required to inspect archive members "
                           "(or use M-x omnidiff-open-in-tui)"))))
         (rc (call-process exe nil nil nil "-c" omnidiff--archive-extract-py
                           (car sides) (cdr sides) key bo ao
                           (number-to-string max-b))))
    (cond
     ((and (integerp rc) (= rc 3))
      (omnidiff-container--too-large-error key max-b))
     ((not (and (integerp rc) (zerop rc)))
      (user-error "Failed to extract archive member `%s'" key)))
    (let ((eb (if (file-exists-p bo) bo "/dev/null"))
          (ea (if (file-exists-p ao) ao "/dev/null")))
      (when (and (equal eb "/dev/null") (equal ea "/dev/null"))
        (user-error "Could not extract member `%s' from archive" key))
      (list eb ea))))

(defun omnidiff--drilldown-archive-member (file key repo-dir cmd)
  "Extract archive member KEY from FILE and open the appropriate diff viewer."
  (when (or (not (stringp key)) (string-search "\x00" key))
    (user-error "Invalid archive member key"))
  (let* ((native-p (and (omnidiff-engine-core-available-p)
                        (fboundp 'omnidiff-core-archive-extract)))
         (py (unless native-p
               (or (executable-find "python3")
                   (user-error
                    (concat "python3 is required to inspect archive members "
                            "(or use M-x omnidiff-open-in-tui)")))))
         (max-b (if (and (integerp omnidiff-archive-extract-max-bytes)
                         (>= omnidiff-archive-extract-max-bytes 0))
                    omnidiff-archive-extract-max-bytes
                  (* 64 1024 1024))))
    (omnidiff-engine-with-tmpdir (tmpdir keep "omnidiff-archive-")
      (pcase-let* ((sides (omnidiff--materialize-sides file repo-dir tmpdir cmd))
                   (`(,bo ,ao) (omnidiff-container--safe-member-paths
                                file key tmpdir))
                   (native-res (when native-p
                                 (omnidiff-core-archive-extract
                                  (car sides) (cdr sides) key max-b)))
                   (`(,eb ,ea ,b-bytes ,a-bytes)
                    (cond
                     ((eq native-res 'too-large)
                      (omnidiff-container--too-large-error key max-b))
                     ((consp native-res)
                      (omnidiff-container--extract-archive-native
                       native-res key bo ao))
                     (t
                      (append (omnidiff-container--extract-archive-python
                               py sides key max-b bo ao)
                              '(nil nil)))))
                   (preset (omnidiff-git-effective-preset))
                   (whole (omnidiff-git-effective-whole-updates))
                   (reindent (omnidiff-git-effective-paint-reindent-moves))
                   (jdiff (omnidiff-engine-run-pair eb ea preset nil whole reindent))
                   (text-p (and (consp native-res)
                                (not (or (omnidiff-json-diff-picture jdiff)
                                         (omnidiff-json-diff-container jdiff)
                                         (omnidiff-json-diff-binary-p jdiff)))))
                   (b-src (when (and text-p b-bytes)
                            (omnidiff-engine-decode-bytes
                             b-bytes (omnidiff-json-side-encoding
                                      (omnidiff-json-diff-before jdiff)))))
                   (a-src (when (and text-p a-bytes)
                            (omnidiff-engine-decode-bytes
                             a-bytes (omnidiff-json-side-encoding
                                      (omnidiff-json-diff-after jdiff)))))
                   (res (omnidiff--open-pair
                         eb ea jdiff
                         :before-source b-src :after-source a-src
                         :display-path (format "%s :: %s"
                                               (omnidiff-file-target-path file) key)
                         :before-label (if (equal eb "/dev/null")
                                           "/dev/null"
                                         (format "%s (before)" key))
                         :after-label (if (equal ea "/dev/null")
                                          "/dev/null"
                                        (format "%s (after)" key))
                         :dir repo-dir :preset preset
                         :whole-updates whole
                         :paint-reindent-moves reindent
                         :owned-tmpdir tmpdir)))
        (setq keep t)
        res))))

(defun omnidiff-container--pdf-file-p (file)
  "Return non-nil when FILE's container metadata describes a PDF document."
  (when-let* ((cont (omnidiff-engine-file-container file)))
    (cl-every
     (lambda (side)
       (let ((fmt (and (omnidiff-json-container-side-p side)
                       (downcase (string-trim
                                  (or (omnidiff-json-container-side-format side)
                                      ""))))))
         (or (null fmt) (string-empty-p fmt)
             (string= fmt "pdf")
             (string-prefix-p "pdf " fmt)
             (string-prefix-p "pdf/" fmt))))
     (list (omnidiff-json-container-before cont)
           (omnidiff-json-container-after cont)))))

(defun omnidiff-container--rasterize-pdf-side (pdf tag tmpdir page-str pdftoppm mutool)
  "Rasterize PAGE-STR of PDF into TMPDIR/TAG.png and return its path or /dev/null."
  (cl-flet ((has-bytes (p)
              (and (file-exists-p p)
                   (> (or (file-attribute-size (file-attributes p)) 0) 0))))
    (let ((out (expand-file-name (concat tag ".png") tmpdir)))
      (when (and (stringp pdf) (not (equal pdf "/dev/null")) (file-exists-p pdf))
        (let* ((abs (expand-file-name
                     (if (string-prefix-p "~" pdf) (concat "./" pdf) pdf)))
               (pfx (expand-file-name tag tmpdir))
               (rc (if pdftoppm
                       (call-process pdftoppm nil nil nil
                                     "-png" "-r" "150"
                                     "-f" page-str "-l" page-str
                                     "-singlefile" abs pfx)
                     (call-process mutool nil nil nil
                                   "draw" "-F" "png" "-r" "150"
                                   "-o" out abs page-str))))
          (unless (and (integerp rc) (zerop rc) (has-bytes out))
            (when (file-exists-p out)
              (ignore-errors (delete-file out))))))
      (if (has-bytes out) out "/dev/null"))))

(defun omnidiff--drilldown-pdf-page (file key repo-dir cmd)
  "Rasterize PDF page identified by KEY in FILE and open visual image diff."
  (let* ((pdf-p (omnidiff-container--pdf-file-p file))
         (page (when (and pdf-p (stringp key))
                 (let ((case-fold-search t))
                   (when (string-match
                          "\\`\\(?:page[[:space:]_-]+\\)?\\([0-9]+\\)\\'" key)
                     (string-to-number (match-string 1 key))))))
         (pdftoppm (executable-find "pdftoppm"))
         (mutool (executable-find "mutool")))
    (cond
     ((not pdf-p)
      (message "Document member `%s' — M-x omnidiff-open-in-tui for native inspection"
               key))
     ((not (and (integerp page) (> page 0)))
      (message "PDF member `%s' — M-x omnidiff-open-in-tui for native inspection"
               key))
     ((not (or pdftoppm mutool))
      (message (concat "PDF page preview requires `pdftoppm' (poppler) or "
                       "`mutool' (mupdf); use M-x omnidiff-open-in-tui")))
     (t
      (let ((ps (number-to-string page)))
        (omnidiff-engine-with-tmpdir (tmpdir keep "omnidiff-pdf-")
          (let* ((sides (omnidiff--materialize-sides file repo-dir tmpdir cmd))
                 (eb (omnidiff-container--rasterize-pdf-side
                      (car sides) "before" tmpdir ps pdftoppm mutool))
                 (ea (omnidiff-container--rasterize-pdf-side
                      (cdr sides) "after" tmpdir ps pdftoppm mutool)))
            (when (and (equal eb "/dev/null") (equal ea "/dev/null"))
              (user-error "Could not rasterize PDF page %d" page))
            (let* ((disp (format "%s (page %d)"
                                 (omnidiff-file-target-path file) page))
                   (pic (omnidiff-json-diff-picture
                         (omnidiff-engine-run-pair eb ea)))
                   (buf (omnidiff--open-solo
                         (omnidiff-image-make-file-from-paths eb ea pic disp)
                         disp repo-dir tmpdir)))
              (setq keep t)
              buf))))))))

(provide 'omnidiff-container)
;;; omnidiff-container.el ends here
