;;; omnidiff-core-test.el --- Check the optional native operations -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Run in batch after building the sibling dynamic module.  Python and
;; ImageMagick are reference implementations, not native dependencies.

;;; Code:

(require 'ert)
(require 'bindat)
(require 'cl-lib)
(require 'omnidiff-test-helper)
(require 'omnidiff-container)
(require 'omnidiff-image)
(require 'omnidiff-core "omnidiff-core.el")

(ert-deftest omnidiff-core-test/loader ()
  (when (and (bound-and-true-p module-file-suffix)
             (file-exists-p (expand-file-name (concat "omnidiff-core" module-file-suffix)
                                              omnidiff-test--pkg-dir)))
    (should (omnidiff-core-available-p)))
  (dolist (fn '(omnidiff-core-lcs omnidiff-core-image-spotlight
                omnidiff-core-image-mask omnidiff-core-archive-extract
                omnidiff-core-base64))
    (should (eq (fboundp fn) (omnidiff-core-available-p)))))

(ert-deftest omnidiff-core-test/base64 ()
  (skip-unless (omnidiff-core-available-p))
  (dolist (n '(0 1 2 3 4 5 6 7 1023 1024 1025 100003))
    (let ((s (make-string n 0)))
      (dotimes (i n) (aset s i (logand (* (1+ i) 131) #xff)))
      (setq s (string-as-unibyte s))
      (should (equal (omnidiff-core-base64 s) (base64-encode-string s t))))))

(ert-deftest omnidiff-core-test/lcs ()
  (skip-unless (omnidiff-core-available-p))
  (should (equal (omnidiff-core-lcs ["a" "b"] ["b" "a"]) '((1 . 0))))
  (should (equal (omnidiff-core-lcs ["p" "a" "b" "s"] ["p" "b" "a" "s"] 3)
                 '((0 . 0) (3 . 3))))
  (let ((vectors (list [] [""] ["a"] ["b"] ["a" "a"] ["a" "b"] ["b" "a"]
                       ["p" "b" "b" "a" "s"] ["p" "a" "b" "s"]
                       ["中" "a\0b" "é" "中"] ["a\0c" "中" "a\0b" "é"]
                       (vector (unibyte-string 195 169) "é" (propertize "a" 'face 'bold)))))
    (dolist (a vectors)
      (dolist (b vectors)
        (dolist (limit (list nil -1 0 1 4 12 25 (ash 1 70)))
          (should (equal (omnidiff-core-lcs a b limit)
                         (omnidiff-engine--elisp-lcs a b limit))))))))

(defun omnidiff-core-test--magick (input &rest args)
  "Send INPUT to ImageMagick with ARGS and return its binary output."
  (unless (executable-find "magick") (ert-skip "ImageMagick is not installed"))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (when input (insert input))
    (let ((coding-system-for-read 'no-conversion) (coding-system-for-write 'no-conversion))
      (should (zerop (apply #'call-process-region (point-min) (point-max) "magick" t t nil args))))
    (buffer-string)))

(defun omnidiff-core-test--pixels (png width height)
  "Decode PNG with ImageMagick and check its WIDTH and HEIGHT."
  (should (and (stringp png) (not (multibyte-string-p png))))
  (should (string-prefix-p omnidiff-image--png-magic png))
  (let ((size (bindat-unpack (bindat-type (w uint 32) (h uint 32)) png 16)))
    (should (= width (alist-get 'w size)))
    (should (= height (alist-get 'h size))))
  (should (equal (substring png 24 26) (unibyte-string 8 6)))
  (let ((rgba (omnidiff-core-test--magick png "png:-" "-depth" "8" "rgba:-")))
    (should (= (length rgba) (* width height 4)))
    rgba))

(defun omnidiff-core-test--pixel (rgba width x y)
  (let ((i (* 4 (+ x (* width y))))) (substring rgba i (+ i 4))))

(ert-deftest omnidiff-core-test/spotlight-rgba ()
  (skip-unless (omnidiff-core-available-p))
  (let* ((base omnidiff-test--png-rgba-base-4x4)
         (gray (unibyte-string 59 59 59 128))
         (tint (unibyte-string 155 89 42 200)))
    ;; Check all pixels, not just the two corners of the reference test.
    (dolist (case (list (list base gray) (list omnidiff-test--png-rgba-alpha-4x4 tint)
                        (list omnidiff-test--png-rgba-rgb-4x4 (unibyte-string 210 89 42 128))))
      (let ((rgba (omnidiff-core-test--pixels
                   (omnidiff-core-image-spotlight base (car case) 'spotlight t 0) 4 4)))
        (dotimes (i 16) (should (equal (omnidiff-core-test--pixel rgba 4 i 0) (cadr case))))))
    (let ((part (omnidiff-core-test--pixels
                 (omnidiff-core-image-spotlight base omnidiff-test--png-rgba-partial-alpha-4x4
                                                 'spotlight t 0) 4 4)))
      (should (equal (omnidiff-core-test--pixel part 4 0 0) tint))
      (should (equal (omnidiff-core-test--pixel part 4 3 3) gray)))
    (let* ((a (omnidiff-core-test--magick nil "-size" "4x4" "xc:rgba(128,64,32,0.8)" "PNG32:-"))
           (pair (omnidiff-core-image-spotlight base a 'spotlight-sbs t 0)))
      (should (equal (substring (omnidiff-core-test--pixels (car pair) 4 4) 0 4)
                     (unibyte-string 148 83 39 128)))
      (should (equal (substring (omnidiff-core-test--pixels (cdr pair) 4 4) 0 4)
                     (unibyte-string 148 83 39 204))))))

(ert-deftest omnidiff-core-test/transparent-contours ()
  (skip-unless (omnidiff-core-available-p))
  (let ((b (omnidiff-core-test--magick nil "-size" "6x6" "xc:none" "PNG32:-"))
        (a (omnidiff-core-test--magick nil "-size" "6x6" "xc:none" "-fill" "red"
                                      "-draw" "rectangle 2,2 3,3" "PNG32:-")))
    (dolist (dark '(t nil))
      (let* ((pair (omnidiff-core-image-spotlight b a 'spotlight-sbs dark 0))
             (before (omnidiff-core-test--pixels (car pair) 6 6))
             (after (omnidiff-core-test--pixels (cdr pair) 6 6))
             (edge (if dark (unibyte-string 245 190 107 #x59) (unibyte-string 180 83 9 #x66))))
        (should (zerop (aref before 3)))
        (should (zerop (aref (omnidiff-core-test--pixel before 6 2 2) 3)))
        (let ((center (omnidiff-core-test--pixel after 6 2 2)))
          (should (= (aref center 3) 255))
          (should (> (aref center 0) (aref center 2))))
        (dolist (rgba (list before after))
          (should (equal (omnidiff-core-test--pixel rgba 6 1 2) edge))
          (should (zerop (aref (omnidiff-core-test--pixel rgba 6 1 1) 3)))
          (should (zerop (aref (omnidiff-core-test--pixel rgba 6 0 2) 3))))))))

(ert-deftest omnidiff-core-test/mask-fuzz-and-failure ()
  (skip-unless (omnidiff-core-available-p))
  (let ((b omnidiff-test--png-rgba-base-4x4) (a omnidiff-test--png-rgba-alpha-4x4))
    (dolist (bad (list "" "bad data" (substring b 0 -1) omnidiff-test--png-wide-4x2))
      (should-not (omnidiff-core-image-spotlight b bad 'spotlight-sbs nil 0))
      (should-not (omnidiff-core-image-mask bad a t "#ff00aa" 0)))
    (should-not (omnidiff-core-image-spotlight b a 'unknown nil 0))
    (should-not (omnidiff-core-image-mask b a t "#gg00aa" 0))
    (dolist (fuzz '(0 28 29 100))
      (let ((p (omnidiff-core-test--pixels (omnidiff-core-image-mask b a t "#aBc001" fuzz) 4 4)))
        (should (equal (substring p 0 4) (if (< fuzz 29) (unibyte-string 171 192 1 255)
                                         (unibyte-string 52 34 31 236))))))))

(defun omnidiff-core-test--read (path)
  (when (file-exists-p path)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally path)
      (buffer-string))))

(defun omnidiff-core-test--reference (b a style dark fuzz)
  "Run the production spotlight command synchronously on B and A."
  (omnidiff-test--with-temp-dir dir
    (let ((before (expand-file-name "before.png" dir))
          (after (expand-file-name "after.png" dir)))
      (omnidiff-test--write-bin before b)
      (omnidiff-test--write-bin after a)
      (cl-letf (((symbol-function 'omnidiff-image--spawn-magick-worker)
                 (lambda (&rest args)
                   (let ((cmd (funcall (nth 11 args) dir before after)))
                     (should (zerop (apply #'call-process (car cmd) nil nil nil (cdr cmd))))
                     (funcall (nth 12 args) 0 dir)))))
        (omnidiff-image--start-magick-spotlight nil nil b 'png a 'png style dark fuzz nil)))))

(ert-deftest omnidiff-core-test/live-spotlight ()
  (skip-unless (and (omnidiff-core-available-p) (executable-find "magick")))
  (let ((b omnidiff-test--png-rgba-base-4x4))
    (dolist (a (list b omnidiff-test--png-rgba-alpha-4x4 omnidiff-test--png-rgba-rgb-4x4
                     omnidiff-test--png-rgba-partial-alpha-4x4))
      (let ((reference (omnidiff-core-test--pixels (omnidiff-core-test--reference b a 'spotlight t 0) 4 4))
            (actual (omnidiff-core-test--pixels (omnidiff-core-image-spotlight b a 'spotlight t 0) 4 4)))
        (should (equal reference actual))))))

(defconst omnidiff-core-test--pngs
  "import os, struct, sys, zlib
os.chdir(sys.argv[1])
def u32(n): return struct.pack('>I',n)
def chunk(k,d): return u32(len(d))+k+d+u32(zlib.crc32(k+d))
def png(name,kind,rows,extra=b''):
 data=zlib.compress(b''.join(rows))
 with open(name,'wb') as f:
  f.write(b'\\x89PNG\\r\\n\\x1a\\n'+chunk(b'IHDR',u32(7)+u32(5)+bytes([8,kind,0,0,0]))+extra+
          chunk(b'IDAT',data[:5])+chunk(b'IDAT',data[5:])+chunk(b'IEND',b''))
def predict(f,a,b,c):
 p=a+b-c
 return [0,a,b,(a+b)//2,min([a,b,c],key=lambda x:abs(x-p))][f]
for kind,channels in [(0,1),(2,3),(3,1),(4,2),(6,4)]:
 extra=b''
 if kind==3: extra=chunk(b'PLTE',bytes([10,10,10,80,80,80]))+chunk(b'tRNS',bytes([128,255]))
 rows=[]; expected=[]; prev=bytes(7*channels)
 for f in range(5):
  raw=[]; rgba=[]
  for x in range(7):
   i=(x+f)%2; g=[10,80][i]; a=[128,255][i] if kind in [3,4,6] else 255
   raw.extend({0:[g],2:[g,g,g],3:[i],4:[g,a],6:[g,g,g,a]}[kind])
   rgba.extend([g,g,g,a])
  delta=[(v-predict(f,raw[j-channels] if j>=channels else 0,prev[j],prev[j-channels] if j>=channels else 0))%256 for j,v in enumerate(raw)]
  rows.append(bytes([f]+delta)); prev=raw; expected.append(bytes([0]+rgba))
 png('input'+str(kind),kind,rows,extra); png('reference'+str(kind),6,expected)
")

(ert-deftest omnidiff-core-test/png-formats-and-filters ()
  (skip-unless (and (omnidiff-core-available-p) (executable-find "python3")))
  (omnidiff-test--with-temp-dir dir
    (should (zerop (call-process "python3" nil nil nil "-c" omnidiff-core-test--pngs dir)))
    (dolist (kind '(0 2 3 4 6))
      (let* ((input (omnidiff-core-test--read (expand-file-name (format "input%d" kind) dir)))
             (ref (omnidiff-core-test--read (expand-file-name (format "reference%d" kind) dir)))
             (png (omnidiff-core-image-spotlight ref ref 'spotlight nil 0)))
        (should (stringp png))
        (should (equal (omnidiff-core-image-spotlight ref input 'spotlight nil 0) png))
        (aset input 32 (logxor 1 (aref input 32)))
        (should-not (omnidiff-core-image-spotlight ref input 'spotlight nil 0))))))

(ert-deftest omnidiff-core-test/imageio ()
  (skip-unless (and (omnidiff-core-available-p) (eq system-type 'darwin)))
  (dolist (type '("JPEG:-" "BMP:-" "TIFF:-" "GIF:-" "PNG64:-"))
    (let* ((input (omnidiff-core-test--magick nil "-size" "5x3" "xc:red" type))
           (png (omnidiff-core-image-spotlight input input 'spotlight nil 0))
           (pixels (omnidiff-core-test--pixels png 5 3)))
      (should (= (aref pixels 0) (aref pixels 1) (aref pixels 2)))
      (should (= (aref pixels 3) 255)))))

(defconst omnidiff-core-test--archives
  "import gzip, io, os, sys, tarfile, zipfile
os.chdir(sys.argv[1])
for name, method in [('before.docx',0), ('after.jar',8), ('bzip.zip',12)]:
 with zipfile.ZipFile(name,'w',compression=method) as z:
  z.comment=b'c'*65535
  for key,data in [('././item',b'first'),('item',b'\\x00\\xffok'),('/dir/empty',b''),('dir/',b''),('中文',b'ok')]: z.writestr(key,data)
for name,mode,fmt in [('pax.tar','w',tarfile.PAX_FORMAT), ('long.tgz','w:gz',tarfile.GNU_FORMAT)]:
 with tarfile.open(name,mode,format=fmt) as t:
  for key,data in [('././item',b'first'),('item',b'\\x00\\xffok'),('long/'+'a'*150,b'long path'),('empty',b'')]:
   info=tarfile.TarInfo(key); info.size=len(data); t.addfile(info,io.BytesIO(data))
with gzip.open('single.gz','wb') as g: g.write(b'abc'*1000)
with open('invalid.bz2','wb') as g: g.write(b'BZh')
with open('zip64.zip','wb') as g: g.write(b'PK\\x05\\x06'+b'\\0'*4+b'\\xff'*12+b'\\0'*2)
with zipfile.ZipFile('forced.zip','w') as z:
 with z.open('item','w',force_zip64=True) as f: f.write(b'x')
")

(ert-deftest omnidiff-core-test/archives ()
  (skip-unless (and (omnidiff-core-available-p) (executable-find "python3")))
  (omnidiff-test--with-temp-dir dir
    (should (zerop (call-process "python3" nil nil nil "-c" omnidiff-core-test--archives dir)))
    (cl-flet ((file (s) (expand-file-name s dir)))
      (dolist (case `(("before.docx" "after.jar" "item" 4)
                      ("before.docx" "after.jar" "item" 3)
                      ("before.docx" "after.jar" "/item" 0)
                      ("before.docx" "after.jar" "dir/empty" 1)
                      ("before.docx" "after.jar" "dir/" 0)
                      ("before.docx" "after.jar" "中文" 2)
                      ("pax.tar" "long.tgz" "item" 4)
                      ("pax.tar" "long.tgz" "empty" 0)
                      ("pax.tar" "long.tgz" ,(concat "long/" (make-string 150 ?a)) 9)
                      ("pax.tar" "long.tgz" ,(concat "long/" (make-string 150 ?a)) 8)
                      ("missing" "single.gz" "(content)" 3000)
                      ("single.gz" "/dev/null" "(content)" 2999)
                      ("single.gz" "missing" "(content)" 5)
                      ("pax.tar" "after.jar" "missing" 0)))
        (pcase-let* ((`(,left ,right ,key ,max) case)
                     (b (file left)) (a (file right))
                     (bo (make-temp-name (file "b"))) (ao (make-temp-name (file "a")))
                     (rc (call-process "python3" nil nil nil "-c" omnidiff--archive-extract-py
                                       b a key bo ao (number-to-string max)))
                     (native (omnidiff-core-archive-extract b a key max)))
          (should (memq rc '(0 3)))
          (should (equal native (if (= rc 3) 'too-large
                                  (cons (omnidiff-core-test--read bo) (omnidiff-core-test--read ao)))))
          (when (consp native)
            (should-not (multibyte-string-p (car native)))
            (should-not (multibyte-string-p (cdr native))))))
      (dolist (path '("bzip.zip" "invalid.bz2" "zip64.zip" "forced.zip"))
        (should (eq (omnidiff-core-archive-extract (file path) nil "item" 0) 'unsupported)))
      (should (equal (omnidiff-core-archive-extract nil "/dev/null" "item" 1) '(nil . nil))))))

(ert-deftest omnidiff-core-test/spotlight-sbs-time ()
  "Time complete calls, including both PNG outputs, excluding fixture setup."
  (skip-unless (omnidiff-core-available-p))
  (cl-flet ((image (color)
              (omnidiff-core-test--magick nil "-size" "1600x1000" "xc:#808080" "-fill" color
                                          "-draw" "rectangle 400,300 610,510" "PNG32:-")))
    (let* ((b (image "#ff1234")) (a (image "#123456"))
           (gc-cons-threshold most-positive-fixnum)
           (warm (omnidiff-core-image-spotlight b a 'spotlight-sbs t 0)) times)
      (should (consp warm))
      (should-not (equal (car warm) (cdr warm)))
      (dotimes (_ 7)
        (let* ((start (current-time)) (out (omnidiff-core-image-spotlight b a 'spotlight-sbs t 0)))
          (push (* 1000 (float-time (time-since start))) times)
          (should (equal out warm))))
      (setq times (sort times #'<))
      (message "1600x1000 spotlight-sbs in ms, median %.3f, sorted samples %S" (nth 3 times) times)
      (should (< (nth 3 times) 10.0))
      (let ((left (omnidiff-core-test--pixels (car warm) 1600 1000))
            (right (omnidiff-core-test--pixels (cdr warm) 1600 1000)))
        (should (equal (substring left 0 4) (substring right 0 4)))
        (should-not (equal (omnidiff-core-test--pixel left 1600 500 400)
                           (omnidiff-core-test--pixel right 1600 500 400)))))))

(provide 'omnidiff-core-test)
;;; omnidiff-core-test.el ends here
