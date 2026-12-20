;;; omnidiff-media.el --- Lightweight media detection for OmniDiff -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz | GPL-3.0-or-later
;;; Commentary:
;; Classify and budget visual blobs without loading the image renderer.
;;; Code:

(require 'omnidiff-engine)

(defcustom omnidiff-image-preview-svg t
  "Render a collapsible preview above SVG XML diffs."
  :type 'boolean :group 'omnidiff)
(defcustom omnidiff-image-max-bytes (* 16 1024 1024)
  "Maximum compressed byte size auto-loaded per side."
  :type 'natnum :group 'omnidiff)
(defcustom omnidiff-image-auto-load-limit 12
  "Maximum image cards auto-loaded inline per diff."
  :type 'natnum :group 'omnidiff)

(defun oi--svg-p (p) (and (stringp p) (let ((case-fold-search t)) (string-match-p "\\.svg\\'" p))))

(defun omnidiff-image-path-looks-visual-p (path)
  "Return non-nil when PATH has a common raster or SVG image extension."
  (and (stringp path) (let ((case-fold-search t)) (string-match-p "\\.\\(?:png\\|jpe?g\\|gif\\|webp\\|tiff?\\|bmp\\|ico\\|heic\\|avif\\|svg\\)\\'" path))))
(defun omnidiff-image-file-picture (file)
  "Return `omnidiff-picture' for FILE, or synthetic SVG preview, or nil."
  (or (omnidiff-engine-file-picture file)
      (when (and omnidiff-image-preview-svg (or (oi--svg-p (omnidiff-file-target-path file)) (oi--svg-p (omnidiff-file-path file))))
        (let ((st (omnidiff-file-status file)))
          (make-omnidiff-picture :before (unless (eq st 'added) (make-omnidiff-picture-info :format "SVG"))
                                 :after (unless (eq st 'deleted) (make-omnidiff-picture-info :format "SVG"))
                                 :comparison (if (memq st '(added deleted)) 'one-sided 'svg) :svg-p t)))))

(defun omnidiff-image-lfs-pointer-p (bytes)
  "Return non-nil when unibyte string BYTES looks like a Git LFS pointer."
  (and (stringp bytes) (< (length bytes) 512)
       (or (string-prefix-p "version https://git-lfs.github.com/spec/v1\n" bytes)
           (string-prefix-p "version https://git-lfs.github.com/spec/v1\r\n" bytes))))

(provide 'omnidiff-media)
;;; omnidiff-media.el ends here
