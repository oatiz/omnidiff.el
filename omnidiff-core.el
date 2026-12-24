;;; omnidiff-core.el --- Optional native diff operations -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Emacs normally finds the module before this file.  To tolerate a stale
;; or incompatible binary, explicitly load this file with
;; (require 'omnidiff-core "omnidiff-core.el").  Test `omnidiff-core-available-p'
;; before calling the operations.  A nil LCS is a valid result.

;;; Code:

(declare-function omnidiff-core-lcs "omnidiff-core.c" (vec-a vec-b &optional max-cells))
(declare-function omnidiff-core-image-spotlight "omnidiff-core.c" (before after style dark-p fuzz))
(declare-function omnidiff-core-image-mask "omnidiff-core.c" (before after dark-p highlight-hex fuzz))
(declare-function omnidiff-core-archive-extract "omnidiff-core.c" (before-path after-path key max-bytes))
(declare-function omnidiff-core-base64 "omnidiff-core.c" (bytes))

(defun omnidiff-core-available-p ()
  "Return non-nil if the native operations are loaded."
  (featurep 'omnidiff-core-native))

(when (and (not (omnidiff-core-available-p))
           (fboundp 'module-load) (bound-and-true-p module-file-suffix))
  (let ((binary (expand-file-name (concat "omnidiff-core" module-file-suffix)
                                  (file-name-directory (or load-file-name buffer-file-name)))))
    (when (file-readable-p binary)
      (condition-case nil (module-load binary) (error nil)))))

(provide 'omnidiff-core)
;;; omnidiff-core.el ends here
