;;; omnidiff-syntax.el --- Local call syntax for OmniDiff -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz | GPL-3.0-or-later | https://github.com/oatiz/omnidiff.el

;;; Commentary:
;; Inspect a semantic span on demand using the source mode's syntax table.
;; Assume the line starts in code.  Do not request syntax propertization or
;; populate a buffer-wide parser cache just to inspect one change.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defun omnidiff-syntax--previous-name ()
  "Move back over horizontal space and return the preceding dotted name."
  (skip-chars-backward " \t")
  (let ((end (point)))
    (skip-chars-backward "[:alnum:]_$.")
    (buffer-substring-no-properties (point) end)))

(defun omnidiff-syntax--callee (open)
  "Return the start of a plausible callee before OPEN, or nil."
  (when (eq (char-after open) ?\()
    (goto-char open)
    (let* ((name (omnidiff-syntax--previous-name)) (start (point)))
      (and (string-match-p
            (rx-let ((id (seq (any alpha "_$") (* (any alnum "_$")))))
              (rx bos id (* "." id) eos))
            name)
           (not (member name '("if" "elif" "else" "for" "while" "switch" "case"
                               "catch" "except" "with" "return" "yield" "await"
                               "throw" "function" "class" "def" "and" "or" "not" "in")))
           ;; An adjacent word is often a declaration keyword or return type.
           (member (omnidiff-syntax--previous-name)
                   '("" "return" "yield" "await" "throw" "new" "if" "elif"
                     "while" "and" "or" "not" "in"))
           start))))

(defun omnidiff-syntax--missing-value-p (ch)
  "At a comma or close CH, check for an empty argument, including nested ones."
  (save-excursion
    (forward-comment (- (point-max)))
    (or (eq (char-before) ?,)
        (and (eq ch ?,) (eq (char-before) ?\()))))

(defun omnidiff-syntax--separators (open)
  "Return the direct commas and closing paren of OPEN on a balanced line."
  (let ((from (point-min)) state positions)
    (goto-char from)
    (catch 'invalid
      ;; Resume the native parser at each candidate.  Depth alone cannot
      ;; distinguish a mismatched close bracket from a closing parenthesis.
      (while (re-search-forward "[],)};]" nil t)
        (let ((pos (1- (point))))
          (setq state (parse-partial-sexp from pos nil nil state) from pos)
          (unless (or (nth 3 state) (nth 4 state) (nth 5 state))
            (let ((inner (nth 1 state)) (ch (char-after)))
              (unless (or (memq ch '(?, ?\;))
                          (and inner (eq ch (matching-paren (char-after inner)))))
                (throw 'invalid nil))
              (when (and inner (eq (char-after inner) ?\()
                         (omnidiff-syntax--missing-value-p ch))
                (throw 'invalid nil))
              (when (eq inner open)
                (when (eq ch ?\;) (throw 'invalid nil))
                (push pos positions))))
          (forward-char)))
      (setq state (parse-partial-sexp from (point-max) nil nil state))
      (when (and positions (zerop (car state)) (not (nth 3 state)))
        (goto-char (1+ (car positions)))
        (unless (looking-at-p "[ \t]*\\(?:=>\\|{\\)")
          (nreverse positions))))))

(defun omnidiff-syntax--ordered-p (&rest positions)
  "Are POSITIONS accessible and strictly increasing in the current buffer?"
  (and (cl-every (lambda (p) (or (integerp p)
                                 (and (markerp p) (eq (marker-buffer p) (current-buffer)))))
                 positions)
       (<= (point-min) (car positions)) (apply #'< positions)
       (<= (car (last positions)) (point-max))))

(defun omnidiff-syntax--argument (open name beg end)
  "Find the argument of NAME at OPEN containing BEG to END.
Return (INDEX NAME ARG-START ARG-STOP CALL-END), or nil if ambiguous."
  (let ((bounds (omnidiff-syntax--separators open)))
    (cl-loop for (left right) on (cons open bounds)
             for index from 1 while right
             when (and (< left beg) (<= end right))
             return (list index name (1+ left) right (1+ (car (last bounds)))))))

(defun omnidiff-syntax--inspect (beg end)
  "Inspect the innermost plausible call at BEG covering the span to END."
  (save-match-data
    (save-excursion
      (save-restriction
        (goto-char beg)
        (narrow-to-region (line-beginning-position) (line-end-position))
        ;; Even `forward-comment' can otherwise trigger syntax propertization.
        (let* ((parse-sexp-lookup-properties nil)
               (state (parse-partial-sexp (point-min) beg)))
          (forward-comment (point-max))
          (when (and (< (point) end) (<= end (point-max))
                     (not (or (nth 3 state) (nth 4 state) (nth 5 state))))
            (cl-loop for open in (reverse (nth 9 state))
                     for name = (omnidiff-syntax--callee open)
                     when name return (omnidiff-syntax--argument open name beg end))))))))

(defun omnidiff-syntax-argument-index (beg end)
  "Return the one-based call argument index for [BEG, END), or nil.
Only consider unambiguous spans in single-line calls in the current buffer."
  (and (omnidiff-syntax--ordered-p beg end)
       (car (omnidiff-syntax--inspect beg end))))

(defun omnidiff-syntax-wrapper-p (first-beg first-end last-beg last-end)
  "Do [FIRST-BEG, FIRST-END) and [LAST-BEG, LAST-END) wrap one argument?
Require the complete callee and matching close.  The caller checks whether
removing the ranges would reproduce the opposite line."
  (and (omnidiff-syntax--ordered-p first-beg first-end last-beg last-end)
       (pcase (omnidiff-syntax--inspect first-end last-beg)
         (`(,_ ,name ,start ,stop ,after)
          (and (= first-beg name)
               (string-blank-p (buffer-substring-no-properties start first-end))
               (string-blank-p (buffer-substring-no-properties last-beg stop))
               (= last-end after))))))

(provide 'omnidiff-syntax)
;;; omnidiff-syntax.el ends here
