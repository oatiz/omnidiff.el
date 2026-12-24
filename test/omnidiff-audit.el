;;; omnidiff-audit.el --- Structural and elegance audit gates for omnidiff -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Verifies structural invariants across the `omnidiff' package:
;; 1. Namespace hygiene: no short-prefix global symbols in `obarray'.
;; 2. Emacs reflection: every command, `defcustom', and `defface' resolves to source.
;; 3. No dynamic macro-factory DSLs (`defalias' macro conses or runtime `eval' defmacros).
;; 4. Strict 5-layer acyclic module dependency DAG and zero self `advice-add'.
;; 5. Bounded top-level function AST length, struct slot count, and line column width.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'pp)
(require 'find-func)

(defconst omnidiff-audit-layers
  '((omnidiff-core . 0)
    (omnidiff-theme . 0)
    (omnidiff-syntax . 0)
    (omnidiff-engine . 1)
    (omnidiff-media . 1)
    (omnidiff-git . 2)
    (omnidiff-linkmap . 3)
    (omnidiff-render . 3)
    (omnidiff-image . 3)
    (omnidiff-dual . 3)
    (omnidiff-inspect . 3)
    (omnidiff . 4)
    (omnidiff-container . 4)
    (omnidiff-magit . 4)
    (omnidiff-tui . 4))
  "Acyclic layer assignment (0 = lowest foundation, 4 = top facade and adapters).")

(defconst omnidiff-audit-same-layer-order
  '((omnidiff-engine . 0)
    (omnidiff-media . 1)
    (omnidiff-linkmap . 0)
    (omnidiff-image . 1)
    (omnidiff-render . 2)
    (omnidiff-dual . 3)
    (omnidiff-inspect . 4)
    (omnidiff . 0)
    (omnidiff-container . 1)
    (omnidiff-magit . 1)
    (omnidiff-tui . 1))
  "Topological sub-order for modules sharing the same layer.")

(defconst omnidiff-audit-max-fn-ast-lines 120
  "Maximum pretty-printed AST line count allowed for a single function.")

(defconst omnidiff-audit-max-struct-slots 22
  "Maximum slot count allowed for a single `cl-defstruct'.")

(defconst omnidiff-audit-max-column 110
  "Maximum line length in characters allowed across package `.el' files.")

(defun omnidiff-audit--pkg-files ()
  "Return sorted top-level `.el' source filenames in the repository."
  (sort (cl-remove-if (lambda (f) (string-suffix-p "-autoloads.el" f))
                      (file-expand-wildcards "*.el"))
        #'string<))

(defun omnidiff-audit--collect-short-prefix-symbols ()
  "Return sorted list of bound symbols with non-standard short prefixes."
  (let ((bad-prefixes '("om--" "oe--" "od--" "oi--" "omr--" "omm--"
                        "omnidiff-g--" "omnidiff-r--"))
        (found nil))
    (mapatoms
     (lambda (sym)
       (let ((name (symbol-name sym)))
         (when (and (cl-some (lambda (p) (string-prefix-p p name)) bad-prefixes)
                    (or (fboundp sym)
                        (boundp sym)
                        (facep sym)
                        (get sym 'cl-deftype-handler)))
           (push name found)))))
    (sort found #'string<)))

(defun omnidiff-audit--check-definitions ()
  "Return plist of lookup counts and failures for commands, options, and faces."
  (let ((cmd-ok 0) (cmd-fail nil)
        (opt-ok 0) (opt-fail nil)
        (face-ok 0) (face-fail nil))
    (mapatoms
     (lambda (sym)
       (let ((name (symbol-name sym)))
         (when (and (string-prefix-p "omnidiff-" name)
                    (not (string-prefix-p "omnidiff-audit" name))
                    (not (string-prefix-p "omnidiff-test" name))
                    (not (string-prefix-p "omnidiff-bench" name)))
           (when (and (fboundp sym) (commandp sym))
             (if (ignore-errors (integer-or-marker-p (cdr (find-function-noselect sym))))
                 (cl-incf cmd-ok)
               (push name cmd-fail)))
           (when (custom-variable-p sym)
             (if (ignore-errors (integer-or-marker-p (cdr (find-variable-noselect sym))))
                 (cl-incf opt-ok)
               (push name opt-fail)))
           (when (facep sym)
             (if (ignore-errors (integer-or-marker-p (cdr (find-definition-noselect sym 'defface))))
                 (cl-incf face-ok)
               (push name face-fail)))))))
    (list :cmd-ok cmd-ok :cmd-fail (sort cmd-fail #'string<)
          :opt-ok opt-ok :opt-fail (sort opt-fail #'string<)
          :face-ok face-ok :face-fail (sort face-fail #'string<))))

(defun omnidiff-audit--scan-file-ast (file)
  "Scan FILE and return plist of AST, line-width, macro-DSL, and DAG findings."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((mod (intern (file-name-sans-extension file)))
          (wide-lines nil)
          (max-col 0)
          (oversized-fns nil)
          (max-fn-lines 0)
          (oversized-structs nil)
          (max-slots 0)
          (macro-dsls nil)
          (dag-violations nil)
          (self-advices nil))
      (goto-char (point-min))
      (let ((ln 1))
        (while (not (eobp))
          (let ((cols (- (line-end-position) (line-beginning-position))))
            (setq max-col (max max-col cols))
            (when (> cols omnidiff-audit-max-column)
              (push (cons ln cols) wide-lines)))
          (forward-line 1)
          (cl-incf ln)))
      (goto-char (point-min))
      (let ((text (buffer-string)))
        (when (or (string-match-p "(defalias\\b.*(cons\\s-+'macro" text)
                  (string-match-p "(eval\\s-+`(defmacro\\b" text)
                  (string-match-p "(defmacro\\s-+\\S-*--def\\(?:customs\\|faces\\|cmds\\|-cmds\\|structs\\|accs\\|-effectives\\|vars\\)\\b" text))
          (push file macro-dsls))
        (let ((pos 0))
          (while (string-match "(advice-add\\s-+'\\(omnidiff[^ )]+\\)" text pos)
            (push (format "%s advises %s" file (match-string 1 text)) self-advices)
            (setq pos (match-end 0))))
        (let ((pos 0)
              (src-layer (alist-get mod omnidiff-audit-layers))
              (src-sub (or (alist-get mod omnidiff-audit-same-layer-order) 0)))
          (while (string-match "(require\\s-+'\\(omnidiff[^ )\"]*\\)" text pos)
            (let* ((dep (intern (match-string 1 text)))
                   (dep-layer (alist-get dep omnidiff-audit-layers))
                   (dep-sub (or (alist-get dep omnidiff-audit-same-layer-order) 0)))
              (when (and src-layer dep-layer (not (eq mod dep)))
                (when (or (> dep-layer src-layer)
                          (and (= dep-layer src-layer) (>= dep-sub src-sub)))
                  (push (format "%s (L%d.%d) requires %s (L%d.%d)"
                                mod src-layer src-sub dep dep-layer dep-sub)
                        dag-violations))))
            (setq pos (match-end 0)))))
      (goto-char (point-min))
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (when (consp form)
                (when (memq (car form) '(defun cl-defun defsubst defmacro))
                  (let* ((pp-str (pp-to-string form))
                         (lines (with-temp-buffer
                                  (insert pp-str)
                                  (count-lines (point-min) (point-max)))))
                    (setq max-fn-lines (max max-fn-lines lines))
                    (when (> lines omnidiff-audit-max-fn-ast-lines)
                      (push (list file (cadr form) lines) oversized-fns))))
                (when (eq (car form) 'cl-defstruct)
                  (let* ((nm (if (consp (cadr form)) (caadr form) (cadr form)))
                         (slots (length (cl-remove-if #'stringp (cddr form)))))
                    (setq max-slots (max max-slots slots))
                    (when (> slots omnidiff-audit-max-struct-slots)
                      (push (list file nm slots) oversized-structs)))))))
        (end-of-file nil))
      (list :file file
            :max-col max-col
            :wide-count (length wide-lines)
            :max-fn-lines max-fn-lines
            :oversized-fns (nreverse oversized-fns)
            :max-slots max-slots
            :oversized-structs (nreverse oversized-structs)
            :macro-dsls macro-dsls
            :dag-violations (nreverse dag-violations)
            :self-advices (nreverse self-advices)))))

(defun omnidiff-audit-collect ()
  "Load all package modules and collect full audit metrics plist."
  (dolist (file (omnidiff-audit--pkg-files))
    (require (intern (file-name-sans-extension file))))
  (let* ((files (omnidiff-audit--pkg-files))
         (scans (mapcar #'omnidiff-audit--scan-file-ast files))
         (short-syms (omnidiff-audit--collect-short-prefix-symbols))
         (defs (omnidiff-audit--check-definitions)))
    (list :short-syms short-syms
          :defs defs
          :max-col (cl-loop for s in scans maximize (plist-get s :max-col))
          :wide-lines (cl-loop for s in scans sum (plist-get s :wide-count))
          :max-fn-lines (cl-loop for s in scans maximize (plist-get s :max-fn-lines))
          :oversized-fns (cl-loop for s in scans append (plist-get s :oversized-fns))
          :max-slots (cl-loop for s in scans maximize (plist-get s :max-slots))
          :oversized-structs (cl-loop for s in scans append (plist-get s :oversized-structs))
          :macro-dsls (cl-loop for s in scans append (plist-get s :macro-dsls))
          :dag-violations (cl-loop for s in scans append (plist-get s :dag-violations))
          :self-advices (cl-loop for s in scans append (plist-get s :self-advices)))))

(defun omnidiff-audit-report (&optional strict)
  "Print structural audit summary; signal error when STRICT and violations exist."
  (let* ((m (omnidiff-audit-collect))
         (defs (plist-get m :defs))
         (short-n (length (plist-get m :short-syms)))
         (cmd-fail (length (plist-get defs :cmd-fail)))
         (opt-fail (length (plist-get defs :opt-fail)))
         (face-fail (length (plist-get defs :face-fail)))
         (dsl-n (length (plist-get m :macro-dsls)))
         (dag-n (length (plist-get m :dag-violations)))
         (adv-n (length (plist-get m :self-advices)))
         (fn-n (length (plist-get m :oversized-fns)))
         (st-n (length (plist-get m :oversized-structs)))
         (wide-n (plist-get m :wide-lines))
         (total-issues (+ short-n cmd-fail opt-fail face-fail dsl-n dag-n adv-n fn-n st-n wide-n)))
    (princ (format "AUDIT SUMMARY (issues=%d)\n" total-issues))
    (princ (format "  1. short-prefix-symbols : %d\n" short-n))
    (princ (format "  2. find-definition-hits : commands=%d/%d options=%d/%d faces=%d/%d\n"
                   (plist-get defs :cmd-ok) (+ (plist-get defs :cmd-ok) cmd-fail)
                   (plist-get defs :opt-ok) (+ (plist-get defs :opt-ok) opt-fail)
                   (plist-get defs :face-ok) (+ (plist-get defs :face-ok) face-fail)))
    (princ (format "  3. macro-factory-dsls   : %d %S\n" dsl-n (plist-get m :macro-dsls)))
    (princ (format "  4. dag-and-self-advice  : dag=%d %S | advice=%d %S\n"
                   dag-n (plist-get m :dag-violations) adv-n (plist-get m :self-advices)))
    (princ (format "  5. function-ast-lines   : max=%d (>%d count=%d) %S\n"
                   (plist-get m :max-fn-lines) omnidiff-audit-max-fn-ast-lines
                   fn-n (plist-get m :oversized-fns)))
    (princ (format "  6. struct-slot-counts   : max=%d (>%d count=%d) %S\n"
                   (plist-get m :max-slots) omnidiff-audit-max-struct-slots
                   st-n (plist-get m :oversized-structs)))
    (princ (format "  7. column-width         : max=%d (>%d lines=%d)\n"
                   (plist-get m :max-col) omnidiff-audit-max-column wide-n))
    (when (and strict (> total-issues 0))
      (error "Structural audit failed with %d issues" total-issues))))

(defun omnidiff-audit-run-batch ()
  "Batch entry point enforcing strict zero-issue structural audit."
  (omnidiff-audit-report t))

(defun omnidiff-audit-report-batch ()
  "Batch entry point printing structural audit metrics without failing."
  (omnidiff-audit-report nil))

(defun omnidiff-audit-check-files (files &optional short-prefixes def-prefixes)
  "Strictly audit FILES list, SHORT-PREFIXES list, and DEF-PREFIXES list."
  (dolist (f files)
    (require (intern (file-name-sans-extension f))))
  (let ((errs nil))
    (dolist (f files)
      (let ((res (omnidiff-audit--scan-file-ast f)))
        (princ (format "%s -> %S\n" f res))
        (when (or (> (plist-get res :wide-count) 0)
                  (plist-get res :oversized-fns)
                  (plist-get res :oversized-structs)
                  (plist-get res :macro-dsls)
                  (plist-get res :dag-violations)
                  (plist-get res :self-advices))
          (push (list 'ast f res) errs))))
    (when short-prefixes
      (let ((bad (cl-remove-if-not
                  (lambda (s)
                    (cl-some (lambda (p) (string-prefix-p p s)) short-prefixes))
                  (omnidiff-audit--collect-short-prefix-symbols))))
        (princ (format "short-syms(%S) -> %S\n" short-prefixes bad))
        (when bad (push (list 'short-syms bad) errs))))
    (when def-prefixes
      (let* ((defs (omnidiff-audit--check-definitions))
             (match-p (lambda (s)
                        (cl-some (lambda (p) (string-prefix-p p s)) def-prefixes)))
             (cf (cl-remove-if-not match-p (plist-get defs :cmd-fail)))
             (of (cl-remove-if-not match-p (plist-get defs :opt-fail))))
        (princ (format "def-fails(%S) -> cmd=%S opt=%S\n" def-prefixes cf of))
        (when (or cf of) (push (list 'defs cf of) errs))))
    (when errs
      (error "Scoped audit failed: %S" errs))))

(ert-deftest omnidiff-audit-test/structural-invariants ()
  "Enforce namespace, reflection, DAG, function-size, struct-size, and width gates."
  (omnidiff-audit-report t))

(provide 'omnidiff-audit)
;;; omnidiff-audit.el ends here
