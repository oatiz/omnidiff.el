;;; omnidiff-syntax-test.el --- ERT tests for omnidiff-syntax -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz

;; This file is part of omnidiff.
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:
;; Exercise the syntax helpers in read-only source buffers without Dual or a CLI.

;;; Code:

(require 'ert)
(require 'omnidiff-syntax)

(defun omnidiff-syntax-test--probe (source &optional mode)
  "Inspect one argument span or two wrapper spans marked with | in SOURCE."
  (with-temp-buffer
    (delay-mode-hooks (funcall (or mode #'js-mode)))
    (let ((parts (split-string source "|")) positions)
      (insert (pop parts))
      (dolist (part parts)
        (push (point) positions)
        (insert part))
      (setq buffer-read-only t)
      (pcase-exhaustive (nreverse positions)
        (`(,a ,b) (omnidiff-syntax-argument-index a b))
        (`(,a ,b ,c ,d) (omnidiff-syntax-wrapper-p a b c d))))))

(ert-deftest omnidiff-syntax-test/argument-positions ()
  (dolist (case '((1 "send(|user|, user, user)")
                  (2 "发送(用户, |用户|, 用户)")
                  (3 "send(user, user, |user|)")
                  (2 "return obj.send(1, |retry(a, b)|, 3)")
                  (1 "outer(a, inner(|arg|, b), z)")
                  (2 "outer(a, [x, |y|], z)")
                  (4 "f(inner(1, 2), [a, b], {x: 1, y: 2}, |value|)")
                  (3 "f('a,)', \"(\\\",\", |value|) // ignored )")
                  (2 "f(x /* , ) */, |'a,b'|)")))
    (should (equal (car case) (omnidiff-syntax-test--probe (cadr case))))))

(ert-deftest omnidiff-syntax-test/not-an-argument ()
  (dolist (source '("x = (a, |b|)" "return (a, |b|)" "if (|flag|)"
                    "case (|x|):" "x = await (a, |b|)" "x in (a, |b|)"
                    "function send(a, |b|) {}" "def send(a, |b|):"
                    "void send(int |count|);" "send(|arg|) { return arg; }"
                    "// send(a, |b|)" "'send(a, |b|)'" "f(/* |a| */ b)"
                    "f(a, ||b)" "f(a, | |b)" "f(|a, b|)" "f(a, |b|"
                    "f([a, b), |c|)" "f(a, |b|]" "f(a, , |b|)"
                    "f(a,\n |b|)" "f(|a,\n b|)"))
    (should-not (omnidiff-syntax-test--probe source)))
  (should-not (omnidiff-syntax-test--probe "# send(a, |b|)" #'python-mode)))

(ert-deftest omnidiff-syntax-test/wrappers ()
  (dolist (source '("return |retry(|send(user, amount)|, 3)|"
                    "outer(a, |pack(|value|)|)"
                    "|服务.重试(|发送(x, y)|, delay(1, 2))|"
                    "|retry( |send('),', v)| , {n: 3, t: 4})|"
                    "|retry(3, |send(a, b)|)|"))
    (should (omnidiff-syntax-test--probe source))))

(ert-deftest omnidiff-syntax-test/not-a-wrapper ()
  (dolist (source '("|retry(||)|" "|retry(|   |)|" "|retry(|/* x */|)|"
                    "|retry(|send(x] |, 3)|" "|retry(|send(x, y|, 3)|"
                    "|retry(|x|, , 3)|" "|retry(|x|) + other(y)|"
                    "|retry(|send(a,, b)|, 3)|" "|retry(|x|, delay(, n))|"
                    "|retry(|x| + y)|" "|retry(|x|, 3)|)" "|retry(|x|, 3|)"
                    "|retry(x + |y|)|" "|x + retry(|y|)|" "r|etry(|x|)|"
                    "|if (|x|)|" "def |retry(|x|):|" "// |retry(|x|, 3)|"
                    "'|retry(|x|)|'" "|retry(|x\n|, 3)|"))
    (should-not (omnidiff-syntax-test--probe source))))

(ert-deftest omnidiff-syntax-test/local-read-only-query ()
  (with-temp-buffer
    (delay-mode-hooks (python-mode))
    (insert "outside\n'unclosed(\n")
    (let ((start (point)))
      (insert "f(x)\n)\noutside")
      (narrow-to-region 3 (- (point-max) 3))
      (goto-char (point-min))
      (setq buffer-read-only t)
      (string-match "original" "keep original")
      (let* ((requested nil)
             (syntax-propertize-function (lambda (_beg _end) (setq requested t)))
             (before (list (point) (point-min) (point-max) (match-data)
                           (buffer-modified-tick)))
             (beg (+ start 2)) (end (+ start 3)))
        (should (equal 1 (omnidiff-syntax-argument-index beg end)))
        (should (omnidiff-syntax-wrapper-p start beg end (1+ end)))
        (should-not (omnidiff-syntax-argument-index 1 end))
        (should-not (omnidiff-syntax-argument-index nil end))
        (should-not (omnidiff-syntax-wrapper-p start beg end nil))
        (should-not (omnidiff-syntax-argument-index end beg))
        (should-not (omnidiff-syntax-wrapper-p start end beg (1+ end)))
        (should-not requested)
        (should (equal before (list (point) (point-min) (point-max) (match-data)
                                    (buffer-modified-tick))))))))

(provide 'omnidiff-syntax-test)
;;; omnidiff-syntax-test.el ends here
