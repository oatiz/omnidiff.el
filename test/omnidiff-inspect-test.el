;;; omnidiff-inspect-test.el --- Dual inspection regressions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 oatiz
;; License: GPL-3.0-or-later

;;; Code:

(require 'omnidiff-test-helper)
(require 'omnidiff-inspect)

(defun omnidiff-inspect-test--open (before after left right)
  (let ((omnidiff-dual-show-link-map nil) (omnidiff-dual-layout 'dual))
    (omnidiff-dual-open
     :before-source before :after-source after :display-path "sample.py"
     :json-diff (make-omnidiff-json-diff
                 :before (make-omnidiff-json-side :path "sample.py" :hunks left)
                 :after (make-omnidiff-json-side :path "sample.py" :hunks right)))))

(defun omnidiff-inspect-test--marked (ovs)
  (let ((ov (car ovs)))
    (with-current-buffer (overlay-buffer ov)
      (buffer-substring-no-properties (overlay-start ov) (overlay-end ov)))))

(ert-deftest omnidiff-inspect-test/raw-utf8-ranges-not-stop-envelopes ()
  "A stop containing two updates must not outline unchanged syntax."
  (omnidiff-test--with-buffer-cleanup
    (let* ((left (list (omnidiff-test--make-hunk 'update 0 0 0 6)
                       (omnidiff-test--make-hunk 'update 0 9 0 11)))
           (s (omnidiff-inspect-test--open "世界 = 30\n" "宇宙 = 60\n" left (copy-tree left t)))
           (stops (omnidiff-dual--session-stops s)))
      (should (= 1 (length stops)))
      (should-not (omnidiff-dual--session-inspect-index s))
      (should (equal "宇宙" (omnidiff-inspect-test--marked (omnidiff-dual--session-active-ovs s))))
      (should (equal "世界" (omnidiff-inspect-test--marked (omnidiff-dual--session-cross-ovs s))))
      (goto-char 3)
      (omnidiff-dual--sync-focus-and-counterpart s)
      (should-not (omnidiff-dual--session-active-ovs s))
      (should-not (omnidiff-dual--session-cross-ovs s))
      (should-not (plist-get (omnidiff-dual--session-sync-cache s) :focus-index))
      (should (= 1 (omnidiff-dual--session-stop-index s)))
      (omnidiff-dual-next-token)
      (should (looking-at "60"))
      (should (equal "30" (omnidiff-inspect-test--marked (omnidiff-dual--session-cross-ovs s))))
      (omnidiff-dual-jump-counterpart)
      (should (looking-at "30"))
      (omnidiff-dual-jump-counterpart)
      (should (looking-at "60"))
      (omnidiff-dual-next-token)
      (should (looking-at "宇宙"))
      (omnidiff-dual-prev-token)
      (should (looking-at "60"))
      (should (eq stops (omnidiff-dual--session-stops s))))))

(ert-deftest omnidiff-inspect-test/argument-swap-read-only ()
  "Follow move targets, not identical columns, even in a coalesced stop."
  (omnidiff-test--with-buffer-cleanup
    (let* ((first (make-omnidiff-json-range :start-col 5 :end-col 8))
           (second (make-omnidiff-json-range :start-col 10 :end-col 13))
           (hs (list (omnidiff-test--make-hunk 'move 0 5 0 8 second)
                     (omnidiff-test--make-hunk 'move 0 10 0 13 first)
                     (omnidiff-test--make-hunk 'update 0 15 0 17)))
           (s (omnidiff-inspect-test--open "send(src, dst, 30)\n" "send(dst, src, 60)\n" hs (copy-tree hs t)))
           (ab (omnidiff-dual-session-after-buf s))
           (tick (buffer-chars-modified-tick ab)))
      (omnidiff-dual--focus-side s 'after)
      (goto-char 6)
      (omnidiff-dual--sync-focus-and-counterpart s)
      (should (equal "dst" (omnidiff-inspect-test--marked (omnidiff-dual--session-cross-ovs s))))
      (should (eq (key-binding (kbd "i")) #'omnidiff-dual-inspect))
      (omnidiff-dual-inspect)
      (should (eq ab (current-buffer)))
      (should buffer-read-only)
      (should (overlayp (omnidiff-dual--session-inspect-ov s)))
      (should (string-search "argument 2 → 1" (omnidiff-inspect-drawer-text s)))
      (omnidiff-inspect-next)
      (should (string-search "argument 1 → 2" (omnidiff-inspect-drawer-text s)))
      (should (= 6 (with-current-buffer ab (point))))
      (omnidiff-inspect-visit)
      (should-not (omnidiff-dual--session-inspect-ov s))
      (should (eq ab (current-buffer)))
      (should (looking-at "src"))
      (should (= tick (buffer-chars-modified-tick ab)))
      (omnidiff-dual-jump-counterpart)
      (should (looking-at "src"))
      (should (= 6 (point))))))

(ert-deftest omnidiff-inspect-test/group-is-local-not-rename ()
  "Skipping three repeated edits must keep the unrelated number visible."
  (omnidiff-test--with-buffer-cleanup
    (let* ((hs (list (omnidiff-test--make-hunk 'update 0 0 0 3)
                     (omnidiff-test--make-hunk 'update 0 6 0 10)
                     (omnidiff-test--make-hunk 'update 1 4 1 7)
                     (omnidiff-test--make-hunk 'update 2 7 2 10)))
           (s (omnidiff-inspect-test--open "fee = 0.05\nlog(fee)\nreturn fee\nrefund(fee)\n"
                                           "tax = 0.08\nlog(tax)\nreturn tax\nrefund(fee)\n" hs (copy-tree hs t)))
           (stops (omnidiff-dual--session-stops s)) (origin (point)))
      (omnidiff-dual-inspect)
      (should (string-search "3 identical substitutions" (omnidiff-inspect-drawer-text s)))
      (should-not (string-search "rename" (omnidiff-inspect-drawer-text s)))
      (omnidiff-inspect-skip)
      (should (= 1 (buffer-local-value 'omnidiff-inspect--current
                                       (omnidiff-dual--session-inspect-buffer s))))
      (should (string-search "0.08" (omnidiff-inspect-drawer-text s)))
      (omnidiff-inspect-next)
      (should (= 1 (buffer-local-value 'omnidiff-inspect--current
                                       (omnidiff-dual--session-inspect-buffer s))))
      (omnidiff-inspect-skip)
      (omnidiff-inspect-previous)
      (should (= 0 (buffer-local-value 'omnidiff-inspect--current
                                       (omnidiff-dual--session-inspect-buffer s))))
      (omnidiff-inspect-close)
      (should-not (omnidiff-dual--session-inspect-ov s))
      (should (= origin (point)))
      (should (eq stops (omnidiff-dual--session-stops s)))
      (omnidiff-dual-inspect)
      (let ((preview (omnidiff-dual--session-inspect-buffer s)))
        (omnidiff-dual--apply-diff s (omnidiff-dual--session-json-diff s) t)
        (should-not (buffer-live-p preview))
        (should-not (omnidiff-dual--session-inspect-ov s))
        (should-not (omnidiff-dual--session-inspect-index s))))))

(ert-deftest omnidiff-inspect-test/wrapper-both-directions ()
  "Recognize two outer spans, never the surviving call between them."
  (dolist (op '(insert delete))
    (omnidiff-test--with-buffer-cleanup
      (let* ((add (eq op 'insert)) (plain "    return send(user, amount)\n")
             (wrapped "    return retry(send(user, amount), 3)\n")
             (hs (list (omnidiff-test--make-hunk op 0 11 0 17) (omnidiff-test--make-hunk op 0 35 0 39)))
             (s (if add (omnidiff-inspect-test--open plain wrapped nil hs)
                  (omnidiff-inspect-test--open wrapped plain hs nil)))
             (source (current-buffer)) (undo buffer-undo-list))
        (should (equal "retry(" (omnidiff-inspect-test--marked (omnidiff-dual--session-active-ovs s))))
        (omnidiff-dual-inspect)
        (should (eq source (current-buffer)))
        (should (string-search "outer call" (omnidiff-inspect-drawer-text s)))
        (omnidiff-inspect-expand)
        (should (string-search "Unchanged argument   send(user, amount)"
                               (omnidiff-inspect-drawer-text s)))
        (should-not (string-search "retry(" (omnidiff-inspect-drawer-text s)))
        (omnidiff-inspect-close)
        (with-current-buffer source
          (should (equal wrapped (buffer-string)))
          (should (eq undo buffer-undo-list)))))))

(ert-deftest omnidiff-inspect-test/no-wrapper-if-body-changed ()
  (omnidiff-test--with-buffer-cleanup
    (let ((s (omnidiff-inspect-test--open
              "return f(y)\n" "return g(f(x))\n" nil
              (list (omnidiff-test--make-hunk 'insert 0 7 0 9)
                    (omnidiff-test--make-hunk 'insert 0 13 0 14)))))
      (omnidiff-dual-inspect)
      (should-not (string-search "outer call" (omnidiff-inspect-drawer-text s))))))

(ert-deftest omnidiff-inspect-test/displaced-reference-line ()
  "Scope text identifies a candidate only in the read-only comparison."
  (omnidiff-test--with-buffer-cleanup
    (let* ((s (omnidiff-inspect-test--open
               "def calc():\n    return 30\n\na()\nb()\nc()\n"
               "a()\nb()\nc()\n\ndef calc():\n    return 60\n"
               (list (omnidiff-test--make-hunk 'update 1 11 1 13 nil 0))
               (list (omnidiff-test--make-hunk 'update 5 11 5 13 nil 4))))
           (stops (copy-tree (omnidiff-dual--session-stops s) t)))
      (omnidiff-dual-inspect)
      (should (string-search "inferred" (omnidiff-inspect-drawer-text s)))
      (should (string-search "return 30" (omnidiff-inspect-drawer-text s)))
      (should (string-search "return 60" (omnidiff-inspect-drawer-text s)))
      (omnidiff-inspect-expand)
      (should (string-search "def calc():" (omnidiff-inspect-drawer-text s)))
      (omnidiff-inspect-close)
      (should (equal stops (omnidiff-dual--session-stops s))))))

(ert-deftest omnidiff-inspect-test/paired-updates-after-width-shift ()
  "A much shorter first argument must not steal the second pair."
  (omnidiff-test--with-buffer-cleanup
    (let ((s (omnidiff-inspect-test--open
              "send(very_long_name, 30)\n" "send(x, 60)\n"
              (list (omnidiff-test--make-hunk 'update 0 5 0 19)
                    (omnidiff-test--make-hunk 'update 0 21 0 23))
              (list (omnidiff-test--make-hunk 'update 0 5 0 6)
                    (omnidiff-test--make-hunk 'update 0 8 0 10)))))
      (omnidiff-dual-next-token)
      (should (equal "30" (omnidiff-inspect-test--marked (omnidiff-dual--session-cross-ovs s))))
      (omnidiff-dual-inspect)
      (with-current-buffer (omnidiff-dual--session-inspect-buffer s)
        (goto-char (point-min))
        (search-forward "30")
        (should (memq 'omnidiff-dual-token-counterpart
                      (ensure-list (get-text-property (1- (point)) 'face)))))
      (omnidiff-inspect-close)
      (omnidiff-dual-jump-counterpart)
      (should (looking-at "30")))))

(ert-deftest omnidiff-inspect-test/move-inside-wrapper-is-not-revertible ()
  "A token visit must not inherit the surrounding insertion's revert plan."
  (omnidiff-test--with-buffer-cleanup
    (let* ((before "return send(a,b)\n") (after "return retry(send(a,b), 3)\n")
           (buf (generate-new-buffer " *omnidiff-wrapper*"))
           (br (make-omnidiff-json-range :start-col 7 :end-col 16))
           (ar (make-omnidiff-json-range :start-col 13 :end-col 22))
           (jd (omnidiff-file-json-diff
                (omnidiff-test--make-file
                 :path "a.py" :before-hunks (list (omnidiff-test--make-hunk 'move 0 7 0 16 ar))
                 :after-hunks (list (omnidiff-test--make-hunk 'insert 0 7 0 13)
                                    (omnidiff-test--make-hunk 'move 0 13 0 22 br)
                                    (omnidiff-test--make-hunk 'insert 0 22 0 26))))))
      (with-current-buffer buf (insert after))
      (let ((s (omnidiff-dual-open :before-source before :after-buffer buf :editable-after t :json-diff jd)))
        (should (looking-at "retry"))
        (omnidiff-dual-inspect)
        (omnidiff-inspect-next)
        (omnidiff-inspect-visit)
        (should (looking-at "send"))
        (should (= 2 (omnidiff-dual--session-stop-index s)))
        (should-error (omnidiff-dual-revert-change) :type 'user-error)
        (should (equal after (buffer-string)))))))

(ert-deftest omnidiff-inspect-test/external-save-before-cache-check ()
  "An external save must be noticed before installing cached coordinates."
  (omnidiff-test--with-temp-dir dir
    (omnidiff-test--with-buffer-cleanup
      (let* ((path (expand-file-name "sample.txt" dir)) (snapshot "n=2\n") (now "keep\nn=2\n")
             (revert-without-query (list (regexp-quote path)))
             (hs (list (omnidiff-test--make-hunk 'update 0 2 0 3)))
             (old (omnidiff-file-json-diff (omnidiff-test--make-file :before-hunks hs :after-hunks hs)))
             (fresh (omnidiff-file-json-diff (omnidiff-test--make-file :before-hunks hs :after-hunks
                                                                      (list (omnidiff-test--make-hunk 'update 1 2 1 3))))))
        (with-temp-file path (insert snapshot))
        (let ((buf (find-file-noselect path)))
          (with-temp-file path (insert now))
          (set-file-times path (time-add (current-time) 5))
          (cl-letf (((symbol-function 'omnidiff-engine-run-pair)
                     (lambda (_bf af &rest _)
                       (should (equal now (omnidiff-engine-read-file-decoded af))) fresh)))
            (let ((s (omnidiff-dual-open :before-source "n=1\n" :after-path path :after-source snapshot
                                          :json-diff old :editable-after t)))
              (should (eq buf (omnidiff-dual-session-after-buf s)))
              (should (eq fresh (omnidiff-dual--session-json-diff s)))
              (should (equal now (with-current-buffer buf (buffer-string)))))))))))

(ert-deftest omnidiff-inspect-test/stale-coordinates-refused ()
  (omnidiff-test--with-buffer-cleanup
    (let* ((hs (list (omnidiff-test--make-hunk 'update 0 0 0 1)))
           (s (omnidiff-inspect-test--open "x\n" "y\n" hs (copy-tree hs t))))
      (omnidiff-dual-inspect)
      (with-current-buffer (omnidiff-dual-session-after-buf s)
        (let ((inhibit-read-only t)) (insert "new\n")))
      (should-error (omnidiff-inspect-visit) :type 'user-error)
      (should-error (omnidiff-inspect-next) :type 'user-error)
      (omnidiff-inspect-close)
      (should-error (omnidiff-dual-next-token) :type 'user-error))))

(provide 'omnidiff-inspect-test)
;;; omnidiff-inspect-test.el ends here
