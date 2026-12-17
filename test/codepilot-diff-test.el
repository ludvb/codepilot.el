;;; codepilot-diff-test.el --- Alignment and acceptance regressions -*- lexical-binding: t; no-byte-compile: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'codepilot-profile-test)

(ert-deftest codepilot-diff-word-replacements-preserve-unseen-tail ()
  (dolist (case '(("return old_name + tail" "return new_name" "return new_name + tail")
                  ("foo(a, b)" "foo(x" "foo(x, b)")
                  ("alpha beta" "alpha" "alpha beta")
                  ("alpha beta" "gamma be" "gamma beta")
                  ("return unchanged" "ret" "return unchanged")
                  ("keep\nkeep\nlast\n" "new\nke" "new\nkeep\nlast\n")))
    (should (equal (codepilot-diff-apply (nth 0 case)
                                        (codepilot-diff (nth 0 case) (nth 1 case) t))
                   (nth 2 case)))))

(ert-deftest codepilot-diff-splits-words-and-refines-character-edges ()
  (should (equal (codepilot-diff "old + untouched + old" "new + untouched + new")
                 '((0 3 "new") (18 21 "new"))))
  (should (equal (codepilot-diff "return a + b" "return a - b") '((9 10 "-"))))
  (should (equal (codepilot-diff "old_name" "new_name") '((0 3 "new"))))
  (should (equal (codepilot-diff "alpha beta" "alpha") '((5 10 "")))))

(ert-deftest codepilot-diff-roundtrips-and-prefixes-are-lossless ()
  ;; Covers repeated anchors, indentation, empty/unterminated lines, Unicode,
  ;; punctuation and partial words without assuming a particular edit script.
  (let ((texts '("" "a" "ab" "a a" "a b a" "\n" " \t\n  " "foo(a, b)"
                 "foo(x + a, b)" "λ = café\n" "a\nkeep\nend" "a\nkeep\n")))
    (dolist (old texts)
      (dolist (new texts)
        (should (equal (codepilot-diff-apply old (codepilot-diff old new)) new))
        (let ((preview (codepilot-diff-apply old (codepilot-diff old new t))))
          (should (string-prefix-p new preview))
          (should (string-suffix-p (substring preview (length new)) old)))))))

(ert-deftest codepilot-diff-boundary-closes-an-edit-before-the-request-finishes ()
  (with-temp-buffer
    (insert "alpha beta") (goto-char 1)
    (let* ((descriptor (codepilot-profile-build
                        (codepilot-profile-test--context 1 (point-max) 1) 'next-edit))
           (suggestion (codepilot-profile-test--feed descriptor "<|marker_1|>alpha")))
      (should (equal (codepilot-profile-test--proposed suggestion) "alpha beta"))
      (codepilot-profile-test--feed descriptor "<|marker_2|>")
      (should (codepilot-suggestion-partial suggestion))
      (should (equal (codepilot-profile-test--proposed suggestion) "alpha"))
      (funcall (plist-get descriptor :finalize) suggestion)
      (should (equal (codepilot-profile-test--proposed suggestion) "alpha")))))

(ert-deftest codepilot-diff-closed-body-does-not-change-at-request-completion ()
  (with-temp-buffer
    (insert "old")
    (let* ((descriptor (codepilot-profile-build
                        (codepilot-profile-test--context 1 (point-max) 1) 'next-edit))
           ;; A literal fragment is no longer a possible control token once
           ;; the block closes. It must already be visible and acceptable.
           (suggestion (codepilot-profile-test--feed descriptor "<|marker_1|>new<|<|marker_2|>")))
      (should (equal (codepilot-profile-test--proposed suggestion) "new<|"))
      (funcall (plist-get descriptor :finalize) suggestion)
      (should (equal (codepilot-profile-test--proposed suggestion) "new<|")))))

(ert-deftest codepilot-diff-granular-replacement-and-deletion-ignore-stream-status ()
  (dolist (partial '(nil t))
    (dolist (command '(codepilot-accept-char codepilot-accept-word codepilot-accept-line))
      (with-temp-buffer
        (insert "old tail") (goto-char 1)
        (let ((suggestion (make-codepilot-suggestion
                           :partial partial
                           :edits (codepilot-edit-diff (current-buffer) 1 (point-max) "new tail"))))
          (codepilot-edit-preview suggestion)
          (funcall command)
          (should (equal (buffer-string) (if (eq command 'codepilot-accept-char) "n tail" "new tail")))
          (when (eq command 'codepilot-accept-char)
            (codepilot-accept-char 99)
            (should (equal (buffer-string) "new tail")))))
      (with-temp-buffer
        (insert "drop\nkeep\n") (goto-char 1)
        (codepilot-edit-preview
         (make-codepilot-suggestion
          :partial partial :edits (codepilot-edit-diff (current-buffer) 1 (point-max) "keep\n")))
        (funcall command)
        (should (equal (buffer-string) "keep\n"))))))

(ert-deftest codepilot-diff-late-insertion-boundary-restores-speculatively-replaced-source ()
  (dolist (id '(1 2))
    (with-temp-buffer
      (insert "one\ntwo\n") (goto-char (if (= id 1) 1 5))
      (let* ((descriptor (codepilot-profile-build
                          (codepilot-profile-test--context 1 (point-max) (point)) 'next-edit))
             (suggestion (codepilot-profile-test--feed descriptor (format "<|marker_%d|>ab" id))))
        (codepilot-edit-preview suggestion)
        (codepilot-accept-char)
        (should (equal (buffer-string) (if (= id 1) "a\ntwo\n" "one\na\n")))
        (codepilot-profile-test--feed descriptor (format "c<|marker_%d|>" id))
        (should (equal (codepilot-profile-test--proposed suggestion)
                       (if (= id 1) "abcone\ntwo\n" "one\nabctwo\n")))
        (codepilot-edit-preview suggestion)
        (dotimes (_ 8) (codepilot-advance))
        (should (equal (buffer-string) (if (= id 1) "abcone\ntwo\n" "one\nabctwo\n")))))))

(ert-deftest codepilot-diff-acceptance-between-every-chunk-converges ()
  (dolist (case '(("old\nkeep\n" "<|marker_1|>new\n<|marker_2|>" "new\nkeep\n")
                  ("one\ntwo\n" "<|marker_2|>abc<|marker_2|>" "one\nabctwo\n")
                  ("aaa\nbbb\n" "<|marker_1|>xxx\n<|marker_2|><|marker_2|>yyy\n<|marker_3|>" "xxx\nyyy\n")
                  ("foo(a, b)\n" "<|marker_1|>foo(x + a, b)\n<|marker_2|>" "foo(x + a, b)\n")
                  ("one\ntwo\n" "<|marker_1|>one<|marker_3|>" "one")))
    (dolist (command '(codepilot-accept-char codepilot-accept-word codepilot-accept-line))
      (with-temp-buffer
        (insert (nth 0 case)) (goto-char 1)
        (let* ((descriptor (codepilot-profile-build
                            (codepilot-profile-test--context 1 (point-max) 1) 'next-edit))
               (suggestion (plist-get descriptor :init)))
          (dolist (c (string-to-list (nth 1 case)))
            (codepilot-profile-test--feed descriptor (string c))
            (codepilot-edit-preview suggestion)
            (funcall command))
          (funcall (plist-get descriptor :finalize) suggestion)
          (codepilot-edit-install (list suggestion))
          (dotimes (_ 20) (codepilot-advance))
          (should (equal (buffer-string) (nth 2 case))))))))

(ert-deftest codepilot-diff-hunks-can-be-accepted-independently ()
  (with-temp-buffer
    (insert "old + untouched + old") (goto-char 1)
    (codepilot-edit-preview
     (make-codepilot-suggestion
      :edits (codepilot-edit-diff (current-buffer) 1 (point-max) "new + untouched + new")))
    (codepilot-advance)
    (should (equal (buffer-string) "new + untouched + old"))
    (codepilot-advance) ; jump
    (codepilot-advance) ; accept
    (should (equal (buffer-string) "new + untouched + new"))))

(provide 'codepilot-diff-test)
;;; codepilot-diff-test.el ends here
