;;; codepilot-profile-test.el --- Shared prompt/edit contracts -*- lexical-binding: t; no-byte-compile: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'codepilot)
(require 'codepilot-edit-openai)
(require 'codepilot-chatgpt)

(defconst codepilot-profile-test--insertion
  '(:format prompt :output insertion
    :prompt-template "<PRE>%{before}<MID>%{after}<END>"
    :parameters ((max_tokens . 256))))

(defun codepilot-profile-test--context (beg end point)
  (make-codepilot-context
   :buffer (current-buffer) :point point :file "demo.py"
   :before (buffer-substring-no-properties (point-min) point)
   :after (buffer-substring-no-properties point (point-max))
   :region-beg beg :region-end end))

(defun codepilot-profile-test--feed (descriptor text)
  (funcall (plist-get descriptor :on-text) text (plist-get descriptor :init)))

(defun codepilot-profile-test--proposed (suggestion)
  "Apply SUGGESTION to a copy of the current buffer's text."
  (codepilot-diff-apply
   (buffer-string)
   (mapcar (lambda (e) (list (1- (marker-position (codepilot-edit-beg e)))
                             (1- (marker-position (codepilot-edit-end e)))
                             (codepilot-edit-new-text e)))
           (codepilot-suggestion-edits suggestion))))

(ert-deftest codepilot-context-expands-abbreviated-project-roots ()
  (let ((project-find-functions (list (lambda (_) '(transient . "~/"))))
        (codepilot-related-max-files 3))
    (with-temp-buffer
      (text-mode)
      (setq buffer-file-name (expand-file-name "~/peer.txt"))
      (insert "neighbor")
      (with-temp-buffer
        (setq buffer-file-name (expand-file-name "~/main.txt"))
        (should (equal "neighbor"
                       (cdr (assoc (expand-file-name "~/peer.txt")
                                   (codepilot-context-related (codepilot--context-at-point))))))))))

(ert-deftest codepilot-context-isolates-projects-including-nested-roots ()
  (let* ((root (make-temp-file "codepilot-project" t))
         (nested (expand-file-name "nested" root))
         (project-find-functions
          (list (lambda (dir)
                  (when-let* ((base (locate-dominating-file dir ".project")))
                    (cons 'transient base)))))
         (codepilot-history--ring nil)
         (codepilot-related-max-files 3))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".project" nested) t)
          (make-directory (expand-file-name ".project" root))
          (with-temp-buffer
            (text-mode)
            (setq buffer-file-name (expand-file-name "other.txt" nested))
            (codepilot-mode 1)
            (insert "nested-project-only")
            (should codepilot-history--ring)
            (with-temp-buffer
              (text-mode)
              (setq buffer-file-name (expand-file-name "peer.txt" root))
              ;; No matching history must stay empty, even during rendering.
              (let ((ctx (codepilot--context-at-point)))
                (should-not (codepilot-context-history ctx))
                (should-not (codepilot-context-related ctx))
                (dolist (format '(text diff))
                  (let ((profile (list :extends 'next-edit :history-format format)))
                    (should-not (string-match-p
                                 "nested-project-only"
                                 (plist-get (codepilot-profile-build ctx profile) :prompt))))))
              (codepilot-mode 1)
              (insert "same-project-edit")
              (with-temp-buffer
                (setq buffer-file-name (expand-file-name "main.txt" root))
                (let* ((ctx (codepilot--context-at-point))
                       (prompt (plist-get (codepilot-profile-build ctx 'next-edit) :prompt)))
                  (should (= 1 (length (codepilot-context-history ctx))))
                  (should (= 1 (length (codepilot-context-related ctx))))
                  (should (string-match-p "same-project-edit" prompt))
                  (should-not (string-match-p "nested-project-only" prompt)))))))
      (delete-directory root t))))

(ert-deftest codepilot-context-without-project-keeps-only-this-buffers-edits ()
  (let ((codepilot-history--ring nil)
        (project-find-functions nil))
    (with-temp-buffer
      (text-mode)
      (setq buffer-file-name (expand-file-name "other.txt"))
      (codepilot-mode 1)
      (insert "other edit")
      (with-temp-buffer
        (codepilot-mode 1)
        (insert "my edit")
        (let ((ctx (codepilot--context-at-point)))
          (should-not (codepilot-context-related ctx))
          (should (equal '("my edit")
                         (mapcar (lambda (e) (alist-get 'new-text e))
                                 (codepilot-context-history ctx)))))
        (let ((codepilot-history-max-entries 0))
          (should-not (codepilot-context-history (codepilot--context-at-point))))))))

(ert-deftest codepilot-profile-context-includes-final-unterminated-line ()
  (with-temp-buffer
    (insert "first\nlast")
    (let* ((codepilot-related-max-files 0)
           (context (codepilot--context-at-point))
           (descriptor (codepilot-profile-build context 'next-edit)))
      (should (= (codepilot-context-region-end context) (point-max)))
      (should (string-match-p
               (regexp-quote "last<|user_cursor|><|marker_3|>")
               (plist-get descriptor :prompt))))))

(ert-deftest codepilot-profile-data-adaptation-is-literal-and-nondestructive ()
  (with-temp-buffer
    (insert "literal %{after} END")
    (let* ((before (copy-tree codepilot-profiles))
           (descriptor (codepilot-profile-build
                        (codepilot-profile-test--context 1 (point-max) 17)
                        codepilot-profile-test--insertion)))
      (should (equal (plist-get descriptor :prompt) "<PRE>literal %{after}<MID> END<END>"))
      (should (equal codepilot-profiles before))
      (should-error (codepilot-profile-render "%{missing}" nil))
      (let ((codepilot-profiles '((a . (:extends b)) (b . (:extends a)))))
        (should-error (codepilot-profile-resolve 'a))))))

(ert-deftest codepilot-profile-custom-raw-prompt-uses-window-fields ()
  (with-temp-buffer
    (insert "head\nold\nfoot")
    (let* ((codepilot-history--ring nil)
           (context (codepilot-profile-test--context 6 10 7))
           (profile '(:format prompt :output insertion :region-newline t
                      :prompt-template "[tail]%{after_region}\n[head]%{related}%{file}\n%{before_region}\n%{marked_region}\n%{next_marker}\n[answer]"
                      :related-template "[file]%{file}\n%{content}\n")))
      (setf (codepilot-context-related context) '(("other.py" . "value")))
      (should (equal
               (plist-get (codepilot-profile-build context profile) :prompt)
               (concat "[tail]foot\n[head][file]other.py\nvalue\n"
                       "demo.py\nhead\n\n"
                       "<|marker_1|>o<CURSOR>ld\n<|marker_2|>\n"
                       "<|marker_3|>\n[answer]")))
      (let ((last (codepilot-profile-build
                   (codepilot-profile-test--context 10 (point-max) (point-max)) profile)))
        (should (string-match-p
                 (regexp-quote "<|marker_1|>foot<CURSOR>\n<|marker_2|>")
                 (plist-get last :prompt)))))))

(ert-deftest codepilot-profile-custom-markers-stream-without-leaking-fragments ()
  (with-temp-buffer
    (insert "old\n")
    (let* ((descriptor (codepilot-profile-build
                        (codepilot-profile-test--context 1 (point-max) 2)
                        '(:extends next-edit :boundaries region
                          :marker-prefix "[EDIT:" :marker-suffix "]" :cursor "<POINT>")))
           (wire "[EDIT:1]new<POINT>\n[EDIT:2]")
           (acc ""))
      (dolist (character (string-to-list wire))
        (setq acc (concat acc (string character)))
        (let* ((suggestion (codepilot-profile-test--feed descriptor (string character)))
               (edit (car (codepilot-suggestion-edits suggestion))))
          (when edit
            (should (string-prefix-p (codepilot-edit-new-text edit) "new\n")))))
      (let* ((suggestion (funcall (plist-get descriptor :finalize)
                                  (plist-get descriptor :init)))
             (edit (car (codepilot-suggestion-edits suggestion))))
        (should (equal (codepilot-edit-new-text edit) "new"))
        (should (= (codepilot-edit-beg edit) 1))
        (should (= (codepilot-edit-end edit) (1- (point-max))))))))

(ert-deftest codepilot-profile-multiple-edits-insertion-deletion-and-noop ()
  (with-temp-buffer
    (insert "aaa\nbbb\nccc\n")
    (let* ((descriptor (codepilot-profile-build
                        (codepilot-profile-test--context 1 (point-max) 2) 'next-edit))
           (suggestion (codepilot-profile-test--feed
                        descriptor "<|marker_1|>new\n<|marker_2|>\n<|marker_3|><|marker_4|>")))
      (funcall (plist-get descriptor :finalize) suggestion)
      (let ((edits (codepilot-suggestion-edits suggestion)))
        (should (= (length edits) 2))
        (should (= (codepilot-edit-beg (car edits)) 1))
        (should (= (codepilot-edit-end (car edits)) 4))
        (should (equal (codepilot-edit-new-text (cadr edits)) ""))
        (should (equal (codepilot-profile-test--proposed suggestion) "new\nbbb\n"))))
    (let* ((descriptor (codepilot-profile-build
                        (codepilot-profile-test--context 1 (point-max) 2) 'next-edit))
           (suggestion (codepilot-profile-test--feed descriptor "<|marker_2|>inserted<|marker_2|>")))
      (should (codepilot-edit-insertion-p (car (codepilot-suggestion-edits suggestion)))))
    (let* ((descriptor (codepilot-profile-build
                        (codepilot-profile-test--context 1 (point-max) 2) 'next-edit))
           (suggestion (codepilot-profile-test--feed descriptor " \n")))
      (funcall (plist-get descriptor :finalize) suggestion)
      (should-not (codepilot-suggestion-edits suggestion)))))

(ert-deftest codepilot-profile-rejects-malformed-unknown-overlapping-and-truncated-edits ()
  (dolist (wire '("explanation" "<|marker_99|>oops<|marker_2|>"
                  "<|marker_2|>oops<|marker_1|>"
                  "<|marker_1|>one<|marker_2|><|marker_1|>two<|marker_2|>"
                  "<|marker_1|>unclosed" "<|marker_1|>partial<|mark"))
    (with-temp-buffer
      (insert "old\n")
      (let ((descriptor (codepilot-profile-build
                         (codepilot-profile-test--context 1 (point-max) 2) 'next-edit)))
        (should-error
         (progn
           (codepilot-profile-test--feed descriptor wire)
           (funcall (plist-get descriptor :finalize) (plist-get descriptor :init))))))))

(ert-deftest codepilot-profile-streaming-accept-reanchors-shared-marker-decoder ()
  (with-temp-buffer
    (insert "old\n") (goto-char 1)
    (let* ((descriptor (codepilot-profile-build
                        (codepilot-profile-test--context 1 (point-max) 1) '(:extends next-edit :boundaries region)))
           (suggestion (codepilot-profile-test--feed descriptor "<|marker_1|>ne")))
      (codepilot-edit-preview suggestion)
      (codepilot-accept-char 2)
      (should (equal (buffer-string) "ne\n"))
      (codepilot-profile-test--feed descriptor "w\n<|marker_2|>")
      (funcall (plist-get descriptor :finalize) suggestion)
      (codepilot-edit-install (list suggestion))
      (codepilot-advance)
      (should (equal (buffer-string) "new\n")))))

(ert-deftest codepilot-profile-insertion-profile-survives-empty-chunks-and-acceptance ()
  (with-temp-buffer
    (let* ((descriptor (codepilot-profile-build
                        (codepilot-profile-test--context 1 1 1) codepilot-profile-test--insertion))
           (suggestion (codepilot-profile-test--feed descriptor "")))
      (codepilot-edit-preview suggestion)
      (codepilot-profile-test--feed descriptor "ab")
      (codepilot-edit-preview suggestion)
      (codepilot-accept-char 1)
      (codepilot-profile-test--feed descriptor "c")
      (codepilot-edit-preview suggestion)
      (should (equal (buffer-string) "a"))
      (should (equal (codepilot-edit-new-text
                       (car (codepilot-suggestion-edits suggestion))) "bc")))))

(ert-deftest codepilot-profile-marker-insertion-reconciles-accepted-stream-text ()
  (dolist (id '(2 3))
    (with-temp-buffer
      (insert "one\ntwo\n")
      (goto-char (if (= id 2) 5 (point-max)))
      (let* ((descriptor (codepilot-profile-build
                          (codepilot-profile-test--context 1 (point-max) (point)) 'next-edit))
             (suggestion (codepilot-profile-test--feed
                          descriptor (format "<|marker_%d|>ab" id))))
        (codepilot-edit-preview suggestion)
        (codepilot-accept-char 1)
        (codepilot-profile-test--feed descriptor (format "c<|marker_%d|>" id))
        (funcall (plist-get descriptor :finalize) suggestion)
        (codepilot-edit-install (list suggestion))
        (codepilot-advance)
        (should (equal (buffer-string) (if (= id 2) "one\nabctwo\n" "one\ntwo\nabc")))))))

(ert-deftest codepilot-profile-adjacent-edits-apply-in-order ()
  (dolist (case '(("<|marker_1|>xxx\n<|marker_2|><|marker_2|>yyy\n<|marker_3|>"
                   "xxx\nyyy\n")
                  ("<|marker_1|>xxx\n<|marker_2|><|marker_2|>inserted\n<|marker_2|>"
                   "xxx\ninserted\nbbb\n")))
    (with-temp-buffer
      (insert "aaa\nbbb\n") (goto-char 1)
      (let* ((descriptor (codepilot-profile-build
                          (codepilot-profile-test--context 1 (point-max) 1) 'next-edit))
             (suggestion (codepilot-profile-test--feed descriptor (car case))))
        (funcall (plist-get descriptor :finalize) suggestion)
        (codepilot-edit-install (list suggestion))
        (dotimes (_ 4) (codepilot-advance))
        (should (equal (buffer-string) (cadr case))))))
  (with-temp-buffer
    (insert "aaa\nbbb\n") (goto-char 5)
    (let* ((descriptor (codepilot-profile-build
                        (codepilot-profile-test--context 1 (point-max) 5) 'next-edit))
           (suggestion (codepilot-profile-test--feed
                        descriptor "<|marker_2|>xx<|marker_2|><|marker_2|>y")))
      (codepilot-edit-preview suggestion)
      (codepilot-accept-char 1)
      (codepilot-profile-test--feed descriptor "y<|marker_2|>")
      (funcall (plist-get descriptor :finalize) suggestion)
      (codepilot-edit-install (list suggestion))
      (dotimes (_ 4) (codepilot-advance))
      (should (equal (buffer-string) "aaa\nxxyybbb\n")))))

(ert-deftest codepilot-profile-both-transports-share-contract-and-wire-differs ()
  (with-temp-buffer
    (insert "old\n")
    (let* ((codepilot-profile 'next-edit)
           (context (codepilot-profile-test--context 1 (point-max) 2))
           (local (codepilot-edit-openai-descriptor context codepilot-profile))
           (cloud (codepilot-chatgpt-descriptor context))
           (messages (alist-get 'messages (plist-get local :body)))
           (input (alist-get 'input (plist-get cloud :body))))
      (should (equal (alist-get 'content (aref messages 0))
                     (alist-get 'instructions (plist-get cloud :body))))
      (should (equal (alist-get 'content (aref messages 1))
                     (alist-get 'content (aref input 0))))
      (dolist (descriptor (list local cloud))
        (should (functionp (plist-get descriptor :on-text)))
        (let ((suggestion (codepilot-profile-test--feed descriptor "<|marker_1|>new\n<|marker_2|>")))
          (should (equal (codepilot-edit-new-text (car (codepilot-suggestion-edits suggestion))) "new"))))
      (let ((codepilot-profile codepilot-profile-test--insertion))
        (should-error (codepilot-chatgpt-descriptor context))))))

(ert-deftest codepilot-profile-shared-decoder-consumes-both-local-wire-formats ()
  (dolist (format '(chat prompt))
    (with-temp-buffer
      (insert "old\n")
      (let* ((descriptor (codepilot-edit-openai-descriptor
                          (codepilot-profile-test--context 1 (point-max) 2)
                          (list :extends 'next-edit :format format :boundaries 'region)))
             (handler (codepilot-edit-openai--make-stream-handler
                       (vector descriptor) (lambda (s _) (codepilot-edit-preview s))
                       (lambda (ss) (codepilot-edit-install (append ss nil))))))
        (dolist (part '("<|mar" "ker_1|>new\n<|marker_" "2|>"))
          (funcall handler
                   (concat "data: "
                           (json-encode
                            `((choices . [,(if (eq format 'chat)
                                               `((delta . ((content . ,part))))
                                             `((text . ,part)))])))
                           "\n\n")))
        (funcall handler "data: [DONE]\n\n")
        (should (equal (codepilot-edit-new-text
                         (car (codepilot-suggestion-edits (codepilot-edit--current)))) "new"))
        (should-not (codepilot-suggestion-partial (codepilot-edit--current)))))))

(ert-deftest codepilot-profile-custom-decoder-is-independent-of-transport-and-request ()
  (with-temp-buffer
    (let* ((context (codepilot-profile-test--context 1 1 1))
           (codepilot-profile
            (lambda (ctx)
              (let ((raw "")
                    (buffer (codepilot-context-buffer ctx))
                    (anchor (codepilot-edit--marker (codepilot-context-point ctx)
                                                    (codepilot-context-buffer ctx))))
                (list :format 'chat :prompt (codepilot-context-before ctx)
                      :instructions "Return JSON with a text field."
                      :init (make-codepilot-suggestion)
                      :on-text (lambda (text suggestion)
                                 (setq raw (concat raw text)) suggestion)
                      :finalize (lambda (suggestion)
                                  (let ((text (alist-get 'text (json-parse-string raw :object-type 'alist))))
                                    (unless (stringp text) (error "Missing text"))
                                    (setf (codepilot-suggestion-edits suggestion)
                                          (list (codepilot-edit-make-insertion buffer anchor text)))
                                    suggestion))))))
           (local (codepilot-edit-openai-descriptor context codepilot-profile))
           (cloud (codepilot-chatgpt-descriptor context))
           (handler (codepilot-edit-openai--make-stream-handler
                     (vector local) #'ignore (lambda (ss) (codepilot-edit-preview (aref ss 0))))))
      ;; Interleave independent requests through different wire adapters.
      (funcall handler "data: {\"choices\":[{\"delta\":{\"content\":\"{\\\"text\\\":\"}}]}\n\n")
      (codepilot-profile-test--feed cloud "{\"text\":\"cloud\"}")
      (should-not (codepilot-suggestion-edits (plist-get cloud :init)))
      (funcall handler "data: {\"choices\":[{\"delta\":{\"content\":\"\\\"local\\\"}\"}}]}\n\ndata: [DONE]\n\n")
      (let ((suggestion (funcall (plist-get cloud :finalize) (plist-get cloud :init))))
        (should (equal (codepilot-edit-new-text (car (codepilot-suggestion-edits suggestion))) "cloud")))
      (should (equal (codepilot-edit-new-text (car (codepilot-suggestion-edits (plist-get local :init)))) "local"))
      (should-error (codepilot-profile-build context (lambda (_) '(:format chat :prompt "missing decoder")))))))

(provide 'codepilot-profile-test)
;;; codepilot-profile-test.el ends here
