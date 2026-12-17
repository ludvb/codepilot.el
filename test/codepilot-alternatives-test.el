;;; codepilot-alternatives-test.el --- Saved and streamed candidates -*- lexical-binding: t; no-byte-compile: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Run: emacs -Q --batch -L . -L test -l test/codepilot-alternatives-test.el \
;;        -f ert-run-tests-batch-and-exit

(require 'codepilot-cancellation-test)
(require 'codepilot-chatgpt-completion-test)

(ert-deftest codepilot-alternatives-regenerate-and-browse-without-stealing-selection ()
  (codepilot-test--with-state
    (insert "source") (goto-char 2)
    (codepilot-complete)
    (let* ((first (car codepilot-test--calls))
           (context (codepilot-test--call-context first)))
      (codepilot-test--send first "A" :done t)
      ;; A jump command may have moved point without changing source context.
      (goto-char 4)
      (codepilot-complete-next)
      (let ((second (car codepilot-test--calls)))
        (should (eq context (codepilot-test--call-context second)))
        (should-not (codepilot-test--text)) ; pending selection
        (codepilot-complete-previous)
        (should (equal (codepilot-test--text) "A"))
        (codepilot-test--send second "B")
        (should (equal (codepilot-test--text) "A"))
        (codepilot-complete-next)
        (should (equal (codepilot-test--text) "B"))
        (codepilot-complete-previous)
        (codepilot-test--send second "B final" :done t)
        (should (equal (codepilot-test--text) "A"))
        (codepilot-complete-previous) ; clamp, never request or wrap
        (should (= (length codepilot-test--calls) 2))
        (codepilot-complete-next)
        (should (equal (codepilot-test--text) "B final"))
        (codepilot-complete-next)
        (codepilot-complete-next) ; coalesce while the third request is pending
        (should (= (length codepilot-test--calls) 3))
        (codepilot-test--send (car codepilot-test--calls) "C" :done t)
        (should (= (length codepilot-edit--alts) 3))
        (should (equal (codepilot-test--text) "C"))
        (should (equal (buffer-string) "source"))))))

(ert-deftest codepilot-alternatives-failure-empty-answer-and-startup-error-keep-saved ()
  (dolist (outcome '(failure empty startup))
    (codepilot-test--with-state
      (codepilot-complete)
      (codepilot-test--send (car codepilot-test--calls) "saved" :done t)
      (if (eq outcome 'startup)
          (let ((codepilot-test--backend-action (lambda (_) (error "startup failure"))))
            (should-error (codepilot-complete-next)))
        (codepilot-complete-next)
        (let ((call (car codepilot-test--calls)))
          (codepilot-test--send call "unfinished")
          (if (eq outcome 'failure)
              (funcall (codepilot-test--call-callback call) nil :done t :error "failed")
            (funcall (codepilot-test--call-callback call) (make-codepilot-suggestion) :done t))
          (codepilot-test--send call "late" :done t)))
      (should-not codepilot--active-request)
      (should (= (length codepilot-edit--alts) 1))
      (should (equal (codepilot-test--text) "saved"))
      (codepilot-complete-next)
      (codepilot-test--send (car codepilot-test--calls) "retry" :done t)
      (should (= (length codepilot-edit--alts) 2)))))

(ert-deftest codepilot-alternatives-accepting-older-candidate-cancels-new-request ()
  (dolist (whole '(nil t))
    (codepilot-test--with-state
      (codepilot-complete)
      (codepilot-test--send (car codepilot-test--calls) "saved" :done t)
      (codepilot-complete-next)
      (let ((call (car codepilot-test--calls)))
        (codepilot-test--send call "pending")
        (codepilot-complete-previous)
        (if whole (codepilot-accept-all) (codepilot-accept-char))
        (should (= (codepilot-test--call-cancels call) 1))
        (should-not codepilot--active-request)
        (should-not codepilot--alternative-context)
        (codepilot-test--send call "late" :done t)
        (should (equal (buffer-string) (if whole "saved" "s")))
        (should (equal (codepilot-test--text) (unless whole "aved")))))))

(ert-deftest codepilot-alternatives-granular-accept-keeps-only-selected-stream ()
  (codepilot-test--with-state
    (codepilot-complete)
    (codepilot-test--send (car codepilot-test--calls) "saved" :done t)
    (codepilot-complete-next)
    (let* ((call (car codepilot-test--calls))
           (selected (codepilot-test--suggestion call "BC")))
      (funcall (codepilot-test--call-callback call) selected :candidate 7)
      (codepilot-accept-char)
      (should (equal (buffer-string) "B"))
      (should (= (length codepilot-edit--alts) 1))
      (should (= (codepilot-test--call-cancels call) 0))
      (codepilot-test--send call "ignored" :candidate 8)
      (setf (codepilot-edit-new-text (car (codepilot-suggestion-edits selected))) "CD")
      (funcall (codepilot-test--call-callback call) selected :candidate 7)
      (should (equal (codepilot-test--text) "CD"))
      ;; A final event can belong to an ignored candidate or carry no update.
      (funcall (codepilot-test--call-callback call) nil :done t)
      (should (= (length codepilot-edit--alts) 1))
      (codepilot-accept-all)
      (should (equal (buffer-string) "BCD")))))

(ert-deftest codepilot-alternatives-source-change-and-dismiss-reset-context ()
  (dolist (invalidate '(edit dismiss fresh))
    (codepilot-test--with-state
      (codepilot-complete)
      (let ((context codepilot--alternative-context))
        (codepilot-test--send (car codepilot-test--calls) "saved" :done t)
        (pcase invalidate
          ('edit (insert "changed"))
          ('dismiss (codepilot-clear))
          ('fresh (codepilot-complete)))
        (unless (eq invalidate 'fresh)
          (should-not codepilot--alternative-context)
          (codepilot-complete-next))
        (should-not (eq context codepilot--alternative-context))
        (codepilot-test--send (car codepilot-test--calls) "new" :done t)
        (should (= (length codepilot-edit--alts) 1))))))

(defun codepilot-alternatives-test--choices (&rest choices)
  "Encode CHOICES as indexed text deltas. Each entry is (INDEX TEXT)."
  (concat "data: "
          (json-encode `((choices . ,(vconcat (mapcar
                                              (lambda (c) `((index . ,(car c)) (text . ,(cadr c))))
                                              choices)))))
          "\n\n"))

(ert-deftest codepilot-alternatives-local-multiple-choices-have-independent-decoders ()
  (codepilot-test--with-state
    (codepilot-test--with-transport
      (let ((codepilot-edit-extra-body '((n . 2))))
        (codepilot-complete)
        (codepilot-test--output child (codepilot-alternatives-test--choices '(0 "aa") '(1 "bb")))
        (should (= (length codepilot-edit--alts) 2))
        (should (equal (codepilot-test--text) "aa"))
        (codepilot-complete-next)
        (should (equal (codepilot-test--text) "bb"))
        (let ((preview codepilot-edit--fresh-prev))
          (codepilot-test--output child (codepilot-alternatives-test--choices '(0 "a")))
          (should (equal codepilot-edit--fresh-prev preview))
          (should (equal (codepilot-test--text) "bb")))
        (codepilot-accept-char)
        (should (equal (buffer-string) "b"))
        (codepilot-test--output child (codepilot-alternatives-test--choices '(0 "ignored") '(1 "c")))
        (codepilot-test--output child "data: [DONE]\n\n")
        (should (= (length codepilot-edit--alts) 1))
        (should (equal (codepilot-test--text) "bc"))
        (codepilot-accept-all)
        (should (equal (buffer-string) "bbc"))))))

(ert-deftest codepilot-alternatives-local-invalid-choice-preserves-earlier-request ()
  (dolist (wire '("data: {\"choices\":[{\"index\":2,\"text\":\"bad\"}]}\n\n"
                  "data: {\"choices\":[{\"text\":\"missing index\"}]}\n\n"))
    (codepilot-test--with-state
      (codepilot-complete)
      (codepilot-test--send (car codepilot-test--calls) "saved" :done t)
      (codepilot-test--with-transport
        (let ((codepilot-edit-extra-body '((n . 2))))
          (codepilot-complete-next)
          (codepilot-test--output child (codepilot-alternatives-test--choices '(0 "partial") '(1 "other")))
          (codepilot-test--output child wire)
          (should-not codepilot--active-request)
          (should (= (length codepilot-edit--alts) 1))
          (should (equal (codepilot-test--text) "saved")))))))

(ert-deftest codepilot-alternatives-chatgpt-regeneration-preserves-wire-context ()
  (codepilot-chatgpt-test--editor
    (insert "source") (goto-char 3)
    (codepilot-chatgpt-test--transport
      (codepilot-complete)
      (codepilot-chatgpt-test--deliver (car children)
                                     '((event . "delta") (text . "A")) '((event . "completed")))
      (let ((body (cdar requests)))
        (goto-char 5)
        (codepilot-complete-next)
        (should (equal body (cdar requests))))
      (let ((child (car children)))
        (codepilot-complete-previous)
        (codepilot-chatgpt-test--deliver child '((event . "delta") (text . "B")))
        (codepilot-chatgpt-test--deliver child '((event . "completed")))
        (should (equal (codepilot-chatgpt-test--answer) "A"))
        (should (= (length codepilot-edit--alts) 2))
        (codepilot-complete-next)
        (should (equal (codepilot-chatgpt-test--answer) "B"))
        (codepilot-complete-previous)
        (codepilot-accept-all) ; jump back to the original request point
        (codepilot-accept-all)
        (should (equal (buffer-string) "soAurce"))))))

(ert-deftest codepilot-alternatives-local-validates-all-choices-before-installing ()
  (codepilot-test--with-state
    (codepilot-complete)
    (codepilot-test--send (car codepilot-test--calls) "saved" :done t)
    (codepilot-test--with-transport
      (let ((codepilot-profile 'next-edit)
            (codepilot-edit-extra-body '((n . 2))))
        (codepilot-complete-next)
        ;; Interleave indices out of order. A valid first choice cannot hide
        ;; another choice's unfinished replacement at terminal validation.
        (codepilot-test--output
         child (codepilot-alternatives-test--choices
                '(1 "<|marker_1|>unfinished") '(0 "<|marker_1|>valid<|marker_2|>")))
        (codepilot-test--output child "data: [DONE]\n\n")
        (should-not codepilot--active-request)
        (should (= (length codepilot-edit--alts) 1))
        (should (equal (codepilot-test--text) "saved"))
        (should (equal (buffer-string) ""))))))

(ert-deftest codepilot-alternatives-local-cancellation-stops-final-candidate-deliveries ()
  (codepilot-test--with-state
    (codepilot-test--with-transport
      (let ((codepilot-edit-extra-body '((n . 2))) cancel finals)
        (setq cancel
              (codepilot--request-edits
               'openai (codepilot--context-at-point)
               (lambda (s &rest keys)
                 (unless (codepilot-suggestion-partial s)
                   (push (plist-get keys :candidate) finals)
                   (funcall cancel)))))
        (codepilot-test--output child (codepilot-alternatives-test--choices '(0 "A") '(1 "B")))
        (codepilot-test--output child "data: [DONE]\n\n")
        (should (equal finals '(0)))
        (should-not (codepilot-test--process-live child))))))

(provide 'codepilot-alternatives-test)
;;; codepilot-alternatives-test.el ends here
