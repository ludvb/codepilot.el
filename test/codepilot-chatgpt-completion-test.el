;;; codepilot-chatgpt-completion-test.el --- Subscription completion tests -*- lexical-binding: t; no-byte-compile: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Run: emacs -Q --batch -L . -l test/codepilot-chatgpt-completion-test.el \
;;        -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'codepilot)
(require 'codepilot-chatgpt)

(defmacro codepilot-chatgpt-test--editor (&rest body)
  "Run BODY with an isolated completion buffer and lifecycle state."
  (declare (indent 0) (debug t))
  (list 'let
        '((codepilot-backend 'chatgpt)
          (codepilot-profile '(:format chat :output insertion
                               :instructions "Complete code at %{cursor}."
                               :prompt-template "%{history}%{before}%{cursor}%{after}"
                               :history-format text :parameters ((max_tokens . 1))))
          (codepilot-model "gpt-6-luna")
          (codepilot-chatgpt-python (executable-find "python3"))
          (codepilot-chatgpt--process nil)
          (codepilot-spinner nil) (codepilot-mode-line nil)
          (codepilot--spin-count 0) (codepilot--spin-timer nil)
          (codepilot-display-p nil) (codepilot-related-max-files 0)
          (codepilot-history--ring nil)
          (codepilot-completion-start-hook nil)
          (codepilot-completion-finish-hook nil)
          (origin (generate-new-buffer " *chatgpt-completion-test*")))
        (list 'unwind-protect
              (cons 'with-current-buffer (cons 'origin body))
              '(when (buffer-live-p origin) (kill-buffer origin)))
        '(should (= codepilot--spin-count 0))))

(defmacro codepilot-chatgpt-test--transport (&rest body)
  "Run BODY through real process/filter ownership with controlled helper output."
  (declare (indent 0) (debug t))
  (list 'let '(children requests messages logs)
        (list 'cl-letf
              '(((symbol-function 'codepilot-chatgpt--make-helper)
                 (lambda (&rest _)
                   (let ((child (make-process :name "chatgpt-fixture" :command '("cat")
                                              :connection-type 'pipe :noquery t
                                              :filter #'codepilot-chatgpt--filter
                                              :sentinel #'codepilot-chatgpt--sentinel))
                         (stderr (make-pipe-process :name "chatgpt-fixture-stderr"
                                                    :noquery t :filter #'ignore)))
                     (process-put child 'stderr stderr)
                     (process-put child 'action "complete")
                     (push child children)
                     child)))
                ((symbol-function 'process-send-string)
                 (lambda (child data) (push (cons child data) requests)))
                ((symbol-function 'process-send-eof) #'ignore)
                ((symbol-function 'message)
                 (lambda (format &rest args) (push (apply #'format format args) messages)))
                ((symbol-function 'codepilot-log)
                 (lambda (level format &rest args)
                   (push (cons level (apply #'format format args)) logs))))
              (append (list 'unwind-protect (cons 'progn body))
                      '((dolist (child children) (codepilot-chatgpt--dispose child)))))))

(defun codepilot-chatgpt-test--wire (&rest events)
  (mapconcat (lambda (event) (concat (json-encode event) "\n")) events ""))

(defun codepilot-chatgpt-test--answer ()
  (when-let* ((edit (codepilot-edit--active-edit (codepilot-edit--current))))
    (codepilot-edit-new-text edit)))

(defun codepilot-chatgpt-test--deliver (child &rest events)
  (codepilot-chatgpt--filter child (apply #'codepilot-chatgpt-test--wire events)))

(defun codepilot-chatgpt-test--wait (predicate)
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (should (funcall predicate))))

(ert-deftest codepilot-chatgpt-completion-descriptor-preserves-context-and-history ()
  (codepilot-chatgpt-test--editor
    (insert "before å after")
    (goto-char 9)
    (let ((codepilot-chatgpt-reasoning-effort "low")
          (codepilot-edit-extra-body '((temperature . 0.5) (model . "wrong")))
          (codepilot-history--ring
           `(((scope . ,(current-buffer)) (file . "fixture.el")
              (before . "prefix") (old-len . 2)
              (old-text . "old") (new-text . "new") (after . "suffix")))))
      (codepilot-chatgpt-test--transport
        (codepilot-complete)
        (let* ((json-object-type 'alist) (json-array-type 'list)
               (request (json-read-from-string (cdar requests)))
               (body (alist-get 'body request))
               (input (alist-get 'input body))
               (content (alist-get 'content (car input))))
          (should (equal (sort (mapcar #'car body) #'string<)
                         '(input instructions model reasoning store stream)))
          (should (equal (alist-get 'model body) "gpt-6-luna"))
          (should (equal (alist-get 'reasoning body) '((effort . "low"))))
          (should (eq (alist-get 'store body) :json-false))
          (should (eq (alist-get 'stream body) t))
          (should (equal (alist-get 'role (car input)) "user"))
          (should (string-match-p "fixture.el" content))
          (should (string-match-p "before å<CURSOR> after" content))
          (should-not (string-match-p "/no_think" content))
          (should (= (alist-get 'max_answer_chars request) 8192)))
        (codepilot-clear)))))

(ert-deftest codepilot-chatgpt-completion-fragmentation-overlay-and-final-accept ()
  (codepilot-chatgpt-test--editor
    (insert "prefix")
    (let ((finishes 0))
      (let ((codepilot-completion-finish-hook (list (lambda (_) (cl-incf finishes)))))
        (codepilot-chatgpt-test--transport
          (codepilot-complete)
          (let* ((child (car children))
                 (wire (codepilot-chatgpt-test--wire
                        '((event . "status") (message . "Renewing…"))
                        '((event . "delta") (text . " å"))
                        '((event . "delta") (text . "\nnext")))))
            (dolist (character (string-to-list wire))
              (codepilot-chatgpt--filter child (string character)))
            (should (equal (codepilot-chatgpt-test--answer) " å\nnext"))
            (should (equal (substring-no-properties
                            (overlay-get (car codepilot-edit--overlays) 'after-string))
                           " å\nnext"))
            (should (equal (buffer-string) "prefix"))
            (should (codepilot-suggestion-partial (codepilot-edit--current)))
            (codepilot-chatgpt-test--deliver
             child '((event . "completed") (message . "Verified."))
             '((event . "delta") (text . "late")) '((event . "completed")))
            (should (= finishes 1))
            (should-not (process-live-p child))
            (should-not (process-live-p (process-get child 'stderr)))
            (should-not (process-get child 'timer))
            (should-not (process-get child 'pending))
            (should-not codepilot--active-request)
            (should (= codepilot--generating 0))
            (should-not (codepilot-suggestion-partial (codepilot-edit--current)))
            (codepilot-accept-all)
            (should (equal (buffer-string) "prefix å\nnext"))
            (should-not codepilot-edit--alts)
            (should-not messages)
            (should-not logs)))))))

(ert-deftest codepilot-chatgpt-completion-empty-answer-is-dropped ()
  (codepilot-chatgpt-test--editor
    (codepilot-chatgpt-test--transport
      (codepilot-complete)
      (codepilot-chatgpt-test--deliver (car children) '((event . "completed")))
      (should-not codepilot-edit--alts)
      (should-not codepilot-edit--overlays)
      (should-not codepilot--active-request)
      (should-not logs))))

(ert-deftest codepilot-chatgpt-completion-failure-discards-stream-once ()
  (dolist (ending '(error eof malformed oversized))
    (codepilot-chatgpt-test--editor
      (let ((finishes 0))
        (let ((codepilot-completion-finish-hook (list (lambda (_) (cl-incf finishes)))))
          (codepilot-chatgpt-test--transport
            (codepilot-complete)
            (let ((child (car children)))
              (codepilot-chatgpt-test--deliver child '((event . "delta") (text . "partial")))
              (pcase ending
                ('error (codepilot-chatgpt-test--deliver
                         child '((event . "error") (code . "usage_limit") (message . "Usage limited."))
                         '((event . "completed"))))
                ('eof (delete-process child))
                ('malformed (codepilot-chatgpt--filter child "traceback raw-secret\n"))
                ('oversized (codepilot-chatgpt--filter child (make-string (1+ (* 1024 1024)) ?x))))
              (codepilot-chatgpt-test--deliver child '((event . "completed"))
                                               '((event . "delta") (text . "late")))
              (should-not codepilot-edit--alts)
              (should-not codepilot-edit--overlays)
              (should-not codepilot--active-request)
              (should (= finishes 0))
              (should (= (length logs) 1))
              (should-not (string-match-p "raw-secret" (cdar logs)))
              (should-not (process-live-p child)))))))))

(ert-deftest codepilot-chatgpt-completion-lifecycle-cancels-silently ()
  (dolist (action '(clear disable kill major-mode external-edit))
    (dolist (partial '(nil t))
      (codepilot-chatgpt-test--editor
        (codepilot-chatgpt-test--transport
          (codepilot-mode 1)
          (codepilot-complete)
          (let* ((child (car children))
                 (timer (process-get child 'timer)))
            (codepilot-chatgpt-test--deliver child '((event . "status") (message . "Renewing…")))
            (when partial
              (codepilot-chatgpt-test--deliver child '((event . "delta") (text . "partial"))))
            (pcase action
              ('clear (codepilot-clear) (codepilot-clear))
              ('disable (codepilot-mode -1))
              ('kill (kill-buffer origin))
              ('major-mode (fundamental-mode))
              ('external-edit (insert "external")))
            (codepilot-chatgpt-test--deliver child '((event . "completed")))
            (should-not (process-live-p child))
            (should-not (process-live-p (process-get child 'stderr)))
            (should-not (memq timer timer-list))
            (should-not (process-get child 'timer))
            (should-not (process-get child 'pending))
            (when (buffer-live-p origin)
              (with-current-buffer origin
                (should-not codepilot-edit--alts)
                (should-not codepilot--active-request)))
            (should-not messages)
            (should-not logs)))))))

(ert-deftest codepilot-chatgpt-completion-replacement-and-two-buffers ()
  (codepilot-chatgpt-test--editor
    (codepilot-chatgpt-test--transport
      (codepilot-complete)
      (let ((old (car children)))
        (codepilot-complete)
        (let ((current (car children))
              (other (generate-new-buffer " *chatgpt-second*")))
          (unwind-protect
              (progn
                (with-current-buffer other (codepilot-complete))
                (let ((second (car children)))
                  (should (= codepilot--spin-count 2))
                  (codepilot-chatgpt-test--deliver old '((event . "delta") (text . "old"))
                                                 '((event . "completed")))
                  (should-not codepilot-edit--alts)
                  (codepilot-chatgpt-test--deliver current '((event . "delta") (text . "current")))
                  (codepilot-clear)
                  (should (= codepilot--spin-count 1))
                  (should (process-live-p second))
                  (codepilot-chatgpt-test--deliver second '((event . "delta") (text . "second"))
                                                    '((event . "completed")))
                  (should-not codepilot-chatgpt--process)
                  (with-current-buffer other
                    (should (equal (codepilot-chatgpt-test--answer) "second")))
                  (should-not codepilot-edit--alts)
                  (should-not messages)))
            (kill-buffer other)))))))

(ert-deftest codepilot-chatgpt-completion-reentrant-display-stops-same-chunk ()
  (codepilot-chatgpt-test--editor
    (codepilot-chatgpt-test--transport
      (codepilot-complete)
      (let ((old (car children)) (once t))
        (let ((codepilot-display-p (list (lambda ()
                                          (when once
                                            (setq once nil)
                                            (codepilot-complete))
                                          t))))
          (codepilot-chatgpt-test--deliver old
                                         '((event . "delta") (text . "old"))
                                         '((event . "delta") (text . "late"))
                                         '((event . "completed"))))
        (should (= (length children) 2))
        (should-not (process-live-p old))
        (should-not codepilot-edit--alts)
        (should (= codepilot--spin-count 1))
        (codepilot-chatgpt-test--deliver (car children) '((event . "delta") (text . "new"))
                                        '((event . "completed")))
        (should (equal (codepilot-chatgpt-test--answer) "new"))))))

(ert-deftest codepilot-chatgpt-completion-nested-output-preserves-event-order ()
  (codepilot-chatgpt-test--editor
    (codepilot-chatgpt-test--transport
      (codepilot-complete)
      (let ((child (car children)) (once t) (updates 0))
        (let ((codepilot-display-p
               (list (lambda ()
                       (cl-incf updates)
                       (when once
                         (setq once nil)
                         (codepilot-chatgpt-test--deliver
                          child '((event . "delta") (text . "c"))
                          '((event . "completed"))))
                       t))))
          ;; A preexisting fragment must be consumed before reentrant output.
          (codepilot-chatgpt--filter child "{\"event\":\"delta\",")
          (codepilot-chatgpt--filter
           child (concat "\"text\":\"a\"}\n"
                         (codepilot-chatgpt-test--wire
                          '((event . "delta") (text . "b"))))))
        (should (= updates 4)) ; three deltas and the terminal install
        (should (equal (codepilot-chatgpt-test--answer) "abc"))
        (should-not (process-live-p child))
        (should-not messages)))))

(ert-deftest codepilot-chatgpt-completion-nested-exit-waits-for-queued-terminal ()
  (dolist (completed '(nil t))
    (codepilot-chatgpt-test--editor
      (codepilot-chatgpt-test--transport
        (codepilot-complete)
        (let ((child (car children)) (once t))
          (let ((codepilot-display-p
                 (list (lambda ()
                         (when once
                           (setq once nil)
                           (codepilot-chatgpt-test--deliver
                            child (if completed '((event . "completed"))
                                    '((event . "delta") (text . "b"))))
                           ;; The real sentinel runs while the outer callback
                           ;; is still on the stack and the terminal is queued.
                           (delete-process child))
                         t))))
            (codepilot-chatgpt-test--deliver child '((event . "delta") (text . "a"))))
          (should-not codepilot--active-request)
          (should-not (process-get child 'timer))
          (if completed
              (progn
                (should (equal (codepilot-chatgpt-test--answer) "a"))
                (should-not logs)
                (should-not (codepilot-suggestion-partial (codepilot-edit--current))))
            (should-not codepilot-edit--alts)
            (should (= (length logs) 1))))))))

(ert-deftest codepilot-chatgpt-completion-reentrant-finish-preserves-new-request ()
  (codepilot-chatgpt-test--editor
    (codepilot-chatgpt-test--transport
      (codepilot-complete)
      (let ((old (car children))
            (codepilot-completion-finish-hook (list (lambda (_) (codepilot-complete)))))
        (codepilot-chatgpt-test--deliver old '((event . "delta") (text . "old"))
                                            '((event . "completed"))))
      (should (= (length children) 2))
      (should (= codepilot--spin-count 1))
      (should-not codepilot-edit--alts)
      (codepilot-chatgpt-test--deliver (car children) '((event . "delta") (text . "new"))
                                      '((event . "completed")))
      (should (equal (codepilot-chatgpt-test--answer) "new"))
      (should-not messages))))

(ert-deftest codepilot-chatgpt-completion-granular-and-full-accept-during-stream ()
  (codepilot-chatgpt-test--editor
    (codepilot-chatgpt-test--transport
      (codepilot-complete)
      (let ((child (car children)))
        (codepilot-chatgpt-test--deliver child '((event . "delta") (text . "ab")))
        (codepilot-accept-char)
        (should (equal (buffer-string) "a"))
        (should (equal (codepilot-chatgpt-test--answer) "b"))
        (should (process-live-p child))
        (codepilot-chatgpt-test--deliver child '((event . "delta") (text . "c")))
        (should (equal (codepilot-chatgpt-test--answer) "bc"))
        (codepilot-accept-all)
        (should (equal (buffer-string) "abc"))
        (should-not (process-live-p child))
        (codepilot-chatgpt-test--deliver child '((event . "delta") (text . "late"))
                                              '((event . "completed")))
        (should-not codepilot-edit--alts)
        (should-not messages)))))

(ert-deftest codepilot-chatgpt-completion-setup-failures-release-child-and-spinner ()
  (dolist (operation '(run-at-time process-send-string process-send-eof))
    (codepilot-chatgpt-test--editor
      (codepilot-chatgpt-test--transport
        (cl-letf (((symbol-function operation) (lambda (&rest _) (error "setup failure"))))
          (should-error (codepilot-complete)))
        (should children)
        (should-not (process-live-p (car children)))
        (should-not (process-live-p (process-get (car children) 'stderr)))
        (should-not (process-get (car children) 'timer))
        (should-not codepilot--active-request)
        (should-not codepilot-edit--alts)
        (should-not messages)))))

(ert-deftest codepilot-chatgpt-completion-synchronous-delivery-before-handle-return ()
  (dolist (outcome '(success failure clear replace))
    (codepilot-chatgpt-test--editor
      (codepilot-chatgpt-test--transport
        (let ((once t))
          (cl-letf (((symbol-function 'process-send-string)
                     (lambda (child _body)
                       (when once
                         (setq once nil)
                         (pcase outcome
                           ('success (codepilot-chatgpt-test--deliver
                                      child '((event . "delta") (text . "sync"))
                                      '((event . "completed"))))
                           ('failure (codepilot-chatgpt-test--deliver
                                      child '((event . "error") (code . "busy") (message . "Busy."))))
                           ('clear (codepilot-clear))
                           ('replace (codepilot-complete)))))))
            (codepilot-complete))
          (should-not (process-live-p (car (last children))))
          (pcase outcome
            ('success (should (equal (codepilot-chatgpt-test--answer) "sync")))
            ('replace
             (should (= codepilot--spin-count 1))
             (codepilot-chatgpt-test--deliver (car children) '((event . "completed"))))
            (_ (should-not codepilot-edit--alts))))))))

(ert-deftest codepilot-chatgpt-completion-ui-errors-and-timeouts-release-resources ()
  (dolist (outcome '(update finish timeout limit))
    (codepilot-chatgpt-test--editor
      (codepilot-chatgpt-test--transport
        (let ((codepilot-chatgpt-max-answer-chars 3))
          (codepilot-complete))
        (let ((child (car children)))
          (pcase outcome
            ('update
             (let ((codepilot-display-p (list (lambda () (error "render-secret")))))
               (codepilot-chatgpt-test--deliver child '((event . "delta") (text . "a")))))
            ('finish
             (let ((codepilot-completion-finish-hook (list (lambda (_) (error "finish-secret")))))
               (codepilot-chatgpt-test--deliver child '((event . "completed")))))
            ('timeout (codepilot-chatgpt--fail child "Completion timed out."))
            ('limit (codepilot-chatgpt-test--deliver child '((event . "delta") (text . "abcd")))))
          (should-not codepilot-edit--alts)
          (should-not codepilot--active-request)
          (should-not (process-live-p child))
          (should-not (process-get child 'timer))
          (should-not (string-match-p "secret" (format "%s" messages))))))))

(ert-deftest codepilot-chatgpt-completion-real-helper-stdin-eof-and-cancellation ()
  (dolist (finish '(nil t))
    (codepilot-chatgpt-test--editor
      (let* ((directory (make-temp-file "codepilot-helper" t))
             (codepilot-chatgpt-helper (expand-file-name "helper.py" directory))
             (codepilot-chatgpt-directory (expand-file-name "state" directory))
             (starter (symbol-function 'codepilot-chatgpt--make-helper))
             child)
        (unwind-protect
            (progn
              (with-temp-file codepilot-chatgpt-helper
                (insert "import json, sys, time\n"
                        "r = json.load(sys.stdin)\n"
                        "assert r['body']['input'][0]['content'].find('source-private') >= 0\n"
                        "assert r['body']['store'] is False and r['body']['stream'] is True\n"
                        "print(json.dumps({'event':'delta', 'text':'pipe å'}), flush=True)\n"
                        (if finish
                            "print(json.dumps({'event':'completed'}), flush=True)\n"
                          "time.sleep(30)\n")))
              (insert "source-private")
              (cl-letf (((symbol-function 'codepilot-chatgpt--make-helper)
                         (lambda (&rest args) (setq child (apply starter args)))))
                (codepilot-complete))
              (should (equal (process-command child)
                             (list codepilot-chatgpt-python "-I" "-u"
                                   codepilot-chatgpt-helper "complete"
                                   "--state-directory" codepilot-chatgpt-directory
                                   "--timeout" "30")))
              (codepilot-chatgpt-test--wait
               (lambda () (and (equal (codepilot-chatgpt-test--answer) "pipe å")
                               (or (not finish) (null codepilot--active-request)))))
              (should codepilot-edit--overlays)
              (let ((filter (process-filter child)) (pid (process-id child)))
                (codepilot-clear)
                (codepilot-chatgpt-test--wait (lambda () (null (process-attributes pid))))
                (funcall filter child (codepilot-chatgpt-test--wire '((event . "completed"))))
                (should-not codepilot-edit--alts)
                (should-not (process-live-p child))
                (should-not (process-get child 'timer))))
          (when child (codepilot-chatgpt--dispose child))
          (delete-directory directory t))))))

(ert-deftest codepilot-chatgpt-completion-debug-metrics-do-not-log-source-or-answer ()
  (codepilot-chatgpt-test--editor
    (let ((codepilot-logging-level 'debug))
      (insert "PRIVATE_SOURCE")
      (codepilot-chatgpt-test--transport
        (codepilot-complete)
        (let ((child (car children)))
          (codepilot-chatgpt-test--deliver
           child '((event . "delta") (text . "PRIVATE_ANSWER"))
           '((event . "completed")
             (metrics . ((catalog_ms . 321) (catalog_cache_hit . 1) (cached_tokens . 1024)
                         (input_tokens . 2048) (output_tokens . 4)
                         (private . "PRIVATE_METADATA")))))
          (let ((text (mapconcat #'cdr logs "\n")))
            (should (string-match-p "first_text elapsed_ms=" text))
            (should (string-match-p "catalog_ms=321" text))
            (should (string-match-p "catalog_cache_hit=1" text))
            (should (string-match-p "cached_tokens=1024" text))
            (should (string-match-p "reasoning_tokens=unknown" text))
            (dolist (secret '("PRIVATE_SOURCE" "PRIVATE_ANSWER" "PRIVATE_METADATA"))
              (should-not (string-match-p secret text)))))))))

(ert-deftest codepilot-chatgpt-completion-metrics-are-debug-only ()
  (let ((codepilot-logging-level 'info) logs)
    (cl-letf (((symbol-function 'codepilot-log)
               (lambda (&rest arguments) (push arguments logs))))
      (codepilot-chatgpt--log-metrics 1 '((cached_tokens . 0)))
      (should-not logs))))

(ert-deftest codepilot-chatgpt-next-edit-profile-installs-and-accepts-region ()
  (codepilot-chatgpt-test--editor
    (let ((codepilot-profile '(:extends next-edit :boundaries region)))
      (insert "old\n") (goto-char 2)
      (codepilot-chatgpt-test--transport
        (codepilot-complete)
        (let ((child (car children)))
          (codepilot-chatgpt-test--deliver
           child '((event . "delta") (text . "<|marker_1|>new\n<|mar")))
          (should codepilot-edit--overlays)
          (should-not (string-match-p
                       "marker" (substring-no-properties
                                 (overlay-get (car codepilot-edit--overlays) 'after-string))))
          (codepilot-chatgpt-test--deliver
           child '((event . "delta") (text . "ker_2|>")) '((event . "completed")))
          (should-not codepilot--active-request)
          (codepilot-advance)
          (should (equal (buffer-string) "new\n")))))))

(ert-deftest codepilot-chatgpt-next-edit-final-validation-failure-cleans-up ()
  (codepilot-chatgpt-test--editor
    (let ((codepilot-profile '(:extends next-edit :boundaries region)))
      (insert "old\n") (goto-char 2)
      (codepilot-chatgpt-test--transport
        (codepilot-complete)
        (let ((child (car children)))
          (codepilot-chatgpt-test--deliver
           child '((event . "delta") (text . "<|marker_1|>new")))
          (should codepilot-edit--overlays)
          (codepilot-chatgpt-test--deliver child '((event . "completed")))
          (should-not codepilot--active-request)
          (should-not codepilot-edit--overlays)
          (should-not (process-live-p child))
          (should (equal (buffer-string) "old\n")))))))

(ert-deftest codepilot-chatgpt-next-edit-full-accept-applies-current-diff ()
  (dolist (case '(("old\nkeep\n" "<|marker_1|>new" "new\nkeep\n")
                  ("and y\nkeep\n" "<|marker_1|>x and y\n<|marker_2|>" "x and y\nkeep\n")
                  ("old\nkeep\n" "<|marker_1|><|marker_2|>" "keep\n")))
    (codepilot-chatgpt-test--editor
      (let ((codepilot-profile 'next-edit))
        (insert (nth 0 case)) (goto-char 1)
        (codepilot-chatgpt-test--transport
          (codepilot-complete)
          (let ((child (car children)))
            (codepilot-chatgpt-test--deliver
             child `((event . "delta") (text . ,(nth 1 case))))
            (should (codepilot-suggestion-partial (codepilot-edit--current)))
            (codepilot-accept-all)
            (should (equal (buffer-string) (nth 2 case)))
            (should-not codepilot--active-request)
            (should-not (process-live-p child))
            (codepilot-chatgpt-test--deliver child '((event . "delta") (text . "ignored"))
                                           '((event . "completed")))
            (should (equal (buffer-string) (nth 2 case)))))))))

(ert-deftest codepilot-chatgpt-next-edit-granular-replacement-keeps-stream ()
  (codepilot-chatgpt-test--editor
    (let ((codepilot-profile 'next-edit))
      (insert "old tail\n") (goto-char 1)
      (codepilot-chatgpt-test--transport
        (codepilot-complete)
        (let ((child (car children)))
          (codepilot-chatgpt-test--deliver child '((event . "delta") (text . "<|marker_1|>new")))
          (should (cl-some (lambda (ov) (eq (overlay-get ov 'face) 'codepilot-edit-removed))
                           codepilot-edit--overlays))
          (codepilot-accept-char)
          (should (equal (buffer-string) "n tail\n"))
          (should codepilot--active-request)
          (should (process-live-p child))
          (codepilot-chatgpt-test--deliver
           child '((event . "delta") (text . " tail!\n<|marker_2|>")) '((event . "completed")))
          (dotimes (_ 4) (codepilot-accept-all))
          (should (equal (buffer-string) "new tail!\n")))))))

(ert-deftest codepilot-chatgpt-next-edit-full-accept-keeps-pending-later-replacement ()
  (codepilot-chatgpt-test--editor
    (let ((codepilot-profile 'next-edit))
      (insert "aaa\nbbb\n") (goto-char 1)
      (codepilot-chatgpt-test--transport
        (codepilot-complete)
        (let ((child (car children)))
          (codepilot-chatgpt-test--deliver
           child '((event . "delta") (text . "<|marker_1|>x<|marker_1|><|marker_2|>new")))
          ;; Remaining diffs already preserve their source suffix and remain
          ;; applicable when accepting the first edit cancels generation.
          (codepilot-accept-all)
          (should (equal (buffer-string) "xaaa\nbbb\n"))
          (should-not (process-live-p child))
          (codepilot-chatgpt-test--deliver
           child '((event . "delta") (text . "\n<|marker_3|>")) '((event . "completed")))
          (dotimes (_ 3) (codepilot-accept-all))
          (should (equal (buffer-string) "xaaa\nnew\n")))))))

(ert-deftest codepilot-chatgpt-custom-profile-wraps-normalized-text-and-finalization ()
  (codepilot-chatgpt-test--editor
    (let* ((base codepilot-profile)
           (finalized 0)
           (codepilot-profile
            (lambda (context)
              (let* ((descriptor (codepilot-profile-build context base))
                     (on-text (plist-get descriptor :on-text)))
                (plist-put descriptor :on-text
                           (lambda (text suggestion)
                             (funcall on-text (upcase text) suggestion)))
                (plist-put descriptor :finalize
                           (lambda (suggestion) (cl-incf finalized) suggestion))
                descriptor))))
      (codepilot-chatgpt-test--transport
        (codepilot-complete)
        (let ((child (car children)))
          (codepilot-chatgpt-test--deliver child '((event . "delta") (text . "ab")))
          (codepilot-accept-char)
          (should (equal (buffer-string) "A"))
          (codepilot-chatgpt-test--deliver child '((event . "delta") (text . "c"))
                                         '((event . "completed")))
          (codepilot-accept-all)
          (should (equal (buffer-string) "ABC"))
          (should (= finalized 1))
          (should-not codepilot--active-request))))))

(provide 'codepilot-chatgpt-completion-test)
;;; codepilot-chatgpt-completion-test.el ends here
