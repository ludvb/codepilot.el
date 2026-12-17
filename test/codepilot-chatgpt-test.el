;;; codepilot-chatgpt-test.el --- ChatGPT command lifecycle tests -*- lexical-binding: t; no-byte-compile: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Run: emacs -Q --batch -L . -l test/codepilot-chatgpt-test.el \
;;        -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'codepilot-chatgpt)

(defmacro codepilot-chatgpt-test--process (&rest body)
  "Run BODY with a disposable helper PROCESS and report BUFFER."
  (declare (indent 0) (debug t))
  `(let* ((buffer (generate-new-buffer " *chatgpt-test*"))
          (process (make-process :name "chatgpt-test" :command '("cat")
                                 :connection-type 'pipe :noquery t :filter #'ignore
                                 :sentinel #'codepilot-chatgpt--sentinel))
          (stderr (make-pipe-process :name "chatgpt-test-stderr" :noquery t :filter #'ignore))
          (codepilot-chatgpt--process process))
     (process-put process 'report buffer)
     (process-put process 'stderr stderr)
     (process-put process 'action "diagnose")
     (with-current-buffer buffer
       (codepilot-chatgpt-mode)
       (setq codepilot-chatgpt--buffer-process process))
     (unwind-protect (progn ,@body)
       (codepilot-chatgpt--stop process "Test cleanup.")
       (when (buffer-live-p buffer) (kill-buffer buffer)))))

(defun codepilot-chatgpt-test--send (process event)
  "Send JSON EVENT through PROCESS's real filter."
  (codepilot-chatgpt--filter process (concat (json-encode event) "\n")))

(defun codepilot-chatgpt-test--text (buffer)
  "Read BUFFER's displayed text."
  (with-current-buffer buffer (buffer-string)))

(ert-deftest codepilot-chatgpt-fragmented-events-complete-once ()
  (codepilot-chatgpt-test--process
    (let ((wire (concat
                 (json-encode '((event . "models") (models . [((slug . "gpt-6-luna") (display_name . "GPT-6 Luna"))]))) "\n"
                 (json-encode '((event . "delta") (text . "OK å"))) "\n"
                 (json-encode '((event . "completed") (message . "Verified response.completed."))) "\n")))
      (dolist (character (string-to-list wire))
        (codepilot-chatgpt--filter process (string character))))
    (should (string-match-p "GPT-6 Luna (gpt-6-luna)" (codepilot-chatgpt-test--text buffer)))
    (should (string-match-p "Answer: OK å" (codepilot-chatgpt-test--text buffer)))
    (should (process-get process 'settled))
    (should-not codepilot-chatgpt--process)
    (should-not (process-live-p stderr))
    (should-not (process-live-p process))
    (let ((before (codepilot-chatgpt-test--text buffer)))
      (codepilot-chatgpt-test--send process '((event . "delta") (text . "late")))
      (codepilot-chatgpt--sentinel process "finished")
      (should (equal before (codepilot-chatgpt-test--text buffer))))))

(ert-deftest codepilot-chatgpt-cancel-drops-partial-and-late-events ()
  (codepilot-chatgpt-test--process
    (process-put process 'timer (run-at-time 600 nil #'ignore))
    (codepilot-chatgpt--filter process "{\"event\":\"delta\"")
    (codepilot-chatgpt-cancel)
    (codepilot-chatgpt-cancel)
    (codepilot-chatgpt--filter process ",\"text\":\"late\"}\n")
    (should-not (process-get process 'pending))
    (should-not (process-get process 'timer))
    (should-not (process-live-p process))
    (should (equal "\nCancelled.\n" (codepilot-chatgpt-test--text buffer)))))

(ert-deftest codepilot-chatgpt-killing-report-cancels-helper ()
  (codepilot-chatgpt-test--process
    (kill-buffer buffer)
    (should-not (process-live-p process))
    (should-not (process-live-p stderr))
    (should-not codepilot-chatgpt--process)))

(ert-deftest codepilot-chatgpt-exit-without-result-fails ()
  (codepilot-chatgpt-test--process
    (delete-process process)
    (codepilot-chatgpt--sentinel process "finished")
    (should (string-match-p "without a verified result" (codepilot-chatgpt-test--text buffer)))
    (should-not codepilot-chatgpt--process)))

(ert-deftest codepilot-chatgpt-raw-errors-are-never-displayed ()
  (codepilot-chatgpt-test--process
    (codepilot-chatgpt--filter process "traceback access-secret refresh-secret\n")
    (let ((text (codepilot-chatgpt-test--text buffer)))
      (should (string-match-p "Could not process" text))
      (should-not (string-match-p "secret" text)))))

(ert-deftest codepilot-chatgpt-output-buffer-is-bounded ()
  (codepilot-chatgpt-test--process
    (codepilot-chatgpt--filter process (make-string (1+ (* 1024 1024)) ?x))
    (should (process-get process 'settled))
    (should-not (process-get process 'pending))))

(ert-deftest codepilot-chatgpt-browser-only-opens-loopback-once ()
  (codepilot-chatgpt-test--process
    (process-put process 'action "login")
    (let (urls)
      (cl-letf (((symbol-function 'browse-url-default-browser)
                 (lambda (url &rest _) (push url urls))))
        (codepilot-chatgpt-test--send process '((event . "browser") (url . "http://127.0.0.1:12345/auth/start/random")))
        (codepilot-chatgpt-test--send process '((event . "browser") (url . "http://127.0.0.1:12345/auth/start/random"))))
      (should (equal urls '("http://127.0.0.1:12345/auth/start/random")))
      (should (process-get process 'settled)))))

(ert-deftest codepilot-chatgpt-browser-rejects-external-token-url ()
  (codepilot-chatgpt-test--process
    (process-put process 'action "login")
    (cl-letf (((symbol-function 'browse-url-default-browser)
               (lambda (&rest _) (ert-fail "Must not open external auth URL"))))
      (codepilot-chatgpt-test--send process '((event . "browser") (url . "https://auth.openai.com/?id_token_hint=secret"))))
    (should (process-get process 'settled))
    (should-not (string-match-p "secret" (codepilot-chatgpt-test--text buffer)))))

(ert-deftest codepilot-chatgpt-browser-failure-cancels-listener ()
  (codepilot-chatgpt-test--process
    (process-put process 'action "login")
    (cl-letf (((symbol-function 'browse-url-default-browser)
               (lambda (&rest _) (error "browser failure"))))
      (codepilot-chatgpt-test--send process '((event . "browser") (url . "http://127.0.0.1:12345/auth/start/random"))))
    (should-not (process-live-p process))
    (should-not codepilot-chatgpt--process)))

(ert-deftest codepilot-chatgpt-error-after-delta-is-not-success ()
  (codepilot-chatgpt-test--process
    (codepilot-chatgpt-test--send process '((event . "delta") (text . "partial")))
    (codepilot-chatgpt-test--send process '((event . "error")
                                           (code . "subscription_sharing_usage_limit_exceeded")
                                           (message . "Review ChatGPT usage.")
                                           (http_status . 429) (request_id . "req_fixture")))
    (codepilot-chatgpt-test--send process '((event . "completed") (message . "False success")))
    (let ((text (codepilot-chatgpt-test--text buffer)))
      (should (string-match-p "subscription_sharing_usage_limit_exceeded" text))
      (should (string-match-p "HTTP status: 429" text))
      (should (string-match-p "Request ID: req_fixture" text))
      (should-not (string-match-p "False success" text)))))

(ert-deftest codepilot-chatgpt-active-command-is-not-replaced ()
  (codepilot-chatgpt-test--process
    (should-error (codepilot-chatgpt--start "login" 10) :type 'user-error)
    (should (eq process codepilot-chatgpt--process))
    (should (process-live-p process))))

(ert-deftest codepilot-chatgpt-invalid-timeout-and-remote-state-rejected ()
  (let ((codepilot-chatgpt--process nil))
    (should-error (codepilot-chatgpt--start "login" 0) :type 'user-error)
    (let ((codepilot-chatgpt-directory "/ssh:example:/tmp/chatgpt"))
      (should-error (codepilot-chatgpt--start "login" 10) :type 'user-error))))

(ert-deftest codepilot-chatgpt-command-passes-only-configuration-in-argv ()
  (let* ((directory (make-temp-file "chatgpt-command" t))
         (helper (expand-file-name "fixture.py" directory))
         (codepilot-chatgpt-helper helper)
         (codepilot-chatgpt-directory (expand-file-name "state" directory))
         (codepilot-chatgpt-python (executable-find "python3"))
         (codepilot-chatgpt--process nil)
         process)
    (unwind-protect
        (progn
          (with-temp-file helper
            (insert "import json\n"
                    "print(json.dumps({'event':'delta','text':'fixture'}), flush=True)\n"
                    "print(json.dumps({'event':'completed','message':'Verified response.completed.'}), flush=True)\n"))
          (setq process (codepilot-chatgpt--start "diagnose" 10))
          (should (equal (process-command process)
                         (list codepilot-chatgpt-python "-I" "-u" helper "diagnose"
                               "--state-directory" codepilot-chatgpt-directory "--timeout" "10")))
          (let ((deadline (+ (float-time) 5)))
            (while (and (not (process-get process 'settled)) (< (float-time) deadline))
              (accept-process-output process 0.1)))
          (should (process-get process 'settled))
          (should-not codepilot-chatgpt--process)
          (should (string-match-p "Verified response.completed"
                                  (codepilot-chatgpt-test--text (process-get process 'report)))))
      (when process (codepilot-chatgpt--stop process "Test cleanup."))
      (when-let* ((buffer (get-buffer "*Codepilot ChatGPT*"))) (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest codepilot-chatgpt-login-reconsent-is-explicit ()
  (let (calls)
    (cl-letf (((symbol-function 'codepilot-chatgpt--start)
               (lambda (&rest args) (push args calls))))
      (codepilot-chatgpt-login)
      (codepilot-chatgpt-login t)
      (codepilot-chatgpt-diagnose))
    (should (equal (reverse calls)
                   (list (list "login" codepilot-chatgpt-login-timeout nil)
                         (list "login" codepilot-chatgpt-login-timeout t)
                         (list "diagnose" codepilot-chatgpt-diagnostic-timeout))))))

(provide 'codepilot-chatgpt-test)
;;; codepilot-chatgpt-test.el ends here
