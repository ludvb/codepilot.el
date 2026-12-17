;;; codepilot-chatgpt.el --- ChatGPT subscription completions and sign-in -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 Ludvig Bergenstråhle
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The optional `chatgpt' backend uses shared profiles and the existing edit UI.
;; The Python helper owns all credentials and HTTP; its JSON-lines interface
;; contains only safe status, catalog and answer events. Prompts go via stdin.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'browse-url)
(require 'subr-x)
(require 'codepilot-profile)
(require 'codepilot-logging)

(defgroup codepilot-chatgpt nil
  "Code completion and sign-in using a ChatGPT subscription."
  :group 'codepilot)

(defcustom codepilot-chatgpt-python "python3"
  "Python 3.10+ executable with scripts/requirements-chatgpt.txt installed.
An absolute path to a dedicated virtual environment is recommended."
  :type 'file :group 'codepilot-chatgpt)

(defcustom codepilot-chatgpt-helper
  (expand-file-name "scripts/codepilot_chatgpt.py"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Path to Codepilot's optional ChatGPT helper."
  :type 'file :group 'codepilot-chatgpt)

(defcustom codepilot-chatgpt-directory
  (expand-file-name "codepilot/chatgpt"
                    (let ((data-home (getenv "XDG_DATA_HOME")))
                      (if (and data-home (file-name-absolute-p data-home))
                          data-home "~/.local/share")))
  "Private local directory for this host's ChatGPT registration and session.
The helper requires mode 0700 on the directory and 0600 on its files.
Do not sync this directory between hosts or include it in source control."
  :type 'directory :group 'codepilot-chatgpt)

(defcustom codepilot-chatgpt-login-timeout 300
  "Maximum seconds for browser sign-in and validation (1 to 900)."
  :type 'integer :group 'codepilot-chatgpt)

(defcustom codepilot-chatgpt-diagnostic-timeout 120
  "Maximum seconds for token renewal, model discovery and the smoke test."
  :type 'integer :group 'codepilot-chatgpt)

(defcustom codepilot-chatgpt-reasoning-effort "none"
  "Responses reasoning effort for ChatGPT completions.
The default suits low-latency inline completion with gpt-6-luna. The selected
model must support this effort. Reasoning text is never shown as a suggestion."
  :type '(choice (const "none") (const "low") (const "medium")
                 (const "high") (const "xhigh") (const "max"))
  :group 'codepilot-chatgpt)

(defcustom codepilot-chatgpt-completion-timeout 30
  "Maximum seconds for a completion, including session renewal and catalog.
Must be between 1 and 900. Timed-out partial suggestions are discarded."
  :type 'integer :group 'codepilot-chatgpt)

(defcustom codepilot-chatgpt-max-answer-chars 8192
  "Maximum answer characters for one ChatGPT completion (1 to 65536).
This is a local cancellation guard, not an API token limit. Exceeding it
fails the request and discards its partial suggestion."
  :type 'integer :group 'codepilot-chatgpt)

(defvar codepilot-chatgpt--process nil "Active login or diagnostic process.")
(defvar codepilot-chatgpt--request-sequence 0 "Sequence number for completion logs.")
(defvar-local codepilot-chatgpt--buffer-process nil
  "ChatGPT operation owned by this report buffer.")

(defvar codepilot-chatgpt-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "k") #'codepilot-chatgpt-cancel)
    map)
  "Keymap for the ChatGPT report; \[codepilot-chatgpt-cancel] cancels work.")

(define-derived-mode codepilot-chatgpt-mode special-mode "Codepilot ChatGPT"
  "ChatGPT sign-in and diagnostic report.
Press \[codepilot-chatgpt-cancel] to cancel the current operation."
  (add-hook 'kill-buffer-hook #'codepilot-chatgpt--buffer-killed nil t))

(defun codepilot-chatgpt--append (process text)
  "Append TEXT to PROCESS's report, if it is still live."
  (when-let* ((buffer (process-get process 'report))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (at-end (= (point) (point-max))))
        (save-excursion (goto-char (point-max)) (insert text))
        (when at-end (goto-char (point-max)))))))

(defun codepilot-chatgpt--dispose (process)
  "Silently settle PROCESS and release its resources exactly once."
  (unless (process-get process 'settled)
    ;; Detach before deletion: both a sentinel and queued filter may reenter.
    (process-put process 'settled t)
    (process-put process 'pending nil)
    (when-let* ((timer (process-get process 'timer)))
      (cancel-timer timer)
      (process-put process 'timer nil))
    (when-let* ((stderr (process-get process 'stderr)))
      (when (process-live-p stderr) (delete-process stderr)))
    (when (process-live-p process) (delete-process process))))

(defun codepilot-chatgpt--stop (process text)
  "Settle report PROCESS once, display TEXT and release all resources."
  (unless (process-get process 'settled)
    (codepilot-chatgpt--dispose process)
    (when (eq process codepilot-chatgpt--process)
      (setq codepilot-chatgpt--process nil))
    (codepilot-chatgpt--append process (concat "\n" text "\n"))
    (message "Codepilot ChatGPT: %s" text)))

(defun codepilot-chatgpt--buffer-killed ()
  "Cancel the operation owned by a report buffer being killed."
  (when codepilot-chatgpt--buffer-process
    (codepilot-chatgpt--stop codepilot-chatgpt--buffer-process "Cancelled.")))

;;;###autoload
(defun codepilot-chatgpt-cancel ()
  "Cancel the active ChatGPT sign-in or diagnostic, including its listener."
  (interactive)
  (if codepilot-chatgpt--process
      (codepilot-chatgpt--stop codepilot-chatgpt--process "Cancelled.")
    (message "No Codepilot ChatGPT operation is running.")))

(defun codepilot-chatgpt--display-string (value)
  "Validate a bounded display string VALUE from the helper."
  (unless (and (stringp value) (<= (length value) 8192))
    (error "Invalid helper display string"))
  value)

(defun codepilot-chatgpt--event (process event)
  "Handle one safe helper EVENT belonging to PROCESS."
  (pcase (alist-get 'event event)
    ("browser"
     (let ((url (alist-get 'url event)))
       (unless (and (equal (process-get process 'action) "login")
                    (not (process-get process 'browser-opened))
                    (stringp url)
                    (string-match-p
                     "\\`http://127\\.0\\.0\\.1:[0-9]+/auth/start/[A-Za-z0-9_-]+\\'" url))
         (error "Invalid helper browser event"))
       (process-put process 'browser-opened t)
       (codepilot-chatgpt--append process "Continue with ChatGPT in your system browser. Waiting for approval…\n")
       ;; This local bootstrap URL contains no OAuth tokens. The helper sends
       ;; any ID-token hint straight to the trusted authorization endpoint.
       (browse-url-default-browser url)))
    ("status"
     (codepilot-chatgpt--append
      process (concat (codepilot-chatgpt--display-string (alist-get 'message event)) "\n")))
    ("account"
     (let ((email (codepilot-chatgpt--display-string (alist-get 'email event))))
       (unless (string-empty-p email)
         (codepilot-chatgpt--append process (concat "ChatGPT account: " email "\n")))))
    ("models"
     (codepilot-chatgpt--append process "Available models for this account:\n")
     (dolist (model (alist-get 'models event))
       (codepilot-chatgpt--append
        process (format "  %s (%s)\n"
                        (codepilot-chatgpt--display-string (alist-get 'display_name model))
                        (codepilot-chatgpt--display-string (alist-get 'slug model))))))
    ("delta"
     (unless (process-get process 'answer-started)
       (process-put process 'answer-started t)
       (codepilot-chatgpt--append process "\nAnswer: "))
     (codepilot-chatgpt--append
      process (codepilot-chatgpt--display-string (alist-get 'text event))))
    ("login"
     (let ((email (codepilot-chatgpt--display-string (alist-get 'email event))))
       (unless (string-empty-p email)
         (codepilot-chatgpt--append process (concat "ChatGPT account: " email "\n")))
       (codepilot-chatgpt--stop
        process (codepilot-chatgpt--display-string (alist-get 'message event)))))
    ("completed"
     (codepilot-chatgpt--stop
      process (codepilot-chatgpt--display-string (alist-get 'message event))))
    ("error"
     (when-let* ((status (alist-get 'http_status event)))
       (unless (integerp status) (error "Invalid helper HTTP status"))
       (codepilot-chatgpt--append process (format "\nHTTP status: %d\n" status)))
     (when-let* ((request-id (alist-get 'request_id event)))
       (codepilot-chatgpt--append
        process (concat "Request ID: " (codepilot-chatgpt--display-string request-id) "\n")))
     (codepilot-chatgpt--stop
      process (concat "Failed [" (codepilot-chatgpt--display-string (alist-get 'code event))
                      "]: " (codepilot-chatgpt--display-string (alist-get 'message event)))))
    (_ (error "Unexpected helper event"))))

(defun codepilot-chatgpt--filter (process chunk)
  "Consume fragmented JSON-lines CHUNK from PROCESS, with bounded buffering."
  (unless (process-get process 'settled)
    (condition-case nil
        (progn
          (let ((pending (concat (process-get process 'pending) chunk)))
            (when (> (length pending) (* 1024 1024))
              (error "Oversized helper output"))
            (process-put process 'pending pending))
          ;; A callback may pump process output. Queue nested chunks behind
          ;; this chunk and consume each line before calling arbitrary Lisp.
          (unless (process-get process 'draining)
            (process-put process 'draining t)
            (unwind-protect
                (while (and (not (process-get process 'settled))
                            (string-match "\n" (process-get process 'pending)))
                  (let* ((pending (process-get process 'pending))
                         (end (match-beginning 0))
                         (line (substring pending 0 end))
                         (json-object-type 'alist)
                         (json-array-type 'list)
                         (json-key-type 'symbol))
                    (process-put process 'pending (substring pending (1+ end)))
                    (funcall (or (process-get process 'event-handler)
                                 #'codepilot-chatgpt--event)
                             process (json-read-from-string line))))
              (process-put process 'draining nil))
            (when (process-get process 'exited)
              (codepilot-chatgpt--sentinel process nil))))
      (codepilot-profile-output-error
       (codepilot-chatgpt--fail
        process "Model returned invalid or unfinished edit blocks; partial suggestion discarded."))
      (error
       ;; Never expose raw helper output, authorization URLs or exception data.
       (codepilot-chatgpt--fail
        process (if (equal (process-get process 'action) "complete")
                    "Could not process the ChatGPT completion helper output. Check setup and retry."
                  "Could not process the ChatGPT helper output or open the system browser. Check setup and retry."))))))

(defun codepilot-chatgpt--fail (process text)
  "Report safe failure TEXT through PROCESS's operation-specific handler."
  (unless (process-get process 'settled)
    (funcall (or (process-get process 'failure-handler)
                 #'codepilot-chatgpt--stop) process text)))

(defun codepilot-chatgpt--sentinel (process _event)
  "Fail an exited PROCESS that did not emit a terminal result."
  (when (and (memq (process-status process) '(exit signal failed closed))
             (not (process-get process 'settled)))
    (if (process-get process 'draining)
        ;; Nested process output may have queued its terminal line. Let the
        ;; outer filter consume it before deciding whether EOF is a failure.
        (process-put process 'exited t)
      (codepilot-chatgpt--fail
       process "Helper ended without a verified result. Check codepilot-chatgpt-python and its dependencies; retry sign-in if renewal was interrupted."))))

(defun codepilot-chatgpt--check-setup (timeout)
  "Validate local helper configuration and TIMEOUT before starting work."
  (unless (and (integerp timeout) (<= 1 timeout 900))
    (user-error "ChatGPT timeout must be between 1 and 900 seconds"))
  (when (or (file-remote-p codepilot-chatgpt-directory)
            (file-remote-p codepilot-chatgpt-helper))
    (user-error "ChatGPT helper and credential storage must be local"))
  (unless (and (executable-find codepilot-chatgpt-python)
               (file-readable-p codepilot-chatgpt-helper))
    (user-error "Set codepilot-chatgpt-python and codepilot-chatgpt-helper; see README.md")))

(defun codepilot-chatgpt--make-helper (action timeout &optional consent)
  "Start helper ACTION on pipes with TIMEOUT and optional login CONSENT.
Only local configuration goes in argv. The caller owns setup rollback."
  ;; Never inherit a project/TRAMP directory as the helper's working dir.
  (let ((default-directory (expand-file-name "~/"))
        process stderr ready)
    (unwind-protect
        (progn
          ;; Discard stderr: third-party exception text can contain credentials.
          (setq stderr (make-pipe-process :name "codepilot-chatgpt-stderr"
                                          :noquery t :filter #'ignore))
          (setq process
                (make-process
                 :name "codepilot-chatgpt" :buffer nil :noquery t
                 :connection-type 'pipe :coding 'utf-8-unix :stderr stderr
                 :command (append (list codepilot-chatgpt-python "-I" "-u"
                                        (expand-file-name codepilot-chatgpt-helper) action
                                        "--state-directory" (expand-file-name codepilot-chatgpt-directory)
                                        "--timeout" (number-to-string timeout))
                                  (when consent '("--consent")))
                 :filter #'codepilot-chatgpt--filter
                 :sentinel #'codepilot-chatgpt--sentinel))
          (process-put process 'stderr stderr)
          (process-put process 'action action)
          (setq ready t)
          process)
      (unless ready
        (when process (codepilot-chatgpt--dispose process))
        (when (and stderr (process-live-p stderr)) (delete-process stderr))))))

(defun codepilot-chatgpt--start (action timeout &optional consent)
  "Start helper ACTION with TIMEOUT seconds and a fresh report buffer.
When CONSENT is non-nil, explicitly request consent again during login."
  (when (and codepilot-chatgpt--process (process-live-p codepilot-chatgpt--process))
    (user-error "ChatGPT work is running; M-x codepilot-chatgpt-cancel stops it"))
  (codepilot-chatgpt--check-setup timeout)
  (let ((buffer (get-buffer-create "*Codepilot ChatGPT*"))
        process ready)
    (with-current-buffer buffer
      (codepilot-chatgpt-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (if (equal action "login") "ChatGPT sign-in\n\n" "ChatGPT subscription diagnostic\nSynthetic prompt only; gpt-6-luna, reasoning effort none.\n\n"))
        (insert "Press k to cancel.\n\n")))
    (unwind-protect
        (progn
          (setq process (codepilot-chatgpt--make-helper action timeout consent))
          (setq codepilot-chatgpt--process process)
          (process-put process 'report buffer)
          (process-put process 'timer
                       (run-at-time (+ timeout 5) nil
                                    #'codepilot-chatgpt--stop process "Timed out; cancelled."))
          (with-current-buffer buffer
            (setq codepilot-chatgpt--buffer-process process))
          (display-buffer buffer)
          (setq ready t)
          process)
      (unless ready
        (when process (codepilot-chatgpt--stop process "Could not start the ChatGPT helper."))))))

;;;###autoload
(defun codepilot-chatgpt-login (&optional consent)
  "Continue with ChatGPT in the system browser and verify subscription access.
Requires Python dependencies described in README.md.  Keeps one registration
for this host; returning sign-in must validate the same account identity.
With prefix argument CONSENT, explicitly request permission again after an
earlier decline.  Does not enable editor completion."
  (interactive "P")
  (codepilot-chatgpt--start "login" codepilot-chatgpt-login-timeout consent))

;;;###autoload
(defun codepilot-chatgpt-diagnose ()
  "List this account's models and stream a short gpt-6-luna test response.
Uses reasoning effort none and a fixed synthetic prompt, never buffer contents.
Success requires response.completed.  Renews an expired session as needed."
  (interactive)
  (codepilot-chatgpt--start "diagnose" codepilot-chatgpt-diagnostic-timeout))

(defun codepilot-chatgpt-descriptor (context)
  "Serialize the shared profile as a subscription Responses request."
  (let ((descriptor (codepilot-profile-build context codepilot-profile)))
    (unless (eq (plist-get descriptor :format) 'chat)
      (user-error "ChatGPT requires a chat profile; raw prompts require a completions server"))
    (when (string-empty-p (or (plist-get descriptor :instructions) ""))
      (user-error "ChatGPT profiles require nonempty :instructions"))
    (plist-put descriptor :body
               `((model . ,codepilot-model)
                 (instructions . ,(or (plist-get descriptor :instructions) ""))
                 (input . [((role . "user") (content . ,(plist-get descriptor :prompt)))])
                 (reasoning . ((effort . ,codepilot-chatgpt-reasoning-effort)))
                 (store . :json-false) (stream . t)))
    descriptor))

(defun codepilot-chatgpt--debug (format-string &rest arguments)
  "Log numeric completion diagnostics only when debug logging is enabled."
  (when (eq codepilot-logging-level 'debug)
    (apply #'codepilot-log 'debug format-string arguments)))

(defun codepilot-chatgpt--log-metrics (request metrics)
  "Log allowlisted numeric METRICS for REQUEST, with missing values unknown."
  (codepilot-chatgpt--debug
   "ChatGPT completion %d metrics %s" request
   (mapconcat
    (lambda (key)
      (let ((value (and (listp metrics) (alist-get key metrics))))
        (format "%s=%s" key (if (and (numberp value) (<= 0 value 1000000000000))
                                value "unknown"))))
    '(auth_ms catalog_ms catalog_cache_hit headers_ms first_event_ms first_text_ms stream_ms
      helper_total_ms input_tokens cached_tokens cache_write_tokens
      output_tokens reasoning_tokens)
    " ")))

(cl-defmethod codepilot--request-edits ((_backend (eql 'chatgpt)) context callback)
  "Stream ChatGPT answer text through CONTEXT's configured edit profile.
CALLBACK receives (suggestion &key done error). Return silent cancellation."
  (codepilot-chatgpt--check-setup codepilot-chatgpt-completion-timeout)
  (unless (and (integerp codepilot-chatgpt-max-answer-chars)
               (<= 1 codepilot-chatgpt-max-answer-chars 65536))
    (user-error "ChatGPT answer limit must be between 1 and 65536 characters"))
  (let* ((started (float-time))
         (request (cl-incf codepilot-chatgpt--request-sequence))
         (descriptor (codepilot-chatgpt-descriptor context))
         (suggestion (plist-get descriptor :init))
         (limit codepilot-chatgpt-max-answer-chars)
         (answer-length 0)
         (body (json-encode `((body . ,(plist-get descriptor :body))
                              (max_answer_chars . ,limit))))
         process ready)
    (when (> (string-bytes body) (* 1024 1024))
      (user-error "ChatGPT completion input is too large; reduce context or history"))
    (cl-labels
        ((cancel ()
           (when process
             (unless (process-get process 'settled)
               (codepilot-chatgpt--debug
                "ChatGPT completion %d cancelled elapsed_ms=%.0f"
                request (* 1000 (- (float-time) started))))
             (codepilot-chatgpt--dispose process)))
         (fail (child text)
           (unless (process-get child 'settled)
             (codepilot-chatgpt--dispose child)
             (funcall callback nil :done t :error text)
             (codepilot-log 'warn "ChatGPT: %s" text)
             (message "Codepilot ChatGPT: %s" text)))
         (event (child item)
           (pcase (alist-get 'event item)
             ("status" (codepilot-chatgpt--display-string (alist-get 'message item)))
             ("delta"
              (let ((text (alist-get 'text item)))
                (unless (and (stringp text)
                             (<= (+ answer-length (length text)) limit))
                  (error "Invalid or oversized helper delta"))
                (when (and (> (length text) 0)
                           (not (process-get child 'first-text)))
                  (process-put child 'first-text t)
                  (codepilot-chatgpt--debug
                   "ChatGPT completion %d first_text elapsed_ms=%.0f"
                   request (* 1000 (- (float-time) started))))
                (cl-incf answer-length (length text))
                (setq suggestion (or (funcall (plist-get descriptor :on-text) text suggestion)
                                     suggestion))
                (funcall callback suggestion)))
             ("completed"
              ;; Decoder validation must finish before disposal, so malformed
              ;; final edits follow the existing terminal error/cleanup path.
              (when-let* ((finalize (plist-get descriptor :finalize)))
                (setq suggestion (or (funcall finalize suggestion) suggestion)))
              ;; Detach before callbacks, which may synchronously start or
              ;; cancel another request, accept text, or signal an error.
              (codepilot-chatgpt--log-metrics request (alist-get 'metrics item))
              (codepilot-chatgpt--debug
               "ChatGPT completion %d completed elapsed_ms=%.0f"
               request (* 1000 (- (float-time) started)))
              (codepilot-chatgpt--dispose child)
              (setf (codepilot-suggestion-partial suggestion) nil)
              (funcall callback suggestion :done t))
             ("error"
              (fail child (format "[%s] %s"
                                  (codepilot-chatgpt--display-string (alist-get 'code item))
                                  (codepilot-chatgpt--display-string (alist-get 'message item)))))
             (_ (error "Unexpected completion helper event")))))
      (unwind-protect
          (progn
            (setq process (codepilot-chatgpt--make-helper
                           "complete" codepilot-chatgpt-completion-timeout))
            (process-put process 'event-handler #'event)
            (process-put process 'failure-handler #'fail)
            (codepilot-chatgpt--debug "ChatGPT completion %d started input_bytes=%d"
                                     request (string-bytes body))
            (process-put process 'timer
                         (run-at-time (+ codepilot-chatgpt-completion-timeout 5) nil
                                      #'codepilot-chatgpt--fail process
                                      "Completion timed out; partial suggestion discarded."))
            ;; A pipe is essential: the helper reads one JSON request to EOF.
            ;; Buffer context and tokens must never appear in process argv/logs.
            (process-send-string process body)
            (unless (process-get process 'settled)
              (process-send-eof process))
            (setq ready t)
            #'cancel)
        (unless ready (cancel))))))

(provide 'codepilot-chatgpt)
;;; codepilot-chatgpt.el ends here
