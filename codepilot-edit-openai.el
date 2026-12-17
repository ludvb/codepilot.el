;;; codepilot-edit-openai.el --- live OpenAI-compatible transport (edits) -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 Ludvig Bergenstråhle
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Generic transport for the edit-op abstraction: spawns curl, streams the SSE
;; response into normalized text, and hands growing suggestions to the caller.
;; Profiles own prompts and text-to-edit decoding; this adapter owns HTTP/SSE.

;;; Code:

(require 'cl-lib)
(require 'auth-source)
(require 'json)
(require 'codepilot-edit)
(require 'codepilot-profile)
(require 'codepilot-logging)

(defun codepilot-edit--server-error (raw &optional authenticated)
  "Return the error from RAW, suppressing echoed credentials when AUTHENTICATED."
  (ignore-errors
    (let ((err (cdr (assq 'error (json-read-from-string (string-trim raw))))))
      (when err
        (if authenticated
            (pcase (and (listp err) (alist-get 'code err))
              ("invalid_api_key" "OpenAI rejected the API key")
              ("insufficient_quota" "OpenAI API quota exhausted")
              ("rate_limit_exceeded" "OpenAI API rate limit exceeded")
              ("model_not_found" "OpenAI API model unavailable")
              (_ "OpenAI API request failed. Check model, parameters and account access"))
          (or (and (listp err) (cdr (assq 'message err)))
              (format "%s" err)))))))

(defcustom codepilot-edit-address "http://localhost:8080"
  "Base URL of the OpenAI-compatible server."
  :type 'string :group 'codepilot)

(defcustom codepilot-edit-timeout 30
  "Positive integer timeout in seconds for the entire curl request."
  :type 'natnum :group 'codepilot)

(defcustom codepilot-openai-key-source nil
  "Where to look up an API key for https://api.openai.com.
The default nil leaves requests unauthenticated.  Use `auth-source'
for machine api.openai.com and login codepilot, or `environment' for
OPENAI_API_KEY.  A configured source requires the exact OpenAI base URL
and a nonempty key.  This setting never affects the ChatGPT backend."
  :type '(choice (const :tag "No key" nil)
                 (const :tag "Emacs auth-source" auth-source)
                 (const :tag "OPENAI_API_KEY" environment))
  :group 'codepilot)

(defun codepilot-edit-openai--key (address)
  "Resolve the configured credential only for the trusted ADDRESS."
  (when codepilot-openai-key-source
    (unless (equal address "https://api.openai.com")
      (user-error "OpenAI API keys require codepilot-edit-address https://api.openai.com"))
    (let ((key (pcase codepilot-openai-key-source
                 ('auth-source
                  (auth-source-pick-first-password
                   :host "api.openai.com" :user "codepilot" :require '(:secret)))
                 ('environment (getenv "OPENAI_API_KEY"))
                 (_ (user-error "Invalid codepilot-openai-key-source")))))
      ;; curl reads one header per line.  Never interpolate an unchecked value.
      (unless (and (stringp key) (string-match-p "\\`[!-~]+\\'" key))
        (user-error "Missing or invalid OpenAI API key in %s" codepilot-openai-key-source))
      key)))

(defcustom codepilot-edit-extra-body nil
  "Alist of additional JSON fields for OpenAI-compatible requests.
Keys may be symbols or strings.  Values use `json-encode' conventions;
use `:json-false' for JSON false.  Custom fields override matching
top-level descriptor fields; nested objects are replaced, not merged.
For example: ((reasoning_effort . \"low\")) or
((chat_template_kwargs . ((enable_thinking . :json-false)))).
These fields apply to all local profiles; keep `stream' true."
  :type '(alist :key-type (choice symbol string) :value-type sexp)
  :group 'codepilot)

(defun codepilot-edit--request-body (body &optional openai-chat)
  "Merge `codepilot-edit-extra-body' into BODY without modifying either alist.
For OPENAI-CHAT use the current token limit field for reasoning models."
  (let (merged)
    (dolist (field (append body codepilot-edit-extra-body))
      (let ((key (if (symbolp (car field))
                     (symbol-name (car field)) (car field))))
        (setf (alist-get key merged nil nil #'equal) (cdr field))))
    (when-let* ((limit (and openai-chat (assoc "max_tokens" merged))))
      (unless (assoc "max_completion_tokens" merged)
        (push (cons "max_completion_tokens" (cdr limit)) merged))
      (setq merged (delq limit merged)))
    merged))

(defun codepilot-edit-openai-descriptor (context profile)
  "Serialize the shared PROFILE for an OpenAI-compatible server."
  (let* ((descriptor (codepilot-profile-build context profile))
         (chat (eq (plist-get descriptor :format) 'chat)))
    (plist-put descriptor :endpoint (if chat "/v1/chat/completions" "/v1/completions"))
    (plist-put descriptor :body
               (append `((model . ,codepilot-model) (stream . t))
                       (if chat
                           `((messages . [((role . "system") (content . ,(or (plist-get descriptor :instructions) "")))
                                          ((role . "user") (content . ,(plist-get descriptor :prompt)))]))
                         `((prompt . ,(plist-get descriptor :prompt))))
                       (plist-get descriptor :parameters)))
    descriptor))

;;; ─── Local SSE → normalized text → suggestion ─────────────────────

(cl-defstruct (codepilot-edit-openai--stream-state
               (:constructor codepilot-edit-openai--make-stream-state))
  terminal draining exit-event)

(defun codepilot-edit-openai--make-stream-handler (descriptors on-update on-done &optional state)
  "Return a filter (CHUNK) decoding SSE through the DESCRIPTORS vector.
Each choice index owns a fresh descriptor and suggestion. ON-UPDATE receives
(suggestion index); ON-DONE receives the finalized suggestions vector at [DONE].
Buffer fragmented lines and dispatch only complete, blank-line-delimited events.
Nested filter calls queue output until the current event has been delivered.
STATE, when provided, shares the terminal gate with the transport.  Check it
before every event, including events in the same chunk.  Decoder/finalizer
errors propagate to the transport so it can report failure and settle the UI."
  (let ((suggestions (vconcat (mapcar (lambda (d) (plist-get d :init)) descriptors)))
        (state    (or state (codepilot-edit-openai--make-stream-state)))
        (pending "") fields)
    (cl-labels
        ((dispatch (data)
           (if (string= data "[DONE]")
               (progn
                 ;; Claim completion before producer code or the exit sentinel.
                 (setf (codepilot-edit-openai--stream-state-terminal state) t)
                 (dotimes (index (length descriptors))
                   (unless (eq (codepilot-edit-openai--stream-state-terminal state) 'cancelled)
                     (when-let* ((finalize (plist-get (aref descriptors index) :finalize)))
                       (aset suggestions index (or (funcall finalize (aref suggestions index))
                                                   (aref suggestions index))))))
                 (unless (eq (codepilot-edit-openai--stream-state-terminal state) 'cancelled)
                   (mapc (lambda (s) (setf (codepilot-suggestion-partial s) nil)) suggestions)
                   (funcall on-done suggestions)))
             (let* ((json-object-type 'alist)
                    (json-array-type 'vector)
                    (json-key-type 'symbol)
                    ;; Malformed complete frames fail instead of losing text.
                    (obj (json-read-from-string data)))
               (cl-loop for choice across (alist-get 'choices obj)
                        until (codepilot-edit-openai--stream-state-terminal state)
                        do
                        (let ((index (or (alist-get 'index choice)
                                         (and (= (length descriptors) 1) 0)))
                              (text (or (alist-get 'text choice)
                                        (alist-get 'content (alist-get 'delta choice)))))
                          (unless (and (integerp index) (<= 0 index) (< index (length descriptors)))
                            (error "Invalid completion choice index: %S" index))
                          (when (stringp text)
                            (aset suggestions index
                                  (or (funcall (plist-get (aref descriptors index) :on-text)
                                               text (aref suggestions index))
                                      (aref suggestions index))))
                          (unless (codepilot-edit-openai--stream-state-terminal state)
                            (funcall on-update (aref suggestions index) index))))))))
      (lambda (chunk)
        (unless (codepilot-edit-openai--stream-state-terminal state)
          (setq pending (concat pending chunk))
          (unless (codepilot-edit-openai--stream-state-draining state)
            (setf (codepilot-edit-openai--stream-state-draining state) t)
            (unwind-protect
                (while (and (not (codepilot-edit-openai--stream-state-terminal state))
                            (string-match "\n" pending))
                  (let* ((end (match-beginning 0))
                         (line (string-remove-suffix "\r" (substring pending 0 end))))
                    ;; Consume input before callbacks can pump more output.
                    (setq pending (substring pending (1+ end)))
                    (cond
                     ((string-empty-p line)
                      (when fields
                        (let ((data (mapconcat #'identity (nreverse fields) "\n")))
                          (setq fields nil)
                          (dispatch data))))
                     ((string-prefix-p "data:" line)
                      (push (string-remove-prefix " " (substring line 5)) fields)))))
              (setf (codepilot-edit-openai--stream-state-draining state) nil))))))))

(cl-defmethod codepilot--request-edits ((_backend (eql 'openai)) context callback)
  "Stream edits from an OpenAI-compatible server for CONTEXT.
CALLBACK is (suggestion &key candidate done error). Return cancellation.
The request body's n parameter selects the number of independent decoders."
  (unless (and (integerp codepilot-edit-timeout) (> codepilot-edit-timeout 0))
    (user-error "Set codepilot-edit-timeout to a positive number of seconds"))
  (let* ((timeout codepilot-edit-timeout)
         (profile codepilot-profile)
         (desc (codepilot-edit-openai-descriptor context profile))
         (address (string-remove-suffix "/" codepilot-edit-address))
         (url (concat address (plist-get desc :endpoint)))
         (payload (codepilot-edit--request-body
                   (plist-get desc :body)
                   (and codepilot-openai-key-source (eq (plist-get desc :format) 'chat))))
         (count (or (alist-get "n" payload nil nil #'equal) 1))
         (descriptors
          (progn
            (unless (and (integerp count) (> count 0))
              (error "Completion parameter n must be a positive integer"))
            ;; Build all decoder anchors against the unchanged source, before
            ;; any candidate can be streamed or partially accepted.
            (vconcat (cons desc (cl-loop repeat (1- count)
                                         collect (codepilot-profile-build context profile))))))
         (body (json-encode payload))
         (key (codepilot-edit-openai--key address))
         (authenticated (and key t))
         (state (codepilot-edit-openai--make-stream-state))
         (notified nil)         ; distinct from terminal: finalization can fail
         (raw  "")              ; full server output, for error reporting
         proc handed-off)
    (cl-labels
        ((cancel ()
           ;; Set the gate before delete-process, which may run the sentinel.
           (setf (codepilot-edit-openai--stream-state-terminal state) 'cancelled)
           (setq notified t)
           (when (and proc (process-live-p proc)) (delete-process proc)))
         (fail (err)
           (setf (codepilot-edit-openai--stream-state-terminal state) t)
           (unless notified
             (setq notified t)
             (unwind-protect
                 (funcall callback nil :done t :error err)
               (when (and proc (process-live-p proc)) (delete-process proc)))
             (let ((message (if (stringp err) err (error-message-string err))))
               (codepilot-log 'warn "%s" message)
               (message "codepilot: %s" message))))
         (exited (event)
           (unless (codepilot-edit-openai--stream-state-terminal state)
             (if (codepilot-edit-openai--stream-state-draining state)
                 ;; A nested filter may have queued [DONE] behind this event.
                 (setf (codepilot-edit-openai--stream-state-exit-event state) event)
               (fail (cond
                      ((and (processp proc) (= (process-exit-status proc) 28))
                       (format "Completion timed out after %d seconds" timeout))
                      ((codepilot-edit--server-error raw authenticated))
                      (t (format "stream ended without [DONE] (%s)"
                                 (string-trim event)))))))))
      (let ((handler
             (codepilot-edit-openai--make-stream-handler
              descriptors
              (lambda (s index)
                (unless (codepilot-edit-openai--stream-state-terminal state)
                  (funcall callback s :candidate index)))
              (lambda (suggestions)
                (unless notified
                  (setq notified t)
                  (cl-loop for index below (length suggestions)
                           until (eq (codepilot-edit-openai--stream-state-terminal state) 'cancelled)
                           do (funcall callback (aref suggestions index) :candidate index
                                       :done (= index (1- (length suggestions)))))))
              state)))
        ;; Own rollback from process creation until the caller has its handle.
        ;; Setup/logging failures must not leave a live, unreachable child.
        (unwind-protect
            (progn
              ;; A pipe gives curl real EOF and keeps the header out of argv.
              ;; Disable .curlrc for keyed requests (redirects, tracing, etc.).
              (let ((process-connection-type nil)
                    (process-environment (cons "OPENAI_API_KEY" process-environment)))
                (setq proc (apply #'start-process "codepilot-edits" nil "curl"
                                  (append (when authenticated '("-q" "-H" "@-"))
                                          (list "-sS" "-N" "--max-time" (number-to-string timeout)
                                                url "-H" "Content-Type: application/json"
                                                "-XPOST" (concat "-d" body))))))
              (set-process-query-on-exit-flag proc nil)
              (codepilot-log 'debug "POST %s (%d byte body)" url (length body))
              (set-process-filter
               proc (lambda (_p chunk)
                      (unless (codepilot-edit-openai--stream-state-terminal state)
                        (condition-case err
                            (progn
                              (setq raw (concat raw chunk))
                              (unless authenticated (codepilot-log 'debug "<< %s" chunk))
                              (funcall handler chunk)
                              (when-let* ((event (codepilot-edit-openai--stream-state-exit-event state)))
                                (exited event)))
                          (error (fail err))))))
              (set-process-sentinel
               proc (lambda (_p event) (exited event)))
              (when authenticated
                (process-send-string proc (concat "Authorization: Bearer " key "\n"))
                (setq key nil)
                (process-send-eof proc))
              (setq handed-off t)
              #'cancel)
          (unless handed-off (cancel)))))))

(provide 'codepilot-edit-openai)
;;; codepilot-edit-openai.el ends here
