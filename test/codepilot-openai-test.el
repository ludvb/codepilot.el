;;; codepilot-openai-test.el --- Offline OpenAI key tests -*- lexical-binding: t; no-byte-compile: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'codepilot-cancellation-test)

(ert-deftest codepilot-openai-auth-source-selects-codepilot-login ()
  (let* ((file (make-temp-file "codepilot-auth"))
         (auth-sources (list file))
         (auth-source-do-cache nil)
         (codepilot-openai-key-source 'auth-source)
         (process-environment (cons "OPENAI_API_KEY=unrelated" process-environment)))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "machine api.openai.com login other password wrong\n"
                    "machine api.openai.com login codepilot password fixture\n"))
          (should (equal "fixture" (codepilot-edit-openai--key "https://api.openai.com"))))
      (delete-file file))))

(ert-deftest codepilot-openai-key-is-opt-in-and-bound-to-origin ()
  (let ((codepilot-openai-key-source nil)
        (process-environment (cons "OPENAI_API_KEY=fixture" process-environment)))
    (should-not (codepilot-edit-openai--key "https://api.openai.com"))
    (setq codepilot-openai-key-source 'auth-source)
    (cl-letf (((symbol-function 'auth-source-pick-first-password)
               (lambda (&rest _) (ert-fail "Unexpected key lookup"))))
      (dolist (address '("http://localhost:8080" "http://api.openai.com"
                         "https://api.openai.com.example.org" "https://api.openai.com@other"
                         "https://api.openai.com:443/path"))
        (should-error (codepilot-edit-openai--key address) :type 'user-error)))
    (cl-letf (((symbol-function 'auth-source-pick-first-password) #'ignore))
      (should-error (codepilot-edit-openai--key "https://api.openai.com") :type 'user-error))))

(ert-deftest codepilot-openai-rejects-missing-and-unsafe-keys-before-launch ()
  (codepilot-test--with-state
    (codepilot-test--with-transport
      (let ((codepilot-edit-address "https://api.openai.com")
            (codepilot-openai-key-source 'environment))
        (dolist (value '("OPENAI_API_KEY" "OPENAI_API_KEY=" "OPENAI_API_KEY= "
                         "OPENAI_API_KEY=fixture\r\nX-Other: header"))
          (let ((process-environment (cons value process-environment)))
            (should-error (codepilot-complete) :type 'user-error)
            (should-not (codepilot-test--process-live child))
            (should-not codepilot--active-request)))))))

(ert-deftest codepilot-openai-suppresses-echoed-key-in-errors ()
  (codepilot-test--with-state
    (codepilot-test--with-transport
      (let ((codepilot-edit-address "https://api.openai.com")
            (codepilot-openai-key-source 'environment)
            (process-environment (cons "OPENAI_API_KEY=fixture" process-environment)))
        (cl-letf (((symbol-function 'process-send-string) #'ignore)
                  ((symbol-function 'process-send-eof) #'ignore))
          (codepilot-complete))
        (codepilot-test--output child "{\"error\":{\"code\":\"invalid_api_key\",\"message\":\"fixture\"}}")
        (funcall (codepilot-test--process-sentinel child) child "finished\n")
        (should (string-match-p "rejected" (cdr (assq 'warn logs))))
        (should-not (string-match-p "fixture" (prin1-to-string logs)))))))

(ert-deftest codepilot-openai-auth-pipe-errors-release-curl ()
  (dolist (stage '(process-send-string process-send-eof))
    (codepilot-test--with-state
      (codepilot-test--with-transport
        (let ((codepilot-edit-address "https://api.openai.com")
              (codepilot-openai-key-source 'environment)
              (process-environment (cons "OPENAI_API_KEY=fixture" process-environment)))
          (cl-letf (((symbol-function 'process-send-string) #'ignore)
                    ((symbol-function 'process-send-eof) #'ignore))
            (cl-letf (((symbol-function stage) (lambda (&rest _) (error "Broken pipe"))))
              (should-error (codepilot-complete))))
          (should-not codepilot--active-request)
          (should (= 1 (codepilot-test--process-kills child))))))))

(ert-deftest codepilot-openai-explicit-chat-limit-overrides-profile ()
  (let ((codepilot-edit-extra-body '(("max_completion_tokens" . 1024)))
        (body '((max_tokens . 512))))
    (should (equal (codepilot-edit--request-body body t)
                   '(("max_completion_tokens" . 1024))))
    (should (equal 512 (cdr (assoc "max_tokens" (codepilot-edit--request-body body)))))))

(ert-deftest codepilot-openai-real-curl-header-and-stream ()
  ;; Replace only the URL at the process boundary. Never contact the API.
  (skip-unless (executable-find "curl"))
  (codepilot-test--with-state
    (let ((codepilot-backend 'openai)
          (codepilot-edit-address "https://api.openai.com/")
          (codepilot-openai-key-source 'environment)
          (codepilot-profile 'next-edit)
          (process-environment (append '("OPENAI_API_KEY=fixture" "NO_PROXY=*" "no_proxy=*")
                                       process-environment))
          (start (symbol-function 'start-process))
          server peer child request done)
      (unwind-protect
          (progn
            (setq server
                  (make-network-process
                   :name "codepilot-key-test" :server t :host "127.0.0.1"
                   :family 'ipv4 :service t :noquery t
                   :filter
                   (lambda (connection chunk)
                     (setq peer connection request (concat request chunk))
                     (when (and (not done) (string-suffix-p "}" request))
                       (setq done t)
                       (process-send-string
                        peer (concat "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n"
                                     "Connection: close\r\n\r\n"
                                     (codepilot-test--sse "<|marker_1|>ok<|marker_1|>")
                                     "data: [DONE]\n\n"))
                       (process-send-eof peer)))))
            (cl-letf (((symbol-function 'start-process)
                       (lambda (name buffer program &rest args)
                         (should-not (getenv "OPENAI_API_KEY"))
                         (should-not (string-match-p "fixture" (prin1-to-string args)))
                         (should (equal (car args) "-q"))
                         (let ((url (member "https://api.openai.com/v1/chat/completions" args)))
                           (should url)
                           (setcar url (format "http://127.0.0.1:%s/v1/chat/completions"
                                               (process-contact server :service))))
                         (setq child (apply start name buffer program args)))))
              (codepilot-complete))
            (codepilot-test--wait-for (lambda () (not codepilot--active-request)))
            (should (equal "ok" (codepilot-test--text)))
            (should (string-match-p "\r\nAuthorization: Bearer fixture\r\n" request))
            (let ((body (json-read-from-string (cadr (split-string request "\r\n\r\n")))))
              (should (= 512 (alist-get 'max_completion_tokens body)))
              (should-not (assq 'max_tokens body))))
        (codepilot--invalidate)
        (dolist (process (list peer child server))
          (when (and process (process-live-p process)) (delete-process process)))))))

(ert-deftest codepilot-openai-rejects-invalid-timeout-before-launch ()
  (codepilot-test--with-state
    (codepilot-test--with-transport
      (dolist (codepilot-edit-timeout '(0 -1 "30"))
        (should-error (codepilot-complete) :type 'user-error)
        (should-not (codepilot-test--process-live child))
        (should-not codepilot--active-request)))))

(ert-deftest codepilot-openai-timeout-discards-stalled-preview ()
  (skip-unless (executable-find "curl"))
  (codepilot-test--with-state
    (let ((codepilot-backend 'openai)
          (codepilot-profile codepilot-test--insertion-profile)
          (codepilot-edit-timeout 1)
          (process-environment (append '("NO_PROXY=*" "no_proxy=*") process-environment))
          server peer warning)
      (unwind-protect
          (progn
            (setq server
                  (make-network-process
                   :name "codepilot-stall" :server t :host "127.0.0.1"
                   :family 'ipv4 :service t :noquery t
                   :filter
                   (lambda (connection _chunk)
                     (unless peer
                       (setq peer connection)
                       (process-send-string
                        peer (concat "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n"
                                     "Connection: close\r\n\r\n"
                                     (codepilot-test--sse "partial")))))))
            (let ((codepilot-edit-address
                   (format "http://127.0.0.1:%s" (process-contact server :service))))
              (cl-letf (((symbol-function 'codepilot-log)
                         (lambda (level fmt &rest args)
                           (when (eq level 'warn) (setq warning (apply #'format fmt args))))))
                (codepilot-complete)
                (codepilot-test--wait-for (lambda () (equal "partial" (codepilot-test--text))))
                (codepilot-test--wait-for (lambda () (not codepilot--active-request)))
                (should (string-match-p "timed out" warning))
                (should-not (codepilot-test--text))
                (should (zerop codepilot--spin-count)))))
        (codepilot--invalidate)
        (dolist (p (list peer server))
          (when (and p (process-live-p p)) (delete-process p)))))))

(ert-deftest codepilot-excludes-auth-files-from-requests-related-files-and-history ()
  (codepilot-test--with-state
    (let ((codepilot-history--ring nil)
          (codepilot-related-max-files 100))
      (dolist (file '(".authinfo" ".authinfo.gpg" ".netrc" "authinfo.gpg" ".env" ".env.local"))
        (with-temp-buffer
          (text-mode)
          (setq buffer-file-name (expand-file-name file))
          (codepilot-mode 1)
          (insert "fixture")
          (codepilot-complete)
          (should-not codepilot-test--calls)
          (should-not codepilot-history--ring)
          (let ((name buffer-file-name))
            (with-temp-buffer (should-not (assoc name (codepilot--related-files default-directory))))))))))

(provide 'codepilot-openai-test)
;;; codepilot-openai-test.el ends here
