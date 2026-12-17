;;; codepilot.el --- LLM-based code completion & next-edit suggestions -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 Ludvig Bergenstråhle

;; Author: Ludvig Bergenstråhle <jlbergenstrahle@gmail.com>
;; Assisted-by: Codex:GPT-6
;; Maintainer: Ludvig Bergenstråhle <jlbergenstrahle@gmail.com>
;; URL: https://github.com/ludvb/codepilot.el
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, convenience

;; SPDX-License-Identifier: GPL-3.0-or-later

;; Codepilot is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; Codepilot is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with Codepilot.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Enable `codepilot-mode' for automatic suggestions, or run
;; `codepilot-complete' for a single request.  Set `codepilot-model'
;; to a model served by your backend.  The default backend uses curl
;; to contact an OpenAI-compatible server on localhost:8080.
;; See README.md for setup and DESIGN.md for the edit pipeline.

;;; Code:

(require 'cl-lib)
(require 'codepilot-edit)
(require 'codepilot-history)
(require 'codepilot-profile)

(autoload 'codepilot-chatgpt-login "codepilot-chatgpt" nil t)
(autoload 'codepilot-chatgpt-diagnose "codepilot-chatgpt" nil t)
(autoload 'codepilot-chatgpt-cancel "codepilot-chatgpt" nil t)

(declare-function evil-insert-state-p "evil")

;;; ─── Configuration ────────────────────────────────────────────────────────────

(defcustom codepilot-backend 'openai
  "Transport backend dispatched by `codepilot--request-edits'.
Use `openai' for an OpenAI-compatible server (optionally with
`codepilot-openai-key-source'), or `chatgpt' for subscription completion
after `codepilot-chatgpt-login'. Remote requests send context and edit
history to the selected service."
  :type 'symbol :group 'codepilot)

(defcustom codepilot-context-before 2000
  "Characters before point available to custom profiles as %{before}."
  :type 'integer :group 'codepilot)

(defcustom codepilot-context-after 200
  "Characters after point available to custom profiles as %{after}."
  :type 'integer :group 'codepilot)

(defcustom codepilot-region-lines 12
  "Lines around point exposed as the editable region for next-edit profiles."
  :type 'integer :group 'codepilot)

(defcustom codepilot-related-max-files 3
  "Maximum number of other files from the current project to include.
Set to 0 to disable related-file gathering."
  :type 'integer :group 'codepilot)

(defcustom codepilot-related-max-chars 2000
  "Max characters included per related file."
  :type 'integer :group 'codepilot)

(defcustom codepilot-debounce-time 0.2
  "Debounce time (seconds) for completion requests."
  :type 'float :group 'codepilot)

(defcustom codepilot-completion-start-hook nil
  "Hook run with the `codepilot-context' when a request starts."
  :type 'hook :group 'codepilot)

(defcustom codepilot-completion-finish-hook nil
  "Hook run with the final suggestion when a request completes."
  :type 'hook :group 'codepilot)

(defcustom codepilot-post-command-ignore-list
  '(codepilot-edit-clear codepilot-clear codepilot-complete
    codepilot-complete-next codepilot-complete-previous codepilot-edit-cycle)
  "Commands that do not trigger a new request afterwards."
  :type '(repeat symbol) :group 'codepilot)

(defun codepilot--notevil-or-evilinsert ()
  (or (not (featurep 'evil)) (evil-insert-state-p)))

(defcustom codepilot-display-p '(codepilot--notevil-or-evilinsert)
  "Predicates (all must pass) gating whether suggestions are requested/shown."
  :type '(repeat function) :group 'codepilot)

(defun codepilot--should-display-p (&optional request)
  "Whether all display predicates pass and REQUEST still owns the buffer.
Predicates may run arbitrary Lisp, including starting another request."
  (cl-every (lambda (predicate)
              (and (or (null request) (codepilot--request-owned-p request))
                   (save-current-buffer (funcall predicate))
                   (or (null request) (codepilot--request-owned-p request))))
            codepilot-display-p))

;;; ─── Mode-line generating indicator ───────────────────────────────────────────

(defcustom codepilot-spinner '("⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏")
  "Frames cycled in the mode-line while codepilot is generating.  Set nil to
show no spinner (a static marker is still shown)."
  :type '(choice (const :tag "None" nil) (repeat string)) :group 'codepilot)

(defcustom codepilot-spinner-interval 0.1
  "Seconds between mode-line spinner frames."
  :type 'number :group 'codepilot)

(defcustom codepilot-mode-line t
  "When non-nil, `codepilot-mode' adds `codepilot-mode-line-indicator' to
`global-mode-string' so the generating spinner shows in the mode-line (this is
what doom-modeline's misc-info segment renders).  Set nil to place
`codepilot-mode-line-indicator' in your mode-line yourself, or to disable."
  :type 'boolean :group 'codepilot)

(defface codepilot-generating '((t :inherit mode-line-emphasis))
  "Face for the mode-line generating indicator." :group 'codepilot)

(defvar codepilot-mode-line-indicator '(:eval (codepilot--mode-line))
  "Mode-line construct showing the generating spinner for the current buffer.
Evaluated per buffer, so it only lights up where codepilot is generating.")
(put 'codepilot-mode-line-indicator 'risky-local-variable t)

(defvar-local codepilot--generating 0 "In-flight request count for this buffer.")
(defvar codepilot--spin-count 0 "Requests generating across all buffers.")
(defvar codepilot--spin-i 0 "Current spinner frame index.")
(defvar codepilot--spin-timer nil "Spinner animation timer.")

(cl-defstruct (codepilot--request-state
               (:constructor codepilot--make-request-state))
  buffer cancel settled generating candidates accepted)

(defvar-local codepilot--active-request nil "The request owning this buffer.")
(defvar-local codepilot--alternative-context nil
  "Unchanged source context shared by saved alternatives and regeneration.")
(defvar-local codepilot--debounce-timer nil "Pending request timer for this buffer.")
(defvar-local codepilot--debounce-token nil "Identity of the pending request timer.")

(defun codepilot--mode-line ()
  "Mode-line string for the current buffer's generating state, or nil."
  (when (> codepilot--generating 0)
    (propertize
     (concat " " (if codepilot-spinner
                     (nth (mod codepilot--spin-i (length codepilot-spinner)) codepilot-spinner)
                   "●"))
     'face 'codepilot-generating
     'help-echo "codepilot is generating")))

(defun codepilot--spin-tick ()
  (setq codepilot--spin-i (1+ codepilot--spin-i))
  (force-mode-line-update t))

(defun codepilot--generating-begin (request)
  "Acquire REQUEST's generating indicator and start the spinner."
  (setq codepilot--generating (1+ codepilot--generating)
        codepilot--spin-count (1+ codepilot--spin-count))
  ;; Record ownership before timer creation, which can signal an error.
  (setf (codepilot--request-state-generating request) t)
  (when (and codepilot-spinner (not codepilot--spin-timer))
    (setq codepilot--spin-timer
          (run-at-time codepilot-spinner-interval codepilot-spinner-interval
                       #'codepilot--spin-tick)))
  (force-mode-line-update))

(defun codepilot--generating-end (&optional buffer)
  "Release one in-flight request (globally, and for BUFFER if still live)."
  (setq codepilot--spin-count (max 0 (1- codepilot--spin-count)))
  (when (and codepilot--spin-timer (= codepilot--spin-count 0))
    (cancel-timer codepilot--spin-timer)
    (setq codepilot--spin-timer nil))
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq codepilot--generating (max 0 (1- codepilot--generating)))))
  (force-mode-line-update t))

;;; ─── Context ──────────────────────────────────────────────────────────────────

(defun codepilot--related-files (root)
  "Return recent (PATH . CONTENT) pairs from other buffers in project ROOT."
  (let ((cur (current-buffer)) (out '()) (n 0))
    (catch 'done
      (dolist (b (buffer-list))               ; MRU order
        (when (>= n codepilot-related-max-files) (throw 'done nil))
        (when (and (not (eq b cur))
                   (with-current-buffer b
                     (and buffer-file-name (string-prefix-p root buffer-file-name)
                          (derived-mode-p 'prog-mode 'text-mode)
                          (not (codepilot--credential-buffer-p))
                          ;; Nested repositories have their own roots.
                          (equal root (codepilot--project-root)))))
          (with-current-buffer b
            (push (cons (buffer-file-name b)
                        (buffer-substring-no-properties
                         (point-min) (min (point-max) (+ (point-min) codepilot-related-max-chars))))
                  out))
          (setq n (1+ n)))))
    (nreverse out)))

(defun codepilot--context-at-point ()
  "Build a `codepilot-context' for the current buffer at point."
  (let* ((root (codepilot--project-root))
         (pt   (point))
         (half (/ codepilot-region-lines 2))
         (rbeg (save-excursion (forward-line (- half)) (line-beginning-position)))
         ;; `forward-line' stops at point-max for a final unterminated line.
         (rend (save-excursion (forward-line (1+ half)) (point))))
    (make-codepilot-context
     :buffer (current-buffer) :point pt
     :file (or (buffer-file-name) (buffer-name))
     :before (buffer-substring-no-properties
              (max (point-min) (- pt codepilot-context-before)) pt)
     :after  (buffer-substring-no-properties
              pt (min (point-max) (+ pt codepilot-context-after)))
     :region-beg rbeg :region-end rend
     :history (codepilot-history--for-context root)
     :related (when (and root (> codepilot-related-max-files 0))
                (codepilot--related-files root)))))

;;; ─── Request ──────────────────────────────────────────────────────────────────

(defun codepilot--request-owned-p (request)
  "Whether REQUEST still owns its live origin buffer, even while finishing."
  (let ((buffer (codepilot--request-state-buffer request)))
    (and (buffer-live-p buffer)
         (eq (buffer-local-value 'codepilot--active-request buffer) request))))

(defun codepilot--retire-request (&optional request)
  "Settle REQUEST (default: this buffer's request), without clearing rendering.
Detach it before calling its cancellation function, which may reenter Codepilot."
  (when-let* ((request (or request codepilot--active-request)))
    (let ((buffer (codepilot--request-state-buffer request))
          (cancel (codepilot--request-state-cancel request)))
      (setf (codepilot--request-state-settled request) t
            (codepilot--request-state-cancel request) nil)
      (when (codepilot--request-owned-p request)
        (with-current-buffer buffer (setq codepilot--active-request nil)))
      (unwind-protect
          (when (codepilot--request-state-generating request)
            (setf (codepilot--request-state-generating request) nil)
            (codepilot--generating-end buffer))
        (when cancel (save-current-buffer (funcall cancel)))))))

(defun codepilot--cancel-debounce ()
  "Cancel this buffer's pending request and invalidate any queued timer callback."
  (let ((timer codepilot--debounce-timer))
    (setq codepilot--debounce-timer nil codepilot--debounce-token nil)
    (when timer (cancel-timer timer))))

(defun codepilot--stop ()
  "Cancel pending and active work, preserving the rendered suggestion."
  (setq codepilot--alternative-context nil)
  (unwind-protect (codepilot--cancel-debounce)
    (codepilot--retire-request)))

(defun codepilot--invalidate ()
  "Clear stale rendering and cancel this buffer's pending and active work."
  (unwind-protect (codepilot-edit--clear)
    (codepilot--stop)))

(defun codepilot--discard-request (request)
  "Discard REQUEST's candidates, preserving previously saved alternatives."
  (unwind-protect
      (when (codepilot--request-owned-p request)
        (with-current-buffer (codepilot--request-state-buffer request)
          (let ((selected (codepilot-edit--current))
                (failed (mapcar #'cdr (codepilot--request-state-candidates request))))
            (codepilot-edit-install (cl-remove-if (lambda (s) (memq s failed)) codepilot-edit--alts)
                                    selected))))
    (codepilot--retire-request request)))

(defun codepilot--before-accept (whole)
  "Keep only the selected candidate's stream for granular acceptance.
WHOLE acceptance, or accepting an older saved candidate, retires the request."
  (setq codepilot--alternative-context nil)
  (when-let* ((request codepilot--active-request))
    (let ((entry (rassq (codepilot-edit--current)
                        (codepilot--request-state-candidates request))))
      (if (or whole (null entry)) (codepilot--retire-request request)
        (setf (codepilot--request-state-accepted request) (car entry))))))

(defun codepilot--before-change (&rest _)
  "Invalidate for external writes, including edits outside the command loop."
  (unless codepilot-edit--applying (codepilot--invalidate)))

(defun codepilot--ensure-lifecycle-hooks ()
  "Protect requests even when explicitly completed outside `codepilot-mode'.
These local hooks remain inert after mode disable and disappear on mode change."
  (add-hook 'before-change-functions #'codepilot--before-change nil t)
  (add-hook 'kill-buffer-hook #'codepilot--invalidate nil t)
  (add-hook 'change-major-mode-hook #'codepilot--invalidate nil t)
  (add-hook 'codepilot-edit-dismiss-hook #'codepilot--stop nil t)
  (add-hook 'codepilot-edit-before-accept-hook #'codepilot--before-accept nil t))

(defun codepilot--run-request-hook (request hook &rest args)
  "Run HOOK with ARGS only while REQUEST owns the buffer."
  (apply #'run-hook-wrapped hook
         (lambda (function &rest arguments)
           (when (codepilot--request-owned-p request)
             (save-current-buffer (apply function arguments)))
           (not (codepilot--request-owned-p request)))
         args))

(defun codepilot--receive (request suggestion &rest keywords)
  "Receive SUGGESTION and KEYWORDS only for the current, unsettled REQUEST."
  (when (and (codepilot--request-owned-p request)
             (not (codepilot--request-state-settled request)))
    (with-current-buffer (codepilot--request-state-buffer request)
      (let ((done (plist-get keywords :done))
            (candidate (or (plist-get keywords :candidate) 0))
            succeeded)
        ;; Reject duplicate/reentrant delivery while installing a final result.
        ;; Keep ownership until finish hooks return, so cleanup can identify it.
        (when done (setf (codepilot--request-state-settled request) t))
        (unwind-protect
            (progn
              (cond
               ((plist-get keywords :error) (codepilot--discard-request request))
               ((not (codepilot--should-display-p request))
                (when (codepilot--request-owned-p request) (codepilot--invalidate)))
               ((codepilot--request-owned-p request)
                (when (and suggestion
                           (or (null (codepilot--request-state-accepted request))
                               (equal candidate (codepilot--request-state-accepted request))))
                  (let ((previous (alist-get candidate (codepilot--request-state-candidates request)
                                             nil nil #'equal)))
                    (setf (alist-get candidate (codepilot--request-state-candidates request)
                                    nil nil #'equal) suggestion)
                    (when done (setf (codepilot-suggestion-partial suggestion) nil))
                    (codepilot-edit-preview suggestion previous)))
                (when done
                  (codepilot-edit-install codepilot-edit--alts (codepilot-edit--current))
                  (codepilot--run-request-hook
                   request 'codepilot-completion-finish-hook suggestion))))
              (setq succeeded t))
          (cond ((not succeeded) (codepilot--discard-request request))
                (done (codepilot--retire-request request))))))))

(defun codepilot--request (&optional extend)
  "Request candidates at point, or EXTEND the saved unchanged source context."
  (codepilot--ensure-lifecycle-hooks)
  (let ((extend (and extend codepilot--alternative-context))
        (request (codepilot--make-request-state :buffer (current-buffer)))
        (previous codepilot--active-request)
        launched)
    ;; Register before any user code can reenter, including the old transport's
    ;; cancellation function.  A reentrant replacement must keep ownership.
    (setq codepilot--active-request request)
    (unwind-protect
        (progn
          (unwind-protect
              (progn
                (codepilot--cancel-debounce)
                (unless extend
                  (setq codepilot--alternative-context nil)
                  (codepilot-edit--clear)))
            (when previous (codepilot--retire-request previous)))
          (when (and (codepilot--request-owned-p request)
                     (codepilot--should-display-p request)
                     (not (codepilot--credential-buffer-p)))
            (let ((context (or extend (codepilot--context-at-point))))
              (setq codepilot--alternative-context context
                    codepilot-edit--idx (length codepilot-edit--alts)
                    codepilot-edit--fresh-prev nil)
              ;; The index just beyond the saved list is the pending candidate.
              ;; Previous can immediately return to the last saved candidate.
              (codepilot-edit--render)
              (codepilot--run-request-hook request 'codepilot-completion-start-hook context)
              (when (codepilot--request-owned-p request)
                (save-current-buffer
                  (pcase codepilot-backend
                    ('openai (require 'codepilot-edit-openai))
                    ('chatgpt (require 'codepilot-chatgpt))))
                (when (codepilot--request-owned-p request)
                  (codepilot--generating-begin request))
                (when (codepilot--request-owned-p request)
                  (let ((cancel (save-current-buffer
                                  (codepilot--request-edits
                                   codepilot-backend context
                                   (lambda (s &rest kw)
                                     (apply #'codepilot--receive request s kw))))))
                    (if (and (codepilot--request-owned-p request)
                             (not (codepilot--request-state-settled request)))
                        (setf (codepilot--request-state-cancel request) cancel)
                      ;; Synchronous completion/cancellation before handle return.
                      (save-current-buffer (funcall cancel)))
                    (setq launched t)))))))
      (unless launched (codepilot--discard-request request)))))

(defun codepilot--request-debounced ()
  "Invalidate immediately, then schedule a replacement in this buffer."
  (codepilot--invalidate)
  (let ((buffer (current-buffer))
        (token (list nil)))
    (setq codepilot--debounce-token token
          codepilot--debounce-timer
          (run-at-time
           codepilot-debounce-time nil
           (lambda ()
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (when (eq token codepilot--debounce-token)
                   (setq codepilot--debounce-timer nil codepilot--debounce-token nil)
                   (when (bound-and-true-p codepilot-mode)
                     (codepilot--request))))))))))

(defvar-local codepilot--last-state nil
  "Point and text modification tick after the last command in this buffer.")

(defun codepilot--post-command ()
  "Request suggestions only after ordinary text edits or point movement."
  (let ((state (cons (point) (buffer-chars-modified-tick))))
    (unless (equal state codepilot--last-state)
      ;; Record Codepilot's own movements and edits without regenerating.
      (setq codepilot--last-state state)
      (unless (or (memq this-command codepilot-post-command-ignore-list)
                  (and (symbolp this-command)
                       (string-prefix-p "codepilot-" (symbol-name this-command))))
        (codepilot--request-debounced)))))

;;; ─── Commands ─────────────────────────────────────────────────────────────────

;; Frontend commands (defined in codepilot-edit.el): codepilot-advance,
;; codepilot-accept-char/word/line, codepilot-edit-clear, codepilot-edit-cycle.

(defalias 'codepilot-clear 'codepilot-edit-clear)
(defalias 'codepilot-accept-all 'codepilot-advance
  "Accept the whole suggestion / jump to the next edit (Copilot-NES style).")

;;;###autoload
(defun codepilot-complete ()
  "Clear and request a fresh suggestion at point."
  (interactive) (codepilot--request))

(defun codepilot-complete-next (&optional n)
  "Select the Nth next saved candidate, requesting another beyond the last.
Repeated requests while generation is in progress are coalesced."
  (interactive "p")
  (let ((n (or n 1)))
    (if (or (<= n 0) (< (+ codepilot-edit--idx n) (length codepilot-edit--alts)))
        (codepilot-edit-cycle n)
      (if codepilot--active-request
          (progn
            (when (< codepilot-edit--idx (length codepilot-edit--alts)) (codepilot-edit-cycle n))
            (message "Codepilot: generation is still in progress"))
        (codepilot--request t)))))

(defun codepilot-complete-previous (&optional n)
  "Select the Nth previous saved candidate without requesting generation."
  (interactive "p") (codepilot-edit-cycle (- (or n 1))))

;;; ─── Keymap ───────────────────────────────────────────────────────────────────

(defvar codepilot-mode-map
  (let ((m (make-sparse-keymap)))
    ;; One safe default: C-RET jumps-to / accepts the active edit.  Other keys are
    ;; left unbound to avoid clobbering existing bindings.  Examples:
    ;;   (define-key codepilot-mode-map (kbd "M-<return>") #'codepilot-advance)
    ;;   (define-key codepilot-mode-map (kbd "M-l") #'codepilot-accept-char)
    ;;   (define-key codepilot-mode-map (kbd "M-w") #'codepilot-accept-word)
    ;;   (define-key codepilot-mode-map (kbd "M-j") #'codepilot-accept-line)
    ;;   (define-key codepilot-mode-map (kbd "M-J") #'codepilot-complete-next)
    ;;   (define-key codepilot-mode-map (kbd "M-K") #'codepilot-complete-previous)
    (define-key m (kbd "C-<return>") #'codepilot-advance)
    m)
  "Keymap for `codepilot-mode'.")

;;; ─── Mode ─────────────────────────────────────────────────────────────────────

;;;###autoload
(define-minor-mode codepilot-mode
  "Minor mode for LLM code completion / next-edit suggestions."
  :lighter " codepilot"
  :init-value nil
  :keymap codepilot-mode-map
  (if codepilot-mode
      (progn
        (codepilot--ensure-lifecycle-hooks)
        (when (and codepilot-mode-line
                   (not (memq 'codepilot-mode-line-indicator global-mode-string)))
          ;; global-mode-string is rendered by the vanilla mode-line and by
          ;; doom-modeline's misc-info segment; the construct is evaluated per
          ;; buffer so it only lights up where codepilot is generating.
          (setq global-mode-string
                (append (or global-mode-string '("")) '(codepilot-mode-line-indicator))))
        (setq codepilot--last-state (cons (point) (buffer-chars-modified-tick)))
        (add-hook 'post-command-hook #'codepilot--post-command nil t)
        (add-hook 'before-change-functions #'codepilot-history--before-change nil t)
        (add-hook 'after-change-functions #'codepilot-history--after-change nil t))
    (codepilot--invalidate)
    (remove-hook 'post-command-hook #'codepilot--post-command t)
    (remove-hook 'before-change-functions #'codepilot-history--before-change t)
    (remove-hook 'after-change-functions #'codepilot-history--after-change t)))

(provide 'codepilot)
;;; codepilot.el ends here
