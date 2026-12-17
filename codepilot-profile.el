;;; codepilot-profile.el --- Declarative prompts and edit decoding -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 Ludvig Bergenstråhle
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Declarative prompts and edit decoding.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'codepilot-edit)
(require 'codepilot-history)

(defconst codepilot-profile--next-edit-instructions
  (concat
   "You are an editor's next-edit predictor. Your entire visible response is a machine-readable edit, never a chat answer.\n"
   "Predict one small, useful edit from the cursor, recent edits, and file context. Only the marked window is editable. If no edit is useful, return an empty response.\n\n"
   "OUTPUT FORMAT:\n"
   "Return a start boundary marker, the complete replacement text, and an end boundary marker. Copy boundary markers exactly from the editable window. Output no explanations, planning, markdown fences, or other text before, between, or after blocks. Your first non-whitespace output must be a boundary marker; your last must close a block.\n"
   "The editor REPLACES ALL source text between the two boundaries with your replacement. Boundaries mark line starts and the window end. If completing part of a line, return the WHOLE affected line, preserving its existing prefix, suffix, indentation, and newline. Do not return only the missing words. The cursor marker is not source text; omit it from the replacement.\n"
   "Use the smallest boundary span that contains the edit. Do not echo unchanged lines or their internal boundary markers. Multiple blocks must be in increasing, non-overlapping order. Repeating the same boundary inserts at that boundary. An empty replacement deletes the selected span.\n\n"
   "EXAMPLE OF COMPLETING A LINE (illustrative source, not the current task):\n"
   "Input:\n%{begin_marker}    return %{cursor}\n%{end_marker}\n"
   "Output:\n%{begin_marker}    return a + b\n%{end_marker}\n\n"
   "EXAMPLE OF A DELETION:\n"
   "Input:\n%{begin_marker}unused = 0\n%{end_marker}\n"
   "Output:\n%{begin_marker}%{end_marker}\n\n"
   "Return only the edit blocks for the actual current file below. Never reproduce the illustrative example unless it matches the actual task.")
  "Next-edit instructions with examples rendered using the active boundaries.
Line completions must replace the full bounded source span, not just emit
the missing suffix as an insertion-style completion would.")

(defcustom codepilot-profile 'next-edit
  "Prompt/output profile: a preset name, configuration plist, or function.
The sole built-in preset is `next-edit'. A plist can inherit a preset with
:extends. A function receives a `codepilot-context' and returns the normalized
text-to-edit descriptor documented by `codepilot-profile-build'."
  :type 'sexp :group 'codepilot)

(define-error 'codepilot-profile-output-error "Invalid model edit output")

(defcustom codepilot-profiles
  `((next-edit . (:format chat :output marked-edits :boundaries lines
                 :marker-prefix "<|marker_" :marker-suffix "|>"
                 :cursor "<|user_cursor|>" :context-chars 2000
                 :instructions ,codepilot-profile--next-edit-instructions
                 :prompt-template "%{related}%{history}=== Current File: %{file} ===\n%{before_region}\n=== Editable Window ===\n%{marked_region}\n=== End Editable Window ===\n%{after_region}"
                 :history-format diff :history-template "=== Recent Edits ===\n%{history}\n\n"
                 :related-template "=== Related File: %{file} ===\n%{content}\n\n"
                 :parameters ((max_tokens . 512)))))
  "Declarative prompt/output presets, as (NAME . PLIST) entries.
Fields: :format (chat or prompt), :output (insertion or marked-edits),
:instructions, :prompt-template, :cursor, :history-format (text or diff),
:history-template, :related-template, :boundaries (region or lines),
:marker-prefix, :marker-suffix, :context-chars (integer or all),
:region-newline, and :parameters.
Templates expand %{before}, %{after}, %{file}, %{cursor}, %{history},
%{related}, %{region}, %{marked_region}, %{before_region}, %{after_region},
%{begin_marker}, %{end_marker}, and %{next_marker}.
Related templates use %{file} and %{content}.
History wrappers are omitted for empty history.  Expansion is literal and
single-pass; source text is never interpreted as a template or Lisp.
:parameters supplies OpenAI-compatible body defaults. Subscription-supported
parameters are owned by the ChatGPT transport, not copied from local models."
  :type 'sexp :group 'codepilot)

(defun codepilot-profile-resolve (profile &optional seen)
  "Resolve PROFILE and its :extends chain, rejecting cycles through SEEN."
  (when (memq profile seen) (error "Cyclic Codepilot profile: %S" profile))
  (let* ((fields (if (symbolp profile)
                     (or (cdr (assq profile codepilot-profiles))
                         (error "Unknown Codepilot profile: %S" profile))
                   profile))
         (base (if (plist-get fields :extends)
                   (codepilot-profile-resolve (plist-get fields :extends)
                                             (cons profile seen))
                 (list :marker-prefix "<|marker_" :marker-suffix "|>"
                       :cursor "<CURSOR>" :boundaries 'region :context-chars 2000)))
         (tail fields))
    (unless (and (listp fields) (zerop (% (length fields) 2)))
      (error "Codepilot profile must be a property list"))
    (while tail
      (let ((key (pop tail)) (value (pop tail)))
        (setq base (plist-put base key value))))
    base))

(defun codepilot-profile-render (template values)
  "Expand TEMPLATE literally from the string-keyed alist VALUES."
  (unless (stringp template) (error "Codepilot template must be a string"))
  (replace-regexp-in-string
   "%{\\([[:alnum:]_-]+\\)}"
   (lambda (match)
     (let ((entry (assoc (substring match 2 -1) values)))
       (unless entry (error "Unknown Codepilot template field: %s" match))
       (or (cdr entry) "")))
   template t t))

(defun codepilot-profile--marker (profile id)
  (concat (plist-get profile :marker-prefix) (number-to-string id)
          (plist-get profile :marker-suffix)))

(defun codepilot-profile--fields (context profile)
  "Return (VALUES . MARKER-MAP) for CONTEXT and resolved PROFILE.
MARKER-MAP entries are (ID . OFFSET) in the original editable window."
  (let* ((buffer (codepilot-context-buffer context))
         (point (codepilot-context-point context))
         (beg (or (codepilot-context-region-beg context) point))
         (end (or (codepilot-context-region-end context) point))
         (cursor (or (plist-get profile :cursor) "<CURSOR>"))
         (history (if (eq (plist-get profile :history-format) 'diff)
                      (codepilot-history-as-diff (codepilot-context-history context))
                    (codepilot-history-as-text (codepilot-context-history context))))
         (values `(("file" . ,(codepilot-context-file context))
                   ("before" . ,(codepilot-context-before context))
                   ("after" . ,(codepilot-context-after context)) ("cursor" . ,cursor)))
         markers)
    (push (cons "history" (when history
                            (codepilot-profile-render
                             (or (plist-get profile :history-template) "%{history}")
                             (list (cons "history" history))))) values)
    (push (cons "related"
                (when-let* ((template (plist-get profile :related-template)))
                  (mapconcat
                   (lambda (file)
                     (codepilot-profile-render template
                                               `(("file" . ,(car file)) ("content" . ,(cdr file)))))
                   (codepilot-context-related context) ""))) values)
    ;; All templates have the same fields, including raw-prompt insertion
    ;; profiles that use an editable-window layout for model-specific context.
    (progn
      (unless (and (stringp (plist-get profile :marker-prefix))
                   (not (string-empty-p (plist-get profile :marker-prefix)))
                   (stringp (plist-get profile :marker-suffix))
                   (not (string-empty-p (plist-get profile :marker-suffix))))
        (error "Marked edits require nonempty marker prefix and suffix"))
      (with-current-buffer buffer
        (unless (<= (point-min) beg point end (point-max))
          (error "Invalid Codepilot editable window"))
        (let ((positions (list beg)) (pos beg) (id 0) (placed nil) pieces
              (limit (or (plist-get profile :context-chars) 2000)))
          (unless (or (eq limit 'all) (and (integerp limit) (>= limit 0)))
            (error "Profile context-chars must be nonnegative or all"))
          (unless (memq (or (plist-get profile :boundaries) 'region) '(region lines))
            (error "Unknown Codepilot boundary layout"))
          (when (eq (plist-get profile :boundaries) 'lines)
            (save-excursion
              (goto-char beg)
              (while (< (progn (forward-line 1) (point)) end)
                (when (= (point) pos) (error "Invalid line boundary"))
                (setq pos (point)) (push pos positions))))
          (setq positions (append (nreverse positions) (list end)) pos beg)
          (dolist (boundary positions)
            (let ((text (buffer-substring-no-properties pos boundary)))
              (when (and (not placed) (<= pos point boundary))
                (setq text (concat (substring text 0 (- point pos)) cursor
                                   (substring text (- point pos))) placed t))
              ;; The first boundary precedes the cursor even at window start.
              (when (= id 0) (setq text "" placed nil))
              (when (and (> id 0) (= boundary end)
                         (plist-get profile :region-newline)
                         (not (string-suffix-p "\n" text)))
                (setq text (concat text "\n")))
              (push text pieces)
              (push (codepilot-profile--marker profile (cl-incf id)) pieces)
              (push (cons id (- boundary beg)) markers)
              (setq pos boundary)))
          (let ((region (concat (buffer-substring-no-properties beg point) cursor
                                (buffer-substring-no-properties point end))))
            (setq values
                  (append `(("region" . ,region)
                            ("marked_region" . ,(apply #'concat (nreverse pieces)))
                            ("begin_marker" . ,(codepilot-profile--marker profile 1))
                            ("end_marker" . ,(codepilot-profile--marker profile id))
                            ("next_marker" . ,(codepilot-profile--marker profile (1+ id)))
                            ("before_region" . ,(buffer-substring-no-properties
                                                  (if (eq limit 'all) (point-min)
                                                    (max (point-min) (- beg limit))) beg))
                            ("after_region" . ,(buffer-substring-no-properties
                                                 end (if (eq limit 'all) (point-max)
                                                       (min (point-max) (+ end limit)))))) values))))))
    (cons values (nreverse markers))))

(defun codepilot-profile--withhold (text tokens)
  "Remove complete TOKENS and withhold any incomplete trailing token prefix."
  (dolist (token tokens)
    (when (and token (not (string-empty-p token)))
      (setq text (replace-regexp-in-string (regexp-quote token) "" text t t))))
  (let ((held 0))
    (dolist (token tokens)
      (when token
        (cl-loop for n from 1 below (length token)
                 when (and (<= n (length text))
                           (string-suffix-p (substring token 0 n) text))
                 do (setq held (max held n)))))
    (substring text 0 (- (length text) held))))

(defun codepilot-profile-decode (text profile marker-map source &optional final)
  "Resolve marked TEXT against original SOURCE using PROFILE and MARKER-MAP.
Return the proposed window text.  Open blocks align to a source prefix,
preserving its remaining suffix; closing markers are hard source boundaries.
FINAL only validates completeness.  Partial control tokens never become code."
  (let* ((prefix (plist-get profile :marker-prefix))
         (suffix (plist-get profile :marker-suffix))
         (regexp (concat (regexp-quote prefix) "\\([0-9]+\\)" (regexp-quote suffix)))
         (pos 0) (previous-end 0) (source-pos 0) pieces)
    (cl-labels
        ((marker-at (at)
           (cond
            ((and (string-match regexp text at) (= (match-beginning 0) at))
             (let ((id (string-to-number (match-string 1 text))) (next (match-end 0)))
               (unless (assq id marker-map)
                 (signal 'codepilot-profile-output-error '("Unknown edit boundary")))
               (cons id next)))
            ((and (not final)
                  (or (string-prefix-p (substring text at) prefix)
                      (string-match-p
                       (concat "\\`" (regexp-quote prefix) "[0-9]*"
                               "\\(?:" (mapconcat #'regexp-quote
                                                   (cl-loop for n from 0 below (length suffix)
                                                            collect (substring suffix 0 n)) "\\|")
                               "\\)\\'") (substring text at)))) nil)
            (t (signal 'codepilot-profile-output-error '("Invalid or incomplete boundary"))))))
      (catch 'waiting
        (while (< pos (length text))
          (while (and (< pos (length text)) (memq (aref text pos) '(?\s ?\t ?\n ?\r)))
            (setq pos (1+ pos)))
          (when (= pos (length text)) (throw 'waiting nil))
          (let ((start (marker-at pos)))
            (unless start (throw 'waiting nil))
            (when (< (car start) previous-end)
              (signal 'codepilot-profile-output-error '("Overlapping or reversed edits")))
            (setq pos (cdr start))
            (let* ((close (string-match (regexp-quote prefix) text pos))
                   (finish (and close (marker-at close)))
                   (raw (substring text pos close))
                   (replacement (if finish
                                    (replace-regexp-in-string
                                     (regexp-quote (or (plist-get profile :cursor) "")) "" raw t t)
                                  (codepilot-profile--withhold
                                   raw (list prefix (plist-get profile :cursor)))))
                   (last-id (or (car finish) (caar (last marker-map))))
                   (beg (cdr (assq (car start) marker-map)))
                   (end (cdr (assq last-id marker-map))))
              (when (and final (not finish))
                (signal 'codepilot-profile-output-error '("Unclosed edit block")))
              (unless (and (<= (car start) last-id) (<= beg end))
                (signal 'codepilot-profile-output-error '("Reversed edit boundaries")))
              (push (substring source source-pos beg) pieces)
              (push (if finish replacement
                      (let ((old (substring source beg end)))
                        (codepilot-diff-apply old (codepilot-diff old replacement t)))) pieces)
              (setq source-pos end)
              (unless finish (throw 'waiting nil))
              (setq previous-end last-id pos (cdr finish)))))))
    (push (substring source source-pos) pieces)
    (apply #'concat (nreverse pieces))))

(defun codepilot-profile--build (context profile)
  "Build a declarative PROFILE's text-to-edit descriptor from CONTEXT."
  (let* ((profile (codepilot-profile-resolve profile))
         (fields (codepilot-profile--fields context profile))
         (values (car fields)) (markers (cdr fields))
         (buffer (codepilot-context-buffer context))
         (insertion (eq (plist-get profile :output) 'insertion))
         (beg (codepilot-edit--marker
               (or (codepilot-context-region-beg context) (codepilot-context-point context)) buffer))
         (end (codepilot-edit--marker
               (or (codepilot-context-region-end context) (codepilot-context-point context)) buffer t))
         (source (with-current-buffer buffer (buffer-substring-no-properties beg end)))
         (edit (when insertion
                 (codepilot-edit-make-insertion buffer (codepilot-context-point context))))
         (raw ""))
    (unless (memq (plist-get profile :output) '(insertion marked-edits))
      (error "Unknown Codepilot output format"))
    (cl-labels ((update (suggestion &optional final)
                  (setf (codepilot-suggestion-edits suggestion)
                        (codepilot-edit-diff
                         buffer beg end (codepilot-profile-decode raw profile markers source final)))
                  suggestion))
      (list :format (plist-get profile :format)
            :prompt (codepilot-profile-render (plist-get profile :prompt-template) values)
            :instructions (when (plist-get profile :instructions)
                            (codepilot-profile-render (plist-get profile :instructions) values))
            :parameters (copy-tree (plist-get profile :parameters))
            :init (make-codepilot-suggestion :edits (when edit (list edit)))
            :on-text (lambda (text suggestion)
                       (if insertion
                           (setf (codepilot-edit-new-text edit)
                                 (concat (codepilot-edit-new-text edit) text)
                                 (codepilot-suggestion-edits suggestion) (list edit))
                         (setq raw (concat raw text))
                         (update suggestion))
                       suggestion)
            :finalize (lambda (suggestion)
                        (unless insertion
                          (update suggestion t))
                        suggestion)))))

(defun codepilot-profile-build (context profile)
  "Build and validate a transport-independent descriptor from CONTEXT/PROFILE.
PROFILE is a preset name, plist, or function called with CONTEXT. Functions
may delegate to this builder with a declarative profile and wrap its callbacks.

The descriptor has :format (chat or prompt), :prompt (string), optional
:instructions (string), :parameters (local request defaults), :init (a fresh
`codepilot-suggestion'), :on-text (TEXT SUGGESTION), and optional :finalize
(SUGGESTION). Each callback returns the current suggestion or nil to retain it.
TEXT is normalized answer text, never an HTTP/SSE object. The decoder owns any
accumulated response and uses closures for candidate-local state. A transport
may build multiple descriptors for independent choices in the same request.
Every edit must be an immediately applicable replacement.  The frontend trims
shared character edges and may accept edits between callbacks.  Rebuild region
edits against the current buffer with `codepilot-edit-diff', retaining the
original source to resolve later boundaries; or append to remaining insertion
text.  Streaming status only affects indicators, never edit semantics.

Finalization must reject unfinished output. Transports own framing, errors,
and cancellation; profile functions never need transport-specific callbacks."
  (let ((descriptor (if (functionp profile)
                        (funcall profile context)
                      (codepilot-profile--build context profile))))
    (unless (and (listp descriptor)
                 (memq (plist-get descriptor :format) '(chat prompt))
                 (stringp (plist-get descriptor :prompt))
                 (or (null (plist-get descriptor :instructions))
                     (stringp (plist-get descriptor :instructions)))
                 (codepilot-suggestion-p (plist-get descriptor :init))
                 (functionp (plist-get descriptor :on-text))
                 (or (null (plist-get descriptor :finalize))
                     (functionp (plist-get descriptor :finalize))))
      (error "Invalid Codepilot profile descriptor"))
    descriptor))

(provide 'codepilot-profile)
;;; codepilot-profile.el ends here
