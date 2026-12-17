;;; codepilot-edit.el --- Edit-op abstraction for codepilot -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 Ludvig Bergenstråhle
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The single currency between backends and the UI is an *edit*: a region
;; replacement.  Backends produce edits; the frontend renders and applies them.
;; An insert-at-point completion is just the degenerate edit `beg == end'.
;;
;; This module is the core of the pipeline: types, the `codepilot--request-edits'
;; generic, and the frontend (render / advance / accept /
;; cycle).  See DESIGN.md.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'codepilot-diff)

(defgroup codepilot nil
  "AI code completion and next-edit suggestions."
  :prefix "codepilot-" :group 'tools)

(defcustom codepilot-model ""
  "Model name sent in every request body."
  :type 'string :group 'codepilot)

;;; ─── Types ────────────────────────────────────────────────────────────────────

(cl-defstruct codepilot-edit
  buffer            ; target buffer
  beg end           ; markers; (= beg end) ⇒ insertion
  new-text)         ; replacement string ("" ⇒ deletion)

(cl-defstruct codepilot-suggestion
  (edits nil)       ; ordered list of codepilot-edit
  (focused nil)     ; t once point sits at the active edit
  (partial t))      ; t while streaming

(cl-defstruct codepilot-context
  buffer point file
  before after            ; source windows for custom prompts
  region-beg region-end   ; editable-window bounds (region backends)
  history related)        ; edit-history + related files

(defvar codepilot-edit--applying nil
  "Non-nil only during Codepilot's intentional buffer writes.")

(defvar codepilot-edit-before-accept-hook nil
  "Hook called with WHOLE before accepting text or a whole edit.
WHOLE is non-nil for whole-edit acceptance, which retires the active stream.")

(defvar codepilot-edit-dismiss-hook nil
  "Hook run after public dismissal, to cancel pending work in the buffer.")

(defun codepilot-edit-insertion-p (e)
  "Non-nil if edit E is a pure insertion (zero-width region)."
  (= (marker-position (codepilot-edit-beg e))
     (marker-position (codepilot-edit-end e))))

(defun codepilot-edit--at-point-p (e)
  "Non-nil if point is at/inside edit E's region."
  (and (eq (codepilot-edit-buffer e) (current-buffer))
       (<= (codepilot-edit-beg e) (point) (codepilot-edit-end e))))

(defun codepilot-edit--marker (pos buffer &optional type)
  "A marker at POS in BUFFER (explicit buffer: safe inside async callbacks)."
  (let ((m (make-marker)))
    (set-marker m pos buffer)
    (set-marker-insertion-type m type)
    m))

(defun codepilot-edit-make-insertion (buffer pos &optional text)
  "Make an insertion edit at POS in BUFFER with initial TEXT."
  (make-codepilot-edit :buffer buffer
                       :beg (codepilot-edit--marker pos buffer nil)
                       :end (codepilot-edit--marker pos buffer nil)
                       :new-text (or text "")))

(defun codepilot-edit-make-replacement (buffer beg end new-text)
  "Make a region-replacement edit [BEG,END) → NEW-TEXT in BUFFER."
  (make-codepilot-edit :buffer buffer
                       :beg (codepilot-edit--marker beg buffer nil)
                       :end (codepilot-edit--marker end buffer t)
                       :new-text new-text))

(defun codepilot-edit-apply (e)
  "Apply edit E to its buffer."
  (with-current-buffer (codepilot-edit-buffer e)
    (codepilot-edit--before-accept t)
    (save-excursion
      (let ((beg (marker-position (codepilot-edit-beg e)))
            (end (marker-position (codepilot-edit-end e))))
        (goto-char beg)
        (let ((codepilot-edit--applying t))
          (when (< beg end) (delete-region beg end))
          (insert (codepilot-edit-new-text e)))
        (set-marker (codepilot-edit-beg e) (point))
        (set-marker (codepilot-edit-end e) (point))
        (setf (codepilot-edit-new-text e) "")))))

(defun codepilot-edit-diff (buffer beg end text)
  "Return word-aware edits replacing BUFFER's [BEG,END) with TEXT.
Every returned edit is immediately applicable, including during generation."
  (mapcar (lambda (span)
            (let ((edit (codepilot-edit-make-replacement
                         buffer (+ beg (nth 0 span)) (+ beg (nth 1 span)) (nth 2 span))))
              (set-marker-insertion-type (codepilot-edit-beg edit) t)
              edit))
          (codepilot-diff (with-current-buffer buffer
                            (buffer-substring-no-properties beg end)) text)))

(defun codepilot-edit-minimize (e)
  "Trim shared character edges from the exact replacement E, in place.
Keep empty edits as decoder anchors; the UI skips them.  Producers can use
`codepilot-edit-diff' to split larger replacements around unchanged words."
  (let* ((buf (codepilot-edit-buffer e))
         (beg (marker-position (codepilot-edit-beg e)))
         (end (marker-position (codepilot-edit-end e)))
         (old (with-current-buffer buf (buffer-substring-no-properties beg end)))
         (new (codepilot-edit-new-text e))
         (p (codepilot-diff--prefix old new))
         (s (codepilot-diff--suffix old new (- (min (length old) (length new)) p))))
    (set-marker (codepilot-edit-beg e) (+ beg p) buf)
    (set-marker (codepilot-edit-end e) (- end s) buf)
    (setf (codepilot-edit-new-text e) (substring new p (- (length new) s)))
    e))

;;; ─── Producer contract ──────────────────────────────────────────────────────

(cl-defgeneric codepilot--request-edits (backend context callback)
  "Request edits from BACKEND for CONTEXT.
Return an idempotent zero-argument cancellation function.  Cancellation is
silent: it stops delivery without calling CALLBACK.
CALLBACK is (SUGGESTION &key candidate done error). CANDIDATE is a stable
request-local ID, defaulting to 0. Each candidate has independent decoder state.
Updates replace that candidate's suggestion, without changing the selection.
Each edit is an exact, immediately applicable replacement; streaming status
only controls generation indicators.  Decoders resolve uncertain source tails.
Before success, finalize all candidates and deliver their final suggestions;
the last callback has :done t (and may pass nil when only signaling completion).
Failure passes nil, :done t and :error ERROR, discarding this request's
previews.")

;;; ─── Frontend: state ──────────────────────────────────────────────────────────

(defvar-local codepilot-edit--alts nil "List of alternative suggestions.")
(defvar-local codepilot-edit--idx 0 "Index into `codepilot-edit--alts'.")
(defvar-local codepilot-edit--overlays nil "Active preview overlays.")

(defun codepilot-edit--current ()
  (nth codepilot-edit--idx codepilot-edit--alts))

(defun codepilot-edit--active-edit (s)
  "The first nonempty edit of S; consumed edits can remain as decoder anchors."
  (and s (cl-find-if (lambda (e) (or (not (codepilot-edit-insertion-p e))
                                    (not (string-empty-p (codepilot-edit-new-text e)))))
                    (codepilot-suggestion-edits s))))

(defface codepilot-edit-ghost '((t :inherit shadow))
  "Face for ghost text of an insertion suggestion.")
(defface codepilot-edit-removed '((t :inherit diff-removed :strike-through t))
  "Face for the region a suggestion will replace.")
(defface codepilot-edit-added '((t :inherit diff-added))
  "Face for the replacement text a suggestion will insert.")
(defface codepilot-edit-fresh '((t :inherit codepilot-edit-added :weight bold))
  "Face for the most recently generated piece of a streaming proposal.
Distinguishes the just-arrived text so progress is visible without a spinner.")

(defvar-local codepilot-edit--fresh-prev nil
  "The committed new-text shown at the previous streaming render.  The part of
the current new-text beyond its common prefix with this is the freshly
generated piece, highlighted with `codepilot-edit-fresh'.")

(defun codepilot-edit--clear-overlays ()
  (mapc #'delete-overlay codepilot-edit--overlays)
  (setq codepilot-edit--overlays nil))

(defun codepilot-edit--ghost (pos text &optional face cursor)
  "Overlay TEXT as an after-string at POS.
If FACE is non-nil apply it; otherwise TEXT's own face properties are kept (so
callers can pass text with mixed faces, e.g. base proposal + fresh tail)."
  (let* ((s (if face (propertize text 'face face) text))
         (s (if cursor (propertize s 'cursor t) s))
         (ov (make-overlay pos pos)))
    (overlay-put ov 'after-string s)
    (push ov codepilot-edit--overlays)))

(defun codepilot-edit--proposal-string (new base-face)
  "Propertize NEW with BASE-FACE, marking its freshly-generated tail.
The tail beyond the common prefix with the previously-rendered text gets
`codepilot-edit-fresh', so the last generated piece stands out as it streams."
  (let* ((prev (or codepilot-edit--fresh-prev ""))
         (cp (codepilot-diff--prefix prev new)))
    (setq codepilot-edit--fresh-prev new)
    (concat (propertize (substring new 0 cp) 'face base-face)
            (propertize (substring new cp) 'face 'codepilot-edit-fresh))))

;;; ─── Frontend: render (shape dispatch) ────────────────────────────────────────

(defun codepilot-edit--render ()
  "Render the active edit of the current suggestion as a preview.
While streaming (partial), the freshly-generated tail of the proposal is
highlighted with `codepilot-edit-fresh' so progress is visible without a
position-shifting spinner."
  (codepilot-edit--clear-overlays)
  (let* ((s (codepilot-edit--current))
         (e (codepilot-edit--active-edit s))
         (partial (and s (codepilot-suggestion-partial s)))
         (new (and e (codepilot-edit-new-text e))))
    (unless partial (setq codepilot-edit--fresh-prev nil))
    (cond
     ;; insertion → dim ghost text at point
     ((and e (codepilot-edit-insertion-p e))
      (when (> (length new) 0)
        (codepilot-edit--ghost
         (codepilot-edit-beg e)
         (if partial (codepilot-edit--proposal-string new 'codepilot-edit-ghost)
           (propertize new 'face 'codepilot-edit-ghost))
         nil t)))
     ;; Every replacement is exact: strike old text and show its replacement.
     (e
      (let ((ov-old (make-overlay (codepilot-edit-beg e) (codepilot-edit-end e))))
        (overlay-put ov-old 'face 'codepilot-edit-removed)
        (push ov-old codepilot-edit--overlays))
      (when (> (length new) 0)
        (codepilot-edit--ghost
         (codepilot-edit-end e)
         (if partial (codepilot-edit--proposal-string new 'codepilot-edit-added)
           (propertize new 'face 'codepilot-edit-added))))))))

;;; ─── Frontend: install / advance / clear / cycle ──────────────────────────────

(defun codepilot-edit--minimize-suggestion (s)
  "Trim shared character edges from every exact edit in S."
  (mapc #'codepilot-edit-minimize (codepilot-suggestion-edits s))
  s)

(defun codepilot-edit-install (suggestions &optional selected)
  "Make SUGGESTIONS (a list) the current alternatives and render.
Each edit is minimized to its changed span; empty suggestions are dropped.
Keep SELECTED when it survives, otherwise select the nearest remaining entry."
  (let ((index codepilot-edit--idx))
    (codepilot-edit--clear)
    (setq codepilot-edit--alts
          (cl-remove-if-not
           #'codepilot-edit--active-edit
           (mapcar (lambda (s)
                     (setf (codepilot-suggestion-partial s) nil) ; installed ⇒ final
                     (codepilot-edit--minimize-suggestion s))
                   (if (listp suggestions) suggestions (list suggestions))))
          codepilot-edit--idx
          (or (cl-position selected codepilot-edit--alts :test #'eq)
              (min index (max 0 (1- (length codepilot-edit--alts)))))))
  (let ((s (codepilot-edit--current)))
    (when s
      (setf (codepilot-suggestion-focused s)
            (let ((e (codepilot-edit--active-edit s)))
              (and e (codepilot-edit--at-point-p e))))))
  (codepilot-edit--render))

(defun codepilot-edit--clear ()
  "Clear rendering state without cancelling the stream or pending requests."
  (codepilot-edit--clear-overlays)
  (setq codepilot-edit--alts nil codepilot-edit--idx 0
        codepilot-edit--fresh-prev nil))

(defun codepilot-edit-clear ()
  "Dismiss suggestions and cancel pending work, including streaming output."
  (interactive)
  (unwind-protect (codepilot-edit--clear)
    (run-hooks 'codepilot-edit-dismiss-hook)))

(defun codepilot-advance ()
  "Jump to / accept the active edit (Copilot-NES style single key).
Acceptance applies the displayed edit and stops generation, even mid-request."
  (interactive)
  (let* ((s (codepilot-edit--current))
         (e (codepilot-edit--active-edit s)))
    (cond
     ((null e) (codepilot-edit--clear))
     ((not (codepilot-suggestion-focused s))
      (goto-char (codepilot-edit-beg e))              ; jump
      (setf (codepilot-suggestion-focused s) t)
      (codepilot-edit--render))
     (t
      (codepilot-edit-apply e)                        ; accept
      (setf (codepilot-suggestion-focused s) nil)
      (setq codepilot-edit--fresh-prev nil)
      (let ((next (codepilot-edit--active-edit s)))
        (if next
            (progn
              (setf (codepilot-suggestion-focused s) (codepilot-edit--at-point-p next))
              (codepilot-edit--render))
          (codepilot-edit--clear)))))))

(defun codepilot-edit-cycle (&optional n)
  "Select N entries forward in the saved alternatives, stopping at the ends."
  (interactive "p")
  (when codepilot-edit--alts
    (setq codepilot-edit--idx
          (max 0 (min (+ codepilot-edit--idx (or n 1)) (1- (length codepilot-edit--alts)))))
    (setq codepilot-edit--fresh-prev nil)
    (let* ((s (codepilot-edit--current))
           (e (codepilot-edit--active-edit s)))
      (setf (codepilot-suggestion-focused s) (and e (codepilot-edit--at-point-p e))))
    (codepilot-edit--render)))

(defun codepilot-edit-preview (suggestion &optional previous)
  "Update SUGGESTION in the saved alternatives without changing selection.
Replace PREVIOUS when a decoder returns a new object; otherwise update in place
or append. Unselected updates do not disturb the visible candidate's preview."
  (let ((entry (memq (or previous suggestion) codepilot-edit--alts)))
    (if entry (setcar entry suggestion)
      (setq codepilot-edit--alts (append codepilot-edit--alts (list suggestion)))))
  (codepilot-edit--minimize-suggestion suggestion)
  (setf (codepilot-suggestion-focused suggestion)
        (let ((e (codepilot-edit--active-edit suggestion)))
          (and e (codepilot-edit--at-point-p e))))
  (when (eq suggestion (codepilot-edit--current)) (codepilot-edit--render)))

(defun codepilot-edit--before-accept (whole)
  "Discard competing alternatives before accepting the selected edit.
Notify request ownership with WHOLE before any source text is changed."
  (setq codepilot-edit--alts (when-let* ((s (codepilot-edit--current))) (list s))
        codepilot-edit--idx 0)
  (when-let* ((s (and whole (codepilot-edit--current))))
    (setf (codepilot-suggestion-partial s) nil))
  (run-hook-with-args 'codepilot-edit-before-accept-hook whole))

;;; ─── Granular accept ─────────────────────────────────────────────────────────

(defun codepilot-edit--accept-units (movement n)
  "Accept N MOVEMENT units of the active edit's new text.
Remove its old span on the first acceptance; the remainder is an insertion.
Pure deletions are accepted atomically.  These rules do not depend on stream
status.  Granular acceptance leaves the selected candidate's request running."
  (let* ((s (codepilot-edit--current))
         (e (codepilot-edit--active-edit s)))
    (when (and e (> n 0))
      (let* ((text (codepilot-edit-new-text e))
             (cut (with-temp-buffer
                    (insert text) (goto-char (point-min))
                    (condition-case nil (funcall movement n)
                      (end-of-buffer (goto-char (point-max))))
                    (1- (point))))
             (accepted (substring text 0 cut))
             (rest     (substring text cut)))
        (codepilot-edit--before-accept nil)
        (with-current-buffer (codepilot-edit-buffer e)
          (goto-char (codepilot-edit-beg e))
          (let ((codepilot-edit--applying t))
            (delete-region (codepilot-edit-beg e) (codepilot-edit-end e))
            (insert accepted))
          (set-marker (codepilot-edit-beg e) (point) (current-buffer))
          (set-marker (codepilot-edit-end e) (point) (current-buffer)))
        (setf (codepilot-edit-new-text e) rest)
        (if (null (codepilot-edit--active-edit s))
            (codepilot-edit--clear)
          (when (string-empty-p rest) (setq codepilot-edit--fresh-prev nil))
          (setf (codepilot-suggestion-focused s)
                (codepilot-edit--at-point-p (codepilot-edit--active-edit s)))
          (codepilot-edit--render))))))

(defun codepilot-accept-char (&optional n)
  "Accept N new characters of the active edit, or its deletion."
  (interactive "p") (codepilot-edit--accept-units #'forward-char (or n 1)))
(defun codepilot-accept-word (&optional n)
  "Accept N new words of the active edit, or its deletion."
  (interactive "p") (codepilot-edit--accept-units #'forward-word (or n 1)))
(defun codepilot-accept-line (&optional n)
  "Accept N new lines of the active edit, or its deletion."
  (interactive "p") (codepilot-edit--accept-units #'forward-line (or n 1)))

(provide 'codepilot-edit)
;;; codepilot-edit.el ends here
