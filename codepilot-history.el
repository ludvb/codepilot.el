;;; codepilot-history.el --- recent-edit history for codepilot -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 Ludvig Bergenstråhle
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A small ring of recent buffer edits, rendered as text or a diff according
;; to the selected profile. Populated from `after-change-functions'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'project)

(defgroup codepilot-history nil
  "Recent-edit history for codepilot."
  :prefix "codepilot-history-" :group 'codepilot)

(defcustom codepilot-history-max-entries 5
  "Maximum number of recent edits to retain.  Set to 0 to disable history."
  :type 'natnum :group 'codepilot-history)

(defcustom codepilot-history-context-chars 200
  "Characters of surrounding context captured per history entry."
  :type 'integer :group 'codepilot-history)

(defcustom codepilot-history-min-change-length 2
  "Minimum change size to record; smaller edits are ignored."
  :type 'integer :group 'codepilot-history)

(defvar codepilot-history--ring '()
  "Global edit-history ring.  Oldest first, newest last.")

(defvar-local codepilot-history--pending-delete nil
  "Text about to be replaced, captured by `codepilot-history--before-change'.
A cons (BEG . OLD-TEXT) consumed by the next `codepilot-history--after-change'
so deletions/replacements record the real old text (a true diff) rather than
just a length.")

(defconst codepilot-history--max-capture 100000
  "Skip capturing old text for changes larger than this (safety valve).")

(defun codepilot-history-reset ()
  "Clear the edit-history ring."
  (interactive)
  (setq codepilot-history--ring '()))

(defun codepilot--project-root ()
  "Return the local project root of the visited file, or nil.
Avoid probing remote files or treating an unrelated default directory
as the project of a non-file buffer."
  (when-let* ((file (buffer-file-name (or (buffer-base-buffer) (current-buffer))))
              ((not (file-remote-p file))))
    (ignore-errors
      (when-let* ((dir (file-name-directory (file-truename file)))
                  (project (project-current nil dir)))
        (file-name-as-directory (expand-file-name (project-root project)))))))

(defun codepilot-history--for-context (root)
  "Return recent edits in ROOT, or just this buffer when ROOT is nil."
  (let ((scope (or root (current-buffer))))
    (last (cl-loop for entry in codepilot-history--ring
                   when (equal scope (alist-get 'scope entry))
                   collect entry)
          codepilot-history-max-entries)))

(defun codepilot--credential-buffer-p ()
  "Return non-nil for standard auth-source files and dotenv files."
  (when-let* ((file (buffer-file-name (or (buffer-base-buffer) (current-buffer))))
              (name (file-name-nondirectory file)))
    (or (member name '(".authinfo" ".authinfo.gpg" ".netrc" ".netrc.gpg"
                       "authinfo" "authinfo.gpg" ".env"))
        (string-prefix-p ".env." name))))

(defun codepilot-history--before-change (beg end)
  "Capture the text in [BEG, END) about to be replaced, for a true diff.
Stored in `codepilot-history--pending-delete' and matched by length in
`codepilot-history--after-change' (the before/after pair brackets one change)."
  (setq codepilot-history--pending-delete
        (when (and (> codepilot-history-max-entries 0)
                   (not (codepilot--credential-buffer-p))
                   (> end beg) (<= (- end beg) codepilot-history--max-capture))
          (cons beg (buffer-substring-no-properties beg end)))))

(defun codepilot-history--after-change (beg end old-len)
  "Record an edit to `codepilot-history--ring'.
BEG/END bound the new text; OLD-LEN is the length of the replaced text.  The
deleted text itself is recovered from `codepilot-history--pending-delete' when
its length matches OLD-LEN (otherwise OLD-TEXT is nil = captured length only)."
  (let* ((pending codepilot-history--pending-delete)
         (old-text (when (and pending (= (length (cdr pending)) old-len))
                     (cdr pending))))
    (setq codepilot-history--pending-delete nil)
    (when (and (> codepilot-history-max-entries 0)
               (not (codepilot--credential-buffer-p))
               (or (>= (- end beg) codepilot-history-min-change-length)
                   (>= old-len codepilot-history-min-change-length)))
      (let ((entry `((scope    . ,(or (codepilot--project-root) (current-buffer)))
                     (file     . ,(or (buffer-file-name) (buffer-name)))
                     (old-len  . ,old-len)
                     (old-text . ,old-text)
                     (new-text . ,(buffer-substring-no-properties beg end))
                     (before   . ,(buffer-substring-no-properties
                                   (max (point-min) (- beg codepilot-history-context-chars)) beg))
                     (after    . ,(buffer-substring-no-properties
                                   end (min (point-max) (+ end codepilot-history-context-chars)))))))
        (setq codepilot-history--ring (append codepilot-history--ring (list entry)))
        (when (> (length codepilot-history--ring) codepilot-history-max-entries)
          (setq codepilot-history--ring
                (nthcdr (- (length codepilot-history--ring) codepilot-history-max-entries)
                        codepilot-history--ring)))))))

;;; ─── Renderers ────────────────────────────────────────────────────────────────

(defun codepilot-history-as-text (ring)
  "Render RING as a freeform text block, or nil if empty."
  (when ring
    (let ((lines (list "=== Edit History ===")) (idx 1))
      (dolist (entry ring)
        (let ((old-text (cdr (assq 'old-text entry))))
          (push (format "[%d] File: %s\nBefore: %s\nDeleted: %s\nInserted: %S\nAfter: %s"
                        idx (cdr (assq 'file entry)) (cdr (assq 'before entry))
                        (if old-text (format "%S" old-text)
                          (format "%d chars" (cdr (assq 'old-len entry))))
                        (cdr (assq 'new-text entry)) (cdr (assq 'after entry)))
                lines))
        (setq idx (1+ idx)))
      (mapconcat #'identity (nreverse lines) "\n\n"))))

(defun codepilot-history--diff-side (prefix text marker)
  "Render TEXT (prepended with line PREFIX) as MARKER-led unified-diff lines."
  (mapconcat (lambda (l) (concat marker l))
             (split-string (concat prefix text) "\n") "\n"))

(defun codepilot-history-as-diff (history)
  "Render HISTORY as a unified-diff-ish `edit_history' body, or nil if empty.
HISTORY may be the ring (a list of entries) or, for convenience, a ready-made
diff string (passed through unchanged).

Uses the captured old text (see `codepilot-history--before-change') to emit
real `-'/`+' lines.  The line PREFIX (text on the edit's line before BEG) is
attached to both sides so the changed line reads as a whole.  When the old text
wasn't captured, a `@@ deleted N chars @@' placeholder stands in for it."
  (cond
   ((stringp history) history)
   (history
    (let (out)
      (dolist (entry history)
        (let* ((file (cdr (assq 'file entry)))
               (ins  (cdr (assq 'new-text entry)))
               (del  (cdr (assq 'old-text entry)))
               (del-len (cdr (assq 'old-len entry)))
               (prefix (car (last (split-string (cdr (assq 'before entry)) "\n"))))
               (minus (cond (del (when (> (length del) 0)
                                   (codepilot-history--diff-side prefix del "-")))
                            ((> del-len 0) (format "@@ deleted %d chars @@" del-len))))
               (plus (when (> (length ins) 0)
                       (codepilot-history--diff-side prefix ins "+"))))
          (push (concat (format "--- a/%s\n+++ b/%s\n" file file)
                        (string-join (delq nil (list minus plus)) "\n"))
                out)))
      (mapconcat #'identity (nreverse out) "\n")))))

(provide 'codepilot-history)
;;; codepilot-history.el ends here
