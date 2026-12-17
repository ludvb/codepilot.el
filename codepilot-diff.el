;;; codepilot-diff.el --- Word-aware text alignment -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 Ludvig Bergenstråhle
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Word-aware text alignment.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defun codepilot-diff--prefix (a b)
  "Length of the common character prefix of A and B."
  (let ((n (min (length a) (length b))) (i 0))
    (while (and (< i n) (eq (aref a i) (aref b i))) (cl-incf i))
    i))

(defun codepilot-diff--suffix (a b max)
  "Length of the common character suffix of A and B, limited to MAX."
  (let ((la (length a)) (lb (length b)) (i 0))
    (while (and (< i max) (eq (aref a (- la i 1)) (aref b (- lb i 1))))
      (cl-incf i))
    i))

(defun codepilot-diff--tokens (text &optional limit)
  "Tokenize TEXT losslessly into words, horizontal whitespace and punctuation.
Return a vector of (TEXT OFFSET KIND), up to LIMIT tokens when given.
Newlines are separate tokens."
  (let ((pos 0) (count 0) tokens)
    (while (and (or (null limit) (< count limit))
                (string-match "[[:alnum:]_]+\\|[ \t]+\\|[^[:alnum:]_ \t]" text pos))
      (let* ((token (match-string 0 text))
             (end (match-end 0))
             (kind (cond ((string-match-p "\\`[[:alnum:]_]" token) 'word)
                         ((string-match-p "\\`[ \t]" token) 'space)
                         ((equal token "\n") 'newline)
                         (t 'punctuation))))
        (push (list token pos kind) tokens)
        (cl-incf count)
        (setq pos end)))
    (vconcat (nreverse tokens))))

(defun codepilot-diff--align (old new prefix)
  "Return (END . MATCHES), where END is the consumed OLD character offset.
Each match is (OLD-OFFSET NEW-OFFSET LENGTH).
PREFIX permits an unchanged source tail.  Otherwise the end is a hard anchor.
Substitution costs 1 within a token kind; insertion/deletion cost 2.  Ties
preserve the longest source tail, then prefer diagonal, insertion, deletion."
  (let* ((b (codepilot-diff--tokens new))
         (m (length b))
         ;; Inserting all M tokens costs 2M.  Consuming more than 2M source
         ;; tokens cannot beat it, so an open prefix needs no farther search.
         (a (codepilot-diff--tokens old (and prefix (* 2 m))))
         (n (length a))
         (steps (make-vector (1+ m) nil))
         (row (make-vector (1+ n) 0))
         matches)
    (dotimes (i (1+ n)) (aset row i (* 2 i)))
    (dotimes (j m)
      (let* ((next (make-vector (1+ n) 0))
             (directions (make-vector (1+ n) 'insert))
             (bt (aref b j)))
        (aset next 0 (* 2 (1+ j)))
        (dotimes (i n)
          (let* ((at (aref a i))
                 (same (equal (car at) (car bt)))
                 (part (and prefix (= j (1- m))
                            (string-prefix-p (car bt) (car at))))
                 (diagonal (+ (aref row i)
                              (cond ((or same part) 0)
                                    ((eq (nth 2 at) (nth 2 bt)) 1)
                                    (t 4))))
                 (insert (+ 2 (aref row (1+ i))))
                 (delete (+ 2 (aref next i)))
                 (best (min diagonal insert delete)))
            (aset next (1+ i) best)
            (aset directions (1+ i)
                  (cond ((= best diagonal) (if (or same part) 'match 'replace))
                        ((= best insert) 'insert)
                        (t 'delete)))))
        (aset steps (1+ j) directions)
        (setq row next)))
    (let ((i n) (j m) end)
      (when prefix
        (setq i 0)
        (dotimes (k n)
          (when (< (aref row (1+ k)) (aref row i)) (setq i (1+ k)))))
      (setq end (if (= i 0) 0
                  (+ (nth 1 (aref a (1- i))) (length (car (aref a (1- i)))))))
      (while (or (> i 0) (> j 0))
        (pcase (cond ((= j 0) 'delete) ((= i 0) 'insert)
                     (t (aref (aref steps j) i)))
          ('insert (cl-decf j))
          ('delete (cl-decf i))
          (direction
           (cl-decf i) (cl-decf j)
           (when (eq direction 'match)
             (let* ((at (aref a i)) (bt (aref b j))
                    (size (length (car bt))))
               (when (and prefix (= j (1- m))) (setq end (+ (nth 1 at) size)))
               (push (list (nth 1 at) (nth 1 bt) size) matches))))))
      (cons end matches))))

(defun codepilot-diff (old new &optional prefix)
  "Return word-aware replacements turning OLD into NEW.
Each replacement is (BEG END TEXT), with zero-based character offsets in OLD.
With PREFIX, NEW is a generated prefix: align it to a source prefix and keep
the unconsumed source suffix.  A known end boundary omits PREFIX.  This is
boundary information, independent of whether a request is still running.
Exact matches separate edits; each changed span is refined at character edges."
  (let* ((p (codepilot-diff--prefix old new))
         (s (if prefix 0 (codepilot-diff--suffix old new (- (min (length old) (length new)) p))))
         (a (substring old p (- (length old) s)))
         (b (substring new p (- (length new) s)))
         (alignment (cond ((string-empty-p a) '(0))
                          ((string-empty-p b) (list (if prefix 0 (length a))))
                          (t (codepilot-diff--align a b prefix))))
         (ai 0) (bi 0) edits)
    (dolist (match (append (cdr alignment) (list (list (car alignment) (length b) 0))))
      (let* ((ae (nth 0 match)) (be (nth 1 match)) (size (nth 2 match))
             (before (substring a ai ae)) (after (substring b bi be))
             (left (codepilot-diff--prefix before after))
             (right (codepilot-diff--suffix before after
                                            (- (min (length before) (length after)) left))))
        (unless (equal before after)
          (push (list (+ p ai left) (+ p ae (- right))
                      (substring after left (- (length after) right))) edits))
        (setq ai (+ ae size) bi (+ be size))))
    (nreverse edits)))

(defun codepilot-diff-apply (source edits)
  "Return SOURCE with the ordered, non-overlapping offset EDITS applied."
  (let ((pos 0) pieces)
    (dolist (edit edits)
      (push (substring source pos (nth 0 edit)) pieces)
      (push (nth 2 edit) pieces)
      (setq pos (nth 1 edit)))
    (push (substring source pos) pieces)
    (apply #'concat (nreverse pieces))))

(provide 'codepilot-diff)
;;; codepilot-diff.el ends here
