;;; codepilot-cancellation-test.el --- Request lifecycle tests -*- lexical-binding: t; no-byte-compile: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Run: emacs -Q --batch -L . -l test/codepilot-cancellation-test.el \
;;        -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'codepilot)
(require 'codepilot-edit-openai)

(defconst codepilot-test--insertion-profile
  '(:format prompt :output insertion :prompt-template "%{before}%{after}"))

(cl-defstruct codepilot-test--call context callback (cancels 0))
(defvar codepilot-test--calls nil)
(defvar codepilot-test--backend-action nil)

(cl-defmethod codepilot--request-edits ((_backend (eql 'test)) context callback)
  (let ((call (make-codepilot-test--call :context context :callback callback)))
    (push call codepilot-test--calls)
    (when codepilot-test--backend-action (funcall codepilot-test--backend-action call))
    (lambda () (cl-incf (codepilot-test--call-cancels call)))))

(defmacro codepilot-test--with-state (&rest body)
  (declare (indent 0) (debug t))
  `(let ((codepilot-backend 'test)
         (codepilot-spinner nil)
         (codepilot-mode-line nil)
         (codepilot--spin-count 0)
         (codepilot--spin-timer nil)
         (codepilot-display-p nil)
         (codepilot-related-max-files 0)
         (codepilot-history--ring nil)
         (codepilot-completion-start-hook nil)
         (codepilot-completion-finish-hook nil)
         (codepilot-test--calls nil)
         (codepilot-test--backend-action nil))
     ;; `with-temp-buffer' inhibits kill/change-major-mode hooks in new Emacs.
     (let ((buffer (generate-new-buffer " *codepilot-test*")))
       (unwind-protect (with-current-buffer buffer ,@body)
         (when (buffer-live-p buffer) (kill-buffer buffer))))
     (should (= codepilot--spin-count 0))))

(defun codepilot-test--suggestion (call text)
  (let ((context (codepilot-test--call-context call)))
    (make-codepilot-suggestion
     :edits (list (codepilot-edit-make-insertion
                   (codepilot-context-buffer context)
                   (codepilot-context-point context) text)))))

(defun codepilot-test--send (call text &rest keywords)
  (apply (codepilot-test--call-callback call)
         (codepilot-test--suggestion call text) keywords))

(defun codepilot-test--text ()
  (when-let* ((edit (codepilot-edit--active-edit (codepilot-edit--current))))
    (codepilot-edit-new-text edit)))

(cl-defstruct codepilot-test--timer function args cancelled)

(defmacro codepilot-test--with-timers (&rest body)
  (declare (indent 0) (debug t))
  `(cl-letf (((symbol-function 'run-at-time)
              (lambda (_time _repeat function &rest args)
                (make-codepilot-test--timer :function function :args args)))
             ((symbol-function 'cancel-timer)
              (lambda (timer) (setf (codepilot-test--timer-cancelled timer) t))))
     (unwind-protect (progn ,@body)
       (when (codepilot-test--timer-p codepilot--debounce-timer)
         (codepilot--cancel-debounce)))))

(defun codepilot-test--fire (timer)
  ;; Deliberately allow already-cancelled timers to test queued callbacks.
  (apply (codepilot-test--timer-function timer) (codepilot-test--timer-args timer)))

(ert-deftest codepilot-cancel-replacement-ignores-late-delivery ()
  (codepilot-test--with-state
    (codepilot-complete)
    (let ((a (car codepilot-test--calls)))
      (codepilot-test--send a "old")
      (codepilot-complete)
      (let ((b (car codepilot-test--calls)))
        (should (= (codepilot-test--call-cancels a) 1))
        (should (= codepilot--spin-count 1))
        (codepilot-test--send b "new")
        (codepilot-test--send a "late")
        (codepilot-test--send a "late final" :done t)
        (should (equal (codepilot-test--text) "new"))
        (should (= codepilot--generating 1))
        (codepilot-test--send b "final" :done t)
        (codepilot-test--send b "duplicate" :done t)
        (should (equal (codepilot-test--text) "final"))
        (should-not codepilot--active-request)
        (should (= codepilot--generating 0))
        (should (= (codepilot-test--call-cancels b) 1))))))

(ert-deftest codepilot-cancel-synchronous-completion ()
  (codepilot-test--with-state
    (let ((codepilot-test--backend-action
           (lambda (call) (codepilot-test--send call "sync" :done t))))
      (codepilot-complete)
      (should (equal (codepilot-test--text) "sync"))
      (should (= (codepilot-test--call-cancels (car codepilot-test--calls)) 1))
      (should-not codepilot--active-request)
      (should (= codepilot--generating 0)))))

(ert-deftest codepilot-cancel-reentrant-start-hook ()
  (codepilot-test--with-state
    (let ((once t) (after 0))
      (let ((codepilot-completion-start-hook
             (list (lambda (_)
                     (when once (setq once nil) (codepilot-complete)))
                   (lambda (_) (cl-incf after)))))
        (codepilot-complete)
        (should (= after 1))
        (should (= (length codepilot-test--calls) 1))
        (should (= codepilot--generating 1))
        (codepilot-test--send (car codepilot-test--calls) "new" :done t)
        (should (equal (codepilot-test--text) "new"))))))

(ert-deftest codepilot-cancel-reentrant-finish-hook ()
  (codepilot-test--with-state
    (let ((after 0)
          (codepilot-completion-finish-hook (list (lambda (_) (codepilot-complete)))))
      (setq codepilot-completion-finish-hook
            (append codepilot-completion-finish-hook (list (lambda (_) (cl-incf after)))))
      (codepilot-complete)
      (let ((a (car codepilot-test--calls)))
        (codepilot-test--send a "old final" :done t)
        (should (= after 0))
        (should (= (length codepilot-test--calls) 2))
        (should (= (codepilot-test--call-cancels a) 1))
        (should (= codepilot--spin-count 1))
        (codepilot-test--send (car codepilot-test--calls) "new partial")
        (should (equal (codepilot-test--text) "new partial"))))))

(ert-deftest codepilot-cancel-reentrant-display-predicate ()
  (dolist (phase '(start update finish))
    (codepilot-test--with-state
      (unless (eq phase 'start) (codepilot-complete))
      (let ((once t))
        (let ((codepilot-display-p
               (list (lambda ()
                       (when once (setq once nil) (codepilot-complete)) t))))
          (if (eq phase 'start) (codepilot-complete)
            (codepilot-test--send (car codepilot-test--calls) "stale"
                                  :done (eq phase 'finish)))
          (should (= (length codepilot-test--calls) (if (eq phase 'start) 1 2)))
          (should (= codepilot--generating 1))
          (should-not codepilot-edit--alts)
          (codepilot-test--send (car codepilot-test--calls) "current")
          (should (equal (codepilot-test--text) "current")))))))

(ert-deftest codepilot-cancel-before-handle-return ()
  (dolist (replacement '(nil t))
    (codepilot-test--with-state
      (let ((once t))
        (let ((codepilot-test--backend-action
               (lambda (_)
                 (when once
                   (setq once nil)
                   (if replacement (codepilot-complete) (codepilot-edit-clear))))))
          (codepilot-complete)
          (should (= (codepilot-test--call-cancels (car (last codepilot-test--calls))) 1))
          (should (= codepilot--generating (if replacement 1 0)))
          (when replacement
            (codepilot-test--send (car codepilot-test--calls) "replacement")
            (should (equal (codepilot-test--text) "replacement"))))))))

(ert-deftest codepilot-cancel-reentrant-cancellation-keeps-new-owner ()
  (codepilot-test--with-state
    (codepilot-complete)
    (let* ((a codepilot--active-request)
           (cancel (codepilot--request-state-cancel a)))
      (setf (codepilot--request-state-cancel a)
            (lambda () (funcall cancel) (codepilot-complete)))
      (codepilot-complete)
      (should (= (length codepilot-test--calls) 2))
      (should (= codepilot--generating 1))
      (codepilot-test--send (car codepilot-test--calls) "newest")
      (should (equal (codepilot-test--text) "newest")))))

(ert-deftest codepilot-cancel-reentrant-hook-errors-preserve-new-request ()
  (dolist (phase '(start finish display))
    (codepilot-test--with-state
      (let ((once t))
        (let ((hook (lambda (&rest _)
                      (when once
                        (setq once nil)
                        (codepilot-complete)
                        (error "old hook failed"))
                      t)))
          (pcase phase
            ('start (setq codepilot-completion-start-hook (list hook)))
            ('finish (setq codepilot-completion-finish-hook (list hook)))
            ('display (setq codepilot-display-p (list hook))))
          (if (eq phase 'finish)
              (progn
                (codepilot-complete)
                (should-error (codepilot-test--send (car codepilot-test--calls) "old" :done t)))
            (should-error (codepilot-complete)))
          (should (= codepilot--generating 1))
          (codepilot-test--send (car codepilot-test--calls) "current")
          (should (equal (codepilot-test--text) "current")))))))

(ert-deftest codepilot-cancel-user-hooks-cannot-change-origin ()
  (codepilot-test--with-state
    (let ((origin (current-buffer)) (other (generate-new-buffer " *codepilot-other*")))
      (unwind-protect
          (let ((codepilot-display-p (list (lambda () (set-buffer other) t)))
                (codepilot-completion-start-hook (list (lambda (_) (set-buffer other)))))
            (codepilot-complete)
            (should (eq (current-buffer) origin))
            (should (= codepilot--generating 1))
            (with-current-buffer other
              (codepilot-test--send (car codepilot-test--calls) "origin" :done t)
              (should-not codepilot-edit--alts)
              (should (= codepilot--generating 0)))
            (should (equal (codepilot-test--text) "origin")))
        (kill-buffer other)))))

(ert-deftest codepilot-cancel-ui-errors-release-ownership ()
  (dolist (phase '(start backend preview install finish spinner))
    (codepilot-test--with-state
      (pcase phase
        ('start (setq codepilot-completion-start-hook (list (lambda (_) (error "start")))))
        ('backend (setq codepilot-test--backend-action (lambda (_) (error "backend"))))
        ('finish (setq codepilot-completion-finish-hook (list (lambda (_) (error "finish"))))))
      (cond
       ((memq phase '(start backend)) (should-error (codepilot-complete)))
       ((eq phase 'spinner)
        (let ((codepilot-spinner '("x")))
          (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) (error "timer"))))
            (should-error (codepilot-complete)))))
       (t
        (codepilot-complete)
        (let ((call (car codepilot-test--calls)))
          (if (eq phase 'finish)
              (should-error (codepilot-test--send call "failed" :done t))
            (cl-letf (((symbol-function 'codepilot-edit--render)
                       (lambda () (error "render"))))
              (should-error (codepilot-test--send call "failed" :done (eq phase 'install))))))))
      (should-not codepilot--active-request)
      (should-not codepilot-edit--alts)
      (should (= codepilot--generating 0)))))

(ert-deftest codepilot-cancel-unacquired-spinner-does-not-release-other-buffer ()
  (codepilot-test--with-state
    (codepilot-complete)
    (with-temp-buffer
      (let ((codepilot-completion-start-hook (list (lambda (_) (error "start")))))
        (should-error (codepilot-complete)))
      (should (= codepilot--generating 0)))
    (should (= codepilot--spin-count 1))
    (should (= codepilot--generating 1))))

(ert-deftest codepilot-cancel-display-rejection-is-permanent ()
  (codepilot-test--with-state
    (codepilot-complete)
    (let ((call (car codepilot-test--calls)))
      (codepilot-test--send call "partial")
      (let ((codepilot-display-p (list (lambda () nil))))
        (codepilot-test--send call "hidden"))
      (should-not codepilot--active-request)
      (should-not codepilot-edit--alts)
      (should (= (codepilot-test--call-cancels call) 1))
      (codepilot-test--send call "late" :done t)
      (should-not codepilot-edit--alts))))

(ert-deftest codepilot-cancel-manual-rejection-still-cancels-pending-work ()
  (codepilot-test--with-state
    (codepilot-test--with-timers
      (codepilot-mode 1)
      (codepilot--request-debounced)
      (let ((timer codepilot--debounce-timer))
        (let ((codepilot-display-p (list (lambda () nil)))) (codepilot-complete))
        (should (codepilot-test--timer-cancelled timer))
        (codepilot-test--fire timer)
        (should-not codepilot-test--calls))
      (codepilot-complete)
      (let ((call (car codepilot-test--calls)))
        (let ((codepilot-display-p (list (lambda () nil)))) (codepilot-complete))
        (should (= (codepilot-test--call-cancels call) 1))
        (should (= (length codepilot-test--calls) 1))
        (should-not codepilot--active-request)))))

(ert-deftest codepilot-cancel-debounce-identity-and-origin ()
  (codepilot-test--with-state
    (codepilot-test--with-timers
      (codepilot-mode 1)
      (let ((a (current-buffer)) (b (generate-new-buffer " *codepilot-test-b*")))
        (unwind-protect
            (progn
              (codepilot--request-debounced)
              (let ((old codepilot--debounce-timer))
                (codepilot--request-debounced)
                (let ((new codepilot--debounce-timer))
                  (codepilot-test--fire old)
                  (should (eq new codepilot--debounce-timer))
                  (with-current-buffer b
                    (codepilot-mode 1)
                    (codepilot--request-debounced)
                    (let ((bt codepilot--debounce-timer))
                      (codepilot-test--fire new)
                      (should (eq (codepilot-context-buffer
                                   (codepilot-test--call-context (car codepilot-test--calls))) a))
                      (should (eq bt codepilot--debounce-timer))
                      (with-current-buffer a (codepilot-test--fire bt))
                      (should (eq (codepilot-context-buffer
                                   (codepilot-test--call-context (car codepilot-test--calls))) b))
                      (should-not codepilot--debounce-timer)))
                  (should-not codepilot--debounce-timer)))
              (should (= codepilot--spin-count 2))
              (codepilot-edit-clear)
              (should (= codepilot--spin-count 1))
              (with-current-buffer b
                (codepilot-test--send (car codepilot-test--calls) "b" :done t)
                (should (equal (codepilot-test--text) "b"))))
          (kill-buffer b))))))

(ert-deftest codepilot-cancel-lifecycle-and-manual-outside-mode ()
  (dolist (lifecycle '(disable kill major-change))
    (dolist (automatic '(nil t))
      (codepilot-test--with-state
        (when automatic (codepilot-mode 1))
        (codepilot-complete)
        (let ((call (car codepilot-test--calls)) (buffer (current-buffer)))
          (codepilot-test--send call "partial")
          (pcase lifecycle
            ('disable (codepilot-mode -1))
            ('kill (kill-buffer buffer))
            ('major-change (fundamental-mode)))
          (should (= (codepilot-test--call-cancels call) 1))
          (codepilot-test--send call "late" :done t)
          (when (buffer-live-p buffer)
            (should-not codepilot-edit--alts)
            (should-not codepilot--active-request))
          (should (= codepilot--spin-count 0)))))))

(ert-deftest codepilot-cancel-lifecycle-invalidates-queued-timers ()
  (dolist (lifecycle '(disable kill major-change))
    (codepilot-test--with-state
      (codepilot-test--with-timers
        (codepilot-mode 1)
        (codepilot--request-debounced)
        (let ((timer codepilot--debounce-timer))
          (pcase lifecycle
            ('disable (codepilot-mode -1))
            ('kill (kill-buffer (current-buffer)))
            ('major-change (fundamental-mode)))
          (should (codepilot-test--timer-cancelled timer))
          (codepilot-test--fire timer)
          (should-not codepilot-test--calls))))))

(ert-deftest codepilot-cancel-external-writes-clear-stream-and-final ()
  (dolist (done '(nil t))
    (codepilot-test--with-state
      (codepilot-complete)
      (let ((call (car codepilot-test--calls)) (this-command 'codepilot-custom-command))
        (codepilot-test--send call "suggestion" :done done)
        (insert "external")
        (should-not codepilot-edit--alts)
        (should-not codepilot-edit--overlays)
        (should-not codepilot--active-request)
        (should (= (codepilot-test--call-cancels call) 1))
        (codepilot-test--send call "late" :done t)
        (should-not codepilot-edit--alts)))))

(ert-deftest codepilot-cancel-external-writes-cancel-debounce ()
  (codepilot-test--with-state
    (codepilot-test--with-timers
      (codepilot-mode 1)
      (codepilot--request-debounced)
      (let ((timer codepilot--debounce-timer))
        (insert "external")
        (should (codepilot-test--timer-cancelled timer))
        (codepilot-test--fire timer)
        (should-not codepilot-test--calls)))))

(ert-deftest codepilot-cancel-granular-accept-keeps-stream ()
  (dolist (command '(codepilot-accept-char codepilot-accept-word codepilot-accept-line))
    (codepilot-test--with-state
      (codepilot-complete)
      (let* ((call (car codepilot-test--calls))
             (suggestion (codepilot-test--suggestion call "hello world\nnext"))
             (edit (car (codepilot-suggestion-edits suggestion))))
        (funcall (codepilot-test--call-callback call) suggestion)
        (funcall command)
        (should (> (buffer-size) 0))
        (should (= (codepilot-test--call-cancels call) 0))
        (should (= codepilot--generating 1))
        (setf (codepilot-edit-new-text edit) (concat (codepilot-edit-new-text edit) " more"))
        (funcall (codepilot-test--call-callback call) suggestion)
        (should (string-suffix-p " more" (codepilot-test--text)))))))

(ert-deftest codepilot-cancel-granular-exhaustion-and-streaming-region ()
  (codepilot-test--with-state
    (codepilot-complete)
    (let* ((call (car codepilot-test--calls))
           (suggestion (codepilot-test--suggestion call "a"))
           (edit (car (codepilot-suggestion-edits suggestion))))
      (funcall (codepilot-test--call-callback call) suggestion)
      (codepilot-accept-char)
      (should-not codepilot-edit--alts)
      (should codepilot--active-request)
      (setf (codepilot-edit-new-text edit) "b")
      (funcall (codepilot-test--call-callback call) suggestion)
      (should (equal (codepilot-test--text) "b"))
      (should (= (codepilot-test--call-cancels call) 0))))
  (codepilot-test--with-state
    (insert "old tail")
    (goto-char (point-min))
    (codepilot-complete)
    (let* ((call (car codepilot-test--calls))
           (suggestion (make-codepilot-suggestion
                        :edits (list (codepilot-edit-make-replacement
                                      (current-buffer) 1 (point-max) "new tail")))))
      (funcall (codepilot-test--call-callback call) suggestion)
      (codepilot-accept-word)
      (should (equal (buffer-string) "new tail"))
      (should codepilot--active-request)
      (should (= (codepilot-test--call-cancels call) 0)))))

(ert-deftest codepilot-cancel-full-accept-preserves-next-edit ()
  (codepilot-test--with-state
    (insert "abc")
    (goto-char 1)
    (codepilot-complete)
    (let* ((call (car codepilot-test--calls))
           (suggestion (make-codepilot-suggestion
                        :edits (list (codepilot-edit-make-insertion (current-buffer) 1 "X")
                                     (codepilot-edit-make-insertion (current-buffer) 4 "Y")))))
      (funcall (codepilot-test--call-callback call) suggestion)
      (codepilot-advance)
      (should (equal (buffer-string) "Xabc"))
      (should (= (codepilot-test--call-cancels call) 1))
      (should-not codepilot--active-request)
      (should (eq (codepilot-edit--current) suggestion))
      (should (equal (codepilot-test--text) "Y"))
      (codepilot-test--send call "late" :done t)
      (should (equal (codepilot-test--text) "Y"))
      (codepilot-advance) ; jump to next
      (codepilot-advance) ; accept next
      (should (equal (buffer-string) "XabcY"))
      (should-not codepilot-edit--alts)
      (should (= (length codepilot-test--calls) 1)))))

(ert-deftest codepilot-cancel-public-dismiss-versus-rendering-clear ()
  (dolist (dismiss (list #'codepilot-clear #'codepilot-edit-clear
                         (lambda () (codepilot-edit-clear))))
    (codepilot-test--with-state
      (codepilot-complete)
      (let ((call (car codepilot-test--calls)))
        (codepilot-test--send call "partial")
        (codepilot-edit--clear)
        (should (= (codepilot-test--call-cancels call) 0))
        (codepilot-edit-install (list (codepilot-test--suggestion call "installed")))
        (should codepilot--active-request)
        (funcall dismiss)
        (should (= (codepilot-test--call-cancels call) 1))
        (codepilot-test--send call "late" :done t)
        (should-not codepilot-edit--alts)))))

(ert-deftest codepilot-cancel-command-invalidation-and-own-navigation ()
  (codepilot-test--with-state
    (codepilot-test--with-timers
      (insert "ab")
      (goto-char (point-min))
      (codepilot-mode 1)
      (codepilot-complete)
      (let ((call (car codepilot-test--calls)))
        (codepilot-test--send call "partial")
        (dolist (this-command '(codepilot-advance codepilot-edit-cycle codepilot-accept-word))
          (codepilot--post-command)
          (should codepilot--active-request)
          (should-not codepilot--debounce-timer))
        (let ((this-command 'forward-char)) (forward-char) (codepilot--post-command))
        (should-not codepilot--active-request)
        (should-not codepilot-edit--alts)
        (should codepilot--debounce-timer)
        (should (= (codepilot-test--call-cancels call) 1))))))

(ert-deftest codepilot-unchanged-commands-preserve-stream-and-debounce ()
  (codepilot-test--with-state
    (codepilot-test--with-timers
      (codepilot-mode 1)
      (let ((this-command 'save-buffer))
        (codepilot--post-command)
        (should-not codepilot--debounce-timer)
        ;; Editing without moving point still schedules a completion.
        (save-excursion (insert "source"))
        (codepilot--post-command)
        (let ((timer codepilot--debounce-timer))
          (should timer)
          (codepilot--post-command)
          (should (eq timer codepilot--debounce-timer))
          (codepilot-test--fire timer))
        (codepilot-test--send (car codepilot-test--calls) "partial")
        (codepilot--post-command)
        (should (equal "partial" (codepilot-test--text)))
        (let ((this-command 'codepilot-accept-char))
          (codepilot-accept-char)
          (codepilot--post-command))
        (codepilot--post-command)
        (should (equal "artial" (codepilot-test--text)))
        (should codepilot--active-request)
        (should-not codepilot--debounce-timer)))))

(ert-deftest codepilot-insertion-empty-initial-deltas-preserve-stream ()
  (with-temp-buffer
    (let* ((context (make-codepilot-context
                     :buffer (current-buffer) :point (point) :before "" :after ""))
           (descriptor (codepilot-profile-build context codepilot-test--insertion-profile))
           (handler (codepilot-edit-openai--make-stream-handler
                     (vector descriptor) (lambda (s _) (codepilot-edit-preview s))
                     (lambda (ss) (codepilot-edit-install (append ss nil))))))
      ;; Servers can begin with role-only or empty-content events.
      (funcall handler "data: {\"choices\":[{\"delta\":{\"role\":\"assistant\"}}]}\n\n")
      (funcall handler "data: {\"choices\":[{\"delta\":{\"content\":\"\"}}]}\n\n")
      (should (codepilot-suggestion-edits (plist-get descriptor :init)))
      (should-not codepilot-edit--overlays)
      (funcall handler "data: {\"choices\":[{\"delta\":{\"content\":\" import\"}}]}\n\n")
      (funcall handler "data: {\"choices\":[{\"delta\":{\"content\":\" ipdb\"}}]}\n\n")
      (should (equal (codepilot-test--text) " import ipdb"))
      (should (equal (substring-no-properties
                      (overlay-get (car codepilot-edit--overlays) 'after-string))
                     " import ipdb"))
      (funcall handler "data: [DONE]\n\n")
      (should (equal (codepilot-test--text) " import ipdb"))
      (should-not (codepilot-suggestion-partial (codepilot-edit--current))))))

(ert-deftest codepilot-insertion-empty-final-completion-is-discarded ()
  (with-temp-buffer
    (let* ((context (make-codepilot-context
                     :buffer (current-buffer) :point (point) :before "" :after ""))
           (handler (codepilot-edit-openai--make-stream-handler
                     (vector (codepilot-profile-build context codepilot-test--insertion-profile))
                     (lambda (s _) (codepilot-edit-preview s))
                     (lambda (ss) (codepilot-edit-install (append ss nil))))))
      (funcall handler "data: {\"choices\":[{\"delta\":{\"content\":\"\"}}]}\n\n")
      (funcall handler "data: [DONE]\n\n")
      (should-not codepilot-edit--alts)
      (should-not codepilot-edit--overlays))))

(ert-deftest codepilot-extra-body-overrides-json-keys-without-mutation ()
  (let* ((body '((model . "test") (stream . t) (temperature . 1)
                 (chat_template_kwargs . ((old . t)))))
         (codepilot-edit-extra-body
          '(("temperature" . 0.2) (reasoning_effort . "low")
            (chat_template_kwargs . ((enable_thinking . :json-false)))))
         (original (copy-tree body))
         (extra-original (copy-tree codepilot-edit-extra-body))
         (encoded (json-encode (codepilot-edit--request-body body)))
         (decoded (json-read-from-string encoded)))
    (should (equal body original))
    (should (equal codepilot-edit-extra-body extra-original))
    (should (equal (alist-get 'model decoded) "test"))
    (should (eq (alist-get 'stream decoded) t))
    (should (= (alist-get 'temperature decoded) 0.2))
    (should (= (length (seq-filter (lambda (field) (eq (car field) 'temperature))
                                  decoded)) 1))
    (should (equal (alist-get 'reasoning_effort decoded) "low"))
    (should (equal (alist-get 'chat_template_kwargs decoded)
                   '((enable_thinking . :json-false))))))

(cl-defstruct codepilot-test--process live filter sentinel (kills 0))

(defmacro codepilot-test--with-transport (&rest body)
  "Run BODY with a fake curl CHILD and captured LOGS."
  (declare (indent 0) (debug t))
  `(let ((child (make-codepilot-test--process))
         (logs nil)
         (codepilot-backend 'openai)
         (codepilot-profile codepilot-test--insertion-profile))
     (cl-letf (((symbol-function 'start-process)
                (lambda (&rest _) (setf (codepilot-test--process-live child) t) child))
               ((symbol-function 'set-process-query-on-exit-flag) (lambda (&rest _)))
               ((symbol-function 'set-process-filter)
                (lambda (process filter) (setf (codepilot-test--process-filter process) filter)))
               ((symbol-function 'set-process-sentinel)
                (lambda (process sentinel) (setf (codepilot-test--process-sentinel process) sentinel)))
               ((symbol-function 'process-live-p) #'codepilot-test--process-live)
               ((symbol-function 'delete-process)
                (lambda (process)
                  (setf (codepilot-test--process-live process) nil)
                  (cl-incf (codepilot-test--process-kills process))
                  (when-let* ((sentinel (codepilot-test--process-sentinel process)))
                    (funcall sentinel process "killed\n"))))
               ((symbol-function 'codepilot-log)
                (lambda (level format &rest args) (push (cons level (apply #'format format args)) logs)))
               ((symbol-function 'message) (lambda (&rest _))))
       (unwind-protect (progn ,@body)
         (codepilot--invalidate)))))

(defun codepilot-test--sse (text)
  (concat "data: " (json-encode `((choices . [((text . ,text))]))) "\n\n"))

(defun codepilot-test--output (child output)
  (funcall (codepilot-test--process-filter child) child output))

(ert-deftest codepilot-cancel-transport-is-silent-and-idempotent ()
  (codepilot-test--with-state
    (codepilot-test--with-transport
      (let* ((callbacks 0)
             (cancel (codepilot--request-edits
                      'openai (codepilot--context-at-point)
                      (lambda (&rest _) (cl-incf callbacks)))))
        (should (functionp cancel))
        (funcall cancel)
        (funcall cancel)
        (codepilot-test--output child (concat (codepilot-test--sse "late") "data: [DONE]\n\n"))
        (funcall (codepilot-test--process-sentinel child) child "failed\n")
        (should (= callbacks 0))
        (should (= (codepilot-test--process-kills child) 1))
        (should-not (assq 'warn logs))
        (should-not (assq 'error logs))))))

(ert-deftest codepilot-cancel-transport-rolls-back-startup-errors ()
  (dolist (stage '(descriptor json-encode start-process set-process-query-on-exit-flag
                  codepilot-log set-process-filter set-process-sentinel))
    (codepilot-test--with-state
      (codepilot-test--with-transport
        (let ((finished 0))
          (let ((codepilot-completion-finish-hook (list (lambda (_) (cl-incf finished)))))
            (if (eq stage 'descriptor)
                (let ((codepilot-profile (lambda (_) (error "descriptor"))))
                  (should-error (codepilot-complete)))
              (cl-letf (((symbol-function stage) (lambda (&rest _) (error "setup"))))
                (should-error (codepilot-complete))))
            (should (= finished 0))
            (should-not (codepilot-test--process-live child))
            (should (= (codepilot-test--process-kills child)
                       (if (memq stage '(descriptor json-encode start-process)) 0 1)))
            (should-not codepilot--active-request)
            (should-not codepilot-edit--alts)
            (should (= codepilot--spin-count 0))))))))

(ert-deftest codepilot-cancel-sse-done-stops-coalesced-events ()
  (codepilot-test--with-state
    (codepilot-test--with-transport
      (let ((finished 0))
        (let ((codepilot-completion-finish-hook (list (lambda (_) (cl-incf finished)))))
          (codepilot-complete)
          (codepilot-test--output child (concat (codepilot-test--sse "first")
                                                "data: [DONE]\n\n"
                                                (codepilot-test--sse "late")
                                                "data: [DONE]\n\n"))
          (should (equal (codepilot-test--text) "first"))
          (should (= finished 1))
          (should (= codepilot--spin-count 0))
          (should-not (assq 'warn logs)))))))

(ert-deftest codepilot-cancel-sse-callback-stops-coalesced-decoding ()
  (codepilot-test--with-state
    (codepilot-test--with-transport
      (let (cancel seen (updates 0) (finished 0) (finalized 0))
        (let ((codepilot-profile
               (lambda (context)
                 (plist-put (codepilot-profile-build context codepilot-test--insertion-profile) :finalize
                            (lambda (s) (cl-incf finalized) s)))))
          (setq cancel (codepilot--request-edits
                        'openai (codepilot--context-at-point)
                        (lambda (s &rest kw)
                          (if (plist-get kw :done) (cl-incf finished)
                            (setq seen s)
                            (cl-incf updates)
                            (funcall cancel)))))
          (codepilot-test--output child (concat (codepilot-test--sse "first")
                                                (codepilot-test--sse "late")
                                                "data: [DONE]\n\n"))
          (should (= updates 1))
          (should (= finished 0))
          (should (= finalized 0))
          (should (equal (codepilot-edit-new-text (car (codepilot-suggestion-edits seen))) "first"))
          (should-not (assq 'warn logs)))))))

(ert-deftest codepilot-cancel-sse-claims-terminal-before-finalizer ()
  (codepilot-test--with-state
    (codepilot-test--with-transport
      (let ((finalized 0) (finished 0))
        (let ((codepilot-profile
               (lambda (context)
                 (plist-put (codepilot-profile-build context codepilot-test--insertion-profile) :finalize
                            (lambda (s)
                              (cl-incf finalized)
                              (codepilot-test--output child (concat (codepilot-test--sse "late")
                                                                    "data: [DONE]\n\n"))
                              (funcall (codepilot-test--process-sentinel child) child "finished\n")
                              s))))
              (codepilot-completion-finish-hook (list (lambda (_) (cl-incf finished)))))
          (codepilot-complete)
          (codepilot-test--output child (concat (codepilot-test--sse "first") "data: [DONE]\n\n"))
          (should (= finalized 1))
          (should (= finished 1))
          (should (equal (codepilot-test--text) "first"))
          (should-not (assq 'warn logs)))))))

(ert-deftest codepilot-cancel-decoder-and-finalizer-errors-settle-ui ()
  (dolist (phase '(decode finalize))
    (codepilot-test--with-state
      (codepilot-test--with-transport
        (let ((finished 0))
          (let ((codepilot-profile
                 (lambda (context)
                   (let* ((descriptor (codepilot-profile-build context codepilot-test--insertion-profile))
                          (decode (plist-get descriptor :on-text)))
                     (if (eq phase 'decode)
                         (plist-put descriptor :on-text
                                    (lambda (text s)
                                      (if (equal text "bad")
                                          (error "decoder failed")
                                        (funcall decode text s))))
                       (plist-put descriptor :finalize (lambda (&rest _) (error "finalizer failed")))))))
                (codepilot-completion-finish-hook (list (lambda (_) (cl-incf finished)))))
            (codepilot-complete)
            (codepilot-test--output child (codepilot-test--sse "partial"))
            (should (equal (codepilot-test--text) "partial"))
            (codepilot-test--output child (if (eq phase 'decode)
                                              (codepilot-test--sse "bad") "data: [DONE]\n\n"))
            (codepilot-test--output child (concat (codepilot-test--sse "late") "data: [DONE]\n\n"))
            (should (= finished 0))
            (should-not codepilot-edit--alts)
            (should-not codepilot--active-request)
            (should (= codepilot--spin-count 0))
            (should (= (codepilot-test--process-kills child) 1))
            (should (= (length (cl-remove-if-not (lambda (entry) (eq (car entry) 'warn)) logs)) 1))))))))

(ert-deftest codepilot-cancel-unfinished-response-is-a-failure ()
  (dolist (response (list (codepilot-test--sse "partial")
                          "{\"error\":{\"message\":\"bad model\"}}"))
    (codepilot-test--with-state
      (codepilot-test--with-transport
        (let ((finished 0))
          (let ((codepilot-completion-finish-hook (list (lambda (_) (cl-incf finished)))))
            (codepilot-complete)
            (codepilot-test--output child response)
            (funcall (codepilot-test--process-sentinel child) child "exited abnormally\n")
            (should (= finished 0))
            (should-not codepilot-edit--alts)
            (should-not codepilot--active-request)
            (should (= codepilot--spin-count 0))
            (should (assq 'warn logs))))))))

(defun codepilot-test--wait-for (predicate)
  "Pump processes for at most three seconds, until PREDICATE succeeds."
  (let ((deadline (+ (float-time) 3)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (should (funcall predicate))))

(ert-deftest codepilot-cancel-real-curl-stream ()
  (skip-unless (executable-find "curl"))
  (codepilot-test--with-state
    (let (server peers child messages logs (finished 0))
      (unwind-protect
          (progn
            (setq server
                  (make-network-process
                   :name "codepilot-test-server" :server t :host "127.0.0.1"
                   :family 'ipv4 :service t :noquery t
                   :filter
                   (lambda (peer chunk)
                     (unless (memq peer peers) (push peer peers))
                     (process-put peer 'request (concat (process-get peer 'request) chunk))
                     (when (and (not (process-get peer 'responded))
                                (string-match-p "\r\n\r\n" (process-get peer 'request)))
                       (process-put peer 'responded t)
                       (process-send-string
                        peer (concat "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n"
                                     "Connection: close\r\n\r\n" (codepilot-test--sse "live")))))))
            (let ((codepilot-backend 'openai)
                  (codepilot-edit-address (format "http://127.0.0.1:%s" (process-contact server :service)))
                  (codepilot-profile codepilot-test--insertion-profile)
                  (codepilot-completion-finish-hook (list (lambda (_) (cl-incf finished))))
                  (start (symbol-function 'start-process)))
              (cl-letf (((symbol-function 'start-process)
                         (lambda (&rest args) (setq child (apply start args))))
                        ((symbol-function 'codepilot-log)
                         (lambda (level format &rest args) (push (cons level (apply #'format format args)) logs)))
                        ((symbol-function 'message)
                         (lambda (format &rest args) (push (apply #'format format args) messages))))
                (codepilot-complete)
                (codepilot-test--wait-for (lambda () (equal (codepilot-test--text) "live")))
                (should (process-live-p child))
                (should (= codepilot--spin-count 1))
                (let ((filter (process-filter child)) (pid (process-id child)))
                  (codepilot-clear)
                  (should-not (process-live-p child))
                  (codepilot-test--wait-for (lambda () (null (process-attributes pid))))
                  ;; Simulate already-queued output after the actual child died.
                  (funcall filter child (concat (codepilot-test--sse "late") "data: [DONE]\n\n"))
                  (dolist (peer peers)
                    (ignore-errors (process-send-string peer (codepilot-test--sse "late"))))
                  (accept-process-output nil 0.02)
                  (should-not codepilot-edit--alts)
                  (should-not codepilot--active-request)
                  (should (= codepilot--spin-count 0))
                  (should (= finished 0))
                  (should-not (assq 'warn logs))
                  (should-not (assq 'error logs))
                  (should-not messages)))))
        (codepilot--invalidate)
        (dolist (process (append peers (list child server)))
          (when (and process (process-live-p process)) (delete-process process)))))))

(ert-deftest codepilot-local-sse-fragmented-frames-preserve-text-and-completion ()
  (dolist (format '(prompt chat))
    (codepilot-test--with-state
      (codepilot-test--with-transport
        (let* ((codepilot-profile (plist-put (copy-sequence codepilot-test--insertion-profile) :format format))
               (finished 0)
               (codepilot-completion-finish-hook (list (lambda (_) (cl-incf finished))))
               (wire (concat ": keepalive\r\nevent: message\r\ndata:{\"choices\":\r\ndata: ["
                             (if (eq format 'chat) "{\"delta\":{\"content\":\"hello å\"}}"
                               "{\"text\":\"hello å\"}")
                             "]}\r\n\r\ndata: [DONE]\r\n\r\n")))
          (codepilot-complete)
          ;; Split field names, JSON, CRLFs, UTF-8 text and the terminal marker.
          (dolist (character (string-to-list wire))
            (codepilot-test--output child (string character)))
          (should (equal (codepilot-test--text) "hello å"))
          (should (= finished 1))
          (should-not codepilot--active-request)
          (should-not (assq 'warn logs)))))))

(ert-deftest codepilot-local-sse-invalid-or-unfinished-frames-fail ()
  (dolist (wire '("data: broken-json\n\ndata: [DONE]\n\n"
                  "data: [DONE]\n" "data: [DO"))
    (codepilot-test--with-state
      (codepilot-test--with-transport
        (let ((finished 0))
          (let ((codepilot-completion-finish-hook (list (lambda (_) (cl-incf finished)))))
            (codepilot-complete)
            (codepilot-test--output child (codepilot-test--sse "partial"))
            (codepilot-test--output child wire)
            (funcall (codepilot-test--process-sentinel child) child "finished\n")
            (should (= finished 0))
            (should-not codepilot--active-request)
            (should-not codepilot-edit--alts)
            (should (assq 'warn logs))))))))

(ert-deftest codepilot-local-sse-nested-output-and-exit-preserve-order ()
  (codepilot-test--with-state
    (codepilot-test--with-transport
      (let (seen failure (finished 0))
        (codepilot--request-edits
         'openai (codepilot--context-at-point)
         (lambda (suggestion &rest keywords)
           (cond
            ((plist-get keywords :error) (setq failure t))
            ((plist-get keywords :done) (cl-incf finished))
            (t
             (let ((text (codepilot-edit-new-text (car (codepilot-suggestion-edits suggestion)))))
               (push text seen)
               (when (equal text "first")
                 (codepilot-test--output child (concat (codepilot-test--sse "third") "data: [DONE]\n\n"))
                 (funcall (codepilot-test--process-sentinel child) child "finished\n")))))))
        (codepilot-test--output child (concat (codepilot-test--sse "first") (codepilot-test--sse "second")))
        (should (equal (nreverse seen) '("first" "firstsecond" "firstsecondthird")))
        (should (= finished 1))
        (should-not failure)
        (should-not (assq 'warn logs))))))

(ert-deftest codepilot-logging-levels-filter-by-minimum-severity ()
  (dolist (case '((nil) (debug debug info warn error) (info info warn error)
                  (warn warn error) (error error)))
    (with-temp-buffer
      (let ((codepilot-logging-buffer (buffer-name))
            (codepilot-logging-level (car case)))
        (dolist (level '(debug info warn error))
          (codepilot-log level "%s" level))
        (let (actual)
          (goto-char (point-min))
          (while (re-search-forward "\\[\\([A-Z]+\\) " nil t)
            (push (intern (downcase (match-string 1))) actual))
          (should (equal (nreverse actual) (cdr case))))))))

(provide 'codepilot-cancellation-test)
;;; codepilot-cancellation-test.el ends here
