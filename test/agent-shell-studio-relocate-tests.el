;;; agent-shell-studio-relocate-tests.el --- Session relocation tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Use the installed Agent Shell implementation for state, readiness, input,
;; shutdown, viewports and subscriptions.  No ACP service or store is used.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'map)
(require 'agent-shell)
(require 'agent-shell-studio-relocate)

(defvar agent-shell-studio-relocate-test--buffers)
(defvar agent-shell-studio-relocate-test--calls)
(defvar agent-shell-studio-relocate-test--constructor)
(defvar agent-shell-studio-state-restore-session-timeout)
(defvar agent-shell-studio-agent--label)
(defvar agent-shell-studio--shell-order)
(defvar agent-shell-studio--last-shell)
(defvar agent-shell-studio--fallback-context)
(defvar agent-shell-studio--selected-shell)
(defvar agent-shell-studio--navigation-child)
(defvar agent-shell-studio-card--selected-id)
(defvar agent-shell-studio-state-capture-workspaces-function)
(declare-function agent-shell-studio-replace-relocated-shell "agent-shell-studio" (old new))
(declare-function agent-shell-studio-state-capture "agent-shell-studio-state" ())

(defun agent-shell-studio-relocate-test--shell (directory &optional ready)
  "Make a private shell in DIRECTORY, optionally READY."
  (let ((buffer (generate-new-buffer " *studio relocate*")))
    (push buffer agent-shell-studio-relocate-test--buffers)
    (with-current-buffer buffer
      (setq major-mode 'agent-shell-mode default-directory directory)
      (setq-local kill-buffer-hook nil
                  kill-buffer-query-functions nil
                  shell-maker--config (agent-shell--make-shell-maker-config)
                  agent-shell--state
                  (agent-shell--make-state :agent-config '((:identifier . codex))
                                           :buffer buffer))
      (setf (map-elt agent-shell--state :client) 'test-client
            (map-elt agent-shell--state :supports-session-load) t
            (map-elt agent-shell--state :init-finished) ready
            (map-elt agent-shell--state :session) (list (cons :id "saved")))
      (insert "Original conversation\n")
      (setq-local comint-accum-marker (copy-marker (point-max)))
      (set-buffer-modified-p nil))
    buffer))

(cl-defun agent-shell-studio-relocate-test--start
    (&rest args &key config cwd session-id session-strategy new-session no-focus)
  "Start a fake client for CONFIG in CWD, recording ARGS.
SESSION-ID, SESSION-STRATEGY, NEW-SESSION and NO-FOCUS mirror upstream."
  (ignore config session-id session-strategy new-session no-focus)
  (push args agent-shell-studio-relocate-test--calls)
  (if agent-shell-studio-relocate-test--constructor
      (funcall agent-shell-studio-relocate-test--constructor cwd)
    (agent-shell-studio-relocate-test--shell cwd)))

(defmacro agent-shell-studio-relocate-test--with-session (&rest body)
  "Run BODY with private directories, a shell and deterministic timers."
  (declare (indent 0) (debug t))
  `(let* ((root (make-temp-file "studio-relocate-" t))
          (source (file-name-as-directory (expand-file-name "main" root)))
          (target (file-name-as-directory (expand-file-name "worktree" root)))
          (agent-shell-studio-relocate-test--buffers nil)
          (agent-shell-studio-relocate-test--calls nil)
          (agent-shell-studio-relocate-test--constructor nil)
          (agent-shell-studio-relocate--job nil)
          (agent-shell-studio-state-restore-session-timeout 60)
          shutdowns finished
          (agent-shell-studio-relocate-finished-hook
           (list (lambda (a b) (push (list a b) finished))))
          (old (agent-shell-studio-relocate-test--shell source t)))
     (unwind-protect
         (progn
           (make-directory source)
           (make-directory target)
           (with-current-buffer old (setq-local agent-shell-studio-agent--label "Saved label"))
           (cl-letf (((symbol-function 'agent-shell--start)
                      #'agent-shell-studio-relocate-test--start)
                     ((symbol-function 'acp-shutdown)
                      (lambda (&rest _) (push (current-buffer) shutdowns)))
                     ((symbol-function 'agent-shell-studio--ensure-enabled) #'ignore)
                     ((symbol-function 'run-at-time)
                      (lambda (_time _repeat fn &rest args)
                        (let ((timer (timer-create)))
                          (timer-set-function timer fn args)
                          timer))))
             (save-window-excursion (with-current-buffer old ,@body))))
       (when agent-shell-studio-relocate--job
         (agent-shell-studio-relocate-unload-function))
       (dolist (buf agent-shell-studio-relocate-test--buffers)
         (when (buffer-live-p buf)
           (with-current-buffer buf (set-buffer-modified-p nil))
           (kill-buffer buf)))
       (delete-directory root t))))

(defmacro agent-shell-studio-relocate-test--supported (&rest body)
  "Run BODY on a dependency with the real initialisation predicate."
  (declare (indent 0) (debug t))
  `(progn
     (skip-unless (fboundp 'agent-shell-initialized-p))
     (agent-shell-studio-relocate-test--with-session ,@body)))

(defun agent-shell-studio-relocate-test--tick (&optional timer)
  "Deliver TIMER, or the active relocation's outstanding timer."
  (let ((timer (or timer (plist-get agent-shell-studio-relocate--job :timer))))
    (should (timerp timer))
    (apply (timer--function timer) (timer--args timer))))

(defun agent-shell-studio-relocate-test--ready (buffer &optional id)
  "Make BUFFER ready with session ID or the original session."
  (with-current-buffer buffer
    (setf (map-elt agent-shell--state :init-finished) t
          (map-elt agent-shell--state :session) (list (cons :id (or id "saved"))))))

(defun agent-shell-studio-relocate-test--listener (buffer)
  "Return the relocation event listener registered on BUFFER."
  (map-elt (car (map-elt (buffer-local-value 'agent-shell--state buffer)
                         :event-subscriptions))
           :on-event))

(defun agent-shell-studio-relocate-test--viewport (shell)
  "Make a private viewport for SHELL using upstream's naming scheme."
  (let ((buffer (generate-new-buffer
                 (concat (buffer-name shell) agent-shell-viewport--suffix))))
    (push buffer agent-shell-studio-relocate-test--buffers)
    buffer))

(ert-deftest agent-shell-studio-relocate/installed-constructor-capability ()
  (if (fboundp 'agent-shell-initialized-p)
      (should (agent-shell-studio-relocate--check-capabilities))
    (cl-letf (((symbol-function 'agent-shell--current-shell)
               (lambda () (ert-fail "Unsupported relocation reached shell selection"))))
      (should-error (agent-shell-studio-relocate temporary-file-directory) :type 'user-error))))

(ert-deftest agent-shell-studio-relocate/installed-constructor-respects-cwd-and-resume-id ()
  (let ((constructor (symbol-function 'agent-shell--start)))
    (agent-shell-studio-relocate-test--supported
      (let ((user-emacs-directory (file-name-as-directory root))
            (agent-shell-mode-hook nil)
            (agent-shell-show-welcome-message nil)
            (kill-emacs-query-functions nil))
        (setf (map-elt agent-shell--state :agent-config)
              (agent-shell-make-agent-config
               :identifier 'fixture :mode-line-name "Fixture" :buffer-name "Fixture"
               :shell-prompt "Fixture> " :shell-prompt-regexp "Fixture> "
               :client-maker (lambda (_) '((:command . "true")))))
        (cl-letf (((symbol-function 'agent-shell--start) constructor)
                  ;; Let upstream build the actual shell but never start ACP.
                  ((symbol-function 'agent-shell--handle) #'ignore))
          (agent-shell-studio-relocate target)
          (agent-shell-studio-relocate-test--tick)
          (let ((new (plist-get agent-shell-studio-relocate--job :new)))
            (should (buffer-live-p new))
            (push new agent-shell-studio-relocate-test--buffers)
            (should (equal target (buffer-local-value 'default-directory new)))
            (should (equal "saved" (map-elt (buffer-local-value 'agent-shell--state new)
                                           :resume-session-id)))
            (agent-shell-studio-relocate-test--ready new)
            (agent-shell-studio-relocate-test--tick)
            (should-not (buffer-live-p old))
            (should (equal finished (list (list old new))))))))))

(ert-deftest agent-shell-studio-relocate/rejects-missing-capabilities-before-mutation ()
  (agent-shell-studio-relocate-test--with-session
    (dolist (missing '(readiness cwd))
      (let ((start (symbol-function 'agent-shell--start))
            (ready (symbol-function 'agent-shell-initialized-p)))
        (cl-letf (((symbol-function 'agent-shell-initialized-p)
                   (and (not (eq missing 'readiness)) ready))
                  ((symbol-function 'agent-shell--start)
                   (if (eq missing 'cwd) (lambda (&rest _) (ert-fail "Constructor called")) start))
                  ((symbol-function 'agent-shell--current-shell)
                   (lambda () (ert-fail "Shell selection before capability check")))
                  ((symbol-function 'read-directory-name)
                   (lambda (&rest _) (ert-fail "Directory prompt before capability check"))))
          (let ((err (should-error (agent-shell-studio-relocate target) :type 'user-error)))
            (should (string-match-p "Agent Shell" (error-message-string err))))
          (should-error (call-interactively #'agent-shell-studio-relocate) :type 'user-error))))
    (should-not shutdowns)
    (should-not agent-shell-studio-relocate--job)
    (should-not (buffer-local-value 'buffer-read-only old))
    (should (eq (map-elt (buffer-local-value 'agent-shell--state old) :client) 'test-client))))

(ert-deftest agent-shell-studio-relocate/resumes-before-replacing-original ()
  (agent-shell-studio-relocate-test--supported
    (agent-shell-studio-relocate target)
    (should (equal shutdowns (list old)))
    (should (buffer-local-value 'buffer-read-only old))
    (should-not agent-shell-studio-relocate-test--calls)
    (agent-shell-studio-relocate-test--tick)
    (let ((new (plist-get agent-shell-studio-relocate--job :new))
          (args (car agent-shell-studio-relocate-test--calls)))
      (should (equal (plist-get args :cwd) target))
      (should (equal (plist-get args :session-id) "saved"))
      (should (equal (plist-get args :config) '((:identifier . codex))))
      (should (plist-get args :new-session))
      (should (plist-get args :no-focus))
      (should (eq (plist-get args :session-strategy) 'new))
      (agent-shell-studio-relocate-test--tick)
      (should (buffer-live-p old))
      (should-not finished)
      (agent-shell-studio-relocate-test--ready new)
      (agent-shell-studio-relocate-test--tick)
      (should-not agent-shell-studio-relocate--job)
      (should-not (buffer-live-p old))
      (should (equal (buffer-local-value 'agent-shell-studio-agent--label new) "Saved label"))
      (should (equal finished (list (list old new))))
      (should-not (agent-shell-studio-relocate-test--listener new)))))

(ert-deftest agent-shell-studio-relocate/reconnects-original-after-failed-relocation ()
  (dolist (failure '(error mismatch timeout killed constructor cancelled wrong-cwd borrowed))
    (agent-shell-studio-relocate-test--supported
      (agent-shell-studio-relocate target)
      (let ((job agent-shell-studio-relocate--job)
            (agent-shell-studio-relocate-test--constructor
             (pcase failure
               ('constructor (lambda (_) (error "Constructor failed")))
               ('borrowed (lambda (_) old)))))
        (agent-shell-studio-relocate-test--tick)
        (unless (memq failure '(constructor borrowed))
          (let ((new (plist-get job :new)))
            (pcase failure
              ('error (funcall (agent-shell-studio-relocate-test--listener new)
                               '((:event . error) (:data . ((:message . "Resume failed"))))))
              ('cancelled (funcall (agent-shell-studio-relocate-test--listener new)
                                   '((:event . session-selection-cancelled))))
              ('mismatch (agent-shell-studio-relocate-test--ready new "fresh-fallback"))
              ('wrong-cwd (with-current-buffer new (setq default-directory source))
                          (agent-shell-studio-relocate-test--ready new))
              ('timeout (setf (plist-get job :started) (- (float-time) 61)))
              ('killed (kill-buffer new)))
            (agent-shell-studio-relocate-test--tick)
            (should-not (buffer-live-p new))))
        (should (eq (plist-get job :phase) 'recover))
        (should (buffer-live-p old))
        (should-not finished)
        (setq agent-shell-studio-relocate-test--constructor nil)
        (agent-shell-studio-relocate-test--tick)
        (let ((recovered (plist-get job :new))
              (args (car agent-shell-studio-relocate-test--calls)))
          (should (equal (plist-get args :cwd) source))
          (should (equal (plist-get args :session-id) "saved"))
          (agent-shell-studio-relocate-test--ready recovered)
          (agent-shell-studio-relocate-test--tick)
          (should-not agent-shell-studio-relocate--job)
          (should-not (buffer-live-p old))
          (should (equal (buffer-local-value 'default-directory recovered) source))
          (should (equal finished (list (list old recovered)))))))))

(ert-deftest agent-shell-studio-relocate/retains-transcript-if-recovery-also-fails ()
  (agent-shell-studio-relocate-test--supported
    (let ((text (buffer-string))
          (agent-shell-studio-relocate-test--constructor (lambda (_) (error "No connection"))))
      (agent-shell-studio-relocate target)
      (agent-shell-studio-relocate-test--tick)
      (agent-shell-studio-relocate-test--tick)
      (should-not agent-shell-studio-relocate--job)
      (should (buffer-live-p old))
      (should-not (buffer-local-value 'buffer-read-only old))
      (should (equal text (with-current-buffer old (buffer-string))))
      (should-not finished))))

(ert-deftest agent-shell-studio-relocate/cancel-and-stale-callbacks ()
  (agent-shell-studio-relocate-test--supported
    (agent-shell-studio-relocate target)
    (should-error (agent-shell-studio-relocate target) :type 'user-error)
    (agent-shell-studio-relocate-test--tick)
    (let* ((job agent-shell-studio-relocate--job)
           (candidate (plist-get job :new))
           (stale-timer (plist-get job :timer))
           (stale-listener (agent-shell-studio-relocate-test--listener candidate)))
      (agent-shell-studio-relocate-cancel)
      (should-not (buffer-live-p candidate))
      (agent-shell-studio-relocate-test--tick stale-timer)
      (should (= (length agent-shell-studio-relocate-test--calls) 1))
      (agent-shell-studio-relocate-test--tick)
      (let ((recovered (plist-get job :new)))
        (funcall stale-listener '((:event . error)))
        (agent-shell-studio-relocate-test--ready recovered)
        (agent-shell-studio-relocate-test--tick)
        (agent-shell-studio-relocate-test--tick stale-timer)
        (funcall stale-listener '((:event . clean-up)))
        (should (buffer-live-p recovered))
        (should (equal finished (list (list old recovered))))
        (should-not agent-shell-studio-relocate--job)))))

(ert-deftest agent-shell-studio-relocate/cancel-during-recovery-retains-transcript ()
  (agent-shell-studio-relocate-test--supported
    (agent-shell-studio-relocate target)
    (agent-shell-studio-relocate-cancel)
    (agent-shell-studio-relocate-test--tick)
    (let ((recovery (plist-get agent-shell-studio-relocate--job :new)))
      (agent-shell-studio-relocate-cancel)
      (should-not (buffer-live-p recovery)))
    (should-not agent-shell-studio-relocate--job)
    (should-not (buffer-local-value 'buffer-read-only old))
    (should (equal (with-current-buffer old (buffer-string)) "Original conversation\n"))
    (should-not finished)))

(ert-deftest agent-shell-studio-relocate/active-through-pending-move-and-recovery ()
  (agent-shell-studio-relocate-test--supported
    (should-not (agent-shell-studio-relocate--active-p))
    (agent-shell-studio-relocate target)
    (should (agent-shell-studio-relocate--active-p))
    (agent-shell-studio-relocate-test--tick)
    (let ((new (plist-get agent-shell-studio-relocate--job :new)))
      (should (agent-shell-studio-relocate--active-p))
      (agent-shell-studio-relocate-test--ready new "wrong-session"))
    (agent-shell-studio-relocate-test--tick)
    (should (agent-shell-studio-relocate--active-p))
    (agent-shell-studio-relocate-test--tick)
    (let ((recovered (plist-get agent-shell-studio-relocate--job :new)))
      (should (agent-shell-studio-relocate--active-p))
      (agent-shell-studio-relocate-test--ready recovered)
      (agent-shell-studio-relocate-test--tick)
      (should (equal finished (list (list old recovered)))))
    (should-not (agent-shell-studio-relocate--active-p))))

(ert-deftest agent-shell-studio-relocate/repurposed-candidate-is-not-killed ()
  (agent-shell-studio-relocate-test--supported
    (agent-shell-studio-relocate target)
    (agent-shell-studio-relocate-test--tick)
    (let* ((job agent-shell-studio-relocate--job) (new (plist-get job :new)))
      (with-current-buffer new (fundamental-mode))
      (agent-shell-studio-relocate-test--tick)
      (should (buffer-live-p new))
      (should (eq (plist-get job :phase) 'recover))
      (agent-shell-studio-relocate-test--tick)
      (let ((recovery (plist-get job :new)))
        (agent-shell-studio-relocate-test--ready recovery)
        (agent-shell-studio-relocate-test--tick)
        (should (equal finished (list (list old recovery))))
        (should (buffer-live-p new))))))

(ert-deftest agent-shell-studio-relocate/refuses-in-flight-prompt-despite-ready-status ()
  (agent-shell-studio-relocate-test--supported
    (let ((background '((:method . "session/list"))))
      (setq-local shell-maker--busy nil)
      (setf (map-elt agent-shell--state :active-requests)
            (list background
                  (acp-make-session-prompt-request
                   :session-id "saved" :prompt [((type . "text") (text . "Still running"))])))
      (should (eq (agent-shell-status :shell-buffer old) 'ready))
      (should-error (agent-shell-studio-relocate target) :type 'user-error)
      (should-not shutdowns)
      (should-not buffer-read-only)
      (should-not agent-shell-studio-relocate--job)
      (setf (map-elt agent-shell--state :active-requests) (list background))
      (agent-shell-studio-relocate target)
      (should (equal shutdowns (list old))))))

(ert-deftest agent-shell-studio-relocate/validates-before-disconnecting ()
  (dolist (invalid '(draft queue busy initializing unsupported session-id config
                           temporary cleanup-hook registered missing same remote))
    (agent-shell-studio-relocate-test--supported
      (pcase invalid
        ('draft (insert "Unsent"))
        ('queue (setf (map-elt agent-shell--state :pending-prompts) '("Queued")))
        ('busy (setq-local shell-maker--busy t))
        ('initializing (setf (map-elt agent-shell--state :init-finished) nil))
        ('unsupported (setf (map-elt agent-shell--state :supports-session-load) nil))
        ('session-id (setf (map-elt agent-shell--state :session) '((:id . ""))))
        ('config (setf (map-elt agent-shell--state :agent-config) nil))
        ('temporary (setq-local agent-shell--pending-directory-cleanup source))
        ('cleanup-hook
         (setq-local kill-buffer-hook '(agent-shell--cleanup-default-directory))))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-studio--temporary-shell-p)
                     (lambda (buf) (and (eq invalid 'registered) (eq buf old)))))
            (should-error (agent-shell-studio-relocate
                           (pcase invalid
                             ('same source) ('missing (expand-file-name "missing" root))
                             ('remote "/ssh:studio.invalid:~/topic/") (_ target)))
                          :type 'user-error))
        (when (eq invalid 'cleanup-hook) (setq-local kill-buffer-hook nil)))
      (should-not shutdowns)
      (should-not agent-shell-studio-relocate--job)
      (should-not (buffer-local-value 'buffer-read-only old)))))

(ert-deftest agent-shell-studio-relocate/protects-visible-and-hidden-compose-drafts ()
  (dolist (hidden '(nil t))
    (agent-shell-studio-relocate-test--supported
      (let ((viewport (agent-shell-studio-relocate-test--viewport old)))
        (with-current-buffer viewport
          (if hidden
              (setq-local agent-shell-viewport--compose-snapshot '((:content . "Hidden draft")))
            (setq major-mode 'agent-shell-viewport-edit-mode)
            (insert "Unsent compose draft")))
        (should-error (agent-shell-studio-relocate target) :type 'user-error)
        (should-not shutdowns)
        (should-not (buffer-local-value 'buffer-read-only viewport))))))

(ert-deftest agent-shell-studio-relocate/from-editor-prefers-the-active-layout-shell ()
  (agent-shell-studio-relocate-test--supported
    (let ((window (split-window)))
      (set-window-buffer window old)
      (set-window-parameter window 'agent-shell-studio-layout-role :agent-shell)
      (with-temp-buffer
        (cl-letf (((symbol-function 'agent-shell-shell-buffer)
                   (lambda (&rest _) (ert-fail "Layout shell was ignored"))))
          (agent-shell-studio-relocate target)))
      (should (equal shutdowns (list old))))))

(ert-deftest agent-shell-studio-relocate/preserves-viewport-and-window-focus ()
  (agent-shell-studio-relocate-test--supported
    (let ((viewport (agent-shell-studio-relocate-test--viewport old))
          (window (selected-window)))
      (with-current-buffer viewport
        (insert "Reading position")
        (goto-char 4)
        (setq buffer-read-only t))
      (set-window-buffer window old)
      (set-window-dedicated-p window t)
      (agent-shell-studio-relocate target)
      (agent-shell-studio-relocate-test--tick)
      (let ((new (plist-get agent-shell-studio-relocate--job :new)))
        (should (eq (window-buffer window) old))
        (agent-shell-studio-relocate-test--ready new)
        (agent-shell-studio-relocate-test--tick)
        (should (eq (selected-window) window))
        (should (eq (window-buffer window) new))
        (should (window-dedicated-p window))
        (should (eq (agent-shell-viewport--buffer :shell-buffer new :existing-only t) viewport))
        (with-current-buffer viewport
          (should (equal default-directory target))
          (should (= (point) 4))
          (should buffer-read-only))))))

(ert-deftest agent-shell-studio-relocate/display-failure-restores-original-viewport ()
  (agent-shell-studio-relocate-test--supported
    (let ((viewport (agent-shell-studio-relocate-test--viewport old))
          (win (selected-window)))
      (set-window-buffer win old)
      (with-current-buffer viewport (setq default-directory source))
      (agent-shell-studio-relocate target)
      (agent-shell-studio-relocate-test--tick)
      (agent-shell-studio-relocate-test--ready (plist-get agent-shell-studio-relocate--job :new))
      (cl-letf (((symbol-function 'agent-shell-studio-relocate--set-window-buffer)
                 (lambda (_win _buf) (error "Window cannot display the replacement"))))
        (agent-shell-studio-relocate-test--tick))
      (should (eq (plist-get agent-shell-studio-relocate--job :phase) 'recover))
      (should (eq old (window-buffer win)))
      (should (eq (agent-shell-viewport--buffer :shell-buffer old :existing-only t) viewport))
      (should (equal (buffer-local-value 'default-directory viewport) source))
      (agent-shell-studio-relocate-test--tick)
      (let ((recovered (plist-get agent-shell-studio-relocate--job :new)))
        (agent-shell-studio-relocate-test--ready recovered)
        (agent-shell-studio-relocate-test--tick)
        (should (eq (agent-shell-viewport--buffer :shell-buffer recovered :existing-only t)
                    viewport))))))

(ert-deftest agent-shell-studio-relocate/disable-during-shutdown-leaves-no-work ()
  (agent-shell-studio-relocate-test--supported
    (let ((run (symbol-function 'run-at-time)) timers)
      (cl-letf (((symbol-function 'acp-shutdown)
                 (lambda (&rest _) (agent-shell-studio-relocate-cancel-all)))
                ((symbol-function 'run-at-time)
                 (lambda (&rest args) (push args timers) (apply run args))))
        (agent-shell-studio-relocate target))
      (should-not timers)
      (should-not agent-shell-studio-relocate--job)
      (should-not (buffer-local-value 'buffer-read-only old))
      (should-not finished))))

(ert-deftest agent-shell-studio-relocate/unload-cleans-only-owned-work ()
  (agent-shell-studio-relocate-test--supported
    (agent-shell-studio-relocate target)
    (agent-shell-studio-relocate-test--tick)
    (let ((new (plist-get agent-shell-studio-relocate--job :new))
          (timer (plist-get agent-shell-studio-relocate--job :timer)))
      (agent-shell-studio-relocate-unload-function)
      (should-not agent-shell-studio-relocate--job)
      (should-not (buffer-live-p new))
      (should (buffer-live-p old))
      (should-not (buffer-local-value 'buffer-read-only old))
      (agent-shell-studio-relocate-test--tick timer)
      (should (= (length agent-shell-studio-relocate-test--calls) 1)))))

(ert-deftest agent-shell-studio-relocate/disable-detaches-without-killing-or-reconnecting ()
  (agent-shell-studio-relocate-test--supported
    (let ((viewport (agent-shell-studio-relocate-test--viewport old)))
      (agent-shell-studio-relocate target)
      (agent-shell-studio-relocate-test--tick)
      (let* ((job agent-shell-studio-relocate--job)
             (new (plist-get job :new))
             (timer (plist-get job :timer))
             (listener (agent-shell-studio-relocate-test--listener new)))
        (should listener)
        (agent-shell-studio-relocate-cancel-all)
        (agent-shell-studio-relocate-cancel-all)
        (should-not agent-shell-studio-relocate--job)
        (should-not (agent-shell-studio-relocate-test--listener new))
        (should-not (buffer-local-value 'buffer-read-only viewport))
        (should-not (buffer-local-value 'buffer-read-only old))
        (agent-shell-studio-relocate-test--tick timer)
        (funcall listener '((:event . error)))
        (should (eq (map-elt (buffer-local-value 'agent-shell--state new) :client) 'test-client))
        (should (buffer-live-p old))
        (should-not finished)
        (should (= (length agent-shell-studio-relocate-test--calls) 1))))))

(ert-deftest agent-shell-studio-relocate/manager-replaces-order-selection-and-saved-directory ()
  (require 'agent-shell-studio)
  (agent-shell-studio-relocate-test--with-session
    (let* ((new (agent-shell-studio-relocate-test--shell target t))
           (manager (generate-new-buffer " *relocate sidebar*"))
           (agent-shell-studio--shell-order (make-hash-table :test #'eq))
           (agent-shell-studio--last-shell (make-hash-table :test #'equal))
           (agent-shell-studio--fallback-context (list :workspace-id "old" :agent-buffer old))
           (agent-shell-studio-state-capture-workspaces-function
            (lambda ()
              (list (list :id "family" :directory source :layout :default
                          :agent-buffers (list new) :selected-agent new
                          :magit-buffers nil :terminal-directories nil)))))
      (push manager agent-shell-studio-relocate-test--buffers)
      (cl-letf (((symbol-function 'agent-shell-studio--buffer) (lambda () manager))
                ((symbol-function 'agent-shell-studio--workspace-id-for-shell) (lambda (_) "family"))
                ((symbol-function 'agent-shell-studio--selection-dir)
                 (lambda (_id buf) (buffer-local-value 'default-directory buf)))
                ((symbol-function 'agent-shell-studio--resync) #'ignore)
                ((symbol-function 'agent-shell-studio--select)
                 (lambda (id shell &optional skip-layout)
                   (should (equal id "family")) (should (eq shell new)) (should skip-layout))))
        (puthash old 7 agent-shell-studio--shell-order)
        (puthash "old" old agent-shell-studio--last-shell)
        (with-current-buffer manager
          (setq-local agent-shell-studio--selected-shell old
                      agent-shell-studio-card--selected-id "old"
                      agent-shell-studio--navigation-child old))
        (kill-buffer old)
        (agent-shell-studio-replace-relocated-shell old new)
        (should (= (gethash new agent-shell-studio--shell-order) 7))
        (should-not (gethash old agent-shell-studio--shell-order))
        (should-not (gethash "old" agent-shell-studio--last-shell))
        (should (eq (gethash "family" agent-shell-studio--last-shell) new))
        (should (equal (plist-get agent-shell-studio--fallback-context :directory) target))
        (with-current-buffer manager
          (should (eq agent-shell-studio--selected-shell new))
          (should (eq agent-shell-studio--navigation-child new))
          (should (equal agent-shell-studio-card--selected-id "family")))
        (let* ((slot (agent-shell-studio-state-capture))
               (entry (car (plist-get slot :agents)))
               (workspace (car (plist-get slot :workspaces))))
          (should (equal (plist-get workspace :selected-agent-key) (plist-get entry :key)))
          (should (equal (expand-file-name (plist-get entry :directory)) target))
          (should (equal (plist-get entry :session-id) "saved")))))))

(provide 'agent-shell-studio-relocate-tests)
;;; agent-shell-studio-relocate-tests.el ends here
