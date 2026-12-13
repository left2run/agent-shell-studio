;;; agent-shell-studio-relocate.el --- Resume a session in another directory -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Disconnect an idle Agent Shell, keeping its transcript and viewport
;; until a separate shell has a live worker initialised with the same ID.
;; Recover once after a failed start.  Never resume over a surviving writer
;; or discard drafts to finish the move or its recovery.
;; The sidebar subscribes to the finished hook; this library installs none.

;;; Code:

(require 'agent-shell-studio-compat)
(require 'cl-lib)
(require 'map)
(require 'subr-x)

(declare-function agent-shell-initialized-p "ext:agent-shell" (&rest args))
(declare-function agent-shell-studio--temporary-shell-p "agent-shell-studio-model" (buffer))
(declare-function agent-shell-studio-shell-workspace-ids "agent-shell-studio-model" (buf))
(autoload 'agent-shell-studio-agent--prompt-request-active-p "agent-shell-studio-agent")
(autoload 'agent-shell-studio-state--agent-shell-command-buffer "agent-shell-studio-layout")
(autoload 'agent-shell-studio-state--usable-display-p "agent-shell-studio-state")
(autoload 'agent-shell-studio-state--check-resume-writer "agent-shell-studio-state")
(autoload 'agent-shell-studio--ensure-enabled "agent-shell-studio")
(autoload 'agent-shell-studio--capture-relocated-shell "agent-shell-studio")
(defvar agent-shell-studio-state--restore-job)
(defvar agent-shell-studio-state-restore-session-timeout)
(defvar agent-shell-studio-agent--label)

(defvar agent-shell-studio-relocate--handoff nil
  "Manager state captured before killing the source, bound for finished hooks.")

(define-error 'agent-shell-studio-relocate--draft "Unsent input" 'user-error)

(defvar agent-shell-studio-relocate--job nil
  "Current relocation, or nil if there is none.")

(defvar agent-shell-studio-relocate-finished-hook nil
  "Functions called with the old and replacement buffers after a move.
The old buffer has been killed.  The replacement is fully initialised
with the same session ID.  A successful recovery also runs this hook.")

(defun agent-shell-studio-relocate--active-p ()
  "Return non-nil while a relocation or its recovery is pending."
  (not (null agent-shell-studio-relocate--job)))

(defun agent-shell-studio-relocate--check-available ()
  "Refuse to claim a session while a restore or another move owns it."
  (when (bound-and-true-p agent-shell-studio-state--restore-job)
    (user-error "Cannot relocate while a slot restore is in progress"))
  (when (agent-shell-studio-relocate--active-p)
    (user-error "Another relocation is in progress")))

(defun agent-shell-studio-relocate--source ()
  "Return the current shell or viewport's shell, then the active layout shell."
  (or (agent-shell-studio-compat--current-shell)
      (agent-shell-studio-state--agent-shell-command-buffer)))

(defun agent-shell-studio-relocate--local-directory (directory)
  "Expand DIRECTORY or signal if it is not an existing local directory."
  (unless (and (stringp directory) (not (string-empty-p directory))
               (not (file-remote-p directory)))
    (user-error "Choose an existing local directory"))
  (let ((dir (file-name-as-directory (expand-file-name directory))))
    (unless (and (not (file-remote-p dir)) (file-directory-p dir))
      (user-error "Not an existing local directory: %s" dir))
    dir))

(defun agent-shell-studio-relocate--check-input (shell viewport)
  "Refuse relocation if SHELL or VIEWPORT has unsent input."
  (with-current-buffer shell
    (save-restriction
      (widen)
      (when (agent-shell-studio-compat--shell-draft-p)
        (signal 'agent-shell-studio-relocate--draft '("Send or clear shell drafts and queued prompts before relocating")))))
  (when (buffer-live-p viewport)
    (with-current-buffer viewport
      (save-restriction
        (widen)
        (when (agent-shell-studio-compat--compose-draft-p)
          (signal 'agent-shell-studio-relocate--draft '("Send or clear the compose draft before relocating")))))))

(defun agent-shell-studio-relocate--live-shell-p (buffer)
  "Return non-nil if BUFFER still exists as an Agent Shell."
  (and (buffer-live-p buffer) (with-current-buffer buffer (derived-mode-p 'agent-shell-mode))))

(defun agent-shell-studio-relocate--kill (buffer)
  "Kill an owned shell BUFFER without an interactive query."
  (when (agent-shell-studio-relocate--live-shell-p buffer)
    (with-current-buffer buffer
      (let ((kill-buffer-query-functions nil))
        (set-buffer-modified-p nil)
        (kill-buffer buffer)))))

(defun agent-shell-studio-relocate--kill-checked (shell verify)
  "Close SHELL only if VERIFY still succeeds after cleanup subscribers run.
A subscriber may create a compose viewport during cleanup.  Check before
that specific buffer can be killed, even if it did not exist on entry."
  (let ((check-viewport
         (lambda ()
           (when (and (buffer-live-p shell) (not (eq shell (current-buffer)))
                      (eq (current-buffer) (agent-shell-studio-compat--viewport shell)))
             (funcall verify)))))
    (with-current-buffer shell
      (add-hook 'kill-buffer-hook verify 100 t))
    (unwind-protect
        (progn
          (add-hook 'kill-buffer-hook check-viewport 100)
          (agent-shell-studio-relocate--kill shell))
      (remove-hook 'kill-buffer-hook check-viewport)
      (when (buffer-live-p shell)
        (with-current-buffer shell (remove-hook 'kill-buffer-hook verify t))))))

(defun agent-shell-studio-relocate--worker (buffer)
  "Return BUFFER's ACP process, independently of the comint display helper."
  (when (buffer-live-p buffer)
    (let ((worker (map-nested-elt (agent-shell-studio-compat--state buffer) '(:client :process))))
      (and (processp worker) worker))))

(defun agent-shell-studio-relocate--live-worker (buffer)
  "Return BUFFER's ACP process if it is still alive."
  (when-let* ((worker (agent-shell-studio-relocate--worker buffer)))
    (and (process-live-p worker) worker)))

(defun agent-shell-studio-relocate--remember-worker (job &optional exiting)
  "Remember JOB's actual candidate worker and the session it is opening.
Publish a process claim if EXITING or if upstream has already detached it.
An attached candidate retained for its draft is an ordinary live shell;
it must not inherit the relocation's originally requested ID."
  (let* ((buffer (plist-get job :new))
         (attached (agent-shell-studio-relocate--live-worker buffer))
         (worker (or attached (plist-get job :worker))))
    (when attached
      (let* ((state (agent-shell-studio-compat--state buffer))
             (sid (agent-shell-studio-compat--writer-session-id state)))
        (setf (plist-get job :worker) attached
              (plist-get job :worker-claim)
              (and sid (cons (agent-shell-studio-compat--provider-key (map-elt state :agent-config)) sid)))))
    (when (and worker (process-live-p worker) (or exiting (not attached))
               (plist-get job :worker-claim)
               (not (process-get worker 'agent-shell-studio-session-claim)))
      (process-put worker 'agent-shell-studio-session-claim (plist-get job :worker-claim)))))

(defun agent-shell-studio-relocate--own (job buffer)
  "Remember BUFFER as JOB's own allocation, including early constructor errors."
  (setf (plist-get job :new) buffer)
  (when-let* ((display (get-buffer-process buffer)))
    (setf (plist-get job :display) display))
  (when (and (eq job agent-shell-studio-relocate--job) (not (plist-get job :watch)))
    (let ((watch (apply-partially #'agent-shell-studio-relocate--remember-worker job t)))
      (setf (plist-get job :watch) watch)
      (with-current-buffer buffer
        (add-hook 'kill-buffer-hook watch -100 t)
        (add-hook 'change-major-mode-hook watch -100 t)))))

(defun agent-shell-studio-relocate--timeout-p (since)
  "Return non-nil if the bounded wait starting at SINCE expired."
  (>= (- (float-time) since)
      (or (bound-and-true-p agent-shell-studio-state-restore-session-timeout) 60)))

(defun agent-shell-studio-relocate--detach (job)
  "Invalidate JOB's timer and remove its listener from the originating shell."
  (let ((timer (plist-get job :timer))
        (buffer (plist-get job :new))
        (watch (plist-get job :watch))
        (token (plist-get job :subscription)))
    (agent-shell-studio-relocate--remember-worker job)
    (setf (plist-get job :timer) nil (plist-get job :subscription) nil (plist-get job :watch) nil)
    (when timer (cancel-timer timer))
    (when (and watch (buffer-live-p buffer))
      (with-current-buffer buffer
        (remove-hook 'kill-buffer-hook watch t)
        (remove-hook 'change-major-mode-hook watch t)))
    (when (and token (agent-shell-studio-relocate--live-shell-p buffer)
               (agent-shell-studio-compat--state buffer))
      (with-current-buffer buffer
        (agent-shell-unsubscribe :subscription token)))))

(defun agent-shell-studio-relocate--unlock (job)
  "Restore the read-only flags saved in JOB."
  (dolist (entry (plist-get job :read-only))
    (when (buffer-live-p (car entry))
      (with-current-buffer (car entry) (setq buffer-read-only (cdr entry))))))

(defun agent-shell-studio-relocate--schedule (job &optional delay)
  "Poll JOB after DELAY seconds, ignoring callbacks cancelled in the meantime."
  (let (timer)
    (setq timer (run-at-time
                 (or delay 0.1) nil
                 (lambda ()
                   (when (and (eq job agent-shell-studio-relocate--job)
                              (eq timer (plist-get job :timer)))
                     (setf (plist-get job :timer) nil)
                     (agent-shell-studio-relocate--step job)))))
    (setf (plist-get job :timer) timer)))

(defun agent-shell-studio-relocate--event (job buffer event)
  "Record a startup failure from BUFFER's EVENT if JOB still owns it."
  (when (and (eq job agent-shell-studio-relocate--job) (eq buffer (plist-get job :new)))
    (agent-shell-studio-relocate--remember-worker job)
    (pcase (map-elt event :event)
      ('error
       (setf (plist-get job :error)
             (or (map-nested-elt event '(:data :message)) "Agent startup failed")))
      ((or 'clean-up 'session-selection-cancelled)
       (setf (plist-get job :error) "Agent startup cancelled")))))

(defun agent-shell-studio-relocate--lost-display-p (job)
  "Whether JOB's candidate had a display but no longer has a live one."
  (let ((buffer (plist-get job :new)))
    (and (plist-get job :display) (buffer-live-p buffer)
         (not (process-live-p (get-buffer-process buffer))))))

(defun agent-shell-studio-relocate--discard (job &optional detached)
  "Dispose of JOB's candidate and retain its worker handle before shutdown.
Keep a disconnected transcript intact, but stop its worker to allow recovery.
For a usable display, user input vetoes both shutdown and recovery.
DETACHED permits cleanup after unloading, but not after mere disable."
  (let* ((new (plist-get job :new))
         (worker (or (agent-shell-studio-relocate--worker new) (plist-get job :worker))))
    (when (and worker (process-live-p worker))
      (setf (plist-get job :stopping) worker (plist-get job :stop-started) (float-time)))
    (when (and (agent-shell-studio-relocate--live-shell-p new)
               (or detached (eq job agent-shell-studio-relocate--job)))
      (cl-flet ((check () (agent-shell-studio-relocate--check-input
                           new (agent-shell-studio-compat--viewport new))))
        (unless (agent-shell-studio-relocate--lost-display-p job) (check))
        (when (map-elt (agent-shell-studio-compat--state new) :client)
          (agent-shell-studio-relocate--remember-worker job t)
          (with-current-buffer new (agent-shell-studio-compat--shutdown)))
        ;; Without the comint mark, a process-exit notice cannot reliably
        ;; be distinguished from a draft.  Do not erase either.
        (if (agent-shell-studio-relocate--lost-display-p job)
            (message "Keeping disconnected transcript %s for inspection" (buffer-name new))
          (check)
          (when (and (or detached (eq job agent-shell-studio-relocate--job))
                     (not (agent-shell-studio-relocate--kill-checked new #'check)))
            (error "Replacement shell could not be closed")))))
    (setf (plist-get job :new) nil (plist-get job :display) nil
          (plist-get job :worker) nil (plist-get job :worker-claim) nil)))

(defun agent-shell-studio-relocate--failed (job reason &optional stop)
  "Dispose of JOB's failed candidate and recover once, reporting REASON.
If STOP, retain the source without attempting a recovery."
  (when (eq job agent-shell-studio-relocate--job)
    (agent-shell-studio-relocate--detach job)
    (condition-case err
        (agent-shell-studio-relocate--discard job)
      ((error quit) (setq stop t reason (error-message-string err))))
    (when (eq job agent-shell-studio-relocate--job)
      (if (and (not stop) (eq (plist-get job :phase) 'relocate)
               (agent-shell-studio-relocate--live-shell-p (plist-get job :old)))
          (progn
            (setf (plist-get job :phase) 'recover (plist-get job :reason) reason
                  (plist-get job :error) nil (plist-get job :cancel) nil)
            (message "Relocation failed: %s.  Reconnecting the original session..." reason)
            (agent-shell-studio-relocate--schedule job))
        (setq agent-shell-studio-relocate--job nil)
        (agent-shell-studio-relocate--unlock job)
        (message "Relocation stopped: %s.  Original transcript %s" reason
                 (if (buffer-live-p (plist-get job :old)) "retained" "was closed"))))))

(defun agent-shell-studio-relocate--directory (job)
  "Return the directory to resume in for the current phase of JOB."
  (plist-get job (if (eq (plist-get job :phase) 'recover) :old-directory :directory)))

(defun agent-shell-studio-relocate--start (job)
  "Start the next candidate for JOB, without taking focus."
  (let* ((directory (agent-shell-studio-relocate--directory job))
         (default-directory directory)
         (existing (buffer-list))
         (config (copy-alist (plist-get job :config)))
         ;; Shell Maker puts this exact string in the new shell's mode-name
         ;; before running mode hooks.  Equal names in reentrant constructors
         ;; are not this allocation.  Never sweep newly appeared buffers.
         (tag (copy-sequence (or (map-elt config :mode-line-name) "agent")))
         (change-major-mode-after-body-hook
          (cons (lambda ()
                  (when (and (eq mode-name tag) (derived-mode-p 'agent-shell-mode)
                             (not (plist-get job :new)) (not (memq (current-buffer) existing)))
                    (agent-shell-studio-relocate--own job (current-buffer))))
                change-major-mode-after-body-hook))
         (agent-shell-studio-compat--constructing (plist-get job :claim))
         buffer)
    (setf (map-elt config :mode-line-name) tag)
    (unwind-protect
        (progn
          (setq buffer (save-window-excursion
                         (agent-shell-studio-compat--start
                          :config config :cwd directory :session-id (plist-get job :session-id)
                          :session-strategy 'new :new-session t :no-focus t)))
          (unless (and (agent-shell-studio-relocate--live-shell-p buffer)
                       (not (memq buffer existing))
                       (or (null (plist-get job :new)) (eq buffer (plist-get job :new))))
            (error "Constructor did not return a new Agent Shell buffer"))
          (agent-shell-studio-relocate--own job buffer))
      (agent-shell-studio-relocate--remember-worker job))
    (when (eq job agent-shell-studio-relocate--job)
      (when (plist-get job :cancel) (error "Cancelled"))
      (setf (plist-get job :started) (float-time)
            (plist-get job :subscription)
            (agent-shell-subscribe-to
             :shell-buffer buffer
             :on-event (apply-partially #'agent-shell-studio-relocate--event job buffer)))
      (agent-shell-studio-relocate--schedule job))))

(defun agent-shell-studio-relocate--set-window-buffer (window buffer)
  "Show BUFFER in WINDOW, preserving its dedication and the selected window."
  (let ((dedicated (window-dedicated-p window)))
    (unwind-protect
        (progn (set-window-dedicated-p window nil) (set-window-buffer window buffer))
      (set-window-dedicated-p window dedicated))))

(defun agent-shell-studio-relocate--check-handoff (job new viewport)
  "Check JOB still owns a live, matching NEW and no source or VIEWPORT input."
  (unless (file-equal-p (buffer-local-value 'default-directory new)
                        (agent-shell-studio-relocate--directory job))
    (error "Agent resumed in a different directory"))
  (agent-shell-studio-relocate--check-input (plist-get job :old) viewport)
  (when (agent-shell-studio-relocate--live-worker (plist-get job :old))
    (signal 'agent-shell-studio--session-conflict '("Original shell was reconnected")))
  (unless (and (eq job agent-shell-studio-relocate--job) (eq new (plist-get job :new))
               (not (plist-get job :cancel)) (not (bound-and-true-p agent-shell-studio-state--restore-job)))
    (error "Relocation no longer owns the handoff"))
  (when (plist-get job :error) (error "%s" (plist-get job :error)))
  (unless (and (agent-shell-initialized-p :shell-buffer new)
               (equal (agent-shell-session-id :shell-buffer new) (plist-get job :session-id)))
    (error "Agent did not resume the requested session"))
  (unless (agent-shell-studio-relocate--live-worker new)
    (error "Replacement ACP worker disconnected"))
  (unless (agent-shell-studio-state--usable-display-p new)
    (error "Replacement Agent Shell display disconnected"))
  (agent-shell-studio-state--check-resume-writer
   (plist-get job :session-id) (car (plist-get job :claim)) new
   (agent-shell-studio-relocate--live-worker new)))

(defun agent-shell-studio-relocate--retire-source (job new viewport)
  "Close JOB's source only while NEW and the transferred VIEWPORT remain safe."
  (let* ((old (plist-get job :old))
         (verify (lambda ()
                   (agent-shell-studio-relocate--check-handoff job new viewport)
                   (when-let* ((late (agent-shell-studio-compat--viewport old)))
                     (agent-shell-studio-relocate--check-input old late)
                     (error "Original shell acquired another viewport")))))
    (funcall verify)
    ;; Closing the source itself runs upstream cleanup, including subscribers.
    ;; A draft or disconnection in those hooks must still veto the handoff.
    (unless (agent-shell-studio-relocate--kill-checked old verify)
      (error "Original shell could not be closed"))))

(defun agent-shell-studio-relocate--finish (job)
  "Transfer JOB's original label, viewport and windows to its ready candidate."
  (let* ((old (plist-get job :old))
         (new (plist-get job :new))
         (viewport (agent-shell-studio-compat--viewport old))
         (name (and viewport (agent-shell-studio-compat--viewport-name new)))
         (old-dir (and viewport (buffer-local-value 'default-directory viewport)))
         (label (with-current-buffer old (bound-and-true-p agent-shell-studio-agent--label)))
         agent-shell-studio-relocate--handoff moved)
    (agent-shell-studio-relocate--check-handoff job new viewport)
    (when (and name (get-buffer name)) (error "Replacement viewport name is already in use"))
    (with-current-buffer new (setq-local agent-shell-studio-agent--label label))
    (unwind-protect
        (progn
          (dolist (win (get-buffer-window-list old nil t))
            (push win moved)
            (agent-shell-studio-relocate--set-window-buffer win new))
          ;; Viewports resolve their shell by name.  Move it before upstream's
          ;; kill hook runs, or killing the old shell will kill its viewport.
          (unless (eq viewport (agent-shell-studio-compat--viewport old))
            (error "Original viewport changed during handoff"))
          (setq agent-shell-studio-relocate--handoff
                (agent-shell-studio--capture-relocated-shell old new (eq (plist-get job :phase) 'recover)
                                                            (plist-get job :memberships)))
          (if (not viewport)
              (agent-shell-studio-relocate--retire-source job new nil)
            (with-current-buffer viewport
              ;; Agent Shell mirrors viewport renames back to the old shell
              ;; on buffer-list updates, including those during cleanup.
              (let (buffer-list-update-hook)
                (rename-buffer name)
                (setq default-directory (buffer-local-value 'default-directory new))
                (agent-shell-studio-relocate--retire-source job new viewport)))))
      ;; A window or kill hook may veto the handoff.  Return the UI to the
      ;; original shell before its failed replacement is disposed of.
      (when (buffer-live-p old)
        (when (and viewport (buffer-live-p viewport) (equal name (buffer-name viewport)))
          (let ((late (agent-shell-studio-compat--viewport old)))
            (with-current-buffer viewport
              (let (buffer-list-update-hook)
                (rename-buffer (agent-shell-studio-compat--viewport-name old) t))
              (setq default-directory old-dir))
            ;; A cleanup subscriber's new compose owns the canonical name.
            ;; Keep both buffers, but do not leave a detached viewport on screen.
            (when late
              (with-current-buffer viewport (agent-shell-studio-compat--recover-viewport old))
              (dolist (win (get-buffer-window-list viewport nil t))
                (agent-shell-studio-relocate--set-window-buffer win late)))))
        (dolist (win moved)
          (when (and (window-live-p win) (eq (window-buffer win) new))
            (agent-shell-studio-relocate--set-window-buffer win old)))))
    (when (eq job agent-shell-studio-relocate--job)
      (agent-shell-studio-relocate--detach job)
      (when (eq job agent-shell-studio-relocate--job)
        (when-let* ((worker (agent-shell-studio-relocate--live-worker new)))
          (process-put worker 'agent-shell-studio-session-claim nil))
        (agent-shell-studio-relocate--unlock job)
        (setq agent-shell-studio-relocate--job nil)
        (run-hook-with-args 'agent-shell-studio-relocate-finished-hook old new)
        (if (eq (plist-get job :phase) 'recover)
            (message "Relocation failed (%s); original session reconnected at %s"
                     (plist-get job :reason) (plist-get job :old-directory))
          (message "Agent session relocated to %s" (plist-get job :directory)))))))

(defun agent-shell-studio-relocate--advance (job)
  "Poll JOB's previous worker, start a candidate, or commit a ready one."
  (let* ((old (plist-get job :old)) (new (plist-get job :new)) (stopping (plist-get job :stopping))
         (failure (or (and (buffer-live-p new) (agent-shell-studio-compat--failure new))
                      (plist-get job :error))))
    (cond
     ((not (agent-shell-studio-relocate--live-shell-p old)) (error "Original shell was closed"))
     ((bound-and-true-p agent-shell-studio-state--restore-job)
      (signal 'agent-shell-studio--session-conflict '("A slot restore is active")))
     ((plist-get job :cancel) (error "Cancelled"))
     ((and stopping (process-live-p stopping))
      (if (agent-shell-studio-relocate--timeout-p (plist-get job :stop-started))
          (signal 'agent-shell-studio--session-conflict '("Previous ACP worker did not exit"))
        (agent-shell-studio-relocate--schedule job)))
     ((agent-shell-studio-relocate--live-worker old)
      (signal 'agent-shell-studio--session-conflict '("Original shell was reconnected")))
     ((active-minibuffer-window) (agent-shell-studio-relocate--schedule job))
     ((null new)
      (agent-shell-studio-relocate--check-input
       old (agent-shell-studio-compat--viewport old))
      (when (eq job agent-shell-studio-relocate--job)
        (when (plist-get job :cancel) (error "Cancelled"))
        (when (bound-and-true-p agent-shell-studio-state--restore-job)
          (signal 'agent-shell-studio--session-conflict '("A slot restore is active")))
        (let ((claim (plist-get job :claim)))
          (agent-shell-studio-state--check-resume-writer (cdr claim) (car claim)))
        (agent-shell-studio-relocate--start job)))
     ((not (agent-shell-studio-relocate--live-shell-p new)) (error "Replacement shell was closed"))
     (failure (error "%s" failure))
     ((agent-shell-studio-relocate--lost-display-p job)
      (error "Replacement Agent Shell display disconnected"))
     ((agent-shell-initialized-p :shell-buffer new) (agent-shell-studio-relocate--finish job))
     ((agent-shell-studio-relocate--timeout-p (plist-get job :started)) (error "Session startup timed out"))
     (t (agent-shell-studio-relocate--schedule job)))))

(defun agent-shell-studio-relocate--discard-on-unload (job)
  "Dispose of JOB's unfinished candidate unless that would destroy user input."
  (condition-case err
      (agent-shell-studio-relocate--discard job t)
    ((error quit) (message "Unfinished relocation retained: %s" (error-message-string err)))))

(defun agent-shell-studio-relocate--step (job)
  "Advance JOB without blocking input or interrupting the minibuffer."
  (when (and (eq job agent-shell-studio-relocate--job) (not (plist-get job :busy)))
    (setf (plist-get job :busy) t)
    (unwind-protect
        (condition-case err
            (agent-shell-studio-relocate--advance job)
          ((agent-shell-studio-relocate--draft agent-shell-studio--session-conflict)
           (agent-shell-studio-relocate--failed job (error-message-string err) t))
          ((error quit) (agent-shell-studio-relocate--failed job (error-message-string err))))
      (setf (plist-get job :busy) nil)
      (when (and (plist-get job :unloading) (fboundp 'agent-shell-studio-relocate--discard-on-unload))
        (agent-shell-studio-relocate--discard-on-unload job)))))

;;;###autoload
(defun agent-shell-studio-relocate (directory)
  "Resume the current shell or active layout's agent in local DIRECTORY.
The session must be idle, resumable and free of drafts and queued prompts.
Wait for the old worker to exit before starting another.  On startup
failure, try once in the original directory.  If a draft appears or the
old worker does not exit before timeout, stop and retain the transcript."
  (interactive
   (progn (agent-shell-studio-compat--check-relocation)
          (with-current-buffer (agent-shell-studio-relocate--source) (agent-shell-studio-compat--check-stopped))
          (list (read-directory-name "Relocate agent session to: " nil nil t))))
  (agent-shell-studio-compat--check-relocation)
  (agent-shell-studio-relocate--check-available)
  (let* ((directory (agent-shell-studio-relocate--local-directory directory))
         (old (agent-shell-studio-relocate--source))
         (source (agent-shell-studio-relocate--local-directory
                  (buffer-local-value 'default-directory old)))
         (state (agent-shell-studio-compat--state old))
         (sid (agent-shell-session-id :shell-buffer old))
         (config (agent-shell-get-config old))
         (claim (cons (agent-shell-studio-compat--provider-key config) sid))
         (worker (agent-shell-studio-relocate--live-worker old))
         (viewport (agent-shell-studio-compat--viewport old)))
    (with-current-buffer old (agent-shell-studio-compat--check-stopped))
    (when (file-equal-p source directory) (user-error "Session is already in that directory"))
    (unless (and worker
                 (agent-shell-initialized-p :shell-buffer old)
                 (eq (agent-shell-status :shell-buffer old) 'ready)
                 (not (agent-shell-studio-agent--prompt-request-active-p state)))
      (user-error "Wait for the current agent turn to finish before relocating"))
    (unless (and (stringp sid) (not (string-blank-p sid)) config
                 (or (map-elt state :supports-session-load) (map-elt state :supports-session-resume)))
      (user-error "This agent has no resumable session or configuration"))
    (when (or (agent-shell-studio-compat--temporary-p old)
              (and (fboundp 'agent-shell-studio--temporary-shell-p)
                   (agent-shell-studio--temporary-shell-p old)))
      (user-error "Cannot relocate a temporary shell"))
    (agent-shell-studio-relocate--check-input old viewport)
    (agent-shell-studio-state--check-resume-writer sid (car claim) old worker)
    (agent-shell-studio--ensure-enabled)
    (let ((job (list :old old :new nil :directory directory :old-directory source
                     :config config :session-id sid :phase 'relocate
                     :subscription nil :timer nil :started nil :display nil :error nil :reason nil
                     :stopping worker :stop-started (float-time) :claim claim :worker-claim nil
                     :worker nil :watch nil :busy nil :unloading nil :cancel nil
                     :memberships (copy-sequence (agent-shell-studio-shell-workspace-ids old))
                     :read-only (mapcar (lambda (buf)
                                          (cons buf (buffer-local-value 'buffer-read-only buf)))
                                        (delq nil (list old viewport))))))
      (unless (and (eq worker (agent-shell-studio-relocate--live-worker old))
                   (equal sid (agent-shell-session-id :shell-buffer old))
                   (eq (agent-shell-status :shell-buffer old) 'ready)
                   (not (agent-shell-studio-agent--prompt-request-active-p (agent-shell-studio-compat--state old))))
        (user-error "Source session changed before relocation"))
      (agent-shell-studio-relocate--check-input old (agent-shell-studio-compat--viewport old))
      (agent-shell-studio-state--check-resume-writer sid (car claim) old worker)
      (agent-shell-studio-relocate--check-available)
      (setq agent-shell-studio-relocate--job job)
      (process-put worker 'agent-shell-studio-session-claim claim)
      (dolist (entry (plist-get job :read-only))
        (with-current-buffer (car entry) (setq buffer-read-only t)))
      (condition-case err
          (progn
            (with-current-buffer old (agent-shell-studio-compat--shutdown))
            (when (and (eq job agent-shell-studio-relocate--job)
                       (eq (plist-get job :phase) 'relocate))
              (agent-shell-studio-relocate--schedule job)
              (message "Relocating agent session to %s..." directory)))
        (error (agent-shell-studio-relocate--failed job (error-message-string err)))
        (quit (agent-shell-studio-relocate--failed job "Cancelled"))))))

;;;###autoload
(defun agent-shell-studio-relocate-cancel ()
  "Cancel the move and reconnect the original session.
If already reconnecting, stop and retain the original transcript."
  (interactive)
  (if-let* ((job agent-shell-studio-relocate--job))
      (if (plist-get job :busy)
          (setf (plist-get job :cancel) t)
        (agent-shell-studio-relocate--failed job "Cancelled"))
    (message "No agent session relocation is running")))

(defun agent-shell-studio-relocate-cancel-all ()
  "Detach pending relocation work without killing or starting any client.
Restore the original buffers' read-only flags.  Suitable for disabling
Studio when the user may want to keep both buffers."
  (when-let* ((job agent-shell-studio-relocate--job))
    (setq agent-shell-studio-relocate--job nil)
    (unwind-protect (agent-shell-studio-relocate--detach job)
      (agent-shell-studio-relocate--unlock job))))

(defun agent-shell-studio-relocate-unload-function ()
  "Stop relocation and dispose of its unfinished replacement if safe."
  (when-let* ((job agent-shell-studio-relocate--job))
    (setf (plist-get job :unloading) t)
    (agent-shell-studio-relocate-cancel-all)
    (unless (plist-get job :busy) (agent-shell-studio-relocate--discard-on-unload job)))
  nil)

(provide 'agent-shell-studio-relocate)
;;; agent-shell-studio-relocate.el ends here
