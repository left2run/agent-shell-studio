;;; agent-shell-studio-relocate.el --- Resume a session in another directory -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Disconnect an idle Agent Shell, keeping its transcript and viewport
;; until a separate shell is fully initialised with the same session ID.
;; A failed move gets one attempt to reconnect in the original directory.
;; The sidebar subscribes to the finished hook; this library installs none.

;;; Code:

(require 'agent-shell-studio-compat)
(require 'cl-lib)
(require 'help-fns)
(require 'map)
(require 'subr-x)

(declare-function agent-shell-initialized-p "ext:agent-shell" (&rest args))
(declare-function agent-shell-studio--temporary-shell-p "agent-shell-studio-model" (buffer))
(autoload 'agent-shell-studio-agent--prompt-request-active-p "agent-shell-studio-agent")
(autoload 'agent-shell-studio-state--agent-shell-command-buffer "agent-shell-studio-layout")
(autoload 'agent-shell-studio--ensure-enabled "agent-shell-studio")
(defvar agent-shell-studio-state-restore-session-timeout)
(defvar agent-shell-studio-agent--label)

(defvar agent-shell-studio-relocate--job nil
  "Current relocation, or nil if there is none.")

(defvar agent-shell-studio-relocate-finished-hook nil
  "Functions called with the old and replacement buffers after a move.
The old buffer has been killed.  The replacement is fully initialised
with the same session ID.  A successful recovery also runs this hook.")

(defun agent-shell-studio-relocate--active-p ()
  "Return non-nil while a relocation or its recovery is pending."
  (not (null agent-shell-studio-relocate--job)))

(defun agent-shell-studio-relocate--check-capabilities ()
  "Reject Agent Shell versions unable to resume with an explicit directory."
  ;; A byte-compiled cl-defun can have only an opaque &rest arglist.
  ;; Its generated usage signature retains the actual accepted keywords.
  (let* ((fn 'agent-shell--start)
         (usage (and (fboundp fn)
                     (car (help-split-fundoc (or (documentation fn t) "") fn))))
         (keys (and usage (split-string (upcase usage) "[ ()\n\t]+" t))))
    (unless (and (fboundp 'agent-shell-initialized-p)
                 (cl-every #'fboundp '(agent-shell-status agent-shell-session-id
                                       agent-shell-get-config agent-shell--input
                                       agent-shell--shutdown agent-shell-subscribe-to
                                       agent-shell-unsubscribe agent-shell-viewport--buffer))
                 (cl-subsetp '("&KEY" "CONFIG" "CWD" "SESSION-ID" "SESSION-STRATEGY"
                               "NEW-SESSION" "NO-FOCUS")
                             keys :test #'equal))
      (user-error "Relocation needs Agent Shell with initialized-p and a :cwd resume constructor (e.g. 0.98.2)")))
  t)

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
    (when (or (agent-shell--input) (map-elt (agent-shell-studio-compat--state) :pending-prompts))
      (user-error "Send or clear shell drafts and queued prompts before relocating")))
  (when (buffer-live-p viewport)
    (with-current-buffer viewport
      (when (or (and (derived-mode-p 'agent-shell-viewport-edit-mode)
                     (not (string-blank-p (buffer-string))))
                (not (string-blank-p (or (map-elt agent-shell-viewport--compose-snapshot
                                                   :content) ""))))
        (user-error "Send or clear the compose draft before relocating")))))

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

(defun agent-shell-studio-relocate--detach (job)
  "Invalidate JOB's timer and remove its listener from the originating shell."
  (let ((timer (plist-get job :timer))
        (buffer (plist-get job :new))
        (token (plist-get job :subscription)))
    (setf (plist-get job :timer) nil (plist-get job :subscription) nil)
    (when timer (cancel-timer timer))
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
    (pcase (map-elt event :event)
      ('error
       (setf (plist-get job :error)
             (or (map-nested-elt event '(:data :message)) "Agent startup failed")))
      ((or 'clean-up 'session-selection-cancelled)
       (setf (plist-get job :error) "Agent startup cancelled")))))

(defun agent-shell-studio-relocate--failed (job reason)
  "Dispose of JOB's failed candidate and recover once, reporting REASON."
  (when (eq job agent-shell-studio-relocate--job)
    (agent-shell-studio-relocate--detach job)
    (let ((new (plist-get job :new)))
      (setf (plist-get job :new) nil (plist-get job :error) nil)
      (agent-shell-studio-relocate--kill new))
    (when (eq job agent-shell-studio-relocate--job)
      (if (and (eq (plist-get job :phase) 'relocate)
               (agent-shell-studio-relocate--live-shell-p (plist-get job :old)))
          (progn
            (setf (plist-get job :phase) 'recover (plist-get job :reason) reason)
            (message "Relocation failed: %s.  Reconnecting the original session..." reason)
            (agent-shell-studio-relocate--schedule job 0.5))
        (setq agent-shell-studio-relocate--job nil)
        (agent-shell-studio-relocate--unlock job)
        (message "Relocation stopped: %s.  Original transcript %s" reason
                 (if (buffer-live-p (plist-get job :old))
                     "retained; use agent-shell-reload to reconnect" "was closed"))))))

(defun agent-shell-studio-relocate--directory (job)
  "Return the directory to resume in for the current phase of JOB."
  (plist-get job (if (eq (plist-get job :phase) 'recover) :old-directory :directory)))

(defun agent-shell-studio-relocate--start (job)
  "Start the next candidate for JOB, without taking focus."
  (let* ((phase (plist-get job :phase))
         (directory (agent-shell-studio-relocate--directory job))
         (default-directory directory)
         (existing (buffer-list))
         (buffer (save-window-excursion
                   (agent-shell-studio-compat--start
                    :config (plist-get job :config) :cwd directory
                    :session-id (plist-get job :session-id)
                    :session-strategy 'new :new-session t :no-focus t))))
    (unless (and (agent-shell-studio-relocate--live-shell-p buffer) (not (memq buffer existing)))
      (error "Constructor did not return a new Agent Shell buffer"))
    ;; An upstream constructor may yield to Emacs input.  A disable during
    ;; startup leaves the returned buffer alone; a cancelled move recovers.
    (when (eq job agent-shell-studio-relocate--job)
      (if (not (eq phase (plist-get job :phase)))
          (agent-shell-studio-relocate--kill buffer)
        (setf (plist-get job :new) buffer
              (plist-get job :started) (float-time)
              (plist-get job :subscription)
              (agent-shell-subscribe-to
               :shell-buffer buffer
               :on-event (apply-partially #'agent-shell-studio-relocate--event job buffer)))
        (agent-shell-studio-relocate--schedule job)))))

(defun agent-shell-studio-relocate--set-window-buffer (window buffer)
  "Show BUFFER in WINDOW, preserving its dedication and the selected window."
  (let ((dedicated (window-dedicated-p window)))
    (unwind-protect
        (progn (set-window-dedicated-p window nil) (set-window-buffer window buffer))
      (set-window-dedicated-p window dedicated))))

(defun agent-shell-studio-relocate--finish (job)
  "Transfer JOB's original label, viewport and windows to its ready candidate."
  (let* ((old (plist-get job :old))
         (new (plist-get job :new))
         (viewport (agent-shell-viewport--buffer :shell-buffer old :existing-only t))
         (name (and viewport (concat (buffer-name new) agent-shell-viewport--suffix)))
         (old-name (and viewport (buffer-name viewport)))
         (old-dir (and viewport (buffer-local-value 'default-directory viewport)))
         (label (with-current-buffer old (bound-and-true-p agent-shell-studio-agent--label)))
         moved)
    (when (and name (get-buffer name)) (error "Replacement viewport name is already in use"))
    (with-current-buffer new (setq-local agent-shell-studio-agent--label label))
    (agent-shell-studio-relocate--detach job)
    (unwind-protect
        (progn
          (dolist (win (get-buffer-window-list old nil t))
            (push win moved)
            (agent-shell-studio-relocate--set-window-buffer win new))
          ;; Viewports resolve their shell by name.  Move it before upstream's
          ;; kill hook runs, or killing the old shell will kill its viewport.
          (when viewport
            (with-current-buffer viewport
              (rename-buffer name)
              (setq default-directory (buffer-local-value 'default-directory new))))
          (unless (agent-shell-studio-relocate--kill old)
            (error "Original shell could not be closed")))
      ;; A window or kill hook may veto the handoff.  Return the UI to the
      ;; original shell before its failed replacement is disposed of.
      (when (buffer-live-p old)
        (when (and viewport (buffer-live-p viewport) (equal name (buffer-name viewport)))
          (with-current-buffer viewport (rename-buffer old-name) (setq default-directory old-dir)))
        (dolist (win moved)
          (when (and (window-live-p win) (eq (window-buffer win) new))
            (agent-shell-studio-relocate--set-window-buffer win old)))))
    (agent-shell-studio-relocate--unlock job)
    (setq agent-shell-studio-relocate--job nil)
    (run-hook-with-args 'agent-shell-studio-relocate-finished-hook old new)
    (if (eq (plist-get job :phase) 'recover)
        (message "Relocation failed (%s); original session reconnected at %s"
                 (plist-get job :reason) (plist-get job :old-directory))
      (message "Agent session relocated to %s" (plist-get job :directory)))))

(defun agent-shell-studio-relocate--step (job)
  "Advance JOB without blocking input or interrupting the minibuffer."
  (when (eq job agent-shell-studio-relocate--job)
    (condition-case err
        (let ((new (plist-get job :new)))
          (cond
           ((not (agent-shell-studio-relocate--live-shell-p (plist-get job :old)))
            (error "Original shell was closed"))
           ((active-minibuffer-window) (agent-shell-studio-relocate--schedule job))
           ((null new) (agent-shell-studio-relocate--start job))
           ((not (agent-shell-studio-relocate--live-shell-p new)) (error "Replacement shell was closed"))
           ((plist-get job :error) (error "%s" (plist-get job :error)))
           ((agent-shell-initialized-p :shell-buffer new)
            (unless (equal (agent-shell-session-id :shell-buffer new) (plist-get job :session-id))
              (error "Agent opened a different session instead of resuming"))
            (unless (file-equal-p (buffer-local-value 'default-directory new)
                                  (agent-shell-studio-relocate--directory job))
              (error "Agent resumed in a different directory"))
            (agent-shell-studio-relocate--finish job))
           ((>= (- (float-time) (plist-get job :started))
                (or (bound-and-true-p agent-shell-studio-state-restore-session-timeout) 60))
            (error "Session startup timed out"))
           (t (agent-shell-studio-relocate--schedule job))))
      (error (agent-shell-studio-relocate--failed job (error-message-string err)))
      (quit (agent-shell-studio-relocate--failed job "Cancelled")))))

;;;###autoload
(defun agent-shell-studio-relocate (directory)
  "Resume the current shell or active layout's agent in local DIRECTORY.
The session must be idle, resumable and free of drafts and queued prompts.
Retain its transcript until the replacement is initialised with the same
session ID.  On failure or timeout, try once in the original directory."
  (interactive
   (progn (agent-shell-studio-relocate--check-capabilities)
          (list (read-directory-name "Relocate agent session to: " nil nil t))))
  (agent-shell-studio-relocate--check-capabilities)
  (when (agent-shell-studio-relocate--active-p) (user-error "Another relocation is in progress"))
  (let* ((directory (agent-shell-studio-relocate--local-directory directory))
         (old (agent-shell-studio-relocate--source))
         (source (agent-shell-studio-relocate--local-directory
                  (buffer-local-value 'default-directory old)))
         (state (agent-shell-studio-compat--state old))
         (sid (agent-shell-session-id :shell-buffer old))
         (config (agent-shell-get-config old))
         (viewport (agent-shell-viewport--buffer :shell-buffer old :existing-only t)))
    (when (file-equal-p source directory) (user-error "Session is already in that directory"))
    (unless (and (agent-shell-initialized-p :shell-buffer old)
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
    (agent-shell-studio--ensure-enabled)
    (let ((job (list :old old :new nil :directory directory :old-directory source
                     :config config :session-id sid :phase 'relocate
                     :subscription nil :timer nil :started nil :error nil :reason nil
                     :read-only (mapcar (lambda (buf)
                                          (cons buf (buffer-local-value 'buffer-read-only buf)))
                                        (delq nil (list old viewport))))))
      (setq agent-shell-studio-relocate--job job)
      (dolist (entry (plist-get job :read-only))
        (with-current-buffer (car entry) (setq buffer-read-only t)))
      (condition-case err
          (progn
            (with-current-buffer old (agent-shell--shutdown))
            ;; Give the previous client time to release its session writer.
            (when (and (eq job agent-shell-studio-relocate--job)
                       (eq (plist-get job :phase) 'relocate))
              (agent-shell-studio-relocate--schedule job 0.5)
              (message "Relocating agent session to %s..." directory)))
        (error (agent-shell-studio-relocate--failed job (error-message-string err)))
        (quit (agent-shell-studio-relocate--failed job "Cancelled"))))))

;;;###autoload
(defun agent-shell-studio-relocate-cancel ()
  "Cancel the move and reconnect the original session.
If already reconnecting, stop and retain the original transcript."
  (interactive)
  (if agent-shell-studio-relocate--job
      (agent-shell-studio-relocate--failed agent-shell-studio-relocate--job "Cancelled")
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
  "Stop relocation and dispose of its unfinished replacement, if any."
  (when-let* ((job agent-shell-studio-relocate--job))
    (agent-shell-studio-relocate-cancel-all)
    (agent-shell-studio-relocate--kill (plist-get job :new)))
  nil)

(provide 'agent-shell-studio-relocate)
;;; agent-shell-studio-relocate.el ends here
