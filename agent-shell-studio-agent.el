;;; agent-shell-studio-agent.el --- Agent status and event integration -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Copyright (C) 2025 Jethro Kuan
;; This package is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;;; Commentary:

;; Read Agent Shell state and track turn timing for the workspace sidebar.

;;; Code:

(require 'agent-shell-studio-compat)
(require 'map)
(require 'seq)


(defvar-local agent-shell-studio-agent--turn-started-at nil
  "Time when the current Agent Shell turn was submitted, as a float.")

(defvar-local agent-shell-studio-agent--last-turn-duration nil
  "Duration in seconds of the most recently completed Agent Shell turn.")

(defvar-local agent-shell-studio-agent--turn-timing-subscription nil
  "Agent Shell event subscription token for turn timing.")

(defvar-local agent-shell-studio-agent--subscription-generation nil
  "Identity of the event handler currently owning this shell.")

(defvar-local agent-shell-studio-agent--stop-process nil
  "ACP process explicitly stopped in this buffer, retained through shutdown.")

(defvar agent-shell-studio-agent-prompt-submitted-hook nil
  "Hook run in the shell buffer when a prompt is sent to the agent.")

(defvar agent-shell-studio-agent-turn-completed-hook nil
  "Hook run in a shell buffer when the agent completes a turn.")

(defvar agent-shell-studio-agent--restarted-hook nil
  "Functions called with the old and new shell buffers after a restart.")

(defun agent-shell-studio-agent--turn-time-now ()
  "Return the current wall-clock time as fractional seconds."
  (float-time))

(defun agent-shell-studio-agent--start-turn-timing ()
  "Start timing a newly submitted turn in the current shell buffer."
  (setq agent-shell-studio-agent--turn-started-at
        (agent-shell-studio-agent--turn-time-now)
        agent-shell-studio-agent--last-turn-duration nil))

(defun agent-shell-studio-agent--finish-turn-timing ()
  "Finish timing the current turn in the current shell buffer."
  (when (numberp agent-shell-studio-agent--turn-started-at)
    (setq agent-shell-studio-agent--last-turn-duration
          (max 0 (- (agent-shell-studio-agent--turn-time-now)
                    agent-shell-studio-agent--turn-started-at))
          agent-shell-studio-agent--turn-started-at nil)))

(defun agent-shell-studio-agent--prompt-request-active-p (&optional state)
  "Return non-nil when STATE has an active `session/prompt' request.
STATE defaults to the current Agent Shell buffer's state."
  (let ((state (or state (agent-shell-studio-compat--state))))
    (and state
         (seq-find (lambda (request)
                     (equal (map-elt request :method) "session/prompt"))
                   (map-elt state :active-requests)))))

(defun agent-shell-studio-agent--handle-turn-timing-event (event)
  "Update turn timing from Agent Shell EVENT in the current buffer."
  (pcase (map-elt event :event)
    ('input-submitted
     (agent-shell-studio-agent--start-turn-timing)
     (run-hooks 'agent-shell-studio-agent-prompt-submitted-hook))
    ('turn-complete
     (agent-shell-studio-agent--finish-turn-timing)
     (run-hooks 'agent-shell-studio-agent-turn-completed-hook))
    ('error
     ;; `error' covers every ACP request, not just the prompt.  Keep timing
     ;; when a concurrent request failed but the prompt is still running.
     (unless (agent-shell-studio-agent--prompt-request-active-p)
       (agent-shell-studio-agent--finish-turn-timing)))
    ('clean-up
     (setq agent-shell-studio-agent--turn-started-at nil))))

(defun agent-shell-studio-agent--ensure-turn-timing (&optional buffer)
  "Install turn timing in Agent Shell BUFFER once.
BUFFER defaults to the current buffer."
  (with-current-buffer (or buffer (current-buffer))
    (when (and (derived-mode-p 'agent-shell-mode)
               (agent-shell-studio-compat--state)
               (not agent-shell-studio-agent--turn-timing-subscription))
      (let ((owner (current-buffer))
            (generation (make-symbol "studio-subscription")))
        (setq agent-shell-studio-agent--subscription-generation generation
              agent-shell-studio-agent--turn-timing-subscription
              (agent-shell-subscribe-to
               :shell-buffer owner
               :on-event
               (lambda (event)
                 (when (buffer-live-p owner)
                   (with-current-buffer owner
                     (when (eq generation agent-shell-studio-agent--subscription-generation)
                       (agent-shell-studio-agent--handle-turn-timing-event event)))))))))))

(defun agent-shell-studio-agent--get-turn-duration (buffer &optional status)
  "Return BUFFER's current or last turn duration as whole seconds.
STATUS is the user-facing shell status.  An active timer whose status
is no longer Working or Waiting is finalised defensively, covering a
missed error, interrupt, or process-exit event.  Completed durations
are returned only while the shell is Ready."
  (with-current-buffer buffer
    (let ((status-raw (and status (substring-no-properties status))))
      (when (and (numberp agent-shell-studio-agent--turn-started-at)
                 status-raw
                 (not (member status-raw '("Working" "Waiting")))
                 (or (string= status-raw "Killed")
                     (not (agent-shell-studio-agent--prompt-request-active-p))))
        (agent-shell-studio-agent--finish-turn-timing))
      (cond
       ((numberp agent-shell-studio-agent--turn-started-at)
        (max 0 (floor (- (agent-shell-studio-agent--turn-time-now)
                         agent-shell-studio-agent--turn-started-at))))
       ((and (numberp agent-shell-studio-agent--last-turn-duration)
             (or (null status-raw) (string= status-raw "Ready")))
        (max 0 (floor agent-shell-studio-agent--last-turn-duration)))))))

(defun agent-shell-studio-agent--format-duration (seconds)
  "Format non-negative SECONDS as a compact turn duration."
  (setq seconds (max 0 (floor seconds)))
  (cond
   ((< seconds 60)
    (format "%ds" seconds))
   ((< seconds 3600)
    (format "%dm %02ds" (/ seconds 60) (% seconds 60)))
   (t
    (format "%dh %02dm %02ds"
            (/ seconds 3600)
            (/ (% seconds 3600) 60)
            (% seconds 60)))))

(defun agent-shell-studio-agent--status-label (status &optional done)
  "Return the undecorated display label for STATUS.
When DONE is non-nil, return the unseen-completion label.  Timing is
rendered separately so the state/status pill remains visually distinct."
  (if done "Done" (substring-no-properties status)))

(defun agent-shell-studio-agent--duration-label (duration)
  "Return propertised DURATION text for display beside a status pill.
Return nil when DURATION is nil."
  (when (numberp duration)
    (propertize (agent-shell-studio-agent--format-duration duration)
                'face 'shadow)))

(defun agent-shell-studio-agent--get-context-usage (buffer)
  "Return propertised context-usage string for BUFFER, or nil."
  (with-current-buffer buffer
    (when (bound-and-true-p agent-shell-show-context-usage-indicator)
      (let* ((usage (map-elt (agent-shell-studio-compat--state) :usage))
             (context-used (and usage (map-elt usage :context-used)))
             (context-size (and usage (map-elt usage :context-size))))
        (when (and context-used context-size (> context-size 0))
          (let ((percentage (/ (* 100.0 context-used) context-size)))
            (propertize (format "%s/%s (%d%%)"
                                (agent-shell--format-number-compact context-used)
                                (agent-shell--format-number-compact context-size)
                                percentage)
                        'face (agent-shell--context-usage-face percentage))))))))

(defun agent-shell-studio-agent--get-status (buffer)
  "Return the raw Agent Shell status for BUFFER as a lowercase string."
  (with-current-buffer buffer
    (if-let* ((state (agent-shell-studio-compat--state)))
        (let* ((acp-proc (map-nested-elt state '(:client :process)))
               (acp-process-alive (and (processp acp-proc) (process-live-p acp-proc)))
               (comint-proc (get-buffer-process buffer))
               (comint-process-alive (process-live-p comint-proc))
               (process-alive (and acp-process-alive comint-process-alive)))
          (cond
           ((and agent-shell-studio-agent--stop-process
                 (or (not acp-proc) (eq acp-proc agent-shell-studio-agent--stop-process)))
            (if (process-live-p agent-shell-studio-agent--stop-process) "stopping" "killed"))
           ((and acp-process-alive (not comint-process-alive)) "disconnected")
           ((or (not comint-proc)
                (and (processp comint-proc) (not comint-process-alive)))
            "killed")
           ((and (map-elt state :client)
                 (or (not acp-proc)
                     (and (processp acp-proc) (not acp-process-alive))))
            "killed")
           ((and process-alive (agent-shell-studio-compat--pending-form-p state))
            "waiting")
           ((and process-alive
                 (seq-find (lambda (tc)
                             (and (member (map-elt (cdr tc) :status)
                                          '("pending" "in_progress"))
                                  (map-elt (cdr tc) :permission-request-id)))
                           (map-elt state :tool-calls)))
            "waiting")
           ;; Background tools can outlive a turn.  The prompt stays active
           ;; even if a concurrent ACP error clears Shell Maker's busy flag.
           ((and process-alive
                 (agent-shell-studio-agent--prompt-request-active-p state))
            "working")
           ((and process-alive
                 (fboundp 'shell-maker-busy)
                 (shell-maker-busy))
            "working")
           ((and process-alive
                 (map-nested-elt state '(:session :id)))
            "ready")
           ((not (map-elt state :initialized))
            "initializing")
           (t "unknown")))
      "unknown")))

(defun agent-shell-studio-agent--get-combined-status (buffer)
  "Return user-facing propertised status string for BUFFER."
  (pcase (agent-shell-studio-agent--get-status buffer)
    ("killed" (propertize "Killed" 'face 'error))
    ("stopping" (propertize "Stopping" 'face 'warning))
    ("disconnected" (propertize "Display closed" 'face 'warning))
    ("working" (propertize "Working" 'face 'warning))
    ("waiting" (propertize "Waiting" 'face 'font-lock-keyword-face))
    ("ready"
     (if (map-nested-elt (agent-shell-studio-compat--state buffer) '(:session :id))
         (propertize "Ready" 'face 'success)
       (propertize "No Session" 'face 'font-lock-comment-face)))
    ("initializing"
     (propertize (if (map-nested-elt (agent-shell-studio-compat--state buffer) '(:session :id))
                     "Unknown" "Starting...")
                 'face 'font-lock-comment-face))
    (_ (propertize "Unknown" 'face 'font-lock-comment-face))))

(defun agent-shell-studio-agent--get-session-mode (buffer)
  "Return current session mode name for BUFFER, or \"-\"."
  (let* ((session (map-elt (agent-shell-studio-compat--state buffer) :session))
         (id (map-elt session :mode-id)))
    (or (and id (agent-shell--resolve-session-mode-name id (map-elt session :modes))) "-")))

(defun agent-shell-studio-agent--get-model-id (buffer)
  "Return current model display name for BUFFER, or \"-\"."
  (or (when-let* ((state (agent-shell-studio-compat--state buffer))
                  ((fboundp 'agent-shell-get-model-name)))
        (agent-shell-get-model-name state))
      "-"))

(defun agent-shell-studio-agent--count-pending-permissions (buffer)
  "Return the pending permission count for BUFFER as text, or \"-\" if none."
  (let ((calls (map-elt (agent-shell-studio-compat--state buffer) :tool-calls)))
    (if calls
        (let ((count 0))
          (map-do
           (lambda (_id data)
             (when (and (map-elt data :permission-request-id)
                        (equal (map-elt data :status) "pending"))
               (setq count (1+ count))))
           calls)
          (if (> count 0)
              (propertize (number-to-string count)
                          'face 'warning
                          'font-lock-face 'warning)
            "-"))
      "-")))

(defvar-local agent-shell-studio-agent--label nil
  "Sidebar label for this Agent Shell buffer.
Set it with `agent-shell-studio-rename' without renaming the buffer.")

(defun agent-shell-studio-agent--get-label (buffer)
  "Return the user-assigned label for BUFFER, or nil."
  (with-current-buffer buffer
    (when (and (boundp 'agent-shell-studio-agent--label)
               (stringp agent-shell-studio-agent--label)
               (not (string-empty-p agent-shell-studio-agent--label)))
      agent-shell-studio-agent--label)))

(defun agent-shell-studio-agent--preserve-label-on-restart (original &rest args)
  "Call ORIGINAL with ARGS and transfer Studio metadata across a restart.
Only transfer metadata to a replacement shell with the original name."
  (let* ((buffer (agent-shell-studio-compat--current-shell))
         (name (and (buffer-live-p buffer) (buffer-name buffer)))
         (fields (and name
                      (cl-loop for field in '(agent-shell-studio-agent--label
                                              agent-shell-studio--registered-workspace-id
                                              agent-shell-studio--restored-memberships)
                               when (and (local-variable-p field buffer)
                                         (or (not (eq field 'agent-shell-studio-agent--label))
                                             (agent-shell-studio-agent--get-label buffer)))
                               collect (cons field (buffer-local-value field buffer))))))
    (prog1 (apply original args)
      (when (and name (not (buffer-live-p buffer)))
        (when-let* ((replacement (get-buffer name)))
          (with-current-buffer replacement
            (when (derived-mode-p 'agent-shell-mode)
              (dolist (field fields)
                (set (make-local-variable (car field)) (cdr field)))
              (run-hook-with-args 'agent-shell-studio-agent--restarted-hook
                                  buffer replacement))))))))

(defun agent-shell-studio-agent--install-label-preservation ()
  "Install label preservation for Agent Shell reload and restart once."
  (unless (advice-member-p #'agent-shell-studio-agent--preserve-label-on-restart
                           'agent-shell-restart)
    (advice-add 'agent-shell-restart :around
                #'agent-shell-studio-agent--preserve-label-on-restart)))

(defun agent-shell-studio-agent-unload-function ()
  "Remove the label-preservation advice before unloading."
  (advice-remove 'agent-shell-restart
                 #'agent-shell-studio-agent--preserve-label-on-restart)
  nil)

(defun agent-shell-studio-agent--get-buffer-config (buffer)
  "Return BUFFER's actual Agent Shell configuration."
  (and (buffer-live-p buffer) (agent-shell-get-config buffer)))

(defun agent-shell-studio-agent--stop ()
  "Stop the current ACP worker, keeping its shell and transcript available."
  (let* ((state (agent-shell-studio-compat--state))
         (worker (map-nested-elt state '(:client :process))))
    (unless (and (processp worker) (process-live-p worker))
      (user-error "No running agent in %s" (buffer-name)))
    ;; Shutdown detaches the client immediately; the transcript may die first.
    (when-let* ((sid (agent-shell-studio-compat--session-id state)))
      (process-put worker 'agent-shell-studio-session-claim
                   (cons (map-nested-elt state '(:agent-config :identifier)) sid)))
    (agent-shell-studio-compat--shutdown)
    (setq agent-shell-studio-agent--stop-process worker)
    (message (if (process-live-p worker) "Stopping agent in %s" "Stopped agent in %s")
             (buffer-name))))

(defun agent-shell-studio-agent--watch-initialization (&rest args)
  "Attach event tracking to the final Agent Shell state on init event ARGS."
  (when (and (memq (plist-get args :event) '(init-started init-finished))
             (derived-mode-p 'agent-shell-mode))
    (when (eq (plist-get args :event) 'init-started)
      (setq agent-shell-studio-agent--stop-process nil))
    ;; Some versions replace the state after running the major mode hook.
    (unless (and agent-shell-studio-agent--turn-timing-subscription
                 (seq-some (lambda (subscription)
                             (eql (map-elt subscription :token)
                                  agent-shell-studio-agent--turn-timing-subscription))
                           (map-elt (agent-shell-studio-compat--state) :event-subscriptions)))
      (setq agent-shell-studio-agent--turn-timing-subscription nil)
      (agent-shell-studio-agent--ensure-turn-timing))))

(defun agent-shell-studio-agent--clear-subscription (buffer)
  "Release the timing subscription in its originating BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when agent-shell-studio-agent--turn-timing-subscription
        (setq agent-shell-studio-agent--subscription-generation nil)
        (unwind-protect
            (agent-shell-unsubscribe
             :subscription agent-shell-studio-agent--turn-timing-subscription)
          (setq agent-shell-studio-agent--turn-timing-subscription nil
                agent-shell-studio-agent--turn-started-at nil))))))

(defvar agent-shell-studio-agent--icons (make-hash-table :test #'equal)
  "Cached sidebar images, keyed by icon, theme and character dimensions.")

(defun agent-shell-studio-agent--agent-icon (buffer)
  "Return (IMAGE . WIDTH) for BUFFER, without downloading icons."
  (or (when-let* (((display-graphic-p))
                  (name (map-elt (agent-shell-studio-agent--get-buffer-config buffer) :icon-name))
                  ((stringp name))
                  (theme (if (eq (frame-parameter nil 'background-mode) 'dark) "dark" "light"))
                  (key (list name theme (frame-char-width) (frame-char-height))))
        (or (gethash key agent-shell-studio-agent--icons)
            (puthash
             key
             (or (ignore-errors
                   (let* ((base (if (string-prefix-p "https://" name)
                                    (replace-regexp-in-string "[/:]" "-" (substring name 8))
                                  (file-name-nondirectory name)))
                          (path (expand-file-name base (agent-shell-cache-dir theme))))
                     (when (and (not (string-empty-p base)) (file-regular-p path))
                       (cons (propertize " " 'display
                                         (create-image path nil nil :ascent 'center
                                                       :width (* 2 (frame-char-width))
                                                       :height (frame-char-height))) 2))))
                 (cons "" 0))
             agent-shell-studio-agent--icons)))
      (cons "" 0)))

(provide 'agent-shell-studio-agent)
;;; agent-shell-studio-agent.el ends here
