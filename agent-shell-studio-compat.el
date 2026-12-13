;;; agent-shell-studio-compat.el --- Agent Shell compatibility boundary -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Keep access to upstream state, temporary markers and launch primitives
;; here.  Test capabilities, not archive timestamps.

;;; Code:

(require 'agent-shell)
(require 'help-fns)
(require 'map)
(require 'seq)

(defun agent-shell-studio-compat--state (&optional buffer)
  "Return the upstream state of BUFFER, or the current buffer if omitted."
  (and (boundp 'agent-shell--state)
       (buffer-local-value 'agent-shell--state (or buffer (current-buffer)))))

(defun agent-shell-studio-compat--start (&rest arguments)
  "Start or reconnect an agent using upstream keyword ARGUMENTS."
  (apply #'agent-shell--start arguments))

(defun agent-shell-studio-compat--failure (buffer)
  "Return the reason BUFFER failed to start, if Agent Shell reported one.
Newer versions leave a read-only transcript on a rejected resume,
without emitting an error event or starting another session."
  (map-elt (agent-shell-studio-compat--state buffer) :failure))

(defvar-local agent-shell-studio-agent--stop-process nil
  "ACP process detached from this transcript by Studio, if any.")

(defun agent-shell-studio-compat--stopped (&optional buffer)
  "Return BUFFER's detached worker, or t if stopped without a process.
Keep this marker with the upstream state so it survives unloading Studio."
  (map-elt (agent-shell-studio-compat--state buffer) :studio-stopped))

(defconst agent-shell-studio-compat--refuse-input
  (lambda (&rest _)
    (interactive)
    (user-error "Stopped transcript: switch to its live shell, or restore the slot or resume the session if free"))
  "Inert client factory, independent of Studio even after package unload.")

(defun agent-shell-studio-compat--check-stopped (&rest _)
  "Reject input to the current transcript before it is committed."
  (when (agent-shell-studio-compat--stopped)
    (funcall agent-shell-studio-compat--refuse-input)))

(defun agent-shell-studio-compat--check-compose-send (&rest _)
  "Preserve a stopped viewport's draft by refusing submission early."
  (when-let* ((shell (agent-shell-viewport--shell-buffer)))
    (with-current-buffer shell (agent-shell-studio-compat--check-stopped))))

(defun agent-shell-studio-compat--check-input-target (&rest args)
  "Reject lazy initialisation or input targeting a stopped shell in ARGS."
  (when-let* ((shell (or (plist-get args :shell-buffer)
                         (agent-shell--shell-buffer :no-create t :no-error t))))
    (with-current-buffer shell (agent-shell-studio-compat--check-stopped))))

(defun agent-shell-studio-compat--check-submit-target (&rest args)
  "Check the destination of an insertion with ARGS only if submitting."
  (when (plist-get args :submit)
    (apply #'agent-shell-studio-compat--check-input-target args)))

(defun agent-shell-studio-compat--check-permission (&rest args)
  "Check the original shell recorded in permission action ARGS."
  (when-let* ((buffer (map-elt (plist-get args :state) :buffer)) ((buffer-live-p buffer)))
    (with-current-buffer buffer (agent-shell-studio-compat--check-stopped))))

(defconst agent-shell-studio-compat--stop-guards
  '((agent-shell-studio-compat--check-stopped
     agent-shell-submit shell-maker-submit agent-shell--busy-submit agent-shell-interrupt
     agent-shell--prompt-queue-enqueue agent-shell--prompt-queue-process-next)
    (agent-shell-studio-compat--check-input-target agent-shell--handle agent-shell-prompt-queue-resume)
    (agent-shell-studio-compat--check-permission agent-shell--send-permission-response)
    (agent-shell-studio-compat--check-submit-target
     agent-shell--insert-to-shell-buffer agent-shell-viewport--show-buffer)
    (agent-shell-studio-compat--check-compose-send
     agent-shell-viewport-compose-send agent-shell-viewport-compose-send-and-wait-for-response
     ;; Quick replies consume a parked compose snapshot before calling Send.
     agent-shell-viewport-reply-yes agent-shell-viewport-reply-again
     agent-shell-viewport-reply-more agent-shell-viewport-reply-continue
     agent-shell-viewport-reply-1 agent-shell-viewport-reply-2 agent-shell-viewport-reply-3
     agent-shell-viewport-reply-4 agent-shell-viewport-reply-5 agent-shell-viewport-reply-6
     agent-shell-viewport-reply-7 agent-shell-viewport-reply-8 agent-shell-viewport-reply-9))
  "Input boundaries that commit text or change compose mode before submitting.")

(defvar agent-shell-studio-compat--stop-reap-timer nil
  "One-shot check after a protected transcript closes or changes mode.")

(defun agent-shell-studio-compat--protect-retained-input ()
  "Keep submission inert in this one transcript even after Studio is unloaded."
  (let ((refuse (map-elt agent-shell--state :client-maker)))
    (unless (memq refuse comint-input-filter-functions)
      (let ((map (make-sparse-keymap)))
        (define-key map (kbd "RET") refuse)
        (define-key map (kbd "<return>") refuse)
        (dolist (submit '(agent-shell-submit shell-maker-submit))
          (define-key map (vector 'remap submit) refuse))
        (use-local-map (make-composed-keymap map (current-local-map))))
      ;; Direct Shell Maker submission bypasses the local map.  Reject at
      ;; the Comint boundary before upstream resets the separate compose.
      ;; The revoked factory is a standalone closure even after unload.
      (add-hook 'comint-input-filter-functions refuse -90 t))))

(defun agent-shell-studio-compat--sync-stop-guards (&optional unloading)
  "Protect surviving stopped transcripts, or detach all callbacks if UNLOADING."
  (when agent-shell-studio-compat--stop-reap-timer
    (cancel-timer agent-shell-studio-compat--stop-reap-timer)
    (setq agent-shell-studio-compat--stop-reap-timer nil))
  (let (needed)
    (dolist (buffer (buffer-list))
      (when-let* ((stopped (agent-shell-studio-compat--stopped buffer)))
        (with-current-buffer buffer
          (agent-shell-studio-compat--protect-retained-input)
          (when (processp stopped) (setq agent-shell-studio-agent--stop-process stopped))
          (dolist (hook '(kill-buffer-hook change-major-mode-hook))
            (if unloading
                (remove-hook hook #'agent-shell-studio-compat--schedule-stop-reap t)
              (add-hook hook #'agent-shell-studio-compat--schedule-stop-reap nil t)
              (setq needed t))))))
    (pcase-dolist (`(,guard . ,commands) agent-shell-studio-compat--stop-guards)
      (dolist (command commands)
        (if needed
            (when (and (fboundp command) (not (advice-member-p guard command)))
              (advice-add command :before guard))
          (advice-remove command guard))))))

(defun agent-shell-studio-compat--schedule-stop-reap ()
  "Recheck after teardown since a later kill hook can still veto it."
  (unless agent-shell-studio-compat--stop-reap-timer
    (setq agent-shell-studio-compat--stop-reap-timer
          (run-at-time 0 nil #'agent-shell-studio-compat--sync-stop-guards))))

(defun agent-shell-studio-compat--shutdown ()
  "Shut down this client and retain its session and editable drafts, not input.
Only this state's lazy client factory is revoked.  A fresh constructor
still gets the original factory from the unmodified agent configuration."
  (unless (and (derived-mode-p 'agent-shell-mode) agent-shell--state)
    (user-error "Not an Agent Shell transcript"))
  (let ((worker (map-nested-elt agent-shell--state '(:client :process))))
    (setf (map-elt agent-shell--state :studio-stopped)
          (or (and (processp worker) worker) (agent-shell-studio-compat--stopped) t)
          (map-elt agent-shell--state :client-maker) agent-shell-studio-compat--refuse-input)
    ;; These guards belong to retained buffers, not global tracking: input
    ;; from them must remain safe after the sidebar or Studio is disabled.
    (agent-shell-studio-compat--sync-stop-guards)
    (agent-shell--shutdown)))

(defun agent-shell-studio-compat-unload-function ()
  "Detach stopped-transcript protections before unloading the compatibility layer."
  (agent-shell-studio-compat--sync-stop-guards t)
  nil)

(defvar agent-shell-studio-compat--constructing nil
  "Provider/session pair whose synchronous relocation constructor is active.")

(define-error 'agent-shell-studio--session-conflict "Session already in use" 'user-error)

(defun agent-shell-studio-compat--provider-key (config)
  "Identify CONFIG's provider for a live session.
An unnamed provider is matched by its agent name and client factory, not
by unrelated settings such as prompt text.  This key is never serialised."
  (or (map-elt config :identifier)
      (when-let* ((factory (map-elt config :client-maker)))
        (vector (map-elt config :buffer-name) factory))))

(defun agent-shell-studio-compat--provider-name (key)
  "Describe a provider KEY without printing client factories or credentials."
  (if (vectorp key) (or (aref key 0) "unnamed agent") key))

(defun agent-shell-studio-compat--writer-session-id (state)
  "Return the established or actively opening session ID in STATE.
An implicit selection, such as `latest', carries its ID in the ACP
request, not in the original startup options.  A failed handshake's
remembered option is not an owner."
  (let ((requests (map-elt state :active-requests)))
    (or (map-nested-elt state '(:session :id))
        (seq-some (lambda (request)
                    (when (member (map-elt request :method) '("session/load" "session/resume"))
                      (map-nested-elt request '(:params sessionId))))
                  requests)
        (and (seq-some (lambda (request)
                         (member (map-elt request :method) '("initialize" "authenticate")))
                       requests)
             (map-elt state :resume-session-id)))))

(defun agent-shell-studio-compat--saved-session-id (state)
  "Return the session ID to persist for STATE, not its worker's claim.
A slot may retain the intended resume ID for a later retry, unless the
provider has already started looking for or creating another session."
  (or (agent-shell-studio-compat--writer-session-id state)
      (and (not (seq-some
                 (lambda (request)
                   (member (map-elt request :method) '("session/new" "session/list")))
                 (map-elt state :active-requests)))
           (map-elt state :resume-session-id))))

(defun agent-shell-studio-compat--check-session-writer (provider session-id &optional except)
  "Reject a second writer for PROVIDER and SESSION-ID, ignoring process EXCEPT.
An exiting process keeps its claim even if its buffer or relocation is gone."
  (let ((claim (cons provider session-id)))
    (when (and session-id
               (or (equal claim agent-shell-studio-compat--constructing)
                   (seq-some (lambda (proc)
                               (and (not (eq proc except)) (process-live-p proc)
                                    (equal claim (process-get proc 'agent-shell-studio-session-claim))))
                             (process-list))))
      (signal 'agent-shell-studio--session-conflict
              (list (format "A worker for %s session %s is still running"
                            (agent-shell-studio-compat--provider-name provider) session-id))))))

(defun agent-shell-studio-compat--pending-form-p (state)
  "Return non-nil if an elicitation in STATE is awaiting a response."
  (seq-some (lambda (entry) (eq (map-elt (cdr entry) :status) 'pending))
            (map-elt state :elicitations)))

(declare-function agent-shell-studio-state--check-resume-writer "agent-shell-studio-state"
                  (session-id provider &optional reusing own-worker))

(defun agent-shell-studio-compat--restart (restart shell args)
  "Call RESTART with ARGS, protecting an explicit reload of SHELL."
  (let* ((sid (plist-get args :session-id))
         (state (and sid shell (agent-shell-studio-compat--state shell)))
         (old (map-nested-elt state '(:client :process)))
         (provider (agent-shell-studio-compat--provider-key (map-elt state :agent-config))))
    (if (not (and sid provider)) (apply restart args)
      ;; Refuse another owner before upstream closes the transcript or its draft.
      (agent-shell-studio-state--check-resume-writer sid provider shell old)
      (let ((wait (lambda ()
                    ;; Upstream's earlier kill hook has requested shutdown.  A
                    ;; failed-load callback would silently switch conversations.
                    (when (and (processp old) (process-live-p old))
                      (message "Waiting for the previous agent worker to exit...")
                      (let ((limit (+ (float-time) 8)))
                        (while (and (process-live-p old) (< (float-time) limit))
                          (accept-process-output nil 0.05)))
                      (when (process-live-p old)
                        (agent-shell-studio-compat--shutdown)
                        (user-error "Previous agent worker is still exiting; retry when it stops")))))
            (scratch (agent-shell-studio-compat--temporary-p shell)))
        (with-current-buffer shell (add-hook 'kill-buffer-hook wait 95 t))
        (unwind-protect (apply restart args)
          (when (buffer-live-p shell)
            (with-current-buffer shell
              (remove-hook 'kill-buffer-hook wait t)
              (when scratch (setq-local agent-shell--pending-directory-cleanup scratch)))))))))

(defun agent-shell-studio-compat--open-conflict (state sid)
  "Return a competing claim for SID from STATE, or nil."
  (let ((provider (agent-shell-studio-compat--provider-key (map-elt state :agent-config)))
        (shell (map-elt state :buffer))
        agent-shell-studio-compat--constructing)
    (when (and sid provider (buffer-live-p shell))
      (condition-case err
          (progn (agent-shell-studio-state--check-resume-writer
                  sid provider shell (map-nested-elt state '(:client :process)))
                 nil)
        (agent-shell-studio--session-conflict err)))))

(defun agent-shell-studio-compat--reject-open (conflict args)
  "Deliver CONFLICT to the failed ACP request in ARGS."
  (let ((reason (cadr conflict)))
    (message "Agent Shell Studio: %s" reason)
    (if-let* ((failed (plist-get args :on-failure)))
        (with-current-buffer (or (plist-get args :buffer) (map-elt (plist-get args :state) :buffer))
          (funcall failed (acp-make-error :code -32000 :message reason) nil))
      (signal (car conflict) (cdr conflict)))))

(defun agent-shell-studio-compat--guard-create (send args &optional retried)
  "Run SEND with ARGS, checking the newly allocated ID before publishing it.
If a provider listed it early and a different worker already opened it,
request a fresh ID once.  RETRIED prevents a misbehaving provider looping."
  (let* ((state (plist-get args :state))
         (success (plist-get args :on-success))
         (client (plist-get args :client))
         (reply
          (lambda (response)
            (when (and (buffer-live-p (map-elt state :buffer))
                       (eq client (map-elt state :client)))
              (let ((conflict (and (bound-and-true-p agent-shell-studio-global-mode)
                                   (agent-shell-studio-compat--open-conflict state (map-elt response 'sessionId)))))
                (cond ((not conflict) (when success (funcall success response)))
                      (retried (agent-shell-studio-compat--reject-open conflict args))
                      (t (agent-shell-studio-compat--guard-create send args t))))))))
    (apply send (plist-put (copy-sequence args) :on-success reply))))

(defun agent-shell-studio-compat--guard-open (send &rest args)
  "Guard SEND with ARGS where a history's ID first becomes known."
  (let ((request (plist-get args :request)))
    (pcase (map-elt request :method)
      ("session/new" (agent-shell-studio-compat--guard-create send args))
      ((or "session/load" "session/resume")
       (if-let* ((conflict (agent-shell-studio-compat--open-conflict
                            (plist-get args :state) (map-nested-elt request '(:params sessionId)))))
           (agent-shell-studio-compat--reject-open conflict args)
         (apply send args)))
      (_ (apply send args)))))

(defun agent-shell-studio-compat--guard-opens (enable)
  "Install the session-open guard when ENABLE is non-nil, or remove it."
  (if enable
      (unless (advice-member-p #'agent-shell-studio-compat--guard-open 'agent-shell--send-request)
        (advice-add 'agent-shell--send-request :around #'agent-shell-studio-compat--guard-open))
    (advice-remove 'agent-shell--send-request #'agent-shell-studio-compat--guard-open)))

(defun agent-shell-studio-compat--new-shell (directory config no-display)
  "Start a fresh shell in DIRECTORY, using CONFIG and NO-DISPLAY."
  (let* ((cwd (file-name-as-directory (expand-file-name directory)))
         (resolve (lambda () cwd))
         (buffer (let ((agent-shell-cwd-function resolve))
                   (agent-shell--new-shell :location cwd :config config :no-display no-display))))
    ;; Older releases resolve cwd again during the asynchronous ACP handshake.
    (when (buffer-live-p buffer)
      (with-current-buffer buffer (setq-local agent-shell-cwd-function resolve)))
    buffer))

(defun agent-shell-studio-compat--check-relocation ()
  "Reject Agent Shell versions unable to resume with an explicit directory."
  ;; A byte-compiled cl-defun can have only an opaque &rest arglist.
  ;; Its generated usage signature retains the actual accepted keywords.
  (let* ((fn 'agent-shell--start)
         (usage (and (fboundp fn)
                     (car (help-split-fundoc (or (documentation fn t) "") fn))))
         (keys (and usage (split-string (upcase usage) "[ ()\n\t]+" t))))
    (unless (and (fboundp 'agent-shell-initialized-p)
                 (boundp 'agent-shell-viewport--suffix)
                 (boundp 'agent-shell-viewport--compose-snapshot)
                 (seq-every-p #'fboundp '(agent-shell-status agent-shell-session-id
                                                             agent-shell-get-config
                                                             agent-shell--shutdown agent-shell-subscribe-to
                                                             agent-shell-unsubscribe agent-shell-viewport--buffer))
                 (cl-subsetp '("&KEY" "CONFIG" "CWD" "SESSION-ID" "SESSION-STRATEGY"
                               "NEW-SESSION" "NO-FOCUS")
                             keys :test #'equal))
      (user-error "Relocation needs Agent Shell with initialized-p and a :cwd resume constructor (e.g. 0.98.2)")))
  t)

(defun agent-shell-studio-compat--viewport (shell)
  "Return SHELL's existing viewport, without creating one."
  (agent-shell-viewport--buffer :shell-buffer shell :existing-only t))

(declare-function agent-shell-studio--replace-pane-buffer "agent-shell-studio" (window buffer))

(defun agent-shell-studio-compat--show-new-viewport (shell)
  "Show SHELL's preferred viewport in the selected Studio pane."
  (let ((window (selected-window)))
    (cl-letf (((symbol-function 'agent-shell--display-buffer)
               (lambda (buffer)
                 (agent-shell-studio--replace-pane-buffer window buffer)
                 window)))
      (agent-shell-viewport--show-buffer :shell-buffer shell))))

(defun agent-shell-studio-compat--viewport-name (shell)
  "Return the upstream name for SHELL's associated viewport."
  (concat (buffer-name shell) agent-shell-viewport--suffix))

(defun agent-shell-studio-compat--compose-draft-p ()
  "Whether the current viewport has a visible or saved compose draft."
  (or (and (derived-mode-p 'agent-shell-viewport-edit-mode) (not (string-blank-p (buffer-string))))
      (not (string-blank-p (or (map-elt agent-shell-viewport--compose-snapshot :content) "")))))

(defun agent-shell-studio-compat--pending-prompts ()
  "Return the current shell's prompt queue."
  (map-elt agent-shell--state :pending-prompts))

(defun agent-shell-studio-compat--set-pending-prompts (prompts)
  "Replace the current shell's pending queue.
Use PROMPTS as the new queue."
  (map-put! agent-shell--state :pending-prompts prompts))

(defun agent-shell-studio-compat--prompt-text (prompt)
  "Expand folded regions of PROMPT for reading, copying or editing."
  (substring-no-properties (agent-shell--expand-truncated-regions prompt)))

(defun agent-shell-studio-compat--edit-prompt (prompt)
  "Read an edited PROMPT using Agent Shell's prompt minibuffer."
  (agent-shell--prompt-queue-read :initial (agent-shell-studio-compat--prompt-text prompt)))

(defun agent-shell-studio-compat--restore-prompt (prompt)
  "Put PROMPT back in the current shell's input or Compose for editing."
  (let ((shell (current-buffer)))
    (if-let* ((start (agent-shell--prompt-input-start)))
        (progn
          (unless (string-blank-p (buffer-substring-no-properties start (point-max)))
            (user-error "Shell input already contains a draft"))
          (pop-to-buffer shell)
          (goto-char (point-max))
          (insert prompt))
      (when-let* ((view (agent-shell-studio-compat--viewport shell))
                  ((with-current-buffer view (agent-shell-studio-compat--compose-draft-p))))
        (user-error "Compose already contains a draft"))
      (unless (agent-shell-viewport--show-buffer :shell-buffer shell :append prompt :edit t)
        (user-error "Could not restore the queued prompt to Compose")))))

(defun agent-shell-studio-compat--steer-prompt (prompt)
  "Send PROMPT to the running turn after the queue picker has confirmed it."
  (agent-shell-experimental--send-steering :state agent-shell--state :prompt prompt))

(defun agent-shell-studio-compat--recover-viewport (shell)
  "Make this displaced viewport's draft editable without an owner named SHELL."
  (save-restriction
    (widen)
    (let* ((text (buffer-substring-no-properties (point-min) (point-max)))
           (parked (map-elt agent-shell-viewport--compose-snapshot :content))
           (parked (and (stringp parked) (not (string-blank-p parked))
                        (substring-no-properties parked)))
           (editing (and (derived-mode-p 'agent-shell-viewport-edit-mode) (not (string-blank-p text))))
           (name (format "*Recovered Agent draft: %s*" (buffer-name shell))))
      (when (and editing parked (not (equal text parked)))
        (with-current-buffer (generate-new-buffer name)
          (text-mode)
          (insert parked)
          (setq buffer-offer-save t)))
      (remove-hook 'kill-buffer-hook #'agent-shell-viewport--clean-up t)
      (text-mode)
      ;; Detach the viewport's rename hook before naming the recovery buffer.
      (rename-buffer name t)
      (setq buffer-read-only nil)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (if (and parked (not editing)) parked text)))
      (setq buffer-offer-save (and (or parked editing) t))
      (set-buffer-modified-p buffer-offer-save)
      (message "Previous Agent view retained as editable text in %s" (buffer-name)))))

(defun agent-shell-studio-compat--shell-draft-p ()
  "Whether unsent input could be lost by closing the current shell."
  (or (map-elt (agent-shell-studio-compat--state) :pending-prompts)
      (let ((start (or (and (markerp comint-accum-marker) (marker-position comint-accum-marker))
                       (when-let* ((display (get-buffer-process (current-buffer))))
                         (marker-position (process-mark display)))
                       ;; A constructor may fail before the display exists.
                       (point-min))))
        ;; Comint can recall read-only text into otherwise editable input.
        ;; Ignore those spans, not the entire input or Studio's temporary lock.
        (cl-loop for pos = start then end
                 while (< pos (point-max))
                 for end = (next-single-char-property-change pos 'read-only)
                 thereis (and (not (get-char-property pos 'read-only))
                              (not (string-blank-p (buffer-substring-no-properties pos end))))))))

(defun agent-shell-studio-compat--context-usage (buffer)
  "Return propertised context-usage string for BUFFER, or nil."
  (with-current-buffer buffer
    (when (and (bound-and-true-p agent-shell-show-context-usage-indicator)
               (fboundp 'agent-shell--format-number-compact)
               (fboundp 'agent-shell--context-usage-face))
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

(defun agent-shell-studio-compat--current-shell ()
  "Return the current shell or viewport's shell without prompting or creating."
  (agent-shell--current-shell))

(defun agent-shell-studio-compat--temporary-p (buffer)
  "Return the upstream temporary directory scheduled for cleanup in BUFFER."
  (and (boundp 'agent-shell--pending-directory-cleanup)
       (buffer-local-value 'agent-shell--pending-directory-cleanup buffer)))

(defun agent-shell-studio-compat--scratch-directory (buffer)
  "Return the known scratch directory of BUFFER, not the worker's cwd."
  (or (agent-shell-studio-compat--temporary-p buffer)
      (and (local-variable-p 'agent-shell-studio--temporary-directory buffer)
           (buffer-local-value 'agent-shell-studio--temporary-directory buffer))))

(defun agent-shell-studio-compat--launch-temporary (start &rest args)
  "Run temporary constructor START with ARGS in its allocated directory."
  (let ((shell (let ((agent-shell-cwd-function (lambda () (file-name-as-directory default-directory))))
                 (apply start args))))
    (when-let* ((dir (agent-shell-studio-compat--temporary-p shell)))
      ;; The older handshake calls the resolver after the constructor returns.
      (with-current-buffer shell (setq-local agent-shell-cwd-function (lambda () dir))))
    shell))

(defun agent-shell-studio-compat--observe-events (observer enable)
  "Install OBSERVER before upstream event delivery, or remove it unless ENABLE."
  (if enable
      (unless (advice-member-p observer 'agent-shell--emit-event)
        (advice-add 'agent-shell--emit-event :before observer))
    (advice-remove 'agent-shell--emit-event observer)))

(defun agent-shell-studio-compat--remote-output-p ()
  "Return non-nil if upstream command output honours remote file handlers."
  ;; No feature predicate exists for the file-handler argument to make-process.
  (and (boundp 'agent-shell--version) (version<= "0.98.2" agent-shell--version)))

(defun agent-shell-studio-compat--choose-target ()
  "Prompt for an existing shell when the frame does not identify a unique one."
  (agent-shell--read-shell-buffer :prompt "Send to shell: "))

(declare-function projectile-project-p "ext:projectile" ())
(declare-function projectile-project-root "ext:projectile" (&optional directory))

(defun agent-shell-studio-compat--file-root ()
  "Return the root used by the source buffer's project file picker."
  (or (and (bound-and-true-p projectile-mode)
           (fboundp 'projectile-project-p) (projectile-project-p)
           (projectile-project-root))
      (when-let* ((project (project-current nil))) (project-root project))
      default-directory))

(defun agent-shell-studio-compat--pick-file (target)
  "Choose a file in the source project and insert it into TARGET."
  (let ((root (agent-shell-studio-compat--file-root))
        (path (completing-read "Send file: " (agent-shell--project-files))))
    (when (string-empty-p path) (user-error "No file selected"))
    (unless (buffer-live-p target) (user-error "Selected shell has closed"))
    (agent-shell-insert
     :text (agent-shell--get-files-context
            :files (list (expand-file-name path root))
            :agent-cwd (with-current-buffer target (agent-shell-cwd)))
     :shell-buffer target)))

(defun agent-shell-studio-compat--call-with-target (command target shell-context)
  "Run upstream COMMAND with TARGET selected, inside TARGET if SHELL-CONTEXT."
  (let ((source (current-buffer))
        (resolver (symbol-function 'agent-shell--shell-buffer))
        (chooser (symbol-function 'agent-shell--read-shell-buffer))
        (file-context (symbol-function 'agent-shell--get-files-context))
        (first-lookup t))
    (cl-letf (((symbol-function 'agent-shell--shell-buffer)
               (lambda (&rest args)
                 (if (eq (current-buffer) source)
                     target
                   (apply resolver args))))
              ((symbol-function 'agent-shell--read-shell-buffer)
               (lambda (&rest args)
                 (if (and first-lookup
                          (memq (current-buffer) (list source target)))
                     (progn (setq first-lookup nil) target)
                   (apply chooser args))))
              ((symbol-function 'agent-shell--get-files-context)
               (lambda (&rest args)
                 (when (eq (current-buffer) source)
                   (setq args
                         (plist-put
                          args :files
                          (mapcar (lambda (file)
                                    (if (file-name-absolute-p file)
                                        file
                                      (expand-file-name file (agent-shell-studio-compat--file-root))))
                                  (plist-get args :files))))
                   (setq args
                         (plist-put args :agent-cwd
                                    (with-current-buffer target
                                      (agent-shell-cwd)))))
                 (apply file-context args))))
      (if shell-context
          (with-current-buffer target
            (call-interactively command))
        (call-interactively command)))))

(defun agent-shell-studio-compat--send (command target shell-context &optional display-target)
  "Run COMMAND with TARGET as its destination.
Keep the source current during context gathering.  If SHELL-CONTEXT is
non-nil, run in TARGET instead.  Upstream owns formatting and queueing.
DISPLAY-TARGET may handle a requested buffer display and return its window."
  (cond
   ((or (eq command 'agent-shell-send-other-file)
        (and (eq command 'agent-shell-send-file) current-prefix-arg))
    (agent-shell-studio-compat--pick-file target))
   (display-target
    ;; Upstream selects an already visible buffer before consulting its
    ;; display action.  Intercept the display request, not region gathering.
    (let ((display (symbol-function 'agent-shell--display-buffer)))
      (cl-letf (((symbol-function 'agent-shell--display-buffer)
                 (lambda (buffer) (or (funcall display-target buffer) (funcall display buffer)))))
        (agent-shell-studio-compat--call-with-target command target shell-context))))
   (t (agent-shell-studio-compat--call-with-target command target shell-context))))

(provide 'agent-shell-studio-compat)
;;; agent-shell-studio-compat.el ends here
