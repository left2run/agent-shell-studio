;;; shot-scene.el --- Demo scene for Studio screenshots -*- lexical-binding: t; -*-

;;; Commentary:
;; Loaded by tools/shot into a disposable `emacs -Q' with a throwaway HOME.
;; Builds demo checkouts under STUDIO_SHOT_ROOT, starts real Claude Code and
;; Codex sessions without prompting them (or, with STUDIO_SHOT_AGENTS=fake,
;; scripted local agents from tools/shot_agent.py), opens Magit and the
;; sidebar, then writes
;; STUDIO_SHOT_ROOT/ready.  Load tools/shot-init.el (the test profile)
;; first.  Only the real agent processes see the real HOME (for their
;; logins); this Emacs, its slots and the demo checkouts stay disposable.

;;; Code:

(require 'cl-lib)
(require 'studio-prelude-sample)

(defvar studio-shot-root (file-name-as-directory (getenv "STUDIO_SHOT_ROOT")))
;; Inside the throwaway HOME so the sidebar abbreviates paths to ~/Code/...
(defvar studio-shot-work (expand-file-name "Code/" (getenv "HOME")))

;;;; Helpers used by tools/shot

(defun studio-shot-export (file)
  "Redisplay and write the selected frame to FILE as PNG."
  (message nil)
  (redisplay t)
  (let ((data (x-export-frames nil 'png)))
    (with-temp-file file
      (set-buffer-multibyte nil)
      (insert data)))
  file)

(defun studio-shot-sidebar-window ()
  "Return the sidebar window in the selected frame."
  (get-buffer-window agent-shell-studio-buffer-name))

(defun studio-shot-keys (keys)
  "Run KEYS (a `kbd' string) as if typed in the sidebar."
  (with-selected-window (or (studio-shot-sidebar-window)
                            (progn (agent-shell-studio-select) (studio-shot-sidebar-window)))
    (execute-kbd-macro (kbd keys)))
  (redisplay t)
  t)

(defun studio-shot-redraw ()
  "Drop the sidebar's render caches and redraw it."
  (when-let* ((buffer (get-buffer agent-shell-studio-buffer-name)))
    (with-current-buffer buffer
      (setq agent-shell-studio-card--cards-cache nil
            agent-shell-studio-card--last-rendered-key nil))
    (agent-shell-studio-refresh))
  (redisplay t))

(defun studio-shot-capture (stem variants)
  "Export the frame once per theme in VARIANTS to STEM-VARIANT.png.
Restore the theme that was active before.  Return the files written."
  (let ((before (studio-shot-theme-variant)))
    (prog1 (mapcar (lambda (variant)
                     (studio-shot-load-theme variant)
                     (studio-shot-redraw)
                     (studio-shot-export (format "%s-%s.png" stem variant)))
                   variants)
      (when (and before (not (eq before (car (last variants)))))
        (studio-shot-load-theme before)
        (studio-shot-redraw)))))

(defun studio-shot-reload ()
  "Reload Studio's source files from the checkout and redraw the sidebar."
  (dolist (file (directory-files studio-shot-studio t "\\`agent-shell-studio.*\\.el\\'"))
    (unless (string-match-p "-\\(autoloads\\|pkg\\)\\.el\\'" file)
      (load file nil t t)))
  (studio-shot-redraw)
  t)

;;;; Demo checkouts

(defun studio-shot--build-checkouts ()
  "Create the demo checkouts and return their directories."
  (let ((api (studio-prelude-sample-create studio-shot-work))
        (site (studio-prelude-sample-repo
               studio-shot-work "website"
               '(("index.html" . "<h1>Acme</h1>\n") ("CHANGELOG.md" . ""))
               '("Landing page copy" "Dark mode")))
        (notes (file-name-as-directory (expand-file-name "notes" studio-shot-work))))
    (studio-prelude-sample-write site "index.html" "<h1>Acme</h1>\n<p>Ship faster.</p>\n")
    (make-directory notes t)
    (studio-prelude-sample-write notes "todo.org" "* TODO Write release notes\n")
    (append api (list :site site :notes notes))))

;;;; Demo agents

(defun studio-shot--wait (predicate &optional seconds)
  "Wait up to SECONDS for PREDICATE."
  (let ((deadline (+ (float-time) (or seconds 10))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (funcall predicate)))

(defun studio-shot--real-config (kind)
  "Return the stock Agent Shell config for KIND, `claude' or `codex'."
  (pcase kind
    ('claude (agent-shell-anthropic-make-claude-code-config))
    ('codex (agent-shell-openai-make-codex-config))))

;; Real agents need the real HOME (logins, mise shims), unlike this Emacs.
(let ((env (delq nil (mapcar (lambda (var)
                               (when-let* ((value (getenv (concat "STUDIO_SHOT_REAL_" var))))
                                 (concat var "=" value)))
                             '("HOME" "XDG_CONFIG_HOME" "XDG_CACHE_HOME"
                               "XDG_STATE_HOME" "XDG_DATA_HOME")))))
  (setq agent-shell-anthropic-claude-environment env
        agent-shell-openai-codex-environment env))
(when-let* ((command (getenv "STUDIO_SHOT_CLAUDE_ACP")))
  (setq agent-shell-anthropic-claude-acp-command (list command)))
(when-let* ((command (getenv "STUDIO_SHOT_CODEX_ACP")))
  (setq agent-shell-openai-codex-acp-command (list command)))

(defun studio-shot--start-agent (spec)
  "Start the agent described by SPEC, a plist, without waiting for it."
  (let ((default-directory (plist-get spec :dir)))
    (agent-shell-studio-compat--start
     :config (if (plist-get spec :mode)
                 (studio-prelude-sample-agent-config (plist-get spec :mode) (plist-get spec :name)
                                                    (getenv "STUDIO_SHOT_PYTHON"))
               (studio-shot--real-config (plist-get spec :kind)))
     :session-strategy 'new :new-session t :no-focus t)))

(defun studio-shot--agents (specs)
  "Start the agents in SPECS together, then label and prompt each one.
Only scripted agents (with :mode) are prompted."
  (let ((buffers (mapcar #'studio-shot--start-agent specs)))
    (unless (studio-shot--wait
             (lambda () (seq-every-p #'agent-shell-studio-state--agent-shell-ready-p buffers))
             (string-to-number (or (getenv "STUDIO_SHOT_AGENT_TIMEOUT") "90")))
      (error "Agents did not start: %s"
             (mapconcat #'buffer-name
                        (seq-remove #'agent-shell-studio-state--agent-shell-ready-p buffers) ", ")))
    (cl-mapc (lambda (spec buffer)
               (with-current-buffer buffer
                 (setq-local agent-shell-studio-agent--label (plist-get spec :label))
                 (when (plist-get spec :prompt)
                   (shell-maker-submit :input (plist-get spec :prompt)))))
             specs buffers)
    buffers))

(defun studio-shot--agent-specs (dirs)
  "Return the agents to start in DIRS, per STUDIO_SHOT_AGENTS."
  (let ((api (plist-get dirs :api)) (worktree (plist-get dirs :worktree))
        (site (plist-get dirs :site)) (notes (plist-get dirs :notes)))
    (if (equal (getenv "STUDIO_SHOT_AGENTS") "fake")
        `((:dir ,worktree :mode done :name "Claude Code" :label "Refresh race"
           :prompt "Fix the token refresh race in src/auth/session.py")
          (:dir ,api :mode working :name "Codex" :label "Healthz latency"
           :prompt "Why is /healthz slow under load?")
          (:dir ,site :mode permission :name "Claude Code" :label "Publish site"
           :prompt "Push the dark mode branch")
          (:dir ,notes :mode done :name "Gemini" :prompt "Draft the release notes"))
      `((:dir ,worktree :kind claude :label "Refresh race")
        (:dir ,api :kind codex :label "Healthz latency")
        (:dir ,site :kind claude)
        (:dir ,notes :kind codex)))))

;;;; Scene

(setq agent-shell-session-strategy 'new
      agent-shell-cwd-function nil
      agent-shell-prefer-viewport-interaction nil
      agent-shell-transcript-file-path-function nil
      agent-shell-show-welcome-message nil
      shell-maker-prompt-before-killing-buffer nil
      agent-shell-studio-state-directory (expand-file-name "slots/" studio-shot-root)
      magit-no-message '("Turning on magit-auto-revert-mode"))

(defun studio-shot-build-scene ()
  "Populate the frame with demo workspaces, agents and the sidebar."
  (agent-shell-studio-global-mode 1)
  (let* ((dirs (studio-shot--build-checkouts))
         (api (plist-get dirs :api))
         (worktree (plist-get dirs :worktree)))
    (studio-shot--agents (studio-shot--agent-specs dirs))
    (dolist (dir (list api worktree (plist-get dirs :site)))
      (save-window-excursion (magit-status-setup-buffer dir)))
    (find-file (expand-file-name "src/auth/session.py" worktree))
    (delete-other-windows)
    (agent-shell-studio)
    ;; Let asynchronous transcripts and Git status settle, then enter the worktree.
    (studio-shot--wait (lambda () nil) 1.5)
    (with-selected-window (studio-shot-sidebar-window)
      (agent-shell-studio--select worktree (studio-shot--buffer-in worktree (agent-shell-buffers)) t)
      (agent-shell-studio-activate)
      (agent-shell-studio--select worktree (studio-shot--buffer-in worktree (magit-mode-get-buffers))))
    (studio-shot--wait (lambda () nil) 1)
    (message nil)
    (redisplay t)))

(defun studio-shot--buffer-in (dir buffers)
  "Return the first of BUFFERS whose directory is DIR."
  (seq-find (lambda (b)
              (with-current-buffer b
                (and (equal default-directory dir)
                     (or (not (derived-mode-p 'magit-mode))
                         (derived-mode-p 'magit-status-mode)))))
            buffers))

(defun studio-shot--start ()
  "Build the scene and signal readiness."
  (condition-case err
      (progn (studio-shot-build-scene)
             (with-temp-file (expand-file-name "ready" studio-shot-root) (insert "ok\n")))
    (error
     (with-temp-file (expand-file-name "ready" studio-shot-root)
       (insert (format "error: %S\n" err))))))

(add-hook 'emacs-startup-hook (lambda () (run-with-timer 0.3 nil #'studio-shot--start)))

;;; shot-scene.el ends here
