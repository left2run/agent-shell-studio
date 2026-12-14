;;; studio-prelude-agents.el --- Agent Shell sessions and prompts -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Agent settings, profile storage and prompt animation for Prelude.

;;; Code:

(require 'agent-shell)
(require 'agent-shell-chat-mode)
(require 'agent-shell-openai)
(require 'agent-shell-anthropic)
(add-to-list 'load-path (expand-file-name "lib" (file-name-directory load-file-name)))
(require 'agent-shell-spinner)

;;; Providers

;; Use the CLI logins and adapters on PATH.  All other registered
;; providers stay available.  To skip the chooser, put this in local.el
;; (setq agent-shell-preferred-agent-config 'codex)
(setq agent-shell-preferred-agent-config nil
      agent-shell-openai-codex-acp-command '("codex-acp")
      agent-shell-openai-authentication (agent-shell-openai-make-authentication :login t)
      agent-shell-anthropic-claude-acp-command '("claude-agent-acp")
      agent-shell-anthropic-authentication (agent-shell-anthropic-make-authentication :login t))

;;; Conversations

(setq agent-shell-session-strategy 'prompt           ; Offer previous sessions.
      agent-shell-session-restore-verbosity 'first-last
      agent-shell-prefer-viewport-interaction nil    ; Type in the chat pane.
      agent-shell-chat-mode-enabled t
      agent-shell-persistent-prompt-enabled t
      agent-shell-file-completion-enabled t          ; @ for project files.
      agent-shell-command-completion-enabled t       ; / for agent commands.
      agent-shell-prompt-queue-merge t)               ; Send follow-ups together.

;; Session ID and context usage stay visible alongside the conversation.
(setq agent-shell-header-style (if (display-graphic-p) 'graphical 'text)
      agent-shell-show-session-id t
      agent-shell-show-context-usage-indicator 'detailed
      agent-shell-show-busy-indicator t
      agent-shell-busy-indicator-frames 'wide)

;;; Storage and screenshots

(defun studio-prelude--cache-in-profile (original &rest components)
  "Call ORIGINAL with COMPONENTS using the profile's Agent Shell cache."
  ;; Terminals and external providers keep their normal cache directories.
  (with-environment-variables (("XDG_CACHE_HOME" (locate-user-emacs-file "cache")))
    (apply original components)))

(advice-add 'agent-shell-cache-dir :around #'studio-prelude--cache-in-profile)

(defun studio-prelude-agent-directory (subdir)
  "Keep SUBDIR in the profile even when the checkout is removed.
A short path hash separates checkouts with the same directory name."
  (let* ((dir (directory-file-name (expand-file-name (agent-shell-cwd))))
         (name (format "%s-%s" (file-name-nondirectory dir)
                       (substring (secure-hash 'sha256 dir) 0 10))))
    (file-name-concat (locate-user-emacs-file "agent-shell/") name subdir)))

;; Transcripts and screenshots go here instead of changing .gitignore.
;; Set the transcript function to nil to disable saving conversations.
(setq agent-shell-dot-subdir-function #'studio-prelude-agent-directory
      agent-shell-transcript-file-path-function #'agent-shell--default-transcript-file-path)

;; Use a native region picker on Wayland when installed.  Elsewhere keep
;; Agent Shell's platform command (screencapture on macOS, import on X11).
(when (and (getenv "WAYLAND_DISPLAY") (executable-find "grim") (executable-find "slurp"))
  (setq agent-shell-screenshot-command
        '("sh" "-c" "box=$(slurp) && test -n \"$box\" && exec grim -g \"$box\" \"$1\""
          "agent-shell-screenshot")))

;;; Prompt animation

;; C-c S s previews the available presets.  Repeat controls how many
;; heartbeats each frame lasts.  Fixed sizing keeps the prompt still.
(setq agent-shell-spinner-frame-repeat 2
      agent-shell-spinner-fixed-size t)
(let ((inhibit-message t) (message-log-max nil))
  (agent-shell-spinner-set "AI goes brrrr"))

;;; Optional inline diagrams

;; Leave Mermaid as source in text frames and without the local CLI.
;; No browser or Node packages are downloaded by this integration.
(require 'agent-shell-mermaid)
(setq agent-shell-mermaid-command "mmdc"
      agent-shell-mermaid-theme 'auto
      agent-shell-mermaid-width-ratio 0.9
      agent-shell-mermaid-timeout 60)
(when (and (display-graphic-p) (image-type-available-p 'png)
           (executable-find agent-shell-mermaid-command))
  (agent-shell-mermaid-mode 1))

(provide 'studio-prelude-agents)
;;; studio-prelude-agents.el ends here
