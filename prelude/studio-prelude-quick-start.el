;;; studio-prelude-quick-start.el --- First workspace and welcome buffer -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'button)
(require 'studio-prelude-sample)

(defconst studio-prelude--welcome-name "*Studio Quick Start*")
(defvar studio-prelude--sample-directory nil
  "Temporary directory owned by this Emacs process.")

(define-derived-mode studio-prelude-quick-start-mode special-mode "Studio Quick Start"
  "Read the Studio walkthrough and follow its actions."
  (setq-local truncate-lines nil
              word-wrap t
              left-margin-width 2
              cursor-type 'hbar))

(keymap-set studio-prelude-quick-start-mode-map "TAB" #'forward-button)
(keymap-set studio-prelude-quick-start-mode-map "<backtab>" #'backward-button)

(defun studio-prelude-quick-start-buffer ()
  "Return the prelude's read-only Quick Start buffer."
  (let ((buffer (get-buffer-create studio-prelude--welcome-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'studio-prelude-quick-start-mode)
        (studio-prelude-quick-start-mode)
        (let ((inhibit-read-only t))
          (insert "\n" (propertize "Studio Quick Start\n" 'face '(:inherit bold :height 1.4))
                  "\nExplore acme-api with a local, scripted agent.\n\n"
                  (propertize "Enter the workspace\n" 'face 'bold)
                  "  M-S     Focus the sidebar (usually Alt+Shift+S).\n"
                  "  ↑ / ↓   Choose acme-api.\n"
                  "  RET     Enter the project. Press RET again to read the agent’s reply.\n\n"
                  (propertize "Explore the change\n" 'face 'bold)
                  "  M-G     Inspect fix/refresh-race in Magit.\n"
                  "  M-E     Return to the editor.\n"
                  "  M-D     Browse the selected worktree in Dired.\n"
                  "  M-A     Visit the agent.\n"
                  "  M-T     Open the terminal.\n"
                  "  M-J     Find the chat (token) or its worktree and terminal (fix/ref).\n"
                  "  M-C     Toggle Compact view.\n\n"
                  "Switch views with M-1 Workspaces, M-2 Agents, M-3 Git, M-4 Terminals.\n"
                  "In the sidebar, ? lists shortcuts and ^ returns to projects.\n\n"
                  "Use TAB and RET to follow a link.\n")
          (insert-text-button "Open your own project" 'follow-link t
                              'action (lambda (_) (call-interactively #'agent-shell-studio-new-project)))
          (insert "    ")
          (insert-text-button "Read the Studio guide" 'follow-link t
                              'action (lambda (_) (find-file-read-only (expand-file-name "GUIDE.org" studio-prelude-root))))
          (insert "    ")
          (insert-text-button "Switch theme" 'follow-link t
                              'action (lambda (_) (studio-prelude-toggle-theme)))
          (insert "\n")
          (goto-char (point-min))
          (set-buffer-modified-p nil))))
    buffer))

(defun studio-prelude-quick-start ()
  "Reopen the Quick Start in the editor pane."
  (interactive)
  (let ((editor (agent-shell-studio-state--layout-window-for-role :editor)))
    (cond (editor (select-window editor))
          ((frame-parameter nil 'agent-shell-studio-selection) (agent-shell-studio-toggle-editor))
          ((window-dedicated-p) (other-window 1))))
  (switch-to-buffer (studio-prelude-quick-start-buffer)))

(defun studio-prelude--remove-sample ()
  "Remove only the sample directory created by this Emacs."
  (when (and studio-prelude--sample-directory (file-directory-p studio-prelude--sample-directory))
    (delete-directory studio-prelude--sample-directory t))
  (setq studio-prelude--sample-directory nil))

(defun studio-prelude--seed-agent (directory)
  "Start a local scripted conversation in DIRECTORY and submit its opening prompt."
  (let* ((buffer (let ((agent-shell-transcript-file-path-function nil)
                       (shell-maker-root-path studio-prelude--sample-directory))
                   (agent-shell-studio-compat--new-shell
                    directory (studio-prelude-sample-agent-config 'done "Studio Demo") t)))
         (submit (lambda ()
                   (with-current-buffer buffer
                     (shell-maker-submit :input "Fix the token refresh race in src/auth/session.py"))))
         subscription)
    (with-current-buffer buffer
      (setq-local shell-maker-root-path studio-prelude--sample-directory
                  agent-shell-transcript-file-path-function nil
                  agent-shell-inhibit-system-sleep nil))
    (if (agent-shell-studio-state--agent-shell-ready-p buffer)
        (funcall submit)
      (setq subscription
            (agent-shell-subscribe-to
             :shell-buffer buffer :event 'prompt-ready
             :on-event (lambda (_event)
                         (agent-shell-unsubscribe :subscription subscription)
                         (funcall submit)))))))

(defun studio-prelude-start ()
  "Open the local sample and show its sidebar beside the Quick Start."
  (unless studio-prelude--sample-directory
    (agent-shell-studio-global-mode 1)
    (setq studio-prelude--sample-directory (make-temp-file "studio-prelude-" t))
    ;; Agent Shell writes one automatic resume list for the entire Emacs.
    ;; A tour must never replace a previous run's real sessions with a
    ;; scripted agent in a checkout that disappears on exit.
    (when (boundp 'agent-shell--saved-sessions-file)
      (setq agent-shell--saved-sessions-file
            (expand-file-name "sessions.eld" studio-prelude--sample-directory)))
    (add-hook 'kill-emacs-hook #'studio-prelude--remove-sample 90)
    (let* ((sample (studio-prelude-sample-create studio-prelude--sample-directory))
           (checkout (plist-get sample :worktree)))
      (save-window-excursion
        (magit-status-setup-buffer checkout)
        (studio-prelude--seed-agent checkout))
      (when-let* ((welcome (get-buffer-window studio-prelude--welcome-name)))
        (set-window-parameter welcome 'agent-shell-studio-layout-role :editor))
      (unless (get-buffer-window agent-shell-studio-buffer-name)
        (save-selected-window (agent-shell-studio))))))

(provide 'studio-prelude-quick-start)
;;; studio-prelude-quick-start.el ends here
