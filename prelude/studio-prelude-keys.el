;;; studio-prelude-keys.el --- Keyboard shortcuts and menus -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Global shortcuts and menus for the Prelude profile.

;;; Code:

(require 'transient)
(require 'studio-prelude-workspace)
(require 'studio-prelude-agents)

;;; Studio, including Ghostel's terminal input modes

(defconst studio-prelude-pane-bindings
  '(("M-S" . agent-shell-studio)
    ("M-J" . agent-shell-studio-jump)
    ("M-C" . agent-shell-studio-toggle-compact)
    ("M-A" . agent-shell-studio-toggle-agent-shell)
    ("M-E" . agent-shell-studio-toggle-editor)
    ("M-D" . agent-shell-studio-toggle-dired)
    ("M-G" . agent-shell-studio-toggle-magit)
    ("M-T" . agent-shell-studio-toggle-terminal)))

(dolist (binding studio-prelude-pane-bindings)
  (keymap-global-set (car binding) (cdr binding))
  (keymap-set ghostel-mode-map (car binding) (cdr binding))
  (keymap-set ghostel-char-mode-map (car binding) (cdr binding)))
;; Rebuild Ghostel's semi-char map through its option setter.
(setopt ghostel-keymap-exceptions
        (delete-dups (append (mapcar #'car studio-prelude-pane-bindings)
                             ghostel-keymap-exceptions)))

;;; Global and per-workspace layouts

(keymap-global-set "C-c l n" #'agent-shell-studio-state-layout-next)
(keymap-global-set "C-c l p" #'agent-shell-studio-state-layout-prev)
(keymap-global-set "C-c l l" #'agent-shell-studio-state-layout-set)
(keymap-global-set "C-c l L" #'agent-shell-studio-set-layout)
(dotimes (index (min 9 (length agent-shell-studio-state-layout-presets)))
  (let ((preset index))
    (keymap-global-set (format "C-c l %d" (1+ preset))
                       (lambda () (interactive) (agent-shell-studio-state-layout-set preset)))))

;; Confirm a normal C-x C-c exit.  Answer n to keep working.
(setq confirm-kill-emacs #'y-or-n-p)

;;; Helm

(keymap-global-set "M-x" #'helm-M-x)
(keymap-global-set "M-P" #'helm-M-x)
(keymap-global-set "C-x b" #'helm-mini)
(keymap-global-set "M-y" #'helm-show-kill-ring)
(keymap-global-set "C-x C-f" #'helm-find-files)
(keymap-global-set "C-c h" #'helm-command-prefix)
(keymap-set helm-map "<tab>" #'helm-execute-persistent-action)
(keymap-set helm-map "C-i" #'helm-execute-persistent-action)
(keymap-set helm-map "C-z" #'helm-select-action)

;;; Agent Shell

(defun studio-prelude--in-checkout (function &rest args)
  "Use the selected checkout for FUNCTION with ARGS from Studio buffers.
The dashboard and sidebar have no file of their own.  Elsewhere keep
the current file or shell's project."
  (let ((default-directory
         (or (and (derived-mode-p 'agent-shell-studio-mode 'studio-prelude-quick-start-mode)
                  (agent-shell-studio--checkout-directory (agent-shell-studio-current-selection)))
             default-directory)))
    (apply function args)))

(defun studio-prelude-new-agent ()
  "Start a fresh conversation in the selected workspace or current project."
  (interactive)
  (if (or (derived-mode-p 'agent-shell-studio-mode)
          (agent-shell-studio-current-selection))
      (agent-shell-studio-new-shell)
    (let ((agent-shell-session-strategy 'new))
      (agent-shell-new-shell))))

(defun studio-prelude-resume-agent ()
  "Ask for a previous session in the current project.
Agent Shell snapshots the strategy at launch, including for async pickers."
  (interactive)
  (let ((agent-shell-session-strategy 'prompt))
    (agent-shell-new-shell)))

(defun studio-prelude--in-agent (function &rest args)
  "Run a menu action FUNCTION with ARGS in the selected conversation.
Transient applies this to interactive argument readers, too.  Keep the
originating buffer for Send actions so regions and file names survive."
  (let ((shell (cond ((derived-mode-p 'agent-shell-studio-mode)
                      (agent-shell-studio--require-shell))
                     ((agent-shell-studio-compat--current-shell))
                     ((agent-shell-studio-state--layout-agent-shell-buffer))
                     ((plist-get (agent-shell-studio-current-selection) :agent-buffer)))))
    (unless (buffer-live-p shell)
      (user-error "Select an agent with M-J first"))
    (with-current-buffer shell (apply function args))))

;; Keep the six groups short enough for an 80-column terminal.  Each
;; suffix is also a shortcut, e.g. C-c s r sends the current region.
(transient-define-prefix studio-prelude-agent-menu ()
  "Agent Shell commands for the active workspace."
  [["Send"
    ("f" "File"            agent-shell-studio-state-send-file-to-layout-agent-shell)
    ("F" "Other file"      agent-shell-studio-state-send-other-file-to-layout-agent-shell)
    ("s" "Screenshot"      agent-shell-studio-state-send-screenshot-to-layout-agent-shell)
    ("S" "Clipboard image" agent-shell-studio-state-send-clipboard-image-to-layout-agent-shell)
    ("r" "Region"          agent-shell-studio-state-send-region-to-layout-agent-shell)
    ("d" "Context at point" agent-shell-studio-state-send-dwim-to-layout-agent-shell)
    ("i" "Shell output"    agent-shell-studio-state-send-shell-output-to-layout-agent-shell)]
   ["Sessions"
    ("o" "Other buffer"    agent-shell-other-buffer)
    ("n" "New shell"       studio-prelude-new-agent)
    ("p" "Resume session"  studio-prelude-resume-agent :advice studio-prelude--in-checkout)
    ("N" "Temporary shell" agent-shell-new-temp-shell)
    ("D" "Downloads shell" agent-shell-studio-new-downloads-shell)
    ("w" "Worktree shell"  agent-shell-new-worktree-shell :advice studio-prelude--in-checkout)
    ("W" "Relocate"        agent-shell-studio-relocate)]
   ["Conversation"
    :advice* studio-prelude--in-agent
    ("c" "Compose"         agent-shell-prompt-compose)
    ("Y" "Copy last output" agent-shell-studio-state-copy-layout-agent-last-output)
    ("t" "Transcript"      agent-shell-open-transcript)
    ("y" "Copy session ID" agent-shell-copy-session-id)
    ("e" "Reload"          agent-shell-reload)
    ("k" "Fork"            agent-shell-fork)
    ("K" "Restart"         agent-shell-restart)
    ("I" "Interrupt"       agent-shell-interrupt)]]
  [["Queue and prompt"
    ("q" "Manage queue"    agent-shell-studio-manage-queue)
    ("!" "Steer turn"      agent-shell-studio-state-steer-layout-agent-shell)
    ("Q" "Queue prompt"    agent-shell-prompt-queue :advice* studio-prelude--in-agent)
    ("R" "Resume queue"    agent-shell-prompt-queue-resume :advice* studio-prelude--in-agent)
    ("X" "Remove queued"   agent-shell-prompt-queue-remove :advice* studio-prelude--in-agent)
    ("." "Prompt spinner"  agent-shell-spinner-set)
    ("," "Spinner sizing"  agent-shell-spinner-toggle-fixed-size)]
   ["Settings"
    ("m" "Model"           agent-shell-set-session-model :advice* studio-prelude--in-agent)
    ("M" "Mode"            agent-shell-set-session-mode :advice* studio-prelude--in-agent)
    ("C" "Cycle mode"      agent-shell-cycle-session-mode :advice* studio-prelude--in-agent)
    ("T" "Thought level"   agent-shell-set-session-thought-level :advice* studio-prelude--in-agent)
    ("O" "Option"          agent-shell-set-session-config-option :advice* studio-prelude--in-agent)
    ("P" "Codex planning"  agent-shell-studio-state-toggle-codex-planning)
    ("v" "Refresh viewport" agent-shell-viewport-refresh
     :if (lambda () (derived-mode-p 'agent-shell-viewport-view-mode 'agent-shell-viewport-edit-mode)))]
   ["Diagnostics"
    ("u" "Usage"           agent-shell-show-usage :advice* studio-prelude--in-agent)
    ("l" "Logging"         agent-shell-toggle-logging)
    ("g" "Reset logs"      agent-shell-reset-logs)
    ("V" "Traffic"         agent-shell-view-traffic :advice* studio-prelude--in-agent)
    ("E" "Export traffic"  agent-shell-studio-state-save-layout-agent-traffic)
    ("L" "ACP logs"        agent-shell-view-acp-logs :advice* studio-prelude--in-agent)
    ("a" "Version"         agent-shell-version)]])

;; Keep mode-local C-c C-s commands, including Agent Shell's session settings.
(keymap-global-set "C-c s" #'studio-prelude-agent-menu)
(keymap-global-set "C-c C-s" #'agent-shell)
(keymap-global-set "C-c S" agent-shell-spinner-prefix-map)

;;; Magit

(defun studio-prelude-magit-commit-smart ()
  "Draft a commit from the active region or Agent Shell code block.
Always open the editor for review.  With neither, show the commit menu."
  (interactive)
  (let ((msg (cond
              ((use-region-p)
               (prog1 (buffer-substring-no-properties
                       (region-beginning) (region-end))
                 (deactivate-mark)))
              ((agent-shell-markdown-source-block-at-point)))))
    (if msg
        (magit-commit-create (list "--edit" "-m" (string-trim msg)))
      (magit-commit))))

(transient-define-prefix studio-prelude-git-menu ()
  "Magit commands, including commits from a draft in Agent Shell."
  [["Status"
    :advice* studio-prelude--in-checkout
    ("s" "Status"      magit-status)
    ("g" "Status"      magit-status)
    ("d" "Diff"        magit-diff-dwim)
    ("b" "Blame"       magit-blame)
    ("f" "File"        magit-file-dispatch)]
   ["History"
    :advice* studio-prelude--in-checkout
    ("l" "Log current" magit-log-current)
    ("L" "Log all"     magit-log-all)]
   ["Actions"
    :advice* studio-prelude--in-checkout
    ("c" "Commit"      studio-prelude-magit-commit-smart)
    ("p" "Push"        magit-push)
    ("F" "Pull"        magit-pull)
    ("r" "Rebase"      magit-rebase)
    ("S" "Stash"       magit-stash)]])

(keymap-global-set "C-c g" #'studio-prelude-git-menu)
(keymap-global-set "C-c C-g" #'magit-status)

(provide 'studio-prelude-keys)
;;; studio-prelude-keys.el ends here
