;;; agent-shell-studio-menu.el --- Sidebar context menus -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Each kind of sidebar tab has an editable menu keymap.  Extensions can also
;; adjust a single popup and read the clicked target from their commands.

;;; Code:

(require 'agent-shell-studio-model)
(require 'agent-shell-studio-picker)
(require 'mouse)

(defvar agent-shell-studio-menu-context nil
  "Target of the current Studio popup, also bound while its command runs.
The plist has :kind (workspace, agent, git, terminal or background), the sidebar
:window, :workspace-id, :directory, and :buffer.  A Git
tab has a checkout directory even before it has a Magit buffer.  A
virtual workspace header has no directory.  Agent contexts also have a
:status string and workspace contexts have :dismissible.")

(defvar agent-shell-studio-menu-functions nil
  "Functions called with (MENU CONTEXT) before a sidebar popup opens.
MENU is a fresh copy of the keymap for the clicked target.  Modify it
with normal keymap operations.  CONTEXT is `agent-shell-studio-menu-context'.")

(defun agent-shell-studio-menu--map (title items)
  "Build a menu named TITLE from ITEMS in display order."
  (let ((map (make-sparse-keymap title)))
    (dolist (item items map)
      (define-key-after map (vector (car item)) (cons 'menu-item (cdr item))))))

(defvar agent-shell-studio-menu-workspace-map
  (agent-shell-studio-menu--map
   "Workspace"
   '((new-agent "New agent…" agent-shell-studio-new-shell)
     (rename "Rename workspace…" agent-shell-studio-rename-workspace)
     (promote "Move workspace to top" agent-shell-studio-promote-project)
     (dismiss "Dismiss workspace" agent-shell-studio-dismiss-workspace
              :enable (plist-get agent-shell-studio-menu-context :dismissible))))
  "Menu keymap for workspace headers.")

(defvar agent-shell-studio-menu-agent-map
  (agent-shell-studio-menu--map
   "Agent"
   '((rename "Rename agent…" agent-shell-studio-rename)
     (queue "Manage prompt queue…" agent-shell-studio-manage-queue
            :enable (member (plist-get agent-shell-studio-menu-context :status) '("Ready" "Working" "Waiting")))
     (model "Change model…" agent-shell-studio-set-model
            :enable (member (plist-get agent-shell-studio-menu-context :status) '("Ready" "Working" "Waiting")))
     (separator "--")
     (interrupt "Interrupt agent" agent-shell-studio-interrupt
                :enable (member (plist-get agent-shell-studio-menu-context :status) '("Working" "Waiting")))
     (restart "Restart agent" agent-shell-studio-restart-shell)
     (stop "Stop agent…" agent-shell-studio-kill
           :enable (not (member (plist-get agent-shell-studio-menu-context :status)
                                '("Killed" "Failed" "Stopping" "Display closed"))))))
  "Menu keymap for Agent tabs.")

(defvar agent-shell-studio-menu-git-map
  (agent-shell-studio-menu--map
   "Git"
   '((status "Open Magit status" agent-shell-studio-magit-status)
     (new-agent "New agent in this checkout…" agent-shell-studio-new-shell)
     (separator "--")
     (branch "Branch…" agent-shell-studio-branch)
     (fetch "Fetch…" agent-shell-studio-fetch)
     (pull "Pull…" agent-shell-studio-pull)
     (push "Push…" agent-shell-studio-push)))
  "Menu keymap for Git tabs, including unopened checkouts.")

(defun agent-shell-studio-menu-open-terminal ()
  "Visit the terminal targeted by the current Studio menu."
  (interactive)
  (agent-shell-studio--jump-activate
   (current-buffer) (cons (plist-get agent-shell-studio-menu-context :directory)
                          (plist-get agent-shell-studio-menu-context :buffer)) t))

(defvar agent-shell-studio-menu-terminal-map
  (agent-shell-studio-menu--map
   "Terminal" '((open "Focus terminal" agent-shell-studio-menu-open-terminal)))
  "Menu keymap for open terminal tabs.")

(defvar agent-shell-studio-menu-background-map
  (agent-shell-studio-menu--map
   "Studio"
   '((jump "Jump to tab…" agent-shell-studio-jump)
     (open "Open directory…" agent-shell-studio-new-project)
     (refresh "Refresh sidebar" agent-shell-studio-refresh-full)
     (help "Toggle shortcut help" agent-shell-studio-card-toggle-help)))
  "Menu keymap for section headings, help and empty sidebar space.")

(defvar agent-shell-studio-menu--bindings
  (let ((map (make-sparse-keymap)))
    (dolist (key '([down-mouse-3] [menu] [S-f10]))
      (define-key map key #'agent-shell-studio-context-menu))
    (define-key map [mouse-3] #'ignore)
    (when (featurep 'w32)
      (define-key map [apps] #'agent-shell-studio-context-menu))
    (when (featurep 'ns)
      (define-key map [C-down-mouse-1] #'agent-shell-studio-context-menu)
      (define-key map [C-mouse-1] #'ignore))
    map)
  "Sidebar bindings shared with the local override for Context Menu mode.")

(defun agent-shell-studio-menu--target (window pos)
  "Identify the sidebar row at POS in WINDOW without moving point."
  (let* ((row (and (integer-or-marker-p pos)
                   (save-excursion (goto-char pos) (line-beginning-position))))
         (id (and row (or (get-text-property row 'agent-shell-studio-workspace-id)
                          (agent-shell-studio-card--mouse-target-id row))))
         (agent (and id (get-text-property row 'agent-shell-studio-shell)))
         (terminal (and id (get-text-property row 'agent-shell-studio-terminal)))
         (git (and id (get-text-property row 'agent-shell-studio-magit))))
    (list :kind (cond (agent 'agent) (git 'git) (terminal 'terminal) (id 'workspace) (t 'background))
          :workspace-id (unless terminal id) :window window :buffer (or agent terminal (and (bufferp git) git))
          :directory (and (agent-shell-studio--git-placeholder-p git) (cadr git)))))

(defun agent-shell-studio-menu--resolve (target)
  "Resolve TARGET against current sidebar entries, including after a refresh."
  (let* ((id (plist-get target :workspace-id))
         (buffer (plist-get target :buffer))
         (fields (cdr (assoc id agent-shell-studio-card--entries))))
    (when (and id (not fields) (not (eq (plist-get target :kind) 'terminal)))
      (user-error "This workspace has closed"))
    (pcase (plist-get target :kind)
      ('terminal
       (unless (agent-shell-studio-terminal-buffer-p buffer)
         (user-error "This terminal has closed"))
       (let ((dir (agent-shell-studio-terminal-launch-directory buffer)))
         (setf (plist-get target :directory) (or dir (buffer-local-value 'default-directory buffer))
               (plist-get target :workspace-id) (and dir (agent-shell-studio--family-id dir)))))
      ('workspace
       (setf (plist-get target :directory)
             (unless (agent-shell-studio--virtual-workspace-p id)
               (or (agent-shell-studio-repository-representative id) id))
             (plist-get target :dismissible)
             (not (or (agent-shell-studio--workspace-row-shells fields)
                      (agent-shell-studio--workspace-row-magits fields)))))
      ('agent
       (let ((row (seq-find (lambda (item) (eq buffer (agent-shell-studio--shell-row-buffer item)))
                            (agent-shell-studio--workspace-row-shells fields))))
         (unless (and row (buffer-live-p buffer)) (user-error "This agent tab has closed"))
         (setf (plist-get target :directory) (agent-shell-studio--buffer-dir buffer)
               (plist-get target :status) (substring-no-properties (agent-shell-studio--shell-row-status row)))))
      ('git
       (let* ((dir (plist-get target :directory))
              (row (seq-find (lambda (item)
                               (if dir
                                   (agent-shell-studio--same-checkout-p dir (agent-shell-studio--git-row-checkout item))
                                 (eq buffer (agent-shell-studio--git-row-buffer item))))
                             (agent-shell-studio--workspace-row-git-children fields))))
         (unless row (user-error "This Git tab has closed"))
         (let ((current (agent-shell-studio--git-row-buffer row)))
           (setf (plist-get target :buffer) (and (buffer-live-p current) current)
                 (plist-get target :directory) (agent-shell-studio--git-row-checkout row))))))
    target))

(defun agent-shell-studio-context-menu (&optional event)
  "Open the Studio menu for mouse EVENT, or the row at point."
  (interactive (list (when (mouse-event-p last-input-event) last-input-event)))
  (let* ((start (and event (event-start event)))
         (window (if start (posn-window start) (selected-window)))
         (pos (if start (posn-point start) (window-point window)))
         (sidebar (window-buffer window)))
    (with-current-buffer sidebar
      (unless (derived-mode-p 'agent-shell-studio-mode) (user-error "Use this menu in the Studio sidebar"))
      (let* ((agent-shell-studio-menu-context
              (agent-shell-studio-menu--resolve (agent-shell-studio-menu--target window pos)))
             (menu (copy-keymap
                    (pcase (plist-get agent-shell-studio-menu-context :kind)
                      ('workspace agent-shell-studio-menu-workspace-map)
                      ('agent agent-shell-studio-menu-agent-map)
                      ('git agent-shell-studio-menu-git-map)
                      ('terminal agent-shell-studio-menu-terminal-map)
                      (_ agent-shell-studio-menu-background-map)))))
        (run-hook-with-args 'agent-shell-studio-menu-functions menu agent-shell-studio-menu-context)
        (when-let* ((choice (x-popup-menu (or event (popup-menu-normalize-position (posn-at-point pos window))) menu))
                    (command (lookup-key menu (vconcat choice)))
                    ((commandp command)))
          (unless (and (window-live-p window) (eq (window-buffer window) sidebar))
            (user-error "The Studio sidebar has closed"))
          (setq agent-shell-studio-menu-context (agent-shell-studio-menu--resolve agent-shell-studio-menu-context))
          (let ((last-command-event (car (last choice))))
            (call-interactively command)))))))

(provide 'agent-shell-studio-menu)
;;; agent-shell-studio-menu.el ends here
