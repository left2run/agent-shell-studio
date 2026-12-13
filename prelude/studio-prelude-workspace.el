;;; studio-prelude-workspace.el --- Studio and its panes -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; This file lists Studio's options explicitly, including the ones that
;; match the library defaults.  Change a value here or override it in
;; local.el in your profile.  Press C-h v on any option for its full docs.

;;; Code:

(require 'agent-shell-studio)
(require 'ghostel)
(require 'nerd-icons)

;;; Sidebar and jump picker

;; Width is in columns.  Studio caps it on small frames.  Leave three
;; columns of inset before the sub-panel and two more before its text.
(setq agent-shell-studio-side 'left
      agent-shell-studio-width 55
      agent-shell-studio-collapse-others t  ; Expand one project at a time.
      agent-shell-studio-subtab-indent 5
      agent-shell-studio-row-spacing 0.3   ; Fraction of one line.
      agent-shell-studio-card-scroll-step 3 ; Lines per wheel step.
      agent-shell-studio-downloads-directory (expand-file-name "~/Downloads/"))

;; Seconds between sidebar updates and background Git status scans.
(setq agent-shell-studio-refresh-interval 2
      agent-shell-studio-worktree-status-interval 10)

;; M-J groups agents, projects, Git worktrees and terminals across projects.
;; Set split-by-type to nil to keep each project's tabs together.
(setq agent-shell-studio-jump-use-helm t
      agent-shell-studio-jump-split-by-type t)

;;; Layouts

;; The first preset opens by default.  C-c l 1 through C-c l 8 follow
;; this order.  A split gives its first child the indicated percentage
;; (half if omitted).  Hidden panes give their space to their sibling.
;;
;; Stacked, with all five panes open (sidebar excluded)
;;
;;     35%           35%          30%
;; +-----------+------------+-----------+
;; |           | Editor     | Magit     |
;; | Agent     +------------+-----------+
;; |           | Dired      | Terminal  |
;; +-----------+------------+-----------+
;;
;; M-D opens Dired under the editor.  C-c l L overrides the layout
;; for one project without changing this list.
(setq agent-shell-studio-state-layout-presets
      '(("Stacked" . (left-right 70
                                 (left-right 50 :agent-shell (top-bottom :editor :dired))
                                 (top-bottom :magit :terminal)))
        ("Columns" . (left-right (left-right :agent-shell (left-right :editor :dired))
                                 (left-right :magit :terminal)))
        ("Rows" . (top-bottom (top-bottom :agent-shell (top-bottom :editor :dired))
                              (top-bottom :magit :terminal)))
        ("Wide agent" . (left-right 60 :agent-shell
                                    (left-right 50 (top-bottom :editor :dired)
                                                (top-bottom 70 :magit :terminal))))
        ("Narrow agent" . (left-right 25 :agent-shell
                                      (left-right 50 (top-bottom :editor :dired)
                                                  (top-bottom 70 :magit :terminal))))
        ("Tall magit" . (left-right 70
                                    (left-right 50 :agent-shell (top-bottom :editor :dired))
                                    (top-bottom 70 :magit :terminal)))
        ("Tall terminal" . (left-right 70
                                       (left-right 50 :agent-shell (top-bottom :editor :dired))
                                       (top-bottom 30 :magit :terminal)))
        ("Quadrants" . (left-right (top-bottom :agent-shell (top-bottom :editor :dired))
                                   (top-bottom :magit :terminal))))
      agent-shell-studio-state-layout (cdar agent-shell-studio-state-layout-presets)
      ;; Keep the sidebar outside the splits.  Use nil for manual control.
      agent-shell-studio-state-side-panels
      (list (cons agent-shell-studio-buffer-name #'agent-shell-studio-toggle)))

;;; Terminal and Git

;; Studio owns one terminal per checkout.  Keep its name stable when
;; programs running inside the shell change the terminal title.
(setq agent-shell-studio-terminal-backend 'ghostel
      ghostel-shell (or (getenv "SHELL") shell-file-name)
      ghostel-buffer-name-function nil
      magit-revision-insert-related-refs nil)
(add-to-list 'nerd-icons-mode-icon-alist
             '(ghostel-mode nerd-icons-faicon "nf-fa-terminal" :face nerd-icons-lblue))

;; Reuse the appropriate pane for standalone commands such as C-c C-s
;; and C-c C-g.  Studio places its own panes using the tree above.
(setq display-buffer-alist
      '(((derived-mode . agent-shell-mode)
         (display-buffer-reuse-mode-window display-buffer-in-direction)
         (direction . leftmost))
        ((derived-mode . magit-status-mode)
         (display-buffer-reuse-mode-window display-buffer-same-window))
        ((derived-mode . (magit-revision-mode magit-log-mode magit-diff-mode
                                               magit-process-mode ghostel-mode))
         (display-buffer-reuse-mode-window display-buffer-below-selected))))

;;; Saved workspaces

;; S and R in the sidebar save and restore slots under the profile.
;; Check for changes every five minutes.  Set the interval to nil to
;; disable both the separate "auto save" slot and its startup prompt.
;; Restore the selected layout and allow each agent a minute to connect.
(setq agent-shell-studio-state-directory (locate-user-emacs-file "agent-shell-studio/slots/")
      agent-shell-studio-state-auto-save-interval 300
      agent-shell-studio-state-restore-applies-layout t
      agent-shell-studio-state-restore-step-delay 0.1
      agent-shell-studio-state-restore-session-timeout 60)

;; Advanced integration points.  The built-in sidebar supplies selection,
;; per-project layouts, pane visibility and the ordered contents of slots.
;; Keep the two config overrides nil to use Agent Shell's provider registry.
(setq agent-shell-studio-state-agent-shell-config-makers nil
      agent-shell-studio-state-config-resolver-function nil
      agent-shell-studio-state-selection-function #'agent-shell-studio-current-selection
      agent-shell-studio-state-layout-resolver-function #'agent-shell-studio-layout-resolver
      agent-shell-studio-state-workspace-id-resolver-function #'agent-shell-studio--workspace-id-for-context
      agent-shell-studio-state-capture-workspaces-function #'agent-shell-studio-capture-workspaces
      agent-shell-studio-state-restore-workspaces-begin-function #'agent-shell-studio-restore-workspaces-begin
      agent-shell-studio-state-restore-shell-function #'agent-shell-studio-restore-shell
      agent-shell-studio-state-restore-selection-function #'agent-shell-studio-restore-selection)

(provide 'studio-prelude-workspace)
;;; studio-prelude-workspace.el ends here
