;;; agent-shell-studio-core.el --- Shared sidebar options -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Options used across Studio's UI, workspace model and integrations.

;;; Code:

(defgroup agent-shell-studio nil
  "Manage workspaces for Agent Shell sessions, Git worktrees and terminals."
  :group 'tools)

(defconst agent-shell-studio--sidebar-views '(workspaces agents git terminals)
  "Sidebar views in shortcut and header order.")

(defvar agent-shell-studio--sidebar-view 'workspaces
  "Current view of the sidebar shared by all frames.")

(defcustom agent-shell-studio-side 'left
  "Side of the frame on which to display the workspace sidebar.
Can be `left' or `right'."
  :type '(choice (const :tag "Left" left)
                 (const :tag "Right" right))
  :group 'agent-shell-studio)

(defcustom agent-shell-studio-width 55
  "Preferred sidebar width in columns.
On opening, limit it to one third of the frame, with a 30-column floor
for that limit.  A smaller preferred width is still respected."
  :type 'integer
  :group 'agent-shell-studio)

(defcustom agent-shell-studio-collapse-others t
  "When non-nil, show sub-tabs only for the selected workspace.
Use `agent-shell-studio-toggle-collapse' to toggle this setting."
  :type 'boolean
  :group 'agent-shell-studio)

(defcustom agent-shell-studio-subtab-indent 5
  "Columns from the sidebar edge to the text of Agent and Git tabs.
The tabs of an open workspace sit on a panel that starts two columns
before their text, so the default leaves three blank columns left of
the panel; 2 puts the panel at the sidebar's edge."
  :type 'integer
  :group 'agent-shell-studio)

(defcustom agent-shell-studio-row-spacing 0.3
  "Extra height of each sidebar row, as a fraction of the line height.
On Emacs 31 and later the space is split above and below the text; on
earlier versions it goes below.  Nil or 0 packs the rows tightly."
  :type '(choice (const :tag "None" nil) number)
  :group 'agent-shell-studio)

(defcustom agent-shell-studio-jump-use-helm t
  "Use Helm for the workspace jump picker when available.
If nil, or if Helm is not installed, use `completing-read' instead."
  :type 'boolean
  :group 'agent-shell-studio)

(defcustom agent-shell-studio-jump-split-by-type nil
  "Group jump candidates by type instead of listing each workspace with its tabs.
With Helm, show Needs Attention and Working when applicable, followed by
Agent Shells, Projects and Git worktrees, ordered by activity.  Helm
lists open terminals last in either grouping.
With ordinary completion, list all workspace headers before the child rows."
  :type 'boolean
  :group 'agent-shell-studio)

(defconst agent-shell-studio-buffer-name " *Agent Shell Studio*"
  "Name of the workspace sidebar buffer.")

(defcustom agent-shell-studio-downloads-directory (expand-file-name "~/Downloads/")
  "Directory collected on the virtual Downloads card."
  :type 'directory :group 'agent-shell-studio)

(defcustom agent-shell-studio-refresh-interval 2
  "Seconds between status updates while a sidebar is visible."
  :type 'number :group 'agent-shell-studio)

(defvar agent-shell-studio-global-mode)

(autoload 'agent-shell-studio--ensure-enabled "agent-shell-studio")

(defun agent-shell-studio--buffer ()
  "Return the workspace sidebar buffer, or nil."
  (get-buffer agent-shell-studio-buffer-name))

(provide 'agent-shell-studio-core)
;;; agent-shell-studio-core.el ends here
