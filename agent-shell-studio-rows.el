;;; agent-shell-studio-rows.el --- Workspace display records -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Transient sidebar rows, not the on-disk slot format.  Vector storage
;; keeps structural comparison cheap for redisplay.

;;; Code:

(require 'cl-lib)

(cl-defstruct (agent-shell-studio--shell-row
               (:type vector) (:constructor agent-shell-studio--make-shell-row) (:copier nil))
  "One shell's display fields and optional nesting information.
LABEL is the title given in Studio and SESSION-TITLE is the agent's own.
DISPLAY is an optional (ID . TITLE) pair.  USAGE is the visible
context-usage string."
  buffer name status mode model permissions label done duration parent (depth 0) display usage
  session-title)

(cl-defstruct (agent-shell-studio--git-row
               (:type vector) (:constructor agent-shell-studio--make-git-row) (:copier nil))
  "One worktree's Git tab.  TERMINAL-P marks a live terminal for its checkout."
  buffer branch status face divergence checkout terminal-p)

(cl-defstruct (agent-shell-studio--workspace-row
               (:type vector) (:constructor agent-shell-studio--make-workspace-row) (:copier nil))
  "A workspace header, its selected children and its checkout directories.
WORKTREES is what `agent-shell-studio-worktrees-get' knows of a Git
family: its worktrees, or `pending' before they are read.  GIT-CHILDREN
are the MAGITS rows and, in display order among them, rows for the
worktrees without a Magit buffer, whose BUFFER is a placeholder from
`agent-shell-studio--git-placeholder'."
  shells selected-shell selected-p magits selected-magit checkouts worktrees git-children)

(provide 'agent-shell-studio-rows)
;;; agent-shell-studio-rows.el ends here
