;;; agent-shell-studio-rows.el --- Workspace display records -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Transient sidebar rows, not the on-disk slot format.  Vector storage
;; keeps structural comparison cheap for redisplay and preserves short rows.

;;; Code:

(require 'cl-lib)
(require 'seq)

(cl-defstruct (agent-shell-studio--shell-row
               (:type vector) (:constructor agent-shell-studio--make-shell-row) (:copier nil))
  "One shell's display fields and optional nesting information.
DISPLAY is an optional (ID . TITLE) pair.  USAGE is the visible
context-usage string."
  buffer name status mode model permissions label done duration parent (depth 0) display usage)

(cl-defstruct (agent-shell-studio--git-row
               (:type vector) (:constructor agent-shell-studio--make-git-row) (:copier nil))
  "One Magit status buffer and its checkout."
  buffer branch status face divergence checkout)

(cl-defstruct (agent-shell-studio--workspace-row
               (:type vector) (:constructor agent-shell-studio--make-workspace-row) (:copier nil))
  "A workspace header, its selected children and its checkout directories."
  shells selected-shell selected-p magits selected-magit checkouts)

(provide 'agent-shell-studio-rows)
;;; agent-shell-studio-rows.el ends here
