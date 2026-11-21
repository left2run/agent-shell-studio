;;; agent-shell-studio-repository.el --- Identify Git worktree families -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Resolve repository families without probing remote directories.

;;; Code:

(require 'subr-x)

(defvar agent-shell-studio-repository--cache (make-hash-table :test #'equal)
  "Repository contexts and cached misses keyed by canonical directory.")

(defun agent-shell-studio-repository-clear-cache ()
  "Invalidate cached repository context lookups."
  (clrhash agent-shell-studio-repository--cache))

(defun agent-shell-studio-repository--canonical-directory (directory)
  "Return the canonical, abbreviated name for local DIRECTORY."
  (unless (file-remote-p directory)
    (file-name-as-directory (abbreviate-file-name (file-truename directory)))))

(defun agent-shell-studio-repository--git (directory &rest args)
  "Return stdout from a successful Git command with ARGS in DIRECTORY."
  (let ((default-directory (expand-file-name directory)))
    ;; Use DIRECTORY as the source of repository identity.
    (with-environment-variables (("GIT_DIR" nil)
                                 ("GIT_WORK_TREE" nil)
                                 ("GIT_COMMON_DIR" nil))
      (with-temp-buffer
        (when (eq 0 (apply #'call-process "git" nil '(t nil) nil args))
          (buffer-string))))))

(defun agent-shell-studio-repository--git-line (directory &rest args)
  "Read one Git path in DIRECTORY using ARGS."
  (when-let* ((output (apply #'agent-shell-studio-repository--git directory args)))
    (string-remove-suffix "\n" output)))

(defun agent-shell-studio-repository--listed-main (checkout)
  "Return the main entry reported by Git for CHECKOUT, if non-bare."
  (when-let* ((worktrees (agent-shell-studio-repository--git
                         checkout "worktree" "list" "--porcelain" "-z")))
    (save-match-data
      (when (and (string-match "\\`worktree \\([^\0]+\\)\0\\([^\0]*\\)\0" worktrees)
                 (not (equal (match-string 2 worktrees) "bare")))
        (match-string 1 worktrees)))))

(defun agent-shell-studio-repository--configured-main (common)
  "Read the primary checkout path configured in Git directory COMMON."
  (when-let* ((path (or (agent-shell-studio-repository--git-line
                         common "--git-dir=." "config" "--worktree"
                         "--path" "--get" "core.worktree")
                       (agent-shell-studio-repository--git-line
                        common "--git-dir=." "config" "--local"
                        "--path" "--get" "core.worktree")))
              ((not (string-empty-p path))))
    (agent-shell-studio-repository--canonical-directory (expand-file-name path common))))

(defun agent-shell-studio-repository--linked-main (checkout)
  "Resolve the main checkout for linked CHECKOUT."
  (when-let* ((listed (agent-shell-studio-repository--listed-main checkout))
              (main (agent-shell-studio-repository--canonical-directory listed))
              (common-path (agent-shell-studio-repository--git-line
                            checkout "rev-parse" "--git-common-dir"))
              (common (agent-shell-studio-repository--canonical-directory
                       (expand-file-name common-path checkout))))
    ;; With separate Git metadata (such as a submodule), Git can list the
    ;; metadata directory as the main entry. Its config can name the checkout.
    (when (equal main common)
      (setq main (agent-shell-studio-repository--configured-main common)))
    (when (and main (file-directory-p main))
      main)))

(defun agent-shell-studio-repository--main-directory (checkout)
  "Return the main checkout directory for CHECKOUT."
  (when-let* ((path (agent-shell-studio-repository--git-line
                     checkout "rev-parse" "--git-path" "commondir")))
    (let ((commondir-file (expand-file-name path checkout)))
      (unless (file-remote-p commondir-file)
        (if (file-exists-p commondir-file)
            (agent-shell-studio-repository--linked-main checkout)
          checkout)))))

(defun agent-shell-studio-repository--discover (directory)
  "Discover the Git checkout and repository family of DIRECTORY."
  (when-let* ((path (agent-shell-studio-repository--git-line
                    directory "rev-parse" "--show-toplevel"))
              (checkout (agent-shell-studio-repository--canonical-directory path)))
    (or (gethash checkout agent-shell-studio-repository--cache)
        (when-let* ((main (agent-shell-studio-repository--main-directory checkout)))
          (puthash checkout (list :id main :checkout checkout :main main)
                   agent-shell-studio-repository--cache)))))

(defun agent-shell-studio-repository-context (directory)
  "Return the Git repository context for local DIRECTORY.
The :id and :main keys name the main checkout; :checkout names the
enclosing checkout.  Each is a canonical, abbreviated directory name
with a trailing slash.  Return nil for non-Git, remote or unsupported
directories.  Use `agent-shell-studio-repository-clear-cache' to discard
cached results."
  (when (and (stringp directory) (not (string-empty-p directory)))
    (condition-case nil
        (when-let* ((key (agent-shell-studio-repository--canonical-directory
                          (expand-file-name directory))))
          (let ((cached (gethash key agent-shell-studio-repository--cache 'unknown)))
            (if (eq cached 'unknown)
                (puthash key (and (file-directory-p key)
                                  (agent-shell-studio-repository--discover key))
                         agent-shell-studio-repository--cache)
              cached)))
      (file-error nil))))

(provide 'agent-shell-studio-repository)
;;; agent-shell-studio-repository.el ends here
