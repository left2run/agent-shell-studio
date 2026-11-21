;;; agent-shell-studio-repository.el --- Identify Git worktree families -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Resolve repository families without probing remote directories.

;;; Code:

(require 'subr-x)

(defvar agent-shell-studio-repository--cache (make-hash-table :test #'equal)
  "Repository contexts and cached misses keyed by canonical directory.")

(defvar agent-shell-studio-repository--representatives (make-hash-table :test #'equal)
  "Working checkouts for families identified by metadata rather than a main tree.")

(defvar agent-shell-studio-repository--collection-names nil
  "Optional collection-local memo of absolute path spellings to canonical names.")

(defvar agent-shell-studio-repository--generation 0
  "Generation of the repository context cache.")

(defun agent-shell-studio-repository-representative (id)
  "Return a known working checkout for a metadata-only family ID, or nil."
  (gethash id agent-shell-studio-repository--representatives))

(defun agent-shell-studio-repository-clear-cache ()
  "Invalidate cached repository context lookups."
  (clrhash agent-shell-studio-repository--cache)
  (clrhash agent-shell-studio-repository--representatives)
  (setq agent-shell-studio-repository--generation (1+ agent-shell-studio-repository--generation)))

(defun agent-shell-studio-repository--canonical-directory (directory)
  "Return the canonical, abbreviated name for local DIRECTORY."
  (unless (file-remote-p directory)
    (file-name-as-directory (abbreviate-file-name (file-truename directory)))))

(defun agent-shell-studio-repository--directory-key (directory)
  "Find a local lookup key for DIRECTORY without expanding remote names."
  (unless (or (file-remote-p directory)
              (and (not (file-name-absolute-p directory)) (file-remote-p default-directory)))
    (let ((path (expand-file-name directory)))
      (if agent-shell-studio-repository--collection-names
          (or (gethash path agent-shell-studio-repository--collection-names)
              (puthash path (agent-shell-studio-repository--canonical-directory path)
                       agent-shell-studio-repository--collection-names))
        (agent-shell-studio-repository--canonical-directory path)))))

(defun agent-shell-studio-repository-notice-checkout (directory)
  "Forget cached misses under newly observed Magit DIRECTORY, without running Git."
  (when-let* ((root (condition-case nil (agent-shell-studio-repository--directory-key directory)
                      (file-error nil))))
    (let (changed)
      (maphash (lambda (key value)
                 (when (and (null value) (string-prefix-p root key))
                   (remhash key agent-shell-studio-repository--cache)
                   (setq changed t)))
               agent-shell-studio-repository--cache)
      (when changed
        (setq agent-shell-studio-repository--generation (1+ agent-shell-studio-repository--generation))))))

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
  (let ((nul (agent-shell-studio-repository--git checkout "worktree" "list" "--porcelain" "-z")))
    ;; Git before 2.36 has only the newline-delimited porcelain format.
    (when-let* ((output (or nul (agent-shell-studio-repository--git checkout "worktree" "list" "--porcelain")))
                ((string-prefix-p "worktree " output))
                (pos (string-search (if nul "\0" "\n") output))
                ((string-prefix-p "HEAD " (substring output (1+ pos)))))
      (substring output 9 pos))))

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

(defun agent-shell-studio-repository--linked-main (checkout common)
  "Resolve the main checkout for CHECKOUT using the COMMON Git directory."
  (when-let* ((listed (agent-shell-studio-repository--listed-main checkout))
              (main (agent-shell-studio-repository--canonical-directory listed)))
    ;; With separate Git metadata (such as a submodule), Git can list the
    ;; metadata directory as the main entry. Its config can name the checkout.
    (when (equal main common)
      (setq main (agent-shell-studio-repository--configured-main common)))
    (when (and main (file-directory-p main))
      main)))

(defun agent-shell-studio-repository--discover (directory)
  "Discover the Git checkout and repository family of DIRECTORY."
  (when-let* ((path (agent-shell-studio-repository--git-line
                    directory "rev-parse" "--show-toplevel"))
              (checkout (agent-shell-studio-repository--canonical-directory path)))
    (or (gethash checkout agent-shell-studio-repository--cache)
        (when-let* ((path (agent-shell-studio-repository--git-line
                           checkout "rev-parse" "--git-common-dir"))
                    (common (agent-shell-studio-repository--canonical-directory
                             (expand-file-name path checkout))))
          (let ((main (if (or (equal common (concat checkout ".git/"))
                              (not (file-directory-p (expand-file-name "worktrees" common))))
                          checkout
                        (agent-shell-studio-repository--linked-main checkout common))))
            (unless main
              ;; An unconfigured separate git-dir has no backlink to its
              ;; primary working tree.  Never use the git-dir as a launch cwd.
              (unless (agent-shell-studio-repository-representative common)
                (puthash common checkout agent-shell-studio-repository--representatives)))
            (puthash checkout (list :id (or main common) :checkout checkout :main main)
                     agent-shell-studio-repository--cache))))))

(defun agent-shell-studio-repository-context (directory)
  "Return the Git repository context for local DIRECTORY.
The :checkout key always names the enclosing working tree.  The family
:id is the :main checkout, or the common Git directory when no primary
tree can be resolved (:main is then nil).  Paths are canonical,
abbreviated and directory-terminated.  Return nil for non-Git and
remote paths.  Use `agent-shell-studio-repository-clear-cache' after a
topology change or to retry cached misses."
  (when (and (stringp directory) (not (string-empty-p directory)))
    (condition-case nil
        (when-let* ((key (agent-shell-studio-repository--directory-key directory)))
          (let ((cached (gethash key agent-shell-studio-repository--cache 'unknown)))
            (if (eq cached 'unknown)
                (puthash key (and (file-directory-p key)
                                  (agent-shell-studio-repository--discover key))
                         agent-shell-studio-repository--cache)
              cached)))
      (file-error nil))))

(provide 'agent-shell-studio-repository)
;;; agent-shell-studio-repository.el ends here
