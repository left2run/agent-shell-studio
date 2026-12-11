;;; agent-shell-studio-worktrees.el --- Status of a project's Git worktrees -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; List the worktrees of each Git family and whether each one is clean,
;; whether or not a Magit buffer is open for it.  Git runs in the
;; background, so collecting sidebar rows never waits for it; until the
;; first read finishes a family's worktrees are unknown.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'agent-shell-studio-core)
(require 'agent-shell-studio-repository)

(defcustom agent-shell-studio-worktree-status-interval 10
  "Seconds after which the status of a project's worktrees is read again.
Git also runs again after a Magit refresh, after an agent finishes a
turn and on a full refresh.  With nil, only those events read it."
  :type '(choice (number :tag "Seconds") (const :tag "Only on events" nil))
  :group 'agent-shell-studio)

(defvar agent-shell-studio-worktrees-enabled t
  "Whether reading worktrees may start Git.
When nil, families keep whatever was read before, or stay unknown.")

(defvar agent-shell-studio-worktrees-updated-hook nil
  "Hook run after a read changes the known worktrees of a family.
Each function receives the family ID and its new worktrees.")

(defvar agent-shell-studio-worktrees--cache (make-hash-table :test #'equal)
  "Family ID -> (TIME . WORKTREES) from the last finished read.
TIME is when the read started, or 0 once the entry is out of date.
WORKTREES is a list of (CHECKOUT BRANCH STATUS) with STATUS one of
`clean', `modified', `merging', `rebasing', `reverting',
`cherry-picking' or `unavailable'.")

(defvar agent-shell-studio-worktrees--jobs (make-hash-table :test #'equal)
  "Family ID -> the number of the read in progress.")

(defvar agent-shell-studio-worktrees--counter 0
  "Number of the last read started.")

(defun agent-shell-studio-worktrees-get (id directory)
  "Return the worktrees of Git family ID, reading them from DIRECTORY when stale.
The value is a list of (CHECKOUT BRANCH STATUS), as stored in
`agent-shell-studio-worktrees--cache', or `pending' before the first
read of ID has finished.  Return nil when a read found no worktrees,
or when nothing was read and `agent-shell-studio-worktrees-enabled' is
nil.  For example, a clean main branch can yield
  ((\"/src/app/\" \"main\" clean))."
  (let ((cached (gethash id agent-shell-studio-worktrees--cache)))
    (when (and agent-shell-studio-worktrees-enabled
               (not (gethash id agent-shell-studio-worktrees--jobs))
               (or (null cached)
                   (zerop (car cached))
                   (and agent-shell-studio-worktree-status-interval
                        (> (- (float-time) (car cached))
                           agent-shell-studio-worktree-status-interval))))
      (agent-shell-studio-worktrees--read id directory))
    (cond (cached (cdr cached))
          (agent-shell-studio-worktrees-enabled 'pending))))

(defun agent-shell-studio-worktrees-cached (id)
  "Return the worktrees of family ID from its last read, without reading."
  (cdr (gethash id agent-shell-studio-worktrees--cache)))

(defun agent-shell-studio-worktrees-invalidate (&optional id)
  "Mark the worktrees of family ID, or of every family, as out of date.
They are kept until the next read replaces them, which the next
`agent-shell-studio-worktrees-get' starts."
  (if id
      (progn (remhash id agent-shell-studio-worktrees--jobs)
             (when-let* ((cached (gethash id agent-shell-studio-worktrees--cache)))
               (setcar cached 0)))
    (clrhash agent-shell-studio-worktrees--jobs)
    (maphash (lambda (_ cached) (setcar cached 0)) agent-shell-studio-worktrees--cache)))

(defun agent-shell-studio-worktrees-clear ()
  "Forget cached worktrees for every family and abandon pending lookups."
  (clrhash agent-shell-studio-worktrees--jobs)
  (clrhash agent-shell-studio-worktrees--cache))

(defun agent-shell-studio-worktrees--git (directory args callback)
  "Run Git with ARGS in DIRECTORY and call CALLBACK with its output.
CALLBACK gets nil when Git cannot start or fails."
  (let ((output (generate-new-buffer " *studio-worktrees*" t))
        (errors (generate-new-buffer " *studio-worktrees-errors*" t)))
    (condition-case nil
        (let ((default-directory directory)
              ;; Use DIRECTORY, not the environment, as the repository.
              (process-environment (append '("GIT_DIR" "GIT_WORK_TREE" "GIT_COMMON_DIR")
                                           process-environment)))
          (make-process
           :name "studio-worktrees" :buffer output :stderr errors
           :command (cons "git" args) :connection-type 'pipe :noquery t
           :sentinel
           (lambda (process _event)
             (unless (process-live-p process)
               (let ((text (and (eq (process-status process) 'exit)
                                (zerop (process-exit-status process))
                                (buffer-live-p output)
                                (with-current-buffer output (buffer-string)))))
                 (when (buffer-live-p output) (kill-buffer output))
                 (when (buffer-live-p errors) (kill-buffer errors))
                 (funcall callback text))))))
      (error (kill-buffer output)
             (kill-buffer errors)
             (funcall callback nil)))))

(defun agent-shell-studio-worktrees--parse (output separator)
  "Return (CHECKOUT BRANCH) for each usable worktree in porcelain OUTPUT.
SEPARATOR ends each line.  Bare and prunable entries, and checkouts
that no longer exist, are left out."
  (let (worktrees)
    (dolist (record (split-string output (concat separator separator) t))
      (let (path branch skip)
        (dolist (line (split-string record separator t))
          (cond ((string-prefix-p "worktree " line) (setq path (substring line 9)))
                ((string-prefix-p "branch " line)
                 (setq branch (string-remove-prefix "refs/heads/" (substring line 7))))
                ((equal line "detached") (setq branch "detached HEAD"))
                ((or (equal line "bare") (string-prefix-p "prunable" line)) (setq skip t))))
        (when-let* (((not skip))
                    (path)
                    ((file-directory-p path))
                    (checkout (agent-shell-studio-repository--canonical-directory path)))
          (push (list checkout (or branch "detached HEAD")) worktrees))))
    (nreverse worktrees)))

(defun agent-shell-studio-worktrees--list (directory callback)
  "Call CALLBACK with the parsed worktrees of the repository at DIRECTORY."
  (agent-shell-studio-worktrees--git
   directory '("worktree" "list" "--porcelain" "-z")
   (lambda (output)
     (if output
         (funcall callback (agent-shell-studio-worktrees--parse output "\0"))
       ;; Git before 2.36 has only the newline-separated format.
       (agent-shell-studio-worktrees--git
        directory '("worktree" "list" "--porcelain")
        (lambda (output)
          (funcall callback (and output (agent-shell-studio-worktrees--parse output "\n")))))))))

(defun agent-shell-studio-worktrees--gitdir (checkout)
  "Return CHECKOUT's private Git directory, or nil if it is unreadable."
  (let ((dotgit (expand-file-name ".git" checkout)))
    (if (file-directory-p dotgit) dotgit
      ;; A linked worktree's .git file points to its own operation state.
      (ignore-error file-error
        (with-temp-buffer
          (insert-file-contents dotgit)
          (when (looking-at "gitdir: ")
            (expand-file-name
             (string-trim-right (buffer-substring (match-end 0) (point-max)) "[\r\n]+")
             checkout)))))))

(defun agent-shell-studio-worktrees--operation (gitdir)
  "Return the operation paused in the worktree with private GITDIR, or nil.
A conflict resolved to match HEAD leaves no changed files while the
rebase, merge, revert or cherry-pick still waits to be finished.  As in
Magit, a series of picks or reverts is also recognised from the commands
it has left after its head marker is gone, for instance once a resolved
conflict was committed and only `--continue' remains."
  (or (seq-some (lambda (marker)
                  (and (file-exists-p (expand-file-name (car marker) gitdir))
                       (cdr marker)))
                '(("rebase-merge" . rebasing) ("rebase-apply/onto" . rebasing)
                  ("MERGE_HEAD" . merging) ("REVERT_HEAD" . reverting)
                  ("CHERRY_PICK_HEAD" . cherry-picking)))
      (let ((todo (expand-file-name "sequencer/todo" gitdir)))
        (when (file-exists-p todo)
          (with-temp-buffer
            (ignore-error file-error (insert-file-contents todo))
            (cond ((looking-at-p "pick\\b") 'cherry-picking)
                  ((looking-at-p "revert\\b") 'reverting)))))))

(defun agent-shell-studio-worktrees--read (id directory)
  "Start reading the worktrees of family ID from DIRECTORY."
  (let ((number (cl-incf agent-shell-studio-worktrees--counter))
        (started (float-time)))
    (puthash id number agent-shell-studio-worktrees--jobs)
    (agent-shell-studio-worktrees--list
     directory
     (lambda (worktrees)
       (if (null worktrees)
           (agent-shell-studio-worktrees--finish id number started nil)
         (let ((pending (length worktrees)))
           (dolist (worktree worktrees)
             (agent-shell-studio-worktrees--git
              (car worktree)
              '("--no-optional-locks" "status" "--porcelain" "--untracked-files=normal")
              (lambda (status)
                ;; A paused operation can have an empty porcelain status.
                (let ((gitdir (and status (agent-shell-studio-worktrees--gitdir (car worktree)))))
                  (setcdr (cdr worktree)
                          (list (cond ((null gitdir) 'unavailable)
                                      ((agent-shell-studio-worktrees--operation gitdir))
                                      ((string-empty-p status) 'clean)
                                      (t 'modified)))))
                (when (zerop (cl-decf pending))
                  (agent-shell-studio-worktrees--finish id number started worktrees)))))))))))

(defun agent-shell-studio-worktrees--finish (id number started worktrees)
  "Store WORKTREES for family ID if read NUMBER, begun at STARTED, is current."
  (when (eql (gethash id agent-shell-studio-worktrees--jobs) number)
    (remhash id agent-shell-studio-worktrees--jobs)
    (let ((old (gethash id agent-shell-studio-worktrees--cache)))
      (puthash id (cons started worktrees) agent-shell-studio-worktrees--cache)
      (unless (and old (equal (cdr old) worktrees))
        (run-hook-with-args 'agent-shell-studio-worktrees-updated-hook id worktrees)))))

(provide 'agent-shell-studio-worktrees)
;;; agent-shell-studio-worktrees.el ends here
