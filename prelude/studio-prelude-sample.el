;;; studio-prelude-sample.el --- Local Studio sample workspace -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'studio-prelude)

(defun studio-prelude-sample-git (dir &rest args)
  "Run git ARGS in DIR, failing loudly."
  (let ((default-directory dir)
        (process-environment (seq-remove (lambda (entry) (string-prefix-p "GIT_" entry))
                                         process-environment)))
    (setenv "GIT_CONFIG_GLOBAL" null-device)
    (setenv "GIT_CONFIG_NOSYSTEM" "1")
    (with-temp-buffer
      (unless (zerop (apply #'process-file "git" nil t nil
                            "-c" "user.name=Studio Demo" "-c" "user.email=demo@example.invalid"
                            "-c" "commit.gpgSign=false" "-c" "core.hooksPath=/dev/null" args))
        (error "git %S failed: %s" args (buffer-string))))))

(defun studio-prelude-sample-write (dir file text)
  "Write TEXT to FILE under DIR."
  (let ((path (expand-file-name file dir)))
    (make-directory (file-name-directory path) t)
    (with-temp-file path (insert text))))

(defun studio-prelude-sample-repo (parent name files &optional commits)
  "Create repository NAME in PARENT with FILES and optional extra COMMITS."
  (let ((dir (file-name-as-directory (expand-file-name name parent))))
    (make-directory dir t)
    (studio-prelude-sample-git dir "init" "-q" "-b" "main")
    (pcase-dolist (`(,file . ,text) files) (studio-prelude-sample-write dir file text))
    (studio-prelude-sample-git dir "add" "-A")
    (studio-prelude-sample-git dir "commit" "-q" "-m" "Initial import")
    (dolist (message commits)
      (studio-prelude-sample-write dir "CHANGELOG.md" (concat "- " message "\n"))
      (studio-prelude-sample-git dir "commit" "-q" "-am" message))
    dir))

(defconst studio-prelude-sample-session-py "\
import threading
import time


class Session:
    def __init__(self, store, token):
        self.store = store
        self.token = token
        self.lock = threading.Lock()

    def refresh_session(self):
        if self.token.expires_at < time.time():
            with self.lock:
                self.token = self.store.rotate(self.token)
        return self.token
")

(defun studio-prelude-sample-create (parent)
  "Create the sample repository and linked checkout in fresh directory PARENT."
  (let ((api (studio-prelude-sample-repo
              parent "acme-api"
              `(("src/auth/session.py" . ,studio-prelude-sample-session-py)
                ("src/auth/__init__.py" . "")
                (".gitignore" . "__pycache__/\n")
                ("README.md" . "# acme-api\n")
                ("CHANGELOG.md" . ""))
              '("Add session store" "Rotate tokens on refresh" "Expose /healthz")))
        (worktree (expand-file-name "acme-api-refresh-race/" parent)))
    (studio-prelude-sample-git api "worktree" "add" "-q" "-b" "fix/refresh-race" worktree)
    ;; Uncommitted work so Magit has something to show.
    (studio-prelude-sample-write
     worktree "src/auth/session.py"
     (replace-regexp-in-string
      "        if self.token.expires_at < time.time():\n            with self.lock:\n"
      "        with self.lock:\n            if self.token.expires_at < time.time():\n"
      studio-prelude-sample-session-py t t))
    (make-directory (expand-file-name "tests" worktree))
    (copy-file (expand-file-name "prelude/sample/test_concurrent_refresh.py.in" studio-prelude-root)
               (expand-file-name "tests/test_concurrent_refresh.py" worktree))
    (list :api api :worktree worktree)))

(defun studio-prelude-sample-agent-config (mode name &optional python)
  "Return an Agent Shell config running the scripted agent in MODE."
  (agent-shell-make-agent-config
   :identifier (intern (format "studio-demo-%s" mode))
   :mode-line-name name :buffer-name name
   :shell-prompt "❯ " :shell-prompt-regexp "❯ "
   :client-maker
   (lambda (buffer)
     (acp-make-client :context-buffer buffer
                      :command (or python "python3")
                      :command-params
                      (list (expand-file-name "tools/shot_agent.py" studio-prelude-root)
                            (symbol-name mode))))))

(provide 'studio-prelude-sample)
;;; studio-prelude-sample.el ends here
