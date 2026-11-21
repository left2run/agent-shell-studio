;;; agent-shell-studio-repository-tests.el --- ERT tests for agent-shell-studio-repository -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'tramp)
(require 'agent-shell-studio-repository)

(cl-defmacro agent-shell-studio-repository-tests--with-temp-dir ((directory) &body body)
  "Run BODY with DIRECTORY bound to a temporary directory."
  (declare (indent 1) (debug ((symbolp) body)))
  `(progn
     (skip-unless (executable-find "git"))
     (let ((,directory (file-name-as-directory
                        (file-truename
                         (make-temp-file "agent-shell-studio-repository-" t)))))
       (unwind-protect
           (progn ,@body)
         (delete-directory ,directory t)))))

(defun agent-shell-studio-repository-tests--git (directory &rest args)
  "Run Git with ARGS in DIRECTORY and signal an error on failure."
  (let ((default-directory (file-name-as-directory directory)))
    (with-temp-buffer
      (unless (eq 0 (apply #'call-process "git" nil '(t t) nil
                           "-c" "core.hooksPath=/dev/null" args))
        (error "Git %S failed in %s: %s" args directory (buffer-string))))))

(defun agent-shell-studio-repository-tests--init (directory)
  "Create a Git repository with an initial commit in DIRECTORY."
  (make-directory directory t)
  (agent-shell-studio-repository-tests--git directory "init" "--quiet")
  (agent-shell-studio-repository-tests--git
   directory "-c" "user.name=Workspace Tests"
   "-c" "user.email=workspace-tests@example.invalid" "-c" "commit.gpgSign=false"
   "commit" "--quiet" "--allow-empty" "-m" "Initial commit"))

(ert-deftest agent-shell-studio-repository-context/linked-worktree-family ()
  "Group a linked worktree outside the main checkout under the main root."
  (agent-shell-studio-repository-tests--with-temp-dir (directory)
    (let ((main (expand-file-name "main checkout/" directory))
          (linked (expand-file-name "linked checkout/" directory)))
      (agent-shell-studio-repository-tests--init main)
      ;; Git reports a relative common directory from MAIN and an absolute
      ;; one from LINKED with the default worktree format.
      (agent-shell-studio-repository-tests--git
       main "-c" "worktree.useRelativePaths=false"
       "worktree" "add" "--quiet" "--detach" linked)
      (should (equal (agent-shell-studio-repository-context main)
                     `(:id ,main :checkout ,main :main ,main)))
      (should (equal (agent-shell-studio-repository-context linked)
                     `(:id ,main :checkout ,linked :main ,main))))))

(ert-deftest agent-shell-studio-repository-context/subdirectory-checkout ()
  "Resolve a linked worktree subdirectory to the checkout root."
  (agent-shell-studio-repository-tests--with-temp-dir (directory)
    (let* ((main (expand-file-name "main/" directory))
           (linked (expand-file-name "linked/" directory))
           (subdirectory (expand-file-name "src/lib/" linked)))
      (agent-shell-studio-repository-tests--init main)
      (agent-shell-studio-repository-tests--git
       main "worktree" "add" "--quiet" "--detach" linked)
      (make-directory subdirectory t)
      (should (equal (agent-shell-studio-repository-context subdirectory)
                     `(:id ,main :checkout ,linked :main ,main))))))

(ert-deftest agent-shell-studio-repository-context/nested-repository ()
  "Keep a nested repository separate even with the outer lookup cached."
  (agent-shell-studio-repository-tests--with-temp-dir (directory)
    (let* ((outer (expand-file-name "outer/" directory))
           (nested (expand-file-name "nested/" outer))
           (subdirectory (expand-file-name "src/" nested)))
      (agent-shell-studio-repository-tests--init outer)
      (agent-shell-studio-repository-tests--init nested)
      (make-directory subdirectory)
      (should (equal (plist-get (agent-shell-studio-repository-context outer) :id)
                     outer))
      (should (equal (agent-shell-studio-repository-context subdirectory)
                     `(:id ,nested :checkout ,nested :main ,nested))))))

(ert-deftest agent-shell-studio-repository-context/submodule ()
  "Use the submodule checkout as its main path despite its .git file."
  (agent-shell-studio-repository-tests--with-temp-dir (directory)
    (let* ((outer (expand-file-name "outer/" directory))
           (source (expand-file-name "source/" directory))
           (submodule (expand-file-name "module/" outer)))
      (agent-shell-studio-repository-tests--init outer)
      (agent-shell-studio-repository-tests--init source)
      (agent-shell-studio-repository-tests--git
       outer "-c" "protocol.file.allow=always"
       "submodule" "add" "--quiet" source "module")
      (should (equal (agent-shell-studio-repository-context submodule)
                     `(:id ,submodule :checkout ,submodule :main ,submodule))))))

(ert-deftest agent-shell-studio-repository-context/linked-submodule-worktree ()
  "Use the configured submodule checkout for a linked checkout's family."
  (agent-shell-studio-repository-tests--with-temp-dir (directory)
    (let* ((outer (expand-file-name "outer/" directory))
           (source (expand-file-name "source/" directory))
           (linked (expand-file-name "linked/" directory))
           (submodule (expand-file-name "module/" outer)))
      (agent-shell-studio-repository-tests--init outer)
      (agent-shell-studio-repository-tests--init source)
      (agent-shell-studio-repository-tests--git
       outer "-c" "protocol.file.allow=always"
       "submodule" "add" "--quiet" source "module")
      (agent-shell-studio-repository-tests--git
       submodule "worktree" "add" "--quiet" "--detach" linked)
      (let ((expected `(:id ,submodule :checkout ,linked :main ,submodule)))
        (should (equal (agent-shell-studio-repository-context linked) expected))
        (agent-shell-studio-repository-tests--git
         submodule "config" "--local" "extensions.worktreeConfig" "true")
        (agent-shell-studio-repository-tests--git
         submodule "config" "--worktree" "core.worktree" submodule)
        (agent-shell-studio-repository-tests--git
         submodule "config" "--local" "--unset" "core.worktree")
        (agent-shell-studio-repository-clear-cache)
        (should (equal (agent-shell-studio-repository-context linked) expected))))))

(ert-deftest agent-shell-studio-repository-context/separate-git-directory ()
  "Use the main checkout even with an external metadata directory."
  (agent-shell-studio-repository-tests--with-temp-dir (directory)
    (let ((main (expand-file-name "main/" directory))
          (metadata (expand-file-name "metadata" directory)))
      (make-directory main)
      (agent-shell-studio-repository-tests--git
       main "init" "--quiet" "--separate-git-dir" metadata)
      (should (equal (agent-shell-studio-repository-context main)
                     `(:id ,main :checkout ,main :main ,main))))))

(ert-deftest agent-shell-studio-repository-context/linked-without-resolvable-main ()
  "Bare and separate metadata group by common directory, never by sibling order."
  (dolist (bare '(t nil))
    (agent-shell-studio-repository-tests--with-temp-dir (root)
      (let ((main (concat root "source/"))
            (common (concat root "metadata/"))
            (one (concat root "one/"))
            (two (concat root "two/")))
        (make-directory main)
        (unless bare
          (agent-shell-studio-repository-tests--git
           main "init" "--quiet" "--separate-git-dir" (directory-file-name common)))
        (agent-shell-studio-repository-tests--init main)
        (when bare
          (agent-shell-studio-repository-tests--git root "clone" "--quiet" "--bare" main common))
        (dolist (checkout (list one two))
          (agent-shell-studio-repository-tests--git
           (if bare common main) "worktree" "add" "--quiet" "--detach" checkout))
        (dolist (order (list (list one two) (list two one)))
          (agent-shell-studio-repository-clear-cache)
          (dolist (checkout (if bare order (append order (list main))))
            (let ((context (agent-shell-studio-repository-context checkout)))
              (should (equal (plist-get context :checkout) checkout))
              (should (equal (plist-get context :id) common))
              (should-not (equal (plist-get context :main) common)))))
        (should-not (agent-shell-studio-repository-context common))))))

(ert-deftest agent-shell-studio-repository-context/old-git-porcelain ()
  "Keep a normal linked checkout grouped if Git rejects NUL porcelain."
  (agent-shell-studio-repository-tests--with-temp-dir (root)
    (let ((main (concat root "main checkout/")) (linked (concat root "linked/"))
          (git (symbol-function 'agent-shell-studio-repository--git)))
      (agent-shell-studio-repository-tests--init main)
      (agent-shell-studio-repository-tests--git main "worktree" "add" "--detach" linked)
      (cl-letf (((symbol-function 'agent-shell-studio-repository--git)
                 (lambda (dir &rest args)
                   (unless (and (member "worktree" args) (member "-z" args))
                     (apply git dir args)))))
        (should (equal (agent-shell-studio-repository-context linked)
                       `(:id ,main :checkout ,linked :main ,main)))))))

(ert-deftest agent-shell-studio-repository-context/remote-home-stays-opaque ()
  (cl-letf (((symbol-function 'tramp-maybe-open-connection)
             (lambda (&rest _) (ert-fail "Remote home expanded during discovery"))))
    (let ((default-directory "/ssh:studio.invalid:~/src/"))
      (should-not (agent-shell-studio-repository-context default-directory))
      (should-not (agent-shell-studio-repository-context "subdir/")))))

(ert-deftest agent-shell-studio-repository-context/symlink ()
  "Return canonical paths when entered through symlink aliases."
  (agent-shell-studio-repository-tests--with-temp-dir (directory)
    (let ((main (expand-file-name "main checkout/" directory))
          (linked (expand-file-name "linked checkout/" directory))
          (main-alias (expand-file-name "main alias" directory))
          (linked-alias (expand-file-name "linked alias" directory)))
      (agent-shell-studio-repository-tests--init main)
      (make-symbolic-link main main-alias)
      (agent-shell-studio-repository-tests--git
       main-alias "worktree" "add" "--quiet" "--detach" linked)
      (make-symbolic-link linked linked-alias)
      (should (equal (agent-shell-studio-repository-context linked-alias)
                     `(:id ,main :checkout ,linked :main ,main)))
      (should (equal (agent-shell-studio-repository-context main-alias)
                     `(:id ,main :checkout ,main :main ,main))))))

(ert-deftest agent-shell-studio-repository-context/non-git ()
  "Return nil for an ordinary directory."
  (agent-shell-studio-repository-tests--with-temp-dir (directory)
    (should-not (agent-shell-studio-repository-context directory))))

(ert-deftest agent-shell-studio-repository-context/bare-repository ()
  "Return nil for a bare Git directory without a checkout."
  (agent-shell-studio-repository-tests--with-temp-dir (directory)
    (agent-shell-studio-repository-tests--git directory "init" "--quiet" "--bare")
    (should-not (agent-shell-studio-repository-context directory))))

(ert-deftest agent-shell-studio-repository-context/remote-directory ()
  "Return nil for a remote directory without starting a Git process."
  (cl-letf (((symbol-function 'call-process)
             (lambda (&rest args) (ert-fail (list 'call-process args))))
            ((symbol-function 'process-file)
             (lambda (&rest args) (ert-fail (list 'process-file args)))))
    (should-not (agent-shell-studio-repository-context "/ssh:example.invalid:/src/"))))

(ert-deftest agent-shell-studio-repository-context/ignores-git-directory-overrides ()
  "Resolve the requested path with an unrelated Git directory in the environment."
  (agent-shell-studio-repository-tests--with-temp-dir (directory)
    (let* ((outer (expand-file-name "outer/" directory))
           (nested (expand-file-name "nested/" outer))
           (outside (expand-file-name "outside/" directory)))
      (agent-shell-studio-repository-tests--init outer)
      (agent-shell-studio-repository-tests--init nested)
      (make-directory outside)
      (with-environment-variables
          (("GIT_DIR" (expand-file-name ".git" outer))
           ("GIT_WORK_TREE" outer))
        (should-not (agent-shell-studio-repository-context outside))
        (should (equal (agent-shell-studio-repository-context nested)
                       `(:id ,nested :checkout ,nested :main ,nested)))))))

(ert-deftest agent-shell-studio-repository-context/ignores-git-common-directory-override ()
  "Keep a linked checkout in its family with GIT_COMMON_DIR set elsewhere."
  (agent-shell-studio-repository-tests--with-temp-dir (directory)
    (let ((main (expand-file-name "main/" directory))
          (linked (expand-file-name "linked/" directory))
          (other (expand-file-name "other/" directory)))
      (agent-shell-studio-repository-tests--init main)
      (agent-shell-studio-repository-tests--init other)
      (agent-shell-studio-repository-tests--git
       main "worktree" "add" "--quiet" "--detach" linked)
      (with-environment-variables (("GIT_COMMON_DIR" (expand-file-name ".git" other)))
        (should (equal (agent-shell-studio-repository-context linked)
                       `(:id ,main :checkout ,linked :main ,main)))))))

(ert-deftest agent-shell-studio-repository-context/caches-successful-lookup ()
  "Return the cached checkout until the next explicit cache clear."
  (agent-shell-studio-repository-tests--with-temp-dir (directory)
    (agent-shell-studio-repository-tests--init directory)
    (let ((expected `(:id ,directory :checkout ,directory :main ,directory)))
      (should (equal (agent-shell-studio-repository-context directory) expected))
      (delete-directory (expand-file-name ".git" directory) t)
      (should (equal (agent-shell-studio-repository-context directory) expected))
      (agent-shell-studio-repository-clear-cache)
      (should-not (agent-shell-studio-repository-context directory)))))

(ert-deftest agent-shell-studio-repository-context/caches-unsuccessful-lookup ()
  "Rediscover a newly created repository after an explicit cache clear."
  (agent-shell-studio-repository-tests--with-temp-dir (directory)
    (should-not (agent-shell-studio-repository-context directory))
    (agent-shell-studio-repository-tests--init directory)
    (should-not (agent-shell-studio-repository-context directory))
    (agent-shell-studio-repository-clear-cache)
    (should (equal (agent-shell-studio-repository-context directory)
                   `(:id ,directory :checkout ,directory :main ,directory)))))

(provide 'agent-shell-studio-repository-tests)
;;; agent-shell-studio-repository-tests.el ends here
