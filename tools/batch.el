;;; batch.el --- Isolated Studio build driver  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run only via build.py, which supplies the disposable home and source tree.
;; Nothing from this file is included in the installable package.

;;; Code:

(require 'cl-lib)
(require 'package)
(require 'subr-x)

(defvar studio-build-root (getenv "STUDIO_BUILD_ROOT"))
(unless (and noninteractive studio-build-root
             (file-in-directory-p user-emacs-directory studio-build-root)
             (file-in-directory-p (getenv "HOME") studio-build-root))
  (error "Run this driver with make, not in a user Emacs"))
(defvar studio-build-source (expand-file-name "src/" studio-build-root))
(defvar studio-build-files (directory-files studio-build-source t "\\.el\\'"))
(defvar studio-build-main (expand-file-name "agent-shell-studio.el" studio-build-source))

(setq package-user-dir (expand-file-name "elpa" user-emacs-directory)
      package-directory-list nil
      package-archives nil
      enable-local-variables nil
      enable-local-eval nil
      create-lockfiles nil
      make-backup-files nil
      custom-file (expand-file-name "custom.el" user-emacs-directory))

(defun studio-build-description (file)
  "Read the package descriptor from FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (package-buffer-info)))

(defun studio-build-prepare ()
  "Generate package metadata and activate only the staged sources."
  (dolist (dir (directory-files package-user-dir t directory-files-no-dot-files-regexp))
    (let* ((name (replace-regexp-in-string "-[0-9].*\\'" "" (file-name-nondirectory dir)))
           (pkg-file (expand-file-name (concat name "-pkg.el") dir)))
      (unless (file-exists-p pkg-file)
        (package-generate-description-file
         (studio-build-description (expand-file-name (concat name ".el") dir)) pkg-file))
      (let ((inhibit-message t))
        (package-generate-autoloads name dir))))
  (package-initialize)
  (dolist (entry package-alist)
    (dolist (req (package-desc-reqs (cadr entry)))
      (unless (package-installed-p (car req) (cadr req))
        (error "%s needs %s >= %s" (car entry) (car req) (package-version-join (cadr req)))))))

(defun studio-build-source-version (package constant)
  "Read the upstream version CONSTANT without loading PACKAGE."
  (let ((file (locate-library (symbol-name package))))
    (unless file (error "Missing required package: %s" package))
    (with-temp-buffer
      (insert-file-contents file)
      (unless (re-search-forward (concat "^(defconst " (symbol-name constant) "[ \t\n]+") nil t)
        (error "No %s version in %s" constant file))
      (let ((version (read (current-buffer))))
        (unless (stringp version) (error "Invalid %s version in %s" constant file))
        version))))

(defun studio-build-versions ()
  "Check semantic versions without preloading dependencies for Studio or ERT."
  (let ((expected (getenv "STUDIO_EXPECT_AGENT"))
        (emacs (getenv "STUDIO_EXPECT_EMACS"))
        (agent (studio-build-source-version 'agent-shell 'agent-shell--version))
        (acp (studio-build-source-version 'acp 'acp-package-version))
        (shell (studio-build-source-version 'shell-maker 'shell-maker-version))
        (requires (package-desc-reqs (cadr (assq 'agent-shell package-alist)))))
    (when (or (version< emacs-version "29.1")
              (and (not (string-empty-p emacs)) (not (version= emacs emacs-version))))
      (error "Unexpected Emacs: %s" emacs-version))
    (when (or (version< agent "0.84.1")
              (and (not (string-empty-p expected)) (not (equal expected agent))))
      (error "Unexpected Agent Shell: %s (profile %s)" agent expected))
    (when (or (version-list-< (version-to-list shell) (cadr (assq 'shell-maker requires)))
              (version-list-< (version-to-list acp) (cadr (assq 'acp requires))))
      (error "Incompatible ACP or Shell Maker for Agent Shell %s" agent))
    (unless (package-installed-p 'magit '(4 0))
      (error "Magit 4.0 or newer is required"))
    (message "Emacs %s; Agent Shell %s; ACP %s; Shell Maker %s; %s"
             emacs-version agent acp shell
             (package-desc-full-name (cadr (assq 'magit package-alist))))))

(defun studio-build-keywords-p (fn keys)
  "Return non-nil when FN advertises the keyword arguments in KEYS."
  (let* ((usage (car (help-split-fundoc (or (documentation fn t) "") fn)))
         (words (and usage (split-string (upcase usage) "[ ()\n\t]+" t))))
    (cl-subsetp (cons "&KEY" keys) words :test #'equal)))

(defun studio-build-check-agent-contracts ()
  "Probe the private launch, send, event and shutdown contracts without a worker."
  (dolist (fn '(agent-shell--start agent-shell--new-shell agent-shell--read-shell-buffer
                agent-shell--shell-buffer agent-shell--get-files-context agent-shell--project-files
                agent-shell-insert agent-shell--current-shell agent-shell-viewport--buffer
                agent-shell-viewport--clean-up
                agent-shell--emit-event agent-shell--shutdown agent-shell-get-mode-name))
    (unless (fboundp fn) (error "Unavailable Agent Shell API: %s" fn)))
  ;; Do not start a process or prompt for a provider just to test launch keywords.
  (dolist (spec '((agent-shell--start "CONFIG" "SESSION-ID" "SESSION-STRATEGY" "NEW-SESSION" "NO-FOCUS")
                  (agent-shell--new-shell "LOCATION" "CONFIG" "NO-DISPLAY")
                  (agent-shell--send-request "STATE" "REQUEST" "BUFFER" "CLIENT" "ON-SUCCESS" "ON-FAILURE")
                  (agent-shell--send-permission-response "STATE")
                  (agent-shell-viewport--show-buffer "SHELL-BUFFER" "SUBMIT" "NO-FOCUS")
                  (agent-shell--read-shell-buffer "PROMPT")))
    (unless (studio-build-keywords-p (car spec) (cdr spec))
      (error "%s lacks required keywords: %s" (car spec) (cdr spec))))
  (unless (zerop (car (func-arity #'agent-shell--project-files)))
    (error "agent-shell--project-files must accept a zero-argument picker call"))
  (with-temp-buffer
    (setq-local major-mode 'agent-shell-mode)
    (setq-local shell-maker--config (make-shell-maker-config :name "Agent"))
    (setq-local agent-shell-session-strategy 'new-deferred)
    (setq-local agent-shell--state (list (cons :buffer (current-buffer)) (list :event-subscriptions)))
    (let* ((target (current-buffer))
           (file (locate-library "agent-shell"))
           (mention (concat "@" (file-name-nondirectory file))))
      (save-window-excursion
        (set-window-buffer (selected-window) target)
        (let ((window (agent-shell--display-buffer target)))
          (unless (and (window-live-p window) (eq (window-buffer window) target))
            (error "agent-shell--display-buffer did not return the target window"))))
      (with-temp-buffer
        (let ((agent-shell-prefer-viewport-interaction nil)
              (text (agent-shell--get-files-context :files (list file)
                                                    :agent-cwd (file-name-directory file))))
          (unless (equal text mention)
            (error "agent-shell--get-files-context failed to format a relative file mention"))
          (agent-shell-insert :text text :shell-buffer target :no-focus t)))
      (unless (string-suffix-p mention (buffer-string))
        (error "agent-shell-insert failed to insert into the specified shell buffer")))
    (unless (and (eq (agent-shell--current-shell) (current-buffer))
                 (eq (agent-shell--shell-buffer :no-create t :no-error t) (current-buffer)))
      (error "Cannot resolve the current Agent Shell buffer"))
    (when (agent-shell-viewport--buffer :shell-buffer (current-buffer) :existing-only t)
      (error "agent-shell-viewport--buffer did not respect :existing-only"))
    (let (received)
      (agent-shell-subscribe-to :shell-buffer (current-buffer) :event 'clean-up
                                :on-event (lambda (event) (setq received event)))
      (agent-shell--emit-event :event 'clean-up :data '((:probe . t)))
      (unless (and (eq (map-elt received :event) 'clean-up)
                   (equal (map-elt received :data) '((:probe . t))))
        (error "agent-shell--emit-event did not deliver the subscribed event")))
    (agent-shell--shutdown))
  (message "Agent Shell: launch, targeted file insertion, viewport lookup, event dispatch and shutdown OK")
  (let ((relocation (and (fboundp 'agent-shell-initialized-p)
                         (boundp 'agent-shell-viewport--suffix)
                         (boundp 'agent-shell-viewport--compose-snapshot)
                         (fboundp 'agent-shell-status)
                         (studio-build-keywords-p 'agent-shell-status '("SHELL-BUFFER"))
                         (studio-build-keywords-p 'agent-shell--start '("CWD")))))
    (message "Agent Shell relocation prerequisites: %s" (if relocation "available" "unavailable"))
    (when (and (member agent-shell--version '("0.98.2" "1.0.5")) (not relocation))
      (error "Expected relocation status and :cwd support on Agent Shell %s" agent-shell--version))))

(defun studio-build-doctor ()
  "Probe the upstream APIs used by Studio without starting an agent."
  (require 'agent-shell)
  (require 'magit)
  (studio-build-check-agent-contracts)
  (dolist (fn '(magit-status-setup-buffer magit-toplevel magit-git-insert
                magit-rebase-in-progress-p magit-merge-in-progress-p
                magit-revert-in-progress-p magit-cherry-pick-in-progress-p magit-get-current-branch
                magit-get-upstream-branch magit-rev-diff-count))
    (unless (fboundp fn) (error "Unavailable Magit API: %s" fn)))
  (dolist (fn '(agent-shell-initialized-p agent-shell-config-option
                agent-shell-set-config-option-value agent-shell-save-traffic))
    (let ((available (fboundp fn)))
      (message "%s: %s" fn (if available "available" "unavailable"))
      (when (and (member agent-shell--version '("0.84.1" "0.98.2" "1.0.5"))
                 (not (eq available (version<= "0.98.2" agent-shell--version))))
        (error "Unexpected %s capability for Agent Shell %s" fn agent-shell--version)))))

(defun studio-build-test (with-helm)
  "Run project ERT cases with Helm activated only when WITH-HELM is non-nil."
  (require 'ert)
  (when with-helm (require 'helm))
  (push studio-build-source load-path)
  (require 'agent-shell-studio)
  (let ((before (ert-select-tests t t))
        (test-dir (expand-file-name "test" studio-build-source)))
    (when (file-directory-p test-dir)
      (push test-dir load-path)
      (dolist (file (directory-files test-dir t "\\.el\\'"))
        (unless (assoc file load-history)
          (load file nil t t))))
    (let ((tests (cl-set-difference (ert-select-tests t t) before))
          (match (getenv "STUDIO_TEST_MATCH")))
      (when match
        (setq tests (cl-remove-if-not
                     (lambda (test)
                       (string-search match (symbol-name (ert-test-name test))))
                     tests))
        (unless tests (error "No ERT tests matched %S" match))
        (message "Focused Studio run: %d tests matching %S" (length tests) match))
      (unless tests (error "No ERT tests in test/*.el"))
      (ert-run-tests-batch-and-exit
       (cons 'member (sort (mapcar #'ert-test-name tests) #'string-lessp))))))

(defun studio-build-check-declarations ()
  "Report incorrect declarations of Studio functions or libraries and return their errors."
  (require 'check-declare)
  (let ((claims (mapcar (lambda (file) (cons file (check-declare-scan file))) studio-build-files))
        (check-declare-ext-errors t)
        errors)
    (pcase-dolist (`(,target . ,decls) (check-declare-sort claims))
      (unless (string-match-p "\\`agent-shell-studio\\(?:-.*\\)?\\.el\\'"
                              (file-name-nondirectory target))
        (setq decls (seq-filter (lambda (decl)
                                  (string-match-p "\\`agent-shell-studio\\(?:-\\|\\'\\)" (cadr decl)))
                                decls)))
      (when decls
        (pcase-dolist (`(,file ,fn ,problem) (check-declare-verify target decls))
          (push fn errors)
          (message "%s: check-declare: %s in %s: %s"
                   (file-name-nondirectory file) fn (file-name-nondirectory target) problem))))
    errors))

(defun studio-build-lint ()
  "Run the package lint gates and fail on any diagnostic."
  (require 'bytecomp)
  (require 'checkdoc)
  (require 'package-lint)
  (push studio-build-source load-path)
  (let ((byte-compile-error-on-warn t)
        (package-lint-main-file studio-build-main)
        (failed (studio-build-check-declarations)))
    (dolist (file studio-build-files)
      (unless (byte-compile-file file) (setq failed t))
      (with-temp-buffer
        (insert-file-contents file t)
        (emacs-lisp-mode)
        (dolist (issue (package-lint-buffer))
          (pcase-let ((`(,line ,col ,type ,description) issue))
            (message "%s:%s:%s: package-lint %s: %s"
                     (file-name-nondirectory file) line col type description))
          (setq failed t))
        (let ((checkdoc-create-error-function
               (lambda (description start _end &optional _unfixable)
                 (message "%s:%s: checkdoc: %s" (file-name-nondirectory file)
                          (line-number-at-pos start) description)
                 (setq failed t)
                 nil)))
          (checkdoc-current-buffer t))))
    (when failed (error "Studio lint failed"))
    (message "Byte compilation, package-lint, checkdoc and internal declarations clean (%s libraries)"
             (length studio-build-files))))

(defun studio-build-package ()
  "Build the tar and local index, then install and require it using package.el."
  (let* ((desc (studio-build-description studio-build-main))
         (name (package-desc-name desc))
         (full (package-desc-full-name desc))
         (dir (expand-file-name "archive/" studio-build-root))
         (tar (expand-file-name (concat full ".tar") dir))
         (index (list 1 (cons name (vector (package-desc-version desc) (package-desc-reqs desc)
                                          (package-desc-summary desc) 'tar
                                          (package-desc-extras desc))))))
    (unless (eq name 'agent-shell-studio) (error "Wrong package name: %s" name))
    (make-directory dir)
    (package-generate-description-file
     desc (expand-file-name "agent-shell-studio-pkg.el" studio-build-source))
    (unless (zerop (call-process (getenv "STUDIO_BUILD_PYTHON") nil t nil "-B"
                                 (expand-file-name "archive.py" (getenv "STUDIO_BUILD_TOOLS"))
                                 tar studio-build-source))
      (error "Could not create package tar"))
    (with-temp-file (expand-file-name "archive-contents" dir) (prin1 index (current-buffer)))
    (when (locate-library "agent-shell-studio") (error "Source tree leaked onto load-path"))
    (let ((package-archives (list (cons "studio" dir)))
          (package-check-signature nil))
      (package-refresh-contents)
      (package-install name))
    (let ((installed (expand-file-name full package-user-dir)))
      (unless (and (file-readable-p (expand-file-name "agent-shell-studio-autoloads.el" installed))
                   (file-in-directory-p (locate-library "agent-shell-studio") installed))
        (error "Installed package or generated autoloads missing"))
      (unless (and (autoloadp (symbol-function name)) (commandp name))
        (error "Missing interactive entry autoload for %s" name))
      (require 'agent-shell-studio-picker)
      (when (or (featurep 'agent-shell-studio) (featurep 'helm)
                (bound-and-true-p agent-shell-studio-global-mode))
        (error "Loading the installed picker activated the controller, Helm or tracking"))
      (save-window-excursion
        (let ((original (window-buffer)) (window-min-width 1))
          (funcall name)
          (unless (and (derived-mode-p 'agent-shell-studio-mode)
                       (bound-and-true-p agent-shell-studio-global-mode)
                       (= 1 (length (seq-filter (lambda (w) (window-parameter w 'window-side))
                                               (window-list nil 'no-minibuf)))))
            (error "Installed entry point did not open exactly one sidebar"))
          (agent-shell-studio-global-mode -1)
          (unless (and (buffer-live-p original)
                       (null (get-buffer agent-shell-studio-buffer-name)))
            (error "Disabling the installed package disturbed existing buffers"))))
      (message "Installed %s, opened its sole sidebar, and disabled it" full))))

(studio-build-prepare)
(studio-build-versions)
(let ((command (getenv "STUDIO_BUILD_COMMAND")))
  (unless (or (member command '("doctor" "deps")) (file-readable-p studio-build-main))
    (error "Missing root library agent-shell-studio.el"))
  (pcase command
    ("deps" nil)
    ("doctor" (studio-build-doctor))
    ("test" (studio-build-test nil))
    ("test-helm" (studio-build-test t))
    ("lint" (studio-build-lint))
    ("package" (studio-build-package))
    (_ (error "Unknown build command: %s" command))))

;;; batch.el ends here
