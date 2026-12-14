;;; studio-prelude-install.el --- Install an independent Emacs profile -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; The dashboard and ./prelude/launch --install use the same installer.
;; Prepare the new profile beside the active one before moving any files.

;;; Code:

(require 'seq)
(require 'studio-prelude)

(defvar studio-prelude-installed-p nil
  "Non-nil when started by the installed Emacs init file.")

(defun studio-prelude--entry-exists-p (path)
  "Include dangling links when looking for an existing PATH."
  (or (file-symlink-p path) (file-exists-p path)))

(defun studio-prelude--install-paths ()
  "Return the default init directory followed by files that take precedence."
  (let ((standard (expand-file-name "~/.emacs.d"))
        (xdg (expand-file-name "emacs" (or (getenv "XDG_CONFIG_HOME") "~/.config")))
        (legacy (seq-filter #'studio-prelude--entry-exists-p
                            (mapcar #'expand-file-name '("~/.emacs" "~/.emacs.el" "~/.emacs.elc")))))
    (if (or legacy (studio-prelude--entry-exists-p standard) (not (file-directory-p xdg)))
        (cons standard legacy)
      (list xdg))))

(defun studio-prelude--copy-bundle (destination)
  "Copy the same files as the release archive to DESTINATION."
  (make-directory destination)
  (with-temp-buffer
    (insert-file-contents (expand-file-name "prelude/bundle.txt" studio-prelude-root))
    (dolist (name (split-string (buffer-string) "\n" t))
      (let ((file (expand-file-name name destination)))
        (unless (file-in-directory-p file destination)
          (error "Invalid bundle path %s" name))
        (make-directory (file-name-directory file) t)
        (copy-file (expand-file-name name studio-prelude-root) file nil t)))))

(defun studio-prelude--copy-data (source target)
  "Copy saved data from SOURCE to TARGET, preserving modification times.
Return the paths of links and Git worktrees left in the portable profile."
  (cond
   ((file-symlink-p source) (list source))
   ((file-regular-p source)
    ;; Studio compares slot times to decide whether to offer recovery.
    (copy-file source target nil t)
    nil)
   ((not (file-directory-p source)) nil)
   ((member (file-name-nondirectory source) '("cache" ".cache")) nil)
   ;; Agent Shell also uses its per-project directory for linked
   ;; checkouts.  A filesystem copy would share the original Git index.
   ((equal (file-name-nondirectory source) "worktrees")
    (unless (directory-empty-p source) (list source)))
   (t
    (make-directory target)
    (prog1
        (mapcan (lambda (name)
                  (studio-prelude--copy-data (file-name-concat source name)
                                             (file-name-concat target name)))
                (directory-files source nil directory-files-no-dot-files-regexp))
      (set-file-times target (file-attribute-modification-time (file-attributes source)))))))

(defun studio-prelude--stage-install (directory)
  "Build a profile in the empty DIRECTORY and return paths left behind."
  (studio-prelude--copy-bundle (expand-file-name "studio" directory))
  (dolist (name '("local.el" "custom.el" "bookmarks" "projects" "history"
                  "recentf" "places" "abbrev_defs" "helm-adaptive-history"))
    (let ((file (expand-file-name name user-emacs-directory)))
      (when (file-regular-p file)
        (copy-file file (expand-file-name name directory) nil t))))
  ;; Reuse installed packages, leaving caches and the keyring behind.
  (let ((packages (expand-file-name "elpa" user-emacs-directory)))
    (when (file-directory-p packages)
      (let ((elpa (expand-file-name "elpa" directory)))
        (make-directory elpa)
        (dolist (dir (directory-files packages t "\\`[[:alnum:]].*-[0-9]"))
          (when (and (file-directory-p dir) (not (file-symlink-p dir)))
            (copy-directory dir (expand-file-name (file-name-nondirectory dir) elpa) t))))))
  (with-temp-file (expand-file-name "early-init.el" directory)
    (insert ";;; early-init.el --- Prelude package setup -*- lexical-binding: t; -*-\n"
            "(setq package-enable-at-startup nil)\n"))
  (with-temp-file (expand-file-name "init.el" directory)
    (insert ";;; init.el --- Studio Prelude -*- lexical-binding: t; -*-\n"
            ";; Edit local.el for personal settings.\n"
            "(defvar studio-prelude-installed-p t)\n"
            "(load (locate-user-emacs-file \"studio/prelude/init.el\") nil 'nomessage)\n"))
  ;; Shell Maker keeps prompt history in agent/history, separate from
  ;; Agent Shell's resume list, transcripts and screenshots.
  (mapcan (lambda (name)
            (studio-prelude--copy-data (expand-file-name name user-emacs-directory)
                                       (expand-file-name name directory)))
          '("agent-shell-studio" "agent-shell" "agent" "transient")))

(defun studio-prelude--activate-install (stage target existing)
  "Move EXISTING entries to a backup, then rename STAGE to TARGET.
Restore moved entries on failure.  Return the backup path, if any."
  (let ((backup (when existing
                  (make-temp-file
                   (expand-file-name (format-time-string ".emacs-backup-%Y%m%d-%H%M%S-")
                                     (file-name-directory target)) t)))
        (inhibit-quit t)
        moved installed)
    (unwind-protect
        (progn
          (dolist (file existing)
            (let ((saved (expand-file-name (file-name-nondirectory file) backup)))
              (rename-file file saved)
              (push (cons saved file) moved)))
          (rename-file stage target)
          (setq installed t)
          backup)
      (unless installed
        (dolist (pair moved)
          (rename-file (car pair) (cdr pair)))
        (when backup (delete-directory backup))))))

(defun studio-prelude-install-default ()
  "Offer to back up the current Emacs configuration and install Prelude."
  (interactive)
  (when studio-prelude-installed-p (user-error "Prelude is already the default"))
  (when (version< emacs-version "29.1") (user-error "Studio Prelude needs Emacs 29.1 or later"))
  (unless (executable-find "git") (user-error "Studio Prelude needs git on PATH"))
  (let* ((default-directory studio-prelude-root)
         (paths (studio-prelude--install-paths))
         (target (car paths))
         (existing (seq-filter #'studio-prelude--entry-exists-p paths))
         (use-short-answers nil))
    (when (seq-some (lambda (path)
                      (or (file-equal-p path target) (file-in-directory-p path target)))
                    (list studio-prelude-root user-emacs-directory))
      (user-error "Move the bundle and its profile outside %s before installing" target))
    (let ((prompt (concat (when (file-directory-p user-emacs-directory)
                            (format "Copy settings, saved workspaces, agent history and screenshots from %s.\n"
                                    user-emacs-directory))
                          (when existing
                            (format "Will back up %s.\n" (string-join existing ", ")))
                          (format "Install Prelude as the default in %s? " target))))
      (unless (condition-case nil (yes-or-no-p prompt) (end-of-file nil))
        (user-error "Installation cancelled")))
    (let ((stage (make-temp-file (expand-file-name ".prelude-install-" (file-name-directory target)) t))
          backup skipped)
      (unwind-protect
          (progn
            (setq skipped (studio-prelude--stage-install stage))
            (setq backup (studio-prelude--activate-install stage target existing)))
        (when (file-directory-p stage) (delete-directory stage t)))
      (message "Installed Prelude in %s. %sStart Emacs normally to use it.%s"
               target (if backup (format "Backup saved in %s. " backup) "")
               (if skipped
                   (format "\nKeep the portable profile. Skipped worktrees or links under %s"
                           (string-join skipped ", "))
                 "")))))

(defun studio-prelude-install-batch ()
  "Run the installer's confirmation from the command line."
  (condition-case err
      (studio-prelude-install-default)
    (error
     (message "%s" (error-message-string err))
     (kill-emacs 1))))

(provide 'studio-prelude-install)
;;; studio-prelude-install.el ends here
