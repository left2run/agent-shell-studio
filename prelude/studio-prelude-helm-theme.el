;;; studio-prelude-helm-theme.el --- Helm faces following the active theme -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(deftheme studio-prelude-helm
  "Helm and installed extensions styled with standard theme faces.")

(let ((groups
       '((header-line
          helm-header helm-top-columns)
         ((bold font-lock-keyword-face)
          helm-source-header helm-rg-title-face
          helm-rg-directory-header-face)
         (hl-line
          helm-selection helm-selection-line
          helm-rg-preview-line-highlight)
         (match
          helm-match helm-match-item
          helm-grep-match helm-rg-match-text-face
          helm-lisp-show-completion)
         (region
          helm-visible-mark helm-ff-prefix
          helm-mode-prefix helm-header-line-left-margin
          helm-ff-rsync-progress-2)
         (mode-line
          helm-candidate-number helm-ff-rsync-progress-1)
         (mode-line-inactive
          helm-candidate-number-suspended helm-ff-rsync-progress-3)
         (default
          helm-eob-line helm-mark-prefix
          helm-buffer-file helm-ff-file
          helm-ff-nofile helm-bookmark-file
          helm-completions-detailed helm-ucs-char
          helm-ff-rsync-progress-svg)
         (shadow
          helm-separator helm-dim-prompt
          helm-buffer-size helm-indirect-buffer
          helm-ff-backup-file helm-ff-file-extension
          helm-M-x-short-doc helm-command-minor-active-mode
          helm-completions-annotations helm-lisp-completion-info
          helm-rg-base-rg-cmd-face helm-rg-inactive-arg-face
          helm-rg-colon-separator-ripgrep-output-face helm-system-packages-descriptions
          helm-org-rifle-separator)
         (link
          helm-action helm-bookmark-w3m)
         (minibuffer-prompt
          helm-minibuffer-prompt helm-prefarg)
         (help-key-binding
          helm-M-x-key helm-completions-key-binding)
         (dired-directory
          helm-ff-directory helm-ff-dotted-directory
          helm-ff-dirs helm-buffer-directory
          helm-bookmark-directory helm-rg-directory-cmd-face)
         (dired-symlink
          helm-ff-symlink helm-ff-dotted-symlink-directory
          helm-ff-truename)
         (dired-broken-symlink
          helm-ff-invalid-symlink helm-history-deleted
          helm-bookmark-file-not-found)
         (error
          helm-ff-denied helm-buffer-saved-out
          helm-completion-invalid helm-rg-error-message
          helm-lsp-diag-error helm-ls-git-conflict-face
          helm-ls-git-deleted-not-staged-face helm-ls-git-deleted-and-staged-face)
         (warning
          helm-ff-suid helm-buffer-not-saved
          helm-buffer-modified helm-no-file-buffer-modified
          helm-resume-need-update helm-delete-async-message
          helm-ff-rsync-progress helm-lsp-diag-warning
          helm-ls-git-modified-not-staged-face helm-ls-git-modified-and-staged-face
          helm-ls-git-added-modified-face helm-system-packages-orphans
          helm-system-packages-residuals)
         (success
          helm-ff-executable helm-grep-finish
          helm-fd-finish helm-locate-finish
          helm-command-major-active-mode helm-rg-active-arg-face
          helm-ls-git-added-copied-face helm-system-packages-explicit)
         (font-lock-function-name-face
          helm-grep-file helm-etags-file
          helm-moccur-buffer helm-rg-file-match-face
          helm-eshell-prompts-buffer-name helm-helper
          helm-bookmark-info helm-bookmark-man
          helm-ls-git-branches-name helm-ls-git-branches-name-current)
         (line-number
          helm-grep-lineno helm-rg-line-number-match-face
          helm-eshell-prompts-promptidx)
         (font-lock-keyword-face
          helm-buffer-process helm-history-remote
          helm-grep-cmd-line helm-ls-git-branches-current
          helm-system-packages-groups)
         (font-lock-type-face
          helm-buffer-archive helm-ff-socket
          helm-ff-pipe helm-lsp-container-face
          helm-bookmark-gnus helm-system-packages-dependencies
          helm-system-packages-virtual)
         (font-lock-constant-face
          helm-buffer-renamed-out helm-rg-extra-arg-face
          helm-time-zone-current helm-bookmark-addressbook
          helm-system-packages-locals helm-system-packages-pinned
          helm-ls-git-renamed-modified-face)
         (font-lock-comment-face
          helm-non-file-buffer helm-time-zone-home
          helm-ls-git-untracked-face)
         (font-lock-doc-face
          helm-tooltip helm-lsp-diag-info)
         (font-lock-warning-face
          helm-command-debug-active))))
  (apply #'custom-theme-set-faces 'studio-prelude-helm
         (mapcan
          (lambda (group)
            (mapcar (lambda (face)
                      `(,face ((t (:inherit ,(car group))))))
                    (cdr group)))
          groups)))

(provide-theme 'studio-prelude-helm)
;;; studio-prelude-helm-theme.el ends here
