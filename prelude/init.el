;;; init.el --- Standalone Studio prelude -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(when (version< emacs-version "29.1") (error "Studio Prelude needs Emacs 29.1 or later"))
(dolist (program '("git" "python3"))
  (unless (executable-find program) (error "Studio Prelude needs %s on PATH" program)))
;; Keep dependency compiler diagnostics in their logs during the tour.
(setq native-comp-async-report-warnings-errors 'silent)
(add-to-list 'load-path (file-name-directory load-file-name))
(require 'studio-prelude)
(studio-prelude-load-theme (intern (or (getenv "STUDIO_PRELUDE_THEME") "light")))
(studio-prelude-package-setup (expand-file-name "elpa" user-emacs-directory))
(save-window-excursion (studio-prelude-install))
(studio-prelude-configure studio-prelude-root)
(when (bound-and-true-p module-file-suffix)
  (condition-case err
      (ghostel-ensure-module)
    (user-error (message "Studio Prelude terminal: %s" (error-message-string err)))))
(require 'studio-prelude-quick-start)
(setq initial-buffer-choice #'studio-prelude-quick-start-buffer
      agent-shell-studio-jump-split-by-type t)
(add-hook 'emacs-startup-hook #'studio-prelude-start)

;;; init.el ends here
