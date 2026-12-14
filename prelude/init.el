;;; init.el --- Standalone Studio prelude -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Start with ./prelude/launch [--dark|--light] [--sample].
;; Use ./prelude/launch --install to make this your default setup.
;; Edit the sections below or use Settings on the dashboard.

;;; Code:

(when (version< emacs-version "29.1") (error "Studio Prelude needs Emacs 29.1 or later"))

;; 1. Bootstrap the isolated profile.  Only the scripted tour needs Python.
(unless (executable-find "git") (error "Studio Prelude needs git on PATH"))
(when (and (getenv "STUDIO_PRELUDE_SAMPLE") (not (executable-find "python3")))
  (error "Studio Prelude needs python3 on PATH for --sample"))
;; Keep dependency compiler diagnostics in their logs during the tour.
(setq native-comp-async-report-warnings-errors 'silent
      custom-file (locate-user-emacs-file "custom.el"))
(add-to-list 'load-path (file-name-directory load-file-name))
(require 'studio-prelude)
(studio-prelude-load-theme (intern (or (getenv "STUDIO_PRELUDE_THEME") "dark")))
(studio-prelude-package-setup (expand-file-name "elpa" user-emacs-directory))
(save-window-excursion (studio-prelude-install))

;; 2. Shared setup for this profile and the screenshot tool.
;;    studio-prelude.el            packages, themes and Helm
;;    studio-prelude-workspace.el  sidebar, layout presets, Ghostel and slots
;;    studio-prelude-agents.el     sessions, prompt spinner and diagrams
;;    studio-prelude-keys.el       global keys, AI and Git menus
(studio-prelude-configure studio-prelude-root "FiraCode Nerd Font" 100)

;; 3. Startup.  Only --sample creates a temporary Git repository or
;; starts the local scripted agent.  Normal startup opens the dashboard.
(require 'studio-prelude-quick-start)
(setq initial-buffer-choice #'studio-prelude-quick-start-buffer
      studio-prelude-start-with-sample (equal (getenv "STUDIO_PRELUDE_SAMPLE") "1"))
;; An Emacs started from the tour's terminal should open normally.
(setenv "STUDIO_PRELUDE_SAMPLE" nil)

;; 4. Personal settings live in the profile (prelude/.profile by default).
;; Emacs saves custom settings in custom.el.  Your local.el loads last.
(load custom-file 'noerror 'nomessage)
(load (locate-user-emacs-file "local.el") 'noerror 'nomessage)
;; Track shells even with the sidebar closed.  A disposable tour must
;; never offer or replace the recovery slot for your real workspaces.
(when studio-prelude-start-with-sample
  (setq agent-shell-studio-state-auto-save-interval nil))
(agent-shell-studio-global-mode 1)
(when (bound-and-true-p module-file-suffix)
  (condition-case err
      (ghostel-ensure-module)
    (user-error (message "Studio Prelude terminal: %s" (error-message-string err)))))
(add-hook 'emacs-startup-hook #'studio-prelude-start)

;;; init.el ends here
