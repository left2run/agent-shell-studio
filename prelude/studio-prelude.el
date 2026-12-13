;;; studio-prelude.el --- Shared Studio demo configuration -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Loaded explicitly by the prelude and the screenshot tool.

;;; Code:

(require 'package)
(require 'seq)

(defconst studio-prelude-root
  (file-name-directory (directory-file-name (file-name-directory load-file-name)))
  "Directory containing the matching Studio sources and guide.")

(defconst studio-prelude-packages '(agent-shell magit helm ghostel nerd-icons))

(defun studio-prelude-package-setup (directory)
  "Use DIRECTORY for the profile's Emacs packages."
  (setq package-user-dir directory
        package-directory-list nil
        package-gnupghome-dir (expand-file-name "gnupg" directory)
        package-archives '(("gnu" . "https://elpa.gnu.org/packages/")
                           ("nongnu" . "https://elpa.nongnu.org/nongnu/")
                           ("melpa" . "https://melpa.org/packages/"))
        package-archive-priorities '(("gnu" . 3) ("nongnu" . 2) ("melpa" . 1))
        package-quickstart nil
        ghostel-module-auto-install 'download)
  (package-initialize))

(defun studio-prelude-install (&optional update)
  "Install the profile packages.  With UPDATE also upgrade installed ones."
  (when (or update (not (seq-every-p #'package-installed-p studio-prelude-packages)))
    (package-refresh-contents)
    (dolist (name studio-prelude-packages)
      (unless (package-installed-p name) (package-install name)))
    (when update (package-upgrade-all nil))))

(defconst studio-prelude-themes '((light . modus-operandi) (dark . modus-vivendi)))

(defun studio-prelude-theme-variant ()
  "Return the active light or dark variant, or nil."
  (car (seq-find (lambda (pair) (custom-theme-enabled-p (cdr pair)))
                 studio-prelude-themes)))

(defun studio-prelude-load-theme (variant)
  "Apply the Modus palette for VARIANT and its matching Helm faces."
  (let ((theme (or (alist-get variant studio-prelude-themes)
                   (user-error "Unknown Studio theme %s (choose light or dark)" variant))))
    (add-to-list 'custom-theme-load-path (expand-file-name "prelude" studio-prelude-root))
    (mapc #'disable-theme custom-enabled-themes)
    (load-theme theme t)
    (load-theme 'studio-prelude-helm t)
    (frame-set-background-mode (selected-frame))
    (when (fboundp 'agent-shell-buffers)
      (dolist (buffer (agent-shell-buffers))
        (with-current-buffer buffer
          (ignore-errors (agent-shell--update-header-and-mode-line)))))
    variant))

(defun studio-prelude-toggle-theme ()
  "Switch between the prelude's light and dark themes."
  (interactive)
  (studio-prelude-load-theme (if (eq (studio-prelude-theme-variant) 'light) 'dark 'light)))

(defun studio-prelude--helm-match-hover-to-selection ()
  "Use the current-line face for Helm's default candidate hover."
  (when-let* ((name (bound-and-true-p helm-buffer))
              (buffer (get-buffer name)))
    (with-current-buffer buffer
      (with-silent-modifications
        (let ((pos (point-min)))
          (while (< pos (point-max))
            (let ((next (next-single-property-change pos 'mouse-face nil (point-max))))
              (when (eq (get-text-property pos 'mouse-face) 'highlight)
                (put-text-property pos next 'mouse-face 'hl-line))
              (setq pos next))))
        (dolist (overlay (overlays-in (point-min) (point-max)))
          (when (eq (overlay-get overlay 'mouse-face) 'highlight)
            (overlay-put overlay 'mouse-face 'hl-line)))))))

(defconst studio-prelude-pane-bindings
  '(("M-S" . agent-shell-studio)
    ("M-J" . agent-shell-studio-jump)
    ("M-C" . agent-shell-studio-toggle-compact)
    ("M-A" . agent-shell-studio-toggle-agent-shell)
    ("M-E" . agent-shell-studio-toggle-editor)
    ("M-D" . agent-shell-studio-toggle-dired)
    ("M-G" . agent-shell-studio-toggle-magit)
    ("M-T" . agent-shell-studio-toggle-terminal)))

(defun studio-prelude-configure (source &optional font height)
  "Load Studio from SOURCE, bind its shortcuts and apply FONT and HEIGHT."
  (add-to-list 'load-path source)
  (require 'hl-line)
  (require 'helm)
  (require 'magit)
  (require 'ghostel)
  (require 'nerd-icons)
  (require 'agent-shell)
  (require 'agent-shell-studio)
  (require 'studio-prelude-agents)
  (add-hook 'helm-after-update-hook #'studio-prelude--helm-match-hover-to-selection)
  (helm-mode 1)
  (setq agent-shell-studio-side 'left
        agent-shell-studio-width 55
        inhibit-startup-screen t
        use-short-answers t)
  (when (display-graphic-p)
    (let ((font (or font "FiraCode Nerd Font")))
      (when (find-font (font-spec :family font))
        (set-face-attribute 'default nil :family font :height (or height 100))))
    (when-let* ((family (seq-find (lambda (name) (find-font (font-spec :family name)))
                                  (list nerd-icons-font-family "Symbols Nerd Font Mono"
                                        "FiraCode Nerd Font Mono" "FiraCode Nerd Font"))))
      (setq nerd-icons-font-family family))
    (tool-bar-mode -1)
    (when (fboundp 'scroll-bar-mode) (scroll-bar-mode -1)))
  (menu-bar-mode -1)
  (dolist (binding studio-prelude-pane-bindings)
    (keymap-global-set (car binding) (cdr binding))
    (keymap-set ghostel-mode-map (car binding) (cdr binding))
    (keymap-set ghostel-char-mode-map (car binding) (cdr binding)))
  ;; Rebuild Ghostel's semi-char map through its option setter.
  (setopt ghostel-keymap-exceptions
          (delete-dups (append (mapcar #'car studio-prelude-pane-bindings)
                               ghostel-keymap-exceptions)))
  (keymap-global-set "C-c l n" #'agent-shell-studio-state-layout-next)
  (keymap-global-set "C-c l p" #'agent-shell-studio-state-layout-prev)
  (keymap-global-set "C-c l l" #'agent-shell-studio-state-layout-set)
  (keymap-global-set "C-c l L" #'agent-shell-studio-set-layout)
  (dotimes (index 9)
    (let ((preset index))
      (keymap-global-set (format "C-c l %d" (1+ preset))
                         (lambda () (interactive) (agent-shell-studio-state-layout-set preset)))))
  (keymap-global-set "C-c a r" #'agent-shell-studio-state-send-region-to-layout-agent-shell)
  (keymap-global-set "C-c a f" #'agent-shell-studio-state-send-file-to-layout-agent-shell))

(provide 'studio-prelude)
;;; studio-prelude.el ends here
