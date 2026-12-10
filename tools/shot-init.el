;;; shot-init.el --- Test Emacs profile for Studio screenshots -*- lexical-binding: t; -*-

;;; Commentary:
;; A minimal, self-contained profile: Modus light/dark themes, FiraCode,
;; Agent Shell, Helm, Ghostel, Magit, nerd-icons and this checkout's Studio.  Packages
;; live in STUDIO_SHOT_ELPA (default .build/shot-profile/elpa in the
;; checkout), never in the real ~/.emacs.d.
;;
;; Install or update packages (tools/shot does this on first start):
;;   emacs -Q --batch -l tools/shot-init.el -f studio-shot-install
;; Try the profile interactively:
;;   emacs -Q -l tools/shot-init.el

;;; Code:

(require 'package)

(defconst studio-shot-source
  (file-name-as-directory
   (or (getenv "STUDIO_SHOT_SOURCE")
       (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))))

(defconst studio-shot-studio
  (file-name-as-directory (or (getenv "STUDIO_SHOT_STUDIO") studio-shot-source))
  "Studio checkout the profile loads; defaults to this one.")

(defconst studio-shot-packages '(agent-shell helm ghostel magit nerd-icons)
  "Packages the profile installs, with their dependencies.")

(setq package-user-dir (or (getenv "STUDIO_SHOT_ELPA")
                           (expand-file-name ".build/shot-profile/elpa" studio-shot-source))
      package-gnupghome-dir (expand-file-name "gnupg" package-user-dir)
      package-archives '(("gnu" . "https://elpa.gnu.org/packages/")
                         ("nongnu" . "https://elpa.nongnu.org/nongnu/")
                         ("melpa" . "https://melpa.org/packages/"))
      package-archive-priorities '(("gnu" . 3) ("nongnu" . 2) ("melpa" . 1))
      package-quickstart nil
      ;; Ghostel fetches its prebuilt native module instead of asking.
      ghostel-module-auto-install 'download)
(package-initialize)

(defun studio-shot-install (&optional update)
  "Install missing profile packages; with UPDATE, upgrade installed ones too."
  (interactive "P")
  (package-refresh-contents)
  (dolist (name studio-shot-packages)
    (unless (package-installed-p name) (package-install name)))
  (when update (package-upgrade-all nil))
  (require 'ghostel)
  (unless (file-exists-p (expand-file-name (concat "ghostel-module" module-file-suffix)
                                           (ghostel--module-directory)))
    (ghostel-download-module))
  (message "Profile packages: %s"
           (mapconcat (lambda (name)
                        (format "%s %s" name (package-version-join
                                              (package-desc-version (cadr (assq name package-alist))))))
                      studio-shot-packages ", ")))

(defun studio-shot-installed-p ()
  "Return non-nil when every profile package is installed."
  (seq-every-p #'package-installed-p studio-shot-packages))

;;;; Look

(defconst studio-shot-themes '((light . modus-operandi) (dark . modus-vivendi))
  "Theme used for each screenshot variant.")

(defun studio-shot-load-theme (variant)
  "Switch to the theme for VARIANT, `light' or `dark'."
  (let ((theme (or (alist-get variant studio-shot-themes)
                   (error "Unknown theme variant %S" variant))))
    (mapc #'disable-theme custom-enabled-themes)
    (load-theme theme t)
    (frame-set-background-mode (selected-frame))
    ;; Agent Shell draws its header as an SVG in the colours of the moment.
    (when (fboundp 'agent-shell-buffers)
      (dolist (buffer (agent-shell-buffers))
        (with-current-buffer buffer
          (ignore-errors (agent-shell--update-header-and-mode-line)))))
    variant))

(defun studio-shot-theme-variant ()
  "Return the active theme variant, or nil if none of ours is enabled."
  (car (rassq (car custom-enabled-themes) studio-shot-themes)))

(unless noninteractive
  (setq inhibit-startup-screen t
        initial-scratch-message nil
        ring-bell-function #'ignore
        use-short-answers t
        frame-resize-pixelwise t
        window-resize-pixelwise t
        confirm-kill-processes nil)
  (blink-cursor-mode -1)
  (tool-bar-mode -1)
  (menu-bar-mode -1)
  (when (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))
  (let ((font (or (getenv "STUDIO_SHOT_FONT") "FiraCode Nerd Font")))
    (if (find-font (font-spec :family font))
        (set-face-attribute 'default nil :family font
                            :height (string-to-number (or (getenv "STUDIO_SHOT_FONT_HEIGHT") "100")))
      (message "Font %s is not installed; using the default" font)))
  (studio-shot-load-theme (intern (or (getenv "STUDIO_SHOT_THEME") "light")))

  (add-to-list 'load-path studio-shot-studio)
  (require 'helm)
  (helm-mode 1)
  (require 'magit)
  (require 'ghostel)
  (require 'nerd-icons)
  ;; Studio's status icons come from nerd-icons; use a font that is
  ;; actually installed so every screenshot shows the real glyphs.
  (if-let* ((family (seq-find (lambda (family) (find-font (font-spec :family family)))
                              (list nerd-icons-font-family "Symbols Nerd Font Mono"
                                    "FiraCode Nerd Font Mono" "FiraCode Nerd Font"))))
      (setq nerd-icons-font-family family)
    (message "No Nerd Font is installed; Studio's icons will fall back to text"))
  (require 'agent-shell)
  (require 'agent-shell-studio)
  (setq agent-shell-studio-side 'left
        agent-shell-studio-width 55)
  (keymap-global-set "M-S" #'agent-shell-studio)
  (keymap-global-set "M-C" #'agent-shell-studio-toggle-compact)
  (keymap-global-set "M-J" #'agent-shell-studio-jump)
  (keymap-global-set "M-A" #'agent-shell-studio-toggle-agent-shell)
  (keymap-global-set "M-E" #'agent-shell-studio-toggle-editor)
  (keymap-global-set "M-G" #'agent-shell-studio-toggle-magit)
  (keymap-global-set "M-T" #'agent-shell-studio-toggle-terminal))

;;; shot-init.el ends here
