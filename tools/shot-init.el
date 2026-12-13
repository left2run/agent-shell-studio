;;; shot-init.el --- Studio prelude for disposable screenshots -*- lexical-binding: t; -*-

;;; Commentary:
;; Keep the screenshot-specific paths, frame settings and package entry points
;; here.  The interactive configuration also ships with the downloadable demo.

;;; Code:

(defconst studio-shot-source
  (file-name-as-directory
   (or (getenv "STUDIO_SHOT_SOURCE")
       (expand-file-name ".." (file-name-directory load-file-name)))))

(defconst studio-shot-studio
  (file-name-as-directory (or (getenv "STUDIO_SHOT_STUDIO") studio-shot-source))
  "Studio checkout loaded by the screenshot profile.")

(add-to-list 'load-path (expand-file-name "prelude" studio-shot-source))
(require 'studio-prelude)
(studio-prelude-package-setup
 (or (getenv "STUDIO_SHOT_ELPA") (expand-file-name ".build/shot-profile/elpa" studio-shot-source)))

(defun studio-shot-installed-p ()
  "Return non-nil when the screenshot packages are installed."
  (seq-every-p #'package-installed-p studio-prelude-packages))

(defun studio-shot-install (&optional update)
  "Prepare the screenshot packages and native terminal module."
  (interactive "P")
  (studio-prelude-install update)
  (require 'ghostel)
  (ghostel-ensure-module))

(defalias 'studio-shot-load-theme #'studio-prelude-load-theme)

(defalias 'studio-shot-theme-variant #'studio-prelude-theme-variant)

(unless noninteractive
  (setq initial-scratch-message nil
        ring-bell-function #'ignore
        frame-resize-pixelwise t
        window-resize-pixelwise t
        confirm-kill-processes nil)
  (blink-cursor-mode -1)
  (studio-prelude-load-theme (intern (or (getenv "STUDIO_SHOT_THEME") "light")))
  (studio-prelude-configure studio-shot-studio
                            (getenv "STUDIO_SHOT_FONT")
                            (string-to-number (or (getenv "STUDIO_SHOT_FONT_HEIGHT") "100")))
  (setq agent-shell-studio-state-auto-save-interval nil)
  (agent-shell-studio-global-mode 1))

;;; shot-init.el ends here
