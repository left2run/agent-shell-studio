;;; display-smoke.el --- Exercise Studio in a disposable Emacs -*- lexical-binding: t; -*-

;;; Commentary:
;; Run in a fresh -Q graphical or -nw process with dependencies on load-path.
;; ORIGINAL_HOME names the real home, and STUDIO_DISPLAY_RESULT must name
;; a new file in the disposable HOME.
;; STUDIO_SMOKE_GHOSTEL=1 additionally exercises a real Ghostel subprocess.

;;; Code:

(require 'cl-lib)
(require 'agent-shell-studio)

(defvar ghostel-shell)
(defvar ghostel-macos-login-shell)

(defun agent-shell-studio-test-display-smoke ()
  "Exercise a real Magit sidebar and write the result before exiting."
  (let ((result (getenv "STUDIO_DISPLAY_RESULT"))
        (home (file-name-as-directory (getenv "HOME"))))
    (unless (and result (not (file-exists-p result))
                 (file-in-directory-p result home)
                 (getenv "ORIGINAL_HOME")
                 (not (file-equal-p home (getenv "ORIGINAL_HOME")))
                 (not (bound-and-true-p server-process)))
      (error "Refusing to run outside a fresh, disposable Emacs"))
    (condition-case err
        (let* ((directory (make-temp-file "studio-magit-" t))
               (default-directory (file-name-as-directory directory))
               (agent-shell-studio-width 32)
               (magit (progn (cl-assert (zerop (process-file "git" nil nil nil "init" "-q")))
                             (magit-status-setup-buffer default-directory)))
               (kind (if (display-graphic-p) "GUI" "TTY"))
               (window-min-width 1)
               terminal)
          (unwind-protect
              (progn
                (cl-assert (not agent-shell-studio-global-mode))
                (agent-shell-studio)
                (cl-assert (derived-mode-p 'agent-shell-studio-mode))
                (cl-assert (eq (key-binding [down]) #'agent-shell-studio-next))
                (cl-assert (eq (key-binding [up]) #'agent-shell-studio-prev))
                (cl-assert (eq (key-binding (kbd "^")) #'agent-shell-studio-navigate-up))
                (call-interactively (key-binding [down]))
                (call-interactively (key-binding [up]))
                (agent-shell-studio-activate)
                (cl-assert (eq magit (alist-get :magit
                                                (plist-get (agent-shell-studio-current-selection)
                                                           :role-buffers))))
                (redisplay t)
                (cl-letf (((symbol-function 'image-type-available-p) #'ignore))
                  (cl-assert (not (agent-shell-studio--folder-icon)))
                  (cl-assert (not (agent-shell-studio-git--git-icon)))
                  (agent-shell-studio-refresh)
                  (redisplay t))
                (when (equal (getenv "STUDIO_SMOKE_GHOSTEL") "1")
                  (require 'ghostel)
                  (let ((ghostel-shell "/bin/sh")
                        (ghostel-macos-login-shell nil)
                        (before (selected-window)))
                    (setq terminal (agent-shell-studio-ensure-terminal directory))
                    (cl-assert (buffer-live-p terminal))
                    (cl-assert (process-live-p (get-buffer-process terminal)))
                    (with-current-buffer terminal
                      (setq default-directory home)
                      (rename-buffer " *studio renamed terminal*" t))
                    (cl-assert (eq terminal (agent-shell-studio-ensure-terminal directory)))
                    (cl-assert (eq (selected-window) before))))
                (agent-shell-studio-global-mode -1)
                (cl-assert (buffer-live-p magit))
                (cl-assert (not (get-buffer agent-shell-studio-buffer-name)))
                (with-temp-file result
                  (insert (format "%s %s: navigation, image fallback and disable passed%s\n"
                                  emacs-version kind
                                  (if terminal "; Ghostel create/reuse passed" "")))))
            (when (buffer-live-p terminal)
              (when-let* ((proc (get-buffer-process terminal)))
                (set-process-query-on-exit-flag proc nil)
                (delete-process proc))
              (kill-buffer terminal))
            (kill-buffer magit)
            (delete-directory directory t))
          (kill-emacs 0))
      (error
       (with-temp-file result (prin1 err (current-buffer)))
       (kill-emacs 1)))))

;;; display-smoke.el ends here
