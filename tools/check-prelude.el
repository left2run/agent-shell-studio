;;; check-prelude.el --- Exercise the interactive prelude -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; From a source checkout, run this against the checkout or an extracted bundle:
;; /path/to/prelude/launch -l "$PWD/tools/check-prelude.el"
;; /path/to/prelude/launch --sample --light -l "$PWD/tools/check-prelude.el"
;; A graphical or terminal frame is required.  The process exits with the result.

;;; Code:

(require 'ert)

(defvar studio-prelude-check--answered nil)
(add-hook 'agent-shell-studio-agent-turn-completed-hook
          (lambda () (setq studio-prelude-check--answered (current-buffer))))

(defun studio-prelude-check--helm ()
  "Check the selected and hovered candidate while switching a live picker."
  (let (samples)
    (minibuffer-with-setup-hook
        (lambda ()
          (unwind-protect
              (with-current-buffer (window-buffer (helm-window))
                (dotimes (_ 2)
                  (let* ((row (overlay-start helm-selection-overlay))
                         (hover (get-char-property row 'mouse-face))
                         (selection (overlay-get helm-selection-overlay 'face)))
                    (push (list (and hover (face-background hover nil t))
                                (face-background selection nil t)
                                (face-background 'hl-line nil t))
                          samples))
                  (studio-prelude-toggle-theme)))
            (push ?\C-g unread-command-events)))
      (call-interactively (key-binding (kbd "M-J"))))
    (should (= (length samples) 2))
    (pcase-dolist (`(,hover ,selection ,line) samples)
      (should (equal hover line))
      (should (equal selection line)))
    (when (display-graphic-p)
      (should-not (equal (car samples) (cadr samples))))))

(defun studio-prelude-check--dashboard ()
  "Check the dashboard, keyboard navigation and shared profile."
  (redisplay t)
  (should (derived-mode-p 'studio-prelude-quick-start-mode))
  (should (string-match-p "Studio" (buffer-string)))
  (should agent-shell-studio-global-mode)
  (let ((install (text-property-any (point-min) (point-max) 'button-data
                                    #'studio-prelude-install-default)))
    (if (bound-and-true-p studio-prelude-installed-p)
        (should-not install)
      (should install)
      (should (eq (key-binding (kbd "i")) #'studio-prelude-install-default))))
  (should (eq confirm-kill-emacs #'y-or-n-p))
  (should (eq (key-binding (kbd "C-x C-c")) #'save-buffers-kill-terminal))
  (should (keymapp (key-binding (kbd "C-x c"))))
  (should (eq (key-binding (kbd "C-x c")) (key-binding (kbd "C-c h"))))
  (should (equal (key-binding (kbd "C-c s")) #'studio-prelude-agent-menu))
  (should (equal (key-binding (kbd "C-c C-s")) #'agent-shell))
  (should (equal (key-binding (kbd "C-c g")) #'studio-prelude-git-menu))
  (should (equal (key-binding (kbd "C-c l L")) #'agent-shell-studio-set-layout))
  (should (equal (key-binding (kbd "C-c S s")) #'agent-shell-spinner-set))
  (should (equal (key-binding (kbd "C-c S n")) #'agent-shell-spinner-next))
  (should (equal (key-binding (kbd "C-c S p")) #'agent-shell-spinner-prev))
  (should (equal (key-binding (kbd "C-c S a")) #'agent-shell-spinner-toggle-fixed-size))
  (should (equal agent-shell-spinner-current-preset "AI goes brrrr"))
  (should (agent-shell-spinner--managed-p))
  (should (equal agent-shell-studio-state-layout
                 '(left-right 70 (left-right 50 :agent-shell (top-bottom :editor :dired))
                              (top-bottom :magit :terminal))))
  (should (eq agent-shell-session-strategy 'prompt))
  (should (file-in-directory-p (studio-prelude-agent-directory "transcripts") user-emacs-directory))
  (should (file-in-directory-p (agent-shell-cache-dir "content") user-emacs-directory))
  (let ((theme (studio-prelude-theme-variant)))
    (should (equal (symbol-name theme) (or (getenv "STUDIO_PRELUDE_THEME") "dark")))
    (execute-kbd-macro (kbd "t"))
    (should-not (eq theme (studio-prelude-theme-variant)))
    (execute-kbd-macro (kbd "t"))
    (should (eq theme (studio-prelude-theme-variant))))
  (execute-kbd-macro (kbd "TAB"))
  (should (eq (button-get (button-at (point)) 'button-data) #'agent-shell-studio-new-project)))

(defun studio-prelude-check--plain (welcome)
  "Open an empty Git project from WELCOME without starting an agent."
  (should-not (featurep 'studio-prelude-sample))
  (should-not studio-prelude--sample-directory)
  (should (timerp agent-shell-studio-state--auto-save-timer))
  (should-not (agent-shell-buffers))
  (should (= (length (window-list)) 1))
  (let ((repo (make-temp-file "studio-prelude-check-" t))
        target)
    (unwind-protect
        (progn
          (should (zerop (process-file "git" nil nil nil "-C" repo "init" "-q")))
          (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) repo)))
            (execute-kbd-macro (kbd "RET")))
          (should (get-buffer-window agent-shell-studio-buffer-name))
          ;; Exercise the session picker shortcut without a provider.
          (cl-letf (((symbol-function 'agent-shell-new-shell)
                     (lambda () (setq target (agent-shell-cwd)))))
            (execute-kbd-macro (kbd "C-c s p")))
          (should (file-equal-p repo target))
          (should-not (agent-shell-buffers))
          (execute-kbd-macro (kbd "M-E"))
          (should (eq (window-buffer) welcome)))
      (delete-directory repo t))))

(defun studio-prelude-check--sample (welcome)
  "Follow the scripted conversation from WELCOME in a --sample launch."
  (should (file-directory-p studio-prelude--sample-directory))
  (should-not agent-shell-studio-state-auto-save-interval)
  (should-not agent-shell-studio-state--auto-save-timer)
  (should (get-buffer-window agent-shell-studio-buffer-name))
  (should (= (length (window-list)) 2))
  (let ((deadline (+ (float-time) 15)))
    (while (and (not studio-prelude-check--answered) (< (float-time) deadline))
      (accept-process-output nil 0.05)))
  (should (buffer-live-p studio-prelude-check--answered))
  (execute-kbd-macro (kbd "M-S RET RET"))
  (should (eq (window-buffer) studio-prelude-check--answered))
  (should (agent-shell-spinner--managed-p))
  (should (file-equal-p shell-maker-root-path studio-prelude--sample-directory))
  (when (boundp 'agent-shell--saved-sessions-file)
    (should (file-in-directory-p agent-shell--saved-sessions-file studio-prelude--sample-directory)))
  (should-not agent-shell-transcript-file-path-function)
  (let ((session (agent-shell-session-id))
        (interprogram-cut-function nil)
        (kill-ring nil))
    (execute-kbd-macro (kbd "M-G"))
    (should (equal (magit-get-current-branch) "fix/refresh-race"))
    (execute-kbd-macro (kbd "M-T"))
    (should (derived-mode-p 'ghostel-mode))
    (ghostel-char-mode)
    (execute-kbd-macro (kbd "M-E"))
    (should (eq (window-buffer) welcome))
    ;; A shell-only action from the editor must reach that exact agent.
    (execute-kbd-macro (kbd "C-c s y"))
    (should (and session (equal (car kill-ring) session))))
  (studio-prelude-check--helm))

(defun studio-prelude-check--tour ()
  "Exercise the launch mode requested on the command line."
  (condition-case err
      (let ((welcome (window-buffer)))
        (studio-prelude-check--dashboard)
        (if studio-prelude-start-with-sample
            (studio-prelude-check--sample welcome)
          (studio-prelude-check--plain welcome))
        (princ "Studio prelude tour passed\n" #'external-debugging-output)
        (kill-emacs 0))
    (error
     (princ (format "Studio prelude tour failed: %S\n" err) #'external-debugging-output)
     (kill-emacs 1))))

(add-hook 'emacs-startup-hook (lambda () (run-at-time 0 nil #'studio-prelude-check--tour)) 90)

;;; check-prelude.el ends here
