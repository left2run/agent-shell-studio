;;; check-prelude.el --- Exercise the interactive prelude tour -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; From a source checkout, run this against the checkout or an extracted bundle:
;; /path/to/prelude/launch -l "$PWD/tools/check-prelude.el"
;; A graphical or terminal frame is required.  The process exits with the result.

;;; Code:

(require 'ert)

(defvar studio-prelude-check--answered nil)
(add-hook 'agent-shell-studio-agent-turn-completed-hook
          (lambda () (setq studio-prelude-check--answered (current-buffer))))

(defun studio-prelude-check--tour ()
  "Follow the Quick Start keys from the initial frame."
  (condition-case err
      (let ((welcome (window-buffer))
            (deadline (+ (float-time) 15)))
        (should (eq (buffer-local-value 'major-mode welcome) 'studio-prelude-quick-start-mode))
        (should (get-buffer-window agent-shell-studio-buffer-name))
        (should (= (length (window-list)) 2))
        (while (and (not studio-prelude-check--answered) (< (float-time) deadline))
          (accept-process-output nil 0.05))
        (should (buffer-live-p studio-prelude-check--answered))
        (execute-kbd-macro (kbd "M-S RET RET"))
        (should (eq (window-buffer) studio-prelude-check--answered))
        (execute-kbd-macro (kbd "M-G"))
        (should (equal (magit-get-current-branch) "fix/refresh-race"))
        (execute-kbd-macro (kbd "M-T"))
        (should (derived-mode-p 'ghostel-mode))
        (ghostel-char-mode)
        (execute-kbd-macro (kbd "M-E"))
        (should (eq (window-buffer) welcome))
        (princ "Studio prelude tour passed\n" #'external-debugging-output)
        (kill-emacs 0))
    (error
     (princ (format "Studio prelude tour failed: %S\n" err) #'external-debugging-output)
     (kill-emacs 1))))

(add-hook 'emacs-startup-hook (lambda () (run-at-time 0 nil #'studio-prelude-check--tour)) 90)

;;; check-prelude.el ends here
