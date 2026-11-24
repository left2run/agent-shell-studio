;;; agent-shell-studio-compact-tests.el --- Frame-local Compact view -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'agent-shell-studio-frame-layout-tests)
(require 'agent-shell-studio-checkout-terminal-tests)

(defun agent-shell-studio-test--compact-pane (role buffer)
  "Assert ROLE shows BUFFER beside the sidebar; return its sole main window."
  (let ((windows (seq-remove (lambda (w) (window-parameter w 'window-side))
                             (window-list nil 'no-minibuf))))
    (should (= 1 (length windows)))
    (should (eq role (frame-parameter nil 'agent-shell-studio-compact-role)))
    (should (eq role (window-parameter (car windows) 'agent-shell-studio-layout-role)))
    (should (eq buffer (window-buffer (car windows))))
    (car windows)))

(ert-deftest agent-shell-studio-compact/independent-of-layout-and-hidden-roles ()
  (wmtt--with-terminals
    (agent-shell-studio-test--with-second-frame frame
      (let ((original (agent-shell-studio-test--window-views)))
        (with-selected-frame frame
          (agent-shell-studio)
          (agent-shell-studio-set-layout "Rows")
          (agent-shell-studio-state-set-role-hidden main :terminal t)
          (agent-shell-studio--apply-layout main a)
          (select-window (agent-shell-studio-state--layout-window-for-role :editor))
          (agent-shell-studio-toggle-compact)
          (let ((pane (agent-shell-studio-test--compact-pane :editor editor))
                (sidebar (get-buffer-window manager frame)))
            (should sidebar)
            (dolist (command '(agent-shell-studio-toggle-terminal agent-shell-studio-toggle-terminal))
              (funcall command)
              (should (eq pane (agent-shell-studio-test--compact-pane :terminal terminal)))
              (should (eq pane (selected-window))))
            (should (equal (agent-shell-studio-state-hidden-roles main) '(:terminal)))
            (should (equal "Rows" (gethash main agent-shell-studio--layout-overrides)))
            (let ((agent-shell-studio-state-directory (expand-file-name "slots/" root)))
              (agent-shell-studio-state-save "while-compact")
              (let* ((slot (agent-shell-studio-state--read "while-compact"))
                     (ws (car (plist-get slot :workspaces))))
                (should (equal "Rows" (plist-get ws :layout)))
                (should (equal '(:terminal) (plist-get ws :hidden)))))
            (agent-shell-studio-toggle-compact)
            (should-not (frame-parameter frame 'agent-shell-studio-compact-role))
            (should (eq sidebar (get-buffer-window manager frame)))
            (should-not (get-buffer-window terminal frame))
            (should (buffer-live-p terminal))
            (dolist (buf (list a editor g)) (should (get-buffer-window buf frame)))
            (should (= (window-left-column (get-buffer-window a frame))
                       (window-left-column (get-buffer-window g frame))))))
        (should-not (frame-parameter nil 'agent-shell-studio-compact-role))
        (should (equal original (agent-shell-studio-test--window-views)))))))

(ert-deftest agent-shell-studio-compact/omitted-role-can-be-created-but-not-implicitly ()
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (let ((agent-shell-studio-state-layout :editor) (creations 0) existing)
          (cl-letf (((symbol-function 'agent-shell-studio-terminal-for-directory)
                     (lambda (_) existing))
                    ((symbol-function 'agent-shell-studio-ensure-terminal)
                     (lambda (_) (cl-incf creations) (setq existing terminal))))
            (agent-shell-studio)
            (agent-shell-studio--apply-layout main a)
            (select-window (get-buffer-window editor frame))
            (agent-shell-studio-toggle-compact)
            (should (zerop creations))
            (agent-shell-studio-toggle-terminal)
            (agent-shell-studio-toggle-terminal)
            (should (= 1 creations))
            (agent-shell-studio-test--compact-pane :terminal terminal)
            (agent-shell-studio-toggle-compact)
            (should-not (get-buffer-window terminal frame))
            (should (get-buffer-window editor frame))))))))

(ert-deftest agent-shell-studio-compact/failed-requests-and-exit-leave-the-pane-intact ()
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (agent-shell-studio)
        (agent-shell-studio--apply-layout main a)
        (select-window (get-buffer-window editor frame))
        (agent-shell-studio-toggle-compact)
        (let ((before (agent-shell-studio-test--window-views)))
          (dolist (reason '(quit user-error))
            (cl-letf (((symbol-function 'agent-shell-studio--role-buffer)
                       (lambda (&rest _) nil))
                      ((symbol-function 'agent-shell-studio--create-role-buffer)
                       (lambda (&rest _) (signal reason '("Request declined")))))
              (should (eq reason (condition-case err (agent-shell-studio-toggle-agent-shell)
                                   ((error quit) (car err))))))
            (should (equal before (agent-shell-studio-test--window-views))))
          (agent-shell-studio-set-layout "Columns")
          (let ((window-min-width 25))
            (should-error (agent-shell-studio-toggle-compact) :type 'user-error))
          (agent-shell-studio-test--compact-pane :editor editor)
          (should (equal before (agent-shell-studio-test--window-views))))))))

(provide 'agent-shell-studio-compact-tests)
;;; agent-shell-studio-compact-tests.el ends here
