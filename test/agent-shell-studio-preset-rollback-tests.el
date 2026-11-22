;;; agent-shell-studio-preset-rollback-tests.el --- Rejected workspace layouts -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'agent-shell-studio-frame-layout-tests)

(ert-deftest agent-shell-studio-preset-rollback/rejection-survives-save-and-reentry ()
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (let ((agent-shell-studio-state-directory (expand-file-name "slots/" root))
              (agent-shell-studio-state--last-slot nil)
              (was-enabled agent-shell-studio-global-mode))
          (unwind-protect
              (progn
                (agent-shell-studio)
                (agent-shell-studio-set-layout "Compact")
                (let* ((window-min-width 22)
                       (before (agent-shell-studio-test--window-views))
                       (failure (should-error (agent-shell-studio-set-layout "Columns")
                                              :type 'user-error)))
                  (should (string-match-p "Cannot fit Columns" (error-message-string failure)))
                  (should (equal before (agent-shell-studio-test--window-views)))
                  (agent-shell-studio-state-save "after-rejection")
                  (let* ((slot (agent-shell-studio-state--read "after-rejection"))
                         (workspace (seq-find (lambda (ws) (equal (plist-get ws :id) main))
                                              (plist-get slot :workspaces))))
                    (should (equal (plist-get workspace :layout) "Compact")))
                  (agent-shell-studio-navigate-up)
                  (agent-shell-studio-activate)
                  (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :editor))
                              editor))
                  (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :agent-shell))
                              a))
                  (should-not (get-buffer-window g frame))
                  (should-not (get-buffer-window terminal frame))))
            (with-current-buffer manager (agent-shell-studio--stop-refresh))
            (unless was-enabled (agent-shell-studio-global-mode -1))))))))

(ert-deftest agent-shell-studio-preset-rollback/quit-keeps-inheritance ()
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (let ((was-enabled agent-shell-studio-global-mode))
      (unwind-protect
          (progn
            (agent-shell-studio-set-layout :default)
            (cl-letf (((symbol-function 'split-window) (lambda (&rest _) (signal 'quit nil))))
              (should (eq 'quit (condition-case nil (agent-shell-studio-set-layout "Compact")
                                  (quit 'quit)))))
            (should (eq :absent (gethash main agent-shell-studio--layout-overrides :absent))))
        (unless was-enabled (agent-shell-studio-global-mode -1))))))

(provide 'agent-shell-studio-preset-rollback-tests)
;;; agent-shell-studio-preset-rollback-tests.el ends here
