;;; agent-shell-studio-restore-selection-tests.el --- Partial slot selection -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'agent-shell-studio-process-tests)
(require 'agent-shell-studio-repository-tests)
(require 'agent-shell-studio-frame-layout-tests)

(defmacro agent-shell-studio-restore-selection-tests--git-only (marker)
  "Restore Git and an unavailable favourite, using worker fault MARKER."
  `(agent-shell-studio-process-tests--with-worker
    (let* ((marker ,marker)
           (other (expand-file-name "sibling/" wmt-root))
           (agent-shell-studio-state-restore-applies-layout t)
           (agent-shell-studio-state-restore-session-timeout 1.5)
           (records (list (wmt--workspace-record
                           wmt-root wmt-root :agent-shells
                           (list (list :config-id 'studio-local-test :session-id "favorite")))
                          (wmt--workspace-record
                           other other :magit-directories nil :agent-shells
                           (list (list :config-id 'studio-local-test :session-id "healthy"))))))
      (agent-shell-studio-repository-tests--init other)
      (write-region "" nil (expand-file-name marker wmt-root) nil 'silent)
      (agent-shell-studio-state--write
       "mixed" (wmt--workspace-state records '(left-right :agent-shell :magit)))
      (agent-shell-studio-state-restore "mixed")
      (let ((job agent-shell-studio-state--restore-job))
        (agent-shell-studio-process-tests--wait (lambda () (not agent-shell-studio-state--restore-job)))
        (should (= (length (plist-get job :failures)) (if (equal marker "fail-initialize") 1 0)))
        (should (= (length (plist-get job :fresh-starts)) (if (equal marker "reject-resume") 1 0))))
      (let ((git (gethash wmt-root agent-shell-studio--last-magit))
            (healthy (gethash other agent-shell-studio--last-shell))
            (unavailable (seq-find (lambda (buf) (file-equal-p wmt-root (buffer-local-value 'default-directory buf)))
                                   (agent-shell-buffers))))
        (should (buffer-live-p unavailable))
        (should (equal "healthy" (agent-shell-session-id :shell-buffer healthy)))
        (should (eq git (window-buffer (agent-shell-studio-state--layout-window-for-role :magit))))
        (should-not (agent-shell-studio-state--layout-window-for-role :agent-shell))
        (agent-shell-studio-refresh)
        (let ((selection (agent-shell-studio-current-selection)))
          (should (equal (plist-get selection :workspace-id) wmt-root))
          (should (eq git (alist-get :magit (plist-get selection :role-buffers))))
          (should-not (plist-get selection :agent-buffer))
          (should-not (alist-get :agent-shell (plist-get selection :role-buffers))))
        (should-not (gethash wmt-root agent-shell-studio--last-shell))
        (with-current-buffer (agent-shell-studio--buffer)
          (should-not agent-shell-studio--selected-shell)
          ;; An intentional visit can still select the live transcript.
          (agent-shell-studio--select wmt-root unavailable)
          (should (eq unavailable (plist-get (agent-shell-studio-current-selection) :agent-buffer)))
          (agent-shell-studio--select other nil)
          (should (eq healthy (window-buffer (agent-shell-studio-state--layout-window-for-role :agent-shell)))))))))

(ert-deftest agent-shell-studio-restore-selection/git-with-skipped-favorite ()
  (agent-shell-studio-restore-selection-tests--git-only "fail-initialize"))

(ert-deftest agent-shell-studio-restore-selection/git-with-fresh-instead-of-favorite ()
  (agent-shell-studio-restore-selection-tests--git-only "reject-resume"))

(ert-deftest agent-shell-studio-restore-selection/git-switch-keeps-agent-absence-frame-local ()
  (wmft--with-family
    (let* ((agent-shell-studio-state-layout '(left-right :agent-shell :magit))
           (opened (make-hash-table :test #'equal))
           (record (wmt--workspace-record main main :magit-directories (list main wt)))
           (job (list :workspaces (list record) :slot "partial" :total 2 :apply-layout t
                      :opened opened :restored (make-hash-table :test #'eq)))
           (agent-shell-studio-state--restore-job job))
      (puthash (cons :magit main) g opened)
      (puthash (cons :magit wt) h opened)
      (agent-shell-studio-test--with-second-frame second
        (with-selected-frame second
          (agent-shell-studio-state-apply-layout main b :agent-shell main))
        (agent-shell-studio-state--restore-finish job)
        (with-current-buffer manager (agent-shell-studio--select main h))
        (let ((context (agent-shell-studio-current-selection)))
          (should (eq h (alist-get :magit (plist-get context :role-buffers))))
          (should-not (plist-get context :agent-buffer)))
        (should-not (agent-shell-studio-state--layout-window-for-role :agent-shell))
        (with-selected-frame second
          (should (eq b (plist-get (agent-shell-studio-current-selection) :agent-buffer)))
          (should (eq b (window-buffer (agent-shell-studio-state--layout-window-for-role :agent-shell)))))))))

(provide 'agent-shell-studio-restore-selection-tests)
;;; agent-shell-studio-restore-selection-tests.el ends here
