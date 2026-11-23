;;; agent-shell-studio-launch-tests.el --- Sidebar launch regressions -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'agent-shell-studio-process-tests)
(require 'agent-shell-studio-repository-tests)
(require 'agent-shell-studio-frame-layout-tests)

(defun agent-shell-studio-launch-tests--confirm-cwd (shell directory trace)
  "Check SHELL's real process directory and ACP launch directory in TRACE."
  (agent-shell-studio-process-tests--wait
   (lambda () (agent-shell-studio-state--agent-shell-ready-p shell)))
  (let ((pid (process-id (agent-shell-studio-state--live-client (agent-shell-studio-compat--state shell)))))
    (with-temp-buffer
      (insert-file-contents trace)
      (goto-char (point-min))
      (let ((record (cl-loop until (eobp) for row = (json-parse-buffer :object-type 'plist)
                             do (forward-line 1)
                             when (and (= pid (plist-get row :pid))
                                       (equal "session/new" (plist-get row :method)))
                             return row)))
        (should record)
        (should (file-equal-p directory (plist-get record :directory)))
        (should (file-equal-p directory (plist-get record :cwd)))))))

(ert-deftest agent-shell-studio-launch/new-shell-does-not-resume-the-live-latest-session ()
  (agent-shell-studio-process-tests--with-worker
    (let ((agent-shell-session-strategy 'latest))
      (write-region "" nil (expand-file-name "offer-latest" wmt-root) nil 'silent)
      (let ((first (agent-shell-studio-compat--start :config config :new-session t :no-focus t)))
        (agent-shell-studio-process-tests--wait
         (lambda () (agent-shell-studio-state--agent-shell-ready-p first)))
        (should (equal "fixture-latest" (agent-shell-session-id :shell-buffer first)))
        (let ((before (agent-shell-buffers)))
          (agent-shell-studio-process-tests--sidebar-key wmt-root first "c")
          (let ((added (cl-set-difference (agent-shell-buffers) before)))
            (should (= 1 (length added)))
            (agent-shell-studio-process-tests--wait
             (lambda () (agent-shell-studio-state--agent-shell-ready-p (car added))))
            (should (agent-shell-studio-state--agent-shell-ready-p first))
            (should (equal "fixture-latest" (agent-shell-session-id :shell-buffer first)))
            (should-not (equal "fixture-latest" (agent-shell-session-id :shell-buffer (car added))))
            (dolist (shell (list first (car added)))
              (agent-shell-studio-process-tests--confirm-turn shell trace))))))))

(ert-deftest agent-shell-studio-launch/new-shell-in-selected-linked-checkout ()
  (agent-shell-studio-process-tests--with-worker
    (let ((store (expand-file-name "family.git/" wmt-root))
          (one (expand-file-name "one/" wmt-root))
          (two (expand-file-name "two/" wmt-root)))
      (agent-shell-studio-repository-tests--git wmt-root "commit" "--allow-empty" "-m" "seed")
      (agent-shell-studio-repository-tests--git wmt-root "clone" "--bare" "." store)
      (dolist (dir (list one two))
        (agent-shell-studio-repository-tests--git store "worktree" "add" "--detach" dir))
      (let ((old (agent-shell-studio-process-tests--start one config))
            (git (magit-status-setup-buffer two)))
        (agent-shell-studio-select)
        (with-selected-window (get-buffer-window agent-shell-studio-buffer-name)
          (agent-shell-studio-refresh)
          (setq agent-shell-studio--navigation-level 'shells)
          (agent-shell-studio--select store git t)
          (agent-shell-studio--apply-layout store old)
          (let ((context (agent-shell-studio-current-selection)))
            (should (eq old (plist-get context :agent-buffer)))
            (should (file-equal-p two (plist-get context :directory))))
          (call-interactively (key-binding (kbd "c"))))
        (let ((new (car (delq old (copy-sequence (agent-shell-buffers))))))
          (should new)
          (agent-shell-studio-launch-tests--confirm-cwd new two trace)
          (should (eq new (agent-shell-studio-state--layout-agent-shell-buffer)))
          (let ((editor (agent-shell-studio-state--layout-window-for-role :editor)))
            (should (window-live-p editor))
            (should-not (eq new (window-buffer editor)))
            (with-selected-window editor
              (with-temp-buffer
                (insert "only the new checkout should receive this")
                (set-mark (point-min))
                (let ((mark-active t) (transient-mark-mode t))
                  (agent-shell-studio-state-send-region-to-layout-agent-shell)))))
          (should (string-match-p "only the new checkout" (with-current-buffer new (buffer-string))))
          (should-not (string-match-p "only the new checkout" (with-current-buffer old (buffer-string))))
          (agent-shell-studio-process-tests--confirm-turn new trace "only the new checkout"))))))

(ert-deftest agent-shell-studio-launch/header-without-magit-uses-agents-linked-checkout ()
  (agent-shell-studio-process-tests--with-worker
    (let ((linked (expand-file-name "linked/" wmt-root)))
      (agent-shell-studio-repository-tests--git wmt-root "commit" "--allow-empty" "-m" "seed")
      (agent-shell-studio-repository-tests--git wmt-root "worktree" "add" "--detach" linked)
      (let ((old (agent-shell-studio-process-tests--start linked config)))
        (agent-shell-studio-process-tests--sidebar-key wmt-root old "^")
        (with-selected-window (get-buffer-window agent-shell-studio-buffer-name)
          (should-not (cdr (agent-shell-studio--navigation-target)))
          (should-not (alist-get :magit (plist-get (agent-shell-studio-current-selection) :role-buffers)))
          (call-interactively (key-binding (kbd "c"))))
        (let ((new (car (remq old (agent-shell-buffers)))))
          (should new)
          (agent-shell-studio-launch-tests--confirm-cwd new linked trace))))))

(ert-deftest agent-shell-studio-launch/child-then-header-use-different-checkouts ()
  (wmft--with-family
    (let (launched)
      (cl-letf (((symbol-function 'agent-shell-studio-compat--new-shell)
                 (lambda (dir _config _no-display) (push dir launched))))
        (agent-shell-studio-toggle)
        (with-selected-window (get-buffer-window manager)
          (agent-shell-studio--select main h t)
          (call-interactively (key-binding (kbd "RET")))
          (agent-shell-studio--select main a t)
          (call-interactively (key-binding (kbd "c")))
          (call-interactively (key-binding (kbd "^")))
          (call-interactively (key-binding (kbd "c"))))
        ;; The active Agent child is in main; the header's Git selection is linked.
        (should (equal (nreverse launched) (list main wt)))))))

(ert-deftest agent-shell-studio-launch/sidebar-header-versus-invoking-frames-layout ()
  (wmft--with-family
    (let* ((other (concat root "other/"))
           (status (wmt--make-shell-buffer " *launch-other-git*" other))
           (fresh (wmt--make-shell-buffer " *launch-other-agent*" other))
           launched)
      (push status buffers)
      (push fresh buffers)
      (agent-shell-studio-repository-tests--init other)
      (with-current-buffer status (setq major-mode 'magit-status-mode))
      (with-current-buffer fresh (setq major-mode 'agent-shell-mode))
      (cl-letf (((symbol-function 'agent-shell-buffers) (lambda (&rest _) (list a b c fresh)))
                ((symbol-function 'agent-shell-studio-compat--new-shell)
                 (lambda (dir _config _no-display)
                   (push dir launched)
                   (if (equal dir other) fresh b))))
        (agent-shell-studio-toggle)
        (with-selected-window (get-buffer-window manager)
          (agent-shell-studio--select main h t)
          (agent-shell-studio--apply-layout main a))
        (agent-shell-studio-test--with-second-frame second
          (with-selected-frame second
            (with-current-buffer manager
              (agent-shell-studio--select other status t)
              (agent-shell-studio-navigate-up)))
          (with-selected-window (get-buffer-window manager)
            (should (equal other agent-shell-studio-card--selected-id))
            (should (equal main (plist-get (agent-shell-studio-current-selection) :workspace-id)))
            (call-interactively (key-binding (kbd "c")))
            (should (eq fresh (gethash other agent-shell-studio--last-shell)))
            (should (equal main (plist-get (agent-shell-studio-current-selection) :workspace-id))))
          (with-selected-window (agent-shell-studio-state--layout-window-for-role :editor)
            (call-interactively #'agent-shell-studio-new-shell))
          (should (equal (nreverse launched) (list other wt))))))))

(ert-deftest agent-shell-studio-launch/temporary-keeps-allocated-directory ()
  (agent-shell-studio-process-tests--with-worker
    (let ((temporary-file-directory wmt-root))
      (dolist (resolver (list nil (lambda () wmt-root)))
        (let* ((agent-shell-cwd-function resolver)
               (shell (agent-shell-new-temp-shell :config config :no-display t))
               (scratch (agent-shell-studio-compat--temporary-p shell)))
          (should (and scratch (not (file-equal-p scratch wmt-root))))
          (agent-shell-studio-launch-tests--confirm-cwd shell scratch trace))))))

(provide 'agent-shell-studio-launch-tests)
;;; agent-shell-studio-launch-tests.el ends here
