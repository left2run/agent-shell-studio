;;; agent-shell-studio-queue-tests.el --- Queue interaction regressions -*- lexical-binding: t; -*-

(require 'agent-shell-studio-ui-tests)

(defun agent-shell-studio-queue-test--choose (index action &optional command)
  "Pick INDEX and ACTION using the installed frontend for COMMAND."
  (let ((command (or command 'agent-shell-studio-manage-queue)))
    (if (require 'helm nil t)
        (cl-letf (((symbol-function 'helm)
                   (lambda (&rest args)
                     (let* ((source (plist-get args :sources))
                            (value (cdr (nth index (alist-get 'candidates source))))
                            (fn (if (equal action "Preview") (alist-get 'persistent-action source)
                                  (cdr (assoc action (alist-get 'action source))))))
                       (funcall fn value)))))
          (call-interactively command))
      (let ((prompt-picked nil))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt table &rest _)
                     (if prompt-picked
                         (progn (should (test-completion action table)) action)
                       (setq prompt-picked t)
                       (nth index (all-completions "" table))))))
          (call-interactively command))))))

(ert-deftest agent-shell-studio-queue/sidebar-manages-selected-agents-prompts ()
  "Pick a duplicate by position and inspect the full text of a folded prompt."
  (agent-shell-studio-ui-test--with-panel
    (agent-shell-studio-refresh)
    (agent-shell-studio--select second-dir second t)
    (let* ((a (copy-sequence "same")) (b (copy-sequence a))
           (full "first line\nsecond line")
           (folded (propertize "[region]" 'agent-shell-region-id 1 'agent-shell-region-text full))
           (kill-ring nil)
           (command (key-binding (kbd "Q"))))
      (with-current-buffer first (setq-local agent-shell--state '((:pending-prompts "other agent"))))
      (with-current-buffer second (setq-local agent-shell--state (list (list :pending-prompts a b folded))))
      (agent-shell-studio-queue-test--choose 1 "Move to front" command)
      (should (eq b (car (map-elt (buffer-local-value 'agent-shell--state second) :pending-prompts))))
      (agent-shell-studio-queue-test--choose 1 "Remove" command)
      (unwind-protect
          (progn (agent-shell-studio-queue-test--choose 1 "Preview" command)
                 (with-current-buffer "*Studio Queue Preview*" (should (equal (buffer-string) full))))
        (when-let* ((preview (get-buffer "*Studio Queue Preview*"))) (kill-buffer preview)))
      (agent-shell-studio-queue-test--choose 1 "Copy" command)
      (should (equal (car kill-ring) full))
      (cl-letf (((symbol-function 'agent-shell--prompt-queue-read)
                 (lambda (&rest args) (should (equal (plist-get args :initial) full)) "revised")))
        (agent-shell-studio-queue-test--choose 1 "Edit" command))
      (should (equal (map-elt (buffer-local-value 'agent-shell--state second) :pending-prompts)
                     (list b "revised")))
      (should (equal (map-elt (buffer-local-value 'agent-shell--state first) :pending-prompts)
                     '("other agent")))
      ;; From an editor the visible layout agent takes precedence over the sidebar.
      (let ((pane (split-window)))
        (set-window-buffer pane first)
        (set-window-parameter pane 'agent-shell-studio-layout-role :agent-shell)
        (with-temp-buffer (agent-shell-studio-queue-test--choose 0 "Copy"))
        (should (equal (car kill-ring) "other agent"))))))

(ert-deftest agent-shell-studio-queue/edit-after-dispatch-preserves-replacement ()
  "An edit cannot replace another queued prompt with identical text."
  (with-temp-buffer
    (setq-local major-mode 'agent-shell-mode)
    (let* ((agent-shell-studio-global-mode t)
           (old (copy-sequence "same")) (new (copy-sequence old)))
      (setq-local agent-shell--state (list (list :pending-prompts old)))
      (cl-letf (((symbol-function 'agent-shell--prompt-queue-read)
                 (lambda (&rest _)
                   (map-put! agent-shell--state :pending-prompts (list new))
                   "edited old prompt")))
        (should-error (agent-shell-studio-queue-test--choose 0 "Edit") :type 'user-error))
      (should (eq new (car (map-elt agent-shell--state :pending-prompts)))))))

(ert-deftest agent-shell-studio-queue/restore-keeps-drafts-and-uses-available-input ()
  "Restore to the live shell prompt or Compose, leaving any draft intact."
  (save-window-excursion
    (with-temp-buffer
      (setq-local major-mode 'agent-shell-mode
                  shell-maker--config (make-shell-maker-config :name "Agent")
                  agent-shell--state (agent-shell--make-state
                                      :agent-config '((:identifier . codex) (:buffer-name . "Queue"))
                                      :buffer (current-buffer)))
      (map-put! agent-shell--state :pending-prompts (list "one" "two"))
      (let ((agent-shell-studio-global-mode t)
            (action "Restore to input and remove"))
        (insert "> ")
        (setq-local comint-last-prompt (cons (copy-marker (point-min)) (point-marker)))
        (insert "my draft")
        (should-error (agent-shell-studio-queue-test--choose 0 action) :type 'user-error)
        (should (equal (buffer-string) "> my draft"))
        (delete-region (cdr comint-last-prompt) (point-max))
        (agent-shell-studio-queue-test--choose 0 action)
        (should (equal (buffer-string) "> one"))
        (setq comint-last-prompt nil)
        (let ((view (agent-shell-viewport--buffer :shell-buffer (current-buffer))))
          (unwind-protect
              (progn
                (with-current-buffer view
                  (setq-local agent-shell-viewport--compose-snapshot '((:content . "saved draft"))))
                (should-error (agent-shell-studio-queue-test--choose 0 action) :type 'user-error)
                (with-current-buffer view
                  (should (equal (map-elt agent-shell-viewport--compose-snapshot :content) "saved draft"))
                  (setq-local agent-shell-viewport--compose-snapshot nil))
                (agent-shell-studio-queue-test--choose 0 action)
                (should-not (map-elt agent-shell--state :pending-prompts))
                (with-current-buffer view (should (equal (string-trim (buffer-string)) "two"))))
            (kill-buffer view)))))))

(ert-deftest agent-shell-studio-queue/steer-confirms-and-recovers-undispatched-prompt ()
  "Preserve queue changes on a failed send and target the running session on retry."
  (with-temp-buffer
    (setq-local major-mode 'agent-shell-mode
                agent-shell--state (list '(:session (:id . "active")) '(:supports-steering . t)
                                         (list :pending-prompts "one" "two")))
    (let ((agent-shell-studio-global-mode t) (kill-ring nil) confirmed fail requests)
      (cl-letf (((symbol-function 'shell-maker-busy) (lambda (&rest _) t))
                ((symbol-function 'agent-shell-status) (lambda (&rest _) 'blocked))
                ((symbol-function 'y-or-n-p) (lambda (&rest _) confirmed))
                ((symbol-function 'agent-shell--send-request)
                 (lambda (&rest args)
                   (if fail
                       (progn
                         (agent-shell--prompt-queue-enqueue :prompt "new arrival")
                         (error "Transport unavailable"))
                     (push (plist-get args :request) requests)))))
        (should-error (agent-shell-studio-queue-test--choose 1 "Copy, remove and steer") :type 'user-error)
        (should-not requests)
        (setq confirmed t fail t)
        (should-error (agent-shell-studio-queue-test--choose 1 "Copy, remove and steer"))
        (should (equal (map-elt agent-shell--state :pending-prompts) '("one" "two" "new arrival")))
        (setq fail nil)
        (agent-shell-studio-queue-test--choose 1 "Copy, remove and steer")
        (should (equal (map-elt agent-shell--state :pending-prompts) '("one" "new arrival")))
        (should (equal (car kill-ring) "two"))
        (let ((params (map-elt (car requests) :params)))
          (should (equal (map-elt params 'sessionId) "active"))
          (should (equal (map-elt (elt (map-elt params 'prompt) 0) 'text) "two")))))))

(provide 'agent-shell-studio-queue-tests)
;;; agent-shell-studio-queue-tests.el ends here
