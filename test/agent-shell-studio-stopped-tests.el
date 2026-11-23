;;; agent-shell-studio-stopped-tests.el --- Retained transcript tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'agent-shell-studio-process-tests)

(defun agent-shell-studio-stopped-tests--traffic (trace)
  "Read the disposable worker's requests from TRACE in wire order."
  (with-temp-buffer
    (insert-file-contents trace)
    (goto-char (point-min))
    (let (records)
      (while (not (eobp))
        (push (json-parse-buffer :object-type 'plist) records)
        (forward-line 1))
      (nreverse records))))

(ert-deftest agent-shell-studio-stopped/restore-sends-only-from-the-new-worker ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((old (agent-shell-studio-process-tests--start wmt-root config))
           (sid (agent-shell-session-id :shell-buffer old))
           (worker (agent-shell-studio-state--live-client (agent-shell-studio-compat--state old))))
      (agent-shell-studio-state-save "before-stop")
      (with-current-buffer old (goto-char (point-max)) (insert "keep this shell draft"))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (agent-shell-studio-process-tests--sidebar-key wmt-root old "k"))
      (agent-shell-studio-process-tests--wait (lambda () (not (process-live-p worker))))
      (should-not (agent-shell-studio-process-tests--restore "before-stop"))
      (let* ((new (agent-shell-studio-state--existing-agent-shell wmt-root sid 'studio-local-test))
             (new-pid (process-id (agent-shell-studio-state--live-client
                                   (agent-shell-studio-compat--state new)))))
        (should-not (eq new old))
        (dolist (enabled '(t nil))
          (unless enabled (agent-shell-studio-global-mode -1))
          (with-current-buffer old
            (let ((before (buffer-string)))
              (should-error (call-interactively (key-binding (kbd "RET"))) :type 'user-error)
              (should-error (shell-maker-submit :input "not another prompt") :type 'user-error)
              (should-error (agent-shell-insert :text "not a prompt" :submit t
                                              :shell-buffer old :no-focus t) :type 'user-error)
              (should-error (agent-shell-prompt-queue "do not queue this") :type 'user-error)
              (dolist (action (list #'agent-shell-prompt-queue-resume
                                    (lambda () (agent-shell-interrupt t))
                                    (lambda () (agent-shell--send-permission-response
                                                :state agent-shell--state :request-id 42 :option-id "once"))))
                (should (string-match-p "Stopped transcript"
                                        (error-message-string (should-error (funcall action) :type 'user-error)))))
              (should (equal-including-properties before (buffer-string)))
              (should-not (map-elt (agent-shell-studio-compat--state) :pending-prompts))
              (should-not (agent-shell-studio-state--live-client (agent-shell-studio-compat--state)))
              (should (equal (agent-shell-session-id :shell-buffer old) sid))
              (goto-char (point-max))
              (insert "!")
              (should (string-suffix-p "!" (agent-shell--input))))))
        (with-current-buffer new
          (goto-char (point-max))
          (insert "send from restored session")
          (call-interactively (key-binding (kbd "RET"))))
        (agent-shell-studio-process-tests--wait
         (lambda () (seq-some (lambda (r) (equal "session/prompt" (plist-get r :method)))
                              (agent-shell-studio-stopped-tests--traffic trace))))
        (let* ((records (agent-shell-studio-stopped-tests--traffic trace))
               (resumed (seq-filter (lambda (r) (equal sid (plist-get r :session))) records)))
          (should (= 2 (length (delete-dups (mapcar (lambda (r) (plist-get r :pid)) records)))))
          (should (= 2 (length resumed)))
          (should (member (plist-get (car resumed) :method) '("session/load" "session/resume")))
          (should (equal "session/prompt" (plist-get (cadr resumed) :method)))
          (should (cl-every (lambda (r) (equal new-pid (plist-get r :pid))) resumed)))))))

(ert-deftest agent-shell-studio-stopped/retained-shutdown-reports-killed ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((shell (agent-shell-studio-process-tests--start wmt-root config))
           (worker (agent-shell-studio-state--live-client (agent-shell-studio-compat--state shell))))
      ;; Relocation shuts down both its source and any discarded candidate here,
      ;; without going through the sidebar Stop command.
      (with-current-buffer shell (agent-shell-studio-compat--shutdown))
      (agent-shell-studio-process-tests--wait (lambda () (not (process-live-p worker))))
      (should (equal "Killed" (agent-shell-studio-agent--get-combined-status shell))))))

(ert-deftest agent-shell-studio-stopped/compose-send-keeps-editable-drafts ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((shell (agent-shell-studio-process-tests--start wmt-root config))
           (worker (agent-shell-studio-state--live-client (agent-shell-studio-compat--state shell)))
           (viewport (agent-shell-viewport--buffer :shell-buffer shell))
           (agent-shell-prefer-viewport-interaction t)
           (agent-shell-viewport-dismiss-on-send nil))
      (with-current-buffer viewport (insert "unsent compose text"))
      (with-current-buffer shell
        (goto-char (point-max)) (insert "unsent shell text")
        (agent-shell-studio-compat--shutdown))
      (agent-shell-studio-process-tests--wait (lambda () (not (process-live-p worker))))
      (dolist (enabled '(t nil))
        (unless enabled (agent-shell-studio-global-mode -1))
        (with-current-buffer viewport
          (let ((draft (buffer-string)))
            (dolist (send '(agent-shell-viewport-compose-send
                            agent-shell-viewport-compose-send-and-wait-for-response
                            agent-shell-viewport-compose-send-and-dismiss
                            agent-shell-viewport-compose-send-and-kill))
              (should-error (call-interactively send) :type 'user-error)
              (should (derived-mode-p 'agent-shell-viewport-edit-mode))
              (should (equal-including-properties draft (buffer-string))))
            ;; A late bootstrap callback must not reinitialise this viewport.
            (should-error (agent-shell--handle :shell-buffer shell) :type 'user-error)
            (should (derived-mode-p 'agent-shell-viewport-edit-mode))
            (should (equal-including-properties draft (buffer-string))))
          (goto-char (point-max))
          (insert "!"))
        (with-current-buffer shell
          (should (equal "unsent shell text" (agent-shell--input)))
          (should-not (agent-shell-studio-state--live-client (agent-shell-studio-compat--state))))))))

(ert-deftest agent-shell-studio-stopped/late-viewport-keeps-its-parked-draft ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((shell (agent-shell-studio-process-tests--start wmt-root config))
           (worker (agent-shell-studio-state--live-client (agent-shell-studio-compat--state shell))))
      (with-current-buffer shell
        (shell-maker-submit :input "first turn")
        (agent-shell-studio-process-tests--wait (lambda () (not (shell-maker-busy))))
        (agent-shell-studio-agent--stop))
      (agent-shell-studio-process-tests--wait (lambda () (not (process-live-p worker))))
      (agent-shell-studio-global-mode -1)
      (with-current-buffer (agent-shell-viewport--buffer :shell-buffer shell)
        (insert "keep the parked draft")
        (agent-shell-viewport-compose-peek-last)
        (should (derived-mode-p 'agent-shell-viewport-view-mode))
        (let ((snapshot (copy-tree agent-shell-viewport--compose-snapshot)))
          (should-error (agent-shell-viewport-reply-yes) :type 'user-error)
          (should (equal snapshot agent-shell-viewport--compose-snapshot)))
        (agent-shell-viewport-reply)
        (should (derived-mode-p 'agent-shell-viewport-edit-mode))
        (should (string-match-p "keep the parked draft" (buffer-string))))
      (with-temp-buffer
        (let ((agent-shell-prefer-viewport-interaction t))
          (should-error (agent-shell-insert :shell-buffer shell :text "do not send" :submit t)
                        :type 'user-error))))))

(ert-deftest agent-shell-studio-stopped/cancel-retains-disconnected-candidate-and-source ()
  (skip-unless (fboundp 'agent-shell-initialized-p))
  (require 'agent-shell-studio-relocate)
  (agent-shell-studio-process-tests--with-worker
    (let* ((old (agent-shell-studio-process-tests--start wmt-root config))
           (dir (expand-file-name "target/" wmt-root))
           (hold (expand-file-name "hold-resume" dir))
           new worker)
      (make-directory dir)
      (write-region "" nil hold nil 'silent)
      (unwind-protect
          (progn
            (with-current-buffer old (agent-shell-studio-relocate dir))
            (agent-shell-studio-process-tests--wait
             (lambda ()
               (and (setq new (plist-get agent-shell-studio-relocate--job :new))
                    (setq worker (agent-shell-studio-state--live-client
                                  (agent-shell-studio-compat--state new))))))
            (delete-process (get-buffer-process new))
            (agent-shell-studio-relocate-cancel)
            (agent-shell-studio-relocate-cancel)
            (agent-shell-studio-process-tests--wait (lambda () (not (process-live-p worker))))
            (should-not agent-shell-studio-relocate--job)
            (dolist (shell (list old new))
              (should (buffer-live-p shell))
              (should (equal "Killed" (agent-shell-studio-agent--get-combined-status shell)))
              (with-current-buffer shell
                (goto-char (point-max))
                (insert "retained draft")
                (let ((before (buffer-string)))
                  (should-error (agent-shell-submit) :type 'user-error)
                  (should-error (shell-maker-submit) :type 'user-error)
                  (should (equal before (buffer-string)))))))
        (delete-file hold)))))

(ert-deftest agent-shell-studio-stopped/unload-removes-input-guards-without-rearming-the-client ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((shell (agent-shell-studio-process-tests--start wmt-root config))
           (state (agent-shell-studio-compat--state shell))
           (worker (agent-shell-studio-state--live-client state))
           (view (save-window-excursion
                   (map-elt (agent-shell-viewport--show-buffer :shell-buffer shell :append "separate compose draft")
                            :buffer))))
      (with-current-buffer shell (agent-shell-studio-agent--stop))
      (with-current-buffer shell (goto-char (point-max)) (insert "independent transcript draft"))
      (agent-shell-studio-process-tests--wait (lambda () (not (process-live-p worker))))
      (unwind-protect
          (progn
            (unload-feature 'agent-shell-studio t)
            (unload-feature 'agent-shell-studio-compat t)
            (should-not (advice-member-p 'agent-shell-studio-compat--check-stopped 'shell-maker-submit))
            (with-current-buffer shell
              (should-not (memq 'agent-shell-studio-compat--schedule-stop-reap kill-buffer-hook))
              (should-error (funcall (map-elt state :client-maker) shell) :type 'user-error)
              (let ((before (buffer-string)))
                (should-error (call-interactively (key-binding (kbd "RET"))) :type 'user-error)
                (should (equal-including-properties before (buffer-string))))
              (should-error (shell-maker-submit) :type 'user-error))
            (with-current-buffer view
              (should (derived-mode-p 'agent-shell-viewport-edit-mode))
              (should (string-search "separate compose draft" (buffer-string)))))
        (require 'agent-shell-studio-compat)
        (require 'agent-shell-studio))
      ;; Loading/enabling the controller again must recognise the survivor.
      (agent-shell-studio-global-mode 1)
      (with-current-buffer shell
        (let ((before (buffer-string)))
          (should-error (shell-maker-submit :input "not on reload") :type 'user-error)
          (should (equal before (buffer-string))))))))

(ert-deftest agent-shell-studio-stopped/disabled-reload-does-not-guard-a-reused-name ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((old (agent-shell-studio-process-tests--start wmt-root config))
           (name (buffer-name old))
           (sid (agent-shell-session-id :shell-buffer old))
           (worker (agent-shell-studio-state--live-client (agent-shell-studio-compat--state old))))
      (with-current-buffer old (agent-shell-studio-agent--stop))
      (agent-shell-studio-process-tests--wait (lambda () (not (process-live-p worker))))
      (agent-shell-studio-global-mode -1)
      (with-current-buffer old (agent-shell-reload))
      (should-not (buffer-live-p old))
      (with-current-buffer (get-buffer name)
        (agent-shell-studio-process-tests--wait
         (lambda () (equal sid (agent-shell-session-id :shell-buffer (current-buffer)))))
        (let ((pid (process-id (agent-shell-studio-state--live-client (agent-shell-studio-compat--state)))))
          (shell-maker-submit :input "from a normal reconnect")
          (agent-shell-studio-process-tests--wait
           (lambda () (seq-some (lambda (r) (and (equal "session/prompt" (plist-get r :method))
                                                 (equal sid (plist-get r :session))
                                                 (equal pid (plist-get r :pid))))
                                (agent-shell-studio-stopped-tests--traffic trace))))))
      (agent-shell-studio-process-tests--wait
       (lambda () (not (advice-member-p #'agent-shell-studio-compat--check-stopped 'shell-maker-submit))))
      (should-not agent-shell-studio-global-mode))))

(provide 'agent-shell-studio-stopped-tests)
;;; agent-shell-studio-stopped-tests.el ends here
