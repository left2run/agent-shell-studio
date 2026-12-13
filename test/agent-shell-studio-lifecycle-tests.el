;;; agent-shell-studio-lifecycle-tests.el --- Studio lifecycle tests -*- lexical-binding: t; -*-

(require 'agent-shell-studio-test-helper)

(ert-deftest agent-shell-studio-lifecycle/subscriptions-and-advice-have-an-owner ()
  (let ((shell (generate-new-buffer " *studio subscription*"))
        installed removed callback)
    (unwind-protect
        (progn
          (agent-shell-studio-global-mode -1)
          (with-current-buffer shell (setq-local major-mode 'agent-shell-mode))
          (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () (list shell)))
                    ((symbol-function 'agent-shell-subscribe-to)
                     (lambda (&rest args)
                       (setq callback (plist-get args :on-event))
                       (push (plist-get args :shell-buffer) installed) 123))
                    ((symbol-function 'agent-shell-unsubscribe)
                     (lambda (&rest args)
                       (push (cons (current-buffer) (plist-get args :subscription)) removed))))
            (agent-shell-studio-global-mode 1)
            (agent-shell-studio-global-mode 1)
            (should (equal installed (list shell)))
            (should (advice-member-p #'agent-shell-studio-compat--guard-open
                                     'agent-shell--send-request))
            (should (advice-member-p #'agent-shell-studio--launch-temporary-shell
                                     'agent-shell-new-temp-shell))
            (agent-shell-studio-global-mode -1)
            (should (equal removed (list (cons shell 123))))
            (should-not (advice-member-p #'agent-shell-studio-compat--guard-open
                                         'agent-shell--send-request))
            (funcall callback '((:event . input-submitted)))
            (should-not (buffer-local-value 'agent-shell-studio-agent--turn-started-at shell))
            (should-not (advice-member-p #'agent-shell-studio--launch-temporary-shell
                                         'agent-shell-new-temp-shell))
            (should-not (memq #'agent-shell-studio--track-visible-selection window-state-change-hook))
            (should (buffer-live-p shell))))
      (agent-shell-studio-global-mode -1)
      (kill-buffer shell))))

(ert-deftest agent-shell-studio-lifecycle/hidden-sidebar-stops-refresh ()
  (let ((agent-shell-studio-buffer-name " *studio visibility fixture*"))
    (unwind-protect
        (save-window-excursion
          (agent-shell-studio-toggle)
          (with-current-buffer agent-shell-studio-buffer-name
            (should (timerp agent-shell-studio--refresh-timer)))
          (agent-shell-studio-toggle)
          (with-current-buffer agent-shell-studio-buffer-name
            (should-not agent-shell-studio--refresh-timer))
          (agent-shell-studio-toggle)
          (with-current-buffer agent-shell-studio-buffer-name
            (should (timerp agent-shell-studio--refresh-timer))))
      (agent-shell-studio-global-mode -1))))

(ert-deftest agent-shell-studio-lifecycle/observed-ready-session-survives-reenable ()
  (with-temp-buffer
    (let* ((owner (current-buffer))
           (proc (make-pipe-process :name "studio-ready-fixture" :buffer owner :noquery t))
           (initial (agent-shell--make-state)))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () (list owner)))
                    ((symbol-function 'agent-shell-studio-state--readiness-api-available-p)
                     (lambda () nil)))
            (setq-local major-mode 'agent-shell-mode agent-shell--state initial)
            (map-put! initial :client (list (cons :process proc)))
            (map-put! initial :session '((:id . "studio-session")))
            (map-put! initial :initialized t)
            (agent-shell-studio-global-mode 1)
            (agent-shell-studio-state--track-agent-initialization :event 'init-finished)
            (should (agent-shell-studio-state--agent-shell-ready-p owner))
            (agent-shell-studio-global-mode -1)
            (agent-shell-studio-global-mode 1)
            (should (agent-shell-studio-state--agent-shell-ready-p owner))
            (setq-local agent-shell--state (copy-tree initial))
            (should-not (agent-shell-studio-state--agent-shell-ready-p owner)))
        (agent-shell-studio-global-mode -1)
        (delete-process proc)))))

(ert-deftest agent-shell-studio-model/temporary-agent-in-persistent-membership ()
  (let* ((dir (file-name-as-directory temporary-file-directory))
         (shell (wmt--make-shell-buffer " *studio temporary member*" dir))
         (agent-shell-studio-shell-workspaces-functions (list (lambda (_) (list dir)))))
    (unwind-protect
        (progn
          (agent-shell-studio--register-temporary-shell shell)
          (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () (list shell))))
            (should (member dir (agent-shell-studio-shell-workspace-ids shell)))
            (should-not (seq-some (lambda (row) (memq shell (plist-get row :agent-buffers)))
                                  (agent-shell-studio-capture-workspaces)))))
      (wmt--kill-shell-buffers (list shell)))))

(ert-deftest agent-shell-studio-model/custom-downloads-launch-and-membership ()
  (let ((agent-shell-studio-downloads-directory (make-temp-file "studio-downloads-" t))
        dir)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--new-shell)
                   (lambda (&rest args) (setq dir (plist-get args :location)))))
          (agent-shell-studio-new-downloads-shell)
          (should (equal (file-name-as-directory dir)
                         (file-name-as-directory agent-shell-studio-downloads-directory)))
          (should (agent-shell-studio--downloads-directory-p dir)))
      (delete-directory agent-shell-studio-downloads-directory t))))

(ert-deftest agent-shell-studio-model/restore-shared-buffer-without-provider ()
  (let ((buf (wmt--make-shell-buffer " *studio restored shared*" "/tmp/a/"))
        (agent-shell-studio-shell-workspaces-functions nil)
        (agent-shell-studio--restored-buffers (make-hash-table :test #'eq))
        (agent-shell-studio--restore-records (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (agent-shell-studio-restore-shell "/tmp/a/" buf 0)
          (agent-shell-studio-restore-shell "/tmp/b/" buf 1)
          (should (equal (agent-shell-studio-shell-workspace-ids buf)
                         '("/tmp/a/" "/tmp/b/")))
          (should (equal (buffer-local-value 'default-directory buf) "/tmp/a/")))
      (wmt--kill-shell-buffers (list buf)))))

(ert-deftest agent-shell-studio-model/restore-orders-shared-agents-per-card ()
  (let ((a (generate-new-buffer " *studio A*"))
        (b (generate-new-buffer " *studio B*"))
        (agent-shell-studio--shell-order (make-hash-table :test #'eq))
        (agent-shell-studio--restored-buffers (make-hash-table :test #'eq))
        (agent-shell-studio--restored-shell-ranks (make-hash-table :test #'equal)))
    (unwind-protect
        (cl-flet ((ordered (id)
                    (let ((agent-shell-studio--workspace-context id))
                      (mapcar (lambda (row) (aref row 0))
                              (agent-shell-studio--sort-shell-fields
                               (list (agent-shell-studio--make-shell-row :buffer a :name ""
                                      :status "Ready") (agent-shell-studio--make-shell-row :buffer b
                                                            :name "" :status "Ready")))))))
          (agent-shell-studio-restore-shell "/one/" a 0)
          (agent-shell-studio-restore-shell "/one/" b 1)
          (agent-shell-studio-restore-shell "/two/" b 0)
          (agent-shell-studio-restore-shell "/two/" a 1)
          (should (equal (ordered "/one/") (list a b)))
          (should (equal (ordered "/two/") (list b a)))
          (with-current-buffer a (agent-shell-studio--record-prompt))
          (should (equal (ordered "/two/") (list a b))))
      (kill-buffer a)
      (kill-buffer b))))

(ert-deftest agent-shell-studio-display/no-svg-never-requests-an-image ()
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
            ((symbol-function 'image-type-available-p) (lambda (_) nil))
            ((symbol-function 'create-image)
             (lambda (&rest _) (ert-fail "No SVG decoder is available"))))
    (should-not (agent-shell-studio--folder-icon))
    (should-not (agent-shell-studio-git--git-icon))))

(ert-deftest agent-shell-studio-model/restart-preserves-offline-memberships ()
  (let* ((buffer (generate-new-buffer " *studio shared restart*"))
         (name (buffer-name buffer))
         (memberships '("/one/" "/two/"))
         agent-shell-mode-hook)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (setq major-mode 'agent-shell-mode
                  agent-shell-studio--restored-memberships memberships))
          (cl-letf (((symbol-function 'agent-shell-studio-compat--current-shell)
                     (lambda () buffer)))
            (agent-shell-studio-agent--preserve-label-on-restart
             (lambda ()
               (kill-buffer buffer)
               (with-current-buffer (get-buffer-create name)
                 (setq major-mode 'agent-shell-mode)
                 (run-hooks 'agent-shell-mode-hook)))))
          (should (equal (buffer-local-value 'agent-shell-studio--restored-memberships
                                            (get-buffer name))
                         memberships)))
      (when-let* ((replacement (get-buffer name))) (kill-buffer replacement)))))

(wmt--deftest-with-tracking agent-shell-studio-model/restart-keeps-every-card
  "Upstream restart replaces the shared tab in both cards, not only the active one."
  (let* ((old (generate-new-buffer " *studio two-card restart*"))
         (name (buffer-name old))
         agent-shell-mode-hook
         (agent-shell-studio--shell-order (make-hash-table :test #'eq))
         (agent-shell-studio--last-shell (make-hash-table :test #'equal))
         (agent-shell-studio--restored-shell-ranks (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (puthash old -3 agent-shell-studio--shell-order)
          (cl-loop for id in '("/one/" "/two/") for rank in '(1 4)
                   for ranks = (make-hash-table :test #'eq)
                   do (puthash id old agent-shell-studio--last-shell)
                   (puthash old rank ranks) (puthash id ranks agent-shell-studio--restored-shell-ranks))
          (with-current-buffer old (setq major-mode 'agent-shell-mode))
          (with-current-buffer old
            (agent-shell-studio-agent--preserve-label-on-restart
             (lambda ()
               (kill-buffer old)
               (with-current-buffer (get-buffer-create name)
                 (setq major-mode 'agent-shell-mode)
                 (run-hooks 'agent-shell-mode-hook)))))
          (let ((new (get-buffer name)))
            (should (= -3 (gethash new agent-shell-studio--shell-order)))
            (should-not (gethash old agent-shell-studio--shell-order))
            (cl-loop for id in '("/one/" "/two/") for rank in '(1 4)
                     for ranks = (gethash id agent-shell-studio--restored-shell-ranks)
                     do (should (eq new (gethash id agent-shell-studio--last-shell)))
                     (should (= rank (gethash new ranks))) (should-not (gethash old ranks)))))
      (when-let* ((buffer (get-buffer name))) (kill-buffer buffer)))))

(provide 'agent-shell-studio-lifecycle-tests)
;;; agent-shell-studio-lifecycle-tests.el ends here
