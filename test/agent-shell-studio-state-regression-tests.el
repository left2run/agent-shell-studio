;;; agent-shell-studio-state-regression-tests.el --- Slot regression tests -*- lexical-binding: t; -*-

(require 'agent-shell-studio-test-helper)

(ert-deftest agent-shell-studio-state-validate/optional-hidden-roles ()
  "A slot may omit hidden roles or specify distinct, valid roles."
  (dolist (hidden '(nil (:editor) (:agent-shell :editor :magit :terminal)))
    (let ((state (wmt--workspace-state
                  (list (wmt--workspace-record "A" "/tmp/"
                                               :hidden hidden)))))
      (should (eq (agent-shell-studio-state-validate state) state))))
  (let ((visible (wmt--workspace-state
                 (list (wmt--workspace-record "A" "/tmp/")))))
    (should (eq (agent-shell-studio-state-validate visible) visible)))
  (dolist (hidden '(:editor (:unknown) (:editor :editor)
                   (:editor . :magit) [ :editor ] ("editor")))
    (should-error
     (agent-shell-studio-state-validate
      (wmt--workspace-state
       (list (wmt--workspace-record "A" "/tmp/" :hidden hidden)))))))

(ert-deftest agent-shell-studio-state-capture/hidden-roles-round-trip ()
  "Save visibility by workspace ID and restore fully visible panes."
  (let* ((magit (generate-new-buffer " *wmt-hidden-save-magit*"))
         (directory (agent-shell-studio-state--canonical-directory "~/Downloads"))
         (raw-id (abbreviate-file-name directory))
         (virtual-id agent-shell-studio--downloads-workspace-id)
         (agent-shell-studio-state--hidden-roles (make-hash-table :test #'equal))
         (agent-shell-studio-state-layout agent-shell-studio-state-layout)
         (agent-shell-studio-state--last-slot nil)
         (agent-shell-studio-state--layout-preset-index 0)
         (agent-shell-studio-state-restore-applies-layout nil)
         (agent-shell-studio-state-restore-workspaces-begin-function nil)
         (agent-shell-studio-state-capture-workspaces-function
          (lambda ()
            (mapcar (lambda (id)
                      (list :id id :directory directory :layout :default
                            :agent-buffers nil :magit-buffers (list magit) :terminal-directories nil))
                    (list raw-id virtual-id))))
         saved)
    (unwind-protect
        (progn
          (agent-shell-studio-state-set-role-hidden raw-id :magit t)
          (agent-shell-studio-state-set-role-hidden virtual-id :editor t)
          (setq saved (agent-shell-studio-state-capture))
          (let ((records (plist-get saved :workspaces)))
            (should (equal (plist-get (car records) :hidden) '(:magit)))
            (should (equal (plist-get (cadr records) :hidden) '(:editor))))
          (clrhash agent-shell-studio-state--hidden-roles)
          (cl-letf (((symbol-function 'agent-shell-studio-state--read)
                     (lambda (_slot) saved))
                    ((symbol-function 'agent-shell-studio-state--restore-tasks)
                     #'ignore)
                    ((symbol-function 'agent-shell-studio--ensure-enabled) #'ignore)
                    ((symbol-function 'agent-shell-studio-refresh) #'ignore))
            (agent-shell-studio-state-restore "visibility")
            (should (equal (agent-shell-studio-state-hidden-roles raw-id) '(:magit)))
            (should (equal (agent-shell-studio-state-hidden-roles virtual-id) '(:editor)))
            ;; A slot saved with all panes visible clears any hidden roles,
            ;; even when the workspace had a different runtime preference.
            (setq saved (wmt--workspace-state
                         (list (wmt--workspace-record raw-id directory)
                               (wmt--workspace-record virtual-id directory))))
            (agent-shell-studio-state-restore "visible")
            (should-not (agent-shell-studio-state-hidden-roles raw-id))
            (should-not (agent-shell-studio-state-hidden-roles virtual-id)))
          (dolist (record (plist-get (agent-shell-studio-state-capture) :workspaces))
            (should-not (plist-member record :hidden))))
      (kill-buffer magit))))

(ert-deftest agent-shell-studio-state-validate/workspace-schema ()
  "Accept the current schema and reject ambiguous or unsupported data."
  (let* ((dir-a (file-name-as-directory
                 (expand-file-name "wmt-a" temporary-file-directory)))
         (dir-b (file-name-as-directory
                 (expand-file-name "wmt-b" temporary-file-directory)))
         (a (wmt--workspace-record "~/a/" dir-a))
         (b (wmt--workspace-record "~/b/" dir-b :layout "Rows")))
    (let ((state (wmt--workspace-state (list a b))))
      (should (eq (agent-shell-studio-state-validate state) state)))
    (dolist
        (invalid
         (list
          ;; Unsupported schema and unrecognised fields must fail validation.
          (append (wmt--workspace-state (list a)) (list :unsupported t))
          '(:version 3 :layout :agent-shell :sessions nil)
          (plist-put (copy-tree (wmt--workspace-state (list a)))
                     :version 2)
          ;; Workspace IDs are exact persisted identities and must be unique.
          (wmt--workspace-state (list a (copy-tree a)))
          ;; Directories are canonicalised before entering the state.
          (wmt--workspace-state
           (list (wmt--workspace-record "~/a/" dir-a
                                        :directory (directory-file-name dir-a))))
          ;; Empty and temporary workspaces are never persisted.
          (wmt--workspace-state
           (list (wmt--workspace-record "~/empty/" dir-a
                                        :magit-directories nil)))
          (wmt--workspace-state
           (list (wmt--workspace-record
                  agent-shell-studio--temporary-workspace-id dir-a)))
          ;; A directory-scoped Ghostel has one deterministic owner.
          (wmt--workspace-state
           (list (wmt--workspace-record "raw:a" dir-a :terminal-directories (list dir-a))
                 (wmt--workspace-record "virtual:a" dir-a :terminal-directories (list dir-a))))
          (wmt--workspace-state (list a) '(diagonal :agent-shell :editor))))
      (should-error (agent-shell-studio-state-validate invalid)))))

(ert-deftest agent-shell-studio-state-restore/rejects-before-mutation ()
  "Unsupported slots fail before changing state or opening buffers."
  (let ((agent-shell-studio-state-layout '(left-right :agent-shell :editor))
        (agent-shell-studio-state--last-slot "before")
        (calls nil))
    (cl-letf (((symbol-function 'agent-shell-studio-state--read)
               (lambda (_slot)
                 '(:schema manager-state/workspaces :version 1 :default-layout :editor :workspaces nil)))
              ((symbol-function 'agent-shell-studio-state--restore-magit-for-dir)
               (lambda (&rest _) (push 'magit calls)))
              ((symbol-function 'agent-shell-studio-state--restore-terminal-for-dir)
               (lambda (&rest _) (push 'ghostel calls)))
              ((symbol-function 'agent-shell-studio-state--restore-agent-shell-for-dir)
               (lambda (&rest _) (push 'agent-shell calls)))
              ((symbol-function 'agent-shell-studio-state--apply-context)
               (lambda (&rest _) (push 'layout calls))))
      (should-error (agent-shell-studio-state-restore "invalid"))
      (should (equal agent-shell-studio-state-layout
                     '(left-right :agent-shell :editor)))
      (should (equal agent-shell-studio-state--last-slot "before"))
      (should-not calls))))

(ert-deftest agent-shell-studio-state-restore/agent-session-and-fallback-stay-unfocused ()
  "Resume and fresh fallback must not reopen a pane after layout restoration."
  (dolist (fail-resume '(nil t))
    (let ((buffer (generate-new-buffer " *wmt-background-restored-agent*"))
          (config '(:identifier codex))
          calls)
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-studio-state--existing-agent-shell)
                     (lambda (_dir _sid _config-id) nil))
                    ((symbol-function 'agent-shell-studio-state--config-for-id)
                     (lambda (id)
                       (should (eq id 'codex))
                       config))
                    ((symbol-function 'agent-shell--start)
                     (lambda (&rest args)
                       (should (equal default-directory "/tmp/"))
                       (should (eq (plist-get args :config) config))
                       (should (eq (plist-get args :no-focus) t))
                       (should (eq (plist-get args :new-session) t))
                       (should (eq (plist-get args :session-strategy) 'new))
                       (push args calls)
                       (when (and fail-resume (= (length calls) 1))
                         (error "Simulated resume failure"))
                       buffer)))
            (should (eq (agent-shell-studio-state--restore-agent-shell-for-dir
                         "/tmp/" '(:config-id codex :session-id "saved-session"
                                   :label "Saved agent"))
                        buffer))
            (setq calls (nreverse calls))
            (should (equal (plist-get (car calls) :session-id) "saved-session"))
            (should (= (length calls) (if fail-resume 2 1)))
            (when fail-resume
              (should-not (plist-member (cadr calls) :session-id)))
            (should (equal (buffer-local-value 'agent-shell-studio-agent--label buffer)
                           "Saved agent")))
        (kill-buffer buffer)))))

(ert-deftest agent-shell-studio-state--existing-agent-shell/established-and-pending-sessions ()
  "Match pending resumes by directory and ID without overriding an active ID."
  (dolist (case '(("saved" nil "saved" "/tmp/wmt-existing" t)
                  (nil "saved" "saved" "/tmp/wmt-existing" nil)
                  ("saved" "old" "saved" "/tmp/wmt-existing" t)
                  ("other" "saved" "saved" "/tmp/wmt-existing" nil)
                  (nil "other" "saved" "/tmp/wmt-existing" nil)
                  (nil "saved" "saved" "/tmp/wmt-elsewhere" nil)
                  ("saved" nil "saved" "/tmp/wmt-elsewhere" nil)
                  (nil nil "saved" "/tmp/wmt-existing" nil)
                  (nil "saved" nil "/tmp/wmt-existing" nil)
                  (nil "saved" "saved" "/tmp/wmt-existing" t "initialize")
                  (nil "saved" "saved" "/tmp/wmt-existing" t "authenticate")
                  (nil "saved" "saved" "/tmp/wmt-existing" t "session/load")
                  (nil "saved" "saved" "/tmp/wmt-existing" t "session/resume")
                  (nil "saved" "saved" "/tmp/wmt-existing" nil "session/load" "different")
                  (nil "saved" "saved" "/tmp/wmt-existing" nil "session/prompt")
                  (nil "saved" "saved" "/tmp/wmt-existing" nil "session/new")
                  (nil "saved" "saved" "/tmp/wmt-existing" nil "session/list")
                  ("saved" "old" "saved" "/tmp/wmt-existing" t "session/list")))
    (pcase-let ((`(,actual ,pending ,requested ,directory ,matches . ,rest) case))
      (let ((buffer (wmt--make-restoring-shell directory pending)))
        (unwind-protect
            (progn
              (with-current-buffer buffer
                (setf (map-elt agent-shell--state :session) (list (cons :id actual))
                      (map-elt agent-shell--state :active-requests)
                      (when rest
                        (list (list (cons :method (car rest))
                                    (list :params (cons 'sessionId (or (cadr rest) pending))))))))
              (cl-letf (((symbol-function 'agent-shell-buffers)
                         (lambda () (list buffer))))
                (should (eq (agent-shell-studio-state--existing-agent-shell
                             "/tmp/wmt-existing/" requested)
                            (and matches buffer)))))
          (kill-buffer buffer))))))

(ert-deftest agent-shell-studio-state--serialize-agent-shell/pending-and-fallback-sessions ()
  "Saving during resume retains its ID, but not a stale token during fallback."
  (dolist (case '((nil "saved" nil "saved")
                  (nil "saved" "session/load" "saved")
                  (nil "saved" "session/new" nil)
                  (nil "saved" "session/list" nil)
                  ("actual" "stale" "session/new" "actual")
                  ("actual" "stale" "session/list" "actual")
                  (nil nil nil nil)))
    (pcase-let ((`(,actual ,pending ,method ,expected) case))
      (let ((buffer (wmt--set-shell-session
                     (wmt--make-shell-buffer " *wmt-save-pending*" "/tmp/")
                     'codex actual "Preserved title")))
        (unwind-protect
            (progn
              (with-current-buffer buffer
                (setf (map-elt agent-shell--state :resume-session-id) pending
                      (map-elt agent-shell--state :active-requests)
                      (when method (list (list (cons :method method))))))
              (should (equal (agent-shell-studio-state--serialize-agent-shell buffer)
                             (list :config-id 'codex :session-id expected
                                   :label "Preserved title"))))
          (kill-buffer buffer))))))

(ert-deftest agent-shell-studio-state-restore/reuses-pending-resume-and-updates-label ()
  "A second restore reuses a still-resuming shell and reapplies the saved title."
  (let ((config '((:identifier . codex)))
        (starts 0)
        (lookups 0)
        buffers)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () buffers))
                  ((symbol-function 'agent-shell-studio-state--config-for-id)
                   (lambda (id)
                     (should (eq id 'codex))
                     (setq lookups (1+ lookups))
                     config))
                  ((symbol-function 'agent-shell--start)
                   (lambda (&rest args)
                     (setq starts (1+ starts))
                     (should (equal (plist-get args :session-id) "saved-session"))
                     (let ((buffer (wmt--make-restoring-shell
                                    default-directory (plist-get args :session-id))))
                       (with-current-buffer buffer
                         (setf (map-elt agent-shell--state :active-requests)
                               '(((:method . "initialize")))))
                       (push buffer buffers)
                       buffer))))
          (let ((first (agent-shell-studio-state--restore-agent-shell-for-dir
                        "/tmp/" '(:config-id codex :session-id "saved-session"
                                  :label "Original title"))))
            (should (equal (buffer-local-value 'agent-shell-studio-agent--label first)
                           "Original title"))
            (should (eq (agent-shell-studio-state--restore-agent-shell-for-dir
                         "/tmp/" '(:config-id codex :session-id "saved-session"
                                   :label "Updated title"))
                        first))
            (should (equal (buffer-local-value 'agent-shell-studio-agent--label first)
                           "Updated title"))
            (should (= starts 1))
            (should (= lookups 1))
            (should (= (length buffers) 1))))
      (wmt--kill-shell-buffers buffers))))

(ert-deftest agent-shell-studio-state-restore/no-layout-still-restores-state ()
  "Disabling geometry still restores the default and tab metadata."
  (let* ((dir (file-name-as-directory
               (expand-file-name "wmt-restore-no-layout"
                                 temporary-file-directory)))
         (default '(top-bottom :agent-shell :editor))
         (record (wmt--workspace-record "C" dir :layout "Rows"))
         (state (wmt--workspace-state (list record) default))
         (agent-shell-studio--layout-overrides
          (make-hash-table :test #'equal))
         (agent-shell-studio--project-order
          (make-hash-table :test #'equal))
         (agent-shell-studio--shell-order (make-hash-table :test #'eq))
         (agent-shell-studio--restore-shell-bases
          (make-hash-table :test #'equal))
         (agent-shell-studio--project-order-next 0)
         (agent-shell-studio--shell-order-next 0)
         (agent-shell-studio-state-layout '(left-right :agent-shell :editor))
         (agent-shell-studio-state-restore-applies-layout nil)
         (agent-shell-studio-state-restore-workspaces-begin-function
          #'agent-shell-studio-restore-workspaces-begin)
         (agent-shell-studio-state-restore-selection-function
          (lambda (_records) (error "selection must not run")))
         restored
         applied)
    (cl-letf (((symbol-function 'agent-shell-studio-state--read)
               (lambda (_slot) state))
              ((symbol-function 'agent-shell-studio-state--restore-tasks)
               (lambda (workspaces) (setq restored workspaces) nil))
              ((symbol-function 'agent-shell-studio-state--apply-context)
               (lambda (&rest args) (push args applied)))
              ((symbol-function 'agent-shell-studio--live-entries)
               (lambda () nil))
              ((symbol-function 'agent-shell-studio--ordered-live-shells)
               (lambda () nil))
              ((symbol-function 'agent-shell-studio--ensure-enabled) #'ignore)
              ((symbol-function 'agent-shell-studio-refresh) #'ignore))
      (agent-shell-studio-state-restore "no-layout")
      (should (equal agent-shell-studio-state-layout default))
      (should (equal restored (agent-shell-studio-state--restore-records state)))
      (should (equal (gethash "C" agent-shell-studio--layout-overrides)
                     "Rows"))
      (should-not applied))))

(ert-deftest agent-shell-studio-state-restore/sequential-until-fully-initialized ()
  "Never overlap startups, even with a session ID, early prompt or replay event."
  (wmt--with-paced-restore
      (list (wmt--workspace-record
             "A" "/tmp/a/" :terminal-directories '("/tmp/a/")
             :agent-shells '((:config-id codex :session-id "a1")
                             (:config-id codex :session-id "a2")))
            (wmt--workspace-record
             "B" "/tmp/b/"
             :agent-shells '((:config-id codex :session-id "b1"))))
    (agent-shell-studio-state-restore "paced")
    (should-not wmt-calls)
    (let ((job agent-shell-studio-state--restore-job))
      (should (= (plist-get job :total) 6))
      (dotimes (_ 3) (agent-shell-studio-state--restore-step job))
      (should (equal (reverse wmt-calls)
                     '((:magit "/tmp/a/") (:terminal "/tmp/a/")
                       (:agent-shell "a1"))))
      (let ((first (car wmt-buffers)))
        (with-current-buffer first
          (setf (map-elt agent-shell--state :session) '((:id . "a1"))))
        (dolist (event '(init-session prompt-ready session-restored))
          (wmt--restore-event first (list (cons :event event)))
          (agent-shell-studio-state--restore-step job)
          (should (= (length wmt-calls) 3))
          (should-not wmt-layouts))
        (wmt--restore-event first '((:event . init-finished)))
        ;; Completing a wait also yields before launching the next shell.
        (agent-shell-studio-state--restore-step job)
        (should (= (length wmt-calls) 3))
        (should (buffer-local-value 'agent-shell--state first))
        (should-not (with-current-buffer first
                      (map-elt agent-shell--state :event-subscriptions))))
      (agent-shell-studio-state--restore-step job)
      (should (equal (car wmt-calls) '(:agent-shell "a2")))
      (agent-shell-studio-state--restore-step job)
      (should (= (length wmt-calls) 4))
      (wmt--restore-event (car wmt-buffers) '((:event . init-finished)))
      (agent-shell-studio-state--restore-step job)
      (agent-shell-studio-state--restore-step job)
      (should (equal (car wmt-calls) '(:magit "/tmp/b/")))
      (agent-shell-studio-state--restore-step job)
      (should (equal (car wmt-calls) '(:agent-shell "b1")))
      (should-not wmt-layouts)
      (wmt--restore-event (car wmt-buffers) '((:event . init-finished)))
      (agent-shell-studio-state--restore-step job)
      (should-not agent-shell-studio-state--restore-job)
      (should (= (plist-get job :completed) 6))
      (should (= (length wmt-layouts) 1))
      (should (equal (mapcar (lambda (entry) (list (car entry) (nth 2 entry)))
                            (reverse wmt-placed))
                     '(("A" 0) ("A" 1) ("B" 0)))))))

(ert-deftest agent-shell-studio-state-restore/skips-failure-timeout-or-killed-buffer ()
  "Skip a failed or stalled shell, then wait for and finish the next session."
  (dolist (failure '(error timeout killed cancelled clean-up))
    (wmt--with-paced-restore
        (list (wmt--workspace-record
               "A" "/tmp/" :magit-directories nil
               :agent-shells '((:config-id codex :session-id "one")
                               (:config-id codex :session-id "two"))))
      (agent-shell-studio-state-restore "failure")
      (let ((job agent-shell-studio-state--restore-job))
        (agent-shell-studio-state--restore-step job)
        (let ((buffer (car wmt-buffers)))
          (pcase failure
            ('error
             (wmt--restore-event
              buffer '((:event . error) (:data . ((:message . "Startup failed"))))))
            ('timeout
             (setf (plist-get job :started)
                   (- (float-time) agent-shell-studio-state-restore-session-timeout 1)))
            ('killed (kill-buffer buffer))
            ('cancelled
             (wmt--restore-event buffer '((:event . session-selection-cancelled))))
            ('clean-up
             (wmt--restore-event buffer '((:event . clean-up)))))
          (agent-shell-studio-state--restore-step job)
          (should (eq agent-shell-studio-state--restore-job job))
          (should-not (plist-get job :current))
          (should (= (plist-get job :completed) 1))
          (should (= (length (plist-get job :failures)) 1))
          (let ((record (car (plist-get job :failures))))
            (should (equal (plist-get (plist-get (plist-get record :task) :entry) :session-id)
                           "one"))
            (should (stringp (plist-get record :reason))))
          (should (= (length wmt-calls) 1))
          (should-not wmt-layouts)
          (unless (eq failure 'killed)
            (should (buffer-live-p buffer))
            (should-not (with-current-buffer buffer
                          (map-elt agent-shell--state :event-subscriptions))))
          (agent-shell-studio-state--restore-step job)
          (should (equal (reverse wmt-calls)
                         '((:agent-shell "one") (:agent-shell "two"))))
          ;; A late event from the skipped shell cannot fail the next one.
          (unless (eq failure 'killed)
            (agent-shell-studio-state--restore-event
             job buffer '((:event . error) (:data . ((:message . "Late failure")))))
            (wmt--restore-event buffer '((:event . init-finished))))
          (agent-shell-studio-state--restore-step job)
          (should (eq agent-shell-studio-state--restore-job job))
          (should-not (plist-get job :error))
          (should (= (plist-get job :completed) 1))
          (wmt--restore-event (car wmt-buffers) '((:event . init-finished)))
          (agent-shell-studio-state--restore-step job)
          (should-not agent-shell-studio-state--restore-job)
          (should (= (plist-get job :completed) 2))
          (should (= (length (plist-get job :failures)) 1))
          (should (= (length wmt-layouts) 1)))))))

(ert-deftest agent-shell-studio-state-restore/cancel-and-reject-overlapping-restores ()
  "Cancellation removes only its listener and stale jobs cannot run again."
  (wmt--with-paced-restore
      (list (wmt--workspace-record
             "A" "/tmp/" :magit-directories nil
             :agent-shells '((:config-id codex :session-id "one")
                             (:config-id codex :session-id "two"))))
    (agent-shell-studio-state-restore "first")
    (let ((job agent-shell-studio-state--restore-job))
      (should-error (agent-shell-studio-state-restore "second") :type 'user-error)
      (should (eq agent-shell-studio-state--restore-job job))
      (should (equal agent-shell-studio-state--last-slot "first"))
      (agent-shell-studio-state--restore-step job)
      (let* ((buffer (car wmt-buffers))
             (other (agent-shell-subscribe-to
                     :shell-buffer buffer :event 'init-finished :on-event #'ignore)))
        (agent-shell-studio-state-restore-cancel)
        (should-not agent-shell-studio-state--restore-job)
        (should (buffer-live-p buffer))
        (should (equal (with-current-buffer buffer
                         (mapcar (lambda (sub) (map-elt sub :token))
                                 (map-elt agent-shell--state :event-subscriptions)))
                       (list other)))
        (agent-shell-studio-state-restore "second")
        (let ((replacement agent-shell-studio-state--restore-job))
          (agent-shell-studio-state--restore-step job)
          (should (eq agent-shell-studio-state--restore-job replacement))
          (should (= (length wmt-calls) 1)))))))

(ert-deftest agent-shell-studio-state-restore/reuses-and-waits-for-existing-shell ()
  "A pending existing session is waited on and placed without duplicate startup."
  (wmt--with-paced-restore
      (list (wmt--workspace-record
             "A" "/tmp/" :magit-directories nil
             :agent-shells '((:config-id codex :session-id "one" :label "Saved title")
                             (:config-id codex :session-id "two"))))
    (let ((existing (wmt--make-restoring-shell "/tmp/" "one")))
      (with-current-buffer existing
        (setf (map-elt agent-shell--state :active-requests)
              '(((:method . "session/load") (:params (sessionId . "one"))))))
      (push existing wmt-buffers)
      (agent-shell-studio-state-restore "existing")
      (let ((job agent-shell-studio-state--restore-job))
        (agent-shell-studio-state--restore-step job)
        (should-not wmt-calls)
        (should (eq (plist-get job :buffer) existing))
        (should (equal (buffer-local-value 'agent-shell-studio-agent--label existing)
                       "Saved title"))
        (agent-shell-studio-state--restore-step job)
        (should-not wmt-calls)
        (wmt--restore-event existing '((:event . init-finished)))
        (agent-shell-studio-state--restore-step job)
        (agent-shell-studio-state--restore-step job)
        (should (equal wmt-calls '((:agent-shell "two"))))))))

(ert-deftest agent-shell-studio-state-restore/component-constructor-errors-continue-queue ()
  "A failed Magit or terminal constructor cannot prevent restoring agents."
  (dolist (constructor '(agent-shell-studio-state--restore-magit-for-dir
                         agent-shell-studio-state--restore-terminal-for-dir))
    (wmt--with-paced-restore
        (list (wmt--workspace-record
               "A" "/tmp/" :terminal-directories '("/tmp/")
               :agent-shells '((:config-id codex :session-id "one"))))
      (cl-letf (((symbol-function constructor)
                 (lambda (_dir) (error "Component failed"))))
        (agent-shell-studio-state-restore "constructor-error")
        (let ((job agent-shell-studio-state--restore-job))
          (dotimes (_ 3) (agent-shell-studio-state--restore-step job))
          (should (eq agent-shell-studio-state--restore-job job))
          (should (= (length (plist-get job :failures)) 1))
          (should (equal (car wmt-calls) '(:agent-shell "one")))
          (wmt--restore-event (car wmt-buffers) '((:event . init-finished)))
          (agent-shell-studio-state--restore-step job)
          (should-not agent-shell-studio-state--restore-job)
          (should (= (plist-get job :completed) 3))
          (should (= (length wmt-layouts) 1)))))))

(ert-deftest agent-shell-studio-state-restore/waits-for-fresh-fallback-or-skips-on-timeout ()
  "A fresh fallback keeps sequential startup and the per-session deadline."
  (dolist (timeout '(nil t))
    (wmt--with-paced-restore
        (list (wmt--workspace-record
               "A" "/tmp/" :magit-directories nil
               :agent-shells '((:config-id codex :session-id "one" :label "Saved agent")
                               (:config-id codex :session-id "two"))))
      (let ((start (symbol-function 'agent-shell--start)) attempts)
        (cl-letf (((symbol-function 'agent-shell--start)
                   (lambda (&rest args)
                     (push (plist-get args :session-id) attempts)
                     (if (equal (plist-get args :session-id) "one")
                         (error "Resume failed")
                       (apply start args)))))
          (agent-shell-studio-state-restore "fallback")
          (let ((job agent-shell-studio-state--restore-job))
            (agent-shell-studio-state--restore-step job)
            (should (equal attempts '(nil "one")))
            (should (= (plist-get job :completed) 0))
            (should-not (plist-get job :failures))
            (should (equal (buffer-local-value 'agent-shell-studio-agent--label (car wmt-buffers))
                           "Saved agent"))
            (agent-shell-studio-state--restore-step job)
            (should (equal attempts '(nil "one")))
            (if timeout
                (setf (plist-get job :started)
                      (- (float-time) agent-shell-studio-state-restore-session-timeout 1))
              (wmt--restore-event (car wmt-buffers) '((:event . init-finished))))
            (agent-shell-studio-state--restore-step job)
            (should (eq agent-shell-studio-state--restore-job job))
            (should (= (plist-get job :completed) 1))
            (should (= (length (plist-get job :failures)) (if timeout 1 0)))
            (should-not (with-current-buffer (car wmt-buffers)
                          (map-elt agent-shell--state :event-subscriptions)))
            (agent-shell-studio-state--restore-step job)
            (should (equal attempts '("two" nil "one")))
            (wmt--restore-event (car wmt-buffers) '((:event . init-finished)))
            (agent-shell-studio-state--restore-step job)
            (should-not agent-shell-studio-state--restore-job)
            (should (= (plist-get job :completed) 2))
            (should (= (length wmt-layouts) 1))))))))

(ert-deftest agent-shell-studio-state-restore/agent-constructor-errors-continue-queue ()
  "A failed fresh fallback, missing config or missing buffer skips one session."
  (dolist (failure '(error config buffer))
    (wmt--with-paced-restore
        (list (wmt--workspace-record
               "A" "/tmp/" :magit-directories nil
               :agent-shells '((:config-id missing :session-id "one")
                               (:config-id codex :session-id "two"))))
      (let ((start (symbol-function 'agent-shell--start)) attempts)
        (cl-letf (((symbol-function 'agent-shell-studio-state--config-for-id)
                   (lambda (id)
                     (unless (and (eq failure 'config) (eq id 'missing))
                       '((:identifier . codex)))))
                  ((symbol-function 'agent-shell--start)
                   (lambda (&rest args)
                     (push (plist-get args :session-id) attempts)
                     (cond
                      ((equal (plist-get args :session-id) "one")
                       (if (eq failure 'error) (error "Resume failed") nil))
                      ((null (plist-get args :session-id))
                       (error "Fresh session failed"))
                      (t (apply start args))))))
          (agent-shell-studio-state-restore "agent-error")
          (let ((job agent-shell-studio-state--restore-job))
            (agent-shell-studio-state--restore-step job)
            (should (eq agent-shell-studio-state--restore-job job))
            (should (= (plist-get job :completed) 1))
            (should (= (length (plist-get job :failures)) 1))
            (should (equal attempts (pcase failure
                                      ('error '(nil "one"))
                                      ('buffer '("one")))))
            (agent-shell-studio-state--restore-step job)
            (should (equal (car attempts) "two"))
            (wmt--restore-event (car wmt-buffers) '((:event . init-finished)))
            (agent-shell-studio-state--restore-step job)
            (should-not agent-shell-studio-state--restore-job)
            (should (= (plist-get job :completed) 2))
            (should (= (length wmt-layouts) 1))))))))

(ert-deftest agent-shell-studio-state-restore/retry-idle-failed-handshake ()
  (wmt--with-paced-restore
      (list (wmt--workspace-record
             "A" "/tmp/" :magit-directories nil
             :agent-shells '((:config-id codex :session-id "saved"))))
    (agent-shell-studio-state-restore "retry")
    (let ((job agent-shell-studio-state--restore-job))
      (agent-shell-studio-state--restore-step job)
      (let ((failed (car wmt-buffers)))
        (wmt--restore-event failed '((:event . error) (:data (:message . "Handshake failed"))))
        (agent-shell-studio-state--restore-step job)
        (should (= 1 (length (plist-get job :failures))))
        (agent-shell-studio-state-restore "retry")
        (setq job agent-shell-studio-state--restore-job)
        (agent-shell-studio-state--restore-step job)
        (should (equal wmt-calls '((:agent-shell "saved") (:agent-shell "saved"))))
        (should-not (eq failed (car wmt-buffers)))
        (wmt--restore-event (car wmt-buffers) '((:event . init-finished)))
        (agent-shell-studio-state--restore-step job)
        (should-not (plist-get job :failures))
        (should (buffer-live-p failed))))))

(ert-deftest agent-shell-studio-state-restore/stopped-worker-protects-session-not-directory ()
  (let ((shell (wmt--make-restoring-shell "/source/" "saved"))
        (worker (make-pipe-process :name "studio-stopping-acp" :noquery t))
        (replacement (generate-new-buffer " *studio-after-stop*"))
        (entry '(:config-id codex :session-id "saved")) starts)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () (list shell)))
                  ((symbol-function 'agent-shell-studio-state--config-for-id) #'identity)
                  ((symbol-function 'agent-shell--start)
                   (lambda (&rest args) (push (plist-get args :config) starts) replacement)))
          (with-current-buffer shell
            (setf (map-elt agent-shell--state :client) (list (cons :process worker))
                  (map-elt agent-shell--state :session) '((:id . "saved"))
                  (map-elt agent-shell--state :init-finished) t)
            (agent-shell-studio-state--track-agent-initialization :event 'init-finished)
            (should (agent-shell-studio-state--agent-shell-ready-p shell))
            (setq-local agent-shell-studio-agent--stop-process worker))
          (should-not (agent-shell-studio-state--agent-shell-ready-p shell))
          (should-not (agent-shell-studio-state--existing-agent-shell "/source/" "saved" 'codex))
          ;; Upstream shutdown detaches the still-exiting worker from its state.
          (with-current-buffer shell (setf (map-elt agent-shell--state :client) nil))
          (should-error (agent-shell-studio-state--restore-agent-shell-for-dir "/other/" entry))
          (should-not starts)
          (should (eq replacement (agent-shell-studio-state--restore-agent-shell-for-dir
                                   "/other/" '(:config-id independent :session-id "saved"))))
          (delete-process worker)
          (should (eq replacement (agent-shell-studio-state--restore-agent-shell-for-dir "/source/" entry)))
          (should (equal starts '(codex independent))))
      (when (process-live-p worker) (delete-process worker))
      (mapc #'kill-buffer (list shell replacement)))))

(ert-deftest agent-shell-studio-state-restore/dead-display-is-not-a-usable-session ()
  (let ((shell (wmt--make-restoring-shell "/tmp/" "saved"))
        (worker (make-pipe-process :name "studio-surviving-acp" :noquery t)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () (list shell))))
          (with-current-buffer shell
            (setf (map-elt agent-shell--state :client) (list (cons :process worker))
                  (map-elt agent-shell--state :session) '((:id . "saved"))
                  (map-elt agent-shell--state :init-finished) t)
            (agent-shell-studio-state--track-agent-initialization :event 'init-finished)
            (delete-process (get-buffer-process shell)))
          (should (process-live-p worker))
          (should-not (agent-shell-studio-state--existing-agent-shell "/tmp/" "saved"))
          (should-not (agent-shell-studio-state--agent-shell-ready-p shell)))
      (delete-process worker)
      (kill-buffer shell))))

(ert-deftest agent-shell-studio-state-restore/reports-display-loss-while-waiting ()
  (wmt--with-paced-restore
      (list (wmt--workspace-record "A" "/tmp/" :magit-directories nil
                                   :agent-shells '((:config-id codex :session-id "one"))))
    (agent-shell-studio-state-restore "lost-display")
    (let ((job agent-shell-studio-state--restore-job)
          (worker (make-pipe-process :name "studio-acp-without-display" :noquery t)))
      (unwind-protect
          (progn
            (agent-shell-studio-state--restore-step job)
            (with-current-buffer (car wmt-buffers)
              (setf (map-elt agent-shell--state :client) (list (cons :process worker)))
              (delete-process (get-buffer-process (current-buffer))))
            (agent-shell-studio-state--restore-step job)
            (should-not agent-shell-studio-state--restore-job)
            (should (= 1 (length (plist-get job :failures))))
            (should-not wmt-placed)
            (should (process-live-p worker)))
        (delete-process worker)))))

(ert-deftest agent-shell-studio-state-restore/detached-writer-blocks-reuse-and-fresh-start ()
  (let* ((shell (wmt--make-restoring-shell "/tmp/" "saved"))
         (entry '(:config-id codex :session-id "saved"))
         (owned nil) starts)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-studio-compat--check-session-writer)
                   (lambda (config sid)
                     (when (and owned (eq config 'codex) (equal sid "saved"))
                       (user-error "A detached worker is still writing"))))
                  ((symbol-function 'agent-shell-buffers) (lambda () (list shell)))
                  ((symbol-function 'agent-shell-studio-state--config-for-id)
                   (lambda (config) (setq owned t) config))
                  ((symbol-function 'agent-shell--start)
                   (lambda (&rest _) (setq starts t) shell)))
          (with-current-buffer shell (setf (map-elt agent-shell--state :session) '((:id . "saved"))))
          (setq owned t)
          (should-error (agent-shell-studio-state--restore-agent-shell-for-dir "/tmp/" entry) :type 'user-error)
          (setq owned nil)
          (should (eq shell (agent-shell-studio-state--restore-agent-shell-for-dir "/tmp/" entry)))
          ;; Ownership changes while resolving the config for a different checkout.
          (should-error (agent-shell-studio-state--restore-agent-shell-for-dir "/different/" entry) :type 'user-error)
          (should-not starts))
      (kill-buffer shell))))

(ert-deftest agent-shell-studio-state-restore/shared-failed-favorite-yields-to-healthy-sibling ()
  (dolist (layout '(nil t))
    (let ((agents '((:config-id codex :session-id "bad" :directory "/tmp/failed/") (:config-id codex :session-id "good" :directory "/tmp/"))))
      (wmt--with-paced-restore
          (cons (wmt--workspace-record "/tmp/failed/" "/tmp/failed/" :magit-directories nil
                                       :agent-shells (list (car agents)))
                (mapcar (lambda (id) (wmt--workspace-record id "/tmp/" :magit-directories nil
                                                           :agent-shells agents :selected-agent-ordinal 0))
                        '("/tmp/" "virtual:downloads")))
        (let* ((agent-shell-studio-state-restore-applies-layout layout)
               (agent-shell-studio-state-restore-workspaces-begin-function #'agent-shell-studio-restore-workspaces-begin)
               (agent-shell-studio-state-restore-shell-function #'agent-shell-studio-restore-shell)
               (agent-shell-studio-state-restore-selection-function #'agent-shell-studio-restore-selection)
               (agent-shell-studio--last-shell (make-hash-table :test #'equal))
               (agent-shell-studio-buffer-name " *studio-favorite-sidebar*")
               context)
          (unwind-protect
              (cl-letf (((symbol-function 'agent-shell-studio--shell-fields)
                         (lambda (buf) (vector buf (buffer-name buf) (propertize "Ready" 'face 'success)
                                               "default" "model" "-" nil nil nil nil 0 nil nil)))
                        ((symbol-function 'agent-shell-studio-state--apply-context)
                         (lambda (selection) (setq context selection))))
                (agent-shell-studio-state-restore "favorite")
                (let ((job agent-shell-studio-state--restore-job))
                  (agent-shell-studio-state--restore-step job)
                  (let ((bad (car wmt-buffers)))
                    (should-not (buffer-local-value 'agent-shell-studio--restored-memberships bad))
                    (wmt--restore-event bad '((:event . error) (:data (:message . "Handshake failed"))))
                    (agent-shell-studio-state--restore-step job)
                    (agent-shell-studio-state--restore-step job)
                    (let ((good (car wmt-buffers)))
                      (with-current-buffer good
                        (setf (map-elt agent-shell--state :session) '((:id . "good"))))
                      (wmt--restore-event good '((:event . init-finished)))
                      (agent-shell-studio-state--restore-step job)
                      (should-not agent-shell-studio-state--restore-job)
                      (should (= 1 (length (plist-get job :failures))))
                      (should (equal wmt-calls '((:agent-shell "good") (:agent-shell "bad"))))
                      (should (equal (buffer-local-value 'agent-shell-studio--restored-memberships good)
                                     '("/tmp/" "virtual:downloads")))
                      (dolist (id '("/tmp/" "virtual:downloads"))
                        (should (eq good (gethash id agent-shell-studio--last-shell))))
                      (if layout (should (eq good (plist-get context :agent-buffer)))
                        (should-not context))
                      (should (buffer-live-p bad))))))
            (when-let* ((buffer (get-buffer agent-shell-studio-buffer-name))) (kill-buffer buffer))))))))

(ert-deftest agent-shell-studio-state-restore/all-failed-sessions-finish-with-summary ()
  "Even an entirely failed queue finishes, reporting each skipped session."
  (wmt--with-paced-restore
      (list (wmt--workspace-record
             "A" "/tmp/" :magit-directories nil
             :agent-shells '((:config-id codex :session-id "one" :label "First")
                             (:config-id codex :session-id "two" :label "Second"))))
    (let (messages)
      (cl-letf (((symbol-function 'agent-shell--start)
                 (lambda (&rest _) (error "Cannot resume")))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (push (apply #'format-message format-string args) messages))))
        (agent-shell-studio-state-restore "all-failed")
        (let ((job agent-shell-studio-state--restore-job))
          (dotimes (_ 2) (agent-shell-studio-state--restore-step job))
          (should-not agent-shell-studio-state--restore-job)
          (should (= (plist-get job :completed) 2))
          (should (= (length (plist-get job :failures)) 2))
          (should (string-match-p "2 skipped; see \\*Messages\\*" (car messages)))
          (dolist (label '("First" "Second"))
            (should (seq-some (lambda (text)
                                (and (string-match-p label text)
                                     (string-match-p "Cannot resume" text)))
                              messages))))))))

(ert-deftest agent-shell-studio-state-restore/quit-in-constructor-still-stops-queue ()
  "Explicit keyboard cancellation must never be treated as a skippable error."
  (wmt--with-paced-restore
      (list (wmt--workspace-record
             "A" "/tmp/" :magit-directories nil
             :agent-shells '((:config-id codex :session-id "one")
                             (:config-id codex :session-id "two"))))
    (cl-letf (((symbol-function 'agent-shell--start)
               (lambda (&rest _) (signal 'quit nil))))
      (agent-shell-studio-state-restore "quit")
      (let ((job agent-shell-studio-state--restore-job))
        (agent-shell-studio-state--restore-step job)
        (should-not agent-shell-studio-state--restore-job)
        (should-not (plist-get job :failures))
        (agent-shell-studio-state--restore-step job)
        (should-not wmt-calls)))))

(ert-deftest agent-shell-studio-state-restore/timers-yield-and-cancel-cleanly ()
  "Real timers let the caller return and keep later sessions queued."
  (let ((schedule (symbol-function 'agent-shell-studio-state--restore-schedule)))
    (wmt--with-paced-restore
        (list (wmt--workspace-record
               "A" "/tmp/" :magit-directories nil
               :agent-shells '((:config-id codex :session-id "one")
                               (:config-id codex :session-id "two"))))
      (let ((agent-shell-studio-state-restore-step-delay 0.01))
        (cl-letf (((symbol-function 'agent-shell-studio-state--restore-schedule) schedule))
          (agent-shell-studio-state-restore "timers")
          (should-not wmt-calls)
          (let ((deadline (+ (float-time) 2)))
            (while (and (null wmt-calls) (< (float-time) deadline))
              (accept-process-output nil 0.02)))
          (should (equal wmt-calls '((:agent-shell "one"))))
          (accept-process-output nil 0.05)
          (should (equal wmt-calls '((:agent-shell "one"))))
          (wmt--restore-event (car wmt-buffers) '((:event . init-finished)))
          (let ((deadline (+ (float-time) 2)))
            (while (and (< (length wmt-calls) 2) (< (float-time) deadline))
              (accept-process-output nil 0.02)))
          (should (equal (reverse wmt-calls)
                         '((:agent-shell "one") (:agent-shell "two"))))
          (let ((timer (plist-get agent-shell-studio-state--restore-job :timer)))
            (should (memq timer timer-list))
            (agent-shell-studio-state-restore-cancel)
            (should-not (memq timer timer-list))
            (accept-process-output nil 0.03)
            (should (= (length wmt-calls) 2))))))))

(ert-deftest agent-shell-studio-state-restore/timer-timeout-starts-next-session ()
  "A session emitting no events cannot block the timer-driven queue forever."
  (let ((schedule (symbol-function 'agent-shell-studio-state--restore-schedule))
        (subscribe (symbol-function 'agent-shell-studio-state--restore-subscribe))
        (timing (symbol-function 'agent-shell-studio-agent--ensure-turn-timing))
        first restore-token timing-token)
    (wmt--with-paced-restore
        (list (wmt--workspace-record
               "A" "/tmp/" :magit-directories nil
               :agent-shells '((:config-id codex :session-id "one")
                               (:config-id codex :session-id "two"))))
      (let ((agent-shell-studio-state-restore-step-delay 0.01)
            (agent-shell-studio-state-restore-session-timeout 0.05))
        (cl-letf (((symbol-function 'agent-shell-studio-state--restore-schedule) schedule)
                  ((symbol-function 'agent-shell-studio-state--restore-subscribe)
                   (lambda (job buffer task)
                     (funcall subscribe job buffer task)
                     (unless first
                       (setq first buffer restore-token (plist-get job :subscription))
                       (funcall timing buffer)
                       (setq timing-token
                             (buffer-local-value 'agent-shell-studio-agent--turn-timing-subscription buffer))))))
          (agent-shell-studio-state-restore "timeout")
          (let ((job agent-shell-studio-state--restore-job)
                (deadline (+ (float-time) 2)))
            (while (and (< (length wmt-calls) 2) (< (float-time) deadline))
              (accept-process-output nil 0.01))
            (should (equal (reverse wmt-calls)
                           '((:agent-shell "one") (:agent-shell "two"))))
            (should (= (length (plist-get job :failures)) 1))
            (should (eq first (car (last wmt-buffers))))
            (should (and restore-token timing-token (not (eql restore-token timing-token))))
            (let ((tokens (mapcar (lambda (sub) (map-elt sub :token))
                                  (map-elt (agent-shell-studio-compat--state first) :event-subscriptions))))
              (should-not (member restore-token tokens))
              (should (member timing-token tokens)))
            (wmt--restore-event (car wmt-buffers) '((:event . init-finished)))
            (while (and agent-shell-studio-state--restore-job (< (float-time) deadline))
              (accept-process-output nil 0.01))
            (should-not agent-shell-studio-state--restore-job)
            (should (= (plist-get job :completed) 2))
            (should (= (length (plist-get job :failures)) 1))
            (should (= (length wmt-layouts) 1))))))))

(ert-deftest agent-shell-studio-state-restore/ready-shell-and-missing-directory ()
  "Skip missing workspaces and reuse an initialised shell without a wait."
  (wmt--with-paced-restore
      (list (wmt--workspace-record
             "Missing" "/tmp/gone/"
             :agent-shells '((:config-id codex :session-id "missing")))
            (wmt--workspace-record
             "A" "/tmp/" :magit-directories nil
             :agent-shells '((:config-id codex :session-id "one"))))
    (let ((existing (wmt--make-restoring-shell "/tmp/" "one")))
      (push existing wmt-buffers)
      (with-current-buffer existing (setf (map-elt agent-shell--state :session) '((:id . "one"))))
      (wmt--restore-event existing '((:event . init-finished)))
      (cl-letf (((symbol-function 'agent-shell-studio-state--dir-live-p)
                 (lambda (dir) (equal dir "/tmp/"))))
        (agent-shell-studio-state-restore "ready")
        (let ((job agent-shell-studio-state--restore-job))
          (should (= (plist-get job :total) 3))
          (dotimes (_ 3) (agent-shell-studio-state--restore-step job))
          (should (= 2 (length (plist-get job :failures)))))
        (should-not agent-shell-studio-state--restore-job)
        (should (= (length wmt-layouts) 1))
        (should (= (length wmt-placed) 1))
        (should-not wmt-calls)
        (should-not (with-current-buffer existing
                      (map-elt agent-shell--state :event-subscriptions)))))))

(ert-deftest agent-shell-studio-state-restore/defers-while-minibuffer-is-active ()
  "Background restoration must not replace windows during a user prompt."
  (wmt--with-paced-restore
      (list (wmt--workspace-record "A" "/tmp/"))
    (agent-shell-studio-state-restore "prompt")
    (let ((job agent-shell-studio-state--restore-job))
      (cl-letf (((symbol-function 'active-minibuffer-window)
                 (lambda () (selected-window))))
        (agent-shell-studio-state--restore-step job)
        (should (eq agent-shell-studio-state--restore-job job))
        (should-not wmt-calls)
        (should-not wmt-layouts))
      (agent-shell-studio-state--restore-step job)
      (should-not agent-shell-studio-state--restore-job)
      (should (equal wmt-calls '((:magit "/tmp/")))))))

(ert-deftest agent-shell-studio-state-restore/cancel-during-constructor ()
  "Cancellation during a constructor must not register a stale listener."
  (wmt--with-paced-restore
      (list (wmt--workspace-record
             "A" "/tmp/" :magit-directories nil
             :agent-shells '((:config-id codex :session-id "one")
                             (:config-id codex :session-id "two"))))
    (let ((start (symbol-function 'agent-shell--start)))
      (cl-letf (((symbol-function 'agent-shell--start)
                 (lambda (&rest args)
                   (prog1 (apply start args)
                     (agent-shell-studio-state-restore-cancel)))))
        (agent-shell-studio-state-restore "cancel-in-constructor")
        (agent-shell-studio-state--restore-step agent-shell-studio-state--restore-job)
        (should-not agent-shell-studio-state--restore-job)
        (should (equal wmt-calls '((:agent-shell "one"))))
        (should (buffer-live-p (car wmt-buffers)))
        (should-not (with-current-buffer (car wmt-buffers)
                      (map-elt agent-shell--state :event-subscriptions)))))))

(ert-deftest agent-shell-studio-state-restore/relocation-excludes-read-and-prepare ()
  (wmt--with-paced-restore (list (wmt--workspace-record "A" "/tmp/"))
    (let ((moving t) read prepared)
      (cl-letf (((symbol-function 'agent-shell-studio-relocate--active-p) (lambda () moving))
                ((symbol-function 'agent-shell-studio-state--read)
                 (lambda (_) (setq read t) wmt-state))
                ((symbol-function 'agent-shell-studio-state--restore-prepare)
                 (lambda (&rest _) (setq prepared t))))
        (should-error (agent-shell-studio-state-restore "owned") :type 'user-error)
        (should-not read)
        (setq moving nil)
        ;; Even a relocation which acquired its claim while planning wins
        ;; before a restore can change preferences or open anything.
        (cl-letf (((symbol-function 'agent-shell-studio-state--read)
                   (lambda (_) (setq moving t) wmt-state)))
          (should-error (agent-shell-studio-state-restore "race") :type 'user-error))
        (should-not prepared)
        (should-not agent-shell-studio-state--restore-job)
        (should-not agent-shell-studio-state--last-slot)))))

(ert-deftest agent-shell-studio-state-restore/claims-before-yielding-slot-read ()
  (wmt--with-paced-restore (list (wmt--workspace-record "A" "/tmp/"))
    (let (during-read replacement)
      (cl-letf (((symbol-function 'agent-shell-studio-state--read)
                 (lambda (slot)
                   (when (equal slot "first")
                     (setq during-read agent-shell-studio-state--restore-job)
                     (agent-shell-studio-state-restore-cancel)
                     (agent-shell-studio-state-restore "second")
                     (setq replacement agent-shell-studio-state--restore-job))
                   wmt-state)))
        (agent-shell-studio-state-restore "first")
        (should during-read)
        (should (eq replacement agent-shell-studio-state--restore-job))
        (should (equal agent-shell-studio-state--last-slot "second"))
        (agent-shell-studio-state--restore-step replacement)
        (should-not agent-shell-studio-state--restore-job)
        (should (equal wmt-calls '((:magit "/tmp/"))))))))

(ert-deftest agent-shell-studio-state-restore/cancel-during-directory-check ()
  (dolist (role '(:magit :terminal :agent-shell))
    (wmt--with-paced-restore
        (list (wmt--workspace-record "A" "/tmp/" :terminal-directories '("/tmp/")
                                     :agent-shells '((:config-id codex :session-id "one"))))
      (agent-shell-studio-state-restore "yield")
      (let ((job agent-shell-studio-state--restore-job))
        (cl-letf (((symbol-function 'agent-shell-studio-state--dir-live-p)
                   (lambda (_)
                     (when (eq role (plist-get (plist-get job :current) :role))
                       (agent-shell-studio-state-restore-cancel)
                       (agent-shell-studio-state-restore "replacement"))
                     t)))
          (dotimes (_ 3) (agent-shell-studio-state--restore-step job))
          (should (equal "replacement" (plist-get agent-shell-studio-state--restore-job :slot)))
          (should-not (plist-get job :failures))
          (should (equal (mapcar #'car (reverse wmt-calls))
                         (pcase role (:magit nil) (:terminal '(:magit)) (:agent-shell '(:magit :terminal))))))))))

(ert-deftest agent-shell-studio-state-restore/rechecks-inner-constructor-boundaries ()
  (require 'magit-status)
  (dolist (role '(:agent-shell :magit :terminal))
    (let* ((task (list :role role))
           (job (list :slot "old" :total 1 :completed 0 :current task))
           (agent-shell-studio-state--restore-job job) called)
      (cl-letf (((symbol-function 'agent-shell-studio-state--existing-agent-shell) #'ignore)
                ((symbol-function 'agent-shell-studio-state--config-for-id) #'identity)
                ((symbol-function 'agent-shell-studio-state--startup-snapshot)
                 (lambda () (agent-shell-studio-state-restore-cancel) nil))
                ((symbol-function 'agent-shell-studio-state--existing-magit) #'ignore)
                ((symbol-function 'magit-toplevel)
                 (lambda (&rest _) (agent-shell-studio-state-restore-cancel) "/tmp/"))
                ((symbol-function 'agent-shell-studio-terminal-for-directory)
                 (lambda (_) (agent-shell-studio-state-restore-cancel) nil))
                ((symbol-function 'agent-shell--start) (lambda (&rest _) (setq called t)))
                ((symbol-function 'magit-status-setup-buffer) (lambda (_) (setq called t)))
                ((symbol-function 'agent-shell-studio-ensure-terminal) (lambda (_) (setq called t))))
        (condition-case nil
            (pcase role
              (:agent-shell (agent-shell-studio-state--restore-agent-shell-for-dir
                             "/tmp/" '(:config-id codex :session-id "saved")))
              (:magit (agent-shell-studio-state--restore-magit-for-dir "/tmp/"))
              (:terminal (agent-shell-studio-state--restore-terminal-for-dir "/tmp/")))
          (user-error nil))
        (should-not agent-shell-studio-state--restore-job)
        (should-not called)))))

(ert-deftest agent-shell-studio-state-restore/cancel-in-terminal-backend-availability ()
  (let ((agent-shell-studio-state--restore-job (list :slot "term" :current '(:role :terminal)
                                                    :total 1 :completed 0))
        (agent-shell-studio-terminal-backend 'yielding)
        (agent-shell-studio-terminal--backends nil)
        created)
    (agent-shell-studio-register-terminal-backend
     'yielding :available-p (lambda () (agent-shell-studio-state-restore-cancel) t)
     :buffer-p (lambda (buf) (eq buf created))
     :create (lambda (_) (setq created (generate-new-buffer " *studio-stale-term*"))))
    (unwind-protect
        (progn
          (condition-case nil (agent-shell-studio-state--restore-terminal-for-dir "/tmp/") (user-error nil))
          (should-not agent-shell-studio-state--restore-job)
          (should-not created))
      (when (buffer-live-p created) (kill-buffer created)))))

(ert-deftest agent-shell-studio-state-restore/stale-task-cannot-fail-its-successor ()
  (wmt--with-paced-restore (list (wmt--workspace-record "A" "/tmp/" :terminal-directories '("/tmp/")))
    (agent-shell-studio-state-restore "stale-task")
    (let* ((job agent-shell-studio-state--restore-job)
           (successor (cadr (plist-get job :tasks))))
      (cl-letf (((symbol-function 'agent-shell-studio-state--dir-live-p)
                 (lambda (_) (setf (plist-get job :current) successor) t)))
        (agent-shell-studio-state--restore-step job)
        (should-not wmt-calls)
        (should-not (plist-get job :failures))
        (should (eq successor (plist-get job :current)))))))

(ert-deftest agent-shell-studio-state-restore/cancel-in-preview-cannot-install-stale-records ()
  (wmt--with-paced-restore (list (wmt--workspace-record "old" "/tmp/" :hidden '(:editor)))
    (let* (begun
           (agent-shell-studio-state-restore-workspaces-begin-function
            (lambda (records) (push (plist-get (car records) :id) begun))))
      (cl-letf (((symbol-function 'agent-shell-studio-preview-status-style)
                 (lambda (_style)
                   (when (equal "old" (plist-get agent-shell-studio-state--restore-job :slot))
                     (agent-shell-studio-state-restore-cancel)
                     (setq wmt-state (wmt--workspace-state (list (wmt--workspace-record "new" "/tmp/"))))
                     (agent-shell-studio-state-restore "new")))))
        (agent-shell-studio-state-restore "old")
        (should (equal '("new") begun))
        (should-not (agent-shell-studio-state-hidden-roles "old"))))))

(ert-deftest agent-shell-studio-state-restore/remote-home-fails-only-its-components ()
  (let ((remote "/ssh:offline.invalid:~/checkout/"))
    (wmt--with-paced-restore
        (list (wmt--workspace-record remote remote :terminal-directories (list remote)
                                     :agent-shells '((:config-id codex :session-id "away")))
              (wmt--workspace-record "local" "/tmp/"))
      (let ((expand (symbol-function 'expand-file-name))
            (agent-shell-studio-state-restore-workspaces-begin-function #'agent-shell-studio-restore-workspaces-begin)
            (agent-shell-studio-state-restore-selection-function nil)
            probes context)
        (cl-letf (((symbol-function 'expand-file-name)
                   (lambda (path &optional base)
                     (when (equal path remote) (error "Remote expansion outside its task"))
                     (funcall expand path base)))
                  ((symbol-function 'agent-shell-studio-state--dir-live-p)
                   (lambda (dir)
                     (if (equal dir remote)
                         (progn (push (plist-get (plist-get agent-shell-studio-state--restore-job :current)
                                                 :role) probes)
                                (signal 'file-error '("Host unavailable")))
                       t)))
                  ((symbol-function 'agent-shell-studio-state--restore-magit-for-dir)
                   (lambda (_dir) (current-buffer)))
                  ((symbol-function 'agent-shell-studio-state--apply-context)
                   (lambda (selection) (setq context selection))))
          (agent-shell-studio-state-restore "mixed")
          (should-not probes)
          (let ((job agent-shell-studio-state--restore-job))
            (dotimes (_ 4) (agent-shell-studio-state--restore-step job))
            (should-not agent-shell-studio-state--restore-job)
            (should (= 3 (length (plist-get job :failures))))
            (should (equal (nreverse probes) '(:magit :terminal :agent-shell)))
            (should (equal "local" (plist-get context :workspace-id)))))))))

(ert-deftest agent-shell-studio-state-restore/plans-remote-components-without-directory-probes ()
  (let* ((remote "/ssh:offline.invalid:~/repo/")
         (records (list (wmt--workspace-record remote remote :terminal-directories (list remote))
                        (wmt--workspace-record "gone" "/absent/")))
         (agent-shell-studio-state--defer-directory-checks nil))
    (cl-letf (((symbol-function 'agent-shell-studio-state--dir-live-p)
               (lambda (path) (when (equal path remote) (ert-fail "Remote probe during planning")) nil)))
      (should (equal (mapcar (lambda (task) (plist-get task :role))
                             (agent-shell-studio-state--restore-tasks records))
                     '(:magit :terminal))))))

(ert-deftest agent-shell-studio-state-restore/local-magit-ignores-unrelated-remote-home ()
  (let ((remote "/ssh:offline.invalid:~/repo/")
        (expand (symbol-function 'expand-file-name))
        (local (generate-new-buffer " *studio-local-status*")))
    (unwind-protect
        (with-temp-buffer
          (setq-local major-mode 'magit-status-mode default-directory remote)
          (with-current-buffer local (setq-local major-mode 'magit-status-mode default-directory "/tmp/local/"))
          (cl-letf (((symbol-function 'buffer-list) (lambda (&optional _) (list (current-buffer) local)))
                    ((symbol-function 'expand-file-name)
                     (lambda (path &optional base)
                       (when (equal path remote) (error "Probed unrelated remote checkout"))
                       (funcall expand path base))))
            (should (eq local (agent-shell-studio-state--existing-magit "/tmp/local/")))))
      (kill-buffer local))))

(ert-deftest agent-shell-studio-state-capture/per-workspace-layout-round-trip ()
  "Inherited tabs track a changed default while an override stays pinned."
  (let* ((dir-a (file-name-as-directory
                 (expand-file-name "wmt-state-a" temporary-file-directory)))
         (dir-b (file-name-as-directory
                 (expand-file-name "wmt-state-b" temporary-file-directory)))
         (dir-c (file-name-as-directory
                 (expand-file-name "wmt-state-c" temporary-file-directory)))
         (a (wmt--set-shell-session
             (wmt--make-shell-buffer " *wmt-state-a*" dir-a)
             'codex "session-a"))
         (b (wmt--set-shell-session
             (wmt--make-shell-buffer " *wmt-state-b*" dir-b)
             'codex "session-b"))
         (c (wmt--set-shell-session
             (wmt--make-shell-buffer " *wmt-state-c*" dir-c)
             'claude-code "session-c" "C label"))
         (buffers (list a b c))
         (tall (cdr (assoc "Tall magit" agent-shell-studio-state-layout-presets)))
         (wide (cdr (assoc "Wide agent" agent-shell-studio-state-layout-presets)))
         (rows (cdr (assoc "Rows" agent-shell-studio-state-layout-presets)))
         (agent-shell-studio--layout-overrides
          (make-hash-table :test #'equal))
         (agent-shell-studio--project-order
          (make-hash-table :test #'equal))
         (agent-shell-studio--shell-order (make-hash-table :test #'eq))
         (agent-shell-studio--restore-shell-bases
          (make-hash-table :test #'equal))
         (agent-shell-studio--project-order-next 0)
         (agent-shell-studio--shell-order-next 0)
         (agent-shell-studio-state-layout tall)
         (agent-shell-studio-state-capture-workspaces-function
          (lambda ()
            (list
             (list :id "A" :directory dir-a
                   :layout (or (gethash "A"
                                        agent-shell-studio--layout-overrides)
                               :default)
                   :agent-buffers (list a) :magit-buffers nil :terminal-directories nil)
             (list :id "B" :directory dir-b
                   :layout (or (gethash "B"
                                        agent-shell-studio--layout-overrides)
                               :default)
                   :agent-buffers (list b) :magit-buffers nil :terminal-directories nil)
             (list :id "C" :directory dir-c
                   :layout (or (gethash "C"
                                        agent-shell-studio--layout-overrides)
                               :default)
                   :agent-buffers (list c) :magit-buffers nil :terminal-directories nil)))))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-studio--live-entries)
                   (lambda () nil))
                  ((symbol-function 'agent-shell-studio--ordered-live-shells)
                   (lambda () nil)))
          (puthash "C" "Rows" agent-shell-studio--layout-overrides)
          (let* ((first (agent-shell-studio-state-capture))
                 (records (agent-shell-studio-state--restore-records first)))
            (should (equal (plist-get first :schema)
                           'agent-shell-studio/workspaces))
            (should (= (plist-get first :version) 1))
            (should (equal (plist-get first :default-layout) tall))
            (should (equal (mapcar (lambda (record)
                                     (plist-get record :id))
                                   records)
                           '("A" "B" "C")))
            (should (equal (mapcar (lambda (record)
                                     (plist-get record :layout))
                                   records)
                           '(:default :default "Rows")))
            (should (equal (plist-get (nth 2 records) :agent-shells)
                           (list (list :config-id 'claude-code :session-id "session-c"
                                       :label "C label" :directory dir-c))))

            ;; Simulate a restart: only C is restored into the override map.
            (clrhash agent-shell-studio--layout-overrides)
            (agent-shell-studio-restore-workspaces-begin records)
            (should-not (gethash "A" agent-shell-studio--layout-overrides))
            (should-not (gethash "B" agent-shell-studio--layout-overrides))
            (should (equal (gethash "C" agent-shell-studio--layout-overrides)
                           "Rows"))

            ;; Changing the global default affects inherited tabs only.
            (setq agent-shell-studio-state-layout wide)
            (should (equal (agent-shell-studio--effective-layout
                            "A" dir-a a)
                           wide))
            (should (equal (agent-shell-studio--effective-layout
                            "B" dir-b b)
                           wide))
            (should (equal (agent-shell-studio--effective-layout
                            "C" dir-c c)
                           rows))

            ;; A second save/restore keeps inheritance semantic, not the
            ;; concrete layout that happened to be the default at save time.
            (let* ((second (agent-shell-studio-state-capture))
                   (second-records (agent-shell-studio-state--restore-records second)))
              (should (equal (plist-get second :default-layout) wide))
              (should (equal (mapcar (lambda (record)
                                       (plist-get record :layout))
                                     second-records)
                             '(:default :default "Rows")))
              (clrhash agent-shell-studio--layout-overrides)
              (agent-shell-studio-restore-workspaces-begin second-records)
              (should-not (gethash "A" agent-shell-studio--layout-overrides))
              (should-not (gethash "B" agent-shell-studio--layout-overrides))
              (should (equal
                       (gethash "C" agent-shell-studio--layout-overrides)
                       "Rows")))))
      (wmt--kill-shell-buffers buffers))))

(ert-deftest agent-shell-studio-state-capture/reassigns-terminal-from-dropped-owner ()
  "Keep a terminal when its preferred shell workspace cannot be serialised."
  (let* ((dir (file-name-as-directory
               (expand-file-name "wmt-ghostel-owner"
                                 temporary-file-directory)))
         (shell (wmt--make-shell-buffer " *wmt-ghostel-owner-shell*" dir))
         (magit (generate-new-buffer " *wmt-ghostel-owner-magit*"))
         (agent-shell-studio-state-layout '(left-right :agent-shell :editor))
         (agent-shell-studio-state-capture-workspaces-function
          (lambda ()
            (list
             (list :id "virtual:downloads" :directory dir
                   :layout :default :agent-buffers (list shell)
                   :magit-buffers nil :terminal-directories (list dir))
             (list :id dir :directory dir :layout :default
                   :agent-buffers nil :magit-buffers (list magit) :terminal-directories nil)))))
    (unwind-protect
        (progn
          ;; No Agent Shell config identifier: the preferred owner drops out.
          (with-current-buffer shell
            (setq-local agent-shell--state nil))
          (let ((workspaces (plist-get (agent-shell-studio-state-capture) :workspaces)))
            (should (= (length workspaces) 1))
            (should (equal (plist-get (car workspaces) :id) dir))
            (should (equal (plist-get (car workspaces) :terminal-directories)
                           (list (abbreviate-file-name (file-truename dir)))))))
      (wmt--kill-shell-buffers (list shell))
      (when (buffer-live-p magit)
        (kill-buffer magit)))))

(ert-deftest agent-shell-studio-state-status-style/save-restore-all-combinations ()
  "Real slot files retain every style, including when layout restore is disabled."
  (let ((agent-shell-studio-state-directory (make-temp-file "wmt-status-slots-" t))
        (agent-shell-studio-state-status-style 'classic)
        (agent-shell-studio-state-layout agent-shell-studio-state-layout)
        (agent-shell-studio-state--layout-preset-index 0)
        (agent-shell-studio-state--last-slot nil)
        (agent-shell-studio-state-capture-workspaces-function (lambda () nil))
        (agent-shell-studio-state-restore-workspaces-begin-function nil)
        (agent-shell-studio-state-restore-selection-function nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-studio--buffer) (lambda () nil))
                  ((symbol-function 'agent-shell-studio--ensure-enabled) #'ignore)
                  ((symbol-function 'yes-or-no-p) (lambda (_) t))
                  ((symbol-function 'agent-shell-studio-refresh) #'ignore)
                  ((symbol-function 'agent-shell-studio-state--apply-context)
                   (lambda (&rest _) (ert-fail "Empty slot applied a layout"))))
          (dolist (apply-layout '(nil t))
            (let ((agent-shell-studio-state-restore-applies-layout apply-layout))
              (dolist (entry agent-shell-studio-state-status-styles)
                (setq agent-shell-studio-status-style (car entry))
                (agent-shell-studio-state-save "test-style")
                (should (eq (plist-get (agent-shell-studio-state--read "test-style") :status-style)
                            (car entry)))
                (setq agent-shell-studio-status-style 'classic)
                (agent-shell-studio-state-restore "test-style")
                (should (eq agent-shell-studio-status-style (car entry)))))))
      (delete-directory agent-shell-studio-state-directory t))))

(ert-deftest agent-shell-studio-state-status-style/legacy-and-invalid ()
  "Old slots default to demure-both; invalid styles fail before any mutation."
  (let ((agent-shell-studio-state-status-style 'agent-left)
        (agent-shell-studio-state-layout agent-shell-studio-state-layout)
        (agent-shell-studio-state--layout-preset-index 0)
        (agent-shell-studio-state--last-slot "before")
        (agent-shell-studio-state-restore-applies-layout nil)
        (agent-shell-studio-state-restore-workspaces-begin-function nil)
        (state (wmt--workspace-state nil)))
    (cl-letf (((symbol-function 'agent-shell-studio-state--read) (lambda (_) state))
              ((symbol-function 'agent-shell-studio--buffer) (lambda () nil))
              ((symbol-function 'agent-shell-studio--ensure-enabled) #'ignore)
              ((symbol-function 'agent-shell-studio-refresh) #'ignore))
      (dolist (bad '(nil unknown "classic" (:agent-side sideways)))
        (setq state (plist-put (wmt--workspace-state nil) :status-style bad))
        (should-error (agent-shell-studio-state-restore "bad"))
        (should (eq agent-shell-studio-state-status-style 'agent-left))
        (should (equal agent-shell-studio-state--last-slot "before")))
      (setq state (wmt--workspace-state nil))
      (agent-shell-studio-state-restore "legacy")
      (should (eq agent-shell-studio-status-style 'demure-both)))))


(provide 'agent-shell-studio-state-regression-tests)
;;; agent-shell-studio-state-regression-tests.el ends here
