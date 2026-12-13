;;; agent-shell-studio-process-tests.el --- Local ACP integration tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'agent-shell-studio-test-helper)
(require 'json)

(defconst agent-shell-studio-process-tests--worker
  (expand-file-name "fixtures/acp_worker.py"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun agent-shell-studio-process-tests--wait (predicate)
  "Wait for PREDICATE without assuming a particular process or timer ordering."
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (should (funcall predicate))))

(defun agent-shell-studio-process-tests--start (directory config)
  "Start CONFIG in DIRECTORY and wait until its ACP initialisation is complete."
  (let* ((default-directory directory)
         (buf (agent-shell-studio-compat--start
               :config config :session-strategy 'new :new-session t :no-focus t)))
    (agent-shell-studio-process-tests--wait
     (lambda () (agent-shell-studio-state--agent-shell-ready-p buf)))
    buf))

(defun agent-shell-studio-process-tests--confirm-turn (buffer trace &optional draft)
  "Confirm a turn by BUFFER in TRACE, submitting its pending input if DRAFT."
  (with-current-buffer buffer
    (let* ((pid (process-id (agent-shell-studio-state--live-client (agent-shell-studio-compat--state))))
           (sid (agent-shell-session-id :shell-buffer buffer))
           (offset (file-attribute-size (file-attributes trace)))
           reason
           (token (agent-shell-subscribe-to
                   :shell-buffer buffer :event 'turn-complete
                   :on-event (lambda (event) (setq reason (map-nested-elt event '(:data :stop-reason)))))))
      (unwind-protect
          (progn
            (if draft (shell-maker-submit) (shell-maker-submit :input "Confirm session ownership"))
            (agent-shell-studio-process-tests--wait (lambda () reason))
            (should (equal reason "end_turn"))
            (with-temp-buffer
              (insert-file-contents trace nil offset)
              (goto-char (point-min))
              (should (cl-loop until (eobp) for row = (json-parse-buffer :object-type 'plist)
                               do (forward-line 1)
                               thereis (and (equal (plist-get row :method) "session/prompt")
                                            (equal (plist-get row :pid) pid)
                                            (equal (plist-get row :session) sid)
                                            (or (not draft) (string-search draft (plist-get row :text))))))))
        (agent-shell-unsubscribe :subscription token)))))

(defmacro agent-shell-studio-process-tests--with-worker (&rest body)
  "Run BODY with a private local ACP config and disposable checkout."
  (declare (indent 0) (debug t))
  `(progn
     ;; Never run a real constructor against the developer's interactive session.
     (skip-unless noninteractive)
     (wmt--with-git-repository
       (let* ((was-enabled agent-shell-studio-global-mode)
              (trace (expand-file-name "worker.jsonl" wmt-root))
              (config (agent-shell-make-agent-config
                       :identifier 'studio-local-test :mode-line-name "Studio test"
                       :buffer-name "Studio ACP fixture" :shell-prompt "Studio> "
                       :shell-prompt-regexp "Studio> "
                       :client-maker
                       (lambda (buffer)
                         (acp-make-client :context-buffer buffer
                                          :command (or (getenv "STUDIO_BUILD_PYTHON")
                                                       (executable-find "python3"))
                                          :command-params
                                          (list agent-shell-studio-process-tests--worker trace)))))
              (agent-shell-agent-configs (list config))
              (agent-shell-preferred-agent-config config)
              (agent-shell-session-strategy 'new)
              (agent-shell-studio-state-directory (expand-file-name "slots/" wmt-root))
              (agent-shell-studio-state-restore-applies-layout nil)
              (agent-shell-studio-state-restore-step-delay 0.02)
              (agent-shell-cwd-function nil)
              (agent-shell-prefer-viewport-interaction nil)
              (agent-shell-transcript-file-path-function nil)
              (shell-maker-prompt-before-killing-buffer nil))
         (unwind-protect
             (progn (agent-shell-studio-global-mode 1) ,@body)
           (when agent-shell-studio-state--restore-job (agent-shell-studio-state-restore-cancel))
           (when (bound-and-true-p agent-shell-studio-relocate--job)
             (agent-shell-studio-relocate-cancel-all))
           (dolist (buf (agent-shell-buffers))
             (when (and (buffer-live-p buf)
                        (not (memq buf wmt-existing-buffers))
                        (string-prefix-p wmt-root (buffer-local-value 'default-directory buf)))
               (with-current-buffer buf
                 (let ((kill-buffer-query-functions nil)) (kill-buffer buf)))))
           (unless was-enabled (agent-shell-studio-global-mode -1)))))))

(defun agent-shell-studio-process-tests--sidebar-key (dir shell key)
  "Use the real sidebar binding for KEY with SHELL selected under DIR."
  (unless (get-buffer-window agent-shell-studio-buffer-name) (agent-shell-studio-select))
  (with-selected-window (get-buffer-window agent-shell-studio-buffer-name)
    (agent-shell-studio--select dir shell t)
    (call-interactively (key-binding (kbd key)))))

(ert-deftest agent-shell-studio-process/restart-after-a-prompt-preserves-the-selected-tab ()
  (dolist (command '(agent-shell-reload agent-shell-studio-restart-shell))
    (agent-shell-studio-process-tests--with-worker
      (let ((shell (agent-shell-studio-process-tests--start wmt-root config)))
        (with-current-buffer shell (setq-local agent-shell-studio-agent--label "Keep me"))
        (agent-shell-studio-process-tests--confirm-turn shell trace)
        (agent-shell-studio-select)
        (with-selected-window (get-buffer-window agent-shell-studio-buffer-name)
          (agent-shell-studio--select wmt-root shell t)
          (if (eq command 'agent-shell-reload)
              (with-current-buffer shell (agent-shell-reload))
            (agent-shell-studio-restart-shell))
          (should-not (buffer-live-p shell))
          (let ((new (gethash wmt-root agent-shell-studio--last-shell)))
            (should (buffer-live-p new))
            (should (equal "Keep me" (agent-shell-studio-agent--get-label new)))
            (should (eq new (buffer-local-value 'agent-shell-studio--selected-shell
                                               (agent-shell-studio--buffer))))
            (agent-shell-studio-process-tests--wait
             (lambda () (agent-shell-studio-state--agent-shell-ready-p new)))
            (agent-shell-studio-process-tests--confirm-turn new trace)))))))

(ert-deftest agent-shell-studio-process/stop-keeps-transcript-and-restores-fresh-client ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((buf (agent-shell-studio-process-tests--start wmt-root config))
           (proc (agent-shell-studio-state--live-client (agent-shell-studio-compat--state buf)))
           (id (agent-shell-session-id :shell-buffer buf)))
      (agent-shell-studio-state-save "before-stop")
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (agent-shell-studio-process-tests--sidebar-key wmt-root buf "k"))
      (agent-shell-studio-process-tests--wait (lambda () (not (process-live-p proc))))
      (should (buffer-live-p buf))
      (should (equal (agent-shell-studio-agent--get-status buf) "killed"))
      (agent-shell-studio-state-restore "before-stop")
      (agent-shell-studio-process-tests--wait (lambda () (not agent-shell-studio-state--restore-job)))
      (should
       (seq-some (lambda (candidate)
                   (and (not (eq candidate buf))
                        (equal id (agent-shell-session-id :shell-buffer candidate))
                        (agent-shell-studio-state--agent-shell-ready-p candidate)))
                 (agent-shell-buffers))))))

(ert-deftest agent-shell-studio-process/new-conversation-keeps-both-session-ids ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((first (agent-shell-studio-process-tests--start wmt-root config))
           (sid (agent-shell-session-id :shell-buffer first)))
      (agent-shell-studio-process-tests--sidebar-key wmt-root first "c")
      (let ((other (seq-find (lambda (buf) (and (not (eq buf first))
                                                (file-equal-p wmt-root
                                                              (buffer-local-value 'default-directory buf))))
                             (agent-shell-buffers))))
        (should other)
        (agent-shell-studio-process-tests--wait
         (lambda () (agent-shell-studio-state--agent-shell-ready-p other)))
        (should (equal sid (agent-shell-session-id :shell-buffer first)))
        (should-not (equal sid (agent-shell-session-id :shell-buffer other)))))))

(ert-deftest agent-shell-studio-process/downloads-pins-worker-and-session-directory ()
  (agent-shell-studio-process-tests--with-worker
    (let ((agent-shell-studio-downloads-directory (expand-file-name "Downloads/" wmt-root)))
      (make-directory agent-shell-studio-downloads-directory)
      (let ((buf (agent-shell-studio-new-downloads-shell t)))
        (agent-shell-studio-process-tests--wait
         (lambda () (agent-shell-studio-state--agent-shell-ready-p buf)))
        (should (member agent-shell-studio--downloads-workspace-id
                        (agent-shell-studio-shell-workspace-ids buf)))
        (with-temp-buffer
          (insert-file-contents trace)
          (goto-char (point-min))
          (re-search-forward "session/new")
          (beginning-of-line)
          (let ((record (json-parse-buffer :object-type 'plist)))
            (dolist (key '(:directory :cwd))
              (should (file-equal-p (plist-get record key)
                                    agent-shell-studio-downloads-directory)))))))))

(ert-deftest agent-shell-studio-process/temporary-conversations-stay-out-of-saved-slots ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((permanent (agent-shell-studio-process-tests--start wmt-root config))
           (temporary-file-directory wmt-root)
           (temporary (agent-shell-new-temp-shell :config config :no-display t)))
      (agent-shell-studio-process-tests--wait
       (lambda () (agent-shell-studio-state--agent-shell-ready-p temporary)))
      (should (agent-shell-studio-compat--temporary-p temporary))
      (should (member agent-shell-studio--temporary-workspace-id
                      (agent-shell-studio-shell-workspace-ids temporary)))
      (agent-shell-studio-state-save "with-temporary")
      (let* ((slot (agent-shell-studio-state--read "with-temporary"))
             (agents (plist-get slot :agents))
             (ids (mapcar (lambda (agent) (plist-get agent :session-id)) agents)))
        (should (member (agent-shell-session-id :shell-buffer permanent) ids))
        (should-not (member (agent-shell-session-id :shell-buffer temporary) ids))
        (should-not (seq-some (lambda (ws) (equal (plist-get ws :id)
                                                  agent-shell-studio--temporary-workspace-id))
                              (plist-get slot :workspaces)))))))

(ert-deftest agent-shell-studio-process/status-label-uses-one-observation ()
  "Derive each label and face from a single observation of the worker."
  (with-temp-buffer
    (pcase-dolist (`(,raw ,id ,label ,face)
                   '(("ready" "session" "Ready" success)
                     ("ready" nil "No Session" font-lock-comment-face)
                     ("initializing" nil "Starting..." font-lock-comment-face)
                     ("initializing" "session" "Unknown" font-lock-comment-face)
                     ("waiting" "session" "Waiting" font-lock-keyword-face)
                     ("working" "session" "Working" warning)
                     ("killed" "session" "Killed" error)
                     ("stopping" nil "Stopping" warning)
                     ("disconnected" nil "Display closed" warning)
                     ("unknown" nil "Unknown" font-lock-comment-face)))
      (setq-local agent-shell--state `((:session . ((:id . ,id)))))
      (let ((reads 0))
        (cl-letf (((symbol-function 'agent-shell-studio-agent--get-status)
                   (lambda (_) (setq reads (1+ reads)) raw)))
          (let ((display (agent-shell-studio-agent--get-combined-status (current-buffer))))
            (should (= reads 1))
            (should (equal display label))
            (should (eq (get-text-property 0 'face display) face))))))))

(ert-deftest agent-shell-studio-process/tool-outliving-turn-does-not-repeat-completion ()
  "A background tool cannot delay Done or bring it back after reading."
  (agent-shell-studio-process-tests--with-worker
    (let ((buf (agent-shell-studio-process-tests--start wmt-root config)))
      (agent-shell-studio-process-tests--confirm-turn buf trace)
      ;; Agent Shell can retain unfinished calls for updates after end_turn.
      (let ((state (agent-shell-studio-compat--state buf)))
        (cl-labels ((label ()
                      (plist-get (agent-shell-studio--shell-state
                                  (agent-shell-studio--shell-fields buf)) :label))
                    (tool-status (status)
                      (map-put! state :tool-calls `(("background" . ((:status . ,status)))))))
          (dolist (status '("pending" "in_progress"))
            (tool-status status)
            (should (equal "Done" (label))))
          (save-window-excursion
            (set-window-buffer (selected-window) buf)
            (should (equal "Ready" (label))))
          (should-not (agent-shell-studio--shell-visible-p buf))
          (tool-status "completed")
          (should (equal "Ready" (label))))))))

(ert-deftest agent-shell-studio-process/pending-form-is-waiting-not-historical-permission ()
  (skip-unless (fboundp 'agent-shell-elicitation--pending-p))
  (agent-shell-studio-process-tests--with-worker
    (let* ((buf (agent-shell-studio-process-tests--start wmt-root config))
           (state (agent-shell-studio-compat--state buf)))
      (cl-letf (((symbol-function 'shell-maker-busy) (lambda (&rest _) t)))
        (map-put! state :elicitations '((1 . ((:status . pending)))))
        (should (eq (agent-shell-status :shell-buffer buf) 'blocked))
        (should (equal (agent-shell-studio-agent--get-combined-status buf) "Waiting"))
        (map-put! state :elicitations nil)
        (map-put! state :tool-calls '((1 . ((:status . "completed") (:permission-request-id . 3)))))
        (should-not (equal (agent-shell-studio-agent--get-combined-status buf) "Waiting"))))))

(ert-deftest agent-shell-studio-process/permission-without-status-needs-attention ()
  (agent-shell-studio-process-tests--with-worker
    (write-region "" nil (expand-file-name "request-permission" wmt-root) nil 'silent)
    (let ((buf (agent-shell-studio-process-tests--start wmt-root config)))
      (with-current-buffer buf
        (goto-char (point-max))
        (insert "read a file")
        (call-interactively #'shell-maker-submit)
        (agent-shell-studio-process-tests--wait
         (lambda () (map-nested-elt (agent-shell-studio-compat--state buf)
                                    '(:tool-calls "read" :permission-request-id)))))
      (should (equal "waiting" (agent-shell-studio-agent--get-status buf)))
      (should (equal "1" (agent-shell-studio-agent--count-pending-permissions buf)))
      (agent-shell-studio-select)
      (with-current-buffer (agent-shell-studio--buffer)
        (agent-shell-studio-refresh)
        (let ((row (seq-find (lambda (entry) (eq buf (map-elt entry :child))) (agent-shell-studio--jump-rows))))
          (should (agent-shell-studio--jump-attention-row-p row))
          (should-not (agent-shell-studio--jump-working-row-p row)))))))

(ert-deftest agent-shell-studio-process/send-region-to-agent-pane-showing-compose-viewport ()
  (skip-unless (fboundp 'agent-shell-other-buffer))
  (agent-shell-studio-process-tests--with-worker
    (let* ((dir (expand-file-name "other/" wmt-root))
           (target (agent-shell-studio-process-tests--start wmt-root config))
           (editor (get-buffer-create " *studio viewport send*")))
      (make-directory dir)
      (agent-shell-studio-process-tests--start dir config)
      (agent-shell-studio-state-apply-layout
       wmt-root target '(left-right :agent-shell :editor) wmt-root
       (list (cons :agent-shell target) (cons :editor editor)))
      (with-selected-window (get-buffer-window target)
        (goto-char (point-max))
        (call-interactively #'agent-shell-other-buffer))
      (with-selected-window (get-buffer-window editor)
        (let ((transient-mark-mode t))
          (insert "Studio viewport routing")
          (set-mark (point-min))
          (activate-mark)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) (ert-fail "Prompted for an unambiguous agent pane"))))
            (agent-shell-studio-state-send-region-to-layout-agent-shell))))
      (should (with-current-buffer target
                (string-match-p "Studio viewport routing" (agent-shell--input)))))))

(defun agent-shell-studio-process-tests--restore (slot)
  "Restore SLOT to completion and return its reported failures."
  (agent-shell-studio-state-restore slot)
  (let ((job agent-shell-studio-state--restore-job))
    (should job)
    (agent-shell-studio-process-tests--wait (lambda () (not agent-shell-studio-state--restore-job)))
    (plist-get job :failures)))

(ert-deftest agent-shell-studio-process/restore-cannot-duplicate-a-session-across-checkouts ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((owner (agent-shell-studio-process-tests--start wmt-root config))
           (sid (agent-shell-session-id :shell-buffer owner))
           (other (expand-file-name "other/" wmt-root))
           (entries (mapcar (lambda (id) (list :config-id 'studio-local-test :session-id id
                                               :directory other))
                            (list sid "independent-session"))))
      (make-directory other)
      (agent-shell-studio-state-save "owner")
      (agent-shell-studio-state--write
       "other" (wmt--workspace-state
                (list (wmt--workspace-record other other :magit-directories nil :agent-shells entries))))
      (let ((failures (agent-shell-studio-process-tests--restore "other")))
        (should (= 1 (length failures)))
        (should (string-match-p (regexp-quote wmt-root) (plist-get (car failures) :reason))))
      (should (equal (seq-filter (lambda (buf) (equal (agent-shell-session-id :shell-buffer buf) sid))
                                 (agent-shell-buffers))
                     (list owner)))
      (should (seq-find (lambda (buf) (equal (agent-shell-session-id :shell-buffer buf)
                                            "independent-session"))
                        (agent-shell-buffers)))
      (should-not (agent-shell-studio-process-tests--restore "owner")))))

(ert-deftest agent-shell-studio-process/restore-cannot-duplicate-an-implicit-resume ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((default-directory wmt-root)
           (agent-shell-session-strategy 'latest)
           (other (expand-file-name "other/" wmt-root))
           (hold (expand-file-name "hold-resume" wmt-root))
           (sid "fixture-latest")
           (entry (list :config-id 'studio-local-test :session-id sid :directory other)))
      (make-directory other)
      (write-region "" nil (expand-file-name "offer-latest" wmt-root) nil 'silent)
      (write-region "" nil hold nil 'silent)
      (agent-shell-studio-state--write
       "other" (wmt--workspace-state
                (list (wmt--workspace-record other other :magit-directories nil :agent-shells (list entry)))))
      (let ((owner (agent-shell-studio-compat--start :config config :session-strategy 'latest
                                                    :new-session t :no-focus t)))
        (unwind-protect
            (progn
              (agent-shell-studio-process-tests--wait
               (lambda ()
                 (seq-some (lambda (request)
                             (and (member (map-elt request :method) '("session/load" "session/resume"))
                                  (equal sid (map-nested-elt request '(:params sessionId)))))
                           (map-elt (agent-shell-studio-compat--state owner) :active-requests))))
              (should-not (map-elt (agent-shell-studio-compat--state owner) :resume-session-id))
              (let ((failures (agent-shell-studio-process-tests--restore "other")))
                (should (= 1 (length failures)))
                (should (string-match-p "already open" (plist-get (car failures) :reason))))
              (should (eq owner (agent-shell-studio-state--existing-agent-shell
                                 wmt-root sid 'studio-local-test))))
          (delete-file hold))
        (agent-shell-studio-process-tests--wait
         (lambda () (agent-shell-studio-state--agent-shell-ready-p owner)))
        (should (equal (seq-filter (lambda (buffer) (equal sid (agent-shell-session-id :shell-buffer buffer)))
                                   (agent-shell-buffers))
                       (list owner)))))))

(defmacro agent-shell-studio-process-tests--close-with-live-worker (stop-first)
  "Check that closing a shell protects its worker, using sidebar Stop if STOP-FIRST."
  `(agent-shell-studio-process-tests--with-worker
    ;; The older ACP client kills the process synchronously.
    (skip-unless (fboundp 'agent-shell-initialized-p))
    (write-region "" nil (expand-file-name "hold-on-stop" wmt-root) nil 'silent)
    (let* ((owner (agent-shell-studio-process-tests--start wmt-root config))
           (worker (agent-shell-studio-state--live-client (agent-shell-studio-compat--state owner)))
           (sid (agent-shell-session-id :shell-buffer owner)))
      (unwind-protect
          (progn
            (agent-shell-studio-state-save "stopping")
            (when ,stop-first
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                (agent-shell-studio-process-tests--sidebar-key wmt-root owner "k")))
            (kill-buffer owner)
            (should (process-live-p worker))
            (should (agent-shell-studio-process-tests--restore "stopping"))
            (should-not (seq-find (lambda (b) (equal sid (agent-shell-session-id :shell-buffer b)))
                                  (agent-shell-buffers))))
        (when (process-live-p worker) (delete-process worker)))
      (should-not (agent-shell-studio-process-tests--restore "stopping"))
      (should (seq-find (lambda (b) (equal sid (agent-shell-session-id :shell-buffer b)))
                        (agent-shell-buffers))))))

(ert-deftest agent-shell-studio-process/stopping-worker-keeps-its-session-after-buffer-kill ()
  (agent-shell-studio-process-tests--close-with-live-worker t))

(ert-deftest agent-shell-studio-process/direct-buffer-kill-keeps-its-worker-claim-until-exit ()
  (agent-shell-studio-process-tests--close-with-live-worker nil))

(ert-deftest agent-shell-studio-process/stopping-a-failed-handshake-does-not-lock-its-requested-id ()
  (skip-unless (fboundp 'agent-shell-initialized-p))
  (agent-shell-studio-process-tests--with-worker
    (let* ((agent-shell-studio-state-restore-session-timeout 1)
           (fail (expand-file-name "fail-initialize" wmt-root))
           (hold (expand-file-name "hold-on-stop" wmt-root))
           (sid "not-yet-opened")
           (entry (list :config-id 'studio-local-test :session-id sid :directory wmt-root)))
      (dolist (file (list fail hold)) (write-region "" nil file nil 'silent))
      (agent-shell-studio-state--write
       "retry" (wmt--workspace-state
                (list (wmt--workspace-record wmt-root wmt-root :magit-directories nil :agent-shells (list entry)))))
      (should (agent-shell-studio-process-tests--restore "retry"))
      (let* ((buffer (seq-find (lambda (b) (equal sid (map-elt (agent-shell-studio-compat--state b)
                                                               :resume-session-id)))
                               (agent-shell-buffers)))
             (state (agent-shell-studio-compat--state buffer))
             (worker (agent-shell-studio-state--live-client state)))
        (should (buffer-live-p buffer))
        (should-not (map-elt state :active-requests))
        (should-not (agent-shell-session-id :shell-buffer buffer))
        (unwind-protect
            (progn
              (if (fboundp 'agent-shell--fail-shell)
                  (progn
                    (should (eq 'failed (agent-shell-status :shell-buffer buffer)))
                    (should-not worker))
                (with-current-buffer buffer (agent-shell-studio-agent--stop))
                (should (process-live-p worker)))
              (should-not (agent-shell-studio-compat--writer-session-id state))
              (kill-buffer buffer)
              (dolist (file (list fail hold)) (delete-file file))
              (should-not (agent-shell-studio-process-tests--restore "retry"))
              (should (seq-some (lambda (b) (equal sid (agent-shell-session-id :shell-buffer b)))
                                (agent-shell-buffers))))
          (when (process-live-p worker) (delete-process worker)))))))

(ert-deftest agent-shell-studio-process/restore-from-sidebar-after-last-transcript-closes ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((agent-shell-studio-state-restore-applies-layout t)
           (owner (agent-shell-studio-process-tests--start wmt-root config))
           (worker (agent-shell-studio-state--live-client (agent-shell-studio-compat--state owner)))
           (sid (agent-shell-session-id :shell-buffer owner)))
      (agent-shell-studio-select)
      (with-selected-window (get-buffer-window agent-shell-studio-buffer-name)
        (agent-shell-studio--select wmt-root owner t)
        (agent-shell-studio-state-save "closed")
        (kill-buffer owner)
        (agent-shell-studio-process-tests--wait (lambda () (not (process-live-p worker))))
        (should-not (agent-shell-studio-process-tests--restore "closed")))
      (should (seq-find (lambda (b) (equal sid (agent-shell-session-id :shell-buffer b)))
                        (agent-shell-buffers)))
      (should (equal "" (agent-shell-studio--agent-name owner))))))

(ert-deftest agent-shell-studio-process/fresh-fallback-does-not-impersonate-saved-favorite ()
  (dolist (apply-layout '(nil t))
    (agent-shell-studio-process-tests--with-worker
      (let* ((agent-shell-studio-state-restore-applies-layout apply-layout)
             (other (expand-file-name "missing/" wmt-root))
             (agents (list (list :config-id 'studio-local-test :session-id "lost" :label "Lost work"
                                 :directory other)
                           (list :config-id 'studio-local-test :session-id "kept" :label "Kept work"
                                 :directory wmt-root)))
             (record (wmt--workspace-record wmt-root wmt-root :magit-directories nil
                                            :agent-shells agents :selected-agent-ordinal 0)))
        (make-directory other)
        (write-region "" nil (expand-file-name "reject-resume" other) nil 'silent)
        (agent-shell-studio-state--write "favorite" (wmt--workspace-state (list record)))
        (agent-shell-studio-state-restore "favorite")
        (let ((job agent-shell-studio-state--restore-job))
          (agent-shell-studio-process-tests--wait (lambda () (not agent-shell-studio-state--restore-job)))
          (let* ((chosen (gethash wmt-root agent-shell-studio--last-shell))
                 (fresh (seq-find (lambda (b) (file-equal-p other (buffer-local-value 'default-directory b)))
                                  (agent-shell-buffers))))
            (should (equal "kept" (agent-shell-session-id :shell-buffer chosen)))
            (should (equal "Kept work" (agent-shell-studio-agent--get-label chosen)))
            (should (buffer-live-p fresh))
            (should-not (agent-shell-studio-agent--get-label fresh))
            (if (fboundp 'agent-shell--fail-shell)
                (progn
                  (should (equal "Failed" (agent-shell-studio-agent--get-combined-status fresh)))
                  (should-not (plist-get job :fresh-starts))
                  (should (= 1 (length (plist-get job :failures))))
                  (should (string-match-p "Session unavailable"
                                          (plist-get (car (plist-get job :failures)) :reason))))
              (should (= 1 (length (plist-get job :fresh-starts))))
              (should-not (plist-get job :failures)))
            (when apply-layout (should (get-buffer-window chosen)))))))))

(ert-deftest agent-shell-studio-process/failed-favorite-retries-with-fresh-handshake ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((agent-shell-studio-state-restore-session-timeout 1.5)
           (failed-dir (expand-file-name "unavailable/" wmt-root))
           (unavailable (expand-file-name "fail-initialize" failed-dir))
           (agents (list (list :config-id 'studio-local-test :session-id "saved"
                               :directory failed-dir)
                         (list :config-id 'studio-local-test :session-id "other"
                               :directory wmt-root)))
           (record (wmt--workspace-record wmt-root wmt-root :magit-directories nil
                                          :agent-shells agents :selected-agent-ordinal 0))
           (favorite (lambda ()
                       (when-let* ((buf (gethash wmt-root agent-shell-studio--last-shell))
                                   ((buffer-live-p buf)))
                         (agent-shell-session-id :shell-buffer buf)))))
      (make-directory failed-dir)
      (write-region "" nil unavailable nil 'silent)
      (agent-shell-studio-state--write "retry" (wmt--workspace-state (list record)))
      (should (= 1 (length (agent-shell-studio-process-tests--restore "retry"))))
      (should (equal (funcall favorite) "other"))
      (delete-file unavailable)
      (should-not (agent-shell-studio-process-tests--restore "retry"))
      (should (equal (funcall favorite) "saved")))))

(ert-deftest agent-shell-studio-process/exited-replacement-cannot-replace-transcript ()
  (skip-unless (fboundp 'agent-shell-initialized-p))
  (require 'agent-shell-studio-relocate)
  (agent-shell-studio-process-tests--with-worker
    (let* ((dir (expand-file-name "target/" wmt-root))
           (buf (agent-shell-studio-process-tests--start wmt-root config))
           (id (agent-shell-session-id :shell-buffer buf))
           handoff observed
           (agent-shell-studio-relocate-finished-hook
            (cons (lambda (_old new)
                    (push (list (buffer-local-value 'default-directory new)
                                (agent-shell-session-id :shell-buffer new)
                                (and (agent-shell-studio-state--live-client
                                      (agent-shell-studio-compat--state new)) t))
                          observed))
                  agent-shell-studio-relocate-finished-hook)))
      (make-directory dir)
      ;; Pause just before the ready candidate would replace the source.
      ;; EOF lets the real peer exit while the Emacs event loop is free.
      (cl-letf (((symbol-function 'agent-shell-studio-relocate--finish)
                 (lambda (job) (setq handoff job))))
        (with-current-buffer buf (agent-shell-studio-relocate dir))
        (agent-shell-studio-process-tests--wait (lambda () handoff))
        (should (eq (plist-get handoff :phase) 'relocate))
        (let ((worker (agent-shell-studio-relocate--live-worker (plist-get handoff :new))))
          (should (processp worker))
          (process-send-eof worker)
          (agent-shell-studio-process-tests--wait (lambda () (not (process-live-p worker))))))
      (agent-shell-studio-relocate--step handoff)
      (agent-shell-studio-process-tests--wait (lambda () (not agent-shell-studio-relocate--job)))
      ;; Recovery is allowed to replace the old buffer only with a live
      ;; client back in the source directory, never with the dead candidate.
      (should (or (buffer-live-p buf)
                  (and (= 1 (length observed)) (equal (cdar observed) (list id t))
                       (file-equal-p (caar observed) wmt-root))))
      (should-not (seq-some (lambda (event) (file-equal-p (car event) dir)) observed)))))

(ert-deftest agent-shell-studio-process/relocation-fallback-with-a-draft-does-not-own-the-requested-id ()
  (skip-unless (fboundp 'agent-shell-initialized-p))
  (require 'agent-shell-studio-relocate)
  (agent-shell-studio-process-tests--with-worker
    (let* ((dir (expand-file-name "target/" wmt-root))
           (hold (expand-file-name "hold-resume" dir))
           (old (agent-shell-studio-process-tests--start wmt-root config))
           (sid (agent-shell-session-id :shell-buffer old))
           (draft "Keep the fresh conversation")
           kill-ring kill-ring-yank-pointer interprogram-cut-function candidate)
      (make-directory dir)
      (dolist (file (list hold (expand-file-name "reject-resume" dir)))
        (write-region "" nil file nil 'silent))
      (agent-shell-studio-state-save "original")
      (with-current-buffer old (agent-shell-studio-relocate dir))
      (unwind-protect
          (progn
            (agent-shell-studio-process-tests--wait
             (lambda ()
               (and (setq candidate (plist-get agent-shell-studio-relocate--job :new))
                    (seq-some (lambda (request) (equal sid (map-nested-elt request '(:params sessionId))))
                              (map-elt (agent-shell-studio-compat--state candidate) :active-requests)))))
            (agent-shell-insert :text draft :no-focus t :shell-buffer candidate))
        (delete-file hold))
      (agent-shell-studio-process-tests--wait (lambda () (not agent-shell-studio-relocate--job)))
      (if (fboundp 'agent-shell--fail-shell)
          (progn
            ;; On rejection Agent Shell copies unsent input to the kill ring.
            ;; Studio reconnects the original session in its own directory.
            (should (equal draft (car kill-ring)))
            (should-not (buffer-live-p old))
            (should-not (agent-shell-studio-state--existing-agent-shell dir sid 'studio-local-test)))
        (should (buffer-live-p old))
        (should (agent-shell-studio-state--agent-shell-ready-p candidate))
        (let ((fresh (agent-shell-session-id :shell-buffer candidate)))
          (should (and fresh (not (equal fresh sid))))
          (should (string-match-p draft (with-current-buffer candidate (agent-shell--input))))
          (should (eq candidate (agent-shell-studio-state--existing-agent-shell dir fresh 'studio-local-test)))))
      (should-not (agent-shell-studio-process-tests--restore "original"))
      (should (agent-shell-studio-state--existing-agent-shell wmt-root sid 'studio-local-test)))))

(ert-deftest agent-shell-studio-process/restore-cannot-resume-a-relocating-worker ()
  (skip-unless (fboundp 'agent-shell-initialized-p))
  (require 'agent-shell-studio-relocate)
  (agent-shell-studio-process-tests--with-worker
    (let* ((dir (expand-file-name "moved/" wmt-root))
           (buf (agent-shell-studio-process-tests--start wmt-root config))
           (id (agent-shell-session-id :shell-buffer buf)))
      (make-directory dir)
      (agent-shell-studio-state-save "busy")
      (with-current-buffer buf (agent-shell-studio-relocate dir))
      (should-error (agent-shell-studio-state-restore "busy") :type 'user-error)
      (agent-shell-studio-process-tests--wait (lambda () (not agent-shell-studio-relocate--job)))
      (should (agent-shell-studio-process-tests--restore "busy"))
      (let ((active (seq-filter
                     (lambda (shell)
                       (and (equal id (agent-shell-session-id :shell-buffer shell))
                            (agent-shell-studio-state--live-client (agent-shell-studio-compat--state shell))))
                     (agent-shell-buffers))))
        (should (= (length active) 1))
        (should (file-equal-p (buffer-local-value 'default-directory (car active)) dir))))))

(ert-deftest agent-shell-studio-process/cleanup-subscriber-cannot-lose-a-late-replacement-draft ()
  (skip-unless (fboundp 'agent-shell-initialized-p))
  (require 'agent-shell-studio-relocate)
  (dolist (compose '(nil t))
    (agent-shell-studio-process-tests--with-worker
      (with-temp-buffer
        (let* ((editor (current-buffer))
               (dir (expand-file-name "target/" wmt-root))
               (old (agent-shell-studio-process-tests--start wmt-root config))
               (hold (expand-file-name "hold-resume" dir))
               (draft "Inserted by a cleanup subscriber")
               candidate written)
          (make-directory dir)
          (write-region "" nil hold nil 'silent)
          (unwind-protect
              (progn
                (with-current-buffer old (agent-shell-studio-relocate dir))
                (agent-shell-studio-process-tests--wait
                 (lambda ()
                   (and (setq candidate (plist-get agent-shell-studio-relocate--job :new))
                        (agent-shell-studio-state--live-client (agent-shell-studio-compat--state candidate)))))
                (agent-shell-subscribe-to
                 :shell-buffer candidate :event 'clean-up
                 :on-event (lambda (_event)
                             (unless written
                               (with-current-buffer editor
                                 (let ((agent-shell-prefer-viewport-interaction compose))
                                   (save-window-excursion
                                     (setq written
                                           (map-elt (agent-shell-insert :text draft :no-focus (not compose)
                                                                        :shell-buffer candidate)
                                                    :buffer))))))))
                (agent-shell-studio-relocate-cancel)
                (should written)
                (should (buffer-live-p written))
                (should (buffer-live-p candidate))
                (should (eq written (if compose (agent-shell-studio-compat--viewport candidate) candidate)))
                (with-current-buffer written
                  (goto-char (point-min))
                  (should (search-forward draft nil t)))
                (should (buffer-live-p old))
                (should-not agent-shell-studio-relocate--job))
            (delete-file hold)))))))

(ert-deftest agent-shell-studio-process/late-upstream-insertion-survives-a-relocation ()
  (skip-unless (fboundp 'agent-shell-initialized-p))
  (require 'agent-shell-studio-relocate)
  (agent-shell-studio-process-tests--with-worker
    (let* ((dir (expand-file-name "target/" wmt-root))
           (buf (agent-shell-studio-process-tests--start wmt-root config))
           (draft "Keep this unsent message"))
      (make-directory dir)
      (with-current-buffer buf
        (agent-shell-studio-relocate dir)
        (should agent-shell-studio-relocate--job)
        (agent-shell-insert :text draft :no-focus t :shell-buffer buf))
      (agent-shell-studio-process-tests--wait (lambda () (not agent-shell-studio-relocate--job)))
      (should (buffer-live-p buf))
      (with-current-buffer buf
        (should-not buffer-read-only)
        (should (string-match-p (regexp-quote draft) (agent-shell--input))))
      (should-not (seq-some (lambda (shell)
                              (and (file-equal-p dir (buffer-local-value 'default-directory shell))
                                   (agent-shell-studio-state--live-client (agent-shell-studio-compat--state shell))))
                            (agent-shell-buffers))))))

(provide 'agent-shell-studio-process-tests)
;;; agent-shell-studio-process-tests.el ends here
