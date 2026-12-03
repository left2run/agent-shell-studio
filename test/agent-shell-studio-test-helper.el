;;; agent-shell-studio-test-helper.el --- Isolated ERT fixtures -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell-studio)

;; Fixtures build real repositories; tests that read their worktrees
;; turn this on themselves and wait for Git.
(setq agent-shell-studio-worktrees-enabled nil)

(defmacro wmt--deftest-with-tracking (name doc &rest body)
  "Define ERT test NAME with DOC and run BODY with Studio tracking enabled."
  (declare (indent 2))
  `(ert-deftest ,name ()
     ,doc
     (let ((previously-enabled agent-shell-studio-global-mode))
       (unwind-protect
           (progn (agent-shell-studio-global-mode 1) ,@body)
         (unless previously-enabled (agent-shell-studio-global-mode -1))))))

(defun wmt--positions (entries)
  "Flatten fixture ENTRIES into selectable workspace or child positions."
  (let (positions)
    (dolist (entry entries)
      (let* ((id (car entry))
             (fields (cdr entry))
             (children (agent-shell-studio--children fields)))
        (if (and children
                 (or (not agent-shell-studio-collapse-others)
                     (agent-shell-studio--workspace-row-selected-shell fields)
                     (agent-shell-studio--workspace-row-selected-p fields)))
            (dolist (buffer children) (push (cons id buffer) positions))
          (push (cons id nil) positions))))
    (nreverse positions)))

(defun wmt--workspace-record (id directory &rest properties)
  "Return a sidebar callback record for ID at DIRECTORY.
PROPERTIES override the default inherited layout and Magit component."
  (let ((record (list :id id
                      :directory (file-name-as-directory directory)
                      :layout :default
                      :agent-shells nil
                      :magit-directories (list (file-name-as-directory directory))
                      :terminal-directories nil)))
    (while properties
      (setq record (plist-put record (pop properties) (pop properties))))
    (let ((agents (plist-get record :agent-shells)))
      (setf (plist-get record :agent-shells)
            (mapcar (lambda (entry)
                      (if (plist-member entry :directory) entry
                        (append entry (list :directory (plist-get record :directory)))))
                    agents))
      (unless (plist-member record :selected-agent-ordinal)
        (setq record (plist-put record :selected-agent-ordinal (and agents 0))))
      (unless (plist-member record :selected-magit-directory)
        (setq record (plist-put record :selected-magit-directory (car (plist-get record :magit-directories))))))
    record))

(defun wmt--workspace-state (&optional workspaces default-layout)
  "Pack sidebar WORKSPACES and DEFAULT-LAYOUT as a Studio slot."
  (agent-shell-studio-state--slot-from-records
   workspaces (or default-layout '(left-right 70 (left-right 50 :agent-shell :editor)
                                               (top-bottom :magit :terminal)))))

(defmacro wmt--with-pane-layout (&rest body)
  "Run BODY in an isolated four-pane workspace with live fake components."
  (declare (indent 0) (debug t))
  `(let* ((wmt-dir (file-name-as-directory temporary-file-directory))
          (wmt-role-buffers
           (mapcar (lambda (role)
                     (cons role (generate-new-buffer
                                 (format " *wmt-pane-%s*" role))))
                   '(:agent-shell :editor :magit :terminal)))
          (wmt-cleanup (mapcar #'cdr wmt-role-buffers))
          (wmt-context (list :workspace-id "wmt:panes" :directory wmt-dir
                             :agent-buffer (alist-get :agent-shell
                                                      wmt-role-buffers)))
          (agent-shell-studio-state--hidden-roles (make-hash-table :test #'equal))
          (agent-shell-studio--last-shell (make-hash-table :test #'equal))
          (agent-shell-studio--fallback-context nil)
          (agent-shell-studio-state--last-editor-buffer
           (alist-get :editor wmt-role-buffers))
          (agent-shell-studio-state-layout-resolver-function nil)
          (agent-shell-studio-state-workspace-id-resolver-function nil)
          (agent-shell-studio-state-layout
           '(left-right 70 (left-right 50 :agent-shell :editor)
                        (top-bottom :magit :terminal)))
          (agent-shell-studio-state-side-panels nil)
          (window-min-width 1)
          (window-min-height 1))
     (unwind-protect
         (save-window-excursion
           (delete-other-windows)
           (with-current-buffer (alist-get :editor wmt-role-buffers)
             (setq-local buffer-file-name "/tmp/wmt-pane-editor.el"))
           (dolist (entry wmt-role-buffers)
             (with-current-buffer (cdr entry)
               (setq-local default-directory wmt-dir)))
           (cl-letf (((symbol-function 'agent-shell-studio-current-selection)
                      (lambda () wmt-context))
                     ((symbol-function 'agent-shell-studio-state--existing-magit)
                      (lambda (_dir)
                        (let ((buffer (alist-get :magit wmt-role-buffers)))
                          (and (buffer-live-p buffer) buffer))))
                     ((symbol-function 'agent-shell-studio-terminal-for-directory)
                      (lambda (_dir)
                        (let ((buffer (alist-get :terminal wmt-role-buffers)))
                          (and (buffer-live-p buffer) buffer))))
                     ((symbol-function 'agent-shell-studio-state--first-agent-shell-for-dir)
                      (lambda (_dir)
                        (let ((buffer (alist-get :agent-shell wmt-role-buffers)))
                          (and (buffer-live-p buffer) buffer))))
                     ((symbol-function 'agent-shell-studio-refresh) #'ignore))
             (agent-shell-studio-state-apply-layout
              wmt-dir (plist-get wmt-context :agent-buffer) nil
              (plist-get wmt-context :workspace-id))
             ,@body))
       (dolist (buffer wmt-cleanup)
         (when (buffer-live-p buffer)
           (kill-buffer buffer))))))

(defmacro wmt--with-git-repository (&rest body)
  "Run BODY in a temporary Git repository named by `wmt-root'."
  (declare (indent 0) (debug t))
  `(let* ((wmt-existing-buffers (buffer-list))
          ;; Real Magit buffers register global cleanup and naming behaviour.
          ;; Keep it out of later tests that use minimal fake Magit buffers.
          (kill-buffer-hook (copy-sequence kill-buffer-hook))
          (uniquify-list-buffers-directory-modes
           (copy-sequence uniquify-list-buffers-directory-modes))
          (wmt-root (file-name-as-directory
                    (file-truename (make-temp-file "wmt-repository-" t))))
          (default-directory wmt-root))
     (unwind-protect
         (save-window-excursion
           (should (zerop (call-process "git" nil nil nil "init" "--quiet")))
           ,@body)
       (dolist (buffer (buffer-list))
         (when (and (not (memq buffer wmt-existing-buffers))
                    (string-prefix-p
                     wmt-root (buffer-local-value 'default-directory buffer)))
           (kill-buffer buffer)))
       (delete-directory wmt-root t))))

(defmacro wmt--with-paced-restore (records &rest body)
  "Run BODY with a restore queue for RECORDS and fake component constructors.
Queue steps are advanced explicitly; Agent Shell readiness and event
subscriptions use the real public APIs.  No agents or terminals are spawned."
  (declare (indent 1) (debug (form body)))
  `(let* ((wmt-state (wmt--workspace-state ,records))
          (wmt-records (agent-shell-studio-state--restore-records wmt-state))
          (wmt-already-enabled agent-shell-studio-global-mode)
          wmt-buffers wmt-calls wmt-placed wmt-layouts
          (agent-shell-studio-state--restore-job nil)
          (agent-shell-studio-state--last-slot nil)
          (agent-shell-studio-state-layout agent-shell-studio-state-layout)
          (agent-shell-studio-state--layout-preset-index 0)
          (agent-shell-studio-state--hidden-roles (make-hash-table :test #'equal))
          (agent-shell-studio-state-restore-applies-layout t)
          (agent-shell-studio-state-restore-workspaces-begin-function nil)
          (agent-shell-studio-state-restore-shell-function
           (lambda (id buffer ordinal)
             (push (list id buffer ordinal) wmt-placed)))
          (agent-shell-studio-state-restore-selection-function
           (lambda (workspaces)
             (should (equal workspaces wmt-records))
             (list :workspace-id (plist-get (car workspaces) :id)
                   :directory (plist-get (car workspaces) :directory)
                   :agent-buffer (car (last wmt-buffers))))))
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell-studio-state--read)
                    (lambda (_slot) wmt-state))
                   ((symbol-function 'agent-shell-studio-state--dir-live-p)
                    (lambda (_dir) t))
                   ((symbol-function 'agent-shell-studio--ensure-enabled) #'ignore)
                   ((symbol-function 'agent-shell-studio-agent--ensure-turn-timing) #'ignore)
                   ((symbol-function 'agent-shell-studio-state--restore-schedule) #'ignore)
                   ((symbol-function 'agent-shell-studio-state--restore-refresh) #'ignore)
                   ((symbol-function 'agent-shell-buffers)
                    (lambda () (seq-filter #'buffer-live-p wmt-buffers)))
                   ((symbol-function 'agent-shell-studio-state--config-for-id)
                    (lambda (_id) '((:identifier . codex))))
                   ((symbol-function 'agent-shell--start)
                    (lambda (&rest args)
                      (let ((sid (plist-get args :session-id)))
                        (push (list :agent-shell sid) wmt-calls)
                        (let ((buffer (wmt--make-restoring-shell
                                       default-directory sid)))
                          (push buffer wmt-buffers)
                          buffer))))
                   ;; Fixture directories are not Git checkouts.
                   ((symbol-function 'agent-shell-studio-state--family-checkout) (lambda (dir _family) dir))
                   ((symbol-function 'agent-shell-studio-state--restore-magit-for-dir)
                    (lambda (dir) (push (list :magit dir) wmt-calls)))
                   ((symbol-function 'agent-shell-studio-state--restore-terminal-for-dir)
                    (lambda (dir) (push (list :terminal dir) wmt-calls)))
                   ((symbol-function 'agent-shell-studio-state--apply-context)
                    (lambda (&rest args) (push args wmt-layouts))))
           (unless wmt-already-enabled (agent-shell-studio-global-mode 1))
           ,@body)
       (when agent-shell-studio-state--restore-job
         (agent-shell-studio-state-restore-cancel))
       (unless wmt-already-enabled (agent-shell-studio-global-mode -1))
       (wmt--kill-shell-buffers wmt-buffers))))

(defun wmt--make-restoring-shell (dir session-id)
  "Return a shell at DIR loading SESSION-ID with a private inert ACP pipe."
  (let ((buffer (wmt--make-shell-buffer " *wmt-paced-shell*" dir)))
    (with-current-buffer buffer
      (setq major-mode 'agent-shell-mode)
      ;; Subscriptions and session state must never share mutable cells.
      (setq-local agent-shell--state
                  (list (cons :buffer buffer) (list :event-subscriptions)
                        (list :init-finished) (cons :resume-session-id session-id)
                        (list :agent-config (cons :identifier 'codex))
                        (list :session (list :id))
                        (list :client
                              (cons :process (make-pipe-process :name "wmt-acp"
                                                               :buffer buffer :noquery t))))))
    buffer))

(defun wmt--restore-event (buffer event)
  "Deliver EVENT after simulating the initialisation pipeline's state update."
  (with-current-buffer buffer
    (pcase (map-elt event :event)
      ('init-finished
       (unless (map-nested-elt agent-shell--state '(:session :id))
         (setf (map-elt agent-shell--state :session)
               (list (cons :id (or (map-elt agent-shell--state :resume-session-id) "fresh")))))
       (setf (map-elt agent-shell--state :init-finished) t))
      ((or 'init-started 'clean-up)
       (setf (map-elt agent-shell--state :init-finished) nil)))
    (agent-shell--emit-event :event (map-elt event :event)
                            :data (map-elt event :data))))

(defun wmt--entries ()
  "Project a: selected (2 shells); b: shell-less; c: unselected (1 shell)."
  (cl-flet ((shell (id) (agent-shell-studio--make-shell-row
                         :buffer id :name (symbol-name id)
                         :status "Ready" :mode "Auto" :model "Opus")))
    (list (cons "~/a/" (agent-shell-studio--make-workspace-row
                        :shells (list (shell 's1) (shell 's2)) :selected-shell 's1 :selected-p t))
          (cons "~/b/" (agent-shell-studio--make-workspace-row))
          (cons "~/c/" (agent-shell-studio--make-workspace-row :shells (list (shell 's3)))))))

(defun wmt--make-shell-buffer (name dir &optional temporary)
  "Create a test shell buffer NAME rooted at DIR.
When TEMPORARY is non-nil, register it as a temporary Studio shell."
  (let ((buf (generate-new-buffer name)))
    (with-current-buffer buf
      (setq-local default-directory (file-name-as-directory dir)))
    (when temporary
      (agent-shell-studio--register-temporary-shell buf))
    buf))

(defun wmt--set-shell-session (buffer config-id session-id &optional label)
  "Give BUFFER a serialisable Agent Shell CONFIG-ID, SESSION-ID and LABEL."
  (with-current-buffer buffer
    (setq-local agent-shell--state
                `((:event-subscriptions)
                  (:agent-config . ((:identifier . ,config-id)))
                  (:session . ((:id . ,session-id)))))
    (setq-local agent-shell-studio-agent--label label))
  buffer)

(defun wmt--kill-shell-buffers (buffers)
  "Kill every live test shell in BUFFERS."
  (dolist (buf buffers)
    (when (buffer-live-p buf)
      (kill-buffer buf))))

(defmacro wmt--with-send-layout (&rest body)
  "Run BODY with a source editor and an isolated layout agent.
Hide fixture buffers from live managers and suppress transcript prompts
through cleanup, including when BODY signals or quits."
  (declare (indent 0) (debug t))
  `(let ((source (generate-new-buffer " *wmt-send-source*"))
         (target (generate-new-buffer " *wmt-send-target*"))
         (source-dir (make-temp-file "wmt-send-source-" t))
         (target-dir (make-temp-file "wmt-send-target-" t))
         (wmt-shell-buffers (symbol-function 'agent-shell-buffers))
         (shell-maker-prompt-before-killing-buffer nil)
         (current-prefix-arg nil)
         (agent-shell-cwd-function nil)
         (agent-shell-prefer-viewport-interaction nil))
     (cl-letf (((symbol-function 'agent-shell-buffers)
                (lambda ()
                  (seq-remove (lambda (buffer) (memq buffer (list source target)))
                              (funcall wmt-shell-buffers)))))
       (unwind-protect
           (progn
             (with-current-buffer source
               (setq-local default-directory (file-name-as-directory source-dir)))
             (with-current-buffer target
               (setq-local major-mode 'agent-shell-mode)
               (setq-local agent-shell--state (make-hash-table :test #'eq))
               (setq-local default-directory (file-name-as-directory target-dir)))
             (cl-letf (((symbol-function 'agent-shell-studio-state--layout-agent-shell-buffer)
                        (lambda () target)))
               (with-current-buffer source
                 ,@body)))
         (dolist (buffer (list source target))
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (set-buffer-modified-p nil)
               (kill-buffer buffer))))
         (delete-directory source-dir t)
         (delete-directory target-dir t)))))

(defmacro wmt--with-layout-role-windows (windows &rest body)
  "Run BODY against controlled WINDOWS without changing the live frame.
Each entry is (ID :buffer BUFFER :role ROLE :side SIDE).  Calls for the
selected frame's non-minibuffer windows use these entries; other window
queries keep their real implementations."
  (declare (indent 1) (debug (form body)))
  `(let ((wmt-role-windows ,windows)
         (wmt-role-frame (selected-frame))
         (wmt-window-list (symbol-function 'window-list))
         (wmt-window-buffer (symbol-function 'window-buffer))
         (wmt-window-parameter (symbol-function 'window-parameter)))
     (cl-letf (((symbol-function 'window-list)
                (lambda (&optional frame minibuffer window)
                  (if (and (eq frame wmt-role-frame)
                           (eq minibuffer 'no-minibuf)
                           (null window))
                      (mapcar #'car wmt-role-windows)
                    (funcall wmt-window-list frame minibuffer window))))
               ((symbol-function 'window-buffer)
                (lambda (&optional window)
                  (if-let* ((entry (assq window wmt-role-windows)))
                      (plist-get (cdr entry) :buffer)
                    (funcall wmt-window-buffer window))))
               ((symbol-function 'window-parameter)
                (lambda (window parameter)
                  (if-let* ((entry (assq window wmt-role-windows)))
                      (pcase parameter
                        ('agent-shell-studio-layout-role (plist-get (cdr entry) :role))
                        ('window-side (plist-get (cdr entry) :side)))
                    (funcall wmt-window-parameter window parameter))))
               ((symbol-function 'agent-shell-studio-refresh) #'ignore))
       ,@body)))


(provide 'agent-shell-studio-test-helper)
;;; agent-shell-studio-test-helper.el ends here
