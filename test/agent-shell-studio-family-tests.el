;;; agent-shell-studio-family-tests.el --- Repository-family behaviour -*- lexical-binding: t; -*-

(require 'agent-shell-studio-test-helper)

(defun wmft--git (directory &rest args)
  "Run Git ARGS in DIRECTORY, failing with its diagnostic."
  (let ((default-directory directory))
    (with-temp-buffer
      (let ((code (apply #'call-process "git" nil t nil args)))
        (unless (zerop code) (ert-fail (buffer-string)))))))

(defmacro wmft--with-family (&rest body)
  "Run BODY with a real repository, two linked checkouts and live buffers."
  (declare (indent 0) (debug t))
  `(let* ((root (file-name-as-directory (file-truename (make-temp-file "wmft-" t))))
          (main (concat root "main/")) (wt (concat root "linked/"))
          (wt2 (concat root "second/"))
          (agent-shell-studio-buffer-name " *wmft-manager*")
          (manager (get-buffer-create agent-shell-studio-buffer-name))
          (agent-shell-studio--last-shell (make-hash-table :test #'equal))
          (agent-shell-studio--last-magit (make-hash-table :test #'equal))
          (agent-shell-studio--magit-order (make-hash-table :test #'equal))
          (agent-shell-studio--checkout-order (make-hash-table :test #'equal))
          (agent-shell-studio--checkout-order-next 0)
          (agent-shell-studio--known-families (make-hash-table :test #'equal))
          (agent-shell-studio--shell-order (make-hash-table :test #'eq))
          (agent-shell-studio--shell-order-next 0)
          (agent-shell-studio--project-order (make-hash-table :test #'equal))
          (agent-shell-studio--project-order-next 0)
          (agent-shell-studio--layout-overrides (make-hash-table :test #'equal))
          (agent-shell-studio--magit-fields-cache (make-hash-table :test #'equal))
          (agent-shell-studio-state--hidden-roles (make-hash-table :test #'equal))
          (agent-shell-studio-state-side-panels nil)
          (agent-shell-studio-state-layout '(left-right 70 (left-right :agent-shell :editor)
                                                 (top-bottom :magit :terminal)))
          (window-persistent-parameters (cons '(agent-shell-studio-layout-role . t)
                                               window-persistent-parameters))
          (window-min-width 1) (window-min-height 1)
          buffers a b c g h editor terminal)
     (unwind-protect
         (save-window-excursion
           (make-directory main)
           (wmft--git main "init" "--quiet")
           (wmft--git main "-c" "user.name=Test" "-c" "user.email=test@example.invalid"
                      "-c" "commit.gpgsign=false" "commit" "--quiet" "--allow-empty" "-m" "initial")
           (wmft--git main "worktree" "add" "--quiet" "-b" "linked" wt)
           (wmft--git main "worktree" "add" "--quiet" "-b" "second" wt2)
           (setq a (wmt--set-shell-session (wmt--make-shell-buffer " *wmft-a*" main)
                                           'codex "main-chat" "Main title")
                 b (wmt--set-shell-session (wmt--make-shell-buffer " *wmft-b*" wt)
                                           'codex "linked-chat" "Linked title")
                 c (wmt--set-shell-session (wmt--make-shell-buffer " *wmft-c*" wt)
                                           'codex "linked-chat-2" "Another title")
                 g (wmt--make-shell-buffer " *wmft-main-git*" main)
                 h (wmt--make-shell-buffer " *wmft-linked-git*" wt)
                 editor (generate-new-buffer " *wmft-editor*")
                 terminal (generate-new-buffer " *wmft-terminal*")
                 buffers (list a b c g h editor terminal manager))
           (dolist (buffer (list a b c))
             (with-current-buffer buffer (setq major-mode 'agent-shell-mode)))
           (dolist (buffer (list g h))
             (with-current-buffer buffer (setq major-mode 'magit-status-mode)))
           (with-current-buffer editor (setq buffer-file-name (concat main "file.txt")))
           (cl-letf (((symbol-function 'agent-shell-buffers) (lambda (&rest _) (list b a c)))
                     ((symbol-function 'agent-shell-studio--shell-fields)
                      (lambda (buf)
                        (agent-shell-studio--make-shell-row :buffer buf :name (buffer-name buf)
                         :status (propertize "Ready" 'face 'success) :mode "default" :model "model"
                         :permissions "-"
                         :label (buffer-local-value 'agent-shell-studio-agent--label buf))))
                     ((symbol-function 'agent-shell-studio--magit-fields)
                      (lambda (_dir buf) (list (if (eq buf g) "main" "linked") "Clean" 'success "")))
                     ((symbol-function 'agent-shell-studio-terminal-for-directory) (lambda (_dir) terminal))
                     ((symbol-function 'agent-shell-studio-state--editor-buffer) (lambda () editor)))
             (with-current-buffer manager
               (setq agent-shell-studio-card--selected-id main
                     agent-shell-studio--selected-shell a)
               ,@body)))
       (dolist (buffer buffers)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (setq-local kill-buffer-hook nil kill-buffer-query-functions nil)
             (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (when (buffer-live-p manager) (kill-buffer manager))
       (delete-directory root t))))

(ert-deftest agent-shell-studio-family/fixture-restores-existing-window-role ()
  (let* ((window (selected-window))
         (original (window-parameter window 'agent-shell-studio-layout-role)))
    (unwind-protect
        (dolist (before '(nil :editor))
          (set-window-parameter window 'agent-shell-studio-layout-role before)
          (wmft--with-family
            (set-window-parameter window 'agent-shell-studio-layout-role :agent-shell))
          (should (eq before (window-parameter window 'agent-shell-studio-layout-role))))
      (set-window-parameter window 'agent-shell-studio-layout-role original))))

(ert-deftest agent-shell-studio-family/fixture-preserves-global-kill-hooks ()
  (let ((kill-buffer-hook (cons #'ignore kill-buffer-hook)))
    (wmft--with-family nil)
    (should (memq #'ignore kill-buffer-hook))))

(ert-deftest workspace-family/groups-real-worktrees-main-first ()
  "Splitting linked checkouts into separate cards loses family identity."
  (wmft--with-family
    (let ((entries (agent-shell-studio--entries)))
      (should (= (length entries) 1))
      (should (equal (caar entries) main))
      (should (equal (mapcar #'agent-shell-studio--shell-row-buffer
                            (agent-shell-studio--workspace-row-shells (cdar entries)))
                     (list a b c)))
      (setq agent-shell-studio-card--entries entries)
      (should (equal (mapcar #'cdr (wmt--positions entries))
                     (list a b c g h))))))

(ert-deftest agent-shell-studio-family/only-agents-reach-the-membership-provider ()
  (wmft--with-family
    (let ((agent-shell-studio-shell-workspaces-functions
           (list (lambda (buf)
                   (unless (provided-mode-derived-p (buffer-local-value 'major-mode buf)
                                                    'agent-shell-mode)
                     (ert-fail (list 'not-an-agent buf)))
                   (when (eq buf b) (list main wt2))))))
      (let ((children (agent-shell-studio--workspace-row-magits (cdr (assoc main (agent-shell-studio--entries))))))
        (should (equal (mapcar (lambda (child) (aref child 5)) children) (list main wt)))))))

(ert-deftest agent-shell-studio-family/own-membership-preserves-linked-launch-directory ()
  (wmft--with-family
    (let* ((other (concat root "other/"))
           (actual (concat wt "src/"))
           (agent-shell-studio-shell-workspaces-functions
            (list (lambda (buf) (when (eq buf b) (list main other))))))
      (make-directory other)
      (make-directory actual)
      (with-current-buffer b (setq default-directory actual))
      (should (equal (agent-shell-studio-shell-workspace-ids b) (list main other)))
      (should (equal (agent-shell-studio--buffer-dir b main) actual))
      (should (equal (agent-shell-studio--checkout b main) wt))
      (should (equal (agent-shell-studio--checkout b other) other))
      (should (equal (agent-shell-studio--checkout h main) wt)))))

(ert-deftest agent-shell-studio-family/remote-home-membership-keeps-its-spelling ()
  (let ((remote "/ssh:studio.invalid:~/project/")
        (agent-shell-studio-shell-workspaces-functions nil))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode default-directory remote)
      (cl-letf (((symbol-function 'tramp-maybe-open-connection)
                 (lambda (&rest _) (ert-fail "Remote discovery attempted a connection"))))
        (should (equal (agent-shell-studio-shell-workspace-ids (current-buffer)) (list remote)))
        (should (equal (agent-shell-studio--checkout (current-buffer) remote) remote))
        (should (equal (agent-shell-studio--canonical-dir remote) remote))))))

(ert-deftest agent-shell-studio-family/warm-collection-bounds-directory-lookups ()
  (wmft--with-family
    (agent-shell-studio--entries)
    (let ((resolve (symbol-function 'agent-shell-studio-repository--canonical-directory))
          (main-lookups 0))
      (cl-letf (((symbol-function 'agent-shell-studio-repository--git)
                 (lambda (&rest _) (ert-fail "Idle collection spawned Git")))
                ((symbol-function 'agent-shell-studio-repository--canonical-directory)
                 (lambda (dir)
                   (when (equal dir main) (cl-incf main-lookups))
                   (funcall resolve dir))))
        (should (= 1 (length (agent-shell-studio--entries))))
        (should (<= main-lookups 1))))))

(ert-deftest workspace-family/agent-switch-preserves-other-windows ()
  "Changing a chat must not rebuild the layout or reset other pane points."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (delete-other-windows)
    (agent-shell-studio-state--layout-render (selected-window) agent-shell-studio-state-layout
                                 `((:agent-shell . ,a) (:editor . ,editor)
                                   (:magit . ,g) (:terminal . ,terminal)))
    (let* ((windows (window-list nil 'no-minibuf))
           (agent-window (agent-shell-studio-state--layout-window-for-role :agent-shell))
           (other-windows (delq agent-window (copy-sequence windows))))
      (dolist (window other-windows)
        (with-current-buffer (window-buffer window) (insert "one\ntwo\nthree\n"))
        (set-window-point window 6))
      (let ((snapshots (mapcar (lambda (window) (list window (window-buffer window)
                                                     (window-point window))) other-windows)))
        (agent-shell-studio--select main b)
        (should (equal windows (window-list nil 'no-minibuf)))
        (should (eq (window-buffer agent-window) b))
        (dolist (snapshot snapshots)
          (should (eq (window-buffer (car snapshot)) (nth 1 snapshot)))
          (should (= (window-point (car snapshot)) (nth 2 snapshot))))))))

(ert-deftest workspace-family/magit-switch-preserves-agent-and-hidden-pane ()
  "Git child selection must not become the Agent selection or show hidden roles."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (delete-other-windows)
    (agent-shell-studio-state--layout-render (selected-window) agent-shell-studio-state-layout
                                 `((:agent-shell . ,b) (:editor . ,editor)
                                   (:magit . ,g) (:terminal . ,terminal)))
    (setq agent-shell-studio--selected-shell b)
    (let ((windows (window-list nil 'no-minibuf))
          (agent-window (agent-shell-studio-state--layout-window-for-role :agent-shell))
          (git-window (agent-shell-studio-state--layout-window-for-role :magit)))
      (agent-shell-studio--select main h)
      (should (eq agent-shell-studio--selected-shell b))
      (should (eq (window-buffer agent-window) b))
      (should (eq (window-buffer git-window) h))
      (should (equal windows (window-list nil 'no-minibuf)))
      (agent-shell-studio-state-set-role-hidden main :magit t)
      (delete-window git-window)
      (agent-shell-studio--select main g)
      (should-not (agent-shell-studio-state--layout-window-for-role :magit))
      (should (eq (window-buffer agent-window) b)))))

(ert-deftest workspace-family/layout-explicit-nil-suppresses-lookup ()
  "An explicitly absent role must not be resurrected by directory lookup."
  (wmft--with-family
    (agent-shell-studio-state-apply-layout main a '(left-right :agent-shell :magit) main
                               `((:agent-shell . nil) (:magit . ,h)))
    (should-not (agent-shell-studio-state--layout-window-for-role :agent-shell))
    (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :magit)) h))))

(ert-deftest workspace-family/save-retains-cwds-and-selected-filtered-ordinal ()
  "Dropping an incomplete chat must not corrupt the selected serialised ordinal."
  (wmft--with-family
    (with-current-buffer a (setq agent-shell--state nil))
    (let* ((descriptor (list :id main :directory main :layout :default
                             :agent-buffers (list a b c) :terminal-directories nil
                             :magit-buffers (list g h) :selected-agent c :selected-magit h))
           (saved (agent-shell-studio-state--serialize-workspace descriptor)))
      (should (equal (plist-get saved :magit-directories) (list wt)))
      (should (equal (plist-get saved :selected-magit-directory) wt))
      (should (= (plist-get saved :selected-agent-ordinal) 1))
      (should (equal (mapcar (lambda (entry) (plist-get entry :directory))
                             (plist-get saved :agent-shells)) (list wt wt)))
      (should (agent-shell-studio-state-validate (wmt--workspace-state (list saved)))))))

(ert-deftest workspace-family/restore-skips-only-missing-checkout ()
  "One deleted checkout must not discard valid siblings or renumber saved Agents."
  (wmft--with-family
    (let* ((missing (concat root "gone/"))
           (record (wmt--workspace-record
                    main main :magit-directories (list wt)
                    :selected-magit-directory wt :selected-agent-ordinal 1
                    :agent-shells (list (list :config-id 'codex :session-id "gone" :directory missing)
                                        (list :config-id 'codex :session-id "linked" :directory wt))))
           (tasks (agent-shell-studio-state--restore-tasks (list record))))
      ;; One Magit task for the selected checkout, then the surviving Agent.
      (should (= (length tasks) 2))
      (should (equal (mapcar (lambda (task) (plist-get task :directory)) tasks)
                     (list wt wt)))
      (should (equal (plist-get (car tasks) :candidates) (list wt main)))
      (should (= (plist-get (car (last tasks)) :ordinal) 1)))))

(defun wmft--magit-directory (buffer)
  "Return the canonical directory of Magit BUFFER."
  (agent-shell-studio-repository--canonical-directory (buffer-local-value 'default-directory buffer)))

(ert-deftest workspace-family/restore-falls-back-from-a-removed-worktree ()
  "A selected Git tab whose worktree is gone reopens Magit for the main checkout.
A new repository at the removed path is not mistaken for the family."
  (wmft--with-family
    (let* ((gone (concat root "gone/"))
           (family (agent-shell-studio--family-id main))
           (record (wmt--workspace-record family main :magit-directories (list gone)
                                          :selected-magit-directory gone))
           (tasks (agent-shell-studio-state--restore-tasks (list record)))
           (task (car tasks))
           (restore (lambda (live)
                      (let ((buffer (agent-shell-studio-state--restore-magit gone live family)))
                        (push buffer buffers)
                        buffer))))
      (should (= (length tasks) 1))
      (should (equal (plist-get task :directory) gone))
      (should (equal (plist-get task :candidates) (list gone family)))
      (should (equal (wmft--magit-directory (funcall restore (list main))) main))
      ;; An unrelated repository now at the removed worktree's path.
      (make-directory gone)
      (wmft--git gone "init" "--quiet")
      (should (equal (wmft--magit-directory (funcall restore (list gone main))) main))
      (should-error (agent-shell-studio-state--restore-magit gone (list gone) family))
      ;; Outside Git there is no checkout and no worktree to fall back to.
      (should-error (agent-shell-studio-state--restore-magit gone (list root) family))
      ;; Cancellation is not a missing checkout: it stops the step.
      (cl-letf (((symbol-function 'agent-shell-studio-state--restore-magit-for-dir)
                 (lambda (_dir) (user-error "Restore cancelled before starting the component"))))
        (should-error (agent-shell-studio-state--restore-magit gone (list wt main) family)
                      :type 'user-error))
      ;; Without any surviving directory the task is not queued at all.
      (should-not (agent-shell-studio-state--restore-tasks
                   (list (wmt--workspace-record (concat root "none/") (concat root "none/")
                                                :magit-directories (list (concat root "none/"))
                                                :selected-magit-directory (concat root "none/"))))))))

(ert-deftest workspace-family/restore-uses-a-worktree-of-a-bare-repository ()
  "A family without a main checkout reopens Magit in a surviving worktree.
Magit itself accepts the bare directory, which has no working tree."
  (let* ((root (file-name-as-directory (file-truename (make-temp-file "wmft-bare-" t))))
         (bare (concat root "repo.git/"))
         (one (concat root "one/"))
         (two (concat root "two/"))
         buffer)
    (unwind-protect
        (progn
          (should (zerop (call-process "git" nil nil nil "init" "-q" "--bare" bare)))
          (unless (and (zerop (call-process "git" nil nil nil "-C" bare "worktree" "add" "-q"
                                            "--orphan" "-b" "one" one))
                       (zerop (call-process "git" nil nil nil "-C" bare "worktree" "add" "-q"
                                            "--orphan" "-b" "two" two)))
            (ert-skip "Git lacks unborn worktree support"))
          (let ((family (plist-get (agent-shell-studio-repository-context two) :id)))
            (should (equal family (agent-shell-studio-repository--canonical-directory bare)))
            (delete-directory two t)
            (should (equal (agent-shell-studio-state--first-worktree bare)
                           (agent-shell-studio-repository--canonical-directory one)))
            (setq buffer (agent-shell-studio-state--restore-magit two (list bare) family))
            (should (equal (wmft--magit-directory buffer)
                           (agent-shell-studio-repository--canonical-directory one)))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (delete-directory root t))))

(ert-deftest workspace-family/schema-rejects-malformed-records ()
  "Reject bad directories, ordinals and duplicate keys."
  (dolist (properties '((:magit-directories ("/tmp/" . bad))
                        (:magit-directories ("/tmp/" "/tmp/"))
                        (:selected-agent-ordinal -1)
                        (:selected-agent-ordinal 1)
                        (:selected-magit-directory 4)
                        (:unknown nil)))
    (should-error (agent-shell-studio-state-validate
                   (wmt--workspace-state (list (apply #'wmt--workspace-record "/tmp/" "/tmp/" properties))))))
  (should-error (wmt--workspace-state
                 (list (append (wmt--workspace-record "/tmp/" "/tmp/") '(:magit-directories nil))))))

(ert-deftest workspace-family/switching-families-remembers-both-roles ()
  "A family must restore Agent and Git buffers chosen from different checkouts."
  (wmft--with-family
    (let* ((other-dir (concat root "other/"))
           (other (wmt--make-shell-buffer " *wmft-other*" other-dir)))
      (make-directory other-dir)
      (push other buffers)
      (with-current-buffer other (setq major-mode 'magit-status-mode))
      (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
      (agent-shell-studio--select main b t)
      (agent-shell-studio--select main g t)
      (agent-shell-studio--select other-dir nil)
      (agent-shell-studio--select main nil)
      (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :agent-shell)) b))
      (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :magit)) g))
      (let ((context (agent-shell-studio-current-selection)))
        (should (equal (plist-get context :directory) main))
        (should (eq (alist-get :agent-shell (plist-get context :role-buffers)) b))
        (should (eq (alist-get :magit (plist-get context :role-buffers)) g))))))

(ert-deftest workspace-family/dead-magit-falls-back-without-changing-agent ()
  "Losing the selected Git child falls back only within the Git role."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (agent-shell-studio--select main c t)
    (agent-shell-studio--select main h t)
    (kill-buffer h)
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (agent-shell-studio--apply-layout main agent-shell-studio--selected-shell)
    (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :agent-shell)) c))
    (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :magit)) g))))

(ert-deftest workspace-family/keyboard-and-jump-reach-every-git-child ()
  "Both navigation surfaces expose each checkout without coupling Agent selection."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries)
          agent-shell-studio--navigation-level 'shells)
    (agent-shell-studio--select main c t)
    (agent-shell-studio-next)
    (should (eq agent-shell-studio--selected-shell c))
    (should (eq (cdr (agent-shell-studio--navigation-target)) g))
    (agent-shell-studio-next)
    (should (eq (cdr (agent-shell-studio--navigation-target)) h))
    (let ((targets (mapcar (lambda (row) (map-elt row :child)) (agent-shell-studio--jump-rows))))
      (dolist (child (list a b c g h)) (should (memq child targets))))))

(ert-deftest workspace-family/render-three-agent-rows ()
  "Agent tabs show checkout and state, the title, then branch and icon."
  (wmft--with-family
    (cl-letf (((symbol-function 'agent-shell-studio-agent--agent-icon) (lambda (_) '("I" . 1))))
      (let* ((entry (cdr (assoc main (agent-shell-studio--entries))))
             (agent-shell-studio--render-magits (agent-shell-studio--workspace-row-magits entry)))
        (let* ((fields (agent-shell-studio--shell-fields b)))
          (aset fields 5 "2")
          (let ((rows (agent-shell-studio--subtab-content-specs fields 55)))
            (should (= (length rows) 3))
            (should (equal (substring-no-properties (caar rows)) "linked"))
            (should (string-match-p "Review (2)" (cadar rows)))
            (should (equal (substring-no-properties (car (nth 1 rows))) "Linked title"))
            (should (string-empty-p (cadr (nth 1 rows))))
            (should (string-suffix-p "linked" (car (nth 2 rows))))
            (should (equal (cadr (nth 2 rows)) "I"))
            (should-not (string-match-p "model" (format "%S" rows)))))))))

(ert-deftest workspace-family/checkout-labels-match-for-agents-and-git ()
  "Sibling checkouts use names; other parents retain paths in both child types."
  (wmft--with-family
    (let ((outside (concat root "elsewhere/linked/"))
          (nested (concat main ".worktrees/nested/"))
          (plain (concat root "not-a-repo/")))
      (make-directory (file-name-directory (directory-file-name outside)) t)
      (wmft--git main "worktree" "add" "--quiet" "-b" "outside" outside)
      (wmft--git main "worktree" "add" "--quiet" "-b" "nested" nested)
      (make-directory plain t)
      (cl-letf (((symbol-function 'agent-shell-studio--folder-icon) (lambda (&rest _) nil))
                ((symbol-function 'agent-shell-studio-git--git-icon) (lambda (&optional _) nil))
                ((symbol-function 'agent-shell-studio-agent--agent-icon) (lambda (_) '("" . 0)))
                ((symbol-function 'agent-shell-studio-agent--get-context-usage) (lambda (_) nil)))
        (dolist (sample (list (list main "main") (list wt "linked")
                              (list outside outside) (list nested nested) (list plain plain)))
          (let* ((checkout (car sample))
                 (expected (cadr sample))
                 (subdir (concat checkout "src/")))
            (make-directory subdir t)
            (with-temp-buffer
              ;; Agent shells can start below a checkout's root.
              (setq default-directory (if (equal checkout plain) plain subdir))
              (let* ((shell (agent-shell-studio--make-shell-row :buffer (current-buffer) :name "shell"
                             :status (propertize "Ready" 'face 'success) :mode "Auto" :model "Model"
                             :permissions "-"))
                     (agent-row (car (agent-shell-studio--subtab-content-specs shell 260)))
                     (git-fields (agent-shell-studio--make-git-row :buffer (current-buffer)
                                  :branch "main" :status "Clean" :face 'success :divergence ""
                                  :checkout checkout))
                     (git-row (car (agent-shell-studio--git-header-rows checkout git-fields 260 t))))
                (should (equal (substring-no-properties (car agent-row)) expected))
                (should (equal (substring-no-properties (plist-get git-row :left)) expected))
                (should (eq (get-text-property 0 'face (car agent-row))
                            'agent-shell-studio-secondary-face))
                (should-not (get-text-property 0 'face (plist-get git-row :left)))))))
        (with-temp-buffer
          (setq default-directory outside)
          (let* ((shell (agent-shell-studio--make-shell-row :buffer (current-buffer) :name "shell"
                         :status (propertize "Ready" 'face 'success) :mode "Auto" :model "Model"
                         :permissions "2"))
                 (row (car (agent-shell-studio--subtab-content-specs shell 35)))
                 (git-row (car (agent-shell-studio--git-header-rows
                                outside (agent-shell-studio--make-git-row :buffer t :branch "main"
                                         :status "Clean" :face 'success :divergence "") 28 t))))
            (dolist (label (list (car row) (plist-get git-row :left)))
              (should (string-prefix-p "…" label))
              (should (string-suffix-p "/linked/" label)))
            (should (equal (substring-no-properties (cadr row)) "! Review (2)"))
            (should (<= (+ (string-width (car row)) (string-width (cadr row)) 1)
                        (agent-shell-studio--content-width 35)))))))))

(ert-deftest workspace-family/render-sections-count-and-independent-bands ()
  "Section labels count each kind of tab; each kind keeps its own selection."
  (wmft--with-family
    (cl-letf (((symbol-function 'agent-shell-studio-agent--agent-icon) (lambda (_) '("I" . 1))))
      (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
      (agent-shell-studio--select main b t)
      (agent-shell-studio--select main g t)
      (let* ((fields (cdr (assoc main (agent-shell-studio--entries))))
             (header (agent-shell-studio--header-rows main fields 51 t))
             (rows (agent-shell-studio--card-rows main fields 51))
             (text (mapconcat (lambda (row) (plist-get row :left)) rows "\n"))
             (agent-rows 0) (git-rows 0))
        ;; The name and agents' states, then the Git tabs and the path.
        (should (= (length header) 2))
        (should (string-match-p "\\`  main " (plist-get (car header) :left)))
        (should (string-match-p "/main  \\'" (plist-get (cadr header) :left)))
        (should-not (string-match-p "Clean" (plist-get (car header) :left)))
        (should (string-match-p "AGENTS · 3" text))
        (should (string-match-p "GIT · 2" text))
        (dolist (row rows)
          (let* ((left (plist-get row :left))
                 (agent (get-text-property 0 'agent-shell-studio-shell left))
                 (git (get-text-property 0 'agent-shell-studio-magit left)))
            (should (= (string-width left) 55))
            (when agent (should (eq (wmft--banded-p left) (eq agent b))))
            (when git (should (eq (wmft--banded-p left) (eq git g))))
            (when (eq agent b) (cl-incf agent-rows))
            (when (eq git g) (cl-incf git-rows))
            (when (string-match-p "AGENTS ·\\|GIT ·" left)
              (should (get-text-property 0 'agent-shell-studio-group-label left)))))
        (should (= agent-rows 3))
        (should (= git-rows 2))))))

(ert-deftest workspace-family/render-two-git-rows ()
  "Git rows show checkout and status, then branch and divergence."
  (with-temp-buffer
    (progn
      (cl-letf (((symbol-function 'agent-shell-studio-git--git-icon) (lambda (&optional _) nil)))
        (dolist (state '(("Clean" success) ("Modified" warning)
                         ("Rebasing" font-lock-keyword-face)
                         ("Merging" font-lock-keyword-face)
                         ("Cherry-pick" font-lock-keyword-face)))
          (dolist (width '(33 55))
            (dolist (selected '(nil t))
              (let* ((fields (agent-shell-studio--make-git-row :buffer (current-buffer) :branch "main"
                              :status (car state) :face (cadr state) :divergence "↑2 ↓3"
                              :checkout "~/project/"))
                     (rows (agent-shell-studio--sub-rows-for-magit fields selected width t))
                     (content-start (+ 2 (agent-shell-studio--child-indent)))
                     (status (concat "● " (car state)))
                     (first (plist-get (car rows) :left))
                     (second (plist-get (cadr rows) :left)))
                (should (= (length rows) 2))
                (dolist (text (list first second))
                  (should (= (string-width text) width))
                  (should (eq (get-text-property 0 'agent-shell-studio-magit text)
                              (current-buffer)))
                  (should (eq (wmft--banded-p text) selected)))
                (should (string-prefix-p "~/project/" (substring first content-start)))
                (should (string-match-p (concat (regexp-quote status) "  \\'") first))
                (should (string-prefix-p "main" (substring second content-start)))
                (should (string-match-p "↑2 ↓3  \\'" second))
                (let ((start (string-match (regexp-quote status) first)))
                  (dotimes (index (length status))
                    (unless (= index 1)
                      (should (equal (wmft--face-attribute first (+ start index) :foreground)
                                     (face-foreground (cadr state) nil t)))
                      (unless selected
                        (should-not (wmft--face-attribute
                                     first (+ start index) :background))))))))))))))

(wmt--deftest-with-tracking workspace-family/readiness-requires-completion-for-current-state
  "A prompt or prior state completion must never release a paced restore."
  (let ((buffer (wmt--make-restoring-shell "/tmp/" "pending")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-initialized-p) nil))
          (with-current-buffer buffer
            (dolist (event '(init-started prompt-ready session-restored))
              (agent-shell--emit-event :event event)
              (should-not (agent-shell-studio-state--agent-shell-ready-p buffer)))
            (agent-shell--emit-event :event 'init-finished)
            (should (agent-shell-studio-state--agent-shell-ready-p buffer))
            (setq agent-shell--state (copy-tree agent-shell--state))
            (should-not (agent-shell-studio-state--agent-shell-ready-p buffer))
            (agent-shell--emit-event :event 'init-finished)
            (should (agent-shell-studio-state--agent-shell-ready-p buffer))
            (agent-shell--emit-event :event 'clean-up)
            (should-not (agent-shell-studio-state--agent-shell-ready-p buffer))))
      (kill-buffer buffer))))

(ert-deftest workspace-family/focus-sync-preserves-opposite-selection ()
  "Focusing another Git pane updates only its role without reconstructing windows."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries)
          agent-shell-studio--selected-shell b)
    (delete-other-windows)
    (agent-shell-studio-state--layout-render (selected-window) agent-shell-studio-state-layout
                                 `((:agent-shell . ,b) (:editor . ,editor)
                                   (:magit . ,h) (:terminal . ,terminal)))
    (select-window (agent-shell-studio-state--layout-window-for-role :magit))
    (set-buffer manager)
    (let ((windows (window-list nil 'no-minibuf)))
      (agent-shell-studio--auto-select)
      (should (equal agent-shell-studio-card--selected-id main))
      (should (eq agent-shell-studio--selected-shell b))
      (should (eq (agent-shell-studio--selected-magit) h))
      (should (equal windows (window-list nil 'no-minibuf))))))

(ert-deftest workspace-family/layout-preset-keeps-selected-checkouts ()
  "Changing the global preset retains both independently selected checkout buffers."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (agent-shell-studio--select main b t)
    (agent-shell-studio--select main g t)
    (let ((agent-shell-studio-state-selection-function #'agent-shell-studio-current-selection)
          (agent-shell-studio-state-layout-presets '(("Pair" left-right :agent-shell :magit))))
      (agent-shell-studio-state-layout-set 0)
      (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :agent-shell)) b))
      (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :magit)) g)))))

(ert-deftest workspace-family/discovering-a-new-repository-keeps-live-preferences ()
  (wmft--with-family
    (let* ((repo (expand-file-name "new-repository/" root))
           (sub (expand-file-name "src/" repo)))
      (make-directory sub t)
      (should-not (agent-shell-studio-repository-context sub))
      (agent-shell-studio--entries)
      (puthash sub 1 agent-shell-studio--project-order)
      (puthash sub "Agent" agent-shell-studio--layout-overrides)
      (setq agent-shell-studio-card--selected-id sub)
      (should (zerop (call-process "git" nil nil nil "-C" repo "init" "--quiet")))
      (agent-shell-studio-repository-notice-checkout repo)
      (agent-shell-studio--entries)
      (should (equal agent-shell-studio-card--selected-id repo))
      (should (= (gethash repo agent-shell-studio--project-order) 1))
      (should (equal (gethash repo agent-shell-studio--layout-overrides) "Agent")))))

(ert-deftest workspace-family/prompt-recency-orders-agents-across-checkouts ()
  "Only submitted prompts promote Agent tabs, and saved slots retain that order."
  (wmft--with-family
    (let ((agent-shell-studio-agent-prompt-submitted-hook '(agent-shell-studio--record-prompt)))
      (cl-labels ((shells ()
                    (mapcar #'agent-shell-studio--shell-row-buffer
                            (agent-shell-studio--workspace-row-shells (cdar (agent-shell-studio--entries))))))
        (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
        (should (equal (shells) (list a b c)))
        (agent-shell-studio--select main c t)
        (with-current-buffer c
          (agent-shell-studio-agent--handle-turn-timing-event '((:event . prompt-ready))))
        (should (equal (shells) (list a b c)))
        (dolist (buffer (list c a b))
          (with-current-buffer buffer
            (agent-shell-studio-agent--handle-turn-timing-event '((:event . input-submitted)))
            (agent-shell-studio-agent--handle-turn-timing-event '((:event . turn-complete))))
          (should (eq (car (shells)) buffer)))
        (should (equal (shells) (list b a c)))
        (should (eq agent-shell-studio--selected-shell c))
        (let* ((saved (agent-shell-studio-state--serialize-workspaces (agent-shell-studio-capture-workspaces))))
          (agent-shell-studio-restore-workspaces-begin saved)
          (cl-loop for buffer in (list b a c) for ordinal from 0
                   do (agent-shell-studio-restore-shell main buffer ordinal))
          (should (equal (shells) (list b a c))))))))

(ert-deftest workspace-family/manual-magit-reorder-is-independent ()
  "Moving the main Git tab preserves Agent order, selections, focus and layout."
  (wmft--with-family
    (agent-shell-studio-mode)
    (agent-shell-studio--stop-refresh)
    (setq agent-shell-studio-card--selected-id main
          agent-shell-studio-card--entries (agent-shell-studio--entries))
    (agent-shell-studio--select main b t)
    (agent-shell-studio--apply-layout main b)
    (let ((windows (window-state-get))
          (selected-window (selected-window))
          (navigation agent-shell-studio--navigation-child))
      (agent-shell-studio-move-magit-down)
      (should (equal (mapcar #'agent-shell-studio--git-row-buffer
                            (agent-shell-studio--workspace-row-magits (cdar agent-shell-studio-card--entries)))
                     (list h g)))
      (should (equal (mapcar #'agent-shell-studio--shell-row-buffer
                            (agent-shell-studio--workspace-row-shells (cdar agent-shell-studio-card--entries)))
                     (list a b c)))
      (should (eq (agent-shell-studio--default-magit agent-shell-studio-card--entries main) g))
      (should (eq agent-shell-studio--selected-shell b))
      (should (eq agent-shell-studio--navigation-child navigation))
      (should (eq (selected-window) selected-window))
      (should (equal (window-state-get) windows))
      (with-current-buffer b (agent-shell-studio--record-prompt))
      (agent-shell-studio--resync)
      (should (equal (mapcar #'agent-shell-studio--shell-row-buffer
                            (agent-shell-studio--workspace-row-shells (cdar agent-shell-studio-card--entries)))
                     (list b a c)))
      (should (equal (mapcar #'agent-shell-studio--git-row-buffer
                            (agent-shell-studio--workspace-row-magits (cdar agent-shell-studio-card--entries)))
                     (list h g)))
      (agent-shell-studio-move-magit-up)
      (should (equal (mapcar #'agent-shell-studio--git-row-buffer
                            (agent-shell-studio--workspace-row-magits (cdar agent-shell-studio-card--entries)))
                     (list g h))))))

(ert-deftest workspace-family/manual-magit-reorder-boundaries-and-missing-role ()
  "Boundary moves are harmless; a missing Git role cannot move an Agent."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (agent-shell-studio-move-magit-up)
    (should-not (gethash main agent-shell-studio--magit-order))
    (agent-shell-studio--select main h t)
    (agent-shell-studio-move-magit-down)
    (should-not (gethash main agent-shell-studio--magit-order))
    (let* ((shells (agent-shell-studio--workspace-row-shells (cdar agent-shell-studio-card--entries)))
           (agent-shell-studio-card--entries
            (list (cons main (agent-shell-studio--make-workspace-row
                              :shells shells :selected-shell a :selected-p t)))))
      (should-error (agent-shell-studio-move-magit-up) :type 'user-error)
      (should (eq agent-shell-studio--selected-shell a)))))

(ert-deftest workspace-family/manual-magit-reorder-keeps-new-checkouts ()
  "New Git buffers follow manual order, which survives an MRU change."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (agent-shell-studio-move-magit-down)
    (let ((new (wmt--make-shell-buffer " *wmft-second-git*" wt2)))
      (push new buffers)
      (with-current-buffer new (setq major-mode 'magit-status-mode))
      (bury-buffer g)
      (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
      (should (equal (mapcar #'agent-shell-studio--git-row-buffer
                            (agent-shell-studio--workspace-row-magits (cdar agent-shell-studio-card--entries)))
                     (list h g new)))
      (should (equal (mapcar #'agent-shell-studio--shell-row-buffer
                            (agent-shell-studio--workspace-row-shells (cdar agent-shell-studio-card--entries)))
                     (list a b c))))))

(ert-deftest workspace-family/manual-magit-order-round-trips-state ()
  "A slot restores manual Git order independently of its one selected Git tab."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (agent-shell-studio--select main b t)
    (agent-shell-studio-move-magit-down)
    (let* ((agent-shell-studio-state-directory (concat root "slots/"))
           (records (agent-shell-studio-state--serialize-workspaces (agent-shell-studio-capture-workspaces))))
      (should (equal (plist-get (car records) :magit-directories) (list main)))
      (agent-shell-studio-state--write "order" (wmt--workspace-state records))
      (should (equal (plist-get (car (plist-get (agent-shell-studio-state--read "order") :workspaces))
                                :magit-directories)
                     (list main)))
      (clrhash agent-shell-studio--magit-order)
      (clrhash agent-shell-studio--last-magit)
      (clrhash agent-shell-studio--last-shell)
      (setq agent-shell-studio--selected-shell nil)
      (should (equal (mapcar #'agent-shell-studio--git-row-buffer
                            (agent-shell-studio--workspace-row-magits (cdar (agent-shell-studio--entries))))
                     (list g h)))
      (let ((saved (agent-shell-studio-state--restore-records
                    (agent-shell-studio-state--read "order"))))
        (agent-shell-studio-restore-workspaces-begin saved)
        (cl-loop for buffer in (list a b c) for ordinal from 0
                 do (agent-shell-studio-restore-shell main buffer ordinal))
        (agent-shell-studio-restore-selection saved)
        (should (equal (mapcar #'agent-shell-studio--git-row-buffer
                              (agent-shell-studio--workspace-row-magits (cdar agent-shell-studio-card--entries)))
                       (list h g)))
        (should (eq agent-shell-studio--selected-shell b))
        (should (eq (agent-shell-studio--default-magit agent-shell-studio-card--entries main) g)))
      ;; A slot without saved Git order restores defaults only for its own family.
      (puthash "unrelated" '("/keep/") agent-shell-studio--magit-order)
      (agent-shell-studio-restore-workspaces-begin (list (wmt--workspace-record main main)))
      (should-not (gethash main agent-shell-studio--magit-order))
      (should (equal (gethash "unrelated" agent-shell-studio--magit-order) '("/keep/"))))))

(ert-deftest workspace-family/capture-and-restore-independent-selections ()
  "The real manager callbacks round-trip chats and Git buffers in different checkouts."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (agent-shell-studio--select main c t)
    (agent-shell-studio--select main g t)
    (let* ((descriptors (agent-shell-studio-capture-workspaces))
           (saved (agent-shell-studio-state--serialize-workspaces descriptors)))
      (should (= (length saved) 1))
      (should (equal (plist-get (car saved) :directory) main))
      (should (= (plist-get (car saved) :selected-agent-ordinal) 2))
      (should (equal (plist-get (car saved) :selected-magit-directory) main))
      (clrhash agent-shell-studio--last-shell)
      (clrhash agent-shell-studio--last-magit)
      (setq agent-shell-studio--selected-shell nil)
      (agent-shell-studio-restore-workspaces-begin saved)
      (cl-loop for buffer in (list a b c) for ordinal from 0
               do (agent-shell-studio-restore-shell main buffer ordinal))
      (let ((context (agent-shell-studio-restore-selection saved)))
        (should (eq (plist-get context :agent-buffer) c))
        (should (eq (alist-get :magit (plist-get context :role-buffers)) g))))))

(ert-deftest workspace-family/remember-restore-selections-without-display ()
  (wmft--with-family
    (let ((saved (list (wmt--workspace-record main main :selected-agent-ordinal 0
                                             :selected-magit-directory wt)))
          (focus (selected-window))
          (before (current-window-configuration)))
      (agent-shell-studio-restore-workspaces-begin saved)
      (agent-shell-studio-restore-shell main a 0)
      (cl-letf (((symbol-function 'agent-shell-studio-card--refresh)
                 (lambda (&rest _) (ert-fail "Refreshed a sidebar while remembering selections"))))
        (agent-shell-studio-remember-selections saved))
      (should (eq (gethash main agent-shell-studio--last-magit) h))
      (should (eq (gethash main agent-shell-studio--last-shell) a))
      (should (eq focus (selected-window)))
      (should (compare-window-configurations before (current-window-configuration))))))

(ert-deftest workspace-family/standalone-capture-saves-one-record-per-git-family ()
  (wmft--with-family
    (let* ((agent-shell-studio-state-capture-workspaces-function nil)
           (slot (agent-shell-studio-state-capture))
           (records (plist-get slot :workspaces))
           (family (seq-find (lambda (entry) (equal (plist-get entry :id) main)) records)))
      (should family)
      (should-not (seq-find (lambda (entry) (equal (plist-get entry :id) wt)) records))
      (should (= (length (plist-get family :agent-keys)) 3))
      (should (equal (sort (delete-dups (mapcar (lambda (agent) (plist-get agent :directory))
                                                (plist-get slot :agents))) #'string<)
                     (sort (list main wt) #'string<))))))

(ert-deftest workspace-family/toggle-preserves-both-selected-checkouts ()
  "Hiding and showing Agent or Git must retain both independent selections."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (agent-shell-studio--select main c t)
    (agent-shell-studio--select main g t)
    (agent-shell-studio--apply-layout main c)
    (dolist (command '(agent-shell-studio-toggle-magit agent-shell-studio-toggle-agent-shell))
      (select-window (get-buffer-window (if (eq command 'agent-shell-studio-toggle-magit) g c)))
      (funcall command)
      (funcall command)
      (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :agent-shell)) c))
      (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :magit)) g)))))

(ert-deftest workspace-family/group-label-mouse-click-is-inert ()
  "Inherited card IDs on section labels must not activate the family header."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (insert (propertize "Agent sessions" 'agent-shell-studio-group-label t
                       'tabulated-list-id main))
    (goto-char (point-min))
    (cl-letf (((symbol-function 'mouse-set-point) #'ignore)
              ((symbol-function 'agent-shell-studio--select)
               (lambda (&rest _) (ert-fail "Group label activated selection")))
              ((symbol-function 'agent-shell-studio--goto)
               (lambda (&rest _) (ert-fail "Group label moved focus"))))
      (agent-shell-studio-mouse-select nil))))

(ert-deftest workspace-family/sidebar-pointer-follows-click-targets ()
  (wmft--with-family
    (agent-shell-studio-mode)
    (setq agent-shell-studio-card--selected-id main)
    (agent-shell-studio-card-refresh)
    (goto-char (point-min))
    (should (eq (get-char-property (point) 'pointer) 'arrow)) ; Top padding.
    (dolist (entry '(("main" . hand) ("AGENTS ·" . arrow) ("GIT ·" . arrow)))
      (search-forward (car entry))
      (should (eq (get-char-property (1- (point)) 'pointer) (cdr entry))))
    (dolist (child (list (cons 'agent-shell-studio-shell a) (cons 'agent-shell-studio-magit g)))
      (let ((tab (text-property-any (point-min) (point-max) (car child) (cdr child))))
        (should tab)
        (should (eq (get-char-property tab 'pointer) 'hand))))
    (goto-char (point-max))
    (should (eq (get-char-property (1- (point)) 'pointer) 'arrow)) ; Blank rows.
    (agent-shell-studio-card-toggle-help)
    (goto-char (point-min))
    (search-forward "Navigate")
    (should (eq (get-char-property (1- (point)) 'pointer) 'arrow))))

(ert-deftest workspace-family/first-click-on-git-tab-shows-it ()
  "Clicking a Git tab before entering its workspace displays and focuses it.
The frame shows the user's own Magit window, which Studio does not manage,
and no terminal is open whose sync would lay the workspace out anyway."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries)
          agent-shell-studio-card--selected-id main)
    (delete-other-windows)
    (switch-to-buffer g)
    (should-not (get-buffer-window h))
    (with-current-buffer manager
      (setq agent-shell-studio-card--entries (agent-shell-studio--entries)
            agent-shell-studio-card--selected-id main)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "linked" 'agent-shell-studio-magit h 'tabulated-list-id main))
        (goto-char (point-min)))
      (cl-letf (((symbol-function 'mouse-set-point) #'ignore)
                ((symbol-function 'agent-shell-studio-terminal-for-directory) #'ignore))
        (agent-shell-studio-mouse-select nil)))
    (should (eq (window-buffer (selected-window)) h))))

(ert-deftest agent-shell-studio-family/focus-current-magit-subview-before-hiding ()
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (agent-shell-studio--apply-layout main a)
    (let ((pane (agent-shell-studio-state--layout-window-for-role :magit)))
      (select-window pane)
      (let ((magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1))
        (call-interactively #'magit-log-current))
      (let ((log (window-buffer pane)))
        (push log buffers)
        (should (provided-mode-derived-p (buffer-local-value 'major-mode log) 'magit-log-mode))
        (select-window (get-buffer-window editor))
        (agent-shell-studio-toggle-magit)
        (should (eq pane (selected-window)))
        (should (eq log (window-buffer pane)))
        (agent-shell-studio-toggle-magit)
        (should-not (agent-shell-studio-state--layout-window-for-role :magit))
        (should (buffer-live-p log))))))

(ert-deftest workspace-family/focusing-another-family-restores-opposite-role ()
  "A cross-family focus switch restores that family's remembered opposite pane."
  (wmft--with-family
    (let* ((other-dir (concat root "other/"))
           (other-agent (wmt--set-shell-session
                         (wmt--make-shell-buffer " *wmft-other-agent*" other-dir)
                         'codex "other" "Other"))
           (other-git (wmt--make-shell-buffer " *wmft-other-git*" other-dir)))
      (make-directory other-dir)
      (push other-agent buffers) (push other-git buffers)
      (with-current-buffer other-agent (setq major-mode 'agent-shell-mode))
      (with-current-buffer other-git (setq major-mode 'magit-status-mode))
      (cl-letf (((symbol-function 'agent-shell-buffers) (lambda (&rest _) (list a b c other-agent))))
        (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
        (agent-shell-studio--select main c t)
        (agent-shell-studio--select main g t)
        (agent-shell-studio--select other-dir other-agent)
        (let ((window (agent-shell-studio-state--layout-window-for-role :magit)))
          (set-window-dedicated-p window nil)
          (set-window-buffer window g)
          (select-window window))
        (set-buffer manager)
        (agent-shell-studio--auto-select)
        (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :agent-shell)) c))
        (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :magit)) g))))))

(ert-deftest workspace-family/create-agent-uses-selected-checkout-context ()
  "Agent creation uses the selected Agent cwd, or selected Git when no chat exists."
  (wmft--with-family
    (cl-letf (((symbol-function 'agent-shell-select-config) (lambda (&rest _) 'config))
              ((symbol-function 'agent-shell--new-shell)
               (lambda (&rest args)
                 (should (equal (plist-get args :location) wt))
                 b)))
      (dolist (context (list (list :workspace-id main :directory main :agent-buffer b
                                  :role-buffers (list (cons :magit g)))
                            (list :workspace-id main :directory main :agent-buffer nil
                                  :role-buffers (list (cons :magit h)))))
        (should (eq (agent-shell-studio--create-role-buffer :agent-shell context) b))))))


(ert-deftest workspace-family/review-dead-git-refresh-click-repairs-only-git ()
  "Cached fallback selection cannot leave its live role window showing scratch."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (agent-shell-studio--select main h t)
    (agent-shell-studio--apply-layout main a)
    (let ((git-window (agent-shell-studio-state--layout-window-for-role :magit))
          (other (mapcar (lambda (role)
                          (let ((window (agent-shell-studio-state--layout-window-for-role role)))
                            (list window (window-buffer window) (window-point window))))
                        '(:agent-shell :editor :terminal))))
      (kill-buffer h)
      (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
      (agent-shell-studio--select main g)
      (should (eq (window-buffer git-window) g))
      (dolist (snapshot other)
        (should (window-live-p (car snapshot)))
        (should (eq (window-buffer (car snapshot)) (nth 1 snapshot)))
        (should (= (window-point (car snapshot)) (nth 2 snapshot)))))))

(ert-deftest workspace-family/review-dead-git-navigation-normalizes-fallback ()
  "After refresh, a dead Git cursor falls back to the surviving Git child."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries)
          agent-shell-studio--navigation-level 'shells)
    (agent-shell-studio--select main h t)
    (kill-buffer h)
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (should (eq (cdr (agent-shell-studio--navigation-target)) g))
    (should (eq agent-shell-studio--navigation-child g))))

(ert-deftest workspace-family/review-new-project-selects-requested-checkout ()
  "Choosing a linked checkout retains its Git child instead of the family's main Git."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (agent-shell-studio--select main g t)
    (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) wt))
              ((symbol-function 'magit-status-setup-buffer) (lambda (&rest _) h)))
      (agent-shell-studio-new-project))
    (should (eq (agent-shell-studio--selected-magit) h))
    (should (eq agent-shell-studio--selected-shell a))))

(ert-deftest workspace-family/review-git-activation-keeps-hidden-agent-done ()
  "Git selection and focus must not acknowledge a hidden Agent completion."
  (wmft--with-family
    (let ((agent-shell-studio--unseen-done (make-hash-table :test #'eq)))
      (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
      (agent-shell-studio-state-set-role-hidden main :agent-shell t)
      (agent-shell-studio--apply-layout main a)
      (puthash a t agent-shell-studio--unseen-done)
      (agent-shell-studio--select main h)
      (should (gethash a agent-shell-studio--unseen-done))
      (select-window (agent-shell-studio-state--layout-window-for-role :magit))
      (set-buffer manager)
      (agent-shell-studio--auto-select)
      (should (gethash a agent-shell-studio--unseen-done))
      (agent-shell-studio--select main a)
      (should-not (gethash a agent-shell-studio--unseen-done)))))

(ert-deftest workspace-family/review-disposable-fixture-cleanup-never-prompts ()
  "Modified disposable fixture file buffers are discarded without a GUI prompt."
  (let ((noninteractive nil))
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (&rest _) (ert-fail "Fixture cleanup prompted")))
              ((symbol-function 'y-or-n-p)
               (lambda (&rest _) (ert-fail "Fixture cleanup prompted"))))
      (wmft--with-family
        (with-current-buffer editor (insert "Disposable fixture contents"))))))


(defun wmft--faces-at (text index)
  "Return the faces at INDEX in TEXT as a list of faces and plists."
  (let ((face (get-text-property index 'face text)))
    (if (or (keywordp (car-safe face)) (not (listp face))) (list face) face)))

(defun wmft--face-attribute (text index attribute)
  "Return ATTRIBUTE from the first face at INDEX in TEXT that sets it."
  (cl-loop for face in (wmft--faces-at text index)
           for value = (cond ((keywordp (car-safe face)) (plist-get face attribute))
                             ((and face (symbolp face) (facep face))
                              (let ((value (face-attribute face attribute nil t)))
                                (unless (eq value 'unspecified) value))))
           when value return value))

(defun wmft--banded-at-p (text index)
  "Whether the character at INDEX in TEXT has the selection band."
  (and (member (agent-shell-studio--selected-face) (wmft--faces-at text index)) t))

(defun wmft--banded-p (text)
  "Whether any character in rendered TEXT has the selection band."
  (cl-loop for index below (length text) thereis (wmft--banded-at-p text index)))

(defun wmft--text-has-face-p (text face)
  "Whether any character in rendered TEXT has FACE."
  (cl-loop for index below (length text)
           for value = (get-text-property index 'face text)
           thereis (or (eq value face) (and (listp value) (memq face value)))))

(ert-deftest agent-shell-studio-family/empty-role-is-not-saved-as-first-child ()
  (wmft--with-family
    (puthash main nil agent-shell-studio--last-shell)
    (puthash main nil agent-shell-studio--last-magit)
    (let ((record (car (agent-shell-studio-capture-workspaces))))
      (should (memq a (plist-get record :agent-buffers)))
      (should (memq g (plist-get record :magit-buffers)))
      (should-not (plist-get record :selected-agent))
      (should-not (plist-get record :selected-magit)))))

(ert-deftest agent-shell-studio-family/empty-role-has-no-selected-band ()
  (wmft--with-family
    (dolist (favorite (list nil b))
      (puthash main favorite agent-shell-studio--last-shell)
      (puthash main nil agent-shell-studio--last-magit)
      (setq agent-shell-studio--selected-shell favorite)
      (let* ((fields (cdr (assoc main (agent-shell-studio--entries))))
             (rows (agent-shell-studio--card-rows main fields 51))
             (marked (seq-filter (lambda (row)
                                   (let ((left (plist-get row :left)))
                                     (and (or (get-text-property 0 'agent-shell-studio-shell left)
                                              (get-text-property 0 'agent-shell-studio-magit left))
                                          (wmft--banded-p left))))
                                 rows)))
        (should (eq (not (null favorite)) (not (null marked))))
        (dolist (row marked)
          (should (eq (get-text-property 0 'agent-shell-studio-shell (plist-get row :left))
                      favorite)))))))

(ert-deftest workspace-family/visual-section-labels-lead-their-tabs ()
  "Section labels start at the panel edge, between rules, and lead their tabs."
  (let ((separator (face-attribute 'agent-shell-studio-separator-face :foreground)))
    (set-face-attribute 'agent-shell-studio-separator-face nil :foreground "#333333")
    (unwind-protect
        (wmft--with-family
          (let* ((fields (cdr (assoc main (agent-shell-studio--entries))))
                 (render (lambda (side)
                           (let ((agent-shell-studio-card--spec
                                  (make-agent-shell-studio-card-spec :side side)))
                             (agent-shell-studio--card-rows main fields 51))))
                 (rows (funcall render 'left)))
            (should (equal-including-properties rows (funcall render 'right)))
            (dolist (label '("AGENTS · 3" "GIT · 2"))
              (let* ((index (seq-position rows label
                                          (lambda (row name)
                                            (string-match-p name (plist-get row :left)))))
                     (text (plist-get (nth index rows) :left))
                     (next (plist-get (nth (1+ index) rows) :left)))
                (should (= (string-width text) 55))
                (should (= (string-match label text) (agent-shell-studio--panel-margin 55)))
                (should (< (string-match label text) (+ 2 (agent-shell-studio--child-indent))))
                ;; Rules above the label and above its first tab; the one
                ;; right under the workspace's header also crosses the margin.
                (cl-flet ((ruled (line index)
                            (seq-some (lambda (face) (and (listp face) (plist-get face :overline)))
                                      (wmft--faces-at line index))))
                  (should (ruled text 3))
                  (should (ruled next 3))
                  (should (eq (and (ruled text 0) t) (equal label "AGENTS · 3"))))
                (should-not (string-match-p "[│┌└─]" text))
                (should (wmft--text-has-face-p text 'agent-shell-studio-section-face))
                (should-not (wmft--banded-p text))
                (should (get-text-property 0 'agent-shell-studio-group-label text))
                (should (or (get-text-property 0 'agent-shell-studio-shell next)
                            (get-text-property 0 'agent-shell-studio-magit next)))))))
      (set-face-attribute 'agent-shell-studio-separator-face nil :foreground separator))))

(ert-deftest workspace-family/visual-stable-child-geometry ()
  "Tabs keep their rows whatever is selected, without box-drawing borders."
  (wmft--with-family
    (cl-letf (((symbol-function 'agent-shell-studio-agent--agent-icon) (lambda (_) '("I" . 1))))
      (let (geometry)
        (dolist (side '(left right))
          (let ((agent-shell-studio-card--spec (make-agent-shell-studio-card-spec :side side)))
            (dolist (selected (list (cons a g) (cons b h) (cons c g)))
              (setq agent-shell-studio--selected-shell (car selected))
              (puthash main (car selected) agent-shell-studio--last-shell)
              (puthash main (cdr selected) agent-shell-studio--last-magit)
              (let* ((fields (cdr (assoc main (agent-shell-studio--entries))))
                     (rows (agent-shell-studio--card-rows main fields 51))
                     (lines (mapcar (lambda (row) (plist-get row :left)) rows))
                     (positions
                      (mapcar (lambda (buffer)
                                (cl-loop for line in lines for index from 0
                                         when (or (eq (get-text-property 0 'agent-shell-studio-shell line) buffer)
                                                  (eq (get-text-property 0 'agent-shell-studio-magit line) buffer))
                                         collect index))
                              (list a b c g h))))
                (if geometry (should (equal positions geometry)) (setq geometry positions))
                (should (equal (mapcar #'length positions) '(3 3 3 2 2)))
                (dolist (buffer (list a b c g h))
                  (let ((span (nth (cl-position buffer (list a b c g h)) positions)))
                    (dolist (index span)
                      (should (eq (wmft--banded-p (nth index lines))
                                  (and (memq buffer (list (car selected) (cdr selected))) t))))))
                ;; The Git label follows the last Agent row directly.
                (let ((git-heading (seq-position lines "GIT ·"
                                                 (lambda (line label) (string-match-p label line)))))
                  (should (= git-heading (1+ (car (last (nth 2 positions)))))))
                (dolist (line lines)
                  (should (= (string-width line) 55))
                  (should-not (string-match-p "[│┌┐└┘─]" line)))))))))))

(ert-deftest workspace-family/visual-checkout-dim-title-bold ()
  "The checkout is secondary text; every Agent tab reserves its title row."
  (wmft--with-family
    (dolist (label '("Linked title" nil "" "   "))
      (let ((fields (agent-shell-studio--shell-fields b)))
        (aset fields 6 label)
        (let* ((rows (agent-shell-studio--subtab-content-specs fields 55))
               (titled (equal label "Linked title"))
               (title (car (nth 1 rows)))
               (checkout (caar rows)))
          (should (= (length rows) 3))
          (should (equal (substring-no-properties title) (if titled "Linked title" "Untitled")))
          (should (eq (get-text-property 0 'face title)
                      (if titled 'agent-shell-studio-title-face
                        'agent-shell-studio-secondary-face)))
          (should (equal (substring-no-properties checkout) "linked"))
          (should (eq (get-text-property 0 'face checkout)
                      'agent-shell-studio-secondary-face)))))))

(ert-deftest workspace-family/session-id-stays-with-nested-tab-title ()
  "The session prefix changes with metadata and survives nesting and clipping."
  (let ((collect-fields (symbol-function 'agent-shell-studio--shell-fields))
        (title (lambda (fields)
                 (car (nth 1 (agent-shell-studio--subtab-content-specs fields))))))
    (wmft--with-family
      (dolist (buffer (list a b))
        (with-current-buffer buffer
          (setq-local agent-shell-studio-agent--turn-timing-subscription 'fixture)))
      (let* ((id "123456")
             (agent-shell-studio-shell-session-display-functions
              (list (lambda (buffer label) (and id (eq buffer b) (cons id label)))))
             (agent-shell-studio-shell-parent-functions
              (list (lambda (buffer _) (and (eq buffer b) a))))
             (parent (funcall collect-fields a))
             (original (funcall collect-fields b))
             (nested (cadr (agent-shell-studio--nest-shell-fields (list parent original)))))
        (should (eq (agent-shell-studio--shell-row-parent nested) a))
        (should (= (agent-shell-studio--shell-row-depth nested) 1))
        (should (equal (substring-no-properties (funcall title parent)) "Main title"))
        (dolist (side '(t nil))
          (let* ((rows (agent-shell-studio--sub-rows-for-shell nested t 25 side))
                 (text (plist-get (nth 1 rows) :left))
                 (start (string-match "#123456 Link" text)))
            (should (= (length rows) 3))
            (should (= (string-width text) 25))
            (should start)
            ;; Nesting indents the tab by two columns.
            (should (= start (+ 2 (agent-shell-studio--child-indent) 2)))
            (should (memq 'font-lock-constant-face (wmft--faces-at text start)))
            (should (wmft--banded-at-p text start))
            (should (eq (get-text-property start 'agent-shell-studio-shell text) b))))
        (with-current-buffer b (setq-local agent-shell-studio-agent--label " "))
        (should (equal (funcall title (funcall collect-fields b)) "#123456"))
        (setq id "654321")
        (should (equal (funcall title (funcall collect-fields b)) "#654321"))
        (setq id nil)
        (should (equal (funcall title (funcall collect-fields b)) "Untitled"))))))

(ert-deftest workspace-family/visual-selection-band-and-focus-bar ()
  "Selection shades the whole row; focus adds a bar; neither moves text."
  (let ((foreground (face-attribute 'agent-shell-studio-focus-face :foreground)))
    (unwind-protect
        (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) nil)))
          (set-face-attribute 'agent-shell-studio-focus-face nil :foreground "#123456")
          (dolist (width '(35 55))
            (let* ((status (propertize "Right" 'face '(:background "orange")))
                   (plain (agent-shell-studio--sub-row width t nil "Left" status))
                   (selected (agent-shell-studio--sub-row width t t "Left" status))
                   (focused (agent-shell-studio--sub-row width t t "Left" status nil nil t))
                   (band (agent-shell-studio--selected-face)))
              (dolist (row (list plain selected focused))
                (should (= (string-width row) width))
                (should (= (string-match "Left" row) (string-match "Left" plain)))
                (should (= (string-match "Right" row) (string-match "Right" plain))))
              ;; Rows look the same on either side.
              (should (equal-including-properties
                       selected (agent-shell-studio--sub-row width nil t "Left" status)))
              (should (equal (substring-no-properties plain) (substring-no-properties selected)))
              (should-not (wmft--banded-p plain))
              (ignore band)
              ;; The band starts at the panel, after the margin.
              (dotimes (index (length selected))
                (should (eq (wmft--banded-at-p selected index)
                            (>= index (agent-shell-studio--panel-margin width)))))
              ;; The status keeps its own background over the band.
              (should (equal (wmft--face-attribute selected (string-match "Right" selected)
                                                   :background)
                             "orange"))
              (should-not (string-match-p "▎" selected))
              (let ((bar (agent-shell-studio--panel-margin width)))
                (should (eq (aref focused bar) ?▎))
                (should (equal (wmft--face-attribute focused bar :foreground) "#123456"))))))
      (set-face-attribute 'agent-shell-studio-focus-face nil :foreground foreground))))

(ert-deftest workspace-family/visual-open-workspace-panel ()
  "An open workspace's header has its own band; its tabs sit on an inset panel."
  (let ((panel-color (face-attribute 'agent-shell-studio-panel-face :background))
        (project-color (face-attribute 'agent-shell-studio-project-face :background)))
    (set-face-attribute 'agent-shell-studio-panel-face nil :background "#111111")
    (set-face-attribute 'agent-shell-studio-project-face nil :background "#1a1a1a")
    (unwind-protect
        (wmft--with-family
          (let* ((fields (cdr (assoc main (agent-shell-studio--entries))))
                 (panel '(:background "#111111" :extend t))
                 (project '(:background "#1a1a1a" :extend t))
                 (has (lambda (text index face) (and (member face (wmft--faces-at text index)) t)))
                 (render (lambda (level)
                           (let ((agent-shell-studio-card-render-context
                                  (list :focused t :level level :child a)))
                             (mapcar (lambda (row) (plist-get row :left))
                                     (agent-shell-studio--card-rows main fields 51))))))
            ;; Browsing the tabs: the header has the project band, not the selection.
            (let* ((lines (funcall render 'shells))
                   (margin (agent-shell-studio--panel-margin 55)))
              (should (= margin 3))
              (dolist (header (seq-take lines 2))
                (should-not (wmft--banded-p header))
                (dotimes (index (length header))
                  (should (funcall has header index project))))
              (dolist (line (nthcdr 2 lines))
                (should (= (string-width line) 55))
                (dotimes (index (length line))
                  (should (eq (funcall has line index panel) (>= index margin)))
                  (when (< index margin)
                    (should-not (wmft--banded-at-p line index)))))
              ;; The focused tab's bar is at the panel's edge.
              (let ((focused (seq-find (lambda (line) (eq (aref line margin) ?▎)) lines)))
                (should (eq (get-text-property 0 'agent-shell-studio-shell focused) a))))
            ;; Browsing workspaces: the header has the selection band instead.
            (dolist (header (seq-take (funcall render nil) 2))
              (should (wmft--banded-p header))
              (should-not (funcall has header 2 project)))
            ;; A folded workspace keeps its two rows and has no band.
            (let* ((agent-shell-studio-card--selected-id nil)
                   (lines (funcall render nil)))
              (should (= (length lines) 2))
              (dolist (line lines)
                (dotimes (index (length line))
                  (should-not (funcall has line index project))
                  (should-not (funcall has line index panel))))
              ;; Without Git, the second row says so instead of going away.
              (setq fields (agent-shell-studio--make-workspace-row
                            :shells (agent-shell-studio--workspace-row-shells fields)))
              (let ((lines (funcall render nil)))
                (should (= (length lines) 2))
                (should (string-match-p "no git" (nth 1 lines)))))))
      (set-face-attribute 'agent-shell-studio-panel-face nil :background panel-color)
      (set-face-attribute 'agent-shell-studio-project-face nil :background project-color))))

;;; Worktrees

(defun wmft--await-worktrees (id)
  "Wait up to ten seconds for the worktree read of family ID to finish."
  (let ((deadline (+ (float-time) 10)))
    (while (and (gethash id agent-shell-studio-worktrees--jobs) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (should-not (gethash id agent-shell-studio-worktrees--jobs))))

(ert-deftest workspace-family/worktrees-read-in-background ()
  "Every worktree is counted with its own status, whether or not a tab is open."
  (wmft--with-family
    (let* ((agent-shell-studio-worktrees-enabled t)
           (agent-shell-studio-worktrees--cache (make-hash-table :test #'equal))
           (agent-shell-studio-worktrees--jobs (make-hash-table :test #'equal))
           (updates 0)
           (agent-shell-studio-worktrees-updated-hook (list (lambda (&rest _) (cl-incf updates))))
           (id (agent-shell-studio--family-id main))
           (canonical #'agent-shell-studio-repository--canonical-directory)
           (branch (with-temp-buffer
                     (let ((default-directory main))
                       (call-process "git" nil t nil "branch" "--show-current"))
                     (string-trim (buffer-string)))))
      (with-temp-file (concat wt2 "notes.txt") (insert "draft"))
      ;; Collection never waits for Git.
      (should (eq (agent-shell-studio-worktrees-get id main) 'pending))
      (wmft--await-worktrees id)
      (should (= updates 1))
      (let ((worktrees (agent-shell-studio-worktrees-get id main)))
        (should (equal worktrees
                       (list (list (funcall canonical main) branch 'clean)
                             (list (funcall canonical wt) "linked" 'clean)
                             (list (funcall canonical wt2) "second" 'modified))))
        ;; The entries carry them, and the header counts all three though
        ;; only two checkouts have Git tabs.
        (let* ((fields (cdr (assoc id (agent-shell-studio--entries))))
               (summary (agent-shell-studio--git-summary
                         (agent-shell-studio--workspace-row-magits fields)
                         (agent-shell-studio--workspace-row-worktrees fields))))
          (should (equal (agent-shell-studio--workspace-row-worktrees fields) worktrees))
          (should (string-suffix-p "3  ●1" (substring-no-properties (car summary)))))
        ;; An agent whose checkout has no Git tab takes its branch from them.
        (let ((agent-shell-studio--render-magits nil)
              (agent-shell-studio--render-worktrees worktrees))
          (should (equal (agent-shell-studio--shell-branch b) "linked"))))
      ;; A fresh read is not repeated until it is out of date.
      (agent-shell-studio-worktrees-get id main)
      (should-not (gethash id agent-shell-studio-worktrees--jobs))
      (delete-file (concat wt2 "notes.txt"))
      (agent-shell-studio-worktrees-invalidate id)
      ;; Until the new read finishes, the old result stands.
      (should (eq (nth 2 (nth 2 (agent-shell-studio-worktrees-get id main))) 'modified))
      (wmft--await-worktrees id)
      (should (= updates 2))
      (should (eq (nth 2 (nth 2 (agent-shell-studio-worktrees-get id main))) 'clean)))))

(ert-deftest workspace-family/unopened-worktree-shows-pending-merge ()
  "A resolved merge keeps its Git tab and project marked until it is committed."
  (wmft--with-family
    (let ((agent-shell-studio-worktrees-enabled t)
          (agent-shell-studio-worktrees--cache (make-hash-table :test #'equal))
          (agent-shell-studio-worktrees--jobs (make-hash-table :test #'equal))
          (id (agent-shell-studio--family-id main)))
      (wmft--git main "config" "user.name" "Test")
      (wmft--git main "config" "user.email" "test@example.invalid")
      (wmft--git main "config" "commit.gpgsign" "false")
      (dolist (checkout (list wt wt2))
        (with-temp-file (expand-file-name "settings" checkout)
          (insert (if (equal checkout wt) "incoming\n" "current\n")))
        (wmft--git checkout "add" "settings")
        (wmft--git checkout "commit" "-qm" "Change setting"))
      (cl-labels ((sidebar-status ()
                    (agent-shell-studio-worktrees-invalidate id)
                    (agent-shell-studio-worktrees-get id main)
                    (wmft--await-worktrees id)
                    (let* ((fields (cdr (assoc id (agent-shell-studio--entries))))
                           (tab (seq-find (lambda (row)
                                            (equal (agent-shell-studio--git-row-branch row) "second"))
                                          (agent-shell-studio--workspace-row-git-children fields)))
                           (header (car (agent-shell-studio--git-summary
                                         (agent-shell-studio--workspace-row-magits fields)
                                         (agent-shell-studio--workspace-row-worktrees fields)))))
                      (list (agent-shell-studio--git-row-status tab)
                            (get-text-property (string-search "●" header) 'help-echo header)))))
        (should (equal (sidebar-status) '("Clean" "3 worktrees, all clean")))
        (let ((default-directory wt2))
          (should (= 1 (call-process "git" nil nil nil "merge" "--no-edit" "linked"))))
        (wmft--git wt2 "checkout" "--ours" "--" "settings")
        (wmft--git wt2 "add" "settings")
        (wmft--git wt2 "diff" "--quiet" "HEAD" "--")
        (should (equal (sidebar-status) '("Merging" "3 worktrees, 1 not clean")))
        (wmft--git wt2 "commit" "--no-edit")
        (should (equal (sidebar-status) '("Clean" "3 worktrees, all clean")))))))

(defmacro wmft--with-worktrees (&rest body)
  "Run BODY in a family fixture whose worktree read found three checkouts.
The third, second/, has no Magit buffer and is modified."
  (declare (indent 0) (debug t))
  `(wmft--with-family
     (let* ((agent-shell-studio-worktrees--cache (make-hash-table :test #'equal))
            (agent-shell-studio--git-placeholders (make-hash-table :test #'equal))
            (canonical #'agent-shell-studio-repository--canonical-directory)
            (id (agent-shell-studio--family-id main))
            (second (funcall canonical wt2))
            (placeholder (agent-shell-studio--git-placeholder second)))
       (ignore placeholder)
       (puthash id (list (float-time)
                         (list (funcall canonical main) "main" 'clean)
                         (list (funcall canonical wt) "linked" 'clean)
                         (list second "second" 'modified))
                agent-shell-studio-worktrees--cache)
       ,@body)))

(defmacro wmft--with-menu (&rest body)
  "Run BODY with a rendered sidebar and the editor focused."
  (declare (indent 0) (debug t))
  `(wmft--with-worktrees
     (agent-shell-studio-mode)
     (setq agent-shell-studio-card--selected-id main
           agent-shell-studio--selected-shell a)
     (agent-shell-studio-card-refresh)
     (switch-to-buffer editor)
     (let ((sidebar (display-buffer-in-side-window manager '((side . left)))))
       (cl-flet ((right-click
                  (pos)
                  (with-current-buffer manager
                    (should (eq (key-binding [down-mouse-3]) #'agent-shell-studio-context-menu))
                    (funcall (key-binding [down-mouse-3])
                             (list 'down-mouse-3 (list sidebar pos '(5 . 5) 1))))))
         ,@body))))

(ert-deftest workspace-family/context-menu-renames-the-clicked-agent ()
  (wmft--with-menu
    (let ((pos (with-current-buffer manager
                 (text-property-any (point-min) (point-max) 'agent-shell-studio-shell b)))
          choice)
      (cl-letf (((symbol-function 'x-popup-menu) (lambda (&rest _) choice))
                ((symbol-function 'read-string) (lambda (&rest _) "From the menu")))
        (dolist (enabled '(nil t))
          (let ((context-menu-mode enabled))
            (right-click pos)
            (should (eq (window-buffer (selected-window)) editor))))
        (setq choice '(rename))
        (right-click pos)
        (should (equal (agent-shell-studio-agent--get-label b) "From the menu"))
        (should (equal (agent-shell-studio-agent--get-label a) "Main title"))
        (should (eq (buffer-local-value 'agent-shell-studio--selected-shell manager) a))))))

(ert-deftest workspace-family/context-menu-extends-an-unopened-checkout ()
  (wmft--with-menu
    (let ((pos (with-current-buffer manager
                 (text-property-any (point-min) (point-max) 'agent-shell-studio-magit placeholder)))
          (choice '(copy-path)) copied launched kind)
      (let ((agent-shell-studio-menu-functions
             (list (lambda (menu ctx)
                     (setq kind (plist-get ctx :kind))
                     (when (eq (plist-get ctx :kind) 'git)
                       (should (eq (plist-get ctx :window) sidebar))
                       (should (equal (plist-get ctx :workspace-id) id))
                       (should-not (plist-get ctx :buffer))
                       (define-key menu [copy-path]
                                   (list 'menu-item "Copy checkout path"
                                         (lambda () (interactive)
                                           (setq copied (plist-get agent-shell-studio-menu-context
                                                                   :directory))))))))))
        (cl-letf (((symbol-function 'x-popup-menu)
                   (lambda (_ menu)
                     (if choice (should (commandp (lookup-key menu (vconcat choice))))
                       (should-not (lookup-key menu [copy-path])))
                     choice))
                  ((symbol-function 'agent-shell-studio-compat--new-shell)
                   (lambda (directory &rest _) (setq launched directory) nil))
                  ((symbol-function 'magit-status-setup-buffer)
                   (lambda (&rest _) (ert-fail "Opened Magit for a non-Magit action"))))
          (right-click pos)
          (should (equal copied second))
          (should-not (lookup-key agent-shell-studio-menu-git-map [copy-path]))
          (let ((agent-shell-studio-menu-functions nil))
            (setq choice nil)
            (right-click pos))
          (setq choice '(new-agent))
          (right-click pos)
          (should (equal launched second))
          (setq choice nil)
          (right-click (with-current-buffer manager
                         (save-excursion (goto-char (point-min)) (search-forward "AGENTS ·"))))
          (should (eq kind 'background)))))))

(ert-deftest workspace-family/context-menu-opens-magit-in-the-clicked-worktree ()
  (wmft--with-menu
    (let ((pos (with-current-buffer manager
                 (text-property-any (point-min) (point-max) 'agent-shell-studio-magit placeholder))))
      (cl-letf (((symbol-function 'x-popup-menu) (lambda (&rest _) '(status))))
        (right-click pos))
      (let ((opened (window-buffer (selected-window))))
        (should (eq (buffer-local-value 'major-mode opened) 'magit-status-mode))
        (push opened buffers)
        (should (equal (buffer-local-value 'default-directory opened) second))))))

(ert-deftest workspace-family/scan-refreshes-open-git-tab-status ()
  "A worktree scan that sees an outside edit drops the open tab's cached status."
  (wmft--with-worktrees
    (puthash (funcall canonical main) '("main" "Clean" success "") agent-shell-studio--magit-fields-cache)
    (puthash "/elsewhere/" '("x" "Clean" success "") agent-shell-studio--magit-fields-cache)
    (cl-letf (((symbol-function 'agent-shell-studio--schedule-refresh) #'ignore))
      (agent-shell-studio--on-worktrees-updated
       id (list (list (funcall canonical main) "main" 'modified))))
    (should (eq (gethash (funcall canonical main) agent-shell-studio--magit-fields-cache 'gone) 'gone))
    (should (gethash "/elsewhere/" agent-shell-studio--magit-fields-cache))))

(ert-deftest workspace-family/git-only-family-outlives-its-last-magit ()
  "Closing a Git-only project's last Magit keeps its card; opening it reopens Magit."
  (wmft--with-worktrees
    (cl-letf (((symbol-function 'agent-shell-buffers) (lambda (&rest _) nil)))
      (should (assoc id (agent-shell-studio--entries)))
      ;; Both Magit buffers close.
      (dolist (buffer (list g h))
        (with-current-buffer buffer (setq major-mode 'fundamental-mode)))
      (let ((fields (cdr (assoc id (setq agent-shell-studio-card--entries
                                         (agent-shell-studio--entries)))))
            opened)
        (should fields)
        (should (equal (length (agent-shell-studio--workspace-row-git-children fields)) 3))
        (should (seq-every-p #'agent-shell-studio--git-placeholder-p
                             (mapcar #'agent-shell-studio--git-row-buffer
                                     (agent-shell-studio--workspace-row-git-children fields))))
        (cl-letf (((symbol-function 'magit-status-setup-buffer)
                   (lambda (directory)
                     (setq opened directory)
                     (with-current-buffer g (setq major-mode 'magit-status-mode))
                     g)))
          (agent-shell-studio--select id nil t))
        (should (equal (file-name-as-directory opened) (expand-file-name (funcall canonical main))))
        (should (eq (gethash id agent-shell-studio--last-magit) g)))
      ;; A family with no worktrees left is forgotten.
      (dolist (buffer (list g h))
        (with-current-buffer buffer (setq major-mode 'fundamental-mode)))
      (puthash id (list (float-time)) agent-shell-studio-worktrees--cache)
      (agent-shell-studio--entries)
      (should-not (assoc id (agent-shell-studio--entries))))))

;; `x' removes a card that has nothing open, and only such a card.
(ert-deftest workspace-family/dismiss-removes-only-an-idle-project ()
  "Dismissing a Git-only project with nothing open drops its card and kills nothing."
  (wmft--with-worktrees
    (cl-letf (((symbol-function 'agent-shell-buffers) (lambda (&rest _) nil))
              ((symbol-function 'agent-shell-studio-refresh)
               (lambda ()
                 (with-current-buffer manager
                   (setq agent-shell-studio-card--entries (agent-shell-studio--entries))))))
      (with-current-buffer manager
        (setq agent-shell-studio-card--entries (agent-shell-studio--entries)
              agent-shell-studio--navigation-level 'workspaces
              agent-shell-studio--navigation-id id)
        ;; Its Magit buffers are open: nothing happens.
        (should-error (agent-shell-studio-dismiss-workspace) :type 'user-error)
        (should (assoc id agent-shell-studio-card--entries))
        (dolist (buffer (list g h))
          (with-current-buffer buffer (setq major-mode 'fundamental-mode)))
        (agent-shell-studio-refresh)
        (should (assoc id agent-shell-studio-card--entries))
        (agent-shell-studio-dismiss-workspace)
        (should-not (assoc id agent-shell-studio-card--entries))
        (should (buffer-live-p g))
        ;; It returns when one of its buffers opens again.
        (with-current-buffer g (setq major-mode 'magit-status-mode))
        (agent-shell-studio-refresh)
        (should (assoc id agent-shell-studio-card--entries))))))

;; Rebase and cherry-pick stop the same way a merge does.
(ert-deftest workspace-family/unopened-worktree-shows-paused-rebase-and-cherry-pick ()
  "A rebase or cherry-pick resolved to match HEAD still marks its tab and project."
  (wmft--with-family
    (let ((agent-shell-studio-worktrees-enabled t)
          (agent-shell-studio-worktrees--cache (make-hash-table :test #'equal))
          (agent-shell-studio-worktrees--jobs (make-hash-table :test #'equal))
          (id (agent-shell-studio--family-id main)))
      (wmft--git main "config" "user.name" "Test")
      (wmft--git main "config" "user.email" "test@example.invalid")
      (wmft--git main "config" "commit.gpgsign" "false")
      (dolist (checkout (list wt wt2))
        (with-temp-file (expand-file-name "settings" checkout)
          (insert (if (equal checkout wt) "incoming\n" "current\n")))
        (wmft--git checkout "add" "settings")
        (wmft--git checkout "commit" "-qm" "Change setting"))
      (cl-labels ((sidebar-status ()
                    (agent-shell-studio-worktrees-invalidate id)
                    (agent-shell-studio-worktrees-get id main)
                    (wmft--await-worktrees id)
                    (let* ((fields (cdr (assoc id (agent-shell-studio--entries))))
                           ;; A rebase detaches HEAD, so find the tab by its checkout.
                           (tab (seq-find (lambda (row)
                                            (agent-shell-studio--same-directory-p
                                             (agent-shell-studio--git-row-checkout row) wt2))
                                          (agent-shell-studio--workspace-row-git-children fields)))
                           (header (car (agent-shell-studio--git-summary
                                         (agent-shell-studio--workspace-row-magits fields)
                                         (agent-shell-studio--workspace-row-worktrees fields)))))
                      (list (agent-shell-studio--git-row-status tab)
                            (get-text-property (string-search "●" header) 'help-echo header))))
                  (keep-ours ()
                    (wmft--git wt2 "checkout" "--ours" "--" "settings")
                    (wmft--git wt2 "add" "settings")
                    (wmft--git wt2 "diff" "--cached" "--quiet" "HEAD" "--")))
        (let ((default-directory wt2))
          (should (= 1 (call-process "git" nil nil nil "cherry-pick" "linked"))))
        (keep-ours)
        (should (equal (sidebar-status) '("Cherry-pick" "3 worktrees, 1 not clean")))
        (wmft--git wt2 "cherry-pick" "--abort")
        (should (equal (sidebar-status) '("Clean" "3 worktrees, all clean")))
        (let ((default-directory wt2))
          (should (= 1 (call-process "git" nil nil nil "rebase" "linked"))))
        (keep-ours)
        (should (equal (sidebar-status) '("Rebasing" "3 worktrees, 1 not clean")))
        (wmft--git wt2 "rebase" "--abort")
        (should (equal (sidebar-status) '("Clean" "3 worktrees, all clean")))
        ;; In a series, committing the resolved first pick leaves the rest
        ;; queued with no head marker until `--continue'.
        (with-temp-file (expand-file-name "notes" wt) (insert "notes\n"))
        (wmft--git wt "add" "notes")
        (wmft--git wt "commit" "-qm" "Add notes")
        (let ((default-directory wt2))
          (should (= 1 (call-process "git" nil nil nil "cherry-pick" "linked~1" "linked"))))
        (wmft--git wt2 "checkout" "--theirs" "--" "settings")
        (wmft--git wt2 "add" "settings")
        (wmft--git wt2 "commit" "--no-edit")
        (should-not (file-exists-p (expand-file-name
                                    "CHERRY_PICK_HEAD"
                                    (agent-shell-studio-worktrees--gitdir wt2))))
        (should (equal (sidebar-status) '("Cherry-pick" "3 worktrees, 1 not clean")))
        (wmft--git wt2 "cherry-pick" "--continue")
        (should (equal (sidebar-status) '("Clean" "3 worktrees, all clean")))))))

(ert-deftest workspace-family/worktree-operation-reads-the-sequencer ()
  "A series of picks or reverts is recognised from its remaining commands."
  (let ((gitdir (file-name-as-directory (make-temp-file "wmft-gitdir-" t))))
    (unwind-protect
        (progn
          (should-not (agent-shell-studio-worktrees--operation gitdir))
          (make-directory (expand-file-name "sequencer" gitdir))
          (dolist (case '(("revert 1234 Undo\n" . reverting)
                          ("pick 1234 Port\n" . cherry-picking)
                          ("" . nil)))
            (with-temp-file (expand-file-name "sequencer/todo" gitdir) (insert (car case)))
            (should (eq (agent-shell-studio-worktrees--operation gitdir) (cdr case)))))
      (delete-directory gitdir t))))

(ert-deftest workspace-family/idle-bare-family-survives-removing-a-worktree ()
  "An idle bare repository keeps its card in the worktree that is left."
  (wmft--with-family
    (let* ((agent-shell-studio-worktrees-enabled t)
           (agent-shell-studio-worktrees--cache (make-hash-table :test #'equal))
           (agent-shell-studio-worktrees--jobs (make-hash-table :test #'equal))
           (agent-shell-studio--git-placeholders (make-hash-table :test #'equal))
           (bare-root (file-name-as-directory (file-truename (make-temp-file "wmft-bare-" t))))
           (bare (concat bare-root "repo.git/"))
           (one (concat bare-root "one/"))
           (two (concat bare-root "two/"))
           (canonical #'agent-shell-studio-repository--canonical-directory))
      (unwind-protect
          (progn
            (should (zerop (call-process "git" nil nil nil "init" "-q" "--bare" bare)))
            (unless (and (zerop (call-process "git" nil nil nil "-C" bare "worktree" "add" "-q"
                                              "--orphan" "-b" "one" one))
                         (zerop (call-process "git" nil nil nil "-C" bare "worktree" "add" "-q"
                                              "--orphan" "-b" "two" two)))
              (ert-skip "Git lacks unborn worktree support"))
            (let ((id (plist-get (agent-shell-studio-repository-context two) :id)))
              (should (equal id (funcall canonical bare)))
              ;; The family was seen through two/, then its last buffer closed.
              (puthash id (funcall canonical two) agent-shell-studio--known-families)
              (agent-shell-studio-worktrees-get id two)
              (wmft--await-worktrees id)
              (should (= 2 (length (agent-shell-studio-worktrees-cached id))))
              (delete-directory two t)
              (agent-shell-studio--entries)
              (wmft--await-worktrees id)
              (let ((fields (cdr (assoc id (agent-shell-studio--entries)))))
                (should fields)
                (should (equal (gethash id agent-shell-studio--known-families)
                               (funcall canonical one)))
                (should (equal (mapcar #'agent-shell-studio--git-row-checkout
                                       (agent-shell-studio--workspace-row-git-children fields))
                               (list (funcall canonical one)))))))
        (delete-directory bare-root t)))))

;; `git worktree move' leaves the remembered path behind.
(ert-deftest workspace-family/idle-bare-family-follows-a-moved-worktree ()
  "Moving an idle bare repository's only worktree keeps its card at the new path."
  (wmft--with-family
    (let* ((agent-shell-studio-worktrees-enabled t)
           (agent-shell-studio-worktrees--cache (make-hash-table :test #'equal))
           (agent-shell-studio-worktrees--jobs (make-hash-table :test #'equal))
           (agent-shell-studio--git-placeholders (make-hash-table :test #'equal))
           (bare-root (file-name-as-directory (file-truename (make-temp-file "wmft-bare-" t))))
           (bare (concat bare-root "repo.git/"))
           (old (concat bare-root "old/"))
           (new (concat bare-root "new/"))
           (canonical #'agent-shell-studio-repository--canonical-directory))
      (unwind-protect
          (progn
            (should (zerop (call-process "git" nil nil nil "init" "-q" "--bare" bare)))
            (unless (zerop (call-process "git" nil nil nil "-C" bare "worktree" "add" "-q"
                                         "--orphan" "-b" "topic" old))
              (ert-skip "Git lacks unborn worktree support"))
            (let ((id (plist-get (agent-shell-studio-repository-context old) :id))
                  (tabs (lambda (id)
                          (mapcar (lambda (row)
                                    (list (agent-shell-studio--git-row-checkout row)
                                          (agent-shell-studio--git-row-branch row)
                                          (agent-shell-studio--git-placeholder-p
                                           (agent-shell-studio--git-row-buffer row))))
                                  (agent-shell-studio--workspace-row-git-children
                                   (cdr (assoc id (agent-shell-studio--entries))))))))
              ;; The family was seen through old/, then its last buffer closed.
              (puthash id (funcall canonical old) agent-shell-studio--known-families)
              (agent-shell-studio-worktrees-get id old)
              (wmft--await-worktrees id)
              (should (equal (funcall tabs id) (list (list (funcall canonical old) "topic" t))))
              (wmft--git bare "worktree" "move" old new)
              (agent-shell-studio--entries)
              (wmft--await-worktrees id)
              (should (equal (funcall tabs id) (list (list (funcall canonical new) "topic" t))))
              (should (equal (gethash id agent-shell-studio--known-families)
                             (funcall canonical new)))
              ;; Entering the card opens its only tab, at the new path.
              (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
              (should (equal (cadr (agent-shell-studio--idle-git-tab id))
                             (funcall canonical new)))))
        (delete-directory bare-root t)))))

(ert-deftest workspace-family/idle-family-survives-removing-its-checkout ()
  "A remembered checkout that was removed falls back to the family's ID."
  (wmft--with-worktrees
    (let (read-from)
      (cl-letf (((symbol-function 'agent-shell-studio-worktrees-get)
                 (lambda (_id directory) (setq read-from directory) '(("x" "main" clean)))))
        (puthash id "/no/such/removed-worktree/" agent-shell-studio--known-families)
        (let ((table (make-hash-table :test #'equal)))
          (agent-shell-studio--retained-families table)
          (should (gethash id table))
          (should (equal read-from id))
          (should (equal (gethash id agent-shell-studio--known-families) id)))
        ;; With the family's own directory gone too, it is forgotten.
        (puthash "/no/such/family/" "/no/such/checkout/" agent-shell-studio--known-families)
        (let ((table (make-hash-table :test #'equal)))
          (agent-shell-studio--retained-families table)
          (should-not (gethash "/no/such/family/" table))
          (should (eq (gethash "/no/such/family/" agent-shell-studio--known-families 'gone)
                      'gone)))))))

(ert-deftest workspace-family/closing-during-first-read-keeps-family ()
  "Closing the last buffer before the first worktree read finishes keeps the card."
  (wmft--with-worktrees
    (cl-letf (((symbol-function 'agent-shell-buffers) (lambda (&rest _) nil))
              ((symbol-function 'agent-shell-studio-worktrees-get) (lambda (&rest _) 'pending)))
      (should (assoc id (agent-shell-studio--entries)))
      (dolist (buffer (list g h))
        (with-current-buffer buffer (setq major-mode 'fundamental-mode)))
      (should (assoc id (agent-shell-studio--entries))))))

(ert-deftest workspace-family/jump-finds-unopened-worktree-by-absolute-path ()
  "A pasted absolute path finds an unopened checkout listed under ~/."
  (let* ((agent-shell-studio--git-placeholders (make-hash-table :test #'equal))
         (placeholder (agent-shell-studio--git-placeholder "~/projects/app-second/"))
         (candidate (agent-shell-studio--jump-index-paths
                     (cons "app-second" (cons "~/projects/app/" placeholder)))))
    (should (string-search (expand-file-name "~/projects/app-second/")
                           (agent-shell-studio--jump-search-text (car candidate))))))

(ert-deftest workspace-family/jump-picker-lists-unopened-worktrees ()
  "The jump picker offers every Git tab the sidebar shows and opens a placeholder."
  (wmft--with-worktrees
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (let* ((rows (agent-shell-studio--jump-rows))
           (row (seq-find (lambda (row) (eq (map-elt row :child) placeholder)) rows))
           (sections (agent-shell-studio--jump-helm-sections rows))
           opened)
      (should row)
      (should (string-match-p "second" (substring-no-properties (map-elt row :description))))
      (should (memq row (cdr (assoc "Git worktrees" sections))))
      (dolist (state '(modified merging rebasing reverting cherry-picking))
        (let ((changed (copy-alist row)))
          (setf (map-elt changed :status) (agent-shell-studio--worktree-status-display state))
          (should (eq changed (cadr (assoc "Git worktrees"
                                          (agent-shell-studio--jump-helm-sections
                                           (append (remq row (copy-sequence rows)) (list changed)))))))))
      (should-not (memq row (cdr (assoc "Agent Shells" sections))))
      (cl-letf (((symbol-function 'agent-shell-studio-card--refresh) #'ignore)
                ((symbol-function 'agent-shell-studio--goto) #'ignore)
                ((symbol-function 'agent-shell-studio--apply-layout) #'ignore)
                ((symbol-function 'magit-status-setup-buffer)
                 (lambda (directory)
                   (setq opened directory)
                   (let ((buffer (wmt--make-shell-buffer " *wmft-picked-git*" wt2)))
                     (push buffer buffers)
                     (with-current-buffer buffer (setq major-mode 'magit-status-mode))
                     buffer))))
        (agent-shell-studio--jump-activate manager (cons id placeholder)))
      (should (equal (file-name-as-directory opened) (expand-file-name second))))))

(ert-deftest workspace-family/virtual-workspace-gets-no-worktrees ()
  "An Agent of a virtual workspace inside a checkout brings no Git tabs along."
  (wmft--with-worktrees
    (should-not (agent-shell-studio--family-worktrees
                 agent-shell-studio--temporary-workspace-id (list main)))
    (should (consp (agent-shell-studio--family-worktrees id (list main))))))

(ert-deftest workspace-family/idle-git-order-restores-surviving-placeholders ()
  "Restore an idle project's manual order without opening Magit for any checkout."
  (wmft--with-worktrees
    (let ((agent-shell-studio-state-directory (concat root "slots/"))
          (agent-shell-studio-worktree-status-interval nil)
          (agent-shell-studio-worktrees--jobs (make-hash-table :test #'equal))
          (agent-shell-studio-worktrees-updated-hook nil)
          (new (concat root "new/")))
      (agent-shell-studio-mode)
      (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
      (agent-shell-studio--select id g t)
      (agent-shell-studio-move-magit-down)
      (agent-shell-studio-move-magit-down)
      (dolist (buf (list g h)) (with-current-buffer buf (setq major-mode 'fundamental-mode)))
      (cl-letf (((symbol-function 'agent-shell-buffers) (lambda (&rest _) nil))
                ((symbol-function 'agent-shell-studio-terminal-for-directory) #'ignore))
        (agent-shell-studio-state-save "idle")
        (should (equal (plist-get (car (plist-get (agent-shell-studio-state--read "idle") :workspaces))
                                  :git-tab-order)
                       (list wt wt2 main)))
        (wmft--git main "worktree" "remove" (directory-file-name wt))
        (wmft--git main "worktree" "add" "--quiet" "-b" "new" new)
        (clrhash agent-shell-studio--magit-order)
        (clrhash agent-shell-studio--known-families)
        (clrhash agent-shell-studio-worktrees--cache)
        (let ((agent-shell-studio-worktrees-enabled t)
              (agent-shell-studio-global-mode t)
              (agent-shell-studio-state--restore-job nil))
          (agent-shell-studio-state-restore "idle")
          (should-not agent-shell-studio-state--restore-job)
          (wmft--await-worktrees id)
          (let ((children (agent-shell-studio--workspace-row-git-children (cdr (assoc id (agent-shell-studio--entries))))))
            (should (equal (mapcar #'agent-shell-studio--git-row-checkout children)
                           (list wt2 main new)))
            (should (cl-every (lambda (row) (agent-shell-studio--git-placeholder-p
                                             (agent-shell-studio--git-row-buffer row))) children))))))))

(ert-deftest workspace-family/worktrees-without-magit-get-placeholder-tabs ()
  "A worktree without a Magit buffer gets a dimmed Git tab that opens Magit."
  (wmft--with-family
    (let* ((agent-shell-studio-worktrees--cache (make-hash-table :test #'equal))
           (agent-shell-studio--git-placeholders (make-hash-table :test #'equal))
           (canonical #'agent-shell-studio-repository--canonical-directory)
           (id (agent-shell-studio--family-id main))
           (second (funcall canonical wt2))
           opened)
      (puthash id (list (float-time)
                        (list (funcall canonical main) "main" 'clean)
                        (list (funcall canonical wt) "linked" 'clean)
                        (list second "second" 'modified))
               agent-shell-studio-worktrees--cache)
      (let* ((fields (cdr (assoc id (agent-shell-studio--entries))))
             (placeholder (agent-shell-studio--git-placeholder second))
             (rows (mapcar (lambda (row) (plist-get row :left))
                           (agent-shell-studio--card-rows id fields 51)))
             (tab (seq-find (lambda (line)
                              (eq (get-text-property 0 'agent-shell-studio-magit line) placeholder))
                            rows)))
        ;; Saved state and the Magit role still see only real buffers.
        (should (equal (mapcar #'agent-shell-studio--git-row-buffer (agent-shell-studio--workspace-row-magits fields))
                       (list g h)))
        (should (equal (mapcar #'agent-shell-studio--git-row-buffer
                               (agent-shell-studio--workspace-row-git-children fields))
                       (list g h placeholder)))
        (should (memq placeholder (agent-shell-studio--children fields)))
        (should (seq-find (lambda (line) (string-match-p "GIT · 3" line)) rows))
        (should (string-match-p "second.*● Modified" (substring-no-properties tab)))
        (should (wmft--text-has-face-p tab 'agent-shell-studio-secondary-face))
        ;; Selecting the placeholder opens Magit for its checkout, hidden.
        (cl-letf (((symbol-function 'magit-status-setup-buffer)
                   (lambda (directory)
                     (setq opened directory)
                     (let ((buffer (wmt--make-shell-buffer " *wmft-second-git*" wt2)))
                       (push buffer buffers)
                       (with-current-buffer buffer (setq major-mode 'magit-status-mode))
                       (switch-to-buffer buffer)
                       buffer))))
          (let ((window-buffers (mapcar #'window-buffer (window-list))))
            (with-current-buffer manager
              (agent-shell-studio--select id placeholder t))
            (should (equal (mapcar #'window-buffer (window-list)) window-buffers)))
          (should (equal (file-name-as-directory opened) (expand-file-name second)))
          (let ((buffer (gethash id agent-shell-studio--last-magit)))
            (should (agent-shell-studio--magit-child-p buffer))
            (should (equal (buffer-local-value 'default-directory buffer) wt2))
            ;; It replaces the placeholder in the same place.
            (let ((fields (cdr (assoc id (with-current-buffer manager
                                           agent-shell-studio-card--entries)))))
              (should (equal (mapcar #'agent-shell-studio--git-row-buffer
                                     (agent-shell-studio--workspace-row-git-children fields))
                             (list g h buffer))))))))))

(ert-deftest workspace-family/worktrees-invalidated-read-is-dropped ()
  "A read that was invalidated while running does not overwrite a newer one."
  (let ((agent-shell-studio-worktrees--cache (make-hash-table :test #'equal))
        (agent-shell-studio-worktrees--jobs (make-hash-table :test #'equal))
        (agent-shell-studio-worktrees-updated-hook nil))
    (puthash "~/p/" 1 agent-shell-studio-worktrees--jobs)
    (agent-shell-studio-worktrees-invalidate "~/p/")
    (agent-shell-studio-worktrees--finish "~/p/" 1 0 '(("~/p/" "main" clean)))
    (should-not (gethash "~/p/" agent-shell-studio-worktrees--cache))
    (puthash "~/p/" 2 agent-shell-studio-worktrees--jobs)
    (agent-shell-studio-worktrees--finish "~/p/" 2 5 '(("~/p/" "main" modified)))
    (should (equal (gethash "~/p/" agent-shell-studio-worktrees--cache)
                   '(5 ("~/p/" "main" modified))))))

(ert-deftest workspace-family/visual-bands-only-on-shown-tabs ()
  "Only tabs shown in the frame get the selection band."
  (let ((selected-color (face-attribute 'agent-shell-studio-selected-face :background)))
    (set-face-attribute 'agent-shell-studio-selected-face nil :background "#222222")
    (unwind-protect
        (wmft--with-family
          (let* ((fields (cdr (assoc main (agent-shell-studio--entries))))
                 (banded-children
                  (lambda (shown)
                    (let ((agent-shell-studio-card-render-context
                           (list :focused t :level nil :child nil :shown shown)))
                      (delete-dups
                       (cl-loop for row in (nthcdr 2 (agent-shell-studio--card-rows main fields 51))
                                for line = (plist-get row :left)
                                when (wmft--banded-p line)
                                collect (or (get-text-property 0 'agent-shell-studio-shell line)
                                            (get-text-property 0 'agent-shell-studio-magit line))))))))
            ;; Browsing to a workspace whose tabs are elsewhere bands none.
            (should-not (funcall banded-children nil))
            (should (equal (funcall banded-children (list a)) (list a)))
            (should (equal (funcall banded-children (list g a)) (list a g)))
            ;; A shown tab is banded even when another one is remembered.
            (should (equal (funcall banded-children (list b h)) (list b h)))))
      (set-face-attribute 'agent-shell-studio-selected-face nil :background selected-color))))

(provide 'agent-shell-studio-family-tests)
;;; agent-shell-studio-family-tests.el ends here
