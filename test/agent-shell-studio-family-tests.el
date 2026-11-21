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
                        (vector buf (buffer-name buf) (propertize "Ready" 'face 'success)
                                "default" "model" "-"
                                (buffer-local-value 'agent-shell-studio-agent--label buf) nil nil nil 0 nil nil)))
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
             (setq kill-buffer-hook nil kill-buffer-query-functions nil)
             (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (when (buffer-live-p manager) (kill-buffer manager))
       (delete-directory root t))))

(ert-deftest workspace-family/groups-real-worktrees-main-first ()
  "Splitting linked checkouts into separate cards loses family identity."
  (wmft--with-family
    (let ((entries (agent-shell-studio--entries)))
      (should (= (length entries) 1))
      (should (equal (caar entries) main))
      (should (equal (mapcar (lambda (sf) (aref sf 0)) (aref (cdar entries) 5))
                     (list a b c)))
      (setq agent-shell-studio-card--entries entries)
      (should (equal (mapcar #'cdr (agent-shell-studio--positions entries))
                     (list a b c g h))))))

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
      (should (equal (plist-get saved :magit-directories) (list main wt)))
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
                    main main :magit-directories (list main missing wt)
                    :selected-magit-directory wt :selected-agent-ordinal 1
                    :agent-shells (list (list :config-id 'codex :session-id "gone" :directory missing)
                                        (list :config-id 'codex :session-id "linked" :directory wt))))
           (tasks (agent-shell-studio-state--restore-tasks (list record))))
      (should (= (length tasks) 3))
      (should (equal (mapcar (lambda (task) (plist-get task :directory)) tasks)
                     (list main wt wt)))
      (should (= (plist-get (car (last tasks)) :ordinal) 1)))))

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

(ert-deftest workspace-family/render-four-agent-rows-all-presets ()
  "Titles stay exclusive while checkout and Review share their own second row."
  (wmft--with-family
    (cl-letf (((symbol-function 'agent-shell-studio-agent--agent-icon) (lambda (_) '("I" . 1)))
              ((symbol-function 'agent-shell-studio-agent--get-context-usage) (lambda (_) "30%")))
      (dolist (style agent-shell-studio-state-status-styles)
        (let* ((agent-shell-studio-status-style (car style))
               (fields (agent-shell-studio--shell-fields b)))
          (aset fields 5 "2")
          (let ((rows (agent-shell-studio--subtab-content-specs fields 55)))
            (should (= (length rows) 4))
            (should (equal (substring-no-properties (caar rows)) "Linked title"))
            (should (string-empty-p (or (cadar rows) "")))
            (should (string-match-p "linked" (car (nth 1 rows))))
            (should (string-match-p "Review (2)" (cadr (nth 1 rows))))
            (should (string-match-p "model" (car (nth 3 rows))))))))))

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
                ((symbol-function 'agent-shell-studio-git--git-icon) (lambda () nil))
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
              (let* ((shell (vector (current-buffer) "shell" (propertize "Ready" 'face 'success)
                                    "Auto" "Model" "-" nil nil nil nil 0 nil nil))
                     (agent-row (nth 1 (agent-shell-studio--subtab-content-specs shell 260)))
                     (git-fields (vector (current-buffer) "main" "Clean" 'success "" checkout))
                     (git-row (car (agent-shell-studio--git-header-rows checkout git-fields 260 t))))
                (should (equal (substring-no-properties (car agent-row)) expected))
                (should (equal (substring-no-properties (plist-get git-row :left)) expected))
                (should (eq (get-text-property 0 'face (car agent-row)) 'font-lock-string-face))
                (should (eq (get-text-property 0 'face (plist-get git-row :left))
                            'font-lock-string-face))))))
        (with-temp-buffer
          (setq default-directory outside)
          (let* ((agent-shell-studio-status-style 'demure-both)
                 (shell (vector (current-buffer) "shell" (propertize "Ready" 'face 'success)
                                "Auto" "Model" "2" nil nil nil nil 0 nil nil))
                 (row (nth 1 (agent-shell-studio--subtab-content-specs shell 35)))
                 (git-row (car (agent-shell-studio--git-header-rows
                                outside (vector t "main" "Clean" 'success "" nil) 28 t))))
            (dolist (label (list (car row) (plist-get git-row :left)))
              (should (string-prefix-p "…" label))
              (should (string-suffix-p "/linked/" label)))
            (should (equal (substring-no-properties (cadr row)) "● Review (2)"))
            (should (<= (+ (string-width (car row)) (string-width (cadr row)) 1) 28))))))))

(ert-deftest workspace-family/render-groups-header-count-and-independent-rails ()
  "The header counts represented checkouts; both child groups show independent rails."
  (wmft--with-family
    (cl-letf (((symbol-function 'agent-shell-studio-agent--agent-icon) (lambda (_) '("I" . 1)))
              ((symbol-function 'agent-shell-studio-agent--get-context-usage) (lambda (_) "30%")))
      (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
      (agent-shell-studio--select main b t)
      (agent-shell-studio--select main g t)
      (dolist (side '(left right))
        (let* ((agent-shell-studio-card--spec (make-agent-shell-studio-card-spec :side side))
               (fields (cdr (assoc main (agent-shell-studio--entries))))
               (header (agent-shell-studio--header-rows main fields 51 t))
               (rows (agent-shell-studio--card-rows main fields 51))
               (text (mapconcat (lambda (row) (concat (plist-get row :left) " "
                                                     (plist-get row :right))) rows "\n")))
          (should (= (length header) 2))
          (should (string-match-p "2" (concat (plist-get (car header) :left)
                                              (plist-get (car header) :right))))
          (should-not (string-match-p "Clean" (format "%s" header)))
          (should (string-match-p "Agent sessions" text))
          (should (string-match-p "Git worktrees" text))
          (let ((agent-rows 0) (git-rows 0))
            (dolist (row rows)
              (let* ((left (plist-get row :left))
                     (agent (get-text-property 0 'agent-shell-studio-shell left))
                     (git (get-text-property 0 'agent-shell-studio-magit left)))
                (when agent
                  (should (eq (and (wmft--text-has-face-p left 'agent-shell-studio-subtab-indicator-face) t)
                              (eq agent b))))
                (when git
                  (should (eq (and (wmft--text-has-face-p left 'agent-shell-studio-subtab-indicator-face) t)
                              (eq git g))))
                (when (eq agent b) (cl-incf agent-rows))
                (when (eq git g) (cl-incf git-rows))
                (when (string-match-p "Agent sessions\\|Git worktrees" left)
                  (should (get-text-property 0 'agent-shell-studio-group-label left)))))
            (should (= agent-rows 4))
            (should (= git-rows 3))))))))

(ert-deftest workspace-family/render-three-git-rows-demure ()
  "Each Git data row starts at the content edge and retains its click target."
  (with-temp-buffer
    (let ((agent-shell-studio-status-style 'demure-both))
      (cl-letf (((symbol-function 'agent-shell-studio--folder-icon) (lambda (&rest _) nil))
                ((symbol-function 'agent-shell-studio-git--git-icon) (lambda () nil)))
        (dolist (state '(("Clean" success) ("Modified" warning)
                         ("Rebasing" font-lock-keyword-face)
                         ("Merging" font-lock-keyword-face)
                         ("Cherry-pick" font-lock-keyword-face)))
          (dolist (width '(30 55))
            (dolist (left '(t nil))
              (dolist (selected '(nil t))
                (let* ((fields (vector (current-buffer) "main" (car state) (cadr state)
                                       "↑2 ↓3" "~/project/"))
                       (rows (agent-shell-studio--sub-rows-for-magit fields selected width left))
                       (content-start (if left (+ agent-shell-studio-subtab-indent 2) 3))
                       (labels (list "~/project/" (concat "● " (car state)) "main")))
                  (should (= (length rows) 3))
                  (cl-loop for row in rows for label in labels do
                           (let ((text (plist-get row :left)))
                             (should (= (string-width text) width))
                             (should (eq (get-text-property 0 'agent-shell-studio-magit text)
                                         (current-buffer)))
                             (should (string-prefix-p label (substring text content-start)))))
                  (let ((text (plist-get (cadr rows) :left)))
                    (dotimes (index (length (cadr labels)))
                      (let ((face (get-text-property (+ content-start index) 'face text)))
                        (should (equal (plist-get face :foreground)
                                       (face-foreground (cadr state) nil t)))
                        (should-not (plist-get face :background))))))))))))))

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
      (agent-shell-studio-repository-clear-cache)
      (agent-shell-studio--entries)
      (should (equal agent-shell-studio-card--selected-id repo))
      (should (= (gethash repo agent-shell-studio--project-order) 1))
      (should (equal (gethash repo agent-shell-studio--layout-overrides) "Agent")))))

(ert-deftest workspace-family/prompt-recency-orders-agents-across-checkouts ()
  "Only submitted prompts promote Agent tabs, and saved slots retain that order."
  (wmft--with-family
    (let ((agent-shell-studio-agent-prompt-submitted-hook '(agent-shell-studio--record-prompt)))
      (cl-labels ((shells ()
                    (mapcar (lambda (sf) (aref sf 0)) (aref (cdar (agent-shell-studio--entries)) 5))))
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
      (should (equal (mapcar (lambda (mf) (aref mf 0))
                            (agent-shell-studio--magits (cdar agent-shell-studio-card--entries)))
                     (list h g)))
      (should (equal (mapcar (lambda (sf) (aref sf 0)) (aref (cdar agent-shell-studio-card--entries) 5))
                     (list a b c)))
      (should (eq (agent-shell-studio--default-magit agent-shell-studio-card--entries main) g))
      (should (eq agent-shell-studio--selected-shell b))
      (should (eq agent-shell-studio--navigation-child navigation))
      (should (eq (selected-window) selected-window))
      (should (equal (window-state-get) windows))
      (with-current-buffer b (agent-shell-studio--record-prompt))
      (agent-shell-studio--resync)
      (should (equal (mapcar (lambda (sf) (aref sf 0)) (aref (cdar agent-shell-studio-card--entries) 5))
                     (list b a c)))
      (should (equal (mapcar (lambda (mf) (aref mf 0))
                            (agent-shell-studio--magits (cdar agent-shell-studio-card--entries)))
                     (list h g)))
      (agent-shell-studio-move-magit-up)
      (should (equal (mapcar (lambda (mf) (aref mf 0))
                            (agent-shell-studio--magits (cdar agent-shell-studio-card--entries)))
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
    (let ((agent-shell-studio-card--entries (list (cons main (vector nil nil nil nil nil
                                                       (aref (cdar agent-shell-studio-card--entries) 5)
                                                       a t nil nil nil)))))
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
      (should (equal (mapcar (lambda (mf) (aref mf 0))
                            (agent-shell-studio--magits (cdar agent-shell-studio-card--entries)))
                     (list h g new)))
      (should (equal (mapcar (lambda (sf) (aref sf 0)) (aref (cdar agent-shell-studio-card--entries) 5))
                     (list a b c))))))

(ert-deftest workspace-family/manual-magit-order-round-trips-state ()
  "The saved Magit directory list restores manual order and both selections."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (agent-shell-studio--select main b t)
    (agent-shell-studio-move-magit-down)
    (let* ((agent-shell-studio-state-directory (concat root "slots/"))
           (records (agent-shell-studio-state--serialize-workspaces (agent-shell-studio-capture-workspaces))))
      (should (equal (plist-get (car records) :magit-directories) (list wt main)))
      (agent-shell-studio-state--write "order" (wmt--workspace-state records))
      (clrhash agent-shell-studio--magit-order)
      (clrhash agent-shell-studio--last-magit)
      (clrhash agent-shell-studio--last-shell)
      (setq agent-shell-studio--selected-shell nil)
      (should (equal (mapcar (lambda (mf) (aref mf 0))
                            (agent-shell-studio--magits (cdar (agent-shell-studio--entries))))
                     (list g h)))
      (let ((saved (agent-shell-studio-state--restore-records
                    (agent-shell-studio-state--read "order"))))
        (agent-shell-studio-restore-workspaces-begin saved)
        (cl-loop for buffer in (list a b c) for ordinal from 0
                 do (agent-shell-studio-restore-shell main buffer ordinal))
        (agent-shell-studio-restore-selection saved)
        (should (equal (mapcar (lambda (mf) (aref mf 0))
                              (agent-shell-studio--magits (cdar agent-shell-studio-card--entries)))
                       (list h g)))
        (should (eq agent-shell-studio--selected-shell b))
        (should (eq (agent-shell-studio--default-magit agent-shell-studio-card--entries main) g)))
      ;; A slot without saved Git order restores defaults only for its own family.
      (puthash "unrelated" '("/keep/") agent-shell-studio--magit-order)
      (agent-shell-studio-restore-workspaces-begin (list (wmt--workspace-record main main :magit-directories nil)))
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


(defun wmft--text-has-face-p (text face)
  "Whether any character in rendered TEXT has FACE."
  (cl-loop for index below (length text)
           for value = (get-text-property index 'face text)
           thereis (or (eq value face) (and (listp value) (memq face value)))))

(ert-deftest workspace-family/visual-headings-stand-outside-child-guides ()
  "Labels align with group edges, use neutral text, and retain only the panel divider."
  (wmft--with-family
    (let ((fields (cdr (assoc main (agent-shell-studio--entries)))))
      (dolist (side '(left right))
        (let* ((agent-shell-studio-card--spec (make-agent-shell-studio-card-spec :side side))
               (rows (agent-shell-studio--card-rows main fields 51)))
          (dolist (label '("Agent sessions" "Git worktrees"))
            (let* ((index (seq-position rows label
                                        (lambda (row name)
                                          (string-match-p name (plist-get row :left)))))
                   (text (plist-get (nth index rows) :left))
                   (at (string-match label text))
                   (divider (if (eq side 'left) 54 0)))
              (should (= (string-width text) 55))
              (should (= (cl-count ?│ text) 1))
              (should (= (aref text divider) ?│))
              (should (eq (get-text-property divider 'face text) 'success))
              (should (= (if (eq side 'left) at (+ at (length label)))
                         (if (eq side 'left) 2 53)))
              (should (eq (get-text-property at 'face text) 'default))
              (should-not (wmft--text-has-face-p text 'agent-shell-studio-subtab-border-face))
              (should (get-text-property 0 'agent-shell-studio-group-label text))
              ;; A separate fixed boundary starts the child area below its label.
              (let ((next (plist-get (nth (1+ index) rows) :left)))
                (should-not (get-text-property 0 'agent-shell-studio-shell next))
                (should-not (get-text-property 0 'agent-shell-studio-magit next))))))))))

(ert-deftest workspace-family/visual-thin-boundaries-and-stable-child-geometry ()
  "Both child types keep thin inert boundaries and selection-independent row positions."
  (wmft--with-family
    (cl-letf (((symbol-function 'agent-shell-studio-agent--agent-icon) (lambda (_) '("I" . 1)))
              ((symbol-function 'agent-shell-studio-agent--get-context-usage) (lambda (_) "30%")))
      (dolist (side '(left right))
        (let ((agent-shell-studio-card--spec (make-agent-shell-studio-card-spec :side side))
              geometry)
          (dolist (style agent-shell-studio-state-status-styles)
            (let ((agent-shell-studio-status-style (car style)))
              (dolist (selected (list (cons a g) (cons b h) (cons c g)))
                (setq agent-shell-studio--selected-shell (car selected))
                (puthash main (cdr selected) agent-shell-studio--last-magit)
                (let* ((fields (cdr (assoc main (agent-shell-studio--entries))))
                       (rows (agent-shell-studio--card-rows main fields 51))
                       (lines (mapcar (lambda (row) (plist-get row :left)) rows))
                       (positions
                        (mapcar (lambda (buffer)
                                  (cl-loop for line in lines for index from 0
                                           when (or (eq (get-text-property 0 'agent-shell-studio-shell line) buffer)
                                                    (eq (get-text-property 0 'agent-shell-studio-magit line) buffer))
                                           collect index)) (list a b c g h))))
                  (if geometry (should (equal positions geometry)) (setq geometry positions))
                  (should (equal (mapcar #'length positions) '(4 4 4 3 3)))
                  (dolist (buffer (list (car selected) (cdr selected)))
                    (let* ((span (nth (cl-position buffer (list a b c g h)) positions))
                           (before (nth (1- (car span)) lines))
                           (after (nth (1+ (car (last span))) lines)))
                      (dolist (boundary (list before after))
                        (should-not (wmft--text-has-face-p boundary 'agent-shell-studio-subtab-selected-face))
                        (should-not (wmft--text-has-face-p boundary 'agent-shell-studio-subtab-indicator-face))
                        (should (string-match-p "─" boundary))
                        (should (= (string-width boundary) 55))
                        (should-not (get-text-property 0 'agent-shell-studio-shell boundary))
                        (should-not (get-text-property 0 'agent-shell-studio-magit boundary))
                        (should (get-text-property 0 'agent-shell-studio-group-label boundary)))))
                  ;; A visible boundary closes Agents before the unshaded Git heading.
                  (let* ((git-heading (seq-position lines "Git worktrees"
                                                    (lambda (line label) (string-match-p label line))))
                         (last-agent (car (last (nth 2 positions)))))
                    (should (= git-heading (+ last-agent 2)))
                    (should-not (wmft--text-has-face-p (nth git-heading lines)
                                                     'agent-shell-studio-subtab-selected-face)))
                  (dolist (line (nthcdr 3 lines))
                    (should (= (string-width line) 55))
                    (should (= (aref line (if (eq side 'left) 54 0)) ?│))))))))))))

(ert-deftest workspace-family/visual-worktree-path-face-keeps-title-plain ()
  "Checkout text stays warm; all Agent tabs reserve a plain title row."
  (wmft--with-family
    (dolist (label '("Linked title" nil "" "   "))
      (let ((fields (agent-shell-studio--shell-fields b)))
        (aset fields 6 label)
        (let* ((rows (agent-shell-studio--subtab-content-specs fields 55))
               (titled (equal label "Linked title"))
               (checkout (car (nth 1 rows))))
          (should (= (length rows) 4))
          (should (equal (caar rows) (if titled "Linked title" "")))
          (should-not (get-text-property 0 'face (caar rows)))
          (should (equal (substring-no-properties checkout) "linked"))
          (should (eq (get-text-property 0 'face checkout) 'font-lock-string-face)))))))

(ert-deftest workspace-family/session-id-stays-with-nested-tab-title ()
  "The session prefix changes with metadata and survives nesting and clipping."
  (let ((collect-fields (symbol-function 'agent-shell-studio--shell-fields)))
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
        (should (eq (agent-shell-studio--shell-parent nested) a))
        (should (= (agent-shell-studio--shell-depth nested) 1))
        (should (equal (substring-no-properties
                        (caar (agent-shell-studio--subtab-content-specs parent)))
                       "Main title"))
        (dolist (side '(t nil))
          (let* ((rows (agent-shell-studio--sub-rows-for-shell nested t 25 side))
                 (text (plist-get (car rows) :left))
                 (start (string-match "#123456 Link" text)))
            (should (= (length rows) 4))
            (should (= (string-width text) 25))
            (should start)
            (should (eq (get-text-property start 'face text) 'font-lock-constant-face))
            (should (eq (get-text-property start 'agent-shell-studio-shell text) b))))
        (with-current-buffer b (setq-local agent-shell-studio-agent--label " "))
        (should (equal (caar (agent-shell-studio--subtab-content-specs (funcall collect-fields b)))
                       "#123456"))
        (setq id "654321")
        (should (equal (caar (agent-shell-studio--subtab-content-specs (funcall collect-fields b)))
                       "#654321"))
        (setq id nil)
        (should (equal (caar (agent-shell-studio--subtab-content-specs (funcall collect-fields b)))
                       ""))))))

(ert-deftest workspace-family/visual-selected-rail-is-one-background-cell ()
  "Selection is one theme-adaptive border cell; data/status backgrounds are unchanged."
  (let ((foreground (face-attribute 'success :foreground)))
    (unwind-protect
        (progn
          (set-face-attribute 'success nil :foreground "#123456")
          (dolist (style agent-shell-studio-state-status-styles)
            (let ((agent-shell-studio-status-style (car style)))
              (dolist (left '(t nil))
                (dolist (width '(35 55))
                  (let* ((rail (if left 2 (- width 3)))
                         (status (propertize "Right" 'face '(:background "orange")))
                         (plain (agent-shell-studio--sub-row width left nil "Left" status))
                         (selected (agent-shell-studio--sub-row width left t "Left" status)))
                    (should (= (string-width selected) width))
                    (should (= (string-match "Left" plain) (string-match "Left" selected)))
                    (should (= (string-match "Right" plain) (string-match "Right" selected)))
                    (should (= (aref selected rail) ?\s))
                    (should (= (aref plain rail) ?│))
                    (should-not (wmft--text-has-face-p selected 'agent-shell-studio-subtab-selected-face))
                    (dotimes (index (length selected))
                      (let ((face (get-text-property index 'face selected)))
                        (if (= index rail)
                            (progn
                              (should (facep face))
                              ;; A reversed foreground fills the whole space cell.
                              (should (eq (face-attribute face :inverse-video nil t) t))
                              (should (equal (face-foreground face nil t) "#123456"))
                              ;; The already-rendered string tracks later theme changes.
                              (set-face-attribute 'success nil :foreground "#654321")
                              (should (equal (face-foreground face nil t) "#654321"))
                              (set-face-attribute 'success nil :foreground "#123456"))
                          (should (equal face (get-text-property index 'face plain)))
                          (unless (and (>= index (string-match "Right" selected))
                                       (< index (+ (string-match "Right" selected) 5)))
                            (should-not (and (listp face) (plist-get face :background)))))))))))))
      (set-face-attribute 'success nil :foreground foreground))))

(provide 'agent-shell-studio-family-tests)
;;; agent-shell-studio-family-tests.el ends here
