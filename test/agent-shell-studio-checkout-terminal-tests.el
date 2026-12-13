;;; agent-shell-studio-checkout-terminal-tests.el --- Per-checkout terminal tests -*- lexical-binding: t; -*-

(require 'agent-shell-studio-family-tests)

(defmacro wmtt--with-terminals (&rest body)
  "Run BODY with real checkout identities and fake terminal buffers."
  (declare (indent 0) (debug t))
  `(let ((lookup (symbol-function 'agent-shell-studio-terminal-for-directory)))
    (wmft--with-family
     (let ((linked-terminal (generate-new-buffer " *wmtt-linked*")))
       (push linked-terminal buffers)
       (dolist (pair (list (cons terminal main) (cons linked-terminal wt)))
         (with-current-buffer (car pair)
           (setq major-mode 'ghostel-mode default-directory (cdr pair))
           (agent-shell-studio-attach-terminal (current-buffer) (cdr pair))))
       (cl-letf (((symbol-function 'agent-shell-studio-terminal-for-directory)
                  lookup)
                 ((symbol-function 'agent-shell-studio-ensure-terminal)
                  (lambda (&rest _) (ert-fail "Selection spawned a terminal"))))
         (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
         ,@body)))))

(ert-deftest workspace-terminal/worktree-tabs-mark-live-launch-checkouts ()
  "Open and placeholder Git tabs track terminals by their launch checkout."
  (wmft--with-worktrees
    (cl-labels ((marked-tabs ()
                  (cl-loop for row in (agent-shell-studio--card-rows
                                       id (cdr (assoc id (agent-shell-studio--entries))) 40)
                           for line = (plist-get row :left)
                           for child = (get-text-property 0 'agent-shell-studio-magit line)
                           when (and child (equal (get-text-property (- (length line) 3) 'help-echo line)
                                                  "Terminal open in this worktree"))
                           collect child)))
      (should-not (marked-tabs))
      (let ((other (generate-new-buffer " *wmtt-placeholder-terminal*")))
        (push other buffers)
        (dolist (pair (list (cons terminal main) (cons other second)))
          (with-current-buffer (car pair)
            (setq major-mode 'ghostel-mode)
            (agent-shell-studio-attach-terminal (current-buffer) (cdr pair))
            (setq default-directory wt)))
        (should (equal (marked-tabs) (list g placeholder)))
        (kill-buffer terminal)
        (should (equal (marked-tabs) (list placeholder)))
        (kill-buffer other)
        (should-not (marked-tabs))))))

(ert-deftest workspace-terminal/magit-only-switch-preserves-other-views ()
  (wmtt--with-terminals
    (agent-shell-studio--apply-layout main a)
    (let ((agent-window (agent-shell-studio-state--layout-window-for-role :agent-shell))
          (editor-window (agent-shell-studio-state--layout-window-for-role :editor))
          (term-window (agent-shell-studio-state--layout-window-for-role :terminal))
          (windows (window-list nil 'no-minibuf)))
      (with-current-buffer editor (insert "one\ntwo\nthree\n"))
      (set-window-point editor-window 6)
      (agent-shell-studio--select main h)
      (should (equal windows (window-list nil 'no-minibuf)))
      (should (eq (window-buffer term-window) linked-terminal))
      (should (eq (window-buffer agent-window) a))
      (should (= (window-point editor-window) 6))
      (agent-shell-studio--select main b)
      (should (eq (window-buffer term-window) linked-terminal))
      (agent-shell-studio--select main g)
      (should (eq (window-buffer term-window) terminal))
      (should (eq (window-buffer agent-window) b)))))

(ert-deftest workspace-terminal/helm-lists-each-buffer-after-worktrees ()
  (skip-unless (require 'helm nil t))
  (wmtt--with-terminals
    (let ((other (generate-new-buffer " *wmtt-build*"))
          (subdirectory (expand-file-name "src/" wt))
          sources)
      (push other buffers)
      (make-directory subdirectory)
      (with-current-buffer other
        (setq major-mode 'ghostel-mode)
        (agent-shell-studio-attach-terminal other subdirectory)
        (setq default-directory main))
      (cl-letf (((symbol-function 'helm)
                 (lambda (&rest args) (setq sources (plist-get args :sources)))))
        (dolist (grouped '(t nil))
          (let ((agent-shell-studio-jump-split-by-type grouped))
            (agent-shell-studio--jump-helm)
            (should (equal (mapcar (lambda (source) (alist-get 'name source)) (last sources 2))
                           (list (if grouped "Git worktrees" "Workspaces") "Terminals")))
            (let* ((candidates (alist-get 'candidates (car (last sources))))
                   (candidate (seq-find (lambda (item) (eq (cddr item) other)) candidates))
                   (label (agent-shell-studio--jump-search-text (car candidate))))
              (dolist (buffer (list terminal linked-terminal other))
                (should (= (cl-count buffer candidates :key #'cddr) 1)))
              (should (equal (cadr candidate) subdirectory))
              (should (string-search (buffer-name other) label))
              (should (string-search subdirectory label))
              (should (string-suffix-p "linked" (car candidate))))))
        (let ((agent-shell-studio-card--entries nil))
          (agent-shell-studio--jump-helm)
          (should (equal (mapcar (lambda (source) (alist-get 'name source)) sources) '("Terminals"))))))))

(ert-deftest workspace-terminal/jump-focuses-the-exact-buffer-and-checkout ()
  (wmtt--with-terminals
    (let ((other (generate-new-buffer " *wmtt-second-linked*")))
      (push other buffers)
      (with-current-buffer other
        (setq major-mode 'ghostel-mode)
        (agent-shell-studio-attach-terminal other wt))
      (agent-shell-studio--apply-layout main a)
      (dolist (buffer (list other linked-terminal linked-terminal))
        (agent-shell-studio--jump-activate manager (cons wt buffer) t)
        (should (eq (window-buffer (selected-window)) buffer))
        (should (eq (window-parameter (selected-window) 'agent-shell-studio-layout-role) :terminal))
        (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :magit)) h))
        (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :agent-shell)) a)))
      (kill-buffer other)
      (should-error (agent-shell-studio--jump-activate manager (cons wt other) t) :type 'user-error))))

(ert-deftest workspace-terminal/jump-visits-unopened-worktree-in-compact-view ()
  (wmft--with-worktrees
    (with-current-buffer terminal
      (setq major-mode 'ghostel-mode)
      (agent-shell-studio-attach-terminal terminal second))
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (let ((compact (frame-parameter nil 'agent-shell-studio-compact-role))
          (selection (frame-parameter nil 'agent-shell-studio-selection)))
      (unwind-protect
          (cl-letf (((symbol-function 'magit-status-setup-buffer)
                     (lambda (&rest _) (ert-fail "Visiting a terminal opened Magit"))))
            (agent-shell-studio-state--apply-context (agent-shell-studio--selection-context id a) :view :agent-shell)
            (agent-shell-studio--jump-activate manager (cons second terminal) t)
            (should (eq (frame-parameter nil 'agent-shell-studio-compact-role) :terminal))
            (should (eq (window-buffer (selected-window)) terminal)))
        (set-frame-parameter nil 'agent-shell-studio-compact-role compact)
        (set-frame-parameter nil 'agent-shell-studio-selection selection)))))

(ert-deftest workspace-terminal/missing-pane-returns-without-hidden-preference ()
  (wmtt--with-terminals
    (kill-buffer linked-terminal)
    (agent-shell-studio--apply-layout main a)
    (with-current-buffer editor (insert "one\ntwo\nthree\n"))
    (set-window-point (agent-shell-studio-state--layout-window-for-role :editor) 6)
    (agent-shell-studio--select main h)
    (should-not (agent-shell-studio-state--layout-window-for-role :terminal))
    (should-not (memq :terminal (agent-shell-studio-state-hidden-roles main)))
    (should (buffer-live-p terminal))
    (should (= (window-point (agent-shell-studio-state--layout-window-for-role :editor)) 6))
    (agent-shell-studio--select main g)
    (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :terminal)) terminal))
    (should (= (window-point (agent-shell-studio-state--layout-window-for-role :editor)) 6))
    (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :agent-shell)) a))))

(ert-deftest workspace-terminal/explicitly-hidden-stays-hidden ()
  (wmtt--with-terminals
    (agent-shell-studio-state-set-role-hidden main :terminal t)
    (agent-shell-studio--apply-layout main a)
    (agent-shell-studio--select main h)
    (should-not (agent-shell-studio-state--layout-window-for-role :terminal))
    (should (memq :terminal (agent-shell-studio-state-hidden-roles main)))
    (should (eq (alist-get :terminal (plist-get (agent-shell-studio-current-selection)
                                             :role-buffers)) linked-terminal))
    (agent-shell-studio-toggle-terminal)
    (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :terminal)) linked-terminal))))

(ert-deftest workspace-terminal/explicit-create-uses-magit-checkout ()
  (wmtt--with-terminals
    (agent-shell-studio--select main h t)
    (let (created-at)
      (cl-letf (((symbol-function 'agent-shell-studio-ensure-terminal)
                 (lambda (dir) (setq created-at dir) linked-terminal)))
        (agent-shell-studio--create-role-buffer :terminal (agent-shell-studio-current-selection))
        (should (equal created-at wt))))))

(ert-deftest workspace-terminal/focusing-magit-updates-terminal ()
  (wmtt--with-terminals
    (agent-shell-studio--apply-layout main a)
    (let ((git-window (agent-shell-studio-state--layout-window-for-role :magit)))
      (set-window-dedicated-p git-window nil)
      (set-window-buffer git-window h)
      (select-window git-window)
      (agent-shell-studio--auto-select)
      (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :terminal)) linked-terminal))
      (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :agent-shell)) a)))))

(ert-deftest workspace-terminal/dropped-owner-transfers-all-terminal-directories ()
  (wmtt--with-terminals
    (with-current-buffer a (setq agent-shell--state nil))
    (let* ((descriptors
            (list (list :id "virtual:downloads" :directory main :layout :default
                        :agent-buffers (list a) :magit-buffers nil
                        :terminal-directories (list main wt))
                  (list :id main :directory main :layout :default
                        :agent-buffers nil :magit-buffers (list g) :terminal-directories nil)))
           (records (agent-shell-studio-state--serialize-workspaces descriptors)))
      (should (= (length records) 1))
      (should (equal (sort (copy-sequence (plist-get (car records) :terminal-directories)) #'string<)
                     (sort (list main wt) #'string<)))
      (should (agent-shell-studio-state-validate (wmt--workspace-state records))))))

(ert-deftest workspace-terminal/dropped-linked-owner-transfers-to-main-family ()
  (wmtt--with-terminals
    (with-current-buffer b (setq agent-shell--state nil))
    (let* ((descriptors
            (list (list :id "virtual:downloads" :directory wt :layout :default
                        :agent-buffers (list b) :magit-buffers nil
                        :terminal-directories (list wt))
                  (list :id main :directory main :layout :default
                        :agent-buffers nil :magit-buffers (list g) :terminal-directories nil)))
           (records (agent-shell-studio-state--serialize-workspaces descriptors)))
      (should (= (length records) 1))
      (should (equal (plist-get (car records) :terminal-directories) (list wt)))
      (should (agent-shell-studio-state-validate (wmt--workspace-state records))))))

(ert-deftest workspace-terminal/capture-keeps-terminal-without-other-checkout-buffers ()
  (wmtt--with-terminals
    (with-current-buffer linked-terminal
      (setq default-directory "/tmp/") (rename-buffer " *wmtt-renamed*" t))
    (dolist (buffer (list b c h)) (kill-buffer buffer))
    (let* ((records (agent-shell-studio-state--serialize-workspaces (agent-shell-studio-capture-workspaces)))
           (saved (car records)))
      (should (= (length records) 1))
      (should (equal (plist-get saved :terminal-directories) (list main wt)))
      (should (agent-shell-studio-state-validate (wmt--workspace-state records)))
      (should (equal (mapcar (lambda (task) (plist-get task :directory))
                             (seq-filter (lambda (task) (eq (plist-get task :role) :terminal))
                                         (agent-shell-studio-state--restore-tasks records)))
                     (list main wt))))))

(ert-deftest workspace-terminal/restore-displays-only-the-current-checkouts-terminal ()
  (wmtt--with-terminals
    (let* ((record (wmt--workspace-record main main :magit-directories (list wt)
                                         :selected-magit-directory wt :terminal-directories (list main)))
           (opened (make-hash-table :test #'equal))
           (job (list :opened opened :restored (make-hash-table :test #'eq))))
      (puthash (cons :terminal main) terminal opened)
      (puthash (cons :magit wt) h opened)
      (cl-flet ((roles () (plist-get (agent-shell-studio-state--restored-context job record) :role-buffers)))
        (should (eq h (alist-get :magit (roles))))
        (should-not (alist-get :terminal (roles)))
        (should (eq terminal (agent-shell-studio-terminal-for-directory main)))
        (setf (plist-get record :terminal-directories) (list wt main))
        (puthash (cons :terminal wt) linked-terminal opened)
        (should (eq linked-terminal (alist-get :terminal (roles))))
        ;; A removed checkout falls back to main under the original task key.
        (puthash (cons :magit wt) g opened)
        (should (eq terminal (alist-get :terminal (roles))))
        (puthash (cons :magit wt) h opened)
        (setf (plist-get record :selected-magit-directory) nil)
        (should-not (alist-get :magit (roles)))
        (should (eq terminal (alist-get :terminal (roles))))))))

(ert-deftest workspace-terminal/restore-skips-missing-checkouts ()
  (wmtt--with-terminals
    (let ((record (wmt--workspace-record main main :terminal-directories (list main (concat root "gone/") wt))))
      (should (agent-shell-studio-state-validate (wmt--workspace-state (list record))))
      (should (equal (mapcar (lambda (task) (plist-get task :directory))
                             (seq-filter (lambda (task) (eq (plist-get task :role) :terminal))
                                         (agent-shell-studio-state--restore-tasks (list record))))
                     (list main wt))))))

(ert-deftest workspace-terminal/schema-rejects-invalid-or-duplicate-ownership ()
  (dolist (dirs '(("/tmp/" "/tmp/") ("/tmp") ("/tmp/" . invalid) (3)))
    (should-error (agent-shell-studio-state-validate
                   (wmt--workspace-state (list (wmt--workspace-record "/tmp/" "/tmp/" :terminal-directories dirs))))))
  (should-error
   (agent-shell-studio-state-validate
    (wmt--workspace-state
     (list (wmt--workspace-record "/tmp/" "/tmp/" :terminal-directories '("/tmp/checkout/"))
           (wmt--workspace-record "second" "/tmp/checkout/" :terminal-directories '("/tmp/checkout/")))))))

(ert-deftest workspace-terminal/aliases-have-one-owner-and-one-exclusion ()
  (wmtt--with-terminals
    (let* ((alias (concat root "alias/"))
           (records (list (list :id main :directory main :magit-buffers (list g))
                          (list :id "virtual:downloads" :directory alias :agent-buffers (list a)))))
      (make-symbolic-link main (directory-file-name alias))
      (let ((owned (agent-shell-studio--assign-terminal-owners records)))
        (should-not (member main (plist-get (car owned) :terminal-directories)))
        (should (equal (plist-get (cadr owned) :terminal-directories) (list main))))
      (with-current-buffer a (setq-local default-directory alias))
      (agent-shell-studio--register-temporary-shell a)
      (let ((owned (agent-shell-studio--assign-terminal-owners records)))
        (should-not (seq-some (lambda (entry)
                                (member main (plist-get entry :terminal-directories)))
                              owned))))))

(ert-deftest agent-shell-studio-terminal/temporary-worker-in-checkout-does-not-hide-its-terminal ()
  (wmtt--with-terminals
    (let ((records (list (list :id main :directory main :magit-buffers (list g))
                         (list :id wt :directory wt :magit-buffers (list h)))))
      ;; An already registered transcript can predate Studio's directory cache.
      (with-current-buffer a
        (setq-local agent-shell--pending-directory-cleanup wt)
        (setq-local agent-shell-studio--registered-workspace-id agent-shell-studio--temporary-workspace-id))
      (should (file-equal-p main (buffer-local-value 'default-directory a)))
      (let ((owned (agent-shell-studio--assign-terminal-owners records)))
        (should (member main (plist-get (car owned) :terminal-directories)))
        (should-not (plist-get (cadr owned) :terminal-directories))))))

(ert-deftest agent-shell-studio-terminal/case-alias-capture-and-exclusion ()
  (wmtt--with-terminals
    (let* ((alias (concat root "MAIN/"))
           (records (list (list :id main :directory main :magit-buffers (list g))
                          (list :id "virtual:downloads" :directory alias :agent-buffers (list a)))))
      (skip-unless (file-equal-p main alias))
      (let ((owned (agent-shell-studio--assign-terminal-owners records)))
        (should-not (seq-some (lambda (dir) (file-equal-p main dir))
                              (plist-get (car owned) :terminal-directories)))
        (should (equal (plist-get (cadr owned) :terminal-directories) (list main))))
      (with-current-buffer a (setq default-directory alias))
      (agent-shell-studio--register-temporary-shell a)
      (should-not
       (seq-some (lambda (record) (seq-some (lambda (dir) (file-equal-p main dir))
                                             (plist-get record :terminal-directories)))
                 (agent-shell-studio--assign-terminal-owners records))))))

(ert-deftest agent-shell-studio-terminal/fallback-model-uses-surviving-checkout ()
  (wmtt--with-terminals
    (puthash main h agent-shell-studio--last-magit)
    (should (eq linked-terminal
                (alist-get :terminal (plist-get (agent-shell-studio--selection-context main b)
                                                :role-buffers))))
    (kill-buffer h)
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (let ((roles (plist-get (agent-shell-studio--selection-context main b) :role-buffers)))
      (should (eq (alist-get :agent-shell roles) b))
      (should (eq (alist-get :magit roles) g))
      (should (eq (alist-get :terminal roles) terminal)))
    (kill-buffer g)
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (should-not (gethash main agent-shell-studio--last-magit))
    (should-not (alist-get :magit (plist-get (agent-shell-studio--selection-context main b)
                                             :role-buffers)))))

(provide 'agent-shell-studio-checkout-terminal-tests)
