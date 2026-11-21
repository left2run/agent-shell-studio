;;; agent-shell-studio-sidebar-tests.el --- ERT tests for agent-shell-studio -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; State, per-workspace layout, selection-model, grouping, turn-timing,
;; and rendering-helper tests.
;; Shell "buffers" in the selection tests are symbols — those functions
;; only compare with `equal'/`eq' and never dereference them.

;;; Code:

(require 'ert)
(require 'agent-shell-studio)
(require 'agent-shell-studio-test-helper)

(defvar helm-after-update-hook)
(defvar helm-selection-overlay)
(declare-function helm-initialize-overlays "helm-core" (buffer))
(declare-function helm-insert-header "helm-core" (name &optional display-string))
(declare-function helm-insert-match "helm-core"
                  (match insert-function &optional num source))

(ert-deftest agent-shell-studio-card--help-hides-when-focus-leaves ()
  "Hide manager help when the selected window shows another buffer."
  (let ((manager (generate-new-buffer " *wmt-agent-shell-studio-card*"))
        (other (generate-new-buffer " *wmt-agent-shell-studio-card-other*")))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (let* ((manager-window (selected-window))
                 (other-window (split-window manager-window nil 'right)))
            (set-window-buffer manager-window manager)
            (set-window-buffer other-window other)
            (select-window manager-window)
            (with-current-buffer manager
              (agent-shell-studio-card-mode)
              (setq agent-shell-studio-card--show-help t)
              ;; Emacs 31 invokes buffer-local window-change hooks with
              ;; their hook buffer current.  Help must remain visible while
              ;; that buffer is selected ...
              (run-hook-with-args 'window-selection-change-functions
                                  manager-window)
              (should agent-shell-studio-card--show-help))
            ;; ... and disappear when another window is selected.
            (select-window other-window)
            (with-current-buffer manager
              (setq agent-shell-studio-card--show-help t)
              (run-hook-with-args 'window-selection-change-functions
                                  manager-window)
              (should-not agent-shell-studio-card--show-help))
            ;; A frame switch leaves the old frame's selected window intact.
            ;; Simulate the global selection moving to another frame and
            ;; ensure we do not consult the old frame-local selection.
            (select-window manager-window)
            (with-current-buffer manager
              (setq agent-shell-studio-card--show-help t)
              (cl-letf (((symbol-function 'selected-window)
                         (lambda (&optional _frame) other-window)))
                (run-hook-with-args 'window-selection-change-functions
                                    manager-window))
              (should-not agent-shell-studio-card--show-help))))
      (when (buffer-live-p manager)
        (kill-buffer manager))
      (when (buffer-live-p other)
        (kill-buffer other)))))

(ert-deftest agent-shell-studio-state-layout-presets/include-editor-once ()
  "Every built-in layout includes one unambiguous editor leaf."
  (dolist (preset agent-shell-studio-state-layout-presets)
    (should (= (cl-count :editor (flatten-tree (cdr preset))) 1)))
  (let ((stacked '(left-right 70
                              (left-right 50 :agent-shell :editor)
                              (top-bottom :magit :terminal))))
    (should (equal (cdr (assoc "Stacked" agent-shell-studio-state-layout-presets))
                   stacked))
    (should (equal (eval (car (get 'agent-shell-studio-state-layout 'standard-value)) t)
                   stacked))))

(ert-deftest agent-shell-studio-state--layout-render/editor-35-35-30 ()
  "Render the editor in its configured middle column and tag its role."
  (let* ((agent (generate-new-buffer " *wmt-layout-agent*"))
         (editor (generate-new-buffer " *wmt-layout-editor*"))
         (magit (generate-new-buffer " *wmt-layout-magit*"))
         (ghostel (generate-new-buffer " *wmt-layout-ghostel*"))
         (buffers (list agent editor magit ghostel)))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (let* ((window-min-width 1)
                 (window-min-height 1)
                 (root (selected-window))
                 (total (window-total-width root)))
            (agent-shell-studio-state--layout-render
             root
             '(left-right 70
                          (left-right 50 :agent-shell :editor)
                          (top-bottom 70 :magit :terminal))
             `((:agent-shell . ,agent)
               (:editor . ,editor)
               (:magit . ,magit)
               (:terminal . ,ghostel)))
            (let* ((agent-window (get-buffer-window agent (selected-frame)))
                   (editor-window (get-buffer-window editor (selected-frame)))
                   (magit-window (get-buffer-window magit (selected-frame)))
                   (ghostel-window
                    (get-buffer-window ghostel (selected-frame)))
                   (left-width (round (* total 0.70)))
                   (agent-width (round (* left-width 0.50)))
                   (editor-width (- left-width agent-width))
                   (right-width (- total left-width)))
              (should (= (window-total-width agent-window) agent-width))
              (should (= (window-total-width editor-window) editor-width))
              (should (= (window-total-width magit-window) right-width))
              (should (= (window-total-width ghostel-window) right-width))
              (should (< (window-left-column agent-window)
                         (window-left-column editor-window)
                         (window-left-column magit-window)))
              (should (= (window-left-column magit-window)
                         (window-left-column ghostel-window)))
              (should (eq (window-parameter
                           editor-window 'agent-shell-studio-layout-role)
                          :editor)))))
      (dolist (buffer buffers)
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest agent-shell-studio-state--layout-render/clears-stale-editor-role ()
  "An editor-less custom layout leaves no stale editor window marker."
  (let ((agent (generate-new-buffer " *wmt-no-editor-agent*"))
        (magit (generate-new-buffer " *wmt-no-editor-magit*")))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (let ((window-min-width 1)
                (root (selected-window)))
            (set-window-parameter root 'agent-shell-studio-layout-role :editor)
            (agent-shell-studio-state--layout-render
             root '(left-right :agent-shell :magit)
             `((:agent-shell . ,agent) (:magit . ,magit)))
            (should-not
             (seq-some
              (lambda (window)
                (eq (window-parameter window 'agent-shell-studio-layout-role)
                    :editor))
              (window-list nil 'no-minibuf)))))
      (dolist (buffer (list agent magit))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest agent-shell-studio-state--editor-buffer/candidates-and-fallbacks ()
  "Prefer the current editor, then global MRU files, then scratch."
  (let* ((current (generate-new-buffer " *wmt-editor-current*"))
         (mru (generate-new-buffer " *wmt-editor-mru*"))
         (base (generate-new-buffer " *wmt-editor-base*"))
         (indirect (make-indirect-buffer base " *wmt-editor-indirect*"))
         (blob (generate-new-buffer " *wmt-editor-blob*"))
         (managed (generate-new-buffer " *wmt-editor-managed*"))
         (buffers (list current mru indirect base blob managed)))
    (unwind-protect
        (progn
          (dolist (entry `((,current . "/tmp/wmt-current.el")
                           (,mru . "/tmp/wmt-mru.el")
                           (,base . "/tmp/wmt-base.el")))
            (with-current-buffer (car entry)
              (setq-local buffer-file-name (cdr entry))))
          (with-current-buffer blob
            (setq-local magit-buffer-file-name "/tmp/wmt-blob.el"))
          (should (agent-shell-studio-state--editor-buffer-p current))
          (should (agent-shell-studio-state--editor-buffer-p indirect))
          (should (agent-shell-studio-state--editor-buffer-p blob))
          (dolist (mode '(agent-shell-mode magit-status-mode ghostel-mode))
            (with-current-buffer managed
              (setq major-mode mode)
              (setq-local buffer-file-name "/tmp/wmt-managed.el"))
            (should-not (agent-shell-studio-state--editor-buffer-p managed)))
          (save-window-excursion
            (delete-other-windows)
            (let ((editor-window (split-window-right)))
              (set-window-buffer editor-window current)
              (set-window-parameter editor-window
                                    'agent-shell-studio-layout-role :editor)
              (cl-letf (((symbol-function 'buffer-list)
                         (lambda (&optional _frame) (list mru current))))
                (should (eq (agent-shell-studio-state--editor-buffer) current)))
              (set-window-buffer editor-window managed)
              (cl-letf (((symbol-function 'buffer-list)
                         (lambda (&optional _frame) (list mru current))))
                (should (eq (agent-shell-studio-state--editor-buffer) mru)))
              (cl-letf (((symbol-function 'buffer-list)
                         (lambda (&optional _frame) nil)))
                (should (eq (agent-shell-studio-state--editor-buffer)
                            (get-scratch-buffer-create)))))))
      (dolist (buffer buffers)
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest agent-shell-studio-state-apply-layout/editor-falls-back-to-scratch ()
  "An editor leaf remains present when no file buffer is open."
  (let ((agent (generate-new-buffer " *wmt-layout-agent*"))
        (agent-shell-studio-state-layout '(left-right :agent-shell :editor))
        (agent-shell-studio-state-side-panels nil))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (cl-letf (((symbol-function 'agent-shell-studio-state--existing-magit)
                     (lambda (_dir) nil))
                    ((symbol-function 'agent-shell-studio-terminal-for-directory)
                     (lambda (_dir) nil))
                    ((symbol-function 'agent-shell-studio-state--editor-buffer-p)
                     (lambda (_buffer) nil)))
            (agent-shell-studio-state-apply-layout "/tmp/" agent)
            (let ((editor-window
                   (agent-shell-studio-state--layout-window-for-role :editor)))
              (should (window-live-p editor-window))
              (should (eq (window-buffer editor-window)
                          (get-scratch-buffer-create))))))
      (when (buffer-live-p agent)
        (kill-buffer agent)))))

(ert-deftest agent-shell-studio-state-apply-layout/layout-precedence-and-context ()
  "Explicit layout beats a resolver receiving the exact workspace ID."
  (let* ((agent (generate-new-buffer " *wmt-layout-context-agent*"))
         (resolved '(left-right :agent-shell :editor))
         (explicit '(top-bottom :agent-shell :editor))
         (agent-shell-studio-state-layout :agent-shell)
         (agent-shell-studio-state-side-panels nil)
         resolver-calls
         rendered)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (let ((agent-shell-studio-state-layout-resolver-function
                 (lambda (workspace-id dir agent-buffer)
                   (push (list workspace-id dir agent-buffer) resolver-calls)
                   resolved)))
            (cl-letf (((symbol-function 'agent-shell-studio-state--existing-magit)
                       (lambda (_dir) nil))
                      ((symbol-function 'agent-shell-studio-terminal-for-directory)
                       (lambda (_dir) nil))
                      ((symbol-function 'agent-shell-studio-state--layout-render)
                       (lambda (_window spec _buffers)
                         (push spec rendered))))
              (agent-shell-studio-state-apply-layout
               "/tmp/" agent nil agent-shell-studio--downloads-workspace-id)
              (should (equal (car rendered) resolved))
              (should (equal (car resolver-calls)
                             (list agent-shell-studio--downloads-workspace-id
                                   "/tmp/" agent)))
              (agent-shell-studio-state-apply-layout
               "/tmp/" agent explicit agent-shell-studio--downloads-workspace-id)
              (should (equal (car rendered) explicit))
              (should (= (length resolver-calls) 1)))))
      (when (buffer-live-p agent)
        (kill-buffer agent)))))

(ert-deftest agent-shell-studio-state--editor-display/find-file-and-inactive-layout ()
  "Route Find File to the editor without replacing the origin window."
  (let* ((path (make-temp-file "wmt-editor-route-"))
         (noselect-path (make-temp-file "wmt-editor-noselect-"))
         (origin (generate-new-buffer " *wmt-editor-origin*"))
         (placeholder (generate-new-buffer " *wmt-editor-placeholder*"))
         file-buffer
         noselect-buffer)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (let* ((origin-window (selected-window))
                 (editor-window (split-window-right))
                 (editor-width (window-total-width editor-window))
                 (display-buffer-alist
                  (list agent-shell-studio-state--editor-display-buffer-rule)))
            (set-window-buffer origin-window origin)
            (set-window-buffer editor-window placeholder)
            (set-window-parameter editor-window
                                  'agent-shell-studio-layout-role :editor)
            (select-window origin-window)
            (find-file path)
            (setq file-buffer (current-buffer))
            (should (eq (selected-window) editor-window))
            (should (eq (window-buffer origin-window) origin))
            (should (eq (window-buffer editor-window) file-buffer))
            (should (= (window-total-width editor-window) editor-width))

            ;; Merely creating a file buffer must not disturb the layout.
            (set-window-buffer editor-window placeholder)
            (select-window origin-window)
            (setq noselect-buffer (find-file-noselect noselect-path))
            (should (eq (selected-window) origin-window))
            (should (eq (window-buffer origin-window) origin))
            (should (eq (window-buffer editor-window) placeholder))

            ;; Without an editor role, normal same-window behaviour wins.
            (set-window-parameter editor-window
                                  'agent-shell-studio-layout-role nil)
            (pop-to-buffer-same-window file-buffer)
            (should (eq (window-buffer origin-window) file-buffer))
            (should (eq (window-buffer editor-window) placeholder))))
      (dolist (buffer (list file-buffer noselect-buffer origin placeholder))
        (when (buffer-live-p buffer)
          (kill-buffer buffer)))
      (dolist (file (list path noselect-path))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest agent-shell-studio-state--editor-display/magit-ret ()
  "Magit's RET display path sends file snapshots to the editor."
  (let ((origin (generate-new-buffer " *wmt-magit-origin*"))
        (placeholder (generate-new-buffer " *wmt-magit-placeholder*"))
        (blob (generate-new-buffer " *wmt-magit-blob*"))
        (magit-diff-visit-prefer-worktree nil))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (with-current-buffer blob
            (setq-local magit-buffer-file-name "/tmp/wmt-magit-blob.el"))
          (let* ((origin-window (selected-window))
                 (editor-window (split-window-right))
                 (display-buffer-alist
                  (list agent-shell-studio-state--editor-display-buffer-rule)))
            (set-window-buffer origin-window origin)
            (set-window-buffer editor-window placeholder)
            (set-window-parameter editor-window
                                  'agent-shell-studio-layout-role :editor)
            (select-window origin-window)
            (cl-letf (((symbol-function 'magit-diff--file)
                       (lambda () "/tmp/wmt-magit-blob.el"))
                      ((symbol-function 'magit-diff--file-at-point)
                       (lambda (&rest _) "/tmp/wmt-magit-blob.el"))
                      ((symbol-function 'magit-diff-visit-file--noselect)
                       (lambda (&rest _) (list blob nil)))
                      ((symbol-function 'magit-diff-visit-file--setup)
                       #'ignore))
              (call-interactively #'magit-diff-visit-file))
            (should (eq (selected-window) editor-window))
            (should (eq (window-buffer origin-window) origin))
            (should (eq (window-buffer editor-window) blob))))
      (dolist (buffer (list origin placeholder blob))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest agent-shell-studio-state--editor-display/ignores-other-window-history ()
  "Always target the editor even when another window previously showed BUFFER."
  (let ((origin (generate-new-buffer " *wmt-history-origin*"))
        (placeholder (generate-new-buffer " *wmt-history-placeholder*"))
        (file-buffer (generate-new-buffer " *wmt-history-file*")))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (with-current-buffer file-buffer
            (setq-local buffer-file-name "/tmp/wmt-history-file.el"))
          (let* ((origin-window (selected-window))
                 (editor-window (split-window-right))
                 (display-buffer-alist
                  (list agent-shell-studio-state--editor-display-buffer-rule)))
            (set-window-buffer origin-window origin)
            (set-window-buffer editor-window placeholder)
            (set-window-parameter editor-window
                                  'agent-shell-studio-layout-role :editor)
            (set-window-prev-buffers
             origin-window (list (list file-buffer 1 1)))
            (select-window editor-window)
            (pop-to-buffer-same-window file-buffer)
            (should (eq (selected-window) editor-window))
            (should (eq (window-buffer origin-window) origin))
            (should (eq (window-buffer editor-window) file-buffer))))
      (dolist (buffer (list origin placeholder file-buffer))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest agent-shell-studio-state--editor-display/rule-lifecycle ()
  "Repeated installation is idempotent and unloading removes the rule."
  (let ((display-buffer-alist nil))
    (agent-shell-studio-global-mode 1)
    (agent-shell-studio-global-mode 1)
    (should (advice-member-p #'agent-shell-studio--observe-agent-event
                             'agent-shell--emit-event))
    (should (= (cl-count agent-shell-studio-state--editor-display-buffer-rule
                         display-buffer-alist :test #'equal)
               1))
    (agent-shell-studio-global-mode -1)
    (should-not (member agent-shell-studio-state--editor-display-buffer-rule
                        display-buffer-alist))
    (should-not (advice-member-p #'agent-shell-studio--observe-agent-event
                                'agent-shell--emit-event))))

(ert-deftest agent-shell-studio-toggle/each-pane-retains-buffer-and-placement ()
  "All four commands hide live buffers, then restore their layout positions."
  (wmt--with-pane-layout
    (cl-letf (((symbol-function 'agent-shell-studio--create-role-buffer)
               (lambda (&rest _) (ert-fail "Existing pane was recreated"))))
      (dolist (entry '((:agent-shell . agent-shell-studio-toggle-agent-shell)
                       (:editor . agent-shell-studio-toggle-editor)
                       (:magit . agent-shell-studio-toggle-magit)
                       (:terminal . agent-shell-studio-toggle-terminal)))
        (let ((buffer (alist-get (car entry) wmt-role-buffers)))
          (should (get-buffer-window buffer))
          (funcall (cdr entry))
          (should-not (get-buffer-window buffer))
          (should (buffer-live-p buffer))
          (should (memq (car entry)
                        (agent-shell-studio-state-hidden-roles "wmt:panes")))
          (should (= (length (window-list nil 'no-minibuf)) 3))
          (funcall (cdr entry))
          (should-not (agent-shell-studio-state-hidden-roles "wmt:panes"))
          (should (eq (window-buffer
                       (agent-shell-studio-state--layout-window-for-role (car entry)))
                      buffer))
          (should (= (length (window-list nil 'no-minibuf)) 4)))))
    (let ((agent (agent-shell-studio-state--layout-window-for-role :agent-shell))
          (editor (agent-shell-studio-state--layout-window-for-role :editor))
          (magit (agent-shell-studio-state--layout-window-for-role :magit))
          (terminal (agent-shell-studio-state--layout-window-for-role :terminal)))
      (should (< (window-left-column agent)
                 (window-left-column editor)
                 (window-left-column magit)))
      (should (= (window-left-column magit)
                 (window-left-column terminal))))))

(ert-deftest agent-shell-studio-toggle/creates-missing-components-once ()
  "A missing component is created once and reused on subsequent toggles."
  (wmt--with-pane-layout
    (let (created)
      (cl-labels ((create (role)
                    (let ((buffer (generate-new-buffer " *wmt-created-pane*")))
                      (should (equal default-directory wmt-dir))
                      (push role created)
                      (push buffer wmt-cleanup)
                      (setf (alist-get role wmt-role-buffers) buffer)
                      (when (eq role :agent-shell)
                        (plist-put wmt-context :agent-buffer buffer))
                      buffer)))
        (cl-letf (((symbol-function 'agent-shell-studio--project-root)
                   (lambda (_dir) wmt-dir))
                  ((symbol-function 'agent-shell-select-config)
                   (lambda (&rest _) 'wmt-config))
                  ((symbol-function 'agent-shell--new-shell)
                   (lambda (&rest args)
                     (should (eq (plist-get args :config) 'wmt-config))
                     (should (equal (plist-get args :location) wmt-dir))
                     (should (eq (plist-get args :no-display) t))
                     (create :agent-shell)))
                  ((symbol-function 'magit-status-setup-buffer)
                   (lambda (directory)
                     (should (equal directory wmt-dir))
                     (create :magit)))
                  ((symbol-function 'agent-shell-studio-ensure-terminal)
                   (lambda (directory)
                     (should (equal directory wmt-dir))
                     (create :terminal))))
          (dolist (entry '((:agent-shell . agent-shell-studio-toggle-agent-shell)
                           (:magit . agent-shell-studio-toggle-magit)
                           (:terminal . agent-shell-studio-toggle-terminal)))
            (kill-buffer (alist-get (car entry) wmt-role-buffers))
            (when (eq (car entry) :agent-shell)
              (plist-put wmt-context :agent-buffer nil))
            (funcall (cdr entry))
            (let ((buffer (alist-get (car entry) wmt-role-buffers)))
              (should (get-buffer-window buffer))
              (funcall (cdr entry))
              (should-not (get-buffer-window buffer))
              (funcall (cdr entry))
              (should (get-buffer-window buffer)))
            (should (= (cl-count (car entry) created) 1))))))))

(ert-deftest agent-shell-studio-toggle/magit-in-repository-subdirectory ()
  "A subdirectory workspace shows, hides, and reuses its repository's Magit."
  (wmt--with-git-repository
    (let* ((subdir (expand-file-name "src/" wmt-root))
           (agent (generate-new-buffer " *wmt-subdirectory-agent*"))
           (agent-shell-studio-buffer-name " *wmt-subdirectory-manager*")
           (manager (get-buffer-create agent-shell-studio-buffer-name))
           (agent-shell-studio-state-layout '(left-right :agent-shell :magit))
           (agent-shell-studio-state-side-panels nil)
           (agent-shell-studio-state--hidden-roles (make-hash-table :test #'equal))
           (agent-shell-studio--layout-overrides (make-hash-table :test #'equal))
           (agent-shell-studio--last-shell (make-hash-table :test #'equal)))
      (make-directory subdir)
      (with-current-buffer agent
        (setq-local default-directory subdir)
        (setq major-mode 'agent-shell-mode))
      (with-current-buffer manager
        (setq-local agent-shell-studio-card--spec nil
                    agent-shell-studio-card--selected-id subdir
                    agent-shell-studio--selected-shell agent
                    agent-shell-studio-card--entries
                    (list (cons subdir (agent-shell-studio--make-workspace-row :shells (list (vector agent nil nil nil nil nil nil nil nil nil 0 nil nil))))
                          ;; Focus must not jump to this root-level card.
                          (cons wmt-root [nil nil nil nil nil nil]))))
      (delete-other-windows)
      (switch-to-buffer agent)
      (cl-letf (((symbol-function 'agent-shell-buffers)
                 (lambda () (list agent)))
                ((symbol-function 'agent-shell-studio-refresh) #'ignore))
        (should-not (agent-shell-studio-state--existing-magit wmt-root))
        (agent-shell-studio-toggle-magit)
        (let ((magit (agent-shell-studio-state--existing-magit wmt-root)))
          (should (buffer-live-p magit))
          (should (get-buffer-window magit))
          (should (eq (agent-shell-studio-state--existing-magit subdir) magit))
          (should (equal (buffer-local-value 'default-directory magit) wmt-root))
          (should (eq (window-buffer (selected-window)) magit))
          (with-current-buffer manager
            (setq agent-shell-studio-card--entries (agent-shell-studio--entries)))
          (agent-shell-studio--auto-select)
          (let ((selection (agent-shell-studio-current-selection)))
            (should (equal (plist-get selection :workspace-id) wmt-root))
            (should (equal (plist-get selection :directory) wmt-root))
            (should (eq (plist-get selection :agent-buffer) agent)))
          (agent-shell-studio-toggle-magit)
          (should (buffer-live-p magit))
          (should-not (get-buffer-window magit))
          (should (equal (agent-shell-studio-state-hidden-roles wmt-root) '(:magit)))
          (should-not (agent-shell-studio-state-hidden-roles subdir))
          (agent-shell-studio-toggle-magit)
          (should (eq (agent-shell-studio-state--existing-magit subdir) magit))
          (should (eq (window-buffer
                       (agent-shell-studio-state--layout-window-for-role :magit))
                      magit))
          (should-not (agent-shell-studio-state-hidden-roles subdir)))))))

(ert-deftest agent-shell-studio-state--existing-magit/nested-repository-isolation ()
  "Resolve the nearest repository without borrowing a parent status buffer."
  (wmt--with-git-repository
    (let* ((parent (magit-status-setup-buffer wmt-root))
           (nested (expand-file-name "nested/" wmt-root))
           (subdir (expand-file-name "src/" nested)))
      (make-directory subdir t)
      (let ((default-directory nested))
        (should (zerop (call-process "git" nil nil nil "init" "--quiet"))))
      (should (eq (agent-shell-studio-state--existing-magit wmt-root) parent))
      (should-not (agent-shell-studio-state--existing-magit subdir))
      (let ((child (magit-status-setup-buffer nested)))
        (should-not (eq parent child))
        (should (eq (agent-shell-studio-state--existing-magit subdir) child))
        (should (eq (agent-shell-studio-state--existing-magit wmt-root) parent))))))

(ert-deftest agent-shell-studio-state--existing-magit/linked-worktree-isolation ()
  "Subdirectory lookup uses the worktree's status, not its main repository."
  (wmt--with-git-repository
    (should (zerop (call-process "git" nil nil nil
                                "-c" "user.name=Workspace Tests"
                                "-c" "user.email=workspace-tests@example.invalid"
                                "-c" "commit.gpgSign=false"
                                "commit" "--allow-empty" "--quiet" "-m" "Initial")))
    (let* ((parent (magit-status-setup-buffer wmt-root))
           (worktree (expand-file-name "linked/" wmt-root))
           (subdir (expand-file-name "src/" worktree)))
      (should (zerop (call-process "git" nil nil nil
                                  "worktree" "add" "--quiet" "--detach"
                                  worktree "HEAD")))
      (make-directory subdir)
      (should-not (agent-shell-studio-state--existing-magit subdir))
      (let ((linked (magit-status-setup-buffer worktree)))
        (should-not (eq parent linked))
        (should (eq (agent-shell-studio-state--existing-magit subdir) linked))
        (should (eq (agent-shell-studio-state--existing-magit wmt-root) parent))))))

(ert-deftest agent-shell-studio-toggle/last-pane-and-hidden-editor-retention ()
  "Hiding every pane leaves a neutral window and retains the editor buffer."
  (wmt--with-pane-layout
    (let ((editor (alist-get :editor wmt-role-buffers))
          (other-file (generate-new-buffer " *wmt-unrelated-file*")))
      (push other-file wmt-cleanup)
      (with-current-buffer other-file
        (setq-local buffer-file-name "/tmp/wmt-unrelated-file.el"))
      (agent-shell-studio-toggle-editor)
      ;; A more recent file buffer must not replace the hidden editor.
      (bury-buffer editor)
      (dolist (command '(agent-shell-studio-toggle-agent-shell
                         agent-shell-studio-toggle-magit
                         agent-shell-studio-toggle-terminal))
        (funcall command))
      (should (= (length (window-list nil 'no-minibuf)) 1))
      (should-not (window-parameter (selected-window)
                                    'agent-shell-studio-layout-role))
      (should (equal (buffer-name (window-buffer (selected-window)))
                     " *Workspace Empty*"))
      (dolist (entry wmt-role-buffers)
        (should (buffer-live-p (cdr entry)))
        (should-not (get-buffer-window (cdr entry))))
      (agent-shell-studio-toggle-editor)
      (should (eq (window-buffer (selected-window)) editor))
      (should (= (length (window-list nil 'no-minibuf)) 1)))))

(ert-deftest agent-shell-studio-toggle/preserves-nonfile-editor-with-open-files ()
  "Scratch and nonfile editors survive hiding while other files are open."
  (wmt--with-pane-layout
    (let ((notes (generate-new-buffer " *wmt-editor-notes*")))
      (push notes wmt-cleanup)
      (dolist (content (list (get-scratch-buffer-create) notes))
        (set-window-buffer (agent-shell-studio-state--layout-window-for-role :editor)
                           content)
        (agent-shell-studio-toggle-editor)
        (should-not (get-buffer-window content))
        (should (memq :editor (agent-shell-studio-state-hidden-roles "wmt:panes")))
        (agent-shell-studio-toggle-editor)
        (should (eq (window-buffer
                     (agent-shell-studio-state--layout-window-for-role :editor))
                    content))))))

(ert-deftest agent-shell-studio-state--editor-buffer/rejects-dead-and-managed-memory ()
  "A killed or managed remembered editor falls back to an open file."
  (let ((agent-shell-studio-state--last-editor-buffer nil)
        (file (generate-new-buffer " *wmt-remembered-editor-file*"))
        (managed (generate-new-buffer " *wmt-remembered-editor-managed*"))
        (dead (generate-new-buffer " *wmt-remembered-editor-dead*")))
    (unwind-protect
        (progn
          (with-current-buffer file
            (setq-local buffer-file-name "/tmp/wmt-remembered-editor.el"))
          (with-current-buffer managed (setq major-mode 'ghostel-mode))
          (kill-buffer dead)
          (cl-letf (((symbol-function 'agent-shell-studio-state--layout-window-for-role)
                     (lambda (_role) nil))
                    ((symbol-function 'buffer-list)
                     (lambda (&optional _frame) (list file))))
            (dolist (remembered (list dead managed))
              (setq agent-shell-studio-state--last-editor-buffer remembered)
              (should (eq (agent-shell-studio-state--editor-buffer) file)))))
      (mapc #'kill-buffer (list file managed)))))

(ert-deftest agent-shell-studio-state-apply-layout/omitted-id-preserves-resolver-inference ()
  "Resolve virtual visibility without changing the layout resolver contract."
  (wmt--with-pane-layout
    (let* ((shell (alist-get :agent-shell wmt-role-buffers))
           (id agent-shell-studio--downloads-workspace-id)
           (agent-shell-studio-state-workspace-id-resolver-function
            (lambda (passed-id directory buffer)
              (should-not passed-id)
              (should (equal directory wmt-dir))
              (should (eq buffer shell))
              id))
           (agent-shell-studio-state-layout-resolver-function
            (lambda (passed-id directory buffer)
              (should-not passed-id)
              (should (equal directory wmt-dir))
              (should (eq buffer shell))
              '(left-right :editor :agent-shell))))
      (agent-shell-studio-state-set-role-hidden id :editor t)
      (agent-shell-studio-state-apply-layout wmt-dir shell)
      (should-not (agent-shell-studio-state--layout-window-for-role :editor))
      (should (eq (window-buffer (selected-window)) shell)))))

(ert-deftest agent-shell-studio-toggle/no-sidebar-retains-terminal-context ()
  "First use keeps the project context after terminal cwd changes."
  (let* ((directory "/tmp/wmt-fallback-project/")
         (file (generate-new-buffer " *wmt-fallback-file*"))
         (agent-shell-studio--fallback-context nil)
         (agent-shell-studio--last-shell (make-hash-table :test #'equal))
         (agent-shell-studio--layout-overrides (make-hash-table :test #'equal))
         (agent-shell-studio-state--hidden-roles (make-hash-table :test #'equal))
         (agent-shell-studio-state--last-editor-buffer nil)
         (agent-shell-studio-state-layout '(left-right :editor :terminal))
         (agent-shell-studio-state-layout-resolver-function nil)
         (agent-shell-studio-state-workspace-id-resolver-function nil)
         (agent-shell-studio-state-side-panels (list (cons agent-shell-studio-buffer-name #'ignore)))
         (creations 0)
         terminal)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (with-current-buffer file
            (setq-local default-directory directory)
            (setq-local buffer-file-name (concat directory "file.el")))
          (switch-to-buffer file)
          (set-window-parameter (selected-window) 'agent-shell-studio-layout-role nil)
          (cl-letf (((symbol-function 'agent-shell-studio-current-selection)
                     (lambda () nil))
                    ((symbol-function 'agent-shell-studio--buffer) (lambda () nil))
                    ((symbol-function 'agent-shell-studio--project-root)
                     (lambda (dir) dir))
                    ((symbol-function 'agent-shell-buffers) (lambda () nil))
                    ((symbol-function 'agent-shell-studio-state--first-agent-shell-for-dir)
                     (lambda (_dir) nil))
                    ((symbol-function 'agent-shell-studio-state--existing-magit)
                     (lambda (_dir) nil))
                    ((symbol-function 'agent-shell-studio-state--ensure-side-panel)
                     (lambda (&rest _) (ert-fail "Toggle opened a side panel")))
                    ((symbol-function 'agent-shell-studio-terminal-for-directory)
                     (lambda (dir)
                       (should (equal dir directory))
                       terminal))
                    ((symbol-function 'agent-shell-studio-ensure-terminal)
                     (lambda (dir)
                       (should (equal dir directory))
                       (cl-incf creations)
                       (setq terminal (generate-new-buffer " *wmt-fallback-terminal*"))
                       (with-current-buffer terminal
                         (setq major-mode 'ghostel-mode)
                         (setq-local default-directory dir))
                       terminal)))
            (agent-shell-studio-toggle-terminal)
            (should (eq (window-buffer (selected-window)) terminal))
            (with-current-buffer terminal
              (setq-local default-directory "/tmp/wmt-somewhere-else/"))
            (agent-shell-studio-toggle-terminal)
            (should-not (get-buffer-window terminal))
            (should (buffer-live-p terminal))
            (should (= creations 1))
            (should (equal (agent-shell-studio-state-hidden-roles directory) '(:terminal)))
            (should (equal (plist-get agent-shell-studio--fallback-context
                                      :directory)
                           directory))))
      (when (buffer-live-p terminal) (kill-buffer terminal))
      (kill-buffer file))))

(ert-deftest agent-shell-studio-toggle/render-error-restores-layout-and-visibility ()
  "An unsuccessful layout render rolls back both windows and visibility."
  (wmt--with-pane-layout
    (let ((before (current-window-configuration)))
      (cl-letf (((symbol-function 'agent-shell-studio-state--apply-context)
                 (lambda (&rest _)
                   (delete-other-windows)
                   (error "Simulated split failure"))))
        (should-error (agent-shell-studio-toggle-magit)))
      (should-not (agent-shell-studio-state-hidden-roles "wmt:panes"))
      (should (compare-window-configurations
               before (current-window-configuration)))
      (dolist (entry wmt-role-buffers)
        (should (get-buffer-window (cdr entry)))))))

(ert-deftest agent-shell-studio-toggle/visibility-isolated-for-same-directory ()
  "Switching raw and virtual workspaces sharing a directory keeps visibility."
  (wmt--with-pane-layout
    (let ((raw-id (abbreviate-file-name wmt-dir))
          (virtual-id agent-shell-studio--downloads-workspace-id))
      (plist-put wmt-context :workspace-id raw-id)
      (agent-shell-studio-toggle-magit)
      (plist-put wmt-context :workspace-id virtual-id)
      (agent-shell-studio-state-apply-layout
       wmt-dir (plist-get wmt-context :agent-buffer) nil virtual-id)
      (should (get-buffer-window (alist-get :magit wmt-role-buffers)))
      (agent-shell-studio-toggle-terminal)
      (dolist (id (list raw-id virtual-id raw-id))
        (plist-put wmt-context :workspace-id id)
        (agent-shell-studio-state-apply-layout
         wmt-dir (plist-get wmt-context :agent-buffer) nil id)
        (should (eq (not (null (get-buffer-window
                               (alist-get :magit wmt-role-buffers))))
                    (equal id virtual-id)))
        (should (eq (not (null (get-buffer-window
                               (alist-get :terminal wmt-role-buffers))))
                    (equal id raw-id))))
      (should (equal (agent-shell-studio-state-hidden-roles raw-id) '(:magit)))
      (should (equal (agent-shell-studio-state-hidden-roles virtual-id) '(:terminal))))))

(ert-deftest agent-shell-studio--goto/does-not-reopen-hidden-target ()
  "Activating a shell tab or Magit header must respect its hidden pane."
  (wmt--with-pane-layout
    (let* ((id (plist-get wmt-context :workspace-id))
           (shell (alist-get :agent-shell wmt-role-buffers))
           (magit (alist-get :magit wmt-role-buffers))
           (agent-shell-studio-card--entries (list (cons id (agent-shell-studio--make-workspace-row :magits (list (vector magit nil nil nil "" wmt-dir)) :selected-magit magit :checkouts (list wmt-dir)))))
           (agent-shell-studio--selected-shell shell))
      (cl-letf (((symbol-function 'agent-shell-studio--apply-layout)
                 (lambda (_id _shell)
                   (agent-shell-studio-state-apply-layout wmt-dir shell nil id))))
        (agent-shell-studio-toggle-agent-shell)
        (agent-shell-studio--goto id)
        (should-not (get-buffer-window shell))
        (should (memq :agent-shell (agent-shell-studio-state-hidden-roles id)))
        (setq agent-shell-studio--selected-shell nil)
        (agent-shell-studio-toggle-magit)
        (agent-shell-studio--goto id)
        (should-not (get-buffer-window magit))
        (should (memq :magit (agent-shell-studio-state-hidden-roles id)))))))

(ert-deftest agent-shell-studio-new-project/reads-filesystem-directory ()
  "Use filesystem completion when opening a new workspace."
  (let ((panel (generate-new-buffer " *wmt-open-directory*"))
        (ordinary (make-temp-file "wmt-open-directory-" t))
        (downloads (make-temp-file "wmt-open-downloads-" t))
        input
        prompt
        shell-call
        selection)
    (unwind-protect
        (with-current-buffer panel
          (setq-local agent-shell-studio-card--entries nil)
          (cl-letf (((symbol-function 'agent-shell-studio--buffer)
                     (lambda () panel))
                    ((symbol-function 'read-directory-name)
                     (lambda (asked &rest _)
                       (setq prompt asked)
                       input))
                    ((symbol-function 'agent-shell-studio--project-root)
                     (lambda (_dir) nil))
                    ((symbol-function
                      'agent-shell-studio--downloads-directory-p)
                     (lambda (dir)
                       (equal (file-name-as-directory
                               (expand-file-name dir))
                              (file-name-as-directory downloads))))
                    ((symbol-function 'agent-shell)
                     (lambda (&optional new)
                       (setq shell-call (list default-directory new))))
                    ((symbol-function 'agent-shell-studio--resync) #'ignore)
                    ((symbol-function 'agent-shell-studio--select)
                     (lambda (id shell &optional _no-layout)
                       (setq selection (list id shell))))
                    ((symbol-function 'run-with-timer) #'ignore))
            (dolist (case `((,ordinary
                             . ,(abbreviate-file-name
                                 (file-name-as-directory ordinary)))
                            (,downloads
                             . ,agent-shell-studio--downloads-workspace-id)))
              (setq input (car case)
                    prompt nil
                    shell-call nil
                    selection nil)
              (agent-shell-studio-new-project)
              (should (equal prompt "Directory: "))
              (should
               (equal shell-call
                      (list (file-name-as-directory
                             (expand-file-name input))
                            t)))
              (should (equal selection (list (cdr case) nil))))))
      (when (buffer-live-p panel)
        (kill-buffer panel))
      (delete-directory ordinary t)
      (delete-directory downloads t))))

(ert-deftest agent-shell-studio--positions/expanded-all ()
  (let ((agent-shell-studio-collapse-others nil))
    (should (equal (agent-shell-studio--positions (wmt--entries))
                   '(("~/a/" . s1) ("~/a/" . s2) ("~/b/") ("~/c/" . s3))))))

(ert-deftest agent-shell-studio--positions/collapse-others ()
  (let ((agent-shell-studio-collapse-others t))
    ;; Unselected c collapses to a header stop; selected a keeps its
    ;; shell stops.
    (should (equal (agent-shell-studio--positions (wmt--entries))
                   '(("~/a/" . s1) ("~/a/" . s2) ("~/b/") ("~/c/"))))))

(ert-deftest agent-shell-studio--positions/empty ()
  (should (null (agent-shell-studio--positions nil))))

(ert-deftest agent-shell-studio--step/forward-within-project ()
  (let* ((agent-shell-studio-collapse-others nil)
         (pos (agent-shell-studio--positions (wmt--entries))))
    (should (equal (agent-shell-studio--step pos "~/a/" 's1 1)
                   '("~/a/" . s2)))))

(ert-deftest agent-shell-studio--step/crosses-project-boundary ()
  (let* ((agent-shell-studio-collapse-others nil)
         (pos (agent-shell-studio--positions (wmt--entries))))
    (should (equal (agent-shell-studio--step pos "~/a/" 's2 1) '("~/b/")))
    (should (equal (agent-shell-studio--step pos "~/b/" nil 1) '("~/c/" . s3)))
    (should (equal (agent-shell-studio--step pos "~/b/" nil -1) '("~/a/" . s2)))))

(ert-deftest agent-shell-studio--step/clamps-at-ends ()
  (let* ((agent-shell-studio-collapse-others nil)
         (pos (agent-shell-studio--positions (wmt--entries))))
    (should (equal (agent-shell-studio--step pos "~/a/" 's1 -1) '("~/a/" . s1)))
    (should (equal (agent-shell-studio--step pos "~/c/" 's3 1) '("~/c/" . s3)))))

(ert-deftest agent-shell-studio--step/missing-selection-goes-first ()
  (let* ((agent-shell-studio-collapse-others nil)
         (pos (agent-shell-studio--positions (wmt--entries))))
    (should (equal (agent-shell-studio--step pos "~/zz/" nil 1) '("~/a/" . s1)))))

(ert-deftest agent-shell-studio--default-shell/first-or-nil ()
  (let ((agent-shell-studio--last-shell (make-hash-table :test #'equal)))
    (should (eq (agent-shell-studio--default-shell (wmt--entries) "~/a/") 's1))
    (should (null (agent-shell-studio--default-shell (wmt--entries) "~/b/")))
    (should (eq (agent-shell-studio--default-shell (wmt--entries) "~/c/") 's3))))

(ert-deftest agent-shell-studio--default-shell/remembers-last-selected ()
  (let ((agent-shell-studio--last-shell (make-hash-table :test #'equal)))
    (puthash "~/a/" 's2 agent-shell-studio--last-shell)
    ;; The remembered shell wins over the first sub-tab ...
    (should (eq (agent-shell-studio--default-shell (wmt--entries) "~/a/") 's2))
    ;; ... unless it is gone from the project — fall back to the first.
    (puthash "~/c/" 'dead agent-shell-studio--last-shell)
    (should (eq (agent-shell-studio--default-shell (wmt--entries) "~/c/") 's3))))

(ert-deftest agent-shell-studio-navigation/browse-workspaces-without-activation ()
  "Browsing headers preserves layout, shell selection, and attention markers."
  (let* ((agent-shell-studio-card--entries (wmt--entries))
         (agent-shell-studio-card--selected-id "~/a/")
         (agent-shell-studio--selected-shell 's1)
         (agent-shell-studio--navigation-level 'workspaces)
         (agent-shell-studio--navigation-id "~/a/")
         (agent-shell-studio--last-shell (make-hash-table :test #'equal))
         (agent-shell-studio--unseen-done (make-hash-table :test #'eq))
         (windows (window-state-get nil t))
         (window (selected-window)))
    (puthash "~/a/" 's2 agent-shell-studio--last-shell)
    (puthash 's3 t agent-shell-studio--unseen-done)
    (cl-letf (((symbol-function 'agent-shell-studio--show-navigation) #'ignore)
              ((symbol-function 'agent-shell-studio--entries)
               (lambda () (ert-fail "Browsing rebuilt entries")))
              ((symbol-function 'agent-shell-studio--resync)
               (lambda () (ert-fail "Browsing resynced active selection")))
              ((symbol-function 'agent-shell-studio--apply-layout)
               (lambda (&rest _) (ert-fail "Browsing applied a layout"))))
      (agent-shell-studio-prev)
      (should (equal agent-shell-studio--navigation-id "~/a/"))
      (agent-shell-studio-next)
      (should (equal agent-shell-studio--navigation-id "~/b/"))
      (agent-shell-studio-next)
      (should (equal agent-shell-studio--navigation-id "~/c/"))
      (agent-shell-studio-next)
      (should (equal agent-shell-studio--navigation-id "~/c/"))
      (agent-shell-studio-prev)
      (should (equal agent-shell-studio--navigation-id "~/b/"))
      (should (eq agent-shell-studio--navigation-level 'workspaces))
      (should (equal agent-shell-studio-card--selected-id "~/a/"))
      (should (eq agent-shell-studio--selected-shell 's1))
      (should (eq (gethash "~/a/" agent-shell-studio--last-shell) 's2))
      (should (= (hash-table-count agent-shell-studio--last-shell) 1))
      (should (gethash 's3 agent-shell-studio--unseen-done))
      (should (eq (selected-window) window))
      (should (equal (window-state-get nil t) windows)))))

(ert-deftest agent-shell-studio-navigation/activate-then-focus-shell ()
  "First RET applies the remembered shell; second RET moves focus to it."
  (let ((panel (generate-new-buffer " *wmt-navigation-manager*"))
        (shell (generate-new-buffer " *wmt-navigation-shell*")))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (let* ((manager-window (selected-window))
                 (shell-window (split-window manager-window nil 'right))
                 (agent-shell-studio--last-shell (make-hash-table :test #'equal))
                 (agent-shell-studio--unseen-done (make-hash-table :test #'eq))
                 applied)
            (set-window-buffer manager-window panel)
            (set-window-buffer shell-window shell)
            (puthash "~/c/" shell agent-shell-studio--last-shell)
            (puthash shell t agent-shell-studio--unseen-done)
            (with-current-buffer panel
              (setq-local agent-shell-studio-card--entries (wmt--entries))
              (aset (car (agent-shell-studio--workspace-row-shells (cdr (assoc "~/c/" agent-shell-studio-card--entries))))
                    0 shell)
              (setq-local agent-shell-studio-card--selected-id "~/a/")
              (setq-local agent-shell-studio--selected-shell 's1)
              (setq-local agent-shell-studio--navigation-level 'workspaces)
              (setq-local agent-shell-studio--navigation-id "~/c/")
              (cl-letf (((symbol-function 'agent-shell-studio--resync) #'ignore)
                        ((symbol-function 'agent-shell-studio--show-navigation) #'ignore)
                        ((symbol-function 'agent-shell-studio--apply-layout)
                         (lambda (id buffer)
                           (push (list id buffer) applied))))
                (agent-shell-studio-activate)
                (should (equal applied (list (list "~/c/" shell))))
                (should (eq (selected-window) manager-window))
                (should (equal agent-shell-studio-card--selected-id "~/c/"))
                (should (eq agent-shell-studio--selected-shell shell))
                (should (eq agent-shell-studio--navigation-level 'shells))
                (should-not (gethash shell agent-shell-studio--unseen-done))
                (agent-shell-studio-activate)
                (should (eq (selected-window) shell-window))
                (should (eq (window-buffer (selected-window)) shell))))))
      (when (buffer-live-p panel)
        (kill-buffer panel))
      (when (buffer-live-p shell)
        (kill-buffer shell)))))

(ert-deftest agent-shell-studio-navigation/shells-stay-in-active-workspace ()
  "Shell navigation previews siblings and clamps at both ends."
  (let ((agent-shell-studio-card--entries (wmt--entries))
        (agent-shell-studio-card--selected-id "~/a/")
        (agent-shell-studio--selected-shell 's1)
        (agent-shell-studio--navigation-level 'shells)
        (agent-shell-studio--navigation-id "~/a/")
        (agent-shell-studio--last-shell (make-hash-table :test #'equal))
        (agent-shell-studio--unseen-done (make-hash-table :test #'eq))
        applied)
    (cl-letf (((symbol-function 'agent-shell-studio--resync) #'ignore)
              ((symbol-function 'agent-shell-studio--show-navigation) #'ignore)
              ((symbol-function 'agent-shell-studio--apply-layout)
               (lambda (id shell) (push (list id shell) applied))))
      (agent-shell-studio-prev)
      (should (eq agent-shell-studio--selected-shell 's1))
      (should-not applied)
      (agent-shell-studio-next)
      (should (eq agent-shell-studio--selected-shell 's2))
      (agent-shell-studio-next)
      (should (eq agent-shell-studio--selected-shell 's2))
      (should (equal agent-shell-studio-card--selected-id "~/a/"))
      (should-not applied)
      (agent-shell-studio-prev)
      (should (eq agent-shell-studio--selected-shell 's1))
      (should (equal agent-shell-studio-card--selected-id "~/a/"))
      (should-not applied))))

(ert-deftest agent-shell-studio-navigation/escape-and-reactivate-current-workspace ()
  "Escape leaves the layout intact; RET still activates an unchanged tab."
  (let ((agent-shell-studio-card--entries (wmt--entries))
        (agent-shell-studio-card--selected-id "~/a/")
        (agent-shell-studio--selected-shell 's2)
        (agent-shell-studio--navigation-level 'shells)
        (agent-shell-studio--navigation-id "~/a/")
        (agent-shell-studio--last-shell (make-hash-table :test #'equal))
        (agent-shell-studio--unseen-done (make-hash-table :test #'eq))
        applied)
    (puthash "~/a/" 's2 agent-shell-studio--last-shell)
    (cl-letf (((symbol-function 'agent-shell-studio--resync) #'ignore)
              ((symbol-function 'agent-shell-studio--show-navigation) #'ignore)
              ((symbol-function 'agent-shell-studio--apply-layout)
               (lambda (id shell) (push (list id shell) applied))))
      (agent-shell-studio-navigate-up)
      (should (eq agent-shell-studio--navigation-level 'workspaces))
      (should (equal agent-shell-studio--navigation-id "~/a/"))
      (should (eq agent-shell-studio--selected-shell 's2))
      (should-not applied)
      (agent-shell-studio-next)
      (should (equal agent-shell-studio--navigation-id "~/b/"))
      (agent-shell-studio-navigate-up)
      (should (equal agent-shell-studio--navigation-id "~/a/"))
      (should-not applied)
      (agent-shell-studio-activate)
      (should (eq agent-shell-studio--navigation-level 'shells))
      (should (eq agent-shell-studio--selected-shell 's2))
      (should (equal applied '(("~/a/" s2)))))))

(ert-deftest agent-shell-studio-navigation/shellless-workspace ()
  "A bare workspace enters without moving focus or crossing to another tab."
  (let ((agent-shell-studio-card--entries (wmt--entries))
        (agent-shell-studio-card--selected-id "~/a/")
        (agent-shell-studio--selected-shell 's1)
        (agent-shell-studio--navigation-level 'workspaces)
        (agent-shell-studio--navigation-id "~/b/")
        (agent-shell-studio--last-shell (make-hash-table :test #'equal))
        (agent-shell-studio--unseen-done (make-hash-table :test #'eq))
        applied
        focused)
    (cl-letf (((symbol-function 'agent-shell-studio--resync) #'ignore)
              ((symbol-function 'agent-shell-studio--show-navigation) #'ignore)
              ((symbol-function 'agent-shell-studio--apply-layout)
               (lambda (id shell) (push (list id shell) applied)))
              ((symbol-function 'agent-shell-studio--goto)
               (lambda (id) (setq focused id))))
      (agent-shell-studio-activate)
      (should (equal agent-shell-studio-card--selected-id "~/b/"))
      (should-not agent-shell-studio--selected-shell)
      (should (eq agent-shell-studio--navigation-level 'shells))
      (should (equal applied '(("~/b/" nil))))
      (should-not focused)
      (agent-shell-studio-next)
      (agent-shell-studio-prev)
      (should (equal agent-shell-studio-card--selected-id "~/b/"))
      (should (equal applied '(("~/b/" nil))))
      (agent-shell-studio-activate)
      (should (equal focused "~/b/")))))

(ert-deftest agent-shell-studio-navigation/empty-manager ()
  "Empty entries make both levels' navigation and activation harmless."
  (let ((agent-shell-studio-card--entries nil)
        (agent-shell-studio-card--selected-id nil)
        (agent-shell-studio--selected-shell nil)
        (agent-shell-studio--navigation-id nil))
    (cl-letf (((symbol-function 'agent-shell-studio--show-navigation) #'ignore)
              ((symbol-function 'agent-shell-studio--apply-layout)
               (lambda (&rest _) (ert-fail "Empty manager applied a layout")))
              ((symbol-function 'agent-shell-studio--goto)
               (lambda (&rest _) (ert-fail "Empty manager moved focus"))))
      (dolist (level '(workspaces shells))
        (let ((agent-shell-studio--navigation-level level))
          (agent-shell-studio-next)
          (agent-shell-studio-prev)
          (agent-shell-studio-activate)
          (agent-shell-studio-navigate-up)
          (should-not agent-shell-studio-card--selected-id)
          (should-not agent-shell-studio--selected-shell))))))

(ert-deftest agent-shell-studio-navigation/actions-require-entering-browsed-workspace ()
  "Selection-dependent commands cannot act on a different committed workspace."
  (let ((panel (generate-new-buffer " *wmt-navigation-guard*"))
        (shell (generate-new-buffer " *wmt-navigation-guard-shell*"))
        (other (generate-new-buffer " *wmt-navigation-guard-other*"))
        (message "Press RET to enter the highlighted workspace first"))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (let ((manager-window (selected-window))
                (other-window (split-window-right)))
            (set-window-buffer manager-window panel)
            (set-window-buffer other-window other)
            (with-current-buffer panel
              (setq-local agent-shell-studio-card--entries (wmt--entries))
              (let ((row (cdar agent-shell-studio-card--entries)))
                (setf (agent-shell-studio--workspace-row-magits row) (list (vector other nil nil nil "" "~/a/")))
                (setf (agent-shell-studio--workspace-row-selected-magit row) other))
              (setq-local agent-shell-studio-card--selected-id "~/a/")
              (setq-local agent-shell-studio--selected-shell shell)
              (setq-local agent-shell-studio--navigation-level 'workspaces)
              (setq-local agent-shell-studio--navigation-id "~/c/")
              (cl-letf (((symbol-function 'agent-shell-studio--buffer)
                         (lambda () panel))
                        ((symbol-function 'read-string)
                         (lambda (&rest _) (ert-fail "Prompted before activation")))
                        ((symbol-function 'completing-read)
                         (lambda (&rest _) (ert-fail "Prompted before activation")))
                        ((symbol-function 'yes-or-no-p)
                         (lambda (&rest _) (ert-fail "Confirmed before activation")))
                        ((symbol-function 'agent-shell)
                         (lambda (&rest _) (ert-fail "Created a shell before activation")))
                        ((symbol-function 'agent-shell-restart)
                         (lambda () (ert-fail "Restarted a shell before activation")))
                        ((symbol-function 'magit-status-setup-buffer)
                         (lambda (&rest _) (ert-fail "Opened Magit before activation")))
                        ((symbol-function 'pop-to-buffer)
                         (lambda (&rest _) (ert-fail "Changed focus before activation")))
                        ((symbol-function 'agent-shell-studio--resync)
                         (lambda () (ert-fail "Changed selection before activation")))
                        ((symbol-function 'agent-shell-studio--apply-layout)
                         (lambda (&rest _) (ert-fail "Applied layout before activation")))
                        ((symbol-function 'agent-shell-studio--toggle-context)
                         (lambda () (ert-fail "Toggled a pane before activation"))))
                (dolist (command '(agent-shell-studio-kill
                                   agent-shell-studio-new-shell
                                   agent-shell-studio-restart-shell
                                   agent-shell-studio-set-mode
                                   agent-shell-studio-set-model
                                   agent-shell-studio-interrupt
                                   agent-shell-studio-view-traffic
                                   agent-shell-studio-rename
                                   agent-shell-studio-move-magit-up
                                   agent-shell-studio-move-magit-down
                                   agent-shell-studio-move-project-up
                                   agent-shell-studio-move-project-down
                                   agent-shell-studio-promote-project
                                   agent-shell-studio-pull
                                   agent-shell-studio-push
                                   agent-shell-studio-fetch
                                   agent-shell-studio-branch
                                   agent-shell-studio-magit-status
                                   agent-shell-studio-set-layout
                                   agent-shell-studio-toggle-agent-shell
                                   agent-shell-studio-toggle-editor
                                   agent-shell-studio-toggle-magit
                                   agent-shell-studio-toggle-terminal))
                  (ert-info ((symbol-name command))
                    (should (equal (cadr (should-error (call-interactively command)
                                                      :type 'user-error))
                                   message))))
                ;; Both the bare-header kill path and noninteractive layout
                ;; entrypoint must check the same guard before taking action.
                (let ((agent-shell-studio--selected-shell nil))
                  (should (equal (cadr (should-error (agent-shell-studio-kill)
                                                    :type 'user-error))
                                 message)))
                (should (equal (cadr (should-error
                                     (agent-shell-studio-set-layout :default)
                                     :type 'user-error))
                               message))
                (should (equal agent-shell-studio-card--selected-id "~/a/"))
                (should (equal agent-shell-studio--navigation-id "~/c/"))
                (should (eq agent-shell-studio--selected-shell shell))
                (should (eq (selected-window) manager-window))
                ;; Browsing the already-active header needs no extra RET.
                (setq agent-shell-studio--navigation-id "~/a/")
                (should-not (agent-shell-studio--require-active-workspace))
                (should (eq (agent-shell-studio--require-shell) shell))
                (should (eq (agent-shell-studio--selected-magit) other))
                ;; A stale cursor in an unfocused panel must not block
                ;; global commands that intentionally use active context.
                (setq agent-shell-studio--navigation-id "~/c/")
                (select-window other-window)
                (with-current-buffer panel
                  (should-not (agent-shell-studio--require-active-workspace))
                  (should (eq (agent-shell-studio--require-shell) shell))
                  (should (eq (agent-shell-studio--selected-magit) other)))))))
      (kill-buffer panel)
      (kill-buffer shell)
      (kill-buffer other))))

(ert-deftest agent-shell-studio-navigation/cached-cursor-refresh-and-entry ()
  "Browse with the original tab styling while keeping layout context committed."
  (let ((panel (generate-new-buffer " *wmt-navigation-render*"))
        (other (generate-new-buffer " *wmt-navigation-other*"))
        (agent-shell-studio-collapse-others t)
        (agent-shell-studio--last-shell (make-hash-table :test #'equal))
        (agent-shell-studio--unseen-done (make-hash-table :test #'eq)))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (let ((manager-window (selected-window))
                (other-window (split-window-right)))
            (set-window-buffer manager-window panel)
            (set-window-buffer other-window other)
            (with-current-buffer panel
              (agent-shell-studio-mode)
              (agent-shell-studio--stop-refresh)
              (setq agent-shell-studio-card--entries (wmt--entries)
                    agent-shell-studio-card--selected-id "~/a/"
                    agent-shell-studio--selected-shell 'wmt-shell-0
                    agent-shell-studio--navigation-id "~/a/")
              ;; Make the active card taller than the viewport to exercise
              ;; independent header and shell scrolling through cached rows.
              (setf (agent-shell-studio--workspace-row-shells (cdar agent-shell-studio-card--entries))
                    (cl-loop for i below 20
                             collect (vector (intern (format "wmt-shell-%d" i)) nil nil nil nil nil nil nil nil nil 0 nil nil)))
              (setf (agent-shell-studio--workspace-row-selected-shell (cdar agent-shell-studio-card--entries)) 'wmt-shell-0)
              (puthash 's3 t agent-shell-studio--unseen-done)
              (cl-letf (((symbol-function 'agent-shell-studio--buffer)
                         (lambda () panel))
                        ((symbol-function 'agent-shell-studio--header-rows)
                         (lambda (id &rest _)
                           (make-list 3 (list :left id :right ""))))
                        ((symbol-function 'agent-shell-studio--subtab-content-specs)
                         (lambda (_fields &optional _width)
                           '(("shell" "" nil nil)
                             ("status" "" nil nil)
                             ("model" "" nil nil))))
                        ((symbol-function 'agent-shell-studio--entries)
                         (lambda () agent-shell-studio-card--entries))
                        ((symbol-function 'agent-shell-studio--apply-layout)
                         (lambda (&rest _) (ert-fail "Browsing applied layout"))))
                (agent-shell-studio--show-navigation)
                (let ((cache agent-shell-studio-card--cards-cache)
                      (context (agent-shell-studio-current-selection))
                      (other-state (window-state-get other-window t)))
                  (agent-shell-studio-next)
                  (should-not (eq cache agent-shell-studio-card--cards-cache))
                  (should (equal agent-shell-studio--navigation-id "~/b/"))
                  (should (equal (get-text-property (point) 'tabulated-list-id)
                                 "~/b/"))
                  (should (eq (get-text-property (point) 'face) 'success))
                  (should-not (overlays-in (point-min) (point-max)))
                  (agent-shell-studio-next)
                  (should (equal agent-shell-studio--navigation-id "~/c/"))
                  (should (eq (get-text-property (point) 'face) 'success))
                  (let* ((data (agent-shell-studio-card--cards-data))
                         (lines (plist-get data :lines))
                         (positions (plist-get data :card-positions))
                         (active-header (nth (cdr (assoc "~/a/" positions)) lines)))
                    (should-not (eq (get-text-property 0 'face active-header)
                                    'success))
                    (should (seq-some
                             (lambda (line)
                               (eq (get-text-property 0 'agent-shell-studio-shell line)
                                   's3))
                             lines))
                    (should-not (seq-some
                                 (lambda (line)
                                   (eq (get-text-property
                                        0 'agent-shell-studio-shell line)
                                       'wmt-shell-0))
                                 lines)))
                  (should (gethash 's3 agent-shell-studio--unseen-done))
                  (should (equal (agent-shell-studio-current-selection) context))
                  (should (equal (window-state-get other-window t) other-state))
                  (setq cache agent-shell-studio-card--cards-cache)
                  (agent-shell-studio-refresh)
                  (should (eq cache agent-shell-studio-card--cards-cache))
                  (should (equal agent-shell-studio--navigation-id "~/c/"))
                  (should (equal agent-shell-studio-card--selected-id "~/a/"))
                  (should (equal (get-text-property (point) 'tabulated-list-id)
                                 "~/c/"))
                  ;; Timer updates must retain the visual tab and committed
                  ;; context even when entry data invalidates the row cache.
                  (setq agent-shell-studio-card--entries
                        (mapcar (lambda (entry)
                                  (cons (car entry) (copy-sequence (cdr entry))))
                                agent-shell-studio-card--entries))
                  (setf (agent-shell-studio--workspace-row-checkouts (cdr (assoc "~/c/" agent-shell-studio-card--entries))) (list "~/c/"))
                  (agent-shell-studio-refresh)
                  (should-not (eq cache agent-shell-studio-card--cards-cache))
                  (should (equal agent-shell-studio--navigation-id "~/c/"))
                  (should (equal (agent-shell-studio-current-selection) context))
                  (should (equal (window-state-get other-window t) other-state))
                  (should (equal (get-text-property (point) 'tabulated-list-id)
                                 "~/c/"))
                  (should (eq (get-text-property (point) 'face) 'success))
                  (should-not (overlays-in (point-min) (point-max))))
                ;; A long workspace must scroll to the chosen shell itself,
                ;; not merely to its project header or the bottom of the card.
                (setq agent-shell-studio--navigation-level 'shells
                      agent-shell-studio--selected-shell 'wmt-shell-10)
                (setf (agent-shell-studio--workspace-row-selected-shell (cdar agent-shell-studio-card--entries)) 'wmt-shell-10)
                (agent-shell-studio--show-navigation)
                (should (eq (get-text-property (point) 'agent-shell-studio-shell)
                            'wmt-shell-10))
                (select-window other-window)
                (agent-shell-studio-select)
                (should (eq (selected-window) manager-window))
                (should (eq agent-shell-studio--navigation-level 'workspaces))
                (should (equal agent-shell-studio--navigation-id "~/a/"))
                (should (equal (get-text-property (point) 'tabulated-list-id)
                               "~/a/"))
                (should-not (get-text-property (point) 'agent-shell-studio-shell))
                (should (eq (lookup-key agent-shell-studio-mode-map (kbd "RET"))
                            'agent-shell-studio-activate))
                (should (eq (lookup-key agent-shell-studio-mode-map [escape])
                            'agent-shell-studio-navigate-up))
                (should (eq (lookup-key agent-shell-studio-mode-map (kbd "M-n"))
                            'agent-shell-studio-move-project-down))))))
      (kill-buffer panel)
      (kill-buffer other))))

(ert-deftest agent-shell-studio-navigation/explicit-tab-bindings ()
  "Navigation, naming and reordering have separate, explicit targets."
  (dolist (binding '(("C-n" . agent-shell-studio-next)
                     ("C-p" . agent-shell-studio-prev)
                     ("<down>" . agent-shell-studio-next)
                     ("<up>" . agent-shell-studio-prev)
                     ("n" . agent-shell-studio-rename-workspace)
                     ("N" . agent-shell-studio-rename)
                     ("p" . undefined)
                     ("M-n" . agent-shell-studio-move-project-down)
                     ("M-p" . agent-shell-studio-move-project-up)
                     ("C-M-S-n" . agent-shell-studio-move-magit-down)
                     ("C-M-S-p" . agent-shell-studio-move-magit-up)))
    (ert-info ((car binding))
      (should (eq (lookup-key agent-shell-studio-mode-map (kbd (car binding)))
                  (cdr binding)))))
  ;; Uppercase letters alone do not retain Shift when Control is present.
  (should-not (equal (kbd "C-M-S-n") (kbd "C-M-n")))
  (should-not (equal (kbd "C-M-S-p") (kbd "C-M-p")))
  (should-not (lookup-key agent-shell-studio-mode-map (kbd "C-M-n")))
  (should-not (lookup-key agent-shell-studio-mode-map (kbd "C-M-p")))
  ;; The other card managers keep their existing letter navigation.
  (should (eq (lookup-key agent-shell-studio-card-mode-map (kbd "n")) #'agent-shell-studio-card-next-entry))
  (should (eq (lookup-key agent-shell-studio-card-mode-map (kbd "p")) #'agent-shell-studio-card-prev-entry)))

(ert-deftest agent-shell-studio--sort-shell-fields/stable-first-seen ()
  (let ((agent-shell-studio--shell-order (make-hash-table :test #'eq))
        (agent-shell-studio--shell-order-next 0)
        (s1 [s1 "s1" "Ready" "Auto" "Opus" nil nil nil nil nil 0 nil nil])
        (s2 [s2 "s2" "Working" "Auto" "Opus" nil nil nil nil nil 0 nil nil])
        (k  [k  "k"  "Killed" "Auto" "Opus" nil nil nil nil nil 0 nil nil]))
    ;; The first encounter fixes the display order ...
    (should (equal (mapcar (lambda (sf) (aref sf 0))
                           (agent-shell-studio--sort-shell-fields
                            (list s1 s2 k)))
                   '(s1 s2 k)))
    ;; ... later calls keep it regardless of input order; killed last.
    (should (equal (mapcar (lambda (sf) (aref sf 0))
                           (agent-shell-studio--sort-shell-fields
                            (list k s2 s1)))
                   '(s1 s2 k)))))

(ert-deftest agent-shell-studio--temporary-registration/public-constructor ()
  (let* ((buf (generate-new-buffer " *wmt-public-temp*"))
         (original-register
          (symbol-function 'agent-shell-studio--register-temporary-shell))
         (registrations 0)
         location
         new-shell-args)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--new-shell)
                   (lambda (&rest args)
                     (setq new-shell-args args
                           location (plist-get args :location))
                     (with-current-buffer buf
                       (setq-local default-directory
                                   (file-name-as-directory location)))
                     buf))
                  ((symbol-function 'agent-shell-studio--register-temporary-shell)
                   (lambda (buffer)
                     (setq registrations (1+ registrations))
                     (funcall original-register buffer))))
          (agent-shell-studio--install-temporary-shell-registration)
          (agent-shell-studio--install-temporary-shell-registration)
          (should (eq (agent-shell-new-temp-shell :no-display t) buf))
          (should (= registrations 1))
          (should (eq (plist-get new-shell-args :no-display) t))
          (should (file-directory-p location))
          ;; This assignment is made by the real public constructor after
          ;; `agent-shell--new-shell' returns, before our return filter runs.
          (should (equal
                   (buffer-local-value
                    'agent-shell--pending-directory-cleanup buf)
                   location))
          (should (equal
                   (buffer-local-value
                    'agent-shell-studio--registered-workspace-id buf)
                   agent-shell-studio--temporary-workspace-id))
          ;; Studio remembers the registration after Agent Shell clears its cleanup marker.
          (with-current-buffer buf
            (setq-local agent-shell--pending-directory-cleanup nil))
          (should (agent-shell-studio--temporary-shell-p buf)))
      (wmt--kill-shell-buffers (list buf))
      (when (and location (file-directory-p location))
        (delete-directory location t)))))

(ert-deftest agent-shell-studio--temporary-registration/manager-restart ()
  (let* ((name " *wmt-manager-restart*")
         (dir "/tmp/wmt-manager-restart")
         (old (wmt--make-shell-buffer name dir t))
         (agent-shell-studio--shell-order (make-hash-table :test #'eq))
         (agent-shell-studio--last-shell (make-hash-table :test #'equal))
         (agent-shell-studio--selected-shell old)
         (agent-shell-studio-card--selected-id
          agent-shell-studio--temporary-workspace-id)
         new)
    (puthash old 7 agent-shell-studio--shell-order)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-studio--require-shell)
                   (lambda () old))
                  ((symbol-function 'agent-shell-restart)
                   (lambda (&rest _args)
                     (kill-buffer old)
                     (setq new (wmt--make-shell-buffer name dir))))
                  ((symbol-function 'agent-shell-studio-refresh) #'ignore))
          (agent-shell-studio-restart-shell)
          (should (agent-shell-studio--temporary-shell-p new))
          (should (equal
                   (buffer-local-value
                    'agent-shell-studio--registered-workspace-id new)
                   agent-shell-studio--temporary-workspace-id))
          (should (= (gethash new agent-shell-studio--shell-order) 7))
          (should (eq agent-shell-studio--selected-shell new))
          (should (eq (gethash agent-shell-studio--temporary-workspace-id
                               agent-shell-studio--last-shell)
                      new)))
      (wmt--kill-shell-buffers (list old new)))))

(ert-deftest agent-shell-studio--temporary-registration/adopts-live-shell ()
  (let* ((dir "/tmp/wmt-adopt")
         (buf (wmt--make-shell-buffer " *wmt-adopt*" dir)))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (setq-local agent-shell--pending-directory-cleanup dir))
          (should (agent-shell-studio--temporary-shell-p buf))
          (should (equal
                   (buffer-local-value
                    'agent-shell-studio--registered-workspace-id buf)
                   agent-shell-studio--temporary-workspace-id))
          (with-current-buffer buf
            (setq-local agent-shell--pending-directory-cleanup nil))
          (should (agent-shell-studio--temporary-shell-p buf)))
      (wmt--kill-shell-buffers (list buf)))))

(ert-deftest agent-shell-studio--temporary-registration/no-path-heuristic ()
  (let* ((dir "/tmp/temp-looks-temporary")
         (buf (wmt--make-shell-buffer " *wmt-ordinary*" dir)))
    (unwind-protect
        (progn
          ;; Every real Agent Shell has this general cleanup hook; it says
          ;; nothing about whether the shell owns its directory.
          (with-current-buffer buf
            (add-hook 'kill-buffer-hook #'agent-shell--clean-up nil t))
          (should-not (agent-shell-studio--temporary-shell-p buf))
          (should (equal (agent-shell-studio--workspace-id-for-shell buf)
                         "/tmp/temp-looks-temporary/")))
      (with-current-buffer buf
        (remove-hook 'kill-buffer-hook #'agent-shell--clean-up t))
      (wmt--kill-shell-buffers (list buf)))))

(ert-deftest agent-shell-studio--temporary-registration/unload-removes-advice ()
  (unwind-protect
      (progn
        (agent-shell-studio--install-temporary-shell-registration)
        (should
         (advice-member-p #'agent-shell-studio--register-temporary-shell
                          'agent-shell-new-temp-shell))
        (should-not (agent-shell-studio-unload-function))
        (should-not
         (advice-member-p #'agent-shell-studio--register-temporary-shell
                          'agent-shell-new-temp-shell)))
    (agent-shell-studio--install-temporary-shell-registration)))

(ert-deftest agent-shell-studio--workspace-id-for-shell/virtual-groups ()
  (let ((temp (wmt--make-shell-buffer " *wmt-temp*" "/tmp/wmt-temp" t))
        (downloads (wmt--make-shell-buffer
                    " *wmt-downloads*" (expand-file-name "~/Downloads")))
        (project (wmt--make-shell-buffer " *wmt-project*" "~/Code/project")))
    (unwind-protect
        (progn
          (should (equal (agent-shell-studio--workspace-id-for-shell temp)
                         agent-shell-studio--temporary-workspace-id))
          (should (equal (agent-shell-studio--workspace-id-for-shell downloads)
                         agent-shell-studio--downloads-workspace-id))
          (should (equal (agent-shell-studio--workspace-id-for-shell project)
                         "~/Code/project/")))
      (wmt--kill-shell-buffers (list temp downloads project)))))

(ert-deftest agent-shell-studio-order-shells/excludes-temporary-shells ()
  (let* ((temp (wmt--make-shell-buffer " *wmt-temp*" "/tmp/wmt-temp" t))
         (downloads (wmt--make-shell-buffer
                     " *wmt-downloads*" (expand-file-name "~/Downloads")))
         (project (wmt--make-shell-buffer " *wmt-project*" "~/Code/project"))
         (agent-shell-studio--shell-order (make-hash-table :test #'eq)))
    (unwind-protect
        (progn
          (puthash downloads 1 agent-shell-studio--shell-order)
          (puthash project 2 agent-shell-studio--shell-order)
          (puthash temp 3 agent-shell-studio--shell-order)
          (should (equal (agent-shell-studio-order-shells
                          (list project temp downloads))
                         (list downloads project))))
      (wmt--kill-shell-buffers (list temp downloads project)))))

(ert-deftest agent-shell-studio--entries/groups-virtual-workspaces ()
  (let* ((temp-a (wmt--make-shell-buffer " *wmt-temp-a*" "/tmp/wmt-a" t))
         (temp-b (wmt--make-shell-buffer " *wmt-temp-b*" "/tmp/wmt-b" t))
         (downloads (wmt--make-shell-buffer
                     " *wmt-downloads*" (expand-file-name "~/Downloads")))
         (buffers (list temp-a temp-b downloads))
         (agent-shell-studio--shell-order (make-hash-table :test #'eq))
         (agent-shell-studio--shell-order-next 0)
         (agent-shell-studio--project-order (make-hash-table :test #'equal))
         (agent-shell-studio--project-order-next 0)
         (agent-shell-studio--last-shell (make-hash-table :test #'equal))
         (agent-shell-studio--selected-shell nil)
         (agent-shell-studio-card--selected-id nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () buffers))
                  ((symbol-function 'buffer-list)
                   (lambda (&optional _frame) buffers))
                  ((symbol-function 'agent-shell-studio--shell-fields)
                   (lambda (buf)
                     (vector buf (buffer-name buf) "Ready"
                             "Auto" "test" nil nil nil nil nil 0 nil nil))))
          (let ((entries (agent-shell-studio--entries)))
            (should (= (length entries) 2))
            (should (= (length
                        (agent-shell-studio--workspace-row-shells (cdr (assoc
                                    agent-shell-studio--temporary-workspace-id
                                    entries))))
                       2))
            (should (= (length
                        (agent-shell-studio--workspace-row-shells (cdr (assoc
                                    agent-shell-studio--downloads-workspace-id
                                    entries))))
                       1))))
      (wmt--kill-shell-buffers buffers))))

(ert-deftest agent-shell-studio-capture-workspaces/special-identities ()
  "Keep raw and virtual Downloads distinct and omit Temporary state."
  (let* ((ordinary-dir (file-name-as-directory
                        (expand-file-name "wmt-capture-project"
                                          temporary-file-directory)))
         (downloads-dir (file-name-as-directory
                         (expand-file-name "~/Downloads")))
         (ordinary (wmt--make-shell-buffer
                    " *wmt-capture-project*" ordinary-dir))
         (downloads (wmt--make-shell-buffer
                     " *wmt-capture-downloads*" downloads-dir))
         (temporary (wmt--make-shell-buffer
                     " *wmt-capture-temporary*"
                     (expand-file-name "wmt-capture-temp"
                                       temporary-file-directory)
                     t))
         (magit (generate-new-buffer " *wmt-capture-downloads-magit*"))
         (buffers (list ordinary downloads temporary magit))
         (ordinary-id (agent-shell-studio--workspace-id-for-shell ordinary))
         (raw-downloads-id (agent-shell-studio--canonical-dir downloads-dir))
         (agent-shell-studio--layout-overrides
          (make-hash-table :test #'equal))
         (agent-shell-studio--shell-order (make-hash-table :test #'eq))
         (agent-shell-studio--shell-order-next 3)
         (agent-shell-studio--project-order
          (make-hash-table :test #'equal))
         (agent-shell-studio--project-order-next 4)
         (agent-shell-studio--last-shell (make-hash-table :test #'equal))
         (agent-shell-studio-card--selected-id nil)
         (agent-shell-studio--selected-shell nil))
    (unwind-protect
        (progn
          (with-current-buffer magit
            (setq-local major-mode 'magit-status-mode)
            (setq-local default-directory downloads-dir))
          (puthash ordinary 1 agent-shell-studio--shell-order)
          (puthash downloads 2 agent-shell-studio--shell-order)
          (puthash temporary 3 agent-shell-studio--shell-order)
          (puthash ordinary-id 1 agent-shell-studio--project-order)
          (puthash raw-downloads-id 2 agent-shell-studio--project-order)
          (puthash agent-shell-studio--downloads-workspace-id 3
                   agent-shell-studio--project-order)
          (puthash agent-shell-studio--temporary-workspace-id 4
                   agent-shell-studio--project-order)
          (puthash ordinary-id "Rows" agent-shell-studio--layout-overrides)
          (cl-letf (((symbol-function 'agent-shell-buffers)
                     (lambda () (list temporary downloads ordinary)))
                    ((symbol-function 'buffer-list)
                     (lambda (&optional _frame) (list magit)))
                    ((symbol-function 'agent-shell-studio--shell-fields)
                     (lambda (buffer)
                       (vector buffer (buffer-name buffer) "Ready"
                               "Auto" "test" nil nil nil nil nil 0 nil nil)))
                    ((symbol-function 'agent-shell-studio--magit-fields)
                     (lambda (_dir _buffer)
                       (list "main" "Clean" 'success "")))
                    ((symbol-function 'agent-shell-studio--terminal-live-p)
                     (lambda (dir) (equal dir downloads-dir))))
            (let ((captured (agent-shell-studio-capture-workspaces)))
              (should (equal (mapcar (lambda (record)
                                       (plist-get record :id))
                                     captured)
                             (list ordinary-id
                                   raw-downloads-id
                                   agent-shell-studio--downloads-workspace-id)))
              (should-not
               (seq-find
                (lambda (record)
                  (equal (plist-get record :id)
                         agent-shell-studio--temporary-workspace-id))
                captured))
              (let ((ordinary-record (nth 0 captured))
                    (raw-record (nth 1 captured))
                    (virtual-record (nth 2 captured)))
                (should (equal (plist-get ordinary-record :layout) "Rows"))
                (should (eq (plist-get raw-record :layout) :default))
                (should (eq (plist-get virtual-record :layout) :default))
                (should (equal (plist-get raw-record :magit-buffers) (list magit)))
                (should-not (plist-get raw-record :agent-buffers))
                (should-not (plist-get raw-record :terminal-directories))
                (should-not (plist-get virtual-record :magit-buffers))
                (should (equal (plist-get virtual-record :agent-buffers)
                               (list downloads)))
                ;; Ghostel is directory-scoped and has one owner; prefer the
                ;; shell-bearing virtual workspace over raw Magit.
                (should (equal (plist-get virtual-record :terminal-directories) (list (plist-get virtual-record :directory))))))))
      (wmt--kill-shell-buffers buffers))))

(ert-deftest agent-shell-studio-set-layout/exact-context-and-clear ()
  "Set and clear an override without losing a virtual workspace ID."
  (let* ((dir (file-name-as-directory (expand-file-name "~/Downloads")))
         (shell (wmt--make-shell-buffer " *wmt-layout-command*" dir))
         (manager (get-buffer-create agent-shell-studio-buffer-name))
         (rows (cdr (assoc "Rows" agent-shell-studio-state-layout-presets)))
         (default '(left-right :agent-shell :editor))
         (agent-shell-studio--layout-overrides
          (make-hash-table :test #'equal))
         (agent-shell-studio-state-layout default)
         (roles (list (cons :agent-shell shell) '(:magit) '(:terminal)))
         (context (list :workspace-id agent-shell-studio--downloads-workspace-id
                        :directory (agent-shell-studio--canonical-dir dir)
                        :agent-buffer shell :role-buffers roles))
         calls)
    (unwind-protect
        (progn
          (with-current-buffer manager
            (setq-local agent-shell-studio-card--selected-id
                        agent-shell-studio--downloads-workspace-id)
            (setq-local agent-shell-studio--selected-shell shell)
            (setq-local agent-shell-studio-card--spec nil)
            (setq-local agent-shell-studio-card--entries
                        `((,agent-shell-studio--downloads-workspace-id
                           . [([,shell "Downloads" "Ready" "Auto"
                                           "test" nil nil nil nil nil 0 nil nil]) ,shell t nil nil nil]))))
          (cl-letf (((symbol-function 'agent-shell-studio-state--apply-context)
                     (lambda (&rest args) (push args calls))))
            (agent-shell-studio-set-layout "Rows")
            (should (equal
                     (gethash agent-shell-studio--downloads-workspace-id
                              agent-shell-studio--layout-overrides)
                     "Rows"))
            (should (equal (car calls)
                           (list context :layout rows)))
            (should (equal (agent-shell-studio-current-selection) context))
            (agent-shell-studio-set-layout :default)
            (should-not
             (gethash agent-shell-studio--downloads-workspace-id
                      agent-shell-studio--layout-overrides))
            (should (equal (car calls)
                           (list context :layout default))))
          (should (eq (lookup-key agent-shell-studio-mode-map (kbd "L"))
                      #'agent-shell-studio-set-layout)))
      (when (buffer-live-p manager)
        (kill-buffer manager))
      (wmt--kill-shell-buffers (list shell)))))

(ert-deftest agent-shell-studio-status-style/git-presets ()
  "Legacy Git presets retain their pill styling in a separate status row."
  (cl-letf (((symbol-function 'agent-shell-studio-git--git-icon) (lambda () nil))
            ((symbol-function 'face-foreground) (lambda (&rest _) "orange")))
    (dolist (style '(classic quiet-git git-left agent-left))
      (let ((agent-shell-studio-status-style style))
        (dolist (width '(26 60))
          (let* ((fields (vector t (make-string 100 ?b) "Modified" 'warning
                                 "↑2 ↓3" nil nil nil))
                 (rows (agent-shell-studio--git-header-rows
                        "~/a-long-path/to/project/" fields width t))
                 (header (cadr rows))
                 (left (plist-get header :left))
                 (right (plist-get header :right))
                 (pill (if (eq style 'git-left) left right))
                 (face (get-text-property 0 'face pill)))
            (should (= (length rows) 3))
            (should (= (length pill) agent-shell-studio-card-status-pill-width))
            (should (equal (string-trim pill) "Modified"))
            (should (<= (+ (length left) (length right) 1) width))
            (should (equal (if (eq style 'git-left) right left) "↑2 ↓3"))
            (should (string-suffix-p "project/" (plist-get (car rows) :left)))
            (should (string-prefix-p "b" (plist-get (nth 2 rows) :left)))
            (should (equal (plist-get (car rows) :right) ""))
            (should (equal (plist-get (nth 2 rows) :right) ""))
            (if (eq style 'quiet-git)
                (progn
                  (should (equal (plist-get face :foreground)
                                 (face-foreground 'warning nil t)))
                  (should (equal (plist-get face :background)
                                 (face-background
                                  'agent-shell-studio-quiet-git-pill-face nil t))))
              (should (equal (plist-get face :foreground) "black")))))))))

(ert-deftest agent-shell-studio-status-style/agent-presets ()
  "Move state/timer and its visual width together; keep permissions distinct."
  (with-temp-buffer
    (cl-letf (((symbol-function 'agent-shell-studio-agent--agent-icon)
               (lambda (_) '("" . 0)))
              ((symbol-function 'display-graphic-p) (lambda (&optional _) nil)))
      (dolist (done '(nil t))
        (let* ((fields (vector (current-buffer) "shell"
                               (propertize "Ready" 'face 'success)
                               "Auto" "Model" "2" nil done 53 nil 0 nil "151k/258k (58%)"))
               (agent-shell-studio-status-style 'classic)
               (original (agent-shell-studio--subtab-content-specs fields)))
          (dolist (style '(quiet-git git-left))
            (let ((agent-shell-studio-status-style style))
              (should (equal (agent-shell-studio--subtab-content-specs fields)
                             original))))
          (let* ((agent-shell-studio-status-style 'agent-left)
                 (moved (agent-shell-studio--subtab-content-specs fields)))
            (should (equal (car moved) (car original)))
            (should (equal (nth 3 moved) (nth 3 original)))
            (should (equal (string-trim (substring (car (nth 2 moved)) 0 13))
                           (if done "✓ Done" "Ready")))
            (should (string-suffix-p " 53s" (car (nth 2 moved))))
            (should (equal (nth 1 (nth 2 moved)) (car (nth 2 original))))
            (should (equal (nth 2 (nth 2 moved)) (nth 3 (nth 2 original))))
            (let* ((rows (agent-shell-studio--sub-rows-for-shell fields t 30 t))
                   (line (plist-get (nth 2 rows) :left)))
              (should (string-match-p (if done "Done" "Ready") line))
              (should (= (string-width line) 30)))))))))

(ert-deftest agent-shell-studio-status-style/agent-left-timer-after-pill ()
  "Pill alignment is independent of duration, including Done's glyph."
  (let ((agent-shell-studio-status-style 'agent-left))
    (cl-letf (((symbol-function 'agent-shell-studio-agent--agent-icon)
               (lambda (_) '("" . 0)))
              ((symbol-function 'display-graphic-p) (lambda (&optional _) nil))
              ((symbol-function 'agent-shell-studio--right-align)
               (lambda (&rest _) (ert-fail "Left pill acquired a leading shim"))))
      (dolist (done '(nil t))
        (dolist (duration '(nil 3 53 83 3603))
          (let* ((fields (vector nil "shell" (propertize "Ready" 'face 'success)
                                 "Auto" "Model" "-" nil done duration nil 0 nil nil))
                 (row (nth 2 (agent-shell-studio--subtab-content-specs fields)))
                 (cell (car row))
                 (pill (substring cell 0 13))
                 (timer (if duration
                            (concat " " (agent-shell-studio-agent--format-duration duration))
                          "")))
            (should (equal (string-trim pill) (if done "✓ Done" "Ready")))
            (should (equal (substring cell 13) timer))
            (should-not (eq (get-text-property 0 'face cell) 'shadow))
            (when duration
              (should (eq (get-text-property 14 'face cell) 'shadow)))
            (when done
              (should (= (nth 2 row) (+ 13 (length timer)))))))))))

(ert-deftest agent-shell-studio-status-style/session-preview-and-reset ()
  "Preview redraws cached rows without touching selection, layouts or windows."
  (let ((panel (generate-new-buffer " *wmt-style-preview*"))
        (agent-shell-studio-status-style 'classic))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer panel)
          (agent-shell-studio-mode)
          (agent-shell-studio--stop-refresh)
          (setq agent-shell-studio-card--entries
                (list (cons "~/project/" [nil nil t ([t "main" "Clean" success "" nil]) t nil]))
                agent-shell-studio-card--selected-id "~/project/"
                agent-shell-studio--navigation-id "~/project/"
                agent-shell-studio--navigation-level 'shells)
          (cl-letf (((symbol-function 'agent-shell-studio--buffer) (lambda () panel))
                    ((symbol-function 'agent-shell-studio-git--git-icon) (lambda () nil))
                    ((symbol-function 'agent-shell-studio--apply-layout)
                     (lambda (&rest _) (ert-fail "Preview applied a layout")))
                    ((symbol-function 'agent-shell-studio--entries)
                     (lambda () (ert-fail "Preview rebuilt entries"))))
            (agent-shell-studio-card--render)
            (let ((original (buffer-string))
                  (entries agent-shell-studio-card--entries)
                  (window (selected-window))
                  (cache agent-shell-studio-card--cards-cache))
              (dolist (style (append (mapcar #'car (cdr agent-shell-studio--status-styles))
                                    '(classic)))
                (agent-shell-studio-cycle-status-style)
                (should (eq agent-shell-studio-status-style style))
                (should-not (eq cache agent-shell-studio-card--cards-cache))
                (setq cache agent-shell-studio-card--cards-cache)
                (should (eq entries agent-shell-studio-card--entries))
                (should (equal agent-shell-studio-card--selected-id "~/project/"))
                (should (equal agent-shell-studio--navigation-id "~/project/"))
                (should (eq agent-shell-studio--navigation-level 'shells))
                (should (eq window (selected-window))))
              (should (equal-including-properties (buffer-string) original))
              (should-error (agent-shell-studio-preview-status-style 'invalid)
                            :type 'user-error)
              (should (eq agent-shell-studio-status-style 'classic))
              (should (eq (lookup-key agent-shell-studio-mode-map (kbd "v"))
                          'agent-shell-studio-cycle-status-style)))))
      (kill-buffer panel))))

(ert-deftest agent-shell-studio-status-style/all-combinations ()
  "All position/tone combinations render independently, including Demure."
  (should (= (length agent-shell-studio-state-status-styles) 36))
  (should (= (length (delete-dups (mapcar #'cdr agent-shell-studio-state-status-styles))) 36))
  (should (= (length (delete-dups (mapcar #'car agent-shell-studio-state-status-styles))) 36))
  ;; Saved sessions using the original Demure preset keep quiet Git pills.
  (should (equal (cdr (assq 'demure agent-shell-studio-state-status-styles))
                 '(:agent-side left :git-side left :agent-tone demure :git-tone quiet)))
  (cl-letf (((symbol-function 'agent-shell-studio-git--git-icon) (lambda () nil))
            ((symbol-function 'face-foreground)
             (lambda (face &rest _) (if (eq face 'success) "green" "orange")))
            ((symbol-function 'agent-shell-studio-agent--agent-icon)
             (lambda (_) '("" . 0)))
            ((symbol-function 'display-graphic-p) (lambda (&optional _) nil)))
    (dolist (entry agent-shell-studio-state-status-styles)
      (let* ((agent-shell-studio-status-style (car entry))
             (options (cdr entry))
             (git-left (eq (plist-get options :git-side) 'left))
             (agent-left (eq (plist-get options :agent-side) 'left))
             (git-fields [t "main" "Modified" warning "↑2 ↓3" nil nil nil ([t "main" "Modified" warning "↑2 ↓3" nil]) t nil])
             (header (cadr (agent-shell-studio--git-header-rows "~/project/" git-fields 40 t)))
             (git-demure (eq (plist-get options :git-tone) 'demure))
             (git-pill (if git-left (plist-get header :left)
                         (plist-get header :right)))
             (git-face (get-text-property 0 'face git-pill)))
        (should (equal (string-trim git-pill) (if git-demure "● Modified" "Modified")))
        (should (equal (plist-get git-face :foreground)
                       (if (memq (plist-get options :git-tone) '(quiet demure))
                           (face-foreground 'warning nil t) "black")))
        (when git-demure (should-not (plist-get git-face :background)))
        (dolist (done '(nil t))
          (let* ((fields (vector nil "shell" (propertize "Ready" 'face 'success)
                                 "Auto" "Model" "-" nil done 53 nil 0 nil nil))
                 (row (nth 2 (agent-shell-studio--subtab-content-specs fields)))
                 (cell (nth (if agent-left 0 1) row))
                 (demure (eq (plist-get options :agent-tone) 'demure))
                 (badge-width (if demure (if done 6 7) 13))
                 (pill (if agent-left (substring cell 0 badge-width) (substring cell 4)))
                 (face (get-text-property 0 'face pill)))
            (should (= (length pill) badge-width))
            (should (equal (string-trim pill)
                           (if demure (if done "✓ Done" "● Ready")
                             (if done "✓ Done" "Ready"))))
            (should (equal (if agent-left (substring cell badge-width) (substring cell 0 4))
                           (if agent-left " 53s" "53s ")))
            ;; Done layers its pill face over the glyph; the padding's
            ;; first face is the complete background/foreground plist.
            (when (and (listp face) (listp (car face)))
              (setq face (car face)))
            (should (equal (plist-get face :foreground)
                           (if (memq (plist-get options :agent-tone) '(quiet demure))
                               (face-foreground 'success nil t) "black")))
            (when demure (should-not (plist-get face :background)))))))))

(ert-deftest agent-shell-studio-status-style/demure-colours-labels-and-review ()
  "Demure keeps each state colour and its text without background fills."
  (cl-letf (((symbol-function 'agent-shell-studio-agent--agent-icon) (lambda (_) '("" . 0)))
            ((symbol-function 'display-graphic-p) (lambda (&optional _) nil)))
    (dolist (style '(demure agent-right-demure-git-left-quiet))
      (should (assq style agent-shell-studio-state-status-styles))
      (let ((agent-shell-studio-status-style style)
            (left (eq style 'demure)))
        (dolist (state '(("Ready" success) ("Working" warning)
                         ("Waiting" font-lock-keyword-face) ("Killed" error)
                         ("Starting..." font-lock-comment-face)
                         ("No Session" font-lock-comment-face) ("Unknown" font-lock-comment-face)))
          (dolist (done '(nil t))
            (let* ((label (if (and done (equal (car state) "Ready")) "Done" (car state)))
                   (marker (if (equal label "Done") "✓" "●"))
                   (fields (vector nil "shell" (propertize (car state) 'face (cadr state))
                                   "Auto" "Model" "2" nil done 53 nil 0 nil nil))
                   (rows (agent-shell-studio--subtab-content-specs fields 50))
                   (badge (nth (if left 0 1) (nth 2 rows)))
                   (start (string-match marker badge))
                   (review (cadr (nth 1 rows))))
              (should (= (length rows) 4))
              (should (equal (substring-no-properties badge)
                             (if left (concat marker " " label " 53s")
                               (concat "53s " marker " " label))))
              (dotimes (index (+ 2 (length label)))
                (let ((face (get-text-property (+ start index) 'face badge)))
                  (when (and (listp face) (listp (car face)))
                    (setq face (car face)))
                  (should (equal (plist-get face :foreground)
                                 (face-foreground (cadr state) nil t)))
                  (should-not (plist-get face :background))))
              (should (equal (substring-no-properties review) "● Review (2)"))
              (dotimes (index (length review))
                (let ((face (get-text-property index 'face review)))
                  (should (equal (plist-get face :foreground) "#ce9178"))
                  (should-not (plist-get face :background)))))))))))

(ert-deftest agent-shell-studio-status-style/demure-done-retains-pill-glyph ()
  "Done reuses the pill's font glyph, with no dot, fill or grid drift."
  (let* ((glyph (string #xf0133))
         (glyph-face '(:family "Symbols Nerd Font Mono" :height 1.0))
         (pixel-width
          (lambda (text)
            (cl-loop for index below (length text)
                     for display = (get-text-property index 'display text)
                     sum (if (eq (car-safe display) 'space)
                             (car (plist-get (cdr display) :width))
                           (if (= (aref text index) #xf0133) 13 10)))))
         requested-icons)
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
              ((symbol-function 'frame-char-width) (lambda (&optional _) 10))
              ((symbol-function 'string-pixel-width) pixel-width)
              ((symbol-function 'agent-shell-studio-agent--agent-icon) (lambda (_) '("" . 0)))
              ((symbol-function 'nerd-icons-mdicon)
               (lambda (name &rest _)
                 (push name requested-icons)
                 (propertize glyph 'face glyph-face 'display '(raise -0.1)))))
      (let* ((pill (car (agent-shell-studio--done-badge
                        '(:foreground "black" :background "green") nil t)))
             (pill-icon (string-match glyph pill)))
        (should pill-icon)
        (dolist (style '(demure agent-right-demure-git-left-quiet))
          (dolist (duration '(nil 53 83))
            (let* ((agent-shell-studio-status-style style)
                   (left (eq style 'demure))
                   (fields (vector nil "shell" (propertize "Ready" 'face 'success)
                                   "Auto" "Model" "-" nil t duration nil 0 nil nil))
                   (row (nth 2 (agent-shell-studio--subtab-content-specs fields 50)))
                   (cell (nth (if left 0 1) row))
                   (columns (nth (if left 2 3) row))
                   (icon (string-match glyph cell))
                   (label (string-match "Done" cell))
                   (timer (and duration (agent-shell-studio-agent--format-duration duration)))
                   (expected-columns
                    (ceiling (+ 13 (* 10 (+ 5 (if timer (1+ (length timer)) 0)))) 10)))
              (should icon)
              (should-not (string-match-p "●\\|✓" cell))
              (should (equal (get-text-property icon 'display cell)
                             (get-text-property pill-icon 'display pill)))
              (should (member glyph-face (get-text-property icon 'face cell)))
              (dolist (index (list icon label))
                (let* ((faces (get-text-property index 'face cell))
                       (faces (if (keywordp (car faces)) (list faces) faces)))
                  (should (equal (plist-get (car faces) :foreground)
                                 (face-foreground 'success nil t)))
                  (dolist (face faces) (should-not (plist-get face :background)))))
              (should (= (funcall pixel-width cell) (* columns 10)))
              (when left
                (should (= icon 0))
                ;; Only the fractional remainder is padded, never a full pill.
                (should (= columns expected-columns)))))))
      (should (= (length requested-icons) 7))
      (should (cl-every (lambda (name) (equal name "nf-md-checkbox_marked_circle"))
                        requested-icons)))))

(ert-deftest agent-shell-studio-card--status-pill/shared-width ()
  "All fixed Git, agent, Done and normal review labels share one width."
  (should (= agent-shell-studio-card-status-pill-width 13))
  (dolist (label '("Clean" "Modified" "Rebasing" "Merging" "Cherry-pick"
                   "Starting..." "No Session" "Ready" "Working" "Waiting"
                   "Killed" "Unknown" "✓ Done" "Review (1)" "Review (99)"))
    (let* ((pill (agent-shell-studio-card--status-pill label 'success))
           (padding (- (length pill) (length label))))
      (should (= (string-width pill) agent-shell-studio-card-status-pill-width))
      (should (equal (string-trim pill) label))
      (should (equal (substring pill 0 (/ padding 2))
                     (make-string (/ padding 2) ?\s)))
      (should (eq (get-text-property 0 'face pill) 'success))))
  (let ((pill (agent-shell-studio-card--status-pill "Review (1234)" 'warning)))
    (should (equal (string-trim pill) "Review (1234)"))
    (should (string-prefix-p " " pill))
    (should (string-suffix-p " " pill))))

(ert-deftest agent-shell-studio-card--status-pill/pixel-centred ()
  "Even-length labels split odd column padding evenly in GUI frames."
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
            ((symbol-function 'frame-char-width) (lambda (&optional _) 14))
            ((symbol-function 'string-pixel-width)
             (lambda (text) (* 14 (length text)))))
    (dolist (label '("Modified" "Clean" "Cherry-pick" "Starting..."))
      (let* ((pill (agent-shell-studio-card--status-pill label 'success))
             (padding (- 13 (length label)))
             (left (get-text-property 0 'display pill))
             (right (get-text-property (1- (length pill)) 'display pill))
             (expected `(space :width (,(/ (* 14 padding) 2)))))
        (should (= (length pill) 13))
        (should (= (string-width pill) 13))
        (should (equal left expected))
        (should (equal right expected))))))

(ert-deftest agent-shell-studio-card--status-pill/centres-visible-glyphs ()
  "Account for the M's left overhang in the live Modified label."
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
            ((symbol-function 'frame-char-width) (lambda (&optional _) 7))
            ((symbol-function 'string-pixel-width) (lambda (_) 56))
            ((symbol-function 'agent-shell-studio-card--text-ink-bounds)
             (lambda (_text _width) '(-1 . 56))))
    (let ((pill (agent-shell-studio-card--status-pill "Modified" 'success)))
      (should (equal (get-text-property 0 'display pill) '(space :width (18))))
      (should (equal (get-text-property 12 'display pill) '(space :width (17))))
      ;; Visible ink starts at 18 - 1 and ends at 18 + 56 in a 91px pill.
      (should (= (+ 18 -1) (- 91 (+ 18 56))))
      (should (= (length pill) 13)))))

(ert-deftest agent-shell-studio-card--text-ink-bounds/font-metrics ()
  "Include overhangs and reject metrics that do not match the rendered font."
  (cl-letf (((symbol-function 'face-attribute) (lambda (&rest _) 'test-font))
            ((symbol-function 'fontp) (lambda (&rest _) t))
            ((symbol-function 'font-get-glyphs)
             (lambda (&rest _) [[0 0 77 49 7 -1 8 9 0 nil]
                                [1 1 100 72 7 0 7 10 1 nil]])))
    (should (equal (agent-shell-studio-card--text-ink-bounds "Md" 14) '(-1 . 14)))
    (should-not (agent-shell-studio-card--text-ink-bounds "Md" 16))))

(ert-deftest agent-shell-studio--pills/shared-width ()
  "Classic Git, shell, Done, permission and Jump pills use the same width."
  (cl-letf ((agent-shell-studio-status-style 'classic)
            ((symbol-function 'agent-shell-studio-git--git-icon) (lambda () nil))
            ((symbol-function 'agent-shell-studio-agent--agent-icon)
             (lambda (_) '("" . 0)))
            ((symbol-function 'display-graphic-p) (lambda (&optional _) nil)))
    (dolist (status '("Clean" "Modified" "Rebasing" "Merging" "Cherry-pick"))
      (let* ((fields (vector t "main" status 'success "" nil nil nil (list (vector t "main" status 'success "" nil)) t nil))
             (row (cadr (agent-shell-studio--git-header-rows "~/project/" fields 40 t))))
        (should (= (string-width (plist-get row :right)) 13))))
    (dolist (status '("Starting..." "No Session" "Ready" "Working" "Waiting"
                     "Killed" "Unknown"))
      (dolist (done '(nil t))
        (let* ((fields (vector nil "shell" (propertize status 'face 'success)
                               "Auto" "Model" "12" nil done nil nil 0 nil nil))
               (rows (agent-shell-studio--subtab-content-specs fields)))
          (should (= (string-width (nth 1 (nth 1 rows))) 13))
          (should (= (string-width (nth 1 (nth 2 rows))) 13)))))
    (should (= (nth 2 (agent-shell-studio--jump-widths nil)) 13))
    (let ((cell (agent-shell-studio--done-badge
                 '(:foreground "black" :background "green") 83)))
      (should (= (cdr cell) (+ (length "1m 23s ") 13)))
      (should (eq (get-text-property 0 'face (car cell)) 'shadow)))))

(ert-deftest agent-shell-studio--header-rows/folder-icon ()
  "Every preset starts the separate path row with the folder icon."
  (dolist (entry agent-shell-studio-state-status-styles)
    (let ((agent-shell-studio-status-style (car entry)))
      (dolist (width '(26 60))
        (dolist (magit '(nil t))
          (dolist (folder '(nil "F"))
            (cl-letf (((symbol-function 'agent-shell-studio--folder-icon)
                       (lambda (&optional face)
                         (should (eq face 'font-lock-keyword-face))
                         folder)))
              (let* ((fields (vector magit "main" "Modified" 'warning
                                     "↑2 ↓3" nil nil nil))
                     (row (car (agent-shell-studio--git-header-rows
                                "~/a/very/long/project/directory/" fields width nil)))
                     (text (plist-get row :left)))
                (when folder
                  (should (string-prefix-p "F " text)))
                (should (eq (get-text-property (if folder 2 0) 'face text)
                            'font-lock-string-face))
                (should (= (plist-get row :left-visual-len)
                           (+ (length text) (if folder 1 0))))
                (should (<= (+ (plist-get row :left-visual-len)
                               (string-width (plist-get row :right)) 1)
                            width))))))))))

(ert-deftest agent-shell-studio--header-rows/separate-path-and-branch-width ()
  "Long branches use the row width without reserving a status/count column."
  (dolist (width '(26 60))
    (dolist (status '("Clean" "Modified" "Conflict"))
      (dolist (ahead '(nil "↑2 ↓2" "↑12345 ↓67890"))
        (dolist (icon '(nil "⑂"))
          (cl-letf (((symbol-function 'agent-shell-studio-git--git-icon)
                     (lambda () icon)))
            (let* ((agent-shell-studio-status-style 'classic)
                   (fields (vector t (make-string 120 ?b) status 'success
                                   ahead nil nil nil))
                   (rows (agent-shell-studio--git-header-rows "~/project/" fields
                                                          width nil))
                   (branch-row (nth 2 rows)))
              (should (= (plist-get branch-row :left-visual-len)
                         (1- width)))
              (should (string-suffix-p "…" (plist-get branch-row :left)))
              (should (equal (plist-get branch-row :right) "")))))))))

(ert-deftest agent-shell-studio--header-rows/status-counts-leave-branch-aligned ()
  "Status and counts share row two; branch icons start row three at the edge."
  (dolist (entry agent-shell-studio-state-status-styles)
    (let ((agent-shell-studio-status-style (car entry))
          (left (eq (plist-get (cdr entry) :git-side) 'left)))
        (dolist (width '(26 60))
          (dolist (ahead '(nil "↑2 ↓3" "↑1234567 ↓7654321"))
            (dolist (icon '(nil "⑂"))
              (cl-letf (((symbol-function 'agent-shell-studio-git--git-icon) (lambda () icon)))
                (let* ((fields (vector t (make-string 100 ?b) "Modified" 'warning
                                       ahead nil nil nil))
                       (rows (agent-shell-studio--git-header-rows "~/project/" fields width t))
                       (status-row (cadr rows))
                       (status (plist-get status-row (if left :left :right)))
                       (counts (plist-get status-row (if left :right :left)))
                       (row (nth 2 rows))
                       (prefix (concat (or icon "") (when icon " ")))
                       (text (plist-get row :left)))
                  (should (string-match-p "Modified" status))
                  (should (<= (+ (string-width status) (string-width counts) 1) width))
                  (if (<= (+ (string-width status) (length ahead) 1) width)
                      (should (equal counts (or ahead "")))
                    (should (string-suffix-p "…" counts)))
                  (should (equal (plist-get row :right) ""))
                  (should (string-prefix-p prefix text))
                  (should (string-prefix-p "b" (substring text (length prefix))))
                  (should (<= (1+ (plist-get row :left-visual-len)) width))
                  (with-temp-buffer
                    (agent-shell-studio-card--render-card-line "" "" width text ""
                                                    (plist-get row :left-visual-len))
                    (should (string-prefix-p prefix (buffer-string))))))))))))

(ert-deftest agent-shell-studio--header-rows/preserves-short-branch ()
  "Leave short branch names and their icon intact on their own row."
  (dolist (icon '(nil "⑂"))
    (cl-letf (((symbol-function 'agent-shell-studio-git--git-icon) (lambda () icon)))
      (let* ((agent-shell-studio-status-style 'classic)
             (fields (vector t "main" "Clean" 'success "↑2 ↓2" nil nil nil (list (vector t "main" "Clean" 'success "↑2 ↓2" nil)) t nil))
             (rows (agent-shell-studio--git-header-rows "~/project/" fields 40 nil))
             (branch-row (nth 2 rows)))
        (should (equal (substring-no-properties (plist-get branch-row :left))
                       (concat icon (when icon " ") "main")))
        (should (= (plist-get branch-row :left-visual-len)
                   (+ 4 (if icon 3 0))))))))

(ert-deftest agent-shell-studio--entries/layout-override-not-rendered ()
  "Keep layout overrides out of the cached entry vector and tab UI."
  (let* ((dir (file-name-as-directory
               (expand-file-name "wmt-layout-override"
                                 temporary-file-directory)))
         (shell (wmt--make-shell-buffer " *wmt-layout-override*" dir))
         (id (agent-shell-studio--workspace-id-for-shell shell))
         (agent-shell-studio--layout-overrides
          (make-hash-table :test #'equal))
         (agent-shell-studio--shell-order (make-hash-table :test #'eq))
         (agent-shell-studio--shell-order-next 0)
         (agent-shell-studio--project-order
          (make-hash-table :test #'equal))
         (agent-shell-studio--project-order-next 0)
         (agent-shell-studio--last-shell (make-hash-table :test #'equal))
         (agent-shell-studio-card--selected-id nil)
         (agent-shell-studio--selected-shell nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () (list shell)))
                  ((symbol-function 'buffer-list)
                   (lambda (&optional _frame) nil))
                  ((symbol-function 'agent-shell-studio--shell-fields)
                   (lambda (buffer)
                     (vector buffer (buffer-name buffer) "Ready"
                             "Auto" "test" "-" nil nil nil nil 0 nil nil))))
          (let ((inherited (cdr (assoc id (agent-shell-studio--entries))))
                (rows (cdr (assoc "Rows" agent-shell-studio-state-layout-presets))))
            (should (agent-shell-studio--workspace-row-shells inherited))
            (puthash id "Rows" agent-shell-studio--layout-overrides)
            (should (equal (cdr (assoc id (agent-shell-studio--entries)))
                           inherited))
            (should (equal (agent-shell-studio-layout-resolver id dir shell)
                           rows))
            (cl-letf (((symbol-function
                        'agent-shell-studio--agent-kind-summary)
                       (lambda (_shells) '("agent" . 5))))
              (let* ((header (agent-shell-studio--header-rows
                              id inherited 60 nil))
                     (text (mapconcat
                            #'substring-no-properties
                            (seq-filter #'stringp (flatten-tree header))
                            " ")))
                (should-not (string-match-p "layout:" text))))
            (puthash id "Removed preset" agent-shell-studio--layout-overrides)
            (should (equal (cdr (assoc id (agent-shell-studio--entries)))
                           inherited))
            (should-not (agent-shell-studio-layout-resolver id dir shell))
            (should (equal (agent-shell-studio--effective-layout id dir shell)
                           agent-shell-studio-state-layout))))
      (wmt--kill-shell-buffers (list shell)))))

(ert-deftest agent-shell-studio-restore-workspaces/reseeds-existing-order ()
  "Saved workspaces lead while unrelated live order and state survive."
  (let* ((dir-a (file-name-as-directory
                 (expand-file-name "wmt-order-a" temporary-file-directory)))
         (dir-b (file-name-as-directory
                 (expand-file-name "wmt-order-b" temporary-file-directory)))
         (saved-a1 (wmt--make-shell-buffer " *wmt-order-a1*" dir-a))
         (saved-a2 (wmt--make-shell-buffer " *wmt-order-a2*" dir-a))
         (unrelated (wmt--make-shell-buffer
                     " *wmt-order-unrelated*"
                     (expand-file-name "wmt-order-unrelated"
                                       temporary-file-directory)))
         (temporary (wmt--make-shell-buffer
                     " *wmt-order-temporary*"
                     (expand-file-name "wmt-order-temp"
                                       temporary-file-directory)
                     t))
         (buffers (list saved-a1 saved-a2 unrelated temporary))
         (unrelated-id (agent-shell-studio--workspace-id-for-shell unrelated))
         (records
          (list
           (wmt--workspace-record
            "A" dir-a :layout "Rows"
            :agent-shells '((:config-id codex :session-id "a1")
                            (:config-id codex :session-id "a2"))
            :magit-directories nil)
           (wmt--workspace-record "B" dir-b :layout :default)))
         (agent-shell-studio--layout-overrides
          (make-hash-table :test #'equal))
         (agent-shell-studio--project-order
          (make-hash-table :test #'equal))
         (agent-shell-studio--project-order-next 4)
         (agent-shell-studio--shell-order (make-hash-table :test #'eq))
         (agent-shell-studio--shell-order-next 4)
         (agent-shell-studio--restore-shell-bases
          (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (puthash "A" "Columns" agent-shell-studio--layout-overrides)
          (puthash "B" "Tall magit" agent-shell-studio--layout-overrides)
          (puthash unrelated-id "Wide agent"
                   agent-shell-studio--layout-overrides)
          (puthash agent-shell-studio--temporary-workspace-id "Narrow agent"
                   agent-shell-studio--layout-overrides)
          (puthash unrelated-id 1 agent-shell-studio--project-order)
          (puthash "B" 2 agent-shell-studio--project-order)
          (puthash "A" 3 agent-shell-studio--project-order)
          (puthash agent-shell-studio--temporary-workspace-id 4
                   agent-shell-studio--project-order)
          (puthash saved-a2 1 agent-shell-studio--shell-order)
          (puthash saved-a1 2 agent-shell-studio--shell-order)
          (puthash unrelated 3 agent-shell-studio--shell-order)
          (puthash temporary 4 agent-shell-studio--shell-order)
          (cl-letf (((symbol-function 'agent-shell-studio--live-entries)
                     (lambda ()
                       `((,unrelated-id . [])
                         ("B" . [])
                         ("A" . [])
                         (,agent-shell-studio--temporary-workspace-id . []))))
                    ((symbol-function 'agent-shell-studio--ordered-live-shells)
                     (lambda ()
                       (list saved-a2 saved-a1 unrelated temporary))))
            (agent-shell-studio-restore-workspaces-begin records))
          ;; Saved override state replaces stale values; unrelated and
          ;; ephemeral runtime choices remain untouched.
          (should (equal (gethash "A" agent-shell-studio--layout-overrides)
                         "Rows"))
          (should-not (gethash "B" agent-shell-studio--layout-overrides))
          (should (equal
                   (gethash unrelated-id agent-shell-studio--layout-overrides)
                   "Wide agent"))
          (should (equal
                   (gethash agent-shell-studio--temporary-workspace-id
                            agent-shell-studio--layout-overrides)
                   "Narrow agent"))
          (should (< (gethash "A" agent-shell-studio--project-order)
                     (gethash "B" agent-shell-studio--project-order)
                     (gethash unrelated-id agent-shell-studio--project-order)
                     (gethash agent-shell-studio--temporary-workspace-id
                              agent-shell-studio--project-order)))

          ;; Both already-open saved shells receive their persisted ordinal;
          ;; unrelated and Temporary shells stay after them, in old order.
          (agent-shell-studio-restore-shell "A" saved-a1 0)
          (agent-shell-studio-restore-shell "A" saved-a2 1)
          (should (< (gethash saved-a1 agent-shell-studio--shell-order)
                     (gethash saved-a2 agent-shell-studio--shell-order)
                     (gethash unrelated agent-shell-studio--shell-order)
                     (gethash temporary agent-shell-studio--shell-order))))
      (wmt--kill-shell-buffers buffers))))

(ert-deftest agent-shell-studio--selection-dir/uses-real-shell-directory ()
  (let ((temp (wmt--make-shell-buffer " *wmt-temp*" "/tmp/wmt-temp" t)))
    (unwind-protect
        (progn
          (should (equal (agent-shell-studio--selection-dir
                          agent-shell-studio--temporary-workspace-id temp)
                         "/tmp/wmt-temp/"))
          (should-not (agent-shell-studio--selection-dir
                       agent-shell-studio--temporary-workspace-id nil)))
      (wmt--kill-shell-buffers (list temp)))))

(ert-deftest agent-shell-studio--jump-format/virtual-header-without-status ()
  (let* ((row (agent-shell-studio--jump-row :path "Downloads" :detail "virtual"
                                           :workspace-id agent-shell-studio--downloads-workspace-id))
         (rows (list row))
         (candidate (car (agent-shell-studio--jump-format
                          rows (agent-shell-studio--jump-widths rows)))))
    (should (string-match-p "Downloads.*virtual" (car candidate)))
    (should (equal (cdr candidate)
                   (cons agent-shell-studio--downloads-workspace-id nil)))))

(ert-deftest agent-shell-studio--jump-stripe-rows/sections-and-faces ()
  "Shade complete rows without changing badges, targets or headers."
  (skip-unless (require 'helm nil t))
  (with-temp-buffer
    (let* ((rows (list (agent-shell-studio--jump-row
                        :path "A" :workspace-id "A" :description "main" :status '("Clean" . success) :detail "original")
                       (agent-shell-studio--jump-row
                        :path (propertize "B" 'face 'font-lock-keyword-face 'display '(space :width 2))
                        :workspace-id "B" :description "branch" :status '("Modified" . warning) :detail "worktree")
                       (agent-shell-studio--jump-row :path "Temporary" :detail "virtual"
                                                    :workspace-id agent-shell-studio--temporary-workspace-id)))
           (candidates (agent-shell-studio--jump-format
                        rows (agent-shell-studio--jump-widths rows)))
           positions headers)
      (dolist (section '("Projects" "Agent Shells"))
        (helm-insert-header section)
        (push (line-beginning-position 0) headers)
        (dolist (candidate candidates)
          (push (point) positions)
          (helm-insert-match candidate #'insert)))
      (setq positions (nreverse positions))
      (let ((before (buffer-string))
            (before-point (point)))
        (setq buffer-read-only t
              buffer-undo-list nil)
        (set-buffer-modified-p nil)
        (agent-shell-studio--jump-stripe-rows)
        ;; Repeated updates must not accumulate duplicate faces.
        (agent-shell-studio--jump-stripe-rows)
        (should (= (point) before-point))
        (should-not (buffer-modified-p))
        (should-not buffer-undo-list)
        (should buffer-read-only)
        (should (equal (substring-no-properties before)
                       (buffer-substring-no-properties (point-min) (point-max))))
        (cl-loop for pos in positions
                 for index from 0
                 for shaded = (= (% index 3) 1)
                 do (goto-char pos)
                 (should (eq (not (null (memq
                                        'agent-shell-studio-jump-alternate-row-face
                                        (ensure-list
                                         (get-text-property pos 'face)))))
                             shaded))
                 (should (eq (get-text-property (line-end-position) 'face)
                             (and shaded
                                  'agent-shell-studio-jump-alternate-row-face)))
                 (should (equal (get-text-property pos 'helm-realvalue)
                                (cdr (nth (% index 3) candidates)))))
        (dolist (pos headers)
          (should (eq (get-text-property pos 'face) 'helm-source-header)))
        (let* ((pos (nth 1 positions))
               (face (get-text-property pos 'face)))
          (should (equal face '(font-lock-keyword-face
                                agent-shell-studio-jump-alternate-row-face)))
          (should (equal (get-text-property pos 'display) '(space :width 2)))
          (goto-char pos)
          (search-forward "Modified")
          (let ((badge-face (get-text-property (1- (point)) 'face)))
            (should (equal (car badge-face)
                           (if-let* ((color (face-foreground 'warning nil t)))
                               (list :foreground "black" :background color)
                             '(:inherit warning))))
            (should (eq (cadr badge-face)
                        'agent-shell-studio-jump-alternate-row-face))))))))

(ert-deftest agent-shell-studio--jump-stripe-rows/filtered-results ()
  "Recompute stripes from rendered matches, not original row indices."
  (skip-unless (require 'helm nil t))
  (with-temp-buffer
    (let ((candidates '(("A" . "A") ("B" . "B") ("C" . "C"))))
      (dolist (matches (list candidates
                             (list (car candidates) (nth 2 candidates))
                             nil))
        (erase-buffer)
        (helm-insert-header "Projects")
        (dolist (candidate matches)
          (helm-insert-match candidate #'insert))
        (agent-shell-studio--jump-stripe-rows)
        (goto-char (point-min))
        (forward-line 1)
        (cl-loop for _candidate in matches
                 for index from 0
                 do (should (eq (get-text-property (point) 'face)
                                (and (cl-oddp index)
                                     'agent-shell-studio-jump-alternate-row-face)))
                 (forward-line 1)))
      (erase-buffer)
      (agent-shell-studio--jump-stripe-rows)
      (should (zerop (buffer-size))))))

(defun wmt--jump-picker-result ()
  "Run the jump command and capture the candidates offered by each picker."
  (with-temp-buffer
    (let ((agent-shell-studio-buffer-name (buffer-name))
          (agent-shell-studio-global-mode t)
          (agent-shell-studio-card--entries '(cached))
          result)
      (cl-letf (((symbol-function 'agent-shell-studio--jump-rows)
                 (lambda ()
                   (list (agent-shell-studio--jump-row :path "A" :workspace-id "A")
                         (agent-shell-studio--jump-row :path "A" :workspace-id "A" :child 'chat
                                                      :description "Chat" :status '("Working" . warning))
                         (agent-shell-studio--jump-row :path "B" :workspace-id "B"))))
                ((symbol-function 'helm)
                 (lambda (&rest args)
                   (setq result
                         (cons 'helm
                               (mapcar (lambda (source)
                                         (cons (alist-get 'name source)
                                               (mapcar #'cdr (alist-get 'candidates source))))
                                       (plist-get args :sources))))))
                ((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (let ((targets (agent-shell-studio--jump-candidates)))
                     (setq result (cons 'completion
                                        (mapcar (lambda (key) (cdr (assoc key targets)))
                                                (all-completions "" table)))))
                   nil)))
        (agent-shell-studio-jump))
      result)))

(ert-deftest agent-shell-studio-jump/automatic-picker-respects-grouping ()
  "Use Helm when installed and ordinary completion otherwise, in either order."
  (let ((available (require 'helm nil t)))
    (let ((agent-shell-studio-jump-split-by-type nil))
      (should (equal (wmt--jump-picker-result)
                     (if available '(helm ("Workspaces" ("A") ("A" . chat) ("B")))
                       '(completion ("A") ("A" . chat) ("B"))))))
    (let ((agent-shell-studio-jump-split-by-type t))
      (should (equal (wmt--jump-picker-result)
                     (if available '(helm ("Working" ("A" . chat))
                                          ("Projects" ("A") ("B"))
                                          ("Agent Shells" ("A" . chat)))
                       '(completion ("A") ("B") ("A" . chat))))))))

(ert-deftest agent-shell-studio-jump/opt-out-never-loads-helm ()
  "Opting out keeps ordinary completion even when type grouping is enabled."
  (let ((agent-shell-studio-jump-use-helm nil)
        (agent-shell-studio-jump-split-by-type t)
        (original (symbol-function 'require)))
    (cl-letf (((symbol-function 'require)
               (lambda (feature &rest args)
                 (when (eq feature 'helm) (ert-fail "Tried to load Helm despite opt-out"))
                 (apply original feature args))))
      (should (equal (wmt--jump-picker-result) '(completion ("A") ("B") ("A" . chat)))))))

(ert-deftest agent-shell-studio--jump-helm/empty-sidebar ()
  "An empty sidebar should report the same user error as ordinary completion."
  (let ((agent-shell-studio-card--entries nil))
    (cl-letf (((symbol-function 'helm) (lambda (&rest _) (ert-fail "Opened an empty picker"))))
      (should-error (agent-shell-studio--jump-helm) :type 'user-error))))

(ert-deftest agent-shell-studio--jump-helm/stripes-local-to-session ()
  "Register striping locally while preserving the existing update hooks."
  (skip-unless (require 'helm nil t))
  (let ((agent-shell-studio-jump-split-by-type t)
        (helm-after-update-hook '(ignore))
        (rows (list (agent-shell-studio--jump-row :path "A" :workspace-id "A" :description "main"
                                                 :status '("Clean" . success) :detail "original")))
        captured)
    (cl-letf (((symbol-function 'agent-shell-studio--jump-rows)
               (lambda () rows))
              ((symbol-function 'helm)
               (lambda (&rest args) (setq captured args))))
      (agent-shell-studio--jump-helm))
    (should (equal helm-after-update-hook '(ignore)))
    (should (equal (plist-get captured :after-update-hook)
                   '(agent-shell-studio--jump-stripe-rows ignore)))
    (should (equal (plist-get captured :buffer) "*helm workspace jump*"))
    (should (equal (mapcar (lambda (source) (cdr (assq 'name source)))
                          (plist-get captured :sources))
                   '("Projects" "Agent Shells")))
    (should (equal (cdr (assq 'candidates (car (plist-get captured :sources))))
                   (agent-shell-studio--jump-format
                    rows (agent-shell-studio--jump-widths rows))))))

(ert-deftest agent-shell-studio--jump-stripe-rows/selection-takes-precedence ()
  "Helm's selection remains above the background and follows movement."
  (skip-unless (require 'helm nil t))
  (with-temp-buffer
    (helm-insert-header "Projects")
    (let ((first (point))
          (helm-selection-overlay nil))
      (helm-insert-match '("A" . "A") #'insert)
      (let ((second (point)))
        (helm-insert-match '("B" . "B") #'insert)
        (helm-initialize-overlays (current-buffer))
        (goto-char second)
        (move-overlay helm-selection-overlay second (point-max))
        (agent-shell-studio--jump-stripe-rows)
        (should (eq (get-text-property second 'face)
                    'agent-shell-studio-jump-alternate-row-face))
        (should (eq (get-char-property second 'face) 'helm-selection))
        (move-overlay helm-selection-overlay first second)
        (should (eq (get-char-property first 'face) 'helm-selection))
        (should (eq (get-char-property second 'face)
                    'agent-shell-studio-jump-alternate-row-face))))))

(ert-deftest agent-shell-studio--jump-helm-sections/attention-first ()
  (let* ((project (agent-shell-studio--jump-row :path "A" :workspace-id "A" :status '("Clean" . success)))
         (ready (agent-shell-studio--jump-row :path "A" :workspace-id "A" :child 'ready :status '("Ready" . success)))
         (done (agent-shell-studio--jump-row :path "B" :workspace-id "B" :child 'done
                                            :status (cons (propertize "✓ Done" 'face 'success) 'success)))
         (working (agent-shell-studio--jump-row :path "C" :workspace-id "C" :child 'working :status '("Working" . warning)))
         (waiting (agent-shell-studio--jump-row :path "D" :workspace-id "D" :child 'waiting
                                               :status '("Waiting" . font-lock-keyword-face)))
         (rows (list project ready done working waiting))
         (sections (agent-shell-studio--jump-helm-sections rows)))
    (should (equal (mapcar #'car sections)
                   '("Needs Attention" "Working" "Projects" "Agent Shells")))
    (should (equal (cdr (nth 0 sections)) (list done waiting)))
    (should (equal (cdr (nth 1 sections)) (list working)))
    (should (equal (cdr (nth 2 sections)) (list project)))
    (should (equal (cdr (nth 3 sections))
                   (list ready done working waiting)))))

(ert-deftest agent-shell-studio--jump-helm-sections/omits-empty-attention ()
  (let* ((project (agent-shell-studio--jump-row :path "A" :workspace-id "A" :status '("Clean" . success)))
         (ready (agent-shell-studio--jump-row :path "A" :workspace-id "A" :child 'ready :status '("Ready" . success)))
         (working (agent-shell-studio--jump-row :path "B" :workspace-id "B" :child 'working :status '("Working" . warning)))
         (sections
          (agent-shell-studio--jump-helm-sections
           (list project ready working))))
    (should (equal (mapcar #'car sections)
                   '("Working" "Projects" "Agent Shells")))
    (should (equal (cdr (nth 0 sections)) (list working)))
    (should (equal (cdr (nth 1 sections)) (list project)))
    (should (equal (cdr (nth 2 sections)) (list ready working)))))

(ert-deftest agent-shell-studio--jump-helm-sections/omits-empty-working ()
  "Hide Working independently of the presence of attention rows."
  (let ((project (agent-shell-studio--jump-row :path "A" :workspace-id "A" :status '("Clean" . success)))
        (ready (agent-shell-studio--jump-row :path "A" :workspace-id "A" :child 'ready :status '("Ready" . success)))
        (done (agent-shell-studio--jump-row :path "B" :workspace-id "B" :child 'done :status '("✓ Done" . success))))
    (dolist (attention '(nil t))
      (let* ((rows (append (list project ready) (when attention (list done))))
             (sections (agent-shell-studio--jump-helm-sections rows)))
        (should (equal (mapcar #'car sections)
                       (append (when attention '("Needs Attention"))
                               '("Projects" "Agent Shells"))))))
    (should (equal (mapcar #'car (agent-shell-studio--jump-helm-sections nil))
                   '("Projects" "Agent Shells")))))

(ert-deftest agent-shell-studio--jump-helm-sections/working-status-and-stable-order ()
  "Match shell status, preserve order and keep the complete Agent Shells list."
  (let* ((project (agent-shell-studio--jump-row :path "A" :workspace-id "A" :status '("Working" . warning)))
         (first (agent-shell-studio--jump-row :path "B" :workspace-id "B" :child 'first
                                             :status (cons (propertize "Working" 'face 'warning) 'warning)))
         (ready (agent-shell-studio--jump-row :path "A" :workspace-id "A" :child 'ready
                                             :description "Working" :status '("Ready" . success)))
         (unknown (agent-shell-studio--jump-row :path "C" :workspace-id "C" :child 'unknown :description "Working"))
         (second (agent-shell-studio--jump-row :path "D" :workspace-id "D" :child 'second :status '("Working" . warning)))
         (rows (list project first ready unknown second))
         (sections (agent-shell-studio--jump-helm-sections rows)))
    (should (equal (cdr (assoc "Working" sections)) (list first second)))
    (should (equal (cdr (assoc "Projects" sections)) (list project)))
    (should (equal (cdr (assoc "Agent Shells" sections))
                   (list first ready unknown second)))))

(wmt--deftest-with-tracking agent-shell-studio-agent--preserve-label/reload-and-restart
  "Real restart commands preserve titles from shells and both viewport modes."
  (dolist (command '(agent-shell-reload agent-shell-restart))
    (dolist (label '("Named session" "" nil))
      (dolist (mode '(agent-shell-mode agent-shell-viewport-view-mode
                     agent-shell-viewport-edit-mode))
        (let* ((source (wmt--set-shell-session
                        (wmt--make-shell-buffer " *wmt-label-restart*" "/tmp/")
                        'codex "saved-session" label))
               (name (buffer-name source))
               (viewport (generate-new-buffer " *wmt-label-viewport*"))
               (buffers (list source viewport))
               (result (list :display-result))
               (agent-shell-prefer-viewport-interaction nil)
               replacement)
          (unwind-protect
              (progn
                (with-current-buffer source
                  (setq major-mode 'agent-shell-mode)
                  (setq-local agent-shell-session-strategy 'new-deferred))
                (with-current-buffer viewport
                  (setq major-mode mode)
                  (setq-local agent-shell-studio-agent--label "Unrelated viewport title"))
                (cl-letf (((symbol-function 'agent-shell-buffers)
                           (lambda () (list source)))
                          ((symbol-function 'agent-shell-viewport--buffer)
                           (lambda (&rest args)
                             (should (eq (plist-get args :shell-buffer) source))
                             viewport))
                          ((symbol-function 'agent-shell--active-requests-p)
                           (lambda (&rest _) nil))
                          ((symbol-function 'get-buffer-window-list)
                           (lambda (&rest _) nil))
                          ((symbol-function 'agent-shell--start)
                           (lambda (&rest args)
                             (should-not (buffer-live-p source))
                             (should (equal default-directory "/tmp/"))
                             (should (equal (plist-get args :config)
                                            '((:identifier . codex))))
                             (should (eq (plist-get args :session-strategy) 'new-deferred))
                             (should (eq (plist-get args :new-session) t))
                             (should (eq (plist-get args :no-focus) t))
                             (should (equal (plist-get args :session-id)
                                            (and (eq command 'agent-shell-reload)
                                                 "saved-session")))
                             (setq replacement
                                   (wmt--set-shell-session
                                    (wmt--make-shell-buffer " *wmt-label-new*" default-directory)
                                    'codex (plist-get args :session-id)))
                             (with-current-buffer replacement
                               (setq major-mode 'agent-shell-mode))
                             (push replacement buffers)
                             replacement))
                          ((symbol-function 'agent-shell--display-buffer)
                           (lambda (buffer)
                             (should (eq mode 'agent-shell-mode))
                             (should (eq buffer replacement))
                             result))
                          ((symbol-function 'agent-shell-viewport--show-buffer)
                           (lambda (&rest args)
                             (should-not (eq mode 'agent-shell-mode))
                             (should (eq (plist-get args :shell-buffer) replacement))
                             result)))
                  (with-current-buffer (if (eq mode 'agent-shell-mode) source viewport)
                    (should (eq (funcall command) result)))
                  (should-not (buffer-live-p source))
                  (should (eq (get-buffer name) replacement))
                  (should (equal (buffer-local-value 'agent-shell-studio-agent--label replacement)
                                 (and label (not (string-empty-p label)) label)))
                  (should (equal (buffer-local-value 'agent-shell-studio-agent--label viewport)
                                 "Unrelated viewport title"))))
            (wmt--kill-shell-buffers buffers)))))))

(wmt--deftest-with-tracking agent-shell-studio-agent--preserve-label/cancellation-and-errors-propagate
  "Cancellation and startup errors retain their exact original conditions."
  (dolist (command '(agent-shell-reload agent-shell-restart))
    (dolist (failure '(cancel start))
      (let ((source (wmt--set-shell-session
                     (wmt--make-shell-buffer " *wmt-label-failure*" "/tmp/")
                     'codex "saved-session" "Keep this title"))
            (starts 0))
        (unwind-protect
            (progn
              (with-current-buffer source
                (setq major-mode 'agent-shell-mode))
              (cl-letf (((symbol-function 'agent-shell--active-requests-p)
                         (lambda (&rest _) (eq failure 'cancel)))
                        ((symbol-function 'y-or-n-p) (lambda (&rest _) nil))
                        ((symbol-function 'agent-shell--start)
                         (lambda (&rest _)
                           (setq starts (1+ starts))
                           (error "Synthetic startup failure"))))
                (if (eq failure 'cancel)
                    (progn
                      (should (equal (should-error
                                      (with-current-buffer source (funcall command))
                                      :type 'user-error)
                                     '(user-error "Cancelled")))
                      (should (buffer-live-p source))
                      (should (equal (buffer-local-value 'agent-shell-studio-agent--label source)
                                     "Keep this title"))
                      (should (= starts 0)))
                  (should (equal (should-error
                                  (with-current-buffer source (funcall command))
                                  :type 'error)
                                 '(error "Synthetic startup failure")))
                  (should-not (buffer-live-p source))
                  (should (= starts 1)))))
          (wmt--kill-shell-buffers (list source)))))))

(wmt--deftest-with-tracking agent-shell-studio-agent--preserve-label/reload-without-session
  "Reloading without an active session still fails before touching the shell."
  (let ((source (wmt--set-shell-session
                 (wmt--make-shell-buffer " *wmt-label-no-session*" "/tmp/")
                 'codex nil "Keep this title")))
    (unwind-protect
        (with-current-buffer source
          (setq major-mode 'agent-shell-mode)
          (cl-letf (((symbol-function 'agent-shell--start)
                     (lambda (&rest _) (ert-fail "Unexpected shell creation"))))
            (should (equal (should-error (agent-shell-reload) :type 'user-error)
                           '(user-error "No active session to reload")))
            (should (buffer-live-p source))
            (should (equal agent-shell-studio-agent--label "Keep this title"))))
      (wmt--kill-shell-buffers (list source)))))

(ert-deftest agent-shell-studio-agent--preserve-label/only-labels-replacement-shells ()
  "Leave a surviving source or an unrelated replacement buffer untouched."
  (dolist (outcome '(alive nonagent missing))
    (let* ((source (wmt--set-shell-session
                    (wmt--make-shell-buffer " *wmt-label-guards*" "/tmp/")
                    'codex "saved-session" "Original title"))
           (name (buffer-name source))
           (buffers (list source))
           (result (list :original-result))
           replacement)
      (unwind-protect
          (with-current-buffer source
            (setq major-mode 'agent-shell-mode)
            (should
             (eq (agent-shell-studio-agent--preserve-label-on-restart
                  (lambda (&rest args)
                    (should (equal args '(:session-id "saved-session")))
                    (if (eq outcome 'alive)
                        (setq-local agent-shell-studio-agent--label "Changed by original")
                      (kill-buffer source)
                      (when (eq outcome 'nonagent)
                        (setq replacement (generate-new-buffer name))
                        (push replacement buffers)
                        (with-current-buffer replacement
                          (setq-local agent-shell-studio-agent--label "Unrelated buffer"))))
                    result)
                  :session-id "saved-session")
                 result))
            (pcase outcome
              ('alive
               (should (equal agent-shell-studio-agent--label "Changed by original")))
              ('nonagent
               (should (equal (buffer-local-value 'agent-shell-studio-agent--label replacement)
                              "Unrelated buffer")))
              ('missing (should-not (get-buffer name)))))
        (wmt--kill-shell-buffers buffers)))))

(ert-deftest agent-shell-studio-agent--preserve-label/install-and-unload ()
  "Installation is idempotent, and unloading removes only the new advice."
  (unwind-protect
      (progn
        (dotimes (_ 2)
          (agent-shell-studio-agent--install-label-preservation))
        (let ((count 0))
          (advice-mapc (lambda (function _properties)
                        (when (eq function #'agent-shell-studio-agent--preserve-label-on-restart)
                          (setq count (1+ count))))
                      'agent-shell-restart)
          (should (= count 1)))
        (should-not (agent-shell-studio-agent-unload-function))
        (should-not (advice-member-p #'agent-shell-studio-agent--preserve-label-on-restart
                                    'agent-shell-restart)))
    (agent-shell-studio-agent--install-label-preservation)))

(ert-deftest agent-shell-studio-agent--format-duration/boundaries ()
  (dolist (case '((0 . "0s")
                  (59 . "59s")
                  (60 . "1m 00s")
                  (61 . "1m 01s")
                  (3599 . "59m 59s")
                  (3600 . "1h 00m 00s")
                  (3661 . "1h 01m 01s")
                  (61.9 . "1m 01s")
                  (-1 . "0s")))
    (should (equal (agent-shell-studio-agent--format-duration (car case))
                   (cdr case)))))

(ert-deftest agent-shell-studio-agent--status-and-duration-labels/separate ()
  (should (equal (agent-shell-studio-agent--status-label "Working") "Working"))
  (should (equal (agent-shell-studio-agent--status-label "Waiting") "Waiting"))
  (should (equal (agent-shell-studio-agent--status-label "Ready") "Ready"))
  (should (equal (agent-shell-studio-agent--status-label "Ready" t) "Done"))
  (should-not (agent-shell-studio-agent--duration-label nil))
  (let ((label (agent-shell-studio-agent--duration-label 83)))
    (should (equal (substring-no-properties label) "1m 23s"))
    (should (eq (get-text-property 0 'face label) 'shadow))))

(ert-deftest agent-shell-studio-agent--turn-timing/completes-and-freezes ()
  (with-temp-buffer
    (let ((now 100.0))
      (cl-letf (((symbol-function 'agent-shell-studio-agent--turn-time-now)
                 (lambda () now)))
        (agent-shell-studio-agent--handle-turn-timing-event
         '((:event . input-submitted)))
        (setq now 125.9)
        (should (= (agent-shell-studio-agent--get-turn-duration
                    (current-buffer) "Working")
                   25))
        ;; Permission events do not stop or pause wall-clock timing.
        (agent-shell-studio-agent--handle-turn-timing-event
         '((:event . permission-request)))
        (agent-shell-studio-agent--handle-turn-timing-event
         '((:event . permission-response)))
        (setq now 165.9)
        (agent-shell-studio-agent--handle-turn-timing-event
         '((:event . turn-complete)))
        (should-not agent-shell-studio-agent--turn-started-at)
        (should (= (agent-shell-studio-agent--get-turn-duration
                    (current-buffer) "Ready")
                   65))
        (setq now 250.0)
        (should (= (agent-shell-studio-agent--get-turn-duration
                    (current-buffer) "Ready")
                   65))))))

(ert-deftest agent-shell-studio-agent--turn-timing/ignores-unrelated-error ()
  (with-temp-buffer
    (setq-local agent-shell--state
                '((:active-requests . (((:method . "session/prompt"))))))
    (let ((now 100.0))
      (cl-letf (((symbol-function 'agent-shell-studio-agent--turn-time-now)
                 (lambda () now)))
        (agent-shell-studio-agent--start-turn-timing)
        (setq now 110.0)
        (agent-shell-studio-agent--handle-turn-timing-event '((:event . error)))
        (should (= agent-shell-studio-agent--turn-started-at 100.0))
        (setf (map-elt agent-shell--state :active-requests) nil)
        (agent-shell-studio-agent--handle-turn-timing-event '((:event . error)))
        (should-not agent-shell-studio-agent--turn-started-at)
        (should (= agent-shell-studio-agent--last-turn-duration 10.0))
        ;; A duplicate terminal event must not overwrite the frozen duration.
        (setq now 120.0)
        (agent-shell-studio-agent--handle-turn-timing-event
         '((:event . turn-complete)))
        (should (= agent-shell-studio-agent--last-turn-duration 10.0))))))

(ert-deftest agent-shell-studio-agent--turn-timing/reconciles-terminal-status ()
  (with-temp-buffer
    (setq-local agent-shell--state
                '((:active-requests . (((:method . "session/prompt"))))))
    (let ((now 100.0))
      (cl-letf (((symbol-function 'agent-shell-studio-agent--turn-time-now)
                 (lambda () now)))
        (agent-shell-studio-agent--start-turn-timing)
        (setq now 110.0)
        ;; A transient Ready status cannot end an authoritative active prompt.
        (should (= (agent-shell-studio-agent--get-turn-duration
                    (current-buffer) "Ready")
                   10))
        (should agent-shell-studio-agent--turn-started-at)
        ;; A killed process is terminal even if stale request state remains.
        (should-not (agent-shell-studio-agent--get-turn-duration
                     (current-buffer) "Killed"))
        (should-not agent-shell-studio-agent--turn-started-at)
        (should (= agent-shell-studio-agent--last-turn-duration 10.0))))))

(ert-deftest agent-shell-studio-agent--turn-timing/subscribes-once ()
  (with-temp-buffer
    (setq-local major-mode 'agent-shell-mode)
    (setq-local agent-shell--state '((:initialized . t)))
    (let ((calls 0)
          callback)
      (cl-letf (((symbol-function 'agent-shell-subscribe-to)
                 (lambda (&rest args)
                   (setq calls (1+ calls)
                         callback (plist-get args :on-event))
                   42)))
        (agent-shell-studio-agent--ensure-turn-timing)
        (agent-shell-studio-agent--ensure-turn-timing)
        (should (= calls 1))
        (should (= agent-shell-studio-agent--turn-timing-subscription 42))
        (funcall callback '((:event . input-submitted)))
        (should (numberp agent-shell-studio-agent--turn-started-at))))))

(ert-deftest agent-shell-studio--subtab-content-specs/icon-beside-model ()
  "Keep the label row clear and account for the model row's icon width."
  (dolist (entry agent-shell-studio-state-status-styles)
    (let ((agent-shell-studio-status-style (car entry)))
      (dolist (icon-cell '(("" . 0) ("I" . 2)))
        (dolist (label '(nil "Session label"))
          (cl-letf (((symbol-function 'agent-shell-studio-agent--agent-icon)
                     (lambda (_buffer) icon-cell)))
            (let* ((fields (vector nil "shell" (propertize "Ready" 'face 'success)
                                   "Auto" "Astra" "2" label nil nil nil 0 nil nil))
                   (rows (agent-shell-studio--subtab-content-specs fields))
                   (model-row (nth 3 rows))
                   (prefix (if (> (cdr icon-cell) 0) "I " "")))
              (should (= (length rows) 4))
              (should (equal (caar rows) (or label "")))
              (should (string-match-p "Review (2)" (cadr (nth 1 rows))))
              (should (equal (car model-row) (concat prefix "Astra")))
              (should (= (nth 2 model-row) (+ 5 (if (equal prefix "") 0 3))))
              (should (eq (get-text-property (length prefix) 'face (car model-row))
                          'font-lock-negation-char-face))
              (should (equal (cadr model-row) "Auto")))))))))

(ert-deftest agent-shell-studio--subtab-content-specs/includes-duration ()
  (let ((buf (generate-new-buffer " *wmt-duration*"))
        (agent-shell-studio-status-style 'classic))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-studio-agent--agent-icon)
                   (lambda (_buffer) (cons "" 0)))
                  ((symbol-function 'agent-shell-studio-agent--get-context-usage)
                   (lambda (_buffer) nil)))
          (let* ((status (propertize "Working" 'face 'warning))
                 (fields (vector buf "shell" status "Auto" "Opus"
                                 "-" nil nil 83 nil 0 nil nil))
                 (rows (agent-shell-studio--subtab-content-specs fields))
                 (badge (nth 1 (nth 2 rows))))
            (should (equal (substring-no-properties badge)
                           "1m 23s    Working   "))
            (should (eq (get-text-property 0 'face badge) 'shadow))
            (should-not (eq (get-text-property 10 'face badge) 'shadow))))
      (kill-buffer buf))))

(ert-deftest agent-shell-studio-state--layout-agent-shell-buffer/selected-frame-role ()
  "Exercise the real resolver with non-side roles and duplicate buffers."
  (let ((resolver (symbol-function 'agent-shell-studio-state--layout-agent-shell-buffer)))
    (wmt--with-send-layout
      (setq-local major-mode 'agent-shell-mode)
      (wmt--with-layout-role-windows
          (list (list 'target-window :buffer target :role :agent-shell)
                (list 'roleless-window :buffer source)
                (list 'side-window :buffer source :role :agent-shell :side 'right))
        ;; A roleless agent and a stale role marker on a side window do not count.
        (should (eq (funcall resolver) target))
        ;; Repeated leaves showing one buffer remain unambiguous.
        (push (list 'duplicate-window :buffer target :role :agent-shell)
              wmt-role-windows)
        (should (eq (funcall resolver) target))))))

(ert-deftest agent-shell-studio-state-send-region/layout-target-override-is-one-shot ()
  "Override Agent Shell's chooser once, then restore its real resolver."
  (wmt--with-send-layout
    (setq-local major-mode 'agent-shell-mode)
    (let ((resolver (lambda (&rest _args) source))
          seen)
      (cl-letf (((symbol-function 'agent-shell--read-shell-buffer) resolver)
                ((symbol-function 'agent-shell-send-region-to)
                 (lambda ()
                   (interactive)
                   (push (agent-shell--read-shell-buffer :prompt "First lookup: ") seen)
                   (push (agent-shell--read-shell-buffer :prompt "Second lookup: ") seen))))
        (agent-shell-studio-state-send-region-to-layout-agent-shell)
        (should (equal (nreverse seen) (list target source)))
        (should (eq (symbol-function 'agent-shell--read-shell-buffer) resolver))))))

(ert-deftest agent-shell-studio-state-send-region/error-restores-shell-resolver ()
  "Restore Agent Shell's chooser when the upstream command signals."
  (wmt--with-send-layout
    (setq-local major-mode 'agent-shell-mode)
    (let ((resolver (lambda (&rest _args) source)))
      (cl-letf (((symbol-function 'agent-shell--read-shell-buffer) resolver)
                ((symbol-function 'agent-shell-send-region-to)
                 (lambda ()
                   (interactive)
                   (should (eq (agent-shell--read-shell-buffer
                                :prompt "Target before error: ")
                               target))
                   (error "Simulated upstream region failure"))))
        (should-error (agent-shell-studio-state-send-region-to-layout-agent-shell) :type 'error)
        (should (eq (symbol-function 'agent-shell--read-shell-buffer) resolver))
        (should (eq (agent-shell--read-shell-buffer) source))))))

(ert-deftest agent-shell-studio-state-send-region/ambiguous-layout-uses-normal-chooser ()
  "Use the real role resolver for missing, invalid and multiply-owned layouts."
  (let ((resolver (symbol-function 'agent-shell-studio-state--layout-agent-shell-buffer)))
    (wmt--with-send-layout
      (let (chosen)
        (wmt--with-layout-role-windows nil
          (cl-letf (((symbol-function 'agent-shell-studio-state--layout-agent-shell-buffer) resolver)
                    ((symbol-function 'agent-shell--read-shell-buffer)
                     (lambda (&rest _args) target))
                    ((symbol-function 'agent-shell-send-region-to)
                     (lambda ()
                       (interactive)
                       (push (agent-shell--read-shell-buffer :prompt "Fallback: ") chosen))))
            (dolist (case '(missing invalid multiple))
              (setq-local major-mode (if (eq case 'multiple)
                                         'agent-shell-mode
                                       'fundamental-mode))
              (setq wmt-role-windows
                    (pcase case
                      ('missing (list (list 'root :buffer source)))
                      ('invalid (list (list 'root :buffer source :role :agent-shell)))
                      ('multiple
                       (list (list 'first :buffer target :role :agent-shell)
                             (list 'second :buffer source :role :agent-shell)))))
              (should-not (agent-shell-studio-state--layout-agent-shell-buffer))
              (agent-shell-studio-state-send-region-to-layout-agent-shell))))
        (should (equal chosen (list target target target)))))))

(ert-deftest agent-shell-studio-state-send-region/uses-upstream-region-command ()
  "Exercise the real Agent Shell region-command seam with an exact target."
  (wmt--with-send-layout
    (insert "selected region")
    (setq-local transient-mark-mode t)
    (goto-char (point-min))
    (set-mark (point-max))
    (setq mark-active t)
    (let (inserted)
      (cl-letf (((symbol-function 'shell-maker-busy) (lambda (&rest _args) nil))
                ((symbol-function 'agent-shell-insert)
                 (lambda (&rest args) (setq inserted args))))
        ;; Keep Agent Shell's real region formatting and sending in the call path.
        (agent-shell-studio-state-send-region-to-layout-agent-shell))
      (should (eq (plist-get inserted :shell-buffer) target))
      (should (equal (plist-get inserted :text) "selected region")))))

(ert-deftest agent-shell-studio-state-send-region/busy-target-queues-in-place ()
  "Keep source context while formatting and queueing for the layout target."
  (wmt--with-send-layout
    (with-current-buffer target
      ;; Exercise the real busy predicate, not a replacement branch selector.
      (setq-local shell-maker--config (make-shell-maker-config :name "Agent"))
      (setq-local shell-maker--busy t))
    (let (context-buffer context-cwd read-buffer read-initial queue-buffer queued-value)
      (cl-letf (((symbol-function 'agent-shell--get-region-context)
                 (lambda (&rest args)
                   (setq context-buffer (current-buffer)
                         context-cwd (plist-get args :agent-cwd))
                   "TEXT"))
                ((symbol-function 'agent-shell--prompt-queue-read)
                 (lambda (&rest args)
                   (setq read-buffer (current-buffer)
                         read-initial (plist-get args :initial))
                   'queued-prompt))
                ((symbol-function 'agent-shell-prompt-queue)
                 (lambda (value)
                   (setq queue-buffer (current-buffer)
                         queued-value value))))
        ;; Keep the upstream target CWD, busy predicate and queue branch.
        (agent-shell-studio-state-send-region-to-layout-agent-shell))
      (should (eq context-buffer source))
      (should (equal context-cwd (file-name-as-directory target-dir)))
      (should (eq read-buffer target))
      (should (equal read-initial "TEXT\n\n"))
      (should (eq queue-buffer target))
      (should (eq queued-value 'queued-prompt)))))

(ert-deftest agent-shell-studio-state-agent-commands/prefer-layout-over-editor-project ()
  "Steering, copying and exporting use the layout shell from a foreign editor."
  (let ((source (generate-new-buffer " *wmt-command-editor*"))
        (target (generate-new-buffer " *wmt-command-agent*"))
        calls)
    (unwind-protect
        (with-current-buffer source
          (setq-local default-directory "/tmp/unrelated-project/")
          (cl-letf (((symbol-function 'agent-shell-studio-state--layout-agent-shell-buffer)
                     (lambda () target))
                    ((symbol-function 'agent-shell-shell-buffer)
                     (lambda (&rest _) (ert-fail "Looked up the editor's project"))))
            (dolist (pair '((agent-shell-studio-state-steer-layout-agent-shell
                            . agent-shell-prompt-steer)
                           (agent-shell-studio-state-copy-layout-agent-last-output
                            . agent-shell-copy-last-output)
                           (agent-shell-studio-state-save-layout-agent-traffic
                            . agent-shell-save-traffic)))
              (cl-letf (((symbol-function (cdr pair))
                         (lambda ()
                           (interactive)
                           (push (current-buffer) calls))))
                (call-interactively (car pair))
                (should (eq (current-buffer) source))))
            (should (equal calls (list target target target)))))
      (kill-buffer source)
      (kill-buffer target))))

(ert-deftest agent-shell-studio-state-agent-commands/context-fallback-never-creates-shell ()
  "Resolve an existing context shell or fail without starting a new agent."
  (let ((target (generate-new-buffer " *wmt-context-agent*")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-studio-state--layout-agent-shell-buffer) #'ignore)
                  ((symbol-function 'agent-shell-shell-buffer)
                   (lambda (&rest args)
                     (should (plist-get args :no-error))
                     (should (plist-get args :no-create))
                     target)))
          (should (eq (agent-shell-studio-state--agent-shell-command-buffer) target))
          (setq target (prog1 nil (kill-buffer target)))
          (should-error (agent-shell-studio-state--agent-shell-command-buffer) :type 'user-error))
      (when (buffer-live-p target) (kill-buffer target)))))

(ert-deftest agent-shell-studio-state-codex-planning/toggles-only-collaboration-option ()
  "Switch planning both ways using the public API and the explicit layout target."
  (let ((target (generate-new-buffer " *wmt-planning-agent*"))
        (agent-shell-session-restore-verbosity 'first-last))
    (unwind-protect
        (dolist (current '("default" "plan"))
          (let ((next (if (equal current "default") "plan" "default"))
                request)
            (cl-letf (((symbol-function 'agent-shell-studio-state--layout-agent-shell-buffer)
                       (lambda () target))
                      ((symbol-function 'agent-shell-config-option)
                       (lambda (&rest args)
                         (should (eq (plist-get args :shell-buffer) target))
                         (should (equal (plist-get args :id) "collaboration_mode"))
                         `((:current-value . ,current)
                           (:options . (((:value . "default"))
                                        ((:value . "plan")))))))
                      ((symbol-function 'agent-shell-set-config-option-value)
                       (lambda (&rest args) (setq request args))))
              (agent-shell-studio-state-toggle-codex-planning)
              (should (eq (plist-get request :shell-buffer) target))
              (should (equal (plist-get request :id) "collaboration_mode"))
              (should (equal (plist-get request :value) next))
              (should (eq agent-shell-session-restore-verbosity 'first-last))
              (let (reported)
                (cl-letf (((symbol-function 'message)
                           (lambda (format-string &rest args)
                             (setq reported (apply #'format format-string args)))))
                  (funcall (plist-get request :on-success)
                           `((:config-option . ((:current-value . ,next)))))
                  (should (string-match-p next reported))
                  (funcall (plist-get request :on-failure)
                           '((:acp-error . ((message . "Rejected by agent")))))
                  (should (string-match-p "Rejected by agent" reported)))))))
      (kill-buffer target))))

(ert-deftest agent-shell-studio-state-codex-planning/rejects-unsupported-options-before-request ()
  "Do not send a change to Claude, an unknown mode or an unadvertised value."
  (dolist (option '(nil
                    ((:current-value . "unknown")
                     (:options . (((:value . "default")) ((:value . "plan")))))
                    ((:current-value . "default")
                     (:options . (((:value . "default")))))))
    (let ((target (generate-new-buffer " *wmt-unsupported-planning*")))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-studio-state--layout-agent-shell-buffer)
                     (lambda () target))
                    ((symbol-function 'agent-shell-config-option)
                     (lambda (&rest _) option))
                    ((symbol-function 'agent-shell-set-config-option-value)
                     (lambda (&rest _) (ert-fail "Sent an unsupported option"))))
            (should-error (agent-shell-studio-state-toggle-codex-planning) :type 'user-error))
        (kill-buffer target)))))

(ert-deftest agent-shell-studio-state-send/fixture-cleanup-with-installed-kill-query ()
  "Keep the real global kill query without prompting, saving or leaking artefacts."
  (let ((kill-buffer-query-functions
         (cons #'shell-maker-kill-buffer-query kill-buffer-query-functions))
        (shell-maker-prompt-before-killing-buffer t)
        cleaned-buffers cleaned-directories)
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (&rest _) (ert-fail "Fixture cleanup prompted")))
              ((symbol-function 'read-multiple-choice)
               (lambda (&rest _) (ert-fail "Modified fixture cleanup prompted")))
              ((symbol-function 'shell-maker-save-session-transcript)
               (lambda () (ert-fail "Fixture cleanup saved a transcript"))))
      (wmt--with-send-layout
        (setq cleaned-buffers (list source target)
              cleaned-directories (list source-dir target-dir))
        (setq-local buffer-file-name (expand-file-name "source.el" source-dir))
        (insert "modified fixture source")
        (with-current-buffer target
          (setq-local buffer-file-name (expand-file-name "target.el" target-dir))
          (setq-local shell-maker--config (make-shell-maker-config :name "Agent"))
          (insert "modified fixture prompt")
          (should (buffer-modified-p)))
        ;; Non-empty fixture roots must not make cleanup itself fail.
        (dolist (directory cleaned-directories)
          (make-directory (expand-file-name "artifacts/nested/" directory) t))))
    (should shell-maker-prompt-before-killing-buffer)
    (dolist (buffer cleaned-buffers)
      (should-not (buffer-live-p buffer)))
    (dolist (directory cleaned-directories)
      (should-not (file-exists-p directory)))))

(ert-deftest agent-shell-studio-state-send/fixture-cleanup-clears-only-fixture-flags ()
  "Clear fixture modifications before kill hooks without touching the caller."
  (let ((caller (generate-new-buffer " *wmt-send-caller*"))
        fixtures killed)
    (unwind-protect
        (with-current-buffer caller
          (insert "unrelated unsaved caller text")
          (let ((kill-buffer-query-functions
                 (cons (lambda ()
                         (when (memq (current-buffer) fixtures)
                           (should-not (buffer-modified-p))
                           (push (current-buffer) killed))
                         t)
                       kill-buffer-query-functions)))
            (wmt--with-send-layout
              (setq fixtures (list source target))
              (dolist (buffer fixtures)
                (with-current-buffer buffer
                  (setq-local buffer-file-name
                              (expand-file-name "modified.el" default-directory))
                  (insert "disposable fixture text")
                  (should (buffer-modified-p)))))
            (should (equal (nreverse killed) fixtures)))
          (should (buffer-modified-p)))
      (with-current-buffer caller
        (set-buffer-modified-p nil)
        (kill-buffer caller)))))

(ert-deftest agent-shell-studio-state-send/fixture-discovery-and-mutable-state ()
  "Hide only fixture shells while supporting real state subscriptions."
  (let ((other (generate-new-buffer " *wmt-existing-send-agent*"))
        (original (symbol-function 'agent-shell-buffers)))
    ;; This extra discovery sentinel is deliberately outside the fixture.
    ;; Prevent live refresh timers from treating it as a real workspace.
    (cl-letf (((symbol-function 'agent-shell-studio-refresh) #'ignore))
      (unwind-protect
          (progn
            (with-current-buffer other
              (setq-local major-mode 'agent-shell-mode)
              (setq-local agent-shell--state (make-hash-table :test #'eq))
              (setq-local shell-maker--config (make-shell-maker-config :name "Agent")))
            (let ((existing (agent-shell-buffers)))
              (wmt--with-send-layout
                (with-current-buffer target
                  (setq-local shell-maker--config (make-shell-maker-config :name "Agent"))
                  (agent-shell-studio-agent--ensure-turn-timing)
                  (should agent-shell-studio-agent--turn-timing-subscription)
                  (should (map-elt agent-shell--state :event-subscriptions)))
                (should (memq target (funcall original)))
                (should (equal (agent-shell-buffers) existing))
                (should (memq other (agent-shell-buffers)))
                (should-not (memq target (agent-shell-studio--ordered-live-shells)))))
            (should (eq (symbol-function 'agent-shell-buffers) original)))
        (kill-buffer other)))))

(ert-deftest agent-shell-studio-state-send/fixture-ignores-caller-prefix ()
  "A caller's prefix must not turn an ordinary DWIM test into a new-shell request."
  (let ((current-prefix-arg '(4)))
    (wmt--with-send-layout
      (should-not current-prefix-arg)
      (with-current-buffer target
        (setq-local shell-maker--config (make-shell-maker-config :name "Agent")))
      (let (inserted)
        (cl-letf (((symbol-function 'agent-shell--dwim)
                   (lambda (&rest _) (ert-fail "Inherited a new-shell prefix")))
                  ((symbol-function 'agent-shell--context)
                   (lambda (&rest _) "CONTEXT"))
                  ((symbol-function 'agent-shell-insert)
                   (lambda (&rest args) (setq inserted args))))
          (agent-shell-studio-state-send-dwim-to-layout-agent-shell))
        (should (eq (plist-get inserted :shell-buffer) target))))
    (should (equal current-prefix-arg '(4)))))

(ert-deftest agent-shell-studio-state-send/fixture-error-and-quit-cleanup ()
  "Restore discovery and remove modified fixture buffers after error or quit."
  (let ((kill-buffer-query-functions
         (cons #'shell-maker-kill-buffer-query kill-buffer-query-functions))
        (shell-maker-prompt-before-killing-buffer t)
        (original (symbol-function 'agent-shell-buffers)))
    (dolist (failure '(error quit))
      (let (cleaned-buffers cleaned-directories caught)
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (&rest _) (ert-fail "Aborted fixture cleanup prompted")))
                  ((symbol-function 'read-multiple-choice)
                   (lambda (&rest _) (ert-fail "Aborted modified fixture prompted")))
                  ((symbol-function 'shell-maker-save-session-transcript)
                   (lambda () (ert-fail "Aborted fixture saved a transcript"))))
          (condition-case err
              (wmt--with-send-layout
                (setq cleaned-buffers (list source target)
                      cleaned-directories (list source-dir target-dir))
                (setq-local buffer-file-name (expand-file-name "source.el" source-dir))
                (insert "modified fixture source")
                (with-current-buffer target
                  (setq-local shell-maker--config (make-shell-maker-config :name "Agent"))
                  (insert "modified fixture prompt"))
                (signal failure '("Aborted fixture body")))
            ((error quit) (setq caught err))))
        (should (eq (car caught) failure))
        (should shell-maker-prompt-before-killing-buffer)
        (should (eq (symbol-function 'agent-shell-buffers) original))
        (dolist (buffer cleaned-buffers)
          (should-not (buffer-live-p buffer)))
        (dolist (directory cleaned-directories)
          (should-not (file-exists-p directory)))))))

(ert-deftest agent-shell-studio-state-send/file-keeps-source-and-inserts-into-layout ()
  "Exercise real file formatting, resolution and prompt insertion."
  (wmt--with-send-layout
    (setq-local buffer-file-name (expand-file-name "foreign.el" source-dir))
    (let ((filename buffer-file-name))
      (with-current-buffer target
        (puthash :session (list (cons :id "test-session")) agent-shell--state)
        (setq-local shell-maker--config (make-shell-maker-config :name "Agent")))
      (save-current-buffer
        (cl-letf (((symbol-function 'agent-shell--display-buffer)
                   (lambda (buffer) (set-buffer buffer))))
          (agent-shell-studio-state-send-file-to-layout-agent-shell)))
      (should (with-current-buffer target
                (string-match-p (regexp-quote (concat "@" filename))
                                (buffer-string))))
      (should (eq (current-buffer) source)))))

(ert-deftest agent-shell-studio-state-send/file-selection-expands-source-project-paths ()
  "Both file pickers keep source-project choices but send absolute paths."
  (wmt--with-send-layout
    (setq-local buffer-file-name (expand-file-name "current.el" source-dir))
    (dolist (command '(agent-shell-studio-state-send-file-to-layout-agent-shell
                       agent-shell-studio-state-send-other-file-to-layout-agent-shell))
      (let ((current-prefix-arg '(4))
            inserted)
        (cl-letf (((symbol-function 'agent-shell--project-files)
                   (lambda ()
                     (should (eq (current-buffer) source))
                     '("selected file.el")))
                  ((symbol-function 'completing-read)
                   (lambda (_prompt candidates &rest _)
                     (should (equal candidates '("selected file.el")))
                     "selected file.el"))
                  ((symbol-function 'agent-shell-insert)
                   (lambda (&rest args)
                     (should (eq (current-buffer) source))
                     (should (eq (plist-get args :shell-buffer) target))
                     (setq inserted (plist-get args :text)))))
          (call-interactively command))
        (should (equal (substring-no-properties inserted)
                       (format "@\"%s\""
                               (expand-file-name "selected file.el" source-dir))))))))

(ert-deftest agent-shell-studio-state-send/file-preserves-dired-selections ()
  "Keep all marked Dired files rather than replacing them with a current file."
  (wmt--with-send-layout
    (let* ((files (mapcar (lambda (name) (expand-file-name name source-dir))
                          '("first.el" "second.el")))
           inserted)
      (cl-letf (((symbol-function 'agent-shell--buffer-files)
                 (lambda (&rest _) files))
                ((symbol-function 'agent-shell-insert)
                 (lambda (&rest args)
                   (should (eq (agent-shell--shell-buffer :no-create t) target))
                   (setq inserted (plist-get args :text)))))
        (agent-shell-studio-state-send-file-to-layout-agent-shell))
      (should (equal (substring-no-properties inserted)
                     (mapconcat (lambda (file) (concat "@" file)) files "\n\n"))))))

(ert-deftest agent-shell-studio-state-send/file-region-and-dwim-preserve-busy-queue ()
  "File's active-region branch and DWIM format in source and queue in target."
  (wmt--with-send-layout
    (setq-local buffer-file-name (expand-file-name "foreign.el" source-dir))
    (setq-local transient-mark-mode t)
    (insert "selected context")
    (dolist (command '(agent-shell-studio-state-send-file-to-layout-agent-shell
                       agent-shell-studio-state-send-dwim-to-layout-agent-shell))
      (dolist (busy '(nil t))
        (goto-char (point-min))
        (set-mark (point-max))
        (setq mark-active t)
        (let (inserted queued)
          (cl-letf (((symbol-function 'shell-maker-busy)
                     (lambda (&rest _) busy))
                    ((symbol-function 'agent-shell--get-region-context)
                     (lambda (&rest args)
                       (should (eq (current-buffer) source))
                       (should (equal (plist-get args :agent-cwd)
                                      (file-name-as-directory target-dir)))
                       "CONTEXT"))
                    ((symbol-function 'agent-shell-insert)
                     (lambda (&rest args) (setq inserted args)))
                    ((symbol-function 'agent-shell--prompt-queue-read)
                     (lambda (&rest args)
                       (should (eq (current-buffer) target))
                       (should (equal (plist-get args :initial) "CONTEXT\n\n"))
                       'queued-context))
                    ((symbol-function 'agent-shell-prompt-queue)
                     (lambda (value)
                       (should (eq (current-buffer) target))
                       (setq queued value))))
            (call-interactively command))
          (if busy
              (progn (should-not inserted) (should (eq queued 'queued-context)))
            (should (eq (plist-get inserted :shell-buffer) target))
            (should (equal (plist-get inserted :text) "CONTEXT"))
            (should-not queued)))))))

(ert-deftest agent-shell-studio-state-send/images-use-target-storage-and-prefix ()
  "Screenshot and clipboard commands gather images in the layout shell."
  (wmt--with-send-layout
    (dolist (command '(agent-shell-studio-state-send-screenshot-to-layout-agent-shell
                       agent-shell-studio-state-send-clipboard-image-to-layout-agent-shell))
      (let ((current-prefix-arg '(4))
            (image-path (expand-file-name "image.png" target-dir))
            captured inserted)
        (cl-letf (((symbol-function 'window-system) (lambda (&rest _) 'ns))
                  ((symbol-function 'agent-shell--dot-subdir)
                   (lambda (subdir)
                     (should (eq (current-buffer) target))
                     (should (equal subdir "screenshots"))
                     target-dir))
                  ((symbol-function 'agent-shell--capture-screenshot)
                   (lambda (&rest args)
                     (setq captured (plist-get args :destination-dir))
                     image-path))
                  ((symbol-function 'agent-shell--save-clipboard-image)
                   (lambda (&rest args)
                     (setq captured (plist-get args :destination-dir))
                     image-path))
                  ((symbol-function 'agent-shell--load-image) (lambda (&rest _) nil))
                  ((symbol-function 'agent-shell--read-shell-buffer)
                   (lambda (&rest _) (ert-fail "Unexpected shell picker")))
                  ((symbol-function 'agent-shell-insert)
                   (lambda (&rest args)
                     (should (eq (current-buffer) target))
                     (should (eq (or (plist-get args :shell-buffer)
                                     (agent-shell--shell-buffer :no-create t))
                                 target))
                     (setq inserted (plist-get args :text)))))
          (call-interactively command))
        (should (equal captured target-dir))
        (should (equal (substring-no-properties inserted) (concat "@" image-path)))
        (should (eq (current-buffer) source))))))

(ert-deftest agent-shell-studio-state-send/shell-output-retains-target-after-return ()
  "The real asynchronous command captures target CWD and later inserts or queues."
  (wmt--with-send-layout
    (dolist (busy '(nil t))
      (let ((resolver (symbol-function 'agent-shell--shell-buffer))
            process-args inserted queued output-buffer restored)
        (unwind-protect
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "example"))
                      ((symbol-function 'set-window-configuration)
                       (lambda (configuration)
                         (should (window-configuration-p configuration))
                         (setq restored t)))
                      ((symbol-function 'agent-shell--build-command-for-execution)
                       (lambda (command)
                         (should (eq (current-buffer) target))
                         command))
                      ((symbol-function 'make-process)
                       (lambda (&rest args)
                         (should (equal default-directory
                                        (file-name-as-directory target-dir)))
                         (setq process-args args
                               output-buffer (plist-get args :buffer))
                         'test-process))
                      ((symbol-function 'set-process-query-on-exit-flag)
                       (lambda (&rest _) nil))
                      ((symbol-function 'run-at-time) (lambda (&rest _) nil))
                      ((symbol-function 'process-status) (lambda (_) 'exit))
                      ((symbol-function 'process-buffer) (lambda (_) output-buffer))
                      ((symbol-function 'shell-maker-busy) (lambda (&rest _) busy))
                      ((symbol-function 'agent-shell-insert)
                       (lambda (&rest args)
                         (should (eq (current-buffer) target))
                         (setq inserted args)
                         nil))
                      ((symbol-function 'agent-shell--prompt-queue-read)
                       (lambda (&rest args)
                         (should (eq (current-buffer) target))
                         (should (string-match-p "example output"
                                                 (plist-get args :initial)))
                         'queued-output))
                      ((symbol-function 'agent-shell-prompt-queue)
                       (lambda (value)
                         (should (eq (current-buffer) target))
                         (setq queued value))))
              (agent-shell-studio-state-send-shell-output-to-layout-agent-shell)
              ;; Resolve nothing dynamically during the deferred insertion.
              (should (eq (symbol-function 'agent-shell--shell-buffer) resolver))
              (should (eq (current-buffer) source))
              (funcall (plist-get process-args :filter) 'test-process "example output")
              (funcall (plist-get process-args :sentinel) 'test-process "finished")
              (should restored)
              (if busy
                  (progn (should-not inserted) (should (eq queued 'queued-output)))
                (should (eq (plist-get inserted :shell-buffer) target))
                (should (string-match-p "example output" (plist-get inserted :text)))
                (should-not queued)))
          (when (buffer-live-p output-buffer)
            (kill-buffer output-buffer)))))))

(ert-deftest agent-shell-studio-state-send/dwim-explicit-prefixes-bypass-layout ()
  "Keep upstream DWIM's explicit new-shell and shell-picker escape hatches."
  (dolist (case '(((4) :new-shell) ((16) :switch-to-shell)))
    (let ((current-prefix-arg (car case))
          request)
      (cl-letf (((symbol-function 'agent-shell-studio-state--layout-agent-shell-buffer)
                 (lambda () (ert-fail "Resolved layout for an explicit override")))
                ((symbol-function 'agent-shell--dwim)
                 (lambda (&rest args) (setq request args))))
        (agent-shell-studio-state-send-dwim-to-layout-agent-shell))
      (should (equal request (list (cadr case) t))))))

(ert-deftest agent-shell-studio-state-send/all-menu-commands-use-single-fallback-choice ()
  "All seven commands choose once when the layout has no unambiguous target."
  (wmt--with-send-layout
    (dolist (entry '((agent-shell-studio-state-send-file-to-layout-agent-shell agent-shell-send-file nil)
                     (agent-shell-studio-state-send-other-file-to-layout-agent-shell agent-shell-send-other-file nil)
                     (agent-shell-studio-state-send-screenshot-to-layout-agent-shell agent-shell-send-screenshot t)
                     (agent-shell-studio-state-send-clipboard-image-to-layout-agent-shell agent-shell-send-clipboard-image t)
                     (agent-shell-studio-state-send-region-to-layout-agent-shell agent-shell-send-region-to nil)
                     (agent-shell-studio-state-send-dwim-to-layout-agent-shell agent-shell-send-dwim nil)
                     (agent-shell-studio-state-send-shell-output-to-layout-agent-shell agent-shell-insert-shell-command-output t)))
      (let ((choices 0)
            (expected-buffer (if (nth 2 entry) target source)))
        (cl-letf (((symbol-function 'agent-shell-studio-state--layout-agent-shell-buffer) (lambda () nil))
                  ((symbol-function 'agent-shell--read-shell-buffer)
                   (lambda (&rest _) (cl-incf choices) target))
                  ((symbol-function 'agent-shell--project-files) (lambda () '("chosen.el")))
                  ((symbol-function 'completing-read) (lambda (&rest _) "chosen.el"))
                  ((symbol-function 'agent-shell-insert)
                   (lambda (&rest args)
                     (should (eq (current-buffer) expected-buffer))
                     (should (eq (plist-get args :shell-buffer) target))))
                  ((symbol-function (cadr entry))
                   (lambda ()
                     (interactive)
                     (should (eq (current-buffer) expected-buffer))
                     (should (eq (agent-shell--read-shell-buffer) target))
                     (should (eq (agent-shell-shell-buffer :no-create t) target)))))
          (call-interactively (car entry)))
        (should (= choices 1))))))

(ert-deftest agent-shell-studio-state-send/errors-and-quits-restore-all-overrides ()
  "No resolver or formatter override survives an error or cancellation."
  (wmt--with-send-layout
    (let* ((symbols '(agent-shell--shell-buffer agent-shell--read-shell-buffer
                      agent-shell--get-files-context))
           (originals (mapcar #'symbol-function symbols)))
      (dolist (failure '(error quit))
        (condition-case err
            (agent-shell-studio-state--send-to-layout-agent-shell
             (lambda () (interactive) (signal failure '("Cancelled send"))))
          ((error quit) (should (eq (car err) failure))))
        (cl-mapc (lambda (symbol original)
                   (should (eq (symbol-function symbol) original)))
                 symbols originals)
        (should (eq (current-buffer) source))))))

(ert-deftest agent-shell-studio-state-send/unrelated-buffer-lookups-remain-unchanged ()
  "Temporary routing does not hijack another buffer's resolver or picker."
  (wmt--with-send-layout
    (let ((other (generate-new-buffer " *wmt-send-other*")))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell--shell-buffer)
                     (lambda (&rest _) other))
                    ((symbol-function 'agent-shell--read-shell-buffer)
                     (lambda (&rest _) other))
                    ((symbol-function 'agent-shell--get-files-context)
                     (lambda (&rest args) args)))
            (agent-shell-studio-state--send-to-layout-agent-shell
             (lambda ()
               (interactive)
               (with-current-buffer other
                 (should (eq (agent-shell--shell-buffer) other))
                 (should (eq (agent-shell--read-shell-buffer) other))
                 (should (equal (agent-shell--get-files-context :files '("relative.el"))
                                '(:files ("relative.el")))))
               ;; The unrelated lookup must not consume the one-shot target.
               (should (eq (agent-shell--read-shell-buffer) target))
               (should (eq (agent-shell--read-shell-buffer) other)))))
        (kill-buffer other)))))

(provide 'agent-shell-studio-sidebar-tests)
;;; agent-shell-studio-sidebar-tests.el ends here
