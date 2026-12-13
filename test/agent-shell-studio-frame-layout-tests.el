;;; agent-shell-studio-frame-layout-tests.el --- Invoking-frame regressions -*- lexical-binding: t; -*-

(require 'agent-shell-studio-family-tests)

(defmacro agent-shell-studio-test--with-second-frame (frame &rest body)
  "Run BODY with a real terminal FRAME on a private PTY in batch Emacs."
  (declare (indent 1) (debug (symbolp body)))
  `(let* ((process (make-process :name "studio-test-pty" :command '("sleep" "120")
                                 :connection-type 'pty :noquery t))
          ,frame)
     (unwind-protect
         (progn
           (set-process-window-size process 25 80)
           (setq ,frame (make-terminal-frame
                         `((tty . ,(process-tty-name process)) (tty-type . "xterm"))))
           ,@body)
       (when (and ,frame (frame-live-p ,frame)) (delete-frame ,frame t))
       (delete-process process))))

(defun agent-shell-studio-test--window-views ()
  "Record the selected frame's windows, roles, focus and view positions."
  (cons (selected-window)
        (mapcar (lambda (w)
                  (list w (window-edges w) (window-buffer w) (window-point w)
                        (window-start w) (window-hscroll w) (window-dedicated-p w)
                        (window-parameter w 'agent-shell-studio-layout-role)))
                (window-list nil 'no-minibuf))))

(defun agent-shell-studio-test--close-agents-in-project (compact)
  "Close the two agents of a project, using COMPACT or the normal layout."
  (wmft--with-family
    (let ((agent-shell-studio-shell-workspaces-functions
           (list (lambda (buffer) (when (eq buffer c) (list root))))))
      (with-current-buffer c (rename-buffer "Previous project agent" t))
      (with-current-buffer a (agent-shell-studio--record-prompt))
      (agent-shell-studio-test--with-second-frame frame
        (with-selected-frame frame
          (agent-shell-studio)
          (agent-shell-studio--jump-activate manager (cons main g))
          (agent-shell-studio--jump-activate manager (cons root c))
          (agent-shell-studio--jump-activate manager (cons main a))
          (when compact (agent-shell-studio-toggle-compact))
          (with-current-buffer manager
            (setq agent-shell-studio--navigation-level 'shells)
            (let ((fields (cdr (assoc main agent-shell-studio-card--entries))))
              (should (eq (car (agent-shell-studio--children fields)) a))))
          (kill-buffer a)
          ;; Redisplay can report Emacs's history buffer before timers run.
          (agent-shell-studio--track-visible-selection)
          (should (eq (window-buffer) b))
          (should (equal (with-current-buffer manager (agent-shell-studio--navigation-target)) (cons main b)))
          (let ((git-window (get-buffer-window g frame)))
            (kill-buffer b)
            (when compact (agent-shell-studio--run-pending-refresh))
            (agent-shell-studio--track-visible-selection)
            (agent-shell-studio-refresh)
            (agent-shell-studio--track-visible-selection)
            (should-not (agent-shell-studio-state--layout-window-for-role :agent-shell))
            (should (eq (window-buffer) manager))
            (should (equal (with-current-buffer manager (agent-shell-studio--navigation-target)) (list main)))
            (let ((selection (frame-parameter frame 'agent-shell-studio-selection)))
              (should (equal (plist-get selection :workspace-id) main))
              (should-not (plist-get selection :agent-buffer))
              (should-not (alist-get :agent-shell (plist-get selection :role-buffers)))
              (should (eq (plist-get selection :magit-buffer) g)))
            (should (eq (get-buffer-window g frame) git-window))
            (when compact
              (should (eq (frame-parameter frame 'agent-shell-studio-compact-role) :editor))
              (should (get-buffer-window editor frame)))))))))

(ert-deftest agent-shell-studio-frame-layout/closing-agent-stays-in-project ()
  (agent-shell-studio-test--close-agents-in-project nil))

(ert-deftest agent-shell-studio-frame-layout/closing-agent-stays-in-project-in-compact ()
  (agent-shell-studio-test--close-agents-in-project t))

(ert-deftest agent-shell-studio-frame-layout/closing-last-agent-keeps-unopened-worktrees-and-editor ()
  (wmft--with-worktrees
    (mapc #'kill-buffer (list b c g h))
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (agent-shell-studio)
        (agent-shell-studio--jump-activate manager (cons id a))
        (let ((editor-window (get-buffer-window editor frame)))
          (select-window editor-window)
          (kill-buffer a)
          (agent-shell-studio--track-visible-selection)
          (should (eq (selected-window) editor-window))
          (should-not (agent-shell-studio-state--layout-window-for-role :agent-shell))
          (with-current-buffer manager
            (let* ((fields (cdr (assoc id agent-shell-studio-card--entries)))
                   (children (agent-shell-studio--children fields)))
              (should (= (length children) 3))
              (should (seq-every-p #'agent-shell-studio--git-placeholder-p children))
              (should (equal (agent-shell-studio--navigation-target) (list id))))))))))

(ert-deftest agent-shell-studio-frame-layout/closing-only-agent-outside-git-removes-pane ()
  (wmft--with-family
    (with-current-buffer c (setq default-directory root))
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (agent-shell-studio)
        (agent-shell-studio--jump-activate manager (cons main a))
        (agent-shell-studio--jump-activate manager (cons root c))
        (kill-buffer c)
        (agent-shell-studio--track-visible-selection)
        (agent-shell-studio-refresh)
        (should-not (agent-shell-studio-state--layout-window-for-role :agent-shell))
        (should-not (get-buffer-window a frame))
        (should-not (agent-shell-studio-current-selection))
        (with-current-buffer manager
          (should-not (assoc root agent-shell-studio-card--entries))
          (should-not (agent-shell-studio--navigation-target))
          (agent-shell-studio-next)
          (should (equal (agent-shell-studio--navigation-target) (list main)))
          (agent-shell-studio-activate)
          (should (equal agent-shell-studio-card--selected-id main)))))))

(ert-deftest agent-shell-studio-frame-layout/closing-agent-from-sidebar-keeps-keyboard-focus ()
  (wmft--with-family
    (with-current-buffer c (agent-shell-studio--record-prompt))
    (with-current-buffer a (agent-shell-studio--record-prompt))
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (agent-shell-studio)
        (agent-shell-studio--jump-activate manager (cons main c))
        (select-window (get-buffer-window manager frame))
        (let ((fields (cdr (assoc main agent-shell-studio-card--entries))))
          (should (equal (seq-take (agent-shell-studio--children fields) 3) (list a c b))))
        (kill-buffer c)
        (agent-shell-studio--track-visible-selection)
        (should (eq (window-buffer) manager))
        (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :agent-shell)) b))
        (should (eq (buffer-local-value 'agent-shell-studio--navigation-child manager) b))))))

(ert-deftest agent-shell-studio-frame-layout/failed-render-restores-invoking-frame ()
  "A real split failure or quit restores the editor split, roles and side panels."
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame frame
      (let ((other-frame (agent-shell-studio-test--window-views)))
        (with-selected-frame frame
          (let* ((window-min-width 16)
                 (left (selected-window))
                 (right (split-window-below))
                 (agent-shell-studio-state-side-panels
                  (list (cons agent-shell-studio-buffer-name 'agent-shell-studio-toggle)))
                 (roles `((:agent-shell . ,a) (:magit . ,g)
                          (:editor . ,editor) (:terminal . ,terminal))))
            (set-window-buffer left a)
            (set-window-parameter left 'agent-shell-studio-layout-role :agent-shell)
            (set-window-buffer right editor)
            (set-window-parameter right 'agent-shell-studio-layout-role :editor)
            (select-window right)
            (with-current-buffer editor (insert (make-string 400 ?x)))
            (set-window-start right 30)
            (set-window-point right 80)
            (set-window-hscroll right 4)
            (let ((before (agent-shell-studio-test--window-views))
                  (configuration (current-window-configuration)))
              ;; Each successive right-hand split has half as much space.
              (let* ((spec '(left-right :agent-shell (left-right :editor (left-right :magit :terminal))))
                     (agent-shell-studio-state-layout-presets (list (cons "Deep splits" spec)))
                     (reason (error-message-string
                              (should-error (agent-shell-studio-state-apply-layout main a spec main roles)
                                            :type 'user-error))))
                (should (string-match-p "Deep splits" reason))
                (should (string-match-p (format "%d columns" (frame-width)) reason))
                (should (string-match-p "too small for splitting" reason)))
              (should (equal before (agent-shell-studio-test--window-views)))
              (should (compare-window-configurations configuration (current-window-configuration)))
              (cl-letf (((symbol-function 'agent-shell-studio-state--layout-render)
                         (lambda (w &rest _)
                           (set-window-parameter w 'agent-shell-studio-layout-role :magit)
                           (set-window-buffer w g)
                           (signal 'quit nil))))
                (should (eq 'quit (condition-case nil
                                      (agent-shell-studio-state-apply-layout main a :magit main roles)
                                    (quit 'quit)))))
              (should (equal before (agent-shell-studio-test--window-views))))))
        (should (equal other-frame (agent-shell-studio-test--window-views)))))))

(ert-deftest agent-shell-studio-frame-layout/narrow-frame-keeps-usable-panes ()
  "The normal sidebar and available roles fit an 80-column frame at real minima."
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (let ((window-min-width 10) (window-min-height 4)
              (agent-shell-studio-width 55)
              (agent-shell-studio-state-side-panels
               (list (cons agent-shell-studio-buffer-name 'agent-shell-studio-toggle)))
              (roles `((:agent-shell . ,a) (:magit . ,g)
                       (:editor . ,editor) (:terminal . ,terminal))))
          (should (= 80 (frame-width)))
          ;; Opening the sidebar before choosing a workspace is the usual path.
          (agent-shell-studio-toggle)
          (agent-shell-studio-state-apply-layout main a nil main roles)
          (let* ((panel (get-buffer-window manager frame))
                 (body (window-body-width panel)))
            (should panel)
            (with-current-buffer manager
              (agent-shell-studio-refresh)
              (should (= body (agent-shell-studio-card--current-width)))
              (dolist (shown '(nil t))
                (let ((agent-shell-studio-card--show-help shown))
                  (agent-shell-studio-card--render :force t)
                  (dolist (line (split-string (buffer-string) "\n" t))
                    (should (<= (string-width line) body)))))))
          (dolist (role roles)
            (let ((w (agent-shell-studio-state--layout-window-for-role (car role))))
              (should (eq (window-buffer w) (cdr role)))
              (should (>= (window-total-width w) 15))))
          (agent-shell-studio-state-apply-layout
           main a '(left-right (left-right :agent-shell :editor) (left-right :magit :terminal))
           main roles)
          (dolist (role roles)
            (should (get-buffer-window (cdr role) frame))))))))

(ert-deftest agent-shell-studio-frame-layout/single-pane-fills-narrow-frame-beside-sidebar ()
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (let ((roles (list (cons :agent-shell a) (cons :magit g)
                            (cons :terminal terminal) (cons :editor editor))))
          (should-not (assoc "Compact" agent-shell-studio-state-layout-presets))
          (agent-shell-studio-toggle)
          (agent-shell-studio-state-apply-layout main a nil main roles nil :agent-shell)
          (let ((agent (get-buffer-window a frame)) (sidebar (get-buffer-window manager frame)))
            (should (= (+ (window-total-width agent) (window-total-width sidebar)) (frame-width)))
            (should (= (window-total-height agent) (window-total-height sidebar))))
          (dolist (buf (list editor g terminal))
            (should (buffer-live-p buf))
            (should-not (get-buffer-window buf frame))))))))

(ert-deftest agent-shell-studio-frame-layout/side-panel-on-each-frame ()
  "An existing sidebar on A does not satisfy B's layout or get closed by it."
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame second
      (let ((first (selected-frame))
            (agent-shell-studio-state-side-panels
             (list (cons agent-shell-studio-buffer-name 'agent-shell-studio-toggle))))
        (agent-shell-studio-state-apply-layout main a :agent-shell main)
        (let ((first-panel (get-buffer-window manager first)))
          (should first-panel)
          (with-selected-frame second
            (agent-shell-studio-state-apply-layout wt b :agent-shell main)
            (should (get-buffer-window manager second))
            (should (eq (window-buffer (selected-window)) b)))
          (should (eq (get-buffer-window manager first) first-panel)))))))

(ert-deftest agent-shell-studio-frame-layout/toggle-target-is-frame-local ()
  "A toggle from A's shared editor hides and restores A's chat, not B's."
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame second
      (let* ((first (selected-frame))
             (other (file-name-as-directory (make-temp-file "studio-frame-b-" t)))
             (beta (wmt--make-shell-buffer " *studio-frame-beta*" other)))
        (push beta buffers)
        (with-current-buffer beta (setq major-mode 'agent-shell-mode))
        (unwind-protect
            (cl-letf (((symbol-function 'agent-shell-buffers)
                       (lambda (&rest _) (list a b c beta))))
              (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
              (agent-shell-studio--select main b t)
              (agent-shell-studio--apply-layout main b)
              (select-window (agent-shell-studio-state--layout-window-for-role :editor))
              (with-selected-frame second
                (with-current-buffer manager (agent-shell-studio--select other beta))
                (should (get-buffer-window beta second)))
              (should (eq first (selected-frame)))
              (agent-shell-studio-toggle-agent-shell)
              (should (eq (window-buffer (selected-window)) b))
              (agent-shell-studio-toggle-agent-shell)
              (should-not (get-buffer-window b first))
              (should-not (get-buffer-window beta first))
              (should (memq :agent-shell (agent-shell-studio-state-hidden-roles main)))
              (should-not (agent-shell-studio-state-hidden-roles other))
              (should (get-buffer-window beta second))
              (agent-shell-studio-toggle-agent-shell)
              (should (eq (window-buffer (selected-window)) b))
              (with-selected-frame second
                (should (eq (plist-get (agent-shell-studio-current-selection) :agent-buffer) beta))))
          (delete-directory other t))))))

(ert-deftest agent-shell-studio-frame-layout/first-jump-focuses-default-agent ()
  "A default card chosen by refresh is not an already-displayed layout."
  (wmft--with-family
    (delete-other-windows)
    (set-window-buffer (selected-window) editor)
    (set-window-parameter (selected-window) 'agent-shell-studio-layout-role nil)
    (with-current-buffer manager
      (agent-shell-studio-mode)
      (agent-shell-studio-refresh)
      (should (equal agent-shell-studio-card--selected-id main))
      (should-not (get-buffer-window a))
      (let ((agent-shell-studio-jump-use-helm nil))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt table &rest _) (car (all-completions "" table)))))
          (agent-shell-studio-jump)))
      (should (eq (window-buffer (selected-window)) a)))))

(ert-deftest agent-shell-studio-frame-layout/preset-keeps-this-frames-family-children ()
  "Two frames can choose different Agent and Git children of the same family."
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame second
      (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
      (agent-shell-studio--select main b t)
      (agent-shell-studio--select main g t)
      (agent-shell-studio--apply-layout main b)
      (with-selected-frame second
        (with-current-buffer manager
          (agent-shell-studio--select main c t)
          (agent-shell-studio--select main h t)
          (agent-shell-studio--apply-layout main c)))
      (select-window (agent-shell-studio-state--layout-window-for-role :editor))
      (agent-shell-studio-set-layout "Rows")
      (should (get-buffer-window b (selected-frame)))
      (should (get-buffer-window g (selected-frame)))
      (should (get-buffer-window c second))
      (should (get-buffer-window h second)))))

(ert-deftest agent-shell-studio-frame-layout/refocusing-editor-syncs-sidebar-without-rendering ()
  "On return to A, sidebar commands must use A's children without moving focus."
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame second
      (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
      (agent-shell-studio--select main a t)
      (agent-shell-studio--select main g t)
      (agent-shell-studio--apply-layout main a)
      (delete-window (get-buffer-window a))
      (select-window (agent-shell-studio-state--layout-window-for-role :editor))
      (let ((before (agent-shell-studio-test--window-views))
            (agent-shell-studio--unseen-done (make-hash-table :test #'eq)))
        (puthash a t agent-shell-studio--unseen-done)
        (with-selected-frame second
          (with-current-buffer manager
            (agent-shell-studio--select main b t)
            (agent-shell-studio--select main h t)
            (agent-shell-studio--apply-layout main b)))
        (agent-shell-studio--auto-select)
        (with-current-buffer manager
          (should (eq agent-shell-studio--selected-shell a))
          (should (eq (agent-shell-studio--selected-magit) g)))
        (should (gethash a agent-shell-studio--unseen-done))
        (should (equal before (agent-shell-studio-test--window-views)))
        (should (get-buffer-window b second))
        (should (get-buffer-window h second))))))

(ert-deftest agent-shell-studio-frame-layout/jump-can-visit-an-intentionally-hidden-child ()
  "An explicit visit works even when all roles are hidden, without unhiding them."
  (wmft--with-family
    (agent-shell-studio-mode)
    (agent-shell-studio-refresh)
    (dolist (role '(:agent-shell :editor :magit :terminal))
      (agent-shell-studio-state-set-role-hidden main role t))
    (agent-shell-studio--apply-layout main a)
    (let ((hidden (agent-shell-studio-state-hidden-roles main))
          (agent-shell-studio-jump-use-helm nil))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _) (car (all-completions "" table)))))
        (agent-shell-studio-jump))
      (should (eq (window-buffer (selected-window)) a))
      (should (equal hidden (agent-shell-studio-state-hidden-roles main)))
      (should-not (get-buffer-window g))
      (should-not (get-buffer-window terminal)))))

(ert-deftest agent-shell-studio-frame-layout/pre-sidebar-fallback-is-frame-local ()
  "First use on B takes B's directory, and returning to A retains A's context."
  (wmft--with-family
    (let ((agent-shell-studio-buffer-name " *studio-no-sidebar*")
          (agent-shell-studio--fallback-context nil)
          (agent-shell-studio-state-layout '(left-right :editor :terminal))
          (agent-shell-studio-state-layout-resolver-function nil)
          (other-terminal (generate-new-buffer " *studio-other-terminal*")))
      (push other-terminal buffers)
      (agent-shell-studio-test--with-second-frame second
        (cl-letf (((symbol-function 'agent-shell-studio-terminal-for-directory)
                   (lambda (dir) (cond ((equal dir main) terminal) ((equal dir wt) other-terminal)))))
          (switch-to-buffer g)
          (agent-shell-studio-toggle-terminal)
          (should (eq (window-buffer (selected-window)) terminal))
          (with-selected-frame second
            (switch-to-buffer h)
            (agent-shell-studio-toggle-terminal)
            (should (eq (window-buffer (selected-window)) other-terminal)))
          (agent-shell-studio-toggle-terminal)
          (should-not (get-buffer-window terminal (selected-frame)))
          (should (get-buffer-window other-terminal second)))))))

(ert-deftest agent-shell-studio-frame-layout/hidden-manager-is-not-a-virgin-frames-selection ()
  "A fresh frame has no active selection just because a hidden manager exists."
  (wmft--with-family
    (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
    (agent-shell-studio--select main b t)
    (agent-shell-studio--apply-layout main b)
    (should-not (get-buffer-window manager t))
    (agent-shell-studio-test--with-second-frame second
      (with-selected-frame second
        (should-not (agent-shell-studio-current-selection)))
      (should (eq (plist-get (agent-shell-studio-current-selection) :agent-buffer) b)))))

(ert-deftest agent-shell-studio-frame-layout/explicit-layout-without-sidebar-keeps-its-workspace ()
  "Applying a layout without a manager still establishes the pane toggle target."
  (wmft--with-family
    (let ((agent-shell-studio-buffer-name " *studio-absent-manager*")
          (agent-shell-studio--fallback-context nil))
      (agent-shell-studio-test--with-second-frame second
        (with-selected-frame second
          (agent-shell-studio-state-apply-layout
           main b nil main `((:agent-shell . ,b) (:editor . ,editor) (:magit . ,h)
                             (:terminal . ,terminal)))
          (select-window (agent-shell-studio-state--layout-window-for-role :editor))
          (cl-letf (((symbol-function 'agent-shell-studio--create-role-buffer)
                     (lambda (&rest _) (ert-fail "A different project's chat was requested"))))
            (agent-shell-studio-toggle-agent-shell)
            (should (eq (window-buffer (selected-window)) b))
            (agent-shell-studio-toggle-agent-shell))
          (should-not (get-buffer-window b second))
          (should (memq :agent-shell (agent-shell-studio-state-hidden-roles main)))
          (should (get-buffer-window h second)))))))

(ert-deftest agent-shell-studio-frame-layout/dead-checkout-refreshes-visible-roles ()
  "Fallback updates an existing pair in place, including on an unfocused frame."
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame second
      (let ((linked-term (generate-new-buffer " *studio-linked-term*")))
        (push linked-term buffers)
        (cl-letf (((symbol-function 'agent-shell-studio-terminal-for-directory)
                   (lambda (dir) (cond ((equal dir main) terminal) ((equal dir wt) linked-term)))))
          (agent-shell-studio-mode)
          (agent-shell-studio-refresh)
          (with-selected-frame second
            (with-current-buffer manager
              (agent-shell-studio--select main h t)
              (agent-shell-studio--apply-layout main a))
            (select-window (agent-shell-studio-state--layout-window-for-role :editor)))
          (let ((git-window (get-buffer-window h second))
                (term-window (get-buffer-window linked-term second))
                (focus (frame-selected-window second))
                (views (agent-shell-studio-test--window-views)))
            (should (and git-window term-window))
            (kill-buffer h)
            (agent-shell-studio-refresh)
            (should (eq (window-buffer git-window) g))
            (should (eq (window-buffer term-window) terminal))
            (should (eq focus (frame-selected-window second)))
            (should (equal views (agent-shell-studio-test--window-views)))))))))

(ert-deftest agent-shell-studio-frame-layout/dead-checkout-never-opens-panes ()
  "Without a matching terminal, remove only the stale pane; leave hidden Git hidden."
  (wmft--with-family
    (cl-letf (((symbol-function 'agent-shell-studio-terminal-for-directory)
               (lambda (dir) (and (equal dir wt) terminal)))
              ((symbol-function 'agent-shell-studio-ensure-terminal)
               (lambda (&rest _) (ert-fail "Refresh started a terminal"))))
      (agent-shell-studio-mode)
      (agent-shell-studio-refresh)
      (agent-shell-studio-state-set-role-hidden main :magit t)
      (agent-shell-studio--select main h t)
      (agent-shell-studio--apply-layout main a)
      (let ((agent-window (get-buffer-window a)) (editor-window (get-buffer-window editor)))
        (should (get-buffer-window terminal))
        (kill-buffer h)
        (agent-shell-studio-refresh)
        (should-not (get-buffer-window g))
        (should-not (get-buffer-window terminal))
        (should (buffer-live-p terminal))
        (should (eq agent-window (get-buffer-window a)))
        (should (eq editor-window (get-buffer-window editor)))
        (should (equal '(:magit) (agent-shell-studio-state-hidden-roles main)))))))

(ert-deftest agent-shell-studio-frame-layout/getter-does-not-enable-tracking ()
  "A read before activation must not install the global hooks or display rule."
  (let ((was-enabled agent-shell-studio-global-mode)
        (agent-shell-studio-buffer-name " *studio-read-only-selection*"))
    (unwind-protect
        (progn
          (agent-shell-studio-global-mode -1)
          (should-not (agent-shell-studio-current-selection))
          (should-not agent-shell-studio-global-mode)
          (should-not (member agent-shell-studio-state--editor-display-buffer-rule display-buffer-alist)))
      (agent-shell-studio-global-mode (if was-enabled 1 -1)))))

(ert-deftest agent-shell-studio-frame-layout/replacement-remaps-only-the-moved-membership ()
  "Transfer hidden selections, retaining a secondary card and unrelated choices."
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame second
      (let* ((first (selected-frame)) (destination (concat root "moved/"))
             (shared (concat root "shared/"))
             (new (wmt--make-shell-buffer " *studio-moved-agent*" destination))
             (unchanged (list :workspace-id main :directory main :agent-buffer c))
             (prior (frame-parameter first 'agent-shell-studio-fallback))
             (roles `((:agent-shell . ,a) (:magit . ,g) (:terminal . ,terminal) (:editor . ,editor))))
        (push new buffers)
        (make-directory shared)
        (make-directory destination)
        (unwind-protect
            (progn
              (agent-shell-studio-state-set-role-hidden main :agent-shell t)
              (agent-shell-studio-state-set-role-hidden shared :agent-shell t)
              (agent-shell-studio-state-apply-layout main a nil main roles)
              (set-frame-parameter first 'agent-shell-studio-fallback unchanged)
              (with-selected-frame second
                (agent-shell-studio-state-apply-layout shared a nil shared roles)
                (set-frame-parameter second 'agent-shell-studio-fallback
                                     (list :workspace-id shared :directory shared :agent-buffer a
                                           :role-buffers roles)))
              (kill-buffer a)
              (let ((views (agent-shell-studio-test--window-views))
                    (other-views (with-selected-frame second (agent-shell-studio-test--window-views))))
                (agent-shell-studio--replace-frame-shell
                 a new (lambda (id) (if (equal id main) destination id)))
                (let ((moved (frame-parameter first 'agent-shell-studio-selection)))
                  (should (eq (plist-get moved :agent-buffer) new))
                  (should (eq (alist-get :agent-shell (plist-get moved :role-buffers)) new))
                  (should (equal (plist-get moved :workspace-id) destination))
                  (should (equal (plist-get moved :directory) destination))
                  (should-not (plist-get moved :magit-buffer))
                  (should-not (alist-get :terminal (plist-get moved :role-buffers))))
                (should (eq unchanged (frame-parameter first 'agent-shell-studio-fallback)))
                (dolist (param '(agent-shell-studio-selection agent-shell-studio-fallback))
                  (let ((retained (frame-parameter second param)))
                    (should (eq (plist-get retained :agent-buffer) new))
                    (should (eq (alist-get :agent-shell (plist-get retained :role-buffers)) new))
                    (should (eq (alist-get :magit (plist-get retained :role-buffers)) g))
                    (should (equal (plist-get retained :workspace-id) shared))))
                (should (equal views (agent-shell-studio-test--window-views)))
                (should (equal other-views (with-selected-frame second
                                             (agent-shell-studio-test--window-views))))
                (should (memq :agent-shell (agent-shell-studio-state-hidden-roles shared)))))
          (set-frame-parameter first 'agent-shell-studio-fallback prior))))))

(ert-deftest agent-shell-studio-frame-layout/public-restart-updates-hidden-frame-agent ()
  "A real restart command replaces A's visible and B's hidden Agent references."
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame second
      (let ((first (selected-frame)) (agent-shell-prefer-viewport-interaction nil)
            (roles `((:agent-shell . ,a) (:editor . ,editor))) agent-shell-mode-hook replacement)
        (agent-shell-studio-state-apply-layout main a :agent-shell main roles)
        (with-selected-frame second
          (agent-shell-studio-state-set-role-hidden main :agent-shell t)
          (agent-shell-studio-state-apply-layout main a '(left-right :agent-shell :editor) main roles))
        (cl-letf (((symbol-function 'agent-shell--start)
                   (lambda (&rest _)
                     (setq replacement (wmt--set-shell-session
                                        (wmt--make-shell-buffer " *studio-restarted*" main)
                                        'codex "fresh"))
                     (with-current-buffer replacement
                       (setq major-mode 'agent-shell-mode)
                       (run-hooks 'agent-shell-mode-hook))
                     (push replacement buffers)
                     replacement))
                  ((symbol-function 'agent-shell-buffers)
                   (lambda (&rest _) (seq-filter #'buffer-live-p (list a b c replacement)))))
          (with-current-buffer manager (agent-shell-studio-restart-shell)))
        (should-not (buffer-live-p a))
        (should (buffer-live-p replacement))
        (should (get-buffer-window replacement first))
        (should-not (get-buffer-window replacement second))
        (dolist (frame (list first second))
          (let ((context (frame-parameter frame 'agent-shell-studio-selection)))
            (should (eq (plist-get context :agent-buffer) replacement))
            (should (eq (alist-get :agent-shell (plist-get context :role-buffers)) replacement))
            (should (equal (plist-get context :workspace-id) main))))))))

(provide 'agent-shell-studio-frame-layout-tests)
;;; agent-shell-studio-frame-layout-tests.el ends here
