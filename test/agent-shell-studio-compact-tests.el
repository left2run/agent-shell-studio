;;; agent-shell-studio-compact-tests.el --- Frame-local Compact view -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'agent-shell-studio-frame-layout-tests)
(require 'agent-shell-studio-checkout-terminal-tests)

(defun agent-shell-studio-test--compact-pane (role buffer)
  "Assert ROLE shows BUFFER beside the sidebar; return its sole main window."
  (let ((windows (seq-remove (lambda (w) (window-parameter w 'window-side))
                             (window-list nil 'no-minibuf))))
    (should (= 1 (length windows)))
    (should (eq role (frame-parameter nil 'agent-shell-studio-compact-role)))
    (should (eq role (window-parameter (car windows) 'agent-shell-studio-layout-role)))
    (should (eq buffer (window-buffer (car windows))))
    (car windows)))

(ert-deftest agent-shell-studio-compact/independent-of-layout-and-hidden-roles ()
  (wmtt--with-terminals
    (agent-shell-studio-test--with-second-frame frame
      (let ((original (agent-shell-studio-test--window-views)))
        (with-selected-frame frame
          (agent-shell-studio)
          (agent-shell-studio-set-layout "Rows")
          (agent-shell-studio-state-set-role-hidden main :terminal t)
          (agent-shell-studio--apply-layout main a)
          (select-window (agent-shell-studio-state--layout-window-for-role :editor))
          (agent-shell-studio-toggle-compact)
          (let ((pane (agent-shell-studio-test--compact-pane :editor editor))
                (sidebar (get-buffer-window manager frame)))
            (should sidebar)
            (dolist (command '(agent-shell-studio-toggle-terminal agent-shell-studio-toggle-terminal))
              (funcall command)
              (should (eq pane (agent-shell-studio-test--compact-pane :terminal terminal)))
              (should (eq pane (selected-window))))
            (should (equal (agent-shell-studio-state-hidden-roles main) '(:terminal)))
            (should (equal "Rows" (gethash main agent-shell-studio--layout-overrides)))
            (let ((agent-shell-studio-state-directory (expand-file-name "slots/" root)))
              (agent-shell-studio-state-save "while-compact")
              (let* ((slot (agent-shell-studio-state--read "while-compact"))
                     (ws (car (plist-get slot :workspaces))))
                (should (equal "Rows" (plist-get ws :layout)))
                (should (equal '(:terminal) (plist-get ws :hidden)))))
            (agent-shell-studio-toggle-compact)
            (should-not (frame-parameter frame 'agent-shell-studio-compact-role))
            (should (eq sidebar (get-buffer-window manager frame)))
            (should-not (get-buffer-window terminal frame))
            (should (buffer-live-p terminal))
            (dolist (buf (list a editor g)) (should (get-buffer-window buf frame)))
            (should (= (window-left-column (get-buffer-window a frame))
                       (window-left-column (get-buffer-window g frame))))))
        (should-not (frame-parameter nil 'agent-shell-studio-compact-role))
        (should (equal original (agent-shell-studio-test--window-views)))))))

(ert-deftest agent-shell-studio-compact/omitted-role-can-be-created-but-not-implicitly ()
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (let ((agent-shell-studio-state-layout :editor) (creations 0) existing)
          (cl-letf (((symbol-function 'agent-shell-studio-terminal-for-directory)
                     (lambda (_) existing))
                    ((symbol-function 'agent-shell-studio-ensure-terminal)
                     (lambda (_) (cl-incf creations) (setq existing terminal))))
            (agent-shell-studio)
            (agent-shell-studio--apply-layout main a)
            (select-window (get-buffer-window editor frame))
            (agent-shell-studio-toggle-compact)
            (should (zerop creations))
            (agent-shell-studio-toggle-terminal)
            (agent-shell-studio-toggle-terminal)
            (should (= 1 creations))
            (agent-shell-studio-test--compact-pane :terminal terminal)
            (agent-shell-studio-toggle-compact)
            (should-not (get-buffer-window terminal frame))
            (should (get-buffer-window editor frame))))))))

(ert-deftest agent-shell-studio-compact/failed-requests-and-exit-leave-the-pane-intact ()
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (agent-shell-studio)
        (agent-shell-studio--apply-layout main a)
        (select-window (get-buffer-window editor frame))
        (agent-shell-studio-toggle-compact)
        (let ((before (agent-shell-studio-test--window-views)))
          (dolist (reason '(quit user-error))
            (cl-letf (((symbol-function 'agent-shell-studio--role-buffer)
                       (lambda (&rest _) nil))
                      ((symbol-function 'agent-shell-studio--create-role-buffer)
                       (lambda (&rest _) (signal reason '("Request declined")))))
              (should (eq reason (condition-case err (agent-shell-studio-toggle-agent-shell)
                                   ((error quit) (car err))))))
            (should (equal before (agent-shell-studio-test--window-views))))
          (agent-shell-studio-set-layout "Columns")
          (let ((window-min-width 25))
            (should-error (agent-shell-studio-toggle-compact) :type 'user-error))
          (agent-shell-studio-test--compact-pane :editor editor)
          (should (equal before (agent-shell-studio-test--window-views))))))))

(ert-deftest agent-shell-studio-compact/sidebar-error-does-not-commit-a-role-switch ()
  (wmtt--with-terminals
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (agent-shell-studio)
        (agent-shell-studio--jump-activate manager (cons main b))
        (agent-shell-studio-toggle-compact)
        (let ((selection (frame-parameter frame 'agent-shell-studio-selection))
              (before (agent-shell-studio-test--window-views)))
          (cl-letf (((symbol-function 'agent-shell-studio--resync)
                     (lambda () (error "Sidebar refresh failed"))))
            (should-error (agent-shell-studio-toggle-terminal)))
          (should (eq selection (frame-parameter frame 'agent-shell-studio-selection)))
          (agent-shell-studio-test--compact-pane :agent-shell b)
          (should (equal before (agent-shell-studio-test--window-views))))))))

(defun agent-shell-studio-test--click-child (panel property child)
  "Send a mouse click to CHILD's rendered PROPERTY in PANEL."
  (let ((pos (with-current-buffer (window-buffer panel)
               (text-property-any (point-min) (point-max) property child))))
    (ert-info ((format "Looking for %s in %s" (buffer-name child)
                       (with-current-buffer (window-buffer panel)
                         (buffer-substring-no-properties (point-min) (point-max)))))
      (should pos))
    (agent-shell-studio-mouse-select (list 'mouse-1 (list panel pos '(1 . 1) 0)))))

(ert-deftest agent-shell-studio-compact/child-visits-choose-exact-buffers ()
  (wmtt--with-terminals
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (agent-shell-studio)
        (agent-shell-studio-activate)
        (let ((panel (get-buffer-window manager frame)))
          (select-window panel)
          (agent-shell-studio-toggle-compact)
          (agent-shell-studio-toggle-terminal)
          (let ((pane (agent-shell-studio-test--compact-pane :terminal terminal)))
            (agent-shell-studio-test--click-child panel 'agent-shell-studio-shell b)
            (should (eq pane (agent-shell-studio-test--compact-pane :agent-shell b)))
            (with-selected-window panel (agent-shell-studio-card-page-down))
            (agent-shell-studio-test--click-child panel 'agent-shell-studio-magit h)
            (should (eq pane (agent-shell-studio-test--compact-pane :magit h)))
            (agent-shell-studio-toggle-terminal)
            (should (eq pane (agent-shell-studio-test--compact-pane :terminal linked-terminal)))
            (agent-shell-studio-toggle-editor)
            (select-window panel)
            (agent-shell-studio-prev)
            (agent-shell-studio-test--compact-pane :editor editor)
            (let ((child (cdr (agent-shell-studio--navigation-target))))
              (should (buffer-live-p child))
              (agent-shell-studio-activate)
              (should (eq pane (selected-window)))
              (should (eq child (window-buffer pane))))
            (agent-shell-studio--jump-activate manager (cons main a))
            (should (eq pane (agent-shell-studio-test--compact-pane :agent-shell a)))
            (should (eq panel (get-buffer-window manager frame)))))))))

(ert-deftest agent-shell-studio-compact/workspace-headers-retain-role-not-old-workspace ()
  (wmtt--with-terminals
    (let* ((other (file-name-as-directory (expand-file-name "other" root)))
           (beta (wmt--make-shell-buffer " *studio-compact-beta*" other)))
      (make-directory other)
      (push beta buffers)
      (with-current-buffer beta (setq major-mode 'agent-shell-mode))
      (cl-letf (((symbol-function 'agent-shell-buffers) (lambda (&rest _) (list a b c beta))))
        (agent-shell-studio-test--with-second-frame frame
          (with-selected-frame frame
            (agent-shell-studio)
            (agent-shell-studio--jump-activate manager (cons main a))
            (agent-shell-studio-toggle-compact)
            (agent-shell-studio-toggle-editor)
            (agent-shell-studio--jump-activate manager (cons other nil))
            (agent-shell-studio-test--compact-pane :editor editor)
            (agent-shell-studio-set-layout "Rows")
            (agent-shell-studio-state-set-role-hidden other :editor t)
            (agent-shell-studio--jump-activate manager (cons main nil))
            (agent-shell-studio-toggle-terminal)
            (agent-shell-studio-test--compact-pane :terminal terminal)
            (select-window (get-buffer-window manager frame))
            (agent-shell-studio-navigate-up)
            (setq agent-shell-studio--navigation-id other)
            (agent-shell-studio-activate)
            (agent-shell-studio-test--compact-pane :agent-shell beta)
            (agent-shell-studio-toggle-compact)
            (should-not (frame-parameter frame 'agent-shell-studio-compact-role))
            (should (get-buffer-window beta frame))
            (dolist (buf (list a editor g terminal))
              (should-not (get-buffer-window buf frame)))))))))

(ert-deftest agent-shell-studio-compact/sidebar-entry-follows-git-child ()
  (wmtt--with-terminals
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (agent-shell-studio)
        (agent-shell-studio-activate)
        (select-window (get-buffer-window manager frame))
        (agent-shell-studio--select main h)
        (should (eq (key-binding (kbd "z")) #'agent-shell-studio-toggle-compact))
        (call-interactively (key-binding (kbd "z")))
        (agent-shell-studio-test--compact-pane :magit h)))))

(ert-deftest agent-shell-studio-compact/reselect-shown-magit-keeps-log-but-tab-visits-status ()
  (wmtt--with-terminals
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (agent-shell-studio)
        (agent-shell-studio--jump-activate manager (cons main g))
        (let ((magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1))
          (should (eq g (window-buffer (selected-window))))
          ;; The real command loop enters the selected window's buffer.
          (with-current-buffer g (call-interactively #'magit-log-current)))
        (select-window (agent-shell-studio-state--layout-window-for-role :magit))
        (let ((log (window-buffer (selected-window))))
          (push log buffers)
          (should (provided-mode-derived-p (buffer-local-value 'major-mode log) 'magit-log-mode))
          (should (file-equal-p main (buffer-local-value 'default-directory log)))
          (agent-shell-studio-toggle-compact)
          (agent-shell-studio-test--compact-pane :magit log)
          (agent-shell-studio-toggle-magit)
          (agent-shell-studio-test--compact-pane :magit log)
          (agent-shell-studio--jump-activate manager (cons main g))
          (agent-shell-studio-test--compact-pane :magit g))))))

(ert-deftest agent-shell-studio-compact/browsing-does-not-visit-or-retarget-shortcuts ()
  (wmtt--with-terminals
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (agent-shell-studio)
        (agent-shell-studio-activate)
        (agent-shell-studio-toggle-compact)
        (select-window (get-buffer-window manager frame))
        (agent-shell-studio-next)
        (should (eq b (cdr (agent-shell-studio--navigation-target))))
        (agent-shell-studio-test--compact-pane :agent-shell a)
        (should (eq a (plist-get (agent-shell-studio-current-selection) :agent-buffer)))
        (agent-shell-studio-activate)
        (agent-shell-studio-test--compact-pane :agent-shell b)
        (agent-shell-studio-toggle-terminal)
        (select-window (get-buffer-window manager frame))
        (dotimes (_ 3) (agent-shell-studio-next))
        (should (eq h (cdr (agent-shell-studio--navigation-target))))
        (agent-shell-studio-toggle-terminal)
        (agent-shell-studio-test--compact-pane :terminal terminal)
        (select-window (get-buffer-window manager frame))
        (agent-shell-studio-activate)
        (agent-shell-studio-test--compact-pane :magit h)
        (agent-shell-studio-toggle-terminal)
        (agent-shell-studio-test--compact-pane :terminal linked-terminal)))))

(ert-deftest agent-shell-studio-compact/terminal-only-workspace-remains-the-frame-target ()
  (wmtt--with-terminals
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (let* ((agent-shell-studio-buffer-name " *studio-terminal-only-sidebar*")
               (other (file-name-as-directory (expand-file-name "terminal-only" root)))
               (term (generate-new-buffer " *studio-lone-terminal*"))
               (file (generate-new-buffer " *studio-terminal-only-file*"))
               (agent-shell-studio-state-side-panels
                (list (cons agent-shell-studio-buffer-name #'agent-shell-studio-toggle))))
          (unwind-protect
              (progn
                (make-directory other)
                (push file buffers)
                (push term buffers)
                (with-current-buffer term (setq major-mode 'ghostel-mode default-directory other))
                (agent-shell-studio-attach-terminal term other)
                (switch-to-buffer file)
                (setq default-directory other)
                (agent-shell-studio-toggle-terminal)
                (should (eq term (window-buffer (selected-window))))
                (agent-shell-studio-toggle-compact)
                (should (get-buffer-window agent-shell-studio-buffer-name frame))
                (agent-shell-studio-toggle-terminal)
                (agent-shell-studio-test--compact-pane :terminal term)
                (should (equal other (plist-get (agent-shell-studio-current-selection) :workspace-id))))
            (when-let* ((sidebar (get-buffer agent-shell-studio-buffer-name))) (kill-buffer sidebar))))))))

(ert-deftest agent-shell-studio-compact/dead-terminal-falls-back-with-sidebar-closed ()
  (wmtt--with-terminals
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (agent-shell-studio)
        (agent-shell-studio--jump-activate manager (cons main b))
        (agent-shell-studio-toggle-compact)
        (agent-shell-studio-toggle-terminal)
        (let ((pane (agent-shell-studio-test--compact-pane :terminal terminal)))
          (agent-shell-studio-toggle)
          (should-not (get-buffer-window manager frame))
          (kill-buffer terminal)
          (let ((deadline (+ (float-time) 1)))
            (while (and (not (eq (window-buffer pane) b)) (< (float-time) deadline))
              (accept-process-output nil 0.02)))
          (should (eq pane (agent-shell-studio-test--compact-pane :agent-shell b)))
          (should-not (get-buffer-window manager frame))
          (should-not (agent-shell-studio-state-hidden-roles main)))))))

(ert-deftest agent-shell-studio-compact/dead-checkout-never-leaves-a-tagged-empty-pane ()
  (wmtt--with-terminals
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (agent-shell-studio)
        (agent-shell-studio--jump-activate manager (cons main h))
        (agent-shell-studio-toggle-compact)
        (let ((pane (agent-shell-studio-test--compact-pane :magit h)))
          (kill-buffer g)
          (kill-buffer h)
          (agent-shell-studio-refresh)
          (should (eq pane (agent-shell-studio-test--compact-pane :agent-shell a))))))))

(ert-deftest agent-shell-studio-compact/dead-agent-uses-next-live-tab-without-opening-sidebar ()
  (wmtt--with-terminals
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (agent-shell-studio)
        (agent-shell-studio--jump-activate manager (cons main a))
        (agent-shell-studio-toggle-compact)
        (agent-shell-studio-toggle)
        (kill-buffer a)
        (let ((deadline (+ (float-time) 2)))
          (while (and (not (eq (plist-get (frame-parameter frame 'agent-shell-studio-selection)
                                          :agent-buffer) b))
                      (< (float-time) deadline))
            (accept-process-output nil 0.02)))
        (agent-shell-studio-test--compact-pane :agent-shell b)
        (should-not (get-buffer-window manager frame))))))

(ert-deftest agent-shell-studio-compact/magit-quit-removes-buffer-before-its-kill-hook ()
  (wmtt--with-terminals
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (agent-shell-studio)
        (agent-shell-studio--jump-activate manager (cons main h))
        (agent-shell-studio-toggle-compact)
        (agent-shell-studio-toggle)
        (kill-buffer g)
        (select-window (get-buffer-window h frame))
        (magit-mode-bury-buffer '(4))
        (should-not (buffer-live-p h))
        (let ((deadline (+ (float-time) 2)))
          (while (and (eq :magit (frame-parameter frame 'agent-shell-studio-compact-role))
                      (< (float-time) deadline))
            (accept-process-output nil 0.02)))
        (agent-shell-studio-test--compact-pane :agent-shell a)
        (should-not (get-buffer-window manager frame))))))

(provide 'agent-shell-studio-compact-tests)
;;; agent-shell-studio-compact-tests.el ends here
