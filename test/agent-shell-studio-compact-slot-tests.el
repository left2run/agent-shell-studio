;;; agent-shell-studio-compact-slot-tests.el --- Named slots and Compact view -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'agent-shell-studio-frame-layout-tests)
(require 'agent-shell-studio-process-tests)

(defmacro agent-shell-studio-compact-slot-tests--with-workspace (&rest body)
  "Run BODY with one live Magit workspace and a manually advanced queue."
  (declare (indent 0) (debug t))
  `(agent-shell-studio-process-tests--with-worker
     (let* ((agent-shell-studio-state-restore-applies-layout t)
            (agent-shell-studio-state-side-panels nil)
            (agent-shell-studio-state-layout '(left-right :editor :magit))
            (agent-shell-studio-state--layout-preset-index 0)
            (agent-shell-studio-state--last-slot nil)
            (agent-shell-studio-state-status-style 'classic)
            (agent-shell-studio--layout-overrides (make-hash-table :test #'equal))
            (agent-shell-studio-state--hidden-roles (make-hash-table :test #'equal))
            (workspace-context (list :workspace-id wmt-root :directory wmt-root))
            (git-buffer (agent-shell-studio-state--restore-magit-for-dir wmt-root))
            (agent-shell-studio-state-capture-workspaces-function
             (lambda ()
               (seq-filter (lambda (ws) (equal (plist-get ws :id) wmt-root))
                           (agent-shell-studio-capture-workspaces)))))
       (cl-letf (((symbol-function 'agent-shell-studio-state--restore-schedule) #'ignore))
         ,@body))))

(defun agent-shell-studio-compact-slot-tests--restore (slot frame)
  "Start SLOT on FRAME, then finish its queue from the caller's frame."
  (let ((before (frame-parameter frame 'agent-shell-studio-compact-role)))
    (with-selected-frame frame (agent-shell-studio-state-restore slot))
    (should (eq before (frame-parameter frame 'agent-shell-studio-compact-role)))
    (should agent-shell-studio-state--restore-job)
    (agent-shell-studio-state--restore-step agent-shell-studio-state--restore-job)
    (should-not agent-shell-studio-state--restore-job)))

(ert-deftest agent-shell-studio-compact-slot/round-trip-on-invoking-frame ()
  (agent-shell-studio-compact-slot-tests--with-workspace
    (puthash wmt-root "Rows" agent-shell-studio--layout-overrides)
    (agent-shell-studio-state-set-role-hidden wmt-root :magit t)
    (agent-shell-studio-test--with-second-frame source
      (agent-shell-studio-test--with-second-frame target
        (with-selected-frame source
          (agent-shell-studio-state--apply-context workspace-context :view :magit)
          (agent-shell-studio-state-save "compact")
          (agent-shell-studio-state--apply-context workspace-context :view :editor)
          (let* ((views (agent-shell-studio-test--window-views))
                 (slot (agent-shell-studio-state--read "compact"))
                 (workspace (car (plist-get slot :workspaces))))
            (should (eq :magit (plist-get slot :compact-role)))
            (should (equal "Rows" (plist-get workspace :layout)))
            (should (equal '(:magit) (plist-get workspace :hidden)))
            (agent-shell-studio-compact-slot-tests--restore "compact" target)
            (with-selected-frame target
              (should (eq :magit (frame-parameter nil 'agent-shell-studio-compact-role)))
              (should (equal (window-list nil 'no-minibuf)
                             (list (get-buffer-window git-buffer target)))))
            (should (equal '(:magit) (agent-shell-studio-state-hidden-roles wmt-root)))
            (should (equal "Rows" (gethash wmt-root agent-shell-studio--layout-overrides)))
            (should (eq :editor (frame-parameter source 'agent-shell-studio-compact-role)))
            (should (equal views (agent-shell-studio-test--window-views)))))))))

(ert-deftest agent-shell-studio-compact-slot/restoring-normal-layout-leaves-compact-view ()
  (agent-shell-studio-compact-slot-tests--with-workspace
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (agent-shell-studio-state--apply-context workspace-context :view 'normal)
        (agent-shell-studio-state-save "normal"))
      (should-not (plist-member (agent-shell-studio-state--read "normal") :compact-role))
      (with-selected-frame frame
        (agent-shell-studio-state--apply-context workspace-context :view :editor))
      (agent-shell-studio-compact-slot-tests--restore "normal" frame)
      (with-selected-frame frame
        (should-not (frame-parameter frame 'agent-shell-studio-compact-role))
        (should (agent-shell-studio-state--layout-window-for-role :editor))
        (should (eq git-buffer
                    (window-buffer (agent-shell-studio-state--layout-window-for-role :magit))))))))

(ert-deftest agent-shell-studio-compact-slot/validates-role-before-side-effects ()
  (let ((state (wmt--workspace-state nil :magit))
        (agent-shell-studio-state-layout :editor)
        (agent-shell-studio-state--last-slot "before")
        enabled)
    (cl-letf (((symbol-function 'agent-shell-studio-state--read) (lambda (_) state))
              ((symbol-function 'agent-shell-studio--ensure-enabled) (lambda () (setq enabled t))))
      (dolist (role '(:agent-shell :editor :magit :terminal))
        (setf (plist-get state :compact-role) role)
        (should (eq state (agent-shell-studio-state-validate state))))
      (dolist (bad '(:unknown magit normal "editor" (:terminal)))
        (setf (plist-get state :compact-role) bad)
        (should-error (agent-shell-studio-state-restore "invalid"))
        (should-not enabled)
        (should-not agent-shell-studio-state--restore-job)
        (should (equal "before" agent-shell-studio-state--last-slot))
        (should (eq :editor agent-shell-studio-state-layout))))))

(ert-deftest agent-shell-studio-compact-slot/aborted-restores-preserve-other-frame ()
  (agent-shell-studio-compact-slot-tests--with-workspace
    (agent-shell-studio-test--with-second-frame other
      (with-selected-frame other
        (agent-shell-studio-state--apply-context workspace-context :view :magit)
        (agent-shell-studio-state-save "compact")
        (agent-shell-studio-state--apply-context workspace-context :view :editor))
      (dolist (reason '(cancel closed closed-during-selection no-layout))
        (agent-shell-studio-test--with-second-frame target
          (with-selected-frame other
            (let ((views (agent-shell-studio-test--window-views))
                  (agent-shell-studio-state-restore-applies-layout (not (eq reason 'no-layout)))
                  (agent-shell-studio-state-restore-selection-function
                   (if (eq reason 'closed-during-selection)
                       (lambda (_)
                         (delete-frame target t)
                         (select-frame other 'norecord)
                         (list :directory wmt-root :workspace-id "aborted-selection"))
                     agent-shell-studio-state-restore-selection-function)))
              (with-selected-frame target (agent-shell-studio-state-restore "compact"))
              (let ((job agent-shell-studio-state--restore-job))
                (should job)
                (pcase reason
                  ('cancel (agent-shell-studio-state-restore-cancel))
                  ('closed (delete-frame target t)))
                (agent-shell-studio-state--restore-step job)
                (should-not agent-shell-studio-state--restore-job)
                (when (frame-live-p target)
                  (should-not (frame-parameter target 'agent-shell-studio-compact-role)))
                (should (eq :editor (frame-parameter other 'agent-shell-studio-compact-role)))
                (should (equal wmt-root (plist-get (frame-parameter other 'agent-shell-studio-selection)
                                                  :workspace-id)))
                (should (equal views (agent-shell-studio-test--window-views)))))))))))

(provide 'agent-shell-studio-compact-slot-tests)
;;; agent-shell-studio-compact-slot-tests.el ends here
