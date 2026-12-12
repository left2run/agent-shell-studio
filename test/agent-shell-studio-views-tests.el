;;; agent-shell-studio-views-tests.el --- Sidebar view tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'agent-shell-studio-checkout-terminal-tests)
(require 'agent-shell-studio-compact-slot-tests)

(defvar agent-shell-studio--sidebar-view)

(defun agent-shell-studio-views-test--key (key)
  "Invoke KEY through the sidebar's current keymap."
  (let ((command (key-binding (kbd key))))
    (should (commandp command))
    (should-not (eq command 'digit-argument))
    (call-interactively command)))

(defun agent-shell-studio-views-test--rows (property)
  "Return distinct non-nil PROPERTY values in display order."
  (let (values)
    (save-excursion
      (goto-char (point-min))
      (while (< (point) (point-max))
        (when-let* ((value (get-text-property (point) property)))
          (cl-pushnew value values :test #'equal))
        (forward-line 1)))
    (nreverse values)))

(ert-deftest studio-views/switch-and-browse-without-opening-panes ()
  (let ((agent-shell-studio--sidebar-view 'workspaces))
    (wmft--with-menu
      (with-selected-window sidebar
        (let ((panes (mapcar #'window-buffer (window-list nil 'never)))
              (workspace agent-shell-studio-card--selected-id))
          (agent-shell-studio-views-test--key "M-2")
          (should (equal (agent-shell-studio-views-test--rows 'agent-shell-studio-shell) (list a b c)))
          (should (string-search "Main title" (buffer-string)))
          (should-not (agent-shell-studio-views-test--rows 'agent-shell-studio-magit))
          (agent-shell-studio-views-test--key "<down>")
          (should (eq b (get-text-property (point) 'agent-shell-studio-shell)))
          (agent-shell-studio-views-test--key "M-3")
          (should (equal (agent-shell-studio-views-test--rows 'agent-shell-studio-magit)
                         (list g h placeholder)))
          (should-not (agent-shell-studio-views-test--rows 'agent-shell-studio-shell))
          (agent-shell-studio-views-test--key "<down>")
          (agent-shell-studio-views-test--key "<down>")
          (should (eq placeholder (get-text-property (point) 'agent-shell-studio-magit)))
          (agent-shell-studio-views-test--key "M-4")
          (should (string-search "No open terminals" (buffer-string)))
          (agent-shell-studio-views-test--key "M-1")
          (should (eq agent-shell-studio--sidebar-view 'workspaces))
          (should (string-search "AGENTS" (buffer-string)))
          (should (equal workspace agent-shell-studio-card--selected-id))
          (should (equal panes (mapcar #'window-buffer (window-list nil 'never))))
          (should (eq sidebar (selected-window))))))))

(ert-deftest studio-views/flat-agent-actions-use-the-highlighted-row ()
  (let ((agent-shell-studio--sidebar-view 'workspaces))
    (wmft--with-menu
      (with-selected-window sidebar
        (agent-shell-studio-views-test--key "M-2")
        (agent-shell-studio-views-test--key "<down>")
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Reviewed")))
          (agent-shell-studio-views-test--key "N"))
        (should (equal "Reviewed" (agent-shell-studio-agent--get-label b)))
        (should (equal "Main title" (agent-shell-studio-agent--get-label a)))
        (agent-shell-studio-views-test--key "RET")
        (should (eq (window-buffer (selected-window)) b))))))

(ert-deftest studio-views/header-switches-from-editor-and-keeps-focus ()
  (let ((agent-shell-studio--sidebar-view 'workspaces))
    (wmft--with-menu
      (let ((before (selected-window)))
        (cl-loop for view in '(agents git terminals workspaces)
                 for number in '(2 3 4 1)
                 do (let* ((header (with-selected-window sidebar
                                     (should header-line-format)
                                     (agent-shell-studio--view-header)))
                           (hint (format "%s (M-%d)" (capitalize (symbol-name view)) number))
                           (pos (cl-loop for i below (length header)
                                         when (equal hint (get-text-property i 'help-echo header))
                                         return i))
                           (map (get-text-property pos 'local-map header)))
                      (call-interactively (lookup-key map [header-line mouse-1]))
                      (should (eq view agent-shell-studio--sidebar-view))
                      (should (eq before (selected-window)))
                      (should (eq (window-buffer before) editor))))))))

(ert-deftest studio-views/shared-agent-has-one-tab-under-active-membership ()
  (let ((agent-shell-studio--sidebar-view 'workspaces))
    (wmft--with-menu
      (let* ((other (concat root "other/"))
             (agent-shell-studio-shell-workspaces-functions
              (list (lambda (buf) (when (eq buf b) (list main other))))))
        (make-directory other)
        (with-selected-window sidebar
          (setq agent-shell-studio-card--selected-id other)
          (agent-shell-studio-views-test--key "M-2")
          (let* ((lines (plist-get (agent-shell-studio-card--cards-data) :lines))
                 (matching (seq-filter (lambda (line) (eq b (get-text-property 0 'agent-shell-studio-shell line)))
                                       lines)))
            (should (= (length matching) 3))
            (should (string-search "other" (car matching)))
            (should (equal (plist-get (agent-shell-studio-menu--target sidebar (point)) :workspace-id)
                           other))))))))

(ert-deftest studio-views/compact-opens-only-the-visited-worktree ()
  (let ((agent-shell-studio--sidebar-view 'workspaces))
    (wmft--with-worktrees
      (agent-shell-studio-test--with-second-frame frame
        (with-selected-frame frame
          (agent-shell-studio)
          (agent-shell-studio-state--apply-context (agent-shell-studio--selection-context id a) :view :agent-shell)
          (select-window (get-buffer-window manager frame))
          (let (opened)
            (cl-letf (((symbol-function 'magit-status-setup-buffer)
                       (lambda (directory)
                         (should (equal (expand-file-name second) directory))
                         (setq opened (wmt--make-shell-buffer " *studio-views-git*" wt2))
                         (push opened buffers)
                         (with-current-buffer opened (setq major-mode 'magit-status-mode))
                         opened)))
              (agent-shell-studio-views-test--key "M-3")
              (agent-shell-studio-views-test--key "C-n")
              (agent-shell-studio-views-test--key "C-n")
              (should-not opened)
              (should (eq (window-buffer (agent-shell-studio-state--layout-window-for-role :agent-shell)) a))
              (agent-shell-studio-views-test--key "RET")
              (should (eq opened (window-buffer (selected-window))))
              (should (eq :magit (frame-parameter frame 'agent-shell-studio-compact-role)))
              (with-current-buffer manager
                (should (eq opened (get-text-property (point) 'agent-shell-studio-magit)))))))))))

(ert-deftest studio-views/terminal-without-a-workspace ()
  (let ((agent-shell-studio--sidebar-view 'terminals))
    (wmtt--with-terminals
      (cl-letf (((symbol-function 'agent-shell-studio--entries) (lambda () nil)))
        (agent-shell-studio-mode)
        (with-selected-window (display-buffer-in-side-window manager '((side . left)))
          (agent-shell-studio-refresh)
          (should-not agent-shell-studio-card--entries)
          (should (memq terminal (agent-shell-studio-views-test--rows 'agent-shell-studio-terminal)))
          (let ((target (get-text-property (point) 'agent-shell-studio-terminal)))
            (agent-shell-studio-views-test--key "RET")
            (should (eq target (window-buffer (selected-window))))))))))

(ert-deftest studio-views/two-terminals-in-one-checkout-remain-distinct ()
  (let ((agent-shell-studio--sidebar-view 'workspaces))
    (wmtt--with-terminals
      (let ((extra (generate-new-buffer " *studio-build*")))
        (push extra buffers)
        (with-current-buffer extra
          (setq major-mode 'ghostel-mode)
          (agent-shell-studio-attach-terminal extra wt))
        (agent-shell-studio-mode)
        (let ((sidebar (display-buffer-in-side-window manager '((side . left)))))
          (with-selected-window sidebar
            (agent-shell-studio-views-test--key "M-4")
            (let ((rows (agent-shell-studio-views-test--rows 'agent-shell-studio-terminal)))
              (dolist (buffer (list terminal linked-terminal extra)) (should (memq buffer rows))))
            (let* ((pos (text-property-any (point-min) (point-max) 'agent-shell-studio-terminal extra))
                   (target (agent-shell-studio-menu--resolve (agent-shell-studio-menu--target sidebar pos))))
              (should (eq (plist-get target :kind) 'terminal))
              (should (eq (plist-get target :buffer) extra))
              (should (equal (plist-get target :directory) wt))
              (funcall (key-binding [mouse-1]) (list 'mouse-1 (list sidebar pos '(5 . 5) 1)))
              (should (eq (window-buffer (selected-window)) extra)))))))))

(ert-deftest studio-views/slot-restores-sidebar-view-independently-of-panes ()
  (let ((agent-shell-studio--sidebar-view 'workspaces))
    (agent-shell-studio-compact-slot-tests--with-workspace
      (agent-shell-studio-state-save "original")
      (agent-shell-studio-set-sidebar-view 'terminals)
      (agent-shell-studio-state-save "terms")
      (should (eq (plist-get (agent-shell-studio-state--read "terms") :sidebar-view) 'terminals))
      (agent-shell-studio-set-sidebar-view 'agents)
      (agent-shell-studio-compact-slot-tests--restore "terms" (selected-frame))
      (should (eq agent-shell-studio--sidebar-view 'terminals))
      (agent-shell-studio-compact-slot-tests--restore "original" (selected-frame))
      (should (eq agent-shell-studio--sidebar-view 'workspaces))
      (let ((invalid (plist-put (agent-shell-studio-state--read "original") :sidebar-view 'unknown)))
        (should-error (agent-shell-studio-state-validate invalid))))))

(provide 'agent-shell-studio-views-tests)
;;; agent-shell-studio-views-tests.el ends here
