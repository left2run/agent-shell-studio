;;; agent-shell-studio-send-pane-tests.el --- Region send display routing -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'agent-shell-studio-frame-layout-tests)
(require 'agent-shell-studio-process-tests)

(defun agent-shell-studio-send-pane-tests--editor (directory)
  (let ((file (expand-file-name "source.txt" directory)))
    (with-temp-file file (insert "transcript control\nfirst frame\nsecond frame\nchosen shell\n"))
    (find-file-noselect file)))

(defun agent-shell-studio-send-pane-tests--compact (shell editor)
  (let ((dir (buffer-local-value 'default-directory shell)))
    (agent-shell-studio-state-apply-layout
     dir shell '(top-bottom :agent-shell :editor) dir
     (list (cons :agent-shell shell) (cons :editor editor))))
  (agent-shell-studio-state--layout-window-for-role :agent-shell))

(defun agent-shell-studio-send-pane-tests--viewport (pane)
  (with-selected-window pane
    (goto-char (point-max))
    (call-interactively #'agent-shell-other-buffer)
    (should (derived-mode-p 'agent-shell-viewport-edit-mode))
    (current-buffer)))

(defun agent-shell-studio-send-pane-tests--send (text)
  (select-window (agent-shell-studio-state--layout-window-for-role :editor))
  (goto-char (point-min))
  (search-forward text)
  (let ((transient-mark-mode t))
    (set-mark (- (point) (length text)))
    (activate-mark)
    (call-interactively #'agent-shell-studio-state-send-region-to-layout-agent-shell)))

(defun agent-shell-studio-send-pane-tests--contains (buffer text)
  (with-current-buffer buffer
    (save-excursion (goto-char (point-min)) (search-forward text nil t))))

(ert-deftest agent-shell-studio-send-pane/dedicated-viewport-can-show-transcript ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((agent-shell-studio-state-side-panels nil)
           (editor (agent-shell-studio-send-pane-tests--editor wmt-root))
           (shell (agent-shell-studio-process-tests--start wmt-root config))
           (pane (agent-shell-studio-send-pane-tests--compact shell editor))
           (edit (get-buffer-window editor)))
      (agent-shell-studio-send-pane-tests--viewport pane)
      (set-window-dedicated-p pane t)
      (unwind-protect
          (progn
            (agent-shell-studio-send-pane-tests--send "first frame")
            (should (agent-shell-studio-send-pane-tests--contains shell "first frame"))
            (should (eq (window-buffer edit) editor))
            (should (eq (window-buffer pane) shell))
            (should (eq (window-dedicated-p pane) t)))
        (when (window-live-p pane) (set-window-dedicated-p pane nil))))))

(ert-deftest agent-shell-studio-send-pane/file-and-dwim-preserve-editor ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((agent-shell-studio-state-side-panels nil)
           (editor (agent-shell-studio-send-pane-tests--editor wmt-root))
           (shell (agent-shell-studio-process-tests--start wmt-root config))
           (pane (agent-shell-studio-send-pane-tests--compact shell editor))
           (edit (get-buffer-window editor)))
      (dolist (cmd '(agent-shell-studio-state-send-file-to-layout-agent-shell
                     agent-shell-studio-state-send-dwim-to-layout-agent-shell))
        (agent-shell-studio-send-pane-tests--viewport pane)
        (with-selected-window edit
          (goto-char (point-min))
          (push-mark (line-end-position) t t)
          (let ((transient-mark-mode t)) (call-interactively cmd)))
        (should (eq (window-buffer edit) editor))
        (should (eq (window-buffer pane) shell))))))

(ert-deftest agent-shell-studio-send-pane/unique-owner-on-each-frame ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((agent-shell-studio-state-side-panels nil)
           (editor (agent-shell-studio-send-pane-tests--editor wmt-root))
           (one (agent-shell-studio-process-tests--start wmt-root config))
           (two (agent-shell-studio-process-tests--start wmt-root config))
           (first-pane (agent-shell-studio-send-pane-tests--compact one editor))
           (first-editor (get-buffer-window editor))
           (completing-read-function
            (lambda (&rest _) (ert-fail "Prompted with a sole agent on the sending frame"))))
      (agent-shell-studio-send-pane-tests--send "transcript control")
      (should (eq (window-buffer first-editor) editor))
      (should (eq (selected-window) first-pane))
      (should (agent-shell-studio-send-pane-tests--contains one "transcript control"))
      (agent-shell-studio-send-pane-tests--viewport first-pane)
      (agent-shell-studio-test--with-second-frame second
        (let ((second-pane (with-selected-frame second
                             (agent-shell-studio-send-pane-tests--compact two editor)))
              (second-editor (get-buffer-window editor second)))
          (agent-shell-studio-send-pane-tests--send "first frame")
          (should (agent-shell-studio-send-pane-tests--contains one "first frame"))
          (should-not (agent-shell-studio-send-pane-tests--contains two "first frame"))
          (with-selected-frame second
            (let ((agent-shell-prefer-viewport-interaction t))
              (agent-shell-studio-send-pane-tests--send "second frame"))
            (let ((compose (agent-shell-studio-compat--viewport two)))
              (should (agent-shell-studio-send-pane-tests--contains compose "second frame"))
              (should-not (agent-shell-studio-send-pane-tests--contains one "second frame"))
              (should (eq (window-buffer second-editor) editor))
              (should (eq (window-buffer second-pane) compose))))
          (should (eq (window-buffer first-editor) editor))
          (should (eq (window-buffer first-pane) one)))))))

(ert-deftest agent-shell-studio-send-pane/chooser-displays-in-the-chosen-role ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((agent-shell-studio-state-side-panels nil)
           (editor (agent-shell-studio-send-pane-tests--editor wmt-root))
           (one (agent-shell-studio-process-tests--start wmt-root config))
           (two (agent-shell-studio-process-tests--start wmt-root config))
           (first (agent-shell-studio-send-pane-tests--compact one editor))
           (edit (get-buffer-window editor))
           (first-view (agent-shell-studio-send-pane-tests--viewport first))
           (other (split-window first nil 'right))
           (spare (split-window edit nil 'right))
           (choices 0))
      (with-current-buffer two (rename-buffer "studio-choice-two"))
      (set-window-buffer other two)
      (set-window-parameter other 'agent-shell-studio-layout-role :agent-shell)
      (agent-shell-studio-send-pane-tests--viewport other)
      ;; An untagged transcript is not the chosen agent pane.
      (set-window-buffer spare two)
      (let ((completing-read-function
             (lambda (_prompt table &rest _)
               (cl-incf choices)
               (seq-find (lambda (s) (string-match-p "studio-choice-two" s))
                         (all-completions "" table)))))
        (agent-shell-studio-send-pane-tests--send "chosen shell"))
      (should (= choices 1))
      (should (agent-shell-studio-send-pane-tests--contains two "chosen shell"))
      (should-not (agent-shell-studio-send-pane-tests--contains one "chosen shell"))
      (should (eq (window-buffer edit) editor))
      (should (eq (window-buffer first) first-view))
      (should (eq (window-buffer other) two))
      (should (eq (selected-window) other)))))

(ert-deftest agent-shell-studio-send-pane/toggle-hides-visible-viewport-immediately ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((agent-shell-studio-state-side-panels nil)
           (editor (agent-shell-studio-send-pane-tests--editor wmt-root))
           (shell (agent-shell-studio-process-tests--start wmt-root config))
           (pane (agent-shell-studio-send-pane-tests--compact shell editor))
           (viewport (agent-shell-studio-send-pane-tests--viewport pane)))
      (select-window (get-buffer-window editor))
      (call-interactively #'agent-shell-studio-toggle-agent-shell)
      (should (eq (selected-window) pane))
      (should (eq (window-buffer pane) viewport))
      (call-interactively #'agent-shell-studio-toggle-agent-shell)
      (should-not (get-buffer-window viewport))
      (should-not (agent-shell-studio-state--layout-window-for-role :agent-shell))
      (should (buffer-live-p shell)))))

(ert-deftest agent-shell-studio-send-pane/compact-keeps-focused-compose-and-its-owner ()
  (agent-shell-studio-process-tests--with-worker
    (agent-shell-studio-test--with-second-frame frame
      (with-selected-frame frame
        (let* ((agent-shell-studio-state-side-panels nil)
               (editor (agent-shell-studio-send-pane-tests--editor wmt-root))
               (shell (agent-shell-studio-process-tests--start wmt-root config))
               (pane (agent-shell-studio-send-pane-tests--compact shell editor))
               (compose (agent-shell-studio-send-pane-tests--viewport pane)))
          (select-window pane)
          (goto-char (point-max))
          (insert "unfinished draft")
          (agent-shell-studio-toggle-compact)
          (should (eq compose (window-buffer (selected-window))))
          (should (eq shell (plist-get (frame-parameter frame 'agent-shell-studio-selection)
                                       :agent-buffer)))
          (agent-shell-studio-toggle-agent-shell)
          (should (eq compose (window-buffer (selected-window))))
          (should (agent-shell-studio-send-pane-tests--contains compose "unfinished draft")))))))

(provide 'agent-shell-studio-send-pane-tests)
;;; agent-shell-studio-send-pane-tests.el ends here
