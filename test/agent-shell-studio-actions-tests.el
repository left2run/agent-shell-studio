;;; agent-shell-studio-actions-tests.el --- Layout action tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Exercise the package commands directly.  Scratch buffers stand in for
;; sessions; no agent, clipboard, external command or session store is used.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'agent-shell)
(require 'agent-shell-studio-layout)
(require 'agent-shell-studio-test-helper)

(defconst agent-shell-studio-actions-tests--sends
  '((agent-shell-studio-state-send-file-to-layout-agent-shell
     agent-shell-send-file source)
    (agent-shell-studio-state-send-other-file-to-layout-agent-shell
     agent-shell-send-other-file source)
    (agent-shell-studio-state-send-region-to-layout-agent-shell
     agent-shell-send-region-to source)
    (agent-shell-studio-state-send-screenshot-to-layout-agent-shell
     agent-shell-send-screenshot target)
    (agent-shell-studio-state-send-clipboard-image-to-layout-agent-shell
     agent-shell-send-clipboard-image target)
    (agent-shell-studio-state-send-dwim-to-layout-agent-shell
     agent-shell-send-dwim source)
    (agent-shell-studio-state-send-shell-output-to-layout-agent-shell
     agent-shell-insert-shell-command-output target))
  "Studio commands, upstream actions, and where they must run.")

(ert-deftest agent-shell-studio-actions-tests-seven-sends ()
  "Send from a foreign editor, choosing once only for an ambiguous layout."
  (with-temp-buffer
    (let ((target (current-buffer)))
      (setq-local major-mode 'agent-shell-mode)
      (with-temp-buffer
        (let ((source (current-buffer))
              (current-prefix-arg nil)
              (window-persistent-parameters
               (cons '(agent-shell-studio-layout-role . t)
                     window-persistent-parameters)))
          (save-window-excursion
            (delete-other-windows)
            (let* ((editor (selected-window))
                   (shell (split-window editor nil 'right)))
              (set-window-buffer editor source)
              (set-window-buffer shell target)
              (set-window-parameter editor 'agent-shell-studio-layout-role :editor)
              (set-window-parameter shell 'agent-shell-studio-layout-role
                                    :agent-shell)
              (dolist (ambiguous '(nil t))
                ;; A second distinct role buffer must ask, not pick the first.
                (when ambiguous
                  (setq-local major-mode 'agent-shell-mode)
                  (set-window-parameter editor 'agent-shell-studio-layout-role
                                        :agent-shell))
                (pcase-dolist (`(,command ,upstream ,context)
                               agent-shell-studio-actions-tests--sends)
                  (ert-info ((format "%S, ambiguous: %S" command ambiguous))
                    (let ((choices 0) enabled observed)
                      (cl-letf (((symbol-function 'agent-shell-studio--ensure-enabled)
                                 (lambda () (setq enabled t)))
                                ((symbol-function 'agent-shell--read-shell-buffer)
                                 (lambda (&rest _) (cl-incf choices) target))
                                ((symbol-function 'agent-shell--project-files) (lambda () '("chosen.el")))
                                ((symbol-function 'completing-read) (lambda (&rest _) "chosen.el"))
                                ((symbol-function 'agent-shell-insert)
                                 (lambda (&rest args)
                                   (let ((destination (plist-get args :shell-buffer)))
                                     (setq observed (list enabled (current-buffer)
                                                          destination destination)))))
                                ((symbol-function upstream)
                                 (lambda ()
                                   (interactive)
                                   (setq observed
                                         (list enabled (current-buffer)
                                               (agent-shell--read-shell-buffer)
                                               (agent-shell-shell-buffer
                                                :no-create t))))))
                        (call-interactively command))
                      (should (equal observed
                                     (list t (if (eq context 'source) source target)
                                           target target)))
                      (should (= choices (if ambiguous 1 0)))
                      (should (eq (current-buffer) source)))))))))))))

(ert-deftest agent-shell-studio-actions-tests-missing-capabilities ()
  "Report an absent API before enabling Studio or touching a shell."
  (pcase-dolist
      (`(,command ,missing)
       '((agent-shell-studio-state-save-layout-agent-traffic
          agent-shell-save-traffic)
         (agent-shell-studio-state-toggle-codex-planning
          agent-shell-config-option)
         (agent-shell-studio-state-toggle-codex-planning
          agent-shell-set-config-option-value)))
    (ert-info ((symbol-name missing))
      (cl-letf (((symbol-function 'agent-shell-config-option)
                 (lambda (&rest _) (ert-fail "Queried an unsupported shell")))
                ((symbol-function 'agent-shell-set-config-option-value)
                 (lambda (&rest _) (ert-fail "Mutated an unsupported shell")))
                ((symbol-function 'agent-shell-studio--ensure-enabled)
                 (lambda () (ert-fail "Enabled Studio for an unsupported action")))
                ((symbol-function 'agent-shell-studio-state--agent-shell-command-buffer)
                 (lambda () (ert-fail "Resolved a target for an unsupported action"))))
        (cl-letf (((symbol-function missing) nil))
          (let ((err (should-error (call-interactively command) :type 'user-error)))
            (should (string-match-p (symbol-name missing)
                                    (error-message-string err)))))))))

(ert-deftest agent-shell-studio-actions-tests-reject-unadvertised-mode ()
  "An unadvertised planning value cannot enable Studio or change options."
  (with-temp-buffer
    (let ((target (current-buffer)))
      (cl-letf (((symbol-function 'agent-shell-studio-state--agent-shell-command-buffer)
                 (lambda () target))
                ((symbol-function 'agent-shell-config-option)
                 (lambda (&rest args)
                   (should (equal args (list :shell-buffer target
                                             :id "collaboration_mode")))
                   '((:current-value . "default")
                     (:options . (((:value . "default")))))))
                ((symbol-function 'agent-shell-set-config-option-value)
                 (lambda (&rest _) (ert-fail "Changed an unadvertised option")))
                ((symbol-function 'agent-shell-studio--ensure-enabled)
                 (lambda () (ert-fail "Enabled Studio for an unavailable mode"))))
        (should-error (agent-shell-studio-state-toggle-codex-planning)
                      :type 'user-error)))))

(ert-deftest agent-shell-studio-actions-tests-remote-command-host ()
  "Never run a remote shell's command on the editor's local host."
  (with-temp-buffer
    (let ((target (current-buffer))
          (remote "/ssh:studio.invalid:/work/"))
      (setq-local major-mode 'agent-shell-mode default-directory remote)
      (with-temp-buffer
        (let ((current-prefix-arg nil)
              (supported (version<= "0.98.2" agent-shell--version))
              enabled prompted launch output)
          (unwind-protect
              (cl-letf (((symbol-function 'agent-shell-studio-state--layout-agent-shell-buffer)
                         #'ignore)
                        ((symbol-function 'agent-shell--read-shell-buffer)
                         (lambda (&rest _) target))
                        ((symbol-function 'agent-shell-studio--ensure-enabled)
                         (lambda () (setq enabled t)))
                        ((symbol-function 'read-string)
                         (lambda (&rest _)
                           (setq prompted t)
                           "studio-test-command"))
                        ((symbol-function 'agent-shell--build-command-for-execution)
                         #'identity)
                        ((symbol-function 'make-process)
                         (lambda (&rest args)
                           (setq output (plist-get args :buffer)
                                 launch (list default-directory
                                              (plist-get args :file-handler)))
                           (throw 'launched t))))
                (if supported
                    (progn
                      (should (catch 'launched
                                (agent-shell-studio-state-send-shell-output-to-layout-agent-shell)
                                nil))
                      (should (equal launch (list remote t)))
                      (should enabled)
                      (should prompted))
                  (let ((err (catch 'launched
                               (should-error
                                (agent-shell-studio-state-send-shell-output-to-layout-agent-shell)
                                :type 'user-error))))
                    (should-not launch)
                    (should-not prompted)
                    (should-not enabled)
                    (should (string-match-p "[Rr]emote" (error-message-string err))))))
            (when (buffer-live-p output) (kill-buffer output))))))))

(ert-deftest agent-shell-studio-actions-tests-remote-editor-local-command ()
  "A remote editor must not prevent command output for a local agent."
  (with-temp-buffer
    (let ((target (current-buffer)) (local temporary-file-directory))
      (setq-local major-mode 'agent-shell-mode default-directory local)
      (with-temp-buffer
        (setq-local default-directory "/ssh:editor.invalid:/work/")
        (let (invoked)
          (cl-letf (((symbol-function 'agent-shell-studio-state--layout-agent-shell-buffer)
                     (lambda () target))
                    ((symbol-function 'agent-shell-studio--ensure-enabled) #'ignore)
                    ((symbol-function 'agent-shell-insert-shell-command-output)
                     (lambda ()
                       (interactive)
                       (setq invoked (list (current-buffer) default-directory)))))
            (agent-shell-studio-state-send-shell-output-to-layout-agent-shell))
          (should (equal invoked (list target local))))))))

(ert-deftest agent-shell-studio-actions-explicit-file-uses-project-not-agent-cwd ()
  "Explicit file choice wins over a marked region, even from a project subdir."
  (wmt--with-send-layout
    (let* ((root (file-name-as-directory source-dir))
           (subdir (expand-file-name "src/" root))
           (chosen (expand-file-name "selected.el" subdir))
           (agent-shell-cwd-function (lambda () default-directory)))
      (make-directory subdir)
      (let ((default-directory root))
        (should (zerop (call-process "git" nil nil nil "init" "--quiet"))))
      (write-region "" nil chosen nil 'silent)
      (setq default-directory subdir buffer-file-name (expand-file-name "origin.el" subdir))
      (insert "not the requested file")
      (setq-local transient-mark-mode t)
      (set-mark (point-min))
      (setq mark-active t)
      (dolist (entry '((agent-shell-studio-state-send-other-file-to-layout-agent-shell nil)
                       (agent-shell-studio-state-send-file-to-layout-agent-shell (4))))
        (let ((current-prefix-arg (cadr entry)) picked inserted)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _)
                       (setq picked t)
                       "src/selected.el"))
                    ((symbol-function 'agent-shell-insert)
                     (lambda (&rest args) (setq inserted (plist-get args :text)))))
            (call-interactively (car entry)))
          (should picked)
          (should (equal (substring-no-properties inserted) (concat "@" chosen)))
          (should mark-active))))))

(ert-deftest agent-shell-studio-actions-explicit-picker-does-not-rebind-the-shell-resolver ()
  (wmt--with-send-layout
    (let ((resolver (symbol-function 'agent-shell--shell-buffer))
          (chooser (symbol-function 'agent-shell--read-shell-buffer))
          (formatter (symbol-function 'agent-shell--get-files-context))
          inserted)
      (cl-letf (((symbol-function 'agent-shell--project-files) (lambda () '("picked.el")))
                ((symbol-function 'completing-read)
                 (lambda (&rest _)
                   ;; Other commands may run while this minibuffer is open.
                   (should (eq resolver (symbol-function 'agent-shell--shell-buffer)))
                   (should (eq chooser (symbol-function 'agent-shell--read-shell-buffer)))
                   (should (eq formatter (symbol-function 'agent-shell--get-files-context)))
                   "picked.el"))
                ((symbol-function 'agent-shell-insert)
                 (lambda (&rest args) (setq inserted (plist-get args :shell-buffer)))))
        (agent-shell-studio-state-send-other-file-to-layout-agent-shell)
        (should (eq inserted target))))))

(ert-deftest agent-shell-studio-actions-card-scroll-and-page-bounds ()
  (save-window-excursion
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (agent-shell-studio-card-mode)
      (let* ((page (max 1 (- (window-body-height) 2)))
             (agent-shell-studio-card-scroll-step 3)
             (last-input-event nil)
             (agent-shell-studio-card--spec
              (make-agent-shell-studio-card-spec
               :side 'left :card-rows-fn
               (lambda (id _fields _width) (list (list :left id :right "")))))
             (agent-shell-studio-card--entries
              (cl-loop for i below (* 3 (window-body-height))
                       collect (cons (format "card-%d" i) []))))
        (agent-shell-studio-card-scroll-up)
        (should (= 3 agent-shell-studio-card--viewport-offset))
        (agent-shell-studio-card-scroll-down 2)
        (should (= 1 agent-shell-studio-card--viewport-offset))
        (agent-shell-studio-card-page-down)
        (should (= (1+ page) agent-shell-studio-card--viewport-offset))
        (agent-shell-studio-card-page-up)
        (should (= 1 agent-shell-studio-card--viewport-offset))
        (agent-shell-studio-card-scroll-down 10000)
        (should (zerop agent-shell-studio-card--viewport-offset))
        (agent-shell-studio-card-scroll-up 10000)
        (let ((bottom agent-shell-studio-card--viewport-offset))
          (should (> bottom page))
          (agent-shell-studio-card-page-down)
          (should (= bottom agent-shell-studio-card--viewport-offset)))))))

(ert-deftest agent-shell-studio-actions-wheel-reaches-last-visible-card ()
  "Wheel over an unfocused sidebar with rows of different pixel heights."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (let* ((pane (display-buffer-in-side-window (current-buffer) '((side . left))))
             (last-input-event (list 'wheel-down (list pane 1 '(1 . 1) 0)))
             (count (+ 10 (window-body-height pane)))
             (last-label (format "Tab %d" count)))
        (agent-shell-studio-card-mode)
        (setq-local agent-shell-studio-card--spec
                    (make-agent-shell-studio-card-spec
                     :side 'left :card-rows-fn
                     (lambda (id _fields _width)
                       (list (list :left (propertize id 'face '(:height 1.6)) :right ""))))
                    agent-shell-studio-card--entries
                    (cl-loop for i from 1 to count collect (cons (format "Tab %d" i) [])))
        (let ((wheel (lookup-key agent-shell-studio-card-mode-map [wheel-down])))
          (with-current-buffer (window-buffer (selected-window))
            (dotimes (_ (* 2 count)) (call-interactively wheel)))
          (redisplay t)
          (goto-char (point-min))
          (should (pos-visible-in-window-p (search-forward last-label) pane))
          (forward-line 1)
          (should (pos-visible-in-window-p (point) pane)) ; Bottom border.
          (let ((last-page (buffer-string)))
            (call-interactively wheel)
            (should (equal last-page (buffer-string)))))))))

(ert-deftest agent-shell-studio-actions-layout-cycles-on-the-active-shell ()
  (wmt--with-pane-layout
    (let* ((agent-shell-studio-state-layout-presets '(("Edit" . :editor) ("Chat" . :agent-shell)))
           (agent-shell-studio-state--layout-preset-index 0)
           (agent-shell-studio-state-selection-function (lambda () wmt-context)))
      (cl-letf (((symbol-function 'agent-shell-studio--ensure-enabled) #'ignore))
        (dolist (fn '(agent-shell-studio-state-layout-prev agent-shell-studio-state-layout-next
                      agent-shell-studio-state-layout-next))
          (call-interactively fn)
          (let* ((role agent-shell-studio-state-layout)
                 (window (agent-shell-studio-state--layout-window-for-role role)))
            (should (window-live-p window))
            (should (eq (window-buffer window) (alist-get role wmt-role-buffers)))))
        (should (eq agent-shell-studio-state-layout :agent-shell))))))

(provide 'agent-shell-studio-actions-tests)
;;; agent-shell-studio-actions-tests.el ends here
