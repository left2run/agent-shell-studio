;;; agent-shell-studio-restore-selection-tests.el --- Partial slot selection -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'agent-shell-studio-process-tests)
(require 'agent-shell-studio-repository-tests)
(require 'agent-shell-studio-frame-layout-tests)

(defun agent-shell-studio-restore-selection-tests--visit-child (id buffer)
  "Choose BUFFER's actual child row under ID in the public jump picker."
  (let ((agent-shell-studio-jump-use-helm nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _)
                 (or (car (rassoc (cons id buffer) (agent-shell-studio--jump-candidates)))
                     (ert-fail "Retained child missing from picker")))))
      (agent-shell-studio-jump))))

(defmacro agent-shell-studio-restore-selection-tests--git-only (marker)
  "Restore Git and an unavailable favourite, using worker fault MARKER."
  `(agent-shell-studio-process-tests--with-worker
    (let* ((marker ,marker)
           (other (expand-file-name "sibling/" wmt-root))
           (agent-shell-studio-state-restore-applies-layout t)
           (agent-shell-studio-state-restore-session-timeout 1.5)
           (records (list (wmt--workspace-record
                           wmt-root wmt-root :agent-shells
                           (list (list :config-id 'studio-local-test :session-id "favorite")))
                          (wmt--workspace-record
                           other other :magit-directories nil :agent-shells
                           (list (list :config-id 'studio-local-test :session-id "healthy"))))))
      (agent-shell-studio-repository-tests--init other)
      (write-region "" nil (expand-file-name marker wmt-root) nil 'silent)
      (agent-shell-studio-state--write
       "mixed" (wmt--workspace-state records '(left-right :agent-shell :magit)))
      (agent-shell-studio-state-restore "mixed")
      (let ((job agent-shell-studio-state--restore-job)
            (fresh (and (equal marker "reject-resume") (not (fboundp 'agent-shell--fail-shell)))))
        (agent-shell-studio-process-tests--wait (lambda () (not agent-shell-studio-state--restore-job)))
        (should (= (length (plist-get job :failures)) (if fresh 0 1)))
        (should (= (length (plist-get job :fresh-starts)) (if fresh 1 0))))
      (let ((git (gethash wmt-root agent-shell-studio--last-magit))
            (healthy (gethash other agent-shell-studio--last-shell))
            (unavailable (seq-find (lambda (buf) (file-equal-p wmt-root (buffer-local-value 'default-directory buf)))
                                   (agent-shell-buffers))))
        (should (buffer-live-p unavailable))
        (should (equal "healthy" (agent-shell-session-id :shell-buffer healthy)))
        (should (eq git (window-buffer (agent-shell-studio-state--layout-window-for-role :magit))))
        (should-not (agent-shell-studio-state--layout-window-for-role :agent-shell))
        (agent-shell-studio-refresh)
        (let ((selection (agent-shell-studio-current-selection)))
          (should (equal (plist-get selection :workspace-id) wmt-root))
          (should (eq git (alist-get :magit (plist-get selection :role-buffers))))
          (should-not (plist-get selection :agent-buffer))
          (should-not (alist-get :agent-shell (plist-get selection :role-buffers))))
        (should-not (gethash wmt-root agent-shell-studio--last-shell))
        (with-selected-window (get-buffer-window (agent-shell-studio--buffer))
          (should-not agent-shell-studio--selected-shell)
          (call-interactively (key-binding (kbd "^")))
          (call-interactively (key-binding (kbd "RET")))
          (should-not (plist-get (agent-shell-studio-current-selection) :agent-buffer))
          (should-not (agent-shell-studio-state--layout-window-for-role :agent-shell))
          (should (eq git (window-buffer (agent-shell-studio-state--layout-window-for-role :magit))))
          ;; Moving from the Git child to the transcript is an explicit choice.
          (agent-shell-studio-prev)
          (should (eq unavailable (plist-get (agent-shell-studio-current-selection) :agent-buffer)))
          (agent-shell-studio--select other nil)
          (should (eq healthy (window-buffer (agent-shell-studio-state--layout-window-for-role :agent-shell)))))))))

(ert-deftest agent-shell-studio-restore-selection/git-with-skipped-favorite ()
  (agent-shell-studio-restore-selection-tests--git-only "fail-initialize"))

(ert-deftest agent-shell-studio-restore-selection/git-with-fresh-instead-of-favorite ()
  (agent-shell-studio-restore-selection-tests--git-only "reject-resume"))

(defmacro agent-shell-studio-restore-selection-tests--all-skipped (apply-layout &optional already-displayed)
  "Fail the only restore step with APPLY-LAYOUT, optionally with an ALREADY-DISPLAYED agent."
  `(agent-shell-studio-process-tests--with-worker
    (let* ((agent-shell-studio-state-restore-applies-layout ,apply-layout)
           (agent-shell-studio-state-restore-session-timeout 1.5)
           (agent-shell-studio-state-restore-step-delay 0.15)
           (agent-shell-studio-buffer-name " *studio-all-skipped*")
           (agent-shell-studio-state-layout :agent-shell)
           (record (wmt--workspace-record wmt-root wmt-root :magit-directories nil
                                          :agent-shells '((:config-id studio-local-test :session-id "lost"))))
           (prior (and ,already-displayed (agent-shell-studio-process-tests--start wmt-root config))))
      (agent-shell-studio-select)
      (if prior
          (progn (agent-shell-studio-activate)
                 (should (get-buffer-window prior)))
        (should-not (agent-shell-studio-current-selection)))
      (write-region "" nil (expand-file-name "fail-initialize" wmt-root) nil 'silent)
      (agent-shell-studio-state--write "skipped" (wmt--workspace-state (list record) :agent-shell))
      (let* ((pane (agent-shell-studio-state--layout-window-for-role :agent-shell))
             (shown (and pane (window-buffer pane)))
             (job (progn (agent-shell-studio-state-restore "skipped") agent-shell-studio-state--restore-job))
             failed)
        (agent-shell-studio-process-tests--wait
         (lambda () (setq failed (seq-find (lambda (buf) (and (not (eq buf prior))
                                                              (file-equal-p wmt-root (buffer-local-value 'default-directory buf))))
                                           (agent-shell-buffers)))))
        ;; A visible sidebar can refresh between startup and the final result.
        (agent-shell-studio-refresh)
        (agent-shell-studio-process-tests--wait (lambda () (not agent-shell-studio-state--restore-job)))
        (should (= 1 (length (plist-get job :failures))))
        (when agent-shell-studio-state-restore-applies-layout
          (should (eq prior (plist-get (agent-shell-studio-current-selection) :agent-buffer))))
        (agent-shell-studio-refresh)
        (let ((selection (agent-shell-studio-current-selection)))
          (should (eq prior (plist-get selection :agent-buffer)))
          (should (eq prior (alist-get :agent-shell (plist-get selection :role-buffers)))))
        (should-not (get-buffer-window failed))
        (should (eq pane (agent-shell-studio-state--layout-window-for-role :agent-shell)))
        (when pane (should (eq shown (window-buffer pane))))
        (unless prior
          (agent-shell-studio-restore-selection-tests--visit-child wmt-root failed)
          (should (eq failed (window-buffer (selected-window))))
          (should (eq failed (plist-get (agent-shell-studio-current-selection) :agent-buffer))))))))

(ert-deftest agent-shell-studio-restore-selection/all-skipped-keeps-agent-absent ()
  (agent-shell-studio-restore-selection-tests--all-skipped t))

(ert-deftest agent-shell-studio-restore-selection/all-skipped-without-layout-survives-refresh ()
  (agent-shell-studio-restore-selection-tests--all-skipped nil))

(ert-deftest agent-shell-studio-restore-selection/all-skipped-preserves-displayed-agent ()
  (dolist (apply-layout '(nil t))
    (agent-shell-studio-restore-selection-tests--all-skipped apply-layout t)))

(ert-deftest agent-shell-studio-restore-selection/git-switch-keeps-agent-absence-frame-local ()
  (wmft--with-family
    (let* ((agent-shell-studio-state-layout '(left-right :agent-shell :magit))
           (opened (make-hash-table :test #'equal))
           (record (wmt--workspace-record main main :magit-directories (list main wt)))
           (job (list :workspaces (list record) :slot "partial" :total 2 :apply-layout t
                      :opened opened :restored (make-hash-table :test #'eq)))
           (agent-shell-studio-state--restore-job job))
      (puthash (cons :magit main) g opened)
      (puthash (cons :magit wt) h opened)
      (agent-shell-studio-test--with-second-frame second
        (with-selected-frame second
          (agent-shell-studio-state-apply-layout main b :agent-shell main))
        (agent-shell-studio-state--restore-finish job)
        (with-current-buffer manager (agent-shell-studio--select main h))
        (let ((context (agent-shell-studio-current-selection)))
          (should (eq h (alist-get :magit (plist-get context :role-buffers))))
          (should-not (plist-get context :agent-buffer)))
        (should-not (agent-shell-studio-state--layout-window-for-role :agent-shell))
        (with-selected-frame second
          (should (eq b (plist-get (agent-shell-studio-current-selection) :agent-buffer)))
          (should (eq b (window-buffer (agent-shell-studio-state--layout-window-for-role :agent-shell)))))
        (agent-shell-studio-set-layout :default)
        (with-selected-frame second
          (agent-shell-studio-restore-selection-tests--visit-child main c)
          (should (eq c (window-buffer (selected-window))))
          (should (eq c (plist-get (car (agent-shell-studio-capture-workspaces)) :selected-agent))))
        (let ((captured (car (agent-shell-studio-capture-workspaces))))
          (should-not (plist-get captured :selected-agent))
          (should (eq h (plist-get captured :selected-magit))))
        (agent-shell-studio-set-layout :default)
        (agent-shell-studio-refresh)
        (let ((selection (agent-shell-studio-current-selection)))
          (should (eq h (alist-get :magit (plist-get selection :role-buffers))))
          (should-not (plist-get selection :agent-buffer)))
        (should-not (agent-shell-studio-state--layout-window-for-role :agent-shell))
        (should (get-buffer-window c second))))))

(ert-deftest agent-shell-studio-restore-selection/empty-agent-and-git-survive-second-slot ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((agent-shell-studio-state-restore-applies-layout t)
           (shell (agent-shell-studio-process-tests--start wmt-root config))
           (record (wmt--workspace-record wmt-root wmt-root
                     :agent-shells (list (list :config-id 'studio-local-test
                                               :session-id (agent-shell-session-id :shell-buffer shell)))
                     :selected-agent-ordinal nil :selected-magit-directory nil)))
      (agent-shell-studio-state--write "empty" (wmt--workspace-state (list record)))
      (agent-shell-studio-state-restore "empty")
      (agent-shell-studio-process-tests--wait (lambda () (not agent-shell-studio-state--restore-job)))
      (agent-shell-studio-state-save "again")
      (let ((ws (car (plist-get (agent-shell-studio-state--read "again") :workspaces))))
        (should (plist-get ws :agent-keys))
        (should (plist-get ws :magit-directories))
        (should-not (plist-get ws :selected-agent-key))
        (should-not (plist-get ws :selected-magit-directory)))
      (should-not (agent-shell-studio-state--layout-window-for-role :agent-shell))
      (should-not (agent-shell-studio-state--layout-window-for-role :magit)))))

(provide 'agent-shell-studio-restore-selection-tests)
;;; agent-shell-studio-restore-selection-tests.el ends here
