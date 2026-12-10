;;; agent-shell-studio-queue.el --- Manage a workspace agent's queued prompts -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The picker acts on the queue as it appeared when opened.  A shell can
;; dispatch or enqueue prompts while the picker or an edit prompt is open.

;;; Code:

(require 'agent-shell-studio-card)
(require 'agent-shell-studio-layout)
(require 'agent-shell-studio-compat)

(autoload 'agent-shell-studio--ensure-enabled "agent-shell-studio")
(declare-function agent-shell-studio--require-shell "agent-shell-studio" ())
(declare-function agent-shell-studio-current-selection "agent-shell-studio" ())

(defconst agent-shell-studio-queue--actions
  '(("Restore to input and remove" . restore) ("Copy, remove and steer" . steer)
    ("Remove" . remove) ("Copy" . copy) ("Edit" . edit)
    ("Move up" . up) ("Move down" . down) ("Move to front" . front) ("Move to back" . back))
  "Actions offered for one pending prompt, with the default first.")

(defun agent-shell-studio-queue--check (snapshot)
  "Check the current shell still owns the same pending prompts as SNAPSHOT."
  (agent-shell-studio-compat--check-stopped)
  (let ((pending (agent-shell-studio-compat--pending-prompts)))
    ;; Equal text does not identify a prompt: one copy could have been
    ;; dispatched while another was queued in the same position.
    (unless (and (= (length pending) (length snapshot)) (cl-every #'eq pending snapshot))
      (user-error "Queue changed; reopen the queue picker"))))

(defun agent-shell-studio-queue--insert-at (items index value)
  "Return ITEMS with VALUE at INDEX, preserving the other entries."
  (append (seq-take items index) (list value) (seq-drop items index)))

(defun agent-shell-studio-queue--take (remaining index prompt action)
  "Take PROMPT at INDEX, leave REMAINING queued, and perform ACTION.
Restore its position in the live queue if ACTION exits before succeeding."
  (agent-shell-studio-compat--set-pending-prompts remaining)
  (let ((shell (current-buffer)) completed)
    (unwind-protect
        (progn (funcall action prompt) (setq completed t))
      (when (and (not completed) (buffer-live-p shell))
        (with-current-buffer shell
          (agent-shell-studio-compat--set-pending-prompts
           (agent-shell-studio-queue--insert-at
            (agent-shell-studio-compat--pending-prompts) index prompt)))))))

(defun agent-shell-studio-queue--act (shell snapshot index action)
  "Perform ACTION on SHELL's prompt at INDEX in SNAPSHOT."
  (unless (buffer-live-p shell) (user-error "The agent shell was closed"))
  (with-current-buffer shell
    (agent-shell-studio-queue--check snapshot)
    (let ((prompt (nth index snapshot))
          (remaining (append (seq-take snapshot index) (nthcdr (1+ index) snapshot))))
      (pcase action
        ('preview
         (let ((text (agent-shell-studio-compat--prompt-text prompt)))
           (with-current-buffer (get-buffer-create "*Studio Queue Preview*")
             (let ((inhibit-read-only t))
               (erase-buffer)
               (insert text)
               (goto-char (point-min))
               (special-mode))
             (display-buffer (current-buffer)))))
        ('copy (kill-new (agent-shell-studio-compat--prompt-text prompt))
               (message "Queued prompt copied"))
        ('remove (agent-shell-studio-compat--set-pending-prompts remaining)
                 (message "Prompt removed (%d remaining)" (length remaining)))
        ('edit
         (let ((edited (agent-shell-studio-compat--edit-prompt prompt)))
           (when (string-blank-p edited) (user-error "Queued prompt cannot be empty"))
           (unless (buffer-live-p shell) (user-error "The agent shell was closed"))
           (with-current-buffer shell
             (agent-shell-studio-queue--check snapshot)
             (agent-shell-studio-compat--set-pending-prompts
              (agent-shell-studio-queue--insert-at remaining index edited)))))
        ('restore
         (agent-shell-studio-queue--take remaining index prompt
                                        #'agent-shell-studio-compat--restore-prompt))
        ('steer
         (unless (and (shell-maker-busy) (agent-shell-steering-supported-p))
           (user-error "Steering needs a running turn and an agent that supports it"))
         (when (and (eq (agent-shell-status) 'blocked)
                    (not (y-or-n-p "The agent is waiting for input.  Steer anyway (may cancel work)? ")))
           (user-error "Steering cancelled"))
         (unless (buffer-live-p shell) (user-error "The agent shell was closed"))
         (with-current-buffer shell
           (agent-shell-studio-queue--check snapshot)
           (unless (shell-maker-busy) (user-error "The turn ended before steering"))
           (kill-new (agent-shell-studio-compat--prompt-text prompt))
           (agent-shell-studio-queue--take remaining index prompt
                                          #'agent-shell-studio-compat--steer-prompt)))
        ((or 'up 'down 'front 'back)
         (let ((position (pcase action
                           ('up (max 0 (1- index))) ('down (min (1+ index) (length remaining)))
                           ('front 0) ('back (length remaining)))))
           (agent-shell-studio-compat--set-pending-prompts
            (agent-shell-studio-queue--insert-at remaining position prompt))
           (message "Prompt is now at position %d" (1+ position))))))))

(declare-function helm "helm" (&rest args))
(declare-function helm-make-source "helm-source" (name class &rest args))
(declare-function helm-select-action "helm-core" ())
(declare-function helm-maybe-exit-minibuffer "helm-core" ())
(declare-function helm-execute-persistent-action "helm-core" (&optional attr split-onewindow))
(declare-function helm-exit-and-execute-action "helm-core" (action))
(defvar helm-map)

(defun agent-shell-studio-queue--helm (name candidates actions preview)
  "Show NAME and CANDIDATES in Helm with ACTIONS and persistent PREVIEW."
  (let ((map (copy-keymap helm-map)))
    (dolist (key '("RET" "<return>"))
      (define-key map (kbd key) #'helm-maybe-exit-minibuffer))
    (dolist (key '("TAB" "<tab>"))
      (define-key map (kbd key) #'helm-select-action))
    (define-key map (kbd "C-z") #'helm-execute-persistent-action)
    (dolist (binding '(("M-RET" . "Copy, remove and steer") ("M-<return>" . "Copy, remove and steer")
                       ("DEL" . "Remove") ("<backspace>" . "Remove")
                       ("<delete>" . "Remove") ("<deletechar>" . "Remove")))
      (let ((action (cdr (assoc (cdr binding) actions))))
        (define-key map (kbd (car binding))
                    (lambda () (interactive) (helm-exit-and-execute-action action)))))
    (helm :sources (helm-make-source name 'helm-source-sync
                     :candidates candidates :keymap map :action actions
                     :persistent-action preview :persistent-help "Preview full prompt")
          :buffer "*helm Studio queue*")))

;;;###autoload
(defun agent-shell-studio-manage-queue ()
  "Inspect or manage the active agent's queued prompts.
In the sidebar, use the selected agent.  With Helm, restore to input by
default or preview the full prompt using the persistent action.
Otherwise choose a prompt and action with ordinary completion."
  (interactive)
  (agent-shell-studio--ensure-enabled)
  (let ((shell (cond ((derived-mode-p 'agent-shell-studio-mode) (agent-shell-studio--require-shell))
                     ((agent-shell-studio-compat--current-shell))
                     ((agent-shell-studio-state--layout-agent-shell-buffer))
                     (t (if-let* ((selection (agent-shell-studio-current-selection)))
                            (plist-get selection :agent-buffer)
                          (agent-shell-studio-state--agent-shell-command-buffer))))))
    (unless (buffer-live-p shell) (user-error "No active Agent Shell in this workspace"))
    (let* ((snapshot (with-current-buffer shell
                       (agent-shell-studio-compat--check-stopped)
                       (or (copy-sequence (agent-shell-studio-compat--pending-prompts))
                           (user-error "No queued prompts"))))
           (name (format "Queued prompts in %s" (buffer-name shell)))
           (candidates (cl-loop for prompt in snapshot for i from 0
                                collect (cons (format "%d. %s" (1+ i)
                                                      (agent-shell-studio-card--single-line
                                                       (substring-no-properties prompt))) i)))
           (actions (mapcar (lambda (entry)
                              (cons (car entry) (lambda (i) (agent-shell-studio-queue--act
                                                            shell snapshot i (cdr entry)))))
                            agent-shell-studio-queue--actions))
           (preview (lambda (i) (agent-shell-studio-queue--act shell snapshot i 'preview))))
      (if (require 'helm nil t)
          (agent-shell-studio-queue--helm name candidates actions preview)
        (let* ((table (lambda (input pred action)
                        (if (eq action 'metadata)
                            '(metadata (display-sort-function . identity) (cycle-sort-function . identity))
                          (complete-with-action action candidates input pred))))
               (key (completing-read (concat name ": ") table nil t nil nil (caar candidates)))
               (choices (append actions (list (cons "Preview" preview))))
               (choice (completing-read "Queue action: " choices nil t nil nil (caar choices))))
          (funcall (cdr (assoc choice choices)) (cdr (assoc key candidates))))))))

(provide 'agent-shell-studio-queue)
;;; agent-shell-studio-queue.el ends here
