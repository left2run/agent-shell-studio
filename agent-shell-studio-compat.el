;;; agent-shell-studio-compat.el --- Agent Shell compatibility boundary -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Keep access to upstream state, temporary markers and launch primitives
;; here.  Test capabilities, not archive timestamps.

;;; Code:

(require 'agent-shell)
(require 'map)
(require 'seq)

(defun agent-shell-studio-compat--state (&optional buffer)
  "Return the upstream state of BUFFER, or the current buffer if omitted."
  (and (boundp 'agent-shell--state)
       (buffer-local-value 'agent-shell--state (or buffer (current-buffer)))))

(defun agent-shell-studio-compat--start (&rest arguments)
  "Start or reconnect an agent using upstream keyword ARGUMENTS."
  (apply #'agent-shell--start arguments))

(defun agent-shell-studio-compat--shutdown ()
  "Shut down the current shell's ACP client without closing its transcript."
  (agent-shell--shutdown))

(defun agent-shell-studio-compat--pending-form-p (state)
  "Return non-nil if an elicitation in STATE is awaiting a response."
  (seq-some (lambda (entry) (eq (map-elt (cdr entry) :status) 'pending))
            (map-elt state :elicitations)))

(defun agent-shell-studio-compat--new-shell (directory config no-display)
  "Start a fresh shell in DIRECTORY, using CONFIG and NO-DISPLAY."
  (let* ((cwd (file-name-as-directory (expand-file-name directory)))
         (resolve (lambda () cwd))
         (buffer (let ((agent-shell-cwd-function resolve))
                   (agent-shell--new-shell :location cwd :config config :no-display no-display))))
    ;; Older releases resolve cwd again during the asynchronous ACP handshake.
    (when (buffer-live-p buffer)
      (with-current-buffer buffer (setq-local agent-shell-cwd-function resolve)))
    buffer))

(defun agent-shell-studio-compat--current-shell ()
  "Return the current shell or viewport's shell without prompting or creating."
  (agent-shell--current-shell))

(defun agent-shell-studio-compat--temporary-p (buffer)
  "Return the upstream temporary directory scheduled for cleanup in BUFFER."
  (and (boundp 'agent-shell--pending-directory-cleanup)
       (buffer-local-value 'agent-shell--pending-directory-cleanup buffer)))

(defun agent-shell-studio-compat--observe-events (observer enable)
  "Install OBSERVER before upstream event delivery, or remove it unless ENABLE."
  (if enable
      (unless (advice-member-p observer 'agent-shell--emit-event)
        (advice-add 'agent-shell--emit-event :before observer))
    (advice-remove 'agent-shell--emit-event observer)))

(defun agent-shell-studio-compat--remote-output-p ()
  "Return non-nil if upstream command output honours remote file handlers."
  ;; No feature predicate exists for the file-handler argument to make-process.
  (and (boundp 'agent-shell--version) (version<= "0.98.2" agent-shell--version)))

(defun agent-shell-studio-compat--choose-target ()
  "Prompt for an existing shell when the frame does not identify a unique one."
  (agent-shell--read-shell-buffer :prompt "Send to shell: "))

(defun agent-shell-studio-compat--send (command target shell-context)
  "Run COMMAND with TARGET as its destination.
Keep the source current during context gathering.  If SHELL-CONTEXT is
non-nil, run in TARGET instead.  Upstream owns formatting and queueing."
  (let ((source (current-buffer))
        (resolver (symbol-function 'agent-shell--shell-buffer))
        (chooser (symbol-function 'agent-shell--read-shell-buffer))
        (file-context (symbol-function 'agent-shell--get-files-context))
        (first-lookup t))
    (cl-letf (((symbol-function 'agent-shell--shell-buffer)
               (lambda (&rest args)
                 (if (eq (current-buffer) source)
                     target
                   (apply resolver args))))
              ((symbol-function 'agent-shell--read-shell-buffer)
               (lambda (&rest args)
                 (if (and first-lookup
                          (memq (current-buffer) (list source target)))
                     (progn (setq first-lookup nil) target)
                   (apply chooser args))))
              ((symbol-function 'agent-shell--get-files-context)
               (lambda (&rest args)
                 (when (eq (current-buffer) source)
                   (setq args
                         (plist-put
                          args :files
                          (mapcar (lambda (file)
                                    (if (file-name-absolute-p file)
                                        file
                                      (expand-file-name file (agent-shell-cwd))))
                                  (plist-get args :files))))
                   (setq args
                         (plist-put args :agent-cwd
                                    (with-current-buffer target
                                      (agent-shell-cwd)))))
                 (apply file-context args))))
      (if shell-context
          (with-current-buffer target
            (call-interactively command))
        (call-interactively command)))))

(provide 'agent-shell-studio-compat)
;;; agent-shell-studio-compat.el ends here
