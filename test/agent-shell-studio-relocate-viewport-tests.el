;;; agent-shell-studio-relocate-viewport-tests.el --- Viewport rollback tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'agent-shell-studio-process-tests)
(require 'agent-shell-studio-relocate)

(defun agent-shell-studio-relocate-viewport-test--copy-id (window)
  "Use the public viewport command in WINDOW, without using the system clipboard."
  (with-selected-window window
    (let (kill-ring kill-ring-yank-pointer interprogram-cut-function interprogram-paste-function)
      (call-interactively #'agent-shell-viewport-copy-session-id)
      (current-kill 0 t))))

(ert-deftest agent-shell-studio-relocate/visible-viewport-follows-replacement ()
  (skip-unless (fboundp 'agent-shell-initialized-p))
  (agent-shell-studio-process-tests--with-worker
    (let* ((old (agent-shell-studio-process-tests--start wmt-root config))
           (sid (agent-shell-session-id :shell-buffer old))
           (target (expand-file-name "destination/" wmt-root)))
      (make-directory target)
      (switch-to-buffer old)
      (call-interactively #'agent-shell-other-buffer)
      (let ((viewport (current-buffer)) (window (selected-window)))
        (agent-shell-studio-relocate target)
        (agent-shell-studio-process-tests--wait (lambda () (not agent-shell-studio-relocate--job)))
        (should-not (buffer-live-p old))
        (should (eq viewport (window-buffer window)))
        (let ((new (agent-shell-studio-state--existing-agent-shell target sid 'studio-local-test)))
          (should (buffer-live-p new))
          (should (eq viewport (agent-shell-studio-compat--viewport new)))
          (should (equal sid (agent-shell-studio-relocate-viewport-test--copy-id window))))))))

(ert-deftest agent-shell-studio-relocate/aborted-cleanup-keeps-visible-viewport-associated ()
  (skip-unless (fboundp 'agent-shell-initialized-p))
  (dolist (where '(transcript compose both-viewports parked))
    (ert-info ((format "Cleanup writes to %s" where))
      (agent-shell-studio-process-tests--with-worker
        (let* ((old (agent-shell-studio-process-tests--start wmt-root config))
               (sid (agent-shell-session-id :shell-buffer old))
               (other (agent-shell-studio-process-tests--start wmt-root config))
               (worker (agent-shell-studio-relocate--live-worker other))
               (other-id (agent-shell-session-id :shell-buffer other))
               (other-view (agent-shell-viewport--buffer :shell-buffer other))
               (target (expand-file-name "destination" wmt-root))
               (note "Late source note") (original-note "Note in the staged viewport")
               written)
          (make-directory target)
          (switch-to-buffer old)
          (goto-char (point-max))
          (call-interactively #'agent-shell-other-buffer)
          (let* ((viewport (agent-shell-viewport--buffer :shell-buffer old :existing-only t))
                 (win (selected-window))
                 (mirror (split-window win nil 'right))
                 (unrelated (split-window win nil 'below)))
            (should (eq viewport (window-buffer win)))
            (set-window-buffer mirror viewport)
            (set-window-dedicated-p mirror t)
            (set-window-buffer unrelated other-view)
            (should (equal sid (agent-shell-studio-relocate-viewport-test--copy-id win)))
            (should-not (equal sid other-id))
            (agent-shell-subscribe-to
             :shell-buffer old :event 'clean-up
             :on-event
             (lambda (_)
               (when (and (not written) (plist-get agent-shell-studio-relocate--job :new))
                 (with-temp-buffer
                   (let ((agent-shell-prefer-viewport-interaction (not (eq where 'transcript))))
                     (save-window-excursion
                       (setq written (map-elt (agent-shell-insert
                                              :shell-buffer old :text note :no-focus (eq where 'transcript))
                                             :buffer)))))
                 (when (eq where 'parked)
                   (with-current-buffer viewport
                     (agent-shell-viewport-view-mode)
                     (setq-local agent-shell-viewport--compose-snapshot (list (cons :content original-note)))))
                 (when (eq where 'both-viewports)
                   (with-current-buffer viewport
                     (let ((inhibit-read-only t)) (goto-char (point-max)) (insert original-note)))))))
            (with-selected-window win (agent-shell-studio-relocate target))
            (agent-shell-studio-process-tests--wait (lambda () (not agent-shell-studio-relocate--job)))
            (should (buffer-live-p old))
            (should (buffer-live-p viewport))
            (should (buffer-live-p written))
            (if (eq where 'transcript)
                (should (eq written old))
              (should-not (eq written viewport))
              (should (with-current-buffer written (derived-mode-p 'agent-shell-viewport-edit-mode))))
            (dolist (window (list win mirror))
              (should (equal sid (agent-shell-studio-relocate-viewport-test--copy-id window)))
              (should (eq (window-buffer window) (agent-shell-viewport--buffer :shell-buffer old :existing-only t))))
            (should (eq win (selected-window)))
            (should (window-dedicated-p mirror))
            (dolist (entry (cons (cons written note)
                                 (when (memq where '(both-viewports parked))
                                   (should (with-current-buffer viewport (derived-mode-p 'text-mode)))
                                   (list (cons viewport original-note)))))
              (with-current-buffer (car entry)
                (goto-char (point-max))
                (should (search-backward (cdr entry) nil t))
                (self-insert-command 1 ?!)
                (delete-char -1)))
            (should (eq other-view (window-buffer unrelated)))
            (should (equal other-id (agent-shell-studio-relocate-viewport-test--copy-id unrelated)))
            (should (eq worker (agent-shell-studio-relocate--live-worker other)))))))))

(provide 'agent-shell-studio-relocate-viewport-tests)
;;; agent-shell-studio-relocate-viewport-tests.el ends here
