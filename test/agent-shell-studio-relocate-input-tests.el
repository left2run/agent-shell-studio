;;; agent-shell-studio-relocate-input-tests.el --- Mixed input relocation tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'agent-shell-studio-process-tests)
(require 'agent-shell-studio-relocate)

(defun agent-shell-studio-relocate-input-test--edit-and-copy (buffer note)
  "Read, edit and copy NOTE in the surviving BUFFER without bypassing locks."
  (should (buffer-live-p buffer))
  (with-current-buffer buffer
    (goto-char (point-max))
    (should (search-backward note nil t))
    (let ((start (point)) kill-ring kill-ring-yank-pointer
          interprogram-cut-function interprogram-paste-function)
      (delete-char 1)
      (self-insert-command 1 (aref note 0))
      (copy-region-as-kill start (+ start (length note)))
      (should (equal (current-kill 0 t) note)))))

(ert-deftest agent-shell-studio-relocate/keeps-typed-note-after-comint-recall ()
  (skip-unless (fboundp 'agent-shell-initialized-p))
  (dolist (recall '(ring copy))
    (ert-info ((format "Recall via %s" recall))
      (agent-shell-studio-process-tests--with-worker
        (let* ((agent-shell-chat-mode-enabled t)
               (agent-shell-inhibit-system-sleep nil)
               (old (agent-shell-studio-process-tests--start wmt-root config))
               (worker (agent-shell-studio-relocate--live-worker old))
               (target (expand-file-name "destination" wmt-root))
               (sent "Earlier prompt") (note "My unsent note") done)
          (make-directory target)
          (agent-shell-subscribe-to :shell-buffer old :event 'turn-complete
                                    :on-event (lambda (_) (setq done t)))
          (switch-to-buffer old)
          (goto-char (point-max))
          (insert sent)
          (call-interactively #'shell-maker-submit)
          (agent-shell-studio-process-tests--wait (lambda () done))
          (if (eq recall 'ring)
              (comint-previous-input 1)
            (goto-char (point-min))
            (search-forward sent)
            (call-interactively #'comint-copy-old-input))
          (goto-char (point-max))
          (insert " ")
          (mapc (lambda (ch) (self-insert-command 1 ch)) note)
          (should-error (agent-shell-studio-relocate target) :type 'agent-shell-studio-relocate--draft)
          (should-not agent-shell-studio-relocate--job)
          (should (eq worker (agent-shell-studio-relocate--live-worker old)))
          (agent-shell-studio-relocate-input-test--edit-and-copy old note))))))

(defmacro agent-shell-studio-relocate-input-test--cleanup (discard)
  "Write mixed input during source retirement or, if DISCARD, candidate cleanup."
  `(agent-shell-studio-process-tests--with-worker
     (let* ((old (agent-shell-studio-process-tests--start wmt-root config))
            (worker (agent-shell-studio-relocate--live-worker old))
            (target (expand-file-name "destination" wmt-root))
            (note "Review before continuing")
            (payload (concat (propertize "Context" 'read-only t) "\n" note))
            written)
       (make-directory target)
       ;; Run both polls.  Upstream handles ACP initialisation and cleanup.
       (cl-letf (((symbol-function 'agent-shell-studio-relocate--schedule) #'ignore))
         (with-current-buffer old (agent-shell-studio-relocate target))
         (agent-shell-studio-process-tests--wait (lambda () (not (process-live-p worker))))
         (agent-shell-studio-relocate--step agent-shell-studio-relocate--job)
         (let* ((new (plist-get agent-shell-studio-relocate--job :new))
                (subject (if ,discard new old)))
           (agent-shell-studio-process-tests--wait
            (lambda () (agent-shell-studio-state--agent-shell-ready-p new)))
           (agent-shell-subscribe-to
            :shell-buffer subject :event 'clean-up
            :on-event (lambda (_)
                        (unless written
                          (setq written (map-elt (agent-shell-insert :shell-buffer subject
                                                                    :text payload :no-focus t)
                                                 :buffer)))))
           (if ,discard (agent-shell-studio-relocate-cancel)
             (agent-shell-studio-relocate--step agent-shell-studio-relocate--job))
           (should (eq written subject))
           (agent-shell-studio-relocate-input-test--edit-and-copy subject note)
           (should (buffer-live-p old))
           (should-not agent-shell-studio-relocate--job))))))

(ert-deftest agent-shell-studio-relocate/mixed-input-during-source-retirement ()
  (skip-unless (fboundp 'agent-shell-initialized-p))
  (agent-shell-studio-relocate-input-test--cleanup nil))

(ert-deftest agent-shell-studio-relocate/mixed-input-during-candidate-discard ()
  (skip-unless (fboundp 'agent-shell-initialized-p))
  (agent-shell-studio-relocate-input-test--cleanup t))

(ert-deftest agent-shell-studio-relocate/draft-requires-editable-nonblank-text-in-input ()
  (let ((generated (propertize "Rendered output" 'read-only t)))
    (dolist (boundary '(accum process before-display))
      (dolist (sample (list (cons " \t\r\n" nil) (cons generated nil)
                            (cons (concat " \n" generated "\t") nil)
                            (cons (concat generated " note " generated) t)))
        (ert-info ((format "%s: %S" boundary (car sample)))
          (with-temp-buffer
            (setq-local major-mode 'agent-shell-mode comint-accum-marker (make-marker))
            (unless (eq boundary 'before-display)
              (insert "Already in the transcript\n")
              (if (eq boundary 'accum)
                  (set-marker comint-accum-marker (point))
                (let ((display (make-pipe-process :name "studio-input-mark" :buffer (current-buffer)
                                                  :noquery t :sentinel #'ignore)))
                  (set-marker (process-mark display) (point)))))
            (insert (car sample))
            (should (eq (not (null (agent-shell-studio-compat--shell-draft-p))) (cdr sample)))))))))

(provide 'agent-shell-studio-relocate-input-tests)
;;; agent-shell-studio-relocate-input-tests.el ends here
