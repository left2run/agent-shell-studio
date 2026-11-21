;;; agent-shell-studio-process-tests.el --- Local ACP integration tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'agent-shell-studio-agent)

(ert-deftest agent-shell-studio-process/status-label-uses-one-observation ()
  "Derive each label and face from a single observation of the worker."
  (with-temp-buffer
    (pcase-dolist (`(,raw ,id ,label ,face)
                   '(("ready" "session" "Ready" success)
                     ("ready" nil "No Session" font-lock-comment-face)
                     ("initializing" nil "Starting..." font-lock-comment-face)
                     ("initializing" "session" "Unknown" font-lock-comment-face)
                     ("waiting" "session" "Waiting" font-lock-keyword-face)
                     ("working" "session" "Working" warning)
                     ("killed" "session" "Killed" error)
                     ("unknown" nil "Unknown" font-lock-comment-face)))
      (setq-local agent-shell--state `((:session . ((:id . ,id)))))
      (let ((reads 0))
        (cl-letf (((symbol-function 'agent-shell-studio-agent--get-status)
                   (lambda (_) (setq reads (1+ reads)) raw)))
          (let ((display (agent-shell-studio-agent--get-combined-status (current-buffer))))
            (should (= reads 1))
            (should (equal display label))
            (should (eq (get-text-property 0 'face display) face))))))))

(provide 'agent-shell-studio-process-tests)
;;; agent-shell-studio-process-tests.el ends here
