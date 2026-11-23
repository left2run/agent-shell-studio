;;; agent-shell-studio-shared-width-tests.el --- Shared sidebar geometry -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'agent-shell-studio-frame-layout-tests)

(defun agent-shell-studio-shared-width-tests--check-rows (buffer width)
  (with-current-buffer buffer
    (let* ((rows (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n" t))
           (top (car rows)))
      (should (= (string-width top) width))
      (should (string-prefix-p "\u250c" top))
      (should (seq-some (lambda (row)
                          (and (= (string-width row) width) (string-suffix-p "\u2502" row)))
                        rows))
      (should (seq-some (lambda (row) (string-match-p "Git 2" row)) rows))
      (dolist (row rows) (should (<= (string-width row) width))))))

(ert-deftest agent-shell-studio-shared-width/resize-event-on-another-frame ()
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame frame
      (let ((agent-shell-studio-side 'left)
            (was-enabled agent-shell-studio-global-mode)
            (origin (selected-window)))
        (unwind-protect
            (let* ((pane (with-selected-frame frame (agent-shell-studio) (selected-window)))
                   (before (window-body-width pane)))
              (should-not (get-buffer-window manager (selected-frame)))
              (agent-shell-studio-shared-width-tests--check-rows manager before)
              (window-resize pane -5 t t)
              (let ((after (window-body-width pane)))
                (should (< after before))
                (agent-shell-studio-card--on-size-change frame)
                (agent-shell-studio-shared-width-tests--check-rows manager after))
              (should (eq (selected-window) origin)))
          (with-current-buffer manager (agent-shell-studio--stop-refresh))
          (unless was-enabled (agent-shell-studio-global-mode -1)))))))

(ert-deftest agent-shell-studio-shared-width/refresh-in-either-frame-fits-both ()
  (wmft--with-family
    (agent-shell-studio-test--with-second-frame narrow
      (agent-shell-studio-test--with-second-frame wide
        (let ((agent-shell-studio-width 55)
              (agent-shell-studio-side 'left)
              (was-enabled agent-shell-studio-global-mode))
          (unwind-protect
              (progn
                (set-frame-width wide 144)
                (set-frame-height wide 90)
                (should (= (frame-width wide) 144))
                (should (= (frame-width narrow) 80))
                (with-selected-frame wide (agent-shell-studio))
                (let* ((wide-window (get-buffer-window manager wide))
                       (wide-width (window-body-width wide-window)))
                  (agent-shell-studio-shared-width-tests--check-rows manager wide-width)
                  (with-selected-frame narrow (agent-shell-studio))
                  (let* ((narrow-window (get-buffer-window manager narrow))
                         (narrow-width (window-body-width narrow-window)))
                    (should (eq (window-buffer wide-window) (window-buffer narrow-window)))
                    (should (< narrow-width wide-width))
                    (dolist (frame (list narrow wide narrow))
                      (with-selected-frame frame (agent-shell-studio-refresh-full))
                      (with-current-buffer manager
                        (should (= (agent-shell-studio-card--current-height) (window-body-height narrow-window)))
                        (should (>= (count-lines (point-min) (point-max)) (window-body-height wide-window))))
                      (agent-shell-studio-shared-width-tests--check-rows manager narrow-width))
                    (with-selected-window wide-window
                      (save-window-excursion
                        (let ((agent-shell-studio-card--spec
                               (copy-agent-shell-studio-card-spec agent-shell-studio-card--spec)))
                          (setf (agent-shell-studio-card-spec-help-keys agent-shell-studio-card--spec)
                                (make-list (window-body-height narrow-window) '("a" . "example")))
                          (call-interactively (key-binding "?"))
                          (should (get-buffer-window "*Agent Shell Studio Help*" wide))
                          (should-not (buffer-local-value 'agent-shell-studio-card--show-help manager))))))
                  (with-selected-frame narrow (agent-shell-studio-toggle))
                  (with-selected-frame wide (agent-shell-studio-refresh))
                  (agent-shell-studio-shared-width-tests--check-rows manager wide-width)))
            (with-current-buffer manager (agent-shell-studio--stop-refresh))
            (unless was-enabled (agent-shell-studio-global-mode -1))))))))

(provide 'agent-shell-studio-shared-width-tests)
;;; agent-shell-studio-shared-width-tests.el ends here
