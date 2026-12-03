;;; agent-shell-studio-git.el --- Read status from Magit -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Read Git status from Magit buffers for the unified workspace sidebar.

;;; Code:

(require 'magit)

(defun agent-shell-studio-git--get-status (buffer)
  "Return (STATUS-TEXT . STATUS-FACE) for Magit BUFFER."
  (with-current-buffer buffer
    (cond
     ((magit-rebase-in-progress-p)
      (cons "Rebasing" 'font-lock-keyword-face))
     ((magit-merge-in-progress-p)
      (cons "Merging" 'font-lock-keyword-face))
     ((magit-revert-in-progress-p)
      (cons "Reverting" 'font-lock-keyword-face))
     ((magit-cherry-pick-in-progress-p)
      (cons "Cherry-pick" 'font-lock-keyword-face))
     (t
      ;; One porcelain read covers the index, working tree and untracked
      ;; files.  A failed status is not evidence of a clean checkout.
      (with-temp-buffer
        (cond ((not (eq 0 (magit-git-insert "--no-optional-locks" "status"
                                            "--porcelain" "--untracked-files=normal")))
               (cons "Unavailable" 'warning))
              ((zerop (buffer-size)) (cons "Clean" 'success))
              (t (cons "Modified" 'warning))))))))

(defun agent-shell-studio-git--get-branch (buffer)
  "Return the checked-out branch name for Magit BUFFER, or \"detached HEAD\"."
  (with-current-buffer buffer
    (or (magit-get-current-branch) "detached HEAD")))

(defun agent-shell-studio-git--get-ahead-behind (buffer)
  "Return the ahead and behind counts for Magit BUFFER as a string.
Omit zero counts and return an empty string if there is no upstream."
  (with-current-buffer buffer
    (if-let* ((branch (magit-get-current-branch))
              ((magit-get-upstream-branch branch)))
        (pcase-let ((`(,ahead ,behind) (magit-rev-diff-count branch (concat branch "@{upstream}"))))
          (string-join
           (delq nil (list (when (and ahead (> ahead 0))
                             (propertize (format "↑%d" ahead) 'face 'success))
                           (when (and behind (> behind 0))
                             (propertize (format "↓%d" behind) 'face 'error))))
           " "))
      "")))

(defun agent-shell-studio-git--git-icon (&optional face)
  "Return an SVG git-branch icon as an image string, or nil in terminal.
FACE supplies the colour, defaulting to `font-lock-keyword-face'."
  (when (and (display-graphic-p) (image-type-available-p 'svg))
    (let* ((w (* 2 (frame-char-width)))
           (h (frame-char-height))
           (color (face-foreground (or face 'font-lock-keyword-face) nil t))
           (svg (format
                 "<svg xmlns='http://www.w3.org/2000/svg' width='%d' height='%d' viewBox='0 0 24 24'>
                    <circle cx='12' cy='4' r='2.5' fill='none' stroke='%s' stroke-width='2'/>
                    <circle cx='12' cy='20' r='2.5' fill='none' stroke='%s' stroke-width='2'/>
                    <circle cx='19' cy='12' r='2.5' fill='none' stroke='%s' stroke-width='2'/>
                    <line x1='12' y1='6.5' x2='12' y2='17.5' stroke='%s' stroke-width='2'/>
                    <path d='M12 10 Q12 12 16.5 12' fill='none' stroke='%s' stroke-width='2'/>
                  </svg>"
                 w h color color color color color)))
      (with-temp-buffer
        (insert-image (create-image svg 'svg t
                                    :ascent 'center
                                    :width w
                                    :height h))
        (buffer-string)))))


(provide 'agent-shell-studio-git)
;;; agent-shell-studio-git.el ends here
