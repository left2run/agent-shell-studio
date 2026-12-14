;;; studio-prelude-quick-start.el --- Studio dashboard -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Dashboard actions, shortcuts and the optional local tour.

;;; Code:

(require 'button)
(require 'cl-lib)
(require 'studio-prelude)
(require 'studio-prelude-install)

(defconst studio-prelude--welcome-name "*Studio Quick Start*")
(defvar studio-prelude-start-with-sample nil
  "Whether --sample was passed to the launcher.")
(defvar studio-prelude--sample-directory nil
  "Temporary directory owned by this Emacs process.")

;;; Dashboard actions

(defun studio-prelude-guide ()
  "Read the guide bundled with this profile."
  (interactive)
  (find-file-read-only (expand-file-name "GUIDE.org" studio-prelude-root)))

(defun studio-prelude-edit-settings ()
  "Choose a commented configuration file or personal overrides."
  (interactive)
  (let* ((files '(("Personal overrides" . "local.el")
                  ("Startup and font" . "init.el")
                  ("Sidebar, layouts and slots" . "studio-prelude-workspace.el")
                  ("Agent Shell and spinner" . "studio-prelude-agents.el")
                  ("Key bindings and menus" . "studio-prelude-keys.el")
                  ("Packages, themes and Helm" . "studio-prelude.el")
                  ("Helm faces" . "studio-prelude-helm-theme.el")
                  ("Dashboard" . "studio-prelude-quick-start.el")))
         (choice (completing-read "Edit settings: " files nil t))
         (file (cdr (assoc choice files))))
    (when file
      (find-file (if (equal file "local.el")
                     (locate-user-emacs-file file)
                   (expand-file-name (concat "prelude/" file) studio-prelude-root))))))

(define-derived-mode studio-prelude-quick-start-mode special-mode "Studio Quick Start"
  "Use TAB and RET to follow an action, or press its shortcut."
  (setq-local truncate-lines t
              cursor-type nil
              mode-line-format '("  TAB next   RET open   M = Alt   C = Ctrl"))
  (add-hook 'post-command-hook #'studio-prelude--highlight-button nil t)
  (add-hook 'window-size-change-functions #'studio-prelude--draw nil t))

(keymap-set studio-prelude-quick-start-mode-map "TAB" #'forward-button)
(keymap-set studio-prelude-quick-start-mode-map "<backtab>" #'backward-button)
(keymap-set studio-prelude-quick-start-mode-map "o" #'agent-shell-studio-new-project)
(keymap-set studio-prelude-quick-start-mode-map "R" #'agent-shell-studio-state-restore)
(keymap-set studio-prelude-quick-start-mode-map "g" #'studio-prelude-guide)
(keymap-set studio-prelude-quick-start-mode-map "e" #'studio-prelude-edit-settings)
(keymap-set studio-prelude-quick-start-mode-map "t" #'studio-prelude-toggle-theme)
(unless studio-prelude-installed-p
  (keymap-set studio-prelude-quick-start-mode-map "i" #'studio-prelude-install-default))

;;; Appearance

;; Inherit the active theme's palette, including on 16-colour terminals.
(defface studio-prelude-title
  '((t :weight bold :height 1.65))
  "Dashboard title." :group 'agent-shell-studio)
(defface studio-prelude-heading
  '((t :inherit font-lock-type-face :weight bold))
  "Section headings." :group 'agent-shell-studio)
(defface studio-prelude-key
  '((t :inherit font-lock-keyword-face :weight bold))
  "Keyboard shortcuts." :group 'agent-shell-studio)
(defface studio-prelude-action
  '((((class color) (min-colors 88) (background dark))
     :background "#182a43" :foreground "#b3d5ff" :weight bold)
    (((class color) (min-colors 88) (background light))
     :background "#dfecff" :foreground "#143f83" :weight bold)
    (t :inherit link))
  "Dashboard action buttons." :group 'agent-shell-studio)

(defun studio-prelude--button (key label command)
  "Make a clickable LABEL with shortcut KEY for COMMAND."
  (make-text-button (concat " " key "  " label " ") nil
                    'face 'studio-prelude-action 'mouse-face 'highlight
                    'follow-link t 'help-echo (symbol-name command)
                    'button-data command 'action #'call-interactively))

(defvar-local studio-prelude--focus nil)

(defun studio-prelude--highlight-button ()
  "Show keyboard focus only on a dashboard button."
  (when studio-prelude--focus (delete-overlay studio-prelude--focus))
  (when-let* ((button (button-at (point))))
    (setq studio-prelude--focus (make-overlay (button-start button) (button-end button)))
    (overlay-put studio-prelude--focus 'face '(:underline t :inverse-video t))))

(defun studio-prelude--shortcut (key description &optional width)
  "Align KEY with DESCRIPTION in a field of WIDTH characters."
  (concat (propertize (string-pad key (or width 9)) 'face 'studio-prelude-key)
          description))

(defun studio-prelude--heading (label width)
  "Return LABEL and a rule spanning WIDTH columns."
  (concat (propertize label 'face 'studio-prelude-heading)
          "  " (propertize (make-string (max 0 (- width (length label) 2)) ?─)
                           'face 'shadow)))

(defun studio-prelude--steps (wide)
  "Return the first steps for the current launch, shorter unless WIDE."
  (cond
   ((and wide studio-prelude-start-with-sample)
    (list (studio-prelude--shortcut "M-S RET RET" "Open the project and read the scripted reply." 15)
          (studio-prelude--shortcut "M-G" "Inspect fix/refresh-race in Magit." 15)
          (studio-prelude--shortcut "M-T" "Run python3 -m unittest discover -s tests" 15)))
   (studio-prelude-start-with-sample
    (list (studio-prelude--shortcut "M-S" "Sidebar")
          (studio-prelude--shortcut "RET RET" "Read reply")))
   (wide
    (list (studio-prelude--shortcut "o" "Open a Git repository as a workspace.")
          (studio-prelude--shortcut "C-c s n" "Start an agent with your installed provider.")
          (studio-prelude--shortcut "C-c s" "Send context, steer a turn or change models.")))
   (t (list (studio-prelude--shortcut "C-c s n" "New agent")))))

(defun studio-prelude--reference (width)
  "Arrange the shortcut reference in one or two columns to fit WIDTH."
  (let ((panes '(("M-S" "Sidebar") ("M-A" "Agent") ("M-E" "Editor") ("M-D" "Dired")
                 ("M-G" "Magit") ("M-T" "Terminal") ("M-C" "Compact view")
                 ("C-c l l" "Choose layout")))
        (tools '(("M-J" "Jump to a tab") ("C-c C-s" "Agent Shell")
                 ("C-c s r" "Send region") ("C-c s f" "Send file")
                 ("C-c s q" "Manage queue") ("C-c s !" "Steer a turn")
                 ("C-c S s" "Prompt spinner") ("C-c g" "Git menu"))))
    (if (< width 60)
        (append (list (studio-prelude--heading "PANES" width))
                (mapcar (lambda (p) (apply #'studio-prelude--shortcut p)) panes)
                (list "" (studio-prelude--heading "COMMANDS" width))
                (mapcar (lambda (p) (apply #'studio-prelude--shortcut p)) tools)
                (list "" (studio-prelude--heading "SIDEBAR" width)
                      (studio-prelude--shortcut "M-1…4" "Views")
                      (studio-prelude--shortcut "S / R" "Slots")
                      (studio-prelude--shortcut "?" "Help")))
      (append
       (list (concat (studio-prelude--heading "PANES" 26) "     "
                     (studio-prelude--heading "COMMANDS" 29)))
       (cl-mapcar (lambda (pane tool)
                    (concat (string-pad (apply #'studio-prelude--shortcut pane) 31)
                            (apply #'studio-prelude--shortcut tool)))
                  panes tools)
       (list "" (studio-prelude--heading "IN THE SIDEBAR" width)
             (string-join (list (studio-prelude--shortcut "M-1" "Workspaces" 4)
                                (studio-prelude--shortcut "M-2" "Agents" 4)
                                (studio-prelude--shortcut "M-3" "Git" 4)
                                (studio-prelude--shortcut "M-4" "Terminals" 4)) "     ")
             (concat (string-pad (studio-prelude--shortcut "S / R" "Save or restore a slot") 34)
                     (studio-prelude--shortcut "?" "All shortcuts" 4)))))))

(defun studio-prelude--dashboard-lines (width)
  "Build the dashboard for WIDTH columns, padding the reference as one block."
  (let* ((wide (>= width 60))
         (title (cond ((< width 24) "Studio") ((< width 40) "Agent Shell Studio")
                      (t (propertize "Agent Shell Studio" 'face 'studio-prelude-title))))
         (actions (delq nil
                        (list (studio-prelude--button "o" "Open project" #'agent-shell-studio-new-project)
                              (when (agent-shell-studio-state--list-slots)
                                (studio-prelude--button "R" "Restore slot" #'agent-shell-studio-state-restore))
                              (studio-prelude--button "C-c s" "AI menu" #'studio-prelude-agent-menu))))
         (settings (delq nil
                         (list (studio-prelude--button "g" "Guide" #'studio-prelude-guide)
                               (studio-prelude--button "e" "Settings" #'studio-prelude-edit-settings)
                               (studio-prelude--button "t" "Theme" #'studio-prelude-toggle-theme)
                               (unless studio-prelude-installed-p
                                 (studio-prelude--button "i" "Make default"
                                                         #'studio-prelude-install-default)))))
         (content (append
                   (list "" (studio-prelude--heading
                             (cond ((not studio-prelude-start-with-sample) "FIRST SESSION")
                                   (wide "LOCAL TOUR   /   acme-api")
                                   (t "LOCAL TOUR"))
                             width))
                   (studio-prelude--steps wide)
                   (list "") (studio-prelude--reference width) (list ""))))
    (append
     (list (concat (propertize ">_  " 'face (if (< width 40) 'studio-prelude-key
                                             '(studio-prelude-key studio-prelude-title)))
                   title) "")
     (if wide (list (string-join actions "   ")) actions)
     (mapcar (lambda (line) (if (string-empty-p line) line (string-pad line width))) content)
     (if wide (list (string-join settings "   ")) settings)
     (when wide
       (list "" (propertize (cond (studio-prelude-start-with-sample
                                   "Local sample  ·  No account required")
                                  (studio-prelude-installed-p "Installed as your default Emacs profile")
                                  (t "Try the local demo with ./prelude/launch --sample"))
                            'face 'shadow))))))

(defun studio-prelude--draw (window)
  "Centre the dashboard within WINDOW and keep the focused action."
  (let* ((width (max 1 (min 60 (- (window-body-width window) 2))))
         (lines (studio-prelude--dashboard-lines width))
         (top (max 0 (/ (- (window-body-height window) (length lines) 1) 2)))
         (command (get-text-property (window-point window) 'button-data))
         (inhibit-read-only t))
    (erase-buffer)
    (insert (make-string top ?\n))
    (dolist (line lines)
      (unless (string-empty-p line)
        (let ((row (truncate-string-to-width line width)))
          ;; Pixel widths account for the large title and fallback fonts.
          (if (display-graphic-p)
              (let ((pad (/ (- (window-body-width window t) (string-pixel-width row)) 2)))
                (when (> pad 0) (insert (propertize " " 'display `(space :width (,pad))))))
            (insert (make-string (max 0 (/ (- (window-body-width window) (string-width row)) 2)) ?\s)))
          (insert row)))
      (insert "\n"))
    (goto-char (or (and command (text-property-any (point-min) (point-max) 'button-data command))
                   (point-min)))
    (set-window-point window (point))
    (studio-prelude--highlight-button)
    (set-buffer-modified-p nil)))

(defun studio-prelude-quick-start-buffer ()
  "Return the dashboard.  The window size hook renders it when displayed."
  (let ((buffer (get-buffer-create studio-prelude--welcome-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'studio-prelude-quick-start-mode)
        (studio-prelude-quick-start-mode)))
    buffer))

(defun studio-prelude-quick-start ()
  "Reopen the Quick Start in the editor pane."
  (interactive)
  (let ((editor (agent-shell-studio-state--layout-window-for-role :editor)))
    (cond (editor (select-window editor))
          ((frame-parameter nil 'agent-shell-studio-selection) (agent-shell-studio-toggle-editor))
          ((window-dedicated-p) (other-window 1))))
  (switch-to-buffer (studio-prelude-quick-start-buffer)))

(defun studio-prelude--remove-sample ()
  "Remove only the sample directory created by this Emacs."
  (when (and studio-prelude--sample-directory (file-directory-p studio-prelude--sample-directory))
    (delete-directory studio-prelude--sample-directory t))
  (setq studio-prelude--sample-directory nil))

(defun studio-prelude--seed-agent (directory)
  "Start a local scripted conversation in DIRECTORY and submit its opening prompt."
  (let* ((buffer (let ((agent-shell-transcript-file-path-function nil)
                       (shell-maker-root-path studio-prelude--sample-directory))
                   (agent-shell-studio-compat--new-shell
                    directory (studio-prelude-sample-agent-config 'done "Studio Demo") t)))
         (submit (lambda ()
                   (with-current-buffer buffer
                     (shell-maker-submit :input "Fix the token refresh race in src/auth/session.py"))))
         subscription)
    (with-current-buffer buffer
      (setq-local shell-maker-root-path studio-prelude--sample-directory
                  agent-shell-transcript-file-path-function nil
                  agent-shell-inhibit-system-sleep nil))
    (if (agent-shell-studio-state--agent-shell-ready-p buffer)
        (funcall submit)
      (setq subscription
            (agent-shell-subscribe-to
             :shell-buffer buffer :event 'prompt-ready
             :on-event (lambda (_event)
                         (agent-shell-unsubscribe :subscription subscription)
                         (funcall submit)))))))

(defun studio-prelude-start ()
  "Keep the dashboard in the editor and start the optional sample."
  (when-let* ((welcome (get-buffer-window studio-prelude--welcome-name)))
    (set-window-parameter welcome 'agent-shell-studio-layout-role :editor))
  (when (and studio-prelude-start-with-sample (not studio-prelude--sample-directory))
    (require 'studio-prelude-sample)
    (setq studio-prelude--sample-directory (make-temp-file "studio-prelude-" t))
    ;; Agent Shell writes one automatic resume list for the entire Emacs.
    ;; A tour must never replace a previous run's real sessions with a
    ;; scripted agent in a checkout that disappears on exit.
    (when (boundp 'agent-shell--saved-sessions-file)
      (setq agent-shell--saved-sessions-file
            (expand-file-name "sessions.eld" studio-prelude--sample-directory)))
    (add-hook 'kill-emacs-hook #'studio-prelude--remove-sample 90)
    (let* ((sample (studio-prelude-sample-create studio-prelude--sample-directory))
           (checkout (plist-get sample :worktree)))
      (save-window-excursion
        (magit-status-setup-buffer checkout)
        (studio-prelude--seed-agent checkout))
      (unless (get-buffer-window agent-shell-studio-buffer-name)
        (save-selected-window (agent-shell-studio))))))

(provide 'studio-prelude-quick-start)
;;; studio-prelude-quick-start.el ends here
