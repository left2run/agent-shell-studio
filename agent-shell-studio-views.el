;;; agent-shell-studio-views.el --- Sidebar views and navigation -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The workspace catalogue remains the source of layout and slot state.
;; Flat lists have a separate browsing cursor.  Only visiting a row
;; commits a selection, using the same targets as the jump picker.

;;; Code:

(require 'agent-shell-studio-menu)
(require 'agent-shell-studio-picker)
(require 'agent-shell-studio-layout)

(declare-function agent-shell-studio--resync "agent-shell-studio" ())
(declare-function agent-shell-studio--show-navigation "agent-shell-studio" ())
(defvar agent-shell-studio-mode-map)
(defvar agent-shell-studio--common-map)

(defvar-local agent-shell-studio--view-items nil
  "Flat cards keyed by buffer or checkout, each with a :target and :row.
The target is a jump picker pair.  The key survives a Magit tab
changing between a placeholder and a live buffer.")

(defvar-local agent-shell-studio--view-cursor nil
  "Key of the tab being browsed independently of the active workspace.")

(defun agent-shell-studio--agent-items (entries)
  "Return one tab per agent from ENTRIES, preferring its active membership."
  (let ((seen (make-hash-table :test #'eq)) items)
    (pcase-dolist (`(,id . ,workspace) entries)
      (dolist (row (agent-shell-studio--workspace-row-shells workspace))
        (let* ((buffer (agent-shell-studio--shell-row-buffer row))
               (previous (gethash buffer seen)))
          (when (or (not previous) (equal id agent-shell-studio-card--selected-id))
            (let ((item (list buffer :target (cons id buffer) :row row)))
              (when previous (setq items (delq previous items)))
              (puthash buffer item seen)
              (push item items))))))
    (cl-stable-sort (nreverse items)
                    (lambda (a b)
                      (agent-shell-studio--shell-fields-less-p
                       (plist-get (cdr a) :row) (plist-get (cdr b) :row)
                       agent-shell-studio--shell-order)))))

(defun agent-shell-studio--git-items (entries)
  "List all Git tabs in ENTRIES in workspace and checkout order."
  (cl-loop for (id . workspace) in entries
           append (cl-loop for row in (agent-shell-studio--workspace-row-git-children workspace)
                           collect (list (agent-shell-studio--git-row-checkout row)
                                         :target (cons id (agent-shell-studio--git-row-buffer row))
                                         :row row))))

(defun agent-shell-studio--terminal-items (entries)
  "List live terminals by name with worktree information from ENTRIES."
  (cl-loop for tab in (sort (agent-shell-studio--terminal-tabs entries)
                            (lambda (a b) (string-lessp (plist-get a :name) (plist-get b :name))))
           for buffer = (plist-get tab :buffer)
           collect (list buffer :target (cons (plist-get tab :path) buffer) :row tab)))

(defun agent-shell-studio--sidebar-entries ()
  "Collect the workspace catalogue and update the sidebar's flat list."
  (let ((entries (agent-shell-studio--entries)))
    (setq agent-shell-studio--view-items
          (pcase agent-shell-studio--sidebar-view
            ('agents (agent-shell-studio--agent-items entries))
            ('git (agent-shell-studio--git-items entries))
            ('terminals (agent-shell-studio--terminal-items entries))))
    (unless (or (eq agent-shell-studio--sidebar-view 'workspaces)
                (assoc agent-shell-studio--view-cursor agent-shell-studio--view-items))
      (let ((preferred
             (pcase agent-shell-studio--sidebar-view
               ('agents agent-shell-studio--selected-shell)
               ('git (gethash agent-shell-studio-card--selected-id agent-shell-studio--last-magit))
               ('terminals (when-let* ((pane (agent-shell-studio-state--layout-window-for-role :terminal)))
                             (window-buffer pane))))))
        (setq agent-shell-studio--view-cursor
              (car (or (and preferred
                            (seq-find (lambda (item) (eq preferred (cdr (plist-get (cdr item) :target))))
                                      agent-shell-studio--view-items))
                       (car agent-shell-studio--view-items))))))
    entries))

(defun agent-shell-studio--terminal-rows (tab width selected focused)
  "Render terminal TAB in WIDTH columns.
SELECTED and FOCUSED control the selection band and focus bar."
  (let* ((buffer (plist-get tab :buffer))
         (name (plist-get tab :name))
         (path (agent-shell-studio-card--single-line (plist-get tab :path)))
         ;; A generated name like "*ghostel: ~/Code/app/*<2>" repeats
         ;; the path.  Keep the checkout and any distinguishing suffix.
         (base (file-name-nondirectory (directory-file-name path)))
         (generated (and (not (string-empty-p base))
                         (string-match (concat "\\`\\*[^*]+: " (regexp-quote path) "\\*") name)))
         (title (if generated (concat base (substring name (match-end 0))) name))
         (detail (or (and generated (plist-get tab :branch)) path))
         (label (agent-shell-studio--jump-fit-text detail (- width 5) t))
         (icon (agent-shell-studio--right-align
                (agent-shell-studio--activity-icon "nf-oct-terminal" ">_" 'agent-shell-studio-secondary-face))))
    (list
     (list :left (propertize (agent-shell-studio--item-row
                              width (propertize (agent-shell-studio--jump-fit-text title (- width 5 (cdr icon)) t)
                                                'face 'agent-shell-studio-title-face 'help-echo name)
                              (car icon) nil (cdr icon) 0 selected focused agent-shell-studio--overline-next-card)
                             'agent-shell-studio-terminal buffer)
           :full-bleed t)
     (list :left (propertize (agent-shell-studio--item-row
                              width (propertize label 'face 'agent-shell-studio-secondary-face
                                                'help-echo path)
                              "" nil nil 0 selected focused)
                             'agent-shell-studio-terminal buffer)
           :full-bleed t))))

(defun agent-shell-studio--flat-card-rows (key fields inner-width)
  "Render the flat tab with KEY and FIELDS in INNER-WIDTH content columns."
  (let* ((context agent-shell-studio-card-render-context)
         (target (plist-get fields :target))
         (row (plist-get fields :row))
         (id (car target))
         (agent-shell-studio--workspace-context id)
         (agent-shell-studio-subtab-indent 2)
         (width (+ inner-width 4))
         (focused (and (plist-get context :focused) (equal key agent-shell-studio-card--selected-id)))
         (selected (agent-shell-studio--shown-p (cdr target) context))
         (overline agent-shell-studio--overline-next-card)
         (rows
          (pcase (plist-get context :view)
            ('agents
             (let* ((workspace (cdr (assoc id (plist-get context :workspaces))))
                    (agent-shell-studio--render-magits (agent-shell-studio--workspace-row-magits workspace))
                    (agent-shell-studio--render-worktrees (agent-shell-studio--workspace-row-worktrees workspace)))
               (agent-shell-studio--sub-rows-for-shell row selected width nil focused overline)))
            ('git (agent-shell-studio--sub-rows-for-magit row selected width nil id focused overline))
            ('terminals (agent-shell-studio--terminal-rows row width selected focused)))))
    (dolist (line rows rows)
      (let ((text (plist-get line :left)))
        (put-text-property 0 (length text) 'agent-shell-studio-workspace-id id text)))))

(defun agent-shell-studio--view-move (delta)
  "Move DELTA tabs in the current flat list, stopping at either end."
  (when agent-shell-studio--view-items
    (let* ((items agent-shell-studio--view-items)
           (index (or (cl-position agent-shell-studio--view-cursor items :key #'car :test #'equal) 0))
           (next (max 0 (min (1- (length items)) (+ index delta)))))
      (setq agent-shell-studio--view-cursor (car (nth next items)))
      (agent-shell-studio--show-navigation))))

(defun agent-shell-studio--view-visit (key)
  "Visit the current view's tab with KEY."
  (when-let* ((item (assoc key agent-shell-studio--view-items)))
    (setq agent-shell-studio--view-cursor key)
    (agent-shell-studio--jump-activate (current-buffer) (plist-get (cdr item) :target)
                                       (eq agent-shell-studio--sidebar-view 'terminals))))

(defun agent-shell-studio--view-action (command)
  "Run COMMAND on the highlighted tab, as if invoked from its menu."
  (unless agent-shell-studio--view-cursor (user-error "No tab selected"))
  (agent-shell-studio--show-navigation)
  (let ((agent-shell-studio-menu-context
         (agent-shell-studio-menu--resolve (agent-shell-studio-menu--target (selected-window) (point)))))
    (unless (memq (plist-get agent-shell-studio-menu-context :kind) '(agent git))
      (user-error "No tab selected"))
    (call-interactively command)))

(defun agent-shell-studio--view-command (view)
  "Return a command to switch the sidebar to VIEW."
  (lambda () (interactive) (agent-shell-studio-set-sidebar-view view)))

(defun agent-shell-studio--view-button (view number wide padding)
  "Make VIEW's button with shortcut NUMBER and PADDING around its contents.
When WIDE, include the view's full name."
  (let* ((name (capitalize (symbol-name view)))
         (active (eq view agent-shell-studio--sidebar-view))
         (face (if active 'agent-shell-studio-focus-face 'agent-shell-studio-secondary-face))
         (icon (when (display-graphic-p)
                 (pcase view
                   ('workspaces (or (agent-shell-studio--folder-icon face) "W"))
                   ('agents (agent-shell-studio--activity-icon "nf-md-robot" "AI" face))
                   ('git (or (agent-shell-studio-git--git-icon face) "G"))
                   ('terminals (agent-shell-studio--activity-icon "nf-oct-terminal" ">_" face)))))
         (button (concat (make-string (/ padding 2) ?\s)
                         (or icon (number-to-string number)) (when wide (concat " " name))
                         (make-string (- padding (/ padding 2)) ?\s)))
         (map (make-sparse-keymap)))
    (define-key map [header-line down-mouse-1] #'ignore)
    (define-key map [header-line mouse-1] (agent-shell-studio--view-command view))
    (when (and (display-graphic-p) (>= padding 2))
      (put-text-property 0 1 'display '(space :height 1.75 :ascent 66) button))
    (when active
      (add-face-text-property 0 (length button)
                              (list :weight 'bold :underline (not (display-graphic-p))
                                    :background (face-background 'default nil t)
                                    :foreground (face-foreground face nil t))
                              nil button))
    (propertize button 'local-map map 'mouse-face 'mode-line-highlight 'pointer 'hand
                'help-echo (format "%s (M-%d)" name number))))

(defvar-local agent-shell-studio--view-header-cache nil
  "Last header keyed by view, width, frame metrics and icon colours.")

(defun agent-shell-studio--view-header ()
  "Return the pinned sidebar selector, abbreviating it in narrow windows."
  (let* ((width (window-body-width))
         (wide (>= width 49))
         (key (list agent-shell-studio--sidebar-view width (selected-frame)
                    (frame-char-width) (frame-char-height)
                    (face-background 'default nil t)
                    (face-foreground 'agent-shell-studio-focus-face nil t)
                    (face-foreground 'agent-shell-studio-secondary-face nil t))))
    (unless (equal key (car agent-shell-studio--view-header-cache))
      ;; Allow two columns per icon, then either all four labels or
      ;; the longest single label.  Keep the buttons still on a switch.
      (let* ((padding (max (if (>= width 17) 2 0) (/ (- width (if wide 41 21)) 4)))
             (buttons (cl-loop for view in agent-shell-studio--sidebar-views
                               for number from 1
                               collect (agent-shell-studio--view-button view number wide padding))))
        (setq agent-shell-studio--view-header-cache
              (cons key (concat (apply #'concat buttons)
                                (unless wide
                                  (let ((label (capitalize (symbol-name agent-shell-studio--sidebar-view))))
                                    (propertize (concat "  " label) 'face 'bold))))))))
    (cdr agent-shell-studio--view-header-cache)))

(defconst agent-shell-studio--view-action-keys
  '((agents "k" "r" "m" "M" "N" "Q" "C-c C-c" "t" "l" "c")
    (git "F" "P" "f" "b" "s" "c"))
  "Tab-specific sidebar shortcuts available in each flat view.")

(defun agent-shell-studio--flat-map (view)
  "Build bindings for flat VIEW from the sidebar's common and tab commands."
  (let ((map (make-sparse-keymap))
        (back (agent-shell-studio--view-command 'workspaces)))
    (set-keymap-parent map agent-shell-studio--common-map)
    (define-key map (kbd "^") back)
    (define-key map [escape] back)
    (dolist (key (alist-get view agent-shell-studio--view-action-keys))
      (let ((command (lookup-key agent-shell-studio-mode-map (kbd key))))
        (define-key map (kbd key) (lambda () (interactive) (agent-shell-studio--view-action command)))))
    map))

(defvar-local agent-shell-studio--workspace-help nil
  "Full sidebar help used to derive the shortcuts for each view.")

(defun agent-shell-studio--flat-help (view)
  "Return the navigation and tab shortcuts available in flat VIEW."
  (let ((keys (append (alist-get view agent-shell-studio--view-action-keys)
                      '("M-1/2/3/4" "S-F10" "S/R/D" "/" "g" "o" "z" "q"))))
    (append '(("RET" . "Visit highlighted tab")
              ("^ / ESC" . "Back to workspaces")
              ("C-n/p, ↑/↓" . "Browse tabs"))
            (seq-filter (lambda (pair) (member (car pair) keys)) agent-shell-studio--workspace-help))))

(defun agent-shell-studio--configure-view ()
  "Install row rendering, help and key bindings for the current sidebar view."
  (let ((view agent-shell-studio--sidebar-view)
        (spec agent-shell-studio-card--spec))
    (unless agent-shell-studio--workspace-help
      (setq agent-shell-studio--workspace-help (agent-shell-studio-card-spec-help-keys spec)))
    (use-local-map (if (eq view 'workspaces) agent-shell-studio-mode-map
                     (agent-shell-studio--flat-map view)))
    (setq agent-shell-studio--view-cursor nil
          agent-shell-studio-card--viewport-offset 0
          agent-shell-studio-card--show-help nil
          agent-shell-studio-card-display-entries-function
          (unless (eq view 'workspaces) (lambda () agent-shell-studio--view-items)))
    (setf (agent-shell-studio-card-spec-card-rows-fn spec)
          (if (eq view 'workspaces) #'agent-shell-studio--card-rows #'agent-shell-studio--flat-card-rows)
          (agent-shell-studio-card-spec-empty-message spec)
          (pcase view
            ('workspaces "No workspaces") ('agents "No agents")
            ('git "No Git worktrees") ('terminals "No open terminals"))
          (agent-shell-studio-card-spec-help-keys spec)
          (if (eq view 'workspaces) agent-shell-studio--workspace-help
            (agent-shell-studio--flat-help view)))))

(defun agent-shell-studio-set-sidebar-view (view)
  "Switch the shared sidebar to VIEW without opening a pane or changing focus."
  (interactive (list (intern (completing-read "Sidebar view: " agent-shell-studio--sidebar-views nil t))))
  (unless (memq view agent-shell-studio--sidebar-views)
    (user-error "Unknown sidebar view: %s" view))
  (unless (eq view agent-shell-studio--sidebar-view)
    (setq agent-shell-studio--sidebar-view view)
    (when-let* ((sidebar (agent-shell-studio--buffer)))
      (with-current-buffer sidebar
        (when (derived-mode-p 'agent-shell-studio-mode)
          (agent-shell-studio--configure-view)
          (agent-shell-studio--resync))))))

(provide 'agent-shell-studio-views)
;;; agent-shell-studio-views.el ends here
