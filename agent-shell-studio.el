;;; agent-shell-studio.el --- Manage agent sessions and Git workspaces -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Author: Alexander Dergachev
;; Assisted-by: Codex:gpt-6.2-astra
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (agent-shell "0.84.1") (magit "4.0"))
;; Keywords: tools, vc
;; URL: https://github.com/left2run/agent-shell-studio

;;; Commentary:

;; Run M-x agent-shell-studio to open the workspace sidebar.  Agent Shell
;; and Magit are required; terminal backends and Helm are optional.
;; Requiring this library does not enable its global integrations.

;;; Code:

(require 'agent-shell-studio-core)
(require 'agent-shell-studio-model)
(require 'agent-shell-studio-state)
(require 'map)
(require 'seq)

(defvar agent-shell-studio-global-mode)
(defvar agent-shell-studio-relocate-finished-hook)
(autoload 'agent-shell-studio-relocate "agent-shell-studio-relocate" nil t)

(defconst agent-shell-studio--status-styles
  (mapcar (lambda (entry)
            (let ((settings (cdr entry)))
              (cons (car entry)
                    (format "Agent: %s, %s; Git: %s, %s"
                            (plist-get settings :agent-side)
                            (plist-get settings :agent-tone)
                            (plist-get settings :git-side)
                            (plist-get settings :git-tone)))))
          agent-shell-studio-state-status-styles)
  "Status presentation presets available for live comparison.")

(defvaralias 'agent-shell-studio-status-style 'agent-shell-studio-state-status-style
  "Sidebar status presentation, included in saved workspace state.
Use `agent-shell-studio-preview-status-style' to change it and redraw.")

(defface agent-shell-studio-quiet-git-pill-face
  '((((class color) (background dark)) (:background "#30343b"))
    (((class color) (background light)) (:background "#e5e7eb"))
    (t (:inherit shadow)))
  "Subdued pill background for quiet Git and agent presentations.
The foreground retains the state's usual colour."
  :group 'agent-shell-studio)

(defface agent-shell-studio-jump-alternate-row-face
  '((((class color) (background dark)) (:background "#252526" :extend t))
    (((class color) (background light)) (:background "#f3f3f3" :extend t))
    (t (:extend t)))
  "Subtle background for alternating Workspace Jump rows."
  :group 'agent-shell-studio)

(defun agent-shell-studio--status-style-setting (key)
  "Return KEY's setting for the current status presentation."
  (plist-get (cdr (assq agent-shell-studio-status-style agent-shell-studio-state-status-styles)) key))

(defun agent-shell-studio--status-pill-face (color type)
  "Pill face for status COLOR and TYPE, either `git' or `agent'."
  (if (eq (agent-shell-studio--status-style-setting
           (if (eq type 'git) :git-tone :agent-tone)) 'quiet)
      (let ((background (face-background 'agent-shell-studio-quiet-git-pill-face nil t)))
        (append '(:inherit agent-shell-studio-quiet-git-pill-face)
                (and color (list :foreground color))
                (and background (list :background background))))
    (if color (list :foreground "black" :background color) '(:inherit default))))

(defun agent-shell-studio--demure-status (label color)
  "Return a filled circle and LABEL in COLOR, without a background fill.
The circle matches the larger filled glyph in the Ink droplet spinner."
  (propertize (concat "● " (substring-no-properties label))
              'face (if color (list :foreground color) '(:inherit default))))

;;; --- Mode & keymap ----------------------------------------------

(defvar agent-shell-studio-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map agent-shell-studio-card-mode-map)
    ;; Two-level navigation replaces the flat card navigation.
    (define-key map (kbd "C-n")    #'agent-shell-studio-next)
    (define-key map (kbd "C-p")    #'agent-shell-studio-prev)
    (define-key map (kbd "p")      #'undefined)
    (define-key map (kbd "<down>") #'agent-shell-studio-next)
    (define-key map (kbd "<up>")   #'agent-shell-studio-prev)
    (define-key map (kbd "RET")    #'agent-shell-studio-activate)
    (define-key map [escape]       #'agent-shell-studio-navigate-up)
    (define-key map (kbd "^")      #'agent-shell-studio-navigate-up)
    ;; Workspace and Magit tabs can be moved manually.
    (define-key map (kbd "M-n")    #'agent-shell-studio-move-project-down)
    (define-key map (kbd "M-p")    #'agent-shell-studio-move-project-up)
    (define-key map (kbd "C-M-S-n") #'agent-shell-studio-move-magit-down)
    (define-key map (kbd "C-M-S-p") #'agent-shell-studio-move-magit-up)
    (define-key map (kbd "M-<home>") #'agent-shell-studio-promote-project)
    (define-key map [mouse-1]      #'agent-shell-studio-mouse-select)
    (define-key map (kbd "TAB")    #'agent-shell-studio-toggle-collapse)
    (define-key map (kbd "/")      #'agent-shell-studio-jump)
    (define-key map (kbd "v")      #'agent-shell-studio-cycle-status-style)
    ;; Full refresh including git — the timer keeps shells fresh but
    ;; never shells out to git.
    (define-key map (kbd "g")      #'agent-shell-studio-refresh-full)
    ;; Shell-level commands (dispatch on the selected sub-tab).
    (define-key map (kbd "k")       #'agent-shell-studio-kill)
    (define-key map (kbd "c")       #'agent-shell-studio-new-shell)
    (define-key map (kbd "r")       #'agent-shell-studio-restart-shell)
    (define-key map (kbd "d")       #'agent-shell-studio-delete-killed)
    (define-key map (kbd "m")       #'agent-shell-studio-set-mode)
    (define-key map (kbd "M")       #'agent-shell-studio-set-model)
    (define-key map (kbd "N")       #'agent-shell-studio-rename)
    (define-key map (kbd "C-c C-c") #'agent-shell-studio-interrupt)
    (define-key map (kbd "t")       #'agent-shell-studio-view-traffic)
    (define-key map (kbd "l")       #'agent-shell-studio-toggle-logging)
    ;; Project-level commands (act on the selected project's repo).
    (define-key map (kbd "n") #'agent-shell-studio-rename-workspace)
    (define-key map (kbd "F") #'agent-shell-studio-pull)
    (define-key map (kbd "P") #'agent-shell-studio-push)
    (define-key map (kbd "f") #'agent-shell-studio-fetch)
    (define-key map (kbd "b") #'agent-shell-studio-branch)
    (define-key map (kbd "s") #'agent-shell-studio-magit-status)
    (define-key map (kbd "o") #'agent-shell-studio-new-project)
    (define-key map (kbd "L") #'agent-shell-studio-set-layout)
    (define-key map (kbd "S") #'agent-shell-studio-state-save)
    (define-key map (kbd "R") #'agent-shell-studio-state-restore)
    (define-key map (kbd "D") #'agent-shell-studio-state-delete)
    map)
  "Keymap for `agent-shell-studio-mode'.
Inherits refresh/help/scroll keys from `agent-shell-studio-card-mode-map'.")

(define-derived-mode agent-shell-studio-mode agent-shell-studio-card-mode "Workspaces"
  "Major mode for the Agent Shell Studio workspace sidebar."
  ;; Leading "%e" is the standard out-of-memory indicator; it also forces
  ;; this list to be processed sequentially.  Without a string first,
  ;; mode-line-format would interpret `(SYMBOL THEN ELSE)' as a
  ;; conditional and the prefix would never render.
  (setq mode-line-format
        '("%e"
          agent-shell-studio-card-modeline-prefix
          " Agent Shell Studio  "
          (:eval (if (eq agent-shell-studio--navigation-level 'shells)
                     "Shells · RET focus · ^ back  "
                   "Workspaces · RET enter  "))
          (:propertize "?" face bold) " for help"))
  (setq agent-shell-studio-card--spec
        (make-agent-shell-studio-card-spec
         :buffer-name agent-shell-studio-buffer-name
         :side (if (memq agent-shell-studio-side '(left right))
                   agent-shell-studio-side 'left)
         :default-width agent-shell-studio-width
         :entries-fn #'agent-shell-studio--entries
         :card-rows-fn #'agent-shell-studio--card-rows
         :empty-message "No workspaces"
         :help-keys (append '(("RET" . "Enter workspace / focus shell")
                              ("^ / ESC" . "Back to workspaces")
                              ("C-n/p, ↑/↓" . "Navigate current level")
                              ("M-n/p" . "Move workspace")
                              ("C-M-S-n/p" . "Move Magit")
                              ("M-<home>" . "Project to top")
                              ("S/R/D" . "Save / restore / delete a workspace slot")
                              ("TAB" . "Collapse/expand others")
                              ("/"   . "Search tabs")
                              ("g"   . "Refresh including Git")
                              ("v / C-u v" . "Cycle / choose status style")
                              ("c"   . "New shell")
                              ("o"   . "Open directory")
                              ("k"   . "Kill shell/repo")
                              ("r"   . "Restart shell")
                              ("C-c C-c" . "Interrupt shell")
                              ("t"   . "View traffic")
                              ("l"   . "Toggle logging")
                              ("d"   . "Delete killed")
                              ("m"   . "Set mode")
                              ("M"   . "Set model")
                              ("n"   . "Rename workspace")
                              ("N"   . "Rename agent")
                              ("F"   . "Pull")
                              ("P"   . "Push")
                              ("f"   . "Fetch")
                              ("b"   . "Branch")
                              ("s"   . "Magit status")
                              ("L"   . "Set tab layout")
                              ("q"   . "Quit"))
                            agent-shell-studio-card-extra-help-keys)
         :on-select-changed #'agent-shell-studio--on-card-select
         :on-goto #'agent-shell-studio--goto
         :divider-fn #'agent-shell-studio--divider-fn))

  (setq agent-shell-studio-card-display-selected-id-function
        #'agent-shell-studio--display-selected-id)

  (add-hook 'kill-buffer-hook #'agent-shell-studio--stop-refresh nil t)
  (agent-shell-studio--sync-visibility))

(defun agent-shell-studio--invalidate-magit-cache (&rest _)
  "Invalidate cached magit fields and schedule a refresh.
The magit hooks run inside a buffer of the affected repo, so only
that repo's entry is dropped; outside a magit buffer the whole cache
is cleared."
  (if (derived-mode-p 'magit-mode)
      (remhash (agent-shell-studio--checkout (current-buffer))
               agent-shell-studio--magit-fields-cache)
    (clrhash agent-shell-studio--magit-fields-cache))
  (agent-shell-studio--schedule-refresh 0.5))

(defun agent-shell-studio--live-entries ()
  "Return freshly collected entries in current top-level display order."
  (if-let* ((manager (agent-shell-studio--buffer)))
      (with-current-buffer manager
        (agent-shell-studio--entries))
    ;; Selection is irrelevant to state capture, but these variables are
    ;; buffer-local in a live panel.  Bind them explicitly when capture is
    ;; requested before the panel has ever been opened.
    (let ((agent-shell-studio-card--selected-id nil)
          (agent-shell-studio--selected-shell nil))
      (agent-shell-studio--entries))))

(defun agent-shell-studio--terminal-live-p (dir)
  "Return a live terminal for DIR, if present."
  (agent-shell-studio-terminal-for-directory dir))

(defun agent-shell-studio--terminal-directory-key (directory)
  "Return a portable spelling of the terminal identity for DIRECTORY."
  (when directory
    (let ((key (agent-shell-studio-terminal-canonical-directory directory)))
      (if (file-remote-p key) key (abbreviate-file-name key)))))

(defun agent-shell-studio--assign-terminal-owners (workspaces)
  "Return copies of WORKSPACES with their live terminal directories.
For each directory, prefer a matching Agent workspace, then a matching
Magit workspace, then the containing repository family."
  (setq workspaces (mapcar (lambda (record)
                             (let ((copy (copy-sequence record)))
                               (setf (plist-get copy :terminal-directories) nil)
                               copy))
                           workspaces))
  (let ((excluded (cl-loop for buffer in (agent-shell-buffers)
                           when (agent-shell-studio--temporary-shell-p buffer)
                           collect (agent-shell-studio--terminal-directory-key
                                    (agent-shell-studio--buffer-dir buffer))))
        (roots (make-hash-table :test #'eq)) directories)
    (dolist (workspace workspaces)
      (puthash workspace (agent-shell-studio--terminal-directory-key
                          (plist-get workspace :directory)) roots)
      (dolist (dir (cons (plist-get workspace :directory)
                         (mapcar #'agent-shell-studio--checkout
                                 (append (plist-get workspace :agent-buffers)
                                         (plist-get workspace :magit-buffers)))))
        (when dir
          (cl-pushnew (agent-shell-studio--terminal-directory-key dir) directories :test #'equal))))
    (setq directories (nreverse directories))
    (dolist (buffer (buffer-list))
      (when-let* ((dir (agent-shell-studio-terminal-launch-directory buffer)))
        (cl-pushnew (agent-shell-studio--terminal-directory-key dir) directories :test #'equal)))
    (dolist (dir directories)
      (when (and (not (member dir excluded))
                 (agent-shell-studio--terminal-live-p
                  (agent-shell-studio-terminal-canonical-directory dir)))
        (let* ((exact (seq-filter (lambda (record)
                                    (equal dir (gethash record roots))) workspaces))
               (owner (or (seq-find (lambda (record) (plist-get record :agent-buffers)) exact)
                          (seq-find (lambda (record) (plist-get record :magit-buffers)) exact)
                          (seq-find (lambda (record)
                                      (equal (plist-get record :id)
                                             (agent-shell-studio--family-id dir))) workspaces))))
          (when owner
            (setf (plist-get owner :terminal-directories)
                  (append (plist-get owner :terminal-directories) (list dir)))))))
    (dolist (workspace workspaces)
      (setf (plist-get workspace :terminal-directories)
            (sort (plist-get workspace :terminal-directories)
                  (lambda (a b)
                    (and (not (equal a b))
                         (or (equal a (gethash workspace roots))
                             (and (not (equal b (gethash workspace roots)))
                                  (string< a b))))))))
    workspaces))

(defun agent-shell-studio-capture-workspaces ()
  "Capture every live family, its real checkout buffers and both selections."
  (agent-shell-studio--assign-terminal-owners
   (seq-keep
    (lambda (entry)
      (let* ((id (car entry)) (fields (cdr entry))
             (agents (seq-remove #'agent-shell-studio--temporary-shell-p
                                 (mapcar #'agent-shell-studio--shell-row-buffer (agent-shell-studio--workspace-row-shells fields))))
             (magits (mapcar #'agent-shell-studio--git-row-buffer (agent-shell-studio--workspace-row-magits fields)))
             (agent (or (agent-shell-studio--remembered-shell id agents) (car agents)))
             (magit (agent-shell-studio--default-magit (list entry) id))
             (dir (agent-shell-studio--selection-dir id agent)))
        (when (and dir (not (equal id agent-shell-studio--temporary-workspace-id)))
          (append
           (list :id id :directory dir :layout (or (gethash id agent-shell-studio--layout-overrides) :default)
                 :agent-buffers agents :magit-buffers magits :terminal-directories nil
                 :selected-agent agent :selected-magit magit)
           (when-let* ((title (gethash id agent-shell-studio--titles)))
             (list :title title))))))
    (agent-shell-studio--live-entries))))

(defun agent-shell-studio--ordered-live-shells ()
  "Return every live Agent Shell in its current stable display order."
  (let* ((shells (and (fboundp 'agent-shell-buffers)
                      (agent-shell-buffers)))
         (shells (seq-filter #'buffer-live-p
                             (if (listp shells) shells (list shells)))))
    (cl-stable-sort
     (copy-sequence shells)
     (lambda (a b)
       (< (gethash a agent-shell-studio--shell-order
                   most-positive-fixnum)
          (gethash b agent-shell-studio--shell-order
                   most-positive-fixnum))))))

(defun agent-shell-studio--reseed-project-order (workspaces live-entries)
  "Put saved WORKSPACES before LIVE-ENTRIES in top-level order.
Live entries absent from the saved state keep their previous relative
order, including the ephemeral Temporary workspace."
  (let* ((saved-ids (mapcar (lambda (workspace)
                              (plist-get workspace :id))
                            workspaces))
         (remaining-ids
          (seq-remove (lambda (id) (member id saved-ids))
                      (mapcar #'car live-entries))))
    (clrhash agent-shell-studio--project-order)
    (setq agent-shell-studio--project-order-next 0)
    (dolist (id (append saved-ids remaining-ids))
      (puthash id
               (setq agent-shell-studio--project-order-next
                     (1+ agent-shell-studio--project-order-next))
               agent-shell-studio--project-order))))

(defun agent-shell-studio--reseed-shell-order (workspaces live-shells)
  "Reserve positions for shells in saved WORKSPACES, then rank LIVE-SHELLS.
`agent-shell-studio-restore-shell' fills the reserved positions."
  (clrhash agent-shell-studio--restore-shell-bases)
  (let ((reserved 0))
    (dolist (workspace workspaces)
      (puthash (plist-get workspace :id)
               reserved agent-shell-studio--restore-shell-bases)
      (setq reserved (+ reserved
                        (length (plist-get workspace :agent-shells)))))
    (clrhash agent-shell-studio--shell-order)
    (setq agent-shell-studio--shell-order-next reserved)
    (dolist (buffer live-shells)
      (puthash buffer
               (setq agent-shell-studio--shell-order-next
                     (1+ agent-shell-studio--shell-order-next))
               agent-shell-studio--shell-order))))

(defvar agent-shell-studio--restore-records (make-hash-table :test #'equal)
  "Preferred saved record per normalised family for this restore.")
(defvar agent-shell-studio--restore-selected-agents (make-hash-table :test #'equal)
  "Restored selected Agent per family, indexed using original saved ordinals.")

(defvar agent-shell-studio--restored-buffers (make-hash-table :test #'eq :weakness 'key)
  "Shells already assigned a workspace in the current restore.")

(defun agent-shell-studio-restore-workspaces-begin (workspaces)
  "Prepare workspace order and preferences from saved WORKSPACES."
  (let ((live-entries (agent-shell-studio--live-entries))
        (live-shells (agent-shell-studio--ordered-live-shells)))
    (clrhash agent-shell-studio--restored-buffers)
    (clrhash agent-shell-studio--restored-shell-ranks)
    (clrhash agent-shell-studio--restore-records)
    (clrhash agent-shell-studio--restore-selected-agents)
    (dolist (record workspaces)
      (let ((id (plist-get record :id)))
        (puthash id record agent-shell-studio--restore-records)
        (if-let* ((directories (plist-get record :magit-directories)))
            (puthash id
                     (mapcar (lambda (directory)
                               (or (plist-get (agent-shell-studio-repository-context directory) :checkout)
                                   (agent-shell-studio--canonical-dir directory)))
                             directories)
                     agent-shell-studio--magit-order)
          (remhash id agent-shell-studio--magit-order))
        (if-let* ((title (plist-get record :title)))
            (puthash id (substring-no-properties title) agent-shell-studio--titles)
          (remhash id agent-shell-studio--titles))
        (let ((layout (plist-get record :layout)))
          (if (eq layout :default) (remhash id agent-shell-studio--layout-overrides)
            (puthash id layout agent-shell-studio--layout-overrides)))
        (if-let* ((hidden (plist-get record :hidden)))
            (puthash id (copy-sequence hidden) agent-shell-studio-state--hidden-roles)
          (remhash id agent-shell-studio-state--hidden-roles))))
    (agent-shell-studio--reseed-project-order workspaces live-entries)
    (agent-shell-studio--reseed-shell-order workspaces live-shells)
    ;; Titles are presentation metadata, outside the entry/cache keys.
    (when-let* ((manager (agent-shell-studio--buffer)))
      (with-current-buffer manager
        (setq agent-shell-studio-card--cards-cache nil agent-shell-studio-card--last-rendered-key nil)))))

(defun agent-shell-studio-restore-shell (workspace-id buffer ordinal)
  "Restore BUFFER at its saved ORDINAL in WORKSPACE-ID.
Remember BUFFER if it was the selected agent in the saved record."
  (when (buffer-live-p buffer)
    (let ((base (gethash workspace-id agent-shell-studio--restore-shell-bases 0))
          (record (gethash workspace-id agent-shell-studio--restore-records)))
      (with-current-buffer buffer
        (unless (gethash buffer agent-shell-studio--restored-buffers)
          (setq agent-shell-studio--restored-memberships nil)
          (puthash buffer t agent-shell-studio--restored-buffers))
        (unless (member workspace-id agent-shell-studio--restored-memberships)
          (setq agent-shell-studio--restored-memberships
                (append agent-shell-studio--restored-memberships (list workspace-id)))))
      ;; A prompt sent during this restore takes precedence over the slot.
      (let ((ranks (or (gethash workspace-id agent-shell-studio--restored-shell-ranks)
                       (puthash workspace-id (make-hash-table :test #'eq :weakness 'key)
                                agent-shell-studio--restored-shell-ranks))))
        (puthash buffer (+ 1 base ordinal) ranks))
      (unless (< (gethash buffer agent-shell-studio--shell-order 0) 0)
        (puthash buffer (+ 1 base ordinal) agent-shell-studio--shell-order))
      (when (equal ordinal (plist-get record :selected-agent-ordinal))
        (puthash workspace-id buffer agent-shell-studio--restore-selected-agents)
        (puthash workspace-id buffer agent-shell-studio--last-shell)))))

(defun agent-shell-studio-remember-selections (workspaces &optional entries)
  "Remember the saved Agent and Magit selections without displaying anything.
Match WORKSPACES against ENTRIES, or collect live entries when omitted."
  (let ((live (or entries (agent-shell-studio--live-entries))))
    (dolist (id (delete-dups (mapcar (lambda (workspace)
                                       (plist-get workspace :id))
                                     workspaces)))
      (when-let* ((record (gethash id agent-shell-studio--restore-records))
                  (fields (cdr (assoc id live))))
        (let* ((directory (agent-shell-studio--terminal-directory-key
                           (or (plist-get record :selected-magit-directory)
                               (plist-get record :directory))))
               (magit (seq-find (lambda (mf)
                                  (equal (agent-shell-studio--terminal-directory-key (agent-shell-studio--git-row-checkout mf))
                                         directory))
                                (agent-shell-studio--workspace-row-magits fields)))
               (preferred (gethash id agent-shell-studio--restore-selected-agents))
               (ranks (gethash id agent-shell-studio--restored-shell-ranks))
               (agent (if (buffer-live-p preferred) preferred
                        ;; Only successful restore memberships have a saved rank.
                        (cl-loop for row in (agent-shell-studio--workspace-row-shells fields) for buf = (agent-shell-studio--shell-row-buffer row)
                                 when (and ranks (gethash buf ranks) (buffer-live-p buf)) return buf))))
          (when magit (puthash id (agent-shell-studio--git-row-buffer magit) agent-shell-studio--last-magit))
          (when agent
            (puthash id agent agent-shell-studio--restore-selected-agents)
            (puthash id agent agent-shell-studio--last-shell)))))))

(defun agent-shell-studio-restore-selection (workspaces)
  "Restore the saved Agent and Magit selections for WORKSPACES.
Activate the first workspace in saved order that has a live entry."
  (let ((manager (get-buffer-create agent-shell-studio-buffer-name)))
    (with-current-buffer manager
      (unless (derived-mode-p 'agent-shell-studio-mode) (agent-shell-studio-mode))
      (agent-shell-studio-card--refresh)
      (agent-shell-studio-remember-selections workspaces agent-shell-studio-card--entries)
      (when-let* ((record (seq-find (lambda (record)
                                     (assoc (plist-get record :id)
                                            agent-shell-studio-card--entries)) workspaces)))
        (let ((id (plist-get record :id)))
          (agent-shell-studio--select id (gethash id agent-shell-studio--restore-selected-agents) t)
          (agent-shell-studio-current-selection))))))

;;; --- Rendering -------------------------------------------------------

(defface agent-shell-studio-subtab-selected-face
  '((t :background "#343434"))
  "Legacy child fill face retained for existing customisations.
Current child selection uses `agent-shell-studio-subtab-indicator-face'."
  :group 'agent-shell-studio)

(defface agent-shell-studio-subtab-indicator-face
  '((t :inherit success :inverse-video t))
  "One-cell selection rail using the theme's highlight foreground as background."
  :group 'agent-shell-studio)

(defface agent-shell-studio-subtab-border-face
  '((t :foreground "#4a4a4a"))
  "The grey guide line along the sub-tab area's anchored side."
  :group 'agent-shell-studio)

(defvar-local agent-shell-studio--card-ended-frameless nil
  "Whether the most recently rendered card ended in the sub-tab area.
Set by `agent-shell-studio--card-rows' in the render buffer, read by
`agent-shell-studio--divider-fn': the divider directly below a
frameless ending has no card border to junction into.")

(defun agent-shell-studio--tab-bottom-row (selected width left-is-same)
  "Return the border above a tab's children as a row of WIDTH columns.
If SELECTED is non-nil, highlight the border and join it to the outer
edge.  LEFT-IS-SAME is non-nil when the sidebar is on the left."
  (let* ((face (if selected 'success 'agent-shell-studio-subtab-border-face))
         (bar (propertize (if left-is-same
                              (concat "└" (make-string (- width 2) ?─))
                            (concat (make-string (- width 2) ?─) "┘"))
                          'face face))
         (cont (propertize (if selected
                               (if left-is-same "┐" "┌")
                             "│")
                           'face 'success)))
    (list :left (if left-is-same (concat bar cont) (concat cont bar))
          :right "" :full-bleed t)))



(defun agent-shell-studio--sub-separator-row (width left-is-same buf &optional edge)
  "Return a separator of WIDTH columns tagged with BUF for mouse clicks.
LEFT-IS-SAME puts the guide on the left.  EDGE is `top' or `bottom'
for an end corner, or nil for a junction between adjacent tabs."
  (let* ((indent agent-shell-studio-subtab-indent)
         (bar (propertize (if left-is-same
                              (concat (pcase edge ('top "┌") ('bottom "└") (_ "├"))
                                      (make-string (- width indent 3) ?─))
                            (concat (make-string (- width indent 3) ?─)
                                    (pcase edge ('top "┐") ('bottom "┘") (_ "┤"))))
                          'face 'agent-shell-studio-subtab-border-face))
         (cont (propertize "│" 'face 'success))
         (pad (make-string indent ?\s))
         (str (if left-is-same
                  (concat pad bar " " cont)
                (concat cont " " bar pad))))
    (list :left (propertize str 'agent-shell-studio-shell buf)
          :right "" :full-bleed t)))

(defun agent-shell-studio--sub-row (width left-is-same selected left right
                                   &optional left-visual-len
                                   right-visual-len)
  "Return one sub-tab row of WIDTH columns containing LEFT and RIGHT.
LEFT-IS-SAME puts the guide on the left.  SELECTED highlights only the
guide cell.  LEFT-VISUAL-LEN and RIGHT-VISUAL-LEN override plain widths."
  (let* ((indent agent-shell-studio-subtab-indent)
         (body (agent-shell-studio-card--row-body
                (- width indent 5) left right left-visual-len right-visual-len))
         (pad (make-string indent ?\s))
         (cont (propertize "│" 'face 'success))
         (rail (if selected
                   (propertize " " 'face 'agent-shell-studio-subtab-indicator-face)
                 (propertize "│" 'face 'agent-shell-studio-subtab-border-face)))
         (guide (if left-is-same (concat rail " ") (concat " " rail))))
    (if left-is-same
        (concat pad guide body "  " cont)
      (concat cont "  " body guide pad))))

(defun agent-shell-studio--done-badge (face duration &optional timer-after demure)
  "The unseen-completion status as (STRING . VISUAL-LEN).
A DURATION label followed by a checkbox glyph and Done status pill
with FACE (a face attribute plist).  The duration remains outside the
pill.  nerd-icons takes :face via :inherit, which is unreliable for
anonymous plists — render the glyph faceless and layer the pill face
on top instead.  The glyph advances by a fractional character width,
so the complete cell is wrapped by
`agent-shell-studio--right-align' and VISUAL-LEN declares its
on-screen columns.  With TIMER-AFTER, put the duration after the pill
and omit the leading alignment shim so left-aligned pills share an edge.
With DEMURE, keep the same glyph and its font but use FACE without pill
padding; the caller supplies a foreground-only face.  A trailing fractional
space keeps left-aligned Demure text on the character grid."
  (let* ((glyph (agent-shell-studio--activity-icon
                 "nf-md-checkbox_marked_circle" "✓" nil))
         (duration-label (agent-shell-studio-agent--duration-label duration))
         (label (agent-shell-studio-agent--status-label "Ready" t))
         (content (concat glyph " " label))
         (badge (if demure
                    (progn (add-face-text-property 0 (length content) face nil content)
                           content)
                  (agent-shell-studio--jump-badge
                   content face agent-shell-studio-card-status-pill-width)))
         (text (if timer-after
                   (concat badge (when duration-label (concat " " duration-label)))
                 (concat (when duration-label (concat duration-label " ")) badge))))
    (cond
     ((not timer-after) (agent-shell-studio--right-align text))
     ((not demure)
      (cons text (+ agent-shell-studio-card-status-pill-width
                    (if duration-label (1+ (length duration-label)) 0))))
     ((and (display-graphic-p) (fboundp 'string-pixel-width))
      (let* ((pixels (string-pixel-width text))
             (columns (ceiling pixels (frame-char-width)))
             (remainder (- (* columns (frame-char-width)) pixels)))
        (cons (concat text (propertize " " 'display `(space :width (,remainder))))
              columns)))
     (t (cons text (string-width text))))))

(defun agent-shell-studio--subtab-content-specs (shell-fields &optional width)
  "Content lines for one shell sub-tab as (LEFT RIGHT LVL RVL).
Four lines: title with optional session ID, checkout | pending permissions,
context usage | status, icon + model | mode.
Title, selection and permission state never change the row count.  Status
turns into the unseen-completion \"Done\" label while DONE is set and
the shell is still Ready.  LVL and RVL declare a side's on-screen
columns when display properties make them differ from the character
count; nil sides count their characters.  WIDTH, when supplied, lets
the agent-left preview shorten context text before clipping the state.
SHELL-FIELDS is the record returned by `agent-shell-studio--shell-fields'."
  (let* ((buf    (agent-shell-studio--shell-row-buffer shell-fields))
         (status (agent-shell-studio--shell-row-status shell-fields))
         (mode   (agent-shell-studio-card--single-line (agent-shell-studio--shell-row-mode shell-fields)))
         (model  (agent-shell-studio-card--single-line (agent-shell-studio--shell-row-model shell-fields)))
         (perms  (agent-shell-studio--shell-row-permissions shell-fields))
         (display (agent-shell-studio--shell-row-display shell-fields))
         (id (and (car display) (agent-shell-studio-card--single-line (car display))))
         (label (if display (cdr display) (agent-shell-studio--shell-row-label shell-fields)))
         (title (and (stringp label) (not (string-blank-p label))
                     (agent-shell-studio-card--single-line label)))
         (title-text
          (if id
              (concat (propertize (concat "#" id) 'face 'font-lock-constant-face
                                  'help-echo (concat "Session ID: " id))
                      (when title (concat " " title)))
            (or title "")))
         (done   (agent-shell-studio--shell-row-done shell-fields))
         (duration (agent-shell-studio--shell-row-duration shell-fields))
         (agent-left (eq (agent-shell-studio--status-style-setting :agent-side) 'left))
         (demure (eq (agent-shell-studio--status-style-setting :agent-tone) 'demure))
         (icon-cell (agent-shell-studio-agent--agent-icon buf))
         (icon (and (> (cdr icon-cell) 0) (car icon-cell)))
         (context (agent-shell-studio--shell-row-usage shell-fields))
         (status-raw (substring-no-properties status))
         (status-face (get-text-property 0 'face status))
         (status-color (face-foreground status-face nil t))
         (badge-face (agent-shell-studio--status-pill-face status-color 'agent))
         (duration-label (agent-shell-studio-agent--duration-label duration))
         (done-p (and done (string= status-raw "Ready")))
         ;; An unseen background completion replaces the pill until
         ;; the chat is opened.  Done only ever masks Ready — a shell
         ;; killed or put back to work meanwhile shows its real state.
         (badge-cell (cond
                      (done-p (agent-shell-studio--done-badge
                               (if demure (if status-color (list :foreground status-color)
                                            '(:inherit default)) badge-face)
                               duration agent-left demure))
                      (demure
                       (let ((text (concat (when (and duration-label (not agent-left))
                                             (concat duration-label " "))
                                           (agent-shell-studio--demure-status
                                            (agent-shell-studio-agent--status-label status done-p) status-color)
                                           (when (and duration-label agent-left)
                                             (concat " " duration-label)))))
                         (cons text (string-width text))))
                      (t (cons (concat (when (and duration-label (not agent-left))
                                       (concat duration-label " "))
                                     (agent-shell-studio-card--status-pill
                                      (agent-shell-studio-agent--status-label status)
                                      badge-face)
                                     (when (and duration-label agent-left)
                                       (concat " " duration-label)))
                             nil))))
         (mode-str (if (string= mode "-") "" mode))
         (perms-str (unless (string= (substring-no-properties perms) "-")
                      (let ((text (concat "Review (" perms ")")))
                        (if demure (agent-shell-studio--demure-status text "#ce9178")
                          (agent-shell-studio-card--status-pill
                           text '(:foreground "black" :background "#ce9178"))))))
         (checkout-label
          (if (buffer-live-p buf)
              (agent-shell-studio--checkout-label
               (agent-shell-studio--checkout buf)
               (and width (max 1 (- width agent-shell-studio-subtab-indent 6
                                     (string-width (or perms-str ""))))))
            "")))
    (append
     (list (list title-text "" (and id (string-width title-text))))
     (list
     (list (propertize (agent-shell-studio-card--single-line checkout-label)
                       'face 'font-lock-string-face)
           (or perms-str ""))
     ;; Context usage and status, right above the mode.
     (if agent-left
         (let* ((available (and width
                                (max 0 (- width agent-shell-studio-subtab-indent 6
                                          (or (cdr badge-cell)
                                              (string-width (car badge-cell)))))))
                (context (if available
                             (if (zerop available) ""
                               (truncate-string-to-width
                                (or context "") available nil nil "…"))
                           (or context ""))))
           (list (car badge-cell) context (cdr badge-cell) nil))
       (list (or context "") (car badge-cell) nil (cdr badge-cell)))
     ;; Agent icon, model, and mode.
     (list (concat (or icon "") (when icon " ")
                   (propertize model 'face 'font-lock-negation-char-face))
           (propertize mode-str 'face 'font-lock-type-face)
           (+ (cdr icon-cell) (if icon 1 0) (string-width model)))))))

(defun agent-shell-studio--sub-rows-for-shell (shell-fields selected width
                                              left-is-same)
  "Return four rows of WIDTH columns for the shell in SHELL-FIELDS.
LEFT-IS-SAME puts the guide on the left; SELECTED highlights it.
Each row carries the shell buffer for mouse selection."
  (let ((buf (agent-shell-studio--shell-row-buffer shell-fields))
        (agent-shell-studio-subtab-indent
         (agent-shell-studio--shell-indent
          (agent-shell-studio--shell-row-depth shell-fields) width)))
    (mapcar
     (lambda (line)
       (list :left (propertize (agent-shell-studio--sub-row
                                width left-is-same selected
                                (nth 0 line) (nth 1 line) (nth 2 line)
                                (nth 3 line))
                               'agent-shell-studio-shell buf)
             :right "" :full-bleed t))
     (agent-shell-studio--subtab-content-specs shell-fields width))))

(defun agent-shell-studio--divider-fn (kind upper-active lower-active
                                      manager-side width)
  "Insert a divider of KIND and WIDTH for a sidebar on MANAGER-SIDE.
UPPER-ACTIVE and LOWER-ACTIVE indicate which adjacent card is selected.
Below a frameless child area, draw the next top border or a tail row
instead of joining the two card borders."
  (if (not (and agent-shell-studio--card-ended-frameless
                (memq kind '(between bottom))))
      (agent-shell-studio-card--render-card-divider kind upper-active lower-active
                                         manager-side width)
    (pcase kind
      ('bottom
       (insert (agent-shell-studio-card--make-tail-row manager-side width) "\n"))
      ('between
       (let* ((left-is-same (eq manager-side 'left))
              (face (if lower-active 'success
                      'agent-shell-studio-subtab-border-face))
              (corner (if left-is-same "┌" "┐"))
              (bar (propertize
                    (if left-is-same
                        (concat corner (make-string (- width 2) ?─))
                      (concat (make-string (- width 2) ?─) corner))
                    'face face))
              (cont (propertize (if lower-active
                                    (if left-is-same "┘" "└")
                                  "│")
                                'face 'success)))
         (insert (if left-is-same (concat bar cont) (concat cont bar))
                 "\n"))))))

(declare-function nerd-icons-faicon "nerd-icons")
(declare-function nerd-icons-mdicon "nerd-icons")
(declare-function nerd-icons-octicon "nerd-icons")

(defun agent-shell-studio--activity-icon (name fallback face)
  "Nerd icon NAME with FACE, or FALLBACK text outside GUI/nerd-icons.
Dispatches on NAME's set prefix (nf-fa-, nf-md-, nf-oct-) and falls
back on any error, so an icon missing from the installed nerd-icons
version can never break rendering."
  (let ((fn (cond ((string-prefix-p "nf-md-" name) 'nerd-icons-mdicon)
                  ((string-prefix-p "nf-oct-" name) 'nerd-icons-octicon)
                  (t 'nerd-icons-faicon))))
    (or (and (display-graphic-p)
             (fboundp fn)
             (ignore-errors (funcall fn name :face face)))
        (propertize fallback 'face face))))

(defun agent-shell-studio--activity-summary (shells)
  "Activity glyphs for a collapsed tab's SHELLS, as a plain string.
A leading done segment counts shells that finished working while
hidden (an unseen-update marker, cleared on display), then one
\"ICON COUNT\" segment per agent in a non-Ready state — working,
waiting (paused), killed, anything else — followed by one for agents
with pending permission approvals (counting agents, not approvals).
States always come before permissions; zero-count segments are
omitted.  Pixel-exact alignment of the result is
`agent-shell-studio--right-align's job."
  (let ((done 0) (working 0) (waiting 0) (killed 0) (other 0) (approvals 0)
        parts)
    (dolist (sf shells)
      (pcase (substring-no-properties (agent-shell-studio--shell-row-status sf))
        ("Ready")
        ("Working" (setq working (1+ working)))
        ("Waiting" (setq waiting (1+ waiting)))
        ("Killed"  (setq killed (1+ killed)))
        (_         (setq other (1+ other))))
      (when (agent-shell-studio--shell-row-done sf)
        (setq done (1+ done)))
      (unless (string= (substring-no-properties (agent-shell-studio--shell-row-permissions sf)) "-")
        (setq approvals (1+ approvals))))
    (cl-flet ((seg (count icon fallback face)
                (when (> count 0)
                  (push (concat (agent-shell-studio--activity-icon
                                 icon fallback face)
                                " "
                                (propertize (number-to-string count)
                                            'face face))
                        parts))))
      ;; Pushed in reverse display order: permissions last, states in
      ;; the middle, unseen completions first.
      (seg approvals "nf-fa-bell" "!" '(:foreground "#ce9178"))
      (seg other     "nf-fa-question_circle" "?" 'font-lock-comment-face)
      (seg killed    "nf-fa-stop" "■" 'error)
      (seg waiting   "nf-fa-pause" "‖" 'font-lock-keyword-face)
      (seg working   "nf-fa-play" "▶" 'warning)
      (seg done      "nf-md-checkbox_marked_circle" "✓" 'success))
    (mapconcat #'identity parts " ")))

(defun agent-shell-studio--right-align (str)
  "Pixel-align STR to the row's right content edge, as (WRAPPED . COLS).
Nerd glyphs advance by fractional character widths, so char-count
right-alignment drifts off the grid; a stretch space with `:align-to'
pins the string's right edge to the exact column instead.  The offset
must be an integer pixel count in parens — the spec evaluator ignores
fractional column offsets.  COLS is the value to declare as the row's
`:right-visual-len'."
  (if (or (string-empty-p str)
          (not (and (display-graphic-p) (fboundp 'string-pixel-width))))
      (cons str (string-width str))
    ;; Declare ceiling(width)+1 columns and prepend a fixed-pixel shim
    ;; space that absorbs the fractional remainder, so shim + STR
    ;; occupy exactly the declared columns.  A static width needs no
    ;; window anchors — `:align-to' arithmetic proved unreliable here.
    (let* ((cw (frame-char-width))
           (str-px (string-pixel-width str))
           (declared (1+ (ceiling (/ (float str-px) cw))))
           (shim-px (- (* declared cw) str-px)))
      (cons (concat (propertize " " 'display `(space :width (,shim-px)))
                    str)
            declared))))

(defun agent-shell-studio--agent-kind-summary (shells)
  "Per-kind agent icons with counts for SHELLS, as (STRING . VISUAL-LEN).
One \"ICON COUNT\" segment per distinct agent kind, in the kinds'
first-appearance order down the sub-tabs.  Outside GUI the kind's
name stands in for its icon.  VISUAL-LEN accounts for the icons'
two-cell images."
  (let (kinds)
    (dolist (sf shells)
      (let* ((buf (agent-shell-studio--shell-row-buffer sf))
             (name (agent-shell-studio--agent-name buf))
             (name (if (string-empty-p name) "?" name))
             (hit (assoc name kinds)))
        (if hit
            (setf (nth 2 hit) (1+ (nth 2 hit)))
          (push (list name (agent-shell-studio-agent--agent-icon buf) 1)
                kinds))))
    (let ((vlen 0) parts)
      (pcase-dolist (`(,name ,icon-cell ,count) (nreverse kinds))
        (let ((label (if (> (cdr icon-cell) 0)
                         (car icon-cell)
                       (propertize name 'face 'font-lock-comment-face)))
              (label-len (if (> (cdr icon-cell) 0)
                             (cdr icon-cell)
                           (string-width name)))
              (num (number-to-string count)))
          (push (concat label " " num) parts)
          (setq vlen (+ vlen label-len 1 (length num)))))
      (when (cdr parts)
        (setq vlen (+ vlen (1- (length parts)))))
      (cons (mapconcat #'identity (nreverse parts) " ") vlen))))

(defun agent-shell-studio--git-header-rows (dir fields inner-width _expanded)
  "Return three Git rows for DIR from FIELDS, within INNER-WIDTH columns.
The rows show the checkout path, status and counts, then the branch.
Only the second row follows the Git status alignment setting."
  (let* ((mbuf (agent-shell-studio--git-row-buffer fields))
         (branch (if mbuf (agent-shell-studio--git-row-branch fields)
                   (if (agent-shell-studio--virtual-workspace-p dir)
                       "(virtual workspace)" "(no magit)")))
         (status-text (agent-shell-studio--git-row-status fields))
         (status-face (agent-shell-studio--git-row-face fields))
         (ahead-behind (agent-shell-studio--git-row-divergence fields))
         (folder (agent-shell-studio--folder-icon 'font-lock-keyword-face))
         (folder-width (if folder 3 0))
         (icon (and mbuf (agent-shell-studio-git--git-icon)))
         (branch-icon-width (if icon 3 0))
         (git-left (eq (agent-shell-studio--status-style-setting :git-side) 'left))
         (badge (if mbuf
                    (let ((color (face-foreground status-face nil t)))
                      (if (eq (agent-shell-studio--status-style-setting :git-tone) 'demure)
                          (agent-shell-studio--demure-status status-text color)
                        (agent-shell-studio-card--status-pill
                         status-text (agent-shell-studio--status-pill-face color 'git))))
                  ""))
         (badge (truncate-string-to-width badge (max 1 (1- inner-width)) nil nil "…"))
         (badge-width (string-width badge))
         (ahead-width (max 0 (- inner-width badge-width 1)))
         (ahead (if (and mbuf (> ahead-width 0))
                    (truncate-string-to-width (or ahead-behind "") ahead-width nil nil "…")
                  ""))
         (path-width (max 1 (- inner-width folder-width 1)))
         (path-display (agent-shell-studio-card--single-line
                        (agent-shell-studio--checkout-label dir path-width)))
         (branch-display (truncate-string-to-width
                          (agent-shell-studio-card--single-line branch)
                          (max 1 (- inner-width branch-icon-width 1)) nil nil "…")))
    (list
     (list :left (concat (when folder (concat folder " "))
                        (propertize path-display 'face 'font-lock-string-face))
           :left-visual-len (+ folder-width (string-width path-display))
           :right "")
     (list :left (if git-left badge ahead)
           :left-visual-len (if git-left badge-width (string-width ahead))
           :right (if git-left ahead badge)
           :right-visual-len (if git-left (string-width ahead) badge-width))
     (list :left (concat (when icon (concat icon " "))
                        (propertize branch-display 'face
                                    (if mbuf 'success 'font-lock-comment-face)))
           :left-visual-len (+ branch-icon-width (string-width branch-display))
           :right ""))))

(defun agent-shell-studio--header-rows (dir fields inner-width _expanded)
  "Return the two header rows for DIR from FIELDS, given INNER-WIDTH.
Show the workspace label and checkout count above agent and activity counts."
  (let* ((shells (agent-shell-studio--workspace-row-shells fields))
         (title (gethash dir agent-shell-studio--titles))
         (path (agent-shell-studio-card--single-line (agent-shell-studio--workspace-label dir)))
         (folder (agent-shell-studio--folder-icon 'font-lock-keyword-face))
         (icon (agent-shell-studio-git--git-icon))
         (checkouts (agent-shell-studio--workspace-row-checkouts fields))
         (count (length (seq-filter #'agent-shell-studio-repository-context checkouts)))
         (git (if (> count 0) (format "%s %d" (or icon "Git") count) ""))
         (kinds (agent-shell-studio--agent-kind-summary shells))
         (activity (agent-shell-studio--right-align (agent-shell-studio--activity-summary shells)))
         (path-width (max 1 (- inner-width (string-width git) (if folder 4 1))))
         (display-path (cond
                        (title (truncate-string-to-width path path-width nil nil "…"))
                        ((> (string-width path) path-width)
                           (concat "…" (truncate-string-to-width path (string-width path)
                                                                 (max 0 (- (string-width path) (1- path-width))))))
                        (t path))))
    (list (list :left (concat (when folder (concat folder " "))
                              (propertize display-path 'face 'font-lock-string-face 'help-echo dir))
                :left-visual-len (+ (if folder 3 0) (string-width display-path))
                :right git :right-visual-len (if (> count 0) (+ (if icon 3 4) (length (number-to-string count))) 0))
          (list :left (car kinds) :left-visual-len (cdr kinds)
                :right (car activity) :right-visual-len (cdr activity)))))

(defun agent-shell-studio--sub-rows-for-magit (fields selected width left-is-same &optional directory)
  "Render the Git child in FIELDS as three rows of WIDTH columns.
Use DIRECTORY when FIELDS has no checkout path.  LEFT-IS-SAME puts the
guide on the left; SELECTED highlights it."
  (let ((buffer (agent-shell-studio--git-row-buffer fields))
        (rows (agent-shell-studio--git-header-rows (or (agent-shell-studio--git-row-checkout fields) directory "") fields
                                                  (- width agent-shell-studio-subtab-indent 5) t)))
    (mapcar (lambda (row)
              (list :left (propertize
                           (agent-shell-studio--sub-row width left-is-same selected
                            (or (plist-get row :left) "") (or (plist-get row :right) "")
                            (plist-get row :left-visual-len) (plist-get row :right-visual-len))
                           'agent-shell-studio-magit buffer)
                    :right "" :full-bleed t)) rows)))

(defun agent-shell-studio--group-row (label width left-is-same)
  "Return a group heading of WIDTH columns with LABEL at the guide edge.
LEFT-IS-SAME puts the label on the left and the divider on the right."
  (let* ((indent agent-shell-studio-subtab-indent)
         (label (propertize (truncate-string-to-width label (max 0 (- width indent 2)))
                            'face 'default))
         (pad (make-string indent ?\s))
         (space (make-string (max 0 (- width indent (string-width label) 1)) ?\s))
         (divider (propertize "│" 'face 'success)))
    (list :left (propertize (if left-is-same
                                (concat pad label space divider)
                              (concat divider space label pad))
                            'agent-shell-studio-group-label t)
          :right "" :full-bleed t)))

(defun agent-shell-studio--child-separator (width left-is-same &optional edge)
  "Return a nonselectable child separator of WIDTH columns.
LEFT-IS-SAME puts the guide on the left.  EDGE is `top' or `bottom' at
a group boundary, or nil between siblings."
  (let* ((row (agent-shell-studio--sub-separator-row width left-is-same nil edge))
         (text (plist-get row :left)))
    (put-text-property 0 (length text) 'agent-shell-studio-group-label t text)
    row))

(defun agent-shell-studio--shell-indent (depth width)
  "Return the indentation for shell DEPTH within the available WIDTH."
  (min (+ agent-shell-studio-subtab-indent (* 2 depth))
       (max agent-shell-studio-subtab-indent (- width 8))))

(defun agent-shell-studio--shell-separators (fields next width left-is-same)
  "Close shell FIELDS and lead into NEXT, within WIDTH on LEFT-IS-SAME.
Each tab closes before its children.  A change of indentation joins the
current bottom and next top on one shared line; the last tab has only its
own bottom border.  The continuous panel border keeps its column."
  (let* ((indent (agent-shell-studio--shell-indent
                  (agent-shell-studio--shell-row-depth fields) width))
         (next-indent (if next (agent-shell-studio--shell-indent
                                (agent-shell-studio--shell-row-depth next) width)
                        indent))
         (agent-shell-studio-subtab-indent (min indent next-indent))
         (row (agent-shell-studio--child-separator
               width left-is-same (cond ((or (null next) (< indent next-indent)) 'bottom)
                                        ((> indent next-indent) 'top)))))
    (unless (= indent next-indent)
      (let* ((text (plist-get row :left))
             (junction (if left-is-same (max indent next-indent)
                         (- width (max indent next-indent) 1))))
        (setf (plist-get row :left)
              (concat (substring text 0 junction)
                      (apply #'propertize (if (< indent next-indent) "┬" "┴")
                             (text-properties-at junction text))
                      (substring text (1+ junction))))))
    (list row)))

(defun agent-shell-studio--card-rows (dir fields inner-width)
  "Build card rows for workspace DIR from FIELDS using INNER-WIDTH.
Below the header, show separate Agent and Git groups when expanded."
  (let* ((agent-shell-studio--workspace-context dir)
         (width (+ inner-width 4))
         (agent-shell-studio-subtab-indent (max 0 (min agent-shell-studio-subtab-indent (- width 6))))
         (left-is-same (not (eq (and agent-shell-studio-card--spec (agent-shell-studio-card-spec-side agent-shell-studio-card--spec)) 'right)))
         (shells (agent-shell-studio--workspace-row-shells fields)) (magits (agent-shell-studio--workspace-row-magits fields))
         (selected-p (equal dir agent-shell-studio-card--selected-id))
         (agent (when selected-p (or (agent-shell-studio--workspace-row-selected-shell fields)
                                     (agent-shell-studio--remembered-shell dir (mapcar #'agent-shell-studio--shell-row-buffer shells))
                                     (and shells (agent-shell-studio--shell-row-buffer (car shells))))))
         (git (when selected-p (or (gethash dir agent-shell-studio--last-magit)
                                   (and magits (agent-shell-studio--git-row-buffer (car magits))))))
         (expanded (and (or shells magits) (or (not agent-shell-studio-collapse-others) selected-p))))
    (setq agent-shell-studio--card-ended-frameless (and expanded t))
    (append
     (agent-shell-studio--header-rows dir fields inner-width expanded)
     (when expanded
       (append
        (list (agent-shell-studio--tab-bottom-row selected-p width left-is-same))
        (when shells
          (append
           (list (agent-shell-studio--group-row "Agent sessions" width left-is-same)
                 (agent-shell-studio--child-separator width left-is-same 'top))
           (cl-loop for (sf . rest) on shells
                    for selected = (eq (agent-shell-studio--shell-row-buffer sf) agent)
                    append (agent-shell-studio--sub-rows-for-shell sf selected width left-is-same)
                    append (agent-shell-studio--shell-separators
                            sf (car rest) width left-is-same))))
        (when magits
          (append
           (list (agent-shell-studio--group-row "Git worktrees" width left-is-same)
                 (agent-shell-studio--child-separator width left-is-same 'top))
           (cl-loop for (mf . rest) on magits
                    for selected = (eq (agent-shell-studio--git-row-buffer mf) git)
                    append (agent-shell-studio--sub-rows-for-magit mf selected width left-is-same dir)
                    collect (agent-shell-studio--child-separator width left-is-same
                              (unless rest 'bottom))))))))))

;;; --- Refresh -------------------------------------------------------

(defun agent-shell-studio-preview-status-style (style)
  "Preview status presentation STYLE in the workspace sidebar.
This does not change the layout or the jump table.
The next `agent-shell-studio-state-save' includes STYLE in the saved slot."
  (interactive
   (let ((completion-extra-properties
          (list :annotation-function
                (lambda (name)
                  (concat "  " (cdr (assq (intern-soft name)
                                         agent-shell-studio--status-styles)))))))
     (list (intern (completing-read
                    "Status style: "
                    (mapcar (lambda (entry) (symbol-name (car entry)))
                            agent-shell-studio--status-styles)
                    nil t nil nil (symbol-name agent-shell-studio-status-style))))))
  (unless (assq style agent-shell-studio--status-styles)
    (user-error "Unknown status style: %s" style))
  (setq agent-shell-studio-status-style style)
  (when-let* ((buffer (agent-shell-studio--buffer)))
    (with-current-buffer buffer
      ;; Style is presentation-only, outside the entry/cache keys.
      (setq agent-shell-studio-card--cards-cache nil
            agent-shell-studio-card--last-rendered-key nil)
      (agent-shell-studio-card--render)
      (agent-shell-studio--position-at-navigation)))
  (message "Status style: %s — %s" style
           (cdr (assq style agent-shell-studio--status-styles))))

(defun agent-shell-studio-cycle-status-style (&optional choose)
  "Cycle status presentation presets, or with CHOOSE prompt for one.
The selected style is included when saving workspace state."
  (interactive "P")
  (if choose
      (call-interactively #'agent-shell-studio-preview-status-style)
    (let* ((styles (mapcar #'car agent-shell-studio--status-styles))
           (next (or (cadr (memq agent-shell-studio-status-style styles))
                     (car styles))))
      (agent-shell-studio-preview-status-style next))))

(defun agent-shell-studio-refresh-full ()
  "Refresh the sidebar, including cached Git data and rendered rows."
  (interactive)
  (clrhash agent-shell-studio--magit-fields-cache)
  (agent-shell-studio-repository-clear-cache)
  (when-let* ((panel (agent-shell-studio--buffer)))
    (with-current-buffer panel (setq agent-shell-studio-card--cards-cache nil)))
  (agent-shell-studio-refresh))

(defun agent-shell-studio-refresh ()
  "Refresh the manager — diff-based; no-op when nothing changed."
  (interactive)
  (when-let* ((buffer (agent-shell-studio--buffer)))
    (with-current-buffer buffer
      (agent-shell-studio-card--refresh)
      ;; `agent-shell-studio-card--ensure-selected' may have just picked a card
      ;; whose fields were built before it was selected (fresh panel,
      ;; vanished selection) — rebuild entries so SELECTED-P and the
      ;; sub-tab area match the selection immediately.
      (when-let* ((entry (assoc agent-shell-studio-card--selected-id
                                agent-shell-studio-card--entries))
                  ((not (agent-shell-studio--workspace-row-selected-p (cdr entry)))))
        (agent-shell-studio--resync))
      (agent-shell-studio--reconcile-dead-checkouts)
      (agent-shell-studio--position-at-navigation))))

;;; --- Selection / navigation ----------------------------------------

(defvar-local agent-shell-studio--selection-frame nil
  "Frame that last chose the shared sidebar's active workspace.")

(defun agent-shell-studio--resync ()
  "Recompute entries (picking up the new sub-selection) and re-render.
Equivalent to `agent-shell-studio-card--refresh' minus auto-select, scrolling
the current navigation target into view."
  (when agent-shell-studio-card--spec
    (let ((new (funcall (agent-shell-studio-card-spec-entries-fn agent-shell-studio-card--spec))))
      (unless (equal new agent-shell-studio-card--entries)
        (setq agent-shell-studio-card--cards-cache nil))
      (setq agent-shell-studio-card--entries new)
      (agent-shell-studio--show-navigation))))

(defun agent-shell-studio--apply-layout (workspace-id shell &optional context)
  "Apply the layout for WORKSPACE-ID with SHELL as the Agent selection.
Use already-resolved CONTEXT if supplied.  Retain the views of
unchanged panes and restore focus when possible."
  (when workspace-id
    (let* ((context (or context (agent-shell-studio--selection-context workspace-id shell)))
           (layout (agent-shell-studio--effective-layout workspace-id
                     (plist-get context :directory) (plist-get context :agent-buffer)))
           (orig-window (selected-window))
           (orig-role (window-parameter orig-window 'agent-shell-studio-layout-role))
           (views (mapcar (lambda (window)
                            (list (window-parameter window 'agent-shell-studio-layout-role)
                                  (window-buffer window) (window-point window)
                                  (window-start window) (window-hscroll window)))
                          (window-list nil 'no-minibuf)))
           (agent-shell-studio--selecting t))
      (when (plist-get context :directory)
        (save-current-buffer
          (agent-shell-studio-state--apply-context context :layout layout)
          (dolist (view views)
            (when-let* (((car view))
                        (window (agent-shell-studio-state--layout-window-for-role (car view)))
                        ((eq (window-buffer window) (nth 1 view))))
              (set-window-point window (nth 2 view))
              (set-window-start window (nth 3 view) t)
              (set-window-hscroll window (nth 4 view))))
          (cond ((and orig-role (agent-shell-studio-state--layout-window-for-role orig-role))
                 (select-window (agent-shell-studio-state--layout-window-for-role orig-role)))
                ((window-live-p orig-window) (select-window orig-window))))))))

(defun agent-shell-studio--replace-pane-buffer (window buffer)
  "Show BUFFER in WINDOW without changing its dedication or focus."
  (unless (eq buffer (window-buffer window))
    (let ((dedicated (window-dedicated-p window)))
      (unwind-protect
          (progn (set-window-dedicated-p window nil) (set-window-buffer window buffer))
        (set-window-dedicated-p window dedicated)))))

(defun agent-shell-studio--reconcile-pane (role buffer)
  "Update an existing ROLE pane to BUFFER, or collapse it if unavailable."
  (when-let* ((window (agent-shell-studio-state--layout-window-for-role role)))
    (cond ((buffer-live-p buffer) (agent-shell-studio--replace-pane-buffer window buffer))
          ((eq window (window-main-window))
           (set-window-parameter window 'agent-shell-studio-layout-role nil)
           (set-window-dedicated-p window nil)
           (set-window-buffer window (get-buffer-create " *Workspace Empty*")))
          (t (delete-window window)))))

(defun agent-shell-studio--reconcile-dead-checkouts ()
  "After collection, repair visible panes whose frame's selected Magit died."
  (dolist (frame (frame-list))
    (let* ((selection (frame-parameter frame 'agent-shell-studio-selection))
           (previous (plist-get selection :magit-buffer)))
      (when (and previous (not (buffer-live-p previous)))
        (let* ((id (plist-get selection :workspace-id))
               (git (agent-shell-studio--default-magit agent-shell-studio-card--entries id))
               (directory (if git (agent-shell-studio--checkout git) (plist-get selection :directory)))
               (agent-shell-studio--selecting t))
          (with-selected-frame frame
            (agent-shell-studio--reconcile-pane :magit git)
            (when (agent-shell-studio-state--layout-window-for-role :terminal)
              (agent-shell-studio--reconcile-pane
               :terminal (and directory (agent-shell-studio-terminal-for-directory directory)))))
          (set-frame-parameter frame 'agent-shell-studio-selection
                               (plist-put selection :magit-buffer git)))))))

(defun agent-shell-studio--sync-terminal (id agent)
  "Update the terminal pane for workspace ID and selected AGENT.
Use the selected Magit checkout's existing terminal without creating
one or changing the user's hidden-role preference."
  (let* ((context (agent-shell-studio--selection-context id agent))
         (layout (agent-shell-studio--effective-layout id (plist-get context :directory) agent))
         (window (agent-shell-studio-state--layout-window-for-role :terminal))
         (buffer (and (agent-shell-studio-state--layout-has-leaf-p layout :terminal)
                      (not (memq :terminal (agent-shell-studio-state-hidden-roles id)))
                      (agent-shell-studio--role-buffer :terminal context))))
    (cond
     ((and window (buffer-live-p buffer))
      (agent-shell-studio--replace-pane-buffer window buffer))
     ((or window (buffer-live-p buffer)) (agent-shell-studio--apply-layout id agent)))))

(defconst agent-shell-studio--default-layout-choice "Use default (inherit)"
  "Completion label that clears a workspace layout override.")

(defun agent-shell-studio--read-layout ()
  "Read a default-inheritance or named-preset layout choice."
  (let* ((manager (or (agent-shell-studio--buffer)
                      (user-error "No workspace selected")))
         (workspace-id
          (with-current-buffer manager
            (agent-shell-studio--require-active-workspace)
            (plist-get (agent-shell-studio-current-selection) :workspace-id)))
         (current (and workspace-id
                       (gethash workspace-id
                                agent-shell-studio--layout-overrides)))
         (names (mapcar #'car agent-shell-studio-state-layout-presets))
         (choices (cons agent-shell-studio--default-layout-choice names))
         (default (if (member current names)
                      current
                    agent-shell-studio--default-layout-choice)))
    (completing-read "Tab layout: " choices nil t nil nil default)))

;;;###autoload
(defun agent-shell-studio-set-layout (layout)
  "Set the selected top-level workspace's LAYOUT preset.
LAYOUT is a preset name.  The keyword `:default', nil, or the
interactive `Use default (inherit)' choice removes the override.
All Agent Shell subtabs under the workspace share this setting."
  (interactive (list (agent-shell-studio--read-layout)))
  (when (or (null layout)
            (equal layout agent-shell-studio--default-layout-choice))
    (setq layout :default))
  (unless (or (eq layout :default)
              (agent-shell-studio--layout-preset layout))
    (user-error "Unknown agent-shell-studio-state layout preset: %s" layout))
  (let ((manager (or (agent-shell-studio--buffer)
                     (user-error "No workspace selected"))))
    (with-current-buffer manager
      (agent-shell-studio--require-active-workspace)
      (unless agent-shell-studio-card--entries
        (agent-shell-studio-card--refresh))
      (let* ((context (agent-shell-studio-current-selection))
             (workspace-id (or (plist-get context :workspace-id)
                               (user-error "No workspace selected")))
             (shell (plist-get context :agent-buffer)))
        (if (eq layout :default)
            (remhash workspace-id agent-shell-studio--layout-overrides)
          (puthash workspace-id layout
                   agent-shell-studio--layout-overrides))
        ;; The selected ID did not change, so `agent-shell-studio--select'
        ;; would intentionally skip layout application.  Apply the new
        ;; effective layout directly.
        (agent-shell-studio--apply-layout workspace-id shell context)
        (message "Workspace %s layout → %s"
                 (agent-shell-studio--workspace-label workspace-id)
                 (if (eq layout :default)
                     "default (inherit)"
                   layout))))))

(defun agent-shell-studio--select (dir shell &optional skip-layout)
  "Select DIR and an Agent or Magit child SHELL, independently.
Family switches apply a full layout; child switches replace only their
existing tagged role window.  SKIP-LAYOUT updates selection state only."
  (let* ((dir (agent-shell-studio--family-id dir))
         (frame-selection (frame-parameter nil 'agent-shell-studio-selection))
         (frame-id (plist-get frame-selection :workspace-id))
         (frame-agent (plist-get frame-selection :agent-buffer))
         (family-changed (not (equal (if (assoc frame-id agent-shell-studio-card--entries)
                                         frame-id agent-shell-studio-card--selected-id) dir)))
         (git-p (agent-shell-studio--magit-child-p shell))
         (agent (if git-p
                    (or (and (equal frame-id dir) (buffer-live-p frame-agent) frame-agent)
                        (and (not family-changed) (equal dir agent-shell-studio-card--selected-id)
                             agent-shell-studio--selected-shell)
                        (agent-shell-studio--default-shell agent-shell-studio-card--entries dir))
                  (or shell (agent-shell-studio--default-shell agent-shell-studio-card--entries dir))))
         (role (if git-p :magit :agent-shell))
         (agent-shell-studio--selecting t))
    (when agent (puthash dir agent agent-shell-studio--last-shell))
    (when git-p (puthash dir shell agent-shell-studio--last-magit))
    (setq agent-shell-studio--selection-frame (selected-frame)
          agent-shell-studio-card--selected-id dir agent-shell-studio--selected-shell agent
          agent-shell-studio--navigation-id dir
          agent-shell-studio--navigation-role role
          agent-shell-studio--navigation-child (or shell agent
                                                   (agent-shell-studio--default-magit agent-shell-studio-card--entries dir)))
    (unless skip-layout
      (if family-changed (agent-shell-studio--apply-layout dir agent)
        ;; A refresh may already have remembered a fallback while the
        ;; actual pane still shows scratch after its previous buffer died.
        (when-let* (shell (window (agent-shell-studio-state--layout-window-for-role role)))
          (agent-shell-studio--replace-pane-buffer window shell))
        (when git-p (agent-shell-studio--sync-terminal dir agent))))
    (cond ((equal dir frame-id)
           (setf (plist-get frame-selection :agent-buffer) agent)
           (when git-p (setf (plist-get frame-selection :magit-buffer) shell)))
          ((and skip-layout frame-id)
           ;; A selection-only restore need not describe the previous layout.
           (set-frame-parameter nil 'agent-shell-studio-selection nil)))
    ;; Git-only selection must not acknowledge an undisplayed Agent.
    (when (and agent (or (and shell (not git-p))
                         (and (buffer-live-p agent) (get-buffer-window agent t))))
      (remhash agent agent-shell-studio--unseen-done))
    (agent-shell-studio--resync)))

(defun agent-shell-studio--navigation-target ()
  "Return the browsing target as (WORKSPACE-ID . CHILD), or nil.
Recover missing family or child cursors without activating a layout."
  (let* ((id (if (eq agent-shell-studio--navigation-level 'shells)
                 agent-shell-studio-card--selected-id agent-shell-studio--navigation-id))
         (entry (or (assoc id agent-shell-studio-card--entries)
                    (assoc agent-shell-studio-card--selected-id agent-shell-studio-card--entries)
                    (car agent-shell-studio-card--entries))))
    (setq agent-shell-studio--navigation-id (car entry))
    (when entry
      (cons (car entry)
            (when (eq agent-shell-studio--navigation-level 'shells)
              (let ((children (agent-shell-studio--children (cdr entry)))
                    (child (or agent-shell-studio--navigation-child agent-shell-studio--selected-shell)))
                (unless (and (memq child children)
                             (or (not (bufferp child)) (buffer-live-p child)))
                  (setq child
                        (or (and (eq agent-shell-studio--navigation-role :magit)
                                 (agent-shell-studio--default-magit agent-shell-studio-card--entries (car entry)))
                            (agent-shell-studio--default-shell agent-shell-studio-card--entries (car entry))
                            (agent-shell-studio--default-magit agent-shell-studio-card--entries (car entry)))))
                (setq agent-shell-studio--navigation-child child)))))))

(defun agent-shell-studio--navigation-range (data)
  "Return the browsing target's inclusive line range in card DATA."
  (when-let* ((target (agent-shell-studio--navigation-target))
              (start (cdr (assoc (car target)
                                 (plist-get data :card-positions)))))
    (if (cdr target)
        (let (first last)
          (cl-loop for line in (plist-get data :lines)
                   for index from 0
                   when (and (equal (get-text-property 0 'tabulated-list-id line)
                                    (car target))
                             (eq (or (get-text-property 0 'agent-shell-studio-shell line)
                                     (get-text-property 0 'agent-shell-studio-magit line))
                                 (cdr target)))
                   do (setq first (or first index) last index))
          (when first (cons first last)))
      ;; The family header has two content rows.
      (cons start (+ start 1)))))

(defun agent-shell-studio--display-selected-id ()
  "Return the workspace to highlight and expand in the panel."
  (car (agent-shell-studio--navigation-target)))

(defun agent-shell-studio--position-at-navigation ()
  "Place point on the visible navigation target without scrolling."
  (when agent-shell-studio-card--spec
    (when-let* ((range (agent-shell-studio--navigation-range
                       (agent-shell-studio-card--cards-data))))
      (let* ((win (get-buffer-window (current-buffer)))
             (height (if win (window-body-height win) 40))
             (help-lines (if agent-shell-studio-card--show-help
                             (+ 2 (length (agent-shell-studio-card-spec-help-keys
                                           agent-shell-studio-card--spec)))
                           0))
             (visible (max 0 (- height help-lines)))
             (first (max 0 (- (car range) agent-shell-studio-card--viewport-offset)))
             (last (- (cdr range) agent-shell-studio-card--viewport-offset)))
        (when (and (>= last 0) (< first visible))
          (goto-char (point-min))
          (forward-line first)
          (when win
            (set-window-point win (point))))))))

(defun agent-shell-studio--show-navigation ()
  "Reveal the browsing target with the normal selected-tab styling."
  (when agent-shell-studio-card--spec
    (let* ((data (agent-shell-studio-card--cards-data))
           (range (agent-shell-studio--navigation-range data))
           (win (get-buffer-window (current-buffer)))
           (height (if win (window-body-height win) 40))
           (help-lines (if agent-shell-studio-card--show-help
                           (+ 2 (length (agent-shell-studio-card-spec-help-keys
                                         agent-shell-studio-card--spec)))
                         0))
           (visible (max 0 (- height help-lines)))
           (offset agent-shell-studio-card--viewport-offset))
      (when range
        (setq offset
              (cond
               ((< (car range) offset) (car range))
               ((>= (cdr range) (+ offset visible))
                (max (car range) (- (1+ (cdr range)) visible)))
               (t offset))))
      (setq agent-shell-studio-card--viewport-offset
            (agent-shell-studio-card--clamp-offset
             offset (length (plist-get data :lines)) visible))
      (agent-shell-studio-card--render)
      (agent-shell-studio--position-at-navigation)
      (force-mode-line-update))))

(defun agent-shell-studio--move (delta)
  "Move DELTA headers, or shells within the entered workspace.
Header browsing highlights and expands the tab only in the manager;
shell browsing previews the selected shell in the active layout."
  (let* ((shells-p (eq agent-shell-studio--navigation-level 'shells))
         (target (agent-shell-studio--navigation-target))
         (entry (assoc agent-shell-studio-card--selected-id agent-shell-studio-card--entries))
         (positions
          (if shells-p
              (mapcar (lambda (child) (cons agent-shell-studio-card--selected-id child))
                      (and entry (agent-shell-studio--children (cdr entry))))
            (mapcar (lambda (entry) (cons (car entry) nil))
                    agent-shell-studio-card--entries)))
         (new (agent-shell-studio--step positions (car target) (cdr target)
                                       delta)))
    (when (and new (not (equal new target)))
      (if shells-p
          (agent-shell-studio--select (car new) (cdr new))
        (setq agent-shell-studio--navigation-id (car new))
        (agent-shell-studio--show-navigation)))))

(defun agent-shell-studio-activate ()
  "Enter the highlighted workspace, or focus its selected child pane.
Entering applies the layout and keeps focus in the sidebar.  Invoke
the command again to focus the selected Agent or Magit pane if visible."
  (interactive)
  (when-let* ((target (agent-shell-studio--navigation-target)))
    (if (eq agent-shell-studio--navigation-level 'shells)
        (agent-shell-studio--goto agent-shell-studio-card--selected-id)
      (setq agent-shell-studio--navigation-level 'shells)
      (agent-shell-studio--select (car target) nil t)
      (agent-shell-studio--apply-layout agent-shell-studio-card--selected-id
                                       agent-shell-studio--selected-shell)
      (agent-shell-studio--show-navigation))))

(defun agent-shell-studio-navigate-up ()
  "Return to workspace-header browsing without changing the active layout."
  (interactive)
  (setq agent-shell-studio--navigation-level 'workspaces
        agent-shell-studio--navigation-id agent-shell-studio-card--selected-id)
  (agent-shell-studio--show-navigation))

(defun agent-shell-studio-next ()
  "Browse the next workspace header or preview the next shell."
  (interactive)
  (agent-shell-studio--move 1))

(defun agent-shell-studio-prev ()
  "Browse the previous workspace header or preview the previous shell."
  (interactive)
  (agent-shell-studio--move -1))

(defun agent-shell-studio--on-card-select (dir)
  "Spec `on-select-changed' hook — card-level selection fell back to DIR."
  (agent-shell-studio--select dir nil))

(cl-defun agent-shell-studio--goto (dir &key visit)
  "Focus DIR's selected child if visible on this frame.
With VISIT, ensure the target is displayed.  A hidden or omitted role
can be visited without changing the workspace's visibility preferences."
  (let* ((target (or agent-shell-studio--navigation-child agent-shell-studio--selected-shell
                     (agent-shell-studio--default-magit agent-shell-studio-card--entries dir)))
         (role (if (agent-shell-studio--magit-child-p target) :magit :agent-shell))
         (window (and (buffer-live-p target) (get-buffer-window target (selected-frame)))))
    (when (and visit (buffer-live-p target) (not window))
      (when (and (not (memq role (agent-shell-studio-state-hidden-roles dir)))
                 (agent-shell-studio-state--layout-has-leaf-p
                  (agent-shell-studio--effective-layout
                   dir (agent-shell-studio--selection-dir dir agent-shell-studio--selected-shell)
                   agent-shell-studio--selected-shell)
                  role))
        (agent-shell-studio--apply-layout dir agent-shell-studio--selected-shell)
        (setq window (get-buffer-window target (selected-frame))))
      (unless window
        (setq window (display-buffer target '(display-buffer-pop-up-window
                                              (reusable-frames . nil))))
        (unless window (user-error "Cannot display %s on this frame" (buffer-name target)))))
    (when (window-live-p window) (select-window window))))

(defun agent-shell-studio-mouse-select (event)
  "Select the sub-tab or workspace header at mouse EVENT and focus its pane."
  (interactive "e")
  (mouse-set-point event)
  (let ((shell (or (get-text-property (point) 'agent-shell-studio-shell)
                   (get-text-property (point) 'agent-shell-studio-magit)))
        (dir (get-text-property (point) 'tabulated-list-id)))
    (when (and dir (not (get-text-property (point) 'agent-shell-studio-group-label)))
      (agent-shell-studio--select dir shell)
      (agent-shell-studio--goto dir))))

(defun agent-shell-studio--auto-select (&rest _)
  "Synchronise the focused child.  Only a family switch rebuilds the layout."
  (unless agent-shell-studio--selecting
    (when-let* ((mgr (agent-shell-studio--buffer)))
      (let* ((buf (window-buffer (selected-window)))
             (frame-selection (frame-parameter nil 'agent-shell-studio-selection))
             (frame-id (plist-get frame-selection :workspace-id))
             (mode (buffer-local-value 'major-mode buf))
             (id (cond ((provided-mode-derived-p mode 'agent-shell-mode)
                        (if (and frame-id (member frame-id (agent-shell-studio-shell-workspace-ids buf)))
                            frame-id
                          (agent-shell-studio--workspace-id-for-shell buf)))
                       ((provided-mode-derived-p mode 'magit-status-mode)
                        (agent-shell-studio--family-id (agent-shell-studio--buffer-dir buf))))))
        (unless (minibuffer-window-active-p (minibuffer-window))
          (with-current-buffer mgr
            (cond
             ((assoc id agent-shell-studio-card--entries)
              (let ((same-family (equal id (or frame-id agent-shell-studio-card--selected-id)))
                    (previous-git (if (equal id frame-id) (plist-get frame-selection :magit-buffer)
                                    (gethash id agent-shell-studio--last-magit))))
                (agent-shell-studio--select id buf same-family)
                (when (and same-family (agent-shell-studio--magit-child-p buf)
                           (not (eq previous-git buf)))
                  (let ((agent-shell-studio--selecting t))
                    (agent-shell-studio--sync-terminal id agent-shell-studio--selected-shell)))
                (unless same-family (agent-shell-studio--goto id))))
             ;; A shared editor (or the sidebar itself) has no child ID.
             ;; On a frame switch synchronise only the catalogue.
             ((and (not id) agent-shell-studio--selection-frame
                   (not (eq agent-shell-studio--selection-frame (selected-frame)))
                   (assoc frame-id agent-shell-studio-card--entries))
              (let ((agent (plist-get frame-selection :agent-buffer))
                    (git (plist-get frame-selection :magit-buffer)))
                (when (buffer-live-p agent) (puthash frame-id agent agent-shell-studio--last-shell))
                (when (buffer-live-p git) (puthash frame-id git agent-shell-studio--last-magit))
                ;; This is not a visit to an undisplayed Agent.
                (agent-shell-studio--select frame-id nil t))))))))))

(defun agent-shell-studio-toggle-collapse ()
  "Toggle whether unselected workspaces show their sub-tabs."
  (interactive)
  (setq agent-shell-studio-collapse-others
        (not agent-shell-studio-collapse-others))
  (when-let* ((buffer (agent-shell-studio--buffer)))
    (with-current-buffer buffer
      ;; The collapse flag isn't part of the render caches' keys —
      ;; flush them by hand.
      (setq agent-shell-studio-card--cards-cache nil
            agent-shell-studio-card--last-rendered-key nil)
      (agent-shell-studio-card--render :user-nav t)))
  (message "Workspace sub-tabs: %s"
           (if agent-shell-studio-collapse-others
               "selected project only" "all projects")))

(defun agent-shell-studio--agent-name (buf)
  "Return the agent kind from BUF's name, or an empty string.
Agent Shell uses the naming pattern \"KIND Agent @ PROJECT\"."
  (let ((name (agent-shell-studio-card--single-line (or (and (buffer-live-p buf) (buffer-name buf)) ""))))
    (if (string-match "\\`\\(.*\\) Agent @ " name)
        (match-string 1 name)
      "")))

(defun agent-shell-studio--string-cols (str)
  "Display columns STR needs, pixel-measured when available.
Glyphs with fractional character advances round up to the next whole
column; outside GUI (or without `string-pixel-width') this is plain
`string-width'."
  (if (and (display-graphic-p) (fboundp 'string-pixel-width))
      (ceiling (string-pixel-width str) (frame-char-width))
    (string-width str)))

(defun agent-shell-studio--jump-badge (content face width)
  "CONTENT centred in a WIDTH-column badge on FACE's foreground colour.
The same black-on-status-colour pill the panel's cards use, at a
fixed width.  CONTENT may carry a glyph with a fractional character
advance, such as the Done tick.  With pixel measurement available, the
remaining pixels split into two badge-coloured stretch spaces, so
the pill occupies exactly WIDTH columns and the columns after it
stay on the character grid.  Otherwise centring falls back to
whole spaces.  FACE may also be a complete pill face attribute plist."
  (let ((face-spec (if (consp face) face
                     (if-let* ((color (face-foreground (or face 'default) nil t)))
                         (list :foreground "black" :background color)
                       (list :inherit (or face 'default)))))
        (content (copy-sequence content)))
    (add-face-text-property 0 (length content) face-spec t content)
    (if (and (display-graphic-p) (fboundp 'string-pixel-width))
        (let* ((rem (max 0 (- (* width (frame-char-width))
                              (string-pixel-width content))))
               (left (/ rem 2)))
          (concat (propertize " " 'face face-spec
                              'display `(space :width (,left)))
                  content
                  (propertize " " 'face face-spec
                              'display `(space :width (,(- rem left))))))
      (let* ((rem (max 0 (- width (string-width content))))
             (left (/ rem 2)))
        (concat (propertize (make-string left ?\s) 'face face-spec)
                content
                (propertize (make-string (- rem left) ?\s)
                            'face face-spec))))))

(defun agent-shell-studio--folder-icon (&optional face)
  "An SVG folder icon as an image string, or nil in terminal.
Sized to exactly two character cells like `agent-shell-studio-git--git-icon',
so the jump table's pixel-aware column widths stay on the character
grid with it in any column.  FACE supplies the foreground colour,
defaulting to `font-lock-keyword-face'."
  (when (and (display-graphic-p) (image-type-available-p 'svg))
    (let* ((w (* 2 (frame-char-width)))
           (h (frame-char-height))
           (color (face-foreground (or face 'font-lock-keyword-face) nil t))
           (svg (format
                 "<svg xmlns='http://www.w3.org/2000/svg' width='%d' height='%d' viewBox='0 0 24 24'>
                    <path d='M3 7 V17.5 Q3 19 4.5 19 H19.5 Q21 19 21 17.5 V9.5 Q21 8 19.5 8 H12 L9.5 5.5 H4.5 Q3 5.5 3 7 Z' fill='none' stroke='%s' stroke-width='2'/>
                  </svg>"
                 w h color)))
      (with-temp-buffer
        (insert-image (create-image svg 'svg t
                                    :ascent 'center
                                    :width w
                                    :height h))
        (buffer-string)))))

(defun agent-shell-studio--grid-glyph (name fallback face)
  "Format icon NAME with FACE for a two-column jump table cell.
Use FALLBACK when the glyph is unavailable.  Pad the result to align
the next column even when the glyph has a fractional character width."
  (let ((glyph (agent-shell-studio--activity-icon name fallback face)))
    (if (and (display-graphic-p) (fboundp 'string-pixel-width))
        (let ((shim (max 0 (- (* 2 (frame-char-width))
                              (string-pixel-width glyph)))))
          (concat glyph (propertize " " 'display `(space :width (,shim)))))
      (concat glyph
              (make-string (max 0 (- 2 (string-width glyph))) ?\s)))))

(defun agent-shell-studio--repo-kind (dir)
  "Return original or worktree from Git topology for DIR."
  (when-let* ((context (agent-shell-studio-repository-context dir)))
    (if (equal (plist-get context :checkout) (plist-get context :main)) "original" "worktree")))

(cl-defun agent-shell-studio--jump-row (&key path workspace-id child (description "") status (detail ""))
  "Make a jump row for WORKSPACE-ID with PATH as its first column.
DESCRIPTION, STATUS and DETAIL supply the remaining columns.  STATUS
is nil or a (LABEL . FACE) pair.  CHILD is a buffer, or nil for a workspace header."
  `((:path . ,path) (:description . ,description) (:status . ,status)
    (:detail . ,detail) (:workspace-id . ,workspace-id) (:child . ,child)))

(defun agent-shell-studio--jump-project-detail (dir)
  "Return the jump picker's repository kind or virtual label for DIR."
  (if (agent-shell-studio--virtual-workspace-p dir)
      (propertize "virtual" 'face 'font-lock-comment-face)
    (if-let* ((kind (agent-shell-studio--repo-kind dir))
              (icon (agent-shell-studio--activity-icon
                     (if (equal kind "worktree")
                         "nf-md-source_repository_multiple"
                       "nf-md-source_repository")
                     "" 'font-lock-keyword-face)))
        (concat icon (unless (string-empty-p icon) " ") (propertize kind 'face 'font-lock-comment-face))
      "")))

(defun agent-shell-studio--jump-rows ()
  "Return workspace, Agent and Git jump rows in sidebar order.
See `agent-shell-studio--jump-row' for the display and target fields."
  (let ((folder (agent-shell-studio--folder-icon))
        (git-icon (agent-shell-studio-git--git-icon))
        rows)
    (dolist (entry agent-shell-studio-card--entries)
      (let* ((dir (car entry))
             (fields (cdr entry))
             (label (agent-shell-studio-card--single-line (agent-shell-studio--workspace-label dir)))
             (path (if folder (concat folder " " label) label)))
        (push (agent-shell-studio--jump-row :path path :workspace-id dir
                                           :detail (agent-shell-studio--jump-project-detail dir))
              rows)
        (dolist (sf (agent-shell-studio--workspace-row-shells fields))
          (let* ((buf (agent-shell-studio--shell-row-buffer sf))
                 (status (agent-shell-studio--shell-row-status sf))
                 (status-raw (substring-no-properties status))
                 (icon-cell (agent-shell-studio-agent--agent-icon buf))
                 (agent (propertize (agent-shell-studio--agent-name buf)
                                    'face 'font-lock-comment-face)))
            (push (agent-shell-studio--jump-row
                   :path path :workspace-id dir :child buf
                   :description (concat (agent-shell-studio--grid-glyph "nf-md-tag" "#" 'font-lock-keyword-face)
                                        " " (agent-shell-studio-card--single-line
                                             (or (agent-shell-studio--shell-row-label sf)
                                                 (agent-shell-studio--shell-row-name sf))))
                   :status (if (and (agent-shell-studio--shell-row-done sf) (string= status-raw "Ready"))
                               (cons (concat (agent-shell-studio--activity-icon
                                              "nf-md-checkbox_marked_circle" "✓" nil) " Done")
                                     'success)
                             (cons status-raw (get-text-property 0 'face status)))
                   :detail (if (> (cdr icon-cell) 0) (concat (car icon-cell) " " agent) agent))
                  rows)))
        (dolist (mf (agent-shell-studio--workspace-row-magits fields))
          (let ((checkout (agent-shell-studio--git-row-checkout mf))
                (status (agent-shell-studio--git-row-status mf)))
            (push (agent-shell-studio--jump-row
                   :path (concat (when folder (concat folder " ")) (agent-shell-studio-card--single-line (or checkout dir)))
                   :workspace-id dir :child (agent-shell-studio--git-row-buffer mf)
                   :description (concat (when git-icon (concat git-icon " "))
                                        (agent-shell-studio-card--single-line
                                         (or (agent-shell-studio--git-row-branch mf) "")))
                   :status (and status (cons status (agent-shell-studio--git-row-face mf)))
                   :detail (or (and checkout (agent-shell-studio--repo-kind checkout)) ""))
                  rows)))))
    (nreverse rows)))

(defun agent-shell-studio--jump-widths (rows)
  "Column widths (PATH-W DESC-W BADGE-W) over ROWS.
Handed to every `agent-shell-studio--jump-format' call for one table,
so the helm sources lay their sections out on one shared column
grid.  PATH-W and DESC-W are pixel-measured display columns — cells
carrying two-cell icon images pad correctly.  BADGE-W is the widest
status content plus a space of padding either side, with the shared
panel pill width as its minimum."
  (let ((path 1) (description 0) (badge 1))
    (dolist (row rows)
      (setq path (max path (agent-shell-studio--string-cols (map-elt row :path)))
            description (max description (agent-shell-studio--string-cols (map-elt row :description))))
      (when-let* ((status (map-elt row :status)))
        (setq badge (max badge (agent-shell-studio--string-cols (car status))))))
    (list path description
          (max agent-shell-studio-card-status-pill-width (+ 2 badge)))))

(defun agent-shell-studio--unique-jump-candidates (candidates)
  "Disambiguate repeated CANDIDATES by path without changing their targets.
Reserve original labels too, so an annotation cannot shadow a natural name."
  (let ((counts (make-hash-table :test #'equal))
        (used (make-hash-table :test #'equal)))
    (dolist (candidate candidates)
      (puthash (car candidate) (1+ (gethash (car candidate) counts 0)) counts))
    (mapcar
     (lambda (candidate)
       (let ((display (car candidate)))
         (if (= (gethash display counts) 1)
             candidate
           (let* ((base (concat display " — " (agent-shell-studio-card--single-line (cadr candidate))))
                  (label base)
                  (index 1))
             (while (or (gethash label counts) (gethash label used))
               (setq label (format "%s [%d]" base index)
                     index (1+ index)))
             (puthash label t used)
             (cons label (cdr candidate))))))
     candidates)))

(defun agent-shell-studio--jump-index-paths (candidate)
  "Attach searchable paths omitted from CANDIDATE's rendered columns."
  (pcase-let* ((`(,label ,id . ,child) candidate)
               (directory (and (buffer-live-p child) (buffer-local-value 'default-directory child)))
               (absolute (and (string-prefix-p "~/" id) (expand-file-name id)))
               (paths (delete-dups (delq nil (list id absolute directory))))
               (missing (seq-remove (lambda (path) (string-search path label)) paths)))
    (if missing
        (cons (propertize label 'agent-shell-studio-jump-paths
                          (mapconcat #'agent-shell-studio-card--single-line missing "  "))
              (cdr candidate))
      candidate)))

(defun agent-shell-studio--jump-search-text (label)
  "Return LABEL and its additional search fields, if any."
  (if-let* ((paths (get-text-property 0 'agent-shell-studio-jump-paths label)))
      (concat label "\t" paths)
    label))

(defun agent-shell-studio--jump-format (rows widths)
  "Format ROWS into (DISPLAY . TARGET) jump candidates.
WIDTHS is (PATH-W DESC-W BADGE-W), computed by
`agent-shell-studio--jump-widths' over the whole table rather than
over ROWS — the helm sources pass the same WIDTHS, so their sections
align into one column grid.  A table with no descriptions at all
spends no width on that column.  Rows assemble left to right,
stopping at the last non-empty column, so no padding dangles after
it."
  (when rows
    (pcase-let ((`(,path-w ,desc-w ,badge-w) widths))
      (mapcar
       #'agent-shell-studio--jump-index-paths
       (agent-shell-studio--unique-jump-candidates
        (seq-map
         (lambda (row)
           (map-let ((:path path) (:description desc) (:status status) (:detail detail)) row
             (let* ((cols (concat path (make-string (- (+ 2 path-w) (agent-shell-studio--string-cols path)) ?\s)
                                  (when (> desc-w 0)
                                    (concat desc (make-string (- (+ 2 desc-w) (agent-shell-studio--string-cols desc)) ?\s)))))
                    (badge (and status (agent-shell-studio--jump-badge (car status) (cdr status) badge-w))))
               (cons (cond ((not (string-empty-p detail))
                            (concat cols (or badge (make-string badge-w ?\s)) "  " detail))
                           (badge (concat cols badge))
                           (t path))
                     (cons (map-elt row :workspace-id) (map-elt row :child))))))
         rows))))))

(defun agent-shell-studio--jump-candidates ()
  "Return (DISPLAY . TARGET) candidates for `completing-read'.
With `agent-shell-studio-jump-split-by-type', workspace headers precede
all child rows; otherwise each workspace is followed by its children."
  (let ((rows (agent-shell-studio--jump-rows)))
    (when agent-shell-studio-jump-split-by-type
      (let ((groups (seq-group-by (lambda (row) (null (map-elt row :child))) rows)))
        (setq rows (append (map-elt groups t) (map-elt groups nil)))))
    (mapcar (lambda (candidate)
              (cons (agent-shell-studio--jump-search-text (car candidate)) (cdr candidate)))
            (agent-shell-studio--jump-format rows (agent-shell-studio--jump-widths rows)))))

(defun agent-shell-studio--jump-display-label (key transform)
  "Return the visible portion of KEY when TRANSFORM is non-nil."
  (when transform (substring key 0 (string-search "\t" key))))

(defun agent-shell-studio--jump-attention-row-p (row)
  "Non-nil when ROW is a shell currently shown as Waiting or Done."
  (when-let* (((map-elt row :child))
              (status (map-elt row :status)))
    (or (string= (car status) "Waiting")
        (string-suffix-p " Done" (car status)))))

(defun agent-shell-studio--jump-working-row-p (row)
  "Non-nil when ROW is a shell currently shown as Working."
  (and (map-elt row :child) (equal (car (map-elt row :status)) "Working")))

(defun agent-shell-studio--jump-helm-sections (rows)
  "Named Helm sections for jump ROWS, preserving their panel order.
Waiting shells and unseen completions appear in an additional first
section, followed by Working shells.  Omit each extra section when it
has no matching shells; Projects and Agent Shells retain their existing
contents and order."
  (let ((attention
         (seq-filter #'agent-shell-studio--jump-attention-row-p rows))
        (working
         (seq-filter #'agent-shell-studio--jump-working-row-p rows)))
    (append (when attention
              (list (cons "Needs Attention" attention)))
            (when working
              (list (cons "Working" working)))
            (list (cons "Projects"
                        (seq-remove (lambda (row) (map-elt row :child)) rows))
                  (cons "Agent Shells"
                        (seq-filter (lambda (row) (and (map-elt row :child)
                                                      (not (agent-shell-studio--magit-child-p (map-elt row :child))))) rows)))
            (when-let* ((git (seq-filter (lambda (row) (agent-shell-studio--magit-child-p (map-elt row :child))) rows)))
              (list (cons "Git worktrees" git))))))

(declare-function helm "helm")
(declare-function helm-make-source "helm-source")
(declare-function helm-mm-match "helm-multi-match" (candidate &optional pattern))
(defvar helm-after-update-hook)

(defun agent-shell-studio--jump-stripe-rows ()
  "Shade alternating displayed candidates in the current Helm buffer.
Restart at each source header and count only candidate rows, so
filtering preserves alternation.  Append the background face to
retain existing foregrounds and status badges; Helm's selection
overlay takes precedence.  Include the newline so the background
extends across the window without adding searchable padding."
  (with-silent-modifications
    (save-excursion
      (goto-char (point-min))
      (let (alternate)
        (while (not (eobp))
          (cond
           ((get-text-property (point) 'helm-header)
            (setq alternate nil))
           ((get-text-property (point) 'helm-realvalue)
            (when alternate
              (let ((pos (point))
                    (end (min (point-max) (1+ (line-end-position)))))
                (while (< pos end)
                  (let ((next (next-single-property-change pos 'face nil end)))
                    (unless (memq 'agent-shell-studio-jump-alternate-row-face
                                  (ensure-list (get-text-property pos 'face)))
                      (add-face-text-property
                       pos next 'agent-shell-studio-jump-alternate-row-face t))
                    (setq pos next)))))
            (setq alternate (not alternate))))
          (forward-line 1))))))

(defun agent-shell-studio--jump-activate (panel target)
  "Activate TARGET only if it still belongs to a workspace in PANEL."
  (unless (buffer-live-p panel) (user-error "The workspace sidebar was closed"))
  (with-current-buffer panel
    (agent-shell-studio-card--refresh)
    (let* ((id (car target)) (child (cdr target))
           (entry (assoc id agent-shell-studio-card--entries)))
      (unless (and entry (or (not child)
                             (and (buffer-live-p child)
                                  (memq child (agent-shell-studio--children (cdr entry))))))
        (user-error "The selected workspace or tab is no longer available"))
      (agent-shell-studio--select id child)
      (agent-shell-studio--goto id :visit t))))

(defun agent-shell-studio--jump-helm ()
  "Open the Helm jump picker from the current sidebar buffer.
Use one source in sidebar order unless `agent-shell-studio-jump-split-by-type'
requests separate sections."
  (let* ((rows (or (agent-shell-studio--jump-rows) (user-error "No workspace tabs")))
         (sections (if agent-shell-studio-jump-split-by-type
                       (agent-shell-studio--jump-helm-sections rows)
                     (list (cons "Workspaces" rows))))
         (widths (agent-shell-studio--jump-widths rows))
         (panel (current-buffer))
         (action (lambda (target) (agent-shell-studio--jump-activate panel target))))
    (helm :sources
          (mapcar
           (lambda (section)
             (helm-make-source (car section) 'helm-source-sync
               :candidates (agent-shell-studio--jump-format
                            (cdr section) widths)
               :match (lambda (label)
                        (when (get-text-property 0 'agent-shell-studio-jump-paths label)
                          (helm-mm-match (agent-shell-studio--jump-search-text label))))
               :action action))
           sections)
          :after-update-hook (cons #'agent-shell-studio--jump-stripe-rows
                                   helm-after-update-hook)
          :buffer "*helm workspace jump*"
          :prompt "Workspace: ")))

;;;###autoload
(defun agent-shell-studio-jump ()
  "Select a workspace, Agent session or Git checkout by completion.
Search by workspace name, path, shell label, Git branch, status or kind.
Use Helm if available and `agent-shell-studio-jump-use-helm' is non-nil,
otherwise use `completing-read'.  In either picker,
`agent-shell-studio-jump-split-by-type' controls the grouping."
  (interactive)
  (agent-shell-studio--ensure-enabled)
  (unless (agent-shell-studio--buffer)
    (agent-shell-studio-toggle))
  (with-current-buffer (agent-shell-studio--buffer)
    (agent-shell-studio-card--refresh)
    (if (and agent-shell-studio-jump-use-helm (require 'helm nil t))
        (agent-shell-studio--jump-helm)
      (let* ((panel (current-buffer))
             (candidates (or (agent-shell-studio--jump-candidates)
                             (user-error "No workspace tabs")))
             ;; Scope substring matching and ordering to this one reader.
             (completion-category-overrides
              (cons '(agent-shell-studio-jump (styles substring)) completion-category-overrides))
             (table (lambda (input pred action)
                      (if (eq action 'metadata)
                          '(metadata
                            (category . agent-shell-studio-jump)
                            (display-sort-function . identity)
                            (cycle-sort-function . identity)
                            (group-function . agent-shell-studio--jump-display-label))
                        (complete-with-action action candidates input pred))))
             (choice (completing-read "Workspace: " table nil t))
             (target (cdr (assoc choice candidates))))
        (when target (agent-shell-studio--jump-activate panel target))))))

(defun agent-shell-studio--frame-layout-context (selection &optional catalog)
  "Resolve frame SELECTION against the sidebar CATALOG, or the applied layout."
  (let* ((id (plist-get selection :workspace-id))
         (agent (plist-get selection :agent-buffer))
         (agent (and (buffer-live-p agent) agent))
         (git (plist-get selection :magit-buffer))
         (context
          (if catalog (agent-shell-studio--selection-context id agent)
            (append (list :workspace-id id :directory (plist-get selection :directory)
                          :agent-buffer agent)
                    (when-let* ((roles (plist-get selection :role-buffers)))
                      (list :role-buffers (copy-tree roles))))))
         (roles (plist-get context :role-buffers)))
    ;; The shared catalogue may remember another frame's live Git checkout.
    (when (and (or roles (not catalog)) (buffer-live-p git) (not (eq git (alist-get :magit roles))))
      (setf (alist-get :magit roles) git
            (alist-get :terminal roles)
            (agent-shell-studio-terminal-for-directory (agent-shell-studio--checkout git)))
      (setq context (plist-put context :role-buffers roles)))
    context))

;;;###autoload
(defun agent-shell-studio-current-selection ()
  "Return this frame's selected family context without enabling Studio."
  (when-let* ((buf (agent-shell-studio--buffer)))
    (with-current-buffer buf
      (let* ((selection (frame-parameter nil 'agent-shell-studio-selection))
             (id (plist-get selection :workspace-id)))
        (cond
         ((assoc id agent-shell-studio-card--entries)
          (agent-shell-studio--frame-layout-context selection t))
         ((and agent-shell-studio-card--selected-id
               (or (eq agent-shell-studio--selection-frame (selected-frame))
                   (and (not (frame-live-p agent-shell-studio--selection-frame))
                        (or (get-buffer-window buf (selected-frame)) (not (get-buffer-window buf t))))))
          (agent-shell-studio--selection-context agent-shell-studio-card--selected-id
                                                agent-shell-studio--selected-shell)))))))

;;; --- Individual layout panes ---------------------------------------

(defvar agent-shell-studio--fallback-context nil
  "Last project context toggled before a workspace was selected.
Used only while the sidebar has no selection, so a shared editor or a
terminal changing directory does not lose the initial project context.")

(defun agent-shell-studio--replace-frame-shell (old new &optional remap)
  "Replace references to OLD with NEW in frame selections and fallbacks.
For a context selecting OLD, REMAP may translate its workspace ID; nil
or the same ID retains the current workspace.  Never change windows or
visibility preferences."
  (when (and (bufferp old) (buffer-live-p new))
    (dolist (frame (frame-list))
      (dolist (param '(agent-shell-studio-selection agent-shell-studio-fallback))
        (let* ((context (frame-parameter frame param))
               (selected (eq (plist-get context :agent-buffer) old))
               (override (eq (alist-get :agent-shell (plist-get context :role-buffers)) old)))
          (when (or selected override)
            ;; Explicit role alists can be shared by several frame contexts.
            (let* ((updated (copy-tree context))
                   (roles (plist-get updated :role-buffers))
                   (id (plist-get updated :workspace-id))
                   (mapped (and selected remap (funcall remap id))))
              (when selected (setf (plist-get updated :agent-buffer) new))
              (when override (setf (alist-get :agent-shell roles) new))
              (when (and mapped (not (equal mapped id)))
                (setf (plist-get updated :workspace-id) mapped
                      (plist-get updated :directory) (agent-shell-studio--selection-dir mapped new)
                      (plist-get updated :magit-buffer) nil)
                ;; Resolve the destination's checkout roles on next use.
                ;; Explicit nil overrides still mean not to show that role.
                (dolist (role '(:magit :terminal))
                  (when (alist-get role roles) (setq roles (assq-delete-all role roles)))))
              (when (plist-member updated :role-buffers)
                (setf (plist-get updated :role-buffers) roles))
              (set-frame-parameter frame param updated)
              (when (and (eq param 'agent-shell-studio-fallback)
                         (eq context agent-shell-studio--fallback-context))
                (setq agent-shell-studio--fallback-context updated)))))))))

(declare-function agent-shell-studio-state-hidden-roles "agent-shell-studio-layout" (workspace-id))
(declare-function agent-shell-studio-state-set-role-hidden "agent-shell-studio-layout"
                  (workspace-id role hidden))
(declare-function agent-shell-studio-state--editor-buffer "agent-shell-studio-layout" ())
(declare-function agent-shell-studio-state--existing-magit "agent-shell-studio-state" (dir))
(declare-function agent-shell-studio-state--layout-window-for-role "agent-shell-studio-layout" (role))
(declare-function agent-shell-studio-state--layout-has-leaf-p "agent-shell-studio-state" (spec leaf))

(defun agent-shell-studio--toggle-context ()
  "Return this frame's workspace, falling back to the current project."
  (or (agent-shell-studio-current-selection)
      (let ((layout (frame-parameter nil 'agent-shell-studio-selection))
            (fallback (frame-parameter nil 'agent-shell-studio-fallback)))
        (cond ((and fallback agent-shell-studio--fallback-context
                    (equal (plist-get fallback :workspace-id) (plist-get layout :workspace-id)))
               fallback)
              ((and layout
                    (or (buffer-live-p (plist-get layout :agent-buffer))
                        (buffer-live-p (plist-get layout :magit-buffer))
                        (seq-some (lambda (entry) (buffer-live-p (cdr entry)))
                                  (plist-get layout :role-buffers))))
               (agent-shell-studio--frame-layout-context layout))))
      (let* ((shell (and (derived-mode-p 'agent-shell-mode)
                         (current-buffer)))
             (dir (agent-shell-studio--canonical-dir
                   (if shell default-directory
                     (or (agent-shell-studio--project-root default-directory)
                         default-directory)))))
        (list :workspace-id
              (if shell (agent-shell-studio--workspace-id-for-shell shell) dir)
              :directory dir :agent-buffer shell))))

(defun agent-shell-studio--role-buffer (role context)
  "Return the live buffer for ROLE in workspace CONTEXT, or nil."
  (let ((dir (plist-get context :directory))
        (roles (plist-get context :role-buffers)))
    (if (assq role roles) (alist-get role roles)
      (pcase role
      (:agent-shell
       (or (let ((shell (plist-get context :agent-buffer)))
             (and (buffer-live-p shell) shell))
           (seq-find
            (lambda (buffer)
              (and (buffer-live-p buffer)
                   (member (plist-get context :workspace-id)
                           (agent-shell-studio-shell-workspace-ids buffer))))
            (agent-shell-buffers))))
      (:editor
       (or (when-let* ((window (agent-shell-studio-state--layout-window-for-role :editor)))
             (window-buffer window))
           (agent-shell-studio-state--editor-buffer)))
      (:magit (agent-shell-studio-state--existing-magit dir))
      (:terminal (agent-shell-studio-terminal-for-directory
                 (agent-shell-studio--terminal-directory context)))))))

(defun agent-shell-studio--create-role-buffer (role context)
  "Create ROLE's buffer for CONTEXT without retaining incidental windows."
  (let ((default-directory
         (expand-file-name
          (if (eq role :terminal)
              (agent-shell-studio--terminal-directory context)
            (if-let* (((eq role :agent-shell))
                      (selected (or (plist-get context :agent-buffer)
                                    (alist-get :magit (plist-get context :role-buffers))))
                      ((buffer-live-p selected)))
		(agent-shell-studio--buffer-dir selected (plist-get context :workspace-id))
              (plist-get context :directory)))))
        (id (plist-get context :workspace-id)))
    (save-window-excursion
      (pcase role
        (:agent-shell
         (cond
          ((equal id agent-shell-studio--temporary-workspace-id)
           (agent-shell-new-temp-shell :no-display t))
          ((equal id agent-shell-studio--downloads-workspace-id)
           (agent-shell-studio-new-downloads-shell t))
          (t (agent-shell-studio-compat--new-shell
              default-directory (agent-shell-select-config :prompt "Start workspace agent: ") t))))
        (:editor (agent-shell-studio-state--editor-buffer))
        (:magit
         (let ((root (agent-shell-studio--project-root default-directory)))
           (unless root
             (user-error "This workspace is not in a Git repository"))
           (magit-status-setup-buffer root)))
        (:terminal (agent-shell-studio-ensure-terminal default-directory))))))

(defun agent-shell-studio--remember-toggle-context (context)
  "Remember CONTEXT's shell and synchronise the sidebar without a layout."
  (let ((id (plist-get context :workspace-id))
        (shell (plist-get context :agent-buffer)))
    (when (buffer-live-p shell)
      (puthash id shell agent-shell-studio--last-shell))
    (when-let* ((git (alist-get :magit (plist-get context :role-buffers))))
      (puthash id git agent-shell-studio--last-magit))
    (when-let* ((manager (agent-shell-studio--buffer)))
      (with-current-buffer manager
        (agent-shell-studio--resync)
        (when (assoc id agent-shell-studio-card--entries)
          (agent-shell-studio--select id shell t))))))

(defun agent-shell-studio--toggle-role (role)
  "Toggle ROLE in the active workspace, creating its buffer if needed.
Hide visible panes without killing their buffers or processes.  Show
hidden panes at their configured position and focus the shown pane."
  (agent-shell-studio--require-active-workspace)
  (require 'agent-shell-studio-state)
(require 'map)
(require 'seq)
  (let* ((workspace-selected (agent-shell-studio-current-selection))
         (context (agent-shell-studio--toggle-context))
         (id (plist-get context :workspace-id))
         (dir (plist-get context :directory))
         (agent (agent-shell-studio--role-buffer :agent-shell context))
         (layout (agent-shell-studio--effective-layout id dir agent))
         (buffer (agent-shell-studio--role-buffer role context))
         (visible (and (buffer-live-p buffer)
                       (get-buffer-window buffer (selected-frame))))
         (selected (selected-window))
         (configuration (current-window-configuration))
         (selected-buffer (window-buffer selected))
         (selected-role (window-parameter selected 'agent-shell-studio-layout-role))
         (was-hidden (memq role (agent-shell-studio-state-hidden-roles id))))
    (unless (agent-shell-studio-state--layout-has-leaf-p layout role)
      (user-error "The workspace layout has no %s pane" (substring (symbol-name role) 1)))
    (unless (buffer-live-p buffer)
      (setq buffer (agent-shell-studio--create-role-buffer role context)))
    (unless (buffer-live-p buffer)
      (user-error "Could not create the workspace %s buffer" role))
    (when (eq role :agent-shell)
      (setq agent buffer)
      ;; New virtual shells can have a new real directory while retaining
      ;; their top-level workspace identity.
      (setq dir (agent-shell-studio--selection-dir id agent)))
    (setq context (copy-sequence context))
    (setq context (plist-put context :directory dir)
          context (plist-put context :agent-buffer agent))
    (when (plist-member context :role-buffers)
      (let ((roles (copy-tree (plist-get context :role-buffers))))
        (setf (alist-get role roles) buffer)
        (setq context (plist-put context :role-buffers roles))))
    (agent-shell-studio-state-set-role-hidden id role visible)
    (condition-case err
        (progn
          ;; Before the sidebar has a selection, a terminal/editor alone
          ;; may not yet have a card.  Opening the sidebar here would select
          ;; an unrelated existing card and retarget the very next toggle.
          (let ((agent-shell-studio-state-side-panels
                 (and workspace-selected agent-shell-studio-state-side-panels)))
            (agent-shell-studio-state--apply-context context :layout layout))
          (unless workspace-selected
            (setq agent-shell-studio--fallback-context context)
            (set-frame-parameter nil 'agent-shell-studio-fallback context))
          ;; The layout may have opened the sidebar for the first time.
          (agent-shell-studio--remember-toggle-context context)
          (when-let* ((focus
                       (if visible
                           (or (and (window-live-p selected)
                                    (eq (window-buffer selected) selected-buffer)
                                    selected)
                               (and (not (eq selected-role role))
                                    (agent-shell-studio-state--layout-window-for-role
                                     selected-role)))
                         (agent-shell-studio-state--layout-window-for-role role))))
            (select-window focus)))
      ((error quit)
       (agent-shell-studio-state-set-role-hidden id role was-hidden)
       (set-window-configuration configuration)
       (signal (car err) (cdr err))))))

;;;###autoload
(defun agent-shell-studio-toggle-agent-shell ()
  "Show or hide the active workspace's Agent Shell pane."
  (interactive)
  (agent-shell-studio--ensure-enabled)
  (agent-shell-studio--toggle-role :agent-shell))

;;;###autoload
(defun agent-shell-studio-toggle-editor ()
  "Show or hide the active workspace's shared editor pane."
  (interactive)
  (agent-shell-studio--ensure-enabled)
  (agent-shell-studio--toggle-role :editor))

;;;###autoload
(defun agent-shell-studio-toggle-magit ()
  "Show or hide the active workspace's Magit status pane."
  (interactive)
  (agent-shell-studio--ensure-enabled)
  (agent-shell-studio--toggle-role :magit))

;;;###autoload
(defun agent-shell-studio-toggle-terminal ()
  "Show or hide the active workspace's terminal pane."
  (interactive)
  (agent-shell-studio--ensure-enabled)
  (agent-shell-studio--toggle-role :terminal))

;;; --- Shell-level commands ------------------------------------------

(defun agent-shell-studio--require-active-workspace ()
  "Reject actions on a browsed workspace that has not been activated.
Commands invoked outside the sidebar still use the active workspace."
  (when (and (eq (current-buffer) (window-buffer (selected-window)))
             (eq agent-shell-studio--navigation-level 'workspaces)
             agent-shell-studio--navigation-id
             (not (equal agent-shell-studio--navigation-id
                         agent-shell-studio-card--selected-id)))
    (user-error "Press RET to enter the highlighted workspace first")))

(defun agent-shell-studio--require-shell ()
  "Return the selected live shell buffer, or signal a user error."
  (agent-shell-studio--require-active-workspace)
  (let ((buf agent-shell-studio--selected-shell))
    (unless buf
      (user-error "No shell selected"))
    (unless (buffer-live-p buf)
      (user-error "Buffer no longer exists"))
    buf))

(defun agent-shell-studio-kill ()
  "Ask before stopping the selected shell process.
If no shell is selected, offer to kill the workspace's Magit buffer."
  (interactive)
  (agent-shell-studio--require-active-workspace)
  (if agent-shell-studio--selected-shell
      (let ((buffer (agent-shell-studio--require-shell)))
        (when (yes-or-no-p (format "Kill agent-shell process in %s? "
                                   (buffer-name buffer)))
          (with-current-buffer buffer
            (agent-shell-studio-agent--stop))
          (agent-shell-studio--schedule-refresh 0.1)))
    (when-let* ((entry (assoc agent-shell-studio-card--selected-id agent-shell-studio-card--entries))
                (mbuf (agent-shell-studio--workspace-row-selected-magit (cdr entry)))
                ((yes-or-no-p (format "Kill %s? " (buffer-name mbuf)))))
      (kill-buffer mbuf)
      (agent-shell-studio-refresh))))

;;;###autoload
(defun agent-shell-studio-new-downloads-shell (&optional no-display)
  "Start a shell in the configured Downloads directory.
When NO-DISPLAY is non-nil, leave the windows unchanged."
  (interactive)
  (agent-shell-studio--ensure-enabled)
  (let ((dir (expand-file-name agent-shell-studio-downloads-directory)))
    (unless (file-directory-p dir)
      (user-error "Downloads directory does not exist: %s" dir))
    (agent-shell-studio-compat--new-shell dir nil no-display)))

(defun agent-shell-studio-new-shell ()
  "Start a new agent shell in the selected workspace.
Virtual workspaces use their corresponding Agent Shell constructor."
  (interactive)
  (agent-shell-studio--require-active-workspace)
  (unless agent-shell-studio-card--selected-id
    (user-error "No project selected"))
  (cond
   ((equal agent-shell-studio-card--selected-id
           agent-shell-studio--temporary-workspace-id)
    (agent-shell-new-temp-shell))
   ((equal agent-shell-studio-card--selected-id
           agent-shell-studio--downloads-workspace-id)
    (agent-shell-studio-new-downloads-shell))
   (t
    (let ((default-directory
           (expand-file-name (if (buffer-live-p agent-shell-studio--selected-shell)
                                 (agent-shell-studio--buffer-dir agent-shell-studio--selected-shell agent-shell-studio-card--selected-id)
                               (if-let* ((magit (agent-shell-studio--default-magit agent-shell-studio-card--entries agent-shell-studio-card--selected-id)))
                                   (agent-shell-studio--buffer-dir magit) agent-shell-studio-card--selected-id)))))
      (agent-shell-new-shell))))
  (agent-shell-studio--schedule-refresh 0.5))

(defvar agent-shell-studio-relocate--handoff)

(defun agent-shell-studio--capture-relocated-shell (old new recovered &optional memberships)
  "Capture OLD's card state for handoff to NEW before OLD's kill hooks.
MEMBERSHIPS were resolved before disconnecting the original client.
Keep them all when RECOVERED; otherwise move the checkout's card."
  (let* ((source (and (buffer-live-p old) (agent-shell-studio--workspace-id-for-dir
                                          (buffer-local-value 'default-directory old))))
         (destination (if source (agent-shell-studio--workspace-id-for-dir
                                  (buffer-local-value 'default-directory new))
                        (agent-shell-studio--workspace-id-for-shell new)))
         (members (copy-sequence (or memberships (and source (agent-shell-studio-shell-workspace-ids old)))))
         (manager (agent-shell-studio--buffer))
         ranks selections)
    (unless recovered
      (setq members
            (if (member source members)
                (delete-dups (mapcar (lambda (id) (if (equal id source) destination id)) members))
              (cons destination (remove destination members)))))
    (maphash (lambda (id table)
               (when-let* ((rank (gethash old table))) (push (cons id rank) ranks)))
             agent-shell-studio--restored-shell-ranks)
    (dolist (table (list agent-shell-studio--last-shell agent-shell-studio--restore-selected-agents))
      (let (ids)
        (maphash (lambda (id buf) (when (eq old buf) (push id ids))) table)
        (push (cons table ids) selections)))
    (list :source source :destination destination :members members
          :order (gethash old agent-shell-studio--shell-order) :ranks ranks :selections selections
          :fallback (and (eq old (plist-get agent-shell-studio--fallback-context :agent-buffer))
                         (copy-sequence agent-shell-studio--fallback-context))
          :manager manager
          :selected (and manager (eq old (buffer-local-value 'agent-shell-studio--selected-shell manager))
                         (or (buffer-local-value 'agent-shell-studio-card--selected-id manager) destination))
          :navigation (and manager (eq old (buffer-local-value 'agent-shell-studio--navigation-child manager))
                           (or (buffer-local-value 'agent-shell-studio--navigation-id manager) destination)))))

(defun agent-shell-studio-replace-relocated-shell (old new)
  "Transfer OLD's memberships, ranks and remembered selections to NEW."
  (let* ((state (or (bound-and-true-p agent-shell-studio-relocate--handoff)
                    (agent-shell-studio--capture-relocated-shell old new nil)))
         (source (plist-get state :source))
         (destination (plist-get state :destination))
         (members (plist-get state :members)))
    (cl-flet ((card (id) (cond ((member id members) id)
                               ((or (null source) (equal id source)) destination))))
      (with-current-buffer new (setq-local agent-shell-studio--restored-memberships members))
      (remhash old agent-shell-studio--shell-order)
      (when-let* ((order (plist-get state :order))) (puthash new order agent-shell-studio--shell-order))
      (dolist (entry (plist-get state :ranks))
        (when-let* ((table (gethash (car entry) agent-shell-studio--restored-shell-ranks)))
          (remhash old table))
        ;; If the destination was a secondary card, preserve its own rank.
        (when-let* ((id (card (car entry)))
                    ((or (equal id (car entry)) (not (assoc id (plist-get state :ranks)))))
                    (table (or (gethash id agent-shell-studio--restored-shell-ranks)
                               (puthash id (make-hash-table :test #'eq :weakness 'key)
                                        agent-shell-studio--restored-shell-ranks))))
          (puthash new (cdr entry) table)))
      (dolist (entry (plist-get state :selections))
        (let ((table (car entry)))
          (dolist (prior (cdr entry))
            (when (eq (gethash prior table) old) (remhash prior table))
            (when-let* ((id (card prior))
                        ((or (equal id prior) (memq (gethash id table) (list nil old)))))
              (puthash id new table)))))
      (when-let* ((context (plist-get state :fallback))
                  ((memq (plist-get agent-shell-studio--fallback-context :agent-buffer) (list nil old))))
        (let ((id (or (card (plist-get context :workspace-id)) destination)))
          (setf (plist-get context :workspace-id) id (plist-get context :agent-buffer) new
                (plist-get context :directory) (agent-shell-studio--selection-dir id new))
          (setq agent-shell-studio--fallback-context context)))
      (agent-shell-studio--replace-frame-shell old new #'card)
      (when-let* ((manager (plist-get state :manager)) ((buffer-live-p manager)))
        (with-current-buffer manager
          (when-let* ((selected (plist-get state :selected))
                      ((memq agent-shell-studio--selected-shell (list nil old))))
            (setq agent-shell-studio-card--selected-id (or (card selected) destination)
                  agent-shell-studio--selected-shell new)
            (puthash agent-shell-studio-card--selected-id new agent-shell-studio--last-shell))
          (when-let* ((cursor (plist-get state :navigation))
                      ((memq agent-shell-studio--navigation-child (list nil old))))
            (setq agent-shell-studio--navigation-id (or (card cursor) destination)
                  agent-shell-studio--navigation-child new))
          (agent-shell-studio--resync))))))

(defun agent-shell-studio--adopt-restarted-shell (old new)
  "Replace OLD with NEW in every card that remembers the restarted buffer."
  (cl-flet ((replace-rank (ranks)
              (when-let* ((rank (gethash old ranks)))
                (remhash old ranks)
                (puthash new rank ranks))))
    (replace-rank agent-shell-studio--shell-order)
    (maphash (lambda (_ ranks) (replace-rank ranks)) agent-shell-studio--restored-shell-ranks))
  (dolist (selections (list agent-shell-studio--last-shell agent-shell-studio--restore-selected-agents))
    (maphash (lambda (id buf) (when (eq buf old) (puthash id new selections))) selections))
  (when (eq (plist-get agent-shell-studio--fallback-context :agent-buffer) old)
    (setf (plist-get agent-shell-studio--fallback-context :agent-buffer) new))
  (agent-shell-studio--replace-frame-shell old new)
  (when-let* ((manager (agent-shell-studio--buffer)))
    (with-current-buffer manager
      (when (eq agent-shell-studio--selected-shell old)
        (setq agent-shell-studio--selected-shell new))
      (when (eq agent-shell-studio--navigation-child old)
        (setq agent-shell-studio--navigation-child new)))))

(defun agent-shell-studio-restart-shell ()
  "Restart the selected shell, preserving its directory and shell type."
  (interactive)
  (let* ((buffer (agent-shell-studio--require-shell))
         (name (buffer-name buffer))
         (workspace-id agent-shell-studio-card--selected-id)
         (temporary (agent-shell-studio--temporary-shell-p buffer))
         (order (gethash buffer agent-shell-studio--shell-order)))
    (with-current-buffer buffer
      (agent-shell-restart))
    (let ((new-buffer (get-buffer name)))
      (remhash buffer agent-shell-studio--shell-order)
      (when (and order new-buffer)
        (puthash new-buffer order agent-shell-studio--shell-order))
      (when (and temporary new-buffer)
        (agent-shell-studio--register-temporary-shell new-buffer))
      (setq agent-shell-studio--selected-shell new-buffer)
      (when new-buffer
        (puthash workspace-id new-buffer agent-shell-studio--last-shell)))
    (agent-shell-studio-refresh)
    (message "Restarted %s" name)))

(defun agent-shell-studio-delete-killed ()
  "Offer to delete all Agent Shell buffers whose processes have stopped."
  (interactive)
  (let ((killed-buffers (seq-filter
                         (lambda (buffer)
                           (and (buffer-live-p buffer)
                                (string= (agent-shell-studio-agent--get-status buffer)
                                         "killed")))
                         (mapcar #'get-buffer (agent-shell-buffers)))))
    (if (null killed-buffers)
        (message "No killed buffers to delete")
      (when (yes-or-no-p (format "Delete %d killed buffer%s? "
                                 (length killed-buffers)
                                 (if (= (length killed-buffers) 1) "" "s")))
        (dolist (buffer killed-buffers)
          (kill-buffer buffer))
        (agent-shell-studio-refresh)
        (message "Deleted %d killed buffer%s"
                 (length killed-buffers)
                 (if (= (length killed-buffers) 1) "" "s"))))))

(defun agent-shell-studio-set-mode ()
  "Set session mode for the selected shell."
  (interactive)
  (with-current-buffer (agent-shell-studio--require-shell)
    (unless (derived-mode-p 'agent-shell-mode)
      (user-error "Not an agent-shell buffer"))
    (agent-shell-set-session-mode))
  (agent-shell-studio-refresh))

(defun agent-shell-studio-set-model ()
  "Set session model for the selected shell."
  (interactive)
  (with-current-buffer (agent-shell-studio--require-shell)
    (unless (derived-mode-p 'agent-shell-mode)
      (user-error "Not an agent-shell buffer"))
    (agent-shell-set-session-model))
  (agent-shell-studio-refresh))

(defun agent-shell-studio--rename-target (&optional workspace-only)
  "Return the explicit (KIND . TARGET) for renaming, without activating it.
WORKSPACE-ONLY targets the browsed workspace, otherwise its selected Agent."
  (with-current-buffer (or (agent-shell-studio--buffer)
                           (user-error "No workspace selected"))
    (if workspace-only
        (cons 'workspace
              (car (or (agent-shell-studio--navigation-target)
                       (user-error "No workspace selected"))))
      (cons 'agent (agent-shell-studio--require-shell)))))

(defun agent-shell-studio--read-rename-label (&optional workspace-only)
  "Prompt for the selected Agent's label, or workspace with WORKSPACE-ONLY."
  (pcase (agent-shell-studio--rename-target workspace-only)
    (`(workspace . ,id)
     (read-string "Workspace name (empty for path): " (gethash id agent-shell-studio--titles)))
    (`(agent . ,buffer)
     (read-string "Chat label: " (agent-shell-studio-agent--get-label buffer)))))

;;;###autoload
(defun agent-shell-studio-rename-workspace (title)
  "Set the browsed workspace's display TITLE without changing its identity.
An empty or whitespace-only TITLE restores the repository path.  Saved
workspace slots include this name."
  (interactive (list (agent-shell-studio--read-rename-label t)))
  (unless (stringp title) (user-error "Workspace name must be text"))
  (setq title (string-trim (substring-no-properties title)))
  (unless (or (string-empty-p title) (agent-shell-studio-state--valid-workspace-title-p title))
    (user-error "Workspace name must be a single line without control characters"))
  (let ((id (cdr (agent-shell-studio--rename-target t))))
    (if (string-empty-p title) (remhash id agent-shell-studio--titles)
      (puthash id title agent-shell-studio--titles))
    (with-current-buffer (agent-shell-studio--buffer)
      (setq agent-shell-studio-card--cards-cache nil agent-shell-studio-card--last-rendered-key nil)
      (agent-shell-studio--resync))
    (message "Workspace name: %s" (agent-shell-studio--workspace-label id))))

(defun agent-shell-studio-rename (label)
  "Rename the selected Agent chat to LABEL, regardless of navigation level.
An empty LABEL clears the name.  Use `agent-shell-studio-rename-workspace'
to name its parent workspace."
  (interactive (list (agent-shell-studio--read-rename-label)))
  (with-current-buffer (cdr (agent-shell-studio--rename-target))
    (setq-local agent-shell-studio-agent--label (unless (string-empty-p label) label)))
  (agent-shell-studio-refresh))

(defun agent-shell-studio--move-magit (delta)
  "Swap the selected Magit tab with the Git tab at relative offset DELTA."
  (let* ((buffer (agent-shell-studio--selected-magit))
         (fields (cdr (assoc agent-shell-studio-card--selected-id agent-shell-studio-card--entries)))
         (buffers (mapcar #'agent-shell-studio--git-row-buffer (agent-shell-studio--workspace-row-magits fields)))
         (index (seq-position buffers buffer))
         (target (and index (+ index delta))))
    (if (or (null target) (< target 0) (>= target (length buffers)))
        (message "Magit tab already at the %s" (if (< delta 0) "top" "bottom"))
      (cl-rotatef (nth index buffers) (nth target buffers))
      (puthash agent-shell-studio-card--selected-id (mapcar #'agent-shell-studio--checkout buffers)
               agent-shell-studio--magit-order)
      (agent-shell-studio--resync))))

(defun agent-shell-studio-move-magit-up ()
  "Move the selected Magit tab one position up within its workspace."
  (interactive)
  (agent-shell-studio--move-magit -1))

(defun agent-shell-studio-move-magit-down ()
  "Move the selected Magit tab one position down within its workspace."
  (interactive)
  (agent-shell-studio--move-magit 1))

(defun agent-shell-studio--move-project (delta)
  "Swap the selected workspace with the top-level tab at relative offset DELTA."
  (agent-shell-studio--require-active-workspace)
  (unless agent-shell-studio-card--selected-id
    (user-error "No project selected"))
  (let* ((dirs (mapcar #'car agent-shell-studio-card--entries))
         (dir agent-shell-studio-card--selected-id)
         (idx (seq-position dirs dir))
         (target-idx (and idx (+ idx delta))))
    (if (or (null target-idx) (< target-idx 0)
            (>= target-idx (length dirs)))
        (message "Project already at the %s"
                 (if (< delta 0) "top" "bottom"))
      (let* ((other (nth target-idx dirs))
             (i (gethash dir agent-shell-studio--project-order))
             (j (gethash other agent-shell-studio--project-order)))
        (puthash dir j agent-shell-studio--project-order)
        (puthash other i agent-shell-studio--project-order)
        (agent-shell-studio--resync)))))

(defun agent-shell-studio-move-project-up ()
  "Move the selected project one position up in the tab list."
  (interactive)
  (agent-shell-studio--move-project -1))

(defun agent-shell-studio-move-project-down ()
  "Move the selected project one position down in the tab list."
  (interactive)
  (agent-shell-studio--move-project 1))

(defun agent-shell-studio-promote-project ()
  "Move the selected project straight to the top of the tab list."
  (interactive)
  (agent-shell-studio--require-active-workspace)
  (unless agent-shell-studio-card--selected-id
    (user-error "No project selected"))
  (let ((dirs (mapcar #'car agent-shell-studio-card--entries))
        (dir agent-shell-studio-card--selected-id))
    (if (equal dir (car dirs))
        (message "Project already at the top")
      (puthash dir
               (1- (gethash (car dirs)
                            agent-shell-studio--project-order 0))
               agent-shell-studio--project-order)
      (agent-shell-studio--resync))))

(defun agent-shell-studio-interrupt ()
  "Interrupt the selected shell."
  (interactive)
  (with-current-buffer (agent-shell-studio--require-shell)
    (unless (derived-mode-p 'agent-shell-mode)
      (user-error "Not an agent-shell buffer"))
    (agent-shell-interrupt))
  (agent-shell-studio-refresh))

(defun agent-shell-studio-view-traffic ()
  "View traffic logs for the selected shell."
  (interactive)
  (with-current-buffer (agent-shell-studio--require-shell)
    (unless (derived-mode-p 'agent-shell-mode)
      (user-error "Not an agent-shell buffer"))
    (agent-shell-view-traffic)))

(defun agent-shell-studio-toggle-logging ()
  "Toggle ACP logging."
  (interactive)
  (agent-shell-toggle-logging)
  (agent-shell-studio-refresh))

;;; --- Project-level commands ------------------------------------------

(defun agent-shell-studio--selected-magit ()
  "Magit buffer of the selected project, or signal a user error."
  (agent-shell-studio--require-active-workspace)
  (when (agent-shell-studio--virtual-workspace-p agent-shell-studio-card--selected-id)
    (user-error "%s is a virtual workspace without Magit"
                (agent-shell-studio--workspace-label
                 agent-shell-studio-card--selected-id)))
  (or (when-let* ((entry (assoc agent-shell-studio-card--selected-id
                                agent-shell-studio-card--entries)))
        (agent-shell-studio--default-magit (list entry) agent-shell-studio-card--selected-id))
      (user-error "No magit buffer for %s (press s to open one)"
                  agent-shell-studio-card--selected-id)))

(defun agent-shell-studio--run-in-magit (command)
  "Focus the selected project's magit buffer and call COMMAND."
  (let ((buffer (agent-shell-studio--selected-magit)))
    (unless (buffer-live-p buffer)
      (user-error "Buffer no longer exists"))
    (if-let* ((win (get-buffer-window buffer)))
        (select-window win)
      (pop-to-buffer buffer))
    (call-interactively command)))

(defun agent-shell-studio-pull ()
  "Open the magit pull transient for the selected project."
  (interactive)
  (agent-shell-studio--run-in-magit #'magit-pull))

(defun agent-shell-studio-push ()
  "Open the magit push transient for the selected project."
  (interactive)
  (agent-shell-studio--run-in-magit #'magit-push))

(defun agent-shell-studio-fetch ()
  "Open the magit fetch transient for the selected project."
  (interactive)
  (agent-shell-studio--run-in-magit #'magit-fetch))

(defun agent-shell-studio-branch ()
  "Open the magit branch transient for the selected project."
  (interactive)
  (agent-shell-studio--run-in-magit #'magit-branch))

(defun agent-shell-studio-magit-status ()
  "Open (or create) the magit status buffer for the selected project."
  (interactive)
  (agent-shell-studio--require-active-workspace)
  (unless agent-shell-studio-card--selected-id
    (user-error "No project selected"))
  (when (agent-shell-studio--virtual-workspace-p agent-shell-studio-card--selected-id)
    (user-error "%s is a virtual workspace without Magit"
                (agent-shell-studio--workspace-label
                 agent-shell-studio-card--selected-id)))
  (magit-status-setup-buffer
   (expand-file-name
    (if-let* ((buffer (agent-shell-studio--default-magit
                       agent-shell-studio-card--entries agent-shell-studio-card--selected-id)))
        (agent-shell-studio--buffer-dir buffer)
      agent-shell-studio-card--selected-id)))
  (agent-shell-studio--schedule-refresh 0.5))

(declare-function magit-toplevel "magit-git" (&optional directory))

(defun agent-shell-studio--project-root (dir)
  "Git top level containing DIR, or nil when DIR is in no repository."
  (when (fboundp 'magit-toplevel)
    (let ((default-directory dir))
      (magit-toplevel))))

(defun agent-shell-studio-new-project ()
  "Open a directory as a top-level workspace tab and select it.
Reads any directory from the filesystem.  A directory inside a
repository resolves to that repository's top level, and a workspace
already on the panel is simply selected.

A repository joins the panel through its magit status buffer; any
other directory has no magit buffer to show, so it arrives with a
shell instead.  Press
\\<agent-shell-studio-mode-map>\\[agent-shell-studio-new-shell] afterwards
for further shells.  Opens the panel when it isn\'t already."
  (interactive)
  (unless (agent-shell-studio--buffer)
    (agent-shell-studio-toggle))
  ;; Creating the magit buffer or the shell leaves a different buffer
  ;; current, so hold the panel across the whole command: the
  ;; selection and the entries it reads are buffer-local to it.
  (with-current-buffer (agent-shell-studio--buffer)
    (let* ((input (read-directory-name "Directory: "))
           (dir (file-name-as-directory (expand-file-name input))))
      (unless (file-directory-p dir)
        (user-error "Not a directory: %s" input))
      (let* ((repo (agent-shell-studio--project-root dir))
             (root (file-name-as-directory (or repo dir)))
             (key (if repo
                      (agent-shell-studio--family-id (abbreviate-file-name root))
                    (agent-shell-studio--workspace-id-for-dir
                     (abbreviate-file-name root))))
             (magit (and repo (agent-shell-studio-state--existing-magit root))))
        (cond
         ;; A family can already exist without this checkout's Git child.
         (repo (unless magit
                 (setq magit (save-window-excursion (magit-status-setup-buffer root)))))
         ((assoc key agent-shell-studio-card--entries))
         (t (let ((default-directory root))
              (agent-shell t))))
        (agent-shell-studio--resync)
        (agent-shell-studio--select key magit)
        ;; A shell still finishing its handshake lands on the next pass.
        (unless (assoc key agent-shell-studio-card--entries)
          (agent-shell-studio--schedule-refresh 0.5))))))

;;; --- Window management -----------------------------------------

;;;###autoload
(defun agent-shell-studio-select ()
  "Select the workspace sidebar, or hide it if already selected.
Open the sidebar if necessary and start browsing workspace headers."
  (interactive)
  (agent-shell-studio--ensure-enabled)
  (let* ((buffer (agent-shell-studio--buffer))
         (window (and buffer (get-buffer-window buffer))))
    (cond
     ((and window (eq (selected-window) window))
      (agent-shell-studio-toggle))
     (window
      (set-window-parameter window 'no-other-window nil)
      (select-window window)
      (set-window-parameter window 'no-other-window t)
      (with-current-buffer buffer
        (agent-shell-studio-navigate-up)))
     (t
      (agent-shell-studio-toggle)))))

;;;###autoload
(defun agent-shell-studio-toggle ()
  "Show or hide the workspace sidebar."
  (interactive)
  (agent-shell-studio--ensure-enabled)
  (let* ((buffer (get-buffer-create agent-shell-studio-buffer-name))
         (window (get-buffer-window buffer)))
    (if (and window (window-live-p window))
        (progn (delete-window window) (agent-shell-studio--sync-visibility))
      (let* ((side (if (memq agent-shell-studio-side '(left right))
                       agent-shell-studio-side 'left))
             (window (display-buffer-in-side-window
                      buffer
                      `((side . ,side)
                        (slot . 0)
                        (window-width . ,(min agent-shell-studio-width (max 30 (/ (frame-width) 3))))
                        (preserve-size . (t . nil))
                        (window-parameters
                         . ((no-other-window . t)
                            (no-delete-other-windows . t)))))))
        (with-current-buffer buffer
          (unless (derived-mode-p 'agent-shell-studio-mode)
            (agent-shell-studio-mode))
          (agent-shell-studio--sync-visibility)
          (agent-shell-studio-refresh))
        (set-window-dedicated-p window 'side-panel)
        (set-window-parameter window 'no-other-window t)
        (select-window window)
        (with-current-buffer buffer
          (agent-shell-studio-navigate-up))))))


(defvar agent-shell-studio--pending-refresh nil
  "Coalesced refresh scheduled after a repository or shell changes.")

(defun agent-shell-studio--stop-refresh ()
  "Cancel the refresh timer owned by the current sidebar."
  (when agent-shell-studio--refresh-timer
    (cancel-timer agent-shell-studio--refresh-timer)
    (setq agent-shell-studio--refresh-timer nil)))

(defun agent-shell-studio--refresh-visible ()
  "Refresh only if a sidebar is visible on a live frame."
  (when (and agent-shell-studio-global-mode
             (get-buffer-window agent-shell-studio-buffer-name t))
    (agent-shell-studio-refresh)))

(defun agent-shell-studio--run-pending-refresh ()
  "Consume a coalesced refresh request."
  (setq agent-shell-studio--pending-refresh nil)
  (agent-shell-studio--refresh-visible))

(defun agent-shell-studio--schedule-refresh (delay)
  "Schedule one visible refresh after DELAY seconds."
  (when (and agent-shell-studio-global-mode
             (not agent-shell-studio--pending-refresh)
             (get-buffer-window agent-shell-studio-buffer-name t))
    (setq agent-shell-studio--pending-refresh
          (run-at-time delay nil #'agent-shell-studio--run-pending-refresh))))

(defun agent-shell-studio--sync-visibility (&rest _)
  "Run the periodic status timer only while the sidebar is on screen."
  (when-let* ((buffer (agent-shell-studio--buffer)))
    (with-current-buffer buffer
      (if (and agent-shell-studio-global-mode
               (derived-mode-p 'agent-shell-studio-mode)
               (get-buffer-window buffer t))
          (unless agent-shell-studio--refresh-timer
            (let ((delay (max 0.1 agent-shell-studio-refresh-interval)))
              (setq agent-shell-studio--refresh-timer
                    (run-at-time delay delay #'agent-shell-studio--refresh-visible))))
        (agent-shell-studio--stop-refresh)))))

(defun agent-shell-studio--magit-buffer-killed ()
  "Invalidate status when a Magit status buffer is killed."
  (when (derived-mode-p 'magit-status-mode)
    (agent-shell-studio--invalidate-magit-cache)))

(defun agent-shell-studio--record-completion ()
  "Mark a completed turn unseen unless its shell or viewport is visible."
  (if (agent-shell-studio--shell-visible-p (current-buffer))
      (remhash (current-buffer) agent-shell-studio--unseen-done)
    (puthash (current-buffer) t agent-shell-studio--unseen-done)))

(defun agent-shell-studio--track-visible-selection (&rest _)
  "Synchronise the focused buffer only on frames showing the sidebar."
  (when (get-buffer-window agent-shell-studio-buffer-name (selected-frame))
    (agent-shell-studio--auto-select)))

(defconst agent-shell-studio--hooks
  '((window-size-change-functions . agent-shell-studio-card--on-size-change)
    (pre-redisplay-functions . agent-shell-studio-card--pre-redisplay-pin-start)
    (window-state-change-hook . agent-shell-studio--sync-visibility)
    (window-configuration-change-hook . agent-shell-studio--sync-visibility)
    (window-buffer-change-functions . agent-shell-studio--track-visible-selection)
    (window-state-change-hook . agent-shell-studio--track-visible-selection)
    (magit-status-mode-hook . agent-shell-studio--invalidate-magit-cache)
    (magit-post-refresh-hook . agent-shell-studio--invalidate-magit-cache)
    (kill-buffer-hook . agent-shell-studio--magit-buffer-killed)
    (agent-shell-mode-hook . agent-shell-studio-agent--ensure-turn-timing)
    (agent-shell-studio-agent--restarted-hook . agent-shell-studio--adopt-restarted-shell)
    (agent-shell-studio-agent-prompt-submitted-hook . agent-shell-studio--record-prompt)
    (agent-shell-studio-agent-turn-completed-hook . agent-shell-studio--record-completion)
    (agent-shell-studio-relocate-finished-hook . agent-shell-studio-replace-relocated-shell))
  "Hook registrations owned by the global mode.")

(defun agent-shell-studio--observe-agent-event (&rest args)
  "Update timing and restore readiness before Agent Shell delivers event ARGS."
  (apply #'agent-shell-studio-agent--watch-initialization args)
  (apply #'agent-shell-studio-state--track-agent-initialization args))

;;;###autoload
(define-minor-mode agent-shell-studio-global-mode
  "Track agent events and workspace windows without opening the sidebar."
  :global t :group 'agent-shell-studio
  (if agent-shell-studio-global-mode
      (progn
        (dolist (entry agent-shell-studio--hooks) (add-hook (car entry) (cdr entry)))
        (agent-shell-studio--install-temporary-shell-registration)
        (agent-shell-studio-agent--install-label-preservation)
        (agent-shell-studio-compat--observe-events #'agent-shell-studio--observe-agent-event t)
        (agent-shell-studio-state--install-editor-display-buffer-rule)
        (dolist (buf (agent-shell-buffers))
          (when (buffer-live-p buf) (agent-shell-studio-agent--ensure-turn-timing buf)))
        (agent-shell-studio--sync-visibility))
    (dolist (entry agent-shell-studio--hooks) (remove-hook (car entry) (cdr entry)))
    (advice-remove 'agent-shell-new-temp-shell #'agent-shell-studio--register-temporary-shell)
    (advice-remove 'agent-shell-restart #'agent-shell-studio-agent--preserve-label-on-restart)
    (agent-shell-studio-compat--observe-events #'agent-shell-studio--observe-agent-event nil)
    (setq display-buffer-alist (delete agent-shell-studio-state--editor-display-buffer-rule
                                        display-buffer-alist))
    (when agent-shell-studio--pending-refresh
      (cancel-timer agent-shell-studio--pending-refresh)
      (setq agent-shell-studio--pending-refresh nil))
    (when agent-shell-studio-state--restore-job (agent-shell-studio-state-restore-cancel))
    (when (fboundp 'agent-shell-studio-relocate-cancel-all)
      (agent-shell-studio-relocate-cancel-all))
    (dolist (buf (buffer-list))
      (when (buffer-local-value 'agent-shell-studio-agent--turn-timing-subscription buf)
        (agent-shell-studio-agent--clear-subscription buf)))
    (when-let* ((buffer (agent-shell-studio--buffer))
                ((provided-mode-derived-p (buffer-local-value 'major-mode buffer)
                                          'agent-shell-studio-mode)))
      (with-current-buffer buffer (agent-shell-studio--stop-refresh))
      (delete-windows-on buffer t)
      (kill-buffer buffer))
    (walk-windows (lambda (window)
                    (when (window-parameter window 'agent-shell-studio-layout-role)
                      (set-window-parameter window 'agent-shell-studio-layout-role nil)))
                  'no-minibuf t)
    (dolist (frame (frame-list))
      (set-frame-parameter frame 'agent-shell-studio-selection nil)
      (set-frame-parameter frame 'agent-shell-studio-fallback nil))
    (setq agent-shell-studio--fallback-context nil)))

(defun agent-shell-studio--ensure-enabled ()
  "Enable Agent Shell Studio's event integrations on first use."
  (unless agent-shell-studio-global-mode (agent-shell-studio-global-mode 1)))

;;;###autoload
(defun agent-shell-studio ()
  "Open, select or hide the Agent Shell Studio sidebar."
  (interactive)
  (agent-shell-studio-select))

(defun agent-shell-studio-unload-function ()
  "Detach Studio integrations while preserving user buffers and processes."
  (agent-shell-studio-global-mode -1)
  (dolist (buf (buffer-list))
    (when (local-variable-p 'agent-shell-studio-state--ready-agent-state buf)
      (with-current-buffer buf (kill-local-variable 'agent-shell-studio-state--ready-agent-state))))
  nil)

(provide 'agent-shell-studio)
;;; agent-shell-studio.el ends here
