;;; agent-shell-studio.el --- Manage agent sessions and Git workspaces -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Author: Alexander Dergachev
;; Assisted-by: Codex:gpt-6.2-astra
;; Version: 1.0.0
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
(require 'agent-shell-studio-render)
(require 'agent-shell-studio-picker)
(require 'agent-shell-studio-menu)
(require 'agent-shell-studio-views)

(defvar agent-shell-studio-global-mode)
(defvar agent-shell-studio-relocate-finished-hook)
(autoload 'agent-shell-studio-relocate "agent-shell-studio-relocate" nil t)
(autoload 'agent-shell-studio-manage-queue "agent-shell-studio-queue" nil t)

;;; --- Mode & keymap ----------------------------------------------

(defvar agent-shell-studio--common-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map (make-composed-keymap agent-shell-studio-menu--bindings
                                                 agent-shell-studio-card-mode-map))
    (cl-loop for view in agent-shell-studio--sidebar-views
             for number from 1
             do (define-key map (kbd (format "M-%d" number))
                            (agent-shell-studio--view-command view)))
    (define-key map (kbd "C-n")    #'agent-shell-studio-next)
    (define-key map (kbd "C-p")    #'agent-shell-studio-prev)
    (define-key map (kbd "n")      #'undefined)
    (define-key map (kbd "p")      #'undefined)
    (define-key map (kbd "<down>") #'agent-shell-studio-next)
    (define-key map (kbd "<up>")   #'agent-shell-studio-prev)
    (define-key map (kbd "RET")    #'agent-shell-studio-activate)
    (define-key map [mouse-1]      #'agent-shell-studio-mouse-select)
    (define-key map (kbd "/")      #'agent-shell-studio-jump)
    (define-key map (kbd "g")      #'agent-shell-studio-refresh-full)
    (define-key map (kbd "o")      #'agent-shell-studio-new-project)
    (define-key map (kbd "z")      #'agent-shell-studio-toggle-compact)
    (define-key map (kbd "S")      #'agent-shell-studio-state-save)
    (define-key map (kbd "R")      #'agent-shell-studio-state-restore)
    (define-key map (kbd "D")      #'agent-shell-studio-state-delete)
    map)
  "Navigation and commands shared by all sidebar views.")

(defvar agent-shell-studio-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map agent-shell-studio--common-map)
    (define-key map [escape]       #'agent-shell-studio-navigate-up)
    (define-key map (kbd "^")      #'agent-shell-studio-navigate-up)
    ;; Workspace and Magit tabs can be moved manually.
    (define-key map (kbd "M-n")    #'agent-shell-studio-move-project-down)
    (define-key map (kbd "M-p")    #'agent-shell-studio-move-project-up)
    (define-key map (kbd "C-M-S-n") #'agent-shell-studio-move-magit-down)
    (define-key map (kbd "C-M-S-p") #'agent-shell-studio-move-magit-up)
    (define-key map (kbd "M-<home>") #'agent-shell-studio-promote-project)
    (define-key map (kbd "TAB")    #'agent-shell-studio-toggle-collapse)
    ;; Shell-level commands (dispatch on the selected sub-tab).
    (define-key map (kbd "k")       #'agent-shell-studio-kill)
    (define-key map (kbd "c")       #'agent-shell-studio-new-shell)
    (define-key map (kbd "r")       #'agent-shell-studio-restart-shell)
    (define-key map (kbd "d")       #'agent-shell-studio-delete-killed)
    (define-key map (kbd "x")       #'agent-shell-studio-dismiss-workspace)
    (define-key map (kbd "m")       #'agent-shell-studio-set-mode)
    (define-key map (kbd "M")       #'agent-shell-studio-set-model)
    (define-key map (kbd "N")       #'agent-shell-studio-rename)
    (define-key map (kbd "Q")       #'agent-shell-studio-manage-queue)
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
    (define-key map (kbd "L") #'agent-shell-studio-set-layout)
    map)
  "Keymap for `agent-shell-studio-mode'.
Inherits refresh/help/scroll keys from `agent-shell-studio-card-mode-map'.")

(define-derived-mode agent-shell-studio-mode agent-shell-studio-card-mode "Workspaces"
  "Major mode for the Agent Shell Studio workspace sidebar."
  ;; The global minor mode would otherwise replace the sidebar's right click.
  (setq-local minor-mode-overriding-map-alist
              (cons (cons 'context-menu-mode
                          (make-composed-keymap
                           agent-shell-studio-menu--bindings
                           (or (alist-get 'context-menu-mode minor-mode-overriding-map-alist)
                               context-menu-mode-map)))
                    minor-mode-overriding-map-alist))
  ;; Leading "%e" is the standard out-of-memory indicator; it also forces
  ;; this list to be processed sequentially.  Without a string first,
  ;; mode-line-format would interpret `(SYMBOL THEN ELSE)' as a
  ;; conditional and the prefix would never render.
  (setq header-line-format '(:eval (agent-shell-studio--view-header))
        mode-line-format
        '("%e"
          agent-shell-studio-card-modeline-prefix
          " Studio  "
          (:eval (cond ((not (eq agent-shell-studio--sidebar-view 'workspaces)) "RET visit  ")
                       ((eq agent-shell-studio--navigation-level 'shells) "RET focus · ^ back  ")
                       (t "RET enter  ")))
          (:propertize "?" face bold) " help"))
  (setq agent-shell-studio-card--spec
        (make-agent-shell-studio-card-spec
         :buffer-name agent-shell-studio-buffer-name
         :side (if (memq agent-shell-studio-side '(left right))
                   agent-shell-studio-side 'left)
         :default-width agent-shell-studio-width
         :entries-fn #'agent-shell-studio--sidebar-entries
         :help-keys (append '(("M-1/2/3/4" . "Workspaces / Agents / Git / Terminals")
                              ("RET" . "Enter workspace / focus shell")
                              ("^ / ESC" . "Back to workspaces")
                              ("S-F10" . "Open tab menu (also right-click)")
                              ("C-n/p, ↑/↓" . "Navigate current level")
                              ("M-n/p" . "Move workspace")
                              ("C-M-S-n/p" . "Move Magit")
                              ("M-<home>" . "Project to top")
                              ("S/R/D" . "Save / restore / delete a workspace slot")
                              ("TAB" . "Collapse/expand others")
                              ("/"   . "Search tabs")
                              ("Q"   . "Manage queued prompts")
                              ("g"   . "Refresh including Git")
                              ("c"   . "New shell")
                              ("o"   . "Open directory")
                              ("k"   . "Kill shell/repo")
                              ("r"   . "Restart shell")
                              ("C-c C-c" . "Interrupt shell")
                              ("t"   . "View traffic")
                              ("l"   . "Toggle logging")
                              ("d"   . "Delete killed")
                              ("x"   . "Dismiss a workspace with nothing open")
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
                              ("z"   . "Toggle Compact")
                              ("q"   . "Quit"))
                            agent-shell-studio-card-extra-help-keys)
         :on-select-changed #'agent-shell-studio--on-card-select
         :on-goto #'agent-shell-studio--goto
         :divider-fn #'agent-shell-studio--divider-fn))

  (agent-shell-studio--configure-view)
  (setq agent-shell-studio-card-display-selected-id-function
        #'agent-shell-studio--display-selected-id
        agent-shell-studio-card-render-context-function
        #'agent-shell-studio--render-context)
  ;; The focus bar marks the current tab, so the cursor is not needed.
  (setq cursor-type nil)
  (setq-local line-spacing (agent-shell-studio--line-spacing))
  ;; Fringes in the sidebar's background, so no strip frames the tabs.
  (setq-local face-remapping-alist (cons '(fringe default) face-remapping-alist))
  ;; The focus bar follows the selected window.
  (add-hook 'window-selection-change-functions #'agent-shell-studio--on-focus-change nil t)

  (add-hook 'kill-buffer-hook #'agent-shell-studio--stop-refresh nil t)
  (agent-shell-studio--sync-visibility))

(defun agent-shell-studio--invalidate-magit-cache (&rest _)
  "Invalidate cached magit fields and schedule a refresh.
The magit hooks run inside a buffer of the affected repo, so only
that repo's entry and its family's worktrees are dropped; outside a
magit buffer the whole cache is cleared."
  (if (derived-mode-p 'magit-mode)
      (let ((checkout (agent-shell-studio--checkout (current-buffer))))
        (remhash checkout agent-shell-studio--magit-fields-cache)
        (agent-shell-studio-worktrees-invalidate (agent-shell-studio--family-id checkout)))
    (clrhash agent-shell-studio--magit-fields-cache)
    (agent-shell-studio-worktrees-invalidate))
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
                           for scratch = (and (agent-shell-studio--temporary-shell-p buffer)
                                              (agent-shell-studio-compat--scratch-directory buffer))
                           when scratch collect (agent-shell-studio--terminal-directory-key scratch)))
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

(defun agent-shell-studio--capture-child (id key children table)
  "Pick ID's child from the invoking frame's KEY, else from CHILDREN and TABLE."
  (let* ((frame (frame-parameter nil 'agent-shell-studio-selection))
         (value (plist-get frame key)))
    (if (and (equal id (plist-get frame :workspace-id)) (plist-member frame key)
             (or (null value) (memq value children)))
        value
      (agent-shell-studio--preferred-child id children table))))

(defun agent-shell-studio-capture-workspaces ()
  "Capture every live family, its real checkout buffers and both selections."
  (agent-shell-studio--assign-terminal-owners
   (seq-keep
    (lambda (entry)
      (let* ((id (car entry)) (fields (cdr entry))
             (agents (seq-remove #'agent-shell-studio--temporary-shell-p
                                 (mapcar #'agent-shell-studio--shell-row-buffer (agent-shell-studio--workspace-row-shells fields))))
             (magits (mapcar #'agent-shell-studio--git-row-buffer (agent-shell-studio--workspace-row-magits fields)))
             (agent (agent-shell-studio--capture-child id :agent-buffer agents agent-shell-studio--last-shell))
             (magit (agent-shell-studio--capture-child id :magit-buffer magits agent-shell-studio--last-magit))
             (manual-order (gethash id agent-shell-studio--magit-order))
             (dir (agent-shell-studio--selection-dir id agent)))
        (when (and dir (not (equal id agent-shell-studio--temporary-workspace-id)))
          (append
           (list :id id :directory dir :layout (or (gethash id agent-shell-studio--layout-overrides) :default)
                 :agent-buffers agents :magit-buffers magits :terminal-directories nil
                 :selected-agent agent :selected-magit magit)
           (when manual-order
             (let ((paths (mapcar #'agent-shell-studio--git-row-checkout
                                  (agent-shell-studio--workspace-row-git-children fields))))
               ;; Before the first scan, only open tabs are visible.
               (list :git-tab-order (if (consp (agent-shell-studio--workspace-row-worktrees fields))
                                        paths (delete-dups (append manual-order paths))))))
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
  "Workspace ID to its record for this restore.")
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
      (let ((id (plist-get record :id))
            (order (plist-get record :git-tab-order)))
        (puthash id record agent-shell-studio--restore-records)
        (if order (puthash id order agent-shell-studio--magit-order)
          (remhash id agent-shell-studio--magit-order))
        ;; Idle Git families need a starting path for the worktree scanner.
        (when (and (not (plist-get record :magit-directories)) (not (plist-get record :agent-shells))
                   (file-name-absolute-p id) (not (file-remote-p id)))
          (when-let* ((root (or (and (file-directory-p id) id)
                                (seq-some (lambda (dir)
                                            (unless (file-remote-p dir)
                                              (agent-shell-studio-state--family-checkout dir id)))
                                          (append order (plist-get record :terminal-directories)
                                                  (plist-get record :dired-directories))))))
            (puthash id root agent-shell-studio--known-families)))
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

(defun agent-shell-studio--remember-restored-roles (workspaces)
  "Remember only proven roles in WORKSPACES and return their family contexts."
  (cl-loop with frame = (frame-parameter nil 'agent-shell-studio-selection)
           with manager = (agent-shell-studio--buffer)
           for record in workspaces
           for id = (plist-get record :id)
           for context = (plist-get record :restored-context)
           for roles = (plist-get context :role-buffers)
           for agent = (alist-get :agent-shell roles)
           ;; An all-skipped record did not replace an existing frame layout.
           ;; A card auto-picked by refresh has no such proof of display.
           for displayed = (and (not context) (equal id (plist-get frame :workspace-id)) frame)
           for selected = (or agent (when-let* ((old (plist-get displayed :agent-buffer))
                                                ((buffer-live-p old))) old))
           do (puthash id selected agent-shell-studio--last-shell)
           (puthash id agent agent-shell-studio--restore-selected-agents)
           (puthash id (or (alist-get :magit roles)
                           (when-let* ((old (plist-get displayed :magit-buffer))
                                       ((buffer-live-p old))) old))
                    agent-shell-studio--last-magit)
           (when manager
             (with-current-buffer manager
               (when (equal id agent-shell-studio-card--selected-id)
                 (setq agent-shell-studio--selected-shell selected))))
           when context collect (cons id (plist-put (copy-sequence context) :restored t))))

(defun agent-shell-studio--remember-catalog-selections (workspaces entries)
  "Match saved WORKSPACES against ENTRIES, collecting live entries if nil."
  (let ((live (or entries (agent-shell-studio--live-entries))))
    (dolist (record workspaces)
      (when-let* ((id (plist-get record :id))
                  (fields (cdr (assoc id live))))
        (let* ((directory (agent-shell-studio--terminal-directory-key
                           (plist-get record :selected-magit-directory)))
               (preferred (gethash id agent-shell-studio--restore-selected-agents))
               (ranks (gethash id agent-shell-studio--restored-shell-ranks))
               (agent (if (buffer-live-p preferred) preferred
                        ;; Only successful restore memberships have a saved rank.
                        (cl-loop for row in (agent-shell-studio--workspace-row-shells fields) for buf = (agent-shell-studio--shell-row-buffer row)
                                 when (and ranks (gethash buf ranks) (buffer-live-p buf)) return buf))))
          (if directory
              (when-let* ((git (seq-find
                                (lambda (row)
                                  (equal directory (agent-shell-studio--terminal-directory-key
                                                    (agent-shell-studio--git-row-checkout row))))
                                (agent-shell-studio--workspace-row-magits fields))))
                (puthash id (agent-shell-studio--git-row-buffer git) agent-shell-studio--last-magit))
            (puthash id nil agent-shell-studio--last-magit))
          (if (not (plist-get record :selected-agent-ordinal))
              (progn (puthash id nil agent-shell-studio--restore-selected-agents)
                     (puthash id nil agent-shell-studio--last-shell))
            (when agent
              (puthash id agent agent-shell-studio--restore-selected-agents)
              (puthash id agent agent-shell-studio--last-shell))))))))

(defun agent-shell-studio-remember-selections (workspaces &optional entries)
  "Remember saved selections for WORKSPACES without displaying anything.
Use per-role restore results when supplied, else match the live ENTRIES."
  (if (plist-member (car workspaces) :restored-context)
      (agent-shell-studio--remember-restored-roles workspaces)
    (agent-shell-studio--remember-catalog-selections workspaces entries)))

(defun agent-shell-studio-restore-selection (workspaces)
  "Restore the saved Agent and Magit selections for WORKSPACES.
Activate the first workspace in saved order that has a live entry."
  (let ((manager (get-buffer-create agent-shell-studio-buffer-name)))
    (with-current-buffer manager
      (unless (derived-mode-p 'agent-shell-studio-mode) (agent-shell-studio-mode))
      (agent-shell-studio-card--refresh)
      (let ((contexts (agent-shell-studio-remember-selections workspaces agent-shell-studio-card--entries))
            (proven (plist-member (car workspaces) :restored-context)))
        (cl-loop for record in workspaces
                 for id = (plist-get record :id)
                 for context = (cdr (assoc id contexts))
                 when (and (or (not proven) context) (assoc id agent-shell-studio-card--entries))
                 return (let ((agent (gethash id agent-shell-studio--restore-selected-agents)))
                          (agent-shell-studio--select id (or agent (alist-get :magit (plist-get context :role-buffers)))
                                                     t context)
                          (or context (agent-shell-studio-current-selection))))))))

;;; --- Refresh -------------------------------------------------------

(defun agent-shell-studio-refresh-full ()
  "Refresh the sidebar, including cached Git data and rendered rows."
  (interactive)
  (clrhash agent-shell-studio--magit-fields-cache)
  (agent-shell-studio-repository-clear-cache)
  (agent-shell-studio-worktrees-invalidate)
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
        (set-window-dedicated-p window dedicated)))
    (when-let* ((frame (window-frame window))
                (role (frame-parameter frame 'agent-shell-studio-compact-role))
                ((eq role (window-parameter window 'agent-shell-studio-layout-role)))
                (selection (frame-parameter frame 'agent-shell-studio-selection)))
      (setf (plist-get selection :compact-buffer) buffer))))

(defun agent-shell-studio--reconcile-pane (role buffer)
  "Update an existing ROLE pane to BUFFER, or collapse it if unavailable."
  (when-let* ((window (agent-shell-studio-state--layout-window-for-role role)))
    (cond ((buffer-live-p buffer) (agent-shell-studio--replace-pane-buffer window buffer))
          ((eq window (window-main-window))
           (set-window-parameter window 'agent-shell-studio-layout-role nil)
           (set-window-dedicated-p window nil)
           (set-window-buffer window (get-buffer-create " *Workspace Empty*")))
          (t (delete-window window)))))

(defun agent-shell-studio--repair-closed-agent (selection)
  "Replace the dead Agent of frame SELECTION with a sibling, or close its pane.
Run in the sidebar buffer before following Emacs's window history."
  (when-let* ((closed (plist-get selection :agent-buffer))
              ((not (buffer-live-p closed)))
              (pane (agent-shell-studio-state--layout-window-for-role :agent-shell))
              (id (plist-get selection :workspace-id)))
    (let* ((previous (cdr (assoc id agent-shell-studio-card--entries)))
           (following (and previous (cdr (memq closed (agent-shell-studio--children previous)))))
           (focused (eq pane (selected-window)))
           (browsed (and (equal agent-shell-studio--navigation-id id)
                         (eq agent-shell-studio--navigation-child closed)))
           (agent-shell-studio--selecting t)
           (agent-shell-studio-state-side-panels nil))
      (agent-shell-studio-card--refresh)
      (let* ((fields (cdr (assoc id agent-shell-studio-card--entries)))
             (agents (and fields (mapcar #'agent-shell-studio--shell-row-buffer
                                         (agent-shell-studio--workspace-row-shells fields))))
             (next (or (seq-find (lambda (buffer) (memq buffer agents)) following) (car agents))))
        (if next
            (agent-shell-studio--select id next)
          (setf (plist-get selection :agent-buffer) nil
                (alist-get :agent-shell (plist-get selection :role-buffers)) nil)
          (when (eq agent-shell-studio--selected-shell closed)
            (setq agent-shell-studio--selected-shell nil))
          (when (or focused browsed
                    (and (not fields) (eq agent-shell-studio--selection-frame (selected-frame))))
            ;; A non-Git workspace can disappear with its only agent.
            (unless fields
              (setq agent-shell-studio-card--selection-cleared t
                    agent-shell-studio-card--selected-id nil
                    agent-shell-studio--selected-shell nil))
            (setq agent-shell-studio--navigation-child nil agent-shell-studio--navigation-role nil)
            (agent-shell-studio-navigate-up))
          (when-let* (focused (sidebar (get-buffer-window (current-buffer) (selected-frame))))
            (select-window sidebar))
          (if (frame-parameter nil 'agent-shell-studio-compact-role)
              (agent-shell-studio--reapply-compact selection)
            (agent-shell-studio--reconcile-pane :agent-shell nil)))
        t))))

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
            (if (frame-parameter frame 'agent-shell-studio-compact-role)
                (agent-shell-studio--reapply-compact selection)
              (agent-shell-studio--reconcile-pane :magit git)
              (when (agent-shell-studio-state--layout-window-for-role :terminal)
                (agent-shell-studio--reconcile-pane
                 :terminal (and directory (agent-shell-studio-terminal-for-directory directory))))
              (when (agent-shell-studio-state--layout-window-for-role :dired)
                (agent-shell-studio--reconcile-pane
                 :dired (agent-shell-studio-state--dired-buffer directory)))
              (set-frame-parameter frame 'agent-shell-studio-selection
                                   (plist-put selection :magit-buffer git)))))))))

(defun agent-shell-studio--sync-checkout-panes (id agent)
  "Follow the selected checkout in workspace ID without changing AGENT.
Only show existing terminals and Dired buffers.  Rebuild the layout once
if a pane appears or disappears, keeping the other windows intact otherwise."
  (let* ((context (agent-shell-studio--selection-context id agent))
         (layout (agent-shell-studio--effective-layout id (plist-get context :directory) agent))
         (hidden (agent-shell-studio-state-hidden-roles id))
         replacements resize)
    (dolist (role '(:terminal :dired))
      (let ((window (agent-shell-studio-state--layout-window-for-role role))
            (buffer (and (agent-shell-studio-state--layout-has-leaf-p layout role)
                         (not (memq role hidden))
                         (agent-shell-studio--role-buffer role context))))
        (cond ((and window (buffer-live-p buffer)) (push (cons window buffer) replacements))
              ((or window (buffer-live-p buffer)) (setq resize t)))))
    (if resize
        (agent-shell-studio--apply-layout id agent context)
      (pcase-dolist (`(,window . ,buffer) replacements)
        (agent-shell-studio--replace-pane-buffer window buffer)))))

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
             (shell (plist-get context :agent-buffer))
             (previous (gethash workspace-id agent-shell-studio--layout-overrides))
             applied)
        ;; The renderer resolves the effective layout from this override.
        ;; Keep the preference only if the corresponding windows were applied.
        (unwind-protect
            (progn
              (if (eq layout :default)
                  (remhash workspace-id agent-shell-studio--layout-overrides)
                (puthash workspace-id layout agent-shell-studio--layout-overrides))
              (agent-shell-studio--apply-layout workspace-id shell context)
              (setq applied t))
          (unless applied
            (if previous
                (puthash workspace-id previous agent-shell-studio--layout-overrides)
              (remhash workspace-id agent-shell-studio--layout-overrides))))
        (message "Workspace %s layout → %s"
                 (agent-shell-studio--workspace-label workspace-id)
                 (if (eq layout :default)
                     "default (inherit)"
                   layout))))))

(defun agent-shell-studio--open-git-placeholder (placeholder)
  "Open Magit for the checkout of Git tab PLACEHOLDER and return its buffer.
The buffer is created without being shown, and the sidebar's entries
are collected again so that it replaces the placeholder."
  (let* ((checkout (nth 1 placeholder))
         (agent-shell-studio--selecting t)
         (buffer (or (seq-find (lambda (buffer)
                                 (and (agent-shell-studio--magit-child-p buffer)
                                      (agent-shell-studio--same-checkout-p
                                       (agent-shell-studio--checkout buffer) checkout)))
                               (buffer-list))
                     (save-window-excursion
                       (magit-status-setup-buffer (expand-file-name checkout))))))
    (when-let* ((manager (agent-shell-studio--buffer)))
      (with-current-buffer manager
        (setq agent-shell-studio-card--entries (agent-shell-studio--sidebar-entries))))
    buffer))

(defun agent-shell-studio--idle-git-tab (id)
  "Return the Git tab to open when workspace ID has no live Agent or Magit.
Such a workspace is a Git family whose buffers have all closed; opening
it opens Magit for its first worktree, usually the main checkout."
  (when-let* ((fields (cdr (assoc (agent-shell-studio--family-id id) agent-shell-studio-card--entries)))
              ((null (agent-shell-studio--workspace-row-shells fields)))
              ((null (agent-shell-studio--workspace-row-magits fields))))
    (seq-find #'agent-shell-studio--git-placeholder-p
              (mapcar #'agent-shell-studio--git-row-buffer (agent-shell-studio--workspace-row-git-children fields)))))

(defun agent-shell-studio--select (dir shell &optional skip-layout restored)
  "Select DIR and an Agent or Magit child SHELL, independently.
A Git tab placeholder as SHELL opens Magit for its checkout first.
Family switches apply a full layout; child switches replace only their
existing tagged role window.  SKIP-LAYOUT updates selection state only.
A RESTORED context supplies the exact Agent selection, including nil."
  (let* ((shell (or shell (and (not restored) (agent-shell-studio--idle-git-tab dir))))
         (shell (if (agent-shell-studio--git-placeholder-p shell)
                    (agent-shell-studio--open-git-placeholder shell)
                  shell))
         (dir (agent-shell-studio--family-id dir))
         (frame-selection (frame-parameter nil 'agent-shell-studio-selection))
         (frame-id (plist-get frame-selection :workspace-id))
         (frame-agent (plist-get frame-selection :agent-buffer))
         (family-changed (not (equal (if (assoc frame-id agent-shell-studio-card--entries)
                                         frame-id agent-shell-studio-card--selected-id) dir)))
         (git-p (agent-shell-studio--magit-child-p shell))
         (restored (or restored (and (or (not shell) git-p) (not frame-agent) (equal dir frame-id)
                                     (plist-get frame-selection :restored)
                                     (agent-shell-studio--frame-layout-context frame-selection t))))
         (agent (cond (restored (plist-get restored :agent-buffer))
                      (git-p
                       (or (and (equal frame-id dir) (buffer-live-p frame-agent) frame-agent)
                           (and (not family-changed) (equal dir agent-shell-studio-card--selected-id)
                                agent-shell-studio--selected-shell)
                           (agent-shell-studio--default-shell agent-shell-studio-card--entries dir)))
                      (t (or shell (agent-shell-studio--default-shell agent-shell-studio-card--entries dir)))))
         (role (if git-p :magit :agent-shell))
         (agent-shell-studio--selecting t))
    (when (or agent restored) (puthash dir agent agent-shell-studio--last-shell))
    (when git-p (puthash dir shell agent-shell-studio--last-magit))
    (cond ((and git-p (eq agent-shell-studio--sidebar-view 'git))
           (setq agent-shell-studio--view-cursor (agent-shell-studio--checkout shell)))
          ((and shell (not git-p) (eq agent-shell-studio--sidebar-view 'agents))
           (setq agent-shell-studio--view-cursor shell)))
    (setq agent-shell-studio--selection-frame (selected-frame)
          agent-shell-studio-card--selected-id dir agent-shell-studio--selected-shell agent
          agent-shell-studio--navigation-id dir
          agent-shell-studio--navigation-role role
          agent-shell-studio--navigation-child
          (or shell agent (if restored (alist-get :magit (plist-get restored :role-buffers))
                            (agent-shell-studio--default-magit agent-shell-studio-card--entries dir))))
    (unless skip-layout
      (if family-changed (agent-shell-studio--apply-layout dir agent)
        ;; A refresh may already have remembered a fallback while the
        ;; actual pane still shows scratch after its previous buffer died.
        (when-let* (shell (window (agent-shell-studio-state--layout-window-for-role role)))
          (agent-shell-studio--replace-pane-buffer window shell))
        (when (and git-p (not (frame-parameter nil 'agent-shell-studio-compact-role)))
          (agent-shell-studio--sync-checkout-panes dir agent))))
    (cond ((equal dir frame-id)
           (setf (plist-get frame-selection :agent-buffer) agent)
           (when git-p (setf (plist-get frame-selection :magit-buffer) shell)))
          ((and skip-layout frame-id)
           ;; A selection-only restore need not describe the previous layout.
           (set-frame-parameter nil 'agent-shell-studio-selection nil)))
    ;; Git-only selection must not acknowledge an undisplayed Agent.
    (when (and agent (or (and shell (not git-p))
                         (and (buffer-live-p agent) (get-buffer-window agent t))))
      (remhash agent agent-shell-studio--unseen-done)
      (unless (equal (gethash agent agent-shell-studio--status-log) "Waiting")
        (agent-shell-studio--observe-attention agent nil)))
    (agent-shell-studio--resync)))

(defun agent-shell-studio--navigation-target ()
  "Return the browsing target as (WORKSPACE-ID . CHILD), or nil.
Recover missing family or child cursors without activating a layout."
  (let* ((id (if (eq agent-shell-studio--navigation-level 'shells)
                 agent-shell-studio-card--selected-id agent-shell-studio--navigation-id))
         (entry (or (assoc id agent-shell-studio-card--entries)
                    (assoc agent-shell-studio-card--selected-id agent-shell-studio-card--entries)
                    (unless agent-shell-studio-card--selection-cleared
                      (car agent-shell-studio-card--entries)))))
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

(cl-defun agent-shell-studio--navigation-range (data)
  "Return the browsing target's inclusive line range in card DATA."
  (unless (eq agent-shell-studio--sidebar-view 'workspaces)
    (cl-return-from agent-shell-studio--navigation-range
      (agent-shell-studio-card--card-line-range agent-shell-studio--view-cursor
                                                (plist-get data :card-positions)
                                                (length (plist-get data :lines)) t)))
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
      ;; The family header is two rows.
      (cons start (1+ start)))))

(defun agent-shell-studio--line-spacing ()
  "Return the sidebar's `line-spacing' for `agent-shell-studio-row-spacing'."
  (when (and (numberp agent-shell-studio-row-spacing) (> agent-shell-studio-row-spacing 0))
    (let ((spacing (float agent-shell-studio-row-spacing)))
      (if (>= emacs-major-version 31)
          (cons (/ spacing 2) (/ spacing 2))
        spacing))))

(defun agent-shell-studio--render-context ()
  "Return the view, browsing state and visible buffers used to draw rows.
The Agents view also needs the workspace catalogue for branch labels.
While the minibuffer is open, keep the focus of its original window."
  (let ((window (if (minibufferp (window-buffer (selected-window)))
                    (minibuffer-selected-window)
                  (selected-window))))
    (list :view agent-shell-studio--sidebar-view
          :workspaces (and (eq agent-shell-studio--sidebar-view 'agents) agent-shell-studio-card--entries)
          :focused (and (window-live-p window) (eq (window-buffer window) (current-buffer)))
          :level agent-shell-studio--navigation-level
          :child (and (eq agent-shell-studio--sidebar-view 'workspaces)
                      (eq agent-shell-studio--navigation-level 'shells)
                      (cdr (agent-shell-studio--navigation-target)))
          :shown (mapcar #'window-buffer (window-list nil 'never)))))

(defun agent-shell-studio--on-focus-change (window)
  "Redraw the sidebar in WINDOW when it gains or loses focus."
  (when-let* (((window-live-p window))
              (buffer (window-buffer window)))
    (with-current-buffer buffer
      (when (derived-mode-p 'agent-shell-studio-mode)
        (agent-shell-studio-card--render)
        (agent-shell-studio--position-at-navigation)))))

(defun agent-shell-studio--display-selected-id ()
  "Return the workspace or flat tab to highlight in the panel."
  (if (eq agent-shell-studio--sidebar-view 'workspaces)
      (car (agent-shell-studio--navigation-target))
    agent-shell-studio--view-cursor))

(defun agent-shell-studio--position-at-navigation ()
  "Place point on the visible navigation target without scrolling."
  (when agent-shell-studio-card--spec
    (when-let* ((range (agent-shell-studio--navigation-range
                       (agent-shell-studio-card--cards-data))))
      (let* ((win (get-buffer-window (current-buffer)))
             (height (agent-shell-studio-card--current-height))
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
           (height (agent-shell-studio-card--current-height))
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
      (setq agent-shell-studio-card--viewport-offset offset)
      (agent-shell-studio-card--render)
      (agent-shell-studio--position-at-navigation)
      (force-mode-line-update))))

(cl-defun agent-shell-studio--move (delta)
  "Move DELTA headers, or shells within the entered workspace.
Header browsing highlights and expands the tab only in the manager;
shell browsing previews it in normal layouts, but never visits it in Compact."
  (unless (eq agent-shell-studio--sidebar-view 'workspaces)
    (cl-return-from agent-shell-studio--move (agent-shell-studio--view-move delta)))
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
      (if (and shells-p (not (frame-parameter nil 'agent-shell-studio-compact-role)))
          (agent-shell-studio--select (car new) (cdr new))
        (setq agent-shell-studio--navigation-id (car new))
        (when shells-p
          (setq agent-shell-studio--navigation-child (cdr new)
                agent-shell-studio--navigation-role
                (if (agent-shell-studio--git-child-p (cdr new)) :magit :agent-shell)))
        (agent-shell-studio--show-navigation)))))

(cl-defun agent-shell-studio-activate ()
  "Visit a flat tab, enter a workspace or focus its selected child pane.
Entering applies the layout and keeps focus in the sidebar.  Invoke
the command again to focus the selected Agent or Magit pane if visible."
  (interactive)
  (unless (eq agent-shell-studio--sidebar-view 'workspaces)
    (cl-return-from agent-shell-studio-activate
      (agent-shell-studio--view-visit agent-shell-studio--view-cursor)))
  (when-let* ((target (agent-shell-studio--navigation-target)))
    (if (eq agent-shell-studio--navigation-level 'shells)
        (progn
          (when (and (frame-parameter nil 'agent-shell-studio-compact-role) (cdr target))
            (agent-shell-studio--select (car target) (cdr target)))
          (agent-shell-studio--goto agent-shell-studio-card--selected-id))
      (setq agent-shell-studio--navigation-level 'shells)
      (agent-shell-studio--select (car target) nil t)
      (let ((frame (frame-parameter nil 'agent-shell-studio-selection)))
        (apply #'agent-shell-studio--apply-layout (car target) agent-shell-studio--selected-shell
               (when (and (plist-get frame :restored) (equal (car target) (plist-get frame :workspace-id)))
                 (list (agent-shell-studio--frame-layout-context frame t)))))
      (agent-shell-studio--show-navigation))))

(defun agent-shell-studio-navigate-up ()
  "Return to workspace-header browsing without changing the active layout."
  (interactive)
  (setq agent-shell-studio--navigation-level 'workspaces
        agent-shell-studio--navigation-id agent-shell-studio-card--selected-id)
  (agent-shell-studio--show-navigation))

(defun agent-shell-studio-next ()
  "Browse the next workspace or tab in this sidebar view."
  (interactive)
  (agent-shell-studio--move 1))

(defun agent-shell-studio-prev ()
  "Browse the previous workspace or tab in this sidebar view."
  (interactive)
  (agent-shell-studio--move -1))

(defun agent-shell-studio--on-card-select (dir)
  "Spec `on-select-changed' hook — card-level selection fell back to DIR."
  (agent-shell-studio--select dir nil))

(defun agent-shell-studio--visit-terminal (buffer)
  "Focus terminal BUFFER on this frame, using its workspace pane when available."
  (when (eq agent-shell-studio--sidebar-view 'terminals)
    (setq agent-shell-studio--view-cursor buffer))
  (let* ((origin (agent-shell-studio-terminal-launch-directory buffer))
         (dir (or (agent-shell-studio--terminal-directory-key origin)
                  (buffer-local-value 'default-directory buffer)))
         (repository (agent-shell-studio-repository-context origin))
         (id (or (plist-get repository :id) dir))
         (fields (and origin (cdr (assoc id agent-shell-studio-card--entries))))
         (frame (frame-parameter nil 'agent-shell-studio-selection))
         (compact (frame-parameter nil 'agent-shell-studio-compact-role))
         (same-workspace (equal id (plist-get frame :workspace-id))))
    (when (and (or fields compact)
               (not (and same-workspace (get-buffer-window buffer (selected-frame)))))
      (let* ((context (cond ((and fields same-workspace)
                             (agent-shell-studio--frame-layout-context frame t))
                            (fields (agent-shell-studio--selection-context id))
                            (t (list :workspace-id id :directory dir
                                     :role-buffers (list (list :agent-shell) (list :magit))))))
             (roles (plist-get context :role-buffers))
             (row (agent-shell-studio--terminal-worktree repository agent-shell-studio-card--entries))
             (child (and row (agent-shell-studio--git-row-buffer row)))
             (git (and (buffer-live-p child) child)))
        (when git (setf (alist-get :magit roles) git))
        (setf (alist-get :terminal roles) buffer
              (plist-get context :role-buffers) roles)
        (when fields (agent-shell-studio--select id git t context))
        (if compact
            (agent-shell-studio-state--apply-context context :view (cons :terminal buffer))
          (agent-shell-studio--apply-layout id (plist-get context :agent-buffer) context))))
    (select-window (or (get-buffer-window buffer (selected-frame))
                       (display-buffer buffer '(display-buffer-pop-up-window (reusable-frames . nil)))
                       (user-error "Cannot display %s on this frame" (buffer-name buffer))))))

(cl-defun agent-shell-studio--goto (dir &key visit header)
  "Focus DIR's selected child if visible on this frame.
With VISIT, ensure the target is displayed.  A hidden or omitted role
can be visited without changing the workspace's visibility preferences.
In Compact, a child visit replaces the pane; a HEADER retains its role."
  (let* ((target (or agent-shell-studio--navigation-child agent-shell-studio--selected-shell
                     (agent-shell-studio--default-magit agent-shell-studio-card--entries dir)))
         (role (if (agent-shell-studio--magit-child-p target) :magit :agent-shell))
         (window (and (buffer-live-p target) (get-buffer-window target (selected-frame)))))
    (when-let* ((shown (frame-parameter nil 'agent-shell-studio-compact-role)))
      (cl-return-from agent-shell-studio--goto
        (if (and (not header) (buffer-live-p target))
            (agent-shell-studio--toggle-role role target)
          (when-let* ((pane (agent-shell-studio-state--layout-window-for-role shown)))
            (select-window pane)))))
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
  "Select the sub-tab or workspace header at mouse EVENT and focus its pane.
A clicked Agent or Git tab is displayed if it is not already, as from
the jump picker: before the workspace was entered, the frame has no
Studio pane for it to replace."
  (interactive "e")
  (mouse-set-point event)
  (when-let* ((row (line-beginning-position))
              (dir (agent-shell-studio-card--mouse-target-id row)))
    (if (eq agent-shell-studio--sidebar-view 'workspaces)
        (let ((shell (or (get-text-property row 'agent-shell-studio-shell)
                         (get-text-property row 'agent-shell-studio-magit))))
          (agent-shell-studio--select dir shell)
          (agent-shell-studio--goto dir :visit shell :header (not shell)))
      (agent-shell-studio--view-visit dir))))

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
                (when (and same-family (not (frame-parameter nil 'agent-shell-studio-compact-role))
                           (agent-shell-studio--magit-child-p buf)
                           (not (eq previous-git buf)))
                  (let ((agent-shell-studio--selecting t))
                    (agent-shell-studio--sync-checkout-panes id agent-shell-studio--selected-shell)))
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

;;;###autoload
(defun agent-shell-studio-jump ()
  "Select a workspace, Agent session, Git checkout or open terminal.
Search by workspace name, path, shell label, Git branch, status or kind.
Helm also lists live terminals by buffer name and launch directory.
Use Helm if available and `agent-shell-studio-jump-use-helm' is
non-nil, otherwise use `completing-read'.  In either picker,
`agent-shell-studio-jump-split-by-type' controls the grouping."
  (interactive)
  (agent-shell-studio--ensure-enabled)
  (unless (agent-shell-studio--buffer)
    (agent-shell-studio-toggle))
  (with-current-buffer (agent-shell-studio--buffer)
    (agent-shell-studio-card--refresh)
    (agent-shell-studio--jump-read)))

(defun agent-shell-studio--frame-layout-context (selection &optional catalog)
  "Resolve frame SELECTION against the sidebar CATALOG, or the applied layout."
  (let* ((id (plist-get selection :workspace-id))
         (agent (plist-get selection :agent-buffer))
         (agent (and (buffer-live-p agent) agent))
         (git (plist-get selection :magit-buffer))
         (applied (plist-get selection :role-buffers))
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
    (when (and catalog (plist-get selection :restored))
      ;; Another frame may have selected children omitted from this slot.
      (unless (plist-get selection :agent-buffer)
        (setf (plist-get context :agent-buffer) nil (alist-get :agent-shell roles) nil))
      (unless git (setf (alist-get :magit roles) nil))
      (when (eq git (alist-get :magit applied))
        (let ((terminal (alist-get :terminal applied)))
          (setf (alist-get :terminal roles) (and (buffer-live-p terminal) terminal))))
      (setq context (plist-put context :role-buffers roles)))
    (if (plist-get selection :restored) (plist-put context :restored t) context)))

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
         ((and id (frame-parameter nil 'agent-shell-studio-compact-role))
          ;; A terminal-only workspace has no card.  Opening the sidebar
          ;; must not silently make its first unrelated card this frame's target.
          (agent-shell-studio--frame-layout-context selection))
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
                (dolist (role '(:magit :terminal :dired))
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
                    (or (frame-parameter nil 'agent-shell-studio-compact-role)
                        (buffer-live-p (plist-get layout :agent-buffer))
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
      (:dired (agent-shell-studio-state--dired-buffer
               (agent-shell-studio--checkout-directory context)))
      (:terminal (agent-shell-studio-terminal-for-directory
                  (agent-shell-studio--checkout-directory context)))))))

(defun agent-shell-studio--create-role-buffer (role context)
  "Create ROLE's buffer for CONTEXT without retaining incidental windows."
  (let ((default-directory
         (expand-file-name
          (if (memq role '(:terminal :dired))
              (agent-shell-studio--checkout-directory context)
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
        (:dired (agent-shell-studio-state--open-dired default-directory))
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

;;;###autoload
(defun agent-shell-studio-toggle-compact ()
  "Show one Studio pane beside the sidebar, or restore this workspace's layout.
Compact belongs to the selected frame.  It does not change the workspace's
hidden panes or start processes.  Use the pane commands to switch roles."
  (interactive)
  (agent-shell-studio--ensure-enabled)
  (agent-shell-studio--require-active-workspace)
  (let* ((context (agent-shell-studio--toggle-context))
         (window (selected-window))
         (child (and (eq (window-buffer window) (agent-shell-studio--buffer))
                     (with-current-buffer (window-buffer window)
                       (and (eq agent-shell-studio--navigation-level 'shells)
                            (cdr (agent-shell-studio--navigation-target))))))
         (view (cond ((frame-parameter nil 'agent-shell-studio-compact-role) 'normal)
                     ((window-parameter window 'agent-shell-studio-layout-role)
                      (cons (window-parameter window 'agent-shell-studio-layout-role)
                            (window-buffer window)))
                     ((agent-shell-studio--magit-child-p child) :magit)
                     (t :agent-shell))))
    (agent-shell-studio-state--apply-context context :view view)))

(defun agent-shell-studio--visible-role-window (role buffer compact exact)
  "Return ROLE's usable window for BUFFER, or nil if it must be shown.
In COMPACT view, an EXACT visit requests BUFFER rather than a related subview."
  (when-let* ((pane (agent-shell-studio-state--layout-window-for-role role)))
    (with-current-buffer (window-buffer pane)
      (when (cond ((eq (current-buffer) buffer) t)
                  ((or exact (eq role :dired)) nil)
                  ((not compact) (or (buffer-live-p buffer)
                                     (and (eq role :magit) (derived-mode-p 'magit-mode))))
                  ((eq role :agent-shell)
                   (and (buffer-live-p buffer) (eq buffer (agent-shell-studio-compat--current-shell))))
                  ((eq role :magit)
                   (and (derived-mode-p 'magit-mode)
                        (eq buffer (plist-get (frame-parameter nil 'agent-shell-studio-selection)
                                              :magit-buffer)))))
        pane))))

(cl-defun agent-shell-studio--toggle-role (role &optional target)
  "Focus ROLE, hide it when already focused, or show and focus it.
In Compact, show TARGET or the role's current buffer without hiding it."
  (agent-shell-studio--require-active-workspace)
  (require 'agent-shell-studio-state)
  (let* ((workspace-selected (agent-shell-studio-current-selection))
         (context (agent-shell-studio--toggle-context))
         (id (plist-get context :workspace-id))
         (dir (plist-get context :directory))
         (agent (agent-shell-studio--role-buffer :agent-shell context))
         (layout (agent-shell-studio--effective-layout id dir agent))
         (compact (frame-parameter nil 'agent-shell-studio-compact-role))
         (buffer (or target (agent-shell-studio--role-buffer role context)))
         (visible (agent-shell-studio--visible-role-window role buffer compact target))
         (selected (selected-window))
         (selection (frame-parameter nil 'agent-shell-studio-selection))
         (fallback (frame-parameter nil 'agent-shell-studio-fallback))
         (previous-fallback agent-shell-studio--fallback-context)
         (window-persistent-parameters
          (cons '(agent-shell-studio-layout-role . t) window-persistent-parameters))
         configuration
         (selected-buffer (window-buffer selected))
         (selected-role (window-parameter selected 'agent-shell-studio-layout-role))
         (was-hidden (memq role (agent-shell-studio-state-hidden-roles id))))
    (unless (or compact (agent-shell-studio-state--layout-has-leaf-p layout role))
      (user-error "The workspace layout has no %s pane" (substring (symbol-name role) 1)))
    (when (and visible (or compact (not (eq visible selected))))
      (cl-return-from agent-shell-studio--toggle-role (select-window visible)))
    (setq configuration (current-window-configuration))
    (unless (or visible (buffer-live-p buffer))
      (setq buffer (agent-shell-studio--create-role-buffer role context)))
    (unless (or visible (buffer-live-p buffer))
      (user-error "Could not create the workspace %s buffer" role))
    (when (eq role :agent-shell)
      (setq agent buffer)
      ;; New virtual shells can have a new real directory while retaining
      ;; their top-level workspace identity.
      (setq dir (agent-shell-studio--selection-dir id agent)))
    (setq context (copy-sequence context))
    (setq context (plist-put context :directory dir)
          context (plist-put context :agent-buffer agent))
    ;; Resolve Dired by checkout on each render so that entering another
    ;; directory in the pane does not leave a stale root buffer pinned.
    (when (if (eq role :dired)
              (assq role (plist-get context :role-buffers))
            (or compact (plist-member context :role-buffers)))
      (let ((roles (copy-tree (plist-get context :role-buffers))))
        (setf (alist-get role roles) buffer)
        (setq context (plist-put context :role-buffers roles))))
    (unless compact (agent-shell-studio-state-set-role-hidden id role visible))
    (condition-case err
        (progn
          ;; Before the sidebar has a selection, a terminal/editor alone
          ;; may not yet have a card.  Opening the sidebar here would select
          ;; an unrelated existing card and retarget the very next toggle.
          (let ((agent-shell-studio-state-side-panels
                 (and workspace-selected agent-shell-studio-state-side-panels)))
            (agent-shell-studio-state--apply-context context :layout layout :view (and compact role)))
          (unless workspace-selected
            (setq agent-shell-studio--fallback-context context)
            (set-frame-parameter nil 'agent-shell-studio-fallback context))
          ;; The layout may have opened the sidebar for the first time.
          (unless target (agent-shell-studio--remember-toggle-context context))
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
       (unless compact (agent-shell-studio-state-set-role-hidden id role was-hidden))
       (set-frame-parameter nil 'agent-shell-studio-selection selection)
       (set-frame-parameter nil 'agent-shell-studio-compact-role compact)
       (set-frame-parameter nil 'agent-shell-studio-fallback fallback)
       (setq agent-shell-studio--fallback-context previous-fallback)
       (set-window-configuration configuration)
       (signal (car err) (cdr err))))))

;;;###autoload
(defun agent-shell-studio-toggle-agent-shell ()
  "Focus the Agent Shell pane, show it if hidden, or hide it if focused."
  (interactive)
  (agent-shell-studio--ensure-enabled)
  (agent-shell-studio--toggle-role :agent-shell))

;;;###autoload
(defun agent-shell-studio-toggle-editor ()
  "Focus the shared editor pane, show it if hidden, or hide it if focused."
  (interactive)
  (agent-shell-studio--ensure-enabled)
  (agent-shell-studio--toggle-role :editor))

;;;###autoload
(defun agent-shell-studio-toggle-magit ()
  "Focus the Magit status pane, show it if hidden, or hide it if focused."
  (interactive)
  (agent-shell-studio--ensure-enabled)
  (agent-shell-studio--toggle-role :magit))

;;;###autoload
(defun agent-shell-studio-toggle-terminal ()
  "Focus the terminal pane, show it if hidden, or hide it if focused."
  (interactive)
  (agent-shell-studio--ensure-enabled)
  (agent-shell-studio--toggle-role :terminal))

;;;###autoload
(defun agent-shell-studio-toggle-dired ()
  "Open or focus Dired for this workspace's checkout, or hide it if focused.
In Compact view, switch the single pane to Dired."
  (interactive)
  (agent-shell-studio--ensure-enabled)
  (agent-shell-studio-state--remember-dired-buffer)
  (agent-shell-studio--toggle-role :dired))

;;; --- Shell-level commands ------------------------------------------

(defun agent-shell-studio--require-active-workspace ()
  "Reject actions on a browsed workspace that has not been activated.
Commands invoked outside the sidebar still use the active workspace."
  (when (and (eq (current-buffer) (window-buffer (selected-window)))
             (eq agent-shell-studio--sidebar-view 'workspaces)
             (eq agent-shell-studio--navigation-level 'workspaces)
             agent-shell-studio--navigation-id
             (not (equal agent-shell-studio--navigation-id
                         agent-shell-studio-card--selected-id)))
    (user-error "Press RET to enter the highlighted workspace first")))

(defun agent-shell-studio--action-target ()
  "Return the menu target or the tab highlighted in the Compact sidebar.
Browsing changes the target for tab commands without switching panes."
  (or agent-shell-studio-menu-context
      (when-let* (((eq (current-buffer) (window-buffer (selected-window))))
                  ((derived-mode-p 'agent-shell-studio-mode))
                  ((eq agent-shell-studio--sidebar-view 'workspaces))
                  ((eq agent-shell-studio--navigation-level 'shells))
                  ((frame-parameter nil 'agent-shell-studio-compact-role))
                  (child agent-shell-studio--navigation-child))
        (agent-shell-studio-menu--resolve
         (list :kind (if (agent-shell-studio--git-child-p child) 'git 'agent)
               :workspace-id agent-shell-studio-card--selected-id :window (selected-window)
               :buffer (and (bufferp child) child)
               :directory (and (agent-shell-studio--git-placeholder-p child) (cadr child)))))))

(defun agent-shell-studio--require-shell ()
  "Return the explicitly targeted or selected live shell, or signal a user error."
  (let* ((target (agent-shell-studio--action-target))
         (buf (pcase (plist-get target :kind)
                ('agent (plist-get target :buffer))
                ('git (user-error "Highlight an agent tab first"))
                (_ (agent-shell-studio--require-active-workspace)
                   agent-shell-studio--selected-shell))))
    (unless buf
      (user-error "No shell selected"))
    (unless (buffer-live-p buf)
      (user-error "Buffer no longer exists"))
    buf))

(defun agent-shell-studio-kill ()
  "Ask before stopping the targeted agent or closing a Magit buffer."
  (interactive)
  (let* ((agent-shell-studio-menu-context (agent-shell-studio--action-target))
         (kind (plist-get agent-shell-studio-menu-context :kind))
         (agent (pcase kind ('agent t) ('git nil) (_ agent-shell-studio--selected-shell))))
    (if agent
        (let ((buffer (agent-shell-studio--require-shell)))
          (when (yes-or-no-p (format "Kill agent-shell process in %s? " (buffer-name buffer)))
            (with-current-buffer buffer (agent-shell-studio-agent--stop))
            (agent-shell-studio--schedule-refresh 0.1)))
      (agent-shell-studio--require-active-workspace)
      (let ((buffer (if (eq kind 'git)
                        (or (plist-get agent-shell-studio-menu-context :buffer)
                            (user-error "This Git tab has no open Magit buffer"))
                      (agent-shell-studio--default-magit agent-shell-studio-card--entries
                                                         agent-shell-studio-card--selected-id))))
        (when (and buffer (yes-or-no-p (format "Kill %s? " (buffer-name buffer))))
          (kill-buffer buffer)
          (agent-shell-studio-refresh))))))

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

(defun agent-shell-studio--new-shell-directory (id child frame-context)
  "Return the launch directory for workspace ID, CHILD and FRAME-CONTEXT."
  (cond
   ((memq (plist-get agent-shell-studio-menu-context :kind) '(git agent))
    (plist-get agent-shell-studio-menu-context :directory))
   ((agent-shell-studio--git-placeholder-p child) (cadr child))
   ((buffer-live-p child) (agent-shell-studio--buffer-dir child id))
   (t
    (let* ((context (if (equal id (plist-get frame-context :workspace-id))
                        frame-context
                      (agent-shell-studio--selection-context id)))
           (git (alist-get :magit (plist-get context :role-buffers)))
           (agent (plist-get context :agent-buffer)))
      (cond ((buffer-live-p git) (agent-shell-studio--checkout git))
            ((buffer-live-p agent) (agent-shell-studio--buffer-dir agent id))
            (t (plist-get context :directory)))))))

(defun agent-shell-studio-new-shell ()
  "Start a fresh agent conversation in the selected child's directory.
Virtual workspaces use their corresponding Agent Shell constructor."
  (interactive)
  (let* ((menu-id (plist-get agent-shell-studio-menu-context :workspace-id))
         (sidebar (or menu-id (and (eq (current-buffer) (agent-shell-studio--buffer))
                                   (eq (current-buffer) (window-buffer (selected-window))))))
         (target (unless menu-id
                   (agent-shell-studio--require-active-workspace)
                   (and sidebar (agent-shell-studio--navigation-target))))
         (frame-context (agent-shell-studio-current-selection))
         (frame-id (plist-get frame-context :workspace-id))
         (id (or menu-id (if sidebar (car target) frame-id) (user-error "No project selected")))
         (new (cond
               ((equal id agent-shell-studio--temporary-workspace-id) (agent-shell-new-temp-shell :no-display t))
               ((equal id agent-shell-studio--downloads-workspace-id) (agent-shell-studio-new-downloads-shell t))
               (t (agent-shell-studio-compat--new-shell
                   (agent-shell-studio--new-shell-directory id (cdr target) frame-context) nil t)))))
    ;; Upstream's default display action is not aware of Studio's editor pane.
    (when (buffer-live-p new)
      (with-current-buffer (agent-shell-studio--buffer)
        (if (and sidebar frame-id (not (equal frame-id id)))
            ;; Another frame entered this card in the shared sidebar.
            ;; Remember its new shell without switching this frame's editor.
            (progn (puthash id new agent-shell-studio--last-shell)
                   (agent-shell-studio--resync))
          (agent-shell-studio--resync)
          (agent-shell-studio--select id new)
          (agent-shell-studio--goto id :visit t)))
      (when (and agent-shell-prefer-viewport-interaction
                 (eq new (window-buffer (selected-window))))
        (agent-shell-studio-compat--show-new-viewport new))))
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
         (workspace-id (or (plist-get agent-shell-studio-menu-context :workspace-id)
                           agent-shell-studio-card--selected-id))
         (selected (eq buffer agent-shell-studio--selected-shell))
         (remembered (eq buffer (gethash workspace-id agent-shell-studio--last-shell)))
         (temporary (agent-shell-studio--temporary-shell-p buffer))
         (order (gethash buffer agent-shell-studio--shell-order))
         new-buffer
         (agent-shell-studio-agent--restarted-hook
          (cons (lambda (old new) (when (eq old buffer) (setq new-buffer new)))
                agent-shell-studio-agent--restarted-hook)))
    (with-current-buffer buffer
      (agent-shell-restart))
    (when (buffer-live-p new-buffer)
      (remhash buffer agent-shell-studio--shell-order)
      (when order
        (puthash new-buffer order agent-shell-studio--shell-order))
      (when temporary
        (agent-shell-studio--register-temporary-shell new-buffer))
      (when selected (setq agent-shell-studio--selected-shell new-buffer))
      (when (or selected remembered)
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

(defun agent-shell-studio--browsed-workspace-id ()
  "Return the workspace targeted by a menu or by sidebar navigation."
  (or (plist-get agent-shell-studio-menu-context :workspace-id)
      (car (agent-shell-studio--navigation-target))
      (user-error "No workspace selected")))

(defun agent-shell-studio-dismiss-workspace ()
  "Remove the browsed workspace's card when none of its buffers is open.
A Git project stays in the sidebar after its last Agent and Magit buffer
close, with an inactive tab for each worktree.  Dismissing it kills
nothing; the card returns when one of its buffers opens again."
  (interactive)
  (with-current-buffer (or (agent-shell-studio--buffer)
                           (user-error "No workspace selected"))
    (let* ((id (agent-shell-studio--browsed-workspace-id))
           (fields (cdr (assoc id agent-shell-studio-card--entries)))
           (label (agent-shell-studio--workspace-label id)))
      (when (or (agent-shell-studio--workspace-row-shells fields)
                (agent-shell-studio--workspace-row-magits fields))
        (user-error "%s has open Agent or Magit buffers; close them to dismiss it" label))
      (remhash id agent-shell-studio--known-families)
      (agent-shell-studio-refresh)
      (message "Dismissed %s; it returns when one of its buffers opens" label))))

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
        (cons 'workspace (agent-shell-studio--browsed-workspace-id))
      (cons 'agent (agent-shell-studio--require-shell)))))

(defun agent-shell-studio--read-rename-label (&optional workspace-only)
  "Prompt for the selected Agent's label, or workspace with WORKSPACE-ONLY."
  (pcase (agent-shell-studio--rename-target workspace-only)
    (`(workspace . ,id)
     (read-string "Workspace name (empty for path): " (gethash id agent-shell-studio--titles)))
    (`(agent . ,buffer)
     (read-string "Chat title (empty for Agent Shell title): "
                  (agent-shell-studio-agent--get-label buffer)))))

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
A blank LABEL restores the agent's title.  Use
`agent-shell-studio-rename-workspace' to name its parent workspace."
  (interactive (list (agent-shell-studio--read-rename-label)))
  (with-current-buffer (cdr (agent-shell-studio--rename-target))
    (setq-local agent-shell-studio-agent--label (unless (string-blank-p label) label)))
  (agent-shell-studio-refresh))

(defun agent-shell-studio--move-magit (delta)
  "Swap the selected Magit tab with the Git tab at relative offset DELTA."
  (let* ((buffer (agent-shell-studio--selected-magit t))
         (fields (cdr (assoc agent-shell-studio-card--selected-id agent-shell-studio-card--entries)))
         ;; Placeholders move too, so the order holds once Magit opens.
         (rows (copy-sequence (agent-shell-studio--workspace-row-git-children fields)))
         (index (seq-position rows buffer
                              (lambda (row buffer) (eq (agent-shell-studio--git-row-buffer row) buffer))))
         (target (and index (+ index delta))))
    (if (or (null target) (< target 0) (>= target (length rows)))
        (message "Magit tab already at the %s" (if (< delta 0) "top" "bottom"))
      (cl-rotatef (nth index rows) (nth target rows))
      (puthash agent-shell-studio-card--selected-id (mapcar #'agent-shell-studio--git-row-checkout rows)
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
  (let ((dirs (mapcar #'car agent-shell-studio-card--entries))
        (dir (or (plist-get agent-shell-studio-menu-context :workspace-id)
                 (progn (agent-shell-studio--require-active-workspace)
                        agent-shell-studio-card--selected-id)
                 (user-error "No project selected"))))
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

(defun agent-shell-studio--git-workspace-id ()
  "Return the active nonvirtual workspace ID for a Git shortcut."
  (agent-shell-studio--require-active-workspace)
  (let ((id (or agent-shell-studio-card--selected-id (user-error "No project selected"))))
    (when (agent-shell-studio--virtual-workspace-p id)
      (user-error "%s is a virtual workspace without Magit" (agent-shell-studio--workspace-label id)))
    id))

(defun agent-shell-studio--selected-magit (&optional keep-placeholder)
  "Return the targeted Magit buffer, opening its Git tab on demand.
With KEEP-PLACEHOLDER return an unopened tab unchanged for reordering."
  (let ((target (agent-shell-studio--action-target)))
    (if (eq (plist-get target :kind) 'git)
        (or (plist-get target :buffer)
            (let ((tab (agent-shell-studio--git-placeholder (plist-get target :directory))))
              (if keep-placeholder tab (agent-shell-studio--open-git-placeholder tab))))
      (let ((id (agent-shell-studio--git-workspace-id)))
        (or (agent-shell-studio--default-magit agent-shell-studio-card--entries id)
            (user-error "No magit buffer for %s (press s to open one)" id))))))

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
  (let* ((target (agent-shell-studio--action-target))
         (dir (if (eq (plist-get target :kind) 'git)
                  (plist-get target :directory)
                (let* ((id (agent-shell-studio--git-workspace-id))
                       (buffer (agent-shell-studio--default-magit agent-shell-studio-card--entries id)))
                  (if buffer (agent-shell-studio--buffer-dir buffer) id)))))
    (magit-status-setup-buffer (expand-file-name dir)))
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

(defvar agent-shell-studio--pending-compact-repairs nil
  "Frames awaiting the outcome of killing their displayed Compact buffer.")

(defun agent-shell-studio--reapply-compact (selection &optional collect)
  "Repair Compact SELECTION without reopening its sidebar.
With COLLECT, resolve it against live buffers even if the sidebar is closed."
  (let* ((id (plist-get selection :workspace-id))
         (panel (agent-shell-studio--buffer))
         (context
          (when panel
            (with-current-buffer panel
              (let ((agent-shell-studio-card--entries
                     (if collect (agent-shell-studio--entries) agent-shell-studio-card--entries)))
                (when (assoc id agent-shell-studio-card--entries)
                  (agent-shell-studio--frame-layout-context selection t))))))
         (agent-shell-studio-state-side-panels nil))
    (unless (plist-get context :directory)
      (setq context (agent-shell-studio--frame-layout-context selection)))
    (agent-shell-studio--apply-layout id (plist-get context :agent-buffer) context)))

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
  (let ((repairs agent-shell-studio--pending-compact-repairs))
    (setq agent-shell-studio--pending-compact-repairs nil)
    (pcase-dolist (`(,frame ,selection ,role ,buffer) repairs)
      ;; A kill hook can veto, or a later user action can supersede this view.
      (when (and (not (buffer-live-p buffer)) (frame-live-p frame)
                 (eq role (frame-parameter frame 'agent-shell-studio-compact-role))
                 (eq selection (frame-parameter frame 'agent-shell-studio-selection)))
        (unless (and (eq frame (selected-frame)) (eq role :agent-shell)
                     (when-let* ((panel (agent-shell-studio--buffer)))
                       (with-current-buffer panel (agent-shell-studio--repair-closed-agent selection))))
          (with-selected-frame frame (agent-shell-studio--reapply-compact selection t))))))
  (agent-shell-studio--refresh-visible))

(defun agent-shell-studio--schedule-refresh (delay)
  "Schedule one refresh or pending Compact repair after DELAY seconds."
  (when (and agent-shell-studio-global-mode
             (not agent-shell-studio--pending-refresh)
             (or agent-shell-studio--pending-compact-repairs
                 (get-buffer-window agent-shell-studio-buffer-name t)))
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

(defun agent-shell-studio--buffer-killed ()
  "Schedule repair for Compact panes showing this buffer; invalidate Git status."
  (dolist (frame (frame-list))
    (when-let* ((role (frame-parameter frame 'agent-shell-studio-compact-role))
                (selection (frame-parameter frame 'agent-shell-studio-selection))
                ((or (eq (current-buffer) (plist-get selection :compact-buffer))
                     (when-let* ((window (get-buffer-window (current-buffer) frame)))
                       (eq role (window-parameter window 'agent-shell-studio-layout-role))))))
      (push (list frame selection role (current-buffer))
            agent-shell-studio--pending-compact-repairs)
      (agent-shell-studio--schedule-refresh 0)))
  (when (derived-mode-p 'magit-status-mode)
    (agent-shell-studio--invalidate-magit-cache)))

(defun agent-shell-studio--record-completion ()
  "Mark a completed turn unseen unless its shell or viewport is visible.
The turn may have changed files, so its workspaces' worktrees are read
again."
  (let ((unseen (not (agent-shell-studio--shell-visible-p (current-buffer)))))
    (if unseen
        (puthash (current-buffer) t agent-shell-studio--unseen-done)
      (remhash (current-buffer) agent-shell-studio--unseen-done))
    (agent-shell-studio--observe-attention (current-buffer) unseen))
  (mapc #'agent-shell-studio-worktrees-invalidate
        (agent-shell-studio-shell-workspace-ids (current-buffer))))

(defun agent-shell-studio--on-worktrees-updated (_id worktrees)
  "Redraw the sidebar soon after a project's WORKTREES change.
The scan can see an edit made outside Emacs before Magit does, so the
Git fields of those checkouts are read again: an open tab then agrees
with the scan, and still shows a rebase or merge in progress."
  (dolist (worktree worktrees)
    (remhash (car worktree) agent-shell-studio--magit-fields-cache))
  (agent-shell-studio--schedule-refresh 0))

(defun agent-shell-studio--track-visible-selection (&rest _)
  "Repair a closed Agent pane, then follow focus when the sidebar is visible."
  (unless agent-shell-studio--selecting
    (agent-shell-studio-state--remember-dired-buffer)
    (when-let* ((panel (agent-shell-studio--buffer)))
      (with-current-buffer panel
        (agent-shell-studio--repair-closed-agent (frame-parameter nil 'agent-shell-studio-selection)))
      (when (get-buffer-window panel (selected-frame))
        (agent-shell-studio--auto-select)))))

(defconst agent-shell-studio--hooks
  '((window-size-change-functions . agent-shell-studio-card--on-size-change)
    (pre-redisplay-functions . agent-shell-studio-card--pre-redisplay-pin-start)
    (window-state-change-hook . agent-shell-studio--sync-visibility)
    (window-configuration-change-hook . agent-shell-studio--sync-visibility)
    (window-buffer-change-functions . agent-shell-studio--track-visible-selection)
    (window-state-change-hook . agent-shell-studio--track-visible-selection)
    (dired-mode-hook . agent-shell-studio-state--setup-dired)
    (magit-status-mode-hook . agent-shell-studio--invalidate-magit-cache)
    (magit-post-refresh-hook . agent-shell-studio--invalidate-magit-cache)
    (kill-buffer-hook . agent-shell-studio--buffer-killed)
    (agent-shell-mode-hook . agent-shell-studio-agent--ensure-turn-timing)
    (agent-shell-studio-agent--restarted-hook . agent-shell-studio--adopt-restarted-shell)
    (agent-shell-studio-agent-prompt-submitted-hook . agent-shell-studio--record-prompt)
    (agent-shell-studio-agent-turn-completed-hook . agent-shell-studio--record-completion)
    (agent-shell-studio-worktrees-updated-hook . agent-shell-studio--on-worktrees-updated)
    (agent-shell-studio-relocate-finished-hook . agent-shell-studio-replace-relocated-shell))
  "Hook registrations owned by the global mode.")

(defun agent-shell-studio--observe-agent-event (&rest args)
  "Track worker ownership, timing and readiness before dispatching event ARGS."
  (when (and (eq (plist-get args :event) 'clean-up) (derived-mode-p 'agent-shell-mode))
    (agent-shell-studio-agent--claim-exiting-worker))
  (apply #'agent-shell-studio-agent--watch-initialization args)
  (apply #'agent-shell-studio-state--track-agent-initialization args))

;;;###autoload
(define-minor-mode agent-shell-studio-global-mode
  "Track agent events and workspace windows without opening the sidebar.
See `agent-shell-studio-state-auto-save-interval' for periodic saves."
  :global t :group 'agent-shell-studio
  (if agent-shell-studio-global-mode
      (progn
        (dolist (entry agent-shell-studio--hooks) (add-hook (car entry) (cdr entry)))
        (agent-shell-studio--install-temporary-shell-registration)
        (agent-shell-studio-agent--install-label-preservation)
        (agent-shell-studio-compat--observe-events #'agent-shell-studio--observe-agent-event t)
        (agent-shell-studio-compat--guard-opens t)
        (agent-shell-studio-state--install-editor-display-buffer-rule)
        (dolist (buf (agent-shell-buffers))
          (when (buffer-live-p buf) (agent-shell-studio-agent--ensure-turn-timing buf)))
        (agent-shell-studio--sync-visibility)
        (agent-shell-studio-state--start-auto-save))
    (agent-shell-studio-state--stop-auto-save)
    (dolist (entry agent-shell-studio--hooks) (remove-hook (car entry) (cdr entry)))
    (advice-remove 'agent-shell-new-temp-shell #'agent-shell-studio--launch-temporary-shell)
    (advice-remove 'agent-shell-restart #'agent-shell-studio-agent--preserve-label-on-restart)
    (agent-shell-studio-compat--observe-events #'agent-shell-studio--observe-agent-event nil)
    (agent-shell-studio-compat--guard-opens nil)
    (setq display-buffer-alist (delete agent-shell-studio-state--editor-display-buffer-rule
                                        display-buffer-alist))
    (when agent-shell-studio--pending-refresh
      (cancel-timer agent-shell-studio--pending-refresh)
      (setq agent-shell-studio--pending-refresh nil))
    (setq agent-shell-studio--pending-compact-repairs nil)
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
      (set-frame-parameter frame 'agent-shell-studio-compact-role nil)
      (set-frame-parameter frame 'agent-shell-studio-selection nil)
      (set-frame-parameter frame 'agent-shell-studio-fallback nil))
    (setq agent-shell-studio--fallback-context nil))
  (agent-shell-studio-compat--sync-stop-guards))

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
  (agent-shell-studio-compat--sync-stop-guards t)
  (dolist (buf (buffer-list))
    (when (local-variable-p 'agent-shell-studio-state--ready-agent-state buf)
      (with-current-buffer buf (kill-local-variable 'agent-shell-studio-state--ready-agent-state))))
  nil)

(provide 'agent-shell-studio)
;;; agent-shell-studio.el ends here
