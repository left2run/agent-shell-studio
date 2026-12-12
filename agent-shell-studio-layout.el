;;; agent-shell-studio-layout.el --- Workspace layouts and Agent Shell actions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Render selected workspace roles and send from the originating editor to
;; the selected frame's Agent Shell, without changing global key bindings.

;;; Code:

(require 'agent-shell-studio-core)
(require 'agent-shell-studio-compat)
(require 'agent-shell-studio-terminal)
(require 'cl-lib)
(require 'map)
(require 'seq)

(declare-function agent-shell-studio-current-selection "agent-shell-studio" ())
(declare-function agent-shell-studio-layout-resolver "agent-shell-studio-model" (id dir buffer))
(declare-function agent-shell-studio--workspace-id-for-context "agent-shell-studio-model" (id dir buffer))
(declare-function agent-shell-studio--checkout-directory "agent-shell-studio-model" (context))
(declare-function agent-shell-studio-state--layout-valid-p "agent-shell-studio-state" (spec))
(declare-function agent-shell-studio-state--layout-has-leaf-p "agent-shell-studio-state" (spec leaf))
(declare-function agent-shell-studio-state--existing-magit "agent-shell-studio-state" (dir))
(declare-function agent-shell-studio-state--canonical-directory "agent-shell-studio-state" (dir))
(declare-function dired-hide-details-mode "dired" (&optional arg))
(defvar dired-hide-details-mode)

(defconst agent-shell-studio-state--roles '(:agent-shell :editor :dired :magit :terminal)
  "Pane roles recognised by layouts, visibility preferences and slots.")

(defcustom agent-shell-studio-state-layout
  '(left-right 70
               (left-right 50 :agent-shell (top-bottom :editor :dired))
               (top-bottom :magit :terminal))
  "Spec for arranging managed buffers in the main (non-side) area.
Side panels (see `agent-shell-studio-state-side-panels') are not configurable
here — they always sit at the frame edges.

Spec grammar:

  LEAF   ::= :agent-shell | :editor | :dired | :magit | :terminal
  SPLIT  ::= (DIRECTION [RATIO] SPEC SPEC)
  DIRECTION ::= left-right | top-bottom
  RATIO  ::= integer 1–99, percentage allocated to the first child.
             Omit for a 50/50 split.
  SPEC   ::= LEAF | SPLIT

Hidden components and components with no live buffer collapse out —
their sibling fills the freed space.  The editor preserves its last file
buffer, or uses `*scratch*' when no file is open.  Its buffer survives
hiding the editor window.  Dired opens on demand in the selected checkout.

Examples:

  ;; Agent Shell 35%, editor/Dired 35%, Magit/terminal 30%.
  (left-right 70
              (left-right 50 :agent-shell (top-bottom :editor :dired))
              (top-bottom :magit :terminal))

  ;; Taller Magit window and no Dired pane.
  (left-right 70
              (left-right 50 :agent-shell :editor)
              (top-bottom 70 :magit :terminal))

  ;; Four columns side-by-side.
  (left-right (left-right :agent-shell :editor)
              (left-right :magit :terminal))

  ;; Four rows stacked.
  (top-bottom (top-bottom :agent-shell :editor)
              (top-bottom :magit :terminal))"
  :type 'sexp
  :group 'agent-shell-studio)

(defvar agent-shell-studio-state-layout-presets
  '(("Stacked"       . (left-right 70
                                    (left-right 50 :agent-shell (top-bottom :editor :dired))
                                    (top-bottom :magit :terminal)))
    ("Columns"       . (left-right (left-right :agent-shell (left-right :editor :dired))
                                    (left-right :magit :terminal)))
    ("Rows"          . (top-bottom (top-bottom :agent-shell (top-bottom :editor :dired))
                                    (top-bottom :magit :terminal)))
    ("Wide agent"    . (left-right 60 :agent-shell
                                    (left-right 50 (top-bottom :editor :dired)
                                                (top-bottom 70 :magit :terminal))))
    ("Narrow agent"  . (left-right 25 :agent-shell
                                    (left-right 50 (top-bottom :editor :dired)
                                                (top-bottom 70 :magit :terminal))))
    ("Tall magit"    . (left-right 70
                                    (left-right 50 :agent-shell (top-bottom :editor :dired))
                                    (top-bottom 70 :magit :terminal)))
    ("Tall terminal" . (left-right 70
                                    (left-right 50 :agent-shell (top-bottom :editor :dired))
                                    (top-bottom 30 :magit :terminal)))
    ("Quadrants"     . (left-right (top-bottom :agent-shell (top-bottom :editor :dired))
                                   (top-bottom :magit :terminal))))
  "Named layout presets for `agent-shell-studio-state-layout-set'.
Each entry is (NAME . SPEC).  Extend or reorder to taste; the
number keys 1–9 and n/p cycling follow the list order.")

(defvar agent-shell-studio-state--layout-preset-index 0
  "Index of the active layout preset.")

(defvar agent-shell-studio-state--hidden-roles (make-hash-table :test 'equal)
  "Workspace IDs mapped to lists of hidden layout roles.
Missing entries mean that all available components are shown.")

(defvar agent-shell-studio-state--last-editor-buffer nil
  "Last live buffer used in the global editor layout window.
Retained while the editor is hidden so showing it restores its content.")

(defun agent-shell-studio-state-hidden-roles (workspace-id)
  "Return a copy of the hidden layout roles for WORKSPACE-ID."
  (copy-sequence (gethash workspace-id agent-shell-studio-state--hidden-roles)))

(defun agent-shell-studio-state-set-role-hidden (workspace-id role hidden)
  "Set whether WORKSPACE-ID's layout ROLE is HIDDEN.
Only the visibility preference changes; the component buffer stays alive.
Return the workspace's updated hidden-role list."
  (unless (memq role agent-shell-studio-state--roles)
    (error "Invalid layout role: %S" role))
  (let ((roles (agent-shell-studio-state-hidden-roles workspace-id)))
    (if hidden
        (cl-pushnew role roles)
      (setq roles (delq role roles)))
    (if roles
        (puthash workspace-id roles agent-shell-studio-state--hidden-roles)
      (remhash workspace-id agent-shell-studio-state--hidden-roles))
    (copy-sequence roles)))

(defcustom agent-shell-studio-state-selection-function #'agent-shell-studio-current-selection
  "When non-nil, zero-arg function returning the active layout context.
The result is a plist with `:workspace-id', `:directory', and
`:agent-buffer', and optional `:role-buffers'.  Global layout switching
uses this context to keep the current workspace selected.  Nil uses the
first available session directory."
  :type '(choice (const :tag "First session directory" nil) function)
  :group 'agent-shell-studio)

(defcustom agent-shell-studio-state-layout-resolver-function #'agent-shell-studio-layout-resolver
  "Function resolving a workspace-specific layout, or nil.
Called with WORKSPACE-ID, DIR and AGENT-BUF.  An explicit layout takes
precedence over this function.  Return nil to use the global layout."
  :type '(choice (const :tag "Always use the default layout" nil) function)
  :group 'agent-shell-studio)

(defcustom agent-shell-studio-state-workspace-id-resolver-function #'agent-shell-studio--workspace-id-for-context
  "Function resolving the workspace identity for visibility preferences.
Called with WORKSPACE-ID, DIR and AGENT-BUF when there is no explicit ID.
Return the identity, or nil to use DIR's canonical path.  This preserves
virtual workspaces even when only the shell buffer is known."
  :type '(choice (const :tag "Use the canonical directory" nil) function)
  :group 'agent-shell-studio)


;;;###autoload
(defun agent-shell-studio-state-layout-set (index)
  "Activate layout preset INDEX (0-based) and apply it immediately.
Interactively, prompts with completion."
  (interactive
   (let* ((names (mapcar #'car agent-shell-studio-state-layout-presets))
          (name  (completing-read "Layout: " names nil t)))
     (list (seq-position names name #'string=))))
  (let ((preset (nth index agent-shell-studio-state-layout-presets)))
    (unless preset
      (user-error "No layout preset at index %d" index))
    (agent-shell-studio--ensure-enabled)
    ;; Re-apply with the currently-selected agent-shell (if any) so the
    ;; user's active tab doesn't jump to the first entry.
    (let* ((agent-shell-studio-state-layout (cdr preset))
           (context (when agent-shell-studio-state-selection-function
                      (funcall agent-shell-studio-state-selection-function))))
      (if (plist-get context :directory)
          (agent-shell-studio-state--apply-context context)
        (when (agent-shell-studio-state--unique-session-dirs)
          (agent-shell-studio-state-apply-layout))))
    (setq agent-shell-studio-state-layout (cdr preset)
          agent-shell-studio-state--layout-preset-index index)
    (message "Default layout → %s" (car preset))))

;;;###autoload
(defun agent-shell-studio-state-layout-next ()
  "Cycle to the next layout preset."
  (interactive)
  (agent-shell-studio-state-layout-set
   (mod (1+ agent-shell-studio-state--layout-preset-index)
        (length agent-shell-studio-state-layout-presets))))

;;;###autoload
(defun agent-shell-studio-state-layout-prev ()
  "Cycle to the previous layout preset."
  (interactive)
  (agent-shell-studio-state-layout-set
   (mod (1- agent-shell-studio-state--layout-preset-index)
        (length agent-shell-studio-state-layout-presets))))


(defcustom agent-shell-studio-state-side-panels
  '((" *Agent Shell Studio*" . agent-shell-studio-toggle))
  "Side panels `agent-shell-studio-state-apply-layout' ensures are visible.
Alist of (BUFFER-NAME . TOGGLE-FUNCTION).  Nil leaves side windows alone."
  :type '(alist :key-type string :value-type function)
  :group 'agent-shell-studio)

(defun agent-shell-studio-state--unique-session-dirs ()
  "Return a list of unique directories from currently live managed buffers.
Use Agent Shell and Magit status buffers.  A terminal's current directory
can differ from its launch directory and does not establish a workspace."
  (let ((dirs '()))
    (dolist (buf (and (fboundp 'agent-shell-buffers) (agent-shell-buffers)))
      (with-current-buffer buf
        (when default-directory
          (cl-pushnew (abbreviate-file-name default-directory) dirs
                     :test #'string=))))
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (when (and (derived-mode-p 'magit-status-mode) default-directory)
          (cl-pushnew (abbreviate-file-name default-directory) dirs
                     :test #'string=))))
    (sort dirs #'string<)))

(defun agent-shell-studio-state--first-agent-shell-for-dir (dir)
  "Return the first live Agent Shell buffer at DIR, or nil."
  (let ((target (file-name-as-directory (expand-file-name dir))))
    (seq-find
     (lambda (buf)
       (with-current-buffer buf
         (string= target
                  (file-name-as-directory
                   (expand-file-name default-directory)))))
     (and (fboundp 'agent-shell-buffers) (agent-shell-buffers)))))

(defun agent-shell-studio-state--ensure-side-panel (buffer-name toggle-fn)
  "Open BUFFER-NAME via TOGGLE-FN unless visible on the invoking frame."
  (when (and (fboundp toggle-fn)
             (not (get-buffer-window buffer-name (selected-frame))))
    (funcall toggle-fn)))

(defun agent-shell-studio-state--layout-window-for-role (role)
  "Return the selected frame's layout window for ROLE, or nil."
  (seq-find
   (lambda (window)
     (eq (window-parameter window 'agent-shell-studio-layout-role) role))
   (window-list (selected-frame) 'no-minibuf)))

(defvar agent-shell-studio-state--dired-buffers (make-hash-table :test #'equal :weakness 'value)
  "Checkout directories mapped to the Dired buffers opened through Studio.
Visiting a directory outside Studio does not add a pane to the layout.")

(defvar agent-shell-studio-state--opening-dired nil
  "Non-nil while creating a Studio Dired listing.")

(defun agent-shell-studio-state--setup-dired ()
  "Keep names visible in new Studio listings and when descending into folders."
  (when (or agent-shell-studio-state--opening-dired
            (and (eq (window-parameter (selected-window) 'agent-shell-studio-layout-role) :dired)
                 (buffer-local-value 'dired-hide-details-mode (window-buffer))))
    (dired-hide-details-mode 1)))

(defun agent-shell-studio-state--dired-buffer (directory)
  "Return the live Dired pane buffer for DIRECTORY without opening it."
  (when-let* (directory
              (buffer (gethash (agent-shell-studio-state--canonical-directory directory)
                               agent-shell-studio-state--dired-buffers))
              ((buffer-live-p buffer))
              ((provided-mode-derived-p (buffer-local-value 'major-mode buffer) 'dired-mode)))
    buffer))

(defun agent-shell-studio-state--open-dired (directory)
  "Open or reuse DIRECTORY's Dired buffer without displaying it."
  (or (agent-shell-studio-state--dired-buffer directory)
      (let ((agent-shell-studio-state--opening-dired t))
        (puthash (agent-shell-studio-state--canonical-directory directory)
                 (dired-noselect (file-name-as-directory (expand-file-name directory)))
                 agent-shell-studio-state--dired-buffers))))

(defun agent-shell-studio-state--remember-dired-buffer ()
  "Keep a browsed subdirectory associated with its original checkout."
  (when-let* ((selection (frame-parameter nil 'agent-shell-studio-selection))
              (pane (agent-shell-studio-state--layout-window-for-role :dired))
              (buffer (window-buffer pane))
              ((provided-mode-derived-p (buffer-local-value 'major-mode buffer) 'dired-mode))
              ;; A dead Git selection is awaiting checkout reconciliation.
              ((or (not (plist-get selection :magit-buffer))
                   (buffer-live-p (plist-get selection :magit-buffer))))
              (directory (agent-shell-studio--checkout-directory selection)))
    (puthash (agent-shell-studio-state--canonical-directory directory)
             buffer agent-shell-studio-state--dired-buffers)))

(defun agent-shell-studio-state--agent-pane-p (window)
  "Return non-nil for a non-side WINDOW tagged as an Agent Shell pane."
  (and (not (window-parameter window 'window-side))
       (eq (window-parameter window 'agent-shell-studio-layout-role) :agent-shell)))

(defun agent-shell-studio-state--layout-agent-shell-buffer ()
  "Return the sole Agent Shell displayed by the selected frame's layout.
Only non-side windows tagged with the `:agent-shell' layout role count.
Repeated role windows showing the same buffer are unambiguous; zero or
multiple distinct live Agent Shell buffers return nil."
  (let (buffers)
    (dolist (window (window-list (selected-frame) 'no-minibuf))
      (when (agent-shell-studio-state--agent-pane-p window)
        (when-let* ((owner (with-current-buffer (window-buffer window)
                             (agent-shell-studio-compat--current-shell)))
                    ((buffer-live-p owner)))
          (cl-pushnew owner buffers :test #'eq))))
    (when (and buffers (null (cdr buffers)))
      (car buffers))))

(declare-function agent-shell-send-region-to "agent-shell" ())
(declare-function agent-shell-send-file "agent-shell" (&optional prompt-for-file pick-shell))
(declare-function agent-shell-send-other-file "agent-shell" ())
(declare-function agent-shell-send-screenshot "agent-shell" (&optional pick-shell))
(declare-function agent-shell-send-clipboard-image "agent-shell" (&optional pick-shell))
(declare-function agent-shell-send-dwim "agent-shell" (&optional arg))
(declare-function agent-shell-insert-shell-command-output "agent-shell" ())
(declare-function agent-shell-shell-buffer "agent-shell" (&rest args))
(declare-function agent-shell-prompt-steer "agent-shell-prompt-queue" (&optional prompt))
(declare-function agent-shell-copy-last-output "agent-shell" ())
(declare-function agent-shell-save-traffic "agent-shell" ())
(declare-function agent-shell-config-option "agent-shell" (&rest args))
(declare-function agent-shell-set-config-option-value "agent-shell" (&rest args))

(defun agent-shell-studio-state--agent-shell-command-buffer ()
  "Return the active layout's Agent Shell, else the current context's shell.
Never create a new shell while resolving a menu command's target."
  (require 'agent-shell)
  (or (agent-shell-studio-state--layout-agent-shell-buffer)
      (agent-shell-shell-buffer :no-error t :no-create t)
      (user-error "No active Agent Shell; select a workspace first")))

(defun agent-shell-studio-state--call-agent-shell-command (command)
  "Call interactive COMMAND in the active layout's Agent Shell."
  (unless (commandp command)
    (user-error "This action requires Agent Shell with %s" command))
  (agent-shell-studio--ensure-enabled)
  (with-current-buffer (agent-shell-studio-state--agent-shell-command-buffer)
    (call-interactively command)))

;;;###autoload
(defun agent-shell-studio-state-steer-layout-agent-shell ()
  "Steer the active layout's Agent Shell, regardless of the editor's project."
  (interactive)
  (agent-shell-studio-state--call-agent-shell-command #'agent-shell-prompt-steer))

;;;###autoload
(defun agent-shell-studio-state-copy-layout-agent-last-output ()
  "Copy the active layout's Agent Shell's latest response."
  (interactive)
  (agent-shell-studio-state--call-agent-shell-command #'agent-shell-copy-last-output))

;;;###autoload
(defun agent-shell-studio-state-save-layout-agent-traffic ()
  "Export the active layout's Agent Shell's ACP traffic."
  (interactive)
  (agent-shell-studio-state--call-agent-shell-command #'agent-shell-save-traffic))

;;;###autoload
(defun agent-shell-studio-state-toggle-codex-planning ()
  "Toggle Codex planning in the active layout without changing permissions."
  (interactive)
  (dolist (api '(agent-shell-config-option agent-shell-set-config-option-value))
    (unless (fboundp api)
      (user-error "Changing Codex planning requires Agent Shell with %s" api)))
  (let* ((buffer (agent-shell-studio-state--agent-shell-command-buffer))
         (option (agent-shell-config-option
                  :shell-buffer buffer :id "collaboration_mode")))
    (unless option
      (user-error "This Agent Shell has no Codex planning option"))
    (let* ((current (map-elt option :current-value))
           (next (pcase current
                   ("default" "plan")
                   ("plan" "default")
                   (_ (user-error "Unknown Codex collaboration mode: %s" current)))))
      (unless (seq-some (lambda (choice) (equal (map-elt choice :value) next))
                        (map-elt option :options))
        (user-error "This agent does not advertise collaboration mode %s" next))
      (agent-shell-studio--ensure-enabled)
      (agent-shell-set-config-option-value
       :shell-buffer buffer :id "collaboration_mode" :value next
       :on-success
       (lambda (result)
         (message "Codex collaboration mode: %s"
                  (map-nested-elt result '(:config-option :current-value))))
       :on-failure
       (lambda (result)
         (message "Could not change Codex planning mode: %s"
                  (or (map-nested-elt result '(:acp-error message))
                      "agent rejected the change")))))))

(declare-function agent-shell-studio--replace-pane-buffer "agent-shell-studio" (window buffer))

(defun agent-shell-studio-state--display-region-target (frame target buffer)
  "Show BUFFER in TARGET's agent pane on the originating FRAME, if any."
  (when (and (eq frame (selected-frame)) (buffer-live-p target))
    (let* ((views (list target (agent-shell-studio-compat--viewport target)))
           (panes (and (memq buffer views)
                       (seq-filter #'agent-shell-studio-state--agent-pane-p
                                   (window-list frame 'no-minibuf))))
           (window (or (seq-find (lambda (w) (eq (window-buffer w) buffer)) panes)
                       (seq-find (lambda (w) (memq (window-buffer w) views)) panes))))
      (when window
        (unless (eq (window-buffer window) buffer)
          (display-buffer-record-window 'reuse window buffer)
          (agent-shell-studio--replace-pane-buffer window buffer))
        (select-window window)))))

(defun agent-shell-studio-state--send-to-layout-agent-shell (command &optional shell-context)
  "Send COMMAND to the sole layout agent or ask the upstream chooser.
With SHELL-CONTEXT, run COMMAND in that shell, rather than the source."
  (let ((frame (selected-frame))
        (target (or (agent-shell-studio-state--layout-agent-shell-buffer)
                    (agent-shell-studio-compat--choose-target))))
    (unless (buffer-live-p target) (user-error "No live Agent Shell selected"))
    (when (and (eq command 'agent-shell-insert-shell-command-output)
               (file-remote-p (buffer-local-value 'default-directory target))
               (not (agent-shell-studio-compat--remote-output-p)))
      (user-error "Remote command output requires Agent Shell 0.98.2 or newer"))
    (agent-shell-studio--ensure-enabled)
    (agent-shell-studio-compat--send
     command target shell-context
     (when (memq command '(agent-shell-send-region-to agent-shell-send-file agent-shell-send-dwim))
       (lambda (buffer) (agent-shell-studio-state--display-region-target frame target buffer))))))

;;;###autoload
(defun agent-shell-studio-state-send-file-to-layout-agent-shell ()
  "Send the current file or selection to the current layout's Agent Shell.
With a prefix argument, prompt for a file as usual."
  (interactive)
  (agent-shell-studio-state--send-to-layout-agent-shell #'agent-shell-send-file))

;;;###autoload
(defun agent-shell-studio-state-send-other-file-to-layout-agent-shell ()
  "Select a source-project file to send to the current layout's Agent Shell."
  (interactive)
  (agent-shell-studio-state--send-to-layout-agent-shell #'agent-shell-send-other-file))

;;;###autoload
(defun agent-shell-studio-state-send-screenshot-to-layout-agent-shell ()
  "Capture a screenshot for the current layout's Agent Shell."
  (interactive)
  (agent-shell-studio-state--send-to-layout-agent-shell #'agent-shell-send-screenshot t))

;;;###autoload
(defun agent-shell-studio-state-send-clipboard-image-to-layout-agent-shell ()
  "Send a clipboard image to the current layout's Agent Shell."
  (interactive)
  (agent-shell-studio-state--send-to-layout-agent-shell #'agent-shell-send-clipboard-image t))

;;;###autoload
(defun agent-shell-studio-state-send-region-to-layout-agent-shell ()
  "Send the active region to the current layout's Agent Shell.
Without a sole layout agent, use Agent Shell's normal shell chooser."
  (interactive)
  (agent-shell-studio-state--send-to-layout-agent-shell #'agent-shell-send-region-to))

;;;###autoload
(defun agent-shell-studio-state-send-dwim-to-layout-agent-shell ()
  "Send context at point to the current layout's Agent Shell.
Keep DWIM's explicit new-shell and shell-picker prefix arguments."
  (interactive)
  (if (member current-prefix-arg '((4) (16)))
      (progn
        (agent-shell-studio--ensure-enabled)
        (call-interactively #'agent-shell-send-dwim))
    (agent-shell-studio-state--send-to-layout-agent-shell #'agent-shell-send-dwim)))

;;;###autoload
(defun agent-shell-studio-state-send-shell-output-to-layout-agent-shell ()
  "Run a shell command in the layout agent's directory and send its output.
The upstream asynchronous command captures the target before returning."
  (interactive)
  (agent-shell-studio-state--send-to-layout-agent-shell #'agent-shell-insert-shell-command-output t))

(defun agent-shell-studio-state--editor-buffer-p (buffer)
  "Return non-nil when BUFFER is suitable for the editor layout leaf.
Real file buffers, their indirect buffers, and Magit file snapshots
qualify.  Managed Agent Shell, Magit UI, and Ghostel buffers do not."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (and (not (derived-mode-p 'agent-shell-mode 'magit-mode))
              (not (agent-shell-studio-terminal-buffer-p buffer))
              (or (buffer-file-name (or (buffer-base-buffer buffer)
                                        buffer))
                  (and (local-variable-p 'magit-buffer-file-name buffer)
                       (buffer-local-value 'magit-buffer-file-name
                                           buffer)))))))

(defun agent-shell-studio-state--editor-content-buffer-p (buffer)
  "Return non-nil when BUFFER can be retained as editor pane content.
Unlike automatic file-buffer discovery, this permits scratch and other
nonfile content the user placed in the editor.  Managed panes and their
sidebars do not qualify."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (not (or (derived-mode-p 'agent-shell-mode 'magit-mode 'agent-shell-studio-card-mode)
                  (agent-shell-studio-terminal-buffer-p buffer))))))

(defun agent-shell-studio-state--remember-editor-buffer ()
  "Remember suitable content currently displayed in the editor window."
  (when-let* ((window (agent-shell-studio-state--layout-window-for-role :editor))
              (buffer (window-buffer window))
              ((agent-shell-studio-state--editor-content-buffer-p buffer)))
    (setq agent-shell-studio-state--last-editor-buffer buffer)))

(defun agent-shell-studio-state--editor-buffer ()
  "Return the global editor buffer for the next layout render.
Preserve the current or last shown editor content, even after hiding its
window.  Fall back to the most recently used suitable file buffer, then
`*scratch*'."
  (let ((window (agent-shell-studio-state--layout-window-for-role :editor)))
    (setq agent-shell-studio-state--last-editor-buffer
          (or (and window
                   (agent-shell-studio-state--editor-content-buffer-p
                    (window-buffer window))
                   (window-buffer window))
              (and (not window)
                   (agent-shell-studio-state--editor-content-buffer-p
                    agent-shell-studio-state--last-editor-buffer)
                   agent-shell-studio-state--last-editor-buffer)
              (seq-find #'agent-shell-studio-state--editor-buffer-p (buffer-list))
              (get-scratch-buffer-create)))))

(defun agent-shell-studio-state--editor-display-p (buffer-or-name &rest _)
  "Return non-nil when BUFFER-OR-NAME should use the editor window."
  (when-let* ((buffer (get-buffer buffer-or-name)))
    (and (agent-shell-studio-state--layout-window-for-role :editor)
         (agent-shell-studio-state--editor-buffer-p buffer))))

(defun agent-shell-studio-state--display-buffer-in-editor (buffer _alist)
  "Display BUFFER in the configured editor window."
  (when-let* ((window (agent-shell-studio-state--layout-window-for-role :editor)))
    ;; Record the display before replacing the buffer, mirroring the public
    ;; display actions while targeting the configured role exactly.  A
    ;; previous-window action may prefer another window whose history already
    ;; contains BUFFER instead of the configured editor window.
    (display-buffer-record-window 'reuse window buffer)
    (unless (eq buffer (window-buffer window))
      (set-window-dedicated-p window nil)
      (set-window-buffer window buffer))
    (setq agent-shell-studio-state--last-editor-buffer buffer)
    window))

(defconst agent-shell-studio-state--editor-display-buffer-rule
  '(agent-shell-studio-state--editor-display-p
    (agent-shell-studio-state--display-buffer-in-editor))
  "Display rule routing file content into the active editor leaf.")

(defun agent-shell-studio-state--install-editor-display-buffer-rule ()
  "Install the editor display rule after existing specialised rules."
  (add-to-list 'display-buffer-alist
               agent-shell-studio-state--editor-display-buffer-rule t))


(defun agent-shell-studio-state--layout-parse-split (spec)
  "Parse a split SPEC into (KIND RATIO A B).
KIND is `left-right' or `top-bottom'.  RATIO is the percentage
allocated to the first child (nil when omitted, meaning 50/50).
A and B are the child specs."
  (let* ((kind (car spec))
         (rest (cdr spec))
         (ratio (when (numberp (car rest)) (car rest)))
         (children (if ratio (cdr rest) rest)))
    (list kind ratio (nth 0 children) (nth 1 children))))

(defun agent-shell-studio-state--layout-leaves (spec buffers)
  "Return the live entries in BUFFERS that layout SPEC would render."
  (cond
   ((keywordp spec)
    (when-let* ((b (alist-get spec buffers))) (list b)))
   ((and (consp spec) (memq (car spec) '(left-right top-bottom)))
    (cl-destructuring-bind (_kind _ratio a b)
        (agent-shell-studio-state--layout-parse-split spec)
      (append (agent-shell-studio-state--layout-leaves a buffers)
              (agent-shell-studio-state--layout-leaves b buffers))))
   (t (error "Invalid layout spec node: %S" spec))))

(define-error 'agent-shell-studio-layout--split-failed "Layout split failed" 'user-error)

(defun agent-shell-studio-state--layout-render (window spec buffers)
  "Render SPEC into WINDOW, resolving leaf keys via BUFFERS alist.
Splits recursively; any subtree with no live buffers collapses,
yielding its sibling the freed space.  An optional RATIO in split
nodes controls the percentage allocated to the first child."
  (set-window-parameter window 'agent-shell-studio-layout-role nil)
  (cond
   ((keywordp spec)
    (when-let* ((b (alist-get spec buffers)))
      (set-window-parameter window 'agent-shell-studio-layout-role spec)
      (unless (eq (window-buffer window) b) (set-window-dedicated-p window nil))
      (set-window-buffer window b)))
   ((and (consp spec) (memq (car spec) '(left-right top-bottom)))
    (cl-destructuring-bind (kind ratio a b)
        (agent-shell-studio-state--layout-parse-split spec)
      (let ((a-has (agent-shell-studio-state--layout-leaves a buffers))
            (b-has (agent-shell-studio-state--layout-leaves b buffers)))
        (cond
         ((and (null a-has) (null b-has)) nil)
         ((null a-has) (agent-shell-studio-state--layout-render window b buffers))
         ((null b-has) (agent-shell-studio-state--layout-render window a buffers))
         (t
          (let* ((total (if (eq kind 'left-right)
                            (window-total-width window)
                          (window-total-height window)))
                 (first-size (when ratio
                               (round (* total (/ ratio 100.0)))))
                 (sibling (condition-case err
                              (split-window window first-size (if (eq kind 'left-right) 'right 'below))
                            (error (signal 'agent-shell-studio-layout--split-failed
                                           (list (error-message-string err)))))))
            (agent-shell-studio-state--layout-render window  a buffers)
            (agent-shell-studio-state--layout-render sibling b buffers)))))))
   (t (error "Invalid layout spec node: %S" spec))))

(defun agent-shell-studio-state--render-frame (layout buffers)
  "Render LAYOUT with BUFFERS atomically on the invoking frame."
  (let* ((window-persistent-parameters
          (cons '(agent-shell-studio-layout-role . t) window-persistent-parameters))
         (configuration (current-window-configuration))
         ;; Window configurations omit point in the current buffer.
         (origin (current-buffer))
         (origin-point (point)))
    (condition-case err
        (progn
          (dolist (panel agent-shell-studio-state-side-panels)
            (agent-shell-studio-state--ensure-side-panel (car panel) (cdr panel)))
          (let ((main (seq-find (lambda (w) (not (window-parameter w 'window-side)))
                                (window-list nil 'no-minibuf))))
            (unless main (error "No main window for workspace layout"))
            (select-window main)
            (delete-other-windows)
            (if (agent-shell-studio-state--layout-leaves layout buffers)
                (agent-shell-studio-state--layout-render main layout buffers)
              (set-window-parameter main 'agent-shell-studio-layout-role nil)
              (set-window-dedicated-p main nil)
              (set-window-buffer main (get-buffer-create " *Workspace Empty*")))
            (select-window main)))
      ((error quit)
       (set-window-configuration configuration)
       (when (buffer-live-p origin)
         (set-buffer origin)
         (goto-char origin-point))
       (if (eq (car err) 'agent-shell-studio-layout--split-failed)
           (user-error "Cannot fit %s layout in %d columns by %d lines; try fewer panes (%s)"
                       (or (car (rassoc layout agent-shell-studio-state-layout-presets)) "custom")
                       (frame-width) (frame-height) (cadr err))
         (signal (car err) (cdr err)))))))

;;;###autoload
(defun agent-shell-studio-state-apply-layout (&optional dir agent-buf layout workspace-id role-buffers restored view)
  "Arrange windows for DIR's workspace using its effective layout.
Configured side windows reopen if closed.  In the main area,
project buffers and the global editor are placed according
to the spec; components with no live buffer collapse out of the layout.
Hidden roles also collapse out, leaving their buffers alive.  The editor
preserves its current file across sessions and while hidden, and falls
back to the most recently used file or `*scratch*'.  When every role is
hidden or unavailable, the main window shows a neutral empty buffer.

AGENT-BUF, when non-nil, overrides the automatic lookup for the
Agent Shell buffer, useful when navigating cards in the manager
where the specific buffer is already known.

LAYOUT overrides both the workspace-specific and global layouts.
WORKSPACE-ID selects the saved visibility preferences.  Without an ID,
consult `agent-shell-studio-state-workspace-id-resolver-function', then
fall back to DIR's canonical path.

ROLE-BUFFERS is an optional alist of explicit role buffers.  Presence of a
role overrides directory lookup, including an explicit nil buffer.
With RESTORED, keep those restore results in this frame's selection
when reapplying a preset, independently of other frames' choices.

VIEW is a role to show alone, `normal' to leave Compact, or nil to keep
the frame's current view.  A (ROLE . BUFFER) pair zooms an existing pane
without replacing its contents, such as an Agent compose buffer.

DIR defaults to the first live session directory.  Interactively,
prompt with completion."
  (interactive
   (let ((dirs (agent-shell-studio-state--unique-session-dirs)))
     (list (and dirs (completing-read "Layout focus: "
                                      dirs nil t nil nil (car dirs))))))
  (agent-shell-studio-state--apply-context
   (list :directory dir :agent-buffer agent-buf :workspace-id workspace-id
         :role-buffers role-buffers :restored restored)
   :layout layout :view view))

(cl-defun agent-shell-studio-state--apply-context (context &key layout view)
  "Arrange the frame for the selection in CONTEXT.
LAYOUT overrides its effective layout.  VIEW selects a compact role or
`normal', as in `agent-shell-studio-state-apply-layout'."
  (let ((dir (or (plist-get context :directory)
                 (car (agent-shell-studio-state--unique-session-dirs))))
        (role-buffers (plist-get context :role-buffers))
        (workspace-id (plist-get context :workspace-id)))
    (unless dir
      (user-error "No managed buffers to lay out"))
    (agent-shell-studio--ensure-enabled)
    (let* ((agent-buf (if (assq :agent-shell role-buffers)
                           (alist-get :agent-shell role-buffers)
                         (or (plist-get context :agent-buffer)
                             (agent-shell-studio-state--first-agent-shell-for-dir dir))))
           (visibility-id
            (or workspace-id
                (and agent-shell-studio-state-workspace-id-resolver-function
                     (funcall agent-shell-studio-state-workspace-id-resolver-function
                              workspace-id dir agent-buf))
                (agent-shell-studio-state--canonical-directory dir)))
           (hidden (agent-shell-studio-state-hidden-roles visibility-id))
           (exact (and (consp view) (cdr view)))
           (compact (unless (eq view 'normal)
                      (or (if (consp view) (car view) view)
                          (frame-parameter nil 'agent-shell-studio-compact-role))))
           (effective-layout
            (or layout
                (and agent-shell-studio-state-layout-resolver-function
                     (funcall agent-shell-studio-state-layout-resolver-function
                              workspace-id dir agent-buf))
                agent-shell-studio-state-layout)))
      (unless (agent-shell-studio-state--layout-valid-p effective-layout)
        (error "Invalid effective layout: %S"
               effective-layout))
      ;; Capture before filtering: hiding the editor must not forget its file.
      (agent-shell-studio-state--remember-editor-buffer)
      (let* ((git (if (assq :magit role-buffers)
                      (alist-get :magit role-buffers)
                    (agent-shell-studio-state--existing-magit dir)))
             (buffers
              (seq-filter
               (lambda (entry)
                 (and (or compact (not (memq (car entry) hidden)))
                      (buffer-live-p (cdr entry))))
               (list (cons :agent-shell agent-buf)
                     (cons :editor
                           (cond (compact (or (and (buffer-live-p (alist-get :editor role-buffers))
                                                   (alist-get :editor role-buffers))
                                              (agent-shell-studio-state--editor-buffer)))
                                 ((assq :editor role-buffers) (alist-get :editor role-buffers))
                                 ((and (not (memq :editor hidden))
                                        (agent-shell-studio-state--layout-has-leaf-p
                                         effective-layout :editor))
                               (agent-shell-studio-state--editor-buffer))))
                     (cons :dired (if (assq :dired role-buffers)
                                      (alist-get :dired role-buffers)
                                    (agent-shell-studio-state--dired-buffer
                                     (agent-shell-studio--checkout-directory context))))
                     (cons :magit git)
                     (cons :terminal (if (assq :terminal role-buffers)
                                         (alist-get :terminal role-buffers)
                                       (agent-shell-studio-terminal-for-directory dir))))))
             (shown (and compact (if (buffer-live-p exact) compact
                                   (seq-find (lambda (role) (alist-get role buffers))
                                             (list compact :agent-shell :editor)))))
             (display (if (buffer-live-p exact) (list (cons shown exact)) buffers)))
        (prog1 (agent-shell-studio-state--render-frame (or shown effective-layout) display)
          (set-frame-parameter nil 'agent-shell-studio-compact-role shown)
          ;; Keep the identities even when their panes are intentionally hidden.
          (set-frame-parameter nil 'agent-shell-studio-selection
                               (append (list :workspace-id visibility-id :directory dir
                                             :agent-buffer agent-buf :magit-buffer git
                                             :role-buffers role-buffers :restored (plist-get context :restored))
                                       (when shown (list :compact-buffer (alist-get shown display))))))))))

;;; --- Slot prompts ---------------------------------------------------

(provide 'agent-shell-studio-layout)
;;; agent-shell-studio-layout.el ends here
