;;; agent-shell-studio-model.el --- Group live shells and Git checkouts -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Discover workspaces, resolve memberships and order their children.

;;; Code:

(require 'agent-shell-studio-core)
(require 'agent-shell-studio-rows)
(require 'agent-shell-studio-repository)
(require 'agent-shell-studio-worktrees)
(require 'agent-shell-studio-card)
(require 'agent-shell-studio-agent)
(require 'agent-shell-studio-git)
(require 'agent-shell-studio-terminal)

(defvar agent-shell-studio-state--hidden-roles)

(defconst agent-shell-studio--temporary-workspace-id "virtual:temporary"
  "Synthetic card ID for temporary agent shells.")

(defconst agent-shell-studio--downloads-workspace-id "virtual:downloads"
  "Card ID for shells rooted in `agent-shell-studio-downloads-directory'.")

;;; --- Sidebar selection -------------------------------------------

(defvar-local agent-shell-studio--registered-workspace-id nil
  "Virtual workspace ID explicitly assigned to this shell buffer.")

(defvar-local agent-shell-studio--selected-shell nil
  "Selected Agent Shell buffer, or nil for a workspace without a shell.
The workspace itself is identified by `agent-shell-studio-card--selected-id'.")

(defvar-local agent-shell-studio--navigation-level 'workspaces
  "Keyboard navigation level: `workspaces' or `shells'.")

(defvar-local agent-shell-studio--navigation-id nil
  "Workspace highlighted in the sidebar, independent of active selection.
Browsing does not apply layouts or clear unseen completions.")

(defvar-local agent-shell-studio--refresh-timer nil
  "Timer for auto-refreshing shell statuses.")

(defvar agent-shell-studio--layout-overrides (make-hash-table :test #'equal)
  "Workspace ID -> explicitly selected layout preset name.
An absent entry means the workspace inherits `agent-shell-studio-state-layout'.")

(defvar agent-shell-studio--titles (make-hash-table :test #'equal)
  "Workspace ID -> optional display name, independent of repository paths.
Names are captured and restored with the corresponding workspace record.")

(defvar agent-shell-studio--restore-shell-bases
  (make-hash-table :test #'equal)
  "Workspace ID -> base index reserved while restoring shell order.")
;;; --- Selection model (pure) ---------------------------------------

(defun agent-shell-studio--position-index (positions dir shell)
  "Index of (DIR . SHELL) in POSITIONS, or nil."
  (seq-position positions (cons dir shell) #'equal))

(defun agent-shell-studio--step (positions dir shell delta)
  "Return the entry in POSITIONS at offset DELTA from (DIR . SHELL).
Stop at the first or last entry if the offset is out of range.
If the starting pair is absent, return the first entry, or nil if empty."
  (when positions
    (let ((idx (agent-shell-studio--position-index positions dir shell)))
      (if (null idx)
          (car positions)
        (nth (max 0 (min (1- (length positions)) (+ idx delta)))
             positions)))))

(defvar agent-shell-studio--last-shell (make-hash-table :test #'equal)
  "DIR -> the shell buffer last selected in that project.
Selecting a project header lands back on this shell instead of the
first sub-tab, so switching projects returns to where you left off.
Entries whose buffer is gone are ignored at lookup time.  A present nil
means restore explicitly left the role empty.")

(defun agent-shell-studio--preferred-child (id children table &optional selected)
  "Choose among CHILDREN of ID using TABLE and optional current SELECTED.
A present nil in TABLE is an explicit absence, not a request for the
first child.  Otherwise prefer a surviving selection to the first child."
  (when-let* ((last (gethash id table t)))
    (cond ((memq selected children) selected)
          ((memq last children) last)
          (t (car children)))))

(defun agent-shell-studio--default-shell (entries dir)
  "Return the shell selected by DIR's bare header in ENTRIES, or nil.
Honour a deliberately empty role.  Otherwise prefer the remembered shell."
  (when-let* ((entry (assoc dir entries))
              (shells (agent-shell-studio--workspace-row-shells (cdr entry))))
    (agent-shell-studio--preferred-child
     dir (mapcar #'agent-shell-studio--shell-row-buffer shells) agent-shell-studio--last-shell)))

;;; --- Entries -------------------------------------------------------

(defvar agent-shell-studio--project-order)

(defvar agent-shell-studio--last-magit (make-hash-table :test #'equal)
  "Family ID to the independently selected Magit buffer, or explicit nil.")

(defvar agent-shell-studio--magit-order (make-hash-table :test #'equal)
  "Family ID to its manually ordered Magit checkout directories.")
(defvar agent-shell-studio--checkout-order (make-hash-table :test #'equal)
  "Checkout directory to its stable first-seen order.")
(defvar agent-shell-studio--checkout-order-next 0)
(defvar-local agent-shell-studio--navigation-child nil
  "The Agent or Magit child currently browsed within the active family.")
(defvar-local agent-shell-studio--navigation-role nil
  "Role of the browsed child, retained when that child buffer is killed.")
(defvar agent-shell-studio--selecting nil
  "Non-nil while selection is updating windows, to suppress focus recursion.")

(defvar agent-shell-studio-shell-workspaces-functions nil
  "Optional providers of workspace memberships for an Agent Shell buffer.
Each function receives BUFFER and returns a list of workspace directory IDs,
or nil to keep the default grouping.  The first non-nil result wins.
Providers must return cached data without I/O: refresh calls them repeatedly.
One buffer may belong to several workspaces; it remains one session.")

(defvar agent-shell-studio-shell-parent-functions nil
  "Optional providers of parent relationships between Agent Shell buffers.
Each function receives BUFFER and CANDIDATES, the buffers in this workspace,
and returns a parent buffer or nil.  The first non-nil result wins.
Only live parents in CANDIDATES are accepted.  Cycles become independent
roots.  Providers must return cached data without I/O and leave both
arguments unchanged.  With no provider, session grouping stays flat.")

(defvar agent-shell-studio-shell-session-display-functions nil
  "Functions returning display metadata for an Agent Shell buffer.
Each receives BUFFER and its LABEL and returns (ID . TITLE) or nil.
ID is a string.  TITLE is the sidebar title, or nil for an ID alone.
The first non-nil result wins.  Providers must use cached metadata only.")

(defvar agent-shell-studio--workspace-context nil
  "Workspace whose shared child is currently being collected or rendered.")

(defun agent-shell-studio--family-id (directory)
  "Resolve DIRECTORY to its family, preserving virtual IDs and non-Git paths."
  (if (or (null directory) (agent-shell-studio--virtual-workspace-p directory)) directory
    (or (plist-get (agent-shell-studio-repository-context directory) :id) directory)))

(defun agent-shell-studio--checkout (buffer &optional workspace-id)
  "Return BUFFER's checkout root, or its original directory outside Git.
WORKSPACE-ID selects a provider membership for a shared child buffer."
  (let ((dir (agent-shell-studio--buffer-dir
              buffer (or workspace-id agent-shell-studio--workspace-context))))
    (or (plist-get (agent-shell-studio-repository-context dir) :checkout) dir)))

(defun agent-shell-studio--magit-child-p (buffer)
  "Whether BUFFER is a live Magit status child."
  (and (bufferp buffer) (buffer-live-p buffer)
       (provided-mode-derived-p (buffer-local-value 'major-mode buffer) 'magit-status-mode)))

(defun agent-shell-studio--shell-child-p (buffer)
  "Whether BUFFER is an Agent Shell or an explicitly registered shell."
  (and (buffer-live-p buffer)
       (or (provided-mode-derived-p (buffer-local-value 'major-mode buffer) 'agent-shell-mode)
           (buffer-local-value 'agent-shell-studio--registered-workspace-id buffer))))

(defvar agent-shell-studio--git-placeholders (make-hash-table :test #'equal)
  "Checkout -> its placeholder, so a placeholder is the same object each time.")

(defun agent-shell-studio--git-placeholder (checkout)
  "Return the placeholder that stands for CHECKOUT's Git tab until Magit opens."
  (or (gethash checkout agent-shell-studio--git-placeholders)
      (puthash checkout (list 'agent-shell-studio-git-placeholder checkout)
               agent-shell-studio--git-placeholders)))

(defun agent-shell-studio--git-placeholder-p (object)
  "Whether OBJECT is a Git tab placeholder."
  (eq (car-safe object) 'agent-shell-studio-git-placeholder))

(defun agent-shell-studio--git-child-p (object)
  "Whether OBJECT is a Git child: a live Magit buffer or a placeholder."
  (or (agent-shell-studio--git-placeholder-p object)
      (agent-shell-studio--magit-child-p object)))

(defun agent-shell-studio--worktree-status-display (status)
  "Return the label and face for a scanned worktree STATUS."
  (pcase status
    ('clean '("Clean" . success))
    ('modified '("Modified" . warning))
    ('rebasing '("Rebasing" . font-lock-keyword-face))
    ('merging '("Merging" . font-lock-keyword-face))
    ('reverting '("Reverting" . font-lock-keyword-face))
    ('cherry-picking '("Cherry-pick" . font-lock-keyword-face))
    (_ '("Unavailable" . warning))))

(defun agent-shell-studio--placeholder-rows (worktrees git-rows)
  "Return placeholder Git rows for the WORKTREES that have no row in GIT-ROWS.
A worktree read gives each its branch and status."
  (when (consp worktrees)
    (cl-loop for (checkout branch status) in worktrees
             unless (seq-find (lambda (row)
                                (agent-shell-studio--same-checkout-p
                                 (agent-shell-studio--git-row-checkout row) checkout))
                              git-rows)
             do (unless (gethash checkout agent-shell-studio--checkout-order)
                  (puthash checkout (cl-incf agent-shell-studio--checkout-order-next)
                           agent-shell-studio--checkout-order))
             and collect (pcase-let ((`(,text . ,face)
                                      (agent-shell-studio--worktree-status-display status)))
                           (agent-shell-studio--make-git-row
                            :buffer (agent-shell-studio--git-placeholder checkout)
                            :branch branch :status text :face face :divergence ""
                            :checkout checkout))
             into rows
             finally return rows)))

(defun agent-shell-studio--same-checkout-p (a b)
  "Whether checkout directories A and B are the same."
  (and (stringp a) (stringp b)
       (equal (file-name-as-directory (abbreviate-file-name (expand-file-name a)))
              (file-name-as-directory (abbreviate-file-name (expand-file-name b))))))

(defun agent-shell-studio--children (fields)
  "Return every selectable Agent and Git child of FIELDS in display order.
Git children include placeholders for worktrees without Magit buffers."
  (append (mapcar #'agent-shell-studio--shell-row-buffer (agent-shell-studio--workspace-row-shells fields))
          (mapcar #'agent-shell-studio--git-row-buffer (agent-shell-studio--workspace-row-git-children fields))))

(defun agent-shell-studio--default-magit (entries id)
  "Return the remembered live Magit buffer for ID in ENTRIES.
If it is no longer available, prefer the first live Git child.
Honour a deliberately empty role."
  (when-let* ((fields (cdr (assoc id entries))))
    (let ((buffers (mapcar #'agent-shell-studio--git-row-buffer (agent-shell-studio--workspace-row-magits fields))))
      (agent-shell-studio--preferred-child id (seq-filter #'buffer-live-p buffers) agent-shell-studio--last-magit))))

(defvar agent-shell-studio--family-generation agent-shell-studio-repository--generation
  "Repository generation reflected by live workspace preferences.")

(defun agent-shell-studio--regroup-live-workspaces ()
  "Move live workspace preferences to newly discovered Git families.
The earliest card order survives; main checkout preferences win conflicts."
  (dolist (table (list agent-shell-studio--project-order agent-shell-studio--last-shell
                        agent-shell-studio--last-magit agent-shell-studio--magit-order
                        agent-shell-studio--layout-overrides
                        agent-shell-studio--titles
                        agent-shell-studio-state--hidden-roles))
    (let (keys)
      (maphash (lambda (key _) (push key keys)) table)
      (dolist (key (sort keys #'string<))
        (let ((family (agent-shell-studio--family-id key)))
          (unless (equal family key)
            (let ((old (gethash key table)) (current (gethash family table)))
              (when (or (null current)
                        (and (eq table agent-shell-studio--project-order) (< old current)))
                (puthash family old table)))
            (remhash key table)))))))

(defun agent-shell-studio--checkout-lessp (a b family)
  "Order checkout A before B within FAMILY, main first then first-seen."
  (cond ((equal a b) nil) ((equal a family) t) ((equal b family) nil)
        (t (< (gethash a agent-shell-studio--checkout-order 0)
              (gethash b agent-shell-studio--checkout-order 0)))))

(defun agent-shell-studio--sort-magits (buffers family &optional checkout)
  "Sort Git BUFFERS by FAMILY's manual order, then normal checkout order.
Manual order is independent of Agent order and can move the main checkout.
CHECKOUT returns an item's checkout, by default `agent-shell-studio--checkout',
so Git rows can be sorted too."
  (let ((order (gethash family agent-shell-studio--magit-order))
        (checkout (or checkout #'agent-shell-studio--checkout)))
    (cl-stable-sort
     buffers
     (lambda (a b)
       (let* ((a (funcall checkout a))
              (b (funcall checkout b))
              (i (seq-position order a #'equal))
              (j (seq-position order b #'equal)))
         (cond ((and i j) (< i j))
               (i t)
               (j nil)
               (t (agent-shell-studio--checkout-lessp a b family))))))))

(defun agent-shell-studio--selection-context (id &optional shell)
  "Return the layout context for workspace ID and Agent buffer SHELL.
If SHELL is nil, use the workspace's default shell.  The selected
Magit buffer determines the terminal and Dired checkout independently of SHELL."
  (let* ((shell (or shell (agent-shell-studio--default-shell agent-shell-studio-card--entries id)))
         (git (agent-shell-studio--default-magit agent-shell-studio-card--entries id))
         (dir (agent-shell-studio--selection-dir id shell git)))
    (when dir
      (append (list :workspace-id id :directory dir :agent-buffer shell)
              (when (assoc id agent-shell-studio-card--entries)
                (list :role-buffers
                      (list (cons :agent-shell shell)
                            (cons :magit git)
                            (cons :terminal
                                  (agent-shell-studio-terminal-for-directory
                                   (if git (agent-shell-studio--checkout git) dir))))))))))

(defun agent-shell-studio--checkout-directory (context)
  "Return CONTEXT's selected Magit checkout, or its workspace directory."
  (if-let* ((git (or (plist-get context :magit-buffer)
                     (alist-get :magit (plist-get context :role-buffers))))
            ((buffer-live-p git)))
      (agent-shell-studio--checkout git)
    (plist-get context :directory)))

(defun agent-shell-studio--terminal-worktree (repository entries)
  "Return the Git row in ENTRIES for a terminal's launch REPOSITORY context."
  (when-let* ((fields (cdr (assoc (plist-get repository :id) entries))))
    (seq-find (lambda (row) (equal (agent-shell-studio--git-row-checkout row)
                                   (plist-get repository :checkout)))
              (agent-shell-studio--workspace-row-git-children fields))))

(defun agent-shell-studio--terminal-tabs (entries)
  "List live terminals with display paths and any known branch in ENTRIES.
Only a recorded launch directory can associate a terminal with a worktree."
  (let (tabs)
    (dolist (buffer (buffer-list) (nreverse tabs))
      (when (agent-shell-studio-terminal-buffer-p buffer)
        (let* ((origin (agent-shell-studio-terminal-launch-directory buffer))
               (dir (or origin (buffer-local-value 'default-directory buffer)))
               (path (if (file-remote-p dir) dir (abbreviate-file-name dir)))
               (git (agent-shell-studio--terminal-worktree (agent-shell-studio-repository-context origin) entries)))
          (push (list :buffer buffer :path path
                      :name (agent-shell-studio-card--single-line (buffer-name buffer))
                      :branch (and git (agent-shell-studio--git-row-branch git)))
                tabs))))))

(defvar agent-shell-studio--magit-fields-cache (make-hash-table :test #'equal)
  "Git display fields keyed by checkout directory.
Sidebar refreshes reuse these fields until a Magit hook or an explicit
full refresh invalidates them.")

(defvar-local agent-shell-studio--observed-magit-directory nil
  "Directory for which this Magit buffer has already notified discovery.")

(defun agent-shell-studio--magit-fields (dir magit-buf)
  "Return cached Git fields for DIR, reading MAGIT-BUF on a cache miss.
The fields are (BRANCH STATUS-TEXT STATUS-FACE AHEAD-BEHIND), or nil
for a vanished checkout.  Never contact a remote host during collection."
  (let ((cached (gethash dir agent-shell-studio--magit-fields-cache 'unread)))
    (cond ((not (eq cached 'unread)) cached)
          ((file-remote-p dir) '("" "Remote" shadow ""))
          (t
           (puthash dir
                    (condition-case nil
                        (when (file-directory-p dir)
                          (let ((status (agent-shell-studio-git--get-status magit-buf)))
                            (list (agent-shell-studio-git--get-branch magit-buf)
                                  (car status) (cdr status)
                                  (agent-shell-studio-git--get-ahead-behind magit-buf))))
                      (file-error nil))
                    agent-shell-studio--magit-fields-cache)))))

(defun agent-shell-studio--family-worktrees (id checkouts)
  "Return the worktrees of workspace ID with CHECKOUTS, as far as they are known.
See `agent-shell-studio-worktrees-get'.  Virtual workspaces, workspaces
outside Git, and remote ones have none: an Agent of a virtual workspace
working in a checkout does not bring that repository's Git tabs along."
  (unless (agent-shell-studio--virtual-workspace-p id)
    (when-let* ((context (seq-some #'agent-shell-studio-repository-context checkouts)))
      (agent-shell-studio-worktrees-get id (plist-get context :checkout)))))

(defvar agent-shell-studio--known-families (make-hash-table :test #'equal)
  "A checkout of each Git family seen this session, keyed by family ID.
A family stays in the sidebar after its last Agent and Magit buffer
close, with a placeholder Git tab for each worktree, until a worktree
read finds none or none of its checkouts is left.")

(defun agent-shell-studio--retained-families (table)
  "Add to TABLE the known Git families it lacks that still have worktrees.
When the remembered checkout was removed or moved, the family is read
from another checkout its last read found, the main one first, or else
from its ID: the main checkout or a bare repository's Git directory.
Once a read from the Git directory finds a checkout, that one is kept."
  (maphash (lambda (id checkout)
             (unless (gethash id table)
               (let ((gone (not (file-directory-p checkout)))
                     (usable (seq-find #'file-directory-p
                                       (append (unless (equal checkout id) (list checkout))
                                               (mapcar #'car (agent-shell-studio-worktrees-cached id))
                                               (list id)))))
                 (unless (equal usable checkout)
                   (setq checkout usable)
                   (when checkout (puthash id checkout agent-shell-studio--known-families)))
                 ;; The last read still lists the removed or moved checkout.
                 (when (and gone checkout) (agent-shell-studio-worktrees-invalidate id)))
               (if (null checkout)
                   (remhash id agent-shell-studio--known-families)
                 ;; A read still under way keeps the family too.
                 (when (agent-shell-studio-worktrees-get id checkout)
                   (puthash id (list nil nil) table)))))
           agent-shell-studio--known-families))

(defvar agent-shell-studio--status-log (make-hash-table :test #'eq :weakness 'key)
  "Last observed status for each Agent Shell buffer.
A transition from Working to Ready can mark an unseen completion.")

(defvar agent-shell-studio--unseen-done (make-hash-table :test #'eq :weakness 'key)
  "Agent-shell buffers that finished working while not displayed.
Cleared when the buffer is shown again or its sub-tab is selected;
surfaces as the leading done segment in collapsed tabs' activity
summaries.")

(defvar agent-shell-studio--attention-order (make-hash-table :test #'eq :weakness 'key)
  "Order in which each shell first needed attention during its current wait.")

(defvar agent-shell-studio--attention-counter 0
  "Sequence number of the last newly observed attention state.")

(defun agent-shell-studio--observe-attention (buffer active)
  "Remember when BUFFER first became ACTIVE, or clear its place."
  (if active
      (unless (gethash buffer agent-shell-studio--attention-order)
        (puthash buffer (cl-incf agent-shell-studio--attention-counter)
                 agent-shell-studio--attention-order))
    (remhash buffer agent-shell-studio--attention-order)))

(defun agent-shell-studio--shell-visible-p (buf)
  "Whether BUF or its existing Agent Shell viewport is on screen."
  (and (buffer-live-p buf)
       (or (get-buffer-window buf t)
           (when-let* ((view (agent-shell-studio-compat--viewport buf)))
             (get-buffer-window view t)))))

(defun agent-shell-studio--shell-fields (buf)
  "Collect the sidebar fields for shell BUF.
Return an `agent-shell-studio--shell-row'.  Its done field marks a
Working to Ready transition while BUF was hidden and clears when BUF
is displayed.  Duration is the current or last turn in seconds."
  (let* ((status (agent-shell-studio-agent--get-combined-status buf))
         (raw (substring-no-properties status))
         (prev (gethash buf agent-shell-studio--status-log)))
    (puthash buf raw agent-shell-studio--status-log)
    (cond
     ((agent-shell-studio--shell-visible-p buf)
      (remhash buf agent-shell-studio--unseen-done))
     ((and (equal prev "Working") (equal raw "Ready"))
      (puthash buf t agent-shell-studio--unseen-done)))
    (agent-shell-studio--observe-attention
     buf (or (equal raw "Waiting")
             (and (equal raw "Ready") (gethash buf agent-shell-studio--unseen-done))))
    (let* ((label (agent-shell-studio-agent--get-label buf))
           (display (run-hook-with-args-until-success
                     'agent-shell-studio-shell-session-display-functions buf label)))
      (agent-shell-studio--make-shell-row
       :buffer buf :name (buffer-name buf) :status status :label label :display display
       :mode (agent-shell-studio-agent--get-session-mode buf)
       :model (agent-shell-studio-agent--get-model-id buf)
       :permissions (agent-shell-studio-agent--count-pending-permissions buf)
       :done (and (gethash buf agent-shell-studio--unseen-done) t)
       :duration (agent-shell-studio-agent--get-turn-duration buf status)
       :usage (agent-shell-studio-agent--get-context-usage buf)
       :session-title (agent-shell-studio-agent--get-session-title buf)))))

(defvar-local agent-shell-studio--restored-memberships nil
  "Memberships from the last slot, used only when no provider supplies them.")

(defun agent-shell-studio--buffer-dir (buf &optional workspace-id)
  "Return BUF's actual directory, except on a secondary shell WORKSPACE-ID.
Never replace a linked shell's launch directory with its own family ID."
  (let* ((path (buffer-local-value 'default-directory buf))
         (actual (if (file-remote-p path) path (abbreviate-file-name path))))
    (if (and workspace-id (not (agent-shell-studio--virtual-workspace-p workspace-id))
             (agent-shell-studio--shell-child-p buf)
             (or agent-shell-studio-shell-workspaces-functions
                 (buffer-local-value 'agent-shell-studio--restored-memberships buf))
             (not (equal workspace-id (agent-shell-studio--family-id actual)))
             (member workspace-id (agent-shell-studio-shell-workspace-ids buf)))
        (or (agent-shell-studio-repository-representative workspace-id) workspace-id)
      actual)))

(defun agent-shell-studio--register-shell-workspace (buf workspace-id)
  "Register shell BUF under virtual WORKSPACE-ID and return BUF."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (setq-local agent-shell-studio--registered-workspace-id workspace-id)))
  buf)

(defvar-local agent-shell-studio--temporary-directory nil
  "Original scratch directory, independent of the worker's effective cwd.")

(defun agent-shell-studio--register-temporary-shell (buf)
  "Register Agent Shell BUF and its scratch directory, and return BUF."
  (with-current-buffer buf
    (setq agent-shell-studio--temporary-directory
          (or (agent-shell-studio-compat--temporary-p buf)
              agent-shell-studio--temporary-directory default-directory)))
  (agent-shell-studio--register-shell-workspace
   buf agent-shell-studio--temporary-workspace-id))

(defun agent-shell-studio--launch-temporary-shell (start &rest args)
  "Run START with ARGS in its scratch directory and register the result."
  (agent-shell-studio--register-temporary-shell
   (apply #'agent-shell-studio-compat--launch-temporary start args)))

(defun agent-shell-studio--install-temporary-shell-registration ()
  "Install public-constructor registration exactly once."
  (unless (advice-member-p #'agent-shell-studio--launch-temporary-shell
                           'agent-shell-new-temp-shell)
    (advice-add 'agent-shell-new-temp-shell :around
                #'agent-shell-studio--launch-temporary-shell)))

(defun agent-shell-studio--agent-shell-temporary-marker-p (buf)
  "Return non-nil if BUF has a private Agent Shell temporary marker.
This lets Studio recognise shells created before it was enabled."
  (agent-shell-studio-compat--temporary-p buf))

(defun agent-shell-studio--temporary-shell-p (buf)
  "Return non-nil when BUF belongs to the temporary virtual workspace.
Adopt BUF if Agent Shell marks it as temporary but Studio has not
registered it, for example after a restart."
  (and (buffer-live-p buf)
       (or (equal
            (buffer-local-value
             'agent-shell-studio--registered-workspace-id buf)
            agent-shell-studio--temporary-workspace-id)
           (when (agent-shell-studio--agent-shell-temporary-marker-p buf)
             (agent-shell-studio--register-temporary-shell buf)
             t))))

(defun agent-shell-studio--downloads-directory-p (dir)
  "Return non-nil when DIR denotes the configured Downloads directory."
  (and dir (equal (agent-shell-studio--canonical-dir dir)
                  (agent-shell-studio--canonical-dir agent-shell-studio-downloads-directory))))

(defun agent-shell-studio--workspace-id-for-dir (dir)
  "Return the workspace card ID for filesystem directory DIR."
  (if (agent-shell-studio--downloads-directory-p dir)
      agent-shell-studio--downloads-workspace-id
    (agent-shell-studio--family-id dir)))

(defun agent-shell-studio-shell-workspace-ids (buf)
  "Return every workspace ID containing shell BUF, in provider order.
Without a provider, preserve its normal filesystem or virtual membership."
  (let ((provided (and (agent-shell-studio--shell-child-p buf)
                       (run-hook-with-args-until-success
                        'agent-shell-studio-shell-workspaces-functions buf))))
    (if provided
        (progn
          (unless (and (proper-list-p provided)
                       (seq-every-p (lambda (id) (and (stringp id)
                                                     (not (string-empty-p id))))
                                    provided))
            (error "Workspace provider must return a list of directory IDs"))
          (delete-dups (mapcar #'agent-shell-studio--family-id provided)))
      (cond ((agent-shell-studio--temporary-shell-p buf)
             (list agent-shell-studio--temporary-workspace-id))
            ((buffer-local-value 'agent-shell-studio--restored-memberships buf))
            (t (list (agent-shell-studio--workspace-id-for-dir
                      (agent-shell-studio--buffer-dir buf))))))))

(defun agent-shell-studio--workspace-id-for-shell (buf)
  "Return BUF's active eligible workspace ID, or its first membership."
  (let* ((ids (agent-shell-studio-shell-workspace-ids buf))
         (manager (agent-shell-studio--buffer))
         (active (and manager (buffer-local-value 'agent-shell-studio-card--selected-id manager))))
    (if (member active ids) active (car ids))))

(defun agent-shell-studio--virtual-workspace-p (id)
  "Return non-nil when ID identifies a virtual workspace."
  (member id (list agent-shell-studio--temporary-workspace-id
                   agent-shell-studio--downloads-workspace-id)))

(defun agent-shell-studio--default-workspace-label (id)
  "Return the original path or virtual label for workspace ID."
  (cond
   ((equal id agent-shell-studio--temporary-workspace-id) "Temporary")
   ((equal id agent-shell-studio--downloads-workspace-id) "Downloads")
   ((agent-shell-studio-repository-representative id)
    (let* ((path (directory-file-name id)) (name (file-name-nondirectory path)))
      (if (equal name ".git")
          (file-name-nondirectory (directory-file-name (file-name-directory path)))
        (string-remove-suffix ".git" name))))
   (t id)))

(defun agent-shell-studio--workspace-label (id)
  "Return ID's custom workspace name, or its original path label."
  (or (gethash id agent-shell-studio--titles)
      (agent-shell-studio--default-workspace-label id)))

(defun agent-shell-studio--checkout-label (directory &optional width)
  "Label DIRECTORY consistently in Agent and Git child tabs.
Use the checkout name when its parent matches the main repository's
parent; otherwise keep its full abbreviated path.  Unknown repositories
retain their directory label.  Optional positive WIDTH clips the start
of a long label so the checkout name remains visible."
  (let* ((context (unless (agent-shell-studio--virtual-workspace-p directory)
                    (agent-shell-studio-repository-context directory)))
         (checkout (plist-get context :checkout))
         (main (plist-get context :main))
         (label (if (and checkout main
                         (equal (file-name-directory (directory-file-name checkout))
                                (file-name-directory (directory-file-name main))))
                    (file-name-nondirectory (directory-file-name checkout))
                  (agent-shell-studio--default-workspace-label (or checkout directory)))))
    (if (and width (> (string-width label) width))
        (concat "…" (truncate-string-to-width label (string-width label)
                                               (- (string-width label) (1- width))))
      label)))

(defvar agent-shell-studio-state-layout)
(defvar agent-shell-studio-state-layout-presets)
(defvar agent-shell-studio-state-side-panels)

(defun agent-shell-studio--canonical-dir (dir)
  "Return DIR directory-terminated, expanding and abbreviating only local paths."
  (when dir
    (file-name-as-directory
     (if (file-remote-p dir) dir (abbreviate-file-name (expand-file-name dir))))))

(defun agent-shell-studio--workspace-id-for-context (workspace-id dir agent-buf)
  "Return the exact workspace ID for a layout application context.
WORKSPACE-ID wins when supplied.  Otherwise a live AGENT-BUF retains
its virtual grouping, while DIR deliberately remains a raw filesystem
ID so a Downloads Magit tab cannot be confused with its virtual shell
tab."
  (or workspace-id
      (and (buffer-live-p agent-buf)
           (agent-shell-studio--workspace-id-for-shell agent-buf))
      (agent-shell-studio--family-id (agent-shell-studio--canonical-dir dir))))

(defun agent-shell-studio--layout-preset (name)
  "Return the named layout preset NAME, or nil when it is unavailable."
  (and name
       (boundp 'agent-shell-studio-state-layout-presets)
       (assoc name agent-shell-studio-state-layout-presets)))

(defun agent-shell-studio-layout-resolver (workspace-id dir agent-buf)
  "Return the explicit layout spec for the supplied workspace context.
Nil means inherit the global `agent-shell-studio-state-layout'.  Exact
WORKSPACE-ID identity is preserved when available; otherwise DIR and
AGENT-BUF provide the role-aware fallback described by
`agent-shell-studio--workspace-id-for-context'."
  (when-let* ((id (agent-shell-studio--workspace-id-for-context
                   workspace-id dir agent-buf))
              (name (gethash id agent-shell-studio--layout-overrides))
              (preset (agent-shell-studio--layout-preset name)))
    (cdr preset)))

(defun agent-shell-studio--effective-layout (workspace-id dir agent-buf)
  "Return the effective layout for WORKSPACE-ID, DIR and AGENT-BUF."
  (or (agent-shell-studio-layout-resolver workspace-id dir agent-buf)
      (and (boundp 'agent-shell-studio-state-layout) agent-shell-studio-state-layout)))

(defun agent-shell-studio--selection-dir (id shell &optional git)
  "Return the layout directory for workspace ID and its selected SHELL.
Prefer the main checkout, or a real child (selected GIT first) if
the family is identified by its metadata.  A virtual workspace
without a live shell has no directory."
  (cond
   ((agent-shell-studio-repository-representative id)
    (let ((git (or git (gethash id agent-shell-studio--last-magit))))
      (or (and (buffer-live-p git) (agent-shell-studio--checkout git))
          (and (buffer-live-p shell) (agent-shell-studio--checkout shell id))
          (agent-shell-studio-repository-representative id))))
   ((and id (not (agent-shell-studio--virtual-workspace-p id))
         (when-let* ((ctx (agent-shell-studio-repository-context id)))
           (or (plist-get ctx :main) (plist-get ctx :checkout)))))
   ((and shell (buffer-live-p shell)) (agent-shell-studio--buffer-dir shell id))
   ((agent-shell-studio--virtual-workspace-p id) nil)
   (t id)))

(defvar agent-shell-studio--shell-order (make-hash-table :test #'eq :weakness 'key)
  "BUF -> display rank.  New or restored shells receive positive ranks.
Each sent prompt assigns a new negative rank to put its shell first.")

(defvar agent-shell-studio--shell-order-next 0
  "Counter for assigning display ranks in `agent-shell-studio--shell-order'.")

(defvar agent-shell-studio--restored-shell-ranks (make-hash-table :test #'equal)
  "Workspace IDs mapped to that workspace's saved buffer ranks.")

(defun agent-shell-studio--shell-rank (buffer order)
  "Return BUFFER's rank in ORDER for the current workspace."
  (let ((global (gethash buffer order 0)))
    (if (and (eq order agent-shell-studio--shell-order) (>= global 0))
        (if-let* ((ranks (gethash agent-shell-studio--workspace-context
                                  agent-shell-studio--restored-shell-ranks)))
            (gethash buffer ranks global)
          global)
      global)))

(defun agent-shell-studio--record-prompt ()
  "Promote this shell and retire the previous turn's attention state."
  (remhash (current-buffer) agent-shell-studio--unseen-done)
  (agent-shell-studio--observe-attention (current-buffer) nil)
  (puthash (current-buffer) (- (cl-incf agent-shell-studio--shell-order-next))
           agent-shell-studio--shell-order))

(defun agent-shell-studio--shell-killed-p (fields)
  "Return non-nil if the shell described by FIELDS is killed."
  (string= (substring-no-properties (agent-shell-studio--shell-row-status fields)) "Killed"))

(defun agent-shell-studio--shell-fields-less-p (a b order)
  "Compare shell fields A and B by ORDER, putting killed shells last."
  (let ((killed-a (agent-shell-studio--shell-killed-p a))
        (killed-b (agent-shell-studio--shell-killed-p b)))
    (if (eq killed-a killed-b)
        (< (agent-shell-studio--shell-rank (agent-shell-studio--shell-row-buffer a) order)
           (agent-shell-studio--shell-rank (agent-shell-studio--shell-row-buffer b) order))
      killed-b)))

(defun agent-shell-studio--sort-shell-fields (shell-fields)
  "Sort SHELL-FIELDS by latest sent prompt, then saved or first-seen order.
Keep killed shells at the bottom."
  (dolist (sf shell-fields)
    (unless (gethash (agent-shell-studio--shell-row-buffer sf) agent-shell-studio--shell-order)
      (puthash (agent-shell-studio--shell-row-buffer sf)
               (setq agent-shell-studio--shell-order-next
                     (1+ agent-shell-studio--shell-order-next))
               agent-shell-studio--shell-order)))
  (sort shell-fields
        (lambda (a b)
          (agent-shell-studio--shell-fields-less-p a b agent-shell-studio--shell-order))))

(defun agent-shell-studio--nest-shell-fields (shell-fields)
  "Group sorted SHELL-FIELDS beneath their provider-supplied parents.
Keep existing fields; populate the PARENT and DEPTH slots when an edge
exists.  Sort branches by their latest sent prompt, using input order for
ties.  Missing, dead and
self parents are ignored; every member of a cycle becomes a root.
The input list and vectors are not modified."
  (if (null agent-shell-studio-shell-parent-functions) shell-fields
    (let ((buffers (mapcar #'agent-shell-studio--shell-row-buffer shell-fields))
          (parents (make-hash-table :test #'eq))
          (done (make-hash-table :test #'eq))
          (children (make-hash-table :test #'eq)))
      (dolist (buffer buffers)
        (when (buffer-live-p buffer)
          (let ((parent (run-hook-with-args-until-success
                         'agent-shell-studio-shell-parent-functions buffer buffers)))
            (when (and (buffer-live-p parent) (memq parent buffers)
                       (not (eq parent buffer)))
              (puthash buffer parent parents)))))
      ;; Walk each parent chain once.  Detach the cycle itself, keeping
      ;; any ordinary descendants attached to their now-independent roots.
      (dolist (buffer buffers)
        (unless (gethash buffer done)
          (let ((cursor buffer) path (seen (make-hash-table :test #'eq)))
            (while (and cursor (not (gethash cursor done))
                        (not (gethash cursor seen)))
              (puthash cursor t seen)
              (push cursor path)
              (setq cursor (gethash cursor parents)))
            (when (gethash cursor seen)
              (dolist (member (memq cursor (reverse path)))
                (remhash member parents)))
            (dolist (member path) (puthash member t done)))))
      (if (zerop (hash-table-count parents)) shell-fields
        (let ((branch-order (make-hash-table :test #'eq)))
          (dolist (sf shell-fields)
            (let* ((buffer (agent-shell-studio--shell-row-buffer sf))
                   (parent (gethash buffer parents))
                   (rank (gethash buffer agent-shell-studio--shell-order 0)))
              (push sf (gethash parent children))
              (unless (agent-shell-studio--shell-killed-p sf)
                (while (and buffer (< rank (gethash buffer branch-order 0)))
                  (puthash buffer rank branch-order)
                  (setq buffer (gethash buffer parents))))))
          (cl-labels ((ordered (parent)
                        (cl-stable-sort (nreverse (gethash parent children))
                                        (lambda (a b)
                                          (agent-shell-studio--shell-fields-less-p a b branch-order)))))
            (let ((pending (mapcar (lambda (sf) (cons sf 0)) (ordered nil)))
                  result)
              (while pending
                (let* ((node (pop pending)) (sf (car node)) (depth (cdr node))
                       (buffer (agent-shell-studio--shell-row-buffer sf))
                       (fields (copy-sequence sf)))
                  (setf (agent-shell-studio--shell-row-parent fields) (gethash buffer parents)
                        (agent-shell-studio--shell-row-depth fields) depth)
                  (push fields result)
                  (dolist (child (reverse (ordered buffer)))
                    (push (cons child (1+ depth)) pending))))
              (nreverse result))))))))

(defvar agent-shell-studio--project-order (make-hash-table :test #'equal)
  "WORKSPACE-ID -> first-seen index, the manual top-level tab order.
Seeded alphabetically when a project first appears, then changed
only by the move/promote commands — the panel never reorders
projects on its own.  Persisted by the ordered workspace records in
agent-shell-studio-state slots and reseeded before component restoration.")

(defvar agent-shell-studio--project-order-next 0
  "Next first-seen index for `agent-shell-studio--project-order'.")

(defun agent-shell-studio-project-lessp (a b)
  "Order exact workspace IDs A before B per the manual arrangement.
Unknown IDs sort last, alphabetically.  Deliberately do not normalise
filesystem paths here: raw Downloads Magit and virtual Downloads shells
are separate top-level tabs."
  (let ((ia (gethash a agent-shell-studio--project-order
                     most-positive-fixnum))
        (ib (gethash b agent-shell-studio--project-order
                     most-positive-fixnum)))
    (if (= ia ib) (string< a b) (< ia ib))))

(defun agent-shell-studio--entries ()
  "Return ordered workspace IDs paired with their current display rows."
  (let ((agent-shell-studio-repository--collection-names (make-hash-table :test #'equal))
        (table (make-hash-table :test #'equal))
        (git-children (make-hash-table :test #'eq))
        (terminal-dirs (make-hash-table :test #'equal)))
    (cl-labels ((add (id buffer role checkout)
                  (let ((cell (or (gethash id table) (list nil nil))))
                    (unless (gethash checkout agent-shell-studio--checkout-order)
                      (puthash checkout (cl-incf agent-shell-studio--checkout-order-next)
                               agent-shell-studio--checkout-order))
                    (if (eq role :magit) (setcar cell (append (car cell) (list buffer)))
                      (setcar (cdr cell) (append (cadr cell) (list buffer))))
                    (puthash id cell table))))
      ;; Reverse the MRU buffer list only for first discovery; stored ranks
      ;; keep subsequent focus changes from affecting checkout order.
      (dolist (buf (reverse (buffer-list)))
        (when-let* ((dir (agent-shell-studio-terminal-launch-directory buf)))
          (puthash dir t terminal-dirs))
        (when (agent-shell-studio--magit-child-p buf)
          (with-current-buffer buf
            (unless (equal default-directory agent-shell-studio--observed-magit-directory)
              (agent-shell-studio-repository-notice-checkout default-directory)
              (setq agent-shell-studio--observed-magit-directory default-directory)))
          (when-let* ((checkout (agent-shell-studio--checkout buf))
                      (fields (agent-shell-studio--magit-fields checkout buf)))
            (pcase-let ((`(,branch ,status ,face ,divergence) fields))
              (puthash buf (agent-shell-studio--make-git-row
                            :buffer buf :branch branch :status status :face face
                            :divergence divergence :checkout checkout)
                       git-children))
            (add (agent-shell-studio--family-id checkout) buf :magit checkout))))
      (let ((shells (agent-shell-buffers)))
        (dolist (buf (seq-filter #'buffer-live-p (if (listp shells) shells (list shells))))
          (dolist (id (agent-shell-studio-shell-workspace-ids buf))
            (add id buf :agent-shell (agent-shell-studio--checkout buf id))))))
    (agent-shell-studio--retained-families table)
    (unless (eql agent-shell-studio--family-generation agent-shell-studio-repository--generation)
      (agent-shell-studio--regroup-live-workspaces)
      (setq agent-shell-studio--family-generation agent-shell-studio-repository--generation))
    (setq agent-shell-studio-card--selected-id (agent-shell-studio--family-id agent-shell-studio-card--selected-id)
          agent-shell-studio--navigation-id (agent-shell-studio--family-id agent-shell-studio--navigation-id))
    (let (ids)
      (maphash (lambda (id _) (push id ids)) table)
      (dolist (id (sort (copy-sequence ids) #'string<))
        (unless (gethash id agent-shell-studio--project-order)
          (puthash id (cl-incf agent-shell-studio--project-order-next) agent-shell-studio--project-order)))
      (mapcar
       (lambda (id)
         (let* ((agent-shell-studio--workspace-context id)
                (cell (gethash id table))
                (magits (agent-shell-studio--sort-magits (car cell) id))
                (shells (agent-shell-studio--nest-shell-fields
                         (agent-shell-studio--sort-shell-fields
                          (cl-stable-sort
                           (mapcar #'agent-shell-studio--shell-fields (cadr cell))
                           (lambda (a b) (agent-shell-studio--checkout-lessp
                                          (agent-shell-studio--checkout (agent-shell-studio--shell-row-buffer a))
                                          (agent-shell-studio--checkout (agent-shell-studio--shell-row-buffer b)) id))))))
                (shell-bufs (mapcar #'agent-shell-studio--shell-row-buffer shells))
                (active (equal id agent-shell-studio-card--selected-id))
                (selected-magit (agent-shell-studio--preferred-child id magits agent-shell-studio--last-magit))
                (selected-shell (agent-shell-studio--preferred-child
                                 id shell-bufs agent-shell-studio--last-shell
                                 (and active agent-shell-studio--selected-shell)))
                (git-fields (mapcar (lambda (buffer) (gethash buffer git-children)) magits))
                (checkouts (delete-dups
                            (mapcar #'agent-shell-studio--checkout (append magits shell-bufs))))
                worktrees children)
           (setq checkouts (sort checkouts (lambda (a b) (agent-shell-studio--checkout-lessp a b id))))
           (when active (setq agent-shell-studio--selected-shell selected-shell))
           (when selected-shell (puthash id selected-shell agent-shell-studio--last-shell))
           (cond (selected-magit (puthash id selected-magit agent-shell-studio--last-magit))
                 ((gethash id agent-shell-studio--last-magit) (remhash id agent-shell-studio--last-magit)))
           (setq worktrees
                 (if checkouts
                     (agent-shell-studio--family-worktrees id checkouts)
                   ;; An idle family is read from where it was last seen,
                   ;; which may be a bare repository with no working tree.
                   (when-let* ((known (gethash id agent-shell-studio--known-families)))
                     (agent-shell-studio-worktrees-get id known))))
           ;; Remember the family while its first read is still pending,
           ;; so closing its last buffer meanwhile keeps the card.
           (if worktrees
               (puthash id (or (car checkouts) (gethash id agent-shell-studio--known-families))
                        agent-shell-studio--known-families)
             (remhash id agent-shell-studio--known-families))
           (setq children
                 (if-let* ((placeholders (agent-shell-studio--placeholder-rows worktrees git-fields)))
                     (agent-shell-studio--sort-magits
                      (append git-fields placeholders) id #'agent-shell-studio--git-row-checkout)
                   git-fields))
           (unless (zerop (hash-table-count terminal-dirs))
             (dolist (row children)
               (setf (agent-shell-studio--git-row-terminal-p row)
                     (gethash (agent-shell-studio-terminal-canonical-directory
                               (agent-shell-studio--git-row-checkout row))
                              terminal-dirs))))
           (cons id (agent-shell-studio--make-workspace-row
                     :shells shells :selected-shell (and active selected-shell)
                     :selected-p active :magits git-fields :selected-magit selected-magit :checkouts checkouts
                     :worktrees worktrees :git-children children))))
       (sort ids #'agent-shell-studio-project-lessp)))))

(provide 'agent-shell-studio-model)
;;; agent-shell-studio-model.el ends here
