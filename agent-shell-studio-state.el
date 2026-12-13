;;; agent-shell-studio-state.el --- Workspace session slots -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A slot is one data form.  The :agents table contains one record per
;; buffer; :agent-keys and :selected-agent-key are local to this file.
;; A top-level :compact-role records the saving frame's Compact pane.
;; Slots without a Compact role use the normal workspace view.
;; The optional :sidebar-view defaults to the workspace tree.
;; Only launch directories are saved for terminals and Dired panes.
;; A workspace saves at most one Magit directory, its selected Git tab
;; (or its first one when the selection is deliberately empty): every
;; worktree already has a Git tab, so the others open on demand.
;; Optional :git-tab-order stores presentation paths independently of Magit.
;; At the sidebar boundary, records instead contain ordered :agent-shells
;; and a :selected-agent-ordinal.  These records are not a disk schema.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-shell-studio-core)
(require 'agent-shell-studio-agent)
(require 'agent-shell-studio-compat)
(require 'agent-shell-studio-repository)
(require 'agent-shell-studio-terminal)
(require 'agent-shell-studio-layout)
(require 'agent-shell-studio-worktrees)

(autoload 'agent-shell-studio--ensure-enabled "agent-shell-studio")
(declare-function agent-shell-studio-set-sidebar-view "agent-shell-studio-views" (view))
(declare-function agent-shell-studio-capture-workspaces "agent-shell-studio" ())
(declare-function agent-shell-studio-restore-workspaces-begin "agent-shell-studio" (records))
(declare-function agent-shell-studio-restore-shell "agent-shell-studio" (id buffer ordinal))
(declare-function agent-shell-studio-restore-selection "agent-shell-studio" (records))
(declare-function agent-shell-studio-remember-selections "agent-shell-studio" (records &optional entries))
(declare-function agent-shell-studio-relocate--active-p "agent-shell-studio-relocate" ())
(declare-function agent-shell-studio--temporary-shell-p "agent-shell-studio-model" (buffer))
(declare-function agent-shell-buffers "agent-shell" ())
(defvar agent-shell-studio-agent--label)
(defvar agent-shell-studio-agent--stop-process)

(defcustom agent-shell-studio-state-directory
  (locate-user-emacs-file "agent-shell-studio/slots/")
  "Local directory holding workspace slots."
  :type 'directory :group 'agent-shell-studio)

(defcustom agent-shell-studio-state-auto-save-interval 300
  "Seconds between checks for workspace changes while Studio is enabled.
Studio keeps one \"auto save\" slot and offers to restore it on startup
when it is newer than every manual slot.  Set this to nil to disable
both behaviours.  Configure the interval before enabling Studio."
  :type '(choice (const :tag "Disabled" nil) (integer :tag "Seconds"))
  :group 'agent-shell-studio)

(defconst agent-shell-studio-state--auto-save-slot "auto save"
  "Reserved slot name outside the set of valid manual names.")
(defconst agent-shell-studio-state--slot-name-regexp
  (concat "\\(?:" (regexp-quote agent-shell-studio-state--auto-save-slot) "\\|[A-Za-z0-9._-]+\\)")
  "Match a slot name without its file extension.")
(defvar agent-shell-studio-state--auto-save-timer nil
  "Startup check or periodic workspace save owned by Studio's global mode.")

(defcustom agent-shell-studio-state-capture-workspaces-function
  #'agent-shell-studio-capture-workspaces
  "Function returning ordered live workspace descriptors.
Include :id, :directory, :layout, :agent-buffers, :magit-buffers
and :terminal-directories.  Use :selected-agent and :selected-magit
to specify the selected buffers, including an explicitly empty selection.
When nil, collect Git families and non-Git directories without a sidebar."
  :type '(choice (const nil) function) :group 'agent-shell-studio)

(defcustom agent-shell-studio-state-restore-workspaces-begin-function
  #'agent-shell-studio-restore-workspaces-begin
  "Function called with validated sidebar records before opening buffers."
  :type '(choice (const nil) function) :group 'agent-shell-studio)

(defcustom agent-shell-studio-state-restore-shell-function
  #'agent-shell-studio-restore-shell
  "Function called with a workspace ID, live shell and saved ordinal.
Called once per membership, including for an already running shell."
  :type '(choice (const nil) function) :group 'agent-shell-studio)

(defcustom agent-shell-studio-state-restore-selection-function
  #'agent-shell-studio-restore-selection
  "Function selecting a restored workspace and returning its layout context.
Its argument is the ordered list of sidebar records."
  :type '(choice (const nil) function) :group 'agent-shell-studio)

(defvar agent-shell-studio-state--last-slot nil "Last slot saved or restored.")
(defvar agent-shell-studio-state--restore-job nil "Active asynchronous restore job.")
(defconst agent-shell-studio-state--schema 'agent-shell-studio/workspaces)
(defconst agent-shell-studio-state--version 1)
(defconst agent-shell-studio-state--ephemeral-workspace-ids '("virtual:temporary"))

(defun agent-shell-studio-state--text-p (value)
  "Return non-nil if VALUE is a string without text properties."
  (and (stringp value)
       (equal-including-properties value (substring-no-properties value))))

(defun agent-shell-studio-state--valid-workspace-title-p (title)
  "Whether TITLE is nonblank text suitable for one sidebar row."
  (and (stringp title) (not (string-blank-p title))
       (not (string-match-p "[[:cntrl:]]" title))))

(defun agent-shell-studio-state--valid-workspace-layout-p (layout)
  "Return non-nil when LAYOUT is an inheriting or named layout value."
  (or (eq layout :default)
      (and (agent-shell-studio-state--text-p layout) (> (length layout) 0))))

(defun agent-shell-studio-state--canonical-directory (dir)
  "Return DIR expanded, abbreviated, and with a trailing slash.
Never resolve a remote home or contact a missing checkout to validate a slot."
  (if-let* ((remote (file-remote-p dir)))
      (let* ((local (file-remote-p dir 'localname))
             (file-name-handler-alist nil)
             (path (cond ((string-prefix-p "/" local) (expand-file-name local "/"))
                         ((string-prefix-p "~" local)
                          (let ((slash (or (string-search "/" local) (length local))))
                            (concat (substring local 0 slash)
                                    (expand-file-name (substring local slash) "/"))))
                         (t local))))
        (concat remote (file-name-as-directory path)))
    (file-name-as-directory (abbreviate-file-name (expand-file-name dir)))))

(defun agent-shell-studio-state--exact-plist-p (value keys &optional optional)
  "Whether VALUE has required KEYS and only allowed OPTIONAL keys.
Duplicate keys are rejected."
  (and (proper-list-p value)
       (zerop (% (length value) 2))
       (let ((actual (cl-loop for (key _value) on value by #'cddr collect key))
             (allowed (append keys optional)))
         (and (= (length actual) (length (delete-dups (copy-sequence actual))))
              (seq-every-p (lambda (key) (memq key actual)) keys)
              (seq-every-p (lambda (key) (memq key allowed)) actual)))))

(defun agent-shell-studio-state--layout-valid-p (spec)
  "Return non-nil when SPEC obeys the agent-shell-studio-state layout grammar."
  (cond
   ((memq spec agent-shell-studio-state--roles) t)
   ((and (proper-list-p spec)
         (memq (car spec) '(left-right top-bottom)))
    (let* ((rest (cdr spec))
           (ratio (and (numberp (car rest)) (car rest)))
           (children (if ratio (cdr rest) rest)))
      (and (if ratio
               (and (= (length spec) 4)
                    (integerp ratio)
                    (< 0 ratio 100))
             (= (length spec) 3))
           (agent-shell-studio-state--layout-valid-p (nth 0 children))
           (agent-shell-studio-state--layout-valid-p (nth 1 children)))))
   (t nil)))

(defun agent-shell-studio-state--layout-has-leaf-p (spec leaf)
  "Return non-nil for a layout SPEC with LEAF."
  (cond
   ((keywordp spec) (eq spec leaf))
   ((and (consp spec) (memq (car spec) '(left-right top-bottom)))
    (let* ((rest (cdr spec))
           (children (if (numberp (car rest)) (cdr rest) rest)))
      (or (agent-shell-studio-state--layout-has-leaf-p (nth 0 children) leaf)
          (agent-shell-studio-state--layout-has-leaf-p (nth 1 children) leaf))))
   (t nil)))

(defun agent-shell-studio-state--saved-directory-p (dir)
  "Return non-nil if DIR is a canonical saved directory."
  (and (agent-shell-studio-state--text-p dir)
       (not (string-empty-p dir)) (not (string-match-p "\0" dir))
       (file-name-absolute-p dir)
       (equal dir (agent-shell-studio-state--canonical-directory dir))))

(defun agent-shell-studio-state--unique-list-p (list predicate)
  "Return non-nil if LIST has distinct elements satisfying PREDICATE."
  (and (proper-list-p list) (seq-every-p predicate list)
       (= (length list) (length (delete-dups (copy-sequence list))))))

(defun agent-shell-studio-state--key-p (key)
  "Return non-nil if KEY is usable as a file-local identifier."
  (and (agent-shell-studio-state--text-p key) (not (string-empty-p key))))

(defun agent-shell-studio-state--claim (value owners owner)
  "Register VALUE in OWNERS for OWNER, signalling on duplicate ownership."
  (when-let* ((other (gethash value owners)))
    (error "Duplicate %S in %s (already owned by %s)" value owner other))
  (puthash value owner owners))

(defun agent-shell-studio-state--validate-agent (entry)
  "Signal if the saved agent ENTRY is invalid."
  (unless (agent-shell-studio-state--exact-plist-p
           entry '(:key :config-id :session-id :directory) '(:label))
    (error "Invalid slot agent record: %S" entry))
  (unless (agent-shell-studio-state--key-p (plist-get entry :key))
    (error "Invalid agent key: %S" (plist-get entry :key)))
  (unless (and (symbolp (plist-get entry :config-id)) (plist-get entry :config-id))
    (error "Invalid config ID for agent %s" (plist-get entry :key)))
  (unless (or (null (plist-get entry :session-id))
              (agent-shell-studio-state--text-p (plist-get entry :session-id)))
    (error "Invalid session ID for agent %s" (plist-get entry :key)))
  (unless (agent-shell-studio-state--saved-directory-p (plist-get entry :directory))
    (error "Invalid directory for agent %s" (plist-get entry :key)))
  (when (and (plist-member entry :label)
             (not (agent-shell-studio-state--text-p (plist-get entry :label))))
    (error "Invalid label for agent %s" (plist-get entry :key))))

(defun agent-shell-studio-state--validate-metadata (record seen)
  "Validate workspace metadata in RECORD using SEEN IDs."
  (let ((id (plist-get record :id)))
    (unless (and (agent-shell-studio-state--key-p id)
                 (not (member id agent-shell-studio-state--ephemeral-workspace-ids)))
      (error "Invalid persistent workspace ID: %S" id))
    (agent-shell-studio-state--claim id seen id)
    (unless (agent-shell-studio-state--saved-directory-p (plist-get record :directory))
      (error "Noncanonical directory in workspace %s: %S" id (plist-get record :directory)))
    (unless (agent-shell-studio-state--valid-workspace-layout-p (plist-get record :layout))
      (error "Invalid layout in workspace %s" id))
    (when (plist-member record :title)
      (unless (and (agent-shell-studio-state--text-p (plist-get record :title))
                   (agent-shell-studio-state--valid-workspace-title-p (plist-get record :title)))
        (error "Invalid title in workspace %s" id)))
    (unless (agent-shell-studio-state--unique-list-p
             (plist-get record :git-tab-order) #'agent-shell-studio-state--saved-directory-p)
      (error "Invalid Git tab order in workspace %s" id))
    (unless (agent-shell-studio-state--unique-list-p
             (plist-get record :dired-directories) #'agent-shell-studio-state--saved-directory-p)
      (error "Invalid Dired directories in workspace %s" id))
    (unless (agent-shell-studio-state--unique-list-p
             (plist-get record :hidden) (lambda (r) (memq r agent-shell-studio-state--roles)))
      (error "Invalid hidden roles in workspace %s" id))))

(defun agent-shell-studio-state--terminal-key (dir)
  "Return the adapter's stable key for DIR, abbreviating only local home."
  (let ((path (agent-shell-studio-terminal-canonical-directory dir)))
    (if (file-remote-p path) path (abbreviate-file-name path))))

(defun agent-shell-studio-state--validate-dirs (record magits terminals owners)
  "Validate RECORD's MAGITS and TERMINALS and register terminal OWNERS."
  (let ((id (plist-get record :id))
        (selected (plist-get record :selected-magit-directory)))
    (dolist (dirs (list magits terminals))
      (unless (agent-shell-studio-state--unique-list-p
               dirs #'agent-shell-studio-state--saved-directory-p)
        (error "Invalid or duplicate directory in workspace %s: %S" id dirs)))
    (when (cdr magits)
      (error "More than one saved Magit directory in workspace %s" id))
    (when (and selected (not (and (agent-shell-studio-state--saved-directory-p selected)
                                  (member selected magits))))
      (error "Invalid selected Magit directory in workspace %s: %S" id selected))
    (dolist (dir terminals)
      (agent-shell-studio-state--claim (agent-shell-studio-state--terminal-key dir)
                                      owners id))))

(defun agent-shell-studio-state--validate-presentation (state)
  "Check the layout, sidebar view and Compact role of STATE."
  (unless (agent-shell-studio-state--layout-valid-p (plist-get state :default-layout))
    (error "Invalid default workspace layout: %S" (plist-get state :default-layout)))
  (when (and (plist-member state :sidebar-view)
             (not (memq (plist-get state :sidebar-view) agent-shell-studio--sidebar-views)))
    (error "Invalid sidebar view: %S" (plist-get state :sidebar-view)))
  (when-let* ((role (plist-get state :compact-role))
              ((not (memq role agent-shell-studio-state--roles))))
    (error "Invalid Compact role: %S" role)))

(defun agent-shell-studio-state-validate (state)
  "Return validated native slot STATE, or signal before changing live state."
  (unless (and (agent-shell-studio-state--exact-plist-p
                state '(:schema :version :default-layout :agents :workspaces) '(:compact-role :sidebar-view))
               (eq (plist-get state :schema) agent-shell-studio-state--schema)
               (equal (plist-get state :version) agent-shell-studio-state--version))
    (error "Unsupported Studio slot format"))
  (agent-shell-studio-state--validate-presentation state)
  (let ((agents (make-hash-table :test #'equal)) (used (make-hash-table :test #'equal))
        (ids (make-hash-table :test #'equal)) (owners (make-hash-table :test #'equal)))
    (unless (and (proper-list-p (plist-get state :agents))
                 (proper-list-p (plist-get state :workspaces)))
      (error "Invalid slot table or workspace list"))
    (dolist (agent (plist-get state :agents))
      (agent-shell-studio-state--validate-agent agent)
      (agent-shell-studio-state--claim (plist-get agent :key) agents "agent table"))
    (dolist (record (plist-get state :workspaces))
      (unless (agent-shell-studio-state--exact-plist-p
               record '(:id :directory :layout :agent-keys :selected-agent-key
                        :magit-directories :selected-magit-directory :terminal-directories)
               '(:title :hidden :git-tab-order :dired-directories))
        (error "Invalid workspace record: %S" record))
      (agent-shell-studio-state--validate-metadata record ids)
      (let ((id (plist-get record :id)) (keys (plist-get record :agent-keys))
            (selected (plist-get record :selected-agent-key))
            (magits (plist-get record :magit-directories)))
        (unless (agent-shell-studio-state--unique-list-p keys #'agent-shell-studio-state--key-p)
          (error "Invalid or duplicate agent keys in workspace %s" id))
        (dolist (key keys)
          (unless (gethash key agents) (error "Missing agent %s in workspace %s" key id))
          (puthash key t used))
        (when (and selected (not (and (agent-shell-studio-state--key-p selected)
                                      (member selected keys))))
          (error "Invalid selected agent in workspace %s: %S" id selected))
        (agent-shell-studio-state--validate-dirs record magits (plist-get record :terminal-directories)
                                                owners)
        (unless (or keys magits (plist-get record :git-tab-order)
                    (plist-get record :terminal-directories) (plist-get record :dired-directories))
          (error "No serialisable components in workspace %s" id))))
    (maphash (lambda (key _) (unless (gethash key used) (error "Unreferenced agent: %s" key)))
             agents))
  state)

(defun agent-shell-studio-state--meta (record)
  "Copy the identity and presentation fields of RECORD."
  (cl-loop for key in '(:id :directory :layout :title :hidden :git-tab-order :dired-directories)
           when (plist-member record key) append (list key (plist-get record key))))

(defun agent-shell-studio-state--slot-from-records (records layout &optional compact-role sidebar-view)
  "Pack RECORDS with LAYOUT, optional COMPACT-ROLE and SIDEBAR-VIEW.
The same agent entry object denotes one buffer.  Distinct objects stay
distinct even if their directories and config or session IDs are equal."
  (let ((keys (make-hash-table :test #'eq)) agents workspaces)
    (dolist (record records)
      (unless (agent-shell-studio-state--exact-plist-p
               record '(:id :directory :layout :agent-shells :selected-agent-ordinal
                        :magit-directories :selected-magit-directory :terminal-directories)
               '(:title :hidden :git-tab-order :dired-directories))
        (error "Invalid sidebar record: %S" record))
      (let ((ordinal (plist-get record :selected-agent-ordinal)) refs)
        (dolist (entry (plist-get record :agent-shells))
          (let ((key (gethash entry keys)))
            (unless key
              (setq key (format "a%d" (1+ (hash-table-count keys))))
              (puthash entry key keys)
              (push (cons :key (cons key entry)) agents))
            (push key refs)))
        (setq refs (nreverse refs))
        (when (and ordinal (not (and (natnump ordinal) (< ordinal (length refs)))))
          (error "Invalid selected Agent ordinal in workspace %s" (plist-get record :id)))
        (push (append (agent-shell-studio-state--meta record)
                      (list :agent-keys refs :selected-agent-key (and ordinal (nth ordinal refs))
                            :magit-directories (plist-get record :magit-directories)
                            :selected-magit-directory (plist-get record :selected-magit-directory)
                            :terminal-directories (plist-get record :terminal-directories)))
              workspaces)))
    (append (list :schema agent-shell-studio-state--schema :version agent-shell-studio-state--version
                  :default-layout layout :agents (nreverse agents) :workspaces (nreverse workspaces))
            (when compact-role (list :compact-role compact-role))
            (when (and sidebar-view (not (eq sidebar-view 'workspaces)))
              (list :sidebar-view sidebar-view)))))

(defun agent-shell-studio-state--restore-records (state)
  "Expand validated STATE into the record-shaped lists consumed by the sidebar."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (agent (plist-get state :agents))
      (puthash (plist-get agent :key) (map-delete (copy-sequence agent) :key) table))
    (cl-loop for record in (plist-get state :workspaces)
             for keys = (plist-get record :agent-keys)
             for magits = (plist-get record :magit-directories)
             for terms = (plist-get record :terminal-directories)
             collect (append (agent-shell-studio-state--meta record)
                             (list :agent-shells (mapcar (lambda (key) (gethash key table)) keys)
                                   :selected-agent-ordinal
                                   (seq-position keys (plist-get record :selected-agent-key))
                                   :magit-directories magits
                                   :selected-magit-directory (plist-get record :selected-magit-directory)
                                   :terminal-directories terms)))))

(defun agent-shell-studio-state--serialize-agent-shell (buffer)
  "Return BUFFER's saved Agent Shell entry, or nil if incomplete."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((state (agent-shell-studio-compat--state))
             (sid (agent-shell-studio-compat--saved-session-id state))
             (cfg-id (map-nested-elt state '(:agent-config :identifier)))
             (label (agent-shell-studio-agent--get-label buffer)))
        (when cfg-id
          (append (list :config-id cfg-id :session-id sid)
                  (when label (list :label (substring-no-properties label)))))))))

(defun agent-shell-studio-state--buffer-dir (buffer)
  "Return the saved launch directory for BUFFER."
  (agent-shell-studio-state--canonical-directory (buffer-local-value 'default-directory buffer)))

(defun agent-shell-studio-state--temporary-agent-p (buffer)
  "Return non-nil for a registered or upstream temporary agent BUFFER."
  (if (fboundp 'agent-shell-studio--temporary-shell-p)
      (agent-shell-studio--temporary-shell-p buffer)
    (agent-shell-studio-compat--temporary-p buffer)))

(defun agent-shell-studio-state--default-workspace-descriptors ()
  "Group live agents and Magit buffers by Git family or non-Git directory."
  (let ((table (make-hash-table :test #'equal)))
    (cl-labels ((record (buffer)
                  (let* ((dir (agent-shell-studio-state--buffer-dir buffer))
                         (repo (agent-shell-studio-repository-context dir))
                         (id (or (plist-get repo :id) dir))
                         (workspace (or (gethash id table)
                                        (puthash id (list :id id :directory (or (plist-get repo :main)
                                                                                (plist-get repo :checkout) dir)
                                                          :layout :default :agent-buffers nil
                                                          :magit-buffers nil :terminal-directories nil)
                                                 table))))
                    (cl-pushnew dir (plist-get workspace :terminal-directories) :test #'equal)
                    workspace)))
      (dolist (buffer (agent-shell-buffers))
        (when (buffer-live-p buffer)
          (let ((r (record buffer))) (push buffer (plist-get r :agent-buffers)))))
      (dolist (buffer (buffer-list))
        (when (provided-mode-derived-p (buffer-local-value 'major-mode buffer) 'magit-status-mode)
          (let ((r (record buffer))) (push buffer (plist-get r :magit-buffers))))))
    (cl-loop for id in (sort (hash-table-keys table) #'string<)
             for r = (gethash id table)
             do (setf (plist-get r :agent-buffers) (nreverse (plist-get r :agent-buffers))
                      (plist-get r :magit-buffers) (nreverse (plist-get r :magit-buffers))
                      (plist-get r :terminal-directories)
                      (seq-filter #'agent-shell-studio-terminal-for-directory
                                  (nreverse (plist-get r :terminal-directories))))
             collect r)))

(defun agent-shell-studio-state--validate-workspace-descriptor (descriptor)
  "Signal when capture DESCRIPTOR does not obey its callback contract."
  (unless (agent-shell-studio-state--exact-plist-p
           descriptor
           '(:id :directory :layout :agent-buffers :magit-buffers :terminal-directories)
           '(:selected-agent :selected-magit :title :git-tab-order))
    (error "Invalid workspace capture descriptor: %S"
           descriptor))
  (unless (and (stringp (plist-get descriptor :id))
               (> (length (plist-get descriptor :id)) 0))
    (error "Invalid captured workspace ID"))
  (when (and (plist-member descriptor :title)
             (not (agent-shell-studio-state--valid-workspace-title-p (plist-get descriptor :title))))
    (error "Invalid captured workspace title"))
  (unless (and (stringp (plist-get descriptor :directory))
               (> (length (plist-get descriptor :directory)) 0))
    (error "Invalid captured workspace directory"))
  (unless (agent-shell-studio-state--valid-workspace-layout-p
           (plist-get descriptor :layout))
    (error "Invalid captured workspace layout"))
  (unless (proper-list-p (plist-get descriptor :agent-buffers))
    (error "Invalid captured Agent Shell buffer list"))
  (unless (agent-shell-studio-state--unique-list-p
           (plist-get descriptor :git-tab-order) #'agent-shell-studio-state--saved-directory-p)
    (error "Invalid captured Git tab order"))
  (dolist (buffer (plist-get descriptor :agent-buffers))
    (unless (buffer-live-p buffer)
      (error "Captured Agent Shell buffer is not live")))
  (let ((magits (plist-get descriptor :magit-buffers)))
    (unless (and (proper-list-p magits) (seq-every-p #'buffer-live-p magits)
                 (or (null (plist-get descriptor :selected-magit))
                     (memq (plist-get descriptor :selected-magit) magits)))
      (error "Invalid captured Magit buffer list or selection")))
  (dolist (key '(:selected-agent :selected-magit))
    (when (and (plist-get descriptor key)
               (not (buffer-live-p (plist-get descriptor key))))
      (error "Invalid captured selection")))
  (let ((dirs (plist-get descriptor :terminal-directories)))
    (unless (and (proper-list-p dirs)
                 (seq-every-p (lambda (dir) (and (stringp dir) (not (string-empty-p dir)))) dirs))
      (error "Invalid captured Terminal directories"))))

(defun agent-shell-studio-state--workspace-dired (id dir magits)
  "Return Studio listings for workspace ID rooted at DIR with open MAGITS.
Linked worktrees can keep their listings after their Magit buffers close."
  (let ((roots (cons dir (mapcar #'agent-shell-studio-state--buffer-dir magits))))
    (sort (cl-loop for path being the hash-keys of agent-shell-studio-state--dired-buffers
                   when (and (agent-shell-studio-state--dired-buffer path)
                             (or (member path roots)
                                 (equal id (plist-get (agent-shell-studio-repository-context path) :id))))
                   collect path)
          #'string<)))

(defun agent-shell-studio-state--serialize-workspace (descriptor &optional cache excluded excluded-dirs)
  "Serialise DESCRIPTOR, reusing agent entries in CACHE.
Skip EXCLUDED buffers and panes belonging to EXCLUDED-DIRS."
  (agent-shell-studio-state--validate-workspace-descriptor descriptor)
  (let* ((id (plist-get descriptor :id))
         (dir (agent-shell-studio-state--canonical-directory (plist-get descriptor :directory)))
         (magits (plist-get descriptor :magit-buffers))
         (selected (if (plist-member descriptor :selected-magit)
                       (plist-get descriptor :selected-magit)
                     (car magits)))
         (git-dir (when magits (agent-shell-studio-state--buffer-dir (or selected (car magits)))))
         (omit (lambda (path) (and excluded-dirs
                                   (gethash (agent-shell-studio-state--terminal-key path) excluded-dirs))))
         (term-dirs (mapcar #'agent-shell-studio-state--terminal-key
                            (seq-remove omit (plist-get descriptor :terminal-directories))))
         (dired-dirs (seq-remove omit (agent-shell-studio-state--workspace-dired id dir magits)))
         (hidden (agent-shell-studio-state-hidden-roles id))
         shells ordinal)
    (unless (member id agent-shell-studio-state--ephemeral-workspace-ids)
      (dolist (buffer (plist-get descriptor :agent-buffers))
        (unless (if excluded (gethash buffer excluded)
                  (agent-shell-studio-state--temporary-agent-p buffer))
          (when-let* ((entry (or (and cache (gethash buffer cache))
                                 (when-let* ((agent (agent-shell-studio-state--serialize-agent-shell buffer)))
                                   (let ((value (append agent (list :directory
                                                                    (agent-shell-studio-state--buffer-dir buffer)))))
                                     (if cache (puthash buffer value cache) value))))))
            (when (eq buffer (plist-get descriptor :selected-agent)) (setq ordinal (length shells)))
            (push entry shells))))
      ;; An idle Git family can be rediscovered by path.  A virtual
      ;; workspace that lost its only agent must still yield its terminals.
      (when (or shells magits (plist-get descriptor :git-tab-order)
                (and (file-name-absolute-p id) (or term-dirs dired-dirs)))
        (append (list :id id :directory dir :layout (plist-get descriptor :layout)
                      :agent-shells (nreverse shells) :selected-agent-ordinal
                      (if (plist-member descriptor :selected-agent) ordinal (and shells 0))
                      :magit-directories (and git-dir (list git-dir))
                      :selected-magit-directory (and selected git-dir)
                      :terminal-directories term-dirs)
                (when dired-dirs (list :dired-directories dired-dirs))
                (when-let* ((title (plist-get descriptor :title)))
                  (list :title (substring-no-properties title)))
                (when-let* ((order (plist-get descriptor :git-tab-order)))
                  (list :git-tab-order order))
                (when hidden (list :hidden hidden)))))))

(defun agent-shell-studio-state--terminal-owner (dir records)
  "Find a surviving owner for DIR among RECORDS."
  (let* ((key (agent-shell-studio-state--terminal-key dir))
         (exact (seq-filter (lambda (r)
                              (equal key (agent-shell-studio-state--terminal-key (plist-get r :directory))))
                            records)))
    (or (seq-find (lambda (r) (plist-get r :agent-shells)) exact)
        (seq-find (lambda (r) (plist-get r :magit-directories)) exact)
        (when-let* ((id (plist-get (agent-shell-studio-repository-context key) :id)))
          (seq-find (lambda (r)
                      (let ((candidate (plist-get r :id)))
                        (and (file-name-absolute-p candidate)
                             (equal (agent-shell-studio-state--terminal-key id)
                                    (agent-shell-studio-state--terminal-key candidate)))))
                    records)))))

(defun agent-shell-studio-state--serialize-workspaces (descriptors)
  "Serialise DESCRIPTORS, retaining shared identity and orphaned terminals."
  (let ((cache (make-hash-table :test #'eq)) (excluded (make-hash-table :test #'eq))
        (excluded-dirs (make-hash-table :test #'equal)) records dropped)
    (dolist (d descriptors)
      (dolist (b (plist-get d :agent-buffers))
        (when (agent-shell-studio-state--temporary-agent-p b)
          (puthash b t excluded)
          (when-let* ((scratch (agent-shell-studio-compat--scratch-directory b)))
            (puthash (agent-shell-studio-state--terminal-key scratch) t excluded-dirs))))
      (when (member (plist-get d :id) agent-shell-studio-state--ephemeral-workspace-ids)
        (dolist (b (plist-get d :agent-buffers)) (puthash b t excluded))
        (dolist (dir (cons (plist-get d :directory) (plist-get d :terminal-directories)))
          (puthash (agent-shell-studio-state--terminal-key dir) t excluded-dirs))))
    (dolist (d descriptors)
      (unless (member (plist-get d :id) agent-shell-studio-state--ephemeral-workspace-ids)
        (if-let* ((record (agent-shell-studio-state--serialize-workspace d cache excluded excluded-dirs)))
            (push record records)
          (dolist (dir (plist-get d :terminal-directories))
            (push (cons (agent-shell-studio-state--terminal-key dir)
                        (agent-shell-studio-state--terminal-key (plist-get d :directory)))
                  dropped)))))
    (setq records (nreverse records))
    (dolist (pair (nreverse dropped))
      (let ((dir (car pair)))
        (unless (or (gethash dir excluded-dirs)
                    (seq-some (lambda (r) (member dir (plist-get r :terminal-directories))) records))
          (when-let* ((owner (or (agent-shell-studio-state--terminal-owner dir records)
                                 (agent-shell-studio-state--terminal-owner (cdr pair) records))))
            (setf (plist-get owner :terminal-directories)
                  (append (plist-get owner :terminal-directories) (list dir)))))))
    records))

(defun agent-shell-studio-state-capture ()
  "Return a validated native slot for the workspaces and invoking frame's view."
  (when (and (fboundp 'agent-shell-studio-relocate--active-p) (agent-shell-studio-relocate--active-p))
    (user-error "Cannot capture while agent relocation or recovery is active"))
  (let ((compact-role (frame-parameter nil 'agent-shell-studio-compact-role))
        (sidebar-view agent-shell-studio--sidebar-view))
    (when (eq agent-shell-studio-state-capture-workspaces-function #'agent-shell-studio-capture-workspaces)
      (agent-shell-studio--ensure-enabled))
    (let ((descriptors (if agent-shell-studio-state-capture-workspaces-function
                           (funcall agent-shell-studio-state-capture-workspaces-function)
                         (agent-shell-studio-state--default-workspace-descriptors))))
      (unless (proper-list-p descriptors) (error "Workspace capture did not return a list"))
      (agent-shell-studio-state-validate
       (agent-shell-studio-state--slot-from-records
        (agent-shell-studio-state--serialize-workspaces descriptors)
        (copy-tree agent-shell-studio-state-layout) compact-role sidebar-view)))))

(defun agent-shell-studio-state--slot-file (slot)
  "Return the local file for the exact SLOT key; never silently rewrite it."
  (let ((case-fold-search nil))
    (unless (and (stringp slot) (not (string-blank-p slot))) (user-error "Expected a nonempty slot name"))
    (unless (string-match-p (concat "\\`" agent-shell-studio-state--slot-name-regexp "\\'") slot)
      (user-error "Invalid slot name %S; use %S or another name using only A-Z, a-z, 0-9, ., _ or -"
                  slot (replace-regexp-in-string "[^A-Za-z0-9._-]" "-" slot))))
  (when (file-remote-p agent-shell-studio-state-directory) (user-error "Slot storage must be local"))
  (expand-file-name (concat slot ".eld") agent-shell-studio-state-directory))

(defun agent-shell-studio-state--list-slots ()
  "Return a sorted list of existing slot names (without `.eld' suffix)."
  (when (file-remote-p agent-shell-studio-state-directory) (user-error "Slot storage must be local"))
  (when (file-directory-p agent-shell-studio-state-directory)
    (let ((pattern (concat "\\`" agent-shell-studio-state--slot-name-regexp "\\.eld\\'")))
      (sort (mapcar #'file-name-base
                    (directory-files agent-shell-studio-state-directory nil pattern t))
            #'string-lessp))))

(defun agent-shell-studio-state--latest-slot ()
  "Return the newest slot name, favouring a manual slot on ties."
  (let (latest time)
    (dolist (slot (agent-shell-studio-state--list-slots) latest)
      (when-let* ((attrs (file-attributes (agent-shell-studio-state--slot-file slot)))
                  ((not (eq (file-attribute-type attrs) t)))
                  (modified (file-attribute-modification-time attrs)))
        (when (or (null time) (time-less-p time modified)
                  (and (time-equal-p time modified)
                       (equal latest agent-shell-studio-state--auto-save-slot)))
          (setq latest slot time modified))))))

(defun agent-shell-studio-state--slot-annotation (slot)
  "Return the local save time for SLOT as a completion annotation."
  (when-let* ((attrs (file-attributes (agent-shell-studio-state--slot-file slot))))
    (format-time-string " (%Y-%m-%d %H:%M:%S)" (file-attribute-modification-time attrs))))

(defun agent-shell-studio-state--slot-label (slot)
  "Return SLOT followed by its last save time, if available."
  (concat slot (agent-shell-studio-state--slot-annotation slot)))

(defun agent-shell-studio-state--skip-space ()
  "Skip whitespace and semicolon comments in slot data."
  (skip-chars-forward " \t\r\n\f")
  (while (eq (char-after) ?\;)
    (forward-line 1)
    (skip-chars-forward " \t\r\n\f")))

(defun agent-shell-studio-state--read-value ()
  "Read one slot value, accepting only lists, strings, numbers and symbols.
Use the Lisp reader for strings and atoms only, never compound forms.
Dispatch syntax cannot create circular data, text properties or objects."
  (agent-shell-studio-state--skip-space)
  (cond
   ((eq (char-after) ?\()
    (forward-char)
    (agent-shell-studio-state--skip-space)
    (let (items)
      (while (not (eq (char-after) ?\)))
        (push (agent-shell-studio-state--read-value) items)
        (agent-shell-studio-state--skip-space))
      (forward-char)
      (nreverse items)))
   ((eq (char-after) ?\") (read (current-buffer)))
   ((or (eq (char-after) ?\\) (looking-at "[-[:alnum:]_:+*/@%<>=!$&~^.]")
        (and (char-after) (> (char-after) 127)))
    ;; A symbol may contain printer escapes, including escaped whitespace.
    ;; Never enter the reader at a dispatch character or other form opener.
    (let ((read-circle nil) (read-symbol-shorthands nil))
      (let ((value (read (current-buffer))))
        (unless (or (symbolp value) (integerp value)) (error "Invalid slot atom: %S" value))
        value)))
   (t (error "Invalid slot data at character %d" (point)))))

(defun agent-shell-studio-state--read-data (file)
  "Read exactly one data form from local FILE without executing file contents."
  (unless (and (not (file-remote-p file)) (file-regular-p file))
    (error "Expected a regular local slot file: %s" file))
  (condition-case err
      (with-temp-buffer
        (let ((format-alist nil) (after-insert-file-functions nil)
              (file-name-handler-alist nil) (coding-system-for-read 'utf-8-unix))
          (insert-file-contents file))
        (goto-char (point-min))
        (let ((form (agent-shell-studio-state--read-value)))
          (agent-shell-studio-state--skip-space)
          (unless (eobp) (error "Trailing data at character %d" (point)))
          (unless (consp form) (error "Expected a slot record"))
          form))
    (error (error "Cannot read slot %s: %s" file (error-message-string err)))))

(defun agent-shell-studio-state--read (slot)
  "Read SLOT as data, or return nil if the slot file is absent."
  (let ((file (agent-shell-studio-state--slot-file slot)))
    (when (file-exists-p file) (agent-shell-studio-state--read-data file))))

(defun agent-shell-studio-state--guard-active-file (file)
  "Reject a write to FILE while restoring that slot."
  (when-let* ((job agent-shell-studio-state--restore-job)
              (active (or (plist-get job :file)
                          (agent-shell-studio-state--slot-file (plist-get job :slot))))
              ((or (equal (file-truename active) (file-truename file)) (file-equal-p active file))))
    (user-error "Cannot replace or delete slot %s while restoring it" active)))

(defun agent-shell-studio-state--write (slot state)
  "Validate STATE and atomically write SLOT, confirming manual replacement.
Return the destination path.  A failed write leaves the old file intact."
  (agent-shell-studio-state-validate state)
  (let* ((file (agent-shell-studio-state--slot-file slot))
         (directory (file-name-directory file))
         (replace (or (file-exists-p file) (file-symlink-p file))))
    (agent-shell-studio-state--guard-active-file file)
    (when (and replace (not (equal slot agent-shell-studio-state--auto-save-slot))
               (not (yes-or-no-p (format "Replace existing slot %s? "
                                         (agent-shell-studio-state--slot-label slot)))))
      (user-error "Slot replacement cancelled"))
    (make-directory directory t)
    (let ((stage (make-temp-file (expand-file-name ".slot-" directory))))
      (unwind-protect
          (progn
            (with-temp-buffer
              (let ((print-length nil) (print-level nil) (print-circle nil)
                    (print-escape-newlines t) (coding-system-for-write 'utf-8-unix)
                    (write-region-annotate-functions nil) (write-region-post-annotation-function nil))
                (prin1 state (current-buffer))
                (insert "\n")
                (write-region (point-min) (point-max) stage nil 'silent)))
            (agent-shell-studio-state--guard-active-file file)
            (rename-file stage file replace)
            (setq stage nil)
            file)
        (when stage (delete-file stage))))))

(defcustom agent-shell-studio-state-agent-shell-config-makers nil
  "Local overrides mapping saved identifiers to zero-argument config makers.
Otherwise restore searches the locally configured Agent Shell registry."
  :type '(alist :key-type symbol :value-type function) :group 'agent-shell-studio)

(defcustom agent-shell-studio-state-config-resolver-function nil
  "Optional local function resolving a saved config identifier to an alist.
Return nil to search the registered overrides and Agent Shell configs."
  :type '(choice (const nil) function) :group 'agent-shell-studio)

(defcustom agent-shell-studio-state-restore-applies-layout t
  "Whether to select a restored workspace and apply its layout on completion."
  :type 'boolean :group 'agent-shell-studio)

(defcustom agent-shell-studio-state-restore-step-delay 0.1
  "Seconds between restore steps and checks for Agent Shell readiness."
  :type 'number :group 'agent-shell-studio)

(defcustom agent-shell-studio-state-restore-session-timeout 60
  "Seconds to wait for an Agent Shell before skipping its initialisation."
  :type 'number :group 'agent-shell-studio)

(defvar agent-shell-studio-state--defer-directory-checks nil
  "When non-nil, check directories one at a time during restore, not planning.")
(defvar agent-shell-studio-state--claimed-agents nil
  "Buffers already assigned to different agent records during this restore.")
(defvar agent-shell-agent-configs)

(declare-function agent-shell-initialized-p "agent-shell" (&rest args))
(declare-function agent-shell-subscribe-to "agent-shell" (&rest args))
(declare-function agent-shell-unsubscribe "agent-shell" (&rest args))
(declare-function magit-status-setup-buffer "magit-status" (&optional directory))
(declare-function magit-toplevel "magit-git" (&optional directory))
(defvar magit-display-buffer-function)
(defvar magit-display-buffer-noselect)
(defvar magit-pre-display-buffer-hook)
(defvar magit-post-display-buffer-hook)
(declare-function agent-shell-studio-refresh "agent-shell-studio" ())

(defvar-local agent-shell-studio-state--ready-agent-state nil
  "Pair of state and ACP process whose initialisation event was observed.")

(defun agent-shell-studio-state--live-client (state)
  "Return the live ACP process in STATE, not its comint display process."
  (let ((process (map-nested-elt state '(:client :process))))
    (and (processp process) (process-live-p process) process)))

(defun agent-shell-studio-state--stop-process (buffer)
  "Return the worker marked by an explicit Stop in BUFFER, if any."
  (and (local-variable-p 'agent-shell-studio-agent--stop-process buffer)
       (buffer-local-value 'agent-shell-studio-agent--stop-process buffer)))

(defun agent-shell-studio-state--usable-display-p (buffer)
  "Whether BUFFER has a live shell display and has not been stopped."
  (and (buffer-live-p buffer)
       (not (agent-shell-studio-state--stop-process buffer))
       (process-live-p (get-buffer-process buffer))))

(defun agent-shell-studio-state--disconnected-p (buffer)
  "Return non-nil if BUFFER was stopped or lost its client or display."
  (let ((state (agent-shell-studio-compat--state buffer)))
    (or (agent-shell-studio-state--stop-process buffer)
        (if (agent-shell-studio-state--live-client state)
            (not (agent-shell-studio-state--usable-display-p buffer))
          (or (map-nested-elt state '(:client :process))
              (map-nested-elt state '(:session :id))
              (map-elt state :initialized) (map-elt state :init-finished))))))

(defun agent-shell-studio-state--reusable-agent-p (buffer state)
  "Whether BUFFER has a usable display and a live session owner in STATE."
  (and (agent-shell-studio-state--usable-display-p buffer)
       (agent-shell-studio-state--live-client state)
       (agent-shell-studio-compat--writer-session-id state)))

(defun agent-shell-studio-state--track-agent-initialization (&rest args)
  "Observe initialisation lifecycle ARGS before Agent Shell subscribers run."
  (pcase (plist-get args :event)
    ('init-finished
     (let ((state (agent-shell-studio-compat--state)))
       (setq agent-shell-studio-state--ready-agent-state
             (cons state (agent-shell-studio-state--live-client state)))))
    ((or 'init-started 'clean-up) (setq agent-shell-studio-state--ready-agent-state nil))))

(defun agent-shell-studio-state--readiness-api-available-p ()
  "Return non-nil if Agent Shell provides the public readiness predicate."
  (fboundp 'agent-shell-initialized-p))

(defun agent-shell-studio-state--agent-shell-ready-p (buffer)
  "Return whether BUFFER completed initialisation for its current state.
Without the public predicate, only an observed init-finished event is
conclusive.  A shell initialised before Studio was enabled may time out."
  (when-let* (((agent-shell-studio-state--usable-display-p buffer))
              (state (agent-shell-studio-compat--state buffer))
              (process (agent-shell-studio-state--live-client state)))
    (if (agent-shell-studio-state--readiness-api-available-p)
        (agent-shell-initialized-p :shell-buffer buffer)
      (with-current-buffer buffer
        (and (eq state (car-safe agent-shell-studio-state--ready-agent-state))
             (eq process (cdr-safe agent-shell-studio-state--ready-agent-state)))))))

(defun agent-shell-studio-state--config-for-id (id)
  "Return the locally configured Agent Shell alist for ID, or nil.
Never treat a symbol from the slot as a function to call."
  (or (and agent-shell-studio-state-config-resolver-function
           (funcall agent-shell-studio-state-config-resolver-function id))
      (when-let* ((maker (alist-get id agent-shell-studio-state-agent-shell-config-makers))
                  ((functionp maker)))
        (funcall maker))
      (let ((registry (bound-and-true-p agent-shell-agent-configs)))
        (cl-loop for entry in (if (functionp registry) (funcall registry) registry)
                 for config = (if (not (functionp entry)) entry
                                (condition-case err (funcall entry)
                                  (error
                                   (message "Skipping local config maker: %s" (error-message-string err))
                                   nil)))
                 when (eq id (map-elt config :identifier)) return config))))

(defun agent-shell-studio-state--dir-live-p (path)
  "Return non-nil if PATH (post `expand-file-name') exists."
  (file-directory-p (expand-file-name path)))

(defun agent-shell-studio-state--existing-agent-shell (dir session-id &optional config-id)
  "Find an unclaimed live or pending shell in DIR for SESSION-ID and CONFIG-ID.
A nil session ID never identifies an existing buffer."
  (when session-id
    (let ((target (agent-shell-studio-state--canonical-directory dir)))
      (seq-find
       (lambda (buf)
         (and (buffer-live-p buf)
              (not (and agent-shell-studio-state--claimed-agents
                        (gethash buf agent-shell-studio-state--claimed-agents)))
              (let ((state (agent-shell-studio-compat--state buf)))
                (and (agent-shell-studio-state--reusable-agent-p buf state)
                     (equal target (agent-shell-studio-state--buffer-dir buf))
                     (or (null config-id)
                         (eq config-id (map-nested-elt state '(:agent-config :identifier))))
                     (equal session-id (agent-shell-studio-compat--writer-session-id state))))))
       (and (fboundp 'agent-shell-buffers) (agent-shell-buffers))))))

(defun agent-shell-studio-state--check-resume-writer (session-id provider &optional reusing own-worker)
  "Reject another live owner of SESSION-ID for PROVIDER in any directory.
REUSING is the buffer already being used.  OWN-WORKER, when non-nil,
is its process whose own relocation claim must not count as a rival."
  (when session-id
    (agent-shell-studio-compat--check-session-writer provider session-id own-worker)
    (dolist (buffer (agent-shell-buffers))
      (when-let* (((buffer-live-p buffer))
                  (state (agent-shell-studio-compat--state buffer))
                  ((equal provider (agent-shell-studio-compat--provider-key (map-elt state :agent-config))))
                  ((equal session-id (agent-shell-studio-compat--writer-session-id state))))
        (cond
         ((and (not (eq buffer reusing)) (agent-shell-studio-state--reusable-agent-p buffer state))
          (signal 'agent-shell-studio--session-conflict
                  (list (format "%s session %s is already open in %s"
                                (agent-shell-studio-compat--provider-name provider) session-id
                                (buffer-local-value 'default-directory buffer)))))
         ((or (process-live-p (agent-shell-studio-state--stop-process buffer))
              (and (not (agent-shell-studio-state--usable-display-p buffer))
                   (agent-shell-studio-state--live-client state)))
          (signal 'agent-shell-studio--session-conflict
                  (list (format "Worker for %s session %s is still running; stop it and retry"
                                (agent-shell-studio-compat--provider-name provider) session-id)))))))))

(defun agent-shell-studio-state--existing-magit (dir)
  "Return a live Magit status buffer for DIR or its repository root.
Magit roots status buffers at the repository top level even when the
workspace lives in a subdirectory.  Resolve the nearest repository, so
nested repositories and linked worktrees retain their own status buffers."
  (let ((target (agent-shell-studio-state--canonical-directory dir))
        (buffers (seq-filter
                  (lambda (buffer)
                    (with-current-buffer buffer
                      (derived-mode-p 'magit-status-mode)))
                  (buffer-list))))
    (cl-flet ((at-directory (directory)
                (seq-find
                 (lambda (buffer)
                   (equal directory (agent-shell-studio-state--buffer-dir buffer)))
                 buffers)))
      (or (at-directory target)
          (when-let* ((buffers)
                      ((not (file-remote-p target)))
                      ((fboundp 'magit-toplevel))
                      ((file-directory-p target))
                      (root (magit-toplevel target)))
            (at-directory (agent-shell-studio-state--canonical-directory root)))))))

(defun agent-shell-studio-state--startup-snapshot ()
  "Snapshot buffers, client identities and processes before a resumable start."
  (let ((buffers (make-hash-table :test #'eq)))
    (dolist (buffer (buffer-list))
      (let ((state (agent-shell-studio-compat--state buffer)))
        (puthash buffer (vector state (map-elt state :client) (map-nested-elt state '(:client :process)))
                 buffers)))
    (list buffers (process-list) (copy-sequence timer-list) (copy-sequence timer-idle-list))))

(defun agent-shell-studio-state--startup-clean-p (before)
  "Return non-nil if a failed attempt left no new startup work since BEFORE.
Be conservative about unrelated activity: skipping an ambiguous fallback
is preferable to starting a second client."
  (and (not (seq-difference (process-list) (nth 1 before) #'eq))
       (not (seq-difference timer-list (nth 2 before) #'eq))
       (not (seq-difference timer-idle-list (nth 3 before) #'eq))
       (seq-every-p
        (lambda (buffer)
          (let ((old (gethash buffer (car before)))
                (state (agent-shell-studio-compat--state buffer)))
            (and old (eq state (aref old 0))
                 (eq (map-elt state :client) (aref old 1))
                 (eq (map-nested-elt state '(:client :process)) (aref old 2)))))
        (buffer-list))))

(defun agent-shell-studio-state--check-not-relocating ()
  "Reject a competing startup while relocation or recovery owns it."
  (when (and (fboundp 'agent-shell-studio-relocate--active-p) (agent-shell-studio-relocate--active-p))
    (user-error "Cannot restore while agent relocation or recovery is active")))

(defun agent-shell-studio-state--startup-guard ()
  "Return a guard for startup ownership after a yield."
  (let* ((job agent-shell-studio-state--restore-job)
         (task (plist-get job :current))
         (enabled (bound-and-true-p agent-shell-studio-global-mode)))
    (lambda ()
      (unless (and (eq job agent-shell-studio-state--restore-job)
                   (eq task (plist-get job :current))
                   (or (not enabled) (bound-and-true-p agent-shell-studio-global-mode)))
        (user-error "Restore cancelled before starting the component"))
      (agent-shell-studio-state--check-not-relocating))))

(defun agent-shell-studio-state--restore-agent-shell-for-dir (dir entry)
  "Return the existing or restored Agent Shell at DIR for ENTRY."
  (let* ((guard (agent-shell-studio-state--startup-guard))
         (cfg-id (plist-get entry :config-id))
         (sid    (plist-get entry :session-id))
         (existing (agent-shell-studio-state--existing-agent-shell dir sid cfg-id))
         (cfg (and (not existing) (agent-shell-studio-state--config-for-id cfg-id))))
    (funcall guard)
    (cond
     (existing
      (agent-shell-studio-state--check-resume-writer sid cfg-id existing)
      (funcall guard)
      (message "agent-shell-studio-state: agent-shell already open at %s (session %s)"
               dir sid)
      existing)
     ((null cfg)
      (error "Unknown Agent Shell config-id: %s" cfg-id))
     (t
      (let* ((cwd (expand-file-name dir))
             (default-directory cwd)
             (cwd-function (lambda () cwd))
             (before (and sid (agent-shell-studio-state--startup-snapshot)))
             ;; The strategy avoids prompting, but an explicit ID still resumes.
             (buf (let ((agent-shell-cwd-function cwd-function))
                    (agent-shell-studio-state--check-resume-writer sid cfg-id)
                    (funcall guard)
                    (condition-case err
                        (agent-shell-studio-compat--start :config cfg :session-id sid
                                                         :session-strategy 'new :new-session t :no-focus t)
                      (error
                       (funcall guard)
                       (unless (and sid (agent-shell-studio-state--startup-clean-p before))
                         (signal (car err) (cdr err)))
                       (message "Resume failed for %s (%s), starting fresh: %s"
                                dir cfg-id (error-message-string err))
                       (funcall guard)
                       (agent-shell-studio-compat--start :config cfg :session-strategy 'new
                                                        :new-session t :no-focus t))))))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            ;; Older agents resolve cwd again when their ACP session starts.
            (setq-local agent-shell-cwd-function cwd-function))
          buf))))))

(defun agent-shell-studio-state--restore-magit-for-dir (dir)
  "Return the existing or newly opened Magit status buffer at DIR."
  (let ((guard (agent-shell-studio-state--startup-guard)))
    (require 'magit-status)
    (or (agent-shell-studio-state--existing-magit dir)
        (if-let* ((root (magit-toplevel (expand-file-name dir))))
            ;; Only the final layout may display this background buffer.
            (let ((magit-display-buffer-function #'ignore)
                  (magit-display-buffer-noselect t)
                  (magit-pre-display-buffer-hook nil)
                  (magit-post-display-buffer-hook nil))
              (funcall guard)
              (magit-status-setup-buffer root))
          (error "No Git checkout in %s" dir)))))

(defun agent-shell-studio-state--magit-candidates (workspace)
  "Return the directories to try, in order, for WORKSPACE's Magit buffer.
Try the saved checkout, then the workspace ID and directory in case the
worktree has been removed."
  (when-let* ((saved (car (plist-get workspace :magit-directories))))
    (delete-dups
     (seq-filter #'stringp
                 (list saved (plist-get workspace :id) (plist-get workspace :directory))))))

(defun agent-shell-studio-state--first-worktree (directory)
  "Return the first existing worktree of the local repository at DIRECTORY.
This finds a checkout of a repository that has no main one, such as a
bare repository with linked worktrees."
  (unless (file-remote-p directory)
    (with-temp-buffer
      (let ((default-directory (file-name-as-directory (expand-file-name directory)))
            (process-environment (append '("GIT_DIR" "GIT_WORK_TREE" "GIT_COMMON_DIR")
                                         process-environment)))
        (when (eq 0 (ignore-errors (process-file "git" nil t nil "worktree" "list" "--porcelain")))
          (car (car (agent-shell-studio-worktrees--parse (buffer-string) "\n"))))))))

(defun agent-shell-studio-state--family-checkout (dir family)
  "Return the working tree at DIR when it belongs to Git FAMILY, else nil.
FAMILY is a saved workspace ID.  Git is asked afresh rather than the
session's cache, because a removed worktree's path may now hold another
repository.  A bare repository has no working tree.  A remote DIR is
accepted as it is, without contacting its host."
  (if (file-remote-p dir) dir
    (let* ((agent-shell-studio-repository--cache (make-hash-table :test #'equal))
           (agent-shell-studio-repository--collection-names nil)
           (context (agent-shell-studio-repository-context dir))
           (canonical (lambda (path)
                        (and (stringp path)
                             (agent-shell-studio-repository--canonical-directory path)))))
      (when (and context
                 (member (funcall canonical (plist-get context :id))
                         (list (funcall canonical family)
                               (funcall canonical (plist-get (agent-shell-studio-repository-context family)
                                                             :id)))))
        (plist-get context :checkout)))))

(defun agent-shell-studio-state--restore-magit (saved live family)
  "Return a Magit status buffer for the first of LIVE in Git FAMILY.
LIVE lists the existing fallback directories for the SAVED one; each
must still be a working tree of FAMILY.  When none is, use the first
worktree of the repository at one of them, such as a bare repository.
Report a fallback, and signal when nothing can be opened."
  (let (failure)
    (cl-flet ((try (dir)
                (condition-case err
                    (if-let* ((checkout (agent-shell-studio-state--family-checkout dir family)))
                        (prog1 (agent-shell-studio-state--restore-magit-for-dir checkout)
                          (unless (equal dir saved)
                            (message "agent-shell-studio-state: %s is no longer a checkout of %s; opened Magit for %s"
                                     saved family checkout)))
                      (error "No checkout of %s in %s" family dir))
                  ;; Cancellation and relocation stop the whole step.
                  (user-error (signal (car err) (cdr err)))
                  (error (setq failure err) nil))))
      (or (seq-some #'try live)
          (seq-some (lambda (dir)
                      (when-let* ((worktree (agent-shell-studio-state--first-worktree dir)))
                        (try worktree)))
                    live)
          (if failure (signal (car failure) (cdr failure))
            (error "No Git checkout in %s" saved))))))

(defun agent-shell-studio-state--restore-terminal-for-dir (dir)
  "Return the existing or newly created terminal at DIR."
  (let ((guard (agent-shell-studio-state--startup-guard)))
    (or (agent-shell-studio-terminal-for-directory dir)
        (progn (funcall guard) (agent-shell-studio-ensure-terminal dir guard)))))

(defun agent-shell-studio-state--restore-tasks (workspaces)
  "Build ordered component tasks from sidebar WORKSPACES.
Skip unavailable local directories unless a running restore will check
them itself.  Remote checks always belong to an individual task.
Each shared agent task carries every workspace ID and ordinal."
  (let ((agents (make-hash-table :test #'eq)) (magits (make-hash-table :test #'equal)) tasks)
    (cl-labels
        ((add (workspace role dir &rest more)
           (when (or agent-shell-studio-state--defer-directory-checks (file-remote-p dir)
                     (agent-shell-studio-state--dir-live-p dir))
             (let ((task (append (list :workspace workspace :role role :directory dir) more)))
               (push task tasks)
               task))))
      (dolist (workspace workspaces)
        (when-let* ((candidates (agent-shell-studio-state--magit-candidates workspace))
                    ((not (gethash (car candidates) magits)))
                    ((or agent-shell-studio-state--defer-directory-checks
                         (seq-some (lambda (dir) (or (file-remote-p dir)
                                                     (agent-shell-studio-state--dir-live-p dir)))
                                   candidates))))
          (puthash (car candidates) t magits)
          (push (list :workspace workspace :role :magit :directory (car candidates)
                      :candidates candidates)
                tasks))
        (dolist (dir (plist-get workspace :terminal-directories))
          (add workspace :terminal dir))
        (dolist (dir (plist-get workspace :dired-directories))
          (add workspace :dired dir))
        (cl-loop for entry in (plist-get workspace :agent-shells) for ordinal from 0
                 for dir = (plist-get entry :directory)
                 for membership = (cons (plist-get workspace :id) ordinal)
                 for known = (gethash entry agents)
                 do (if known (push membership (plist-get known :memberships))
                      (when-let* ((task (add workspace :agent-shell dir :entry entry :ordinal ordinal
                                             :memberships (list membership))))
                        (puthash entry task agents))))))
    (maphash (lambda (_ task) (setf (plist-get task :memberships)
                                    (nreverse (plist-get task :memberships)))) agents)
    (nreverse tasks)))

(defun agent-shell-studio-state--read-slot-name (prompt &optional existing-only)
  "Read a slot name using PROMPT, accepting new manual names by default.
With EXISTING-ONLY, require a saved slot and include the auto save."
  (let* ((slots (agent-shell-studio-state--list-slots))
         (choices (if existing-only slots (remove agent-shell-studio-state--auto-save-slot slots)))
         (default (or (car (member agent-shell-studio-state--last-slot choices))
                      (car choices) "default"))
         (completion-extra-properties
          '(:annotation-function agent-shell-studio-state--slot-annotation)))
    (when (and existing-only (not choices))
      (user-error "No saved slots in %s"
                  (abbreviate-file-name agent-shell-studio-state-directory)))
    (completing-read (if existing-only (format "%s: " prompt)
                       (format "%s (default %s): " prompt default))
                     choices nil existing-only nil nil default)))

(defun agent-shell-studio-state--restored-context (job workspace)
  "Return a layout context using only JOB's successful, live components.
Do not probe a failed remote directory again while selecting WORKSPACE."
  (let* ((shells (plist-get workspace :agent-shells))
         (ordinal (plist-get workspace :selected-agent-ordinal))
         (preferred (and ordinal (nth ordinal shells)))
         (opened (plist-get job :opened))
         (live-agent (cl-loop for entry in (cons preferred shells)
                         for buf = (gethash entry (plist-get job :restored))
                         when (buffer-live-p buf) return buf))
         (agent (and ordinal live-agent))
         (git-dir (car (plist-get workspace :magit-directories)))
         (opened-git (gethash (cons :magit git-dir) opened))
         (live-git (and (buffer-live-p opened-git) opened-git))
         (git (and (plist-get workspace :selected-magit-directory) live-git))
         ;; A missing worktree can resolve to a different Magit buffer
         ;; under the original task key.  Follow the actual selection.
         (checkout (if git (agent-shell-studio-state--buffer-dir git) (plist-get workspace :directory)))
         (term-dirs (plist-get workspace :terminal-directories))
         (dired-dirs (plist-get workspace :dired-directories))
         (dired (gethash (cons :dired checkout) opened))
         (term (cl-loop with key = (and term-dirs (agent-shell-studio-state--terminal-key checkout))
                        for dir in term-dirs
                        for buf = (gethash (cons :terminal dir) opened)
                        when (and (buffer-live-p buf)
                                  (equal key (agent-shell-studio-state--terminal-key dir)))
                        return buf)))
    (when (or live-agent live-git
              (seq-some (lambda (dir) (buffer-live-p (gethash (cons :terminal dir) opened))) term-dirs)
              (seq-some (lambda (dir) (buffer-live-p (gethash (cons :dired dir) opened))) dired-dirs))
      (list :workspace-id (plist-get workspace :id) :directory (plist-get workspace :directory)
            :agent-buffer agent :role-buffers (list (cons :agent-shell agent) (cons :magit git)
                                                    (cons :dired (and (buffer-live-p dired) dired))
                                                    (cons :terminal term))))))

(defun agent-shell-studio-state--default-restore-selection (workspaces)
  "Return the first available layout context among restored WORKSPACES."
  (cl-loop for workspace in workspaces
           thereis (agent-shell-studio-state--restored-context agent-shell-studio-state--restore-job workspace)))

(defun agent-shell-studio-state--restore-refresh ()
  "Refresh the workspace sidebar after a restore step."
  (when (and (plist-get agent-shell-studio-state--restore-job :apply-layout)
             (fboundp 'agent-shell-studio-refresh))
    (agent-shell-studio-refresh)))

(defun agent-shell-studio-state--unsubscribe (buffer token)
  "Release subscription TOKEN in its originating BUFFER."
  (when (and token (buffer-live-p buffer))
    (with-current-buffer buffer
      (ignore-errors (agent-shell-unsubscribe :subscription token)))))

(defun agent-shell-studio-state--restore-clear-wait (job)
  "Detach JOB's current wait and release its temporary subscription."
  (let ((buffer (plist-get job :buffer)) (token (plist-get job :subscription)))
    (setf (plist-get job :subscription) nil (plist-get job :buffer) nil)
    (agent-shell-studio-state--unsubscribe buffer token)))

(defun agent-shell-studio-state--restore-stop (job reason)
  "Stop JOB's queue with REASON, leaving every opened buffer alive."
  (when (eq job agent-shell-studio-state--restore-job)
    (when-let* ((timer (plist-get job :timer)))
      (cancel-timer timer))
    (agent-shell-studio-state--restore-clear-wait job)
    (setq agent-shell-studio-state--restore-job nil)
    (message "agent-shell-studio-state: stopped restoring [%s] after %d/%d steps: %s"
             (plist-get job :slot) (plist-get job :completed)
             (plist-get job :total) reason)))

;;;###autoload
(defun agent-shell-studio-state-restore-cancel ()
  "Cancel the active restore and keep all opened buffers alive.
An Agent Shell already starting is allowed to finish."
  (interactive)
  (if agent-shell-studio-state--restore-job
      (agent-shell-studio-state--restore-stop agent-shell-studio-state--restore-job "cancelled")
    (message "agent-shell-studio-state: no restoration in progress")))

(defun agent-shell-studio-state--restore-progress (job &optional elapsed)
  "Report JOB's current component and optional wait time ELAPSED."
  (let* ((task (plist-get job :current))
         (role (plist-get task :role))
         (label (pcase role
                  (:magit "Magit")
                  (:terminal "Terminal")
                  (:dired "Dired")
                  (:agent-shell
                   (or (plist-get (plist-get task :entry) :label)
                       (format "%s" (plist-get (plist-get task :entry)
                                                :config-id)))))))
    (message "agent-shell-studio-state: restoring [%s] %d/%d - %s at %s%s"
             (plist-get job :slot) (1+ (plist-get job :completed))
             (plist-get job :total) label
             (plist-get (plist-get task :workspace) :id)
             (if elapsed (format " (waiting %ds)" elapsed) ""))))

(defun agent-shell-studio-state--restore-complete-step (job)
  "Record JOB's current step as processed and refresh the managers."
  (agent-shell-studio-state--restore-clear-wait job)
  (setf (plist-get job :current) nil
        (plist-get job :error) nil
        (plist-get job :completed) (1+ (plist-get job :completed)))
  (agent-shell-studio-state--restore-refresh))

(defun agent-shell-studio-state--restore-agent-done (job task buffer)
  "Finish JOB's TASK with BUFFER, distinguishing fresh and resumed sessions."
  (let* ((entry (plist-get task :entry))
         (requested (plist-get entry :session-id))
         (actual (map-nested-elt (agent-shell-studio-compat--state buffer) '(:session :id))))
    (if (and requested (not (equal requested actual)))
        (progn
          (push (list :entry entry :session-id actual :buffer buffer) (plist-get job :fresh-starts))
          (message "Agent Shell %s at %s started fresh (%s) instead of resuming %s"
                   (or (plist-get entry :label) (plist-get entry :config-id))
                   (plist-get task :directory) (or actual "no session ID") requested))
      (when-let* ((label (plist-get entry :label)))
        (with-current-buffer buffer
          (setq-local agent-shell-studio-agent--label (unless (string-blank-p label) label))))
      (dolist (member (plist-get task :memberships))
        (when (and (eq job agent-shell-studio-state--restore-job)
                   (eq task (plist-get job :current))
                   agent-shell-studio-state-restore-shell-function)
          (funcall agent-shell-studio-state-restore-shell-function (car member) buffer (cdr member))))
      (when (and (eq job agent-shell-studio-state--restore-job) (eq task (plist-get job :current)))
        (puthash entry buffer (plist-get job :restored))))
    (when (and (eq job agent-shell-studio-state--restore-job) (eq task (plist-get job :current)))
      (agent-shell-studio-state--restore-complete-step job))))

(defun agent-shell-studio-state--restore-skip-step (job reason)
  "Record JOB's current task as failed with REASON and release the next step."
  (let* ((task (plist-get job :current))
         (entry (plist-get task :entry)))
    (push (list :task task :reason reason) (plist-get job :failures))
    (agent-shell-studio-state--restore-complete-step job)
    (message "agent-shell-studio-state: skipped %s%s at %s (workspace %s): %s"
             (pcase (plist-get task :role)
               (:agent-shell (format "Agent Shell %s"
                                     (or (plist-get entry :label)
                                         (plist-get entry :config-id))))
               (:magit "Magit")
               (:terminal "Terminal")
               (:dired "Dired"))
             (if-let* ((sid (plist-get entry :session-id)))
                 (format " (session %s)" sid) "")
             (plist-get task :directory) (plist-get (plist-get task :workspace) :id) reason)))

(defun agent-shell-studio-state--restore-finish (job)
  "Finish JOB and apply the saved initial workspace selection."
  (agent-shell-studio-state--restore-clear-wait job)
  (when (eq job agent-shell-studio-state--restore-job)
    (let* ((frame (or (plist-get job :frame) (selected-frame)))
           (select agent-shell-studio-state-restore-selection-function)
           (sidebar (eq select #'agent-shell-studio-restore-selection))
           (records (plist-get job :workspaces))
           ;; Custom callbacks retain their original one-argument contract.
           (records (if sidebar
                        (mapcar (lambda (ws)
                                  (cons :restored-context
                                        (cons (agent-shell-studio-state--restored-context job ws) ws)))
                                records)
                      records))
           (activate (and (plist-get job :apply-layout)
                          (or (not sidebar) (seq-some (lambda (ws) (plist-get ws :restored-context)) records)))))
      (when (and sidebar (not activate))
        (agent-shell-studio-remember-selections records))
      (agent-shell-studio-state--restore-refresh)
      (when (and activate (eq job agent-shell-studio-state--restore-job))
        (let ((context (if select (funcall select records)
                         (agent-shell-studio-state--default-restore-selection records))))
          (when (and (eq job agent-shell-studio-state--restore-job) (plist-get context :directory))
            ;; Selection callbacks can switch or close the invoking frame.
            (with-selected-frame frame
              (agent-shell-studio-state--apply-context context :view (plist-get job :view))))))))
  (when (eq job agent-shell-studio-state--restore-job) (setq agent-shell-studio-state--restore-job nil))
  (message "agent-shell-studio-state: finished restoring [%s] (%d steps%s%s)"
           (plist-get job :slot) (plist-get job :total)
           (if-let* ((fresh (plist-get job :fresh-starts)))
               (format ", %d started fresh; see *Messages*" (length fresh)) "")
           (if-let* ((failures (plist-get job :failures)))
               (format ", %d skipped; see *Messages*" (length failures)) "")))

(defun agent-shell-studio-state--restore-schedule (job)
  "Schedule JOB's next step, yielding to input and process output."
  (setf (plist-get job :timer)
        (run-at-time agent-shell-studio-state-restore-step-delay nil
                     #'agent-shell-studio-state--restore-step job)))

(defun agent-shell-studio-state--restore-event (job buffer event)
  "Record startup failures from BUFFER's public EVENT in JOB."
  (when (and (eq job agent-shell-studio-state--restore-job)
             (eq buffer (plist-get job :buffer)))
    (pcase (map-elt event :event)
      ('error
       (setf (plist-get job :error)
             (or (map-nested-elt event '(:data :message))
                 "Agent Shell initialisation failed")))
      ((or 'clean-up 'session-selection-cancelled)
       (setf (plist-get job :error) "Agent Shell startup cancelled")))))

(defun agent-shell-studio-state--restore-subscribe (job buffer task)
  "Subscribe JOB to events for BUFFER while TASK remains current."
  (let ((token (agent-shell-subscribe-to
                :shell-buffer buffer
                :on-event (lambda (event)
                            (when (eq task (plist-get job :current))
                              (agent-shell-studio-state--restore-event job buffer event))))))
    (if (and (eq job agent-shell-studio-state--restore-job) (eq task (plist-get job :current)))
        (setf (plist-get job :subscription) token)
      (agent-shell-studio-state--unsubscribe buffer token))))

(defun agent-shell-studio-state--restore-start-task (job task)
  "Restore TASK and wait for its agent in JOB when needed."
  (let ((dir (plist-get task :directory)) (role (plist-get task :role)) live buffer)
    (setf (plist-get job :current) task (plist-get job :started) (float-time)
          (plist-get job :last-progress) (float-time) (plist-get job :error) nil)
    (agent-shell-studio-state--restore-progress job)
    (setq live (seq-filter #'agent-shell-studio-state--dir-live-p
                           (if (eq role :magit) (or (plist-get task :candidates) (list dir))
                             (list dir))))
    (unless live (error "Directory does not exist: %s" dir))
    (unless (and (eq job agent-shell-studio-state--restore-job) (eq task (plist-get job :current)))
      (user-error "Restore cancelled during directory check"))
    (agent-shell-studio-state--check-not-relocating)
    (save-window-excursion
      (pcase role
        (:magit (setq buffer (agent-shell-studio-state--restore-magit
                              dir live (plist-get (plist-get task :workspace) :id))))
        (:terminal (setq buffer (agent-shell-studio-state--restore-terminal-for-dir dir)))
        (:dired (setq buffer (agent-shell-studio-state--open-dired dir)))
        (:agent-shell
         (let ((agent-shell-studio-state--claimed-agents (plist-get job :claimed)))
           (setq buffer (agent-shell-studio-state--restore-agent-shell-for-dir dir (plist-get task :entry))))
         (when (and (eq job agent-shell-studio-state--restore-job) (eq task (plist-get job :current)))
           (unless (buffer-live-p buffer) (error "Agent Shell did not return a live buffer"))
           (when-let* ((failure (agent-shell-studio-compat--failure buffer)))
             (error "%s" failure))
           (when (agent-shell-studio-state--disconnected-p buffer)
             (error "Agent Shell client or display is disconnected"))
           (puthash buffer t (plist-get job :claimed))
           (setf (plist-get job :buffer) buffer)
           (unless (agent-shell-studio-state--agent-shell-ready-p buffer)
             (agent-shell-studio-state--restore-subscribe job buffer task))))))
    (when (and (eq job agent-shell-studio-state--restore-job) (eq task (plist-get job :current)))
      (cond ((not (eq role :agent-shell))
             (when (buffer-live-p buffer) (puthash (cons role dir) buffer (plist-get job :opened)))
             (agent-shell-studio-state--restore-complete-step job))
            ((plist-get job :error)
             (agent-shell-studio-state--restore-skip-step job (plist-get job :error)))
            ((agent-shell-studio-state--agent-shell-ready-p buffer)
             (agent-shell-studio-state--restore-agent-done job task buffer))
            (t (agent-shell-studio-state--restore-refresh))))))

(defun agent-shell-studio-state--restore-step (job)
  "Advance JOB by at most one component, waiting for full initialisation."
  ;; A stale timer must never advance a cancelled or replacement restore.
  (when (eq job agent-shell-studio-state--restore-job)
    (setf (plist-get job :timer) nil)
    (condition-case err
        (cond
         ((not (frame-live-p (plist-get job :frame)))
          (agent-shell-studio-state--restore-stop job "original frame was closed"))
         ;; Constructors and the final layout must not interrupt a prompt.
         ((active-minibuffer-window)
          (agent-shell-studio-state--restore-schedule job))
         (t
          (with-selected-frame (plist-get job :frame)
            (let ((task (or (plist-get job :current) (car (plist-get job :tasks)))))
              (condition-case task-error
                (if (plist-get job :current)
                    (let* ((buffer (plist-get job :buffer))
                           (failure (or (and (buffer-live-p buffer)
                                             (agent-shell-studio-compat--failure buffer))
                                        (plist-get job :error)))
                           (elapsed (- (float-time) (plist-get job :started))))
                      (cond
                       ((not (buffer-live-p buffer))
                        (agent-shell-studio-state--restore-skip-step job "Agent Shell buffer was killed"))
                       (failure (agent-shell-studio-state--restore-skip-step job failure))
                       ((agent-shell-studio-state--disconnected-p buffer)
                        (agent-shell-studio-state--restore-skip-step job "Agent Shell client or display disconnected"))
                       ((agent-shell-studio-state--agent-shell-ready-p buffer)
                        (agent-shell-studio-state--restore-agent-done job task buffer))
                       ((>= elapsed agent-shell-studio-state-restore-session-timeout)
                        (agent-shell-studio-state--restore-skip-step
                         job (format "%s still starting after %ds (startup timeout)"
                                     (buffer-name buffer) elapsed)))
                       ((>= (- (float-time) (plist-get job :last-progress)) 5)
                        (setf (plist-get job :last-progress) (float-time))
                        (agent-shell-studio-state--restore-progress job elapsed))))
                  (when task
                    (pop (plist-get job :tasks))
                    (agent-shell-studio-state--restore-start-task job task)))
                (error
                 (when (and (eq job agent-shell-studio-state--restore-job) (eq task (plist-get job :current)))
                   (agent-shell-studio-state--restore-skip-step job (error-message-string task-error))))))
            (when (eq job agent-shell-studio-state--restore-job)
              (if (or (plist-get job :current) (plist-get job :tasks))
                  (agent-shell-studio-state--restore-schedule job)
                (agent-shell-studio-state--restore-finish job))))))
      ((error quit)
       (agent-shell-studio-state--restore-stop job (error-message-string err))))))

(defun agent-shell-studio-state--restore-prepare (state workspaces)
  "Install presentation from validated STATE and pass WORKSPACES to the sidebar."
  (setq agent-shell-studio-state-layout (plist-get state :default-layout)
        agent-shell-studio-state--layout-preset-index
        (or (cl-position agent-shell-studio-state-layout agent-shell-studio-state-layout-presets
                         :key #'cdr :test #'equal) 0))
  (let ((job agent-shell-studio-state--restore-job))
    (let ((view (or (plist-get state :sidebar-view) 'workspaces)))
      (if (eq view agent-shell-studio--sidebar-view)
          (agent-shell-studio-state--restore-refresh)
        (agent-shell-studio-set-sidebar-view view)))
    (when (eq job agent-shell-studio-state--restore-job)
      (dolist (workspace workspaces)
        (let ((id (plist-get workspace :id)) (hidden (plist-get workspace :hidden)))
          (if hidden (puthash id (copy-sequence hidden) agent-shell-studio-state--hidden-roles)
            (remhash id agent-shell-studio-state--hidden-roles))))
      (when agent-shell-studio-state-restore-workspaces-begin-function
        (funcall agent-shell-studio-state-restore-workspaces-begin-function workspaces)))))

;;;###autoload
(defun agent-shell-studio-state-save (slot)
  "Save live workspace components under SLOT after confirming any replacement."
  (interactive (list (agent-shell-studio-state--read-slot-name "Save state to slot")))
  (when (equal slot agent-shell-studio-state--auto-save-slot)
    (user-error "The auto save slot is reserved.  Choose another name"))
  (agent-shell-studio-state--guard-active-file (agent-shell-studio-state--slot-file slot))
  (let* ((state (agent-shell-studio-state-capture))
         (file (agent-shell-studio-state--write slot state)))
    (setq agent-shell-studio-state--last-slot slot)
    (message "Saved %d workspaces, %d agents to %s" (length (plist-get state :workspaces))
             (length (plist-get state :agents)) file)
    file))

(defun agent-shell-studio-state--restore-begin (job state)
  "Prepare and schedule JOB from validated STATE while it still owns startup."
  (let* ((workspaces (agent-shell-studio-state--restore-records state))
         (tasks (let ((agent-shell-studio-state--defer-directory-checks t))
                  (agent-shell-studio-state--restore-tasks workspaces))))
    (when (eq job agent-shell-studio-state--restore-job)
      (agent-shell-studio-state--check-not-relocating)
      (setf (plist-get job :view) (or (plist-get state :compact-role) 'normal)
            (plist-get job :workspaces) workspaces (plist-get job :tasks) tasks
            (plist-get job :total) (length tasks))
      (agent-shell-studio--ensure-enabled))
    (when (eq job agent-shell-studio-state--restore-job)
      (agent-shell-studio-state--check-not-relocating)
      (setq agent-shell-studio-state--last-slot (plist-get job :slot))
      (agent-shell-studio-state--restore-prepare state workspaces))
    (when (eq job agent-shell-studio-state--restore-job)
      (if tasks
          (progn
            (message "Restoring [%s] sequentially (%d components)" (plist-get job :slot) (length tasks))
            (agent-shell-studio-state--restore-schedule job))
        (agent-shell-studio-state--restore-step job)))))

;;;###autoload
(defun agent-shell-studio-state-restore (slot)
  "Restore SLOT on the selected frame, one component at a time.
Validate before changing preferences or enabling integrations.  Wait for
each agent to initialise, skipping individual failures.  Report details
in *Messages*.  Cancel with `agent-shell-studio-state-restore-cancel';
already opened buffers stay alive."
  (interactive (list (agent-shell-studio-state--read-slot-name "Restore state from slot" t)))
  (when agent-shell-studio-state--restore-job
    (user-error "Already restoring [%s]; cancel it first" (plist-get agent-shell-studio-state--restore-job :slot)))
  (agent-shell-studio-state--check-not-relocating)
  ;; Publish the claim before reading the file: even validation can yield.
  (let ((job (list :slot slot :file nil :total 0 :completed 0 :frame (selected-frame) :view nil
                   :workspaces nil :tasks nil :current nil :buffer nil :subscription nil :timer nil
                   :started nil :last-progress nil :error nil :failures nil :fresh-starts nil
                   :restored (make-hash-table :test #'eq) :claimed (make-hash-table :test #'eq)
                   :opened (make-hash-table :test #'equal)
                   :apply-layout agent-shell-studio-state-restore-applies-layout)))
    (setq agent-shell-studio-state--restore-job job)
    (condition-case err
        (progn
          (setf (plist-get job :file) (agent-shell-studio-state--slot-file slot))
          (let ((raw (agent-shell-studio-state--read slot)))
            (when (eq job agent-shell-studio-state--restore-job)
              (if raw
                  (agent-shell-studio-state--restore-begin job (agent-shell-studio-state-validate raw))
                (setq agent-shell-studio-state--restore-job nil)
                (message "No data in slot %s" slot)))))
      ((error quit)
       (agent-shell-studio-state--restore-stop job (error-message-string err))
       (signal (car err) (cdr err))))))

;;;###autoload
(defun agent-shell-studio-state-delete (slot)
  "Delete the saved SLOT after confirmation."
  (interactive (list (agent-shell-studio-state--read-slot-name "Delete state slot" t)))
  (agent-shell-studio-state--guard-active-file (agent-shell-studio-state--slot-file slot))
  (when (yes-or-no-p (format "Delete Studio slot %s? " (agent-shell-studio-state--slot-label slot)))
    (agent-shell-studio-state--guard-active-file (agent-shell-studio-state--slot-file slot))
    (delete-file (agent-shell-studio-state--slot-file slot))
    (when (equal slot agent-shell-studio-state--last-slot)
      (setq agent-shell-studio-state--last-slot nil))
    (message "agent-shell-studio-state: deleted slot [%s]" slot)))

;;; Periodic recovery slot

(defun agent-shell-studio-state--auto-save ()
  "Update the recovery slot only for a changed, nonempty workspace list."
  (when (and agent-shell-studio-state-auto-save-interval
             (not agent-shell-studio-state--restore-job)
             (not (active-minibuffer-window))
             (not (and (fboundp 'agent-shell-studio-relocate--active-p)
                       (agent-shell-studio-relocate--active-p))))
    (condition-case err
        ;; Compare with the most recent save, including a manual S.  An
        ;; unchanged session must not make recovery look newer than it is.
        (when-let* ((state (agent-shell-studio-state-capture))
                    ((plist-get state :workspaces)))
          (let ((last (agent-shell-studio-state--latest-slot)))
            (unless (and last (equal state (ignore-errors (agent-shell-studio-state--read last))))
              (agent-shell-studio-state--write agent-shell-studio-state--auto-save-slot state))))
      (error (message "Studio auto save failed: %s" (error-message-string err))))))

(defun agent-shell-studio-state--offer-auto-save ()
  "Offer to restore a strictly newer, usable recovery slot."
  (let ((slot agent-shell-studio-state--auto-save-slot))
    (condition-case err
        (when (and (equal slot (agent-shell-studio-state--latest-slot))
                   (plist-get (agent-shell-studio-state-validate
                               (agent-shell-studio-state--read slot)) :workspaces)
                   (y-or-n-p (format "Restore Studio %s? " (agent-shell-studio-state--slot-label slot))))
          (agent-shell-studio-state-restore slot))
      (quit nil)
      (error (message "Studio could not restore auto save: %s" (error-message-string err))))))

(defun agent-shell-studio-state--stop-auto-save ()
  "Cancel the pending startup check or periodic save."
  (when agent-shell-studio-state--auto-save-timer
    (cancel-timer agent-shell-studio-state--auto-save-timer)
    (setq agent-shell-studio-state--auto-save-timer nil)))

(defun agent-shell-studio-state--auto-save-ready ()
  "Check for recovery once the first interactive frame is ready."
  (unless (or (active-minibuffer-window) (and (daemonp) (eq (selected-frame) terminal-frame)))
    (agent-shell-studio-state--stop-auto-save)
    (when-let* ((seconds agent-shell-studio-state-auto-save-interval)
                ((> seconds 0)))
      ;; An explicit save or restore can itself enable Studio.
      (unless (or agent-shell-studio-state--restore-job agent-shell-studio-state--last-slot)
        (agent-shell-studio-state--offer-auto-save))
      (when (bound-and-true-p agent-shell-studio-global-mode)
        (setq agent-shell-studio-state--auto-save-timer
              (run-at-time seconds seconds #'agent-shell-studio-state--auto-save))))))

(defun agent-shell-studio-state--start-auto-save ()
  "Wait for startup and the enabling command to finish before prompting."
  (when (and (not noninteractive) agent-shell-studio-state-auto-save-interval
             (not agent-shell-studio-state--auto-save-timer))
    (setq agent-shell-studio-state--auto-save-timer
          (run-with-idle-timer 0 t #'agent-shell-studio-state--auto-save-ready))))

(provide 'agent-shell-studio-state)
;;; agent-shell-studio-state.el ends here
