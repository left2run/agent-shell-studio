;;; agent-shell-studio-picker.el --- Workspace jump completion -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The native and Helm readers share candidate data and activation checks.
;; Loading this library does not require Helm or enable Studio tracking.

;;; Code:

(require 'agent-shell-studio-render)
(require 'map)
(require 'seq)

(declare-function agent-shell-studio--select "agent-shell-studio" (dir shell &optional skip-layout restored))
(declare-function agent-shell-studio--goto "agent-shell-studio")
(declare-function agent-shell-studio--visit-terminal "agent-shell-studio" (buffer))

(defface agent-shell-studio-jump-alternate-row-face
  '((((class color) (background dark)) (:background "#252526" :extend t))
    (((class color) (background light)) (:background "#f3f3f3" :extend t))
    (t (:extend t)))
  "Subtle background for alternating Workspace Jump rows."
  :group 'agent-shell-studio)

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
is nil or a (LABEL . FACE) pair.  CHILD is a buffer or Git placeholder,
or nil for a workspace header.  Terminal rows use their directory as
WORKSPACE-ID so the full path remains searchable."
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
  (let ((git-icon (agent-shell-studio-git--git-icon))
        rows)
    (dolist (entry agent-shell-studio-card--entries)
      (let* ((dir (car entry))
             (fields (cdr entry))
             (path (agent-shell-studio-card--single-line (agent-shell-studio--workspace-label dir))))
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
                                                 (agent-shell-studio--shell-row-session-title sf)
                                                 (agent-shell-studio--shell-row-name sf))))
                   :status (if (and (agent-shell-studio--shell-row-done sf) (string= status-raw "Ready"))
                               (cons (concat (agent-shell-studio--activity-icon
                                              "nf-md-checkbox_marked_circle" "✓" nil) " Done")
                                     'success)
                             (cons status-raw (get-text-property 0 'face status)))
                   :detail (if (> (cdr icon-cell) 0) (concat (car icon-cell) " " agent) agent))
                  rows)))
        ;; Every worktree's tab, opened or not, as in the sidebar.
        (dolist (mf (agent-shell-studio--workspace-row-git-children fields))
          (let ((checkout (agent-shell-studio--git-row-checkout mf))
                (status (agent-shell-studio--git-row-status mf)))
            (push (agent-shell-studio--jump-row
                   :path (agent-shell-studio-card--single-line (or checkout dir))
                   :workspace-id dir :child (agent-shell-studio--git-row-buffer mf)
                   :description (concat (when git-icon (concat git-icon " "))
                                        (agent-shell-studio-card--single-line
                                         (or (agent-shell-studio--git-row-branch mf) "")))
                   :status (and status (cons status (agent-shell-studio--git-row-face mf)))
                   :detail (or (and checkout (agent-shell-studio--repo-kind checkout)) ""))
                  rows)))))
    (nreverse rows)))

(defun agent-shell-studio--jump-terminal-rows ()
  "Return one jump row per live terminal of the configured backend."
  (let ((icon (agent-shell-studio--grid-glyph "nf-oct-terminal" ">_" 'font-lock-keyword-face))
        rows)
    (dolist (buffer (buffer-list) (nreverse rows))
      (when (agent-shell-studio-terminal-buffer-p buffer)
        (let* ((origin (agent-shell-studio-terminal-launch-directory buffer))
               (dir (or origin (buffer-local-value 'default-directory buffer)))
               (path (if (file-remote-p dir) dir (abbreviate-file-name dir)))
               (git (agent-shell-studio--terminal-worktree (agent-shell-studio-repository-context origin))))
          (push (agent-shell-studio--jump-row
                 :path (agent-shell-studio-card--single-line path) :workspace-id path :child buffer
                 :description (concat icon " " (agent-shell-studio-card--single-line (buffer-name buffer)))
                 :detail (agent-shell-studio-card--single-line
                          (or (and git (agent-shell-studio--git-row-branch git)) "")))
                rows))))))

(defun agent-shell-studio--jump-widths (rows &optional folder)
  "Column widths (PATH-W DESC-W BADGE-W) over ROWS.
Handed to every `agent-shell-studio--jump-format' call for one table,
so the helm sources lay their sections out on one shared column
grid.  PATH-W and DESC-W are pixel-measured display columns — cells
carrying two-cell icon images pad correctly.  BADGE-W is the widest
status content plus a space of padding either side, with the shared
panel pill width as its minimum.  FOLDER is the optional path icon and space."
  (let ((path 1) (description 0) (badge 1))
    (dolist (row rows)
      (setq path (max path (agent-shell-studio--string-cols (map-elt row :path)))
            description (max description (agent-shell-studio--string-cols (map-elt row :description))))
      (when-let* ((status (map-elt row :status)))
        (setq badge (max badge (agent-shell-studio--string-cols (car status))))))
    (list (+ path (agent-shell-studio--string-cols (or folder ""))) description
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
               (directory (cond ((buffer-live-p child) (buffer-local-value 'default-directory child))
                                ((agent-shell-studio--git-placeholder-p child) (cadr child))))
               (absolute (lambda (path) (and path (string-prefix-p "~/" path) (expand-file-name path))))
               ;; Match a pasted absolute path as well as the abbreviated one.
               (paths (delete-dups (delq nil (list id (funcall absolute id)
                                                   directory (funcall absolute directory)))))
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

(defun agent-shell-studio--jump-label (path desc status detail widths &optional gap)
  "Lay out PATH, DESC, STATUS and DETAIL using WIDTHS and a GAP between columns."
  (pcase-let* ((`(,path-w ,desc-w ,badge-w) widths)
               (gap (or gap 2))
               (has-detail (not (string-empty-p detail)))
               (badge (and status (agent-shell-studio--jump-badge (car status) (cdr status) badge-w))))
    (concat path
            (when (or (not (string-empty-p desc)) badge has-detail)
              (make-string (+ gap (- path-w (agent-shell-studio--string-cols path))) ?\s))
            desc
            (when (and (> desc-w 0) (or badge has-detail))
              (make-string (+ gap (- desc-w (agent-shell-studio--string-cols desc))) ?\s))
            (or badge (and has-detail (make-string badge-w ?\s)))
            (when (and has-detail (> badge-w 0)) (make-string gap ?\s))
            detail)))

(defun agent-shell-studio--jump-format (rows widths &optional folder)
  "Format ROWS into (DISPLAY . TARGET) jump candidates.
WIDTHS is (PATH-W DESC-W BADGE-W), computed by
`agent-shell-studio--jump-widths' over the whole table rather than
over ROWS — the helm sources pass the same WIDTHS, so their sections
align into one column grid.  A table with no descriptions at all
spends no width on that column.  Rows assemble left to right,
stopping at the last non-empty column.  FOLDER is the optional path icon
and space."
  (mapcar #'agent-shell-studio--jump-index-paths
          (agent-shell-studio--unique-jump-candidates
           (seq-map
            (lambda (row)
              (cons (agent-shell-studio--jump-label
                     (concat folder (map-elt row :path)) (map-elt row :description)
                     (map-elt row :status) (map-elt row :detail) widths)
                    (cons (map-elt row :workspace-id) (map-elt row :child))))
            rows))))

(defun agent-shell-studio--jump-candidates ()
  "Return (DISPLAY . TARGET) candidates for `completing-read'.
With `agent-shell-studio-jump-split-by-type', workspace headers precede
all child rows; otherwise each workspace is followed by its children."
  (let ((rows (agent-shell-studio--jump-rows))
        (folder (when-let* ((icon (agent-shell-studio--folder-icon))) (concat icon " "))))
    (when agent-shell-studio-jump-split-by-type
      (let ((groups (seq-group-by (lambda (row) (null (map-elt row :child))) rows)))
        (setq rows (append (map-elt groups t) (map-elt groups nil)))))
    (mapcar (lambda (candidate)
              (cons (agent-shell-studio--jump-search-text (car candidate)) (cdr candidate)))
            (agent-shell-studio--jump-format rows (agent-shell-studio--jump-widths rows folder) folder))))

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
  "Group ROWS for Helm by activity, preserving sidebar order for ties."
  (let ((project-ranks (make-hash-table :test #'equal))
        projects shells git)
    (cl-flet ((prompt-rank (row)
                ;; Only a submitted prompt earns a negative rank.  Restoring
                ;; a tab or first displaying it does not count as activity.
                (min 0 (gethash (map-elt row :child) agent-shell-studio--shell-order 0))))
      (dolist (row rows)
        (let ((child (map-elt row :child)) (project (map-elt row :workspace-id)))
          (cond ((null child) (push row projects))
                ((agent-shell-studio--git-child-p child) (push row git))
                (t (push row shells)
                   (puthash project (min (prompt-rank row) (gethash project project-ranks 0))
                            project-ranks)))))
      (setq shells (nreverse shells))
      (let ((attention (cl-stable-sort
                        (seq-filter #'agent-shell-studio--jump-attention-row-p shells) #'<
                        :key (lambda (row) (gethash (map-elt row :child) agent-shell-studio--attention-order
                                                    most-positive-fixnum)))))
        (setq shells (cl-stable-sort shells #'< :key #'prompt-rank)
              projects (cl-stable-sort (nreverse projects) #'<
                                       :key (lambda (row) (gethash (map-elt row :workspace-id) project-ranks 0)))
              git (cl-stable-sort
                   (nreverse git) #'<
                   :key (lambda (row)
                          (if (member (car (map-elt row :status))
                                      '("Modified" "Merging" "Rebasing" "Reverting" "Cherry-pick"))
                              0 1))))
        (append (when attention (list (cons "Needs Attention" attention)))
                (when-let* ((working (seq-filter #'agent-shell-studio--jump-working-row-p shells)))
                  (list (cons "Working" working)))
                (list (cons "Agent Shells" shells) (cons "Projects" projects))
                (when git (list (cons "Git worktrees" git))))))))

(declare-function helm "helm")
(declare-function helm-make-source "helm-source")
(declare-function helm-mm-match "helm-multi-match" (candidate &optional pattern))
(declare-function helm-window "helm-lib" ())
(declare-function helm-get-current-source "helm-core" ())
(declare-function helm-get-selection "helm-core" (&optional buffer force-display-part source))
(declare-function helm-update "helm-core" (&optional preselect source candidates))
(defvar helm-after-update-hook)
(defvar helm-alive-p)
(defvar helm-buffer)

(defun agent-shell-studio--jump-relative-rows (rows)
  "Remove the shared parent directory from the path column of ROWS."
  (let* ((parents (delete-dups
                   (seq-keep (lambda (row)
                               (let ((path (map-elt row :path)))
                                 (when (file-name-absolute-p path)
                                   (file-name-directory (directory-file-name path)))))
                             rows)))
         (completion-regexp-list nil)
         (completion-ignore-case nil)
         (prefix (and parents (file-name-directory (try-completion "" parents)))))
    (if (member prefix '(nil "/" "~/"))
        rows
      (seq-map (lambda (row)
                 (let ((relative (copy-alist row)))
                   (setf (map-elt relative :path) (string-remove-prefix prefix (map-elt row :path)))
                   relative))
               rows))))

(defun agent-shell-studio--jump-fit-text (text width &optional tail)
  "Fit TEXT in WIDTH display columns, keeping its end when TAIL is non-nil.
Measure the actual substrings so image, wide and fractional glyphs fit too."
  (cond ((<= width 0) "")
        ((<= (agent-shell-studio--string-cols text) width) text)
        (t
         (let ((low 0) (high (length text))
               (ellipsis (agent-shell-studio--string-cols "…")))
           (while (< low high)
             (let* ((count (/ (+ low high 1) 2))
                    (part (if tail (substring text (- count)) (substring text 0 count))))
               (if (<= (+ (agent-shell-studio--string-cols part) ellipsis) width)
                   (setq low count)
                 (setq high (1- count)))))
           (cond ((< width ellipsis) "")
                 (tail (concat "…" (substring text (- (length text) low))))
                 (t (concat (substring text 0 low) "…")))))))

(defun agent-shell-studio--jump-fitted-labels (rows folder width)
  "Fit relative ROWS and their FOLDER icon to WIDTH columns.
Keep the status visible.  Drop the provider or checkout kind when it
would crowd the names.  In a very narrow pane use one name column for
projects, conversations and branches.  Return a table keyed by target."
  (pcase-let* ((`(,path ,desc ,_) (agent-shell-studio--jump-widths rows folder))
               (badge (cl-loop for row in rows for status = (map-elt row :status)
                               maximize (if status (+ 2 (agent-shell-studio--string-cols (car status))) 0)))
               (detail (cl-loop for row in rows maximize (agent-shell-studio--string-cols (map-elt row :detail))))
               ;; Leave room for a useful name even on a very small terminal.
               (badge (if (>= width (+ badge 10)) badge 0))
               (gap (if (<= (+ path desc badge detail 6) width) 2 1))
               (show-detail (and (> detail 0)
                                 (<= (+ (min path 24) (min desc 24) badge detail (* 3 gap)) width)))
               (space (- width (if (> badge 0) (+ gap badge) 0)
                         (if show-detail (+ gap detail) 0)))
               (split (and (> desc 0) (>= space 26)))
               (fields (if split (- space gap) space))
               ;; Give the title at least half the name columns if it needs them.
               (path-w (if split (min path (max (- fields desc) (/ fields 2))) fields))
               (desc-w (if split (min desc (- fields path-w)) 0))
               (folder-w (agent-shell-studio--string-cols (or folder "")))
               (widths (list path-w desc-w badge))
               (counts (make-hash-table :test #'equal))
               (labels (make-hash-table :test #'equal)))
    (dolist (row rows)
      (let* ((name (map-elt row :path))
             (title (map-elt row :description))
             (primary-title (and (not split) (not (string-empty-p title))))
             (icon (and (not primary-title) (> path-w folder-w) folder))
             (path-cell (if primary-title
                            (agent-shell-studio--jump-fit-text title path-w)
                          (concat icon (agent-shell-studio--jump-fit-text
                                        name (- path-w (if icon folder-w 0)) (string-search "/" name)))))
             (desc-cell (agent-shell-studio--jump-fit-text title desc-w))
             (status (and (> badge 0) (map-elt row :status)))
             (kind (if show-detail (map-elt row :detail) ""))
             (label (agent-shell-studio--jump-label path-cell desc-cell status kind widths gap))
             (count (1+ (gethash label counts 0))))
        (puthash label count counts)
        ;; Two distinct targets can acquire the same visible abbreviation.
        (when (> count 1)
          (setq label (agent-shell-studio--jump-label
                       (agent-shell-studio--jump-fit-text (format "[%d] %s" count path-cell) path-w)
                       desc-cell status kind widths gap)))
        (puthash (cons (map-elt row :workspace-id) (map-elt row :child)) label labels)))
    labels))

(defvar-local agent-shell-studio--jump-window-width nil
  "Last body width used to display the active Helm jump table.")

(defun agent-shell-studio--jump-window-resized (window)
  "Refit the active picker in WINDOW, keeping its selected target and source."
  (when (and (bound-and-true-p helm-alive-p) (eq window (helm-window))
             (not (equal (window-body-width window) agent-shell-studio--jump-window-width)))
    (setq agent-shell-studio--jump-window-width (window-body-width window))
    (let ((target (helm-get-selection)) (source (helm-get-current-source)))
      (helm-update (when target
                     (lambda ()
                       (when-let* ((hit (text-property-search-forward 'helm-realvalue target #'equal)))
                         (goto-char (prop-match-beginning hit)))))
                   source))))

(defun agent-shell-studio--jump-helm-formatter (rows folder full-width)
  "Format Helm matches for its results window after matching full ROWS.
Use FOLDER for the path icon.  Keep the original labels whenever
FULL-WIDTH fits.  All sources and filtered results share the same grid."
  (let (relative cached-width labels)
    (lambda (matches _source)
      (when-let* ((buffer (get-buffer helm-buffer)))
        (with-current-buffer buffer
          ;; Helm can collect matches before it creates the results window.
          (add-hook 'window-size-change-functions #'agent-shell-studio--jump-window-resized nil t)
          (when-let* ((window (get-buffer-window buffer 0))
                      (width (max 1 (1- (window-body-width window)))))
            (setq agent-shell-studio--jump-window-width (window-body-width window))
            (unless (equal width cached-width)
              (setq cached-width width
                    labels (when (< width full-width)
                             (unless relative (setq relative (agent-shell-studio--jump-relative-rows rows)))
                             (agent-shell-studio--jump-fitted-labels relative folder width)))))))
      (if labels
          (mapcar (lambda (match)
                    (cons (propertize (gethash (cdr match) labels) 'help-echo
                                      (substring-no-properties (car match)))
                          (cdr match)))
                  matches)
        matches))))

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

(defun agent-shell-studio--jump-activate (panel target &optional terminal)
  "Visit TARGET from PANEL.  TERMINAL selects a live terminal buffer."
  (unless (buffer-live-p panel) (user-error "The workspace sidebar was closed"))
  (with-current-buffer panel
    (agent-shell-studio-card--refresh)
    (let* ((id (car target)) (child (cdr target))
           (entry (assoc id agent-shell-studio-card--entries)))
      (cond (terminal
             (unless (agent-shell-studio-terminal-buffer-p child)
               (user-error "The selected terminal is no longer available"))
             (agent-shell-studio--visit-terminal child))
            ((and entry (or (not child)
                            (and (or (buffer-live-p child)
                                     (agent-shell-studio--git-placeholder-p child))
                                 (memq child (agent-shell-studio--children (cdr entry))))))
             (agent-shell-studio--select id child)
             (agent-shell-studio--goto id :visit t :header (not child)))
            (t (user-error "The selected workspace or tab is no longer available"))))))

(defun agent-shell-studio--jump-helm ()
  "Open the Helm jump picker from the current sidebar buffer.
Group workspace tabs according to `agent-shell-studio-jump-split-by-type'.
Show open terminals in the last source."
  (let* ((tabs (agent-shell-studio--jump-rows))
         (terminals (agent-shell-studio--jump-terminal-rows))
         (rows (or (append tabs terminals) (user-error "No workspace tabs or terminals")))
         (sections (append (when tabs
                             (if agent-shell-studio-jump-split-by-type
                                 (agent-shell-studio--jump-helm-sections tabs)
                               (list (cons "Workspaces" tabs))))
                           (when terminals (list (cons "Terminals" terminals)))))
         (folder (when-let* ((icon (agent-shell-studio--folder-icon))) (concat icon " ")))
         (widths (agent-shell-studio--jump-widths rows folder))
         (candidates (mapcar (lambda (section)
                               (cons (car section) (agent-shell-studio--jump-format (cdr section) widths folder)))
                             sections))
         (full-width (cl-loop for section in candidates maximize
                              (or (cl-loop for (label) in (cdr section)
                                           maximize (agent-shell-studio--string-cols label)) 0)))
         (formatter (agent-shell-studio--jump-helm-formatter rows folder full-width))
         (panel (current-buffer)))
    (helm :sources
          (mapcar
           (lambda (section)
             (helm-make-source (car section) 'helm-source-sync
               :candidates (cdr section)
               :filtered-candidate-transformer formatter
               :match (lambda (label)
                        (when (get-text-property 0 'agent-shell-studio-jump-paths label)
                          (helm-mm-match (agent-shell-studio--jump-search-text label))))
               :action (lambda (target)
                         (agent-shell-studio--jump-activate panel target (equal (car section) "Terminals")))))
           candidates)
          :truncate-lines t
          :after-update-hook (cons #'agent-shell-studio--jump-stripe-rows
                                   helm-after-update-hook)
          :buffer "*helm workspace jump*"
          :prompt "Workspace: ")))

(defun agent-shell-studio--jump-read ()
  "Select and visit a jump candidate from the current sidebar."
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
      (when target (agent-shell-studio--jump-activate panel target)))))

(provide 'agent-shell-studio-picker)
;;; agent-shell-studio-picker.el ends here
