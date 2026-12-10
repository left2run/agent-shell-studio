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
or nil for a workspace header."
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
                             (and (or (buffer-live-p child)
                                      (agent-shell-studio--git-placeholder-p child))
                                  (memq child (agent-shell-studio--children (cdr entry))))))
        (user-error "The selected workspace or tab is no longer available"))
      (agent-shell-studio--select id child)
      (agent-shell-studio--goto id :visit t :header (not child)))))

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
