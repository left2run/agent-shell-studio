;;; agent-shell-studio-render.el --- Sidebar rows and display primitives -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Format workspace, Agent and Git cards without looking up live sessions.
;; The picker reuses the same icon, badge and width helpers.

;;; Code:

(require 'agent-shell-studio-model)
(require 'agent-shell-studio-state)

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

(provide 'agent-shell-studio-render)
;;; agent-shell-studio-render.el ends here
