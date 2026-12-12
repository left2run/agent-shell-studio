;;; agent-shell-studio-render.el --- Sidebar rows and display primitives -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Format workspace, Agent and Git cards without looking up live sessions.
;; The picker reuses the same icon, badge and width helpers.

;;; Code:

(require 'agent-shell-studio-model)
(require 'agent-shell-studio-state)
(require 'color)

(defvar agent-shell-studio-card-render-context)

(defun agent-shell-studio--status-dot (label color)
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

;;; --- Appearance ------------------------------------------------------

(defface agent-shell-studio-selected-face '((t))
  "Background of the selected tabs in the sidebar.
When this face has no background, Studio uses a shade a little way
from the theme's default background towards its foreground."
  :group 'agent-shell-studio)

(defface agent-shell-studio-project-face '((t))
  "Background of an open workspace's header in the sidebar.
When this face has no background, Studio uses a shade between the
panel's and the selection band's."
  :group 'agent-shell-studio)

(defface agent-shell-studio-panel-face '((t))
  "Background of the panel holding an open workspace's tabs.
When this face has no background, Studio uses a shade just off the
theme's default background."
  :group 'agent-shell-studio)

(defface agent-shell-studio-separator-face '((t))
  "Colour, as the foreground, of the hairlines between sidebar items.
When this face has no foreground, Studio uses a shade a little way
from the theme's default background towards its foreground."
  :group 'agent-shell-studio)

(defface agent-shell-studio-focus-face '((t :inherit link))
  "Colour, as the foreground, of the bar beside the focused sidebar tab."
  :group 'agent-shell-studio)

(defface agent-shell-studio-workspace-face '((t :inherit bold))
  "Workspace names in the sidebar."
  :group 'agent-shell-studio)

(defface agent-shell-studio-title-face '((t :inherit bold))
  "Agent titles in the sidebar."
  :group 'agent-shell-studio)

(defface agent-shell-studio-secondary-face '((t :inherit shadow))
  "Secondary sidebar text: directories, paths, branches and idle times."
  :group 'agent-shell-studio)

(defface agent-shell-studio-section-face '((t :inherit shadow))
  "Section labels, such as AGENTS and GIT, in the sidebar."
  :group 'agent-shell-studio)

(defface agent-shell-studio-review-face
  '((((background dark)) :foreground "#ce9178")
    (t :foreground "#9c4419"))
  "Agents with permission requests waiting for review.
Only the foreground is used.  The defaults keep text readable on the
sidebar's selection band as well as its plain background."
  :group 'agent-shell-studio)

(defconst agent-shell-studio--shades
  '((panel 0.035 0.06) (project 0.07 0.10) (selected 0.11 0.15)
    (separator 0.18 0.25))
  "Default shades as (KIND LIGHT DARK).
LIGHT and DARK are how far to move from the default background towards
the default foreground, for light and dark backgrounds.")

(defun agent-shell-studio--shade (kind)
  "Return the default colour for KIND in `agent-shell-studio--shades', or nil.
Return nil when the theme's colours are unknown or the display has
fewer than 256 colours, where a blend would snap to a harsh colour."
  (let* ((background (face-background 'default nil))
         (foreground (face-foreground 'default nil))
         (from (and (stringp background) (color-name-to-rgb background)))
         (to (and (stringp foreground) (color-name-to-rgb foreground)))
         (amounts (cdr (assq kind agent-shell-studio--shades)))
         (amount (if (eq (frame-parameter nil 'background-mode) 'dark)
                     (cadr amounts) (car amounts))))
    (when (and from to amount (>= (display-color-cells) 256))
      (apply #'color-rgb-to-hex
             (append (seq-mapn (lambda (a b) (+ a (* amount (- b a)))) from to)
                     '(2))))))

(defun agent-shell-studio--band (face kind)
  "Return FACE's background, or the default shade KIND, as a band face.
The value is nil when neither colour is known."
  (when-let* ((color (or (face-background face nil)
                         (agent-shell-studio--shade kind))))
    (list :background color :extend t)))

(defun agent-shell-studio--selected-face ()
  "Return the face attributes for the selection band."
  (or (agent-shell-studio--band 'agent-shell-studio-selected-face 'selected)
      '(:inherit highlight :extend t)))

(defun agent-shell-studio--paint (row face)
  "Put band FACE under ROW's existing faces and return ROW.
Nothing is painted when FACE is nil."
  (when face
    (add-face-text-property 0 (length row) face t row))
  row)

(defun agent-shell-studio--separator-color ()
  "Return the hairline colour, or nil where hairlines are not drawn."
  (or (face-foreground 'agent-shell-studio-separator-face nil)
      (agent-shell-studio--shade 'separator)))

(defun agent-shell-studio--gutter (focused)
  "Return the two-column gutter at the start of each sidebar row.
When FOCUSED, the gutter starts with a thin bar in the colour of
`agent-shell-studio-focus-face'."
  (if-let* ((color (and focused
                        (or (face-foreground 'agent-shell-studio-focus-face nil t)
                            (face-foreground 'default nil t)))))
      (if (display-graphic-p)
          (let* ((char-width (frame-char-width))
                 (bar (max 2 (min 3 (/ char-width 2)))))
            (concat (propertize " " 'face (list :background color)
                                'display `(space :width (,bar)))
                    (propertize " " 'display `(space :width (,(- (* 2 char-width) bar))))))
        (concat (propertize "▎" 'face (list :foreground color)) " "))
    "  "))

(defun agent-shell-studio--decorate-row (row selected overline)
  "Add the selection band to ROW if SELECTED, and a hairline if OVERLINE.
ROW is modified and returned."
  (when selected
    (add-face-text-property 0 (length row) (agent-shell-studio--selected-face) t row))
  (when-let* ((overline)
              (color (agent-shell-studio--separator-color)))
    (add-face-text-property 0 (length row) (list :overline color) t row))
  row)

(defun agent-shell-studio--item-row (width left right &optional left-len right-len
                                           indent selected focused overline)
  "Return a sidebar row exactly WIDTH columns wide.
After the two-column gutter and INDENT more columns, LEFT and RIGHT are
aligned to the edges of the content area, which ends two columns from
the edge.  LEFT-LEN and RIGHT-LEN declare on-screen columns for cells
with images or stretch spaces.  SELECTED paints the selection band,
FOCUSED the focus bar, and OVERLINE a hairline along the top."
  (let* ((indent (max 0 (min (or indent 0) (- width 5))))
         (inner (max 1 (- width 4 indent)))
         (row (concat (agent-shell-studio--gutter focused)
                      (make-string indent ?\s)
                      (agent-shell-studio-card--row-body inner left right left-len right-len)
                      "  ")))
    (agent-shell-studio--decorate-row row selected overline)))

(defvar agent-shell-studio--row-indent 0
  "Extra columns of indentation for the child rows being built.
Nested shells are indented by two columns per level.")

(defun agent-shell-studio--panel-margin (width)
  "Return the blank columns left of the panel in a row WIDTH columns wide."
  (max 0 (min (- agent-shell-studio-subtab-indent 2) (- width 12))))

(defun agent-shell-studio--child-indent ()
  "Return the indentation of child rows, in columns after the gutter.
This counts the margin left of the panel and the nesting inside it."
  (+ (max 0 (- agent-shell-studio-subtab-indent 2)) agent-shell-studio--row-indent))

(defun agent-shell-studio--panel-row (width left right &optional left-len right-len
                                            selected focused overline)
  "Return a row WIDTH columns wide on the panel of an open workspace.
The panel starts after a blank margin, so its tabs sit to the right of
the workspace header; its gutter carries the focus bar.  LEFT, RIGHT,
LEFT-LEN, RIGHT-LEN, SELECTED, FOCUSED and OVERLINE are as for
`agent-shell-studio--item-row'.  Hairlines and bands start at the
panel's edge."
  (let ((margin (agent-shell-studio--panel-margin width)))
    (concat (make-string margin ?\s)
            (agent-shell-studio--paint
             (agent-shell-studio--item-row (- width margin) left right left-len right-len
                                           agent-shell-studio--row-indent
                                           selected focused overline)
             (agent-shell-studio--band 'agent-shell-studio-panel-face 'panel)))))

(defun agent-shell-studio--sub-row (width left-is-same selected left right
                                   &optional left-visual-len right-visual-len
                                   focused overline)
  "Return one child-tab row of WIDTH columns containing LEFT and RIGHT.
SELECTED paints the selection band, FOCUSED the focus bar and OVERLINE
a hairline above the row.  LEFT-VISUAL-LEN and RIGHT-VISUAL-LEN
override plain widths.  Rows look the same on either side, so
LEFT-IS-SAME is ignored."
  (ignore left-is-same)
  (if (memq (plist-get agent-shell-studio-card-render-context :view) '(agents git))
      (agent-shell-studio--item-row width left right left-visual-len right-visual-len
                                    0 selected focused overline)
    (agent-shell-studio--panel-row width left right left-visual-len right-visual-len
                                   selected focused overline)))

(defun agent-shell-studio--tab-label (directory width)
  "Label DIRECTORY within WIDTH, including its workspace in flat views."
  (if (and agent-shell-studio--workspace-context
           (memq (plist-get agent-shell-studio-card-render-context :view) '(agents git)))
      (let* ((project (car (agent-shell-studio--workspace-name agent-shell-studio--workspace-context)))
             (checkout (file-name-nondirectory (directory-file-name directory)))
             (label (cond ((or (equal project checkout)
                               (equal agent-shell-studio--workspace-context directory))
                           project)
                          ((string-prefix-p (concat project "-") checkout) checkout)
                          (t (concat project " / " checkout)))))
        (truncate-string-to-width label (or width (string-width label)) nil nil "…"))
    (agent-shell-studio--checkout-label directory width)))

(defun agent-shell-studio--content-width (width)
  "Return the content columns of a child row WIDTH columns wide."
  (max 1 (- width 4 (agent-shell-studio--panel-margin width) agent-shell-studio--row-indent)))


(defvar agent-shell-studio--render-magits nil
  "Git children of the workspace whose rows are being built.")

(defvar agent-shell-studio--render-worktrees nil
  "Worktrees of the workspace whose rows are being built.")

(defun agent-shell-studio--shown-p (buffer context)
  "Whether BUFFER, or its Agent Shell viewport, is in render CONTEXT's :shown."
  (let ((shown (plist-get context :shown)))
    (and (or (memq buffer shown)
             (and (buffer-live-p buffer)
                  (with-current-buffer buffer (derived-mode-p 'agent-shell-mode))
                  (when-let* ((view (agent-shell-studio-compat--viewport buffer)))
                    (memq view shown))))
         t)))

(defun agent-shell-studio--same-directory-p (a b)
  "Whether directory names A and B name the same directory."
  (and (stringp a) (stringp b)
       (equal (file-name-as-directory (abbreviate-file-name (expand-file-name a)))
              (file-name-as-directory (abbreviate-file-name (expand-file-name b))))))

(defun agent-shell-studio--shell-branch (buffer)
  "Return the branch of BUFFER's checkout, or nil.
A live Git tab of the checkout gives it, or else the workspace's
worktrees do."
  (when (buffer-live-p buffer)
    (let* ((checkout (agent-shell-studio--checkout buffer))
           (same (lambda (directory)
                   (agent-shell-studio--same-directory-p directory checkout)))
           (row (seq-find (lambda (magit)
                            (and (funcall same (agent-shell-studio--git-row-checkout magit))
                                 (buffer-live-p (agent-shell-studio--git-row-buffer magit))))
                          agent-shell-studio--render-magits))
           (worktrees (if (consp agent-shell-studio--render-worktrees)
                          agent-shell-studio--render-worktrees
                        ;; An Agent of a virtual workspace reads its own family's.
                        (when-let* ((context (agent-shell-studio-repository-context checkout))
                                    (known (agent-shell-studio-worktrees-get
                                            (plist-get context :id) checkout))
                                    ((consp known)))
                          known)))
           (branch (if row (agent-shell-studio--git-row-branch row)
                     (nth 1 (seq-find (lambda (worktree) (funcall same (car worktree)))
                                      worktrees)))))
      (when (stringp branch)
        (agent-shell-studio-card--single-line branch)))))

(defun agent-shell-studio--shell-state (shell-fields)
  "Return SHELL-FIELDS' state as a plist.
Keys: :label, the state's name; :color, its colour or nil; :done,
whether an unseen completion masks Ready; :review, the pending
permission count as a string, or nil; :duration, the turn time label
or nil; :idle, whether the shell is Ready with nothing to report."
  (let* ((status (agent-shell-studio--shell-row-status shell-fields))
         (raw (substring-no-properties status))
         (perms (substring-no-properties (agent-shell-studio--shell-row-permissions shell-fields)))
         (review (unless (string= perms "-") perms))
         (done (and (agent-shell-studio--shell-row-done shell-fields) (string= raw "Ready")))
         (color (if review (face-foreground 'agent-shell-studio-review-face nil t)
                  (face-foreground (or (get-text-property 0 'face status) 'default) nil t))))
    (list :label (cond (review (format "Review (%s)" review))
                       (done (agent-shell-studio-agent--status-label status t))
                       (t raw))
          :color color :done done :review review
          :duration (agent-shell-studio-agent--duration-label
                     (agent-shell-studio--shell-row-duration shell-fields))
          :idle (and (string= raw "Ready") (not done) (not review)))))

(defun agent-shell-studio--status-icon (name fallback face)
  "Return nerd icon NAME, or FALLBACK outside GUI frames, in FACE.
nerd-icons takes :face via :inherit, which is unreliable for anonymous
plists, so the glyph is rendered faceless and FACE layered on top."
  (let ((glyph (copy-sequence (agent-shell-studio--activity-icon name fallback nil))))
    (add-face-text-property 0 (length glyph) face nil glyph)
    glyph))

(defun agent-shell-studio--status-mark (state face)
  "Return the marker in FACE before the agent STATE from `--shell-state'.
A pending review has a bell, an unseen completion an outlined
check-circle, a working agent a dashed circle and every other state a
filled dot."
  (cond ((plist-get state :review)
         (agent-shell-studio--status-icon "nf-fa-bell" "!" face))
        ((plist-get state :done)
         (agent-shell-studio--status-icon "nf-md-check_circle_outline" "✓" face))
        ((equal (plist-get state :label) "Working")
         (agent-shell-studio--status-icon "nf-oct-issue_draft" "◌" face))
        (t (propertize "●" 'face face))))

(defun agent-shell-studio--agent-status-cell (shell-fields)
  "Return SHELL-FIELDS' state for an agent tab's first row, as (TEXT . COLUMNS).
A coloured marker precedes the turn time, or the state's name when
there is no time.  An unseen completion shows Done, and a pending
permission request replaces the state with its count."
  (let* ((state (agent-shell-studio--shell-state shell-fields))
         (label (plist-get state :label))
         (color (plist-get state :color))
         (duration (plist-get state :duration))
         (ink (if color (list :foreground color) '(:inherit default)))
         (text (cond ((or (plist-get state :done) (plist-get state :review) (not duration))
                      label)
                     (t (substring-no-properties duration))))
         (cell (agent-shell-studio--right-align
                (concat (agent-shell-studio--status-mark state ink)
                        " "
                        (propertize text 'face (if (plist-get state :idle)
                                                   'agent-shell-studio-secondary-face
                                                 ink))))))
    (cons (propertize (car cell) 'help-echo label) (cdr cell))))

(defun agent-shell-studio--subtab-content-specs (shell-fields &optional width)
  "Content lines for one shell's tab as (LEFT RIGHT LVL RVL).
Three lines: the checkout and the agent's state, the title, then the
branch and the agent's icon.  The row count never changes.  LVL and
RVL declare a side's on-screen columns when display properties make
them differ from the character count; nil sides count their
characters.  WIDTH, when supplied, is the row's width, used to clip the
checkout from its start so its name stays visible.  SHELL-FIELDS is
the record returned by `agent-shell-studio--shell-fields'."
  (let* ((buf (agent-shell-studio--shell-row-buffer shell-fields))
         (display (agent-shell-studio--shell-row-display shell-fields))
         (id (and (car display) (agent-shell-studio-card--single-line (car display))))
         (given (if display (cdr display) (agent-shell-studio--shell-row-label shell-fields)))
         ;; A title given in Studio wins over the one the agent provides.
         (label (if (and (stringp given) (not (string-blank-p given))) given
                  (agent-shell-studio--shell-row-session-title shell-fields)))
         (title (and (stringp label) (not (string-blank-p label))
                     (agent-shell-studio-card--single-line label)))
         (title-text
          (cond
           (id (concat (propertize (concat "#" id) 'face 'font-lock-constant-face
                                   'help-echo (concat "Session ID: " id))
                       (when title
                         (concat " " (propertize title 'face 'agent-shell-studio-title-face)))))
           (title (propertize title 'face 'agent-shell-studio-title-face))
           (t (propertize "Untitled" 'face 'agent-shell-studio-secondary-face))))
         (status (agent-shell-studio--agent-status-cell shell-fields))
         (status-width (or (cdr status) (string-width (car status))))
         (checkout (if (buffer-live-p buf)
                       (agent-shell-studio--tab-label
                        (agent-shell-studio--checkout buf)
                        (and width (max 1 (- (agent-shell-studio--content-width width)
                                             status-width 1))))
                     ""))
         (branch (agent-shell-studio--shell-branch buf))
         (branch-icon (and branch (agent-shell-studio-git--git-icon
                                   'agent-shell-studio-secondary-face)))
         (branch-text (if branch (propertize branch 'face 'agent-shell-studio-secondary-face) ""))
         (icon-cell (agent-shell-studio-agent--agent-icon buf))
         (icon (if (> (cdr icon-cell) 0) (car icon-cell)
                 (propertize (agent-shell-studio--agent-name buf)
                             'face 'agent-shell-studio-secondary-face))))
    (list
     (list (propertize (agent-shell-studio-card--single-line checkout)
                       'face 'agent-shell-studio-secondary-face)
           (car status) nil (cdr status))
     (list title-text "" (and id (string-width title-text)))
     (list (concat (when branch-icon (concat branch-icon " ")) branch-text)
           icon
           (+ (if branch-icon 3 0) (string-width branch-text))
           (if (> (cdr icon-cell) 0) (cdr icon-cell) (string-width icon))))))

(defun agent-shell-studio--sub-rows-for-shell (shell-fields selected width left-is-same
                                                            &optional focused overline)
  "Return three rows of WIDTH columns for the shell in SHELL-FIELDS.
SELECTED paints the selection band, FOCUSED the focus bar, and OVERLINE
a hairline above the tab.  LEFT-IS-SAME is ignored.  Each row carries
the shell buffer for mouse selection."
  (let ((buf (agent-shell-studio--shell-row-buffer shell-fields))
        (agent-shell-studio--row-indent
         (min (* 2 (agent-shell-studio--shell-row-depth shell-fields))
              (max 0 (- width (agent-shell-studio--panel-margin width) 12))))
        (first t))
    (mapcar
     (lambda (line)
       (prog1 (list :left (propertize (agent-shell-studio--sub-row
                                       width left-is-same selected
                                       (nth 0 line) (nth 1 line) (nth 2 line) (nth 3 line)
                                       focused (and overline first))
                                      'agent-shell-studio-shell buf)
                    :right "" :full-bleed t)
         (setq first nil)))
     (agent-shell-studio--subtab-content-specs shell-fields width))))

(defvar agent-shell-studio--overline-next-card nil
  "Whether the next workspace starts with a hairline.
Set by `agent-shell-studio--divider-fn' while the cards render.")

(defun agent-shell-studio--divider-fn (kind upper-active lower-active manager-side width)
  "Separate workspaces with hairlines instead of divider rows.
KIND is `top', `between' or `bottom'.  Above the first workspace,
insert a blank row WIDTH columns wide; between workspaces, draw a
hairline on the next one's first row.  UPPER-ACTIVE, LOWER-ACTIVE and
MANAGER-SIDE are ignored."
  (ignore upper-active lower-active manager-side)
  (when (eq kind 'top)
    (insert (make-string width ?\s) "\n"))
  (setq agent-shell-studio--overline-next-card (eq kind 'between)))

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

(defun agent-shell-studio--git-header-rows (dir fields inner-width _expanded)
  "Return the two rows of the Git tab for DIR from FIELDS.
The first row shows the checkout and its status.  The second fits the
branch, upstream distance and any terminal icon within INNER-WIDTH
columns.  The tab of a worktree without a Magit buffer is dimmed."
  (let* ((mbuf (agent-shell-studio--git-row-buffer fields))
         (inactive (agent-shell-studio--git-placeholder-p mbuf))
         (branch (if mbuf (agent-shell-studio--git-row-branch fields)
                   (if (agent-shell-studio--virtual-workspace-p dir)
                       "(virtual workspace)" "(no magit)")))
         (status-text (agent-shell-studio--git-row-status fields))
         (status-face (agent-shell-studio--git-row-face fields))
         (badge (if mbuf
                    (agent-shell-studio--status-dot
                     status-text (face-foreground status-face nil t))
                  ""))
         (badge (truncate-string-to-width badge (max 1 (1- inner-width)) nil nil "…"))
         (badge-width (string-width badge))
         (checkout (agent-shell-studio-card--single-line
                    (agent-shell-studio--tab-label
                     dir (max 1 (- inner-width badge-width 1)))))
         (terminal (when (agent-shell-studio--git-row-terminal-p fields)
                     (agent-shell-studio--right-align
                      (propertize (agent-shell-studio--activity-icon
                                   "nf-oct-terminal" ">_" 'agent-shell-studio-secondary-face)
                                  'help-echo "Terminal open in this worktree"))))
         (ahead-limit (- inner-width 4 (if terminal (1+ (cdr terminal)) 0)))
         (ahead (if (and mbuf (> ahead-limit 0))
                    (truncate-string-to-width (or (agent-shell-studio--git-row-divergence fields) "")
                                              ahead-limit nil nil "…")
                  ""))
         (gap (if (and terminal (not (string-empty-p ahead))) " " ""))
         (right-width (+ (string-width ahead) (length gap) (or (cdr terminal) 0)))
         (icon (and mbuf (agent-shell-studio-git--git-icon 'agent-shell-studio-secondary-face)))
         (icon-width (if icon 3 0))
         (branch-display (truncate-string-to-width
                          (agent-shell-studio-card--single-line branch)
                          (max 1 (- inner-width icon-width right-width 1))
                          nil nil "…")))
    (list
     (list :left (if inactive
                     (propertize checkout 'face 'agent-shell-studio-secondary-face
                                 'help-echo (concat dir "\nMagit is not open; select to open it"))
                   (propertize checkout 'help-echo dir))
           :right badge :right-visual-len badge-width)
     (list :left (concat (when icon (concat icon " "))
                         (propertize branch-display 'face 'agent-shell-studio-secondary-face))
           :left-visual-len (+ icon-width (string-width branch-display))
           :right (concat ahead gap (car terminal)) :right-visual-len right-width))))

(defun agent-shell-studio--sub-rows-for-magit (fields selected width left-is-same
                                                     &optional directory focused overline)
  "Return the two rows of WIDTH columns for the Git tab in FIELDS.
Use DIRECTORY when FIELDS has no checkout path.  SELECTED paints the
selection band, FOCUSED the focus bar and OVERLINE a hairline above the
tab.  LEFT-IS-SAME is ignored."
  (let ((buffer (agent-shell-studio--git-row-buffer fields))
        (rows (agent-shell-studio--git-header-rows
               (or (agent-shell-studio--git-row-checkout fields) directory "") fields
               (agent-shell-studio--content-width width) t))
        (first t))
    (mapcar (lambda (row)
              (prog1 (list :left (propertize
                                  (agent-shell-studio--sub-row
                                   width left-is-same selected
                                   (or (plist-get row :left) "") (or (plist-get row :right) "")
                                   (plist-get row :left-visual-len) (plist-get row :right-visual-len)
                                   focused (and overline first))
                                  'agent-shell-studio-magit buffer)
                           :right "" :full-bleed t)
                (setq first nil)))
            rows)))

(defun agent-shell-studio--workspace-name (dir)
  "Return the name of workspace DIR and, for a directory, its path.
The value is (NAME . PATH); PATH is nil for virtual workspaces."
  (let ((title (gethash dir agent-shell-studio--titles))
        (label (agent-shell-studio-card--single-line (agent-shell-studio--workspace-label dir)))
        (path (unless (agent-shell-studio--virtual-workspace-p dir)
                (abbreviate-file-name (directory-file-name dir)))))
    (cons (cond (title label)
                ((string-search "/" label)
                 (file-name-nondirectory (directory-file-name label)))
                (t label))
          path)))

(defun agent-shell-studio--summary-gap ()
  "Return the narrow space between a summary mark and its count."
  (if (display-graphic-p)
      (propertize " " 'display '(space :width 0.4))
    ""))

(defun agent-shell-studio--agent-summary (shells)
  "Summarise the states of SHELLS for a workspace header, as (TEXT . COLUMNS).
Each state other than idle shows its marker and how many agents are in
it: review first, then working, then unseen completions, then any other
state in the order it first appears.  Idle agents are not news, so
without agents in any other state the text is empty."
  (let (groups)
    (dolist (sf shells)
      (let* ((state (agent-shell-studio--shell-state sf))
             (key (cond ((plist-get state :review) 'review)
                        ((plist-get state :done) 'done)
                        ((plist-get state :idle) nil)
                        (t (plist-get state :label)))))
        (when key
          (if-let* ((group (assoc key groups)))
              (setcar (cdr group) (1+ (cadr group)))
            (push (list key 1 state) groups)))))
    (setq groups (nreverse groups))
    (let* ((rank (lambda (group)
                   (pcase (car group) ('review 0) ("Working" 1) ('done 2) (_ 3))))
           (groups (seq-sort-by rank #'< groups)))
      (if (null groups)
          (cons "" 0)
        (agent-shell-studio--right-align
         (mapconcat
          (pcase-lambda (`(,key ,count ,state))
            (let* ((color (plist-get state :color))
                   (ink (if color (list :foreground color) '(:inherit default)))
                   (name (pcase key ('review "waiting for review") ('done "done")
                                (_ (downcase key)))))
              (propertize
               (concat (agent-shell-studio--status-mark state ink)
                       (agent-shell-studio--summary-gap)
                       (propertize (number-to-string count) 'face ink))
               'help-echo (format "%d %s" count name))))
          groups "  "))))))

(defun agent-shell-studio--git-summary (magits &optional worktrees)
  "Summarise a workspace's Git state for its header, as (TEXT . COLUMNS).
Known WORKTREES, from `agent-shell-studio-worktrees-get', are counted:
a branch icon and their number, then a dot in the clean colour when
every one is clean, otherwise in the colour of the first that is not,
with how many are not clean.  A live Git tab in MAGITS gives the status
of its checkout.  Either way a paused rebase, merge, revert or
cherry-pick counts as not clean.
While WORKTREES is `pending' only the icon shows.  Without worktrees,
for instance on a remote host, the Git tabs are counted instead, and
with neither the text says there is no Git."
  (let* ((live (seq-filter (lambda (mf) (buffer-live-p (agent-shell-studio--git-row-buffer mf)))
                           magits))
         (tab-status (lambda (mf) (cons (or (agent-shell-studio--git-row-status mf) "")
                                        (agent-shell-studio--git-row-face mf))))
         (statuses
          (cond ((consp worktrees)
                 (mapcar (lambda (worktree)
                           (if-let* ((tab (seq-find (lambda (mf)
                                                      (agent-shell-studio--same-directory-p
                                                       (agent-shell-studio--git-row-checkout mf)
                                                       (car worktree)))
                                                    live)))
                               (funcall tab-status tab)
                             (agent-shell-studio--worktree-status-display (nth 2 worktree))))
                         worktrees))
                ((not (eq worktrees 'pending)) (mapcar tab-status live))))
         (count (cond ((consp worktrees) (length worktrees))
                      ((not (eq worktrees 'pending)) (length magits))))
         (noun (if (consp worktrees) "worktree" "Git tab"))
         (icon (agent-shell-studio-git--git-icon 'agent-shell-studio-secondary-face)))
    (cond
     ((eq worktrees 'pending)
      (let ((text (concat (if icon (concat icon " ") "")
                          (propertize "…" 'face 'agent-shell-studio-secondary-face
                                      'help-echo "Reading worktrees"))))
        (cons text (agent-shell-studio--string-cols text))))
     ((zerop count)
      (let ((text (propertize "no git" 'face 'agent-shell-studio-secondary-face)))
        (cons text (string-width text))))
     (t
      (let* ((dirty (seq-remove (lambda (status)
                                  (equal (substring-no-properties (car status)) "Clean"))
                                statuses))
             (face (cdr (or (car dirty) (car statuses))))
             (color (and face (face-foreground face nil t)))
             (ink (if color (list :foreground color) '(:inherit default)))
             (label (format "%d %s%s" count noun (if (= count 1) "" "s")))
             (dot (when statuses
                    (propertize (concat "●" (when dirty
                                              (concat (agent-shell-studio--summary-gap)
                                                      (number-to-string (length dirty)))))
                                'face ink
                                'help-echo (if dirty
                                               (format "%s, %d not clean" label (length dirty))
                                             (format "%s, all clean" label)))))
             (text (concat (if icon (concat icon " ") "")
                           (propertize (number-to-string count)
                                       'face 'agent-shell-studio-secondary-face
                                       'help-echo label)
                           (when dot (concat "  " dot)))))
        (cons text (agent-shell-studio--string-cols text)))))))

(defun agent-shell-studio--header-rows (dir fields inner-width expanded
                                           &optional selected focused overline)
  "Return the header rows of workspace DIR from FIELDS, given INNER-WIDTH.
The first row shows the workspace's name and its agents' states, the
second its Git tabs and, when EXPANDED, its path.  SELECTED paints the
selection band, FOCUSED the focus bar and OVERLINE a hairline.  An
EXPANDED header that is not selected has the project band instead."
  (let* ((width (+ inner-width 4))
         (shells (agent-shell-studio--workspace-row-shells fields))
         (magits (seq-filter #'agent-shell-studio--git-row-buffer
                             (agent-shell-studio--workspace-row-magits fields)))
         (name-and-path (agent-shell-studio--workspace-name dir))
         (agents (agent-shell-studio--agent-summary shells))
         (name (propertize (truncate-string-to-width
                            (car name-and-path) (max 1 (- inner-width (cdr agents) 1)) nil nil "…")
                           'face 'agent-shell-studio-workspace-face 'help-echo dir))
         (git (agent-shell-studio--git-summary
               magits (agent-shell-studio--workspace-row-worktrees fields)))
         (path (and expanded (cdr name-and-path)))
         (room (- inner-width (cdr git) 2))
         (path (when (and path (>= room (min 12 (string-width path))))
                 (propertize (if (> (string-width path) room)
                                 (concat "…" (truncate-string-to-width
                                              path (string-width path)
                                              (- (string-width path) (1- room))))
                               path)
                             'face 'agent-shell-studio-secondary-face)))
         (band (and expanded (not selected)
                    (agent-shell-studio--band 'agent-shell-studio-project-face 'project)))
         (row (lambda (left right left-len right-len first)
                (list :left (agent-shell-studio--paint
                             (agent-shell-studio--item-row width left right left-len right-len
                                                           0 selected focused (and overline first))
                             band)
                      :right "" :full-bleed t))))
    (list (funcall row name (car agents) nil (cdr agents) t)
          (funcall row (car git) (or path "") (cdr git)
                   (if path (string-width path) 0) nil))))

(defun agent-shell-studio--section-row (label count width &optional full-line)
  "Return a nonselectable heading of WIDTH columns for COUNT tabs under LABEL.
It sits on the panel of an open workspace and starts at the panel's
edge, left of the tabs' text, with a hairline above.  FULL-LINE extends
the hairline across the margin left of the panel, for the heading right
below the workspace's header."
  (let* ((margin (agent-shell-studio--panel-margin width))
         (inner (- width margin))
         (pad (if (display-graphic-p) (propertize " " 'display '(space :width 0.5)) ""))
         (text (truncate-string-to-width
                (propertize (format "%s · %d" (upcase label) count)
                            'face 'agent-shell-studio-section-face)
                (max 1 (- inner (string-width pad) 2)) nil nil "…"))
         (body (concat pad text))
         (body (concat body (make-string (max 0 (- inner (string-width body))) ?\s)))
         (prefix (make-string margin ?\s)))
    (when full-line
      (agent-shell-studio--decorate-row prefix nil t))
    (list :left (propertize
                 (concat prefix
                         (agent-shell-studio--paint
                          (agent-shell-studio--decorate-row body nil t)
                          (agent-shell-studio--band 'agent-shell-studio-panel-face 'panel)))
                 'agent-shell-studio-group-label t)
          :right "" :full-bleed t)))

(defun agent-shell-studio--card-rows (dir fields inner-width)
  "Build card rows for workspace DIR from FIELDS using INNER-WIDTH.
Below the header of an open workspace, list its Agent and Git tabs
under section headings."
  (let* ((agent-shell-studio--workspace-context dir)
         (width (+ inner-width 4))
         (context agent-shell-studio-card-render-context)
         (focused (plist-get context :focused))
         (browsing-children (eq (plist-get context :level) 'shells))
         (focus-child (plist-get context :child))
         (overline (prog1 agent-shell-studio--overline-next-card
                     (setq agent-shell-studio--overline-next-card nil)))
         (left-is-same (not (eq (and agent-shell-studio-card--spec (agent-shell-studio-card-spec-side agent-shell-studio-card--spec)) 'right)))
         (shells (agent-shell-studio--workspace-row-shells fields))
         (magits (agent-shell-studio--workspace-row-magits fields))
         (git-children (agent-shell-studio--workspace-row-git-children fields))
         (agent-shell-studio--render-magits magits)
         (agent-shell-studio--render-worktrees (agent-shell-studio--workspace-row-worktrees fields))
         (selected-p (equal dir agent-shell-studio-card--selected-id))
         (agent (and selected-p (agent-shell-studio--preferred-child
                                 dir (mapcar #'agent-shell-studio--shell-row-buffer shells)
                                 agent-shell-studio--last-shell (agent-shell-studio--workspace-row-selected-shell fields))))
         (git (and selected-p (agent-shell-studio--preferred-child
                               dir (mapcar #'agent-shell-studio--git-row-buffer magits) agent-shell-studio--last-magit)))
         ;; The selection band marks the tabs shown in this frame, so
         ;; browsing to a workspace does not look like opening it.
         (banded (lambda (buffer preferred)
                   (if (plist-member context :shown)
                       (agent-shell-studio--shown-p buffer context)
                     (eq buffer preferred))))
         (expanded (and (or shells git-children) (or (not agent-shell-studio-collapse-others) selected-p)))
         (header-selected (and selected-p (not browsing-children))))
    (append
     (agent-shell-studio--header-rows dir fields inner-width expanded
                                      header-selected (and header-selected focused) overline)
     (when expanded
       (append
        (when shells
          (cons (agent-shell-studio--section-row "Agents" (length shells) width t)
                (cl-loop for sf in shells
                         for buf = (agent-shell-studio--shell-row-buffer sf)
                         append (agent-shell-studio--sub-rows-for-shell
                                 sf (funcall banded buf agent) width left-is-same
                                 (and focused selected-p browsing-children (eq buf focus-child))
                                 t))))
        (when git-children
          (cons (agent-shell-studio--section-row "Git" (length git-children) width (not shells))
                (cl-loop for mf in git-children
                         for buf = (agent-shell-studio--git-row-buffer mf)
                         append (agent-shell-studio--sub-rows-for-magit
                                 mf (funcall banded buf git) width left-is-same dir
                                 (and focused selected-p browsing-children (eq buf focus-child))
                                 t)))))))))

(provide 'agent-shell-studio-render)
;;; agent-shell-studio-render.el ends here
