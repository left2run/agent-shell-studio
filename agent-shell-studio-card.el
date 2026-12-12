;;; agent-shell-studio-card.el --- Render and navigate sidebar cards -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; Copyright (C) 2026 Nicolas P. Rougier (truncation display table)
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Keywords: tools

;;; Commentary:

;; Draw and navigate the workspaces in the Agent Shell Studio sidebar.
;; The truncation display-table technique is adapted from rougier/sidetabs.el.

;;; Code:

(require 'cl-lib)
(require 'seq)

(cl-defstruct agent-shell-studio-card-spec
  "Rendering and navigation settings for one card buffer.

Slots:
  BUFFER-NAME       Buffer name string.
  SIDE              `left' or `right' — which edge of the frame the
                    panel docks on; drives the continuous-border side.
  DEFAULT-WIDTH     Integer (chars) used when no window is showing the
                    buffer.
  ENTRIES-FN        Zero-arg function returning a list of entries.
                    Each entry is `(ID . FIELD-VECTOR)' — ID is opaque
                    (typically the buffer object).
  CARD-ROWS-FN      `(ID FIELDS INNER-WIDTH)' -> list of row plists,
                    each `(:left LSTR :right RSTR &optional
                    :left-visual-len N :right-visual-len N
                    :full-bleed BOOL)'.
  EMPTY-MESSAGE     Shown when ENTRIES-FN returns an empty list.
  HELP-KEYS         Alist `((KEY-STRING . DESCRIPTION) ...)'.
  ON-SELECT-CHANGED Function called with the newly selected ID.
  ON-GOTO           Function called with the ID to focus.
  DIVIDER-FN        Optional replacement for
                    `agent-shell-studio-card--render-card-divider'.  Called with
                    `(KIND UPPER-ACTIVE LOWER-ACTIVE MANAGER-SIDE WIDTH)'
                    and must insert the divider line itself.  Nil uses
                    the default divider rendering."
  buffer-name
  side
  default-width
  entries-fn
  card-rows-fn
  empty-message
  help-keys
  on-select-changed
  on-goto
  divider-fn)

;;; --- Buffer-local state -------------------------------------------

(defvar-local agent-shell-studio-card--spec nil
  "The `agent-shell-studio-card-spec' active in this buffer.")

(defvar-local agent-shell-studio-card--entries nil
  "Cached list of `(ID . FIELD-VECTOR)' from the last refresh.")

(defvar-local agent-shell-studio-card--selected-id nil
  "Id of the currently-selected card.")

(defvar-local agent-shell-studio-card--selection-cleared nil
  "Non-nil when the sidebar should wait for an explicit card selection.")

(defvar-local agent-shell-studio-card--show-help nil
  "When non-nil, render the help bubble at the bottom.")

(defvar-local agent-shell-studio-card--viewport-offset 0
  "Zero-based index of the top visible row in the virtual card list.")

(defvar-local agent-shell-studio-card--cards-cache nil
  "Cached cards-section render: `(CONTENT-KEY . PLIST)'.
PLIST is `(:lines LINES :card-positions ALIST)'.  CONTENT-KEY is
recomputed on each render; cache hit means scrolling can re-slice
without re-rendering all cards.")

(defvar-local agent-shell-studio-card--last-rendered-key nil
  "Top-level render key from the last buffer mutation.
Equal means nothing visual changed and we skip even the slicing.")

(defvar-local agent-shell-studio-card-display-selected-id-function nil
  "Optional zero-argument function returning the card to highlight.
When nil, highlight the committed selection in
`agent-shell-studio-card--selected-id' instead.")

(defvar-local agent-shell-studio-card-display-entries-function nil
  "Optional function returning visible entries in place of the full catalogue.
Like `agent-shell-studio-card-display-selected-id-function', this affects
rendering only.  Selection and activation still use the full catalogue.")

(defvar-local agent-shell-studio-card-render-context-function nil
  "Optional zero-argument function returning extra rendering state.
It runs in the card buffer before rendering, for state such as keyboard
focus that row builders cannot see from the temporary render buffer.
The value is part of the render cache key and is available to row
builders as `agent-shell-studio-card-render-context'.")

(defvar agent-shell-studio-card-render-context nil
  "Rendering state from `agent-shell-studio-card-render-context-function'.
Bound while card rows are built.")

;;; --- Mode ---------------------------------------------------------

(defvar agent-shell-studio-card-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "RET")    #'agent-shell-studio-card-goto)
    (define-key map (kbd "g")      #'agent-shell-studio-card-refresh)
    (define-key map (kbd "q")      #'quit-window)
    (define-key map (kbd "n")      #'agent-shell-studio-card-next-entry)
    (define-key map (kbd "p")      #'agent-shell-studio-card-prev-entry)
    (define-key map (kbd "<down>") #'agent-shell-studio-card-next-entry)
    (define-key map (kbd "<up>")   #'agent-shell-studio-card-prev-entry)
    (define-key map (kbd "?")      #'agent-shell-studio-card-toggle-help)
    (define-key map [mouse-1]      #'agent-shell-studio-card-mouse-goto)
    ;; Custom scrolling — bypasses native Emacs scroll, drives our
    ;; viewport offset and re-renders.  Cover single / double / triple
    ;; wheel-click events so trackpad / momentum scrolling all dispatch
    ;; through us, plus a [remap] of `mwheel-scroll' / `pixel-scroll-
    ;; precision' so any binding that resolves to those gets redirected.
    (define-key map [wheel-up]            #'agent-shell-studio-card-scroll-down)
    (define-key map [wheel-down]          #'agent-shell-studio-card-scroll-up)
    (define-key map [double-wheel-up]     #'agent-shell-studio-card-scroll-down)
    (define-key map [double-wheel-down]   #'agent-shell-studio-card-scroll-up)
    (define-key map [triple-wheel-up]     #'agent-shell-studio-card-scroll-down)
    (define-key map [triple-wheel-down]   #'agent-shell-studio-card-scroll-up)
    (define-key map [mouse-4]             #'agent-shell-studio-card-scroll-down)
    (define-key map [mouse-5]             #'agent-shell-studio-card-scroll-up)
    (define-key map [remap mwheel-scroll]            #'ignore)
    (define-key map [remap pixel-scroll-precision]   #'ignore)
    (define-key map [remap scroll-up-command]        #'agent-shell-studio-card-page-down)
    (define-key map [remap scroll-down-command]      #'agent-shell-studio-card-page-up)
    (define-key map (kbd "<next>")  #'agent-shell-studio-card-page-down)
    (define-key map (kbd "<prior>") #'agent-shell-studio-card-page-up)
    (define-key map (kbd "M-<")     #'agent-shell-studio-card-beginning-of-buffer)
    (define-key map (kbd "M->")     #'agent-shell-studio-card-end-of-buffer)
    map)
  "Base keymap for navigating and scrolling sidebar cards.")

(defvar agent-shell-studio-card-modeline-prefix nil
  "Optional element at the start of the sidebar's `mode-line-format'.
For example, use an image spacer to set the height of the mode line.")

;; `mode-line-format' silently replaces a symbol whose value is a
;; non-string list (like `(:eval ...)') with `?' unless the symbol is
;; marked risky.  Mark it explicitly so consumers can set the value to
;; arbitrary mode-line constructs without surprises.
(put 'agent-shell-studio-card-modeline-prefix 'risky-local-variable t)

(defvar agent-shell-studio-card-extra-help-keys nil
  "Additional sidebar help rows.
Each entry is a `(KEY-STRING . LABEL-STRING)' cell, e.g.
\(\"S\" . \"Save state slot\").")

(defvar agent-shell-studio-card--size-change-buffers nil
  "Card buffers registered for redraw when their windows change size.")

(defun agent-shell-studio-card--on-size-change (frame)
  "Redraw card buffers displayed on FRAME using their cached entries."
  (dolist (buf agent-shell-studio-card--size-change-buffers)
    (when-let* (((buffer-live-p buf))
                (window (get-buffer-window buf frame)))
      (with-selected-window window
        (agent-shell-studio-card--render)))))


(define-derived-mode agent-shell-studio-card-mode special-mode "CardManager"
  "Base major mode for a scrollable list of sidebar cards.
The derived mode sets `agent-shell-studio-card--spec' in the card buffer."
  (setq header-line-format nil)
  (setq truncate-lines t)
  (setq buffer-read-only t)
  (setq-local void-text-area-pointer 'arrow)
  ;; Replace the default `$' truncation glyph with a box-drawing corner
  ;; so overlong rows blend into the card border instead of showing a
  ;; bare dollar sign.  (Borrowed from rougier/sidetabs.el.)
  (let ((dt (make-display-table)))
    (set-display-table-slot dt 'truncation (make-glyph-code ?│))
    (setq buffer-display-table dt))
  (cl-pushnew (current-buffer) agent-shell-studio-card--size-change-buffers)

  ;; Auto-hide the help bubble on any command other than the toggle.
  (add-hook 'post-command-hook
            (lambda ()
              (when (and agent-shell-studio-card--show-help
                         (not (eq this-command 'agent-shell-studio-card-toggle-help)))
                (setq agent-shell-studio-card--show-help nil)))
            nil t)

  ;; Auto-hide help when focus leaves this buffer.
  (let ((manager-buffer (current-buffer)))
    (add-hook 'window-selection-change-functions
              (lambda (_window)
                (when (and (buffer-live-p manager-buffer)
                           (not (eq (window-buffer (selected-window))
                                    manager-buffer)))
                  (with-current-buffer manager-buffer
                    (when agent-shell-studio-card--show-help
                      (setq agent-shell-studio-card--show-help nil)))))
              nil t))

  ;; Forget this buffer when it's killed (so the size-change hook stops
  ;; touching it).
  (add-hook 'kill-buffer-hook
            (lambda ()
              (setq agent-shell-studio-card--size-change-buffers
                    (delq (current-buffer)
                          agent-shell-studio-card--size-change-buffers)))
            nil t))

;;; --- Rendering primitives ----------------------------------------

(defconst agent-shell-studio-card-status-pill-width
  (+ 2 (apply #'max (mapcar #'string-width
                           '("Clean" "Modified" "Rebasing" "Merging"
                             "Cherry-pick" "Starting..." "No Session"
                             "Ready" "Working" "Waiting" "Killed"
                             "Unknown" "✓ Done" "Review (1)"))))
  "Width of the jump table's status pills, including one space each side.
Starting... is the longest fixed label.  Review counts may grow beyond
this minimum so permission information is never clipped.")

(defun agent-shell-studio-card--single-line (label)
  "Return LABEL with line breaks and tabs replaced by spaces for display."
  (replace-regexp-in-string "[\t\r\n]+" " " label t t))

(defun agent-shell-studio-card--fit-cell (text declared limit)
  "Fit TEXT within LIMIT columns, returning (STRING . COLUMNS).
DECLARED overrides its plain width for cells containing images or spacers."
  (let* ((plain (string-width (substring-no-properties text)))
         (width (or declared plain)))
    (cond ((<= width limit) (cons text width))
          ((< limit (string-width "…")) '("" . 0))
          (t
           (let* ((extra (max 0 (- width plain)))
                  (prefix (truncate-string-to-width text (max 0 (- limit extra (string-width "…")))))
                  (clipped (concat prefix "…")))
             (cons clipped (+ (string-width (substring-no-properties clipped))
                              (if (string-empty-p prefix) 0 extra))))))))

(defun agent-shell-studio-card--row-body (width left right left-width right-width)
  "Align LEFT and RIGHT within WIDTH, with at least one intervening space.
LEFT-WIDTH and RIGHT-WIDTH can specify explicit visual widths for images."
  (let* ((r (agent-shell-studio-card--fit-cell right right-width (max 0 (1- width))))
         (l (agent-shell-studio-card--fit-cell left left-width (max 0 (- width (cdr r) 1)))))
    (concat (car l) (make-string (max 1 (- width (cdr l) (cdr r))) ?\s) (car r))))

(defun agent-shell-studio-card--render-card-line (left-edge right-edge inner-width
                                       left-str right-str
                                       &optional left-visual-len
                                                 right-visual-len)
  "Insert LEFT-STR and RIGHT-STR between LEFT-EDGE and RIGHT-EDGE.
Truncate LEFT-STR if needed to fit INNER-WIDTH columns.
LEFT-VISUAL-LEN and RIGHT-VISUAL-LEN override plain display widths."
  (insert left-edge (agent-shell-studio-card--row-body
                     inner-width left-str right-str left-visual-len right-visual-len)
          right-edge "\n"))

(defun agent-shell-studio-card--render-card-divider
    (kind upper-active lower-active manager-side width)
  "Insert a horizontal divider WIDTH columns wide.
KIND: `top', `between', or `bottom'.  UPPER-ACTIVE / LOWER-ACTIVE:
whether the adjacent card is selected.  MANAGER-SIDE: `left' or `right'."
  (let* ((left-is-same (eq manager-side 'left))
         (adjacent-active (or upper-active lower-active))
         (card-face (if adjacent-active 'success
                      `(:foreground "#4a4a4a")))
         (cont-face 'success)
         (same-end
          (pcase kind
            ('top    (if left-is-same "┌" "┐"))
            ('between
             (cond ((and lower-active (not upper-active))
                    (if left-is-same "┌" "┐"))
                   ((and upper-active (not lower-active))
                    (if left-is-same "└" "┘"))
                   (t (if left-is-same "├" "┤"))))
            ('bottom (if left-is-same "└" "┘"))))
         (opposite-end
          (pcase kind
            ('top
             (cond (lower-active nil)
                   (t "╷")))
            ('between
             (cond ((and upper-active (not lower-active))
                    (if left-is-same "┐" "┌"))
                   ((and lower-active (not upper-active))
                    (if left-is-same "┘" "└"))
                   (t "│")))
            ('bottom
             (cond (upper-active (if left-is-same "┐" "┌"))
                   (t "│")))))
         (mid-len (cond
                   ((and same-end opposite-end) (- width 2))
                   (same-end                     (- width 1))
                   (t                            width)))
         (mid (make-string (max 0 mid-len) ?─))
         (card-text (if left-is-same
                        (concat (or same-end "") mid)
                      (concat mid (or same-end ""))))
         (card-piece (propertize card-text 'face card-face))
         (cont-piece (when opposite-end
                       (propertize opposite-end 'face cont-face)))
         (line (if left-is-same
                   (concat card-piece (or cont-piece ""))
                 (concat (or cont-piece "") card-piece))))
    (insert line "\n")))

(defun agent-shell-studio-card--make-tail-row (manager-side width &optional char)
  "Return a blank row of WIDTH columns below the cards.
CHAR, when non-nil, is placed at the edge opposite MANAGER-SIDE."
  (if (not char)
      (make-string (max 0 width) ?\s)
    (let ((gap (make-string (max 0 (- width (string-width char))) ?\s)))
      (if (eq manager-side 'left) (concat gap char) (concat char gap)))))

(defface agent-shell-studio-card-help-face '((t :inherit shadow))
  "Descriptions in the sidebar's inline help."
  :group 'agent-shell-studio)

(defun agent-shell-studio-card--render-help-bubble (width help-keys)
  "Insert key descriptions from HELP-KEYS within WIDTH columns.
HELP-KEYS is an alist of key strings and descriptions.  The help takes
one row per key plus a blank row above and below."
  (insert "\n")
  (if (< width 8)
      (dolist (pair help-keys) (insert (truncate-string-to-width (car pair) width) "\n"))
    (let* ((inner-width (- width 4))
           (key-width (min (max 4 (/ inner-width 3))
                           (apply #'max 1 (mapcar (lambda (pair) (string-width (car pair))) help-keys)))))
      (dolist (pair help-keys)
        (let ((key (truncate-string-to-width (car pair) key-width nil ?\s))
              (desc (truncate-string-to-width (cdr pair) (max 0 (- inner-width key-width 2)) nil nil "…")))
          (insert "  " (propertize key 'face 'bold) "  "
                  (propertize desc 'face 'agent-shell-studio-card-help-face) "\n")))))
  (insert "\n"))

;;; --- Lookup helpers ---------------------------------------------

(defun agent-shell-studio-card--selected-index ()
  "Return the zero-based index of the selected card, or nil."
  (when agent-shell-studio-card--selected-id
    (seq-position agent-shell-studio-card--entries agent-shell-studio-card--selected-id
                  (lambda (e id) (equal (car e) id)))))

(defun agent-shell-studio-card--display-selected-id ()
  "Return the visually selected card, without activating it."
  (if agent-shell-studio-card-display-selected-id-function
      (funcall agent-shell-studio-card-display-selected-id-function)
    agent-shell-studio-card--selected-id))

(defun agent-shell-studio-card--visible-windows ()
  "Return all windows displaying this sidebar on visible frames."
  ;; The buffer is shared even across terminals; 'visible searches only one.
  (seq-filter (lambda (window) (eq t (frame-visible-p (window-frame window))))
              (get-buffer-window-list (current-buffer) 'no-minibuf t)))

(defun agent-shell-studio-card--spacing-pixels (spacing char-height)
  "Return the extra height in pixels for a line of CHAR-HEIGHT at SPACING."
  (cl-flet ((pixels (value) (cond ((floatp value) (round (* value char-height)))
                                  ((integerp value) value)
                                  (t 0))))
    (if (consp spacing)
        (+ (pixels (car spacing)) (pixels (cdr spacing)))
      (pixels spacing))))

(defun agent-shell-studio-card--window-rows (window)
  "Estimate how many card rows fit using WINDOW's default font and line spacing."
  (let ((spacing (buffer-local-value 'line-spacing (window-buffer window)))
        (frame (window-frame window)))
    (if (display-graphic-p frame)
        (max 1 (/ (window-body-height window t)
                  (+ (window-font-height window)
                     (agent-shell-studio-card--spacing-pixels spacing (frame-char-height frame)))))
      (window-body-height window))))

(defun agent-shell-studio-card--current-height ()
  "Return the shortest visible sidebar body height, or the hidden default."
  (let ((heights (mapcar #'agent-shell-studio-card--window-rows
                         (agent-shell-studio-card--visible-windows))))
    (if heights (apply #'min heights) 40)))

(defun agent-shell-studio-card--current-width ()
  "Return the narrowest visible card window's body width, or the hidden default."
  (let ((widths (mapcar #'window-body-width (agent-shell-studio-card--visible-windows)))
        (spec agent-shell-studio-card--spec))
    (if widths
        (apply #'min widths)
      (or (and spec (agent-shell-studio-card-spec-default-width spec)) 45))))

(defun agent-shell-studio-card--ensure-selected (entries)
  "Keep a valid selection in ENTRIES, respecting an explicitly cleared one."
  (when agent-shell-studio-card--selected-id
    (setq agent-shell-studio-card--selection-cleared nil))
  (unless (or agent-shell-studio-card--selection-cleared
              (assoc agent-shell-studio-card--selected-id entries))
    (setq agent-shell-studio-card--selected-id (caar entries))))

;;; --- Card rendering (one card's content rows) -------------------

(defun agent-shell-studio-card--render-card (entry width selected manager-side)
  "Insert the rows for ENTRY at WIDTH columns on MANAGER-SIDE.
Rows without `:full-bleed' get two columns of padding on each side;
SELECTED and MANAGER-SIDE are for row builders that draw their own
highlight.  Tag each row with the entry ID for mouse selection."
  (ignore selected manager-side)
  (let* ((spec agent-shell-studio-card--spec)
         (id (car entry))
         (fields (cdr entry))
         (inner-width (- width 4))
         (left-edge "  ")
         (right-edge "  ")
         (start (point))
         (rows (funcall (agent-shell-studio-card-spec-card-rows-fn spec)
                        id fields inner-width)))
    (dolist (row rows)
      (if (plist-get row :full-bleed)
          ;; Row draws the entire line itself (must be exactly WIDTH
          ;; columns) — used for content that escapes the card frame,
          ;; e.g. agent-shell-studio's indented sub-tabs.
          (insert (plist-get row :left) "\n")
        (agent-shell-studio-card--render-card-line
         left-edge right-edge inner-width
         (plist-get row :left)
         (plist-get row :right)
         (plist-get row :left-visual-len)
         (plist-get row :right-visual-len))))
    (put-text-property start (point) 'tabulated-list-id id)))

;;; --- Cards-section rendering (full content, into a string) ------

(defun agent-shell-studio-card--render-cards-to-data (spec entries selected-id manager-side width
                                                          &optional context)
  "Render ENTRIES using SPEC, highlighting the card with SELECTED-ID.
Use WIDTH columns for a sidebar on MANAGER-SIDE.  CONTEXT is the value
row builders see as `agent-shell-studio-card-render-context'.
Return a plist with :lines, the propertised rows without newlines, and
:card-positions, an alist of card IDs and zero-based first content rows."
  (let* ((body-width width)
         ;; Frames smaller than the card furniture still get a clipped view.
         (width (max 8 body-width))
         card-positions result-lines)
    (with-temp-buffer
      ;; Make the spec available for rendering helpers that read from
      ;; `agent-shell-studio-card--spec' (e.g. `agent-shell-studio-card--render-card').
      (setq-local agent-shell-studio-card--spec spec)
      ;; Row builders see the same visual selection as the card borders.
      (setq-local agent-shell-studio-card--selected-id selected-id)
      (setq-local agent-shell-studio-card-render-context context)
      (let ((count (length entries))
            (sel-idx (and selected-id
                          (seq-position entries selected-id
                                        (lambda (e id) (equal (car e) id)))))
            (divider (or (agent-shell-studio-card-spec-divider-fn spec)
                         #'agent-shell-studio-card--render-card-divider)))
        (cond
         ((> count 0)
          (funcall divider
                   'top nil (and sel-idx (= sel-idx 0)) manager-side width)
          (let ((idx 0))
            (dolist (entry entries)
              (let ((is-selected (equal (car entry) selected-id)))
                ;; Record this card's first content-row line index (0-based).
                (push (cons (car entry) (1- (line-number-at-pos))) card-positions)
                (agent-shell-studio-card--render-card entry width is-selected manager-side))
              (when (< idx (1- count))
                (let ((upper-active (= idx (or sel-idx -1)))
                      (lower-active (= (1+ idx) (or sel-idx -1))))
                  (funcall divider
                           'between upper-active lower-active manager-side width)))
              (setq idx (1+ idx))))
          (funcall divider
                   'bottom (and sel-idx (= sel-idx (1- count))) nil manager-side width))
         (t
          ;; Empty state.
          (insert (propertize (concat "  "
                                      (or (agent-shell-studio-card-spec-empty-message spec)
                                          "No entries")
                                      "\n")
                              'face 'font-lock-comment-face)))))
      (let* ((str (buffer-string))
             ;; Drop the trailing \n so split-string doesn't give a phantom row.
             (str (if (and (> (length str) 0)
                           (eq ?\n (aref str (1- (length str)))))
                      (substring str 0 (1- (length str)))
                    str)))
        (setq result-lines (split-string str "\n"))
        (when (or (< body-width width) (null entries))
          (setq result-lines (mapcar (lambda (line) (truncate-string-to-width line body-width))
                                     result-lines)))))
    (list :lines result-lines
          :card-positions (nreverse card-positions))))

(defun agent-shell-studio-card--cards-data ()
  "Return cards-section data, using cache when the content key matches."
  (let* ((spec agent-shell-studio-card--spec)
         (manager-side (agent-shell-studio-card-spec-side spec))
         (width (agent-shell-studio-card--current-width))
         (entries (if agent-shell-studio-card-display-entries-function
                      (funcall agent-shell-studio-card-display-entries-function)
                    agent-shell-studio-card--entries))
         (selected-id (agent-shell-studio-card--display-selected-id))
         (context (and agent-shell-studio-card-render-context-function
                       (funcall agent-shell-studio-card-render-context-function)))
         ;; Content-key drives the cache: entries + selection + width.
         ;; Scrolling alone doesn't change this — cache stays valid.
         (content-key (list (mapcar (lambda (e) (list (car e) (cdr e))) entries)
                            selected-id context
                            width manager-side (selected-frame)
                            (frame-char-width) (frame-char-height)
                            (frame-parameter nil 'font) (frame-parameter nil 'background-mode)
                            (copy-sequence custom-enabled-themes))))
    (if (equal content-key (car agent-shell-studio-card--cards-cache))
        (cdr agent-shell-studio-card--cards-cache)
      (let ((data (agent-shell-studio-card--render-cards-to-data
                   spec entries selected-id manager-side width context)))
        (setq agent-shell-studio-card--cards-cache (cons content-key data)
              agent-shell-studio-card--last-rendered-key nil)
        data))))

;;; --- Viewport / scroll ------------------------------------------

(defun agent-shell-studio-card--card-line-range (card-id positions cards-height &optional omit-top)
  "Return the inclusive row range (FIRST . LAST) for CARD-ID.
POSITIONS maps IDs to zero-based content rows.  Include both dividers,
using CARDS-HEIGHT to locate the last one.  With OMIT-TOP start at the
first content row.  Return nil for an unknown ID."
  (when-let* ((tail (seq-drop-while (lambda (entry) (not (equal (car entry) card-id))) positions)))
    (let ((first (if omit-top (cdar tail) (max 0 (1- (cdar tail)))))
          (last (1- (or (cdr (cadr tail)) cards-height))))
      (cons first (max first last)))))

(defun agent-shell-studio-card--scroll-into-view (offset card-id positions cards-height visible-rows)
  "Return the viewport offset needed to show CARD-ID.
Start at OFFSET with VISIBLE-ROWS rows of space.  Use POSITIONS and
CARDS-HEIGHT to locate the card and its dividers."
  (let* ((range (agent-shell-studio-card--card-line-range card-id positions cards-height))
         (first (and range (car range)))
         (last (and range (cdr range))))
    (cond
     ((not range) offset)
     ;; Card top is above viewport: align top.
     ((< first offset) first)
     ;; Card bottom is below viewport: align bottom.
     ((>= last (+ offset visible-rows))
      (max 0 (- last (1- visible-rows))))
     (t offset))))

(defun agent-shell-studio-card--mouse-target-id (pos)
  "Return the card ID a click at POS can activate."
  (unless (get-text-property pos 'agent-shell-studio-group-label)
    (get-text-property pos 'tabulated-list-id)))

(defun agent-shell-studio-card--insert-row (row)
  "Insert ROW with its mouse pointer, card ID and final face through the newline."
  (let ((start (point))
        (id (and (> (length row) 0) (get-text-property 0 'tabulated-list-id row))))
    (insert row (if (zerop (length row)) "\n"
                  (propertize "\n" 'face (get-text-property (1- (length row)) 'face row))))
    (when id (put-text-property start (point) 'tabulated-list-id id))
    (put-text-property start (point) 'pointer
                       (if (agent-shell-studio-card--mouse-target-id start) 'hand 'arrow))))

(defun agent-shell-studio-card--fitting-tail-rows (tail windows)
  "Return how many rows at the end of TAIL fit in all graphical WINDOWS."
  (let ((spacing line-spacing)
        (remapping face-remapping-alist)
        (table buffer-display-table)
        (help-spec (and agent-shell-studio-card--show-help agent-shell-studio-card--spec))
        (width (and agent-shell-studio-card--show-help (agent-shell-studio-card--current-width)))
        (count (length tail)))
    (with-temp-buffer
      (setq-local truncate-lines t line-spacing spacing
                  face-remapping-alist remapping buffer-display-table table)
      (mapc #'agent-shell-studio-card--insert-row tail)
      (when help-spec
        (agent-shell-studio-card--render-help-bubble
         width (agent-shell-studio-card-spec-help-keys help-spec)))
      ;; The newline after the final real row would count as an extra empty line.
      (delete-char -1)
      (goto-char (point-min))
      (dolist (win windows)
        (let ((height (window-body-height win t)))
          (while (and (> count 1)
                      (> (cdr (buffer-text-pixel-size (current-buffer) win nil (1+ height)))
                         height))
            (forward-line 1)
            (narrow-to-region (point) (point-max))
            (cl-decf count))))
      count)))

(defun agent-shell-studio-card--clamp-offset (offset lines visible-rows)
  "Clamp OFFSET to the last page of LINES, estimated at VISIBLE-ROWS."
  (let* ((count (length lines))
         (limit (max 0 (- count visible-rows))))
    ;; Borders, icons and remapped faces can make the final page taller than
    ;; the default row height.  Only reaching its estimated end needs a fit.
    (when (and (> offset limit) (> (min visible-rows count) 1))
      (when-let* ((windows (seq-filter (lambda (win) (display-graphic-p (window-frame win)))
                                      (agent-shell-studio-card--visible-windows))))
        (setq limit (- count (agent-shell-studio-card--fitting-tail-rows
                              (last lines visible-rows) windows)))))
    (max 0 (min offset limit))))

;;; --- Render dispatch --------------------------------------------

(defun agent-shell-studio-card--compute-render-key
    (entries selected-id show-help width offset win-height)
  "Build a redraw key from ENTRIES, SELECTED-ID and the viewport state.
Include SHOW-HELP, WIDTH, OFFSET and WIN-HEIGHT so changes to any of
them trigger a redraw."
  (list (length entries)
        (mapcar (lambda (e) (list (car e) (cdr e))) entries)
        selected-id
        show-help
        width
        offset
        win-height))

(cl-defun agent-shell-studio-card--render (&key user-nav force)
  "Render the visible viewport.

USER-NAV: this render is in response to user navigation.  After
rendering, place point on the first content row of the selected card.
If the selection isn't fully in-view, the viewport is auto-scrolled
to bring it into view.

FORCE: bypass the diff-skip check (always re-render).

Scroll the shared rows for the shortest visible sidebar, but fill the
tallest window when help is hidden.  Navigation changes the shared
`agent-shell-studio-card--viewport-offset'."
  (when agent-shell-studio-card--spec
    (let* ((spec agent-shell-studio-card--spec)
           (manager-side (agent-shell-studio-card-spec-side spec))
           (width (agent-shell-studio-card--current-width))
           (entries agent-shell-studio-card--entries)
           (win (get-buffer-window (current-buffer)))
           (heights (mapcar #'agent-shell-studio-card--window-rows
                            (agent-shell-studio-card--visible-windows)))
           (win-height (if heights (apply #'min heights) 40))
           (help-active agent-shell-studio-card--show-help)
           (help-keys (agent-shell-studio-card-spec-help-keys spec))
           (help-lines (if help-active (+ 2 (length help-keys)) 0))
           (visible-rows (max 0 (- win-height help-lines)))
           ;; Scroll for the shortest sidebar, but fill taller windows too.
           (paint-rows (if (and heights (not help-active)) (apply #'max heights) visible-rows)))
      (agent-shell-studio-card--ensure-selected entries)
      (let* ((selected-id (agent-shell-studio-card--display-selected-id))
             (data (agent-shell-studio-card--cards-data))
             (cards-lines (plist-get data :lines))
             (positions (plist-get data :card-positions))
             (cards-height (length cards-lines))
             (requested (if (and user-nav selected-id)
                            (agent-shell-studio-card--scroll-into-view
                             agent-shell-studio-card--viewport-offset selected-id
                             positions cards-height visible-rows)
                          agent-shell-studio-card--viewport-offset))
             (offset (agent-shell-studio-card--clamp-offset requested cards-lines visible-rows)))
        (setq agent-shell-studio-card--viewport-offset offset)
        (let ((key (agent-shell-studio-card--compute-render-key
                    entries selected-id
                    help-active width offset (cons win-height paint-rows))))
          (when (or force user-nav
                    (not (equal key agent-shell-studio-card--last-rendered-key)))
            (setq agent-shell-studio-card--last-rendered-key key)
            (let ((inhibit-read-only t)
                  (selected-content-line nil)
                  (sel-pos (and selected-id
                                (cdr (assoc selected-id positions)))))
              (erase-buffer)
              (dotimes (i paint-rows)
                (let* ((virtual (+ offset i))
                       (line-start (point))
                       (str (cond
                             ((< virtual cards-height)
                              (nth virtual cards-lines))
                             (t
                              (agent-shell-studio-card--make-tail-row manager-side width)))))
                  (agent-shell-studio-card--insert-row str)
                  (when (and user-nav sel-pos (= virtual sel-pos))
                    (setq selected-content-line line-start))))
              (when help-active
                (let ((start (point)))
                  (agent-shell-studio-card--render-help-bubble width help-keys)
                  (put-text-property start (point) 'pointer 'arrow)))
              ;; Pin window-start AND window-point so Emacs's redisplay
              ;; doesn't auto-scroll to keep the cursor visible (it ends
              ;; up past the visible rows after `erase-buffer'+insert,
              ;; which would scroll the top off-screen on resize).
              (cond
               ((and user-nav selected-content-line)
                (goto-char selected-content-line)
                (when win
                  (set-window-point win selected-content-line)))
               (t
                (goto-char (point-min))
                (when win
                  (set-window-point win (point-min)))))
              (when win
                (set-window-start win (point-min))))))))))

(defun agent-shell-studio-card--pre-redisplay-pin-start (window)
  "Keep WINDOW at the start of its buffer if it displays sidebar cards.
The buffer contains just the visible rows, so native scrolling would
hide part of the rendered viewport."
  (when (and (windowp window)
             (window-live-p window))
    (let ((buf (window-buffer window)))
      (when (and buf
                 (buffer-live-p buf)
                 (memq buf agent-shell-studio-card--size-change-buffers)
                 (with-current-buffer buf
                   (and (boundp 'agent-shell-studio-card--spec) agent-shell-studio-card--spec))
                 (/= (window-start window)
                     (with-current-buffer buf (point-min))))
        (set-window-start window (with-current-buffer buf (point-min)))))))


;;; --- Auto-select on focused window -----------------------------

(defun agent-shell-studio-card--auto-select-from-window (entries)
  "Select the focused buffer if it is a card ID in ENTRIES.
Leave the selection unchanged while browsing the sidebar itself."
  (let* ((sel-buf (window-buffer (selected-window)))
         (in-entries (and entries
                          (seq-find (lambda (e) (eq (car e) sel-buf)) entries)))
         (is-self (eq sel-buf (current-buffer))))
    (when (and (not is-self)
               (buffer-live-p sel-buf)
               in-entries)
      (setq agent-shell-studio-card--selected-id sel-buf))))

;;; --- Refresh entrypoint -----------------------------------------

(defun agent-shell-studio-card--refresh ()
  "Recompute the entries and redraw changed cards.
If the focused buffer selects a different card, notify the selection
callback and scroll the new selection into view."
  (when agent-shell-studio-card--spec
    (let* ((spec agent-shell-studio-card--spec)
           (new-entries (funcall (agent-shell-studio-card-spec-entries-fn spec)))
           (old-id agent-shell-studio-card--selected-id))
      (unless (equal new-entries agent-shell-studio-card--entries)
        (setq agent-shell-studio-card--cards-cache nil))
      (setq agent-shell-studio-card--entries new-entries)
      (agent-shell-studio-card--auto-select-from-window new-entries)
      (let ((auto-changed (not (equal old-id agent-shell-studio-card--selected-id))))
        (when auto-changed
          (when-let* ((fn (agent-shell-studio-card-spec-on-select-changed spec)))
            (funcall fn agent-shell-studio-card--selected-id)))
        ;; If auto-select actually changed the selection, treat the render
        ;; as user-driven so the new card is scrolled into view.
        (if auto-changed
            (agent-shell-studio-card--render :user-nav t)
          (agent-shell-studio-card--render))))))

;;; --- Public commands --------------------------------------------

(defun agent-shell-studio-card-next-entry ()
  "Select the next card and scroll it into view."
  (interactive)
  (let* ((idx (or (agent-shell-studio-card--selected-index) -1))
         (max (1- (length agent-shell-studio-card--entries)))
         (new (min max (1+ idx))))
    (when (and (>= new 0) (/= new idx))
      (setq agent-shell-studio-card--selected-id (car (nth new agent-shell-studio-card--entries)))
      (when-let* ((spec agent-shell-studio-card--spec)
                  (fn (agent-shell-studio-card-spec-on-select-changed spec)))
        (funcall fn agent-shell-studio-card--selected-id))
      (agent-shell-studio-card--render :user-nav t))))

(defun agent-shell-studio-card-prev-entry ()
  "Select the previous card and scroll it into view."
  (interactive)
  (let* ((idx (or (agent-shell-studio-card--selected-index) 0))
         (new (max 0 (1- idx))))
    (when (and (> idx 0) (/= new idx))
      (setq agent-shell-studio-card--selected-id (car (nth new agent-shell-studio-card--entries)))
      (when-let* ((spec agent-shell-studio-card--spec)
                  (fn (agent-shell-studio-card-spec-on-select-changed spec)))
        (funcall fn agent-shell-studio-card--selected-id))
      (agent-shell-studio-card--render :user-nav t))))

(defun agent-shell-studio-card-toggle-help ()
  "Toggle inline help, or open scrollable help when the list cannot fit."
  (interactive)
  (let ((keys (agent-shell-studio-card-spec-help-keys agent-shell-studio-card--spec))
        (width (agent-shell-studio-card--current-width)))
    (if (and (agent-shell-studio-card--visible-windows) (not agent-shell-studio-card--show-help)
             (or (> (+ 2 (length keys)) (agent-shell-studio-card--current-height))
                 (seq-some (lambda (pair)
                             (> (+ 7 (string-width (car pair)) (string-width (cdr pair)))
                                width))
                           keys)))
        (let ((help-window-select t))
          (with-help-window "*Agent Shell Studio Help*"
            (princ "Agent Shell Studio sidebar commands\n\n")
            (dolist (key keys) (princ (format "%-12s %s\n" (car key) (cdr key))))))
      (setq agent-shell-studio-card--show-help (not agent-shell-studio-card--show-help))
      (agent-shell-studio-card--render :user-nav t))))

(defun agent-shell-studio-card-refresh ()
  "Recompute entries and render if anything changed."
  (interactive)
  (agent-shell-studio-card--refresh))

(defun agent-shell-studio-card-goto ()
  "Switch focus to the selected card via the spec's `on-goto' hook."
  (interactive)
  (when-let* ((id agent-shell-studio-card--selected-id)
              (spec agent-shell-studio-card--spec)
              (fn (agent-shell-studio-card-spec-on-goto spec)))
    (funcall fn id)))

(defun agent-shell-studio-card-mouse-goto (event)
  "Select and focus the card clicked by mouse EVENT."
  (interactive "e")
  (mouse-set-point event)
  (when-let* ((id (agent-shell-studio-card--mouse-target-id (line-beginning-position))))
    (setq agent-shell-studio-card--selected-id id)
    (when-let* ((spec agent-shell-studio-card--spec)
                (fn (agent-shell-studio-card-spec-on-select-changed spec)))
      (funcall fn id))
    (agent-shell-studio-card-goto)
    (agent-shell-studio-card--render :user-nav t)))

;;; --- Scroll commands --------------------------------------------

(defcustom agent-shell-studio-card-scroll-step 3
  "Default number of rows to scroll the card list."
  :type 'integer
  :group 'agent-shell-studio)

(defun agent-shell-studio-card--wheel-target-buffer ()
  "Buffer of the agent-shell-studio-card window the triggering wheel event hit.
Wheel events dispatch to the window under the pointer, which need not
be the selected window — the scroll commands must act on that window's
buffer, not `current-buffer'.  Nil for keyboard invocations."
  (when (and (consp last-input-event)
             (consp (cdr last-input-event)))
    (let* ((win (posn-window (event-start last-input-event)))
           (buf (and (windowp win) (window-live-p win)
                     (window-buffer win))))
      (when (and buf (buffer-local-value 'agent-shell-studio-card--spec buf))
        buf))))

(defun agent-shell-studio-card-scroll-up (&optional n)
  "Scroll forward N rows in the card list.
With no numeric prefix, use `agent-shell-studio-card-scroll-step'."
  (interactive "P")
  (with-current-buffer (or (agent-shell-studio-card--wheel-target-buffer)
                           (current-buffer))
    (let ((delta (cond ((null n) agent-shell-studio-card-scroll-step)
                       ((consp n) agent-shell-studio-card-scroll-step)
                       (t (prefix-numeric-value n)))))
      (setq agent-shell-studio-card--viewport-offset
            (+ agent-shell-studio-card--viewport-offset delta))
      (agent-shell-studio-card--render))))

(defun agent-shell-studio-card-scroll-down (&optional n)
  "Scroll backward N rows in the card list.
With no numeric prefix, use `agent-shell-studio-card-scroll-step'."
  (interactive "P")
  (with-current-buffer (or (agent-shell-studio-card--wheel-target-buffer)
                           (current-buffer))
    (let ((delta (cond ((null n) agent-shell-studio-card-scroll-step)
                       ((consp n) agent-shell-studio-card-scroll-step)
                       (t (prefix-numeric-value n)))))
      (setq agent-shell-studio-card--viewport-offset
            (max 0 (- agent-shell-studio-card--viewport-offset delta)))
      (agent-shell-studio-card--render))))

(defun agent-shell-studio-card-page-down ()
  "Scroll forward one window."
  (interactive)
  (let ((win (get-buffer-window (current-buffer))))
    (setq agent-shell-studio-card--viewport-offset
          (+ agent-shell-studio-card--viewport-offset
             (if win (max 1 (- (agent-shell-studio-card--window-rows win) 2)) 10)))
    (agent-shell-studio-card--render)))

(defun agent-shell-studio-card-page-up ()
  "Scroll backward one window."
  (interactive)
  (let ((win (get-buffer-window (current-buffer))))
    (setq agent-shell-studio-card--viewport-offset
          (max 0 (- agent-shell-studio-card--viewport-offset
                    (if win (max 1 (- (agent-shell-studio-card--window-rows win) 2)) 10))))
    (agent-shell-studio-card--render)))

(defun agent-shell-studio-card-beginning-of-buffer ()
  "Scroll to the top of the card list."
  (interactive)
  (setq agent-shell-studio-card--viewport-offset 0)
  (agent-shell-studio-card--render))

(defun agent-shell-studio-card-end-of-buffer ()
  "Scroll to the bottom of the card list."
  (interactive)
  (let* ((data (agent-shell-studio-card--cards-data))
         (cards-height (length (plist-get data :lines))))
    (setq agent-shell-studio-card--viewport-offset (max 0 (1- cards-height)))
    (agent-shell-studio-card--render)))

(provide 'agent-shell-studio-card)

;;; agent-shell-studio-card.el ends here
