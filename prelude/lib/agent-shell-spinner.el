;;; agent-shell-spinner.el --- Prompt spinner presets -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Live prompt-only animation previews.  Agent Shell reads the frames on
;; its next heartbeat; no shell restart or header changes are needed.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar agent-shell-prompt-busy-frames)
(defvar agent-shell-chat--prompt)
(defvar face-remapping-alist)
(declare-function agent-shell-chat--busy-frame "agent-shell-chat-mode" ())
(declare-function agent-shell-chat--relabel "agent-shell-chat-mode" ())
(declare-function agent-shell-chat--find-live-marker-overlay "agent-shell-chat-mode" ())

(defvar agent-shell-spinner--managed-frames nil
  "Frames last installed by the preset picker, or nil before selection.")

(defvar-local agent-shell-spinner--geometry-cache nil
  "Cached font-dependent dimensions shared by all spinner presets.")

(defvar-local agent-shell-spinner--prompt-parts nil
  "Three direct display overlays covering the managed live prompt.")

(defgroup agent-shell-spinner nil
  "Prompt spinner previews for Agent Shell."
  :group 'convenience)

(defconst agent-shell-spinner-presets
  '(("Slow circle" . ("◐" "◓" "◑" "◒"))
    ("Amoeba" . ("○" "◔" "◐" "◕" "●" "◍" "◒" "◑" "◔" "○"))
    ("Cell division" . ("○" "◎" "⚆" "⚇" "⚭" "⚯" "⚭" "⚇" "⚆" "◎"))
    ("Breathing portal" . ("∘" "○" "◎" "⊚" "⦾" "◉" "⦿" "◉" "⦾" "⊚" "◎" "○"))
    ("Squishy bubble" . ("∘" "o" "○" "O" "◯" "▢" "◯" "O" "○" "o"))
    ("Curious little creature" . ("○" "⚆" "⚇" "⍥" "⍤" "⍥" "⚇" "⚆"))
    ("Orbiting satellite" . ("○" "⦲" "⧂" "⦴" "⦳" "○" "⦲" "⧂" "⦴" "⦳"))
    ("Mechanical bloom" . ("∘" "○" "☉" "☼" "⚙" "⎈" "⚙" "☼" "☉" "○"))
    ("Ink droplet" . ("∘" "•" "●" "◕" "◑" "◔" "○" "◌" "○" "◔" "◑" "◕"))
    ("Wiggling tail" . ("○" "☌" "⌕" "⊸" "⌕" "☌" "○" "⧂" "○"))
    ("Shape-shifting pupil" . ("○" "⊙" "◉" "⚆" "⚈" "⚉" "⚇" "◎" "○"))
    ("Bubble becoming a machine" . ("○" "⊖" "⊕" "⊗" "⊛" "⍟" "⎈" "⍟" "⊛" "⊗" "⊕" "⊖"))
    ("Dissolve and reform" . ("●" "◍" "◉" "◎" "○" "◌" "∘" "◌" "○" "◎" "◉" "◍"))
    ("Little planet wobble" . ("○" "⌀" "⦶" "⍉" "⦵" "⊘" "⌽" "⊖" "○"))
    ("Bubble swarm" . ("∘" "○" "⚆" "⚇" "⚯" "ㆀ" "⚯" "⚇" "⚆" "○"))
    ("Molten core" . ("◉" "◕" "◓" "◔" "○" "◒" "◑" "●" "◍" "◉"))
    ("Expanding signal" . ("⦁" "⊙" "⊚" "◎" "◯" "◌" "○" "∘"))
    ("AI goes brrrr" . ("⊖" "⦸︎" "⦶" "⊘" "⊖" "⦸︎" "⦶" "⊘" "⊖" "⦸︎" "⦶" "⊘" "⊖" "⊗" "⊕" "⊗" "⊕" "⊗" "⊕" "⊗" "⊕" "⊗" "⊕" "⊗" "⊕" "⊗" "⊛" "⊙" "⊚" "⦾" "⦿" "⦿" "⦾" "⊚" "⊙" "⊛" "⊗" "⊕" "⊗" "⊕" "⊗" "⊕" "⊗" "⊕" "⊗" "⊕" "⊗" "⊕" "⊗")))
  "Named prompt animations, each containing one string per frame.
The slow circle baseline is followed by shape-changing loops.")

(defcustom agent-shell-spinner-frame-repeat 2
  "Number of heartbeat ticks to hold each animation frame.
Must be a positive integer.  Re-select a preset after changing this."
  :type '(integer :tag "Ticks per frame")
  :group 'agent-shell-spinner)

(defun agent-shell-spinner--set-fixed-size (symbol value)
  "Set SYMBOL to VALUE and refresh existing managed prompts."
  (set-default symbol value)
  (when (fboundp 'agent-shell-spinner--refresh-prompts)
    (agent-shell-spinner--refresh-prompts)))

(defcustom agent-shell-spinner-fixed-size t
  "Whether managed spinners use a fixed prompt width and line height.
When nil, use Agent Shell's normal compact rendering instead of our
extra sizing and padding.  Applies to all managed shells and remains
unchanged when selecting another preset."
  :type 'boolean
  :initialize #'custom-initialize-default
  :set #'agent-shell-spinner--set-fixed-size
  :group 'agent-shell-spinner)

(defvar agent-shell-spinner-current-preset "Slow circle"
  "Name of the selected prompt spinner preset.
Selection lasts for this Emacs session; choosing does not save settings.")

(defun agent-shell-spinner--measure (text)
  "Return TEXT's pixel width, font ascent and font descent.
Use the current buffer's faces, including its text scaling and fallback
fonts.  Measure rendered text because `font-at' in an undisplayed buffer
can report unscaled fallback-font metrics.  A tall, zero-width space
extending only below or above the baseline isolates the opposite extent."
  (let ((remapping face-remapping-alist))
    (with-temp-buffer
      (setq-local face-remapping-alist remapping)
      (insert text)
      (let* ((size (buffer-text-pixel-size nil nil t))
             (height (1+ (cdr size)))
             (start (point))
             ascent descent)
        (insert (propertize " " 'display
                            `(space :width (0) :height (,height) :ascent (0))))
        (setq ascent (- (cdr (buffer-text-pixel-size nil nil t)) height))
        (put-text-property start (point-max) 'display
                           `(space :width (0) :height (,height) :ascent (,height)))
        (setq descent (- (cdr (buffer-text-pixel-size nil nil t)) height))
        (list (car size) ascent descent)))))

(defun agent-shell-spinner--geometry ()
  "Return a fixed (WIDTH HEIGHT ASCENT) for the entire preset catalogue.
Graphical dimensions are pixels; terminals use columns and nil heights.
Cache per buffer, invalidating when fonts, scaling or presets change."
  (let ((key (list (selected-frame) (display-graphic-p)
                   (face-attribute 'default :font)
                   (and (facep 'agent-shell-secondary)
                        (face-all-attributes 'agent-shell-secondary))
                   (copy-tree face-remapping-alist)
                   agent-shell-spinner-presets)))
    (unless (equal key (car agent-shell-spinner--geometry-cache))
      (let* ((frames (delete-dups
                      (apply #'append (mapcar (lambda (preset)
                                               (copy-sequence (cdr preset)))
                                             agent-shell-spinner-presets))))
             (geometry
              (if (display-graphic-p)
                  (let* ((space (agent-shell-spinner--measure
                                 (propertize " " 'face 'default)))
                         (gap (max 1 (car space)))
                         (width gap)
                         (ascent (nth 1 space))
                         (descent (nth 2 space)))
                    (dolist (frame frames)
                      (let ((metrics (agent-shell-spinner--measure
                                      (propertize frame 'face 'agent-shell-secondary))))
                        (setq width (max width (car metrics))
                              ascent (max ascent (nth 1 metrics))
                              descent (max descent (nth 2 metrics)))))
                    (list (+ width gap) (+ ascent descent) ascent))
                (list (max 2 (1+ (apply #'max 0 (mapcar #'string-width frames))))))))
        (setq agent-shell-spinner--geometry-cache (cons key geometry))))
    (cdr agent-shell-spinner--geometry-cache)))

(defun agent-shell-spinner--padding ()
  "Space aligning the prompt after its fixed spinner area.
The invisible height/ascent strut also prevents fallback fonts from
moving the baseline up and down as differently sized glyphs animate."
  (let ((geometry (agent-shell-spinner--geometry)))
    (propertize " " 'face 'default
                'display (if (display-graphic-p)
                             `(space :align-to (,(nth 0 geometry))
                                     :height (,(nth 1 geometry))
                                     :ascent (,(nth 2 geometry)))
                           `(space :align-to ,(car geometry))))))

(defun agent-shell-spinner--managed-p ()
  "Whether this buffer uses the frames selected by our picker."
  (and agent-shell-spinner--managed-frames
       (boundp 'agent-shell-prompt-busy-frames)
       (equal agent-shell-prompt-busy-frames agent-shell-spinner--managed-frames)))

(defun agent-shell-spinner--fixed-size-p ()
  "Whether this buffer should use our fixed spinner dimensions."
  (and agent-shell-spinner-fixed-size (agent-shell-spinner--managed-p)))

(defun agent-shell-spinner--live-marker (original &rest args)
  "Keep ORIGINAL's prompt position fixed for our managed spinner frames."
  (if (not (agent-shell-spinner--fixed-size-p))
      (apply original args)
    (concat (when-let* ((frame (agent-shell-chat--busy-frame)))
              (propertize frame 'face 'agent-shell-secondary))
            (agent-shell-spinner--padding)
            (propertize agent-shell-chat--prompt 'face 'default))))

(defun agent-shell-spinner--draft-indent (original &rest args)
  "Align multiline drafts with the same prompt area as ORIGINAL's first row."
  (if (not (agent-shell-spinner--fixed-size-p))
      (apply original args)
    (concat (agent-shell-spinner--padding)
            (make-string (string-width agent-shell-chat--prompt) ?\s))))

(defun agent-shell-spinner--clear-prompt-parts (&rest _)
  "Remove our prompt display spans without changing Agent Shell's overlay."
  (mapc #'delete-overlay agent-shell-spinner--prompt-parts)
  (setq agent-shell-spinner--prompt-parts nil))

(defun agent-shell-spinner--sync-prompt-parts (&rest _)
  "Apply fixed geometry directly to the live prompt's buffer positions.
Emacs ignores display properties inside a replacement display string.
Partition the covered prompt into glyph, spacer and marker spans instead.
Higher-priority children leave the original overlay intact for Agent
Shell's navigation and copying.  A before-string already honours the
spacing, so only the replacement-string layout needs these children."
  (let ((parent (and (agent-shell-spinner--fixed-size-p)
                     (agent-shell-chat--find-live-marker-overlay))))
    (if (not (and parent (overlay-buffer parent)
                  (equal (overlay-get parent 'agent-shell-chat--marker-head) "")
                  (>= (- (overlay-end parent) (overlay-start parent)) 3)))
        (agent-shell-spinner--clear-prompt-parts)
      (let* ((beg (overlay-start parent))
             (end (overlay-end parent))
             (frame (agent-shell-chat--busy-frame))
             (displays (list (propertize (or frame "") 'face 'agent-shell-secondary)
                             (get-text-property 0 'display (agent-shell-spinner--padding))
                             (propertize agent-shell-chat--prompt 'face 'default)))
             (ranges (list (cons beg (1+ beg))
                           (cons (1+ beg) (+ beg 2))
                           (cons (+ beg 2) end))))
        (unless (and (= (length agent-shell-spinner--prompt-parts) 3)
                     (cl-every (lambda (part) (eq (overlay-buffer part) (current-buffer)))
                               agent-shell-spinner--prompt-parts))
          (agent-shell-spinner--clear-prompt-parts)
          (setq agent-shell-spinner--prompt-parts
                (mapcar (lambda (range)
                          (let ((part (make-overlay (car range) (cdr range))))
                            (overlay-put part 'agent-shell-spinner-part t)
                            (overlay-put part 'priority 101)
                            (overlay-put part 'evaporate t)
                            (overlay-put part 'face 'default)
                            part))
                        ranges))
          (add-hook 'change-major-mode-hook #'agent-shell-spinner--clear-prompt-parts nil t))
        (cl-mapc (lambda (part range display)
                   (unless (and (= (overlay-start part) (car range))
                                (= (overlay-end part) (cdr range)))
                     (move-overlay part (car range) (cdr range)))
                   (unless (equal (overlay-get part 'display) display)
                     (overlay-put part 'display display)))
                 agent-shell-spinner--prompt-parts ranges displays)))))

(defun agent-shell-spinner--refresh-prompts ()
  "Refresh managed live prompts and drafts without changing their text.
Also revisit prompts with owned overlays so disabling fixed sizing
removes those overlays immediately, including in idle shells."
  (when (fboundp 'agent-shell-chat--relabel)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (derived-mode-p 'agent-shell-mode)
                   (bound-and-true-p agent-shell-chat--labeled)
                   (or (agent-shell-spinner--managed-p)
                       agent-shell-spinner--prompt-parts))
          (save-excursion
            (save-restriction
              (widen)
              (agent-shell-chat--relabel))))))))

(defun agent-shell-spinner-toggle-fixed-size ()
  "Toggle fixed sizing and padding for all managed prompt spinners.
Refresh existing prompts immediately without restarting any shells.
This session's choice stays in effect when switching presets."
  (interactive)
  (agent-shell-spinner--set-fixed-size 'agent-shell-spinner-fixed-size
                                      (not agent-shell-spinner-fixed-size))
  (message "Prompt spinner sizing: %s"
           (if agent-shell-spinner-fixed-size "fixed" "compact")))

(defun agent-shell-spinner--refresh-after-scaling ()
  "Rebuild the prompt and existing draft indents after text scaling."
  (when (and (derived-mode-p 'agent-shell-mode)
             (bound-and-true-p agent-shell-chat-mode)
             (agent-shell-spinner--fixed-size-p))
    (agent-shell-chat--relabel)))

;; Keep the installed package untouched.  Restrict the compatibility
;; advice to our managed frames, leaving custom buffer-local spinners alone.
(with-eval-after-load 'agent-shell-chat-mode
  (advice-add 'agent-shell-chat--live-marker :around #'agent-shell-spinner--live-marker)
  (advice-add 'agent-shell-chat--draft-indent :around #'agent-shell-spinner--draft-indent)
  (advice-add 'agent-shell-chat--label-prompts :after #'agent-shell-spinner--sync-prompt-parts)
  (advice-add 'agent-shell-chat--animate-live-marker :after #'agent-shell-spinner--sync-prompt-parts)
  (advice-add 'agent-shell-chat--disable :before #'agent-shell-spinner--clear-prompt-parts)
  (add-hook 'text-scale-mode-hook #'agent-shell-spinner--refresh-after-scaling))

(defun agent-shell-spinner--annotation (name)
  "Show the frames of preset NAME alongside its completion candidate."
  (concat "  " (mapconcat #'identity
                          (cdr (assoc name agent-shell-spinner-presets)) " ")))

(defun agent-shell-spinner-set (name)
  "Select prompt spinner NAME for existing and future agent shells.
Interactively, choose a name with a preview of its frames.
Only the prompt animation changes, on the next busy heartbeat."
  (interactive
   (let ((completion-extra-properties
          '(:annotation-function agent-shell-spinner--annotation)))
     (list (completing-read "Prompt spinner: " agent-shell-spinner-presets
                            nil t nil nil agent-shell-spinner-current-preset))))
  (let ((preset (assoc name agent-shell-spinner-presets)))
    (unless (and (cdr preset)
                 (cl-every (lambda (frame)
                             (and (stringp frame) (> (length frame) 0)))
                           (cdr preset)))
      (user-error "Unknown or empty spinner preset: %s" name))
    (unless (and (integerp agent-shell-spinner-frame-repeat)
                 (> agent-shell-spinner-frame-repeat 0))
      (user-error "Spinner ticks per frame must be a positive integer"))
    (setq-default agent-shell-prompt-busy-frames
                  (cl-loop for frame in (cdr preset)
                           append (make-list agent-shell-spinner-frame-repeat frame)))
    (setq agent-shell-spinner--managed-frames
          (default-value 'agent-shell-prompt-busy-frames))
    (setq agent-shell-spinner-current-preset name)
    (message "Prompt spinner (%d/%d): %s%s"
             (1+ (cl-position preset agent-shell-spinner-presets :test #'equal))
             (length agent-shell-spinner-presets) name
             (agent-shell-spinner--annotation name))))

(defun agent-shell-spinner--cycle (step)
  "Move STEP positions through the prompt spinner presets, wrapping around."
  (unless agent-shell-spinner-presets
    (user-error "No spinner presets"))
  (let* ((names (mapcar #'car agent-shell-spinner-presets))
         (index (or (cl-position agent-shell-spinner-current-preset names
                                 :test #'equal)
                    (if (< step 0) 0 -1))))
    (agent-shell-spinner-set (nth (mod (+ index step) (length names)) names))))

(defun agent-shell-spinner-next ()
  "Cycle to the next prompt spinner preset."
  (interactive)
  (agent-shell-spinner--cycle 1))

(defun agent-shell-spinner-prev ()
  "Cycle to the previous prompt spinner preset."
  (interactive)
  (agent-shell-spinner--cycle -1))

(defvar agent-shell-spinner-prefix-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "n") #'agent-shell-spinner-next)
    (define-key map (kbd "p") #'agent-shell-spinner-prev)
    (define-key map (kbd "s") #'agent-shell-spinner-set)
    map)
  "Prompt spinner keys, mirroring layout next/previous/choose bindings.")

;; Update the existing map as well when this helper is live-loaded.
(define-key agent-shell-spinner-prefix-map (kbd "a") #'agent-shell-spinner-toggle-fixed-size)

(provide 'agent-shell-spinner)
;;; agent-shell-spinner.el ends here
