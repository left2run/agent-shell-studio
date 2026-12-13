;;; agent-shell-mermaid.el --- Inline Mermaid previews -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Render complete Agent Shell Mermaid blocks with the locally installed
;; Mermaid CLI.  Source stays in the buffer; only its presentation changes.
;; Text properties, rather than overlays, also survive viewport copies.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'agent-shell-markdown)

(declare-function agent-shell-cache-dir "agent-shell" (&rest components))
(declare-function image-get-display-property "image-mode" ())
(declare-function image-transform-set-scale "image-mode" (scale))
(defvar agent-shell-mode-hook)
(defvar agent-shell-viewport-view-mode-hook)

(defgroup agent-shell-mermaid nil
  "Inline Mermaid previews in Agent Shell."
  :group 'agent-shell)

(defcustom agent-shell-mermaid-command "mmdc"
  "Mermaid CLI executable.  No dependencies are installed automatically."
  :type 'string
  :group 'agent-shell-mermaid)

(defcustom agent-shell-mermaid-browser-executable
  (when (and (eq system-type 'darwin)
             (file-executable-p
              "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"))
    "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome")
  "Browser used by renderer subprocesses, or nil for Puppeteer's default.
This never changes the environment of Emacs or other subprocesses."
  :type '(choice (const :tag "Puppeteer default" nil) file)
  :group 'agent-shell-mermaid)

(defcustom agent-shell-mermaid-theme 'auto
  "Mermaid theme.  With `auto', follow the frame's background mode."
  :type '(choice (const auto) (const "dark") (const "default") string)
  :group 'agent-shell-mermaid)

(defcustom agent-shell-mermaid-width-ratio 0.9
  "Maximum diagram width as a fraction of the displaying window."
  :type 'float
  :group 'agent-shell-mermaid)

(defcustom agent-shell-mermaid-timeout 60
  "Maximum seconds allowed for a CLI invocation."
  :type 'number
  :group 'agent-shell-mermaid)

(defcustom agent-shell-mermaid-viewer-scale 4
  "Render scale requested when opening a separate diagram viewer.
Inline previews remain at scale 2.  Resolution is limited by
`agent-shell-mermaid-max-image-dimension' and
`agent-shell-mermaid-max-image-pixels'."
  :type 'number
  :group 'agent-shell-mermaid)

(defcustom agent-shell-mermaid-max-image-dimension 8192
  "Maximum estimated width or height of a higher-resolution PNG in pixels."
  :type 'integer
  :group 'agent-shell-mermaid)

(defcustom agent-shell-mermaid-max-image-pixels 32000000
  "Maximum estimated pixel count of a higher-resolution PNG.
The default permits about 128 MB of uncompressed RGBA image data."
  :type 'integer
  :group 'agent-shell-mermaid)

(defvar agent-shell-mermaid-mode)
(defvar agent-shell-mermaid--jobs (make-hash-table :test #'equal))
(defvar agent-shell-mermaid--versions (make-hash-table :test #'equal))
(defvar agent-shell-mermaid--queue nil)
(defvar agent-shell-mermaid--process nil)
(defvar agent-shell-mermaid--buffers
  (make-hash-table :test #'eq :weakness 'key))
(defvar agent-shell-mermaid--reported (make-hash-table :test #'equal))
(defvar agent-shell-mermaid--changing nil)
(defvar agent-shell-mermaid--viewer-requests nil)
(defvar agent-shell-mermaid--diagnostics-buffer "*Agent Shell Mermaid*")
(defvar-local agent-shell-mermaid--scan-timer nil)
(defvar-local agent-shell-mermaid--viewer-base-job nil)
(defvar-local agent-shell-mermaid--viewer-job nil)
(defvar-local agent-shell-mermaid--viewer-requested-scale nil)
(defvar-local agent-shell-mermaid--viewer-pending-job nil)

(cl-defstruct (agent-shell-mermaid--job
               (:constructor agent-shell-mermaid--make-job))
  key body options (state 'queued) file error)

(cl-defstruct (agent-shell-mermaid--block
               (:constructor agent-shell-mermaid--make-block))
  original source header-end body-start body-end footer-start job)

(defconst agent-shell-mermaid--presentation-properties
  '(display keymap help-echo pointer mouse-face face font-lock-face
    rear-nonsticky agent-shell-markdown-frozen agent-shell-markdown-source
    agent-shell-non-trimmable
    agent-shell-markdown-image-width-ratio
    agent-shell-markdown-image-window-width)
  "Presentation properties restored when a preview is removed.")

(defvar agent-shell-mermaid--keymap (make-sparse-keymap))
(define-key agent-shell-mermaid--keymap (kbd "RET") #'agent-shell-mermaid--activate)
(define-key agent-shell-mermaid--keymap [mouse-1] #'agent-shell-mermaid--mouse-activate)
(define-key agent-shell-mermaid--keymap (kbd "o") #'agent-shell-mermaid-open)

(defun agent-shell-mermaid--cache-dir ()
  "Return the private directory for regenerable previews."
  (require 'agent-shell)
  (let ((directory (agent-shell-cache-dir "mermaid")))
    (set-file-modes directory #o700)
    directory))

(defun agent-shell-mermaid--options ()
  "Resolve rendering settings, signalling actionable dependency errors."
  (let ((command (executable-find agent-shell-mermaid-command))
        (browser agent-shell-mermaid-browser-executable))
    (unless command
      (error "Mermaid CLI not found: %s; install mermaid-cli or customise agent-shell-mermaid-command"
             agent-shell-mermaid-command))
    (when (and browser (not (file-executable-p browser)))
      (error "Mermaid browser not executable: %s" browser))
    (let* ((file (file-truename command))
           (attributes (file-attributes file))
           (identity (list file (file-attribute-modification-time attributes)
                           (file-attribute-size attributes))))
      (list :command command :identity identity :browser browser
            :theme (if (eq agent-shell-mermaid-theme 'auto)
                       (if (eq (frame-parameter nil 'background-mode) 'dark)
                           "dark" "default")
                     agent-shell-mermaid-theme)))))

(defun agent-shell-mermaid--job (body &optional retry scale)
  "Find or enqueue BODY at SCALE, defaulting to 2, with optional RETRY.
Explicit SCALE requests are subject to the higher-resolution image limits."
  (let (options problem)
    (condition-case err
        (setq options (copy-sequence (agent-shell-mermaid--options)))
      (error (setq problem (error-message-string err))))
    (when scale
      (setq options (plist-put options :scale scale)
            options (plist-put options :max-dimension agent-shell-mermaid-max-image-dimension)
            options (plist-put options :max-pixels agent-shell-mermaid-max-image-pixels)))
    (let* ((key (secure-hash 'sha256 (prin1-to-string
                                    (list body options problem "png" (or scale 2) "transparent"))))
           (existing (gethash key agent-shell-mermaid--jobs)))
      (when (and existing (eq (agent-shell-mermaid--job-state existing) 'ready)
                 (not (agent-shell-mermaid--valid-image-p
                       (agent-shell-mermaid--job-file existing))))
        (setq existing nil))
      (if (and existing (not (and retry
                                 (eq (agent-shell-mermaid--job-state existing) 'failed))))
          existing
        (let ((job (agent-shell-mermaid--make-job
                    :key key :body body :options options)))
          (puthash key job agent-shell-mermaid--jobs)
          (if (or problem (string-empty-p (string-trim body)))
              (agent-shell-mermaid--fail job (or problem "Empty Mermaid diagram"))
            (when retry
              (let* ((identity (plist-get options :identity))
                     (version (gethash identity agent-shell-mermaid--versions)))
                (when (consp version)
                  (remhash identity agent-shell-mermaid--versions))))
            (setq agent-shell-mermaid--queue
                  (append agent-shell-mermaid--queue (list job))))
          job)))))

(defun agent-shell-mermaid--fail (job problem)
  "Record JOB's PROBLEM without repeatedly interrupting the user."
  (setf (agent-shell-mermaid--job-state job) 'failed
        (agent-shell-mermaid--job-error job) problem)
  (unless (gethash problem agent-shell-mermaid--reported)
    (puthash problem t agent-shell-mermaid--reported)
    (with-current-buffer (get-buffer-create agent-shell-mermaid--diagnostics-buffer)
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (insert (format "%s\n%s\n\n" (format-time-string "%F %T") problem))
        (set-buffer-modified-p nil)))
    (message "Mermaid preview unavailable; see %s" agent-shell-mermaid--diagnostics-buffer)))

(defun agent-shell-mermaid--valid-image-p (file)
  "Whether FILE has a PNG header and non-empty image data."
  (ignore-errors
    (and (file-regular-p file) (file-readable-p file)
         (> (file-attribute-size (file-attributes file)) 24)
         (with-temp-buffer
           (set-buffer-multibyte nil)
           (insert-file-contents-literally file nil 0 8)
           (equal (buffer-string) (unibyte-string 137 80 78 71 13 10 26 10))))))

(defun agent-shell-mermaid--png-dimensions (file)
  "Read FILE's PNG dimensions without decoding or allocating the full image."
  (when (agent-shell-mermaid--valid-image-p file)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file nil 16 24)
      (let ((bytes (buffer-string)))
        (cl-labels ((number-at (offset)
                      (cl-loop for index from offset below (+ offset 4)
                               for value = (aref bytes index) then (+ (* value 256) (aref bytes index))
                               finally return value)))
          (let ((width (number-at 0)) (height (number-at 4)))
            (when (and (> width 0) (> height 0)) (cons width height))))))))

(defun agent-shell-mermaid--pump ()
  "Start the next CLI invocation; at most one runs globally."
  (while (and agent-shell-mermaid-mode (not agent-shell-mermaid--process)
              agent-shell-mermaid--queue)
    (let* ((job (car agent-shell-mermaid--queue))
           (options (agent-shell-mermaid--job-options job))
           (identity (plist-get options :identity))
           (version (gethash identity agent-shell-mermaid--versions)))
      (condition-case err
          (cond
           ((not version)
            (agent-shell-mermaid--start job 'version
                                       (list (plist-get options :command) "--version")))
           ((consp version)
            (pop agent-shell-mermaid--queue)
            (agent-shell-mermaid--fail job (cdr version))
            (agent-shell-mermaid--sync-all))
           (t
            (pop agent-shell-mermaid--queue)
            (let* ((directory (agent-shell-mermaid--cache-dir))
                   (file (expand-file-name
                          (concat (secure-hash 'sha256
                                               (concat (agent-shell-mermaid--job-key job)
                                                       "|" version)) ".png")
                          directory)))
              (setf (agent-shell-mermaid--job-file job) file)
              (if (agent-shell-mermaid--valid-image-p file)
                  (progn
                    (setf (agent-shell-mermaid--job-state job) 'ready)
                    (agent-shell-mermaid--sync-all))
                (let ((output (make-temp-file (expand-file-name ".render-" directory)
                                              nil ".png")))
                  (agent-shell-mermaid--start
                   job 'render
                   (list (plist-get options :command) "-i" "-" "-o" output
                         "-t" (plist-get options :theme) "-b" "transparent"
                         "--scale" (number-to-string (or (plist-get options :scale) 2)) "-q")
                   output))))))
        (error
         (setq agent-shell-mermaid--queue (delq job agent-shell-mermaid--queue))
         (agent-shell-mermaid--fail job (error-message-string err))
         (agent-shell-mermaid--sync-all))))))

(defun agent-shell-mermaid--start (job kind command &optional output)
  "Run COMMAND asynchronously for JOB, of KIND, writing OUTPUT."
  (let ((default-directory (agent-shell-mermaid--cache-dir))
        (process-environment (copy-sequence process-environment))
        (buffer (generate-new-buffer " *agent-shell-mermaid-process*")))
    (when-let* ((browser (plist-get (agent-shell-mermaid--job-options job) :browser)))
      (setenv "PUPPETEER_EXECUTABLE_PATH" browser))
    (condition-case err
        (let ((process (make-process
                        :name "agent-shell-mermaid" :buffer buffer
                        :command command :connection-type 'pipe
                        :coding 'utf-8-unix :noquery t
                        :sentinel #'agent-shell-mermaid--sentinel)))
          (setq agent-shell-mermaid--process process)
          (process-put process 'job job)
          (process-put process 'kind kind)
          (process-put process 'output output)
          (process-put process 'timeout
                       (run-at-time agent-shell-mermaid-timeout nil
                                    #'agent-shell-mermaid--stop process
                                    "Mermaid CLI timed out"))
          (when (eq kind 'render)
            (setf (agent-shell-mermaid--job-state job) 'running)
            (process-send-string process (agent-shell-mermaid--job-body job)))
          (process-send-eof process)
          (agent-shell-mermaid--sync-all))
      (error
       (when (and (processp agent-shell-mermaid--process)
                  (eq (process-buffer agent-shell-mermaid--process) buffer))
         (agent-shell-mermaid--stop agent-shell-mermaid--process
                                    (error-message-string err)))
       (when (buffer-live-p buffer)
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (when (and output (file-exists-p output)) (delete-file output))
       (signal (car err) (cdr err))))))

(defun agent-shell-mermaid--descendants (process)
  "Snapshot PROCESS's descendants and their start times for safe cleanup."
  (ignore-errors
    (let ((attributes (mapcar (lambda (pid) (cons pid (process-attributes pid)))
                              (list-system-processes)))
          (parents (list (process-id process)))
          children)
      (while parents
        (let ((parent (pop parents)))
          (dolist (entry attributes)
            (when (eql (alist-get 'ppid (cdr entry)) parent)
              (push (car entry) parents)
              (push (cons (car entry) (alist-get 'start (cdr entry))) children)))))
      children)))

(defun agent-shell-mermaid--stop (process reason)
  "Stop owned PROCESS and browser children, recording REASON."
  (when (eq process agent-shell-mermaid--process)
    (let ((children (agent-shell-mermaid--descendants process)))
      (process-put process 'problem reason)
      (ignore-errors (interrupt-process process))
      ;; Puppeteer normally closes its browser on SIGINT.  Also terminate
      ;; captured descendants in case Node or the browser is unresponsive.
      ;; Check start times so a recycled PID can never target another app.
      (dolist (child children)
        (when (and (cdr child)
                   (equal (cdr child) (alist-get 'start (process-attributes (car child)))))
          (ignore-errors (signal-process (car child) 'SIGKILL))))
      (when (process-live-p process) (delete-process process))
      (agent-shell-mermaid--sentinel process "stopped"))))

(defun agent-shell-mermaid--sentinel (process _event)
  "Finish PROCESS, preserve diagnostics and continue the render queue."
  (when (and (memq (process-status process) '(exit signal closed failed))
             (not (process-get process 'finished)))
    (process-put process 'finished t)
    (when-let* ((timer (process-get process 'timeout))) (cancel-timer timer))
    (let* ((job (process-get process 'job))
           (kind (process-get process 'kind))
           (output (process-get process 'output))
           (buffer (process-buffer process))
           (text (when (buffer-live-p buffer)
                   (with-current-buffer buffer (string-trim (buffer-string)))))
           (problem (or (process-get process 'problem)
                        (unless (zerop (process-exit-status process))
                          (if (string-empty-p (or text ""))
                              "Mermaid CLI failed; check its browser configuration"
                            text)))))
      (unwind-protect
          (condition-case err
              (if (eq kind 'version)
                  (let ((identity (plist-get (agent-shell-mermaid--job-options job) :identity)))
                    (when (and (not problem)
                               (not (string-match-p "\\`[0-9]+\\.[0-9]+" (or text ""))))
                      (setq problem "Mermaid CLI returned an invalid version"))
                    (when agent-shell-mermaid-mode
                      (puthash identity (if problem (cons 'error problem) text)
                               agent-shell-mermaid--versions)))
                (when (and (not problem)
                           (not (and output (agent-shell-mermaid--valid-image-p output))))
                  (setq problem "Mermaid CLI did not produce a valid PNG"))
                (when (and (not problem)
                           (plist-get (agent-shell-mermaid--job-options job) :max-pixels))
                  (let* ((options (agent-shell-mermaid--job-options job))
                         (size (agent-shell-mermaid--png-dimensions output)))
                    (unless (and size
                                 (<= (max (car size) (cdr size)) (plist-get options :max-dimension))
                                 (<= (* (car size) (cdr size)) (plist-get options :max-pixels)))
                      (setq problem "Higher-resolution Mermaid image exceeds the configured pixel limits"))))
                (cond
                 ((not agent-shell-mermaid-mode)
                  (setf (agent-shell-mermaid--job-state job) 'cancelled))
                 (problem (agent-shell-mermaid--fail job problem))
                 (t
                  (rename-file output (agent-shell-mermaid--job-file job) t)
                  (set-file-modes (agent-shell-mermaid--job-file job) #o600)
                  (setf (agent-shell-mermaid--job-state job) 'ready))))
            (error (agent-shell-mermaid--fail job (error-message-string err))))
        (when (and output (file-exists-p output)) (delete-file output))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))
        (when (eq process agent-shell-mermaid--process)
          (setq agent-shell-mermaid--process nil)))
      (when agent-shell-mermaid-mode
        (agent-shell-mermaid--sync-all)
        (agent-shell-mermaid--pump)))))

(defun agent-shell-mermaid--restore-presentation (start end block)
  "Restore original presentation on START..END from BLOCK's snapshot."
  (let ((original (agent-shell-mermaid--block-original block)))
    (dolist (property agent-shell-mermaid--presentation-properties)
      (remove-text-properties start end (list property nil))
      (let ((pos 0))
        (while (< pos (length original))
          (let ((next (next-single-property-change pos property original (length original)))
                (value (get-text-property pos property original)))
            (when value
              (put-text-property (+ start pos) (min end (+ start next)) property value))
            (setq pos next)))))))

(defun agent-shell-mermaid--image (file)
  "Create a window-relative preview of FILE, or nil on a text display."
  (when (and (display-graphic-p) (image-type-available-p 'png))
    (let ((width (when-let* ((window (get-buffer-window (current-buffer) t)))
                   (window-body-width window t))))
      (create-image file 'png nil :max-width
                    (max 1 (round (* agent-shell-mermaid-width-ratio
                                     (or width (frame-pixel-width)))))))))

(defun agent-shell-mermaid--fenced-layout (source body)
  "Return (HEADER-END BODY-START BODY-END FOOTER-START) in SOURCE.
Locate the actual opening fence: Agent Shell's parsed range can include
preceding blank lines, so its first newline is not necessarily the fence."
  (let ((case-fold-search t))
    (when (string-match "^\\([ \t]*`\\{3,\\}[ \t]*mermaid[^\n]*\\)\n" source)
      (let* ((header-end (match-end 1))
             (body-start (match-end 0))
             (body-end (+ body-start (length body))))
        (when (and (<= body-end (length source))
                   (equal body (substring-no-properties source body-start body-end))
                   (string-match-p "\\`\n[ \t]*`\\{3,\\}[ \t\r]*\n?\\'"
                                   (substring-no-properties source body-end)))
          (list header-end body-start body-end (1+ body-end)))))))

(defun agent-shell-mermaid--repair-layout (block)
  "Repair BLOCK's old raw-fence offsets, returning non-nil when changed."
  (when (agent-shell-mermaid--block-footer-start block)
    (when-let* ((layout (agent-shell-mermaid--fenced-layout
                        (agent-shell-mermaid--block-original block)
                        (agent-shell-mermaid--job-body (agent-shell-mermaid--block-job block)))))
      (unless (equal layout (list (agent-shell-mermaid--block-header-end block)
                                 (agent-shell-mermaid--block-body-start block)
                                 (agent-shell-mermaid--block-body-end block)
                                 (agent-shell-mermaid--block-footer-start block)))
        (setf (agent-shell-mermaid--block-header-end block) (nth 0 layout)
              (agent-shell-mermaid--block-body-start block) (nth 1 layout)
              (agent-shell-mermaid--block-body-end block) (nth 2 layout)
              (agent-shell-mermaid--block-footer-start block) (nth 3 layout))
        t))))

(defun agent-shell-mermaid--paint-header (start block state image)
  "Update BLOCK's controls at START for STATE and displayed IMAGE."
  (let* ((header-end (agent-shell-mermaid--block-header-end block))
         (prefix (substring-no-properties (agent-shell-mermaid--block-original block) 0 header-end))
         (header-start (or (string-match "[^\n]*\\'" prefix) 0))
         (label
          (pcase state
           ('ready
            (concat "Mermaid · "
                    (if image "Show source" "Show diagram") " · "
                    (propertize "Open diagram"
                                'agent-shell-mermaid-action 'open
                                'mouse-face 'highlight
                                'help-echo "Open in an image buffer; +/- to zoom")))
           ('failed "Mermaid · Render failed · Retry")
           (_ "Mermaid · Rendering…"))))
    (with-silent-modifications
      (add-text-properties
       (+ start header-start) (+ start header-end)
       (list 'display (propertize label 'face 'agent-shell-markdown-source-block-language
                                 'keymap agent-shell-mermaid--keymap 'pointer 'hand)
             'keymap agent-shell-mermaid--keymap 'mouse-face 'highlight 'pointer 'hand
             'help-echo (or (agent-shell-mermaid--job-error (agent-shell-mermaid--block-job block))
                            "RET: toggle source; o: open diagram in an image buffer"))))))

(defun agent-shell-mermaid--refresh-controls ()
  "Repair and refresh existing previews without resetting inline zoom."
  (maphash
   (lambda (buffer _)
     (when (buffer-live-p buffer)
       (with-current-buffer buffer
         (agent-shell-mermaid--spans
          (lambda (start end block)
            (agent-shell-mermaid--paint start end block t))))))
   agent-shell-mermaid--buffers))

(defun agent-shell-mermaid--paint (start end block &optional force)
  "Update BLOCK's presentation on START..END, optionally with FORCE."
  (let* ((job (agent-shell-mermaid--block-job block))
         (state (agent-shell-mermaid--job-state job))
         (old-body-start (+ start (agent-shell-mermaid--block-body-start block)))
         (old-image (get-text-property old-body-start 'display))
         (old-ratio (get-text-property old-body-start 'agent-shell-markdown-image-width-ratio))
         (old-width (get-text-property old-body-start 'agent-shell-markdown-image-window-width))
         (repaired (agent-shell-mermaid--repair-layout block)))
    (when (and (equal (buffer-substring-no-properties start end)
                      (substring-no-properties (agent-shell-mermaid--block-original block)))
               (or force repaired (not (eq state (get-text-property start 'agent-shell-mermaid-state)))))
      (let* ((source-visible (get-text-property start 'agent-shell-mermaid-source-visible))
             (body-start (+ start (agent-shell-mermaid--block-body-start block)))
             (body-end (+ start (agent-shell-mermaid--block-body-end block)))
             (image (when (and (eq state 'ready) (not source-visible))
                      (condition-case err
                          (if (and (eq (car-safe old-image) 'image)
                                   (equal (image-property old-image :file) (agent-shell-mermaid--job-file job)))
                              old-image
                            (agent-shell-mermaid--image (agent-shell-mermaid--job-file job)))
                        (error
                         (agent-shell-mermaid--fail job (error-message-string err))
                         (setq state 'failed)
                         nil))))
             (agent-shell-mermaid--changing t))
        (with-silent-modifications
          (agent-shell-mermaid--restore-presentation start end block)
          (add-text-properties
           start end
           (list 'agent-shell-markdown-frozen t
                 'agent-shell-markdown-source ""
                 'agent-shell-non-trimmable t
                 'agent-shell-mermaid-state state
                 'rear-nonsticky t))
          ;; Like Agent Shell's native code panels, the diagram/body owns
          ;; the source and the control/header is chrome.  Selecting just
          ;; the image therefore also reconstructs a complete fenced block.
          (put-text-property body-start body-end 'agent-shell-markdown-source
                             (agent-shell-mermaid--block-source block))
          (agent-shell-mermaid--paint-header start block state image)
          (when (agent-shell-mermaid--block-footer-start block)
            (put-text-property (+ start (agent-shell-mermaid--block-footer-start block))
                               end 'display ""))
          (when image
            (add-text-properties
             body-start body-end
             (list 'display image 'keymap agent-shell-mermaid--keymap 'pointer 'hand
                   'help-echo "RET or mouse-1: show source; o: open diagram in an image buffer"
                   'agent-shell-markdown-image-width-ratio
                   (if (eq image old-image) old-ratio agent-shell-mermaid-width-ratio)
                   'agent-shell-markdown-image-window-width
                   (or old-width
                       (when-let* ((window (get-buffer-window (current-buffer) t)))
                         (window-body-width window t)))))))))))

(defun agent-shell-mermaid--spans (function)
  "Call FUNCTION for every preview span in the current buffer."
  (save-excursion
    (save-restriction
      (widen)
      (let ((pos (point-min)))
        (while (< pos (point-max))
          (let* ((block (get-text-property pos 'agent-shell-mermaid-block))
                 (next (next-single-property-change pos 'agent-shell-mermaid-block
                                                    nil (point-max))))
            (when block
              (if (equal (buffer-substring-no-properties pos next)
                         (substring-no-properties (agent-shell-mermaid--block-original block)))
                  (funcall function pos next block)
                ;; An edited/replaced span must never display an old result
                ;; or reconstruct the previous source from stale properties.
                (with-silent-modifications
                  (remove-list-of-text-properties
                   pos next
                   (append agent-shell-mermaid--presentation-properties
                           '(agent-shell-mermaid-block agent-shell-mermaid-state
                             agent-shell-mermaid-source-visible))))))
            (setq pos next)))))))

(defun agent-shell-mermaid--sync-all ()
  "Update live previews, including any copies made into viewports."
  (maphash (lambda (buffer _)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (agent-shell-mermaid--spans #'agent-shell-mermaid--paint))))
           agent-shell-mermaid--buffers)
  (agent-shell-mermaid--finish-viewer-requests))

(defun agent-shell-mermaid--attach (start end source body header-end body-start body-end
                                        &optional footer-start)
  "Attach a preview to START..END, preserving SOURCE, BODY and layout offsets."
  (let ((block (agent-shell-mermaid--make-block
                :original (buffer-substring start end) :source source
                :header-end header-end :body-start body-start :body-end body-end
                :footer-start footer-start :job (agent-shell-mermaid--job body))))
    (puthash (current-buffer) t agent-shell-mermaid--buffers)
    (with-silent-modifications
      (put-text-property start end 'agent-shell-mermaid-block block))
    (agent-shell-mermaid--paint start end block t)))

(defun agent-shell-mermaid--render (context)
  "Claim complete Mermaid blocks in Agent Shell's renderer CONTEXT."
  (when agent-shell-mermaid-mode
    (dolist (descriptor (alist-get :source-blocks context))
      (when (and (equal (alist-get :language descriptor) "mermaid")
                 (alist-get :complete descriptor))
        (let* ((range (alist-get :block descriptor))
               (start (marker-position (alist-get :start range)))
               (end (marker-position (alist-get :end range)))
               (body (alist-get :body descriptor)))
          (unless (or (get-text-property start 'agent-shell-markdown-frozen)
                      (string-empty-p body))
            (let* ((source (buffer-substring-no-properties start end))
                   (layout (agent-shell-mermaid--fenced-layout source body)))
              (when layout
                (agent-shell-mermaid--attach
                 start end source body (nth 0 layout) (nth 1 layout) (nth 2 layout)
                 (nth 3 layout))))))))
    (agent-shell-mermaid--pump))
  nil)

(defun agent-shell-mermaid--backfill ()
  "Adopt already-styled Mermaid blocks without rewriting transcript text."
  (save-excursion
    (goto-char (point-min))
    (let (match)
      (while (setq match (text-property-search-forward
                          'agent-shell-markdown-source-block-body t t))
        (let* ((body-start (prop-match-beginning match))
               (body-end (prop-match-end match))
               (source (get-text-property body-start 'agent-shell-markdown-source)))
          (when (and (not (get-text-property body-start 'agent-shell-mermaid-block))
                     (stringp source)
                     (let ((case-fold-search t))
                       (string-match-p "\\`[ \t]*`\\{3,\\}[ \t]*mermaid[ \t]*\n" source)))
            (save-excursion
              (goto-char body-start)
              (when-let* ((label (text-property-search-backward
                                 'agent-shell-markdown-source-block-copy t t)))
                (goto-char (prop-match-beginning label))
                (let ((start (line-beginning-position))
                      (header-end (line-end-position)))
                  ;; Validate the whole candidate.  Adjacent native panels
                  ;; share some properties, so don't infer their boundaries.
                  (when (equal source (agent-shell-markdown-reconstruct start body-end))
                    (agent-shell-mermaid--attach
                     start body-end source
                     (buffer-substring-no-properties body-start body-end)
                     (- header-end start) (- body-start start) (- body-end start))))))))))))

(defun agent-shell-mermaid--managed-buffer-p ()
  "Whether this buffer is a shell or a read-only shell viewport."
  (derived-mode-p 'agent-shell-mode 'agent-shell-viewport-view-mode))

(defun agent-shell-mermaid--scan (buffer)
  "Reconcile BUFFER's loaded history and copied previews."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq agent-shell-mermaid--scan-timer nil)
      (when (and agent-shell-mermaid-mode (agent-shell-mermaid--managed-buffer-p))
        (puthash buffer t agent-shell-mermaid--buffers)
        (save-restriction
          (widen)
          (agent-shell-mermaid--backfill)
          (agent-shell-mermaid--spans #'agent-shell-mermaid--paint))
        (agent-shell-mermaid--pump)))))

(defun agent-shell-mermaid--schedule-scan (&rest _)
  "Schedule an incremental reconciliation of this managed buffer."
  (unless (or agent-shell-mermaid--changing agent-shell-mermaid--scan-timer)
    (setq agent-shell-mermaid--scan-timer
          (run-with-idle-timer 0 nil #'agent-shell-mermaid--scan (current-buffer)))))

(defun agent-shell-mermaid--after-change (start end _old-length)
  "Notice preview copies inserted between START and END, not prompt edits."
  (when (and (< start end)
             (text-property-not-all start end 'agent-shell-mermaid-block nil))
    (agent-shell-mermaid--schedule-scan)))

(defun agent-shell-mermaid--setup ()
  "Watch a shell or view-mode viewport without touching its session."
  (when (and agent-shell-mermaid-mode (agent-shell-mermaid--managed-buffer-p))
    (puthash (current-buffer) t agent-shell-mermaid--buffers)
    (add-hook 'after-change-functions #'agent-shell-mermaid--after-change nil t)
    (add-hook 'kill-buffer-hook #'agent-shell-mermaid--cleanup-buffer nil t)
    (add-hook 'change-major-mode-hook #'agent-shell-mermaid--cleanup-buffer nil t)
    (agent-shell-mermaid--schedule-scan)))

(defun agent-shell-mermaid--cleanup-buffer ()
  "Stop observing this buffer when it is killed or leaves view mode."
  (when agent-shell-mermaid--scan-timer
    (cancel-timer agent-shell-mermaid--scan-timer)
    (setq agent-shell-mermaid--scan-timer nil))
  (remove-hook 'after-change-functions #'agent-shell-mermaid--after-change t)
  (remove-hook 'kill-buffer-hook #'agent-shell-mermaid--cleanup-buffer t)
  (remove-hook 'change-major-mode-hook #'agent-shell-mermaid--cleanup-buffer t)
  (remhash (current-buffer) agent-shell-mermaid--buffers))

(defun agent-shell-mermaid--at-point ()
  "Return (START END BLOCK) for the preview at point, or signal an error."
  (let* ((pos (point))
         (block (get-text-property pos 'agent-shell-mermaid-block)))
    (unless block (user-error "No Mermaid preview at point"))
    (list (or (previous-single-property-change (1+ pos) 'agent-shell-mermaid-block)
              (point-min))
          (or (next-single-property-change pos 'agent-shell-mermaid-block)
              (point-max))
          block)))

(defun agent-shell-mermaid-toggle-source ()
  "Toggle source for the Mermaid preview at point."
  (interactive)
  (pcase-let ((`(,start ,end ,block) (agent-shell-mermaid--at-point)))
    (with-silent-modifications
      (put-text-property start end 'agent-shell-mermaid-source-visible
                         (not (get-text-property start 'agent-shell-mermaid-source-visible))))
    (agent-shell-mermaid--paint start end block t)))

(defun agent-shell-mermaid--viewer-header (&optional problem)
  "Describe this viewer's rendered resolution, pending work or PROBLEM."
  (setq-local header-line-format
              (format " Mermaid · %gx render%s · R: sharper · +/-: zoom · s w: fit · q: return"
                      (or (and agent-shell-mermaid--viewer-job
                               (plist-get (agent-shell-mermaid--job-options
                                           agent-shell-mermaid--viewer-job) :scale)) 2)
                      (cond (problem " · sharper render failed")
                            (agent-shell-mermaid--viewer-pending-job
                             (format " · rendering %gx…"
                                     (or (plist-get (agent-shell-mermaid--job-options
                                                     agent-shell-mermaid--viewer-pending-job) :scale) 2)))
                            (t "")))))

(defun agent-shell-mermaid--viewer-buffer (job base requested-scale)
  "Prepare JOB's image buffer, retaining BASE and REQUESTED-SCALE for upgrades."
  (require 'image-mode)
  (let ((buffer (find-file-noselect (agent-shell-mermaid--job-file job))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'image-mode) (image-mode))
      (use-local-map (copy-keymap (current-local-map)))
      (local-set-key (kbd "+") #'image-increase-size)
      (local-set-key (kbd "-") #'image-decrease-size)
      ;; Lowercase r belongs to the transient native image zoom/rotate map.
      (local-set-key (kbd "R") #'agent-shell-mermaid-render-higher-resolution)
      (setq-local agent-shell-mermaid--viewer-base-job base
                  agent-shell-mermaid--viewer-job job
                  agent-shell-mermaid--viewer-requested-scale requested-scale
                  agent-shell-mermaid--viewer-pending-job nil)
      (agent-shell-mermaid--viewer-header))
    buffer))

(defun agent-shell-mermaid--viewer-render-job (base requested-scale)
  "Request a sharper render of BASE, bounding REQUESTED-SCALE before launch."
  (unless (and (numberp requested-scale) (> requested-scale 0)
               (> agent-shell-mermaid-max-image-dimension 0)
               (> agent-shell-mermaid-max-image-pixels 0))
    (user-error "Mermaid render scale and pixel limits must be positive"))
  (let* ((size (or (agent-shell-mermaid--png-dimensions (agent-shell-mermaid--job-file base))
                   (user-error "Cannot read diagram dimensions; retry the inline preview")))
         (base-scale (or (plist-get (agent-shell-mermaid--job-options base) :scale) 2))
         (limit (* base-scale
                   (min (/ (float agent-shell-mermaid-max-image-dimension) (max (car size) (cdr size)))
                        (sqrt (/ (float agent-shell-mermaid-max-image-pixels)
                                 (* (car size) (cdr size)))))))
         ;; A little headroom covers screenshot rounding at fractional scales.
         (scale (if (< limit requested-scale) (* limit 0.99) requested-scale)))
    (when (< scale requested-scale)
      (message "Mermaid render capped at %.2gx by image pixel limits" (max base-scale scale)))
    (if (<= scale base-scale)
        base
      (let ((agent-shell-mermaid-theme (or (plist-get (agent-shell-mermaid--job-options base) :theme)
                                          agent-shell-mermaid-theme)))
        (agent-shell-mermaid--job (agent-shell-mermaid--job-body base) t scale)))))

(defun agent-shell-mermaid--request-viewer (base scale &optional current)
  "Show BASE or CURRENT while requesting a sharper image at SCALE."
  (unless agent-shell-mermaid-mode
    (user-error "Enable agent-shell-mermaid-mode before requesting a sharper image"))
  (unless (display-images-p)
    (user-error "Opening a Mermaid image requires a graphical display"))
  (let* ((job (agent-shell-mermaid--viewer-render-job base scale))
         (ready (eq (agent-shell-mermaid--job-state job) 'ready))
         (buffer (agent-shell-mermaid--viewer-buffer (if ready job (or current base)) base scale)))
    (pop-to-buffer buffer)
    (unless ready
      (with-current-buffer buffer
        (setq agent-shell-mermaid--viewer-pending-job job)
        (agent-shell-mermaid--viewer-header (agent-shell-mermaid--job-error job)))
      (when-let* ((window (get-buffer-window buffer t))
                  ((memq (agent-shell-mermaid--job-state job) '(queued running))))
        (let ((token (make-symbol "mermaid-viewer")))
          (set-window-parameter window 'agent-shell-mermaid-request token)
          (setq agent-shell-mermaid--viewer-requests
                (cl-delete-if (lambda (request) (eq (plist-get request :window) window))
                              agent-shell-mermaid--viewer-requests))
          (push (list :window window :buffer buffer :job job :base base :scale scale :token token)
                agent-shell-mermaid--viewer-requests))))
    (agent-shell-mermaid--pump)
    buffer))

(defun agent-shell-mermaid--finish-viewer-requests ()
  "Upgrade only windows still showing their requested image, without focus changes."
  (setq agent-shell-mermaid--viewer-requests
        (cl-delete-if
         (lambda (request)
           (let* ((window (plist-get request :window))
                  (old (plist-get request :buffer))
                  (job (plist-get request :job))
                  (state (agent-shell-mermaid--job-state job))
                  (valid (and (window-live-p window) (buffer-live-p old)
                              (eq (window-buffer window) old)
                              (with-current-buffer old (derived-mode-p 'image-mode))
                              (eq (window-parameter window 'agent-shell-mermaid-request)
                                  (plist-get request :token)))))
             (cond
              ((not valid)
               (when (and (window-live-p window)
                          (eq (window-parameter window 'agent-shell-mermaid-request)
                              (plist-get request :token)))
                 (set-window-parameter window 'agent-shell-mermaid-request nil))
               t)
              ((memq state '(queued running)) nil)
              (t
               (set-window-parameter window 'agent-shell-mermaid-request nil)
               (condition-case err
                   (if (not (eq state 'ready))
                       (with-current-buffer old
                         (setq agent-shell-mermaid--viewer-pending-job nil)
                         (agent-shell-mermaid--viewer-header (agent-shell-mermaid--job-error job)))
                     (let* ((buffer (agent-shell-mermaid--viewer-buffer
                                     job (plist-get request :base) (plist-get request :scale)))
                            (old-size (with-current-buffer old
                                        (image-size (image-get-display-property) t)))
                            (new-size (agent-shell-mermaid--png-dimensions
                                       (agent-shell-mermaid--job-file job)))
                            (hscroll (window-hscroll window))
                            (vscroll (window-vscroll window t)))
                       (set-window-buffer window buffer)
                       ;; Keep q returning to the original editor/conversation,
                       ;; rather than walking back through intermediate PNGs.
                       (dolist (parameter '(quit-restore quit-restore-prev))
                         (let ((record (window-parameter window parameter)))
                           (when (and (consp record) (eq (nth 3 record) old))
                             (setq record (copy-sequence record))
                             (setf (nth 3 record) buffer)
                             (set-window-parameter window parameter record))))
                       (with-current-buffer buffer
                         (image-transform-set-scale (/ (float (car old-size)) (car new-size))))
                       (set-window-hscroll window hscroll)
                       (set-window-vscroll window vscroll t)
                       (with-current-buffer old
                         (when (eq agent-shell-mermaid--viewer-pending-job job)
                           (setq agent-shell-mermaid--viewer-pending-job nil)
                           (agent-shell-mermaid--viewer-header)))))
                 (error
                  (with-current-buffer old
                    (setq agent-shell-mermaid--viewer-pending-job nil)
                    (agent-shell-mermaid--viewer-header (error-message-string err)))
                  (message "Could not display sharper Mermaid image: %s" (error-message-string err))))
               t))))
         agent-shell-mermaid--viewer-requests)))

(defun agent-shell-mermaid-render-higher-resolution (&optional scale)
  "Re-render this viewer's original Mermaid source at SCALE.
With no prefix, double the requested resolution; R normally requests
scale 8 after opening at scale 4.  A numeric prefix specifies a scale.
Native +/- zoom controls still only resize the displayed image."
  (interactive "P")
  (unless agent-shell-mermaid--viewer-base-job
    (user-error "Not in a Mermaid image viewer; use Open diagram first"))
  (agent-shell-mermaid--request-viewer
   agent-shell-mermaid--viewer-base-job
   (if scale (prefix-numeric-value scale)
     (* 2 (or agent-shell-mermaid--viewer-requested-scale agent-shell-mermaid-viewer-scale)))
   agent-shell-mermaid--viewer-job))

(defun agent-shell-mermaid--adopt-viewers ()
  "Give already-open cached image buffers the higher-resolution command."
  (maphash
   (lambda (_ job)
     (when-let* (((eq (agent-shell-mermaid--job-state job) 'ready))
                 (file (agent-shell-mermaid--job-file job))
                 (buffer (get-file-buffer file)))
       (with-current-buffer buffer
         (when (and (derived-mode-p 'image-mode) (not agent-shell-mermaid--viewer-base-job))
           (agent-shell-mermaid--viewer-buffer job job
                                              (or (plist-get (agent-shell-mermaid--job-options job) :scale) 2))))))
   agent-shell-mermaid--jobs))

(defun agent-shell-mermaid-open (&optional scale)
  "Open a sharper preview, requesting SCALE or `agent-shell-mermaid-viewer-scale'.
The existing image stays visible during rendering.  In the viewer, R
requests another higher-resolution render; +/- zoom, s w fits and q quits."
  (interactive "P")
  (let* ((block (nth 2 (agent-shell-mermaid--at-point)))
         (job (agent-shell-mermaid--block-job block))
         (file (agent-shell-mermaid--job-file job)))
    (unless (eq (agent-shell-mermaid--job-state job) 'ready)
      (user-error "Mermaid diagram is not ready; wait for rendering or use agent-shell-mermaid-retry"))
    (unless (and file (file-readable-p file))
      (user-error "Mermaid image is missing; use agent-shell-mermaid-retry"))
    (agent-shell-mermaid--request-viewer
     job (if scale (prefix-numeric-value scale) agent-shell-mermaid-viewer-scale))))

(defun agent-shell-mermaid-retry ()
  "Retry the Mermaid preview at point using current rendering settings."
  (interactive)
  (pcase-let* ((`(,start ,end ,block) (agent-shell-mermaid--at-point))
              (old-job (agent-shell-mermaid--block-job block))
              (job (agent-shell-mermaid--job (agent-shell-mermaid--job-body old-job) t)))
    (setf (agent-shell-mermaid--block-job block) job)
    (agent-shell-mermaid--paint start end block t)
    (agent-shell-mermaid--pump)))

(defun agent-shell-mermaid--activate ()
  "Toggle this preview, or retry it when rendering failed."
  (interactive)
  (if (eq (agent-shell-mermaid--job-state
           (agent-shell-mermaid--block-job (nth 2 (agent-shell-mermaid--at-point))))
          'failed)
      (agent-shell-mermaid-retry)
    (agent-shell-mermaid-toggle-source)))

(defun agent-shell-mermaid--mouse-activate (event)
  "Activate the source or open control clicked by EVENT."
  (interactive "e")
  (let* ((position (posn-string (event-end event)))
         (action (when position
                   (get-text-property (cdr position) 'agent-shell-mermaid-action
                                      (car position)))))
    (mouse-set-point event)
    (if (eq action 'open)
        (agent-shell-mermaid-open)
      (agent-shell-mermaid--activate))))

;;;###autoload
(define-minor-mode agent-shell-mermaid-mode
  "Automatically preview Mermaid diagrams in all Agent Shell sessions."
  :global t :group 'agent-shell-mermaid
  (if agent-shell-mermaid-mode
      (progn
        (add-hook 'agent-shell-markdown-render-functions #'agent-shell-mermaid--render)
        (add-hook 'agent-shell-mode-hook #'agent-shell-mermaid--setup)
        (add-hook 'agent-shell-viewport-view-mode-hook #'agent-shell-mermaid--setup)
        (dolist (buffer (buffer-list))
          (with-current-buffer buffer
            (when (agent-shell-mermaid--managed-buffer-p)
              (agent-shell-mermaid--setup)))))
    (remove-hook 'agent-shell-markdown-render-functions #'agent-shell-mermaid--render)
    (remove-hook 'agent-shell-mode-hook #'agent-shell-mermaid--setup)
    (remove-hook 'agent-shell-viewport-view-mode-hook #'agent-shell-mermaid--setup)
    (dolist (request agent-shell-mermaid--viewer-requests)
      (let ((window (plist-get request :window)))
        (when (and (window-live-p window)
                   (eq (window-parameter window 'agent-shell-mermaid-request) (plist-get request :token)))
          (set-window-parameter window 'agent-shell-mermaid-request nil)))
      (let ((buffer (plist-get request :buffer)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (when (eq agent-shell-mermaid--viewer-pending-job (plist-get request :job))
              (setq agent-shell-mermaid--viewer-pending-job nil)
              (agent-shell-mermaid--viewer-header "Rendering disabled"))))))
    (setq agent-shell-mermaid--queue nil
          agent-shell-mermaid--viewer-requests nil)
    (when agent-shell-mermaid--process
      (agent-shell-mermaid--stop agent-shell-mermaid--process "Mermaid rendering disabled"))
    (maphash
     (lambda (buffer _)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (when agent-shell-mermaid--scan-timer
             (cancel-timer agent-shell-mermaid--scan-timer)
             (setq agent-shell-mermaid--scan-timer nil))
           (remove-hook 'after-change-functions #'agent-shell-mermaid--after-change t)
           (remove-hook 'kill-buffer-hook #'agent-shell-mermaid--cleanup-buffer t)
           (remove-hook 'change-major-mode-hook #'agent-shell-mermaid--cleanup-buffer t)
           (let ((agent-shell-mermaid--changing t))
             (with-silent-modifications
               (agent-shell-mermaid--spans
                (lambda (start end block)
                  (when (equal (buffer-substring-no-properties start end)
                               (substring-no-properties
                                (agent-shell-mermaid--block-original block)))
                    (agent-shell-mermaid--restore-presentation start end block))
                  (remove-text-properties
                   start end '(agent-shell-mermaid-block nil agent-shell-mermaid-state nil
                               agent-shell-mermaid-source-visible nil)))))))))
     agent-shell-mermaid--buffers)
    (clrhash agent-shell-mermaid--buffers)
    (clrhash agent-shell-mermaid--jobs)))

(defun agent-shell-mermaid-unload-function ()
  "Remove integration hooks and stop owned processes before unloading."
  (agent-shell-mermaid-mode -1)
  nil)

(provide 'agent-shell-mermaid)
;;; agent-shell-mermaid.el ends here
