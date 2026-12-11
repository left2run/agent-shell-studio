;;; agent-shell-studio-ui-tests.el --- Sidebar interaction regressions -*- lexical-binding: t; -*-

(require 'agent-shell-studio-test-helper)

(defmacro agent-shell-studio-ui-test--with-panel (&rest body)
  "Run BODY with a hidden panel and two independently named chat buffers."
  (declare (indent 0) (debug t))
  `(let* ((root (make-temp-file "studio-ui-" t))
          (first-dir (file-name-as-directory (expand-file-name "zulu" root)))
          (second-dir (file-name-as-directory (expand-file-name "alpha" root)))
          (first (wmt--make-shell-buffer "First Agent @ Zulu" first-dir))
          (second (wmt--make-shell-buffer "Second Agent @ Alpha" second-dir))
          (panel (generate-new-buffer " *studio-ui-panel*"))
          (live (list first second))
          (agent-shell-studio-buffer-name (buffer-name panel))
          (agent-shell-studio-global-mode t)
          (agent-shell-studio-collapse-others nil)
          (agent-shell-studio--titles (make-hash-table :test #'equal))
          (agent-shell-studio--project-order (make-hash-table :test #'equal))
          (agent-shell-studio--last-shell (make-hash-table :test #'equal))
          (agent-shell-studio--last-magit (make-hash-table :test #'equal))
          (agent-shell-studio--status-log (make-hash-table :test #'eq))
          (agent-shell-studio--unseen-done (make-hash-table :test #'eq)))
     (unwind-protect
         (save-window-excursion
           (make-directory first-dir)
           (make-directory second-dir)
           (puthash first-dir 1 agent-shell-studio--project-order)
           (puthash second-dir 2 agent-shell-studio--project-order)
           (puthash first-dir "Zulu" agent-shell-studio--titles)
           (puthash second-dir "Alpha" agent-shell-studio--titles)
           (with-current-buffer first
             (setq-local major-mode 'agent-shell-mode agent-shell-studio-agent--label "Nightly invoice"))
           (with-current-buffer second
             (setq-local major-mode 'agent-shell-mode agent-shell-studio-agent--label "Morning notes"))
           (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () live)))
             (with-current-buffer panel
               (agent-shell-studio-mode)
               ,@body)))
       (wmt--kill-shell-buffers (list panel first second))
       (delete-directory root t))))

(ert-deftest agent-shell-studio-ui/jump-sorts-observed-activity ()
  "Across projects, sent prompts and outstanding waits have different orders."
  (agent-shell-studio-ui-test--with-panel
    (let ((first-status "Working") (second-status "Working"))
      (cl-letf (((symbol-function 'agent-shell-studio-agent--get-combined-status)
                 (lambda (buf) (if (eq buf first) first-status second-status))))
        (cl-labels ((sections ()
                      (setq agent-shell-studio-card--entries (agent-shell-studio--entries))
                      (agent-shell-studio--jump-helm-sections (agent-shell-studio--jump-rows)))
                    (targets (section)
                      (mapcar (lambda (r) (or (map-elt r :child) (map-elt r :workspace-id)))
                              (cdr (assoc section (sections))))))
          (with-current-buffer first (agent-shell-studio--record-prompt))
          (with-current-buffer second (agent-shell-studio--record-prompt))
          (should (equal (targets "Working") (list second first)))
          (should (equal (targets "Agent Shells") (list second first)))
          (should (equal (targets "Projects") (list second-dir first-dir)))
          (setq second-status "Ready")
          (sections)
          (setq first-status "Waiting")
          (should (equal (targets "Needs Attention") (list second first)))
          (setq second-status "Working")
          (sections)
          (setq second-status "Waiting")
          (should (equal (targets "Needs Attention") (list first second)))
          ;; A queued turn can start and finish between two sidebar refreshes.
          (with-current-buffer first
            (agent-shell-studio--record-prompt)
            (setq first-status "Ready")
            (agent-shell-studio--record-completion))
          (should (equal (targets "Needs Attention") (list second first))))))))

(ert-deftest agent-shell-studio-ui/clearing-title-follows-provider-in-jump-and-slot ()
  "Clearing a custom title makes the current session title searchable and transient."
  (agent-shell-studio-ui-test--with-panel
    (with-current-buffer first
      (setq-local agent-shell--state '((:session . ((:id . "chat") (:title . "  Fix\nlogin  ")))
                                       (:agent-config . ((:identifier . codex))))))
    (agent-shell-studio--select first-dir first t)
    (agent-shell-studio-rename "  ")
    (let ((candidate (seq-find (lambda (r) (eq first (cddr r))) (agent-shell-studio--jump-candidates))))
      (should (string-match-p "Fix login" (car candidate)))
      (should-not (plist-member (agent-shell-studio-state--serialize-agent-shell first) :label)))
    ;; A spaces-only local label leaves the agent's title visible.
    (with-current-buffer first (setq-local agent-shell-studio-agent--label "   "))
    (should-not (plist-member (agent-shell-studio-state--serialize-agent-shell first) :label))))

(defun agent-shell-studio-ui-test--matches (table input)
  "Return the keys actually displayed by stock completion for TABLE and INPUT."
  (save-window-excursion
    (with-temp-buffer
      (insert input)
      (let ((minibuffer-completion-table table)
            (minibuffer-completion-predicate nil)
            (completions-format 'one-column)
            (completions-sort 'alphabetical))
        (minibuffer-completion-help (point-min) (point-max)))
      (when-let* ((window (get-buffer-window "*Completions*")))
        (with-current-buffer (window-buffer window)
          (goto-char (point-min))
          (let (keys)
            (while-let ((hit (text-property-search-forward 'completion--string)))
              (push (prop-match-value hit) keys))
            (nreverse keys)))))))

(ert-deftest agent-shell-studio-ui/stock-search-and-display-order ()
  "A renamed workspace remains searchable by its path, label and child status."
  (agent-shell-studio-ui-test--with-panel
    (let ((agent-shell-studio-jump-use-helm nil)
          (completion-styles '(basic partial-completion emacs22))
          (completion-ignore-case t))
      (dolist (grouped '(nil t))
        (let ((agent-shell-studio-jump-split-by-type grouped))
          (cl-letf (((symbol-function 'agent-shell-studio-agent--get-combined-status)
                     (lambda (_) (propertize "Ready" 'face 'success)))
                    ((symbol-function 'completing-read)
                     (lambda (_prompt table &rest _)
                       (let ((all (agent-shell-studio-ui-test--matches table "")))
                         (should (equal (mapcar (lambda (s)
                                                  (cond ((string-match-p "invoice" s) 'invoice)
                                                        ((string-match-p "notes" s) 'notes)
                                                        ((string-match-p "Zulu" s) 'zulu)
                                                        ((string-match-p "Alpha" s) 'alpha)))
                                                all)
                                        (if grouped '(zulu alpha invoice notes)
                                          '(zulu invoice alpha notes))))
                         (should (equal (agent-shell-studio-ui-test--matches table "voic")
                                        (list (seq-find (lambda (s) (string-match-p "invoice" s)) all))))
                         (should (= 2 (length (agent-shell-studio-ui-test--matches table "ead"))))
                         (should (= 2 (length (agent-shell-studio-ui-test--matches table first-dir))))
                         (let ((unique (completion-try-completion "voic" table nil 4)))
                           (should (consp unique))
                           (should (test-completion (car unique) table))
                           (should (string-match-p "invoice" (car unique)))))
                       nil)))
            (agent-shell-studio-jump)))))))

(ert-deftest agent-shell-studio-ui/helm-search-path-keeps-rendered-label ()
  "Helm can match a hidden path without adding it to the highlighted table."
  (skip-unless (featurep 'helm))
  (agent-shell-studio-ui-test--with-panel
    (let ((agent-shell-studio-jump-use-helm t)
          (agent-shell-studio-jump-split-by-type nil))
      (cl-letf (((symbol-function 'helm)
                 (lambda (&rest args)
                   (let* ((source (car (plist-get args :sources)))
                          (helm-pattern first-dir)
                          (matches (helm-match-from-candidates
                                    (alist-get 'candidates source) (helm-match-functions source)
                                    (alist-get 'match-part source) 10 source)))
                     (should (equal (mapcar #'cdr matches) (list (list first-dir) (cons first-dir first))))
                     (dolist (match matches)
                       (should (equal (car match)
                                      (car (helm-fuzzy-default-highlight-match match helm-pattern)))))))))
        (agent-shell-studio-jump)))))

(ert-deftest agent-shell-studio-ui/helm-fits-visible-columns-and-searches-hidden-text ()
  "Similar titles stay distinct on one line and their hidden ends select the right chat."
  (skip-unless (featurep 'helm))
  (agent-shell-studio-ui-test--with-panel
    (let ((agent-shell-studio-jump-split-by-type nil)
          (title "Investigate the long-running authentication service failure on ")
          checked)
      (with-current-buffer first (setq-local agent-shell-studio-agent--label (concat title "production")))
      (with-current-buffer second
        (setq-local default-directory first-dir
                    agent-shell-studio-agent--label (concat title "staging")))
      (cl-letf (((symbol-function 'helm-read-from-minibuffer)
                 (lambda (&rest _)
                   (let ((win (helm-window)))
                     (set-window-margins win 0 (max 0 (- (window-body-width win) 34)))
                     (helm-update)
                     (with-current-buffer (window-buffer win)
                       (goto-char (point-min))
                       (let (labels)
                         (while (not (eobp))
                           (when (get-text-property (point) 'helm-realvalue)
                             (let ((label (buffer-substring (point) (line-end-position))))
                               (should (<= (agent-shell-studio--string-cols label) (window-body-width win)))
                               (should-not (string-match-p "production\\|staging" label))
                               (push (substring-no-properties label) labels)))
                           (forward-line))
                         (should (= (length labels) 3))
                         (should (= (length (delete-dups labels)) 3))))
                     (setq helm-pattern "staging")
                     (helm-update)
                     (should (equal (helm-get-selection) (cons first-dir second)))
                     (setq checked t))
                   (signal 'quit nil))))
        (condition-case nil
            (agent-shell-studio-jump)
          (quit nil)))
      (should checked))))

(ert-deftest agent-shell-studio-ui/hidden-jump-recollects ()
  "Both pickers see a newly opened workspace instead of a cached dead child."
  (agent-shell-studio-ui-test--with-panel
    (setq live (list first))
    (agent-shell-studio-refresh)
    (should-not (get-buffer-window panel t))
    (should-not agent-shell-studio--refresh-timer)
    (kill-buffer first)
    (setq live (list second))
    (let ((stale agent-shell-studio-card--entries))
      (dolist (use-helm (if (featurep 'helm) '(nil t) '(nil)))
        (setq agent-shell-studio-card--entries stale)
        (let ((agent-shell-studio-jump-use-helm use-helm)
              (agent-shell-studio-jump-split-by-type nil))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt table &rest _)
                       (let ((matches (all-completions "" table)))
                         (should (= 2 (length matches)))
                         (should (seq-every-p (lambda (s) (string-match-p "Alpha" s)) matches)))
                       nil))
                    ((symbol-function 'helm)
                     (lambda (&rest args)
                       (should (equal (mapcar #'cdr (alist-get 'candidates
                                                               (car (plist-get args :sources))))
                                      (list (list second-dir) (cons second-dir second)))))))
            (agent-shell-studio-jump)))))
    (should-not agent-shell-studio--refresh-timer)))

(ert-deftest agent-shell-studio-ui/jump-validates-at-activation ()
  "A deleted card or child, or a live child moved to another card, is rejected."
  (agent-shell-studio-ui-test--with-panel
    (let ((agent-shell-studio-jump-split-by-type nil))
      (dolist (use-helm (if (featurep 'helm) '(nil t) '(nil)))
        (dolist (change '(kill move remove-card))
          (let* ((target (wmt--make-shell-buffer "Race Agent @ Zulu" first-dir))
                 (agent-shell-studio-jump-use-helm use-helm)
                 (mutate (lambda ()
                           (pcase change
                             ('kill (kill-buffer target))
                             ('move (with-current-buffer target (setq default-directory second-dir)))
                             ('remove-card (setq live (list second)))))))
            (unwind-protect
                (progn
                  (setq live (list target second))
                  (agent-shell-studio-refresh)
                  (cl-letf (((symbol-function 'completing-read)
                             (lambda (_prompt table &rest _)
                               (prog1 (seq-find (lambda (s)
                                                  (if (eq change 'remove-card)
                                                      (and (string-prefix-p "Zulu" s)
                                                           (not (string-match-p "Race" s)))
                                                    (string-match-p "Race" s)))
                                                (all-completions "" table))
                                 (funcall mutate))))
                            ((symbol-function 'helm)
                             (lambda (&rest args)
                               (let* ((source (car (plist-get args :sources)))
                                      (action (alist-get 'action source)))
                                 (funcall mutate)
                                 (funcall action (cons first-dir (unless (eq change 'remove-card) target))))))
                            ((symbol-function 'agent-shell-studio--select)
                             (lambda (&rest _) (ert-fail "Activated a disappeared target"))))
                    (should-error (agent-shell-studio-jump) :type 'user-error)))
              (when (buffer-live-p target) (kill-buffer target)))))))))

(ert-deftest agent-shell-studio-ui/shared-agent-point-belongs-to-browsed-card ()
  "With both cards expanded the same child has two independent row ranges."
  (agent-shell-studio-ui-test--with-panel
    (let ((agent-shell-studio-shell-workspaces-functions
           (list (lambda (buf) (and (eq buf first) (list first-dir second-dir))))))
      (agent-shell-studio-refresh)
      (setq agent-shell-studio--navigation-level 'shells)
      (agent-shell-studio--select second-dir first t)
      (should (eq (get-text-property (point) 'agent-shell-studio-shell) first))
      (should (equal (get-text-property (point) 'tabulated-list-id) second-dir))
      (let ((range (agent-shell-studio--navigation-range (agent-shell-studio-card--cards-data))))
        (should (= 3 (1+ (- (cdr range) (car range)))))))))

(ert-deftest agent-shell-studio-ui/workspace-range-covers-both-header-rows ()
  "Browsing workspaces reveals both rows of the target's header."
  (agent-shell-studio-ui-test--with-panel
    (agent-shell-studio-refresh)
    (setq agent-shell-studio--navigation-level nil)
    (agent-shell-studio--select second-dir nil t)
    (let* ((data (agent-shell-studio-card--cards-data))
           (range (agent-shell-studio--navigation-range data))
           (lines (plist-get data :lines)))
      (should (= 2 (1+ (- (cdr range) (car range)))))
      (dolist (index (list (car range) (cdr range)))
        (should (equal (get-text-property 0 'tabulated-list-id (nth index lines))
                       second-dir))))))

(ert-deftest agent-shell-studio-ui/viewport-is-seen ()
  "A visible upstream viewport acknowledges only its own conversation."
  (agent-shell-studio-ui-test--with-panel
    (let ((viewport (get-buffer-create (concat (buffer-name first) agent-shell-viewport--suffix))))
      (unwind-protect
          (progn
            (with-current-buffer viewport (setq-local major-mode 'agent-shell-viewport-view-mode))
            (should (eq viewport (agent-shell-viewport--buffer :shell-buffer first :existing-only t)))
            (set-window-buffer (selected-window) viewport)
            (with-current-buffer first (agent-shell-studio--record-completion))
            (should-not (gethash first agent-shell-studio--unseen-done))
            (with-current-buffer second (agent-shell-studio--record-completion))
            (should (aref (agent-shell-studio--shell-fields second) 7))
            (set-window-buffer (selected-window) panel)
            (with-current-buffer first (agent-shell-studio--record-completion))
            (should (aref (agent-shell-studio--shell-fields first) 7))
            (set-window-buffer (selected-window) viewport)
            (puthash first "Working" agent-shell-studio--status-log)
            (cl-letf (((symbol-function 'agent-shell-studio-agent--get-combined-status)
                       (lambda (_) (propertize "Ready" 'face 'success))))
              (should-not (aref (agent-shell-studio--shell-fields first) 7)))
            (should (gethash second agent-shell-studio--unseen-done))
            (should-not (agent-shell-viewport--buffer :shell-buffer second :existing-only t)))
        (kill-buffer viewport)))))

(ert-deftest agent-shell-studio-ui/usage-alone-repaints-without-git-invalidation ()
  "Context usage stays out of the tabs, and its changes leave Git cached."
  (agent-shell-studio-ui-test--with-panel
    (let ((agent-shell-show-context-usage-indicator t)
          (agent-shell-studio--magit-fields-cache (make-hash-table :test #'equal)))
      (puthash first-dir 'cached agent-shell-studio--magit-fields-cache)
      (with-current-buffer first
        (setq-local agent-shell--state (list (list :usage (cons :context-used 10)
                                                   (cons :context-size 100)))))
      (agent-shell-studio-refresh)
      (should-not (string-match-p "10/100" (buffer-string)))
      (with-current-buffer first
        (setcdr (assq :context-used (map-elt agent-shell--state :usage)) 40))
      (agent-shell-studio-refresh)
      (should-not (string-match-p "40/100" (buffer-string)))
      (should (eq 'cached (gethash first-dir agent-shell-studio--magit-fields-cache))))))

(ert-deftest agent-shell-studio-ui/provider-mode-option-supplies-the-display-name ()
  (with-temp-buffer
    (setq-local agent-shell--state
                '((:config-options . (((:id . "mode") (:category . "mode") (:current-value . "ask")
                                       (:options . (((:value . "ask") (:name . "Ask first")))))))))
    (should (equal "Ask first" (agent-shell-studio-agent--get-session-mode (current-buffer))))))

(ert-deftest agent-shell-studio-ui/missing-optional-usage-formatter-does-not-break-refresh ()
  (with-temp-buffer
    (let ((agent-shell-show-context-usage-indicator t))
      (setq-local agent-shell--state '((:usage (:context-used . 10) (:context-size . 100))))
      (cl-letf (((symbol-function 'agent-shell--format-number-compact) nil))
        (should-not (agent-shell-studio-agent--get-context-usage (current-buffer)))))))

(deftheme agent-shell-studio-ui-test)
(defface agent-shell-studio-ui-test-status '((t (:foreground "red")))
  "Controlled status colour for the disposable sidebar.")
(custom-theme-set-faces 'agent-shell-studio-ui-test
                        '(agent-shell-studio-ui-test-status ((t (:foreground "blue")))))

(defun agent-shell-studio-ui-test--pill-color ()
  "Read the baked colour of the dot before a rendered Ready state."
  (save-excursion
    (goto-char (point-min))
    (search-forward "● Ready")
    (let ((face (get-text-property (match-beginning 0) 'face)))
      (cl-loop for f in (if (keywordp (car-safe face)) (list face) face)
               when (and (keywordp (car-safe f)) (plist-get f :foreground))
               return (plist-get f :foreground)))))

(ert-deftest agent-shell-studio-ui/theme-and-full-refresh-repaint ()
  (agent-shell-studio-ui-test--with-panel
    (progn
      (cl-letf (((symbol-function 'agent-shell-studio-agent--get-combined-status)
                 (lambda (_) (propertize "Ready" 'face 'agent-shell-studio-ui-test-status))))
        (unwind-protect
            (progn
              (agent-shell-studio-refresh)
              (should (equal (agent-shell-studio-ui-test--pill-color) "red"))
              (enable-theme 'agent-shell-studio-ui-test)
              (agent-shell-studio-refresh)
              (should (equal (agent-shell-studio-ui-test--pill-color) "blue"))
              (set-face-foreground 'agent-shell-studio-ui-test-status "green")
              (agent-shell-studio-refresh-full)
              (should (equal (agent-shell-studio-ui-test--pill-color) "green")))
          (disable-theme 'agent-shell-studio-ui-test)
          (face-spec-recalc 'agent-shell-studio-ui-test-status (selected-frame)))))))

(ert-deftest agent-shell-studio-ui/labels-preserve-physical-row-geometry ()
  (agent-shell-studio-ui-test--with-panel
    (let ((label "e\u0301\u754c\nsecond\tline")
          (width 31))
      (with-current-buffer first (setq agent-shell-studio-agent--label label))
      (setf (agent-shell-studio-card-spec-default-width agent-shell-studio-card--spec) width)
      (agent-shell-studio-refresh)
      (let* ((data (agent-shell-studio-card--cards-data))
             (rows (seq-filter (lambda (s) (eq (get-text-property 0 'agent-shell-studio-shell s) first))
                               (plist-get data :lines)))
             (jump (seq-find (lambda (r) (eq (map-elt r :child) first)) (agent-shell-studio--jump-rows))))
        (should (= 3 (length rows)))
        (should (string-match-p "e\u0301\u754c second line" (nth 1 rows)))
        (should-not (string-match-p "[\t\r\n]" (map-elt jump :description)))
        (should (seq-every-p (lambda (s) (= width (string-width s))) rows))
        (should (equal label (agent-shell-studio-agent--get-label first)))))))

(ert-deftest agent-shell-studio-ui/cell-clipping-counts-columns ()
  "Both renderers reserve image cells and handle wide or combining text."
  (dolist (text '("\u754c\u754c\u754c\u754c" "e\u0301e\u0301" "I \u754c\u754c\u754c\u754c"))
    (let* ((image (string-prefix-p "I " text))
           (declared (and image (1+ (string-width text)))))
      (dolist (right '("X" "\u754c\u754c\u754c\u754c\u754c"))
        (let ((agent-shell-studio-subtab-indent 2))
          (dolist (row (list (agent-shell-studio--sub-row 15 t nil text right declared)
                             (with-temp-buffer
                               (agent-shell-studio-card--render-card-line "|" "|" 8 text right declared)
                               (buffer-substring (point-min) (1- (point-max))))))
            (should (= (+ (string-width row) (if (string-match-p "I" row) 1 0))
                       (if (string-prefix-p "|" row) 10 15)))))))))

(ert-deftest agent-shell-studio-ui/no-unspecified-pill-colors ()
  (cl-letf (((symbol-function 'face-foreground) (lambda (&rest _) nil))
            ((symbol-function 'face-background) (lambda (&rest _) nil)))
    (dolist (s (list (agent-shell-studio--status-dot "Clean" nil)
                     (agent-shell-studio--jump-badge "Ready" 'success 13)))
      (let ((face (get-text-property 0 'face s)))
        (dolist (attr '(:foreground :background))
          (when (and (listp face) (plist-member face attr))
            (should (stringp (plist-get face attr)))))))))

(ert-deftest agent-shell-studio-ui/back-and-scroll-setting-are-discoverable ()
  (agent-shell-studio-ui-test--with-panel
    (should (eq (key-binding "^") #'agent-shell-studio-navigate-up))
    (should (eq (key-binding [escape]) #'agent-shell-studio-navigate-up))
    (should-not (eq (lookup-key agent-shell-studio-mode-map "\e") #'agent-shell-studio-navigate-up))
    (should (eq (key-binding (kbd "M-n")) #'agent-shell-studio-move-project-down))
    (should (assq 'agent-shell-studio-card-scroll-step (get 'agent-shell-studio 'custom-group)))))

(ert-deftest agent-shell-studio-ui/short-sidebar-help-is-readable ()
  (agent-shell-studio-ui-test--with-panel
    (let ((window-min-height 2))
      (delete-other-windows)
      (split-window (selected-window) 7)
      (switch-to-buffer panel)
      (call-interactively (key-binding "?"))
      (let ((help (window-buffer (selected-window))))
        (with-current-buffer help
          (dolist (key '("^" "g" "t" "l" "C-c C-c"))
            (should (string-match-p (concat "^ *" (regexp-quote key) "\\(?:[, /]\\|$\\)")
                                    (buffer-string))))
          ;; Native help can scroll; a pinned sidebar must fit its window.
          (should (or (derived-mode-p 'help-mode)
                      (<= (count-lines (point-min) (point-max))
                          (window-body-height (selected-window))))))))))

(ert-deftest agent-shell-studio-ui/sidebar-width-leaves-space-for-workspace ()
  (agent-shell-studio-ui-test--with-panel
    (delete-other-windows)
    (let* ((limit (max 30 (/ (frame-width) 3)))
           (agent-shell-studio-width (+ limit 12)))
      (agent-shell-studio-toggle)
      (should (<= (window-total-width (get-buffer-window panel)) (1+ limit))))))

(provide 'agent-shell-studio-ui-tests)
;;; agent-shell-studio-ui-tests.el ends here
