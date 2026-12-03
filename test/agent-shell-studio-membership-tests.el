;;; agent-shell-studio-membership-tests.el --- Provider-neutral shared shell tests -*- lexical-binding: t; -*-

(require 'agent-shell-studio-test-helper)

(defmacro wmmt--with-memberships (&rest body)
  "Run BODY with one shared shell, one ordinary shell and three directories."
  (declare (indent 0))
  `(let* ((root (make-temp-file "wmmt-" t))
          (a (file-name-as-directory (expand-file-name "one" root)))
          (b (file-name-as-directory (expand-file-name "two" root)))
          (c (file-name-as-directory (expand-file-name "three" root)))
          (agent-shell-studio-buffer-name " *wmmt-manager*")
          (manager (get-buffer-create agent-shell-studio-buffer-name))
          (shared (wmt--make-shell-buffer " *wmmt-shared*" a))
          (ordinary (wmt--make-shell-buffer " *wmmt-ordinary*" c))
          (agent-shell-studio-shell-workspaces-functions
           (list (lambda (buffer) (when (eq buffer shared) (list a b a)))))
          (agent-shell-studio--last-shell (make-hash-table :test #'equal))
          (agent-shell-studio--last-magit (make-hash-table :test #'equal))
          (agent-shell-studio--shell-order (make-hash-table :test #'eq))
          (agent-shell-studio--project-order (make-hash-table :test #'equal))
          (agent-shell-studio--checkout-order (make-hash-table :test #'equal)))
     (unwind-protect
         (save-window-excursion
           (dolist (dir (list a b c)) (make-directory dir t))
           (dolist (buffer (list shared ordinary))
             (with-current-buffer buffer (setq major-mode 'agent-shell-mode)))
           (cl-letf (((symbol-function 'agent-shell-buffers) (lambda (&rest _) (list shared ordinary)))
                     ((symbol-function 'agent-shell-studio--shell-fields)
                      (lambda (buffer) (agent-shell-studio--make-shell-row :buffer buffer
                                        :name (buffer-name buffer) :status "Ready" :mode "default"
                                        :model "model" :permissions "-")))
                     ((symbol-function 'agent-shell-studio--resync) #'ignore))
             (with-current-buffer manager
               (setq agent-shell-studio-card--selected-id a agent-shell-studio--selected-shell shared
                     agent-shell-studio-card--entries (agent-shell-studio--entries))
               ,@body)))
       (wmt--kill-shell-buffers (list shared ordinary manager))
       (delete-directory root t))))

(ert-deftest workspace-memberships/same-buffer-under-each-parent-and-default-unchanged ()
  (wmmt--with-memberships
   (should (= (length agent-shell-studio-card--entries) 3))
   (dolist (id (list a b))
     (let ((fields (cdr (assoc id agent-shell-studio-card--entries))))
       (should (equal (mapcar #'agent-shell-studio--shell-row-buffer
                              (agent-shell-studio--workspace-row-shells fields))
                      (list shared)))
       (should (equal (agent-shell-studio--workspace-row-checkouts fields) (list id)))))
   (should (equal (mapcar #'agent-shell-studio--shell-row-buffer
                          (agent-shell-studio--workspace-row-shells
                           (cdr (assoc c agent-shell-studio-card--entries))))
                  (list ordinary)))
   (should (equal (buffer-local-value 'default-directory shared) a))
   (setq agent-shell-studio-shell-workspaces-functions nil)
   (should (= (length (agent-shell-studio--entries)) 2))))

(ert-deftest workspace-memberships/focus-keeps-the-active-eligible-parent ()
  (wmmt--with-memberships
   (setq agent-shell-studio-card--selected-id b)
   (should (equal (agent-shell-studio--workspace-id-for-shell shared) b))
   (switch-to-buffer shared)
   (cl-letf (((symbol-function 'agent-shell-studio--apply-layout)
              (lambda (&rest _) (ert-fail "Shared focus changed project layout"))))
     (agent-shell-studio--auto-select))
   (with-current-buffer manager (should (equal agent-shell-studio-card--selected-id b)))
   (with-current-buffer manager (setq agent-shell-studio-card--selected-id c))
   (should (equal (agent-shell-studio--workspace-id-for-shell shared) a))))

(ert-deftest workspace-memberships/secondary-parent-directory-and-role-are-correct ()
  (wmmt--with-memberships
   (should (equal (agent-shell-studio--checkout shared b) b))
   (should (equal (agent-shell-studio--checkout ordinary b) c))
   (should (eq (agent-shell-studio--role-buffer :agent-shell (list :workspace-id b :directory b)) shared))
   (let ((agent-shell-studio--workspace-context b))
     (should (equal (agent-shell-studio--checkout shared) b)))
   (should (equal (buffer-local-value 'default-directory shared) a))))

(ert-deftest workspace-memberships/new-shell-uses-selected-parent-directory ()
  (wmmt--with-memberships
   (let (started)
     (setq agent-shell-studio-card--selected-id b)
     (cl-letf (((symbol-function 'agent-shell-studio--require-active-workspace) #'ignore)
               ((symbol-function 'agent-shell-studio-compat--new-shell)
                (lambda (directory _config _no-display) (setq started directory)))
               ((symbol-function 'run-with-timer) (lambda (&rest _) nil)))
       (agent-shell-studio-new-shell))
     (should (equal started b)))))

(ert-deftest workspace-memberships/invalid-provider-data-is-explicit ()
  (wmmt--with-memberships
   (setq agent-shell-studio-shell-workspaces-functions (list (lambda (_) '(wrong))))
   (should-error (agent-shell-studio-shell-workspace-ids shared))))

(provide 'agent-shell-studio-membership-tests)

;;; agent-shell-studio-membership-tests.el ends here
