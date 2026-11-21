;;; agent-shell-studio-terminal-tests.el --- Terminal ownership tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise the backend contract without a terminal process or optional packages.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'agent-shell-studio-terminal)

(defvar agent-shell-studio-terminal-test--buffers)
(defvar-local agent-shell-studio-terminal-test--origin nil)
(defvar ghostel-identity)
(defvar ghostel-extras--launch-directory)
(defvar ghostel-module-auto-install)

(defun agent-shell-studio-terminal-test--buffer (mode &optional name)
  "Make a private buffer in MODE with optional NAME."
  (let ((buffer (generate-new-buffer (or name " *studio terminal*"))))
    (with-current-buffer buffer (setq major-mode mode))
    (push buffer agent-shell-studio-terminal-test--buffers)
    buffer))

(defun agent-shell-studio-terminal-test--register (name &optional create)
  "Register backend NAME with an optional CREATE function."
  (agent-shell-studio-register-terminal-backend
   name :available-p #'always
   :buffer-p (lambda (buf) (eq (buffer-local-value 'major-mode buf) 'studio-term))
   :create (or create (lambda (_) (agent-shell-studio-terminal-test--buffer 'studio-term)))
   :launch-directory
   (lambda (buf) (buffer-local-value 'agent-shell-studio-terminal-test--origin buf))))

(defmacro agent-shell-studio-terminal-test--with (backend &rest body)
  "Evaluate BODY with an empty backend registry and BACKEND selected."
  (declare (indent 1) (debug t))
  `(let ((agent-shell-studio-terminal-backend ,backend)
         (agent-shell-studio-terminal--backends nil)
         (agent-shell-studio-terminal-test--buffers nil))
     (unwind-protect (save-window-excursion ,@body)
       (mapc (lambda (buf) (when (buffer-live-p buf) (kill-buffer buf)))
             agent-shell-studio-terminal-test--buffers))))

(ert-deftest agent-shell-studio-terminal/ghostel-equal-basenames-distinct ()
  (agent-shell-studio-terminal-test--with 'ghostel
    (let ((one (agent-shell-studio-terminal-test--buffer 'ghostel-mode))
          (two (agent-shell-studio-terminal-test--buffer 'ghostel-mode)))
      (with-current-buffer one
        (setq-local ghostel-identity '((kind . term) (project-root . "/tmp/one/project/"))))
      (with-current-buffer two
        (setq-local ghostel-identity '((kind . term) (name . "*ghostel: /tmp/two/project/*"))))
      (should (eq (agent-shell-studio-terminal-for-directory "/tmp/one/project") one))
      (should (eq (agent-shell-studio-terminal-for-directory "/tmp/two/project") two))
      (with-current-buffer one
        (rename-buffer " *studio new title*" t)
        (setq default-directory "/tmp/elsewhere/"))
      (should (equal (agent-shell-studio-terminal-launch-directory one)
                     (file-truename "/tmp/one/project/")))
      (should-not (agent-shell-studio-terminal-for-directory "/tmp/elsewhere")))))

(ert-deftest agent-shell-studio-terminal/basename-needs-explicit-attachment ()
  (agent-shell-studio-terminal-test--with 'ghostel
    (let ((buf (agent-shell-studio-terminal-test--buffer 'ghostel-mode)))
      (with-current-buffer buf
        (setq default-directory "/tmp/other/project/")
        (setq-local ghostel-identity '((kind . term) (name . "*ghostel: project*"))))
      (should (agent-shell-studio-terminal-buffer-p buf))
      (should-not (agent-shell-studio-terminal-launch-directory buf))
      (should-not (agent-shell-studio-terminal-for-directory "/tmp/original/project"))
      (should-not (agent-shell-studio-terminal-for-directory "/tmp/other/project"))
      (should (eq buf (agent-shell-studio-attach-terminal buf "/tmp/original/project")))
      (should (eq buf (agent-shell-studio-terminal-for-directory "/tmp/original/project/")))
      (should-error (agent-shell-studio-attach-terminal buf "/tmp/other/project")
                    :type 'user-error)
      (should-not (local-variable-p 'ghostel-extras--launch-directory buf)))))

(ert-deftest agent-shell-studio-terminal/reads-only-immutable-ghostel-metadata ()
  (agent-shell-studio-terminal-test--with 'ghostel
    (let ((buf (agent-shell-studio-terminal-test--buffer 'ghostel-mode))
          (plain (agent-shell-studio-terminal-test--buffer 'ghostel-mode)))
      (with-current-buffer buf
        (setq-local ghostel-extras--launch-directory "/tmp/original"
                    ghostel-identity '((kind . term) (name . "*ghostel: /tmp/wrong/*"))))
      (with-current-buffer plain
        (setq-local ghostel-identity '((kind . term) (name . "*ghostel*")))
        (setq default-directory "/tmp/wrong/")
        (rename-buffer "*ghostel: /tmp/wrong/*" t))
      (should-not (agent-shell-studio-terminal-for-directory "/tmp/wrong"))
      (should (eq buf (agent-shell-studio-terminal-for-directory "/tmp/original")))
      (should (equal (buffer-local-value 'ghostel-extras--launch-directory buf)
                     "/tmp/original")))))

(ert-deftest agent-shell-studio-terminal/interactive-attachment-accepts-completion-candidates ()
  (agent-shell-studio-terminal-test--with 'fake
    (agent-shell-studio-terminal-test--register 'fake)
    (let* ((buf (agent-shell-studio-terminal-test--buffer 'studio-term))
           (name (buffer-name buf)))
      (cl-letf (((symbol-function 'read-buffer)
                 (lambda (_prompt _default _match pred)
                   (should (funcall pred name))
                   (should (funcall pred (cons name buf)))
                   (should-not (funcall pred "*scratch*"))
                   name))
                ((symbol-function 'read-directory-name) (lambda (&rest _) "/tmp/attached")))
        (should (eq buf (call-interactively #'agent-shell-studio-attach-terminal))))
      (should (eq buf (agent-shell-studio-terminal-for-directory "/tmp/attached"))))))

(ert-deftest agent-shell-studio-terminal/ghostel-create-background-reuse-by-full-path ()
  (agent-shell-studio-terminal-test--with 'ghostel
    (let ((ghostel-module-auto-install 'download) names)
      (cl-letf (((symbol-function 'ghostel-create)
                 (lambda (&optional name display _identity)
                   (should-not display)
                   (should-not ghostel-module-auto-install)
                   (should (string-match-p (regexp-quote (abbreviate-file-name default-directory))
                                           name))
                   (push name names)
                   (agent-shell-studio-terminal-test--buffer 'ghostel-mode name)))
                ((symbol-function 'pop-to-buffer)
                 (lambda (&rest _) (ert-fail "Generic terminal operation displayed a buffer"))))
        (let ((one (agent-shell-studio-ensure-terminal "/tmp/one/shared/"))
              (two (agent-shell-studio-ensure-terminal "/tmp/two/shared/")))
          (should-not (eq one two))
          (should (eq (agent-shell-studio-ensure-terminal "/tmp/one/shared") one))
          (should (= (length (delete-dups names)) 2))
          (should (equal (agent-shell-studio-terminal-launch-directory two)
                         (file-truename "/tmp/two/shared/"))))))))

(ert-deftest agent-shell-studio-terminal/stable-discovery-without-other-checkout-buffers ()
  (agent-shell-studio-terminal-test--with 'fake
    (agent-shell-studio-terminal-test--register 'fake (lambda (_) (ert-fail "Unexpected spawn")))
    (let ((buf (agent-shell-studio-terminal-test--buffer 'studio-term))
          (tab (agent-shell-studio-terminal-test--buffer 'magit-status-mode)))
      (with-current-buffer tab (setq default-directory "/tmp/topic/"))
      (with-current-buffer buf
        (setq-local agent-shell-studio-terminal-test--origin "/tmp/topic/")
        (setq default-directory "/tmp/different/"))
      (kill-buffer tab)
      (should (equal (agent-shell-studio-terminal-launch-directory buf)
                     (file-truename "/tmp/topic/")))
      (with-current-buffer buf
        (setq agent-shell-studio-terminal-test--origin nil)
        (rename-buffer " *studio renamed*" t))
      (should (eq (agent-shell-studio-ensure-terminal "/tmp/topic") buf))
      (kill-buffer buf)
      (should-not (agent-shell-studio-terminal-buffer-p buf))
      (should-not (agent-shell-studio-terminal-launch-directory buf))
      (should-not (agent-shell-studio-terminal-for-directory "/tmp/topic")))))

(ert-deftest agent-shell-studio-terminal/local-symlinks-and-remote-no-probes ()
  (agent-shell-studio-terminal-test--with 'fake
    (agent-shell-studio-terminal-test--register 'fake)
    (let* ((root (make-temp-file "studio-terminal-" t))
           (dir (expand-file-name "real" root))
           (alias (expand-file-name "alias" root))
           (remote "/ssh:studio.invalid:~/checkout/")
           (buf (agent-shell-studio-terminal-test--buffer 'studio-term)))
      (unwind-protect
          (progn
            (make-directory dir)
            (make-symbolic-link dir alias)
            (should (eq (agent-shell-studio-ensure-terminal alias)
                        (agent-shell-studio-terminal-for-directory dir))))
        (delete-directory root t))
      (with-current-buffer buf
        (setq agent-shell-studio-terminal-test--origin remote))
      (require 'tramp)
      (cl-letf (((symbol-function 'tramp-maybe-open-connection)
                 (lambda (&rest _) (ert-fail "Remote connection during discovery"))))
        (should (equal (agent-shell-studio-terminal-canonical-directory remote) remote))
        (should (eq (agent-shell-studio-terminal-for-directory remote) buf))))))

(ert-deftest agent-shell-studio-terminal/backend-switch-does-not-borrow-live-buffers ()
  (agent-shell-studio-terminal-test--with 'one
    (agent-shell-studio-terminal-test--register 'one)
    (agent-shell-studio-terminal-test--register 'two)
    (let ((one (agent-shell-studio-ensure-terminal "/tmp/shared/")))
      (with-current-buffer one
        (setq agent-shell-studio-terminal-test--origin "/tmp/shared/"))
      (let ((agent-shell-studio-terminal-backend 'two))
        (should-not (agent-shell-studio-terminal-for-directory "/tmp/shared/"))
        (should-error (agent-shell-studio-attach-terminal one "/tmp/shared/") :type 'user-error)
        (agent-shell-studio-terminal-test--register 'two (lambda (_) one))
        (should-error (agent-shell-studio-ensure-terminal "/tmp/shared/") :type 'user-error)
        (agent-shell-studio-terminal-test--register 'two)
        (should-not (eq one (agent-shell-studio-ensure-terminal "/tmp/shared/"))))
      (should (eq one (agent-shell-studio-terminal-for-directory "/tmp/shared/")))
      (dolist (unavailable '(nil unknown))
        (let ((agent-shell-studio-terminal-backend unavailable))
          (should-not (agent-shell-studio-terminal-for-directory "/tmp/shared/"))
          (should-error (agent-shell-studio-ensure-terminal "/tmp/shared/") :type 'user-error)))
      (should (buffer-live-p one)))))

(ert-deftest agent-shell-studio-terminal/local-case-follows-the-volume ()
  (agent-shell-studio-terminal-test--with 'fake
    (agent-shell-studio-terminal-test--register 'fake)
    (let* ((root (make-temp-file "studio-case-" t))
           (one (expand-file-name "Checkout" root))
           (two (expand-file-name "CHECKOUT" root)))
      (unwind-protect
          (progn
            (make-directory one)
            (unless (file-directory-p two) (make-directory two))
            (let ((first (agent-shell-studio-ensure-terminal one)))
              (if (file-equal-p one two)
                  (progn
                    (should (eq first (agent-shell-studio-ensure-terminal two)))
                    (should (eq first (agent-shell-studio-attach-terminal first two))))
                (should-not (eq first (agent-shell-studio-ensure-terminal two)))
                (should-error (agent-shell-studio-attach-terminal first two) :type 'user-error))))
        (delete-directory root t)))
    (cl-letf (((symbol-function 'tramp-maybe-open-connection)
               (lambda (&rest _) (ert-fail "Remote case comparison opened a connection"))))
      (let* ((dir "/ssh:studio.invalid:~/Dir") (other "/ssh:studio.invalid:~/dir")
             (buf (agent-shell-studio-ensure-terminal dir)))
        (should-not (agent-shell-studio-terminal-for-directory other))
        (should-error (agent-shell-studio-attach-terminal buf other) :type 'user-error)))))

(ert-deftest agent-shell-studio-terminal/refuses-invalid-registration-and-creation ()
  (agent-shell-studio-terminal-test--with 'fake
    (dolist (args '((nil :available-p always :buffer-p ignore :create ignore)
                    (fake :available-p always :buffer-p ignore)
                    (fake :available-p always :buffer-p 5 :create ignore)
                    (fake :available-p always :buffer-p ignore :create ignore :launch-directory 4)))
      (should-error (apply #'agent-shell-studio-register-terminal-backend args)))
    (agent-shell-studio-register-terminal-backend
     'fake :available-p #'ignore :buffer-p #'ignore
     :create (lambda (_) (ert-fail "Unavailable backend called")))
    (should-not (agent-shell-studio-terminal-for-directory "/tmp/new"))
    (should-error (agent-shell-studio-ensure-terminal "/tmp/new") :type 'user-error)
    (let ((wrong (agent-shell-studio-terminal-test--buffer 'fundamental-mode))
          (dead (agent-shell-studio-terminal-test--buffer 'studio-term))
          (other (agent-shell-studio-terminal-test--buffer 'studio-term)))
      (kill-buffer dead)
      (with-current-buffer other (setq agent-shell-studio-terminal-test--origin "/tmp/other/"))
      (dolist (result (list nil wrong dead "not a buffer" other))
        (agent-shell-studio-terminal-test--register 'fake (lambda (_) result))
        (should-error (agent-shell-studio-ensure-terminal "/tmp/new") :type 'user-error)
        (should-not (agent-shell-studio-terminal-for-directory "/tmp/new")))
      (should (buffer-live-p wrong))
      (should (eq other (agent-shell-studio-terminal-for-directory "/tmp/other"))))))

(ert-deftest agent-shell-studio-terminal/preserves-focus-on-creation-and-error ()
  (agent-shell-studio-terminal-test--with 'fake
    (let ((window (selected-window))
          (buffer (window-buffer))
          (second (split-window)))
      (dolist (fail '(t nil))
        (agent-shell-studio-terminal-test--register
         'fake (lambda (_)
                 (select-window second)
                 (let ((buf (agent-shell-studio-terminal-test--buffer 'studio-term)))
                   (set-window-buffer window buf)
                   (if fail (error "Backend failed") buf))))
        (if fail
            (should-error (agent-shell-studio-ensure-terminal "/tmp/new"))
          (should (buffer-live-p (agent-shell-studio-ensure-terminal "/tmp/new"))))
        (should (eq (selected-window) window))
        (should (eq (window-buffer window) buffer))))))

(ert-deftest agent-shell-studio-terminal/invalid-creation-does-not-claim-the-result ()
  (agent-shell-studio-terminal-test--with 'fake
    (let (returned)
      (agent-shell-studio-terminal-test--register
       'fake (lambda (_)
               (setq returned (agent-shell-studio-terminal-test--buffer 'studio-term))
               (with-current-buffer returned
                 (setq agent-shell-studio-terminal-test--origin "/tmp/elsewhere/"))
               returned))
      (should-error (agent-shell-studio-ensure-terminal "/tmp/requested/") :type 'user-error)
      (should (buffer-live-p returned))
      (should-not (buffer-local-value 'agent-shell-studio-terminal--owner returned)))))

(ert-deftest agent-shell-studio-terminal/unrelated-lookup-does-not-adopt-for-another-backend ()
  (agent-shell-studio-terminal-test--with 'one
    (agent-shell-studio-terminal-test--register 'one)
    (agent-shell-studio-terminal-test--register 'two)
    (let ((buf (agent-shell-studio-terminal-test--buffer 'studio-term)))
      (with-current-buffer buf (setq agent-shell-studio-terminal-test--origin "/tmp/topic/"))
      (should-not (agent-shell-studio-terminal-for-directory "/tmp/unrelated/"))
      (let ((agent-shell-studio-terminal-backend 'two))
        (should (eq buf (agent-shell-studio-terminal-for-directory "/tmp/topic/"))))
      (should-not (agent-shell-studio-terminal-for-directory "/tmp/topic/")))))

(provide 'agent-shell-studio-terminal-tests)
;;; agent-shell-studio-terminal-tests.el ends here
