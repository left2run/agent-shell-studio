;;; agent-shell-studio-writer-tests.el --- Session ownership regressions -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'agent-shell-studio-process-tests)

(defun agent-shell-studio-writer-tests--check-rejection (shell trace)
  "Check the losing SHELL after a duplicate resume, using TRACE for a fresh turn."
  (if (fboundp 'agent-shell--fail-shell)
      (progn
        (agent-shell-studio-process-tests--wait
         (lambda () (eq 'failed (agent-shell-status :shell-buffer shell))))
        (should (string-match-p "already open" (agent-shell-studio-compat--failure shell)))
        (should-not (agent-shell-studio-state--live-client (agent-shell-studio-compat--state shell))))
    (agent-shell-studio-process-tests--wait
     (lambda () (agent-shell-studio-state--agent-shell-ready-p shell)))
    (agent-shell-studio-process-tests--confirm-turn shell trace)))

(ert-deftest agent-shell-studio-writer/unnamed-providers-do-not-open-a-second-writer ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((default-directory wmt-root)
           (anonymous (map-delete (copy-sequence config) :identifier))
           (separate (cons '(:buffer-name . "Other fixture provider")
                           (map-delete (copy-sequence anonymous) :buffer-name)))
           (sid "same-wire-id"))
      (cl-flet ((resume (provider &optional conflict)
                  (let ((shell (agent-shell-studio-compat--start :config provider :new-session t
                                                                 :session-id sid :no-focus t)))
                    (if conflict
                        (agent-shell-studio-writer-tests--check-rejection shell trace)
                      (agent-shell-studio-process-tests--wait
                       (lambda () (agent-shell-studio-state--agent-shell-ready-p shell))))
                    shell)))
        (let* ((owner (resume anonymous))
               (contender (resume (cons '(:install-instructions . "Updated setup instructions")
                                        (map-delete (copy-sequence anonymous) :install-instructions)) t))
               (independent (resume separate)))
          (should (equal sid (agent-shell-session-id :shell-buffer owner)))
          (should-not (equal sid (agent-shell-session-id :shell-buffer contender)))
          (should (equal sid (agent-shell-session-id :shell-buffer independent)))
          (dolist (shell (list owner independent))
            (agent-shell-studio-process-tests--confirm-turn shell trace)))))))

(ert-deftest agent-shell-studio-writer/relocation-and-recovery-respect-an-attached-owner ()
  (skip-unless (fboundp 'agent-shell-initialized-p))
  (require 'agent-shell-studio-relocate)
  (dolist (scenario '(move recover unrelated))
    (agent-shell-studio-process-tests--with-worker
      (let* ((target (expand-file-name "target/" wmt-root))
             (third (expand-file-name "third/" wmt-root))
             (source (agent-shell-studio-process-tests--start wmt-root config))
             (sid (agent-shell-session-id :shell-buffer source))
             (old (agent-shell-studio-state--live-client (agent-shell-studio-compat--state source)))
             (other-id (if (eq scenario 'unrelated) "different-history" sid))
             job other)
        (dolist (dir (list target third)) (make-directory dir))
        ;; Hold only Studio's scheduling, not the real ACP exchange.
        (cl-letf (((symbol-function 'agent-shell-studio-relocate--schedule) #'ignore))
          (with-current-buffer source (agent-shell-studio-relocate target))
          (setq job agent-shell-studio-relocate--job)
          (when (eq scenario 'recover) (agent-shell-studio-relocate-cancel))
          (agent-shell-studio-process-tests--wait (lambda () (not (process-live-p old))))
          (with-temp-buffer
            (setq default-directory third)
            (save-window-excursion (setq other (agent-shell-resume-session other-id))))
          (agent-shell-studio-process-tests--wait
           (lambda () (agent-shell-studio-state--agent-shell-ready-p other)))
          (should (equal other-id (agent-shell-session-id :shell-buffer other)))
          (agent-shell-studio-relocate--step job))
        (if (eq scenario 'unrelated)
            (let ((new (plist-get job :new)))
              (agent-shell-studio-process-tests--wait
               (lambda () (agent-shell-studio-state--agent-shell-ready-p new)))
              (agent-shell-studio-relocate--step job)
              (should (equal sid (agent-shell-session-id :shell-buffer new)))
              (agent-shell-studio-process-tests--confirm-turn new trace)
              (should-not (buffer-live-p source)))
          (should (buffer-live-p source))
          (should-not (plist-get job :new))
          (should (equal (list other)
                         (seq-filter (lambda (shell)
                                       (and (agent-shell-studio-state--agent-shell-ready-p shell)
                                            (equal sid (agent-shell-session-id :shell-buffer shell))))
                                     (agent-shell-buffers)))))
        (should-not agent-shell-studio-relocate--job)
        (should (agent-shell-studio-state--agent-shell-ready-p other))
        (agent-shell-studio-process-tests--confirm-turn other trace)))))

(ert-deftest agent-shell-studio-writer/resolve-implicit-resume-after-a-slot-has-claimed-the-id ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((default-directory wmt-root)
           (target (expand-file-name "target/" wmt-root))
           (gate (expand-file-name "hold-list" wmt-root))
           (sid "fixture-latest")
           (ids (list sid "independent-history"))
           owner)
      (make-directory target)
      (dolist (file (list gate (expand-file-name "offer-latest" wmt-root)))
        (write-region "" nil file nil 'silent))
      (unwind-protect
          (progn
            (setq owner (agent-shell-studio-compat--start :config config :session-strategy 'latest
                                                        :new-session t :no-focus t))
            (agent-shell-studio-process-tests--wait
             (lambda ()
               (seq-some (lambda (req) (equal "session/list" (map-elt req :method)))
                         (map-elt (agent-shell-studio-compat--state owner) :active-requests))))
            (agent-shell-studio-state--write
             "other" (wmt--workspace-state
                      (list (wmt--workspace-record
                             target target :magit-directories nil :agent-shells
                             (mapcar (lambda (id) (list :config-id 'studio-local-test :session-id id
                                                       :directory target)) ids)))))
            (should-not (agent-shell-studio-process-tests--restore "other")))
        (delete-file gate))
      (agent-shell-studio-writer-tests--check-rejection owner trace)
      (should-not (member (agent-shell-session-id :shell-buffer owner) ids))
      (dolist (id ids)
        (let ((shell (agent-shell-studio-state--existing-agent-shell target id 'studio-local-test)))
          (should shell)
          (agent-shell-studio-process-tests--confirm-turn shell trace)))
      (with-temp-buffer
        (insert-file-contents trace)
        (goto-char (point-min))
        (let ((resumed 0))
          (while (not (eobp))
            (let ((record (json-parse-buffer :object-type 'plist)))
              (when (and (member (plist-get record :method) '("session/load" "session/resume"))
                         (equal sid (plist-get record :session)))
                (cl-incf resumed)))
            (forward-line 1))
          (should (= 1 resumed)))))))

(ert-deftest agent-shell-studio-writer/early-published-id-has-one-writer ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((default-directory wmt-root)
           (gate (expand-file-name "hold-new" wmt-root))
           (published (expand-file-name "published-id" wmt-root))
           sid first second independent)
      (write-region "" nil gate nil 'silent)
      (unwind-protect
          (progn
            (setq first (agent-shell-studio-compat--new-shell wmt-root config t))
            (agent-shell-studio-process-tests--wait
             (lambda () (and (file-readable-p published) (> (file-attribute-size (file-attributes published)) 0))))
            (setq sid (with-temp-buffer (insert-file-contents published) (buffer-string)))
            (cl-flet ((resume (id)
                        (let ((buffer (agent-shell-studio-compat--start :config config :session-id id
                                                                       :new-session t :no-focus t)))
                          (agent-shell-studio-process-tests--wait
                           (lambda () (agent-shell-studio-state--agent-shell-ready-p buffer)))
                          buffer)))
              (setq second (resume sid) independent (resume "unrelated"))
              (agent-shell-studio-process-tests--confirm-turn independent trace)))
        (delete-file gate))
      (agent-shell-studio-process-tests--wait (lambda () (agent-shell-studio-state--agent-shell-ready-p first)))
      (should (equal sid (agent-shell-session-id :shell-buffer second)))
      (should-not (equal sid (agent-shell-session-id :shell-buffer first)))
      (dolist (shell (list first second)) (agent-shell-studio-process-tests--confirm-turn shell trace)))))

(ert-deftest agent-shell-studio-writer/explicit-reload-waits-for-its-own-worker ()
  (agent-shell-studio-process-tests--with-worker
    (let ((acp--shutdown-grace-period 0.25))
      (write-region "" nil (expand-file-name "hold-on-stop" wmt-root) nil 'silent)
      (let* ((shell (agent-shell-studio-process-tests--start wmt-root config))
             (old (agent-shell-studio-state--live-client (agent-shell-studio-compat--state shell)))
             (name (buffer-name shell)) (sid (agent-shell-session-id :shell-buffer shell)))
        (with-current-buffer shell (call-interactively #'agent-shell-reload))
        (let ((reloaded (get-buffer name)))
          (agent-shell-studio-process-tests--wait (lambda () (agent-shell-studio-state--agent-shell-ready-p reloaded)))
          (should-not (process-live-p old))
          (should (equal sid (agent-shell-session-id :shell-buffer reloaded)))
          (agent-shell-studio-process-tests--confirm-turn reloaded trace))))))

(ert-deftest agent-shell-studio-writer/reload-from-stopped-transcript-refuses-before-killing ()
  (agent-shell-studio-process-tests--with-worker
    (let* ((old (agent-shell-studio-process-tests--start wmt-root config))
           (proc (agent-shell-studio-state--live-client (agent-shell-studio-compat--state old))))
      (agent-shell-studio-state-save "before-stop")
      (with-current-buffer old (agent-shell-studio-agent--stop))
      (agent-shell-studio-process-tests--wait (lambda () (not (process-live-p proc))))
      (should-not (agent-shell-studio-process-tests--restore "before-stop"))
      (with-current-buffer old
        (goto-char (point-max))
        (insert "a draft to retain")
        (should-error (call-interactively #'agent-shell-reload) :type 'user-error)
        (should (string-suffix-p "a draft to retain" (buffer-string)))))))

(provide 'agent-shell-studio-writer-tests)
;;; agent-shell-studio-writer-tests.el ends here
