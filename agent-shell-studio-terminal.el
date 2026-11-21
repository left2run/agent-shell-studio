;;; agent-shell-studio-terminal.el --- Directory-owned terminals -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The selected backend identifies terminals; Studio remembers their launch
;; directories independently of buffer names and the running shell's cwd.
;; Discovery never creates a terminal.  Display is the caller's decision.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'agent-shell-studio-core)

(autoload 'agent-shell-studio-ghostel--register "agent-shell-studio-ghostel")

(defcustom agent-shell-studio-terminal-backend 'ghostel
  "Terminal backend to use, or nil to disable terminal integration.
Changing this option does not close or transfer running terminals.
See `agent-shell-studio-register-terminal-backend'."
  :type '(choice (const :tag "Disabled" nil) (symbol :tag "Backend"))
  :group 'agent-shell-studio)

(defvar agent-shell-studio-terminal--backends nil
  "Alist of backend names and callback plists.")

(defvar-local agent-shell-studio-terminal--owner nil
  "Pair of backend name and canonical launch directory for this buffer.")
(put 'agent-shell-studio-terminal--owner 'permanent-local t)

(defun agent-shell-studio-terminal--callback-p (function nargs)
  "Return non-nil if FUNCTION can be called with NARGS arguments."
  (and (functionp function)
       (pcase-let ((`(,min . ,max) (func-arity function)))
         (and (<= min nargs) (or (eq max 'many) (<= nargs max))))))

;;;###autoload
(cl-defun agent-shell-studio-register-terminal-backend
    (name &key available-p buffer-p create launch-directory)
  "Register or replace terminal backend NAME, a non-nil symbol.
AVAILABLE-P takes no arguments and reports whether creation is possible.
BUFFER-P recognises a live buffer.  CREATE takes a canonical directory
and returns a live terminal buffer without displaying it.  The optional
LAUNCH-DIRECTORY takes a buffer and returns its stable absolute launch
path, or nil if unknown.  The predicates and discovery function must
not display buffers, start processes or probe remote filesystems.
Replacing callbacks does not change existing terminal ownership."
  (unless (and name (symbolp name))
    (error "Terminal backend name must be a non-nil symbol"))
  (dolist (entry (append (list (list :available-p available-p 0)
                               (list :buffer-p buffer-p 1)
                               (list :create create 1))
                         (when launch-directory
                           (list (list :launch-directory launch-directory 1)))))
    (unless (agent-shell-studio-terminal--callback-p (nth 1 entry) (nth 2 entry))
      (error "Invalid %s callback for terminal backend %s" (car entry) name)))
  (setf (alist-get name agent-shell-studio-terminal--backends)
        (list :available-p available-p :buffer-p buffer-p
              :create create :launch-directory launch-directory))
  name)

(defun agent-shell-studio-terminal--backend ()
  "Return the selected backend's callbacks, or nil."
  (when (and (eq agent-shell-studio-terminal-backend 'ghostel)
             (not (assq 'ghostel agent-shell-studio-terminal--backends)))
    (agent-shell-studio-ghostel--register))
  (alist-get agent-shell-studio-terminal-backend agent-shell-studio-terminal--backends))

(defvar agent-shell-studio-terminal--directory-names
  (make-hash-table :test #'equal :weakness 'value)
  "Live canonical spellings of local directories keyed by filesystem identity.")

(defun agent-shell-studio-terminal--local-directory (path)
  "Return a usable, shared spelling for absolute local PATH."
  (let* ((name (file-name-as-directory (file-truename path)))
         (attrs (file-attributes name))
         (inode (and attrs (file-attribute-inode-number attrs)))
         (device (and attrs (file-attribute-device-number attrs))))
    (if (not (and inode device (eq t (file-attribute-type attrs)))) name
      (let* ((id (cons device inode))
             (known (gethash id agent-shell-studio-terminal--directory-names)))
        ;; The remembered name may have been renamed or its inode recycled.
        (if (and known (or (equal name known) (file-equal-p name known))) known
          (puthash id name agent-shell-studio-terminal--directory-names))))))

(defun agent-shell-studio-terminal-canonical-directory (dir)
  "Return DIR with a trailing slash, unifying existing local directory aliases.
Keep a remote path opaque, including a remote home shorthand."
  (unless (and (stringp dir) (not (string-empty-p dir)))
    (user-error "Expected a nonempty terminal directory"))
  (let ((path (if (file-remote-p dir) dir (expand-file-name dir))))
    (if (file-remote-p path) (file-name-as-directory path)
      (agent-shell-studio-terminal--local-directory path))))

(defun agent-shell-studio-terminal--matches-p (backend buffer)
  "Return non-nil if BACKEND recognises live BUFFER and may own it."
  (and backend (buffer-live-p buffer)
       (let ((owner (buffer-local-value 'agent-shell-studio-terminal--owner buffer)))
         (or (not owner) (eq (car owner) agent-shell-studio-terminal-backend)))
       (funcall (plist-get backend :buffer-p) buffer)))

(defun agent-shell-studio-terminal-buffer-p (buffer)
  "Return non-nil if the selected backend recognises BUFFER.
The launch directory need not be known."
  (ignore-errors
    (agent-shell-studio-terminal--matches-p (agent-shell-studio-terminal--backend) buffer)))

(defun agent-shell-studio-terminal--record (buffer directory)
  "Record ownership of BUFFER at canonical DIRECTORY and return DIRECTORY."
  (with-current-buffer buffer
    (unless agent-shell-studio-terminal--owner
      (setq agent-shell-studio-terminal--owner
            (cons agent-shell-studio-terminal-backend directory))))
  directory)

(defun agent-shell-studio-terminal--origin (backend buffer)
  "Read or discover the launch directory of a recognised BUFFER via BACKEND."
  (or (cdr (buffer-local-value 'agent-shell-studio-terminal--owner buffer))
      (when-let* ((discover (plist-get backend :launch-directory))
                  (path (funcall discover buffer))
                  ((stringp path))
                  ((file-name-absolute-p path)))
        (agent-shell-studio-terminal-canonical-directory path))))

(defun agent-shell-studio-terminal-launch-directory (buffer)
  "Return BUFFER's stable launch directory for the selected backend, or nil.
Never infer a launch directory from the terminal's current directory."
  (let ((backend (agent-shell-studio-terminal--backend)))
    (ignore-errors
      (when-let* (((agent-shell-studio-terminal--matches-p backend buffer))
                  (path (agent-shell-studio-terminal--origin backend buffer)))
        (agent-shell-studio-terminal--record buffer path)))))

(defun agent-shell-studio-terminal-for-directory (directory)
  "Return a live terminal launched at DIRECTORY, or nil.
Do not create or display a buffer."
  (when-let* ((backend (agent-shell-studio-terminal--backend))
              (path (agent-shell-studio-terminal-canonical-directory directory))
              (buffer (seq-find
                       (lambda (buf)
                         (ignore-errors
                           (and (agent-shell-studio-terminal--matches-p backend buf)
                                (equal path (agent-shell-studio-terminal--origin backend buf)))))
                       (buffer-list))))
    (agent-shell-studio-terminal--record buffer path)
    buffer))

(defun agent-shell-studio-terminal--claim (backend buffer directory)
  "Validate BUFFER for BACKEND at canonical DIRECTORY, then return BUFFER."
  (unless (agent-shell-studio-terminal--matches-p backend buffer)
    (user-error "Expected a live terminal belonging to backend %s"
                agent-shell-studio-terminal-backend))
  (let ((origin (agent-shell-studio-terminal--origin backend buffer)))
    (when (and origin (not (equal origin directory)))
      (user-error "This terminal already belongs to %s" origin))
    (agent-shell-studio-terminal--record buffer directory))
  buffer)

;;;###autoload
(defun agent-shell-studio-attach-terminal (buffer directory)
  "Attach BUFFER to DIRECTORY without creating or displaying a terminal.
Use this when the selected backend recognises a terminal but cannot
determine its origin.  An existing launch identity cannot be replaced."
  (interactive
   (list (get-buffer (read-buffer "Attach terminal: " (current-buffer) t
                                  (lambda (item)
                                    (agent-shell-studio-terminal-buffer-p
                                     (get-buffer (if (consp item) (car item) item))))))
         (read-directory-name "Launch directory: ")))
  (agent-shell-studio-terminal--claim
   (agent-shell-studio-terminal--backend) buffer
   (agent-shell-studio-terminal-canonical-directory directory)))

;;;###autoload
(defun agent-shell-studio-ensure-terminal (directory &optional before-create)
  "Return the terminal for DIRECTORY, creating it if necessary.
Do not display the terminal.  Signal a user error if no backend is
configured, creation is unavailable, or the result is not a terminal.
When non-nil, call BEFORE-CREATE just before invoking the backend creator."
  (interactive "DTerminal directory: ")
  (or (agent-shell-studio-terminal-for-directory directory)
      (let ((backend (agent-shell-studio-terminal--backend))
            (path (agent-shell-studio-terminal-canonical-directory directory)))
        (unless (and backend (funcall (plist-get backend :available-p)))
          (user-error "Terminal backend %s is unavailable" agent-shell-studio-terminal-backend))
        (save-window-excursion
          (when before-create (funcall before-create))
          (agent-shell-studio-terminal--claim
           backend (funcall (plist-get backend :create) path) path)))))

(provide 'agent-shell-studio-terminal)
;;; agent-shell-studio-terminal.el ends here
