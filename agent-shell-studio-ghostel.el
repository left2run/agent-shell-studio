;;; agent-shell-studio-ghostel.el --- Ghostel terminal backend -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alexander Dergachev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Recognise Ghostel buffers without loading Ghostel.  Only an explicit
;; creation request needs its Lisp implementation and native module.

;;; Code:

(require 'agent-shell-studio-terminal)

(declare-function ghostel-create "ext:ghostel" (&optional name display identity))
(defvar ghostel-identity)
(defvar ghostel-extras--launch-directory)
(defvar ghostel-module-auto-install)

(defun agent-shell-studio-ghostel--available-p ()
  "Return non-nil if Ghostel can create an undisplayed terminal."
  (or (fboundp 'ghostel-create)
      (and (require 'ghostel nil t) (fboundp 'ghostel-create))))

(defun agent-shell-studio-ghostel--buffer-p (buffer)
  "Return non-nil if BUFFER is a Ghostel terminal."
  (with-current-buffer buffer (derived-mode-p 'ghostel-mode)))

(defun agent-shell-studio-ghostel--path-from-name (name)
  "Return the absolute launch path encoded in NAME, or nil."
  (save-match-data
    (when (and (stringp name) (string-match "\\`\\*ghostel: \\(.*\\)\\*\\'" name))
      (let ((path (match-string 1 name)))
        (and (file-name-absolute-p path) path)))))

(defun agent-shell-studio-ghostel--launch-directory (buffer)
  "Read BUFFER's Ghostel launch identity, never its current directory."
  (with-current-buffer buffer
    (or (and (local-variable-p 'ghostel-extras--launch-directory)
             ghostel-extras--launch-directory)
        (let ((identity (bound-and-true-p ghostel-identity)))
          (when (and (listp identity) (eq (alist-get 'kind identity) 'term))
            (or (alist-get 'project-root identity)
                (agent-shell-studio-ghostel--path-from-name (alist-get 'name identity))))))))

(defun agent-shell-studio-ghostel--create (directory)
  "Create an undisplayed Ghostel terminal rooted at DIRECTORY."
  (let ((default-directory directory)
        (ghostel-module-auto-install nil)
        (name (format "*ghostel: %s*" (if (file-remote-p directory) directory
                                        (abbreviate-file-name directory)))))
    ;; Ghostel records NAME in its immutable plain-terminal identity.
    (ghostel-create name nil)))

(defun agent-shell-studio-ghostel--register ()
  "Register the bundled Ghostel adapter."
  (agent-shell-studio-register-terminal-backend
   'ghostel :available-p #'agent-shell-studio-ghostel--available-p
   :buffer-p #'agent-shell-studio-ghostel--buffer-p
   :create #'agent-shell-studio-ghostel--create
   :launch-directory #'agent-shell-studio-ghostel--launch-directory))

(provide 'agent-shell-studio-ghostel)
;;; agent-shell-studio-ghostel.el ends here
