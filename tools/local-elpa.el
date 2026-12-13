;;; local-elpa.el --- Select installed dependency sources  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Read package metadata as data.  Never activate the caller's ELPA or load
;; its autoloads.  The Python driver copies only the selected directories.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'package)

(defun studio-local-source (name root)
  "Find the newest installed source directory for NAME under ROOT."
  (let* ((prefix (concat (symbol-name name) "-"))
         (dirs (directory-files root t (concat "\\`" (regexp-quote prefix) "[0-9]")))
         (versions (cl-loop for dir in dirs when (file-directory-p dir)
                            collect (substring (file-name-nondirectory dir) (length prefix)))))
    (when versions
      (expand-file-name (concat prefix (car (last (sort versions #'version<)))) root))))

(defun studio-local-description (name dir)
  "Read the descriptor of NAME in DIR, or its source header if unpackaged."
  (let ((source (expand-file-name (format "%s.el" name) dir))
        (pkg (expand-file-name (format "%s-pkg.el" name) dir)))
    ;; Split packages such as Helm can ship NAME.el in a dependency.
    (with-temp-buffer
      (if (not (file-exists-p pkg))
          (progn
            (unless (file-readable-p source) (error "Missing source: %s" source))
            (insert-file-contents source)
            (package-buffer-info))
        (insert-file-contents pkg)
        (let ((form (read (current-buffer))))
          (unless (eq (car-safe form) 'define-package)
            (error "Invalid package descriptor: %s" pkg))
          (apply #'package-desc-from-define (cdr form)))))))

(defun studio-local-select (local fallback roots)
  "Resolve ROOTS from LOCAL, verified FALLBACK sources or Emacs built-ins."
  (let ((pending (mapcar (lambda (name) (list (intern name) '(0))) roots))
        selected dirs)
    (while pending
      (pcase-let* ((`(,name ,minimum) (pop pending))
                   (desc (alist-get name selected)))
        (unless desc
          (if-let* ((dir (or (studio-local-source name local) (studio-local-source name fallback))))
              (progn
                (setq desc (condition-case err (studio-local-description name dir)
                             (error (error "Invalid %s in %s: %s" name dir
                                           (error-message-string err)))))
                (unless (eq name (package-desc-name desc)) (error "Wrong package name in %s" dir))
                (push (cons name desc) selected)
                (push dir dirs)
                (setq pending (append (package-desc-reqs desc) pending)))
            (unless (package-built-in-p name minimum)
              (error "Missing %s >= %s in STUDIO_ELPA" name (package-version-join minimum)))))
        (when (and desc (version-list-< (package-desc-version desc) minimum))
          (error "%s needs version >= %s in STUDIO_ELPA" name (package-version-join minimum)))))
    dirs))

(let* ((local (pop command-line-args-left))
       (fallback (pop command-line-args-left))
       (roots (prog1 command-line-args-left (setq command-line-args-left nil))))
  (unless (and noninteractive roots) (error "Run via tools/deps.py"))
  (condition-case err
      (princ (json-encode (vconcat (studio-local-select local fallback roots))))
    (error (message "%s" (error-message-string err)) (kill-emacs 1))))

;;; local-elpa.el ends here
