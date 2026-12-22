;;; init.el --- Transition shim for split lispm-desktop -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(defvar lispm-desktop-shim--bootstrap-only)

(let* ((this-dir (file-name-directory (or load-file-name buffer-file-name)))
       (parent (file-name-directory (directory-file-name (file-name-directory (directory-file-name this-dir)))))
       (desktop-dir (expand-file-name "lispm-desktop" parent))
       (target-early (expand-file-name "early-init.el" desktop-dir))
       (target-init (expand-file-name "init.el" desktop-dir)))
  ;; Bootstrap lispm-desktop checkout without prematurely loading lisp/lispm-desktop.el.
  (let ((lispm-desktop-shim--bootstrap-only t))
    (load (expand-file-name "lisp/lispm-desktop.el" this-dir) nil 'nomessage))
  (unless (and (file-readable-p target-early) (file-readable-p target-init))
    (error "LispM split migration incomplete under %s; run install.sh" desktop-dir))
  ;; Rewrite install.sh-managed shims only after validating both split entry points.
  (dolist (name '("early-init.el" "init.el"))
    (let ((shim (expand-file-name name user-emacs-directory)))
      (when (and (file-regular-p shim) (file-readable-p shim) (file-writable-p shim))
        (with-temp-buffer
          (insert-file-contents shim)
          (when (and (search-forward ";; Managed by LispM install.sh" nil t)
                     (progn (goto-char (point-min))
                            (search-forward "../sys/lispm/desktop/" nil t)))
            (replace-match "../sys/lispm-desktop/" t t)
            (write-region (point-min) (point-max) shim nil 'quiet))))))
  (load target-init nil 'nomessage))
;;; init.el ends here
