;;; lispm-desktop.el --- Transition shim for split lispm-desktop -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'seq)
(require 'subr-x)

(defvar lispm-desktop-shim--bootstrap-only nil
  "When non-nil, only ensure the split `lispm-desktop' checkout without loading it.")

(let* ((shim-dir (file-name-directory (or load-file-name buffer-file-name)))
       (repo-root (file-name-directory
                   (directory-file-name
                    (file-name-directory (directory-file-name shim-dir)))))
       (parent (file-name-directory (directory-file-name repo-root)))
       (desktop-dir (expand-file-name "lispm-desktop" parent))
       (sentinel (expand-file-name "builtin/finder/lispm-finder.el" desktop-dir))
       (base-url (string-remove-suffix "/" (or (getenv "LISPM_GITHUB_URL") "https://github.com")))
       (url (concat base-url "/LispMachineLab/lispm-desktop.git"))
       (latest-tag
        (lambda ()
          (with-temp-buffer
            (when (zerop (call-process "git" nil t nil "ls-remote" "--tags" "--refs" url "v*"))
              (let (tags)
                (goto-char (point-min))
                (while (re-search-forward "refs/tags/\\(v[0-9]+\\.[0-9]+\\.[0-9]+\\)$" nil t)
                  (push (match-string 1) tags))
                (car (sort tags (lambda (a b) (version< (substring b 1) (substring a 1))))))))))
       (tag nil))
  (cond
   ((file-readable-p sentinel))
   ((file-directory-p (expand-file-name ".git" desktop-dir))
    (when (and (string-empty-p
                (with-temp-buffer
                  (call-process "git" nil t nil "-C" desktop-dir "status"
                                "--porcelain" "--untracked-files=no")
                  (string-trim (buffer-string))))
               (setq tag (funcall latest-tag))
               (zerop (call-process "git" nil nil nil "-C" desktop-dir "fetch" "-q" "--tags" "origin")))
      (call-process "git" nil nil nil "-C" desktop-dir "merge" "-q" "--ff-only" tag)))
   ((not (file-exists-p desktop-dir))
    (setq tag (funcall latest-tag))
    (let ((args (if tag
                    (list "clone" "-q" "--depth" "1" "--branch" tag url desktop-dir)
                  (list "clone" "-q" "--depth" "1" url desktop-dir))))
      (when (and (zerop (apply #'call-process "git" nil nil nil args)) tag)
        (call-process "git" nil nil nil "-C" desktop-dir "remote" "set-branches" "origin" "main")
        (call-process "git" nil nil nil "-C" desktop-dir "checkout" "-q" "-B" "main")))))
  (unless (file-readable-p sentinel)
    (error "LispM split migration requires lispm-desktop >= v0.31.0; run install.sh"))
  (setq load-path
        (seq-remove (lambda (d)
                      (and (stringp d)
                           (equal (file-name-as-directory (expand-file-name d))
                                  (file-name-as-directory (expand-file-name shim-dir)))))
                    load-path))
  (dolist (rel '("lispm-ui" "lispm-kernel/runtime/auth" "lispm-kernel/lisp"
                 "lispm-kernel/runtime/security" "lispm-desktop/builtin/finder"
                 "lispm-desktop/builtin/stickies" "lispm-desktop/lisp"))
    (let ((dir (expand-file-name rel parent)))
      (when (file-directory-p dir)
        (add-to-list 'load-path dir))))
  (add-to-list 'load-path (expand-file-name "lisp" repo-root))
  (unless lispm-desktop-shim--bootstrap-only
    (let ((real (expand-file-name "lisp/lispm-desktop.el" desktop-dir)))
      (unless (file-readable-p real)
        (error "LispM moved to split repos; run install.sh"))
      (load real nil 'nomessage))))
;;; lispm-desktop.el ends here
