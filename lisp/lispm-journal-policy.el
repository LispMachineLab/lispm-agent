;;; lispm-journal-policy.el --- Journal snapshot scope and lazy-trigger policy  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Pure/read-only snapshot eligibility, multi-repo container detection,
;; file-count bounds, and lazy turn-snapshot policy for `lispm-journal'.

;;; Code:

(require 'lispm-core)
(require 'lispm-tool-core)
(require 'lispm-workspace)

(defcustom lispm-journal-max-file-size (* 1024 1024)
  "Size in bytes past which a file not tracked by git is left out of snapshots."
  :type 'integer
  :group 'lispm)

(defcustom lispm-journal-lazy t
  "Whether to defer a turn's git snapshot until its first mutating tool call.
When non-nil, read-only turns and queued peer replies start immediately
without waiting for a full project snapshot."
  :type 'boolean
  :group 'lispm)

(defcustom lispm-journal-max-files 50000
  "Maximum number of files allowed in a single git work-tree snapshot.
Trees exceeding this limit skip git snapshots and keep the in-memory journal."
  :type 'integer
  :group 'lispm)

(defun lispm-journal-multi-repo-container-p (top)
  "Return non-nil when TOP is a container holding multiple nested git repos.
A committed superproject with `.gitmodules' or a normal project repo with
commits returns nil.  An uncommitted `.git' root (or non-git directory)
whose direct children include at least two nested git repositories returns t."
  (when (and (stringp top) (file-directory-p top)
             (not (file-exists-p (expand-file-name ".gitmodules" top))))
    (let ((nested 0))
      (catch 'found
        (dolist (entry (directory-files top t "\\`[^.]"))
          (when (and (file-directory-p entry)
                     (file-exists-p (expand-file-name ".git" entry)))
            (setq nested (1+ nested))
            (when (>= nested 2)
              (throw 'found t)))))
      (when (>= nested 2)
        (or (not (file-exists-p (expand-file-name ".git" top)))
            (let ((process-environment (lispm-git-environment)))
              (not (zerop (call-process "git" nil nil nil "-C" top
                                        "rev-parse" "--verify" "-q" "HEAD")))))))))

(defun lispm-journal-top (root)
  "Return the snapshot work tree top for ROOT, or nil.
Supports git checkouts/worktrees as well as non-git CoW workspaces.
Returns nil for a remote ROOT or a multi-repo container directory so
LispM keeps the in-memory journal only."
  (when-let* (((not (file-remote-p root)))
              (top (or (when-let* ((dom (locate-dominating-file root ".git")))
                         (file-name-as-directory (expand-file-name dom)))
                       (lispm-workspace-root-for-path root))))
    (unless (lispm-journal-multi-repo-container-p top)
      top)))

(defalias 'lispm-journal--top #'lispm-journal-top)

(defun lispm-journal-list-non-git-files (top)
  "Return relative file paths under non-git directory TOP.
Excludes `.git', `.worktrees', and nested git repositories."
  (let ((dir (file-name-as-directory (expand-file-name top))))
    (mapcar (lambda (file) (file-relative-name file dir))
            (directory-files-recursively
             dir "" nil
             (lambda (sub)
               (let ((name (file-name-nondirectory (directory-file-name sub))))
                 (not (or (equal name ".git")
                          (equal name ".worktrees")
                          (file-exists-p (expand-file-name ".git" sub))))))))))

(defun lispm-journal-eligible-files (top files)
  "Filter FILES under TOP to regular non-symlink files within the size limit."
  (let ((limit (1+ lispm-journal-max-file-size))
        kept)
    (dolist (file files)
      (let* ((abs (expand-file-name file top))
             (attrs (file-attributes abs 'integer))
             (ftype (and attrs (file-attribute-type attrs)))
             (size (and attrs (file-attribute-size attrs))))
        (when (and attrs (null ftype) size (< size limit))
          (push file kept))))
    (nreverse kept)))

(defun lispm-journal-tool-needs-snapshot-p (tool input)
  "Return non-nil when calling TOOL with INPUT may mutate files on disk."
  (memq (lispm-tool-call-permission tool input) '(write shell exec lisp mcp)))

(defun lispm-journal-git-output (&rest args)
  "Run `git' with ARGS and return trimmed stdout on exit 0, else nil."
  (with-temp-buffer
    (when (zerop (apply #'call-process "git" nil '(t nil) nil args))
      (let ((out (string-trim (buffer-string))))
        (and (not (string-empty-p out)) out)))))

(defun lispm-journal-commit-direct (top env index files ref message author parent same keep callback)
  "Commit FILES of TOP to journal using direct `git' invocations with ENV."
  (run-at-time
   0 nil
   (lambda ()
     (let (tree commit)
       (condition-case err
           (let* ((process-environment (cons (concat "GIT_INDEX_FILE=" index) env))
                  (default-directory top)
                  (eligible (lispm-journal-eligible-files top files)))
             (call-process "git" nil nil nil "add" "-u")
             (when (or (null eligible)
                       (zerop (with-temp-buffer
                                (dolist (file eligible) (insert "./" file "\0"))
                                (call-process-region
                                 (point-min) (point-max) "git" nil nil nil
                                 "add" "-f" "-A" "--pathspec-from-file=-" "--pathspec-file-nul"))))
               (when-let* ((written (lispm-journal-git-output "write-tree")))
                 (if (and (stringp same) (not (string-empty-p same)) (equal written same))
                     (progn (call-process "git" nil nil nil "update-ref" "-d" ref)
                            (setq tree written commit nil))
                   (when-let* ((created
                                (apply #'lispm-journal-git-output
                                       (append (list "-c" "commit.gpgSign=false"
                                                     "-c" (concat "user.name=" author)
                                                     "-c" (concat "user.email=" author "@lispm.invalid")
                                                     "commit-tree" "--no-gpg-sign" written)
                                               (when parent (list "-p" parent))
                                               (list "-m" message))))
                               ((zerop (call-process "git" nil nil nil "update-ref" ref created))))
                     (when-let* ((out (lispm-journal-git-output
                                       "for-each-ref" "--sort=-refname" "--format=%(refname)"
                                       (file-name-directory ref))))
                       (dolist (old (nthcdr keep (split-string out "\r?\n" t)))
                         (call-process "git" nil nil nil "update-ref" "-d" old)))
                     (setq tree written commit created))))))
         (error
          (setq tree nil commit nil)
          (message "LispM: taking a snapshot: %S" err)))
       (with-demoted-errors "LispM: taking a snapshot: %S"
         (funcall callback tree commit))))))

(provide 'lispm-journal-policy)
;;; lispm-journal-policy.el ends here
