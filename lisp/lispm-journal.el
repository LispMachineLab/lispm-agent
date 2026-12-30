;;; lispm-journal.el --- Snapshots of a project, turn by turn, in git  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; The journal of an agent's turn has two parts.  In memory, the text
;; every buffer had before a tool first changed it (see
;; `lispm-journal-snapshot'): it covers buffers that visit no file, and
;; edits not saved, but only the edits of tools, and only until Emacs
;; exits.  On disk, for a project in a git work tree, snapshots of the
;; whole work tree taken as each turn starts and ends: they cover what
;; shell commands, Lisp and MCP servers changed too, and outlive Emacs.
;;
;; The snapshots are commits in a repository of LispM's own, beside the
;; project's memory (projects/<project>/journal.git under
;; `lispm-directory'), whose work tree is the project's: the project's
;; repository gets no ref and no object from LispM.  A snapshot holds
;; the files git would, tracked ones and the others its ignore rules
;; let through, up to `lispm-journal-max-file-size' each.  A turn that
;; changed something is the ref refs/turns/SESSION/TIME, a commit of
;; the work tree as the turn ended, whose parent is the work tree as it
;; began; a turn Emacs stopped in the middle of is left at its
;; beginning, and taken up as one turn when its session opens again.
;; Snapshots are taken asynchronously, from the project's own file
;; list (`git ls-files'), and a turn's first request waits for its
;; first snapshot, so that no call changes anything before it is taken.
;; A project on another machine, a remote root, has no snapshots.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-util)
(require 'lispm-core)
(require 'lispm-exec)
(require 'lispm-workspace)
(require 'lispm-tool-core)

(defcustom lispm-journal-git t
  "Whether to take snapshots of a project's git work tree at every turn.
They let `lispm-revert-turn' and `lispm-turn-diff' cover the files
shell commands and Lisp change, and turns from before Emacs restarted.
They are kept in a repository of LispM's own (see lispm-journal.el)."
  :type 'boolean
  :group 'lispm)

(defcustom lispm-journal-turns 20
  "How many of a session's latest turns with changes their snapshots keep."
  :type 'integer
  :group 'lispm)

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

(defun lispm-journal--multi-repo-container-p (top)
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

(defun lispm-journal--top (root)
  "Return the snapshot work tree top for ROOT, or nil.
Supports git checkouts/worktrees as well as non-git CoW workspaces.
Returns nil for a remote ROOT or a multi-repo container directory so
LispM keeps the in-memory journal only."
  (when-let* (((not (file-remote-p root)))
              (top (or (when-let* ((dom (locate-dominating-file root ".git")))
                         (file-name-as-directory (expand-file-name dom)))
                       (lispm-workspace-root-for-path root))))
    (unless (lispm-journal--multi-repo-container-p top)
      top)))

(defun lispm-journal--directory-path (root &optional workspace)
  "Return the journal repository directory path for ROOT and WORKSPACE."
  (lispm-workspace-resolve-journal-dir root workspace))

(defun lispm-journal--directory (root &optional workspace)
  "Return the journal repository of ROOT and WORKSPACE, created if needed."
  (let ((dir (lispm-journal--directory-path root workspace)))
    (if (file-exists-p (expand-file-name "HEAD" dir))
        dir
      (make-directory dir t)
      (let ((process-environment (lispm-git-environment)))
        (when (zerop (call-process "git" nil nil nil "init" "-q" "--bare" dir))
          dir)))))

(defvar lispm-journal--init-waiters (make-hash-table :test #'equal)
  "Map from journal DIR currently initializing to pending CALLBACK list.")

(defun lispm-journal--ensure-directory-async (root callback &optional workspace)
  "Ensure the journal repository for ROOT and WORKSPACE exists without blocking.
Calls CALLBACK with the repository directory or nil on failure."
  (let ((dir (lispm-journal--directory-path root workspace)))
    (cond
     ((file-exists-p (expand-file-name "HEAD" dir))
      (funcall callback dir))
     ((gethash dir lispm-journal--init-waiters)
      (puthash dir (append (gethash dir lispm-journal--init-waiters)
                           (list callback))
               lispm-journal--init-waiters))
     (t
      (puthash dir (list callback) lispm-journal--init-waiters)
      (make-directory dir t)
      (let ((process-environment (lispm-git-environment)))
        (lispm-exec "git" (list "init" "-q" "--bare" dir)
                    (lambda (exit _out _err)
                      (let ((waiters (gethash dir lispm-journal--init-waiters))
                            (res (and (eql exit 0) dir)))
                        (remhash dir lispm-journal--init-waiters)
                        (dolist (cb waiters)
                          (funcall cb res))))))))))

(defun lispm-journal--environment (dir top)
  "The environment of git commands on the journal DIR whose work tree is TOP."
  (append (list (concat "GIT_DIR=" (directory-file-name dir))
                (concat "GIT_WORK_TREE=" (directory-file-name top)))
          (lispm-git-environment)))

(defun lispm-journal--git (dir top &rest args)
  "Run git with ARGS on the journal DIR, work tree TOP; return its output or nil."
  (let ((process-environment (lispm-journal--environment dir top))
        (default-directory top))
    (with-temp-buffer
      (when (zerop (apply #'call-process "git" nil '(t nil) nil args))
        (buffer-string)))))

(defun lispm-journal--git-later (dir top args callback)
  "Run git with ARGS on the journal DIR, work tree TOP, in the background;
then call CALLBACK with its output, or nil when it failed."
  (let ((process-environment (lispm-journal--environment dir top))
        (default-directory top))
    (lispm-exec "git" args (lambda (exit output _errors)
                             (funcall callback (and (eql exit 0) output))))))

(defconst lispm-journal--script
  "set -e
git add -u >/dev/null 2>&1 || true
if [ -n \"$LISPM_FILES\" ]; then
  xargs -0 sh -c 'exec find \"$@\" -prune -type f -size -\"$LISPM_LIMIT\"c -print0 2>/dev/null' sh |
    git add -f -A --pathspec-from-file=- --pathspec-file-nul >/dev/null
fi
tree=$(git write-tree)
if [ -n \"$LISPM_SAME\" ] && [ \"$tree\" = \"$LISPM_SAME\" ]; then
  git update-ref -d \"$LISPM_REF\" 2>/dev/null || true
  echo \"$tree\"
  exit 0
fi
commit=$(git -c commit.gpgSign=false -c user.name=\"$LISPM_AUTHOR\" \\
  -c user.email=\"$LISPM_AUTHOR@lispm.invalid\" commit-tree --no-gpg-sign \"$tree\" $LISPM_PARENT \\
  -m \"$LISPM_MESSAGE\")
git update-ref \"$LISPM_REF\" \"$commit\"
git for-each-ref --sort=-refname --format='%(refname)' \"$LISPM_REFS\" |
  tail -n +$((LISPM_KEEP + 1)) | while read -r ref; do git update-ref -d \"$ref\"; done
echo \"$tree $commit\""
  "Shell script taking a snapshot of a work tree in a journal repository.
The files to add come on its standard input, each after ./; those that
are no regular files or not smaller than LISPM_LIMIT bytes are left out,
find telling them apart, off Emacs's thread.  The environment says the
rest (see `lispm-journal--snapshot').  It prints the snapshot's tree
and commit, or only the tree when that is LISPM_SAME, the tree a turn
began with: a turn that changed nothing leaves no ref.")

(defun lispm-journal--list-non-git-files (top)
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

(defun lispm-journal--eligible-files (top files)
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

(defun lispm-journal--git-output (&rest args)
  "Run `git' with ARGS and return trimmed stdout on exit 0, else nil."
  (with-temp-buffer
    (when (zerop (apply #'call-process "git" nil '(t nil) nil args))
      (let ((out (string-trim (buffer-string))))
        (and (not (string-empty-p out)) out)))))

(defun lispm-journal--commit-direct (top dir index files ref message author parent same callback)
  "Commit FILES of TOP to journal DIR using direct `git' invocations.
INDEX, REF, MESSAGE, AUTHOR, PARENT, SAME, and CALLBACK are as for
`lispm-journal--snapshot'."
  (run-at-time
   0 nil
   (lambda ()
     (let (tree commit)
       (condition-case err
           (let* ((process-environment (cons (concat "GIT_INDEX_FILE=" index)
                                             (lispm-journal--environment dir top)))
                  (default-directory top)
                  (eligible (lispm-journal--eligible-files top files)))
             (call-process "git" nil nil nil "add" "-u")
             (when (or (null eligible)
                       (zerop (with-temp-buffer
                                (dolist (file eligible) (insert "./" file "\0"))
                                (call-process-region
                                 (point-min) (point-max) "git" nil nil nil
                                 "add" "-f" "-A" "--pathspec-from-file=-" "--pathspec-file-nul"))))
               (when-let* ((written (lispm-journal--git-output "write-tree")))
                 (if (and (stringp same) (not (string-empty-p same)) (equal written same))
                     (progn (call-process "git" nil nil nil "update-ref" "-d" ref)
                            (setq tree written commit nil))
                   (when-let* ((created
                                (apply #'lispm-journal--git-output
                                       (append (list "-c" "commit.gpgSign=false"
                                                     "-c" (concat "user.name=" author)
                                                     "-c" (concat "user.email=" author "@lispm.invalid")
                                                     "commit-tree" "--no-gpg-sign" written)
                                               (when parent (list "-p" parent))
                                               (list "-m" message))))
                               ((zerop (call-process "git" nil nil nil "update-ref" ref created))))
                     (when-let* ((out (lispm-journal--git-output
                                       "for-each-ref" "--sort=-refname" "--format=%(refname)"
                                       (file-name-directory ref))))
                       (dolist (old (nthcdr lispm-journal-turns (split-string out "\r?\n" t)))
                         (call-process "git" nil nil nil "update-ref" "-d" old)))
                     (setq tree written commit created))))))
         (error
          (setq tree nil commit nil)
          (message "LispM: taking a snapshot: %S" err)))
       (with-demoted-errors "LispM: taking a snapshot: %S"
         (funcall callback tree commit))))))

(cl-defun lispm-journal--snapshot (top dir &key index ref message author parent same callback)
  "Take a snapshot of the work tree TOP in the journal DIR, asynchronously.
INDEX is the index file to use, which keeps what files were like at
the last snapshot, so that only those changed since are read again.
The commit's MESSAGE and AUTHOR name the turn, PARENT is the commit
of its beginning, if it is its end; REF then points at it.  A tree
equal to SAME, that of the beginning, makes no commit and removes REF.
CALLBACK gets the tree and the commit, the commit nil if none was
made, or nil and nil if the snapshot failed.  An error in it, or in
taking the snapshot, is reported, never signaled: it would be an
error in a process sentinel, which ends a batch Emacs."
  (let* ((git-p (file-exists-p (expand-file-name ".git" top)))
         (process-environment (lispm-git-environment))
         (default-directory top))
    (if (not git-p)
        (run-at-time
         0 nil
         (lambda ()
           (with-demoted-errors "LispM: taking a snapshot: %S"
             (if (not (file-directory-p top))
                 (funcall callback nil nil)
               (let ((files (condition-case nil
                                (lispm-journal--list-non-git-files top)
                              (error nil))))
                 (if (and (integerp lispm-journal-max-files)
                          (> (length files) lispm-journal-max-files))
                     (progn
                       (message "LispM: skipping project snapshot for %s (%d files > %d)"
                                top (length files) lispm-journal-max-files)
                       (funcall callback nil nil))
                   (condition-case nil
                       (lispm-journal--commit top dir index files ref message author parent same callback)
                     (error (funcall callback nil nil)))))))))
      (make-process
       :name "lispm-journal-files" :buffer (generate-new-buffer " *lispm-journal*") :noquery t
       :connection-type 'pipe
       :command (list "git" "-C" top "ls-files" "-z" "--cached" "--others" "--exclude-standard")
       :sentinel
       (lambda (process _event)
         (unless (process-live-p process)
           (with-demoted-errors "LispM: taking a snapshot: %S"
             (let* ((buffer (process-buffer process))
                    (live (buffer-live-p buffer))
                    (ok (and live (zerop (process-exit-status process)) (file-directory-p top)))
                    (files (when ok (split-string (with-current-buffer buffer (buffer-string)) "\0" t))))
               (when live (kill-buffer buffer))
               ;; A snapshot that fails, its project gone say, is no journal
               ;; entry: never an error in a sentinel.
               (cond
                ((not ok)
                 (funcall callback nil nil))
                ((and (integerp lispm-journal-max-files)
                      (> (length files) lispm-journal-max-files))
                 (message "LispM: skipping project snapshot for %s (%d files > %d)"
                          top (length files) lispm-journal-max-files)
                 (funcall callback nil nil))
                (t
                 (condition-case nil
                     (lispm-journal--commit top dir index files ref message author parent same callback)
                   (error (funcall callback nil nil)))))))))))))

(defun lispm-journal--commit (top dir index files ref message author parent same callback)
  "Add FILES of TOP to the journal DIR, and commit them.
INDEX, REF, MESSAGE, AUTHOR, PARENT, SAME and CALLBACK are as for
`lispm-journal--snapshot'."
  (if (or (eq system-type 'windows-nt) (not (executable-find "sh")))
      (lispm-journal--commit-direct top dir index files ref message author parent same callback)
    (let* ((process-environment
            (append (list (concat "GIT_INDEX_FILE=" index)
                          (concat "LISPM_FILES=" (if files "1" ""))
                          (concat "LISPM_LIMIT=" (number-to-string (1+ lispm-journal-max-file-size)))
                          (concat "LISPM_SAME=" (or same ""))
                          (concat "LISPM_REF=" ref)
                          (concat "LISPM_REFS=" (file-name-directory ref))
                          (concat "LISPM_KEEP=" (number-to-string lispm-journal-turns))
                          (concat "LISPM_AUTHOR=" author)
                          (concat "LISPM_MESSAGE=" message)
                          (concat "LISPM_PARENT=" (if parent (concat "-p " parent) "")))
                    (lispm-journal--environment dir top)))
           (default-directory top)
           (process
            (make-process
             :name "lispm-journal" :buffer (generate-new-buffer " *lispm-journal*") :noquery t
             :connection-type 'pipe
             :command (list "sh" "-c" lispm-journal--script)
             :sentinel
             (lambda (process _event)
               (unless (process-live-p process)
                 (with-demoted-errors "LispM: taking a snapshot: %S"
                   (let* ((buffer (process-buffer process))
                          (live (buffer-live-p buffer))
                          (words (and live (zerop (process-exit-status process))
                                      (split-string (with-current-buffer buffer (buffer-string))))))
                     (when live (kill-buffer buffer))
                     (funcall callback (car words) (cadr words)))))))))
      ;; After ./, no name is taken for an option of find or a magic
      ;; pathspec of git.
      (process-send-string process (mapconcat (lambda (file) (concat "./" file "\0")) files ""))
      (process-send-eof process)
      process)))

(defun lispm-journal--stamp ()
  "A name for a turn's ref: the time, to the millisecond, so they sort."
  (format-time-string "%Y%m%dT%H%M%S.%3N"))

(defun lispm-journal--current (agent)
  "The snapshot of AGENT's turn under way, a plist, or nil."
  (cdr (assq (lispm-agent-turn agent) (lispm-agent-snapshots agent))))

(defun lispm-journal--latest-begun (dir session)
  "The record of SESSION's latest turn if Emacs stopped in its middle, or nil.
DIR is the journal repository."
  (let ((record (car (lispm-journal--records dir session))))
    (and record (not (plist-get record :finished)) record)))

(defun lispm-journal--index (dir agent)
  "The index file of AGENT's snapshots in the journal DIR.
Each agent has its own, so that agents of one project take theirs at
the same time without waiting for git's lock."
  (expand-file-name (concat "index-" (replace-regexp-in-string
                                      "[^[:alnum:]_.-]" "_" (symbol-name (lispm-agent-name agent))))
                    dir))

(defun lispm-journal--take (agent snapshot start)
  "Mark SNAPSHOT of AGENT's as being taken, and call START to take it.
START is called at once, or, while another snapshot of AGENT's is being
taken, once that is: they share an index file, and the beginning of a
turn must not be taken before the end of the one before."
  (let ((other (seq-find (lambda (entry)
                           (and (plist-get (cdr entry) :busy) (not (eq (cdr entry) snapshot))))
                         (lispm-agent-snapshots agent))))
    (plist-put snapshot :busy t)
    (if other
        (plist-put (cdr other) :then (append (plist-get (cdr other) :then) (list start)))
      (funcall start))))

(defvar lispm-journal--waiters (make-hash-table :test #'eq :weakness 'key)
  "Map from `lispm-agent' to list of callbacks waiting for journal readiness.")

(defvar lispm-journal--ws-busy (make-hash-table :test #'eq :weakness 'key)
  "Map from `lispm-agent' to callbacks waiting for isolated workspace setup.")

(defvar lispm-journal--ws-errors (make-hash-table :test #'eq :weakness 'key)
  "Map from `lispm-agent' to provisioning error string when isolation fails.")

(defvar lispm-journal--auto-workspaces (make-hash-table :test #'eq :weakness 'key)
  "Map from ephemeral `lispm-agent' to auto-provisioned `lispm-workspace'.")

(defvar lispm-journal-workspace-adopt-function nil
  "Function `(AGENT WORKSPACE)' adopting a provisioned workspace on AGENT.")

(defun lispm-journal-workspace-error-p (agent)
  "Non-nil if AGENT has an unhandled isolated-workspace provisioning failure."
  (and (gethash agent lispm-journal--ws-errors) t))

(defun lispm-journal-take-workspace-error (agent)
  "Pop and return AGENT's pending isolated-workspace provisioning error, or nil."
  (prog1 (gethash agent lispm-journal--ws-errors)
    (remhash agent lispm-journal--ws-errors)))

(defun lispm-journal--workspace-slug (agent)
  "Return workspace directory/branch slug for AGENT.
Standing agents keep their stable agent name; ephemeral sessions append
a short session-id suffix so repeated spawns never collide."
  (let ((base (replace-regexp-in-string "[^[:alnum:]._-]" "-"
                                        (symbol-name (lispm-agent-name agent)))))
    (if (lispm-agent-standing agent)
        base
      (let* ((raw-id (replace-regexp-in-string "[^[:alnum:]]" ""
                                               (or (lispm-agent-id agent) "")))
             (suffix (substring raw-id (max 0 (- (length raw-id) 8)))))
        (if (string-empty-p suffix) base (format "%s-%s" base suffix))))))

(defun lispm-journal-workspace-needed-p (agent)
  "Non-nil when AGENT requires an isolated workspace that is not yet attached."
  (and (lispm-agent-p agent)
       (not (lispm-agent-system agent))
       (not (file-remote-p (lispm-agent-root agent)))
       (not (and (lispm-agent-workspace agent)
                 (lispm-workspace-path (lispm-agent-workspace agent))
                 (file-directory-p (lispm-workspace-path (lispm-agent-workspace agent)))))
       (not (let ((forks-dir (expand-file-name "forks/" lispm-workspace-directory)))
              (and (file-directory-p forks-dir)
                   (file-in-directory-p (file-truename (lispm-agent-root agent))
                                        (file-truename forks-dir)))))
       (memq (lispm-agent-workspace-policy agent) '(isolated git-worktree cow-clone))
       t))

(defun lispm-journal-workspace-busy-p (agent)
  "Non-nil while AGENT is provisioning its declarative isolated workspace."
  (and (gethash agent lispm-journal--ws-busy) t))

(defun lispm-journal-on-workspace-ready (agent callback)
  "Invoke CALLBACK once AGENT finishes provisioning its isolated workspace."
  (if (lispm-journal-workspace-busy-p agent)
      (puthash agent (append (gethash agent lispm-journal--ws-busy) (list callback))
               lispm-journal--ws-busy)
    (run-at-time 0 nil callback)))

(defun lispm-journal-ensure-workspace (agent &optional callback)
  "Provision and attach AGENT's declarative isolated workspace asynchronously.
Fail-closed on error: records the error in `lispm-journal--ws-errors' so
`lispm-turns-request' parks at `workspace-failed' rather than writing to
the shared root."
  (cond
   ((lispm-journal-workspace-busy-p agent)
    (when callback
      (puthash agent (append (gethash agent lispm-journal--ws-busy) (list callback))
               lispm-journal--ws-busy)))
   ((not (lispm-journal-workspace-needed-p agent))
    (remhash agent lispm-journal--ws-errors)
    (when callback (funcall callback)))
   (t
    (let* ((policy (lispm-agent-workspace-policy agent))
           (kind (if (eq policy 'isolated) 'auto policy))
           (origin (lispm-main-worktree (lispm-agent-root agent)))
           (slug (lispm-journal--workspace-slug agent)))
      (remhash agent lispm-journal--ws-errors)
      (puthash agent (if callback (list callback) (list #'ignore)) lispm-journal--ws-busy)
      (lispm-workspace-create
       origin
       (lambda (ws err)
         (let ((waiters (gethash agent lispm-journal--ws-busy)))
           (remhash agent lispm-journal--ws-busy)
           (cond
            (err
             (puthash agent err lispm-journal--ws-errors))
            ((and ws (memq agent (lispm-agents)))
             (unless (lispm-agent-standing agent)
               (puthash agent ws lispm-journal--auto-workspaces))
             (if lispm-journal-workspace-adopt-function
                 (funcall lispm-journal-workspace-adopt-function agent ws)
               (lispm-workspace-attach agent ws)
               (setf (lispm-agent-root agent) (lispm-workspace-effective-root ws)))))
           (dolist (fn waiters)
             (unless (eq fn #'ignore)
               (with-demoted-errors "LispM: workspace waiter: %S"
                 (funcall fn))))))
       :kind kind :name slug)))))

;;;; Turn Touch-Set Provenance

(defun lispm-journal--rel-path (file top)
  "Return canonical path of FILE relative to TOP when inside TOP, else nil."
  (when (and (stringp file) (stringp top) (not (file-remote-p file)) (not (file-remote-p top)))
    (let* ((exp-top (file-name-as-directory (expand-file-name top)))
           (true-top (file-name-as-directory (file-truename exp-top)))
           (exp-file (expand-file-name file exp-top))
           (true-file (file-truename exp-file)))
      (cond
       ((and (string-prefix-p exp-top exp-file)
             (not (equal exp-file exp-top)))
        (file-relative-name exp-file exp-top))
       ((and (string-prefix-p true-top true-file)
             (not (equal true-file true-top)))
        (file-relative-name true-file true-top))))))

(defun lispm-journal-record-touch (agent file)
  "Record that AGENT touched FILE in its active turn; mark siblings' `:foreign'."
  (when (and (lispm-agent-p agent) (stringp file))
    (when-let* ((own (lispm-journal--current agent))
                (top (plist-get own :top))
                (dir (plist-get own :dir))
                (rel (lispm-journal--rel-path file top)))
      (plist-put own :touched (cl-adjoin rel (plist-get own :touched) :test #'equal))
      (dolist (other (lispm-agents))
        (unless (eq other agent)
          (when-let* ((other-snap (lispm-journal--current other))
                      ((equal (plist-get other-snap :dir) dir)))
            (plist-put other-snap :foreign
                       (cl-adjoin rel (plist-get other-snap :foreign) :test #'equal))))))))

(defun lispm-journal--record-foreign-touch (file)
  "Record a non-agent edit to FILE as `:foreign' on active shared snapshots."
  (when (stringp file)
    (dolist (agent (lispm-agents))
      (when-let* ((snap (lispm-journal--current agent))
                  (top (plist-get snap :top))
                  (rel (lispm-journal--rel-path file top)))
        (plist-put snap :foreign
                   (cl-adjoin rel (plist-get snap :foreign) :test #'equal))))))

(defun lispm-journal--on-tool-call (agent phase tool input _text _errorp)
  "Track per-turn file touch-set and unscoped tool classes for AGENT."
  (when (and (lispm-agent-p agent) (memq phase '(start finish)))
    (when-let* ((snap (lispm-journal--current agent)))
      (let ((perm (lispm-tool-call-permission tool input)))
        (cond
         ((eq perm 'write)
          (dolist (res (lispm-tool-call-resources tool input))
            (when (stringp res)
              (lispm-journal-record-touch agent res))))
         ((memq perm '(shell exec mcp))
          (plist-put snap :unscoped t)))))))

(defun lispm-journal--on-buffer-change (buffer _old _new)
  "Record buffer-backed file edits for the acting agent or foreign user."
  (when-let* ((file (and (buffer-live-p buffer) (buffer-file-name buffer))))
    (if (lispm-agent-p lispm-current-agent)
        (lispm-journal-record-touch lispm-current-agent file)
      (lispm-journal--record-foreign-touch file))))

(add-hook 'lispm-tool-call-functions #'lispm-journal--on-tool-call)
(add-hook 'lispm-buffer-change-functions #'lispm-journal--on-buffer-change)

(defun lispm-journal-on-ready (agent callback)
  "Call CALLBACK once AGENT has no snapshot in flight.
Runs asynchronously via timer if AGENT's journal is already idle."
  (if (lispm-journal-busy-p agent)
      (puthash agent (append (gethash agent lispm-journal--waiters) (list callback))
               lispm-journal--waiters)
    (run-at-time 0 nil callback)))

(defun lispm-journal--cleanup-waiters (agent)
  "Drop queued readiness callbacks and reclaim clean ephemeral workspaces."
  (remhash agent lispm-journal--waiters)
  (remhash agent lispm-journal--ws-busy)
  (remhash agent lispm-journal--ws-errors)
  (when-let* ((ws (gethash agent lispm-journal--auto-workspaces)))
    (remhash agent lispm-journal--auto-workspaces)
    (when (and (not (lispm-agent-standing agent))
               (lispm-workspace-p ws)
               (lispm-workspace-path ws)
               (file-directory-p (lispm-workspace-path ws)))
      (lispm-workspace-state
       ws
       (lambda (state err)
         (when (and (null err)
                    (null state)
                    (file-directory-p (lispm-workspace-path ws)))
           (lispm-workspace-remove ws #'ignore :force t)))))))

(add-hook 'lispm-session-end-functions #'lispm-journal--cleanup-waiters)

(defun lispm-journal-gc (dir &optional callback)
  "Run `git gc --auto --quiet' in journal repository DIR asynchronously.
Calls optional CALLBACK with exit status when done."
  (if (and (stringp dir) (file-exists-p (expand-file-name "HEAD" dir)))
      (let ((process-environment (cons (concat "GIT_DIR=" (directory-file-name dir))
                                       (lispm-git-environment))))
        (lispm-exec "git" '("gc" "--auto" "--quiet")
                    (lambda (exit _out _err)
                      (when callback (funcall callback exit)))))
    (when callback (run-at-time 0 nil callback 0))))

(defun lispm-journal--taken (agent snapshot)
  "Note that AGENT's SNAPSHOT is taken; run chained snapshots and wake waiters."
  (let ((then (plist-get snapshot :then)))
    (plist-put snapshot :busy nil)
    (plist-put snapshot :then nil)
    (mapc #'funcall then)
    (unless (lispm-journal-busy-p agent)
      (when-let* ((waiters (gethash agent lispm-journal--waiters)))
        (remhash agent lispm-journal--waiters)
        (dolist (waiter waiters)
          (with-demoted-errors "LispM: journal waiter: %S"
            (funcall waiter)))))))

(defun lispm-journal--begin-snapshot (agent top dir snapshot)
  "Record initial SNAPSHOT in journal DIR for AGENT's work tree TOP."
  (lispm-journal--snapshot
   top dir :index (lispm-journal--index dir agent) :ref (plist-get snapshot :ref)
   :message (format "%s turn %d begins" (lispm-agent-name agent) (lispm-agent-turn agent))
   :author (symbol-name (lispm-agent-name agent))
   :callback (lambda (_tree commit)
               (plist-put snapshot :before commit)
               (lispm-journal--taken agent snapshot))))

(defun lispm-journal-tool-needs-snapshot-p (tool input)
  "Return non-nil when calling TOOL with INPUT may mutate files on disk."
  (memq (lispm-tool-call-permission tool input) '(write shell exec lisp mcp)))

(defun lispm-journal--start-snapshot (agent snapshot &optional resumed)
  "Take SNAPSHOT for AGENT asynchronously, honoring RESUMED when non-nil."
  (let ((top (plist-get snapshot :top))
        (session (lispm-agent-id agent)))
    (plist-put snapshot :deferred nil)
    (lispm-journal--take
     agent snapshot
     (lambda ()
       (lispm-journal--ensure-directory-async
        (lispm-agent-root agent)
        (lambda (ready-dir)
          (cond
           ((not ready-dir)
            (lispm-journal--taken agent snapshot))
           (resumed
            (lispm-journal--records-async
             ready-dir session
             (lambda (records)
               (let* ((first (car records))
                      (begun (and first (not (plist-get first :finished)) first)))
                 (if begun
                     (progn
                       (plist-put snapshot :ref (plist-get begun :ref))
                       (plist-put snapshot :before (plist-get begun :commit))
                       (plist-put snapshot :unscoped t)
                       (lispm-journal--taken agent snapshot))
                   (lispm-journal--begin-snapshot agent top ready-dir snapshot))))))
           (t
            (lispm-journal--begin-snapshot agent top ready-dir snapshot))))
        (lispm-agent-workspace agent))))))

(defun lispm-journal-prepare (agent)
  "Prepare AGENT's turn snapshot, deferring when `lispm-journal-lazy' is non-nil."
  (if (not lispm-journal-lazy)
      (lispm-journal-begin agent)
    (when-let* (((and lispm-journal-git (executable-find "git")))
                (top (lispm-journal--top (lispm-agent-root agent))))
      (let* ((session (lispm-agent-id agent))
             (dir (lispm-journal--directory-path (lispm-agent-root agent)
                                                 (lispm-agent-workspace agent)))
             (snapshot (list :top top :dir dir
                             :ref (format "refs/turns/%s/%s" session (lispm-journal--stamp))
                             :deferred t)))
        (setf (alist-get (lispm-agent-turn agent) (lispm-agent-snapshots agent)) snapshot)
        (setf (lispm-agent-snapshots agent)
              (seq-take (lispm-agent-snapshots agent) lispm-journal-turns))
        snapshot))))

(defun lispm-journal-needs-begin-p (agent tool input)
  "Return non-nil if AGENT must complete its turn snapshot before TOOL with INPUT."
  (when (and (lispm-agent-p agent) (lispm-journal-tool-needs-snapshot-p tool input))
    (or (let ((snap (lispm-journal--current agent)))
          (and snap (plist-get snap :deferred)))
        (lispm-journal-busy-p agent))))

(defun lispm-journal-ensure-begun (agent callback)
  "Ensure AGENT's deferred turn snapshot has been taken, then call CALLBACK."
  (let ((snap (lispm-journal--current agent)))
    (when (and snap (plist-get snap :deferred))
      (lispm-journal--start-snapshot agent snap))
    (if (lispm-journal-busy-p agent)
        (lispm-journal-on-ready agent callback)
      (funcall callback))))

(defun lispm-journal-begin (agent &optional resumed)
  "Take a snapshot of AGENT's project as its turn begins, if it is in git.
RESUMED non-nil if the turn is one Emacs stopped in the middle of:
then it goes on from the snapshot taken as it first began, if any."
  (when-let* (((and lispm-journal-git (executable-find "git")))
              (top (lispm-journal--top (lispm-agent-root agent))))
    (let* ((session (lispm-agent-id agent))
           (dir (lispm-journal--directory-path (lispm-agent-root agent)
                                               (lispm-agent-workspace agent)))
           (snapshot (list :top top :dir dir
                           :ref (format "refs/turns/%s/%s" session (lispm-journal--stamp)))))
      (setf (alist-get (lispm-agent-turn agent) (lispm-agent-snapshots agent)) snapshot)
      (setf (lispm-agent-snapshots agent) (seq-take (lispm-agent-snapshots agent) lispm-journal-turns))
      (lispm-journal--start-snapshot agent snapshot resumed))))

(defun lispm-journal-busy-p (agent)
  "Non-nil while a snapshot of AGENT's is being taken.
That of the turn under way, or of the end of the one before, which
must see the files as that turn left them."
  (seq-some (lambda (entry) (plist-get (cdr entry) :busy))
            (lispm-agent-snapshots agent)))

(defun lispm-journal--format-provenance (snapshot)
  "Serialize SNAPSHOT's touch-set provenance plist as a commit body string."
  (let ((print-length nil)
        (print-level nil)
        (prov (list :scoped (not (plist-get snapshot :unscoped))
                    :touched (sort (copy-sequence (plist-get snapshot :touched)) #'string<)
                    :foreign (sort (copy-sequence (plist-get snapshot :foreign)) #'string<))))
    (prin1-to-string prov)))

(defun lispm-journal-provenance (record)
  "Read structured provenance plist from RECORD's commit body, or nil."
  (when-let* ((body (lispm-journal--git (plist-get record :dir) (plist-get record :top)
                                        "show" "-s" "--format=%b" (plist-get record :commit)))
              (trimmed (string-trim body))
              ((string-prefix-p "(" trimmed)))
    (condition-case nil
        (let ((form (car (read-from-string trimmed))))
          (and (proper-list-p form) (plist-member form :scoped) form))
      (error nil))))

(defun lispm-journal--filter-rel-changes (changes provenance)
  "Filter `(STATUS . REL-FILE)' CHANGES according to PROVENANCE plist."
  (cond
   ((null provenance) changes)
   ((plist-get provenance :scoped)
    (let ((touched (plist-get provenance :touched)))
      (seq-filter (lambda (entry) (member (cdr entry) touched)) changes)))
   (t
    (let ((touched (plist-get provenance :touched))
          (foreign (plist-get provenance :foreign)))
      (seq-filter (lambda (entry)
                    (or (member (cdr entry) touched)
                        (not (member (cdr entry) foreign))))
                  changes)))))

(defun lispm-journal-end (agent)
  "Take a snapshot of AGENT's project as its turn ends.
A turn that changed nothing attributable to AGENT leaves no snapshot."
  (when-let* ((snapshot (lispm-journal--current agent))
              (before (plist-get snapshot :before)))
    (let* ((dir (plist-get snapshot :dir))
           (top (plist-get snapshot :top))
           (ref (plist-get snapshot :ref))
           (scoped-noop (and (not (plist-get snapshot :unscoped))
                             (null (plist-get snapshot :touched))))
           (prov-str (lispm-journal--format-provenance snapshot))
           (message (format "%s turn %d\n\n%s"
                            (lispm-agent-name agent) (lispm-agent-turn agent) prov-str)))
      (lispm-journal--take
       agent snapshot
       (lambda ()
         (if scoped-noop
             (lispm-journal--git-later
              dir top (list "update-ref" "-d" ref)
              (lambda (_out)
                (plist-put snapshot :after nil)
                (lispm-journal--taken agent snapshot)))
           (lispm-journal--git-later
            dir top (list "rev-parse" (concat before "^{tree}"))
            (lambda (same)
              (lispm-journal--snapshot
               top dir
               :index (lispm-journal--index dir agent)
               :ref ref :message message
               :author (symbol-name (lispm-agent-name agent))
               :parent before :same (string-trim (or same ""))
               :callback
               (lambda (_tree commit)
                 (if (null commit)
                     (progn
                       (plist-put snapshot :after nil)
                       (lispm-journal--taken agent snapshot))
                   (let ((rec (list :dir dir :top top :commit commit :ref ref)))
                     (if (lispm-journal-changes rec)
                         (progn
                           (plist-put snapshot :after commit)
                           (lispm-journal--taken agent snapshot))
                       (lispm-journal--git-later
                        dir top (list "update-ref" "-d" ref)
                        (lambda (_out2)
                          (plist-put snapshot :after nil)
                          (lispm-journal--taken agent snapshot))))))))))))))))

(defun lispm-journal--parse-records (output)
  "Parse `git for-each-ref' OUTPUT into snapshot record plists."
  (when (and (stringp output) (not (string-empty-p output)))
    (mapcar (lambda (line)
              (pcase-let ((`(,ref ,commit ,subject) (split-string line "\t")))
                (list :ref ref :commit commit :subject subject
                      :time (file-name-nondirectory ref)
                      :finished (not (string-suffix-p " begins" subject)))))
            (split-string output "\n" t))))

(defun lispm-journal--records (dir session)
  "The turns of SESSION the journal DIR holds, newest first, as plists.
Each has :ref, :commit, :subject, :time (its ref's name) and
:finished, nil for a turn Emacs stopped in the middle of, whose
:commit is then its beginning."
  (when-let* ((output (let ((process-environment (cons (concat "GIT_DIR=" (directory-file-name dir))
                                                       (lispm-git-environment))))
                        (with-temp-buffer
                          (when (zerop (call-process "git" nil '(t nil) nil "for-each-ref" "--sort=-refname"
                                                     "--format=%(refname)%09%(objectname)%09%(subject)"
                                                     (format "refs/turns/%s/" session)))
                            (buffer-string))))))
    (lispm-journal--parse-records output)))

(defun lispm-journal--records-async (dir session callback)
  "Read turns of SESSION held in journal DIR asynchronously.
Calls CALLBACK with the parsed list of record plists."
  (let ((process-environment (cons (concat "GIT_DIR=" (directory-file-name dir))
                                   (lispm-git-environment))))
    (lispm-exec "git" (list "for-each-ref" "--sort=-refname"
                            "--format=%(refname)%09%(objectname)%09%(subject)"
                            (format "refs/turns/%s/" session))
                (lambda (exit output _err)
                  (funcall callback (and (eql exit 0)
                                         (lispm-journal--parse-records output)))))))

(defun lispm-journal-records (agent)
  "The turns with changes of AGENT's session its project's journal holds.
Newest first; each record is a plist as `lispm-journal--records'
gives it, with :dir and :top, and :turn, the turn's number, for a
turn of this Emacs session.  Only finished turns are listed."
  (when-let* (((and lispm-journal-git (executable-find "git")))
              (top (lispm-journal--top (lispm-agent-root agent)))
              (dir (let ((dir (lispm-journal--directory-path
                               (lispm-agent-root agent)
                               (lispm-agent-workspace agent))))
                     (and (file-exists-p dir) dir))))
    (mapcar (lambda (record)
              (append record
                      (list :dir dir :top top
                            :turn (car (seq-find (lambda (entry)
                                                   (equal (plist-get (cdr entry) :ref)
                                                          (plist-get record :ref)))
                                                 (lispm-agent-snapshots agent))))))
            (seq-filter (lambda (record) (plist-get record :finished))
                        (lispm-journal--records dir (lispm-agent-id agent))))))

(defun lispm-journal--raw-rel-changes (record)
  "Return raw `(STATUS . REL-FILE)' pairs between RECORD's parent and commit."
  (when-let* ((output (lispm-journal--git (plist-get record :dir) (plist-get record :top)
                                          "diff" "--no-renames" "--name-status" "-z"
                                          (concat (plist-get record :commit) "^")
                                          (plist-get record :commit))))
    (let ((fields (split-string output "\0" t)) changes)
      (while fields
        (let ((status (substring (pop fields) 0 1))
              (file (pop fields)))
          (push (cons status file) changes)))
      (nreverse changes))))

(defun lispm-journal-changes (record)
  "The files RECORD's turn changed: a list of `(STATUS . FILE)'.
STATUS is A (added), D (deleted) or M (changed); FILE is absolute.
Filtered by RECORD's per-turn provenance so concurrent turns in a shared
work tree never contaminate each other's file lists."
  (let* ((top (plist-get record :top))
         (prov (lispm-journal-provenance record))
         (filtered (lispm-journal--filter-rel-changes
                    (lispm-journal--raw-rel-changes record) prov)))
    (mapcar (lambda (entry)
              (cons (car entry) (expand-file-name (cdr entry) top)))
            filtered)))

(defun lispm-journal-text-before (record file)
  "The text FILE had as RECORD's turn began, or nil if it did not exist."
  (when-let* ((rel (lispm-journal--rel-path file (plist-get record :top))))
    (lispm-journal--git (plist-get record :dir) (plist-get record :top)
                        "cat-file" "blob"
                        (concat (plist-get record :commit) "^:" rel))))

(defun lispm-journal-diff (record)
  "The diff of what RECORD's turn changed, restricted to attributed files."
  (let* ((top (plist-get record :top))
         (rels (delq nil (mapcar (lambda (entry) (lispm-journal--rel-path (cdr entry) top))
                                 (lispm-journal-changes record)))))
    (if (null rels)
        ""
      (or (apply #'lispm-journal--git
                 (plist-get record :dir) top
                 "diff" "--no-color" "--no-renames"
                 (concat (plist-get record :commit) "^") (plist-get record :commit)
                 "--" rels)
          ""))))

;;;; CAS & Lock-Free 3-Way File Revert

(defun lispm-journal--blob-bytes (dir top rev-path)
  "Read raw unibyte blob REV-PATH from journal DIR (work tree TOP), or nil."
  (let ((process-environment (lispm-journal--environment dir top))
        (default-directory top)
        (coding-system-for-read 'no-conversion)
        (coding-system-for-write 'no-conversion))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (when (zerop (call-process "git" nil '(t nil) nil "cat-file" "blob" rev-path))
        (buffer-string)))))

(defun lispm-journal--disk-bytes (file)
  "Read raw unibyte contents of FILE on disk, or nil when absent."
  (when (file-exists-p file)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (buffer-string))))

(defun lispm-journal--binary-bytes-p (bytes)
  "Non-nil when unibyte string BYTES contains a NUL byte."
  (and (stringp bytes) (string-search "\0" bytes) t))

(defun lispm-journal--merge-bytes-3way (current-bytes after-bytes before-bytes)
  "Compute 3-way reverse merge (`current', base=`after', target=`before').
Return `(:ok . MERGED-BYTES)' on clean hunk merge, or `(:conflict . REASON)'."
  (if (or (lispm-journal--binary-bytes-p current-bytes)
          (lispm-journal--binary-bytes-p after-bytes)
          (lispm-journal--binary-bytes-p before-bytes))
      (cons :conflict "binary file modified after turn")
    (let ((cur-f (make-temp-file "lispm-rev-cur-"))
          (aft-f (make-temp-file "lispm-rev-aft-"))
          (bef-f (make-temp-file "lispm-rev-bef-"))
          (coding-system-for-read 'no-conversion)
          (coding-system-for-write 'no-conversion))
      (unwind-protect
          (progn
            (write-region current-bytes nil cur-f nil 'silent)
            (write-region after-bytes nil aft-f nil 'silent)
            (write-region before-bytes nil bef-f nil 'silent)
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (let ((exit (call-process "git" nil '(t nil) nil
                                        "merge-file" "-p"
                                        "-L" "current" "-L" "turn-end" "-L" "turn-begin"
                                        cur-f aft-f bef-f)))
                (if (eql exit 0)
                    (cons :ok (buffer-string))
                  (cons :conflict "overlapping edits after turn")))))
        (dolist (f (list cur-f aft-f bef-f))
          (when (file-exists-p f) (delete-file f)))))))

(defun lispm-journal--plan-one-file (record status file)
  "Compute atomic revert action plist for `(STATUS . FILE)' of RECORD.
Signal `lispm-revert-conflict' if post-turn changes conflict."
  (let* ((dir (plist-get record :dir))
         (top (plist-get record :top))
         (commit (plist-get record :commit))
         (rel (or (lispm-journal--rel-path file top)
                  (file-relative-name file top)))
         (before (unless (equal status "A")
                   (lispm-journal--blob-bytes dir top (concat commit "^:" rel))))
         (after (unless (equal status "D")
                  (lispm-journal--blob-bytes dir top (concat commit ":" rel))))
         (current (lispm-journal--disk-bytes file))
         (cur-hash (and current (secure-hash 'sha256 current))))
    (pcase status
      ("A"
       (cond
        ((null current) (list :op 'noop :file file))
        ((equal current after) (list :op 'delete :file file :expected cur-hash))
        (t (signal 'lispm-revert-conflict
                   (list (format "Cannot revert %s: file created in turn was modified afterwards"
                                 (abbreviate-file-name file)))))))
      ("D"
       (cond
        ((null before) (list :op 'noop :file file))
        ((null current) (list :op 'write :file file :bytes before :expected :missing))
        ((equal current before) (list :op 'noop :file file))
        (t (signal 'lispm-revert-conflict
                   (list (format "Cannot revert %s: deleted file was recreated with new contents"
                                 (abbreviate-file-name file)))))))
      (_
       (cond
        ((null before)
         (signal 'lispm-revert-conflict
                 (list (format "Cannot revert %s: baseline snapshot blob missing"
                               (abbreviate-file-name file)))))
        ((null current)
         (signal 'lispm-revert-conflict
                 (list (format "Cannot revert %s: file was deleted after the turn"
                               (abbreviate-file-name file)))))
        ((equal current before) (list :op 'noop :file file))
        ((equal current after)
         (list :op 'write :file file :bytes before :expected cur-hash))
        ((null after)
         (signal 'lispm-revert-conflict
                 (list (format "Cannot revert %s: post-turn snapshot blob missing"
                               (abbreviate-file-name file)))))
        (t
         (pcase-let ((`(,tag . ,val) (lispm-journal--merge-bytes-3way current after before)))
           (if (eq tag :ok)
               (list :op 'write :file file :bytes val :expected cur-hash :merged t)
             (signal 'lispm-revert-conflict
                     (list (format "Cannot revert %s: %s"
                                   (abbreviate-file-name file) val)))))))))))

(defun lispm-journal-revert-plan (record changes)
  "Validate and return atomic revert actions for CHANGES of RECORD.
All files are checked up front so conflicts abort before any write."
  (mapcar (pcase-lambda (`(,status . ,file))
            (lispm-journal--plan-one-file record status file))
          changes))

(defun lispm-journal-apply-revert-action (action &optional confirm-delete-fn)
  "Execute one revert ACTION plist on disk and synchronize open buffers.
Optional CONFIRM-DELETE-FN predicates deletion of added files."
  (let* ((op (plist-get action :op))
         (file (plist-get action :file))
         (buffer (find-buffer-visiting file)))
    (pcase op
      ('noop nil)
      ('delete
       (when (or (null confirm-delete-fn) (funcall confirm-delete-fn file))
         (let ((actual (lispm-file-sha256 file)))
           (unless (equal actual (plist-get action :expected))
             (signal 'lispm-revert-conflict
                     (list (format "Cannot delete %s: file changed concurrently on disk"
                                   (abbreviate-file-name file))))))
         (when buffer
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer))
         (when (file-exists-p file)
           (delete-file file))))
      ('write
       (let ((bytes (plist-get action :bytes))
             (expected (plist-get action :expected))
             (coding-system-for-write 'no-conversion))
         (lispm-write-file-atomic file bytes expected)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (let ((old (save-restriction
                          (widen)
                          (buffer-substring-no-properties (point-min) (point-max))))
                   (inhibit-message t))
               (revert-buffer t t t)
               (run-hook-with-args 'lispm-buffer-change-functions buffer old
                                   (save-restriction
                                     (widen)
                                     (buffer-substring-no-properties (point-min) (point-max))))))))))))

(defun lispm-journal-restore (record file)
  "Give FILE back, on disk, the contents it had as RECORD's turn began."
  (lispm-journal-apply-revert-action
   (lispm-journal--plan-one-file record "M" file)))

(defun lispm-journal-forget (record)
  "Remove RECORD's turn from the journal, once it is reverted."
  (lispm-journal--git (plist-get record :dir) (plist-get record :top)
                      "update-ref" "-d" (plist-get record :ref)))

(provide 'lispm-journal)
;;; lispm-journal.el ends here
