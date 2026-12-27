;;; lispm-memory-git.el --- Batched git commits for lispm memory and sessions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Debounced and partitioned git archival commits under `lispm-directory'
;; for memory, tasks, and finished turns.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-util)
(require 'lispm-core)

(defcustom lispm-git t
  "Whether to commit memory, tasks and finished turns to git.
The repository is `lispm-directory' itself."
  :type 'boolean
  :group 'lispm)


;;;; Git

(defcustom lispm-git-scope 'directory
  "Repository partitioning scope for archival commits under `lispm-directory'.
`directory' uses a single repository at `lispm-directory'.
`partitioned' creates independent per-scope Git repos for each project,
role, character, or system directory so writes never share `index.lock'."
  :type '(choice (const :tag "Single lispm-directory repo" directory)
                 (const :tag "Independent per-scope repos" partitioned))
  :group 'lispm)

(defcustom lispm-git-debounce 0.2
  "Seconds to batch explicit memory, task, or consolidation Git commits."
  :type 'number
  :group 'lispm)

(defcustom lispm-git-turn-delay 1.5
  "Seconds to coalesce low-priority turn-end archival snapshots."
  :type 'number
  :group 'lispm)

(defvar lispm-git--queue nil "Changes not yet committed: `(AUTHOR MESSAGE . PATHS)'.")
(defvar lispm-git--timer nil "Timer of the next commit.")
(defvar lispm-git--deadline nil "Epoch timestamp when `lispm-git--timer' is scheduled to fire.")
(defvar lispm-git--process nil "The git process running, if any.")
(defvar lispm-git--retries 0 "Consecutive `.git/index.lock' retry count for default repo.")
(defvar lispm-git--partitions (make-hash-table :test #'equal)
  "Partition repo root -> state plist (:queue :timer :deadline :process :retries).")

(defun lispm-git--default-repo ()
  "Return the canonical default archival repository root."
  (file-name-as-directory (expand-file-name lispm-directory)))

(defun lispm-git--repo-root (agent paths)
  "Select the Git repository root for AGENT and modified PATHS."
  (let ((base (lispm-git--default-repo)))
    (if (not (eq lispm-git-scope 'partitioned))
        base
      (or (when-let* ((first (car paths))
                      (canon (expand-file-name first))
                      (rel (cond
                            ((and (string-prefix-p base canon)
                                  (not (equal canon base)))
                             (file-relative-name canon base))
                            ((let ((t-base (file-name-as-directory (file-truename base)))
                                   (t-file (file-truename canon)))
                               (when (and (string-prefix-p t-base t-file)
                                          (not (equal t-file t-base)))
                                 (file-relative-name t-file t-base)))))))
            (cond
             ((string-match "\\`\\(\\(?:projects\\|roles\\|characters\\)/[^/]+/\\)" rel)
              (expand-file-name (match-string 1 rel) base))
             ((string-prefix-p "system/" rel)
              (expand-file-name "system/" base))))
          (when (lispm-agent-p agent)
            (file-name-as-directory (expand-file-name (lispm-home-directory agent))))
          base))))

(defun lispm-git--repo-slot (repo)
  "Return mutable state plist for REPO."
  (if (equal repo (lispm-git--default-repo))
      nil
    (or (gethash repo lispm-git--partitions)
        (let ((slot (list :queue nil :timer nil :deadline nil :process nil :retries 0)))
          (puthash repo slot lispm-git--partitions)
          slot))))

(defun lispm-git--slot-get (repo key)
  "Get KEY (`:queue', `:timer', `:deadline', `:process', or `:retries') for REPO."
  (if (equal repo (lispm-git--default-repo))
      (pcase key
        (:queue lispm-git--queue)
        (:timer lispm-git--timer)
        (:deadline lispm-git--deadline)
        (:process lispm-git--process)
        (:retries lispm-git--retries))
    (plist-get (gethash repo lispm-git--partitions) key)))

(defun lispm-git--slot-set (repo key value)
  "Set KEY to VALUE on REPO's state."
  (if (equal repo (lispm-git--default-repo))
      (pcase key
        (:queue (setq lispm-git--queue value))
        (:timer (setq lispm-git--timer value))
        (:deadline (setq lispm-git--deadline value))
        (:process (setq lispm-git--process value))
        (:retries (setq lispm-git--retries value)))
    (let ((slot (lispm-git--repo-slot repo)))
      (puthash repo (plist-put slot key value) lispm-git--partitions)))
  value)

(defun lispm-git--schedule (repo delay &optional urgent)
  "Schedule an async flush for REPO after DELAY seconds.
When URGENT is non-nil and an existing timer fires later, replace it."
  (let* ((existing (lispm-git--slot-get repo :timer))
         (existing-dl (lispm-git--slot-get repo :deadline))
         (wait (max 0.01 (or delay lispm-git-debounce)))
         (target (+ (float-time) wait)))
    (when (and existing urgent existing-dl (< target existing-dl))
      (cancel-timer existing)
      (lispm-git--slot-set repo :timer nil)
      (lispm-git--slot-set repo :deadline nil)
      (setq existing nil))
    (unless existing
      (lispm-git--slot-set repo :deadline target)
      (lispm-git--slot-set
       repo :timer (run-at-time wait nil #'lispm-git--flush repo)))))

(defun lispm-git-p ()
  "Non-nil if changes to `lispm-directory' are committed to git.
See `lispm-git'."
  (and lispm-git (executable-find "git") t))

(defun lispm-git-settled-p ()
  "Non-nil when every queued Git archival commit has finished."
  (and (null lispm-git--queue)
       (null lispm-git--timer)
       (null lispm-git--process)
       (catch 'busy
         (maphash (lambda (_repo slot)
                    (when (or (plist-get slot :queue)
                              (plist-get slot :timer)
                              (plist-get slot :process))
                      (throw 'busy nil)))
                  lispm-git--partitions)
         t)))

(defun lispm-git-commit (agent message &optional paths delay)
  "Record a change by AGENT, described by MESSAGE, for the next commit.
Optional PATHS lists files modified by this change; when every entry in a
batch specifies paths inside the repository root, only those paths are staged.
Optional DELAY overrides the batching delay (default `lispm-git-debounce')."
  (when (lispm-git-p)
    (let* ((repo (lispm-git--repo-root agent paths))
           (author (format "%s" (if (lispm-agent-p agent) (lispm-agent-name agent) agent)))
           (entry (cons author (cons message paths))))
      (lispm-git--slot-set repo :queue
                           (append (lispm-git--slot-get repo :queue) (list entry)))
      (lispm-git--schedule repo (or delay lispm-git-debounce) (null delay)))))

(defun lispm-git--pathspecs (repo entries)
  "Return relative pathspecs inside REPO when every entry lists paths."
  (let (all-paths
        (complete t))
    (dolist (e entries)
      (let ((ps (cddr e)))
        (if (null ps)
            (setq complete nil)
          (dolist (p ps)
            (let ((canon (expand-file-name p)))
              (if (file-in-directory-p canon repo)
                  (push (file-relative-name canon repo) all-paths)
                (setq complete nil)))))))
    (when complete
      (delete-dups (nreverse all-paths)))))

(defconst lispm-git--exclude-patterns
  '("*.images/" "journal.git/" "merkle.git/" "inbox/" "inbox.org"
    "inbox.org.migrated" "sandbox/" ".rag-index.eld")
  "Git exclude patterns maintained in `.git/info/exclude' for archival repos.")

(defun lispm-git--ensure-excludes (repo)
  "Ensure `lispm-git--exclude-patterns' are listed in REPO's `.git/info/exclude'."
  (let* ((info-dir (expand-file-name ".git/info" repo))
         (exclude-file (expand-file-name "exclude" info-dir))
         (existing (when (file-readable-p exclude-file)
                     (with-temp-buffer
                       (insert-file-contents exclude-file)
                       (split-string (buffer-string) "\r?\n" t))))
         (missing (seq-remove (lambda (pat) (member pat existing))
                              lispm-git--exclude-patterns)))
    (when missing
      (make-directory info-dir t)
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region (concat (mapconcat #'identity missing "\n") "\n")
                      nil exclude-file t 'silent)))))

(defun lispm-git--finish-flush (repo entries lock-conflict-p)
  "Finalize a flush for REPO and ENTRIES; retry when LOCK-CONFLICT-P."
  (lispm-git--slot-set repo :process nil)
  (let ((retries (or (lispm-git--slot-get repo :retries) 0)))
    (if (and lock-conflict-p (< retries 5))
        (progn
          (lispm-git--slot-set
           repo :queue (append entries (lispm-git--slot-get repo :queue)))
          (lispm-git--slot-set repo :retries (1+ retries))
          (lispm-git--schedule repo (* lispm-git-debounce (expt 2 retries))))
      (lispm-git--slot-set repo :retries 0)
      (if (lispm-git--slot-get repo :queue)
          (lispm-git--schedule repo lispm-git-debounce)
        (unless (or (equal repo (lispm-git--default-repo))
                    (lispm-git--slot-get repo :timer)
                    (process-live-p (lispm-git--slot-get repo :process)))
          (remhash repo lispm-git--partitions))))))

(defun lispm-git--run-async (repo pname args callback)
  "Run `git' with ARGS asynchronously in REPO under process name PNAME.
Tracks the process in REPO's `:process' slot and invokes CALLBACK with
`(STATUS OUTPUT)' once the process terminates."
  (let ((process-environment (lispm-git-environment))
        (default-directory repo)
        (buf (generate-new-buffer " *lispm-git*")))
    (condition-case err
        (lispm-git--slot-set
         repo :process
         (make-process
          :name pname :buffer buf :noquery t :connection-type 'pipe
          :command (cons "git" args)
          :sentinel
          (lambda (p _event)
            (unless (process-live-p p)
              (let ((status (process-exit-status p))
                    (output (when (buffer-live-p buf)
                              (with-current-buffer buf (buffer-string)))))
                (when (buffer-live-p buf) (kill-buffer buf))
                (when (eq (lispm-git--slot-get repo :process) p)
                  (lispm-git--slot-set repo :process nil))
                (funcall callback status output))))))
      (error
       (when (buffer-live-p buf) (kill-buffer buf))
       (funcall callback 1 (error-message-string err))))))

(defun lispm-git--lock-conflict-p (repo output)
  "Return non-nil when OUTPUT or REPO's index lock indicates a conflict."
  (or (string-search "index.lock" (or output ""))
      (file-exists-p (expand-file-name ".git/index.lock" repo))))

(defun lispm-git--stage-and-commit (repo pname entries author message pathspecs)
  "Stage PATHSPECS (or all changes) and commit ENTRIES in REPO asynchronously."
  (let* ((add-args (if pathspecs (append '("add" "-A" "--") pathspecs) '("add" "-A")))
         (commit-args (list "-c" (concat "user.name=" author)
                            "-c" (concat "user.email=" author "@lispm.invalid")
                            "commit" "-q" "-m" message))
         (stage
          (lambda ()
            (lispm-git--ensure-excludes repo)
            (if (file-exists-p (expand-file-name ".git/index.lock" repo))
                (lispm-git--finish-flush repo entries t)
              (lispm-git--run-async
               repo pname add-args
               (lambda (add-status add-out)
                 (if (not (eql add-status 0))
                     (lispm-git--finish-flush
                      repo entries (lispm-git--lock-conflict-p repo add-out))
                   (lispm-git--run-async
                    repo pname '("diff" "--cached" "--quiet")
                    (lambda (diff-status _diff-out)
                      (if (eql diff-status 0)
                          (lispm-git--finish-flush repo entries nil)
                        (lispm-git--run-async
                         repo pname commit-args
                         (lambda (commit-status commit-out)
                           (lispm-git--finish-flush
                            repo entries
                            (and (not (eql commit-status 0))
                                 (lispm-git--lock-conflict-p repo commit-out)))))))))))))))
    (if (file-directory-p (expand-file-name ".git" repo))
        (funcall stage)
      (lispm-git--run-async
       repo pname '("init" "-q")
       (lambda (init-status init-out)
         (if (not (eql init-status 0))
             (lispm-git--finish-flush
              repo entries (lispm-git--lock-conflict-p repo init-out))
           (funcall stage)))))))

(defun lispm-git--flush (&optional repo)
  "Commit queued changes for REPO (default `lispm-directory') asynchronously."
  (let ((repo (file-name-as-directory (expand-file-name (or repo (lispm-git--default-repo))))))
    (lispm-git--slot-set repo :timer nil)
    (lispm-git--slot-set repo :deadline nil)
    (let ((proc (lispm-git--slot-get repo :process))
          (queue (lispm-git--slot-get repo :queue)))
      (cond
       (proc
        (lispm-git--schedule repo lispm-git-debounce))
       (queue
        (let* ((entries queue)
               (authors (delete-dups (mapcar #'car entries)))
               (author (if (cdr authors) "lispm" (car authors)))
               (message (if (cdr entries)
                            (concat (format "%s: %d changes\n\n" author (length entries))
                                    (mapconcat #'cadr entries "\n"))
                          (cadar entries)))
               (pathspecs (lispm-git--pathspecs repo entries))
               (pname (if (equal repo (lispm-git--default-repo))
                          "lispm-git"
                        (format "lispm-git:%s" (file-name-nondirectory
                                                (directory-file-name repo))))))
          (lispm-git--slot-set repo :queue nil)
          (make-directory repo t)
          (lispm-git--stage-and-commit repo pname entries author message pathspecs)))))))

(defun lispm-git--on-kill-emacs ()
  "Cancel pending archival timers cleanly without blocking Emacs shutdown."
  (when lispm-git--timer
    (cancel-timer lispm-git--timer)
    (setq lispm-git--timer nil
          lispm-git--deadline nil))
  (maphash (lambda (repo slot)
             (when-let* ((timer (plist-get slot :timer)))
               (cancel-timer timer)
               (setq slot (plist-put slot :timer nil))
               (puthash repo (plist-put slot :deadline nil)
                        lispm-git--partitions)))
           lispm-git--partitions))

(add-hook 'kill-emacs-hook #'lispm-git--on-kill-emacs)

(defun lispm-git--commit-turn (agent _reply)
  "Schedule low-priority archival commit for AGENT's finished turn."
  (let* ((buf (lispm-agent-buffer agent))
         (file (and (buffer-live-p buf) (buffer-file-name buf))))
    (lispm-git-commit agent
                      (format "%s: turn %d" (lispm-agent-name agent)
                              (lispm-agent-turn agent))
                      (and file (list file))
                      lispm-git-turn-delay)))

(add-hook 'lispm-turn-end-functions #'lispm-git--commit-turn)


(provide 'lispm-memory-git)
;;; lispm-memory-git.el ends here
