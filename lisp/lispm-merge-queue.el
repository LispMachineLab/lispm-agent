;;; lispm-merge-queue.el --- Serialized verified workspace merge queue  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

;; Per-`(origin . resolved-target-ref)' asynchronous FIFO merge queue for
;; isolated agent workspaces (`git-worktree' and `cow-clone').  Delegates
;; 3-way merge synthesis and CAS updates to `lispm-workspace-reconcile'
;; while serializing per target branch, confining verification commands in
;; `lispm-sandbox', and killing whole process groups on timeout.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-util)
(require 'lispm-core)
(require 'lispm-exec)
(require 'lispm-sandbox)
(require 'lispm-workspace)
(require 'lispm-workspace-merge)
(require 'lispm-tools)

(defcustom lispm-merge-queue-timeout 120
  "Default timeout in seconds for merge-queue verification commands."
  :type 'number
  :group 'lispm)

(defvar lispm-merge-queue--queues (make-hash-table :test #'equal)
  "Map from `(CANON-ORIGIN . TARGET-KEY)' to `(:running BOOL :items LIST)'.")

(defun lispm-merge-queue--git-head-ref (origin)
  "Read symbolic `HEAD' ref of local git ORIGIN without spawning git, or nil."
  (unless (file-remote-p origin)
    (let* ((dotgit (expand-file-name ".git" origin))
           (gitdir
            (cond
             ((file-directory-p dotgit) dotgit)
             ((file-regular-p dotgit)
              (with-temp-buffer
                (insert-file-contents dotgit nil 0 1024)
                (when (looking-at "gitdir:[ \t]*\\([^\r\n]+\\)")
                  (expand-file-name (match-string 1) origin))))
             ((file-regular-p (expand-file-name "HEAD" origin)) origin)))
           (head-file (and gitdir (expand-file-name "HEAD" gitdir))))
      (when (and head-file (file-readable-p head-file))
        (with-temp-buffer
          (insert-file-contents head-file nil 0 1024)
          (when (looking-at "ref:[ \t]*\\([^\r\n]+\\)")
            (string-trim (match-string 1))))))))

(defun lispm-merge-queue--key (ws target-ref)
  "Return canonical queue key for workspace WS and TARGET-REF."
  (let ((canon (file-name-as-directory
                (file-truename (expand-file-name (lispm-workspace-origin ws))))))
    (cons canon
          (if (memq (lispm-workspace-kind ws) '(cow-clone shared))
              :cow
            (if (and (stringp target-ref)
                     (not (string-empty-p target-ref))
                     (not (equal target-ref "HEAD")))
                (if (string-prefix-p "refs/" target-ref)
                    target-ref
                  (concat "refs/heads/" target-ref))
              (or (lispm-merge-queue--git-head-ref canon) "HEAD"))))))

(defun lispm-merge-queue--run-command (directory command timeout callback)
  "Run shell COMMAND inside `lispm-sandbox' in DIRECTORY with TIMEOUT seconds.
Invoke CALLBACK with `(EXIT OUTPUT TIMED-OUT-P SANDBOX-ERR)'."
  (let* ((dir (file-name-as-directory (expand-file-name directory)))
         (default-directory dir)
         (raw-cmd (with-connection-local-variables
                    (lispm-exec-shell-command
                     shell-file-name shell-command-switch command
                     (file-remote-p dir)))))
    (condition-case sbox-err
        (lispm-sandbox-prepare-async
         raw-cmd
         (lambda (run err-msg)
           (if (not run)
               (funcall callback -1 "" nil (or err-msg "Sandbox unavailable"))
             (let* ((default-directory dir)
                    (buf (generate-new-buffer " *lispm-mq-verify*"))
                    (timed-out nil)
                    (settled nil)
                    (timer nil)
                    (finish
                     (lambda (p)
                       (unless settled
                         (setq settled t)
                         (when (timerp timer) (cancel-timer timer))
                         (cl-loop repeat 32
                                  while (ignore-errors (accept-process-output p 0 nil t)))
                         (let ((out (if (buffer-live-p buf)
                                        (with-current-buffer buf (buffer-string))
                                      "")))
                           (when (buffer-live-p buf) (kill-buffer buf))
                           (funcall callback (process-exit-status p)
                                    (string-trim out) timed-out nil)))))
                    (proc (make-process
                           :name "lispm-mq-verify"
                           :buffer buf
                           :noquery t
                           :connection-type 'pipe
                           :file-handler t
                           :command (lispm-sandbox-run-command run)
                           :sentinel
                           (lambda (p _ev)
                             (unless (process-live-p p)
                               (funcall finish p))))))
               (lispm-sandbox-attach run proc)
               (if (not (process-live-p proc))
                   (funcall finish proc)
                 (setq timer
                       (run-at-time
                        (max 0.2 (or timeout lispm-merge-queue-timeout)) nil
                        (lambda ()
                          (unless settled
                            (setq timed-out t)
                            (when (process-live-p proc)
                              (lispm-exec-kill proc))
                            (unless (process-live-p proc)
                              (funcall finish proc))))))))))
         nil "lispm-mq-verify" (list :allow-write (list dir)))
      (error
       (funcall callback -1 "" nil (error-message-string sbox-err))))))

(defun lispm-merge-queue--verifier (command timeout)
  "Build a `lispm-workspace-reconcile' `:verify-function' for COMMAND and TIMEOUT."
  (when (and (stringp command) (not (string-blank-p command)))
    (lambda (candidate-dir next)
      (lispm-merge-queue--run-command
       candidate-dir command timeout
       (lambda (exit out timed-out sbox-err)
         (if sbox-err
             (funcall next nil (list :sandbox-error sbox-err
                                     :exit exit :output sbox-err))
           (funcall next (and (not timed-out) (eql exit 0))
                    (list :exit exit :timed-out timed-out :output out))))))))

(defun lispm-merge-queue--execute-item (item done)
  "Execute queued merge ITEM plist and pass final result plist to DONE."
  (let* ((ws (plist-get item :workspace))
         (verify-fn (lispm-merge-queue--verifier
                     (plist-get item :verify-command)
                     (plist-get item :verify-timeout)))
         (cleanup (plist-get item :cleanup-on-merge)))
    (lispm-workspace-reconcile
     ws
     (lambda (res)
       (cond
        ((plist-get res :sandbox-error)
         (funcall done (list :status 'error
                             :error (plist-get res :sandbox-error)
                             :workspace (lispm-workspace-id ws))))
        ((and cleanup (eq (plist-get res :status) 'ok))
         (lispm-workspace-remove
          ws (lambda (_rep _errp) (funcall done (plist-put res :cleaned t)))
          :force t))
        (t (funcall done res))))
     :target-ref (plist-get item :target-ref)
     :message (plist-get item :message)
     :commit-uncommitted (plist-get item :commit-uncommitted)
     :max-retries (or (plist-get item :max-retries) 4)
     :verify-function verify-fn
     :sync-worktree (plist-get item :sync-worktree))))

(defun lispm-merge-queue--drain (key)
  "Advance the next waiting merge item on queue KEY when idle."
  (when-let* ((slot (gethash key lispm-merge-queue--queues)))
    (unless (plist-get slot :running)
      (let ((items (plist-get slot :items)))
        (if (null items)
            (remhash key lispm-merge-queue--queues)
          (let ((next (car items)))
            (plist-put slot :items (cdr items))
            (plist-put slot :running t)
            (lispm-merge-queue--execute-item
             next
             (lambda (res)
               (plist-put slot :running nil)
               (unwind-protect
                   (funcall (plist-get next :callback) res)
                 (lispm-merge-queue--drain key))))))))))

(cl-defun lispm-merge-queue-enqueue (workspace callback &key target-ref verify-command
                                               verify-timeout message commit-uncommitted
                                               cleanup-on-merge max-retries
                                               (sync-worktree t))
  "Enqueue WORKSPACE for serialized verified merge reconciliation.
CALLBACK receives a result plist keyed by `:status' (`ok', `noop',
`conflict', `verify-failed', or `error')."
  (let ((ws (lispm-workspace-resolve workspace)))
    (if (null ws)
        (funcall callback (list :status 'error :error "Workspace not found"))
      (let* ((key (lispm-merge-queue--key ws target-ref))
             (slot (or (gethash key lispm-merge-queue--queues)
                       (let ((s (list :running nil :items nil)))
                         (puthash key s lispm-merge-queue--queues)
                         s)))
             (item (list :workspace ws
                         :callback callback
                         :target-ref target-ref
                         :verify-command verify-command
                         :verify-timeout (or verify-timeout lispm-merge-queue-timeout)
                         :message message
                         :commit-uncommitted commit-uncommitted
                         :cleanup-on-merge cleanup-on-merge
                         :max-retries max-retries
                         :sync-worktree sync-worktree)))
        (plist-put slot :items (append (plist-get slot :items) (list item)))
        (lispm-merge-queue--drain key)))))

(defun lispm-merge-queue-format-result (name res)
  "Return `(TEXT . ERRORP)' describing merge-queue result RES for NAME."
  (pcase (plist-get res :status)
    ('ok
     (cons (format "Landed %s%s%s%s."
                   name
                   (if (plist-get res :target-ref)
                       (format " into %s" (plist-get res :target-ref))
                     "")
                   (if (plist-get res :commit)
                       (format " (%s%s)"
                               (substring (plist-get res :commit) 0 7)
                               (if (plist-get res :fast-forward) ", fast-forward" ""))
                     "")
                   (if (plist-get res :verified) " [verified]" ""))
           nil))
    ('noop
     (cons (format "Nothing to merge from %s." name) nil))
    ('conflict
     (cons (format "Conflicts merging %s:\n%s\n\n%s"
                   name
                   (mapconcat (lambda (f) (concat "- " f))
                              (plist-get res :conflicts) "\n")
                   (or (plist-get res :messages) ""))
           t))
    ('verify-failed
     (cons (format "Verification failed for %s (%s):\n%s"
                   name
                   (if (plist-get res :timed-out)
                       "timed out"
                     (format "exit %s" (plist-get res :exit)))
                   (or (plist-get res :output) ""))
           t))
    (_ (cons (or (plist-get res :error) "Merge queue failed") t))))

;;;; Tool

(defun lispm-merge-queue--resolve-workspace (agent workspace-id)
  "Resolve WORKSPACE-ID (ID, name, branch, or path) or AGENT's workspace."
  (cond ((and workspace-id (not (string-empty-p (string-trim workspace-id))))
         (lispm-workspace-resolve workspace-id
                                  (and (lispm-principal-p agent)
                                       (lispm-principal-root agent))))
        ((and (lispm-agent-p agent) (lispm-agent-workspace agent))
         (lispm-agent-workspace agent))))

(defun lispm-merge-queue--subagent-action (agent tool input)
  "Deny isolated subagents from merging directly into an outer origin.
Subagents must return their workspace ID to their parent agent for review."
  (when (and (lispm-agent-p agent)
             (lispm-agent-parent agent)
             (member (lispm-tool-name tool)
                     '("workspace_enqueue_merge" "worktree_reconcile"))
             (lispm-tool-outside-write-p agent tool input))
    (cons 'deny
          (format "%s runs in an isolated subagent workspace; return the workspace ID to parent session %s to review and merge."
                  (lispm-agent-name agent)
                  (lispm-agent-parent agent)))))

(add-hook 'lispm-tool-action-functions #'lispm-merge-queue--subagent-action)

(lispm-deftool workspace_enqueue_merge
    ((workspace_id string "Workspace ID (or omit to use your own attached workspace)."
                   :optional t)
     (target string "Target branch or ref (default: origin HEAD branch)." :optional t)
     (verify_command string "Shell command (e.g. `make test`) that must exit 0 on the merged tree before advancing TARGET."
                     :optional t)
     (verify_timeout integer "Timeout in seconds for verify_command (default 120)."
                     :optional t)
     (commit_uncommitted boolean "Auto-commit dirty files in the workspace first."
                         :optional t)
     (cleanup boolean "Remove the workspace after a clean merge." :optional t)
     (sync_worktree boolean "Update origin's checked-out working tree too (default true; pass false for ref-only)."
                    :optional t))
  "Enqueue an isolated workspace into the serialized merge queue, optionally
gating target-ref advancement on a passing verification command."
  :permission shell
  :deferred t
  :keywords '("merge queue" "reconcile worktree" "isolated workspace" "verify merge")
  :class (lambda (_ws _target verify_command &rest _)
           (unless (and (stringp verify_command) (not (string-blank-p verify_command)))
             'write))
  :targets (lambda (&optional workspace_id &rest _)
             (when-let* ((ws (lispm-merge-queue--resolve-workspace
                              lispm-current-agent workspace_id))
                         (origin (lispm-workspace-origin ws)))
               (list origin)))
  :async t
  :concurrency 'parallel
  (let* ((agent lispm-current-agent)
         (ws (lispm-merge-queue--resolve-workspace agent workspace_id))
         (raw-sync (assq 'sync_worktree (plist-get lispm-current-call :input)))
         (sync-p (if raw-sync sync_worktree t)))
    (if (null ws)
        (funcall done "No workspace specified or attached to this agent." t)
      (lispm-merge-queue-enqueue
       ws
       (lambda (res)
         (pcase-let ((`(,text . ,errp)
                      (lispm-merge-queue-format-result (lispm-workspace-id ws) res)))
           (funcall done text errp)))
       :target-ref target
       :verify-command verify_command
       :verify-timeout verify_timeout
       :commit-uncommitted commit_uncommitted
       :cleanup-on-merge cleanup
       :sync-worktree sync-p))))

(provide 'lispm-merge-queue)
;;; lispm-merge-queue.el ends here
