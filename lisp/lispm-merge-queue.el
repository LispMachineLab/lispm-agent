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

;; Per-`(origin . target-ref)' asynchronous FIFO merge queue for isolated
;; agent workspaces (`git-worktree' and `cow-clone').  Synthesizes a
;; lock-free 3-way candidate merge against the latest target ref, runs an
;; optional verification command (with a mandatory process-group timeout)
;; inside an ephemeral detached checkout, and advances the target ref via
;; CAS `git update-ref' if and only if verification exits 0.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-util)
(require 'lispm-core)
(require 'lispm-exec)
(require 'lispm-workspace)
(require 'lispm-tools)

(defcustom lispm-merge-queue-timeout 120
  "Default timeout in seconds for merge-queue verification commands."
  :type 'number
  :group 'lispm)

(defvar lispm-merge-queue--queues (make-hash-table :test #'equal)
  "Map from `(CANON-ORIGIN . TARGET-KEY)' to `(:running BOOL :items LIST)'.")

(defun lispm-merge-queue--key (origin target-ref)
  "Return canonical queue key for ORIGIN and TARGET-REF."
  (cons (file-name-as-directory (file-truename (expand-file-name origin)))
        (or target-ref "HEAD")))

(defun lispm-merge-queue--run-command (directory command timeout callback)
  "Run shell COMMAND asynchronously in DIRECTORY with TIMEOUT seconds.
Invoke CALLBACK with `(EXIT OUTPUT TIMED-OUT-P)'."
  (let* ((default-directory (file-name-as-directory (expand-file-name directory)))
         (buf (generate-new-buffer " *lispm-mq-verify*"))
         (timed-out nil)
         (settled nil)
         (timer nil)
         (proc (make-process
                :name "lispm-mq-verify"
                :buffer buf
                :noquery t
                :connection-type 'pipe
                :command (list "sh" "-c" command)
                :sentinel
                (lambda (p _ev)
                  (unless (or settled (process-live-p p))
                    (setq settled t)
                    (when (timerp timer) (cancel-timer timer))
                    (let ((out (if (buffer-live-p buf)
                                   (with-current-buffer buf (buffer-string))
                                 "")))
                      (when (buffer-live-p buf) (kill-buffer buf))
                      (funcall callback (process-exit-status p)
                               (string-trim out) timed-out)))))))
    (setq timer
          (run-at-time
           (max 0.2 (or timeout lispm-merge-queue-timeout)) nil
           (lambda ()
             (when (process-live-p proc)
               (setq timed-out t)
               (ignore-errors (signal-process (process-id proc) 'SIGKILL))
               (ignore-errors (delete-process proc))))))))

(defun lispm-merge-queue--parse-conflicts (output)
  "Parse `git merge-tree --write-tree --name-only --messages' conflict OUTPUT."
  (let* ((lines (split-string (or output "") "\n"))
         (tree (string-trim (or (pop lines) "")))
         conflicts)
    (while (and lines (not (string-empty-p (car lines))))
      (push (pop lines) conflicts))
    (when (and lines (string-empty-p (car lines)))
      (pop lines))
    (list :tree tree
          :conflicts (delete-dups (nreverse conflicts))
          :messages (string-trim (string-join lines "\n")))))

(defun lispm-merge-queue--prepare-worktree (wspath commit-uncommitted msg callback)
  "Commit WSPATH when COMMIT-UNCOMMITTED; pass `(OID ERR)' to CALLBACK."
  (let ((read-head
         (lambda ()
           (lispm-workspace-git-output
            wspath '("rev-parse" "--verify" "HEAD^{commit}") callback))))
    (lispm-workspace-git-output
     wspath '("status" "--porcelain")
     (lambda (status st-err)
       (cond
        (st-err (funcall callback nil st-err))
        ((string-empty-p status) (funcall read-head))
        ((not commit-uncommitted)
         (funcall callback nil
                  "Workspace has uncommitted changes; commit them or set commit-uncommitted"))
        (t
         (lispm-workspace-git-output
          wspath '("add" "-A")
          (lambda (_ao aerr)
            (if aerr
                (funcall callback nil aerr)
              (lispm-workspace-git-output
               wspath (list "-c" "commit.gpgSign=false"
                            "-c" "user.name=lispm"
                            "-c" "user.email=lispm@lispm.invalid"
                            "commit" "-q" "-m" (format "%s (auto-commit)" msg))
               (lambda (_co cerr)
                 (if cerr
                     (funcall callback nil cerr)
                   (funcall read-head)))))))))))))

(defun lispm-merge-queue--verify-commit (origin candidate-oid command timeout callback)
  "Materialize CANDIDATE-OID in a temp worktree, run COMMAND, and clean up.
Invoke CALLBACK with `(OK-P EXIT OUTPUT TIMED-OUT-P ERR)'."
  (let ((tmp-wt (make-temp-file "lispm-mq-wt-" t)))
    (delete-directory tmp-wt t)
    (lispm-workspace-git-output
     origin (list "worktree" "add" "--detach" tmp-wt candidate-oid)
     (lambda (_out add-err)
       (if add-err
           (funcall callback nil -1 "" nil add-err)
         (lispm-merge-queue--run-command
          tmp-wt command timeout
          (lambda (exit out timed-out)
            (lispm-workspace-git-output
             origin (list "worktree" "remove" "--force" tmp-wt)
             (lambda (_ro _rerr)
               (when (file-exists-p tmp-wt)
                 (ignore-errors (delete-directory tmp-wt t)))
               (funcall callback (and (not timed-out) (eql exit 0))
                        exit out timed-out nil))))))))))

(defun lispm-merge-queue--verify-and-cas (origin resolved-ref target-oid candidate-oid
                                          source-oid fast-forward msg id command timeout
                                          attempts-left retry-fn callback)
  "Verify CANDIDATE-OID with COMMAND and advance RESOLVED-REF via CAS."
  (lispm-merge-queue--verify-commit
   origin candidate-oid command timeout
   (lambda (ok-p exit out timed-out verr)
     (cond
      (verr
       (funcall callback (list :status 'error :error verr :workspace id)))
      ((not ok-p)
       (funcall callback
                (list :status 'verify-failed
                      :exit exit
                      :timed-out timed-out
                      :output out
                      :commit candidate-oid
                      :target-ref resolved-ref
                      :workspace id)))
      (t
       (lispm-workspace-git-output
        origin (list "update-ref" "-m" msg resolved-ref candidate-oid target-oid)
        (lambda (_uo uerr)
          (cond
           ((null uerr)
            (funcall callback
                     (list :status 'ok :verified t :commit candidate-oid
                           :target-ref resolved-ref :old-target target-oid
                           :source source-oid :fast-forward fast-forward
                           :output out :workspace id)))
           ((> attempts-left 0)
            (funcall retry-fn (1- attempts-left)))
           (t
            (funcall callback
                     (list :status 'error :cas-failed t
                           :error uerr :workspace id)))))))))))

(defun lispm-merge-queue--git-round (origin source-oid resolved-ref msg id
                                     command timeout attempts-left callback)
  "Execute one verified merge + CAS attempt onto RESOLVED-REF in ORIGIN."
  (let ((retry (lambda (next)
                 (lispm-merge-queue--git-round
                  origin source-oid resolved-ref msg id
                  command timeout next callback)))
        (raw-git (lambda (args cb)
                   (let ((default-directory (file-name-as-directory origin))
                         (process-environment (lispm-git-environment)))
                     (lispm-exec "git" args cb)))))
    (lispm-workspace-git-output
     origin (list "rev-parse" "--verify" (concat resolved-ref "^{commit}"))
     (lambda (target-oid ref-err)
       (if ref-err
           (funcall callback (list :status 'error :error ref-err :workspace id))
         (funcall
          raw-git (list "merge-base" "--is-ancestor" source-oid target-oid)
          (lambda (anc-exit _o1 _e1)
            (if (eql anc-exit 0)
                (funcall callback (list :status 'noop :commit target-oid
                                        :target-ref resolved-ref
                                        :source source-oid :workspace id))
              (funcall
               raw-git (list "merge-base" "--is-ancestor" target-oid source-oid)
               (lambda (ff-exit _o2 _e2)
                 (if (eql ff-exit 0)
                     (lispm-merge-queue--verify-and-cas
                      origin resolved-ref target-oid source-oid source-oid t
                      msg id command timeout attempts-left retry callback)
                   (funcall
                    raw-git (list "merge-tree" "--write-tree" "--name-only"
                                  "--messages" target-oid source-oid)
                    (lambda (mt-exit mt-out mt-err)
                      (cond
                       ((eql mt-exit 0)
                        (let ((tree-oid (car (split-string mt-out "\n" t))))
                          (lispm-workspace-git-output
                           origin (list "-c" "commit.gpgSign=false"
                                        "-c" "user.name=lispm"
                                        "-c" "user.email=lispm@lispm.invalid"
                                        "commit-tree" "--no-gpg-sign" tree-oid
                                        "-p" target-oid "-p" source-oid "-m" msg)
                           (lambda (cand-oid cerr)
                             (if cerr
                                 (funcall callback (list :status 'error :error cerr :workspace id))
                               (lispm-merge-queue--verify-and-cas
                                origin resolved-ref target-oid cand-oid source-oid nil
                                msg id command timeout attempts-left retry callback))))))
                       ((eql mt-exit 1)
                        (funcall callback
                                 (append (list :status 'conflict
                                               :target-ref resolved-ref
                                               :target-oid target-oid
                                               :source source-oid
                                               :workspace id)
                                         (lispm-merge-queue--parse-conflicts mt-out))))
                       (t
                        (funcall callback
                                 (list :status 'error
                                       :error (string-trim (if (string-empty-p mt-err) mt-out mt-err))
                                       :workspace id)))))))))))))))))

(defun lispm-merge-queue--resolve-target-ref (origin target-ref callback)
  "Resolve TARGET-REF (default current HEAD branch) in ORIGIN to a full ref."
  (if (and target-ref (not (string-empty-p target-ref)))
      (funcall callback
               (if (string-prefix-p "refs/" target-ref)
                   target-ref
                 (concat "refs/heads/" target-ref))
               nil)
    (lispm-workspace-git-output
     origin '("symbolic-ref" "-q" "HEAD")
     (lambda (sym err)
       (if err
           (funcall callback nil "Origin HEAD is detached; specify target-ref explicitly")
         (funcall callback (string-trim sym) nil))))))

(defun lispm-merge-queue--execute-item (item done)
  "Execute queued merge ITEM plist and pass final result plist to DONE."
  (let* ((ws (plist-get item :workspace))
         (target-ref (plist-get item :target-ref))
         (verify-cmd (plist-get item :verify-command))
         (timeout (plist-get item :verify-timeout))
         (msg (plist-get item :message))
         (commit-dirty (plist-get item :commit-uncommitted))
         (cleanup (plist-get item :cleanup-on-merge))
         (retries (or (plist-get item :max-retries) 4))
         (finish (lambda (res)
                   (if (and cleanup (eq (plist-get res :status) 'ok))
                       (lispm-workspace-remove
                        ws (lambda (_rep _errp) (funcall done (plist-put res :cleaned t)))
                        :force t)
                     (funcall done res)))))
    (cond
     ((or (null verify-cmd) (string-empty-p (string-trim verify-cmd)))
      (lispm-workspace-reconcile ws finish
                                 :target-ref target-ref
                                 :message msg
                                 :commit-uncommitted commit-dirty
                                 :max-retries retries))
     ((eq (lispm-workspace-kind ws) 'cow-clone)
      (lispm-merge-queue--run-command
       (lispm-workspace-path ws) verify-cmd timeout
       (lambda (exit out timed-out)
         (if (and (not timed-out) (eql exit 0))
             (lispm-workspace-reconcile
              ws (lambda (res)
                   (funcall finish (if (eq (plist-get res :status) 'ok)
                                       (plist-put (plist-put res :verified t) :output out)
                                     res))))
           (funcall done (list :status 'verify-failed :exit exit
                               :timed-out timed-out :output out
                               :workspace (lispm-workspace-id ws)))))))
     (t
      (let* ((id (lispm-workspace-id ws))
             (origin (lispm-workspace-origin ws))
             (wspath (lispm-workspace-path ws))
             (branch (lispm-workspace-branch ws))
             (commit-msg (or msg (format "Merge %s" (or branch id)))))
        (lispm-merge-queue--resolve-target-ref
         origin target-ref
         (lambda (resolved rerr)
           (if rerr
               (funcall done (list :status 'error :error rerr :workspace id))
             (lispm-merge-queue--prepare-worktree
              wspath commit-dirty commit-msg
              (lambda (source-oid serr)
                (if serr
                    (funcall done (list :status 'error :error serr :workspace id))
                  (lispm-merge-queue--git-round
                   origin source-oid resolved commit-msg id
                   verify-cmd timeout retries finish))))))))))))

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
                                               cleanup-on-merge max-retries)
  "Enqueue WORKSPACE for serialized verified merge reconciliation.
CALLBACK receives a result plist keyed by `:status' (`ok', `noop',
`conflict', `verify-failed', or `error')."
  (let ((ws (if (lispm-workspace-p workspace)
                workspace
              (lispm-workspace-get workspace))))
    (if (null ws)
        (funcall callback (list :status 'error :error "Workspace not found"))
      (let* ((key (lispm-merge-queue--key (lispm-workspace-origin ws) target-ref))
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
                         :max-retries max-retries)))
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
     (cleanup boolean "Remove the workspace after a clean merge." :optional t))
  "Enqueue an isolated workspace into the serialized merge queue, optionally
gating target-ref advancement on a passing verification command."
  :permission write
  :deferred t
  :async t
  :concurrency 'parallel
  (let* ((agent lispm-current-agent)
         (ws (cond ((and workspace_id (not (string-empty-p workspace_id)))
                    (lispm-workspace-get workspace_id))
                   ((and (lispm-agent-p agent) (lispm-agent-workspace agent))
                    (lispm-agent-workspace agent)))))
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
       :cleanup-on-merge cleanup))))

(provide 'lispm-merge-queue)
;;; lispm-merge-queue.el ends here
