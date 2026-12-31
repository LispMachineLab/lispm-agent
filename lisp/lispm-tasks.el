;;; lispm-tasks.el --- Lease-backed task dependency DAG in Org  -*- lexical-binding: t; -*-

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

;; Persistent task DAG with `DEPENDS_ON' edges and time-bounded `OWNER' /
;; `LEASE_UNTIL' leases stored in `tasks.org', mutated atomically via
;; `lispm-memory-commit-buffer' SHA-256 CAS and audited in Git.

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'seq)
(require 'subr-x)
(require 'lispm-util)
(require 'lispm-core)
(require 'lispm-workspace)
(require 'lispm-tool-core)
(require 'lispm-memory-store)

(defconst lispm-tasks--states '("TODO" "NEXT" "BLOCKED" "DONE" "CANCELLED")
  "Valid Org TODO keywords for `tasks.org' entries.")

(defcustom lispm-task-lease-seconds 900
  "Default lease TTL in seconds granted by `lispm-tasks-claim'."
  :type 'integer
  :group 'lispm)

(defvar lispm-task-ready-functions nil
  "Abnormal hook run with `(AGENT TASK)' when completing a task unblocks TASK.")

(defvar lispm-task-lease-evicted-functions nil
  "Abnormal hook run on expired lease takeover.
Called with `(CLAIMANT PREV-OWNER TASK OTHER-ACTIVE-P)'.")

(defvar lispm-tasks--last-renew (make-hash-table :test #'equal)
  "Map from owner string to epoch of its most recent lease renewal.")

(defun lispm-tasks-buffer (agent &optional to-change)
  "Return the Org buffer of AGENT's project or system tasks.
TO-CHANGE is passed to `lispm-memory-visit'."
  (lispm-memory-visit
   (lispm-tasks-file agent)
   (format "#+title: Tasks of %s\n#+todo: TODO NEXT BLOCKED | DONE CANCELLED\n"
           (if (and (lispm-agent-p agent) (lispm-agent-system agent))
               "the system"
             (abbreviate-file-name (lispm-principal-root agent))))
   to-change))

(defalias 'lispm-tasks--buffer #'lispm-tasks-buffer)

;;;; Pure DAG & Lease Predicates

(defun lispm-tasks--normalize-deps (depends-on)
  "Normalize DEPENDS-ON (string, list, or vector) into a deduplicated ID list."
  (let ((raw (cond ((null depends-on) nil)
                   ((stringp depends-on) (split-string depends-on "[, \t]+" t))
                   ((sequencep depends-on)
                    (mapcar (lambda (x) (string-trim (format "%s" x)))
                            (append depends-on nil)))
                   (t (signal 'lispm-task-error
                              (list "Invalid depends-on specification"))))))
    (delete-dups (seq-remove #'string-empty-p raw))))

(defun lispm-tasks--index (entries)
  "Build hash table `ID -> ENTRY' from task ENTRIES."
  (let ((tbl (make-hash-table :test #'equal)))
    (dolist (e entries)
      (when-let* ((id (plist-get e :id)))
        (puthash id e tbl)))
    tbl))

(defun lispm-tasks-cycle-p (entries source-id target-ids)
  "Validate TARGET-IDS for SOURCE-ID against ENTRIES; signal on cycle/unknown."
  (let ((by-id (lispm-tasks--index entries)))
    (dolist (dep target-ids)
      (when (equal dep source-id)
        (signal 'lispm-task-cycle-error
                (list (format "Task %s cannot depend on itself" source-id))))
      (unless (gethash dep by-id)
        (signal 'lispm-task-error
                (list (format "Unknown dependency task ID %s" dep)))))
    (cl-labels ((reaches-p (cur seen)
                  (or (equal cur source-id)
                      (and (not (member cur seen))
                           (let ((deps (if (equal cur source-id)
                                           target-ids
                                         (plist-get (gethash cur by-id) :depends-on)))
                                 (seen* (cons cur seen)))
                             (seq-some (lambda (d) (reaches-p d seen*)) deps))))))
      (when (seq-some (lambda (d) (reaches-p d nil)) target-ids)
        (signal 'lispm-task-cycle-error
                (list (format "Dependencies %s on %s create a cycle"
                              (string-join target-ids ", ") source-id)))))
    nil))

(defun lispm-task-lease-active-p (task &optional now)
  "Non-nil when TASK holds an unexpired lease at epoch NOW."
  (let ((owner (plist-get task :owner))
        (until (plist-get task :lease-until))
        (todo (plist-get task :todo)))
    (and owner (not (string-empty-p owner))
         (numberp until) (> until (or now (float-time)))
         (not (member todo '("DONE" "CANCELLED"))))))

(defun lispm-task-deps-satisfied-p (task by-id)
  "Non-nil when every `:depends-on' ID of TASK is `DONE' in BY-ID."
  (seq-every-p (lambda (dep)
                 (when-let* ((target (gethash dep by-id)))
                   (equal (plist-get target :todo) "DONE")))
               (plist-get task :depends-on)))

(defun lispm-task-ready-p (task by-id &optional claimant now)
  "Non-nil when TASK is open, unblocked in BY-ID, and claimable by CLAIMANT."
  (let ((todo (plist-get task :todo))
        (now (or now (float-time))))
    (and (not (member todo '("DONE" "CANCELLED")))
         (lispm-task-deps-satisfied-p task by-id)
         (or (not (lispm-task-lease-active-p task now))
             (and claimant (equal (plist-get task :owner) claimant))))))

;;;; CAS Mutations

(defun lispm-tasks--set-heading-state (beg state)
  "Replace TODO state at heading position BEG with STATE."
  (goto-char beg)
  (let ((case-fold-search nil))
    (if (looking-at "\\* \\(?:\\(TODO\\|NEXT\\|BLOCKED\\|DONE\\|CANCELLED\\) \\)?")
        (replace-match (concat "* " state " ") t t)
      (error "Malformed task heading"))))

(defun lispm-tasks--find (agent id)
  "Return the task entry of AGENT with ID, or signal an error."
  (or (seq-find (lambda (e) (equal (plist-get e :id) id))
                (lispm-memory-entries (lispm-tasks-buffer agent)))
      (error "No task with ID %s" id)))

(defun lispm-tasks-add (agent title &optional notes depends-on)
  "Add a task titled TITLE (with NOTES and DEPENDS-ON) to AGENT's tasks."
  (let* ((deps (lispm-tasks--normalize-deps depends-on))
         (buffer (lispm-tasks-buffer agent t))
         (file (buffer-file-name buffer))
         (expected (or (lispm-file-sha256 file) :missing))
         (entries (lispm-memory-entries buffer))
         (by-id (lispm-tasks--index entries))
         (ids (mapcar (lambda (e) (plist-get e :id)) entries))
         (id (cl-loop for cand = (format "T%04x" (random #x10000))
                      unless (member cand ids) return cand))
         (init-state (progn
                       (when deps (lispm-tasks-cycle-p entries id deps))
                       (if (seq-every-p
                            (lambda (d)
                              (equal (plist-get (gethash d by-id) :todo) "DONE"))
                            deps)
                           "TODO"
                         "BLOCKED"))))
    (lispm-memory-commit-buffer
     buffer
     (lambda ()
       (save-excursion
         (save-restriction
           (widen)
           (goto-char (point-max))
           (unless (bolp) (insert "\n"))
           (insert "* " init-state " " (lispm-oneline title 120) "\n"
                   ":PROPERTIES:\n:ID:       " id "\n"
                   ":CREATED:  " (lispm-memory-stamp) "\n"
                   (if deps (concat ":DEPENDS_ON: " (string-join deps " ") "\n") "")
                   ":END:\n"
                   (if (and notes (not (string-blank-p notes)))
                       (concat (org-escape-code-in-string (string-trim notes)) "\n")
                     "")))))
     expected)
    (lispm-git-commit agent (format "%s: add task %s" (lispm-principal-name agent) id)
                      (list file))
    id))

(defun lispm-tasks--sync-blocked (buffer)
  "Synchronize `BLOCKED' and `TODO' states in BUFFER with dependencies."
  (let* ((entries (lispm-memory-entries buffer))
         (by-id (lispm-tasks--index entries)))
    (dolist (cand (reverse entries))
      (let ((todo (plist-get cand :todo))
            (satisfied (lispm-task-deps-satisfied-p cand by-id)))
        (cond
         ((and (equal todo "BLOCKED") satisfied)
          (lispm-tasks--set-heading-state (plist-get cand :beg) "TODO"))
         ((and (member todo '("TODO" "NEXT")) (not satisfied))
          (goto-char (plist-get cand :beg))
          (org-entry-delete nil "OWNER")
          (org-entry-delete nil "LEASE_UNTIL")
          (lispm-tasks--set-heading-state (plist-get cand :beg) "BLOCKED")))))))

(cl-defun lispm-tasks-update (agent id &optional state note (depends-on :unspecified))
  "Set task ID of AGENT to STATE, append NOTE, and/or update DEPENDS-ON."
  (when (and state (not (member state lispm-tasks--states)))
    (error "State must be one of %s" (string-join lispm-tasks--states ", ")))
  (let* ((buffer (lispm-tasks-buffer agent t))
         (file (buffer-file-name buffer))
         (expected (or (lispm-file-sha256 file) :missing))
         (entries (lispm-memory-entries buffer))
         (before-map (lispm-tasks--index entries))
         (was-ready (mapcar (lambda (e) (plist-get e :id))
                            (seq-filter (lambda (e) (lispm-task-ready-p e before-map))
                                        entries)))
         (deps-supplied (not (eq depends-on :unspecified)))
         (norm-deps (and deps-supplied (lispm-tasks--normalize-deps depends-on)))
         (existing (or (gethash id before-map)
                       (error "No task with ID %s" id)))
         (caller (and (lispm-principal-p agent)
                      (symbol-name (lispm-principal-name agent))))
         (unblocked nil))
    (when (and (lispm-agent-p agent)
               (lispm-agent-parent agent)
               (lispm-agent-workspace agent)
               (not (eq (lispm-workspace-kind (lispm-agent-workspace agent)) 'shared))
               (member state '("DONE" "CANCELLED")))
      (signal 'lispm-task-error
              (list (format "Isolated subagent %s cannot mark task %s %s before merge; omit state to append a note so parent session %s marks it DONE after merging"
                            caller id state (lispm-agent-parent agent)))))
    (when (and caller
               (lispm-task-lease-active-p existing (float-time))
               (not (equal (plist-get existing :owner) caller)))
      (signal 'lispm-task-claim-error
              (list (format "Task %s is actively leased by %s"
                            id (plist-get existing :owner)))))
    (when deps-supplied
      (lispm-tasks-cycle-p entries id norm-deps))
    (lispm-memory-commit-buffer
     buffer
     (lambda ()
       (save-excursion
         (save-restriction
           (widen)
           (let ((task (seq-find (lambda (e) (equal (plist-get e :id) id))
                                 (lispm-memory-entries buffer))))
             (when note
               (goto-char (plist-get task :end))
               (unless (bolp) (insert "\n"))
               (insert "- " (lispm-memory-stamp) " " (lispm-oneline note 500) "\n"))
             (goto-char (plist-get task :beg))
             (when deps-supplied
               (if norm-deps
                   (org-entry-put nil "DEPENDS_ON" (string-join norm-deps " "))
                 (org-entry-delete nil "DEPENDS_ON")))
             (when (member state '("DONE" "CANCELLED" "TODO" "BLOCKED"))
               (org-entry-delete nil "OWNER")
               (org-entry-delete nil "LEASE_UNTIL"))
             (when state
               (lispm-tasks--set-heading-state (plist-get task :beg) state)))
           (lispm-tasks--sync-blocked buffer)
           (let* ((final-entries (lispm-memory-entries buffer))
                  (final-map (lispm-tasks--index final-entries)))
             (setq unblocked
                   (seq-filter (lambda (e)
                                 (and (not (equal (plist-get e :id) id))
                                      (not (member (plist-get e :id) was-ready))
                                      (lispm-task-ready-p e final-map)))
                               final-entries))))))
     expected)
    (lispm-git-commit agent (format "%s: task %s%s" (lispm-principal-name agent) id
                                    (if state (concat " -> " state) " note"))
                      (list file))
    (dolist (task unblocked)
      (run-hook-with-args 'lispm-task-ready-functions agent task))
    (format "Task %s updated." id)))

(defun lispm-tasks-claim (agent &optional id ttl)
  "Atomically claim ready task ID (or next ready task) for AGENT with lease TTL.
Return claimed task plist, or nil when ID is nil and no task is ready."
  (let* ((buffer (lispm-tasks-buffer agent t))
         (file (buffer-file-name buffer))
         (expected (or (lispm-file-sha256 file) :missing))
         (entries (lispm-memory-entries buffer))
         (by-id (lispm-tasks--index entries))
         (owner (symbol-name (lispm-principal-name agent)))
         (now (float-time))
         (until (+ now (max 1 (or ttl lispm-task-lease-seconds))))
         (ws-id (when (and (lispm-agent-p agent) (lispm-agent-workspace agent))
                  (lispm-workspace-id (lispm-agent-workspace agent))))
         (target (if id
                     (or (gethash id by-id)
                         (signal 'lispm-task-error
                                 (list (format "No task with ID %s" id))))
                   (seq-find (lambda (e)
                               (and (lispm-task-ready-p e by-id nil now)
                                    (not (lispm-task-lease-active-p e now))))
                             entries)))
         (claimed nil))
    (when (and id (not (lispm-task-ready-p target by-id owner now)))
      (signal 'lispm-task-claim-error
              (list (cond ((member (plist-get target :todo) '("DONE" "CANCELLED"))
                           (format "Task %s is already %s" id (plist-get target :todo)))
                          ((not (lispm-task-deps-satisfied-p target by-id))
                           (format "Task %s is blocked on: %s" id
                                   (string-join (plist-get target :depends-on) ", ")))
                          (t (format "Task %s is actively leased by %s"
                                     id (plist-get target :owner)))))))
    (when target
      (let* ((tid (plist-get target :id))
             (prev-owner (plist-get target :owner))
             (evicted-p (and prev-owner (not (string-empty-p prev-owner))
                             (not (equal prev-owner owner))))
             (other-active-p
              (and evicted-p
                   (seq-some (lambda (e)
                               (and (not (equal (plist-get e :id) tid))
                                    (equal (plist-get e :owner) prev-owner)
                                    (lispm-task-lease-active-p e now)))
                             entries))))
        (lispm-memory-commit-buffer
         buffer
         (lambda ()
           (save-excursion
             (save-restriction
               (widen)
               (let ((cur (seq-find (lambda (e) (equal (plist-get e :id) tid))
                                    (lispm-memory-entries buffer))))
                 (goto-char (plist-get cur :beg))
                 (org-entry-put nil "OWNER" owner)
                 (org-entry-put nil "LEASE_UNTIL" (format "%.0f" until))
                 (when ws-id (org-entry-put nil "WORKSPACE" ws-id))
                 (lispm-tasks--set-heading-state (plist-get cur :beg) "NEXT")
                 (setq claimed (seq-find (lambda (e) (equal (plist-get e :id) tid))
                                         (lispm-memory-entries buffer)))))))
         expected)
        (puthash owner now lispm-tasks--last-renew)
        (when (and evicted-p (not other-active-p))
          (remhash prev-owner lispm-tasks--last-renew))
        (lispm-git-commit agent (format "%s: claim task %s" owner tid) (list file))
        (when evicted-p
          (run-hook-with-args 'lispm-task-lease-evicted-functions
                              agent prev-owner claimed other-active-p))))
    claimed))

(defun lispm-tasks-renew-owned (agent &optional ttl)
  "Extend active `NEXT' leases held by AGENT by TTL seconds."
  (when (and (lispm-principal-p agent) (file-exists-p (lispm-tasks-file agent)))
    (let* ((owner (symbol-name (lispm-principal-name agent)))
           (now (float-time))
           (buffer (lispm-tasks-buffer agent t))
           (file (buffer-file-name buffer))
           (expected (or (lispm-file-sha256 file) :missing))
           (owned (seq-filter (lambda (e)
                                (and (equal (plist-get e :todo) "NEXT")
                                     (equal (plist-get e :owner) owner)))
                              (lispm-memory-entries buffer))))
      (when owned
        (let ((until (format "%.0f" (+ now (max 1 (or ttl lispm-task-lease-seconds))))))
          (condition-case nil
              (lispm-memory-commit-buffer
               buffer
               (lambda ()
                 (save-excursion
                   (save-restriction
                     (widen)
                     (dolist (e (reverse owned))
                       (goto-char (plist-get e :beg))
                       (org-entry-put nil "LEASE_UNTIL" until)))))
               expected)
            (error nil)))))))

(defun lispm-tasks--on-tool-call (agent phase _tool _input _text _errorp)
  "Periodically renew task leases while AGENT actively executes tool calls."
  (when (and (eq phase 'finish) (lispm-principal-p agent))
    (let* ((owner (symbol-name (lispm-principal-name agent)))
           (now (float-time))
           (last (gethash owner lispm-tasks--last-renew 0.0)))
      (when (>= (- now last) 60.0)
        (puthash owner now lispm-tasks--last-renew)
        (lispm-tasks-renew-owned agent)))))

(add-hook 'lispm-tool-call-functions #'lispm-tasks--on-tool-call)

(defun lispm-tasks-release-owned (agent)
  "Release unfinished `NEXT' leases held by AGENT when its session ends."
  (when (and (lispm-principal-p agent) (file-exists-p (lispm-tasks-file agent)))
    (let* ((owner (symbol-name (lispm-principal-name agent)))
           (buffer (lispm-tasks-buffer agent t))
           (file (buffer-file-name buffer))
           (expected (or (lispm-file-sha256 file) :missing))
           (entries (lispm-memory-entries buffer))
           (by-id (lispm-tasks--index entries))
           (owned (seq-filter (lambda (e)
                                (and (equal (plist-get e :todo) "NEXT")
                                     (equal (plist-get e :owner) owner)))
                              entries)))
      (remhash owner lispm-tasks--last-renew)
      (when owned
        (condition-case nil
            (lispm-memory-commit-buffer
             buffer
             (lambda ()
               (save-excursion
                 (save-restriction
                   (widen)
                   (dolist (e (reverse owned))
                     (goto-char (plist-get e :beg))
                     (org-entry-delete nil "OWNER")
                     (org-entry-delete nil "LEASE_UNTIL")
                     (lispm-tasks--set-heading-state
                      (plist-get e :beg)
                      (if (lispm-task-deps-satisfied-p e by-id) "TODO" "BLOCKED"))))))
             expected)
          (error nil))))))

(add-hook 'lispm-session-end-functions #'lispm-tasks-release-owned)

(defun lispm-tasks--closed-p (entry)
  "Return non-nil when task ENTRY is DONE or CANCELLED."
  (member (plist-get entry :todo) '("DONE" "CANCELLED")))

(defun lispm-tasks--matches-query-p (entry query)
  "Return non-nil when task ENTRY matches substring QUERY case-insensitively."
  (let ((needle (downcase (string-trim query))))
    (or (string-empty-p needle)
        (cl-some (lambda (field)
                   (let ((value (plist-get entry field)))
                     (and (stringp value)
                          (string-search needle (downcase value)))))
                 '(:id :title :body)))))

(defun lispm-tasks--format-entry (entry now &optional include-body)
  "Format task ENTRY at epoch NOW; include details when INCLUDE-BODY is non-nil."
  (let ((deps (plist-get entry :depends-on))
        (leased (and (lispm-task-lease-active-p entry now)
                     (plist-get entry :owner)))
        (body (plist-get entry :body)))
    (format "%s %s %s%s%s%s"
            (plist-get entry :id)
            (plist-get entry :todo)
            (plist-get entry :title)
            (if deps (format " [deps: %s]" (string-join deps ",")) "")
            (if leased (format " [owner: %s]" leased) "")
            (if (and include-body (not (string-empty-p body)))
                (concat "\n  " (replace-regexp-in-string "\n" "\n  " body))
              ""))))

(defun lispm-tasks-get (agent id)
  "Return AGENT's task ID formatted with full details, or signal an error."
  (let* ((trimmed (and (stringp id) (string-trim id)))
         (all (and (file-exists-p (lispm-tasks-file agent))
                   (lispm-memory-entries (lispm-tasks-buffer agent))))
         (entry (and trimmed (not (string-empty-p trimmed))
                     (gethash trimmed (lispm-tasks--index all)))))
    (unless entry
      (signal 'lispm-task-error (list (format "No task with ID %s" id))))
    (lispm-tasks--format-entry entry (float-time) t)))

(cl-defun lispm-tasks-list (agent &optional include-done
                                  &key id state query limit include-body)
  "Return AGENT's tasks formatted as text.
When ID is non-nil, return that single task with full details.
Otherwise list tasks as one-line summaries unless INCLUDE-BODY is
non-nil, optionally including closed tasks with INCLUDE-DONE and
filtering by STATE, QUERY, and positive integer LIMIT."
  (when id
    (cl-return-from lispm-tasks-list (lispm-tasks-get agent id)))
  (when (and state (not (member state lispm-tasks--states)))
    (signal 'lispm-task-error
            (list (format "State must be one of %s"
                          (string-join lispm-tasks--states ", ")))))
  (when (and limit (not (and (integerp limit) (> limit 0))))
    (signal 'lispm-task-error (list "Limit must be a positive integer")))
  (let* ((all (and (file-exists-p (lispm-tasks-file agent))
                   (lispm-memory-entries (lispm-tasks-buffer agent))))
         (now (float-time))
         (show-closed (or include-done (member state '("DONE" "CANCELLED"))))
         (filtered-p (or state (and (stringp query) (not (string-blank-p query)))))
         (matched (seq-filter
                   (lambda (e)
                     (and (or show-closed (not (lispm-tasks--closed-p e)))
                          (or (null state) (equal (plist-get e :todo) state))
                          (or (null query) (lispm-tasks--matches-query-p e query))))
                   all))
         (total (length matched))
         (shown (if (and limit (> total limit)) (seq-take matched limit) matched)))
    (cond
     ((null shown) (if filtered-p "No matching tasks." "No tasks."))
     (t
      (concat
       (mapconcat (lambda (e) (lispm-tasks--format-entry e now include-body))
                  shown "\n")
       (if (> total (length shown))
           (format "\n[Showing %d of %d matching tasks.]" (length shown) total)
         ""))))))

(setq lispm-tasks-list-function #'lispm-tasks-list)

(provide 'lispm-tasks)
;;; lispm-tasks.el ends here
