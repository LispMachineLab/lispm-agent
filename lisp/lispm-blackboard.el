;;; lispm-blackboard.el --- Shared CAS blackboard for multi-agent coordination  -*- lexical-binding: t; -*-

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

;; Shared Org blackboard (`blackboard.org' per project or system) backed by
;; `lispm-memory-commit-buffer' SHA-256 CAS, optimistic per-topic `:REVISION:'
;; CAS preconditions, Git audit commits, and observable change hooks so
;; standing agents can collaborate through durable shared state.

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'seq)
(require 'subr-x)
(require 'lispm-util)
(require 'lispm-core)
(require 'lispm-tools)
(require 'lispm-memory-store)

(defvar lispm-blackboard-change-functions nil
  "Abnormal hook run with `(AGENT TOPIC REVISION SCOPE)' after blackboard writes.")

(defun lispm-blackboard--scope (agent scope)
  "Resolve blackboard SCOPE (`project' or `system') for AGENT."
  (cond ((eq scope 'system) 'system)
        ((and (lispm-agent-p agent) (lispm-agent-system agent)) 'system)
        (t 'project)))

(defun lispm-blackboard-file (agent &optional scope)
  "Return the `blackboard.org' path for AGENT in SCOPE (`project' or `system')."
  (let ((resolved (lispm-blackboard--scope agent scope)))
    (expand-file-name "blackboard.org"
                      (if (eq resolved 'system)
                          (lispm-system-directory)
                        (lispm-project-directory (lispm-principal-root agent))))))

(defun lispm-blackboard-buffer (agent &optional scope to-change)
  "Return the Org buffer visiting AGENT's blackboard in SCOPE."
  (let ((resolved (lispm-blackboard--scope agent scope)))
    (lispm-memory-visit
     (lispm-blackboard-file agent resolved)
     (format "#+title: Blackboard of %s\n"
             (if (eq resolved 'system)
                 "the system"
               (abbreviate-file-name (lispm-main-worktree (lispm-principal-root agent)))))
     to-change)))

(defun lispm-blackboard-entries (agent &optional scope)
  "Return all parsed topic entries on AGENT's blackboard in SCOPE."
  (let ((file (lispm-blackboard-file agent scope)))
    (when (file-exists-p file)
      (lispm-memory-entries (lispm-blackboard-buffer agent scope)))))

(defun lispm-blackboard--format-entry (entry)
  "Format blackboard ENTRY plist as readable text with revision metadata."
  (let ((tags (plist-get entry :tags))
        (rev (or (plist-get entry :revision) 1))
        (author (or (plist-get entry :author) "unknown"))
        (updated (or (plist-get entry :updated) (plist-get entry :created) "")))
    (format "## %s%s  [rev %d, by %s %s]\n%s"
            (plist-get entry :title)
            (if tags (format " [%s]" (string-join tags ", ")) "")
            rev author updated
            (plist-get entry :body))))

(defun lispm-blackboard-read (agent &optional topic scope)
  "Read TOPIC (or list all topics when nil/empty) on AGENT's blackboard."
  (let* ((entries (lispm-blackboard-entries agent scope))
         (query (string-trim (or topic ""))))
    (cond
     ((null entries)
      "Blackboard is empty.")
     ((string-empty-p query)
      (concat "Blackboard topics:\n"
              (mapconcat
               (lambda (e)
                 (format "- %s [rev %d, by %s]"
                         (plist-get e :title)
                         (or (plist-get e :revision) 1)
                         (or (plist-get e :author) "unknown")))
               entries "\n")))
     (t
      (let* ((exact (seq-find (lambda (e)
                                (string-equal-ignore-case (plist-get e :title) query))
                              entries))
             (hits (if exact
                       (list exact)
                     (let ((q-low (downcase query)))
                       (seq-filter
                        (lambda (e)
                          (string-search q-low
                                         (downcase (concat (plist-get e :title) " "
                                                           (string-join (plist-get e :tags) " ")
                                                           " " (plist-get e :body)))))
                        entries)))))
        (if hits
            (mapconcat #'lispm-blackboard--format-entry hits "\n\n")
          (format "No blackboard topic matching \"%s\"." query)))))))

(cl-defun lispm-blackboard-write (agent topic content &key (mode 'replace)
                                        expected-revision tags scope)
  "Write CONTENT under TOPIC on AGENT's blackboard in SCOPE.
MODE is `replace' or `append'.  Replacing an existing topic requires
EXPECTED-REVISION to be an integer matching the current revision;
creating a new topic (revision 0) or appending may omit EXPECTED-REVISION
or pass an integer to enforce CAS.  Signal `lispm-blackboard-cas-error'
on missing or mismatched revision.  Return the new revision integer."
  (let* ((resolved (lispm-blackboard--scope agent scope))
         (subagent-p (and (lispm-agent-p agent) (lispm-agent-parent agent)))
         (clean-topic (lispm-oneline (string-trim topic) 120))
         (author (symbol-name (lispm-principal-name agent)))
         (stamp (lispm-memory-stamp))
         (_ (progn
              (when (string-empty-p clean-topic)
                (signal 'lispm-blackboard-error '("Blackboard topic must not be empty")))
              (unless (memq mode '(replace append))
                (signal 'lispm-blackboard-error
                        (list (format "Invalid blackboard mode: %S" mode))))
              (when (and subagent-p (eq resolved 'system))
                (signal 'lispm-blackboard-error
                        '("Subagents may not write to the system blackboard")))
              (when (and subagent-p (not (eq mode 'append)))
                (signal 'lispm-blackboard-error
                        '("Subagents may only append (`mode: \"append\"`) to the blackboard; parent agent consolidates topics")))))
         (buffer (lispm-blackboard-buffer agent resolved t))
         (file (buffer-file-name buffer))
         (expected-hash (or (lispm-file-sha256 file) :missing))
         (new-rev 1))
    (lispm-memory-commit-buffer
     buffer
     (lambda ()
       (save-excursion
         (save-restriction
           (widen)
           (let* ((existing (seq-find
                             (lambda (e)
                               (string-equal-ignore-case (plist-get e :title) clean-topic))
                             (lispm-memory-entries buffer)))
                  (cur-rev (if existing (max 1 (or (plist-get existing :revision) 1)) 0)))
             (when (and existing (eq mode 'replace) (not (integerp expected-revision)))
               (signal 'lispm-blackboard-cas-error
                       (list (format "Replacing existing blackboard topic \"%s\" (at revision %d) requires `expected_revision'; read it first or use mode \"append\""
                                     clean-topic cur-rev))))
             (when (and (integerp expected-revision) (/= expected-revision cur-rev))
               (signal 'lispm-blackboard-cas-error
                       (list (format "Blackboard topic \"%s\" is at revision %d, expected %d"
                                     clean-topic cur-rev expected-revision))))
             (setq new-rev (1+ cur-rev))
             (let* ((created (or (and existing (plist-get existing :created)) stamp))
                    (merged-tags (or tags (and existing (plist-get existing :tags))))
                    (stamped (format "[%s %s]\n%s" stamp author (string-trim content)))
                    (body (cond
                           ((and existing (eq mode 'append)
                                 (not (string-empty-p (plist-get existing :body))))
                            (concat (plist-get existing :body) "\n\n" stamped))
                           ((eq mode 'append) stamped)
                           (t (string-trim content))))
                    (entry-text
                     (lispm-memory-entry-text
                      clean-topic merged-tags
                      `(("CREATED" . ,created)
                        ("UPDATED" . ,stamp)
                        ("REVISION" . ,(number-to-string new-rev))
                        ("AUTHOR" . ,author))
                      body)))
               (if existing
                   (progn
                     (delete-region (plist-get existing :beg) (plist-get existing :end))
                     (goto-char (plist-get existing :beg))
                     (insert entry-text))
                 (goto-char (point-max))
                 (unless (bolp) (insert "\n"))
                 (insert entry-text)))))))
     expected-hash)
    (lispm-git-commit agent
                      (format "%s: blackboard \"%s\" rev %d" author clean-topic new-rev)
                      (list file))
    (let ((lispm-current-agent agent))
      (run-hook-with-args 'lispm-blackboard-change-functions
                          agent clean-topic new-rev resolved))
    new-rev))

(defun lispm-blackboard--prompt (agent)
  "System prompt section summarizing active shared blackboard topics for AGENT."
  (when-let* ((entries (lispm-blackboard-entries agent)))
    (concat "# Shared blackboard\n"
            "Shared findings, contracts and status across agents (`blackboard_read` / `blackboard_write`, which `search_tools` finds):\n"
            (mapconcat (lambda (e)
                         (format "- %s [rev %d, by %s]"
                                 (plist-get e :title)
                                 (or (plist-get e :revision) 1)
                                 (or (plist-get e :author) "unknown")))
                       (seq-take entries 30) "\n"))))

(add-hook 'lispm-system-prompt-functions #'lispm-blackboard--prompt t)

;;;; Tools

(lispm-deftool blackboard_read
    ((topic string "Topic title or search query; omit or pass empty string to list all topics."
            :optional t)
     (scope string "Which blackboard to read." :optional t :enum ("project" "system")))
  "Read the shared blackboard used by agents in this project (or system) to
publish architectural decisions, interface contracts, and status updates."
  :permission memory
  :deferred t
  :keywords '("shared blackboard" "multi-agent contract" "coordination")
  (lispm-blackboard-read lispm-current-agent topic
                         (if (equal scope "system") 'system 'project)))

(defun lispm-blackboard--subagent-action (agent tool input)
  "Restrict subagents to `append' on the project blackboard."
  (when (and (lispm-agent-p agent)
             (lispm-agent-parent agent)
             (equal (lispm-tool-name tool) "blackboard_write"))
    (let ((mode (alist-get 'mode input))
          (scope (alist-get 'scope input)))
      (cond
       ((equal scope "system")
        (cons 'deny "Subagents may not write to the system blackboard."))
       ((equal mode "replace")
        (cons 'deny "Subagents may only append (`mode: \"append\"`); parent agent consolidates blackboard topics."))))))

(add-hook 'lispm-tool-action-functions #'lispm-blackboard--subagent-action)

(lispm-deftool blackboard_write
    ((topic string "Short topic title (one line).")
     (content string "Content to publish or append.")
     (mode string "Whether to replace the topic body (parent agent only) or append a timestamped note."
           :optional t :enum ("replace" "append"))
     (expected_revision integer "Optimistic CAS revision (required when replacing an existing topic; 0 or omit for new topics; optional in append mode)."
                        :optional t)
     (tags array "Optional topic tags." :optional t :items ((type . "string")))
     (scope string "Which blackboard to write." :optional t :enum ("project" "system")))
  "Publish or update a topic on the shared blackboard with atomic CAS protection."
  :permission memory
  :deferred t
  :keywords '("shared blackboard" "multi-agent contract" "coordination")
  (let* ((subagent-p (and (lispm-agent-p lispm-current-agent)
                          (lispm-agent-parent lispm-current-agent)))
         (resolved-mode (cond ((equal mode "append") 'append)
                              ((equal mode "replace") 'replace)
                              (subagent-p 'append)
                              (t 'replace)))
         (rev (lispm-blackboard-write
               lispm-current-agent topic content
               :mode resolved-mode
               :expected-revision expected_revision
               :tags (append tags nil)
               :scope (if (equal scope "system") 'system 'project))))
    (format "Updated blackboard topic \"%s\" (revision %d)."
            (lispm-oneline (string-trim topic) 120) rev)))

(provide 'lispm-blackboard)
;;; lispm-blackboard.el ends here
