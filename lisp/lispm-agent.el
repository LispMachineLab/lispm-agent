;;; lispm-agent.el --- LispM Agent: Emacs-native coding agents  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-agent
;; Version: 0.30.0
;; Package-Requires: ((emacs "30.1") (mcp "0.1") (eat "0.9") (lispm-ui "0.14.4") (lispm-auth "0.2.12") (lispm-kernel "0.11.2"))
;; Keywords: tools, ai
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

;; LispM runs AI agents inside Emacs: M-x lispm starts a project agent,
;; M-x lispm-resume resumes recorded sessions.  Core subsystems live in
;; `lispm-core.el' (agents), `lispm-transcript.el' (Org context),
;; `lispm-chat.el' / `lispm-office.el' (UI), `lispm-tools.el' /
;; `lispm-lisp.el' (policy-gated tools), `lispm-runtime.el' (turns &
;; approvals), `lispm-memory.el' / `lispm-tasks.el' (Git-backed Org
;; memory/tasks), `lispm-collab.el' (delegation), `lispm-mcp.el',
;; `lispm-sandbox.el', `lispm-skills.el', `lispm-journal.el', and
;; `lispm-agents.el' / `lispm-mcp-server.el' (external CLI peers).

;;; Code:

(require 'tabulated-list)
(require 'lispm-core)
(require 'lispm-policy)
(require 'lispm-documents)
(require 'lispm-workspace)
(require 'lispm-workspace-merge)
(require 'lispm-sandbox)
(require 'lispm-services)
(require 'lispm-roles)
(require 'lispm-transcript)
(require 'lispm-api)
(require 'lispm-tools)
(require 'lispm-tool-buffers)
(require 'lispm-elisp)
(require 'lispm-stage)
(require 'lispm-edits)
(require 'lispm-spotlight)
(require 'lispm-memory)
(require 'lispm-blackboard)
(require 'lispm-prolog nil t)
(require 'lispm-inbox)
(require 'lispm-journal)
(require 'lispm-monitor)
(require 'lispm-runtime)
(require 'lispm-session-fork)
(require 'lispm-control-plane)
(require 'lispm-agents-kernel-sessions)
(require 'lispm-lisp)
(require 'lispm-lisp-macros)
(require 'lispm-collab)
(require 'lispm-merge-queue)
(require 'lispm-mcp)
(require 'lispm-title)
(require 'lispm-episodes)
(when (require 'lispm-characters nil t)
  (require 'lispm-character-rag nil t)
  (require 'lispm-character-comfyui nil t))
(require 'lispm-emacs)
(require 'lispm-develop)
(require 'lispm-skills)
(require 'lispm-inspect)
(require 'lispm-agents-roster)
(require 'lispm-agents-actions)
(require 'lispm-runtime-tools)
(require 'lispm-session-tools)
(require 'lispm-process-tools)
(require 'lispm-shell-stage)
(require 'lispm-eval-stage)
(require 'lispm-settings)
(require 'lispm-oauth)
(require 'lispm-oauth-flows)
(require 'lispm-oauth-providers)
(require 'lispm-backend-form)
(require 'lispm-config-forms)
(require 'lispm-chat)
(require 'lispm-office)
(require 'lispm-bar)
(require 'lispm-mcp-server)
(require 'lispm-batch)
(require 'lispm-ui)
(require 'lispm-auth)

(add-hook 'org-mode-hook #'lispm-session-maybe-enable)

;; LispM UI, which draws LispM's forms, speaks the language LispM does,
;; and derives its palette from the active theme unless a host program
;; such as LispM Desktop manages the palette itself.
(add-hook 'lispm-ui-language-functions #'lispm-current-language)
(add-hook 'lispm-language-changed-hook #'lispm-ui-language-changed)
(unless (or noninteractive lispm-ui-current-palette)
  (lispm-ui-palette-follow-theme))

;; LispM Auth translates its password page through LispM unless another
;; host program, such as LispM Desktop, provides its own translator.
(unless lispm-auth-translate-function
  (setq lispm-auth-translate-function #'lispm-tr))

;;;; Roles

(lispm-defrole assistant
  "A general assistant for whatever the user is doing in Emacs.")

;; And those of the user's role files.
(lispm-load-roles)

;; The characters there are.
(when (fboundp 'lispm-load-characters) (lispm-load-characters))

;;;; Starting, resuming and switching

(defcustom lispm-interface 'chat
  "How LispM shows you an agent.
`chat' is a conversation laid out like Claude Code's terminal
interface, drawn from the session's org document, which stays out of
sight (/transcript shows it).  `org' shows that org document itself:
you write under its last heading and send with C-c RET."
  :type '(choice (const :tag "Chat" chat) (const :tag "Org transcript" org))
  :group 'lispm)

(defun lispm-agent-display-buffer (agent)
  "The buffer showing AGENT, as `lispm-interface' says."
  (if (eq lispm-interface 'chat)
      (lispm-chat agent)
    (lispm-session-buffer agent)))

(defun lispm-show (agent)
  "Show AGENT, ready for your next message; return its buffer."
  (unless inhibit-startup-hooks
    (setq inhibit-startup-screen t))
  (let ((buffer (lispm-agent-display-buffer agent)))
    (if inhibit-startup-hooks
        (pop-to-buffer buffer)
      (pop-to-buffer-same-window buffer))
    (goto-char (point-max))
    (lispm-ensure-auth)
    (lispm-maybe-setup-model agent)
    buffer))

(defvar lispm--last-role nil "Name of the role last chosen.")

(defun lispm-read-role (prompt)
  "Read a role name with PROMPT; return the symbol."
  (let* ((names (mapcar (lambda (r) (symbol-name (lispm-role-name r))) (lispm-roles)))
         (default (if (member lispm--last-role names) lispm--last-role
                    (symbol-name lispm-default-role))))
    (setq lispm--last-role (completing-read (format-prompt prompt default) names nil t nil nil default))
    (intern lispm--last-role)))

(define-obsolete-function-alias 'lispm--read-role #'lispm-read-role "0.8.0")

(defun lispm--read-agent (prompt)
  "Read the name of a running agent with PROMPT; return the agent."
  (let ((names (mapcar (lambda (a) (symbol-name (lispm-agent-name a))) (lispm-agents))))
    (unless names (user-error "%s" (lispm-tr "No agent is running; start one with M-x lispm")))
    (lispm-get-agent (completing-read prompt names nil t))))

(defun lispm--current-or-read (prompt)
  "The agent of the current session buffer, or one read with PROMPT."
  (or lispm-session-agent lispm-chat-agent (lispm--read-agent prompt)))

(defun lispm--project-agent ()
  "A running agent working in the current project, the most recent first."
  (let ((root (file-name-as-directory (expand-file-name (lispm-project-root)))))
    (seq-find (lambda (a) (and (equal (lispm-agent-root a) root) (not (lispm-system-agent-p a))))
              (reverse (lispm-agents)))))

;;;###autoload
(defun lispm (&optional role directory)
  "Start a new agent in DIRECTORY, as starting Claude Code there would.
The agent has `lispm-default-role'; with a prefix argument, choose
ROLE.  DIRECTORY defaults to the current project's root."
  (interactive
   (list (and current-prefix-arg (lispm-read-role (lispm-tr "Role")))
         (lispm-agents-read-directory 'lispm)))
  (lispm-show (lispm-start role directory)))

;;;###autoload
(defun lispm-resume (session)
  "Resume a recorded SESSION, sessions of the current project first.
With a prefix argument, include archived sessions."
  (interactive (list (lispm--read-session (lispm-tr "Resume session: ")
                                          current-prefix-arg)))
  (lispm-show (lispm-resume-file (plist-get session :file))))

(defun lispm-resume-agents ()
  "Resume every agent that was at work when Emacs last stopped.
Those are the agents the projects' inbox files hold inputs for: the
input of a turn under way, or inputs queued.  Each one's session is
opened again, which takes up what it was doing (see
`lispm--resume-calls'): a turn the user started waits for them to
say whether to go on, others go on.  Return the agents resumed."
  (interactive)
  (let ((resumed (delq nil (mapcar (lambda (session)
                                     (unless (seq-find (lambda (agent)
                                                         (equal (lispm-agent-id agent)
                                                                (plist-get session :session)))
                                                       (lispm-agents))
                                       (lispm-resume-session (plist-get session :session))))
                                   (lispm-inbox-sessions)))))
    (when (called-interactively-p 'any)
      (message "%s" (if resumed
                        (lispm-tr "Resumed %s" (mapconcat (lambda (agent) (symbol-name (lispm-agent-name agent)))
                                                          resumed ", "))
                      (lispm-tr "No agent was at work when Emacs last stopped"))))
    resumed))

(defun lispm-age (time)
  "A short age for TIME, float seconds."
  (let ((seconds (- (float-time) time)))
    (cond ((< seconds 3600) (lispm-tr "%dm" (/ seconds 60)))
          ((< seconds 86400) (lispm-tr "%dh" (/ seconds 3600)))
          (t (lispm-tr "%dd" (/ seconds 86400))))))

(defun lispm--agent-session (session)
  "Convert native SESSION description into a `lispm-agents' session plist."
  (list :agent 'lispm
        :id (plist-get session :id)
        :cwd (or (plist-get session :origin) (plist-get session :root))
        :title (plist-get session :title)
        :started (plist-get session :started)
        :time (plist-get session :time)
        :file (plist-get session :file)
        :parent (plist-get session :parent)))

(defun lispm--read-session (prompt &optional include-archived)
  "Read a recorded session with PROMPT; return its description.
Archived sessions are omitted unless INCLUDE-ARCHIVED or `current-prefix-arg'."
  (let* ((here (lispm-project-directory (lispm-project-root)))
         (here-p (lambda (s) (string-prefix-p here (plist-get s :file))))
         (all (lispm-sessions))
         (archived (unless (or include-archived current-prefix-arg)
                     (lispm-agents-archive-map (mapcar #'lispm--agent-session all))))
         (sessions (if archived
                       (seq-remove (lambda (s)
                                     (lispm-agents-archived-p
                                      (lispm--agent-session s) archived))
                                   all)
                     all))
         (sessions (append (seq-filter here-p sessions) (seq-remove here-p sessions)))
         (table (make-hash-table :test #'equal))
         (labels (mapcar (lambda (s)
                           (let ((label (format "%s %s %s  %s"
                                                (truncate-string-to-width
                                                 (lispm-project-name (plist-get s :root)) 16 nil ?\s)
                                                ;; Padded as wide as it shows: ages are
                                                ;; words in some languages.
                                                (truncate-string-to-width
                                                 (lispm-age (plist-get s :time)) 8 nil ?\s)
                                                (lispm-oneline (plist-get s :title) 60)
                                                (propertize (plist-get s :id) 'face 'shadow))))
                             (puthash label s table)
                             label))
                         sessions)))
    (unless labels (user-error "%s" (lispm-tr "No recorded sessions")))
    (gethash (completing-read prompt
                              (lambda (string pred action)
                                (if (eq action 'metadata)
                                    '(metadata (display-sort-function . identity))
                                  (complete-with-action action labels string pred)))
                              nil t)
             table)))

;;;###autoload
(defun lispm-switch (agent)
  "Switch to the session of a running AGENT."
  (interactive (list (lispm--read-agent (lispm-tr "Switch to agent: "))))
  (lispm-show agent))

;;;###autoload
(defun lispm-fork-at-point (&optional pos isolate)
  "Fork the current org session transcript at POS (default: point).
Copies the transcript verbatim from the start through the end of the
top-level section containing POS into a new session file with a fresh
session id, resumes it as a new agent, and shows it when called
interactively.  When invoked from a chat buffer, forks at the message
at point (or the end of the transcript).  With ISOLATE (or a prefix
argument interactively), materialize the Merkle `:TREE:' snapshot at
POS into a hidden workspace for parallel edits.  Return the forked agent."
  (interactive (list nil current-prefix-arg))
  (let* ((buffer (cond (lispm-session-mode (current-buffer))
                       ((and (bound-and-true-p lispm-chat-agent)
                             (buffer-live-p (lispm-agent-buffer lispm-chat-agent)))
                        (lispm-agent-buffer lispm-chat-agent))
                       (t (current-buffer))))
         (chat-pos (and (not (eq buffer (current-buffer)))
                        (or (get-text-property (point) 'lispm-section-pos)
                            (and (> (point) (point-min))
                                 (get-text-property (1- (point)) 'lispm-section-pos)))))
         (cut-pos (cond (pos pos)
                        ((eq buffer (current-buffer)) (point))
                        (chat-pos chat-pos)
                        (t (with-current-buffer buffer (point-max)))))
         (agent (with-current-buffer buffer
                  (lispm-session-fork-at-point cut-pos isolate))))
    (when (and (boundp 'lispm-agents-root-cache) (hash-table-p lispm-agents-root-cache))
      (remhash (directory-file-name (expand-file-name (lispm-agent-root agent)))
               lispm-agents-root-cache))
    (lispm--agent-changed agent)
    (when (called-interactively-p 'any)
      (lispm-show agent))
    agent))

;;;###autoload
(defun lispm-fork-diff (&optional agent)
  "Show the unified diff of isolated fork AGENT against its Merkle base."
  (interactive)
  (let* ((target (or agent (lispm-buffer-agent)))
         (diff (lispm-session-fork-diff target)))
    (if (called-interactively-p 'any)
        (if (string-empty-p diff)
            (message "LispM: no changes in fork %s" (lispm-agent-name target))
          (let ((buf (get-buffer-create (format "*LispM fork diff: %s*" (lispm-agent-name target)))))
            (with-current-buffer buf
              (let ((inhibit-read-only t))
                (erase-buffer)
                (insert diff)
                (diff-mode)
                (goto-char (point-min))))
            (pop-to-buffer buf)))
      diff)))

;;;###autoload
(defun lispm-fork-merge (&optional agent keep-workspace target write-conflicts)
  "DAG-merge isolated fork AGENT into TARGET (default: origin directory).
With KEEP-WORKSPACE (or prefix arg interactively), keep the hidden
workspace directory after a clean merge for further DAG syncs.
When WRITE-CONFLICTS is non-nil, materialize conflict markers on overlap.
Return the merge result plist."
  (interactive (list nil current-prefix-arg nil nil))
  (let* ((source (or agent (lispm-buffer-agent)))
         (res (lispm-session-fork-merge source keep-workspace target write-conflicts)))
    (when (eq (plist-get res :status) 'merged)
      (lispm--agent-changed source)
      (when target (lispm--agent-changed target)))
    (when (called-interactively-p 'any)
      (pcase (plist-get res :status)
        ('no-changes
         (message "LispM: fork %s has no file changes to merge" (lispm-agent-name source)))
        ('merged
         (message "LispM: merged fork %s (%d written, %d deleted)"
                  (lispm-agent-name source)
                  (length (plist-get res :written))
                  (length (plist-get res :deleted))))
        ('conflict-markers
         (message "LispM: conflict markers written in %s"
                  (string-join (plist-get res :conflicts) ", ")))
        ('conflict
         (message "LispM: merge conflict in %s"
                  (string-join (plist-get res :conflicts) ", ")))
        (_
         (message "LispM: merge failed: %s" (or (plist-get res :message)
                                                (plist-get res :output))))))
    res))

;;;###autoload
(defun lispm-fork-graph (&optional agent)
  "Display the Merkle Commit DAG for AGENT's project in `*LispM Merkle DAG*'."
  (interactive)
  (let* ((target (or agent (lispm-buffer-agent)))
         (buf (lispm-agent-buffer target))
         (kw (and (buffer-live-p buf) (with-current-buffer buf (lispm-transcript-keywords))))
         (raw-store (cdr (assoc "merkle_store" kw)))
         (store (if (and raw-store (lispm-merkle-store-path-p raw-store))
                    (expand-file-name raw-store)
                  (lispm-merkle-store-directory (lispm-agent-root target))))
         (graph (lispm-merkle-dag-graph store)))
    (when (called-interactively-p 'any)
      (let ((gbuf (get-buffer-create "*LispM Merkle DAG*")))
        (with-current-buffer gbuf
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert graph)
            (special-mode)
            (goto-char (point-min))))
        (pop-to-buffer gbuf)))
    graph))

;;;###autoload
(defun lispm-fork-prune (&optional all)
  "Prune inactive orphan Merkle fork workspaces and run Merkle GC.
With prefix argument ALL, prune all inactive orphan workspaces regardless
of `lispm-merkle-orphan-ttl-days'."
  (interactive "P")
  (let* ((agent (ignore-errors (lispm-buffer-agent)))
         (root (if agent (lispm-agent-root agent) default-directory))
         (store (lispm-merkle-store-directory root))
         (live-ids (delq nil (mapcar #'lispm-agent-id (lispm-agents))))
         (res (lispm-merkle-dag-prune store live-ids (if all 0 nil))))
    (when (called-interactively-p 'any)
      (message "LispM: pruned %d orphan fork workspaces and %d refs"
               (plist-get res :workspaces-removed)
               (plist-get res :refs-removed)))
    res))

(defun lispm--merkle-session-store (session)
  "Resolve the trusted Merkle store directory for recorded LispM SESSION, or nil."
  (let* ((file (plist-get session :file))
         (kw (and file (file-readable-p file)
                  (with-temp-buffer
                    (let ((coding-system-for-read 'utf-8)) (insert-file-contents file nil 0 8192))
                    (lispm-transcript-keywords))))
         (raw-store (cdr (assoc "merkle_store" kw)))
         (origin (or (cdr (assoc "merkle_origin" kw))
                     (plist-get session :cwd))))
    (cond
     ((and raw-store (lispm-merkle-store-path-p raw-store))
      (expand-file-name raw-store))
     ((and (stringp origin) (not (file-remote-p origin)))
      (let ((candidate (lispm-merkle-store-directory origin)))
        (and (file-directory-p candidate) candidate))))))

(defun lispm--merkle-on-session-archived (session archived)
  "Release Merkle refs and inactive workspace when LispM SESSION is ARCHIVED."
  (when (and archived (eq (plist-get session :agent) 'lispm))
    (let* ((id (plist-get session :id))
           (live (cl-some (lambda (a) (equal (lispm-agent-id a) id)) (lispm-agents)))
           (store (lispm--merkle-session-store session)))
      (when (and id (not live))
        (lispm-merkle-dag-release-session store id t)))))

(defun lispm--merkle-on-session-deleted (session)
  "Release Merkle refs and hidden workspace when LispM SESSION is deleted."
  (when (eq (plist-get session :agent) 'lispm)
    (let ((id (plist-get session :id))
          (store (lispm--merkle-session-store session)))
      (when id
        (lispm-merkle-dag-release-session store id t)))))

(add-hook 'lispm-agents-archive-functions #'lispm--merkle-on-session-archived)
(add-hook 'lispm-agents-delete-functions #'lispm--merkle-on-session-deleted)

(keymap-set lispm-session-mode-map "C-c C-x f" #'lispm-fork-at-point)

;;;; Native Org Link Types

(defun lispm--org-follow-buffer (name &optional _arg)
  "Follow a `buffer:' Org link by displaying buffer NAME."
  (let ((buf (get-buffer name)))
    (if (buffer-live-p buf)
        (pop-to-buffer buf)
      (user-error "Buffer %s is not open" name))))

(defun lispm--org-follow-agent (name &optional _arg)
  "Follow an `agent:' Org link by showing live agent NAME."
  (let ((agent (lispm-get-agent (intern name) t)))
    (if agent
        (lispm-show agent)
      (user-error "Agent %s is not running" name))))

(defun lispm--org-follow-merkle (oid &optional _arg)
  "Follow a `merkle:' Org link by diffing OID against the session's root."
  (unless (lispm-merkle-oid-p oid)
    (user-error "Invalid Merkle tree OID: %s" oid))
  (let* ((agent (lispm-buffer-agent))
         (root (lispm-agent-root agent))
         (buf (lispm-agent-buffer agent))
         (kw (and (buffer-live-p buf) (with-current-buffer buf (lispm-transcript-keywords))))
         (raw-store (cdr (assoc "merkle_store" kw)))
         (store (if (and raw-store (lispm-merkle-store-path-p raw-store))
                    (expand-file-name raw-store)
                  (lispm-merkle-store-directory root)))
         (cur (or (lispm-merkle-snapshot root store)
                  (user-error "Cannot snapshot %s for Merkle diff" root)))
         (diff (lispm-merkle-diff store oid cur)))
    (if (string-empty-p diff)
        (message "LispM: working tree matches %s" (substring oid 0 8))
      (let ((buf (get-buffer-create (format "*LispM merkle diff: %s*" (substring oid 0 8)))))
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert diff)
            (diff-mode)
            (goto-char (point-min))))
        (pop-to-buffer buf)))))

(with-eval-after-load 'ol
  (org-link-set-parameters "buffer" :follow #'lispm--org-follow-buffer)
  (org-link-set-parameters "agent" :follow #'lispm--org-follow-agent)
  (org-link-set-parameters "merkle" :follow #'lispm--org-follow-merkle))

(defun lispm-new-session ()
  "Start a fresh session like the current one: same role, same project.
A standing agent starts a new conversation; otherwise a new agent starts."
  (interactive)
  (let ((agent (lispm-buffer-agent)))
    (cond ((eq lispm-interface 'chat) (lispm-chat-clear agent nil))
          ((lispm-agent-standing agent)
           (pop-to-buffer (lispm-session-buffer agent t)))
          (t (lispm (lispm-agent-role agent) (lispm-agent-root agent))))))

;;;###autoload
(defun lispm-ask (agent text)
  "Give AGENT the request TEXT without leaving the current buffer.
AGENT is the running agent of the current project, or a new one."
  (interactive (let ((agent (or (lispm--project-agent) (lispm-start))))
                 (list agent (read-string (lispm-tr "Ask %s: " (lispm-agent-name agent))))))
  (when (and (called-interactively-p 'any) (null (lispm-backend-name agent)))
    (lispm-maybe-setup-model agent))
  (lispm-tell agent text)
  (display-buffer (lispm-agent-display-buffer agent)))

;;;###autoload
(defun lispm-ask-region (beg end text)
  "Ask the current project's agent TEXT about the region from BEG to END."
  (interactive (list (region-beginning) (region-end)
                     (read-string (lispm-tr "Ask about the region: "))))
  (let ((agent (or (lispm--project-agent) (lispm-start))))
    (when (and (called-interactively-p 'any) (null (lispm-backend-name agent)))
      (lispm-maybe-setup-model agent))
    (lispm-ask agent
               (format "%s\n\nThis concerns lines %d-%d of %s:\n\n%s"
                       text (line-number-at-pos beg) (line-number-at-pos end)
                       (if buffer-file-name
                           (format "the file %s" (abbreviate-file-name buffer-file-name))
                         (format "the buffer %s" (buffer-name)))
                       (buffer-substring-no-properties beg end)))))

(defun lispm-show-request (agent)
  "Show the request AGENT would send next: exactly what the model sees."
  (interactive (list (lispm--current-or-read (lispm-tr "Show request of: "))))
  (let* ((agent (lispm-get-agent agent))
         (request (condition-case err
                      (lispm-request-body agent)
                    (user-error
                     ;; Show what there is even if it cannot be sent yet.
                     (let ((parsed (with-current-buffer (lispm-session-buffer agent)
                                     (lispm-transcript-parse))))
                       (lispm-api-make-envelope
                        `((note . ,(error-message-string err))
                          (system . ,(or (plist-get parsed :system) ""))
                          (messages . ,(vconcat (plist-get parsed :messages))))))))))
    (with-current-buffer (get-buffer-create (format "*lispm-request: %s*" (lispm-agent-name agent)))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (dolist (header (lispm-api-envelope-headers request))
          (insert (format "// %s\n" header)))
        (insert (lispm-json-pretty (lispm-api-envelope-body request)) "\n"))
      (if (fboundp 'js-json-mode) (js-json-mode) (js-mode))
      (goto-char (point-min))
      (display-buffer (current-buffer)))))

(defun lispm-history ()
  "Show the git log of all agent memory, tasks and sessions."
  (interactive)
  (let ((default-directory (file-name-as-directory (expand-file-name lispm-directory))))
    (unless (file-directory-p ".git") (user-error "%s" (lispm-tr "No history yet")))
    (if (fboundp 'magit-log-current)
        (magit-log-current nil)
      (vc-print-root-log))))

(defun lispm-agenda-files ()
  "Task files of projects, characters, and system, for `org-agenda-files'."
  (mapcan (lambda (p) (file-expand-wildcards (expand-file-name p lispm-directory)))
          '("projects/*/tasks.org" "characters/*/tasks.org" "system/tasks.org")))
(defun lispm-org-memory-files ()
  "Existing `memory.org' paths across projects, roles, characters, and system."
  (mapcan (lambda (p) (file-expand-wildcards (expand-file-name p lispm-directory)))
          '("projects/*/memory.org" "system/memory.org" "roles/*/memory.org" "characters/*/memory.org")))
(defun lispm-org-refile-targets (&optional agent)
  "Return an `org-refile-targets' spec for existing LispM memory and task files.
Targets file roots (`:regexp . \"\\\\`a\\\\`\"') so refiled entries stay level-1
headings; pair with `org-refile-use-outline-path' set to `full-file-path'."
  (let* ((agent (or agent (ignore-errors (lispm-buffer-agent))))
         (preferred (when agent (list (lispm-memory-file agent) (lispm-tasks-file agent)
                                      (lispm-memory-file agent 'role))))
         (files (seq-filter #'file-exists-p
                            (delete-dups (append preferred (lispm-org-memory-files) (lispm-agenda-files))))))
    (when files `((,files :regexp . "\\`a\\`")))))
(defvar lispm--org-refile-target-buffer nil "Destination buffer of `org-refile'.")
(defun lispm--org-note-refile-buffer ()
  "Record the refile destination buffer for post-refile ID reconciliation."
  (setq lispm--org-refile-target-buffer (current-buffer)))
(defun lispm--org-tasks-buffer-p (buf)
  "Non-nil if BUF visits a LispM `tasks.org' under `lispm-directory'."
  (when-let* (((buffer-live-p buf)) (file (buffer-file-name buf)))
    (and (equal (file-name-nondirectory file) "tasks.org")
         (file-in-directory-p file lispm-directory))))
(defun lispm--org-reconcile-task-ids (buffer &optional pre-entries)
  "Ensure top-level headings in LispM `tasks.org' BUFFER have unique IDs.
PRE-ENTRIES is a list of `(MARKER . ID)' for pre-existing headings."
  (when (lispm--org-tasks-buffer-p buffer)
    (with-current-buffer buffer
      (save-excursion
        (save-restriction
          (widen)
          (let* ((entries (lispm-memory-entries buffer))
                 (pre-p (lambda (e) (seq-some (lambda (p) (and (eql (marker-position (car p)) (plist-get e :beg))
                                                               (equal (cdr p) (plist-get e :id)))) pre-entries)))
                 (used (delq nil (mapcar (lambda (e) (plist-get e :id)) (seq-filter pre-p entries))))
                 (all-used (copy-sequence (delq nil (mapcar (lambda (e) (plist-get e :id)) entries))))
                 (incoming (seq-remove pre-p entries))
                 remap ops)
            (dolist (e incoming)
              (let ((id (plist-get e :id)))
                (if (and id (not (member id used))) (push id used)
                  (let ((fresh (cl-loop for c = (format "T%04x" (random #x10000)) unless (member c all-used) return c)))
                    (push fresh all-used) (push fresh used)
                    (when id (push (cons id fresh) remap))
                    (push (list (plist-get e :beg) "ID" fresh) ops)))))
            (when remap
              (dolist (e incoming)
                (when-let* ((deps (org-entry-get (plist-get e :beg) "DEPENDS_ON"))
                            (parts (split-string deps "[, \t]+" t))
                            (mapped (mapcar (lambda (d) (or (cdr (assoc d remap)) d)) parts))
                            ((not (equal parts mapped))))
                  (push (list (plist-get e :beg) "DEPENDS_ON" (string-join mapped ", ")) ops))))
            (dolist (op (sort ops (lambda (a b) (> (car a) (car b)))))
              (org-entry-put (nth 0 op) (nth 1 op) (nth 2 op)))))))))
(defun lispm--org-around-refile (orig &rest args)
  "Snapshot open LispM `tasks.org' headings around ORIG `org-refile' with ARGS."
  (let ((snaps (mapcar (lambda (b)
                         (cons b (mapcar (lambda (e) (cons (with-current-buffer b (copy-marker (plist-get e :beg) t))
                                                           (plist-get e :id))) (lispm-memory-entries b))))
                       (seq-filter #'lispm--org-tasks-buffer-p (buffer-list))))
        (lispm--org-refile-target-buffer nil))
    (unwind-protect
        (prog1 (apply orig args)
          (when lispm--org-refile-target-buffer
            (lispm--org-reconcile-task-ids lispm--org-refile-target-buffer
                                           (alist-get lispm--org-refile-target-buffer snaps))))
      (dolist (s snaps) (dolist (p (cdr s)) (set-marker (car p) nil))))))
(with-eval-after-load 'org-refile
  (add-hook 'org-after-refile-insert-hook #'lispm--org-note-refile-buffer)
  (advice-add 'org-refile :around #'lispm--org-around-refile))
(defun lispm--org-capture-file (kind)
  "Initialize and return target file for `org-capture' KIND (`memory'/`tasks')."
  (let* ((agent (or (ignore-errors (lispm-buffer-agent)) (lispm--project-agent)))
         (buf (cond
               ((and agent (eq kind 'tasks)) (lispm-tasks-buffer agent t))
               (agent (lispm-memory-buffer agent nil nil t))
               ((eq kind 'tasks)
                (lispm-memory-visit (expand-file-name "tasks.org" (lispm-system-directory))
                                    "#+title: Tasks of the system\n#+todo: TODO NEXT BLOCKED | DONE CANCELLED\n" t))
               (t (lispm-memory-visit (expand-file-name "memory.org" (lispm-system-directory))
                                      "#+title: Memory of the system\n" t)))))
    (buffer-file-name buf)))
(defun lispm--org-capture-memory-file () "Return initialized `memory.org'." (lispm--org-capture-file 'memory))
(defun lispm--org-capture-tasks-file () "Return initialized `tasks.org'." (lispm--org-capture-file 'tasks))
(defvar org-capture-plist)
(defvar org-store-link-plist)
(defun lispm--org-capture-task-id ()
  "Return a unique `Txxxx' task ID for `org-capture'."
  (let* ((buf (or (and (boundp 'org-capture-plist) (plist-get org-capture-plist :buffer)) (current-buffer)))
         (ids (and (buffer-live-p buf) (mapcar (lambda (e) (plist-get e :id)) (lispm-memory-entries buf)))))
    (cl-loop for cand = (format "T%04x" (random #x10000)) unless (member cand ids) return cand)))
(defun lispm--org-capture-prop (key)
  "Return escaped `org-capture' property KEY from link or capture plist."
  (let ((s (or (and (boundp 'org-store-link-plist) (plist-get org-store-link-plist key))
               (and (boundp 'org-capture-plist) (plist-get org-capture-plist key))))
        (re (if (and (fboundp 'org-version) (version<= "9.8" (org-version)))
                "\\(\\\\*\\)%\\(\\^\\|\\\\\\*?[1-9][0-9]*\\)" "\\(\\\\*\\)%\\(\\^\\|\\\\[1-9][0-9]*\\)")))
    (if (and (stringp s) (not (string-empty-p (string-trim s))) (not (equal s "[[]]")))
        (replace-regexp-in-string
         re (lambda (m) (concat (make-string (1+ (* 2 (length (match-string 1 m)))) ?\\) "%" (match-string 2 m)))
         (org-escape-code-in-string (string-trim s)) t t) "")))
(defun lispm-org-capture-templates (&optional prefix)
  "Return optional `org-capture-templates' entries for LispM curation.
PREFIX defaults to \"l\", defining `<PREFIX>m' (memory) and `<PREFIX>t' (task)."
  (let ((p (or prefix "l")))
    (list (list p "LispM")
          (list (concat p "m") "Memory insight" 'entry '(file lispm--org-capture-memory-file)
                "* %?\n:PROPERTIES:\n:CREATED: %(lispm-memory-stamp)\n:END:\n%(lispm--org-capture-prop :initial)\n%(lispm--org-capture-prop :annotation)\n"
                :empty-lines 1)
          (list (concat p "t") "Task" 'entry '(file lispm--org-capture-tasks-file)
                "* TODO %?\n:PROPERTIES:\n:ID: %(lispm--org-capture-task-id)\n:CREATED: %(lispm-memory-stamp)\n:END:\n%(lispm--org-capture-prop :initial)\n%(lispm--org-capture-prop :annotation)\n"
                :empty-lines 1))))

(defun lispm-agenda ()
  "Show the tool calls awaiting approval in every live session."
  (interactive)
  (let ((org-agenda-files
         (delq nil (mapcar (lambda (a)
                             (let ((b (lispm-agent-buffer a)))
                               (and (buffer-live-p b) (buffer-file-name b))))
                           (lispm-agents)))))
    (unless org-agenda-files (user-error "%s" (lispm-tr "No live sessions")))
    (mapc (lambda (a) (lispm-save-session a)) (lispm-agents))
    (org-todo-list "WAITING")))

;;;; Dashboard

(defun lispm--dashboard-entries ()
  "Rows of the agent dashboard."
  (mapcar
   (lambda (a)
     (let ((waiting (length (lispm-awaiting a)))
           (usage (lispm-agent-usage a)))
       (list (lispm-agent-name a)
             (vector (symbol-name (lispm-agent-name a))
                     (symbol-name (lispm-agent-role a))
                     (lispm-project-name (lispm-agent-root a))
                     (propertize (lispm-state-name (lispm-agent-state a))
                                 'face (if (> waiting 0) 'warning 'default))
                     (or (lispm-agent-status a) "")
                     (if (> waiting 0) (number-to-string waiting) "")
                     (let ((n (length (lispm-agent-inbox a)))) (if (> n 0) (number-to-string n) ""))
                     (format "%d/%d/%d" (nth 0 usage) (nth 1 usage) (nth 2 usage))
                     (or (and (lispm-backend-name a) (lispm-agent-model* a)) "")
                     (or (lispm-agent-description a) "")))))
   (lispm-agents)))

(defvar-keymap lispm-dashboard-mode-map
  :doc "Keymap of `lispm-dashboard-mode'."
  "RET" #'lispm-dashboard-visit
  "k" #'lispm-dashboard-abort
  "g" #'revert-buffer)

(define-derived-mode lispm-dashboard-mode tabulated-list-mode "λ Agents"
  "List of agents and what they are doing."
  (setq tabulated-list-format (vector (list (lispm-tr "Agent") 20 t) (list (lispm-tr "Role") 10 t)
                                      (list (lispm-tr "Project") 14 t) (list (lispm-tr "State") 10 t)
                                      (list (lispm-tr "Activity") 28 nil) (list (lispm-tr "Wait") 5 t)
                                      (list (lispm-tr "Inbox") 6 t) (list (lispm-tr "Tokens in/out/cached") 22 nil)
                                      (list (lispm-tr "Model") 16 t) (list (lispm-tr "Description") 0 nil))
        tabulated-list-entries #'lispm--dashboard-entries)
  (tabulated-list-init-header))

(defun lispm-dashboard ()
  "Show all agents and what they are doing."
  (interactive)
  (with-current-buffer (get-buffer-create "*lispm-agents*")
    (lispm-dashboard-mode)
    (tabulated-list-print)
    (pop-to-buffer (current-buffer))))

(defun lispm-dashboard-visit ()
  "Visit the session of the agent at point."
  (interactive)
  (lispm-switch (lispm-get-agent (tabulated-list-get-id))))

(defun lispm-dashboard-abort ()
  "Abort the turn of the agent at point."
  (interactive)
  (lispm-abort (tabulated-list-get-id))
  (tabulated-list-print t))

(defun lispm--refresh-dashboard (&rest _)
  "Refresh the dashboard if it is shown."
  (when-let* ((buffer (get-buffer "*lispm-agents*")))
    (when (get-buffer-window buffer t)
      (with-current-buffer buffer (tabulated-list-print t)))))

(defun lispm--dashboard-language-changed ()
  "Show the dashboard again in the language now spoken."
  (when-let* ((buffer (get-buffer "*lispm-agents*")))
    (with-current-buffer buffer
      (lispm-dashboard-mode)
      (tabulated-list-print t))))

(dolist (h '(lispm-state-change-functions lispm-model-change-functions)) (add-hook h #'lispm--refresh-dashboard))
(add-hook 'lispm-language-changed-hook #'lispm--dashboard-language-changed)

;;;; Mode line

(defun lispm--mode-line ()
  "Mode line summary of the agents that are not idle."
  (let ((busy (seq-filter #'lispm-agent-busy-p (lispm-agents))))
    (when busy
      (concat " λ["
              (mapconcat (lambda (a)
                           (let ((waiting (eq (lispm-agent-state a) 'waiting)))
                             (propertize (format "%s%s" (lispm-agent-name a) (if waiting "!" "…"))
                                         'face (if waiting 'warning 'shadow))))
                         busy " ")
              "]"))))

;;;###autoload
(define-minor-mode lispm-mode-line-mode
  "Show working agents in the mode line; \"!\" marks one awaiting approval."
  :global t
  :group 'lispm
  (let ((entry '(:eval (lispm--mode-line))))
    (unless (listp global-mode-string)
      (setq global-mode-string (list global-mode-string)))
    (if lispm-mode-line-mode
        (add-to-list 'global-mode-string entry t)
      (setq global-mode-string (delete entry global-mode-string)))))

;;;; Native `lispm' provider in `lispm-agents'

(defun lispm-agent-sessions ()
  "Return every recorded LispM session as `lispm-agents' session plists."
  (mapcar #'lispm--agent-session (lispm-sessions)))

(defun lispm--compose-buffer (buffer)
  "Place point at the end of BUFFER for input composition and return BUFFER."
  (with-current-buffer buffer
    (goto-char (point-max)))
  buffer)

(defun lispm-agent-new (directory &optional role)
  "Start a LispM agent of ROLE in DIRECTORY and return its display buffer."
  (let ((agent (lispm-start role directory)))
    (prog1 (lispm--compose-buffer (lispm-agent-display-buffer agent))
      (lispm-maybe-setup-model agent))))

(defun lispm-agent-resume (session)
  "Resume LispM SESSION and return its display buffer."
  (lispm--compose-buffer
   (lispm-agent-display-buffer (lispm-resume-file (plist-get session :file)))))

(defun lispm-agent-buffer-p (buffer)
  "Return non-nil when BUFFER is the live primary buffer of a LispM session.
In the chat interface, the chat view represents the conversation once
created; a background agent without a chat view yet is represented by
its session transcript so every live agent appears once."
  (and (buffer-live-p buffer)
       (if (eq lispm-interface 'chat)
           (or (and (eq (buffer-local-value 'major-mode buffer) 'lispm-chat-mode)
                    (buffer-local-value 'lispm-chat-agent buffer))
               (when-let* ((_ (buffer-local-value 'lispm-session-mode buffer))
                           (agent (buffer-local-value 'lispm-session-agent buffer)))
                 (and (not (buffer-live-p (lispm-agent-view agent)))
                      agent)))
         (and (buffer-local-value 'lispm-session-mode buffer)
              (buffer-local-value 'lispm-session-agent buffer)))
       t))

(defun lispm--buffer-agent (&optional buffer)
  "Return the LispM agent of BUFFER (default current buffer), or nil."
  (let ((buf (or buffer (current-buffer))))
    (and (buffer-live-p buf)
         (or (buffer-local-value 'lispm-chat-agent buf)
             (buffer-local-value 'lispm-session-agent buf)))))

(defun lispm-agent-buffer-display (buffer)
  "Return the user-facing display buffer for LispM session BUFFER."
  (if-let* ((agent (lispm--buffer-agent buffer)))
      (lispm--compose-buffer (lispm-agent-display-buffer agent))
    buffer))

(defun lispm-agent-send (buffer text)
  "Insert TEXT at the end of LispM BUFFER's composer without submitting."
  (let ((target (lispm-agent-buffer-display buffer)))
    (with-current-buffer target
      (goto-char (point-max))
      (unless (or (bolp) (eq major-mode 'lispm-chat-mode))
        (insert "\n"))
      (insert text))))

(defun lispm-agent-submit (buffer text)
  "Submit TEXT immediately as the user's next message to LispM BUFFER."
  (let ((target (lispm-agent-buffer-display buffer)))
    (if-let* ((agent (lispm--buffer-agent target)))
        (progn
          (lispm-stop-at-condition agent)
          (lispm-tell agent text)
          (lispm-chat-schedule agent))
      (lispm-agent-send target text))))

(defun lispm-agent-rename (session title)
  "Rename recorded LispM SESSION to TITLE."
  (lispm-rename-session (plist-get session :file) title))

(defun lispm-agent-files (session)
  "Return every file recording LispM SESSION."
  (lispm-session-files (plist-get session :id)))

(defun lispm--tag-buffer ()
  "Tag the current LispM chat or session buffer with its session id and title."
  (when-let* ((agent (lispm--buffer-agent)))
    (let* ((id (lispm-agent-id agent))
           (session-buf (lispm-agent-buffer agent))
           (recorded (and id (gethash (lispm-agents-session-key (list :agent 'lispm :id id))
                                      (lispm-agents-opened-times))))
           (launched (or (and (buffer-live-p session-buf)
                              (buffer-local-value 'lispm-agents-buffer-launched session-buf))
                         recorded)))
      (unless (equal id lispm-agents-buffer-session-id)
        (setq lispm-agents-buffer-launched (or launched (float-time))))
      (setq lispm-agents-buffer-session-id id
            lispm-agents-buffer-title (or (lispm-session-title agent)
                                          lispm-agents-buffer-title
                                          (symbol-name (lispm-agent-name agent)))))))

(defun lispm--agent-buffer-status (buffer)
  "Return the `lispm-agents-status-functions' record for LispM BUFFER, or nil."
  (when (lispm-agent-buffer-p buffer)
    (when-let* ((agent (lispm--buffer-agent buffer)))
      (lispm-agent-status-record agent))))

(defun lispm--agent-changed (agent &optional status)
  "Update AGENT's tags and archive state, indicating STATUS changes to lists."
  (when (lispm-agent-p agent)
    (let ((view (lispm-agent-view agent)))
      (when (buffer-live-p view) (with-current-buffer view (lispm--tag-buffer)))
      (when (and (lispm-agent-busy-p agent) (lispm-agent-attended agent))
        (lispm-agents-user-wrote 'lispm (lispm-agent-id agent)))
      (let ((lispm-agents-status-buffer
             (and status (if (buffer-live-p view) view (lispm-agent-buffer agent)))))
        (run-hooks 'lispm-agents-changed-hook)))))

(defun lispm--agent-state-changed (agent)
  "Notify lists of a state transition for AGENT, keeping title changes separate."
  (lispm--agent-changed agent t))

(defun lispm--merkle-worktree (directory)
  "Resolve an isolated Merkle fork workspace DIRECTORY to its origin project.
Returns `(:root ORIGIN :label LABEL)' when DIRECTORY sits inside
`lispm-merkle-forks-root' and its origin project is known, else nil."
  (let* ((dir (file-name-as-directory (expand-file-name directory)))
         (forks-root (file-name-as-directory (expand-file-name (lispm-merkle-forks-root)))))
    (when (and (string-prefix-p forks-root dir)
               (not (equal dir forks-root)))
      (let* ((rel (directory-file-name (substring dir (length forks-root))))
             (fork-id (car (split-string rel "/" t)))
             (short-id (car (last (split-string fork-id "-"))))
             (origin
              (or (cl-some (lambda (agent)
                             (when (equal (file-name-as-directory
                                           (expand-file-name (lispm-agent-root agent)))
                                          dir)
                               (when-let* ((buf (lispm-agent-buffer agent))
                                           ((buffer-live-p buf))
                                           (o (with-current-buffer buf
                                                (cdr (assoc "merkle_origin"
                                                            (lispm-transcript-keywords))))))
                                 (directory-file-name (expand-file-name o)))))
                           (lispm-agents))
                  (cl-some (lambda (s)
                             (when (and (equal (plist-get s :id) fork-id)
                                        (plist-get s :origin))
                               (directory-file-name (expand-file-name (plist-get s :origin)))))
                           (lispm-sessions)))))
        (when origin
          (list :root origin :label (format "fork %s" short-id)))))))

(unless (assq 'lispm lispm-agents-defined)
  (lispm-agents-define
   'lispm
   :name "LispM"
   :text-icon "λ"
   :command #'lispm
   :key "l"
   :built-in t
   :sessions #'lispm-agent-sessions
   :new #'lispm-agent-new
   :resume #'lispm-agent-resume
   :buffer-p #'lispm-agent-buffer-p
   :display-buffer #'lispm-agent-buffer-display
   :send #'lispm-agent-send
   :submit #'lispm-agent-submit
   :rename #'lispm-agent-rename
   :files #'lispm-agent-files
   :worktree #'lispm--merkle-worktree
   :short-id (lambda (id) (car (last (split-string id "-")))))
  (when-let* ((entry (assq 'lispm lispm-agents-defined)))
    (setq lispm-agents-defined
          (cons entry (assq-delete-all 'lispm lispm-agents-defined)))))

(add-hook 'lispm-chat-mode-hook #'lispm--tag-buffer)
(add-hook 'lispm-session-mode-hook #'lispm--tag-buffer)
(add-hook 'lispm-agents-status-functions #'lispm--agent-buffer-status)
(add-hook 'lispm-state-change-functions #'lispm--agent-state-changed)
(add-hook 'lispm-title-change-functions #'lispm--agent-changed)

;; The editor's agents get LispM's tools whenever they are about.
(with-eval-after-load 'lispm-agents-mcp
  (require 'lispm-agents-bridge))

;; Hyperbole's Action Key on LispM presentations once Hyperbole loads.
(with-eval-after-load 'hyperbole
  (require 'lispm-hyperbole))

;; LispM's standing system agent and external MCP server start once the
;; user's init has had its say.
(if after-init-time
    (progn
      (lispm-system-agent-maybe-start)
      (lispm-mcp-server-maybe-start))
  (add-hook 'after-init-hook #'lispm-system-agent-maybe-start)
  (add-hook 'after-init-hook #'lispm-mcp-server-maybe-start))

(setq lispm-show-agent-function #'lispm-show
      lispm-open-dashboard-function #'lispm-dashboard
      lispm-read-session-function #'lispm--read-session)

(provide 'lispm-agent)
(provide 'lispm)
;;; lispm-agent.el ends here
