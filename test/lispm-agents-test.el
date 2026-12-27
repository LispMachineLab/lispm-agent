;;; lispm-agents-test.el --- Tests for editor agents  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for editor agents.

;;; Code:

(require 'lispm-test-helpers)

(ert-deftest lispm-test-agent-available-p ()
  "An agent run as a CLI can run exactly when its program is on PATH; one
running inside Emacs always can; one never defined cannot."
  (lispm-test--with-agents
      '((claude :name "Claude Code" :program "lispm-test-no-such-program")
        (codex :name "Codex" :program "emacs")
        (lispm :name "LispM" :new ignore))
    (should-not (lispm-agents-available-p 'claude))
    (should (lispm-agents-available-p 'codex))
    (should (lispm-agents-available-p 'lispm))
    (should-not (lispm-agents-available-p 'hermes))
    (should (equal (mapcar #'car (lispm-agents-available)) '(codex lispm)))))

(ert-deftest lispm-test-agents-built-in-first ()
  "Agents are offered those built in first, then in the order defined."
  (lispm-test--with-agents
      '((hermes :name "Hermes" :new ignore)
        (lispm :name "LispM" :new ignore :built-in t)
        (claude :name "Claude Code" :new ignore :built-in t))
    (should (equal (mapcar #'car (lispm-agents-available)) '(lispm claude hermes)))
    (lispm-agents-define 'hermes :name "Hermes, again" :new #'ignore)
    (should (equal (mapcar #'car lispm-agents-defined) '(hermes lispm claude)))
    (lispm-agents-undefine 'lispm)
    (should (equal (mapcar #'car (lispm-agents-available)) '(claude hermes)))))

(ert-deftest lispm-test-agent-keys-follow-the-agent ()
  "An agent's key starts it, in its keymaps and a list's of the agents, while
it can run; it does nothing once its program is gone or it is undefined."
  (let ((program "emacs"))
    (lispm-test--with-agents
        `((codex :name "Codex" :program "emacs" :key "x" :command lispm-agents-codex-new))
      (should (eq (keymap-lookup lispm-agents-map "x") 'lispm-agents-codex-new))
      (should (eq (keymap-lookup lispm-test--agent-list-map "x") 'lispm-agents-codex-new))
      (setf (plist-get (alist-get 'codex lispm-agents-defined) :program) "lispm-test-no-such-program")
      (should-not (keymap-lookup lispm-agents-map "x"))
      (setf (plist-get (alist-get 'codex lispm-agents-defined) :program) program)
      (lispm-agents-undefine 'codex)
      (should-not (keymap-lookup lispm-agents-map "x"))
      (should-not (keymap-lookup lispm-test--agent-list-map "x")))))

(ert-deftest lispm-test-agent-keys-leave-other-commands-be ()
  "An agent's key taken by another command stays that command's, and its
parent's bindings do not count; an agent taking another's key gives it
back when it goes."
  (lispm-test--with-agents nil
    (keymap-set lispm-agents-map "r" #'lispm-agents-send-region)
    (set-keymap-parent lispm-test--agent-list-map special-mode-map)
    (let ((inhibit-message t))
      (lispm-agents-define 'greedy :name "Greedy" :new #'ignore :key "r" :command #'ignore))
    (should (eq (keymap-lookup lispm-agents-map "r") 'lispm-agents-send-region))
    (lispm-agents-undefine 'greedy)
    (should (eq (keymap-lookup lispm-agents-map "r") 'lispm-agents-send-region))
    ;; h is the list's parent's, describe-mode: Hermes may have it.
    (lispm-agents-define 'hermes :name "Hermes" :new #'ignore :key "h" :command 'lispm-hermes-new)
    (should (eq (keymap-lookup lispm-test--agent-list-map "h") 'lispm-hermes-new))
    (lispm-agents-define 'other :name "Other" :new #'ignore :key "h" :command 'other-new)
    (should (eq (keymap-lookup lispm-agents-map "h") 'other-new))
    (lispm-agents-undefine 'other)
    (should (eq (keymap-lookup lispm-agents-map "h") 'lispm-hermes-new))
    (should (eq (keymap-lookup lispm-test--agent-list-map "h") 'lispm-hermes-new))
    (lispm-agents-undefine 'hermes)
    (should-not (keymap-lookup lispm-agents-map "h"))
    (should (eq (keymap-lookup lispm-test--agent-list-map "h") 'describe-mode))))

(ert-deftest lispm-test-launch-requires-installed-cli ()
  "Starting an agent whose CLI is missing, or no agent at all, is a user
error, before anything runs."
  (lispm-test--with-agents
      '((claude :name "Claude Code" :program "lispm-test-no-such-program"))
    (should-error (lispm-agents-launch 'claude temporary-file-directory "x" nil)
                  :type 'user-error)
    (should-error (lispm-agents-new 'hermes temporary-file-directory) :type 'user-error)))

(ert-deftest lispm-test-sessions-skip-missing-agents ()
  "No record of an agent whose CLI is missing is read or listed."
  (let ((read nil))
    (lispm-test--with-agents
        `((claude :name "Claude Code" :program "lispm-test-no-such-program"
                  :sessions ,(lambda () (setq read t) nil)))
      (should (null (lispm-agents-sessions-list)))
      (should-not read))))

(ert-deftest lispm-test-sessions-of-every-agent ()
  "Every agent's sessions are listed, newest first; an agent whose
sessions cannot be read lists none, and the others still list theirs."
  (lispm-test--with-agents
      `((lispm :name "LispM" :new ignore
               :sessions ,(lambda ()
                            (list (list :agent 'lispm :id "a" :started 1.0 :time 1.0)
                                  (list :agent 'lispm :id "b" :started 3.0 :time 3.0))))
        (codex :name "Codex" :program "emacs"
               :sessions ,(lambda () (list (list :agent 'codex :id "c" :started 2.0 :time 2.0))))
        (broken :name "Broken" :new ignore :sessions ,(lambda () (error "No store"))))
    (let ((inhibit-message t))
      (should (equal (mapcar (lambda (s) (plist-get s :id)) (lispm-agents-sessions-list))
                     '("b" "c" "a"))))))

(ert-deftest lispm-test-session-readers-feed-lists-only ()
  "A list's sessions come from an agent's session reader where it has
one, without waiting: an agent whose reader has nothing yet is pending,
one whose reader fails lists none, and agents without a reader are read
as they are.  The session list and the picker never ask a reader."
  (let ((lispm-agents-session-readers nil)
        (lispm-agents--candidates nil)
        (lispm-agents-sessions-arrived-hook nil)
        (arrived 0))
    (add-hook 'lispm-agents-sessions-arrived-hook (lambda () (setq arrived (1+ arrived))))
    (cl-flet ((session (agent id time title)
                (list :agent agent :id id :started time :time time :title title :cwd "/tmp/project/")))
      (lispm-test--with-agents
          `((lispm :name "LispM" :new ignore
                   :sessions ,(lambda () (list (session 'lispm "l" 2.0 "L"))))
            (codex :name "Codex" :new ignore
                   :sessions ,(lambda () (list (session 'codex "c" 3.0 "C"))))
            (claude :name "Claude Code" :new ignore
                    :sessions ,(lambda () (list (session 'claude "a" 1.0 "A"))))
            (hermes :name "Hermes" :new ignore
                    :sessions ,(lambda () (list (session 'hermes "h" 5.0 "H")))))
        (should (eq (lispm-agents-add-session-reader 'codex (lambda () 'pending)) 'codex))
        (lispm-agents-add-session-reader
         'claude (lambda () (list (session 'claude "a" 4.0 "A, read") nil)))
        (lispm-agents-add-session-reader 'hermes (lambda () (error "No store")))
        ;; Each change of readers draws the lists again.
        (should (= arrived 3))
        (let ((inhibit-message t))
          (pcase-let ((`(,sessions . ,pending) (lispm-agents-sessions-snapshot)))
            (should (equal (mapcar (lambda (s) (plist-get s :title)) sessions) '("A, read" "L")))
            (should (equal pending '(codex)))))
        ;; One reader per agent: a new one replaces the old.
        (dolist (agent '(codex claude hermes))
          (lispm-agents-add-session-reader agent (lambda () (error "A reader was asked"))))
        (should (= (length lispm-agents-session-readers) 3))
        (should (equal (mapcar (lambda (s) (plist-get s :id)) (lispm-agents-sessions-list))
                       '("h" "c" "l" "a")))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt table &rest _) (car (all-completions "" table)))))
          (should (equal (plist-get (lispm-agents--read-session "Agent session: ") :id) "h")))
        (lispm-agents-remove-session-reader 'codex)
        (lispm-agents-remove-session-reader 'claude)
        (lispm-agents-remove-session-reader 'hermes)
        (lispm-agents-remove-session-reader 'hermes)
        (should-not lispm-agents-session-readers)
        (should (= arrived 9))
        (should (equal (lispm-agents-sessions-snapshot)
                       (cons (lispm-agents-sessions-list) nil)))))))

(ert-deftest lispm-test-agent-worktrees-join-their-projects ()
  "A Claude worktree joins its repository and a Codex worktree the known
project of its name; the Codex app's scratch tree holds chats."
  (lispm-test--with-agents nil
    (lispm-agents-setup-claude)
    (lispm-agents-setup-codex)
    (let* ((repo (make-temp-file "lispm-test-repo" t))
           (claude (expand-file-name ".claude/worktrees/feature" repo))
           (codex (expand-file-name (format "~/.codex/worktrees/1a2b/%s" (file-name-nondirectory repo))))
           (scratch (expand-file-name "2026-10-20/chat" lispm-agents-codex-chats-directory)))
      (unwind-protect
          (progn
            (make-directory claude t)
            (let ((roots (lispm-agents-resolve-roots (list repo claude codex scratch))))
              (should (equal (cdr (assoc claude roots)) (directory-file-name repo)))
              (should (equal (cdr (assoc codex roots)) (directory-file-name repo)))
              (should (eq (cdr (assoc scratch roots)) 'chats)))
            (should (equal (lispm-agents-location-label claude (directory-file-name repo))
                           "⎇ feature"))
            (should (equal (lispm-agents-location-label codex (directory-file-name repo))
                           "⎇ codex worktree")))
        (clrhash lispm-agents-root-cache)
        (delete-directory repo t)))))

(ert-deftest lispm-test-agent-archive-survives-an-unreadable-state ()
  "Archived sessions are kept across starts; a state file that does not
read is moved aside, not replaced by the next archiving."
  (let* ((directory (make-temp-file "lispm-test-state" t))
         (lispm-agents-state-file (expand-file-name "agent-sessions.eld" directory))
         (lispm-agents--archived 'unloaded)
         (cut-short "(:archived (\"claude:1\" \"cod")
         (one '(:agent claude :id "1"))
         (two '(:agent codex :id "2")))
    (unwind-protect
        (progn
          (lispm-agents-set-archived one t)
          (should-not (file-exists-p (concat lispm-agents-state-file ".part")))
          (setq lispm-agents--archived 'unloaded)
          (should (lispm-agents-archived-p one))
          (should-not (lispm-agents-archived-p two))
          ;; A write cut short leaves a file that does not read.
          (with-temp-file lispm-agents-state-file (insert cut-short))
          (setq lispm-agents--archived 'unloaded)
          (let ((inhibit-message t))
            (should-not (lispm-agents-archived-p one)))
          (lispm-agents-set-archived two t)
          (should (equal (with-temp-buffer
                           (insert-file-contents (concat lispm-agents-state-file ".unreadable"))
                           (buffer-string))
                         cut-short))
          (setq lispm-agents--archived 'unloaded)
          (should (equal (lispm-agents-archived-keys) '("codex:2"))))
      (delete-directory directory t))))

(ert-deftest lispm-test-codex-sessions-named-by-the-index ()
  "A Codex session is titled by its thread name in the index, else by its
first prompt; context Codex injects is no prompt."
  (let* ((home (make-temp-file "lispm-test-codex" t))
         (lispm-agents-codex-sessions-directory (expand-file-name "sessions/" home))
         (lispm-agents-codex-index-file (expand-file-name "session_index.jsonl" home))
         (file (expand-file-name "2026/10/20/rollout-1.jsonl" lispm-agents-codex-sessions-directory)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file) t)
          (with-temp-file file
            (insert "{\"type\":\"session_meta\",\"payload\":{\"id\":\"0199\",\"cwd\":\"/tmp\",\"timestamp\":\"2026-10-20T08:00:00Z\"}}\n"
                    "{\"type\":\"response_item\",\"payload\":{\"type\":\"message\",\"role\":\"user\",\"content\":[{\"type\":\"input_text\",\"text\":\"# AGENTS.md instructions\"}]}}\n"
                    "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Fix the build\"}}\n"))
          (let ((session (car (lispm-agents-codex-sessions))))
            (should (equal (plist-get session :title) "Fix the build"))
            (should (equal (plist-get session :id) "0199"))
            (should (numberp (plist-get session :started))))
          (lispm-agents-codex--rename (list :id "0199") "Build fix")
          (should (equal (plist-get (car (lispm-agents-codex-sessions)) :title) "Build fix"))
          ;; Codex may record more than the head holds before the first prompt.
          (with-temp-file file
            (insert "{\"type\":\"session_meta\",\"payload\":{\"id\":\"0201\",\"cwd\":\"/tmp\",\"timestamp\":\"2026-10-20T08:00:00Z\"}}\n"
                    "{\"type\":\"response_item\",\"payload\":{\"type\":\"additional_tools\",\"tools\":\""
                    (make-string (* 2 lispm-agents-transcript-head-bytes) ?x) "\"}}\n"
                    "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Ship it\"}}\n"
                    "{\"type\":\"event_msg\",\"payload\":{\"type\":\"token_count\",\"info\":\""
                    (make-string (* 2 lispm-agents-transcript-tail-bytes) ?y) "\"}}\n"))
          (should (equal (plist-get (car (lispm-agents-codex-sessions)) :title) "Ship it"))
          ;; A subagent's thread is listed under the thread that spawned it,
          ;; titled by its task: its prompts are what its parent told it.
          (with-temp-file file
            (insert "{\"type\":\"session_meta\",\"payload\":{\"id\":\"0202\",\"cwd\":\"/tmp\","
                    "\"timestamp\":\"2026-10-20T08:00:00Z\",\"thread_source\":\"subagent\","
                    "\"parent_thread_id\":\"0201\",\"agent_nickname\":\"Linnaeus\","
                    "\"agent_path\":\"/root/integration_review\"}}\n"
                    "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Review the integration\"}}\n"))
          (let ((session (car (lispm-agents-codex-sessions))))
            (should (equal (plist-get session :parent) "0201"))
            (should (equal (plist-get session :title) "integration_review (Linnaeus)"))
            (should (lispm-agents-session-resumable-p session))))
      (remhash file lispm-agents-session-cache)
      (delete-directory home t))))

(ert-deftest lispm-test-claude-subagents-under-their-session ()
  "A subagent's transcript, which Claude keeps under the session that ran
it, is listed as a session under that one, titled by its task, or under
the subagent that started it; its files are its own, and it is not
resumed but opened, since Claude resumes sessions of its own only."
  (lispm-test--with-agents nil
    (lispm-agents-setup-claude)
    (let* ((lispm-agents-claude-projects-directory (make-temp-file "lispm-test-claude" t))
           (project (expand-file-name "-tmp/" lispm-agents-claude-projects-directory))
           (file (expand-file-name "0199.jsonl" project))
           (subagents (expand-file-name "0199/subagents/" project))
           (first (expand-file-name "agent-a1.jsonl" subagents))
           (second (expand-file-name "agent-a2.jsonl" subagents))
           (shown nil)
           (lispm-agents-show-function (lambda (buffer) (setq shown buffer)))
           (lispm-agents-main-window-function #'selected-window))
      (unwind-protect
          (progn
            (make-directory subagents t)
            (with-temp-file file
              (insert "{\"type\":\"user\",\"cwd\":\"/tmp\",\"message\":{\"role\":\"user\",\"content\":\"Fix the build\"}}\n"))
            (with-temp-file first
              (insert "{\"type\":\"user\",\"cwd\":\"/tmp\",\"isSidechain\":true,\"message\":{\"role\":\"user\",\"content\":\"<task>Find the failing test</task>\"}}\n"))
            (with-temp-file (expand-file-name "agent-a1.meta.json" subagents)
              (insert "{\"agentType\":\"Explore\",\"description\":\"Find the failing test\",\"spawnDepth\":1}"))
            (with-temp-file (expand-file-name "agent-a1.prefix.json" subagents)
              (insert "{}"))
            (with-temp-file second
              (insert "{\"type\":\"user\",\"cwd\":\"/tmp\",\"isSidechain\":true,\"message\":{\"role\":\"user\",\"content\":\"Read the log\"}}\n"))
            (with-temp-file (expand-file-name "agent-a2.meta.json" subagents)
              (insert "{\"agentType\":\"Explore\",\"description\":\"Read the log\",\"spawnDepth\":2,\"parentAgentId\":\"a1\"}"))
            (let* ((sessions (lispm-agents-claude-sessions))
                   (session (seq-find (lambda (s) (equal (plist-get s :id) "0199")) sessions))
                   (one (seq-find (lambda (s) (equal (plist-get s :id) "agent-a1")) sessions))
                   (two (seq-find (lambda (s) (equal (plist-get s :id) "agent-a2")) sessions)))
              (should (= (length sessions) 3))
              (should-not (plist-get session :parent))
              (should (equal (plist-get one :parent) "0199"))
              (should (equal (plist-get one :title) "Find the failing test"))
              (should (equal (plist-get two :parent) "agent-a1"))
              (should (equal (lispm-agents-claude--session-files one)
                             (list first (expand-file-name "agent-a1.meta.json" subagents)
                                   (expand-file-name "agent-a1.prefix.json" subagents))))
              (should (equal (lispm-agents-claude--session-files two)
                             (list second (expand-file-name "agent-a2.meta.json" subagents))))
              (should (equal (lispm-agents-claude--session-files session)
                             (list file (directory-file-name (expand-file-name "0199" project)))))
              (should (lispm-agents-session-resumable-p session))
              (should-not (lispm-agents-session-resumable-p one))
              ;; The tree follows the parents, in the order given.
              (should (equal (lispm-agents-session-tree (list two one session))
                             (list (list session (list one (list two))))))
              (should (equal (lispm-agents-session-tree (list two))
                             (list (list two))))
              (should (string-search "↳ Find the failing test"
                                     (lispm-agents-session-label
                                      (plist-put (copy-sequence one) :time 0.0) 60.0)))
              (lispm-agents-resume-session one)
              (should (equal (buffer-file-name shown) first))
              (kill-buffer shown)))
        (dolist (transcript (list file first second))
          (remhash transcript lispm-agents-session-cache))
        (delete-directory lispm-agents-claude-projects-directory t)))))

(ert-deftest lispm-test-agents-session-tree ()
  "Sessions whose parents are listed go under them, keeping their order;
one whose parent is not listed, or is itself, stands on its own, and
agents' ids never mix."
  (let ((a (list :agent 'codex :id "1"))
        (b (list :agent 'codex :id "2" :parent "1"))
        (c (list :agent 'codex :id "3" :parent "1"))
        (d (list :agent 'claude :id "1" :parent "9"))
        (e (list :agent 'claude :id "2" :parent "1"))
        (f (list :agent 'codex :id "4" :parent "4")))
    (should (equal (lispm-agents-session-tree (list c a d b e f))
                   (list (list a (list c) (list b)) (list d (list e)) (list f))))
    (should (equal (lispm-agents-session-tree nil) nil))))

(ert-deftest lispm-test-agents-buffer-status ()
  "What an agent's buffer is doing is what the first status function to
know it says; those blocked on their user, then those failed, are
waiting, without changing the projects' opening order."
  (let* ((asks (generate-new-buffer "*codex:one*"))
         (failed (generate-new-buffer "*codex:two*"))
         (busy (generate-new-buffer "*codex:three*"))
         (records `((,asks :state blocked :kind permission) (,failed :state error)
                    (,busy :state working :progress 40)))
         (lispm-agents-status-functions
          (list (lambda (_buffer) nil)
                (lambda (buffer) (cdr (assq buffer records)))))
         (lispm-agents-terminal-modes '(fundamental-mode))
         (lispm-agents-terminal-live-p-function #'buffer-live-p))
    (unwind-protect
        (lispm-test--with-agents '((codex :name "Codex" :program "emacs"))
          (dolist (buffer (list asks failed busy))
            (with-current-buffer buffer
              (setq lispm-agents-buffer-agent 'codex)))
          (with-current-buffer asks (setq default-directory "/tmp/asks/"))
          (with-current-buffer failed (setq default-directory "/tmp/failed/"))
          (with-current-buffer busy (setq default-directory "/tmp/busy/"))
          (should (equal (lispm-agents-buffer-status asks) '(:state blocked :kind permission)))
          (should-not (lispm-agents-buffer-status (current-buffer)))
          (should (lispm-agents-buffer-waiting-p asks))
          (should (lispm-agents-buffer-waiting-p failed))
          (should-not (lispm-agents-buffer-waiting-p busy))
          (should (equal (lispm-agents-waiting-buffers) (list asks failed)))
          (let ((groups (lispm-agents-group-by-directory
                         (list (list :agent 'codex :id "1" :cwd "/tmp/busy/" :title "Busy" :started 9.0 :time 9.0)
                               (list :agent 'codex :id "2" :cwd "/tmp/asks/" :title "Asks" :started 2.0 :time 2.0)
                               (list :agent 'codex :id "3" :cwd "/tmp/quiet/" :title "Quiet" :started 8.0 :time 8.0))
                         (list busy asks))))
            (should (equal (mapcar (lambda (group) (plist-get group :dir)) groups)
                           '("/tmp/busy" "/tmp/quiet" "/tmp/asks")))
            (should (plist-get (car (last groups)) :waiting))
            (should-not (plist-get (cadr groups) :waiting))))
      (mapc #'kill-buffer (list asks failed busy)))))

(ert-deftest lispm-test-agent-status-record ()
  "An agent's state is told as a record of what it does: blocked on an
approval or a condition, failed at a stopped call, working, or idle."
  (lispm-test-env
    (lispm-defrole worker "Works.")
    (let ((agent (lispm-start 'worker project)))
      (should (equal (lispm-agent-status-record agent) '(:state idle :msg nil)))
      (lispm-set-state agent 'requesting "thinking")
      (should (equal (lispm-agent-status-record agent) '(:state working :msg "thinking")))
      (puthash "c1" (list :name "write_file" :status 'ask) (lispm-agent-pending agent))
      (lispm-set-state agent 'waiting "1 call awaits approval")
      (should (equal (lispm-agent-status-record agent)
                     '(:state blocked :kind permission :msg "1 call awaits approval")))
      (puthash "c1" (list :name "write_file" :status 'stopped) (lispm-agent-pending agent))
      (should (equal (lispm-agent-status-record agent)
                     '(:state error :msg "1 call awaits approval")))
      (setf (lispm-agent-condition agent) '(:id "x" :title "Context full"))
      (should (equal (plist-get (lispm-agent-status-record agent) :kind) 'question))
      (clrhash (lispm-agent-pending agent))
      (setf (lispm-agent-condition agent) nil)
      (lispm-set-state agent 'idle)
      (should (equal (plist-get (lispm-agent-status-record agent) :state) 'idle))
      (lispm-retire agent))))

(ert-deftest lispm-test-claude-sessions-titled-by-their-name ()
  "A Claude session is titled by its first prompt until it is named.  The
name lives beside the transcript, which Claude rewrites, and a blank one
names nothing.  A transcript without a prompt is no session."
  (let* ((lispm-agents-claude-projects-directory (make-temp-file "lispm-test-claude" t))
         (file (expand-file-name "-tmp/0199.jsonl" lispm-agents-claude-projects-directory))
         (empty (expand-file-name "-tmp/0200.jsonl" lispm-agents-claude-projects-directory))
         (title (lambda () (plist-get (car (lispm-agents-claude-sessions)) :title))))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file) t)
          (with-temp-file file
            (insert "{\"type\":\"user\",\"cwd\":\"/tmp\",\"message\":{\"role\":\"user\",\"content\":\"Fix the build\"}}\n"))
          (with-temp-file empty
            (insert "{\"type\":\"system\",\"cwd\":\"/tmp\"}\n"))
          (should (= (length (lispm-agents-claude-sessions)) 1))
          (should (equal (funcall title) "Fix the build"))
          (lispm-agents-claude--rename (car (lispm-agents-claude-sessions)) "Build fix")
          (should (equal (funcall title) "Build fix"))
          (lispm-agents-claude--rename (car (lispm-agents-claude-sessions)) " ")
          (should (equal (funcall title) "Fix the build")))
      (remhash file lispm-agents-session-cache)
      (remhash empty lispm-agents-session-cache)
      (delete-directory lispm-agents-claude-projects-directory t))))

(ert-deftest lispm-test-age-short-date ()
  "Old sessions are dated, short; recent ones by their age."
  (let ((now (float-time (encode-time '(0 0 12 13 10 2026 nil -1 nil)))))
    (should (equal (lispm-agents-age (- now 120) now) "2m"))
    (should (equal (lispm-agents-age (float-time (encode-time '(0 0 12 13 5 2026 nil -1 nil))) now)
                   "5/13/26"))))

(ert-deftest lispm-test-local-http-content-type ()
  "A local server's answer is JSON unless its handler names its type."
  (let ((sent nil))
    (cl-letf (((symbol-function 'process-send-string) (lambda (_ string) (push string sent)))
              ((symbol-function 'process-send-eof) #'ignore))
      (lispm-local-http--reply 'connection '("200 OK" "{}"))
      (lispm-local-http--reply 'connection '("200 OK" "<p>" "text/html; charset=utf-8")))
    (should (string-search "Content-Type: application/json\r\n" (nth 1 sent)))
    (should (string-search "Content-Type: text/html; charset=utf-8\r\n" (nth 0 sent)))))

(ert-deftest lispm-test-agents-interface-is-emacs ()
  "Without a program drawing an interface around them, the agents run in
Eat's terminals, are shown with `pop-to-buffer', start in the selected
window's project and ask with LispM UI's `lispm-ui-confirm'; such a
program says other ways, which are followed."
  (should (eq lispm-agents-terminal-make-function #'lispm-agents-eat-make))
  (should (eq lispm-agents-show-function #'pop-to-buffer))
  (should (eq lispm-agents-main-window-function #'selected-window))
  (should (eq lispm-agents-confirm-function #'lispm-ui-confirm))
  (let* ((made nil) (shown nil) (asked nil) (deleted nil) (answer nil)
         (lispm-agents-terminal-make-function
          (lambda (name program &rest args)
            (setq made (cons program args))
            (get-buffer-create (format "*%s*" name))))
         (lispm-agents-terminal-live-p-function #'buffer-live-p)
         (lispm-agents-terminal-modes '(fundamental-mode))
         (lispm-agents-show-function (lambda (buffer) (setq shown buffer)))
         (lispm-agents-confirm-function (lambda (question _detail action)
                                          (push (cons question action) asked)
                                          answer)))
    (lispm-test--with-agents
        `((tool :name "Tool" :program "emacs"
                :new-arguments ,(lambda () (cons "0199" '("--new")))
                :delete ,(lambda (session) (push (plist-get session :id) deleted))))
      (let ((buffer (lispm-agents-new 'tool temporary-file-directory)))
        (unwind-protect
            (progn
              (should (equal made '("emacs" "--new")))
              (should (eq shown buffer))
              (should (equal (buffer-local-value 'lispm-agents-buffer-session-id buffer) "0199"))
              (should (string-prefix-p "New Tool · " (lispm-agents-buffer-label buffer))))
          (kill-buffer buffer)))
      (let ((session '(:agent tool :id "0200" :title "Old work")))
        (lispm-agents-delete-session session)
        (should (equal (car asked) '("Delete the Tool session “Old work”?" . "Delete")))
        (should-not deleted)
        (setq answer t)
        (lispm-agents-delete-session session)
        (should (equal deleted '("0200")))))))

(ert-deftest lispm-test-agents-launch-keeps-context-window-configuration ()
  "A child gets the configured context window, without its parent's session.
The terminal adapter starts a real batch child that reports only the
variables under test.  Launching must leave Emacs's environment unchanged."
  (let* ((variables '("CLAUDE_CODE_MAX_CONTEXT_TOKENS" "ANTHROPIC_MODEL"
                      "CLAUDECODE" "CLAUDE_PID" "CLAUDE_EFFORT"
                      "CLAUDE_CODE_SESSION_ID" "CLAUDE_CODE_SSE_PORT"
                      "CLAUDE_AGENT_SDK_SESSION_ID" "CLAUDE_PREVIEW_HOST"))
         (process-environment
          (append '("CLAUDE_CODE_MAX_CONTEXT_TOKENS=400000"
                    "ANTHROPIC_MODEL=gateway-custom-model"
                    "CLAUDECODE=1" "CLAUDE_PID=123" "CLAUDE_EFFORT=low"
                    "CLAUDE_CODE_SESSION_ID=parent-session" "CLAUDE_CODE_SSE_PORT=12345"
                    "CLAUDE_AGENT_SDK_SESSION_ID=parent-sdk" "CLAUDE_PREVIEW_HOST=parent-preview")
                  process-environment))
         (parent-environment (copy-sequence process-environment))
         (child-environment nil)
         (terminal (generate-new-buffer " *lispm-test-launch-environment*"))
         (program (expand-file-name invocation-name invocation-directory))
         (lispm-agents-sessions-changed-hook nil)
         (lispm-agents-terminal-live-p-function #'ignore)
         (lispm-agents-terminal-make-function
          (lambda (_name child-program &rest args)
            (with-temp-buffer
              (should (= 0 (apply #'call-process child-program nil '(t nil) nil args)))
              (goto-char (point-min))
              (setq child-environment (read (current-buffer))))
            terminal)))
    (unwind-protect
        (lispm-test--with-agents `((tool :name "Tool" :program ,program))
          (lispm-agents-launch
           'tool temporary-file-directory "lispm-test-launch-environment"
           (list "-Q" "--batch" "--eval"
                 (prin1-to-string `(prin1 (mapcar #'getenv ',variables)))))
          (should (equal child-environment
                         '("400000" "gateway-custom-model" nil nil nil nil nil nil nil)))
          (should (equal process-environment parent-environment)))
      (kill-buffer terminal))))

(ert-deftest lispm-test-agents-resume-with-model-cli ()
  "Claude and Codex resume the same session with an optional model argv.
A live session is reused normally, but never silently ignores a model."
  (let* ((made nil) (buffers nil) (shown nil)
         (lispm-agents-sessions-changed-hook nil)
         (lispm-agents-terminal-modes '(fundamental-mode))
         (lispm-agents-terminal-live-p-function #'buffer-live-p)
         (lispm-agents-show-function (lambda (buffer) (setq shown buffer)))
         (lispm-agents-terminal-make-function
          (lambda (name program &rest args)
            (push (list default-directory program args) made)
            (let ((buffer (get-buffer-create (format "*%s*" name))))
              (push buffer buffers)
              buffer))))
    (unwind-protect
        (lispm-test--with-agents nil
          (cl-letf (((symbol-function 'executable-find) #'identity))
            (lispm-agents-setup-claude)
            (lispm-agents-setup-codex)
            (pcase-dolist (`(,agent ,flag) '((claude "--resume") (codex "resume")))
              ;; Keep the real CLI argument builders without starting servers.
              (let ((props (lispm-agents-props agent)))
                (setf (plist-get props :context) nil
                      (plist-get props :arguments) nil))
              (let* ((id (format "lispm-test-resume-%s" agent))
                     (session (list :agent agent :id id :cwd temporary-file-directory
                                    :title "Continue this work")))
                (should (lispm-agents-session-model-resumable-p session))
                (let ((buffer (lispm-agents-resume-session session "  gateway/custom model  ")))
                  (should (eq shown buffer))
                  (should (equal (car made)
                                 (list temporary-file-directory (symbol-name agent)
                                       (list flag id "--model" "gateway/custom model"))))
                  (should (eq (buffer-local-value 'lispm-agents-buffer-agent buffer) agent))
                  (should (equal (buffer-local-value 'lispm-agents-buffer-session-id buffer) id))
                  (should (equal (buffer-local-value 'lispm-agents-buffer-title buffer)
                                 "Continue this work"))
                  (let ((count (length made)))
                    (should (eq (lispm-agents-resume-session session) buffer))
                    (should-error (lispm-agents-resume-session session "another-model")
                                  :type 'user-error)
                    (should (= (length made) count))
                    (should (buffer-live-p buffer)))
                  (kill-buffer buffer))
                (lispm-agents-resume-session session)
                (should (equal (nth 2 (car made)) (list flag id)))
                (kill-buffer shown)))))
      (mapc (lambda (buffer) (when (buffer-live-p buffer) (kill-buffer buffer))) buffers))))

(ert-deftest lispm-test-agents-resume-with-model-compatible-providers ()
  "Old one-argument resume callbacks still work without a model.
Unsupported providers and Claude subagent transcripts reject a model."
  (let* ((called nil) (made nil)
         (buffer (generate-new-buffer " *lispm-test-resume-provider*"))
         (lispm-agents-sessions-changed-hook nil)
         (lispm-agents-show-function #'ignore)
         (lispm-agents-terminal-make-function
          (lambda (_name _program &rest args) (push args made) buffer)))
    (unwind-protect
        (lispm-test--with-agents
            `((old-cli :name "Old CLI" :program "emacs"
                       :resume-arguments ,(lambda (id) (list "resume" id)))
              (internal :name "Internal" :new ignore
                        :resume ,(lambda (session) (push session called) buffer))
              (custom :name "Custom" :program "emacs"
                      :resume-arguments ,(lambda (id) (list "resume" id))
                      :model-arguments ,(lambda (model) (list "--model" model))
                      :resume ,(lambda (session) (push session called) buffer)))
          (dolist (agent '(old-cli internal custom))
            (let ((session (list :agent agent :id (symbol-name agent)
                                 :cwd temporary-file-directory :title "Old work")))
              (should-not (lispm-agents-session-model-resumable-p session))
              (should-error (lispm-agents-resume-session session "custom-model")
                            :type 'user-error)
              (should (eq (lispm-agents-resume-session session) buffer))))
          (should (equal made '(("resume" "old-cli"))))
          (should (equal (mapcar (lambda (session) (plist-get session :agent)) called)
                         '(custom internal)))
          (lispm-agents-setup-claude)
          (let ((child '(:agent claude :id "agent-child" :parent "parent")))
            (should-not (lispm-agents-session-model-resumable-p child))
            (should-error (lispm-agents-resume-session child "custom-model") :type 'user-error))
          (should (equal made '(("resume" "old-cli")))))
      (kill-buffer buffer))))

(ert-deftest lispm-test-agents-resume-with-model-prompt ()
  "The context action prompts with model history; blank and cancelled
input start nothing, while a custom name reaches the resume arguments."
  (let* ((made nil) (prompt nil) (answer "  ")
         (lispm-agents-model-history '("earlier-model"))
         (lispm-agents-sessions-changed-hook nil)
         (lispm-agents-show-function #'ignore)
         (buffer (generate-new-buffer " *lispm-test-resume-prompt*")))
    (unwind-protect
        (lispm-test--with-agents nil
          (lispm-agents-setup-claude)
          (let ((session (list :agent 'claude :id "prompt-session"
                               :cwd temporary-file-directory :title "Old work")))
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest args)
                         (setq prompt args)
                         (if (eq answer 'cancel) (signal 'quit nil) answer)))
                      ((symbol-function 'lispm-agents-launch)
                       (lambda (&rest args) (push args made) buffer))
                      ((symbol-function 'executable-find) #'identity))
              (should-error (lispm-agents-session-act 'resume-with session) :type 'user-error)
              (should-not made)
              (setq answer 'cancel)
              (should (eq (condition-case nil
                              (progn (lispm-agents-session-act 'resume-with session) 'returned)
                            (quit 'cancelled))
                          'cancelled))
              (should-not made)
              (setq answer "  provider/custom-model  ")
              (lispm-agents-session-act 'resume-with session)
              (should (equal prompt '("Resume with model: " nil lispm-agents-model-history)))
              (should (equal (nth 3 (car made))
                             '("--resume" "prompt-session" "--model" "provider/custom-model"))))))
      (kill-buffer buffer))))

(ert-deftest lispm-test-agents-confirm-in-lispm-ui ()
  "Deleting a session asks in the alert of the interface drawing LispM
UI's, Cancel beside the action; Escape keeps the session.  A program
asking with the old function asks the same way."
  (let* ((deleted nil) (alerts nil) (press nil)
         (lispm-ui-alert-function
          (lambda (icon message buttons detail)
            (push (list icon message (mapcar #'car buttons) detail) alerts)
            (nth 1 (seq-find (lambda (button) (eq (nth 2 button) press)) buttons)))))
    (lispm-test--with-agents
        `((tool :name "Tool" :program "emacs"
                :delete ,(lambda (session) (push (plist-get session :id) deleted))))
      (let ((session '(:agent tool :id "0200" :title "Old work")))
        (setq press 'cancel)
        (lispm-agents-delete-session session)
        (should-not deleted)
        (should (equal (car alerts) '(caution "Delete the Tool session “Old work”?" ("Cancel" "Delete")
                                              "Tool removes it from its store; this cannot be undone.")))
        (setq press 'default)
        (lispm-agents-delete-session session)
        (should (equal deleted '("0200")))))
    (should (eq (symbol-function 'lispm-agents-yes-or-no-p) 'lispm-ui-confirm))))

(ert-deftest lispm-test-agents-list-claims-sessions ()
  "Listing the sessions tells a terminal started fresh which session it
runs, the first of its agent begun there since it started, with no list
of the agents drawn: so it is shown again rather than resumed twice."
  (let* ((launched (float-time))
         (buffer (generate-new-buffer "*codex:project*"))
         (lispm-agents-terminal-modes '(fundamental-mode))
         (lispm-agents-terminal-live-p-function #'buffer-live-p))
    (unwind-protect
        (lispm-test--with-agents
            `((codex :name "Codex" :program "emacs"
                     :sessions ,(lambda ()
                                  (list (list :agent 'codex :id "0199" :cwd "/tmp/project/"
                                              :title "Fix the build" :time 2.0
                                              :started (+ launched 1))))))
          (with-current-buffer buffer
            (setq default-directory "/tmp/project/"
                  lispm-agents-buffer-agent 'codex
                  lispm-agents-buffer-launched launched))
          (should-not (lispm-agents-session-buffer "0199"))
          (lispm-agents-sessions-list)
          (should (equal (buffer-local-value 'lispm-agents-buffer-session-id buffer) "0199"))
          (should (equal (lispm-agents-buffer-label buffer) "Fix the build"))
          (should (eq (lispm-agents-session-buffer "0199") buffer)))
      (kill-buffer buffer))))

(ert-deftest lispm-test-agents-alive-is-not-running ()
  "An agent inside Emacs is alive while its buffer lives, and running only
while it works or waits for its user: its session is found and written
to idle or not, but an idle one is not listed among the running.  A
terminal runs while its process lives, whatever its program does."
  (let* ((chat (generate-new-buffer "*lispm chat*"))
         (terminal (generate-new-buffer "*codex:project*"))
         (project (file-name-as-directory (make-temp-file "lispm-test-project" t)))
         (other (file-name-as-directory (make-temp-file "lispm-test-other" t)))
         (state 'idle)
         (lispm-agents-terminal-modes '(fundamental-mode))
         (lispm-agents-terminal-live-p-function #'buffer-live-p)
         (lispm-agents-status-functions
          (list (lambda (buffer) (and (eq buffer chat) (list :state state))))))
    (unwind-protect
        (lispm-test--with-agents
            `((codex :name "Codex" :program "emacs")
              (lispm :name "LispM" :new ignore :buffer-p ,(lambda (buffer) (eq buffer chat))))
          (with-current-buffer chat
            (setq default-directory project
                  lispm-agents-buffer-session-id "0300"))
          (with-current-buffer terminal
            (setq default-directory other
                  lispm-agents-buffer-agent 'codex
                  lispm-agents-buffer-session-id "0199"))
          (should (lispm-agents-alive-p chat))
          (should-not (lispm-agents-running-p chat))
          (should (lispm-agents-alive-p terminal))
          (should (lispm-agents-running-p terminal))
          (should (equal (lispm-agents-live-buffers) (list chat terminal)))
          (should (equal (lispm-agents-running-buffers) (list terminal)))
          (should (eq (lispm-agents-session-buffer "0300") chat))
          (should (eq (lispm-agents-session-buffer "0199") terminal))
          (dolist (busy '(working blocked error))
            (setq state busy)
            (should (lispm-agents-running-p chat)))
          (setq state 'done)
          (should-not (lispm-agents-running-p chat))
          (setq state 'working)
          (should (equal (lispm-agents-running-buffers) (list chat terminal)))
          ;; Sending prefers the project's agent, idle or not.
          (setq state 'idle)
          (cl-letf (((symbol-function 'lispm-agents-project-directory)
                     (lambda () project)))
            (should (eq (lispm-agents--pick-terminal) chat)))
          (kill-buffer chat)
          (should-not (lispm-agents-alive-p chat))
          (should-not (lispm-agents-session-buffer "0300")))
      (mapc (lambda (buffer) (when (buffer-live-p buffer) (kill-buffer buffer)))
            (list chat terminal))
      (delete-directory project t)
      (delete-directory other t))))

(ert-deftest lispm-test-agents-user-wrote-unarchives ()
  "A session the user writes to leaves the archive, and the lists of
sessions are told once; one not archived, or written to again, changes
nothing."
  (lispm-test--with-agents '((lispm :name "LispM" :new ignore))
    (let ((session '(:agent lispm :id "0300"))
          (told 0))
      (dlet ((lispm-agents-sessions-changed-hook (list (lambda () (cl-incf told)))))
        (should-not (lispm-agents-user-wrote 'lispm "0300"))
        (should (= told 0))
        (lispm-agents-set-archived session t)
        (should (lispm-agents-archived-p session))
        (should (lispm-agents-user-wrote 'lispm "0300"))
        (should-not (lispm-agents-archived-p session))
        (should (= told 1))
        (should-not (lispm-agents-user-wrote 'lispm "0300"))
        (should-not (lispm-agents-user-wrote 'lispm nil))
        (should (= told 1))
        ;; The state file says so too.
        (setq lispm-agents--archived 'unloaded)
        (should-not (lispm-agents-archived-p session))))))

(provide 'lispm-agents-test)
;;; lispm-agents-test.el ends here
