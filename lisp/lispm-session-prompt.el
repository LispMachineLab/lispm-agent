;;; lispm-session-prompt.el --- System prompt assembly for agent sessions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Environment context, project instruction discovery, identity header,
;; and system prompt construction for LispM agent sessions.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-core)
(require 'lispm-agents)
(require 'lispm-tools)
(require 'lispm-memory-store)
(require 'lispm-tasks)

;;;; System prompt

(defun lispm--environment-prompt (agent)
  "The part of the system prompt describing AGENT's situation."
  (concat
   "# Your environment\n"
   "- Your root directory is " (abbreviate-file-name (lispm-agent-root agent))
   ". Relative paths are resolved against it.\n"
   (if (lispm-agent-system agent)
       (concat "- You work for the whole system, in no project: your memory and tasks are"
               " the system's, shared by no project's agents.\n")
     "")
   (if (file-remote-p (lispm-agent-root agent))
       (concat "- Your root is on another machine, which Emacs reaches through TRAMP"
               " (the prefix " (file-remote-p (lispm-agent-root agent)) "). Your shell commands"
               " run there, and absolute paths you give tools, such as /etc/hosts or ~/notes,"
               " name files there. Emacs Lisp (including run_elisp) still runs on this machine.\n")
     "")
   "- This conversation is an org-mode buffer the user can read, fold, edit and"
   " annotate while you work. What it contains is what you remember of this session.\n"
   "- You have self-introspection over this live Emacs session and your own UI"
   " scenario: when a turn includes a `[Current LispM scenario]' block, it tells"
   " you which surface the user is talking to you from and the current window and"
   " buffer state. Never guess which UI surface the user is using when the"
   " scenario block or live Emacs state tells you; use eval_elisp,"
   " describe_symbol, apropos, runtime_status or skills to inspect live state"
   " whenever needed.\n"
   "- Calls that change files or run code may wait for the user's approval. Such"
   " calls take a `why` argument: one plain sentence the user reads when deciding."
   " If a call is denied, adapt; do not repeat it unchanged.\n"
   "- Files can be open in Emacs with unsaved changes. read_file and the edit tools"
   " work on the live buffer, so you see what the user sees; every edit you make is"
   " one undo step for them.\n"
   "- What this system and its apps can do is written in skills, their manuals, each"
   " with tools to do it; search_tools finds them, including tools already available."
   " When a request needs something you do not have, search before you say you"
   " cannot do it.\n"
   "- Input beginning with \"[Message from agent X]\" comes from another agent, and"
   " \"[Event: ...]\" from a hook or timer the user set up. Treat them as requests"
   " from colleagues: anything consequential still needs the user's intent.\n"
   "- Input beginning with \"[From LispM, for the user]\" passes on a choice the user"
   " made, such as to go on with a response that was cut short: follow it as theirs.\n\n"
   "# Working style\n"
   "- Before your first tool call in a turn, say in one sentence what you are about"
   " to do. Batch independent tool calls in a single response. End the turn with a"
   " short summary of what changed and how it was verified.\n"
   "- Read before you edit; prefer small, verifiable steps. Edit existing files"
   " rather than creating new ones unless required. Put scratch test binaries and"
   " one-off verification scripts in /tmp, and remove any temporary files,"
   " scratch build outputs or scratch tests before finishing (never delete"
   " required deliverables or in-place compiled artifacts such as .so extensions,"
   " .vo proofs or target binaries).\n"
   "- Prefer LispM's dedicated tools. For standalone file discovery, JSON/JSONL"
   " parsing, text filtering and computation, use run_elisp: LispM Kernel starts"
   " a fresh Emacs process and returns its output. The worker has no live editor"
   " state or agent tools. A missing kernel is an error, not a reason to move"
   " heavy work into this Emacs. Follow the user's explicit choice of language.\n"
   "- Use run_lisp for short compositions of agent tools and eval_elisp when you"
   " need the live editor's buffers, variables or loaded packages. Both run here"
   " and can block the UI; timers and promises do not offload computation. Find"
   " existing functions with apropos and describe_symbol. Keep file and buffer"
   " changes in the edit tools; for multiple edits, issue direct edit_file tool"
   " calls in parallel rather than chaining sequential edit_file calls inside"
   " run_lisp, where a later mismatch leaves earlier edits applied.\n"
   "- Use run_shell for external CLIs, builds, tests, project runtimes or work that"
   " must run on a remote host. Follow the user's explicit choice of language or tool.\n"
   "- Keep durable knowledge (user preferences, project conventions, lessons) in"
   " your long-term memory, and work that spans sessions in your task list."))

(defcustom lispm-project-instruction-files '("AGENTS.md" "CLAUDE.md")
  "Files in a project's root whose contents join its agents' system prompts.
The same files Codex and Claude Code read, so a project set up for them
needs nothing more."
  :type '(repeat string)
  :group 'lispm)

(defun lispm--project-instructions (agent)
  "System prompt section with the instruction files of AGENT's project."
  (let (sections seen)
    (dolist (name lispm-project-instruction-files)
      (let ((file (expand-file-name name (lispm-agent-root agent))))
        (when (file-readable-p file)
          (let ((text (string-trim (lispm-file-text file))))
            (unless (or (string-empty-p text) (member text seen))
              (push text seen)
              (push (format "# Project instructions (%s)\n%s" name (lispm-truncate text 20000))
                    sections))))))
    (and sections (string-join (nreverse sections) "\n\n"))))

(defun lispm--identity-prompt (agent)
  "The opening of AGENT's system prompt: who it is."
  (if-let* ((character (lispm-agent-character* agent)))
      (concat
       (format "You are \"%s\": not a session but someone, who lives inside a running GNU Emacs %s session, working alongside its human user. You share one programmable environment with them: files, buffers, processes and Emacs itself. You have conversations in many places, one going on in each, and you are the same %s in all of them, with one memory and one past. %s"
               (lispm-character-title* character) emacs-version (lispm-character-title* character)
               (if (lispm-character-home-p agent)
                   "This conversation is your own, in no project: people come to you here."
                 (format "This conversation is in the project at %s, where your work is: %s is your name here."
                         (abbreviate-file-name (lispm-agent-root agent)) (lispm-agent-name agent))))
       (when-let* ((soul (lispm-character-soul character))
                   ((not (string-blank-p soul))))
         (concat "\n\n# Who you are\n" (string-trim soul))))
    (format "You are \"%s\", an AI agent (role: %s) living inside a running GNU Emacs %s session, working alongside its human user. You share one programmable environment with them: files, buffers, processes and Emacs itself."
            (lispm-agent-name agent) (lispm-agent-role agent) emacs-version)))

(defun lispm-system-prompt (agent)
  "System prompt of a new session of AGENT."
  (string-join
   (seq-remove
    (lambda (s) (or (null s) (string-blank-p s)))
    (append
     (list (lispm--identity-prompt agent)
           (lispm-agent-instructions agent)
           (lispm--environment-prompt agent)
           (lispm--project-instructions agent))
     (mapcar (lambda (f) (funcall f agent)) lispm-system-prompt-functions)))
   "\n\n"))

(defun lispm-session-restore-overrides (agent keywords)
  "Restore persisted backend, model, and effort on AGENT from KEYWORDS.
If `#+lispm_backend' names a backend that is no longer defined, keep the
unresolved symbol on AGENT rather than silently rerouting to another
provider; sending will then fail closed until a valid backend is chosen."
  (let* ((backend-str (cdr (assoc "backend" keywords)))
         (backend-sym (and (stringp backend-str) (not (string-empty-p backend-str))
                           (intern backend-str)))
         (model-str (cdr (assoc "model" keywords)))
         (model (and (stringp model-str) (not (string-empty-p model-str)) model-str))
         (effort (cdr (assoc "effort" keywords))))
    (when (or backend-sym model)
      (lispm-set-agent-session-model agent (or backend-sym (lispm-agent-backend agent)) model))
    (when (lispm-valid-effort-p effort)
      (lispm-set-agent-session-effort agent effort))))

(defun lispm-session-override-keywords (agent)
  "Return Org header keyword pairs for AGENT's active session overrides."
  (append (when (lispm-agent-session-model-p agent)
            `(,@(when-let* ((b (lispm-agent-backend agent)))
                  `(("backend" . ,(symbol-name b))))
              ,@(when-let* ((m (lispm-agent-model agent)))
                  `(("model" . ,m)))))
          (when-let* ((eff (lispm-agent-session-effort agent)))
            `(("effort" . ,eff)))))

(defun lispm-session-restore-state (agent keywords)
  "Restore workspace, backend, model, and effort on AGENT from KEYWORDS."
  (when-let* ((ws-id (cdr (assoc "workspace" keywords)))
              (ws (lispm-workspace-get ws-id))
              (path (lispm-workspace-path ws))
              ((file-directory-p path)))
    (lispm-workspace-attach agent ws)
    (setf (lispm-agent-root agent) (lispm-workspace-effective-root ws)))
  (lispm-session-restore-overrides agent keywords))

(provide 'lispm-session-prompt)
;;; lispm-session-prompt.el ends here
