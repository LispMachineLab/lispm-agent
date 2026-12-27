;;; lispm-terminal-test.el --- Tests for the LispM terminal and regression checks  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for the LispM terminal and regression checks.

;;; Code:

(require 'lispm-test-helpers)

(defun lispm-test--terminal-text ()
  "The sessions of the terminal, drawn now, as plain text."
  (lispm-terminal-redraw)
  (with-current-buffer lispm-terminal--sessions-name
    (substring-no-properties (buffer-string))))

(defun lispm-test--terminal-who-line ()
  "The who line of the terminal, drawn now, as plain text."
  (lispm-terminal-redraw)
  (with-current-buffer lispm-terminal--who-name
    (substring-no-properties (buffer-string))))

(defun lispm-test--terminal-recorded-session (root text)
  "An agent of ROOT told TEXT, answered, and ended: a recorded session."
  (let ((agent (lispm-start nil root)))
    (setq lispm-test--scripts
          `((,(lispm-agent-name agent) ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
    (lispm-tell agent text)
    (should (lispm-test--wait (lispm-test--idle-p agent)))
    (lispm-retire agent)
    agent))

(ert-deftest lispm-test-terminal-layout ()
  "The terminal is the sessions, the listener talking to LispM itself, and
the who line, in a frame with no bars; leaving it gives the frame back."
  (let ((frame (selected-frame)))
    (lispm-test-with-terminal
      (let* ((listener (selected-window))
             (sessions (get-buffer-window lispm-terminal--sessions-name))
             (who (get-buffer-window lispm-terminal--who-name)))
        (should (lispm-terminal-p))
        (should (eq (lispm-terminal-agent) (lispm-system-agent)))
        (should (eq (window-buffer listener) (lispm-agent-view (lispm-system-agent))))
        (should (eq (window-parameter listener 'mode-line-format) 'none))
        (should (eq (window-parameter sessions 'window-side) 'left))
        (should (eq (window-parameter who 'window-side) 'bottom))
        (should (= (window-total-height who) 1))
        (should (= (frame-parameter frame 'menu-bar-lines) 0))
        ;; The terminal's keys, in the listener as in the sessions.
        (should (eq (key-binding (kbd "C-c C-s")) #'lispm-terminal-sessions))
        (should (eq (key-binding (kbd "RET")) #'lispm-chat-return))
        (with-current-buffer lispm-terminal--sessions-name
          (should (eq (key-binding (kbd "C-c C-n")) #'lispm-terminal-next))
          (should (eq (key-binding (kbd "RET")) #'lispm-terminal-talk)))
        ;; Laid out again, whatever was done to the windows.
        (delete-other-windows)
        (lispm-terminal)
        (should (get-buffer-window lispm-terminal--sessions-name))
        (should (eq (lispm-terminal-agent) (lispm-system-agent)))))
    (should-not lispm-terminal-mode)
    (should-not (get-buffer lispm-terminal--sessions-name))
    (should-not (get-buffer lispm-terminal--who-name))
    (should (equal (frame-parameter frame 'menu-bar-lines)
                   (cdr (assq 'menu-bar-lines (frame-parameters frame)))))
    (should-not (seq-find (lambda (buffer) (buffer-local-value 'lispm-terminal-keys-mode buffer))
                          (buffer-list)))))

(ert-deftest lispm-test-terminal-sessions ()
  "The sessions list LispM itself, the agents alive and the recorded
sessions; RET on a recorded one resumes it in the listener."
  (lispm-test-with-terminal
    (let* ((done (lispm-test--terminal-recorded-session project "Fix the build"))
           (alive (lispm-start nil project)))
      (setq lispm-terminal--recorded nil)
      (should (string-match-p
               (concat "\\`Sessions \\? keys\n\\+ New session\n\n▸ λ LispM *\n\n"
                       "  Agents\n  New session *\n    assistant@project\n"
                       "  Fix the build 0m\n    assistant@project\n\\'")
               (lispm-test--terminal-text)))
      (with-current-buffer lispm-terminal--sessions-name
        (goto-char (point-min))
        (let ((kinds nil))
          (dotimes (_ 4)
            (lispm-terminal-next-entry)
            (push (plist-get (lispm-terminal--entry-at) :kind) kinds))
          (should (equal kinds '(recorded recorded agent system))))
        (lispm-terminal-previous-entry)
        (should (eq (plist-get (lispm-terminal--entry-at) :agent) alive))
        (lispm-terminal-next-entry)
        (lispm-terminal-talk (lispm-terminal--entry-at)))
      (let ((resumed (lispm-terminal-agent)))
        (should (equal (lispm-agent-id resumed) (lispm-agent-id done)))
        (should (eq (window-buffer (selected-window)) (lispm-agent-view resumed)))
        (should (string-match-p "  Agents\n▸ Fix the build *\n    assistant@project<2>\n  New session"
                                (lispm-test--terminal-text)))
        (lispm-terminal-rename (list :kind 'agent :agent resumed) "Build fixed")
        (should (string-match-p "▸ Build fixed" (lispm-test--terminal-text)))))))

(ert-deftest lispm-test-terminal-mouse-and-new-button ()
  "Clicking a session in the sessions switches the listener to it, and
clicking `+ New session' opens a new session."
  (lispm-test-with-terminal
    (let* ((first (lispm-start nil project))
           (sessions-win (get-buffer-window lispm-terminal--sessions-name))
           (click-at (lambda (pos)
                       (lispm-terminal-click
                        (list 'mouse-1 (list sessions-win pos '(0 . 0) 0))))))
      (lispm-terminal-redraw)
      (with-current-buffer lispm-terminal--sessions-name
        (let ((first-pos (lispm-terminal--find (lispm-agent-id first)))
              (sys-pos (lispm-terminal--find (lispm-agent-id (lispm-system-agent)))))
          (should first-pos)
          (should sys-pos)
          ;; Each entry has its own mouse-face cons cell so hover does not bleed.
          (should-not (eq (get-text-property first-pos 'mouse-face)
                          (get-text-property sys-pos 'mouse-face)))
          (funcall click-at first-pos)
          (should (eq (lispm-terminal-agent) first))
          (should (eq (window-buffer (selected-window)) (lispm-agent-view first)))
          (funcall click-at sys-pos)
          (should (eq (lispm-terminal-agent) (lispm-system-agent)))
          (should (eq (window-buffer (selected-window))
                      (lispm-agent-view (lispm-system-agent))))))
      ;; Clicking `+ New session' creates a new session in the listener.
      (cl-letf (((symbol-function 'lispm-agents-read-directory)
                 (lambda (&rest _) project)))
        (with-current-buffer lispm-terminal--sessions-name
          (goto-char (point-min))
          (should (search-forward "+ New session" nil t))
          (funcall click-at (match-beginning 0))))
      (should-not (eq (lispm-terminal-agent) (lispm-system-agent)))
      (should-not (eq (lispm-terminal-agent) first))
      (should (eq (window-buffer (selected-window))
                  (lispm-agent-view (lispm-terminal-agent)))))))

(ert-deftest lispm-test-terminal-next ()
  "C-c C-n and C-c C-p go round the agents alive, as the sessions list them."
  (lispm-test-with-terminal
    (let* ((first (lispm-start nil project))
           (second (lispm-start nil project)))
      (lispm-terminal-next)
      (should (eq (lispm-terminal-agent) second))
      (lispm-terminal-next)
      (should (eq (lispm-terminal-agent) first))
      (lispm-terminal-next)
      (should (eq (lispm-terminal-agent) (lispm-system-agent)))
      (lispm-terminal-previous)
      (should (eq (lispm-terminal-agent) first))
      (should (eq (window-buffer (selected-window)) (lispm-agent-view first)))
      (should (buffer-local-value 'lispm-terminal-keys-mode (lispm-agent-view first))))))

(ert-deftest lispm-test-terminal-who-line ()
  "The who line says who talks to whom and what it does, and that an agent
elsewhere awaits an answer."
  (lispm-test-with-terminal
    (let ((agent (lispm-start nil project)))
      (should (string-match-p "\\` .* +[^ ]+ +.*/project/ +lispm +idle +test-model via test \n\\'"
                              (lispm-test--terminal-who-line)))
      (setq lispm-test--scripts
            `((,(lispm-agent-name agent)
               ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "run_shell"
                                                              '((command . "touch hi && echo hi") (why . "To greet."))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Said hi.")))))
      (let ((inhibit-message t))
        (lispm-tell agent "Greet")
        (should (lispm-test--wait (lambda () (lispm-waiting-calls agent)))))
      (should (string-match-p " 1 other awaits you " (lispm-test--terminal-who-line)))
      (should (string-match-p "▸ λ LispM *\n.*\n  Agents\n  Greet *!\n" (lispm-test--terminal-text)))
      (lispm-terminal-show agent)
      (should (string-match-p " assistant@project +awaiting approval " (lispm-test--terminal-who-line)))
      (lispm-abort agent))))

(ert-deftest lispm-test-terminal-agent-ends ()
  "When the agent the listener talks to ends, the listener talks to LispM."
  (lispm-test-with-terminal
    (let ((agent (lispm-start nil project)))
      (lispm-terminal-show agent)
      (with-current-buffer lispm-terminal--sessions-name
        (lispm-terminal-end (list :kind 'agent :agent agent)))
      (should-not (memq agent (lispm-agents)))
      (should (lispm-test--wait (lambda () (eq (lispm-terminal-agent) (lispm-system-agent)))))
      (should (eq (window-buffer (lispm-terminal--listener-window))
                  (lispm-agent-view (lispm-system-agent))))
      (let ((inhibit-message t))
        (lispm-terminal-end (list :kind 'system :agent (lispm-system-agent))))
      (should (memq (lispm-system-agent) (lispm-agents))))))

(ert-deftest lispm-test-terminal-scrolled ()
  "On a text terminal, the listener scrolling draws the sessions again
whole after that redisplay, which keeps the line between the panes."
  (lispm-test-with-terminal
    (let ((forced nil)
          (sessions (get-buffer-window lispm-terminal--sessions-name)))
      (cl-letf (((symbol-function 'force-window-update) (lambda (window) (push window forced))))
        ;; What laying the terminal out scrolled is done with first.
        (accept-process-output nil 0.05)
        (setq forced nil)
        (lispm-terminal--scrolled (selected-window) 1)
        (should (lispm-test--wait (lambda () forced)))
        (should (equal (delete-dups forced) (list sessions)))
        ;; Not for another window.
        (setq forced nil)
        (lispm-terminal--scrolled sessions 1)
        (accept-process-output nil 0.05)
        (should-not forced)))))

(ert-deftest lispm-test-terminal-skill ()
  "Asked for the terminal, or console or TUI mode, LispM finds the skill
terminal; its tools enter the terminal, the listener showing the agent
asked, and leave it, the frame as it was."
  (lispm-test-env
    (let* ((lispm-skill-directories (list lispm-skills-builtin))
           (lispm-system-agent-root project)
           (lispm-terminal--frame nil) (lispm-terminal--saved nil)
           (lispm-terminal--listener nil) (lispm-terminal--agent nil)
           (agent (lispm-start nil project))
           (lines (lambda (words)
                    (mapconcat (lambda (found) (plist-get found :line))
                               (cdr (lispm-tools-discover agent words 5)) "\n"))))
      (unwind-protect
          (progn
            (dolist (words '("console mode" "tui mode" "terminal" "keyboard mode" "desktop mode"))
              (should (string-match-p "^- skill terminal: .* Its tools: terminal_enter, terminal_leave\\."
                                      (funcall lines words))))
            (should (string-match-p "tools now available: terminal_enter, terminal_leave"
                                    (car (lispm-test--call agent "skill" '((name . "terminal"))))))
            (should (equal (lispm-test--call agent "terminal_leave" nil)
                           '("LispM's terminal is not open: there is nothing to leave." . nil)))
            (should (string-match-p "\\`LispM's terminal opens now"
                                    (car (lispm-test--call agent "terminal_enter" nil))))
            (should (lispm-test--wait #'lispm-terminal-p))
            (should (eq (lispm-terminal-agent) agent))
            (should (eq (window-buffer (selected-window)) (lispm-agent-view agent)))
            (should (string-match-p "\\`LispM's terminal closes now"
                                    (car (lispm-test--call agent "terminal_leave" nil))))
            (should (lispm-test--wait (lambda () (not lispm-terminal-mode))))
            (should-not (get-buffer lispm-terminal--sessions-name))
            ;; Another program enters and leaves it its own way, and says so.
            (let* ((asked nil)
                   (lispm-terminal-enter-function
                    (lambda (who) (push (cons 'enter who) asked) "In a frame of its own."))
                   (lispm-terminal-leave-function
                    (lambda (who) (push (cons 'leave who) asked) nil)))
              (should (equal (car (lispm-test--call agent "terminal_enter" nil)) "In a frame of its own."))
              (should (string-match-p "\\`LispM's terminal closes now"
                                      (car (lispm-test--call agent "terminal_leave" nil))))
              (should (equal asked `((leave . ,agent) (enter . ,agent))))))
        (when lispm-terminal-mode
          (lispm-terminal-quit))))))

(ert-deftest lispm-test-terminal-closes-bar ()
  "Asked from the LispM bar, the terminal waits for the bar to close: what
was asked takes its place."
  (let ((closed nil) (called nil))
    (cl-letf (((symbol-function 'lispm-bar-open-p) (lambda () t))
              ((symbol-function 'lispm-bar-close-then)
               (lambda (function) (setq closed t) (funcall function))))
      (lispm-terminal-soon (lambda () (setq called t)))
      (should (lispm-test--wait (lambda () called)))
      (should closed)))
  ;; With the bar closed, what follows it happens at once.
  (let ((lispm-bar-open nil) (called nil))
    (lispm-bar-close-then (lambda () (setq called t)))
    (should called)))

(ert-deftest lispm-test-agents-default-directory-infers-context-and-welcome ()
  "A new agent's default directory is inferred from the current project or
folder, while welcome, desktop and system-agent buffers resolve to `~/'."
  (let ((repo (make-temp-file "lispm-test-repo-" t))
        (sub nil)
        (plain (make-temp-file "lispm-test-plain-" t))
        (home (file-name-as-directory (expand-file-name "~"))))
    (unwind-protect
        (save-window-excursion
          (make-directory (expand-file-name ".git" repo))
          (setq sub (expand-file-name "src/nested" repo))
          (make-directory sub t)
          ;; Inside a git repository subdirectory, the project root is inferred.
          (with-temp-buffer
            (setq default-directory (file-name-as-directory sub))
            (set-window-buffer (selected-window) (current-buffer))
            (should (equal (file-name-as-directory (expand-file-name (lispm-agents-default-directory)))
                           (file-name-as-directory (expand-file-name repo)))))
          ;; Inside a non-project folder, that folder is inferred.
          (with-temp-buffer
            (setq default-directory (file-name-as-directory plain))
            (set-window-buffer (selected-window) (current-buffer))
            (should (equal (file-name-as-directory (expand-file-name (lispm-agents-default-directory)))
                           (file-name-as-directory (expand-file-name plain)))))
          ;; Welcome and desktop buffers resolve to `~/' even if default-directory was a repo.
          (dolist (name '("*GNU Emacs*" "*Desktop*" " *Desktop Background*" "*Setup Assistant*"))
            (let* ((existed (get-buffer name))
                   (buf (or existed (get-buffer-create name)))
                   (old-dir (buffer-local-value 'default-directory buf)))
              (unwind-protect
                  (with-current-buffer buf
                    (setq default-directory (file-name-as-directory sub))
                    (set-window-buffer (selected-window) buf)
                    (should (equal (lispm-agents-default-directory) home)))
                (if existed
                    (with-current-buffer buf
                      (setq default-directory old-dir))
                  (kill-buffer buf))))))
      (delete-directory repo t)
      (delete-directory plain t))))

(ert-deftest lispm-test-agents-read-directory-minibuffer-and-form ()
  "Starting a new agent interactively prompts for the folder, pre-filling the
inferred directory in both `M-x' (`read-directory-name') and the GUI modal form."
  (let ((repo (make-temp-file "lispm-test-read-dir-" t))
        (other (make-temp-file "lispm-test-other-dir-" t)))
    (unwind-protect
        (lispm-test--with-agents
            `((codex :name "Codex" :program "sh" :key "x" :command lispm-agents-codex-new)
              (claude :name "Claude Code" :program "sh" :key "c" :command lispm-agents-claude-new))
          ;; 1. M-x / keyboard path calls `read-directory-name' pre-filled with the inferred folder.
          (let ((prompted-init nil)
                (launched-dir nil)
                (lispm-ui-in-gui-action nil)
                (lispm-ui--command-from-mouse nil))
            (cl-letf (((symbol-function 'lispm-agents-default-directory) (lambda () repo))
                      ((symbol-function 'read-directory-name)
                       (lambda (_prompt &optional dir _default _mustmatch _initial)
                         (setq prompted-init dir)
                         other))
                      ((symbol-function 'lispm-agents-launch)
                       (lambda (_agent dir &rest _)
                         (setq launched-dir dir)
                         (current-buffer)))
                      ((symbol-function 'lispm-agents-show) #'identity))
              (call-interactively #'lispm-agents-codex-new)
              (should (equal prompted-init
                             (abbreviate-file-name (file-name-as-directory (expand-file-name repo)))))
              (should (equal launched-dir (file-name-as-directory (expand-file-name other))))))
          ;; 2. GUI modal form path shows a single `:project' selector + `Choose…'
          ;; button (no redundant `:directory' text input), dynamically injects
          ;; unlisted folders chosen via `Choose…', validates existence, and
          ;; places initial focus on the default submit button.
          (let ((lispm-ui-intercept-in-tests t)
                (lispm-ui-in-gui-action t)
                (form-title nil))
            (cl-letf (((symbol-function 'lispm-agents-default-directory) (lambda () repo))
                      ((symbol-function 'lispm-ui-choose-file)
                       (lambda (&rest args)
                         (should (plist-get args :directory))
                         (should (eq (plist-get args :predicate) #'file-directory-p))
                         other))
                      ((symbol-function 'recursive-edit)
                       (lambda ()
                         (setq form-title (lispm-ui-form-title))
                         (let ((repo-abbr (abbreviate-file-name (file-name-as-directory repo)))
                               (other-abbr (abbreviate-file-name (file-name-as-directory other))))
                           ;; Single source of truth: `:project' + `:browse', no `:directory' text box.
                           (should-not (assq :directory (lispm-ui-form-widgets)))
                           (should (assq :project (lispm-ui-form-widgets)))
                           (should (equal (lispm-ui-form-value :project) repo-abbr))
                           ;; Submitting a nonexistent directory signals a validation user-error.
                           (lispm-ui-form-set :project "/nonexistent-lispm-dir-xyz")
                           (should-error (lispm-ui-form-submit) :type 'user-error)
                           ;; Pressing `Choose…' injects the unlisted folder into `:project' choices
                           ;; with its formatted label, selects it, and focuses the default submit button.
                           (let ((browse (alist-get :browse (lispm-ui-form-widgets))))
                             (should browse)
                             (widget-apply browse :action))
                           (should (equal (lispm-ui-form-value :project) other-abbr))
                           (should (string-search (file-name-nondirectory (directory-file-name other))
                                                  (buffer-string)))
                           (widget-button-press (point))))))
              (let ((chosen (lispm-agents-read-directory 'codex)))
                (should (equal form-title (lispm-tr "New %s session" "Codex")))
                (should (equal chosen (file-name-as-directory (expand-file-name other))))))))
      (delete-directory repo t)
      (delete-directory other t))))

(ert-deftest lispm-test-genera-accept-protocol ()
  "Presentation `accept' highlights matching objects, enforces completion
constraints, and accepts valid objects on act."
  (with-temp-buffer
    (set-window-buffer (selected-window) (current-buffer))
    (insert (lispm-present "coder@lispm" '(agent "coder@lispm"))
            " "
            (lispm-present "stale@lispm" '(agent "stale@lispm"))
            " "
            (lispm-present "lisp/a.el" '(file "/tmp/a.el" 10)))
    (should (equal (lispm-object-value '(agent "coder@lispm")) "coder@lispm"))
    (should (equal (lispm-object-value '(file "/tmp/a.el" 10)) "/tmp/a.el"))
    (should (equal (lispm-object-value '(symbol car)) "car"))
    (let ((lispm-accept-types 'agent)
          (lispm-accept--constraints (list :collection '("coder@lispm")
                                           :predicate nil
                                           :require-match t)))
      (should (lispm-object-acceptable-p '(agent "coder@lispm")))
      ;; Filtered out by completion collection when `require-match' is t.
      (should-not (lispm-object-acceptable-p '(agent "stale@lispm")))
      (should-not (lispm-object-acceptable-p '(file "/tmp/a.el" 10)))
      (unwind-protect
          (progn
            (lispm-accept--highlight 'agent)
            (should (= (length lispm-accept--overlays) 1))
            (goto-char (point-min))
            (should (equal (lispm-act (lispm-object-at)) "coder@lispm"))
            ;; Clicking the excluded agent presentation signals user-error.
            (goto-char 15)
            (should-error (lispm-act (lispm-object-at)) :type 'user-error)
            (goto-char (1- (point-max)))
            (should-error (lispm-act (lispm-object-at)) :type 'user-error))
        (lispm-accept--unhighlight))
      (should-not lispm-accept--overlays))))

(ert-deftest lispm-test-genera-viewspecs ()
  "Inspector viewspecs control detail level; cleared results keep an outline viewspec
and invalidate the transcript parse cache when toggled."
  (lispm-test-env
    (let ((agent (lispm-defagent tester "A test agent." :root project)))
      ;; Inspector viewspecs: full, compact, summary.
      (let ((full (mapcar #'car (lispm-inspect-sections agent 'full)))
            (compact (mapcar #'car (lispm-inspect-sections agent 'compact)))
            (summary (mapcar #'car (lispm-inspect-sections agent 'summary))))
        (should (member "Policy" full))
        (should-not (member "Policy" compact))
        (should-not (member "Policy" summary))
        (should (string-search "session" (lispm-inspect-text agent 'compact)))
        (should-not (string-search "session" (lispm-inspect-text agent 'summary))))
      (let ((res (lispm-test--call agent "inspect_agent" '((viewspec . "summary")))))
        (should-not (cdr res))
        (should (string-prefix-p "# Agent\n" (car res)))
        (should-not (string-search "# Policy" (car res))))
      (with-current-buffer (lispm-inspect agent)
        (should (eq lispm-inspect-viewspec 'full))
        (lispm-inspect-cycle-viewspec)
        (should (eq lispm-inspect-viewspec 'compact))
        (lispm-inspect-cycle-viewspec)
        (should (eq lispm-inspect-viewspec 'summary))
        (lispm-inspect-cycle-viewspec)
        (should (eq lispm-inspect-viewspec 'full)))
      ;; Context viewspec for cleared tool results with Lisp definitions,
      ;; plus cache invalidation when `lispm-transcript-cleared-viewspec' changes.
      (let* ((lispm-transcript-cleared-viewspec 'outline)
             (el-text (concat (format "     1\t(defun alpha (x)\n     2\t  %s)\n"
                                      (make-string 180 ?a))
                              (format "     3\t(defvar beta 42\n     4\t  \"%s\")\n"
                                      (make-string 180 ?b))))
             (outline (lispm-transcript-outline-view el-text)))
        (should (string-search "Outline viewspec:" outline))
        (should (string-search "(defun alpha (x)" outline))
        (should (string-search "(defvar beta 42" outline))
        (should (< (length outline) (length el-text)))
        (with-temp-buffer
          (insert "* User\nHi\n* Assistant\n"
                  "** DONE read_file\n:PROPERTIES:\n:TOOL_ID:  t1\n:TOOL:     read_file\n:END:\n"
                  "*** Result :cleared:\n#+begin_example\n"
                  el-text
                  "#+end_example\n"
                  "* User\nNext\n")
          (let* ((lispm-transcript-cleared-viewspec 'outline)
                 (p1 (lispm-transcript-parse))
                 (lispm-transcript-cleared-viewspec nil)
                 (p2 (lispm-transcript-parse)))
            (should (string-search "Outline viewspec:"
                                   (format "%S" (plist-get p1 :messages))))
            (should-not (string-search "Outline viewspec:"
                                       (format "%S" (plist-get p2 :messages))))))))))

(ert-deftest lispm-test-genera-who-calls-and-caller-notice ()
  "eval_definition indexes callees (ignoring arglists/let-vars, walking lambdas,
surviving circular structures, and pruning removed functions on reindex)
and warns when arity changes."
  (lispm-test-with-dev
    (let ((agent (lispm-defagent tester :root project :policy '((write . auto) (exec . auto)))))
      (clrhash lispm-develop--callers)
      (clrhash lispm-develop--callees)
      (clrhash lispm-develop--file-callers)
      ;; Circular structure does not hang `lispm-develop--extract-callees'.
      (let ((circular (car (read-from-string "(defun circ (arg) #1=(lispm-test-dev-callee . #1#))"))))
        (should (equal (lispm-develop--extract-callees circular) '(lispm-test-dev-callee))))
      (lispm-test--write
       file
       (concat ";;; dev.el --- A fixture  -*- lexical-binding: t; -*-\n"
               "(defun lispm-test-dev-callee (x)\n  (1+ x))\n"
               "(defun lispm-test-dev-caller (param)\n"
               "  (let ((local 1))\n"
               "    (mapcar #'(lambda (item) (lispm-test-dev-callee (+ item local param))) '(1 2))))\n"))
      (load file nil t t)
      (lispm-test--call agent "eval_definition" '((name . "lispm-test-dev-callee")))
      (lispm-test--call agent "eval_definition" '((name . "lispm-test-dev-caller")))
      ;; Neither `param` nor `local` is mistaken for a callee; `lispm-test-dev-callee` inside lambda is found.
      (let ((callees (lispm-develop-callees 'lispm-test-dev-caller)))
        (should callees)
        (should (memq 'lispm-test-dev-callee callees))
        (should-not (memq 'param callees))
        (should-not (memq 'local callees)))
      (should (equal (lispm-develop-who-calls 'lispm-test-dev-callee)
                     '(lispm-test-dev-caller)))
      ;; Single-binding `when-let` is walked properly; ordinary `let` and `when-let*` with bare symbol do not treat next binding var as call; `dolist` skips loop variable.
      (let ((single-let (car (read-from-string "(defun sl (xs) (when-let (x (car xs)) (message \"%s\" x)))")))
            (bare-let (car (read-from-string "(defun bl (xs) (let (x (y (car xs))) y))")))
            (star-let (car (read-from-string "(defun wl (xs) (when-let* (x (y (car xs))) y))")))
            (loop-form (car (read-from-string "(defun dl (xs) (dolist (item (cdr xs)) (message \"%s\" item)))"))))
        (should (equal (lispm-develop--extract-callees single-let) '(car message)))
        (should (equal (lispm-develop--extract-callees bare-let) '(car)))
        (should (equal (lispm-develop--extract-callees star-let) '(car)))
        (should (equal (lispm-develop--extract-callees loop-form) '(cdr message))))
      ;; Incomplete source signals an error without wiping existing file index.
      (let ((other-el (expand-file-name "other-idx.el" project)))
        (lispm-test--write other-el "(defun idx-caller () (idx-callee))\n")
        (lispm-develop--index-path other-el)
        (should (equal (lispm-develop-who-calls 'idx-callee) '(idx-caller)))
        (lispm-test--write other-el "(defun idx-caller () (idx-callee)\n")
        (should-error (lispm-develop--index-path other-el))
        (should (equal (lispm-develop-who-calls 'idx-callee) '(idx-caller))))
      ;; Reindexing one file does not delete another file's caller edges for a same-named function,
      ;; a same-named `defvar'/`defvar-local'/`defcustom' does not overwrite a `defun' caller,
      ;; `cl-defsubst' skips its arglist, and `defalias' indexes quoted/sharp-quoted targets.
      (let ((f1 (expand-file-name "f1.el" project))
            (f2 (expand-file-name "f2.el" project)))
        (lispm-test--write f1 "(defun shared-fn () (callee-a))\n")
        (lispm-test--write f2 (concat "(cl-defsubst shared-fn (subst-arg) (callee-b subst-arg))\n"
                                      "(defvar shared-fn nil)\n"
                                      "(defvar-local shared-fn nil)\n"
                                      "(defalias 'alias-fn #'callee-b)\n"
                                      "(defalias 'qlambda-fn '(lambda (x) (callee-b x)))\n"
                                      "(defalias 'var-target-fn some-var)\n"))
        (lispm-develop--index-path f1)
        (lispm-develop--index-path f2)
        (should (equal (lispm-develop-who-calls 'callee-b) '(alias-fn qlambda-fn shared-fn)))
        (should-not (lispm-develop-who-calls 'some-var))
        (should-not (memq 'subst-arg (lispm-develop-callees 'shared-fn)))
        (lispm-test--write f1 ";; empty\n")
        (lispm-develop--index-path f1)
        (should (equal (lispm-develop-who-calls 'callee-b) '(alias-fn qlambda-fn shared-fn))))
      ;; Changing the arity of `lispm-test-dev-callee' triggers a Caller notice.
      (lispm-test--call agent "edit_definition"
                        '((name . "lispm-test-dev-callee")
                          (new_text . "(defun lispm-test-dev-callee (x z)\n  (+ x z))")))
      (let ((eval-res (lispm-test--call agent "eval_definition"
                                        '((name . "lispm-test-dev-callee")))))
        (should-not (cdr eval-res))
        (should (string-search "Caller notice: arity changed from (1 . 1) to (2 . 2); called by: lispm-test-dev-caller"
                               (car eval-res)))))))

(ert-deftest lispm-test-genera-revert-definition-and-sct ()
  "lispm-revert-definition restores a single definition without clobbering
sibling edits or requiring eval; lispm-system-definition ignores strings and
preserves dynamic binding in patches."
  (lispm-test-with-dev
    (let ((agent (lispm-defagent tester :root project :policy '((write . auto) (exec . deny))))
          (lispm-develop-history nil))
      (lispm-test--write
       file
       (concat ";;; dev.el --- A fixture  -*- lexical-binding: t; -*-\n"
               "(require 'cl-lib)\n"
               "(defun lispm-test-dev-f (x)\n  \"Doc mentioning\n(require 'fake-dep).\"\n  (1+ x))\n"
               "(defun lispm-test-dev-g (x)\n  (* x 2))\n"
               "(provide 'lispm-test-dev)\n"))
      (load file nil t t)
      (lispm-test--call agent "edit_definition"
                        '((name . "lispm-test-dev-f")
                          (new_text . "(defun lispm-test-dev-f (x)\n  (+ x 100))")))
      ;; Another edit happens to `lispm-test-dev-g` in the same file.
      (lispm-test--call agent "edit_definition"
                        '((name . "lispm-test-dev-g")
                          (new_text . "(defun lispm-test-dev-g (x)\n  (* x 10))")))
      ;; SCT `lispm-system-definition` and incremental patch (ignores fake-dep in docstring).
      (let* ((lispm-current-agent agent)
             (sys (lispm-system-definition project))
             (mod-entry (seq-find (lambda (m) (equal (plist-get m :file) "dev.el"))
                                  (plist-get sys :modules)))
             (patch (lispm-develop-patch project agent)))
        (should (equal (plist-get sys :modified) '(lispm-test-dev-g lispm-test-dev-f)))
        (should (equal (plist-get mod-entry :provides) '(lispm-test-dev)))
        (should (equal (plist-get mod-entry :requires) '(cl-lib)))
        (should-not (memq 'fake-dep (plist-get mod-entry :requires)))
        (should (string-search ";;; Incremental Patch" patch)))
      ;; Revert only `lispm-test-dev-f`; `lispm-test-dev-g` stays modified!
      (let* ((lispm-current-agent agent)
             (rev (lispm-revert-definition "lispm-test-dev-f" nil nil agent)))
        (should (string-search "Restored the definition of lispm-test-dev-f in dev.el" rev))
        (should (string-search "(1+ x)" (lispm-test--disk file)))
        (should (string-search "(* x 10)" (lispm-test--disk file))))
      ;; Dynamic-binding patch quotes the form for `eval' and loads cleanly,
      ;; and `defvar' edits reset already-bound variables.
      (let ((dyn-file (expand-file-name "dyn.el" project)))
        (lispm-test--write dyn-file
                           (concat ";;; dyn.el --- Dynamic fixture  -*- lexical-binding: nil; -*-\n"
                                   "(defvar lispm-test-dev-var 1)\n"
                                   "(defun lispm-test-dyn-fn (x)\n  x)\n"))
        (setq lispm-test-dev-var 1)
        (lispm-test--call agent "edit_definition"
                          '((name . "lispm-test-dev-var")
                            (kind . "variable")
                            (path . "dyn.el")
                            (new_text . "(defvar lispm-test-dev-var 99)")))
        (lispm-test--call agent "edit_definition"
                          '((name . "lispm-test-dyn-fn")
                            (path . "dyn.el")
                            (new_text . "(defun lispm-test-dyn-fn (x)\n  (+ x 7))")))
        (let ((patch (lispm-develop-patch project agent)))
          (should (string-search "(eval '(defun lispm-test-dyn-fn" patch))
          (with-temp-buffer
            (insert patch)
            (eval-buffer))
          (should (= (lispm-test-dyn-fn 3) 10))
          (should (= lispm-test-dev-var 99)))))))

(ert-deftest lispm-test-genera-run-lisp-reinvoke ()
  "When run_lisp fails mid-script (even after a caught failure and a subsequent
side-effecting call), retrying replays all completed/handled steps from
`:lisp-log' without running them twice."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project))
          (step1-runs 0)
          (step2-runs 0)
          (step3-ok nil))
      (lispm-deftool lispm_test_caught () "Caught failing step."
        (cl-incf step1-runs)
        (error "caught-error"))
      (lispm-deftool lispm_test_side_effect () "Side-effecting step after caught error."
        (cl-incf step2-runs)
        "step2-done")
      (lispm-deftool lispm_test_final () "Final step."
        (if step3-ok "step3-done" (error "step3-boom")))
      (unwind-protect
          (let* ((call (list :id "c1" :name "run_lisp"))
                 (code (concat "(list (condition-case nil (lispm_test_caught) (lispm-call-failed 'recovered)) "
                               "(lispm_test_side_effect) "
                               "(lispm_test_final))"))
                 (lispm-current-agent agent)
                 (lispm-current-call "c1")
                 result1 result2)
            (puthash "c1" call (lispm-agent-pending agent))
            (lispm-tool-invoke (lispm-get-tool "run_lisp") `((code . ,code))
                               (lambda (text errorp &rest _)
                                 (setq result1 (cons text errorp))))
            (should (lispm-test--wait (lambda () result1)))
            (should (cdr result1))
            (should (= step1-runs 1))
            (should (= step2-runs 1))
            (should (= (length (plist-get call :lisp-log)) 2))
            ;; Fix step3 and reinvoke: neither step1 nor step2 runs again!
            (setq step3-ok t)
            (lispm-tool-invoke (lispm-get-tool "run_lisp") `((code . ,code))
                               (lambda (text errorp &rest _)
                                 (setq result2 (cons text errorp))))
            (should (lispm-test--wait (lambda () result2)))
            (should-not (cdr result2))
            (should (= step1-runs 1))
            (should (= step2-runs 1))
            (should (string-search "(recovered \"step2-done\" \"step3-done\")" (car result2)))
            (should-not (plist-get call :lisp-log)))
        (remhash "lispm_test_caught" lispm-tools--registry)
        (remhash "lispm_test_side_effect" lispm-tools--registry)
        (remhash "lispm_test_final" lispm-tools--registry)))))

(ert-deftest lispm-test-genera-layer-boundary-check ()
  "With `lispm-ground-layer-check' enabled, internal `PKG--NAME' symbols
are flagged with public interface suggestions and translated via `lispm-tr'."
  (let ((lispm-ground-layer-check '("lispm")))
    (let ((finding (lispm-ground-check "lispm-ground--read")))
      (should (eq (car finding) 'internal))
      (should (eq (cadr finding) 'lispm-ground--read))
      (should (string-search "internal" (lispm-ground-describe finding)))
      (let ((lispm-language 'zh-Hans))
        (should (string-search "内部符号" (lispm-ground-describe finding)))))
    ;; Defined in the reply itself, it passes.
    (should-not (lispm-ground-check "lispm-ground--read" nil '("lispm-ground--read")))))

(ert-deftest lispm-test-unsaved-restores-modified-on-nonlocal-exit ()
  "Non-local exits inside `lispm--unsaved' still restore `buffer-modified-p'."
  (with-temp-buffer
    (set-buffer-modified-p nil)
    (catch 'abort
      (lispm--unsaved
        (insert "streaming chunk")
        (should (buffer-modified-p))
        (throw 'abort nil)))
    (should-not (buffer-modified-p))))

(ert-deftest lispm-test-local-http-headers-preserves-match-data ()
  "`lispm-local-http-headers' preserves caller `match-data' across regex parsing."
  (let ((sample "alpha:42"))
    (should (string-match "\\([a-z]+\\):\\([0-9]+\\)" sample))
    (let ((headers (lispm-local-http-headers "GET / HTTP/1.1\r\nHost: 127.0.0.1\r\nX-Token: secret")))
      (should (equal (cdr (assoc "host" headers)) "127.0.0.1"))
      (should (equal (cdr (assoc "x-token" headers)) "secret")))
    (should (equal (match-string 1 sample) "alpha"))
    (should (equal (match-string 2 sample) "42"))))

(ert-deftest lispm-test-tool-argument-error-condition ()
  "`lispm-tools-arguments' signals structured `lispm-tool-argument-error' on invalid input."
  (let ((tool (lispm-get-tool "read_file")))
    (should-error (lispm-tools-arguments tool "not-an-alist")
                  :type 'lispm-tool-argument-error)
    (should-error (lispm-tools-arguments tool nil)
                  :type 'lispm-tool-argument-error)
    (should-error (lispm-tools-arguments tool '((path . 123)))
                  :type 'lispm-tool-argument-error)))

(ert-deftest lispm-test-dispatching-macro-hygiene-and-unwind ()
  "`lispm-turns-dispatching' evaluates its agent form once and clears `dispatching' on non-local exit."
  (lispm-test-env
    (let ((agent (lispm-defagent tester "Test agent." :root project))
          (eval-count 0))
      (catch 'abort
        (lispm-turns-dispatching (progn (cl-incf eval-count) agent)
          (should (lispm-agent-dispatching agent))
          (throw 'abort nil)))
      (should (= eval-count 1))
      (should-not (lispm-agent-dispatching agent)))))

(ert-deftest lispm-test-character-endpoint-backend-resolution ()
  "`lispm-bar-model-ready-p' and `lispm-inspect--model-summary' resolve `@character' endpoints."
  (lispm-test-env
    (let* ((lispm-backends nil)
           (lispm-backend nil)
           (lispm--characters
            (list (cons 'ada (lispm-character--create
                              :name 'ada
                              :endpoint '(:api openai :model "gpt-4o" :key "sk-test")))))
           (agent (lispm-defagent ada "Ada agent." :root project :backend '@ada)))
      (should (lispm-bar-model-ready-p agent))
      (should (string-match-p "gpt-4o via @ada" (lispm-inspect--model-summary agent))))))

(ert-deftest lispm-test-batch-timeout-preserves-abort-callback-reply ()
  "`lispm-batch--run-turns' preserves the callback reply invoked during `lispm-abort' on timeout."
  (lispm-test-env
    (let* ((agent (lispm-defagent batch "Batch agent." :root project))
           (active-cb nil))
      (cl-letf (((symbol-function 'lispm-tell)
                 (lambda (_ag _prompt &rest plist)
                   (setq active-cb (plist-get plist :callback))))
                ((symbol-function 'lispm-abort)
                 (lambda (_ag)
                   (when active-cb
                     (funcall active-cb "Wrap-up latest reply")))))
        (let ((outcome (lispm-batch--run-turns
                        agent "go" project 0.01 (float-time) nil (lambda () 1))))
          (should (plist-get outcome :timed-out))
          (should (equal (plist-get outcome :reply) "Wrap-up latest reply")))))))

(provide 'lispm-terminal-test)
;;; lispm-terminal-test.el ends here
