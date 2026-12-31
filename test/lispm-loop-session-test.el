;;; lispm-loop-session-test.el --- Tests for turn loop, sessions, and restart persistence  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for turn loop, sessions, and restart persistence.

;;; Code:

(require 'lispm-test-helpers)

;;;; The loop

(defun lispm-test--approval-events (agent)
  "Approval event alists in AGENT's transcript, in transcript order."
  (with-current-buffer (lispm-agent-buffer agent)
    (save-excursion
      (goto-char (point-min))
      (let (events)
        (while (re-search-forward "^\\*\\*\\* Approval$" nil t)
          (push (lispm-json-decode
                 (lispm-transcript--block
                  (point) (lispm-transcript-subtree-end (line-beginning-position) 3)))
                events))
        (nreverse events)))))

(ert-deftest lispm-test-approval-events ()
  "Calls without previews keep requests and decisions, outside model context."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project)))
      (setq lispm-test--scripts
            `((tester
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "a1" "eval_elisp" '((code . "(+ 1 2)")))
                                 (lispm-test--tool "a2" "eval_elisp" '((code . "(+ 1 2)")))
                                 (lispm-test--tool "a3" "eval_elisp" '((code . "(+ 2 3)"))))
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "a4" "eval_elisp" '((code . "(+ 1 2)"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell agent "Compute")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting))))
      (let ((events (lispm-test--approval-events agent)))
        (should (equal (mapcar (lambda (e) (alist-get 'event e)) events)
                       '("requested" "requested" "requested")))
        (dolist (event events)
          (should (equal (alist-get 'tool event) "eval_elisp"))
          (should (string-match-p "\\`[0-9-]+T[0-9:]+Z\\'" (alist-get 'time event))))
        (should-not (string-match-p "^\\*\\*\\* Preview" (lispm-test--transcript agent)))
        (should (equal (lispm-test--transcript agent)
                       (lispm-file-text (buffer-file-name (lispm-agent-buffer agent))))))
      (lispm-allow agent "a1")
      (lispm-resolve agent "a3" 'deny "Use the earlier answer.")
      ;; A repeated answer has no effect and must not fabricate an event.
      (lispm-resolve agent "a3" 'deny "Again")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (let* ((events (lispm-test--approval-events agent))
             (decisions (seq-remove (lambda (e) (equal (alist-get 'event e) "requested")) events)))
        (should (= (length events) 6))
        (should (equal (mapcar (lambda (e) (alist-get 'event e)) decisions)
                       '("allow" "approve" "deny")))
        (should (equal (alist-get 'scope (nth 0 decisions)) "exact"))
        (should (equal (alist-get 'source (nth 0 decisions)) "user"))
        (should (equal (alist-get 'source (nth 1 decisions)) "allowance"))
        (should (equal (alist-get 'reason (nth 2 decisions)) "Use the earlier answer."))
        (should-not (seq-find (lambda (e) (equal (alist-get 'call_id e) "a4")) events)))
      (should (equal (lispm-test--transcript agent)
                     (lispm-file-text (buffer-file-name (lispm-agent-buffer agent)))))
      ;; The model sees exactly the same messages with the audit removed.
      (let ((text (lispm-test--transcript agent))
            (messages (with-current-buffer (lispm-agent-buffer agent)
                        (plist-get (lispm-transcript-parse) :messages))))
        (with-temp-buffer
          (insert text)
          (goto-char (point-min))
          (while (re-search-forward "^\\*\\*\\* Approval$" nil t)
            (let ((start (line-beginning-position)))
              (delete-region start (lispm-transcript-subtree-end start 3))
              (goto-char start)))
          (should (equal messages (plist-get (lispm-transcript-parse) :messages))))))))

(ert-deftest lispm-test-approval-events-nested ()
  "Successive nested calls retain their requests and separate decisions."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project))
          (lispm-tool-action-functions
           (list (lambda (_agent tool _input)
                   (when (equal (lispm-tool-name tool) "write_file")
                     '(ask . "This file needs review."))))))
      (setq lispm-test--scripts
            `((tester
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "p1" "run_lisp"
                                                   '((code . "(progn (write_file :path \"a.txt\" :content \"a\" :why \"test\") (write_file :path \"b.txt\" :content \"b\" :why \"test\"))"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell agent "Write a file")
      (should (lispm-test--wait (lispm-test--previewed agent)))
      (let ((request (car (lispm-test--approval-events agent))))
        (should (equal (alist-get 'tool request) "write_file"))
        (should (equal (alist-get 'call_id request) "p1"))
        (should (equal (append (alist-get 'reasons request) nil) '("This file needs review."))))
      (lispm-resolve agent "p1" 'approve)
      (should (lispm-test--wait (lispm-test--previewed agent 2)))
      (lispm-resolve agent "p1" 'deny "Keep only a.txt.")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (let ((events (lispm-test--approval-events agent)))
        (should (equal (mapcar (lambda (e) (alist-get 'event e)) events)
                       '("requested" "approve" "requested" "deny")))
        (dolist (event events)
          (should (equal (alist-get 'call_id event) "p1"))
          (should (equal (alist-get 'tool event) "write_file"))))
      (let ((decision (cadr (lispm-test--approval-events agent))))
        (should (equal (alist-get 'tool decision) "write_file"))
        (should (equal (alist-get 'scope decision) "once")))
      (should (equal (lispm-test--file project "a.txt") "a\n"))
      (should-not (file-exists-p (expand-file-name "b.txt" project))))))

(ert-deftest lispm-test-turn-with-approval ()
  "A turn: an automatic read, an edit approved through org, a reply, a revert."
  (lispm-test-env
    (with-temp-file (expand-file-name "a.txt" project) (insert "hello world\n"))
    (let ((agent (lispm-defagent tester "Test agent." :root project))
          reply)
      (setq lispm-test--scripts
            `((tester
               ,(lispm-test--msg "tool_use" (lispm-test--thinking "" "sig")
                                 (lispm-test--text "Reading.")
                                 (lispm-test--tool "t1" "read_file" '((path . "a.txt"))))
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "t2" "edit_file"
                                                   '((why . "Greet Lisp") (path . "a.txt")
                                                     (old_text . "world") (new_text . "lisp"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell agent "Greet lisp" :callback (lambda (r) (setq reply r)))
      (should (lispm-test--wait (lispm-test--previewed agent)))
      (should (equal (lispm-test--file project "a.txt") "hello world\n"))
      (with-current-buffer (lispm-agent-buffer agent)
        (goto-char (point-min))
        (should (re-search-forward "^\\*\\* DONE read_file  a.txt$" nil t))
        (should (re-search-forward "^\\*\\* WAITING edit_file  a.txt$" nil t))
        (should (search-forward "- why :: Greet Lisp" nil t))
        (should (search-forward "+hello lisp" nil t))
        ;; Approve the org way.
        (re-search-backward "^\\*\\* WAITING")
        (org-todo "APPROVED"))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal reply "Done."))
      (should (equal (lispm-test--file project "a.txt") "hello lisp\n"))
      (let ((requests (reverse lispm-test--requests)))
        (should (= (length requests) 3))
        (let ((messages (alist-get 'messages (nth 1 requests))))
          ;; The thinking block goes back verbatim, in order.
          (should (equal (alist-get 'content (aref messages 1))
                         (vector (lispm-test--thinking "" "sig") (lispm-test--text "Reading.")
                                 (lispm-test--tool "t1" "read_file" '((path . "a.txt"))))))
          (should (string-match-p "hello world" (alist-get 'content (aref (alist-get 'content (aref messages 2)) 0)))))
        (let ((messages (alist-get 'messages (nth 2 requests))))
          (should (equal (aref (alist-get 'content (aref messages 4)) 0)
                         '((type . "tool_result") (tool_use_id . "t2")
                           (content . "Replaced 1 occurrence in a.txt."))))))
      (with-current-buffer (lispm-agent-buffer agent)
        (goto-char (point-min))
        (should (re-search-forward "^\\*\\* DONE edit_file" nil t))
        (should (re-search-forward "^\\*\\* Reply\nDone.\n\\* User\n\\'" nil t)))
      ;; Audit and roll back.
      (lispm-revert-turn agent)
      (should (equal (lispm-test--file project "a.txt") "hello world\n"))
      (should (string-match-p "\\* Event: revert\nThe user reverted the changes you made in turn 1"
                              (lispm-test--transcript agent)))
      (should (lispm-test--input-heading-p agent)))))

(ert-deftest lispm-test-org-approval-keeps-transcript ()
  "Approving with `org-todo' changes the call's keyword and nothing else.
The response's earlier blocks keep their case: ids, signatures and
text go back to the model byte for byte."
  (lispm-test-env
    (with-temp-file (expand-file-name "a.txt" project) (insert "hello world\n"))
    (let ((agent (lispm-defagent tester :root project)))
      (setq lispm-test--scripts
            `((tester
               ,(lispm-test--msg "tool_use" (lispm-test--thinking "Plan it" "sig-a")
                                 (lispm-test--text "Editing a.txt.")
                                 (lispm-test--tool "t1" "edit_file"
                                                   '((why . "w") (path . "a.txt")
                                                     (old_text . "world") (new_text . "lisp"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell agent "Greet lisp")
      (should (lispm-test--wait (lispm-test--previewed agent)))
      (let ((before (lispm-test--transcript agent)))
        (with-current-buffer (lispm-agent-buffer agent)
          (goto-char (point-min))
          (re-search-forward "^\\*\\* WAITING edit_file")
          (org-todo "APPROVED"))
        (let ((after (lispm-test--transcript agent))
              (case-fold-search nil))
          (should (equal (replace-regexp-in-string "^\\*\\* APPROVED " "** WAITING " after)
                         before))))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal (alist-get 'content (aref (alist-get 'messages (car lispm-test--requests)) 1))
                     (vector (lispm-test--thinking "Plan it" "sig-a")
                             (lispm-test--text "Editing a.txt.")
                             (lispm-test--tool "t1" "edit_file"
                                               '((why . "w") (path . "a.txt")
                                                 (old_text . "world") (new_text . "lisp")))))))))

(ert-deftest lispm-test-approval-awaits-its-diff ()
  "A call previewed as a diff is announced once a program has made the diff.
Emacs does not wait for diff meanwhile, and the call awaits approval
all the same; a diff that comes once its call was decided announces
nothing."
  (lispm-test-env
    (with-temp-file (expand-file-name "a.txt" project) (insert "hello world\n"))
    (let* ((held nil)
           (made 0)
           (announced nil)
           (lispm-exec-function (lambda (program &rest rest)
                                  (if (equal program "diff")
                                      (push (cons program rest) held)
                                    (apply #'lispm-exec-locally program rest))))
           (lispm-approval-functions (list (lambda (_agent name _input) (push name announced))))
           (agent (lispm-defagent tester :root project)))
      (setq lispm-test--scripts
            `((tester
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "t1" "edit_file"
                                                   '((why . "w") (path . "a.txt")
                                                     (old_text . "world") (new_text . "lisp")))
                                 (lispm-test--tool "t2" "write_file"
                                                   '((why . "w") (path . "b.txt") (content . "b\n"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell agent "Greet lisp")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting))))
      (should (equal (lispm-waiting-calls agent) '("t1" "t2")))
      (should (= (length held) 2))
      (should-not announced)
      (should (equal (mapcar (lambda (e) (alist-get 'event e))
                            (lispm-test--approval-events agent))
                     '("requested" "requested")))
      (should-not (string-match-p "^\\*\\*\\* Preview" (lispm-test--transcript agent)))
      ;; t2 is denied before its diff is made.
      (lispm-resolve agent "t2" 'deny)
      (pcase-dolist (`(,program ,args ,callback . ,keys) (reverse held))
        (apply #'lispm-exec-locally program args
               (lambda (&rest how) (apply callback how) (cl-incf made))
               keys))
      (should (lispm-test--wait (lambda () (= made 2))))
      (should (equal announced '("edit_file")))
      (let ((transcript (lispm-test--transcript agent)))
        (should (= (lispm-test--count "^\\*\\*\\* Preview$" transcript) 1))
        (should (string-match-p "^\\*\\* WAITING edit_file  a\\.txt\n\\(?:.*\n\\)*?\\*\\*\\* Preview\n#\\+begin_src diff\n\\(?:.*\n\\)*?-hello world\n\\+hello lisp\n"
                                transcript)))
      (lispm-resolve agent "t1" 'approve)
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal (lispm-test--file project "a.txt") "hello lisp\n"))
      (should (= (length (lispm-test--approval-events agent)) 4))
      (should-not (file-exists-p (expand-file-name "b.txt" project))))))

(defun lispm-test--input-heading-p (agent)
  "Whether AGENT's session ends with an empty input heading."
  (with-current-buffer (lispm-agent-buffer agent) (lispm-session-input-heading-p)))

(ert-deftest lispm-test-deny-and-policy ()
  "Denials reach the model with the user's reason; policies refuse without asking."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project :policy '((write . deny)))))
      (setq lispm-test--scripts
            `((tester
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "t1" "run_shell" '((why . "w") (command . "rm -rf build")))
                                 (lispm-test--tool "t2" "write_file" '((why . "w") (path . "x") (content . "")))
                                 (lispm-test--tool "t3" "no_such_tool" nil))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Understood.")))))
      (lispm-tell agent "clean up")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting))))
      (should (equal (lispm-waiting-calls agent) '("t1")))
      (lispm-resolve agent "t1" 'deny "keep the build")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (let* ((messages (alist-get 'messages (car lispm-test--requests)))
             (results (alist-get 'content (aref messages 2))))
        ;; The test backend lacks tool-errors: failures are marked in the text.
        (should (equal (aref results 0)
                       '((type . "tool_result") (tool_use_id . "t1")
                         (content . "Error: The user denied this call. Their reason: keep the build"))))
        (should (string-match-p "Denied by policy" (alist-get 'content (aref results 1))))
        (should (string-match-p "no tool named no_such_tool" (alist-get 'content (aref results 2)))))
      (let ((text (lispm-test--transcript agent)))
        (should (string-match-p "^\\*\\* DENIED run_shell" text))
        (should (string-match-p "^\\*\\* DENIED write_file" text))
        (should (string-match-p "^\\*\\* FAILED no_such_tool" text))))))

(ert-deftest lispm-test-abort ()
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project)))
      (setq lispm-test--scripts '((tester hang)))
      (lispm-tell agent "think forever")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'requesting))))
      (lispm-abort agent)
      (should (eq (lispm-agent-state agent) 'idle))
      (should (string-match-p "\\* Note\nAborted by the user.\n\\* User\n\\'"
                              (lispm-test--transcript agent))))))

(ert-deftest lispm-test-user-edits-are-context ()
  "What the user deletes or tags :ignore: in the buffer is gone from the context."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project)))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "end_turn" (lispm-test--text "first"))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "second")))))
      (lispm-tell agent "secret plan")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (with-current-buffer (lispm-agent-buffer agent)
        (goto-char (point-min))
        (re-search-forward "^\\* User$")
        (end-of-line)
        (insert " :ignore:")
        (goto-char (point-max))
        (insert "new topic")
        (lispm-send))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (let ((messages (alist-get 'messages (car lispm-test--requests))))
        ;; The ignored question is dropped, and so is the reply to it,
        ;; which now leads the conversation.
        (should (= (length messages) 1))
        (should (equal (alist-get 'content (aref messages 0))
                       [((type . "text") (text . "new topic"))]))))))

(ert-deftest lispm-test-tools-frozen-per-session ()
  "The tool list is frozen when a session starts, like the system prompt.
A tool defined later does not change the request prefix of sessions
already running, unless the agent's tools grow on purpose
\(`lispm-tools-changed-functions'); new tools then come after the others."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project))
          (names (lambda (body) (mapcar (lambda (tool) (alist-get 'name tool))
                                        (alist-get 'tools body)))))
      (unwind-protect
          (progn
            (setq lispm-test--scripts
                  `((tester ,(lispm-test--msg "end_turn" (lispm-test--text "one"))
                            ,(lispm-test--msg "end_turn" (lispm-test--text "two"))
                            ,(lispm-test--msg "end_turn" (lispm-test--text "three")))))
            (lispm-tell agent "first")
            (should (lispm-test--wait (lispm-test--idle-p agent)))
            (lispm-deftool lispm_test_probe ()
              "A tool defined while a session runs."
              "ok")
            (lispm-tell agent "second")
            (should (lispm-test--wait (lispm-test--idle-p agent)))
            (run-hook-with-args 'lispm-tools-changed-functions agent)
            (lispm-tell agent "third")
            (should (lispm-test--wait (lispm-test--idle-p agent)))
            (let ((requests (reverse lispm-test--requests)))
              (should (= (length requests) 3))
              (should (equal (alist-get 'tools (nth 1 requests))
                             (alist-get 'tools (nth 0 requests))))
              (should (equal (funcall names (nth 2 requests))
                             (append (funcall names (nth 0 requests)) '("lispm_test_probe"))))))
        (remhash "lispm_test_probe" lispm-tools--registry)))))

;;;; Agents and sessions

(ert-deftest lispm-test-start-and-resume ()
  "Agents start per project like Claude Code sessions, and resume from their files."
  (lispm-test-env
    (with-temp-file (expand-file-name "AGENTS.md" project) (insert "Answer in haiku.\n"))
    (let* ((default-directory project)
           (first (lispm-start))
           (second (lispm-start)))
      (should (eq (lispm-agent-name first) 'assistant@project))
      (should (eq (lispm-agent-name second) 'assistant@project<2>))
      (should (equal (lispm-agent-root first) project))
      (should-not (equal (lispm-agent-id first) (lispm-agent-id second)))
      (setq lispm-test--scripts
            `((assistant@project ,(lispm-test--msg "end_turn" (lispm-test--text "Old pond.")))
              (assistant@project<2> ,(lispm-test--msg "end_turn" (lispm-test--text "Frog jumps.")))))
      (lispm-tell first "Write about a pond\nin a haiku")
      (lispm-tell second "Write about a frog")
      (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p first))
                                                (funcall (lispm-test--idle-p second))
                                                (= (length lispm-test--requests) 2)))))
      ;; Project instructions reach the system prompt.
      (should (string-match-p "# Project instructions (AGENTS.md)\nAnswer in haiku\\."
                              (alist-get 'system (car lispm-test--requests))))
      ;; Both sessions are listed, newest first, titled by their first prompt.
      (let ((sessions (lispm-sessions)))
        (should (equal (sort (mapcar (lambda (s) (plist-get s :title)) sessions) #'string<)
                       '("Write about a frog" "Write about a pond")))
        (should (equal (plist-get (car sessions) :root) project))
        (should (equal (plist-get (car sessions) :role) "assistant")))
      ;; Closing a session ends its agent; opening the file brings it back.
      (let ((id (lispm-agent-id first))
            (file (buffer-file-name (lispm-agent-buffer first))))
        (kill-buffer (lispm-agent-buffer first))
        (should-not (memq first (lispm-agents)))
        (let ((revived (lispm-resume-file file)))
          (should (equal (lispm-agent-id revived) id))
          (should (eq (lispm-agent-name revived) 'assistant@project))
          (should (eq (lispm-agent-role revived) 'assistant))
          (push `(assistant@project ,(lispm-test--msg "end_turn" (lispm-test--text "Splash.")))
                lispm-test--scripts)
          (lispm-tell revived "And then?")
          (should (lispm-test--wait (lispm-test--idle-p revived)))
          ;; The whole conversation went out again.
          (should (equal (mapcar (lambda (m) (alist-get 'role m))
                                 (alist-get 'messages (car lispm-test--requests)))
                         '("user" "assistant" "user")))
          (should (equal (lispm-session-files id) (list file)))
          ;; Renaming changes the listed title.
          (lispm-rename-session file "Pond poems")
          (should (equal (plist-get (seq-find (lambda (s) (equal (plist-get s :id) id))
                                              (lispm-sessions))
                                    :title)
                         "Pond poems")))))))

(ert-deftest lispm-test-transcript-body-escapes-nul ()
  "A NUL in tool output is recorded visibly, keeping the session textual."
  (let ((body (lispm-transcript-body "before\0after 中文")))
    (should-not (string-search "\0" body))
    (should (string-search "before\\0after 中文" body))))

(ert-deftest lispm-test-session-with-nul-reads-as-utf8 ()
  "Opening a session whose tool output has a NUL still decodes it as UTF-8."
  (lispm-test-env
    (let ((file (expand-file-name "sessions/nul.org" lispm-directory)))
      (make-directory (file-name-directory file) t)
      (let ((coding-system-for-write 'utf-8-unix))
        (with-temp-file file
          (insert "#+lispm_agent: assistant@test\n"
                  "#+lispm_id: 20261231-143642-dae2\n"
                  "#+lispm_role: assistant\n"
                  "#+lispm_root: " project "\n"
                  "* User\n中文内容\n* Assistant\n"
                  "*** Result\n#+begin_example\nbefore\0after\n#+end_example\n")))
      ;; A plain visit detects the NUL and reads the file as binary.
      (with-current-buffer (let ((coding-system-for-read 'no-conversion))
                             (find-file-noselect file))
        (should (eq (coding-system-base buffer-file-coding-system) 'no-conversion)))
      (let ((buffer (lispm--find-session-file file)))
        (with-current-buffer buffer
          (should (eq (coding-system-base buffer-file-coding-system) 'utf-8))
          (should (string-search "中文内容" (buffer-string)))
          (should (string-search "before\0after" (buffer-string))))
        (kill-buffer buffer)))))

(ert-deftest lispm-test-resume-suspended-calls ()
  "A session saved mid-turn resumes its calls from the transcript.
A call awaiting approval can still be approved; a running call, whose
process died with Emacs, is recorded as interrupted."
  (lispm-test-env
    (with-temp-file (expand-file-name "a.txt" project) (insert "hello world\n"))
    (let* ((default-directory project)
           (agent (lispm-start)))
      (setf (lispm-agent-policy agent) '((exec . auto)))
      (setq lispm-test--scripts
            `((assistant@project
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "t1" "run_shell"
                                                   '((why . "w") (command . "sleep 30")))
                                 (lispm-test--tool "t2" "edit_file"
                                                   '((why . "w") (path . "a.txt")
                                                     (old_text . "world") (new_text . "lisp")))))))
      (lispm-tell agent "Greet lisp")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting))))
      (let* ((file (lispm-test--crash agent))
             (revived (progn
                        ;; The file holds the turn as it was saved.
                        (should (string-match-p "^\\*\\* RUNNING run_shell" (lispm-file-text file)))
                        (lispm-resume-file file))))
        ;; The call awaiting approval is known again ...
        (should (equal (lispm-waiting-calls revived) '("t2")))
        (should (equal (mapcar (lambda (e) (alist-get 'event e))
                              (lispm-test--approval-events revived))
                       '("requested" "resumed")))
        (should (eq (lispm-agent-state revived) 'waiting))
        ;; ... the one that was running is not left without a result ...
        (should (string-match-p "^\\*\\* FAILED run_shell" (lispm-test--transcript revived)))
        ;; ... and approving the org way finishes the turn.
        (push `(assistant@project ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))
              lispm-test--scripts)
        (with-current-buffer (lispm-agent-buffer revived)
          (goto-char (point-min))
          (re-search-forward "^\\*\\* WAITING edit_file")
          (org-todo "APPROVED"))
        (should (lispm-test--wait (lispm-test--idle-p revived) 2))
        (should (equal (lispm-test--file project "a.txt") "hello lisp\n"))
        (let ((results (alist-get 'content
                                  (aref (alist-get 'messages (car lispm-test--requests)) 2))))
          (should (string-match-p "interrupted" (alist-get 'content (aref results 0))))
          (should (equal (alist-get 'content (aref results 1))
                         "Replaced 1 occurrence in a.txt.")))))))

(ert-deftest lispm-test-resume-call-to-late-tool ()
  "A resumed call gets its tool when it runs, not when the session opens.
Tools of MCP servers are registered only once the servers have
started, after the session opened."
  (lispm-test-env
    (lispm-deftool lispm_test_late ()
      "A tool registered late, as an MCP server's are."
      :permission write
      "late ok")
    (unwind-protect
        (let* ((default-directory project)
               (agent (lispm-start)))
          (setq lispm-test--scripts
                `((assistant@project
                   ,(lispm-test--msg "tool_use" (lispm-test--tool "l1" "lispm_test_late" '((why . "w")))))))
          (lispm-tell agent "Use the late tool")
          (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting))))
          (let ((file (lispm-test--crash agent)))
            ;; Emacs restarts: the tool's server has not started yet.
            (remhash "lispm_test_late" lispm-tools--registry)
            (let ((revived (lispm-resume-file file)))
              (should (equal (lispm-waiting-calls revived) '("l1")))
              (lispm-deftool lispm_test_late ()
                "A tool registered late, as an MCP server's are."
                :permission write
                "late ok")
              (push `(assistant@project ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))
                    lispm-test--scripts)
              (lispm-resolve revived "l1" 'approve)
              (should (lispm-test--wait (lispm-test--idle-p revived)))
              (should (equal (alist-get 'content
                                        (aref (alist-get 'content
                                                         (aref (alist-get 'messages (car lispm-test--requests)) 2))
                                              0))
                             "late ok")))))
      (remhash "lispm_test_late" lispm-tools--registry))))

(ert-deftest lispm-test-inbox-outlives-emacs ()
  "Inputs queued for a busy agent, and the one its turn handles, outlive Emacs.
Reopened, the session waits at an `interrupted' condition: going on
answers the input the turn had, then the queued one."
  (lispm-test-env
    (let* ((default-directory project)
           (agent (lispm-start))
           (file (buffer-file-name (lispm-agent-buffer agent))))
      (setq lispm-test--scripts '((assistant@project hang)))
      (lispm-tell agent "first")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'requesting))))
      (lispm-tell agent "second" :from "reviewer")
      (let ((inbox (lispm-test--inbox project)))
        (should (string-match-p "^\\* RUNNING User$" inbox))
        (should (string-match-p "^\\* QUEUED Message from reviewer\n\\(?:.*\n\\)*?:END:\nsecond$" inbox)))
      (lispm-test--crash-all)
      (setq lispm-test--requests nil
            lispm-test--scripts
            `((assistant@project ,(lispm-test--msg "end_turn" (lispm-test--text "Answered first."))
                                 ,(lispm-test--msg "end_turn" (lispm-test--text "Answered second.")))))
      (let ((revived (lispm-resume-file file)))
        ;; The user's own turn waits for them to say whether to go on.
        (should (eq (plist-get (lispm-agent-condition revived) :type) 'interrupted))
        (should (equal (mapcar (lambda (e) (plist-get e :text)) (lispm-agent-inbox revived))
                       '("second")))
        (lispm-choose-restart-named revived 'continue)
        (should (lispm-test--wait (lispm-test--idle-p revived)))
        (should (= (length lispm-test--requests) 2))
        (let ((first (car (last lispm-test--requests)))
              (last (car lispm-test--requests)))
          (should (equal (alist-get 'text (aref (alist-get 'content (car (last (append (alist-get 'messages first) nil))))
                                                0))
                         "first"))
          (should (string-match-p "\\[Message from agent reviewer\\]\nsecond"
                                  (format "%S" (alist-get 'messages last)))))
        ;; Nothing waits any more.
        (should-not (string-match-p "^\\* \\(?:QUEUED\\|RUNNING\\)" (or (lispm-test--inbox project) "")))))))

(ert-deftest lispm-test-interrupted-turn-goes-on ()
  "A turn an event started, which Emacs stopped, goes on once its session opens.
Calls that were running are recorded as interrupted, and the model is
asked again with their results; the response streaming in when Emacs
stopped never reaches the file."
  (lispm-test-env
    (let* ((default-directory project)
           (agent (lispm-start))
           (file (buffer-file-name (lispm-agent-buffer agent))))
      (setf (lispm-agent-policy agent) '((exec . auto)))
      (setq lispm-test--scripts
            `((assistant@project
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "t1" "run_shell" '((why . "w") (command . "sleep 30")))))))
      (lispm-tell agent "the build failed" :event "compilation")
      (should (lispm-test--wait (lambda () (equal (lispm-agent-status agent) "running run_shell"))))
      (lispm-test--crash-all)
      (setq lispm-test--requests nil
            lispm-test--scripts
            `((assistant@project ,(lispm-test--msg "end_turn" (lispm-test--text "Looked again.")))))
      (let ((revived (lispm-resume-file file)))
        (should (lispm-test--wait (lispm-test--idle-p revived)))
        (should (= (length lispm-test--requests) 1))
        (should (string-match-p "interrupted" (format "%S" (alist-get 'messages (car lispm-test--requests)))))
        (should (string-match-p "^\\* DONE Condition: Turn interrupted" (lispm-test--transcript revived)))
        (should (string-match-p "Looked again\\." (lispm-test--transcript revived)))))
    ;; A response streams into a session that stays unmodified meanwhile.
    (let* ((default-directory project)
           (agent (lispm-start))
           (file (buffer-file-name (lispm-agent-buffer agent))))
      (setq lispm-test--scripts `((,(lispm-agent-name agent) hang)))
      (lispm-tell agent "think")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'requesting))))
      (lispm--live-insert agent 'text "half an answer")
      (should (string-match-p "half an answer" (lispm-test--transcript agent)))
      (should-not (buffer-modified-p (lispm-agent-buffer agent)))
      (lispm--save-sessions)
      (should-not (string-match-p "half an answer" (lispm-file-text file))))))

(ert-deftest lispm-test-delegation-outlives-emacs ()
  "A helper's reply settles its caller's call after Emacs restarted.
Opening the caller's session opens the helper's again, which goes on
with the request, bounded still by its caller."
  (lispm-test-env
    (lispm-test-with-blocking-delegation
      (lispm-defrole reviewer "Reviews changes." :policy '((write . auto)))
      (let* ((default-directory project)
             (boss (lispm-start))
             (boss-file (buffer-file-name (lispm-agent-buffer boss))))
        (setf (lispm-agent-policy boss) '((write . ask)))
        (setq lispm-test--scripts
              `((assistant@project ,(lispm-test--msg "tool_use"
                                                     (lispm-test--tool "t1" "lispm_test_delegate"
                                                                       '((agent . "reviewer")
                                                                         (request . "Looks good?")))))
                (reviewer@project hang)))
        (lispm-tell boss "get a review")
        (should (lispm-test--wait (lambda () (and (lispm-get-agent "reviewer@project" t)
                                                  (eq (lispm-agent-state (lispm-get-agent "reviewer@project"))
                                                      'requesting)))))
        (let* ((helper (lispm-get-agent "reviewer@project"))
               (helper-id (lispm-agent-id helper)))
          ;; The call records whom it asked, the helper its caller's ceiling.
          (should (string-match-p (concat ":ASKED: " (regexp-quote helper-id))
                                  (lispm-test--transcript boss)))
          (should (string-match-p "^#\\+lispm_ceiling: .*(write \\. ask)" (lispm-test--transcript helper)))
          (lispm-test--crash-all)
          (setq lispm-test--requests nil
                lispm-test--scripts
                `((reviewer@project ,(lispm-test--msg "end_turn" (lispm-test--text "Yes, ship it.")))
                  (assistant@project ,(lispm-test--msg "end_turn" (lispm-test--text "Approved.")))))
          (let ((revived (lispm-resume-file boss-file)))
            (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p revived))
                                                      (= (length lispm-test--requests) 2)))))
            (should (string-match-p "reviewer@project replied:\nYes, ship it\\."
                                    (format "%S" (alist-get 'messages (car lispm-test--requests)))))
            ;; The helper, bounded as before, retired once it had replied.
            (should (lispm-test--wait (lambda () (null (cdr (lispm-agents))))))
            (let ((again (lispm-resume-session helper-id)))
              (should (eq (lispm-policy-action again 'write) 'ask)))))))))

(ert-deftest lispm-test-standing-agent-takes-up ()
  "A standing agent declared again, as Emacs starts, handles what was queued for it.
`lispm-resume-agents' resumes the other sessions Emacs stopped in."
  (lispm-test-env
    (let ((keeper (lispm-defagent keeper "Keeps going." :root project))
          (other (let ((default-directory project)) (lispm-start))))
      (setq lispm-test--scripts '((keeper hang) (assistant@project hang)))
      (lispm-tell keeper "first")
      (lispm-tell other "work")
      (should (lispm-test--wait (lambda () (and (eq (lispm-agent-state keeper) 'requesting)
                                                (eq (lispm-agent-state other) 'requesting)))))
      (lispm-tell keeper "tick" :event "timer")
      (lispm-test--crash-all)
      (setq lispm-test--scripts
            `((keeper ,(lispm-test--msg "end_turn" (lispm-test--text "Ticked.")))
              (assistant@project ,(lispm-test--msg "end_turn" (lispm-test--text "Worked.")))))
      (let ((keeper (lispm-defagent keeper "Keeps going." :root project)))
        ;; Its own turn waits for the user; the queued event comes after.
        (should (lispm-test--wait (lambda () (lispm-agent-condition keeper))))
        (should (equal (mapcar (lambda (e) (plist-get e :event)) (lispm-agent-inbox keeper)) '("timer")))
        (lispm-stop-at-condition keeper)
        (should (lispm-test--wait (lispm-test--idle-p keeper)))
        (should (string-match-p "Ticked\\." (lispm-test--transcript keeper))))
      (should (equal (mapcar #'lispm-agent-name (lispm-resume-agents)) '(assistant@project)))
      (should (eq (plist-get (lispm-agent-condition (lispm-get-agent 'assistant@project)) :type)
                  'interrupted)))))

(ert-deftest lispm-test-journal-outlives-emacs ()
  "In a git project, a turn's changes are reverted after Emacs restarted.
Snapshots of the work tree cover what a shell command changed, and
live in LispM's own repository, not the project's."
  (lispm-test-env
    (lispm-test--git-repo project)
    (lispm-test--write (expand-file-name "a.txt" project) "a\n")
    (let* ((default-directory project)
           (agent (lispm-start))
           (file (buffer-file-name (lispm-agent-buffer agent))))
      (setf (lispm-agent-policy agent) '((exec . auto)))
      (setq lispm-test--scripts
            `((assistant@project
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "t1" "run_shell"
                                                   '((why . "w")
                                                     (command . "printf 'A\\n' > a.txt; printf 'new\\n' > b.txt"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Changed."))
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "t2" "run_shell"
                                                   '((why . "w") (command . "printf 'AA\\n' > a.txt"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Changed again.")))))
      ;; The second turn starts as the first ends: its snapshot waits.
      (lispm-tell agent "change things")
      (lispm-tell agent "change a again")
      (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p agent))
                                                (not (lispm-journal-busy-p agent))))))
      (should (equal (lispm-test--file project "b.txt") "new\n"))
      (should (= (length (lispm-journal-records agent)) 2))
      ;; The project's repository has no ref of LispM's.
      (should-not (string-match-p "turns" (lispm-test--git project "for-each-ref")))
      (lispm-test--crash-all)
      (let ((revived (lispm-resume-file file)))
        (should-not (lispm-agent-journal revived))
        (lispm-turn-diff revived)
        (should (string-match-p "^-A\n\\+AA$" (with-current-buffer "*lispm-diff*" (buffer-string))))
        (lispm-revert-turn revived)
        (should (equal (lispm-test--file project "a.txt") "A\n"))
        (lispm-revert-turn revived)
        (should (equal (lispm-test--file project "a.txt") "a\n"))
        (should-not (file-exists-p (expand-file-name "b.txt" project)))
        (should-not (lispm-journal-records revived))
        (should (string-match-p "The user reverted the changes you made in assistant@project turn 1"
                                (lispm-test--transcript revived)))))))

(ert-deftest lispm-test-journal-snapshot-fails-quietly ()
  "A snapshot whose project goes while it is taken fails, and says so to its callback.
No error escapes into the process sentinels, where it would end a
batch Emacs, as on CI when a test's directory went first."
  (lispm-test-env
    (let* ((top (file-name-as-directory (expand-file-name "gone/" project)))
           (dir (lispm-journal--directory project))
           (result 'pending))
      (make-directory top t)
      (lispm-test--git-repo top)
      (lispm-journal--snapshot top dir :index (expand-file-name "index-test" dir)
                               :ref "refs/turns/test/1" :message "m" :author "test"
                               :callback (lambda (tree commit) (setq result (list tree commit))))
      (delete-directory top t)
      (should (lispm-test--wait (lambda () (not (eq result 'pending)))))
      (should (equal result '(nil nil))))))

(ert-deftest lispm-test-journal-snapshot-files ()
  "A snapshot holds the project's regular files up to the size limit,
whatever their names, and leaves out larger ones and symbolic links."
  (lispm-test-env
    (lispm-test--git-repo project)
    (dolist (file '("small.txt" "-dash.txt" ":colon.txt" "sp ace.txt" "dir/inner.txt"))
      (lispm-test--write (expand-file-name file project) "small\n"))
    (lispm-test--write (expand-file-name "big.bin" project) (make-string 64 ?x))
    (make-symbolic-link "small.txt" (expand-file-name "link" project))
    (let* ((lispm-journal-max-file-size 32)
           (dir (lispm-journal--directory project))
           (result 'pending))
      (lispm-journal--snapshot project dir :index (expand-file-name "index-test" dir)
                               :ref "refs/turns/test/1" :message "m" :author "test"
                               :callback (lambda (tree commit) (setq result (list tree commit))))
      (should (lispm-test--wait (lambda () (not (eq result 'pending)))))
      (should (car result))
      (should (equal (sort (split-string (lispm-journal--git dir project "ls-tree" "-r" "--name-only"
                                                             (car result))
                                         "\n" t)
                           #'string<)
                     '("-dash.txt" ":colon.txt" "README" "dir/inner.txt" "small.txt" "sp ace.txt"))))))

(ert-deftest lispm-test-journal-sentinels-survive-killed-buffer ()
  "Journal snapshot and commit sentinels invoke CALLBACK even when their process buffer was killed."
  (lispm-test-env
    (lispm-test--git-repo project)
    (let* ((dir (lispm-journal--directory project))
           (index (expand-file-name "index-killed" dir))
           (snap-result 'pending)
           (commit-result 'pending)
           (snap-proc (lispm-journal--snapshot
                       project dir :index index
                       :ref "refs/turns/test/killed-snap" :message "m" :author "test"
                       :callback (lambda (tree commit) (setq snap-result (list tree commit))))))
      (should (processp snap-proc))
      (kill-buffer (process-buffer snap-proc))
      (should (lispm-test--wait (lambda () (not (eq snap-result 'pending)))))
      (should (equal snap-result '(nil nil)))
      (let ((commit-proc (lispm-journal--commit
                          project dir index '("README")
                          "refs/turns/test/killed-commit" "m" "test" nil nil
                          (lambda (tree commit) (setq commit-result (list tree commit))))))
        (should (processp commit-proc))
        (kill-buffer (process-buffer commit-proc))
        (should (lispm-test--wait (lambda () (not (eq commit-result 'pending)))))
        (should (equal commit-result '(nil nil)))))))

(provide 'lispm-loop-session-test)
;;; lispm-loop-session-test.el ends here
