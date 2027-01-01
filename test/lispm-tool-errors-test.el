;;; lispm-tool-errors-test.el --- Tests for tool error restarts, standing agents, and helpers  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for tool error restarts, standing agents, and helpers.

;;; Code:

(require 'lispm-test-helpers)

(defmacro lispm-test-with-stopped-call (&rest body)
  "Run BODY with an agent `tester' whose read_file call of a missing file stopped.
BODY can use `agent', `id' (the call's) and `reply' (the turn's, once it ends)."
  (declare (indent 0))
  `(lispm-test-with-conditions
     (let ((lispm-debug-tool-errors '("read_file"))
           (agent (lispm-defagent tester "Test agent." :root project))
           (reply nil))
       (setq lispm-test--scripts
             `((tester ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "read_file" '((path . "a.txt"))))
                       ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
       (lispm-tell agent "read" :callback (lambda (r) (setq reply r)))
       (let ((id (progn (should (lispm-test--wait (lambda () (lispm-asked-condition agent))))
                        (plist-get (lispm-asked-condition agent) :id))))
         (ignore id)
         ,@body))))

(ert-deftest lispm-test-tool-error-stops ()
  "A failure `lispm-debug-tool-errors' covers stops the call, recorded on its heading."
  (lispm-test-with-stopped-call
    (let ((condition (lispm-asked-condition agent)))
      (should (equal id "t1"))
      (should (eq (plist-get condition :type) 'tool-error))
      (should (equal (plist-get condition :restarts) '(report retry use-value abort)))
      (should (string-match-p "\\`read_file failed: No such file: " (plist-get condition :message)))
      (should (eq (lispm-agent-state agent) 'waiting))
      (should (equal (lispm-agent-status agent) "1 call stopped at an error"))
      (should (string-match-p "^\\*\\* WAITING read_file  a\\.txt\n:PROPERTIES:\n:TOOL_ID:  t1\n:TOOL:     read_file\n:CONDITION: tool-error\n:END:\n\\(?:.*\n\\)*\\*\\*\\* Stopped\nNo such file: "
                              (lispm-test--transcript agent)))
      ;; Nothing was sent: the model is waiting for the call's result.
      (should (= (length lispm-test--requests) 1))
      ;; Reported, the error is the result, as it would have been.
      (lispm-restart agent id 'report)
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal reply "Done."))
      (let ((text (lispm-test--transcript agent)))
        (should (string-match-p "^\\*\\* FAILED read_file  a\\.txt\n" text))
        (should-not (string-match-p ":CONDITION:" text))
        (should (string-match-p "^\\*\\*\\* Stopped: report\n" text)))
      (should (string-match-p "No such file" (format "%S" (alist-get 'messages (car lispm-test--requests))))))))

(ert-deftest lispm-test-tool-error-retry-and-value ()
  "A stopped call can be run again once its cause is fixed, or given a result."
  (lispm-test-with-stopped-call
    (with-temp-file (expand-file-name "a.txt" project) (insert "found\n"))
    (lispm-restart agent id 'retry)
    (should (lispm-test--wait (lispm-test--idle-p agent)))
    (should (string-match-p "^\\*\\* DONE read_file  a\\.txt\n" (lispm-test--transcript agent)))
    (should (string-match-p "found" (format "%S" (alist-get 'messages (car lispm-test--requests))))))
  (lispm-test-with-stopped-call
    (should-error (lispm-restart agent id 'use-value) :type 'user-error)
    ;; No result is not one.
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) " ")))
      (should-error (lispm-choose-restart-named agent 'use-value) :type 'user-error))
    (should (lispm-conditions-call agent id))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "It says hello.")))
      (lispm-choose-restart-named agent 'use-value))
    (should (lispm-test--wait (lispm-test--idle-p agent)))
    (should (string-match-p "^\\*\\* DONE read_file  a\\.txt\n" (lispm-test--transcript agent)))
    (should (string-match-p "It says hello\\." (format "%S" (alist-get 'messages (car lispm-test--requests)))))))

(ert-deftest lispm-test-tool-error-abort-and-org ()
  "Stopping at a stopped call ends the turn, inputs kept; in org, its TODO state settles it."
  (lispm-test-with-stopped-call
    (lispm-tell agent "next")
    (should (lispm-agent-inbox agent))
    (with-current-buffer (lispm-agent-buffer agent)
      (goto-char (point-min))
      (re-search-forward "^\\*\\* WAITING read_file")
      (org-todo "DENIED"))
    (should (lispm-test--wait (lambda () (string-match-p "^\\* User\nnext\n" (lispm-test--transcript agent)))))
    (should (string-match-p "^\\*\\* FAILED read_file  a\\.txt\n\\(?:.*\n\\)*\\* Note\nread_file failed: No such file"
                            (lispm-test--transcript agent)))
    (should (string-match-p "read_file failed" reply)))
  (lispm-test-with-stopped-call
    (with-current-buffer (lispm-agent-buffer agent)
      (goto-char (point-min))
      (re-search-forward "^\\*\\* WAITING read_file")
      (org-todo "DONE"))
    (should (lispm-test--wait (lispm-test--idle-p agent)))
    (should (equal reply "Done."))
    (should (string-match-p "^\\*\\*\\* Stopped: report\n" (lispm-test--transcript agent)))))

(ert-deftest lispm-test-tool-error-resumed ()
  "A call stopped when Emacs stopped is stopped again when the session is opened."
  (lispm-test-with-conditions
    (let* ((lispm-debug-tool-errors t)
           (default-directory project)
           (agent (lispm-start)))
      (setq lispm-test--scripts
            `((assistant@project ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "read_file" '((path . "a.txt")))))))
      (lispm-tell agent "read")
      (should (lispm-test--wait (lambda () (lispm-asked-condition agent))))
      (let ((revived (lispm-resume-file (lispm-test--crash agent))))
        (should (eq (lispm-agent-state revived) 'waiting))
        (should (eq (plist-get (lispm-asked-condition revived) :type) 'tool-error))
        (should (string-match-p "No such file" (plist-get (lispm-asked-condition revived) :error)))
        (push `(assistant@project ,(lispm-test--msg "end_turn" (lispm-test--text "Done."))) lispm-test--scripts)
        (lispm-restart revived "t1" 'report)
        (should (lispm-test--wait (lispm-test--idle-p revived)))))))

(ert-deftest lispm-test-tool-error-unattended-and-uncovered ()
  "Unattended, a stopped call reports its error; uncovered tools and C-g never stop."
  (lispm-test-with-conditions
    (let ((lispm-debug-tool-errors t)
          (lispm-unattended-condition-handlers '((tool-error report)))
          (agent (lispm-defagent tester "Test agent." :root project)))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "read_file" '((path . "a.txt"))))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell agent "read" :event "every hour")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (string-match-p "^\\*\\*\\* Stopped: report\n" (lispm-test--transcript agent)))))
  (lispm-test-with-conditions
    (let ((lispm-debug-tool-errors '("eval_elisp"))
          (agent (lispm-defagent tester "Test agent." :root project :policy '((exec . auto)))))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "tool_use"
                                        (lispm-test--tool "t1" "read_file" '((path . "a.txt")))
                                        (lispm-test--tool "t2" "eval_elisp" '((why . "w") (code . "(signal 'quit nil)"))))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell agent "go")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should-not (string-match-p "Stopped" (lispm-test--transcript agent))))))

(ert-deftest lispm-test-chat-tool-error ()
  "The chat shows a stopped call's error and asks how to go on."
  (lispm-test-with-stopped-call
    (let ((chat (lispm-chat agent)))
      (let ((text (lispm-test--chat-text chat)))
        (should (string-match-p "  ▸ Read(a\\.txt)\n  ⎿  No such file: " text))
        (should (string-match-p "│ Call failed +│" text))
        (should (string-match-p "│   1\\. Tell the model it failed +│\n│   2\\. Run it again +│\n│   3\\. Give the model a result of your own +│\n│   4\\. Stop here +│"
                                text)))
      (lispm-test--chat-key chat "M-1")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal reply "Done.")))))

(ert-deftest lispm-test-tool-error-each-call ()
  "Handlers count for each stopped call; aborting the turn settles those still stopped."
  ;; Unattended, each failed call is tried again once, then reported.
  (lispm-test-with-conditions
    (let ((lispm-debug-tool-errors t)
          (lispm-unattended-condition-handlers '((tool-error retry :then report)))
          (agent (lispm-defagent tester "Test agent." :root project)))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "tool_use"
                                        (lispm-test--tool "t1" "read_file" '((path . "a.txt")))
                                        (lispm-test--tool "t2" "read_file" '((path . "b.txt"))))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell agent "read" :event "every hour")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (let ((text (lispm-test--transcript agent)))
        (should (= (lispm-test--count "^\\*\\*\\* Stopped: retry$" text) 2))
        (should (= (lispm-test--count "^\\*\\*\\* Stopped: report$" text) 2)))))
  (lispm-test-with-stopped-call
    (lispm-abort agent)
    (should (lispm-test--wait (lispm-test--idle-p agent)))
    (let ((text (lispm-test--transcript agent)))
      (should (string-match-p "^\\*\\* FAILED read_file  a\\.txt\n" text))
      (should-not (string-match-p ":CONDITION:" text))
      (should (string-match-p "^\\*\\*\\* Stopped: abort\n" text)))))

(defmacro lispm-test-with-stopped-write (&rest body)
  "Run BODY with an agent `tester' whose approved write t1 stopped, and t2 awaits approval.
BODY can use `agent'."
  (declare (indent 0))
  `(lispm-test-with-conditions
     (let ((lispm-debug-tool-errors '("write_file"))
           (agent (lispm-defagent tester "Test agent." :root project)))
       ;; A file where a directory should be: the write fails.
       (with-temp-file (expand-file-name "a.txt" project) (insert "a\n"))
       (setq lispm-test--scripts
             `((tester ,(lispm-test--msg "tool_use"
                                         (lispm-test--tool "t1" "write_file"
                                                           '((why . "w") (path . "a.txt/x") (content . "x")))
                                         (lispm-test--tool "t2" "write_file"
                                                           '((why . "w") (path . "b.txt") (content . "b"))))
                       ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
       (lispm-tell agent "write")
       (should (lispm-test--wait (lambda () (equal (lispm-waiting-calls agent) '("t1" "t2")))))
       (lispm-resolve agent "t1" 'approve)
       (should (lispm-test--wait (lambda () (lispm-conditions-call agent "t1"))))
       ,@body)))

(ert-deftest lispm-test-tool-error-not-approval ()
  "A stopped call does not await approval: approving its tool for good leaves it alone."
  (lispm-test-with-stopped-write
    (should (equal (lispm-waiting-calls agent) '("t2")))
    (should (equal (lispm--open-calls agent) '("t1" "t2")))
    (should (equal (lispm-agent-status agent) "1 call stopped at an error, 1 call awaits approval"))
    (let ((chat (lispm-chat agent)))
      ;; The chat asks about the first call: the stopped one.
      (should (string-match-p "│ Call failed +│" (lispm-test--chat-text chat)))
      (should-not (string-match-p "Do you want to write" (lispm-test--chat-text chat)))
      (with-current-buffer (lispm-agent-buffer agent)
        (goto-char (plist-get (gethash "t2" (lispm-agent-pending agent)) :marker))
        (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?a "always")))
                  ((symbol-function 'recenter) #'ignore))
          (lispm-review)))
      (should (lispm-test--wait (lambda () (file-exists-p (expand-file-name "b.txt" project)))))
      (should (lispm-conditions-call agent "t1"))
      (should-not (string-match-p "Stopped: " (lispm-test--transcript agent)))
      (lispm-test--chat-key chat "M-1")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (string-match-p "^\\*\\*\\* Stopped: report\n" (lispm-test--transcript agent))))))

(ert-deftest lispm-test-tool-error-retry-policy ()
  "The user's retry runs a stopped call at once; a handler's, only if the policy would."
  (lispm-test-with-stopped-write
    (lispm-restart agent "t1" 'retry)
    (should (lispm-test--wait (lambda () (string-match-p "^\\*\\*\\* Stopped\n"
                                                         (lispm-test--transcript agent)))))
    (should (lispm-conditions-call agent "t1"))
    (should (equal (lispm-waiting-calls agent) '("t2"))))
  (lispm-test-with-stopped-write
    (let ((lispm-condition-handlers '((tool-error retry))))
      ;; Stopped before the handler was set: offer it again.
      (lispm-conditions-offer agent (lispm-conditions-call agent "t1"))
      (should (lispm-test--wait (lambda () (equal (lispm-waiting-calls agent) '("t1" "t2")))))
      (should-not (lispm-conditions-call agent "t1"))
      (should (equal (lispm-agent-status agent) "2 calls await approval"))
      (should (string-match-p "^\\*\\* WAITING write_file  a\\.txt/x\n\\(?:.*\n\\)*\\*\\*\\* Stopped: retry\n"
                              (lispm-test--transcript agent)))
      (lispm-resolve agent "t1" 'deny)
      (lispm-resolve agent "t2" 'deny)
      (should (lispm-test--wait (lispm-test--idle-p agent))))))

(ert-deftest lispm-test-tool-error-images ()
  "A stopped call keeps the images of its failure, for the model once reported."
  (lispm-test-with-conditions
    (let ((lispm-debug-tool-errors '("lispm_test_snap"))
          (agent (lispm-defagent tester "Test agent." :root project)))
      (lispm-register-tool
       (lispm-tool--create :name "lispm_test_snap" :description "Fails, with an image."
                           :input-schema '((type . "object") (properties))
                           :permission 'read :async t
                           :function (lambda (done _input)
                                       (funcall done "Broke." t
                                                (list (lispm-save-image agent (base64-encode-string "png")))))))
      (unwind-protect
          (progn
            (setq lispm-test--scripts
                  `((tester ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "lispm_test_snap" nil))
                            ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
            (lispm-tell agent "snap")
            (should (lispm-test--wait (lambda () (lispm-conditions-call agent "t1"))))
            (lispm-restart agent "t1" 'report)
            (should (lispm-test--wait (lispm-test--idle-p agent)))
            (let* ((messages (alist-get 'messages (car lispm-test--requests)))
                   (result (seq-find (lambda (block) (equal (alist-get 'tool_use_id block) "t1"))
                                     (seq-mapcat (lambda (m) (append (alist-get 'content m) nil))
                                                 messages))))
              (should (equal (mapcar (lambda (block) (alist-get 'type block)) (alist-get 'content result))
                             '("text" "text" "image")))
              (should (equal (alist-get 'text (aref (alist-get 'content result) 1)) "Broke."))))
        (remhash "lispm_test_snap" lispm-tools--registry)))))

(ert-deftest lispm-test-condition-going-past ()
  "Writing in a helper's chat, in org, or a command goes past a condition."
  (lispm-test-with-conditions
    (lispm-defrole reviewer "Reviews changes.")
    (let ((boss (lispm-defagent boss :root project)))
      ;; A helper the user writes to stays, to answer them, in its session.
      (setq lispm-test--scripts
            `((boss ,(lispm-test--msg "tool_use"
                                      (lispm-test--tool "t1" "ask_agent"
                                                        '((agent . "reviewer") (request . "Looks good?"))))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Review requested."))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "No review.")))
              (reviewer@project ,(lispm-test--failure 500 "api_error" "Boom")
                                ,(lispm-test--msg "end_turn" (lispm-test--text "Fine by me.")))))
      (lispm-tell boss "get a review")
      (should (lispm-test--wait (lambda () (lispm-get-agent 'reviewer@project t))))
      (let* ((helper (lispm-get-agent 'reviewer@project))
             (chat (lispm-chat helper))
             (sessions (length (lispm-session-files-in "projects/*/sessions/*.org"))))
        (lispm-test--condition-id helper)
        (with-current-buffer chat
          (lispm-chat-set-input "never mind")
          (should-error (lispm-chat-return) :type 'user-error)
          (should (equal (lispm-chat--input) "never mind")))
        (lispm-test--chat-key chat "M-3")
        (with-current-buffer chat
          (lispm-chat-return))
        (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p boss))
                                                  (funcall (lispm-test--idle-p helper))
                                                  (string-match-p "Fine by me" (lispm-test--transcript helper))))))
        (should (memq helper (lispm-agents)))
        (should (buffer-live-p chat))
        (should (= (length (lispm-session-files-in "projects/*/sessions/*.org")) sessions))
        (should (string-match-p "^\\* Note\nThe request failed (HTTP 500): api_error: Boom\n\\* User\nnever mind\n"
                                (lispm-test--transcript helper)))))
    ;; In the org interface: under a new * User heading after the condition.
    (let ((agent (lispm-defagent tester "Test agent." :root project)))
      (setq lispm-test--scripts `((tester ,(lispm-test--failure 500 "api_error" "Boom")
                                          ,(lispm-test--msg "end_turn" (lispm-test--text "Sure.")))))
      (lispm-tell agent "one")
      (lispm-test--condition-id agent)
      (with-current-buffer (lispm-agent-buffer agent)
        (should-error (lispm-send) :type 'user-error)
        (goto-char (point-max))
        (insert "* User\ntwo instead\n")
        (lispm-send))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (string-match-p "^\\* User\none\n\\* Note\nThe request failed (HTTP 500): api_error: Boom\n\\* User\ntwo instead\n\\* Assistant"
                              (lispm-test--transcript agent)))
      ;; /clear goes past it too.
      (setq lispm-test--scripts `((tester ,(lispm-test--failure 500 "api_error" "Boom"))))
      (lispm-tell agent "three")
      (lispm-test--condition-id agent)
      (let ((old (lispm-agent-buffer agent)))
        (lispm-chat-clear agent "")
        (should-not (lispm-agent-condition agent))
        (should-not (eq (lispm-agent-buffer agent) old))))))

(ert-deftest lispm-test-condition-use-model-recorded ()
  "Another model needs naming, is recorded on the heading, and is kept on reopening."
  (lispm-test-with-conditions
    (let* ((lispm-backends (cons '(other :api anthropic :url "http://fake.invalid" :model "other-model")
                                 lispm-backends))
           (default-directory project)
           (agent (lispm-start)))
      (setq lispm-test--scripts
            `((assistant@project ,(lispm-test--failure 404 "not_found_error" "model")
                                 ,(lispm-test--msg "end_turn" (lispm-test--text "Hello.")))))
      (lispm-tell agent "hi")
      (let ((id (lispm-test--condition-id agent)))
        ;; Without a value, nothing happens.
        (should-error (lispm-restart agent id 'use-model) :type 'user-error)
        (should (equal (plist-get (lispm-agent-condition agent) :id) id))
        ;; Nor without a backend.
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "")))
          (should-error (lispm-choose-restart-named agent 'use-model) :type 'user-error))
        (should (lispm-agent-condition agent))
        (lispm-restart agent id 'use-model '(other . "bigger")))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (string-match-p ":RESTART: use-model\n:VALUE: (other \\. \"bigger\")\n"
                              (lispm-test--transcript agent)))
      (should (string-match-p "↻ Retry with another backend or model: other, bigger"
                              (mapconcat (lambda (i) (or (plist-get i :text) ""))
                                         (lispm-chat-items (lispm-agent-buffer agent)) "\n")))
      (let ((revived (lispm-resume-file (lispm-test--crash agent))))
        (should (eq (lispm-agent-backend revived) 'other))
        (should (equal (lispm-agent-model revived) "bigger"))))))

(ert-deftest lispm-test-condition-commands ()
  "Commands about a condition ask only what they need, and say when there is none."
  (lispm-test-with-conditions
    (let ((agent (lispm-defagent tester "Test agent." :root project)))
      (setq lispm-test--scripts `((tester ,(lispm-test--failure 500 "api_error" "Boom"))))
      (lispm-tell agent "hi")
      (lispm-test--condition-id agent)
      ;; Stopping at a condition asks for no reason.
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (error "Asked for a reason"))))
        (with-current-buffer (lispm-agent-buffer agent)
          (call-interactively #'lispm-deny)))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should-error (lispm-choose-restart-named agent 'retry) :type 'user-error))))

(ert-deftest lispm-test-condition-resumed ()
  "A condition saved when Emacs stopped is waited at again when the session is opened."
  (lispm-test-with-conditions
    (let* ((default-directory project)
           (agent (lispm-start)))
      (setq lispm-test--scripts
            `((assistant@project ,(lispm-test--failure 529 "overloaded_error" "Overloaded"))))
      (lispm-tell agent "hi")
      (lispm-test--condition-id agent)
      (let ((revived (lispm-resume-file (lispm-test--crash agent))))
        (should (eq (lispm-agent-state revived) 'waiting))
        (should (equal (plist-get (lispm-agent-condition revived) :id) "c1"))
        (should (eq (plist-get (lispm-agent-condition revived) :type) 'request-failed))
        (push `(assistant@project ,(lispm-test--msg "end_turn" (lispm-test--text "Back."))) lispm-test--scripts)
        (lispm-restart revived "c1" 'retry)
        (should (lispm-test--wait (lispm-test--idle-p revived)))
        (should (string-match-p "^\\*\\* Reply\nBack\\.$" (lispm-test--transcript revived)))))))

(ert-deftest lispm-test-condition-abort-command ()
  "Interrupting a turn that waits at a condition stops it there."
  (lispm-test-with-conditions
    (let ((agent (lispm-defagent tester "Test agent." :root project)))
      (setq lispm-test--scripts `((tester ,(lispm-test--failure 500 "api_error" "Boom"))))
      (lispm-tell agent "hi")
      (lispm-test--condition-id agent)
      (lispm-abort agent)
      (should (funcall (lispm-test--idle-p agent)))
      (should-not (lispm-agent-condition agent))
      (should (string-match-p "^\\* Note\nThe request failed (HTTP 500): api_error: Boom\nAborted by the user\\.\n\\* User\n\\'"
                              (lispm-test--transcript agent))))))

(ert-deftest lispm-test-condition-helper ()
  "A helper's condition waits for the user while its caller remains available."
  (lispm-test-with-conditions
    (lispm-defrole reviewer "Reviews changes.")
    (let ((boss (lispm-defagent boss :root project)))
      (setq lispm-test--scripts
            `((boss ,(lispm-test--msg "tool_use"
                                      (lispm-test--tool "t1" "ask_agent"
                                                        '((agent . "reviewer") (request . "Looks good?"))))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Review requested."))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "No review.")))
              (reviewer@project ,(lispm-test--failure 500 "api_error" "Boom"))))
      (lispm-tell boss "get a review")
      (should (lispm-test--wait (lambda () (lispm-get-agent 'reviewer@project t))))
      (let ((helper (lispm-get-agent 'reviewer@project)))
        (lispm-test--condition-id helper)
        (should (lispm-test--wait (lispm-test--idle-p boss)))
        (should-not (lispm-agent-waiting-on boss))
        (lispm-restart helper "c1" 'abort))
      (should (lispm-test--wait (lispm-test--idle-p boss)))
      (should (string-match-p "reviewer@project replied:\nThe request failed (HTTP 500): api_error: Boom"
                              (format "%S" (alist-get 'messages (car lispm-test--requests))))))))

(ert-deftest lispm-test-chat-condition ()
  "The chat asks how to go on; a number chooses; writing stops there and sends."
  (lispm-test-with-conditions
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent)))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--failure 529 "overloaded_error" "Overloaded")
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Hello."))
                      ,(lispm-test--failure 529 "overloaded_error" "Overloaded")
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Fine.")))))
      (lispm-test--chat-type chat "hi")
      (lispm-test--condition-id agent)
      (let ((text (lispm-test--chat-text chat)))
        (should (string-match-p "│ Request failed +│" text))
        (should (string-match-p "│   The request failed (HTTP 529): overloaded_error: Overloaded +│" text))
        (should (string-match-p "│   1\\. Retry the request +│\n│   2\\. Retry with another backend or model +│\n│   3\\. Stop here +│"
                                text)))
      (lispm-test--chat-key chat "M-1")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (let ((text (lispm-test--chat-text chat)))
        (should (string-match-p "⎿  The request failed (HTTP 529): overloaded_error: Overloaded\n +↻ Retry the request" text))
        (should (string-match-p "⏺ Hello\\." text))
        (should-not (string-match-p "How do you want to go on" text)))
      ;; Pressing RET with a draft while a condition waits keeps the draft
      ;; intact and refuses to silently abort recovery; M-3 stops explicitly.
      (lispm-test--chat-type chat "again")
      (lispm-test--condition-id agent)
      (with-current-buffer chat
        (lispm-chat-set-input "never mind")
        (should-error (lispm-chat-return) :type 'user-error)
        (should (equal (lispm-chat--input) "never mind")))
      (lispm-test--chat-key chat "M-3")
      (with-current-buffer chat
        (should (equal (lispm-chat--input) "never mind"))
        (lispm-chat-return))
      (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p agent))
                                                (string-match-p "Fine" (lispm-test--transcript agent))))))
      (should (string-match-p "^\\* User\nagain\n\\* Note\nThe request failed (HTTP 529): overloaded_error: Overloaded\n\\* User\nnever mind\n"
                              (lispm-test--transcript agent))))))

(ert-deftest lispm-test-placeholder ()
  "An empty input heading shows a hint, which is display only and goes once typing starts."
  (lispm-test-env
    (let* ((default-directory project)
           (agent (lispm-start)))
      (with-current-buffer (lispm-agent-buffer agent)
        (should (overlayp lispm--placeholder))
        (should (string-match-p "C-c RET to send" (overlay-get lispm--placeholder 'after-string)))
        (should (= (overlay-start lispm--placeholder) (1- (point-max))))
        (should-not (string-match-p "C-c RET" (buffer-string)))
        (goto-char (point-max))
        (insert "hi")
        (should-not lispm--placeholder)
        (delete-region (- (point-max) 2) (point-max))
        (should (overlayp lispm--placeholder))))))

(ert-deftest lispm-test-standing-agent ()
  "A standing agent keeps one conversation: it resumes it, even after its buffer closed."
  (lispm-test-env
    (let ((agent (lispm-defagent keeper "Keeps going." :root project)))
      (should (lispm-agent-standing agent))
      (setq lispm-test--scripts
            `((keeper ,(lispm-test--msg "end_turn" (lispm-test--text "one"))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "two")))))
      (lispm-tell agent "first")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (let ((file (buffer-file-name (lispm-agent-buffer agent))))
        (kill-buffer (lispm-agent-buffer agent))
        (should (memq agent (lispm-agents)))
        (lispm-tell agent "second")
        (should (lispm-test--wait (lispm-test--idle-p agent)))
        (should (equal (buffer-file-name (lispm-agent-buffer agent)) file))
        (should (= (length (alist-get 'messages (car lispm-test--requests))) 3))))))

(ert-deftest lispm-test-ask-role ()
  "Asking a role starts a helper in the caller's project, which retires after replying."
  (lispm-test-env
    (lispm-defrole reviewer "Reviews changes.")
    (let ((boss (lispm-defagent boss :root project)))
      (setq lispm-test--scripts
            `((boss ,(lispm-test--msg "tool_use"
                                      (lispm-test--tool "t1" "ask_agent"
                                                        '((agent . "reviewer") (request . "Looks good?"))))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Review requested."))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Approved.")))
              (reviewer@project ,(lispm-test--msg "end_turn" (lispm-test--text "Yes, ship it.")))))
      (lispm-tell boss "get a review")
      (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p boss))
                                                (= (length lispm-test--requests) 4)
                                                (null (cdr (lispm-agents)))))))
      (should (equal (mapcar #'lispm-agent-name (lispm-agents)) '(boss)))
      (should (string-match-p "reviewer@project replied:\nYes, ship it\\."
                              (lispm-test--transcript boss)))
      ;; The helper's session stays on record, under its caller's.
      (let ((session (seq-find (lambda (s) (equal (plist-get s :agent) "reviewer@project"))
                               (lispm-sessions))))
        (should session)
        (should (equal (plist-get session :parent) (lispm-agent-id boss)))))))

(ert-deftest lispm-test-helper-policy-bounded-by-caller ()
  "A helper may do no more than the agent that asked for it.
Its policy is the stricter of its role's and its caller's."
  (lispm-test-env
    (lispm-defrole coder "Writes code." :policy '((write . auto)))
    (let ((reviewer (lispm-defagent reviewer :root project :policy '((write . deny)))))
      (setq lispm-test--scripts
            `((reviewer ,(lispm-test--msg "tool_use"
                                          (lispm-test--tool "t1" "ask_agent"
                                                            '((agent . "coder") (request . "Write x.txt"))))
                        ,(lispm-test--msg "end_turn" (lispm-test--text "Request sent."))
                        ,(lispm-test--msg "end_turn" (lispm-test--text "Asked.")))
              (coder@project ,(lispm-test--msg "tool_use"
                                               (lispm-test--tool "c1" "write_file"
                                                                 '((why . "asked to") (path . "x.txt")
                                                                   (content . "written\n"))))
                             ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell reviewer "Get x.txt written")
      (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p reviewer))
                                                (= (length lispm-test--requests) 5)
                                                (null (cdr (lispm-agents)))))))
      (should-not (file-exists-p (expand-file-name "x.txt" project)))
      (let* ((helper-request (seq-find (lambda (body)
                                         (eq (lispm-test--agent-name body) 'coder@project))
                                       lispm-test--requests))
             (results (alist-get 'content (aref (alist-get 'messages helper-request) 2))))
        (should (string-match-p "Denied by policy" (alist-get 'content (aref results 0))))))))

(ert-deftest lispm-test-start-agent ()
  "start_agent starts agents that work on their own, bounded by their caller.
The caller waits for none of them, and they stay once they have replied."
  (lispm-test-env
    (lispm-defrole reviewer "Reviews changes." :policy '((write . auto)))
    (lispm-defrole writer "Writes docs." :policy '((write . auto)))
    (let ((boss (lispm-defagent boss :root project :policy '((write . ask)))))
      (setq lispm-test--scripts
            `((boss ,(lispm-test--msg "tool_use"
                                      (lispm-test--tool "t0" "search_tools" '((query . "select:start_agent"))))
                    ,(lispm-test--msg "tool_use"
                                      (lispm-test--tool "t1" "start_agent"
                                                        '((role . "reviewer") (request . "Review the parser.")))
                                      (lispm-test--tool "t2" "start_agent"
                                                        '((role . "writer") (request . "Document the parser."))))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Started both.")))
              (reviewer@project hang)
              (writer@project ,(lispm-test--msg "end_turn" (lispm-test--text "Documented.")))))
      (lispm-tell boss "get the parser reviewed and documented")
      ;; The caller's turn ends while the reviewer still works.
      (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p boss))
                                                (lispm-get-agent "writer@project" t)
                                                (funcall (lispm-test--idle-p (lispm-get-agent "writer@project")))))))
      (let ((reviewer (lispm-get-agent "reviewer@project"))
            (writer (lispm-get-agent "writer@project"))
            (results (let ((messages (alist-get 'messages
                                                (seq-find (lambda (body) (eq (lispm-test--agent-name body) 'boss))
                                                          lispm-test--requests))))
                       (alist-get 'content (aref messages (1- (length messages)))))))
        (should (eq (lispm-agent-state reviewer) 'requesting))
        (should (string-match-p "\\`Started reviewer@project (reviewer, in "
                                (alist-get 'content (aref results 0))))
        (should (string-match-p "\\`Started writer@project (writer, in "
                                (alist-get 'content (aref results 1))))
        ;; Each got its request from the caller, and its caller's ceiling,
        ;; and its session is listed under the caller's.
        (dolist (agent (list reviewer writer))
          (should (file-equal-p (lispm-agent-root agent) project))
          (should (string-match-p "Message from boss" (lispm-test--transcript agent)))
          (should (string-match-p "^#\\+lispm_ceiling: .*(write \\. ask)" (lispm-test--transcript agent)))
          (should (eq (lispm-policy-action agent 'write) 'ask))
          (should (equal (lispm-agent-parent agent) (lispm-agent-id boss)))
          (should (string-match-p (format "^#\\+lispm_parent: %s$" (regexp-quote (lispm-agent-id boss)))
                                  (lispm-test--transcript agent))))
        ;; The writer, which replied, stays.
        (accept-process-output nil 0.1)
        (should (memq writer (lispm-agents)))
        (should (buffer-live-p (lispm-agent-buffer writer)))))))

(ert-deftest lispm-test-start-agent-elsewhere ()
  "An agent started outside its caller's project waits for the user's approval.
It may do there what its caller may do in its own, so the call asks
whatever the policy says, even once the tool is allowed for good."
  (lispm-test-env
    (lispm-defrole reviewer "Reviews changes.")
    (let* ((other (file-name-as-directory (expand-file-name "../other" project)))
           (boss (lispm-defagent boss :root project :policy '((comm . auto))))
           (tool (lispm-get-tool "start_agent")))
      (make-directory other t)
      (make-directory (expand-file-name "sub" project) t)
      (should (eq (lispm-tool-action boss tool '((role . "reviewer") (request . "r"))) 'auto))
      (should (eq (lispm-tool-action boss tool '((role . "reviewer") (request . "r") (project . "sub"))) 'auto))
      (push "start_agent" (lispm-agent-allowed boss))
      (pcase-let ((`(,action ,reason) (lispm-tool-decision boss tool `((role . "reviewer") (request . "r")
                                                                        (project . ,other)))))
        (should (eq action 'ask))
        (should (string-match-p "outside the project of boss" reason)))
      ;; Neither a directory that is none nor a role that is none starts anything.
      (should (string-match-p "No directory" (car (lispm-test--call boss "start_agent"
                                                                     '((role . "reviewer") (request . "r")
                                                                       (project . "nowhere"))))))
      (should (string-match-p "No role named" (car (lispm-test--call boss "start_agent"
                                                                      '((role . "nobody") (request . "r"))))))
      (should (equal (lispm-agents) (list boss)))
      (setq lispm-test--scripts
            `((boss ,(lispm-test--msg "tool_use"
                                      (lispm-test--tool "t0" "search_tools" '((query . "select:start_agent"))))
                    ,(lispm-test--msg "tool_use"
                                      (lispm-test--tool "t1" "start_agent"
                                                        `((role . "reviewer") (request . "Review it.")
                                                          (project . ,other))))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Started.")))
              (reviewer@other ,(lispm-test--msg "end_turn" (lispm-test--text "Reviewed.")))))
      (lispm-tell boss "get the other project reviewed")
      (should (lispm-test--wait (lambda () (equal (lispm-test--asked boss) "start_agent"))))
      (should (equal (lispm-agents) (list boss)))
      (lispm-approve-for boss)
      (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p boss))
                                                (lispm-get-agent "reviewer@other" t)
                                                (funcall (lispm-test--idle-p (lispm-get-agent "reviewer@other")))))))
      (should (file-equal-p (lispm-agent-root (lispm-get-agent "reviewer@other")) other)))))

(provide 'lispm-tool-errors-test)
;;; lispm-tool-errors-test.el ends here
