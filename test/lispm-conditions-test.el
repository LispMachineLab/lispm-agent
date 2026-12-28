;;; lispm-conditions-test.el --- Tests for conditions, restarts, and compaction  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for conditions, restarts, and compaction.

;;; Code:

(require 'lispm-test-helpers)

(ert-deftest lispm-test-condition-retry ()
  "A failed request stops the turn at a condition, saved, never sent; retrying goes on."
  (lispm-test-with-conditions
    (let ((agent (lispm-defagent tester "Test agent." :root project))
          reply)
      (setq lispm-test--scripts
            `((tester ,(lispm-test--failure 529 "overloaded_error" "Overloaded")
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Hello.")))))
      (lispm-tell agent "hi" :callback (lambda (r) (setq reply r)))
      (let ((id (lispm-test--condition-id agent))
            (condition (lispm-agent-condition agent)))
        (should (equal id "c1"))
        (should (eq (lispm-agent-state agent) 'waiting))
        (should (eq (plist-get condition :type) 'request-failed))
        (should (equal (plist-get condition :restarts) '(retry use-model abort)))
        (let ((expected (concat "^\\* WAITING Condition: Request failed\n:PROPERTIES:\n"
                                ":CONDITION: request-failed\n:CONDITION_ID: c1\n"
                                ":RESTARTS: retry use-model abort\n:END:\n"
                                "The request failed (HTTP 529): overloaded_error: Overloaded\n\\'")))
          (should (string-match-p expected (lispm-test--transcript agent)))
          ;; Saved: Emacs stopping now would not lose it.
          (should (string-match-p expected (lispm-test--disk (buffer-file-name (lispm-agent-buffer agent))))))
        (should-not reply)
        (lispm-restart agent id 'retry))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal reply "Hello."))
      (should (string-match-p "^\\* DONE Condition: Request failed\n:PROPERTIES:\n\\(?:.*\n\\)*:RESTART: retry\n:END:\n"
                              (lispm-test--transcript agent)))
      ;; The retry sent what the failed request would have, and no condition.
      (should (= (length lispm-test--requests) 2))
      (should (equal (car lispm-test--requests) (cadr lispm-test--requests)))
      (should-not (string-match-p "Condition: " (format "%S" (car lispm-test--requests)))))))

(ert-deftest lispm-test-send-error-rolls-back-requesting-state ()
  "Synchronous errors during send clear the live region and leave `requesting'."
  (lispm-test-with-conditions
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (lispm-api-function (lambda (&rest _) (user-error "No API key configured"))))
      (lispm-tell agent "hi")
      (should (lispm-test--wait (lambda () (lispm-agent-condition agent))))
      (should (eq (lispm-agent-state agent) 'waiting))
      (should (eq (plist-get (lispm-agent-condition agent) :type) 'request-failed))
      (should-not (lispm-agent-process agent))
      (should-not (lispm-live-region (lispm-agent-buffer agent)))
      (lispm-restart agent (lispm-test--condition-id agent) 'abort)
      (should (lispm-test--wait (lispm-test--idle-p agent)))))
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (lispm-runtime-signal-function nil)
           (called nil)
           (lispm-api-function
            (lambda (&rest _)
              (setq called t)
              (user-error "Missing key"))))
      (lispm-tell agent "hi")
      (should (lispm-test--wait (lambda () called)))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should-not (lispm-live-region (lispm-agent-buffer agent))))))

(ert-deftest lispm-test-send-quit-rolls-back-requesting-state ()
  "A user quit (`C-g') during send restores `idle' and removes the live region."
  (lispm-test-with-conditions
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (reply nil)
           (lispm-api-function (lambda (&rest _) (signal 'quit nil))))
      (lispm-tell agent "hi" :callback (lambda (r) (setq reply r)))
      (should (lispm-test--wait (lambda () reply)))
      (should (eq (lispm-agent-state agent) 'idle))
      (should-not (lispm-agent-process agent))
      (should-not (lispm-live-region (lispm-agent-buffer agent)))
      (should (string-match-p "Interrupted" reply)))))

(ert-deftest lispm-test-on-done-error-recovers-requesting-state ()
  "Errors raised inside `:on-done' recover instead of stranding `requesting'."
  (lispm-test-with-conditions
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (lispm-api-function
            (lambda (_backend _request &rest args)
              (funcall (plist-get args :on-done)
                       `((role . "assistant")
                         (stop_reason . "tool_use")
                         (content . [((type . "tool_use")
                                      (id . "call-1")
                                      (name . "read_file")
                                      (input . ((path . "foo"))))])))
              nil)))
      (cl-letf (((symbol-function 'lispm-tool-decision)
                 (lambda (&rest _) (error "Policy check failed"))))
        (lispm-tell agent "hi")
        (should (lispm-test--wait (lambda () (lispm-agent-condition agent))))
        (should (eq (lispm-agent-state agent) 'waiting))
        (should (eq (plist-get (lispm-agent-condition agent) :type) 'request-failed))
        (should-not (lispm-live-region (lispm-agent-buffer agent)))
        (lispm-restart agent (lispm-test--condition-id agent) 'abort)
        (should (lispm-test--wait (lispm-test--idle-p agent)))))))

(ert-deftest lispm-test-condition-abort ()
  "Stopping at a condition ends the turn as a failed turn always ended."
  (lispm-test-with-conditions
    (let ((agent (lispm-defagent tester "Test agent." :root project))
          reply)
      (setq lispm-test--scripts `((tester ,(lispm-test--failure 500 "api_error" "Boom"))))
      (lispm-tell agent "hi" :callback (lambda (r) (setq reply r)))
      (lispm-restart agent (lispm-test--condition-id agent) 'abort)
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal reply "The request failed (HTTP 500): api_error: Boom"))
      (let ((text (lispm-test--transcript agent)))
        (should (string-match-p "^\\* User\nhi\n\\* Note\nThe request failed (HTTP 500): api_error: Boom\n\\* User\n\\'"
                                text))
        (should-not (string-match-p "Condition" text))))))

(ert-deftest lispm-test-condition-step-limit ()
  "At the step limit the turn waits; continuing gives it as many steps again."
  (lispm-test-with-conditions
    (with-temp-file (expand-file-name "a.txt" project) (insert "hello\n"))
    (let ((lispm-max-steps 1)
          (agent (lispm-defagent tester "Test agent." :root project))
          reply)
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "read_file" '((path . "a.txt"))))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell agent "read" :callback (lambda (r) (setq reply r)))
      (let ((id (lispm-test--condition-id agent)))
        (should (eq (plist-get (lispm-agent-condition agent) :type) 'step-limit))
        (should (equal (plist-get (lispm-agent-condition agent) :restarts) '(continue abort)))
        (should (equal (plist-get (lispm-agent-condition agent) :message)
                       "Stopped after 1 model requests (`lispm-max-steps')."))
        (should (= (length lispm-test--requests) 1))
        (lispm-restart agent id 'continue))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal reply "Done.")))))

(ert-deftest lispm-test-condition-use-model ()
  "Retrying with another model sends the request to it."
  (lispm-test-with-conditions
    (let ((lispm-backends (cons '(other :api anthropic :url "http://fake.invalid" :model "other-model")
                                lispm-backends))
          (agent (lispm-defagent tester "Test agent." :root project)))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--failure 404 "not_found_error" "model: test-model")
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Hello.")))))
      (lispm-tell agent "hi")
      (lispm-test--condition-id agent)
      ;; Asked for interactively: the backend, then the model, its default the backend's.
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "other"))
                ((symbol-function 'read-string) (lambda (_prompt _initial _history default) default)))
        (lispm-choose-restart-named agent 'use-model))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (eq (lispm-agent-backend agent) 'other))
      (should (equal (alist-get 'model (car lispm-test--requests)) "other-model")))))

(ert-deftest lispm-test-condition-org-and-review ()
  "In org a condition is settled like a call: by its TODO state, or with C-c C-y."
  (lispm-test-with-conditions
    (let ((agent (lispm-defagent tester "Test agent." :root project)))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--failure 529 "overloaded_error" "Overloaded")
                      ,(lispm-test--msg "end_turn" (lispm-test--text "First.")))))
      (lispm-tell agent "one")
      (lispm-test--condition-id agent)
      ;; DONE takes the default restart, retry.
      (with-current-buffer (lispm-agent-buffer agent)
        (goto-char (point-min))
        (re-search-forward "^\\* WAITING Condition")
        (org-todo "DONE"))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (string-match-p "^\\*\\* Reply\nFirst\\.$" (lispm-test--transcript agent)))
      (should (string-match-p "^\\* DONE Condition: Request failed\n\\(?:.*\n\\)*:RESTART: retry\n"
                              (lispm-test--transcript agent)))
      ;; DENIED stops there.
      (push `(tester ,(lispm-test--failure 529 "overloaded_error" "Overloaded")) lispm-test--scripts)
      (lispm-tell agent "two")
      (lispm-test--condition-id agent)
      (with-current-buffer (lispm-agent-buffer agent)
        (goto-char (point-min))
        (re-search-forward "^\\* WAITING Condition")
        (org-todo "DENIED"))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (string-match-p "^\\* User\ntwo\n\\* Note\nThe request failed" (lispm-test--transcript agent)))
      ;; C-c C-y offers the restarts.
      (push `(tester ,(lispm-test--failure 529 "overloaded_error" "Overloaded")
                     ,(lispm-test--msg "end_turn" (lispm-test--text "Third.")))
            lispm-test--scripts)
      (lispm-tell agent "three")
      (lispm-test--condition-id agent)
      (let (offered)
        (cl-letf (((symbol-function 'read-multiple-choice)
                   (lambda (_prompt choices &rest _)
                     (setq offered (mapcar #'cadr choices))
                     (car choices))))
          (with-current-buffer (lispm-agent-buffer agent) (lispm-review)))
        (should (equal offered '("retry" "use-model" "abort" "later"))))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (string-match-p "^\\*\\* Reply\nThird\\.$" (lispm-test--transcript agent))))))

(ert-deftest lispm-test-condition-handlers ()
  "A handler chooses a restart without asking, as often as it may, then the user does."
  (lispm-test-with-conditions
    (let* ((lispm-condition-handlers '((request-failed retry :after 0.05)))
           (agent (lispm-defagent tester "Test agent." :root project))
           (seen nil)
           (note (lambda (_agent c) (push (plist-get c :id) seen))))
      (add-hook 'lispm-condition-functions note)
      (unwind-protect
          (progn
            (setq lispm-test--scripts
                  `((tester ,(lispm-test--failure 529 "overloaded_error" "Overloaded")
                            ,(lispm-test--failure 529 "overloaded_error" "Overloaded")
                            ,(lispm-test--msg "end_turn" (lispm-test--text "Hello.")))))
            (lispm-tell agent "hi")
            ;; The first failure is retried by the handler; the second waits.
            (should (lispm-test--wait (lambda () (equal (plist-get (lispm-agent-condition agent) :id) "c2"))))
            (should (equal seen '("c2" "c1")))
            (should (string-match-p "^\\* DONE Condition: Request failed\n\\(?:.*\n\\)*:RESTART: retry"
                                    (lispm-test--transcript agent)))
            (sleep-for 0.1)
            (should (equal (plist-get (lispm-agent-condition agent) :id) "c2"))
            (lispm-restart agent "c2" 'retry)
            (should (lispm-test--wait (lispm-test--idle-p agent))))
        (remove-hook 'lispm-condition-functions note)))))

(ert-deftest lispm-test-condition-unattended ()
  "Turns nobody started from the keyboard go by their own handlers, and end."
  (lispm-test-with-conditions
    (lispm-defrole reviewer "Reviews changes.")
    (let ((lispm-unattended-condition-handlers
           '((request-failed retry :after 0.05 :times 1 :then abort)))
          (boss (lispm-defagent boss :root project)))
      (setq lispm-test--scripts
            `((boss ,(lispm-test--msg "tool_use"
                                      (lispm-test--tool "t1" "ask_agent"
                                                        '((agent . "reviewer") (request . "Looks good?"))))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Review requested."))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "No review.")))
              (reviewer@project ,(lispm-test--failure 529 "overloaded_error" "Overloaded")
                                ,(lispm-test--failure 529 "overloaded_error" "Overloaded"))))
      (lispm-tell boss "get a review")
      ;; The helper's failures are retried once, then its turn stops, and
      ;; the caller goes on with the failure.
      (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p boss))
                                                (null (cdr (lispm-agents)))))))
      (should (= (cl-count-if (lambda (b) (string-match-p "You are \"reviewer" (alist-get 'system b)))
                              lispm-test--requests)
                 2))
      (should (string-match-p "reviewer@project replied:\nThe request failed (HTTP 529)"
                              (format "%S" (alist-get 'messages (car lispm-test--requests)))))
      ;; The user's own turn waits for them, as before.
      (setq lispm-test--scripts `((boss ,(lispm-test--failure 529 "overloaded_error" "Overloaded"))))
      (lispm-tell boss "again")
      (lispm-test--condition-id boss)
      (sleep-for 0.1)
      (should (lispm-agent-condition boss)))))

(ert-deftest lispm-test-condition-cut-short ()
  "A response cut short by the output limit is asked for again with more room."
  (lispm-test-with-conditions
    (with-temp-file (expand-file-name "a.txt" project) (insert "hello\n"))
    (let ((agent (lispm-defagent tester "Test agent." :root project))
          reply)
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "max_tokens" (lispm-test--text "Partial")
                                        (lispm-test--tool "t1" "read_file" '((path . "a.txt"))))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Whole.")))))
      (lispm-tell agent "go" :callback (lambda (r) (setq reply r)))
      (let ((id (lispm-test--condition-id agent)))
        (should (eq (plist-get (lispm-agent-condition agent) :type) 'output-limit))
        (should (equal (plist-get (lispm-agent-condition agent) :restarts) '(retry-larger keep abort)))
        ;; Its call was not run.
        (should (string-match-p "^\\*\\* FAILED read_file" (lispm-test--transcript agent)))
        (lispm-restart agent id 'retry-larger))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal reply "Whole."))
      (let ((request (car lispm-test--requests)))
        (should (= (alist-get 'max_tokens request) (* 2 lispm-max-tokens)))
        ;; The cut response is no longer sent, and stays on record.
        (should-not (string-match-p "Partial" (format "%S" (alist-get 'messages request)))))
      (should (string-match-p "^\\* Assistant :ignore:\n\\*\\* Reply\nPartial" (lispm-test--transcript agent)))
      ;; The next turn has the usual limit again.
      (push `(tester ,(lispm-test--msg "end_turn" (lispm-test--text "Again."))) lispm-test--scripts)
      (lispm-tell agent "more")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (= (alist-get 'max_tokens (car lispm-test--requests)) lispm-max-tokens)))))

(ert-deftest lispm-test-condition-cut-short-kept ()
  "A response cut short can be kept, the model told to go on, or left as it is."
  (lispm-test-with-conditions
    (let ((agent (lispm-defagent tester "Test agent." :root project)))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "max_tokens" (lispm-test--text "Partial"))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Rest.")))))
      (lispm-tell agent "go")
      (lispm-restart agent (lispm-test--condition-id agent) 'keep)
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (let ((sent (format "%S" (alist-get 'messages (car lispm-test--requests)))))
        (should (string-match-p "Partial" sent))
        (should (string-match-p "\\[From LispM, for the user\\]\nYour last response was cut short" sent)))
      ;; The chat shows who said it.
      (should (string-match-p "^LispM Your last response was cut short"
                              (mapconcat (lambda (i) (concat (or (plist-get i :from) "") " "
                                                             (or (plist-get i :text) "")))
                                         (lispm-chat-items (lispm-agent-buffer agent)) "\n")))
      ;; Left as it is: the transcript a turn cut short always had.
      (setq lispm-test--scripts `((tester ,(lispm-test--msg "max_tokens" (lispm-test--text "Again")))))
      (lispm-tell agent "go on")
      (lispm-restart agent (lispm-test--condition-id agent) 'abort)
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (string-match-p "^\\* Assistant\n\\*\\* Reply\nAgain\n\\* Note\nThe response hit the output limit (`lispm-max-tokens').\n\\* User\n\\'"
                              (lispm-test--transcript agent))))))

(ert-deftest lispm-test-condition-refused ()
  "A refused response is asked for again; one with nothing in it drops nothing else."
  (lispm-test-with-conditions
    (let ((agent (lispm-defagent tester "Test agent." :root project))
          reply)
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "end_turn" (lispm-test--text "First."))
                      ,(lispm-test--msg "refusal")
                      ,(lispm-test--msg "refusal" (lispm-test--text "No."))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Fine.")))))
      (lispm-tell agent "one")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (lispm-tell agent "two" :callback (lambda (r) (setq reply r)))
      (lispm-test--condition-id agent)
      (should (eq (plist-get (lispm-agent-condition agent) :type) 'refused))
      (should (equal (plist-get (lispm-agent-condition agent) :message) "The model declined to continue."))
      (lispm-restart agent (plist-get (lispm-agent-condition agent) :id) 'retry)
      ;; The empty refusal left nothing to drop: the earlier response stays.
      (should (string-match-p "^\\* Assistant\n\\*\\* Reply\nFirst\\." (lispm-test--transcript agent)))
      (lispm-restart agent (lispm-test--condition-id agent) 'retry)
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal reply "Fine."))
      (should (string-match-p "^\\* Assistant :ignore:\n\\*\\* Reply\nNo\\." (lispm-test--transcript agent)))
      (should-not (string-match-p "\"No\\.\"" (format "%S" (alist-get 'messages (car lispm-test--requests))))))))

(ert-deftest lispm-test-condition-paused ()
  "A paused response goes on by itself, by default."
  (lispm-test-with-conditions
    (let ((lispm-condition-handlers (eval (car (get 'lispm-condition-handlers 'standard-value)) t))
          (agent (lispm-defagent tester "Test agent." :root project))
          reply)
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "pause_turn" (lispm-test--text "Working"))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell agent "go" :callback (lambda (r) (setq reply r)))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal reply "Done."))
      ;; The paused response went back as it was: nothing after it.
      (let ((messages (alist-get 'messages (car lispm-test--requests))))
        (should (equal (alist-get 'role (aref messages (1- (length messages)))) "assistant"))
        (should (string-match-p "Working" (format "%S" (aref messages (1- (length messages)))))))
      (should (string-match-p "^\\* DONE Condition: Response paused\n\\(?:.*\n\\)*:RESTART: continue\n"
                              (lispm-test--transcript agent))))))

(ert-deftest lispm-test-condition-context-full ()
  "A full context window is handed over in the middle of the turn, which goes on."
  (lispm-test-with-conditions
    (let* ((default-directory project)
           (agent (lispm-start))
           reply)
      (setq lispm-test--scripts
            `((assistant@project
               ,(lispm-test--msg "model_context_window_exceeded" (lispm-test--text "Long"))
               ,(lispm-test--msg "end_turn" (lispm-test--text "The summary."))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell agent "go" :callback (lambda (r) (setq reply r)))
      (let ((old (lispm-agent-buffer agent)))
        (should (eq (progn (lispm-test--condition-id agent) (plist-get (lispm-agent-condition agent) :type))
                    'context-full))
        (should (equal (plist-get (lispm-agent-condition agent) :restarts) '(compact abort)))
        (lispm-restart agent (plist-get (lispm-agent-condition agent) :id) 'compact)
        (should (lispm-test--wait (lispm-test--idle-p agent)))
        (should (equal reply "Done."))
        (should-not (eq (lispm-agent-buffer agent) old))
        ;; The summary was asked for without the response cut short.
        (should-not (string-match-p "Long" (format "%S" (alist-get 'messages (cadr lispm-test--requests)))))
        (let ((text (lispm-test--transcript agent)))
          ;; Told, as a handover between turns does first, to save what
          ;; should outlive the session.
          (should (string-match-p "^\\* Summary\nThe summary\\.\n\\* From LispM\nYour context filled up in the middle of this turn\\(?:.*\n\\)*\\* Assistant\n\\*\\* Reply\nDone\\.\n\\* User\n\\'" text)))))))

(ert-deftest lispm-test-condition-compaction-failed ()
  "A handover that fails waits; skipping it lets the input go on in the long session."
  (lispm-test-with-conditions
    (let ((lispm-compact-threshold 1)
          (lispm-compact-save-memory nil)
          (agent (lispm-defagent tester "Test agent." :root project))
          reply)
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "end_turn" (lispm-test--text "One."))
                      ,(lispm-test--failure 500 "api_error" "Boom")
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Two.")))))
      (lispm-tell agent "first")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (lispm-tell agent "second" :callback (lambda (r) (setq reply r)))
      (let ((id (lispm-test--condition-id agent)))
        (should (eq (plist-get (lispm-agent-condition agent) :type) 'compaction-failed))
        (should (equal (plist-get (lispm-agent-condition agent) :restarts) '(retry skip abort)))
        (should (equal (plist-get (lispm-agent-condition agent) :message)
                       "Compaction failed: api_error: Boom"))
        (lispm-restart agent id 'skip))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal reply "Two."))
      (should (string-match-p "^\\* DONE Condition: Compaction failed\n\\(?:.*\n\\)*:RESTART: skip\n:END:\nCompaction failed: api_error: Boom\n\\* User\nsecond\n"
                              (lispm-test--transcript agent))))))

(ert-deftest lispm-test-condition-compaction-retried ()
  "A failed handover is tried again; in the middle of a turn, the turn goes on after it."
  (lispm-test-with-conditions
    ;; Between turns: retried, it hands over, and the input goes on there.
    (let ((lispm-compact-threshold 1)
          (lispm-compact-save-memory nil)
          (agent (lispm-defagent tester "Test agent." :root project)))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "end_turn" (lispm-test--text "One."))
                      ,(lispm-test--failure 500 "api_error" "Boom")
                      ,(lispm-test--msg "end_turn" (lispm-test--text "The summary."))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Two.")))))
      (lispm-tell agent "first")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (lispm-tell agent "second")
      (lispm-restart agent (lispm-test--condition-id agent) 'retry)
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (string-match-p "^\\* Summary\nThe summary\\.\n\\* User\nsecond\n\\* Assistant\n\\*\\* Reply\nTwo\\."
                              (lispm-test--transcript agent))))
    ;; In the middle of a turn: the condition says so, and skipping it
    ;; goes on with the turn in the long session.
    (let* ((default-directory project)
           (agent (lispm-start))
           reply)
      (setq lispm-test--scripts
            `((assistant@project
               ,(lispm-test--msg "model_context_window_exceeded" (lispm-test--text "Long"))
               ,(lispm-test--failure 500 "api_error" "Boom")
               ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell agent "go" :callback (lambda (r) (setq reply r)))
      (lispm-restart agent (lispm-test--condition-id agent) 'compact)
      (should (lispm-test--wait (lambda () (eq (plist-get (lispm-agent-condition agent) :type)
                                               'compaction-failed))))
      (should (plist-get (lispm-agent-condition agent) :resume))
      (should (string-match-p ":RESUME: t\n" (lispm-test--transcript agent)))
      (lispm-restart agent (plist-get (lispm-agent-condition agent) :id) 'skip)
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal reply "Done.")))))

(ert-deftest lispm-test-condition-raised-limit-refused ()
  "A raised output limit the server refuses goes back, so that retrying can work."
  (lispm-test-with-conditions
    (let ((agent (lispm-defagent tester "Test agent." :root project))
          reply)
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "max_tokens" (lispm-test--text "Partial"))
                      ,(lispm-test--failure 400 "invalid_request_error" "max_tokens: too large")
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Whole.")))))
      (lispm-tell agent "go" :callback (lambda (r) (setq reply r)))
      (lispm-restart agent (lispm-test--condition-id agent) 'retry-larger)
      (should (lispm-test--wait (lambda () (eq (plist-get (lispm-agent-condition agent) :type)
                                               'request-failed))))
      (should (string-match-p (format "The output limit raised to %d for this turn is back to %d\\."
                                      (* 2 lispm-max-tokens) lispm-max-tokens)
                              (plist-get (lispm-agent-condition agent) :message)))
      (lispm-restart agent (plist-get (lispm-agent-condition agent) :id) 'retry)
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal reply "Whole."))
      (should (= (alist-get 'max_tokens (car lispm-test--requests)) lispm-max-tokens))
      ;; The chat says the cut response was there.
      (should (string-match-p "Left out of the conversation: Partial"
                              (mapconcat (lambda (i) (or (plist-get i :text) ""))
                                         (lispm-chat-items (lispm-agent-buffer agent)) "\n"))))))

(ert-deftest lispm-test-condition-compaction-stopped ()
  "Stopping at a failed handover drops the input waiting for it; nothing ends a turn."
  (lispm-test-with-conditions
    (let ((lispm-compact-threshold 1)
          (lispm-compact-save-memory nil)
          (agent (lispm-defagent tester "Test agent." :root project))
          told)
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "end_turn" (lispm-test--text "One."))
                      ,(lispm-test--failure 500 "api_error" "Boom")
                      ,(lispm-test--failure 500 "api_error" "Boom again"))))
      (lispm-tell agent "first")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      ;; Denied in org: the input is dropped, its sender told.
      (lispm-tell agent "second" :callback (lambda (r) (setq told r)))
      (lispm-test--condition-id agent)
      (should (eq (lispm-stop-restart (lispm-agent-condition agent)) 'abort))
      (with-current-buffer (lispm-agent-buffer agent)
        (goto-char (point-min))
        (re-search-forward "^\\* WAITING Condition")
        (org-todo "DENIED"))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (string-match-p "stopped before handling this: Compaction failed: api_error: Boom" told))
      (let ((text (lispm-test--transcript agent)))
        (should-not (string-match-p "second" text))
        (should-not (string-match-p "^\\* Note" text))
        (should (string-match-p "^\\* Event: compaction\nCompaction failed: api_error: Boom\n\\* User\n\\'" text)))
      ;; Interrupted: no turn is ended either.
      (lispm-tell agent "third")
      (lispm-test--condition-id agent)
      (lispm-abort agent)
      (should (funcall (lispm-test--idle-p agent)))
      (let ((text (lispm-test--transcript agent)))
        (should-not (string-match-p "^\\* Note" text))
        (should (string-match-p "^\\* Event: stopped\nCompaction failed: api_error: Boom again\nAborted by the user\\.\n\\* User\n\\'"
                                text))))))

(ert-deftest lispm-test-condition-unattended-cut-short ()
  "Unattended, a response cut short is asked for again once, larger, then the turn stops."
  (lispm-test-with-conditions
    (let ((lispm-unattended-condition-handlers
           (eval (car (get 'lispm-unattended-condition-handlers 'standard-value)) t))
          (agent (lispm-defagent tester "Test agent." :root project)))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "max_tokens" (lispm-test--text "Cut"))
                      ,(lispm-test--msg "max_tokens" (lispm-test--text "Cut again")))))
      (lispm-tell agent "Look at your tasks." :event "every hour")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (= (length lispm-test--requests) 2))
      (should (string-match-p "\\* Note\nThe response hit the output limit" (lispm-test--transcript agent))))))

(ert-deftest lispm-test-eval-backtrace ()
  "An error in evaluated Lisp comes back with the backtrace of that code alone."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project)))
      (pcase-let ((`(,text . ,errorp)
                   (lispm-test--call agent "eval_elisp"
                                     '((code . "(defun lispm-test-f (x) (car x)) (defun lispm-test-g () (lispm-test-f 3)) (lispm-test-g)")))))
        (should errorp)
        (should (equal text (concat "Wrong type argument: listp, 3\n\nBacktrace, innermost call first:\n"
                                    "  (car 3)\n  (lispm-test-f 3)\n  (lispm-test-g)"))))
      ;; An error the code handles itself is not one, and is not printed.
      (let ((print (symbol-function 'lispm-tools-backtrace-text))
            (printed 0))
        (cl-letf (((symbol-function 'lispm-tools-backtrace-text)
                   (lambda (frames) (cl-incf printed) (funcall print frames))))
          (should (equal (lispm-test--call agent "eval_elisp"
                                           '((code . "(dotimes (_ 50) (ignore-errors (car 3))) (condition-case nil (car 3) (error 'caught))")))
                         '("=> caught" . nil))))
        (should (= printed 0)))
      ;; Past 20 frames, the rest is left out.
      (let ((text (car (lispm-test--call agent "eval_elisp"
                                         '((code . "(defun lispm-test-r (n) (if (= n 0) (car 3) (lispm-test-r (1- n)))) (lispm-test-r 30)"))))))
        (should (string-match "Backtrace, innermost call first:\n" text))
        (let ((lines (split-string (substring text (match-end 0)) "\n")))
          (should (= (length lines) 21))
          (should (equal (car lines) "  (car 3)"))
          (should (equal (car (last lines)) "  ..."))))
      ;; Turned off, an error comes back as it is.
      (let ((lispm-eval-backtrace nil))
        (should (equal (lispm-test--call agent "eval_elisp" '((code . "(lispm-test-g)")))
                       '("Wrong type argument: listp, 3" . t)))))))

(ert-deftest lispm-test-compaction-skip-inbox-non-destructive ()
  "Skipping compaction updates the queued inbox head without mutating caller-held cells."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (orig-entry (list :id "e1" :text "hello"))
           (orig-tail (list (list :id "e2" :text "later")))
           (orig-inbox (cons orig-entry orig-tail))
           (captured nil))
      (setf (lispm-agent-inbox agent) orig-inbox)
      (cl-letf (((symbol-function 'lispm-turns-drain-inbox)
                 (lambda (a) (setq captured (lispm-agent-inbox a)))))
        (lispm--restart-compaction-skip agent '(:resume nil) nil))
      (should-not (plist-get orig-entry :no-compact))
      (should (eq (car orig-inbox) orig-entry))
      (should-not (eq captured orig-inbox))
      (should-not (eq (car captured) orig-entry))
      (should (eq (plist-get (car captured) :no-compact) t))
      (should (equal (plist-get (car captured) :id) "e1"))
      (should (eq (cdr captured) orig-tail)))))

(ert-deftest lispm-test-tell-coalesce-inbox-non-destructive ()
  "Coalescing an inbox event replaces the entry without mutating the prior plist or spine."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project)))
      (cl-letf (((symbol-function 'run-at-time) #'ignore))
        (lispm-tell agent "first" :event "tick" :source 'alpha)
        (let* ((orig-inbox (lispm-agent-inbox agent))
               (orig-entry (car orig-inbox)))
          (lispm-tell agent "second" :event "tick" :source 'beta)
          (let* ((new-inbox (lispm-agent-inbox agent))
                 (new-entry (car new-inbox)))
            (should (equal (plist-get orig-entry :text) "first"))
            (should (eq (plist-get orig-entry :source) 'alpha))
            (should (eq (car orig-inbox) orig-entry))
            (should-not (eq new-inbox orig-inbox))
            (should-not (eq new-entry orig-entry))
            (should (= (length new-inbox) 1))
            (should (equal (plist-get new-entry :text) "second"))
            (should (eq (plist-get new-entry :source) 'beta))))))))

(provide 'lispm-conditions-test)
;;; lispm-conditions-test.el ends here
