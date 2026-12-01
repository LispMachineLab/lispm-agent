;;; lispm-hpma-monitor-test.el --- Tests for HPMA Phase 3 budgets, monitor, and escalate (#219)  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT tests verifying HPMA Phase 3 (#219):
;;   1. Persistent hierarchical token/cost ledgers (`usage.eld') surviving
;;      restarts and tracking delegated subagent trees via `:parent'.
;;   2. Pre-request `budget-exceeded' gating and `extend-budget' restart.
;;   3. Pure Period-1 & Period-2 trajectory loop detection and unattended
;;      `nudge' -> `abort' recovery before hitting `lispm-max-steps'.
;;   4. Unattended `lispm-every' timer stall circuit breaker and automatic
;;      resumption upon fresh activity.
;;   5. First-class `escalate' tool parking at `* WAITING Condition: Escalated',
;;      appearing in `lispm-agenda', surviving `lispm-test--crash-all', and
;;      delivering the chosen `answer' back as the tool result.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm)
(require 'lispm-test)

;;;; 1. Persistent hierarchical ledgers & subagent tree quotas

(defun lispm-hpma-monitor-test--settled-p (agent)
  "Return non-nil when AGENT has drained its inbox and returned to `idle'."
  (and (> (lispm-agent-turn agent) 0)
       (eq (lispm-agent-state agent) 'idle)
       (null (lispm-agent-entry agent))
       (null (lispm-agent-inbox agent))))

(ert-deftest lispm-hpma-monitor-test-budget-persistence-and-subagent-tree ()
  "Token and USD spend persists across restarts by project/role/system and helper tree."
  (lispm-test-env
    (lispm-defrole worker :description "Worker role for budget tests.")
    (let* ((lispm-budget-day-function (lambda () "2026-12-01"))
           (parent (lispm-defagent lead :role 'worker :root project))
           (child (lispm-start (lispm-get-role 'worker) project)))
      (lispm-set-parent child (lispm-agent-id parent))
      (setf (lispm-agent-turn parent) 1
            (lispm-agent-turn child) 1)
      (lispm-turns-record-usage
       parent '((input_tokens . 1000) (output_tokens . 500)
                (cache_read_input_tokens . 200)))
      (lispm-turns-record-usage
       child '((input_tokens . 600) (output_tokens . 400)))
      ;; Simulate Emacs restart: clear in-memory agents and query fresh agent in same project.
      (let ((child-id (lispm-agent-id child))
            (parent-id (lispm-agent-id parent)))
        (lispm-test--crash-all)
        (lispm-defrole worker :description "Worker role for budget tests.")
        (let* ((revived (lispm-defagent lead2 :role 'worker :root project))
               (helper2 (lispm-start (lispm-get-role 'worker) project)))
          (setf (lispm-agent-id helper2) child-id)
          (lispm-set-parent helper2 parent-id)
          (let ((proj-stats (lispm-budget-usage 'project revived "2026-12-01"))
                (role-stats (lispm-budget-usage 'role revived "2026-12-01"))
                (sys-stats (lispm-budget-usage 'system revived "2026-12-01"))
                (sub-stats (lispm-budget-usage 'subagent helper2 "2026-12-01")))
            (should (= (plist-get proj-stats :tokens) 2500))
            (should (= (plist-get proj-stats :cached) 200))
            (should (> (plist-get proj-stats :cost-usd) 0.0))
            (should (= (plist-get role-stats :tokens) 2500))
            (should (= (plist-get sys-stats :tokens) 2500))
            (should (= (plist-get sub-stats :tokens) 1000)))
          ;; Subagent ceiling blocks helper without blocking non-helper parent.
          (let ((lispm-budget-limits '(:subagent-tokens 900 :daily-project-tokens 5000)))
            (should (lispm-budget-exceeded-p (lispm-budget-check helper2)))
            (should (lispm-budget-ok-p (lispm-budget-check revived)))))))))

;;;; 2. Pre-request `budget-exceeded' gate & `extend-budget' restart

(ert-deftest lispm-hpma-monitor-test-budget-gate-and-extend-restart ()
  "Exceeding a daily quota parks at `budget-exceeded' before HTTP send; `extend-budget' resumes."
  (lispm-test-env
    (let* ((lispm-budget-day-function (lambda () "2026-12-01"))
           (lispm-budget-limits '(:daily-project-tokens 100))
           (agent (lispm-defagent spender :root project
                    :tools '(read_file)
                    :policy '((read . auto)))))
      (with-temp-file (expand-file-name "note.txt" project)
        (insert "hello budget\n"))
      (setq lispm-test--scripts
            `((spender
               ((role . "assistant")
                (content . ,(vector (lispm-test--tool "t1" "read_file" '((path . "note.txt")))))
                (stop_reason . "tool_use")
                (usage (input_tokens . 80) (output_tokens . 40)))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Finished within extended budget.")))))
      (lispm-tell agent "Read note.txt")
      (should (lispm-test--wait
               (lambda ()
                 (and (eq (lispm-agent-state agent) 'waiting)
                      (eq (plist-get (lispm-agent-condition agent) :type)
                          'budget-exceeded)))
               5))
      ;; Only 1 HTTP request was sent; the 2nd was gated BEFORE calling the API!
      (should (= (length lispm-test--requests) 1))
      (let ((cond-id (plist-get (lispm-agent-condition agent) :id)))
        (lispm-restart agent cond-id 'extend-budget 500)
        (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'idle)) 5))
        (should (= (length lispm-test--requests) 2))
        (should (equal (lispm-agent-last-reply agent)
                       "Finished within extended budget."))))))

;;;; 3. Pure loop analyzer & unattended `nudge' -> `abort' recovery

(ert-deftest lispm-hpma-monitor-test-pure-loop-detector ()
  "Pure analyzer detects Period-1 and Period-2 cycles and canonicalizes key order."
  ;; Canonical input hashing ignores alist key permutation.
  (should (equal (lispm-monitor-input-hash '((a . 1) (b . ((x . 2) (y . 3)))))
                 (lispm-monitor-input-hash '((b . ((y . 3) (x . 2))) (a . 1)))))
  (let ((h1 (lispm-monitor-input-hash '((path . "a.el"))))
        (h2 (lispm-monitor-input-hash '((path . "b.el"))))
        (h3 (lispm-monitor-input-hash '((path . "c.el")))))
    ;; Distinct arguments do not trigger Period-1.
    (should-not (lispm-monitor-detect-loop
                 `(("read_file" ,h1 nil) ("read_file" ,h2 nil) ("read_file" ,h3 nil)) 3))
    ;; Period-1 exact repeat.
    (let ((v1 (lispm-monitor-detect-loop
               `(("run_shell" ,h1 t) ("run_shell" ,h1 t) ("run_shell" ,h1 t)) 3)))
      (should (lispm-monitor-loop-verdict-p v1))
      (should (= (plist-get v1 :period) 1))
      (should (plist-get v1 :error-p)))
    ;; Period-2 alternating `A -> B -> A -> B -> A -> B'.
    (let ((v2 (lispm-monitor-detect-loop
               `(("edit_file" ,h1 nil) ("run_shell" ,h2 t)
                 ("edit_file" ,h1 nil) ("run_shell" ,h2 t)
                 ("edit_file" ,h1 nil) ("run_shell" ,h2 t))
               3)))
      (should (lispm-monitor-loop-verdict-p v2))
      (should (= (plist-get v2 :period) 2))
      (should (equal (plist-get v2 :tools) '("edit_file" "run_shell"))))))

(ert-deftest lispm-hpma-monitor-test-unattended-loop-nudge-then-abort ()
  "Unattended turn nudges once on `loop-detected' and aborts on second recurrence."
  (lispm-test-env
    (let* ((lispm-max-steps 30)
           (lispm-monitor-loop-threshold 3)
           (agent (lispm-defagent looper :root project
                    :tools '(read_file)
                    :policy '((read . auto)))))
      ;; Missing file causes `read_file' to error identically on each attempt.
      (setq lispm-test--scripts
            `((looper
               ,@(cl-loop for i from 1 to 10
                          collect (lispm-test--msg
                                   "tool_use"
                                   (lispm-test--tool
                                    (format "call-%d" i)
                                    "read_file"
                                    '((path . "nonexistent-loop.txt"))))))))
      ;; Start an unattended turn (:from marks it unattended).
      (lispm-tell agent "Inspect nonexistent-loop.txt" :from "coordinator")
      (should (lispm-test--wait
               (lambda () (lispm-hpma-monitor-test--settled-p agent)) 8))
      ;; 3 calls -> nudge -> 3 more calls -> abort = 6 requests total (well below max-steps 30!).
      (should (= (length lispm-test--requests) 6))
      (let ((transcript (with-current-buffer (lispm-agent-buffer agent)
                          (buffer-string))))
        (should (string-match-p "Loop monitor (" transcript))
        (should (string-match-p "Repeated identical failing tool call" transcript))))))

;;;; 4. Unattended `lispm-every' timer stall circuit breaker

(ert-deftest lispm-hpma-monitor-test-timer-stall-circuit-breaker-and-resume ()
  "Consecutive zero-progress `lispm-every' turns pause the timer until new activity."
  (lispm-test-env
    (let* ((lispm-monitor-stall-limit 3)
           (stalled-events nil)
           (lispm-monitor-stall-functions
            (list (lambda (ag name count)
                    (push (list (lispm-agent-name ag) name count) stalled-events))))
           (agent (lispm-defagent watcher :root project)))
      (lispm-every agent 3600 "Check queue" "hourly-poll")
      ;; Cancel the real 3600s timer from firing unexpectedly, keep trigger entry active.
      (setq lispm-test--scripts
            `((watcher
               ,(lispm-test--msg "end_turn" (lispm-test--text "Nothing to do 1."))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Nothing to do 2."))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Nothing to do 3."))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Handled user ping.")))))
      (dotimes (i 3)
        (let ((prev-turn (lispm-agent-turn agent)))
          (lispm-tell agent "Check queue" :event "hourly-poll")
          (should (lispm-test--wait
                   (lambda ()
                     (and (> (lispm-agent-turn agent) prev-turn)
                          (lispm-hpma-monitor-test--settled-p agent)))
                   5)))
        (ignore i))
      (let ((tr (car (lispm-agent-triggers agent))))
        (should (plist-get tr :stalled))
        (should (= (plist-get tr :stall-count) 3))
        (should-not (plist-get tr :timer))
        (should (equal stalled-events '((watcher "hourly-poll" 3)))))
      ;; Inspector surfaces `[paused]' on the stalled trigger.
      (let ((ext (cdr (assoc "Extensions" (lispm-inspect-sections agent 'full)))))
        (should (seq-some (lambda (line) (string-match-p "hourly-poll \\[paused\\]" line))
                          ext)))
      ;; Fresh user/peer activity automatically resumes the stalled timer.
      (let ((prev-turn (lispm-agent-turn agent)))
        (lispm-tell agent "New task arrived")
        (should (lispm-test--wait
                 (lambda ()
                   (and (> (lispm-agent-turn agent) prev-turn)
                        (lispm-hpma-monitor-test--settled-p agent)))
                 5)))
      (let ((tr (car (lispm-agent-triggers agent))))
        (should-not (plist-get tr :stalled))
        (should (timerp (plist-get tr :timer)))
        (should (= (lispm-monitor-stall-count agent "hourly-poll") 0))))))

;;;; 5. `escalate' tool, `lispm-agenda', crash survival, and `answer' restart

(ert-deftest lispm-hpma-monitor-test-escalate-survives-crash-and-delivers-answer ()
  "`escalate' parks at `WAITING Condition: Escalated', shows in agenda, survives crash, and answers."
  (lispm-test-env
    (let* ((lispm-save-sessions t)
           (agent (lispm-defagent deployer :root project
                    :tools '(escalate)
                    :policy '((read . auto)))))
      (setq lispm-test--scripts
            `((deployer
               ,(lispm-test--msg
                 "tool_use"
                 (lispm-test--tool
                  "esc-1" "escalate"
                  '((summary . "Drop legacy_id column in production?")
                    (options . ["Drop now" "Keep column and add view"])
                    (severity . "high")))))))
      ;; Even in an unattended worker turn, `escalate' parks instead of auto-aborting.
      (lispm-tell agent "Run migration" :from "supervisor")
      (should (lispm-test--wait
               (lambda ()
                 (and (eq (lispm-agent-state agent) 'waiting)
                      (eq (plist-get (lispm-agent-condition agent) :type) 'escalated)))
               5))
      (let ((file (buffer-file-name (lispm-agent-buffer agent))))
        (should (string-match-p "^\\* WAITING Condition: Escalated$"
                                (lispm-file-text file)))
        ;; Verify `lispm-agenda' surfaces the WAITING escalation heading.
        (save-window-excursion
          (lispm-agenda)
          (with-current-buffer "*Org Agenda*"
            (should (string-match-p "Condition: Escalated" (buffer-string))))
          (when (get-buffer "*Org Agenda*")
            (kill-buffer "*Org Agenda*")))
        ;; Simulate hard Emacs crash and resume session from disk.
        (lispm-test--crash-all)
        (setq lispm-test--scripts
              `((deployer
                 ,(lispm-test--msg
                   "end_turn"
                   (lispm-test--text "Kept column and created compatibility view.")))))
        (let* ((revived (lispm-resume-file file))
               (cond (lispm-agent-condition revived)))
          (should (eq (lispm-agent-state revived) 'waiting))
          (should (eq (plist-get cond :type) 'escalated))
          (should (equal (lispm-monitor-escalation-options cond)
                         '("Drop now" "Keep column and add view")))
          ;; Selecting `answer' delivers guidance into the `escalate' tool_result and resumes.
          (lispm-restart revived (plist-get cond :id) 'answer
                         "Keep column and add view")
          (should (lispm-test--wait
                   (lambda () (eq (lispm-agent-state revived) 'idle))
                   5))
          (should (equal (lispm-agent-last-reply revived)
                         "Kept column and created compatibility view."))
          (let* ((sent-req (car lispm-test--requests))
                 (msgs (append (alist-get 'messages sent-req) nil))
                 (last-user (car (last msgs)))
                 (blocks (append (alist-get 'content last-user) nil))
                 (tool-res (seq-find (lambda (b)
                                       (and (equal (alist-get 'type b) "tool_result")
                                            (equal (alist-get 'tool_use_id b) "esc-1")))
                                     blocks)))
            (should tool-res)
            (should (string-match-p "Human guidance: Keep column and add view"
                                    (alist-get 'content tool-res)))))))))

(ert-deftest lispm-hpma-monitor-test-scoped-persistent-allowance-and-multistep-escalate ()
  "Verify per-kind persistent budget allowances, productive tool names, and step-local escalate."
  (lispm-test-env
    ;; 1. Extending `:daily-project-tokens' persists across restarts without inflating `:turn-tokens'.
    (let* ((lispm-budget-day-function (lambda () "2026-12-01"))
           (lispm-budget-limits '(:turn-tokens 200 :daily-project-tokens 100))
           (ag (lispm-defagent q-agent :root project)))
      (setf (lispm-agent-turn ag) 1)
      (lispm-turns-record-usage ag '((input_tokens . 80) (output_tokens . 50)))
      ;; 130 tokens < 200 turn limit, >= 100 daily-project limit -> `:daily-project-tokens' exceeded.
      (should (eq (plist-get (lispm-budget-check ag) :kind) :daily-project-tokens))
      (lispm-budget-grant-allowance ag 1000)
      (should (lispm-budget-ok-p (lispm-budget-check ag)))
      ;; Adding 80 more tokens in the same turn (total 210 > 200) still trips `:turn-tokens'!
      (lispm-turns-record-usage ag '((input_tokens . 50) (output_tokens . 30)))
      (should (eq (plist-get (lispm-budget-check ag) :kind) :turn-tokens))
      ;; Simulate restart: daily-project allowance (1030 total ceiling) persisted in `usage.eld'!
      (lispm-test--crash-all)
      (let ((ag2 (lispm-defagent q-agent2 :root project))
            (lispm-budget-limits '(:daily-project-tokens 100)))
        (should (lispm-budget-ok-p (lispm-budget-check ag2)))))
    ;; 2. `escalate' concurrency is exclusive (`editor') and productive tool names match registry.
    (should (equal (lispm-tool-concurrency-spec (lispm-get-tool "escalate") nil) '(editor)))
    (dolist (tname '("eval_elisp" "workspace_enqueue_merge"))
      (should (member tname lispm-monitor--productive-tools))
      (should (lispm-get-tool tname)))
    ;; 3. Multi-step `escalate' followed by later `loop-detected -> escalate -> answer' preserves Step 1.
    (let* ((lispm-monitor-loop-threshold 2)
           (agent (lispm-defagent multi-esc :root project
                    :tools '(escalate read_file)
                    :policy '((read . auto)))))
      (setq lispm-test--scripts
            `((multi-esc
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "e1" "escalate"
                                                   '((summary . "Proceed with phase A?"))))
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "r1" "read_file" '((path . "missing.txt"))))
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "r2" "read_file" '((path . "missing.txt"))))
               ,(lispm-test--msg "end_turn"
                                 (lispm-test--text "Completed with second guidance.")))))
      (lispm-tell agent "Start workflow")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting)) 5))
      (lispm-restart agent (plist-get (lispm-agent-condition agent) :id)
                     'answer "First guidance approved")
      ;; Next two `read_file' steps trigger `loop-detected' (attended -> parks at `loop-detected').
      (should (lispm-test--wait
               (lambda ()
                 (and (eq (lispm-agent-state agent) 'waiting)
                      (eq (plist-get (lispm-agent-condition agent) :type) 'loop-detected)))
               5))
      (lispm-restart agent (plist-get (lispm-agent-condition agent) :id) 'escalate nil)
      (should (lispm-test--wait
               (lambda ()
                 (eq (plist-get (lispm-agent-condition agent) :type) 'escalated))
               5))
      (lispm-restart agent (plist-get (lispm-agent-condition agent) :id)
                     'answer "Second guidance: skip missing.txt")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'idle)) 5))
      (let ((transcript (with-current-buffer (lispm-agent-buffer agent) (buffer-string))))
        ;; Step 1's historical result was NOT overwritten by Step 3's answer!
        (should (string-search "Human guidance: First guidance approved" transcript))
        (should (string-search "Human guidance: Second guidance: skip missing.txt" transcript))))))

(provide 'lispm-hpma-monitor-test)
;;; lispm-hpma-monitor-test.el ends here
