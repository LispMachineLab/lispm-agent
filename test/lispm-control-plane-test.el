;;; lispm-control-plane-test.el --- Tests for Phase 3 control protocol & Effect Host -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-test)
(require 'lispm-control-protocol)
(require 'lispm-control-plane)

(defun lispm-control-plane-test--pump-until (pred &optional timeout-sec)
  "Accept process/timer events until PRED returns non-nil, up to TIMEOUT-SEC."
  (let ((deadline (+ (float-time) (or timeout-sec 3))))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (funcall pred)))

(ert-deftest lispm-control-protocol-wire-safety-and-frames ()
  "Verify typed RPC frame construction, wire safety, and parsing."
  (should (lispm-control-protocol-wire-safe-p '(agent-start "s1" (:dialect :anthropic :max-steps 8))))
  (should-not (lispm-control-protocol-wire-safe-p '(agent-start "s1" (:bad 1.5))))
  (should-not (lispm-control-protocol-wire-safe-p '(agent-start "s1" (:dotted . "pair"))))
  (should-error (lispm-control-protocol-agent-start "s1" '(:bad-float 1.2))
                :type 'lispm-control-protocol-error)
  (let ((parsed (lispm-control-protocol-parse-frame
                 '(editor-effect-request "s1" 7 :edit-buffer
                                         (:call-id "c1" :tool "edit_buffer" :input-json "{}")
                                         :timeout 15))))
    (should (eq (plist-get parsed :frame) 'editor-effect-request))
    (should (equal (plist-get parsed :session) "s1"))
    (should (= (plist-get parsed :effect-id) 7))
    (should (eq (plist-get parsed :kind) :edit-buffer))
    (should (= (plist-get parsed :timeout) 15)))
  (should-error (lispm-control-protocol-parse-frame '(bogus-frame 1 2))
                :type 'lispm-control-protocol-error))

(ert-deftest lispm-control-protocol-decode-llm-result-parity ()
  "Verify kernel `:llm-stream' results adapt into canonical Messages shape."
  (let* ((res (list :ok t :status 200 :stop-reason "tool_use"
                    :usage (list :input-tokens 40 :output-tokens 12
                                 :cache-read-input-tokens 5)
                    :invalid '("bad_1")
                    :blocks (list (list :type :thinking :thinking "ponder" :ephemeral t)
                                  (list :type :text :text "Checking ")
                                  (list :type :tool-use :id "tu_1" :name "eval_elisp"
                                        :input-json "{\"code\":\"(+ 1 2)\"}")
                                  (list :type :tool-use :id "bad_2" :name "read_file"
                                        :input-json "{corrupt"))))
         (decoded (lispm-control-protocol-decode-llm-result res))
         (msg (plist-get decoded :message))
         (content (alist-get 'content msg)))
    (should (eq t (plist-get decoded :ok)))
    (should (equal "tool_use" (alist-get 'stop_reason msg)))
    (should (= 40 (alist-get 'input_tokens (alist-get 'usage msg))))
    (should (= 12 (alist-get 'output_tokens (alist-get 'usage msg))))
    (should (= 5 (alist-get 'cache_read_input_tokens (alist-get 'usage msg))))
    (should (member "bad_1" (alist-get 'lispm-invalid msg)))
    (should (member "bad_2" (alist-get 'lispm-invalid msg)))
    (should (= 4 (length content)))
    (should (eq t (alist-get 'ephemeral (aref content 0))))
    (should (equal "(+ 1 2)" (alist-get 'code (alist-get 'input (aref content 2))))))
  (let ((err (lispm-control-protocol-decode-llm-result
              (list :ok nil :status 429 :type "rate_limit_error" :message "slow"))))
    (should-not (plist-get err :ok))
    (should (equal '(:status 429 :type "rate_limit_error" :message "slow")
                   (plist-get err :error)))))

(ert-deftest lispm-control-protocol-tool-host-classification ()
  "Verify editor vs kernel host boundary respects buffers, TRAMP, and policies."
  (dolist (ed '("read_buffer" "list_buffers" "edit_buffer" "edit_file" "write_file" "eval_elisp"))
    (should (eq 'editor (lispm-control-protocol-tool-host ed))))
  (dolist (kn '("run_shell" "search_files" "workspace_cmd" "read_file"))
    (should (eq 'kernel (lispm-control-protocol-tool-host kn))))
  ;; TRAMP / unsaved buffer forces `read_file' to Emacs editor host.
  (should (eq 'editor (lispm-control-protocol-tool-host
                       "read_file" '(:path "/ssh:box:/tmp/a.txt"))))
  (should (eq 'editor (lispm-control-protocol-tool-host
                       "read_file" '(:unsaved-buffer-p t))))
  ;; Policy override flips host cleanly.
  (should (eq 'kernel (lispm-control-protocol-tool-host
                       "custom_tool" '(:policies (:kernel ("custom_tool")))))))

(ert-deftest lispm-control-plane-editor-effects-roundtrip ()
  "Verify `read_buffer', `edit_buffer', and `eval_elisp' execute cleanly on host."
  (lispm-test-env
    (unwind-protect
        (let* ((lispm-control-plane-mode 'kernel)
               (sent nil)
               (lispm-control-plane-send-function (lambda (_rt form) (push form sent)))
               (buf (get-buffer-create " *cp-test-buf*"))
               (agent (lispm-defagent tester :root project)))
          (with-current-buffer buf
            (erase-buffer)
            (insert "line-one\nline-two\n"))
          (unwind-protect
              (progn
                (lispm-control-plane-register-agent agent :dialect :anthropic)
                ;; 1. read_buffer
                (lispm-control-plane-handle-frame
                 nil
                 `(editor-effect-request
                   ,(lispm-agent-id agent) 101 :read-buffer
                   (:call-id "c1" :tool "read_buffer"
                             :input-json ,(json-serialize '((buffer . " *cp-test-buf*"))))
                   :timeout 10))
                (let ((r1 (car sent)))
                  (should (eq (car r1) 'agent-effect-reply))
                  (should (= (nth 2 r1) 101))
                  (should (eq (nth 3 r1) :ok))
                  (should (string-search "line-two" (nth 4 r1))))
                ;; 2. edit_buffer
                (lispm-control-plane-handle-frame
                 nil
                 `(editor-effect-request
                   ,(lispm-agent-id agent) 102 :edit-buffer
                   (:call-id "c2" :tool "edit_buffer"
                             :input-json ,(json-serialize '((buffer . " *cp-test-buf*")
                                                            (old_text . "line-two")
                                                            (new_text . "line-TWO"))))
                   :timeout 10))
                (let ((r2 (car sent)))
                  (should (eq (nth 3 r2) :ok))
                  (should (string-search "line-TWO" (with-current-buffer buf (buffer-string)))))
                ;; 3. eval_elisp
                (lispm-control-plane-handle-frame
                 nil
                 `(editor-effect-request
                   ,(lispm-agent-id agent) 103 :eval-elisp
                   (:call-id "c3" :tool "eval_elisp"
                             :input-json ,(json-serialize '((code . "(+ 20 22)"))))
                   :timeout 10))
                (let ((r3 (car sent)))
                  (should (eq (nth 3 r3) :ok))
                  (should (string-search "42" (nth 4 r3)))))
            (kill-buffer buf)))
      (lispm-control-plane-reset))))

(ert-deftest lispm-control-plane-effect-cancel-timeout-and-approvals ()
  "Verify effect cancellation, timeout, approval round-trip, and viewport dedup."
  (lispm-test-env
    (unwind-protect
        (let* ((lispm-control-plane-mode 'kernel)
               (sent nil)
               (lispm-control-plane-send-function (lambda (_rt form) (push form sent)))
               (asked nil)
               (lispm-control-plane-approval-function
                (lambda (_agent call-id tool _input reasons _sess)
                  (push (list call-id tool reasons) asked)))
               (agent (lispm-defagent tester :root project)))
          (lispm-control-plane-register-agent agent :dialect :anthropic)
          ;; Approval round-trip via `lispm-control-plane-resolve-approval' and `lispm-resolve'
          (lispm-control-plane-handle-frame
           nil
           `(approval-request ,(lispm-agent-id agent) "call_ap" "edit_buffer" "{}" ("needs ok")))
          (should (equal '("call_ap" "edit_buffer" ("needs ok")) (car asked)))
          (lispm-control-plane-resolve-approval agent "call_ap" 'approve)
          (should (equal `(agent-approval-decision ,(lispm-agent-id agent) "call_ap" :approve)
                         (car sent)))
          ;; Async effect cancelled cleanly: `agent-cancel' is emitted without
          ;; sending premature `:cancelled' effect replies that would advance turn.
          (setq sent nil)
          (lispm-control-plane-handle-frame
           nil
           `(editor-effect-request
             ,(lispm-agent-id agent) 201 :eval-elisp
             (:call-id "c_async" :tool "eval_elisp"
                       :input-json ,(json-serialize
                                     '((code . "(lispm-async (lambda (_res) nil))"))))
             :timeout 5))
          (lispm-control-plane-cancel agent)
          (should (equal `((agent-cancel ,(lispm-agent-id agent))) sent))
          (should-not (cl-some (lambda (f) (eq (car f) 'agent-effect-reply)) sent))
          ;; Async effect timing out on host
          (setq sent nil)
          (lispm-control-plane-handle-frame
           nil
           `(editor-effect-request
             ,(lispm-agent-id agent) 202 :eval-elisp
             (:call-id "c_to" :tool "eval_elisp"
                       :input-json ,(json-serialize
                                     '((code . "(lispm-async (lambda (_res) nil))"))))
             :timeout 0.08))
          (should (lispm-control-plane-test--pump-until
                   (lambda ()
                     (cl-some (lambda (f)
                                (and (eq (car f) 'agent-effect-reply)
                                     (= (nth 2 f) 202)
                                     (eq (nth 3 f) :error)))
                              sent))
                   2))
          ;; Viewport subscription deduplicates identical states
          (setq sent nil)
          (should-not (lispm-control-plane-set-viewport agent t))
          (should (lispm-control-plane-set-viewport agent nil))
          (should-not (lispm-control-plane-set-viewport agent nil))
          (should (equal `((agent-viewport-subscribe ,(lispm-agent-id agent) :hidden)) sent)))
      (lispm-control-plane-reset))))

(ert-deftest lispm-control-plane-resync-and-elisp-fallback ()
  "Verify resync restores state/stream without dupes and Elisp fallback works."
  (lispm-test-env
    (unwind-protect
        (let* ((lispm-control-plane-mode 'kernel)
               (sent nil)
               (lispm-control-plane-send-function (lambda (_rt form) (push form sent)))
               (agent (lispm-defagent tester :root project))
               (sess (lispm-control-plane-register-agent agent)))
          ;; Apply initial delta at seq 1
          (lispm-control-plane-handle-frame
           nil
           `(turn-event ,(lispm-agent-id agent)
                        (:seq 1 :turn-id "t1" :step 1 :type :turn-started)))
          (lispm-control-plane-handle-frame
           nil
           `(turn-event ,(lispm-agent-id agent)
                        (:seq 2 :turn-id "t1" :step 1 :type :delta :kind :text :text "part1")))
          (let ((done-snap nil))
            (lispm-control-plane-resync agent (lambda (_s snap) (setq done-snap snap)))
            (should (equal `(agent-resync ,(lispm-agent-id agent) :since-seq 2) (car sent)))
            ;; Simulate snapshot re-delivering seq 2 (must dedup!) plus seq 3 & seq 4
            (lispm-control-plane-handle-frame
             nil
             `(agent-snapshot
               ,(lispm-agent-id agent)
               (:session ,(lispm-agent-id agent)
                         :state :idle
                         :turn-id nil
                         :step 1
                         :event-seq 4
                         :stream (:text "part1part2" :thinking "" :tools nil)
                         :pending-approvals nil
                         :completed-tools ((:turn-id "t1" :step 1 :call-id "k1" :tool "run_shell" :result "ok"))
                         :completed-turns ((:turn-id "t1" :step 1 :status :done :text "part1part2"))
                         :events ((:seq 2 :turn-id "t1" :step 1 :type :delta :kind :text :text "part1")
                                  (:seq 3 :turn-id "t1" :step 1 :type :tool-result :call-id "k1" :tool "run_shell" :result "ok")
                                  (:seq 4 :turn-id "t1" :step 1 :type :turn-done :text "part1part2")))))
            (should done-snap)
            (should (= 1 (length (lispm-control-session-tool-results sess))))
            (should (= 1 (length (lispm-control-session-turn-results sess))))
            (should (string= "part1part2" (lispm-control-session-stream-text sess))))
          ;; Now verify pure-Elisp fallback when mode is `elisp' or kernel unavailable
          (let ((lispm-control-plane-mode 'elisp)
                (lispm-control-plane-send-function nil)
                (told nil))
            (cl-letf (((symbol-function 'lispm-tell)
                       (lambda (ag text &rest _) (setq told (list ag text)))))
              (should (eq 'elisp (lispm-control-plane-start-turn agent "hello fallback")))
              (should (equal (list agent "hello fallback") told)))))
      (lispm-control-plane-reset))))

(ert-deftest lispm-control-plane-turns-transcript-and-approval-bridge ()
  "Verify `lispm-turns' integration writes Org transcript and bridges `lispm-resolve'."
  (lispm-test-env
    (unwind-protect
        (let* ((lispm-backends '((test :api anthropic :url "http://fake.invalid"
                                       :key "sk-test" :model "test-model")))
               (lispm-backend 'test)
               (lispm-control-plane-mode 'kernel)
               (sent nil)
               (lispm-control-plane-send-function (lambda (_rt form) (push form sent)))
               (lispm-api-function #'lispm-api-stream)
               (agent (lispm-defagent tester :root project :policy '((shell . ask))))
               (reply nil)
               (run-count 0))
          (cl-letf (((symbol-function 'lispm-turns-run-tool)
                     (lambda (&rest _) (cl-incf run-count))))
            (lispm-tell agent "check workspace" :callback (lambda (ans) (setq reply ans)))
            (should (lispm-test--wait
                     (lambda () (cl-some (lambda (f) (eq (car f) 'agent-turn)) sent))))
            (let ((turn-cmd (cl-find-if (lambda (f) (eq (car f) 'agent-turn)) sent)))
              (should turn-cmd)
              (should (string= (nth 1 turn-cmd) (lispm-agent-id agent))))
            (let ((sid (lispm-agent-id agent))
                  (sess (lispm-control-plane-session agent nil)))
              (should (lispm-control-session-turns-owned sess))
              ;; Step 1 response with run_shell call
              (lispm-control-plane-handle-frame
               nil
               `(turn-event ,sid
                            (:seq 1 :epoch 10 :turn-id "t1" :step 1 :type :turn-started)))
              (lispm-control-plane-handle-frame
               nil
               `(turn-event ,sid
                            (:seq 2 :epoch 10 :turn-id "t1" :step 1 :type :step-response
                                  :stop-reason "tool_use"
                                  :usage (:input-tokens 15 :output-tokens 6)
                                  :blocks ((:type :text :text "Let me check.")
                                           (:type :tool-use :id "c_sh" :name "run_shell"
                                                  :input-json "{\"command\":\"rm -rf tmp\"}")))))
              ;; Approval request registers `:kernel-approval' without running local tool
              (lispm-control-plane-handle-frame
               nil
               `(approval-request ,sid "c_sh" "run_shell" "{\"command\":\"rm -rf tmp\"}"
                                  ("Needs shell confirmation")))
              (should (equal '("c_sh") (lispm-waiting-calls agent)))
              (lispm-approve-for agent "c_sh")
              (should (= 0 run-count))
              (should (cl-some (lambda (f)
                                 (and (eq (car f) 'agent-approval-decision)
                                      (equal (nth 2 f) "c_sh")
                                      (eq (nth 3 f) :approve)))
                               sent))
              ;; Kernel finishes tool and final step
              (lispm-control-plane-handle-frame
               nil
               `(turn-event ,sid
                            (:seq 3 :epoch 10 :turn-id "t1" :step 1 :type :tool-result
                                  :call-id "c_sh" :tool "run_shell" :is-error nil :result "clean")))
              (lispm-control-plane-handle-frame
               nil
               `(turn-event ,sid
                            (:seq 4 :epoch 10 :turn-id "t1" :step 2 :type :step-response
                                  :stop-reason "end_turn"
                                  :usage (:input-tokens 20 :output-tokens 8)
                                  :blocks ((:type :text :text "All clear.")))))
              (lispm-control-plane-handle-frame
               nil
               `(turn-event ,sid
                            (:seq 5 :epoch 10 :turn-id "t1" :step 2 :type :turn-done
                                  :stop-reason "end_turn" :text "All clear.")))
              (should (equal "All clear." reply))
              (should (funcall (lispm-test--idle-p agent)))
              (let ((transcript (lispm-test--transcript agent)))
                (should (string-match-p "Let me check\\." transcript))
                (should (string-match-p "\\*\\* DONE run_shell" transcript))
                (should (string-match-p "clean" transcript))
                (should (string-match-p "All clear\\." transcript)))
              (should (equal '(35 14 0) (lispm-agent-usage agent))))))
      (lispm-control-plane-reset))))

(ert-deftest lispm-control-plane-epoch-reset-and-snapshot-replay ()
  "Verify epoch restart resets seq tracking and snapshot replays pending RPCs."
  (lispm-test-env
    (unwind-protect
        (let* ((lispm-control-plane-mode 'kernel)
               (sent nil)
               (lispm-control-plane-send-function (lambda (_rt form) (push form sent)))
               (buf (get-buffer-create " *cp-replay*"))
               (agent (lispm-defagent tester :root project))
               (sess (lispm-control-plane-register-agent agent)))
          (with-current-buffer buf
            (erase-buffer)
            (insert "replay-line\n"))
          (unwind-protect
              (progn
                ;; Old kernel epoch 1 reaches seq 99
                (lispm-control-plane-handle-frame
                 nil
                 `(turn-event ,(lispm-agent-id agent)
                              (:seq 99 :epoch 1 :turn-id "t1" :step 1 :type :delta :kind :text :text "old")))
                ;; Restarted kernel epoch 2 starts at seq 1 — must NOT be dropped!
                (lispm-control-plane-handle-frame
                 nil
                 `(turn-event ,(lispm-agent-id agent)
                              (:seq 1 :epoch 2 :turn-id "t2" :step 1 :type :turn-started)))
                (should (= 1 (lispm-control-session-last-seq sess)))
                (should (= 2 (lispm-control-session-epoch sess)))
                ;; Snapshot containing pending editor effect & pending approval replays both!
                (let ((asked nil))
                  (let ((lispm-control-plane-approval-function
                         (lambda (_ag cid tool _inp _rs _s) (push (list cid tool) asked))))
                    (lispm-control-plane-handle-frame
                     nil
                     `(agent-snapshot
                       ,(lispm-agent-id agent)
                       (:session ,(lispm-agent-id agent)
                                 :epoch 2
                                 :state :awaiting-effect
                                 :turn-id "t2"
                                 :step 1
                                 :event-seq 1
                                 :stream (:text "" :thinking "" :tools nil)
                                 :pending-effects ((:effect-id 77 :call-id "ce" :kind :read-buffer
                                                    :tool "read_buffer"
                                                    :input-json ,(json-serialize '((buffer . " *cp-replay*")))))
                                 :pending-approvals ((:call-id "ca" :tool "eval_elisp"
                                                      :input-json "{}" :reasons ("ask")))
                                 :completed-tools nil
                                 :completed-turns nil
                                 :events nil)))
                    (should (equal '(("ca" "eval_elisp")) asked))
                    (should (cl-some (lambda (f)
                                       (and (eq (car f) 'agent-effect-reply)
                                            (= (nth 2 f) 77)
                                            (eq (nth 3 f) :ok)
                                            (string-search "replay-line" (nth 4 f))))
                                     sent)))))
            (kill-buffer buf)))
      (lispm-control-plane-reset))))

(ert-deftest lispm-control-plane-take-request-and-start-turn-rollback ()
  "Failures in control-plane preparation or send never strand `requesting'."
  (lispm-test-env
    (unwind-protect
        (let* ((lispm-control-plane-mode 'kernel)
               (lispm-api-function #'lispm-api-stream)
               (lispm-runtime-signal-function nil)
               (agent (lispm-defagent tester :root project))
               (fallthrough 0))
          (lispm-session-buffer agent)
          ;; 1. Prepare error returns handled and does not fall back to `lispm--send'.
          (cl-letf (((symbol-function 'lispm-control-plane-active-p) (lambda (&optional _) t))
                    ((symbol-function 'lispm-api-prepare-request)
                     (lambda (&rest _) (user-error "Missing secret")))
                    ((symbol-function 'lispm--send)
                     (lambda (&rest _) (cl-incf fallthrough))))
            (should (eq t (lispm-control-plane--take-request agent '(:messages []))))
            (should (= 0 fallthrough))
            (should (eq (lispm-agent-state agent) 'idle)))
          ;; 2. Control-plane send error cleans up live region and ownership.
          (let ((lispm-control-plane-send-function
                 (lambda (_rt form)
                   (when (eq (car form) 'agent-turn)
                     (error "Broken pipe")))))
            (cl-letf (((symbol-function 'lispm-control-plane-active-p) (lambda (&optional _) t))
                      ((symbol-function 'lispm-api-prepare-request)
                       (lambda (&rest _)
                         (list :url "http://fake.invalid" :headers nil :body "{}"))))
              (should (eq t (lispm-control-plane--take-request agent '(:messages []))))
              (should (eq (lispm-agent-state agent) 'idle))
              (should-not (lispm-live-region (lispm-agent-buffer agent)))
              (should-not (lispm-control-session-turns-owned
                           (lispm-control-plane-session agent nil))))
            ;; 3. `lispm-control-plane-start-turn' rolls back before signaling.
            (should-error
             (let ((lispm-control-plane-send-function
                    (lambda (_rt form)
                      (when (eq (car form) 'agent-turn)
                        (error "Transport down")))))
               (cl-letf (((symbol-function 'lispm-control-plane-active-p) (lambda (&optional _) t)))
                 (lispm-control-plane-start-turn agent "hello")))
             :type 'error)
            (should (eq (lispm-agent-state agent) 'idle))))
      (lispm-control-plane-reset))))

(ert-deftest lispm-control-plane-read-policy-defers-and-auto-resolves ()
  "Default action hooks mark reads `:ask' for kernel, auto-approve harmless reads, and preserve vetoes."
  (lispm-test-env
    (unwind-protect
        (let* ((lispm-control-plane-mode 'kernel)
               (sent nil)
               (prompted nil)
               (lispm-control-plane-send-function (lambda (_rt form) (push form sent)))
               (lispm-control-plane-approval-function nil)
               (lispm-runtime-ask-approval-function
                (lambda (_ag cid) (push cid prompted)))
               (agent (lispm-register-agent
                       'cp-read-test :root project
                       :policy '((read . auto) (memory . auto) (comm . auto)
                                 (write . ask) (shell . ask) (exec . ask) (lisp . ask) (web . ask))))
               (read-tool (lispm-get-tool "read_file")))
          (should lispm-tool-action-functions)
          ;; 1. Kernel policy defers to Emacs (`:ask') when action hooks are active.
          (should (eq :ask (plist-get (cdr (lispm-control-plane--tool-policy agent read-tool project))
                                      :approval)))
          (lispm-control-plane-register-agent agent :dialect :anthropic)
          ;; 2. Harmless in-project read auto-resolves without prompting the user.
          (lispm-control-plane-handle-frame
           nil
           `(approval-request ,(lispm-agent-id agent) "c-ok" "read_file"
                              ,(json-serialize '((path . "README.org")))
                              ("policy")))
          (should-not prompted)
          (should (cl-some (lambda (f)
                             (and (eq (car f) 'agent-approval-decision)
                                  (equal (nth 2 f) "c-ok")
                                  (eq (nth 3 f) :approve)))
                           sent))
          ;; 3. Path-dependent veto via `lispm-tool-action-functions' still reaches Emacs.
          (let ((lispm-tool-action-functions
                 (cons (lambda (_ag _tool input)
                         (when (equal (alist-get 'path input) "/etc/shadow")
                           'ask))
                       lispm-tool-action-functions)))
            (lispm-control-plane-handle-frame
             nil
             `(approval-request ,(lispm-agent-id agent) "c-veto" "read_file"
                                ,(json-serialize '((path . "/etc/shadow")))
                                ("policy")))
            (should (equal '("c-veto") prompted))))
      (lispm-control-plane-reset))))

(ert-deftest lispm-control-plane-rebinds-resumed-agent ()
  "A session closed mid-turn and resumed gets the events of its next turn."
  (lispm-test-env
    (unwind-protect
        (let* ((lispm-control-plane-mode 'kernel)
               (lispm-api-function #'lispm-api-stream)
               (sent nil)
               (lispm-control-plane-send-function (lambda (_rt form) (push form sent)))
               (turns (lambda () (cl-count 'agent-turn sent :key #'car)))
               (closed (lispm-start 'assistant project))
               (id (lispm-agent-id closed)))
          (lispm-tell closed "first")
          (should (lispm-test--wait (lambda () (= 1 (funcall turns)))))
          (kill-buffer (lispm-agent-buffer closed))
          (let ((agent (lispm-resume-session id)))
            (should-not (eq agent closed))
            (lispm-tell agent "continue")
            (should (lispm-test--wait (lambda () (= 2 (funcall turns)))))
            ;; Looking the session up for the closed agent leaves it bound.
            (should (eq agent (lispm-control-session-agent
                               (lispm-control-plane-session closed nil))))
            (lispm-control-plane-handle-frame
             nil
             `(turn-event ,id
                          (:seq 1 :epoch 10 :turn-id "t2" :step 1 :type :step-response
                                :stop-reason "end_turn"
                                :usage (:input-tokens 1 :output-tokens 1)
                                :blocks ((:type :text :text "Still here.")))))
            (lispm-control-plane-handle-frame
             nil
             `(turn-event ,id
                          (:seq 2 :epoch 10 :turn-id "t2" :step 1 :type :turn-done
                                :stop-reason "end_turn" :text "Still here.")))
            (should (eq (lispm-agent-state agent) 'idle))
            (should (string-match-p "Still here\\." (lispm-test--transcript agent)))))
      (lispm-control-plane-reset))))

(ert-deftest lispm-control-plane-rebinds-resumed-agent-on-inflight-event ()
  "A resumed session receives in-flight events by ID before any new turn is sent."
  (lispm-test-env
    (unwind-protect
        (let* ((lispm-control-plane-mode 'kernel)
               (lispm-api-function #'lispm-api-stream)
               (sent nil)
               (lispm-control-plane-send-function (lambda (_rt form) (push form sent)))
               (turns (lambda () (cl-count 'agent-turn sent :key #'car)))
               (closed (lispm-start 'assistant project))
               (id (lispm-agent-id closed)))
          (lispm-tell closed "first")
          (should (lispm-test--wait (lambda () (= 1 (funcall turns)))))
          (kill-buffer (lispm-agent-buffer closed))
          (let ((agent (lispm-resume-session id)))
            (should-not (eq agent closed))
            ;; Even before `lispm-tell', incoming frames by string ID rebind to AGENT.
            (lispm-control-plane-handle-frame
             nil
             `(turn-event ,id
                          (:seq 1 :epoch 10 :turn-id "t1" :step 1 :type :step-response
                                :stop-reason "end_turn"
                                :usage (:input-tokens 1 :output-tokens 1)
                                :blocks ((:type :text :text "In-flight reply.")))))
            (lispm-control-plane-handle-frame
             nil
             `(turn-event ,id
                          (:seq 2 :epoch 10 :turn-id "t1" :step 1 :type :turn-done
                                :stop-reason "end_turn" :text "In-flight reply.")))
            (should (eq agent (lispm-control-session-agent
                               (lispm-control-plane-session id nil))))
            ;; A stale closed agent cannot steal the binding back even with CREATE=t.
            (should (eq agent (lispm-control-session-agent
                               (lispm-control-plane-session closed t))))
            (should (eq (lispm-agent-state agent) 'idle))
            (should (string-match-p "In-flight reply\\." (lispm-test--transcript agent)))))
      (lispm-control-plane-reset))))

(ert-deftest lispm-control-plane-cancel-settles-running-calls ()
  "Cancelling a kernel turn marks open RUNNING tool calls FAILED in the transcript."
  (lispm-test-env
    (unwind-protect
        (let* ((lispm-control-plane-mode 'kernel)
               (lispm-api-function #'lispm-api-stream)
               (sent nil)
               (lispm-control-plane-send-function (lambda (_rt form) (push form sent)))
               (agent (lispm-start 'assistant project))
               (id (lispm-agent-id agent)))
          (lispm-tell agent "search please")
          (should (lispm-test--wait (lambda () (cl-some (lambda (f) (eq (car f) 'agent-turn)) sent))))
          (lispm-control-plane-handle-frame
           nil
           `(turn-event ,id
                        (:seq 1 :epoch 1 :turn-id "t1" :step 1 :type :step-response
                              :stop-reason "tool_use"
                              :usage (:input-tokens 1 :output-tokens 1)
                              :blocks ((:type :tool-use :id "call-1" :name "search_files"
                                              :input ((pattern . "foo")))))))
          (should (string-match-p "\\*\\* RUNNING search_files" (lispm-test--transcript agent)))
          (lispm-control-plane-cancel agent)
          (let ((text (lispm-test--transcript agent)))
            (should-not (string-match-p "\\*\\* RUNNING search_files" text))
            (should (string-match-p "\\*\\* FAILED search_files" text))
            (should (string-match-p "\\*\\*\\* Error" text)))
          (should (zerop (hash-table-count (lispm-agent-pending agent))))
          (should (lispm-request-body agent)))
      (lispm-control-plane-reset))))

(ert-deftest lispm-control-plane-terminal-cancel-event-settles-running-calls ()
  "A kernel :turn-cancelled event settles open RUNNING tool calls as FAILED."
  (lispm-test-env
    (unwind-protect
        (let* ((lispm-control-plane-mode 'kernel)
               (lispm-api-function #'lispm-api-stream)
               (sent nil)
               (lispm-control-plane-send-function (lambda (_rt form) (push form sent)))
               (agent (lispm-start 'assistant project))
               (id (lispm-agent-id agent)))
          (lispm-tell agent "search please")
          (should (lispm-test--wait (lambda () (cl-some (lambda (f) (eq (car f) 'agent-turn)) sent))))
          (lispm-control-plane-handle-frame
           nil
           `(turn-event ,id
                        (:seq 1 :epoch 1 :turn-id "t1" :step 1 :type :step-response
                              :stop-reason "tool_use"
                              :usage (:input-tokens 1 :output-tokens 1)
                              :blocks ((:type :tool-use :id "call-2" :name "search_files"
                                              :input ((pattern . "bar")))))))
          (lispm-control-plane-handle-frame
           nil
           `(turn-event ,id
                        (:seq 2 :epoch 1 :turn-id "t1" :step 1 :type :turn-cancelled
                              :reason "Cancelled by supervisor.")))
          (let ((text (lispm-test--transcript agent)))
            (should (string-match-p "\\*\\* FAILED search_files" text))
            (should (string-match-p "Cancelled by supervisor\\." text)))
          (should (zerop (hash-table-count (lispm-agent-pending agent))))
          (should (lispm-request-body agent)))
      (lispm-control-plane-reset))))

(ert-deftest lispm-control-plane-snapshot-replay-settles-only-stale-calls ()
  "Reconnect snapshot replay applies completed tools before settling stale calls."
  (lispm-test-env
    (unwind-protect
        (let* ((lispm-control-plane-mode 'kernel)
               (lispm-api-function #'lispm-api-stream)
               (lispm-control-plane-send-function (lambda (_rt _form) nil))
               (agent (lispm-start 'assistant project))
               (id (lispm-agent-id agent)))
          (lispm-control-plane-session agent t nil)
          (lispm-control-plane-handle-frame
           nil
           `(agent-snapshot
             ,id
             (:epoch 2 :state :idle :event-seq 3
                     :events
                     ((:seq 1 :epoch 2 :turn-id "t1" :step 1 :type :step-response
                            :stop-reason "tool_use"
                            :usage (:input-tokens 1 :output-tokens 1)
                            :blocks ((:type :tool-use :id "call-done" :name "read_file"
                                            :input ((path . "a.txt")))
                                     (:type :tool-use :id "call-stale" :name "search_files"
                                            :input ((pattern . "x")))))
                      (:seq 2 :epoch 2 :turn-id "t1" :step 1 :type :turn-cancelled
                            :reason "Kernel restarted."))
                     :completed-tools
                     ((:turn-id "t1" :step 1 :call-id "call-done" :tool "read_file"
                                :result "ok" :is-error nil)))))
          (let ((text (lispm-test--transcript agent)))
            (should (string-match-p "\\*\\* DONE read_file" text))
            (should (string-match-p "\\*\\* FAILED search_files" text)))
          (should (lispm-request-body agent)))
      (lispm-control-plane-reset))))

(ert-deftest lispm-control-plane-tool-call-hook-parity-and-no-double-count ()
  "Kernel-hosted and editor-hosted tools emit start/finish hooks once per call."
  (lispm-test-env
    (unwind-protect
        (let* ((lispm-control-plane-mode 'kernel)
               (lispm-api-function #'lispm-api-stream)
               (sent nil)
               (lispm-control-plane-send-function (lambda (_rt form) (push form sent)))
               (observed nil)
               (lispm-tool-call-functions
                (list (lambda (_agent phase tool _input result errorp)
                        (push (list (bound-and-true-p lispm-current-call)
                                    phase
                                    (if (lispm-tool-p tool) (lispm-tool-name tool) tool)
                                    result
                                    (and errorp t))
                              observed))))
               (agent (lispm-start 'assistant project))
               (id (lispm-agent-id agent)))
          (lispm-control-plane-session agent t nil)
          ;; 1. Kernel-hosted tool (ok + error) and editor-hosted tool in one step.
          (lispm-control-plane-handle-frame
           nil
           `(turn-event ,id
                        (:seq 1 :epoch 1 :turn-id "t1" :step 1 :type :step-response
                              :stop-reason "tool_use"
                              :usage (:input-tokens 1 :output-tokens 1)
                              :blocks ((:type :tool-use :id "c-ok" :name "run_shell"
                                              :input ((command . "echo hi")))
                                       (:type :tool-use :id "c-err" :name "run_shell"
                                              :input ((command . "false")))
                                       (:type :tool-use :id "c-ed" :name "list_buffers"
                                              :input nil)))))
          ;; Editor-hosted effect runs via `lispm-tool-invoke' without double-counting.
          (lispm-control-plane-handle-frame
           nil
           `(editor-effect-request
             ,id 99 :list-buffers
             (:call-id "c-ed" :tool "list_buffers" :input-json "{}")
             :timeout 5))
          ;; Kernel reports tool results (including a duplicate replay of c-ok).
          (dolist (ev '((:seq 2 :epoch 1 :turn-id "t1" :step 1 :type :tool-result
                              :call-id "c-ok" :tool "run_shell" :result "hi\n" :is-error nil)
                        (:seq 3 :epoch 1 :turn-id "t1" :step 1 :type :tool-result
                              :call-id "c-err" :tool "run_shell" :result "exit 1" :is-error t)
                        (:seq 4 :epoch 1 :turn-id "t1" :step 1 :type :tool-result
                              :call-id "c-ed" :tool "list_buffers" :result "ok" :is-error nil)
                        (:seq 5 :epoch 1 :turn-id "t1" :step 1 :type :tool-result
                              :call-id "c-ok" :tool "run_shell" :result "hi\n" :is-error nil)))
            (lispm-control-plane-handle-frame nil `(turn-event ,id ,ev)))
          (let ((log (nreverse observed)))
            (should (equal log
                           '(("c-ok" start "run_shell" nil nil)
                             ("c-err" start "run_shell" nil nil)
                             ("c-ed" start "list_buffers" nil nil)
                             ("c-ok" finish "run_shell" "hi\n" nil)
                             ("c-err" finish "run_shell" "exit 1" t)
                             ("c-ed" finish "list_buffers" "ok" nil)))))
          ;; 2. Headless kernel session (no agent buffer) also emits start/finish.
          (setq observed nil)
          (lispm-control-plane-handle-frame
           nil
           '(turn-event "headless-1"
                        (:seq 1 :epoch 1 :turn-id "t1" :step 1 :type :tool-result
                              :call-id "c-hl" :tool "run_shell" :result "done" :is-error nil)))
          (should (equal (nreverse observed)
                         '(("c-hl" start "run_shell" nil nil)
                           ("c-hl" finish "run_shell" "done" nil))))
          ;; 3. Cancelling mid-tool emits finish (errorp=t) for open calls without double-counting.
          (setq observed nil)
          (lispm-control-plane-handle-frame
           nil
           `(turn-event ,id
                        (:seq 6 :epoch 1 :turn-id "t2" :step 1 :type :step-response
                              :stop-reason "tool_use"
                              :usage (:input-tokens 1 :output-tokens 1)
                              :blocks ((:type :tool-use :id "c-open" :name "run_shell"
                                              :input ((command . "sleep 10")))))))
          (lispm-control-plane-cancel agent)
          (let ((log (nreverse observed)))
            (should (= (length log) 2))
            (should (equal (nth 0 log) '("c-open" start "run_shell" nil nil)))
            (should (equal (nth 0 (nth 1 log)) "c-open"))
            (should (eq (nth 1 (nth 1 log)) 'finish))
            (should (equal (nth 2 (nth 1 log)) "run_shell"))
            (should (eq (nth 4 (nth 1 log)) t))))
      (lispm-control-plane-reset))))

(provide 'lispm-control-plane-test)
;;; lispm-control-plane-test.el ends here
