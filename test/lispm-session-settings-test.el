;;; lispm-session-settings-test.el --- Per-session model and thinking effort tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT tests witnessing per-session backend, model, and thinking effort
;; configuration, isolation, transcript persistence, resume, continuation,
;; forking, reset to default, interactive commands, and chat UI display.

;;; Code:

(require 'ert)
(require 'lispm-test)

(ert-deftest lispm-test-session-model-and-effort-isolation ()
  "Two sessions set independent models, backends, and thinking efforts."
  (lispm-test-env
    (let* ((lispm-backends
            '((anth :api anthropic :url "http://example.invalid"
                    :model "claude-sonnet" :models ("claude-opus")
                    :features (streaming adaptive-thinking))
              (oa :api openai :url "http://example.invalid/v1"
                  :model "gpt-5.4" :models ("gpt-5.4-mini")
                  :features (streaming reasoning-effort))))
           (lispm-backend 'anth)
           (lispm-model nil)
           (lispm-effort "medium")
           (s1 (lispm-start 'assistant project))
           (s2 (lispm-start 'assistant project)))
      (unwind-protect
          (progn
            ;; s1 switches backend + model via BACKEND/MODEL and sets effort to max.
            (lispm-chat-command s1 "/model oa/gpt-5.4-mini")
            (lispm-chat-command s1 "/effort max")
            ;; s2 switches model on default backend and sets effort to low.
            (lispm-chat-command s2 "/model claude-opus")
            (lispm-chat-command s2 "/effort low")
            ;; Isolation: each session sees only its own overrides; globals unchanged.
            (should (eq (lispm-backend-name s1) 'oa))
            (should (equal (lispm-agent-model* s1) "gpt-5.4-mini"))
            (should (equal (lispm-agent-effort* s1) "max"))
            (should (eq (lispm-backend-name s2) 'anth))
            (should (equal (lispm-agent-model* s2) "claude-opus"))
            (should (equal (lispm-agent-effort* s2) "low"))
            (should (eq lispm-backend 'anth))
            (should-not lispm-model)
            (should (equal lispm-effort "medium"))
            ;; Auto-infer backend when model belongs uniquely to another backend.
            (lispm-chat-command s2 "/model gpt-5.4")
            (should (eq (lispm-backend-name s2) 'oa))
            (should (equal (lispm-agent-model* s2) "gpt-5.4"))
            ;; Requests carry each session's model and normalized effort (`max' -> `xhigh' on OpenAI).
            (let* ((env1 (lispm-api-request (lispm-agent-backend* s1)
                                            (lispm-agent-model* s1)
                                            (lispm-agent-effort* s1) "sys" nil nil))
                   (body1 (lispm-api-envelope-body env1)))
              (should (equal (alist-get 'model body1) "gpt-5.4-mini"))
              (should (equal (alist-get 'reasoning_effort body1) "xhigh"))))
        (lispm-retire s1)
        (lispm-retire s2)))))

(ert-deftest lispm-test-session-settings-persist-resume-continue-and-fork ()
  "Per-session backend, model, and effort survive resume, continuation, and fork."
  (lispm-test-env
    (let* ((lispm-backends
            '((anth :api anthropic :url "http://example.invalid"
                    :model "claude-sonnet" :models ("claude-opus")
                    :features (streaming adaptive-thinking))
              (oa :api openai :url "http://example.invalid/v1"
                  :model "gpt-5.4" :models ("gpt-5.4-mini")
                  :features (streaming reasoning-effort))))
           (lispm-backend 'anth)
           (lispm-model nil)
           (lispm-effort "medium")
           (agent (lispm-start 'assistant project))
           (file (buffer-file-name (lispm-agent-buffer agent)))
           (cont-file nil)
           (forked nil)
           (resumed nil))
      (unwind-protect
          (progn
            (lispm-chat-command agent "/model oa/gpt-5.4-mini")
            (lispm-chat-command agent "/effort xhigh")
            ;; Keywords persisted in transcript file.
            (let ((kw (with-current-buffer (lispm-agent-buffer agent)
                        (lispm-transcript-keywords))))
              (should (equal (cdr (assoc "backend" kw)) "oa"))
              (should (equal (cdr (assoc "model" kw)) "gpt-5.4-mini"))
              (should (equal (cdr (assoc "effort" kw)) "xhigh")))
            ;; Continuation file carries session overrides forward.
            (setq cont-file (lispm-session-create-file agent file "summary text"))
            (let ((ckw (with-temp-buffer
                         (insert-file-contents cont-file)
                         (lispm-transcript-keywords))))
              (should (equal (cdr (assoc "backend" ckw)) "oa"))
              (should (equal (cdr (assoc "model" ckw)) "gpt-5.4-mini"))
              (should (equal (cdr (assoc "effort" ckw)) "xhigh")))
            ;; Fork carries session overrides into the new forked session.
            (setq forked (with-current-buffer (lispm-agent-buffer agent)
                           (lispm-session-fork-at-point (point-max))))
            (should (eq (lispm-backend-name forked) 'oa))
            (should (equal (lispm-agent-model* forked) "gpt-5.4-mini"))
            (should (equal (lispm-agent-effort* forked) "xhigh"))
            ;; Retire original agent and resume from disk: overrides restored.
            (lispm-retire agent)
            (setq resumed (lispm-resume-file file))
            (should (eq (lispm-backend-name resumed) 'oa))
            (should (equal (lispm-agent-model* resumed) "gpt-5.4-mini"))
            (should (equal (lispm-agent-effort* resumed) "xhigh")))
        (when (and forked (lispm-agent-p forked)) (lispm-retire forked))
        (when (and resumed (lispm-agent-p resumed)) (lispm-retire resumed))
        (when (and cont-file (file-exists-p cont-file)) (delete-file cont-file))))))

(ert-deftest lispm-test-session-settings-reset-and-standing-fresh-session ()
  "Resetting to default and opening a fresh standing session clear overrides."
  (lispm-test-env
    (let* ((lispm-backends
            '((anth :api anthropic :url "http://example.invalid"
                    :model "claude-sonnet" :models ("claude-opus")
                    :features (streaming))
              (oa :api openai :url "http://example.invalid/v1"
                  :model "gpt-5.4" :features (streaming reasoning-effort))))
           (lispm-backend 'anth)
           (lispm-model nil)
           (lispm-effort "medium")
           (standing (lispm-defagent planner "Plans work."
                       :root project :backend 'anth :model "claude-sonnet" :effort "low")))
      (unwind-protect
          (progn
            (lispm-session-buffer standing)
            (lispm-chat-command standing "/model oa/gpt-5.4")
            (lispm-chat-command standing "/effort high")
            (should (lispm-agent-session-model-p standing))
            (should (eq (lispm-backend-name standing) 'oa))
            (should (equal (lispm-agent-model* standing) "gpt-5.4"))
            (should (equal (lispm-agent-effort* standing) "high"))
            ;; Resetting with `default' restores standing role defaults and deletes keywords.
            (lispm-chat-command standing "/model default")
            (lispm-chat-command standing "/effort default")
            (should-not (lispm-agent-session-model-p standing))
            (should-not (lispm-agent-session-effort standing))
            (should (eq (lispm-backend-name standing) 'anth))
            (should (equal (lispm-agent-model* standing) "claude-sonnet"))
            (should (equal (lispm-agent-effort* standing) "low"))
            (let ((kw (with-current-buffer (lispm-agent-buffer standing)
                        (lispm-transcript-keywords))))
              (should-not (assoc "backend" kw))
              (should-not (assoc "model" kw))
              (should-not (assoc "effort" kw)))
            ;; Fresh session on standing agent clears session overrides.
            (lispm-chat-command standing "/model oa/gpt-5.4")
            (lispm-chat-command standing "/effort max")
            (lispm-session-buffer standing t)
            (should-not (lispm-agent-session-model-p standing))
            (should-not (lispm-agent-session-effort standing))
            (should (eq (lispm-backend-name standing) 'anth))
            (should (equal (lispm-agent-model* standing) "claude-sonnet"))
            (should (equal (lispm-agent-effort* standing) "low")))
        (lispm-retire standing)))))

(ert-deftest lispm-test-session-interactive-commands-and-chat-header-and-footer ()
  "Session commands update the welcome summary and the controls beside the draft."
  (lispm-test-env
    (let* ((lispm-backends
            '((anth :api anthropic :url "http://example.invalid"
                    :model "claude-sonnet" :models ("claude-opus")
                    :features (streaming))
              (oa :api openai :url "http://example.invalid/v1"
                  :model "gpt-5.4" :features (streaming reasoning-effort))))
           (lispm-backend 'anth)
           (lispm-model nil)
           (lispm-effort "medium")
           (agent (lispm-start 'assistant project))
           (chat (lispm-chat agent)))
      (unwind-protect
          (progn
            ;; Works from chat buffer and updates footer controls.
            (with-current-buffer chat
              (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "oa/gpt-5.4")))
                (lispm-session-set-model))
              (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "high")))
                (lispm-session-set-effort))
              (let ((header (lispm-chat-header agent))
                    (footer (overlay-get lispm-chat--footer 'after-string)))
                (should (string-search "gpt-5.4 via oa" header))
                (should (string-search "effort: high" header))
                (should (string-search "gpt-5.4 via oa" footer))
                (should (string-search "effort: high" footer))))
            ;; Clickable control helpers attach mouse-1 keymaps.
            (let ((mctrl (lispm-session-model-control agent))
                  (ectrl (lispm-session-effort-control agent)))
              (should (keymapp (get-text-property 0 'keymap mctrl)))
              (should (keymapp (get-text-property 0 'keymap ectrl))))
            ;; Works from org session transcript buffer.
            (with-current-buffer (lispm-agent-buffer agent)
              (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "anth/claude-opus")))
                (lispm-session-set-model))
              (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "low")))
                (lispm-session-set-effort)))
            (should (eq (lispm-backend-name agent) 'anth))
            (should (equal (lispm-agent-model* agent) "claude-opus"))
            (should (equal (lispm-agent-effort* agent) "low")))
        (lispm-retire agent)))))

(ert-deftest lispm-test-session-model-choices-omit-unconfigured-backends ()
  "Unconfigured backends (`no-key' or `unchecked') are omitted from session model menus."
  (lispm-test-env
    (let* ((lispm-backends
            '((ready-b :api openai :url "http://example.invalid/v1"
                       :model "m-ready" :key "sk-live" :features (streaming))
              (nokey-b :api anthropic :url "http://example.invalid"
                       :model "m-nokey" :key (secret . lispm-nonexistent-secret-xyz)
                       :features (streaming))
              (uncheck-b :api openai :url "http://example.invalid/v1"
                         :model "m-uncheck" :key openai :features (streaming))))
           (lispm-backend 'ready-b)
           (lispm-model nil)
           (agent (lispm-start 'assistant project)))
      (unwind-protect
          (let* ((process-environment (seq-remove (lambda (e) (string-prefix-p "OPENAI_API_KEY=" e))
                                                  process-environment))
                 (alist (lispm-chat--model-choices-alist agent))
                 (keys (mapcar #'car alist)))
            (should (member '(ready-b . "m-ready") keys))
            (should-not (member '(nokey-b . "m-nokey") keys))
            (should-not (member '(uncheck-b . "m-uncheck") keys)))
        (lispm-retire agent)))))

(ert-deftest lispm-test-session-effort-protocol-adaptation ()
  "Effort levels normalize per backend protocol and UI hides unsupported controls."
  (lispm-test-env
    (let* ((lispm-backends
            '((anth :api anthropic :url "http://example.invalid"
                    :model "claude-sonnet" :key "sk-a" :features (streaming))
              (oa :api openai :url "http://example.invalid/v1"
                  :model "gpt-5.4" :key "sk-o" :features (streaming reasoning-effort))
              (grok :api openai :url "http://example.invalid/v1"
                    :model "grok-4.6" :key "sk-g" :features (streaming))
              (custom :api openai :url "http://example.invalid/v1"
                      :model "m-c" :key "sk-c" :features (streaming reasoning-effort)
                      :efforts ("low" "high"))))
           (lispm-backend 'anth)
           (lispm-model nil)
           (lispm-effort "medium")
           (agent (lispm-start 'assistant project)))
      (unwind-protect
          (progn
            ;; Anthropic supports low/medium/high/max; clamps xhigh -> high.
            (should (equal (lispm-api-supported-efforts (lispm-backend 'anth))
                           '("low" "medium" "high" "max")))
            (should (equal (lispm-api-effective-effort (lispm-backend 'anth) "xhigh") "high"))
            (let* ((env (lispm-api-request (lispm-backend 'anth) "claude-sonnet" "xhigh" "sys" nil nil))
                   (body (lispm-api-envelope-body env)))
              (should (equal (alist-get 'effort (alist-get 'output_config body)) "high")))
            ;; OpenAI with reasoning-effort supports low/medium/high/xhigh; clamps max -> xhigh.
            (should (equal (lispm-api-supported-efforts (lispm-backend 'oa))
                           '("low" "medium" "high" "xhigh")))
            (should (equal (lispm-api-effective-effort (lispm-backend 'oa) "max") "xhigh"))
            ;; Explicit :efforts override clamps medium -> low, max -> high.
            (should (equal (lispm-api-effective-effort (lispm-backend 'custom) "medium") "low"))
            (should (equal (lispm-api-effective-effort (lispm-backend 'custom) "max") "high"))
            ;; Unsupported backend (grok) returns nil, omits effort control, and omits wire field.
            (lispm-chat-command agent "/model grok/grok-4.6")
            (should-not (lispm-api-supported-efforts (lispm-backend 'grok)))
            (should-not (lispm-session-effort-control agent))
            (should-not (lispm-chat--effort-choices-alist agent))
            (let* ((env (lispm-api-request (lispm-backend 'grok) "grok-4.6" "high" "sys" nil nil))
                   (body (lispm-api-envelope-body env)))
              (should-not (assq 'reasoning_effort body)))
            ;; Switching to OpenAI shows effort control with only low/medium/high/xhigh in menu.
            (lispm-chat-command agent "/model oa/gpt-5.4")
            (should (lispm-session-effort-control agent))
            (let ((keys (mapcar #'car (lispm-chat--effort-choices-alist agent))))
              (should (equal keys '("low" "medium" "high" "xhigh" reset))))
            ;; Model-aware capability: gpt-4o (non-reasoning) omits effort; o3 clamps xhigh -> high;
            ;; legacy claude-3-5-sonnet omits effort; clamped `/effort max' reports `sent as xhigh'.
            (should-not (lispm-api-supported-efforts (lispm-backend 'oa) "gpt-4o"))
            (should-not (lispm-api-supported-efforts (lispm-backend 'oa) "gpt-4.1-mini"))
            (should (equal (lispm-api-supported-efforts (lispm-backend 'oa) "o3-mini")
                           '("low" "medium" "high")))
            (should (equal (lispm-api-effective-effort (lispm-backend 'oa) "xhigh" "o3") "high"))
            (should-not (lispm-api-supported-efforts (lispm-backend 'anth) "claude-3-5-sonnet-20241022"))
            (lispm-chat-command agent "/model oa/gpt-4o")
            (should-not (lispm-session-effort-control agent))
            (lispm-chat-command agent "/model oa/gpt-5.4")
            (let ((msg (lispm-chat-command agent "/effort max")))
              (should (string-search "sent as xhigh" msg)))
            ;; gpt-5 / gpt-5-mini / gpt-5.1 cap at high (no xhigh).
            (should (equal (lispm-api-supported-efforts (lispm-backend 'oa) "gpt-5")
                           '("low" "medium" "high")))
            (should (equal (lispm-api-effective-effort (lispm-backend 'oa) "xhigh" "gpt-5.1") "high"))
            ;; Explicit :efforts without reasoning-effort feature still serializes on OpenAI.
            (let* ((no-feat '(:api openai :url "http://example.invalid/v1"
                                   :model "m1" :features (streaming) :efforts ("low" "high")))
                   (env (lispm-api-request no-feat "m1" "medium" "sys" nil nil))
                   (body (lispm-api-envelope-body env)))
              (should (equal (alist-get 'reasoning_effort body) "low")))
            ;; Anthropic backend with `strip-thinking' strips historical thinking blocks.
            (let* ((proxy '(:api anthropic :url "http://example.invalid"
                                 :model "claude-sonnet" :key "sk-p"
                                 :features (streaming strip-thinking)))
                   (msgs '(((role . "assistant")
                            (content . [((type . "thinking") (thinking . "secret") (signature . "sig"))
                                        ((type . "text") (text . "done"))]))))
                   (env (lispm-api-request proxy "claude-sonnet" "high" "sys" nil msgs))
                   (sent-blocks (alist-get 'content (aref (alist-get 'messages (lispm-api-envelope-body env)) 0))))
              (should (= (length sent-blocks) 1))
              (should (equal (alist-get 'type (aref sent-blocks 0)) "text"))))
        (lispm-retire agent)))))

(ert-deftest lispm-test-session-codex-review-regressions ()
  "Gateway model IDs, streaming save guard, missing backend, resets, role redef, and multiline."
  (lispm-test-env
    (let* ((lispm-backends
            '((openrouter :api openai :url "http://example.invalid/v1"
                          :model "openai/gpt-5.4" :models ("anthropic/claude-opus-4-6")
                          :key "sk-or" :features (streaming reasoning-effort))
              (openai :api openai :url "http://example.invalid/v1"
                      :model "gpt-5.4" :key "sk-oa" :features (streaming reasoning-effort))))
           (lispm-backend 'openrouter)
           (lispm-model nil)
           (agent (lispm-start 'assistant project)))
      (unwind-protect
          (progn
            ;; 1. Gateway model ID `openai/gpt-5.4' stays on current `openrouter' backend.
            (lispm-chat-command agent "/model openai/gpt-5.4")
            (should (eq (lispm-backend-name agent) 'openrouter))
            (should (equal (lispm-agent-model* agent) "openai/gpt-5.4"))
            ;; 2. Multiline model names are rejected cleanly.
            (should-error (lispm-use-model agent 'openrouter "bad\n#+lispm_role: hacker")
                          :type 'user-error)
            ;; 3. Streaming live region prevents `lispm-save-session' from writing partial reply.
            (let ((saved 0))
              (cl-letf (((symbol-function 'lispm-save-session) (lambda (&rest _) (cl-incf saved))))
                (lispm-turns-live-begin agent)
                (lispm-use-effort agent "high")
                (should (= saved 0))
                (lispm-turns-live-delete agent)
                (lispm-use-effort agent "low")
                (should (= saved 1))))
            ;; 4. Resetting model when no default backend is configured does not error.
            (let ((lispm-backend nil)
                  (lispm-backends '((local :api openai :url "http://example.invalid/v1"
                                           :model "m1" :features (streaming)))))
              (lispm-use-model agent 'local "m1")
              (should (string-search "reset to default" (lispm-chat-command agent "/model default"))))
            ;; 5. Unresolved explicit backend on restore fails closed instead of rerouting.
            (lispm-session-restore-overrides agent '(("backend" . "deleted-provider") ("model" . "m9")))
            (should (eq (lispm-agent-backend agent) 'deleted-provider))
            (should-error (lispm-agent-backend* agent) :type 'user-error)
            ;; 6. Explicit reset prevents historical `:RESTART: use-model' from resurrecting.
            (lispm-use-model agent 'openai "gpt-5.4")
            (with-current-buffer (lispm-agent-buffer agent)
              (save-excursion
                (goto-char (point-max))
                (insert "\n* DONE Condition: Request failed\n:PROPERTIES:\n:RESTART: use-model\n:VALUE: (openai . \"gpt-5.4\")\n:END:\n")))
            (lispm-clear-session-model agent)
            (with-current-buffer (lispm-agent-buffer agent)
              (lispm-conditions-restore-model agent))
            (should-not (lispm-agent-session-model-p agent)))
        (lispm-retire agent)))))

(provide 'lispm-session-settings-test)
;;; lispm-session-settings-test.el ends here
