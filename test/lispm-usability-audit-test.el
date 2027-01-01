;;; lispm-usability-audit-test.el --- ERT tests for v0.26.0 usability fixes  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Comprehensive ERT regression tests witnessing all v0.26.0 Tier-2
;; usability fixes across native `'lispm' registration, archive filtering,
;; model setup honesty, `max_tokens', URL normalization, `/models' probing,
;; `setup-model' condition restart, chat buffer safety, draft preservation,
;; simultaneous approval ergonomics, HTTP 400 context-overflow routing,
;; clean fenced code copy, shell wrapper classification, slash-command UX,
;; and Office i18n/keybindings.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm)
(require 'lispm-terminal)
(require 'lispm-office)
(require 'lispm-test)

(ert-deftest lispm-usability-audit-test-native-registration-and-region-actions ()
  "Native `lispm' is registered in plain Emacs and region actions work end-to-end."
  (lispm-test-env
    (let* ((lispm-agents-root-cache (make-hash-table :test #'equal))
           (lispm-agents-show-function #'pop-to-buffer-same-window)
           (lispm-agents-region-action-prepare-function nil)
           (lispm-agents-region-action-display-function nil)
           (code-file (expand-file-name "sample.el" project))
           (code-buf nil)
           (shown nil))
      (should (assq 'lispm lispm-agents-defined))
      (should (eq (caar (lispm-agents-available)) 'lispm))
      (lispm-test--write code-file "(defun add-one (x)\n  (1+ x))\n")
      (setq code-buf (find-file-noselect code-file))
      (unwind-protect
          (cl-letf (((symbol-function 'lispm-agents-show)
                     (lambda (buf) (setq shown buf) buf)))
            ;; 1. With NO running agent yet, `explain-region' auto-starts native
            ;; `lispm', displays its `*lispm ...*' chat buffer (not hidden Org),
            ;; and submits the prompt cleanly without terminal yank errors.
            (setq lispm-test--scripts
                  `((assistant@project
                     ,(lispm-test--msg "end_turn" (lispm-test--text "Adds one.")))))
            (with-current-buffer code-buf
              (lispm-agents-explain-region (point-min) (point-max)))
            (should (buffer-live-p shown))
            (should (with-current-buffer shown (derived-mode-p 'lispm-chat-mode)))
            (should-not (string-prefix-p " " (buffer-name shown)))
            (let ((agent (buffer-local-value 'lispm-chat-agent shown)))
              (should (lispm-agent-p agent))
              (should (equal (buffer-local-value 'lispm-agents-buffer-session-id shown)
                             (lispm-agent-id agent)))
              (should (lispm--agent-buffer-status shown))
              (should (lispm-test--wait (lispm-test--idle-p agent)))
              ;; 2. With a `lispm' chat agent already running, `send-region' stages
              ;; the region into the existing chat composer without submitting.
              (setq shown nil)
              (with-current-buffer code-buf
                (set-mark (point-min))
                (goto-char (point-max))
                (activate-mark)
                (lispm-agents-send-region (point-min) (point-max)))
              (should (eq shown (lispm-agent-view agent)))
              (with-current-buffer shown
                (should (string-match-p "add-one" (lispm-chat--input)))
                (lispm-chat-set-input ""))))
        (when (buffer-live-p code-buf)
          (kill-buffer code-buf))))))

(ert-deftest lispm-usability-audit-test-archive-filtering-across-surfaces ()
  "Archived sessions are hidden by default across resume, sessions, and terminal."
  (lispm-test-env
    (let* ((lispm-test--agents-state (make-temp-file "lispm-arch-state-" t))
           (lispm-agents-state-file (expand-file-name "agent-sessions.eld"
                                                      lispm-test--agents-state))
           (lispm-agents--archived 'unloaded)
           (a1 (lispm-start 'assistant project))
           (id1 (lispm-agent-id a1))
           (a2 nil)
           (id2 nil))
      (unwind-protect
          (progn
            (lispm-session-add-section a1 "User" "First task")
            (lispm-retire a1)
            (setq a2 (lispm-start 'assistant project)
                  id2 (lispm-agent-id a2))
            (lispm-session-add-section a2 "User" "Second task")
            (lispm-retire a2)
            (lispm-agents-set-archived (list :agent 'lispm :id id1) t)
            (should (lispm-agents-archived-p 'lispm id1))
            (should-not (lispm-agents-archived-p 'lispm id2))
            ;; `lispm--read-session' (`lispm-resume') filters out id1 unless include-archived.
            (let (seen-default seen-all)
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt table &rest _)
                           (let ((cands (funcall table "" nil t)))
                             (setq seen-default cands)
                             (car cands)))))
                (should (equal (plist-get (lispm--read-session "Resume: ") :id) id2))
                (should (= (length seen-default) 1)))
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt table &rest _)
                           (let ((cands (funcall table "" nil t)))
                             (setq seen-all cands)
                             (car cands)))))
                (lispm--read-session "Resume: " t)
                (should (= (length seen-all) 2))))
            ;; `lispm-agents--read-session' (`lispm-agents-sessions') filters out id1 by default.
            (let ((default-ids (mapcar (lambda (s) (plist-get s :id))
                                       (seq-remove #'lispm-agents-archived-p
                                                   (lispm-agents-sessions-list))))
                  (all-ids (mapcar (lambda (s) (plist-get s :id))
                                   (lispm-agents-sessions-list))))
              (should-not (member id1 default-ids))
              (should (member id2 default-ids))
              (should (member id1 all-ids)))
            (let (picked-default picked-all)
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt table &rest _)
                           (let ((cands (funcall table "" nil t)))
                             (setq picked-default cands)
                             (car cands)))))
                (should (equal (plist-get (lispm-agents--read-session "Session: ") :id) id2))
                (should (= (length picked-default) 1)))
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt table &rest _)
                           (let ((cands (funcall table "" nil t)))
                             (setq picked-all cands)
                             (car cands)))))
                (lispm-agents--read-session "Session: " t)
                (should (= (length picked-all) 2))))
            ;; `lispm-terminal--entries' filters out archived sessions unless requested.
            (let ((default-entries (lispm-terminal--entries nil))
                  (all-entries (lispm-terminal--entries t)))
              (should-not (seq-some (lambda (e) (equal (plist-get e :id) id1)) default-entries))
              (should (seq-some (lambda (e) (equal (plist-get e :id) id2)) default-entries))
              (should (seq-some (lambda (e) (equal (plist-get e :id) id1)) all-entries))))
        (delete-directory lispm-test--agents-state t)))))

(ert-deftest lispm-usability-audit-test-setup-honesty-and-cancelled-offer ()
  "Model setup reports unencrypted storage honestly and resets offer on cancel."
  (lispm-test-env
    (let ((lispm-secret-available-functions nil)
          (lispm-backends (copy-tree lispm-backends))
          (lispm-backend nil)
          (lispm-model nil)
          (confirmed nil))
      (cl-letf (((symbol-function 'lispm-settings--save) #'ignore))
        ;; 1. Without LispM Auth, help text never claims encryption, `key-source'
        ;; is shown, and saving a typed key requires explicit `lispm-ui-confirm'.
        (let ((buf (lispm-model-setup-form)))
          (unwind-protect
              (with-current-buffer buf
                (lispm-ui-form-set 'provider 'openai)
                (should-not (string-search "LispM Auth keeps it encrypted." (buffer-string)))
                (should (assq 'key-source (lispm-ui-form-widgets)))
                (lispm-ui-form-set 'model "gpt-5.4"
                                   'key-source 'typed
                                   'key "sk-plain-123")
                (cl-letf (((symbol-function 'lispm-ui-confirm)
                           (lambda (&rest _) (setq confirmed 'declined) nil)))
                  (should-error (lispm-ui-form-submit) :type 'user-error)
                  (should (eq confirmed 'declined))
                  (should-not (equal (plist-get (lispm-backend-get 'openai) :key) "sk-plain-123")))
                ;; Choosing `auth-source' saves without storing plain text.
                (lispm-ui-form-set 'key-source 'auth-source)
                (lispm-ui-form-submit)
                (should (eq (plist-get (lispm-backend-get 'openai) :key) 'auth-source)))
            (when (buffer-live-p buf) (kill-buffer buf))))
        ;; 2. Cancelling an auto-offered setup form resets `lispm--setup-offered'.
        (setq lispm-backend nil)
        (let ((lispm-setup-on-start t)
              (lispm--setup-offered nil)
              (noninteractive nil)
              (ert--running-tests nil)
              (shown nil))
          (let ((lispm-backend-form-show-function (lambda (b) (push b shown) b)))
            (lispm-maybe-setup-model)
            (should (= (length shown) 1))
            (should lispm--setup-offered)
            ;; Cancelling resets `lispm--setup-offered' so it can be offered again.
            (with-current-buffer (car shown)
              (lispm-ui-form-cancel))
            (should-not lispm--setup-offered)
            (lispm-maybe-setup-model)
            (should (= (length shown) 2))
            (mapc (lambda (b) (when (buffer-live-p b) (kill-buffer b))) shown)))))))

(ert-deftest lispm-usability-audit-test-preset-max-tokens-and-openai-omission ()
  "DeepSeek caps max_tokens at 8192 and OpenAI-compatible presets omit max_tokens."
  (let* ((deepseek (cdr (assq 'deepseek lispm-backend-presets)))
         (ollama (cdr (assq 'ollama lispm-backend-presets)))
         (msg (list (car lispm-test--conversation)))
         (ds-body (lispm-api-envelope-body
                   (lispm-api-request (append '(:features (streaming)) deepseek)
                                      "deepseek-chat" nil "sys" nil msg)))
         (ol-body (lispm-api-envelope-body
                   (lispm-api-request (append '(:features (streaming)) ollama)
                                      "qwen3-coder" nil "sys" nil msg)))
         (explicit-body (lispm-api-envelope-body
                         (lispm-api-request
                          (plist-put (append '(:features (streaming)) (copy-sequence ollama))
                                     :max-tokens 4096)
                          "qwen3-coder" nil "sys" nil msg))))
    (should (eql (alist-get 'max_tokens ds-body) 8192))
    (should-not (assq 'max_tokens ol-body))
    (should (eql (alist-get 'max_tokens explicit-body) 4096))))

(ert-deftest lispm-usability-audit-test-url-normalization-and-models-probe ()
  "Endpoint URLs normalize cleanly and `/models' populates backend forms."
  (should (equal (lispm-backend-normalize-url 'openai "https://proxy.example/v1/chat/completions/")
                 "https://proxy.example/v1"))
  (should (equal (lispm-backend-normalize-url 'openai "https://proxy.example/chat/completions")
                 "https://proxy.example"))
  (should (equal (lispm-backend-normalize-url 'anthropic "https://proxy.example/v1/")
                 "https://proxy.example"))
  (should (equal (lispm-backend-normalize-url 'anthropic "https://proxy.example/v1/messages")
                 "https://proxy.example"))
  (let ((req (lispm-api-prepare-request
              '(:api anthropic :url "https://proxy.example/v1" :key "sk-test")
              '((model . "claude-sonnet-4-6") (messages . [])))))
    (should (equal (plist-get req :url) "https://proxy.example/v1/messages")))
  (lispm-test-env
    (let ((buf (lispm-backend-form)))
      (unwind-protect
          (with-current-buffer buf
            (should (assq 'models (lispm-ui-form-widgets)))
            (should (assq 'max-tokens (lispm-ui-form-widgets)))
            (lispm-ui-form-set 'url "http://127.0.0.1:11434/v1")
            (cl-letf (((symbol-function 'lispm-api-fetch-models)
                       (lambda (_spec cb)
                         (funcall cb '("llama3.3" "qwen3-coder") nil))))
              (lispm-backend-form-fetch-models)
              (should (equal (lispm-ui-form-value 'model) "llama3.3"))
              (should (equal (lispm-ui-form-value 'models) '("qwen3-coder"))))
            ;; Large 500+ list populates scrollable candidates without checking all 500.
            (let ((many (cl-loop for i from 1 to 512 collect (format "gateway-m-%03d" i))))
              (cl-letf (((symbol-function 'lispm-api-fetch-models)
                         (lambda (_spec cb)
                           (funcall cb many nil))))
                (lispm-backend-form-fetch-models)
                (should (equal (lispm-ui-form-value 'models) '("qwen3-coder")))
                (should (string-match-p "1-10 / 513" (buffer-string))))))
        (when (buffer-live-p buf) (kill-buffer buf))))
    (let ((lispm-backends '((openai :api openai :url "https://api.openai.com/v1"
                                    :model "gpt-5.4" :key "sk-test")))
          (lispm-backend 'openai))
      (let ((setup-buf (lispm-model-setup-form)))
        (unwind-protect
            (with-current-buffer setup-buf
              (should-not (assq 'url (lispm-ui-form-widgets)))
              (lispm-model-setup-form-toggle-address)
              (should (assq 'url (lispm-ui-form-widgets))))
          (when (buffer-live-p setup-buf) (kill-buffer setup-buf)))))))

(ert-deftest lispm-usability-audit-test-setup-model-restart-on-auth-failure ()
  "`request-failed' on missing backend or HTTP 401/403 offers `setup-model'."
  (lispm-test-env
    (let* ((agent (lispm-start 'assistant project))
           (setup-invoked nil)
           (cond-401 (lispm-signal agent 'request-failed
                                   "The request failed (HTTP 401): invalid_api_key"
                                   :status 401)))
      (should (memq 'setup-model (plist-get cond-401 :restarts)))
      (let ((lispm-setup-model-function
             (lambda (on-ok _on-cancel)
               (setq setup-invoked t)
               (should (functionp on-ok)))))
        (lispm-restart agent (plist-get cond-401 :id) 'setup-model)
        (should setup-invoked)))))

(ert-deftest lispm-usability-audit-test-chat-kill-query-and-draft-preservation ()
  "Chat buffer confirms interactive kill on active agent/draft and preserves history drafts."
  (lispm-test-env
    (let* ((agent (lispm-start 'assistant project))
           (chat (lispm-chat agent))
           (prompts nil))
      (with-current-buffer chat
        ;; Idle + empty draft never prompts even interactively.
        (let ((noninteractive nil))
          (should (lispm-chat-kill-buffer-query)))
        ;; Unsent draft prompts interactively and blocks kill when declined.
        (lispm-chat-set-input "important draft")
        (let ((noninteractive nil))
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (p) (push p prompts) nil)))
            (should-not (lispm-chat-kill-buffer-query))
            (should prompts)))
        ;; History navigation preserves unsent draft and `M-n' at index nil keeps it.
        (setq lispm-chat--history '("second msg" "first msg")
              lispm-chat--history-index nil)
        (lispm-chat-history-next)
        (should (equal (lispm-chat--input) "important draft"))
        (lispm-chat-history-previous)
        (should (equal (lispm-chat--input) "second msg"))
        (lispm-chat-history-previous)
        (should (equal (lispm-chat--input) "first msg"))
        (lispm-chat-history-next)
        (should (equal (lispm-chat--input) "second msg"))
        (lispm-chat-history-next)
        (should (equal (lispm-chat--input) "important draft"))
        (lispm-chat-set-input "")))))

(ert-deftest lispm-usability-audit-test-simultaneous-approval-ergonomics ()
  "Approval grace window, M-1..M-5 with draft, footer hint, and C-p/C-n work."
  (should (eq (keymap-lookup lispm-chat-approval-map "C-p") #'lispm-chat-choice-previous))
  (should (eq (keymap-lookup lispm-chat-approval-map "C-n") #'lispm-chat-choice-next))
  (lispm-test-env
    (let* ((agent (lispm-start 'assistant project))
           (chat (lispm-chat agent)))
      (setq lispm-test--scripts
            (list (cons (lispm-agent-name agent)
                        (list (lispm-test--msg "tool_use"
                                               (lispm-test--tool "t1" "run_shell"
                                                                 '((command . "make build"))))
                              (lispm-test--msg "end_turn"
                                               (lispm-test--text "Built."))))))
      (lispm-test--chat-type chat "build it")
      (should (lispm-test--wait (lambda () (lispm-waiting-calls agent))))
      (lispm-chat-redraw chat)
      (with-current-buffer chat
        ;; Empty input and whitespace are never approval actions.
        (dolist (draft '("" "  " "\n"))
          (lispm-chat-set-input draft)
          (lispm-chat-return)
          (should (equal (lispm-chat--input) draft))
          (should (lispm-waiting-calls agent)))
        (lispm-chat-set-input "")
        (cl-letf (((symbol-function 'lispm-chat-answer-visible-p) #'always))
          (lispm-chat-next)
          (should (lispm-chat-selected-answer-p))
          (let ((noninteractive nil)
                (executing-kbd-macro nil)
                (this-command #'lispm-chat-return)
                (lispm-chat-approval-grace-seconds 5.0))
            (setq lispm-chat--prompt-shown-at (float-time))
            (should (lispm-chat-prompt-in-grace-p))
            (lispm-chat-return)
            (should (lispm-waiting-calls agent))))
        ;; An explicit shortcut preserves a draft and its cursor.
        (lispm-chat-set-input "follow-up question")
        (backward-char 3)
        (lispm-chat--update-footer)
        (let ((footer (overlay-get lispm-chat--footer 'after-string)))
          (should (string-search "M-1" footer))
          (should (string-search "M-3" footer)))
        (cl-letf (((symbol-function 'lispm-chat-answer-visible-p) #'always))
          (funcall (keymap-lookup lispm-chat-mode-map "M-1")))
        (should (equal (lispm-chat--input) "follow-up question"))
        (should (= (point) (- (point-max) 3)))
        (lispm-chat-set-input ""))
      (should (lispm-test--wait (lispm-test--idle-p agent))))))

(ert-deftest lispm-usability-audit-test-direct-keys-pause-between-requests ()
  "Allow the first shortcut immediately and stop repeats across redraws."
  (lispm-test-env
    (let* ((agent (lispm-start 'assistant project))
           (chat (lispm-chat agent))
           (pending (lispm-agent-pending agent))
           (lispm-chat-approval-grace-seconds 0.25)
           (now 100.0)
           approved)
      (with-current-buffer chat
        (lispm-chat-set-input "keep draft")
        (backward-char 2)
        (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                  ((symbol-function 'lispm-chat-answer-visible-p) #'always)
                  ((symbol-function 'lispm-approve-for)
                   (lambda (_agent id) (push id approved) (remhash id pending))))
          (cl-labels ((show (id)
                        (puthash id (list :name "run_shell" :status 'ask
                                          :input '((command . "example"))) pending)
                        (lispm-chat-redraw-now))
                      (press (key time)
                        (setq now time)
                        (let ((noninteractive nil)
                              (executing-kbd-macro nil)
                              (this-command (keymap-lookup lispm-chat-mode-map key)))
                          (funcall this-command))))
            (show "a")
            (press "M-1" 100.0)
            (show "b")
            (should-error (press "M-1" 100.2) :type 'user-error)
            ;; The held key keeps repeating past the first grace interval.
            (should-error (press "M-1" 100.4) :type 'user-error)
            (should (equal approved '("a")))
            (press "C-c 1" 100.8)
            (show "c")
            (should-error (press "C-c 1" 100.9) :type 'user-error)
            (should (equal approved '("b" "a")))
            (press "C-c 1" 101.3)
            (should (equal approved '("c" "b" "a")))
            (should (equal (lispm-chat--input) "keep draft"))
            (should (= (point) (- (point-max) 2)))
            (lispm-chat-set-input "")))))))

(ert-deftest lispm-usability-audit-test-approval-requires-visible-selection ()
  "Digits type in history and the draft, and a click only selects its own row."
  (lispm-test-env
    (let* ((agent (lispm-start 'assistant project))
           (chat (lispm-chat agent))
           (call (list :name "run_shell" :status 'ask :input '((command . "example"))))
           (key (keymap-lookup lispm-chat-mode-map "1"))
           result)
      (puthash "a" call (lispm-agent-pending agent))
      (with-current-buffer chat
        (lispm-chat-redraw-now)
        (should (= (lispm-chat-answer-count) 3))
        (should-not (string-search "❯" (buffer-string)))
        (cl-letf (((symbol-function 'lispm-approve-for) (lambda (&rest _) (setq result 'yes)))
                  ((symbol-function 'lispm-deny-for)
                   (lambda (_agent _reason id) (setq result (list 'no id))))
                  ((symbol-function 'read-string) (lambda (&rest _) "later")))
          (let ((last-command-event ?1))
            (goto-char (point-min))
            (funcall key)
            (should (equal (lispm-chat--input) "1"))
            (lispm-chat-set-input "")
            (funcall key)
            (should (equal (lispm-chat--input) "1")))
          (cl-letf (((symbol-function 'lispm-chat-answer-visible-p) #'ignore))
            (should-error (funcall (keymap-lookup lispm-chat-mode-map "M-1")) :type 'user-error))
          (should-not result)
          (cl-letf (((symbol-function 'lispm-chat-answer-visible-p) #'always))
            (let ((pos (lispm-chat--answer-position 3)))
              (lispm-chat-click-answer (list 'mouse-1 (list (selected-window) pos '(0 . 0) 0))))
            (should (lispm-chat-selected-answer-p))
            (should (looking-at (regexp-quote "❯ 3. No")))
            (should-not result)
            (lispm-chat-return)
            (should (equal result '(no "a")))
            (should (equal (lispm-chat--input) "1"))))))))

(ert-deftest lispm-usability-audit-test-approval-replacement-resets-before-render ()
  "Replacing a request invalidates previous keys, choices and denial reads."
  (lispm-test-env
    (let* ((agent (lispm-start 'assistant project))
           (chat (lispm-chat agent))
           (pending (lispm-agent-pending agent))
           (call (list :name "run_shell" :status 'ask :asking nil :input '((command . "example"))))
           result)
      (puthash "a" call pending)
      (with-current-buffer chat
        (lispm-chat-redraw-now)
        (cl-letf (((symbol-function 'lispm-chat-answer-visible-p) #'always)
                  ((symbol-function 'lispm-approve-for) (lambda (&rest _) (setq result 'yes)))
                  ((symbol-function 'lispm-deny-for) (lambda (&rest _) (setq result 'no))))
          (lispm-chat-previous)
          (should (looking-at (regexp-quote "❯ 3. No")))
          (remhash "a" pending)
          (puthash "b" call pending)
          (dolist (key '("y" "n" "RET"))
            (should-error (funcall (keymap-lookup lispm-chat-approval-map key)) :type 'user-error))
          (should-error (funcall (keymap-lookup lispm-chat-mode-map "M-1")) :type 'user-error)
          (lispm-chat-redraw-now)
          (should-not lispm-chat--choice)
          (should-not (string-search "❯" (buffer-string)))
          (should-error (lispm-chat-choose) :type 'user-error)
          ;; Same ID, different nested request, even if the labels match.
          (lispm-chat-choice-next)
          (plist-put call :asking (list :name "run_shell" :input '((command . "nested"))))
          (should-error (lispm-chat-choose) :type 'user-error)
          (lispm-chat-redraw-now)
          (should-not lispm-chat--choice)
          (cl-letf (((symbol-function 'read-string)
                     (lambda (&rest _)
                       (puthash "b" (copy-sequence call) pending)
                       (lispm-chat-redraw-now)
                       "later")))
            (should-error (lispm-chat-answer 3) :type 'user-error))
          (should-not result))))))

(ert-deftest lispm-usability-audit-test-context-overflow-and-html-error-cleaning ()
  "HTTP 400 context-length errors route to `context-full' and HTML errors are cleaned."
  (should (equal (lispm-api-clean-error-body
                  502 "<!DOCTYPE html><html><head><title>502 Bad Gateway</title></head><body>nginx</body></html>")
                 "HTTP 502: Bad Gateway"))
  (should (lispm--context-overflow-error-p
           '(:status 400 :type "invalid_request_error"
             :message "prompt is too long: 205000 tokens > 200000 maximum")))
  (should (lispm--context-overflow-error-p
           '(:status 400 :type "context_length_exceeded"
             :message "This model's maximum context length is 128000 tokens.")))
  (lispm-test-env
    (let ((agent (lispm-start 'assistant project)))
      (setq lispm-test--scripts
            (list (cons (lispm-agent-name agent)
                        (list (lispm-test--failure
                               400 "context_length_exceeded"
                               "This model's maximum context length is 128000 tokens.")))))
      (lispm-tell agent "hello")
      (should (lispm-test--wait (lambda () (lispm-agent-condition agent))))
      (should (eq (plist-get (lispm-agent-condition agent) :type) 'context-full))
      (should (memq 'compact (plist-get (lispm-agent-condition agent) :restarts))))))

(ert-deftest lispm-usability-audit-test-clean-code-block-copy ()
  "Copying fenced code blocks via M-w or C-c M-w strips chat padding cleanly."
  (lispm-test-env
    (let* ((agent (lispm-start 'assistant project))
           (chat (lispm-chat agent))
           (kill-ring nil))
      (setq lispm-test--scripts
            (list (cons (lispm-agent-name agent)
                        (list (lispm-test--msg
                               "end_turn"
                               (lispm-test--text
                                "Example:\n```python\ndef compute(x):\n    return x + 1\n```"))))))
      (lispm-test--chat-type chat "show python")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (lispm-chat-redraw chat)
      (with-current-buffer chat
        ;; 1. `C-c M-w' (`lispm-chat-copy-code-block') from composer copies clean block.
        (goto-char (point-max))
        (should (eq (keymap-lookup lispm-chat-mode-map "C-c M-w")
                    #'lispm-chat-copy-code-block))
        (lispm-chat-copy-code-block)
        (should (equal (current-kill 0 t) "def compute(x):\n    return x + 1"))
        ;; 2. `filter-buffer-substring' (`M-w') over indented buffer lines strips
        ;; the 4-space chat padding while keeping 4-space Python indentation!
        (goto-char (point-min))
        (search-forward "def compute(x):")
        (let ((beg (line-beginning-position))
              (end (save-excursion (forward-line 1) (line-end-position))))
          (should (equal (filter-buffer-substring beg end)
                         "def compute(x):\n    return x + 1")))))))

(ert-deftest lispm-usability-audit-test-shell-classifier-wrappers-and-paths ()
  "Shell read-only classifier unwraps safe env, nice, timeout, and system bin paths."
  (dolist (cmd '("LC_ALL=C git status"
                 "FOO=bar BAZ=1 /usr/bin/rg needle"
                 "env -u GIT_PAGER LC_ALL=C /bin/ls -la"
                 "nice -n 10 /usr/local/bin/rg pattern"
                 "/opt/homebrew/bin/timeout 30 git diff"
                 "gtimeout --preserve-status -k 5s 15s /usr/bin/git log -n 3"))
    (should (lispm-shell-read-only-p cmd)))
  (dolist (unsafe '("FOO=bar"
                    "LD_PRELOAD=/tmp/evil.so ls"
                    "DYLD_INSERT_LIBRARIES=/tmp/evil.dylib ls"
                    "GIT_SSH_COMMAND='rm -rf /' git status"
                    "GIT_EXTERNAL_DIFF=evil git diff"
                    "PATH=/tmp:$PATH ls"
                    "./ls"
                    "../bin/ls"
                    "/tmp/ls"
                    "timeout 10 rm -rf build"
                    "env -S 'rm -rf x' ls"))
    (should-not (lispm-shell-read-only-p unsafe))))

(ert-deftest lispm-usability-audit-test-slash-commands-and-completion ()
  "Slash commands are case-insensitive, reject typos locally, and complete arguments."
  (lispm-test-env
    (let* ((lispm-backends '((openai :api openai :url "https://api.openai.com/v1"
                                     :model "gpt-5.4" :models ("gpt-5.4-mini") :key "sk-test")))
           (lispm-backend 'openai)
           (agent (lispm-start 'assistant project))
           (chat (lispm-chat agent)))
      (lispm-test--write (expand-file-name "notes.org" project) "* Notes\n")
      (with-current-buffer chat
        ;; Case-insensitive menu & dispatch.
        (lispm-chat-set-input "/MOD")
        (should (equal (caar (lispm-chat--menu)) "model"))
        (lispm-chat-set-input "/MODEL gpt-5.4-mini")
        (lispm-chat-send)
        (should (equal (lispm-agent-model agent) "gpt-5.4-mini"))
        ;; Unrecognized `/typo' signals `user-error' and keeps draft intact!
        (lispm-chat-set-input "/typo arg")
        (should-error (lispm-chat-send) :type 'user-error)
        (should (equal (lispm-chat--input) "/typo arg"))
        ;; Multi-segment file path at start of message is NOT treated as a slash command.
        (should-not (lispm-chat-slash-token "/etc/hosts is readable"))
        ;; Argument completion for `/model ', `/sandbox ', and `/attach '.
        (lispm-chat-set-input "/model ")
        (let ((capf (lispm-chat-complete)))
          (should (member "gpt-5.4-mini" (nth 2 capf))))
        (lispm-chat-set-input "/sandbox ")
        (let ((capf (lispm-chat-complete)))
          (should (member "middle" (nth 2 capf)))
          (should (member "edit" (nth 2 capf))))
        (lispm-chat-set-input "/attach ")
        (let ((capf (lispm-chat-complete)))
          (should (test-completion "notes.org" (nth 2 capf))))
        (lispm-chat-set-input "")))))

(ert-deftest lispm-usability-audit-test-office-i18n-legend-and-toggle-keys ()
  "Office binds `?', `C-c C-o'/`C-c O', and translates strings in non-English locales."
  (should (eq (keymap-lookup lispm-office-mode-map "?") #'lispm-office-legend))
  (should (eq (keymap-lookup lispm-chat-mode-map "C-c C-o") #'lispm-office-switch))
  (should (eq (keymap-lookup lispm-chat-mode-map "C-c O") #'lispm-office-switch))
  (should (eq (keymap-lookup lispm-office-mode-map "C-c C-o") #'lispm-office-switch))
  (lispm-test-env
    (let ((lispm-office-layout-file nil)
          (lispm-office-display-function #'ignore)
          (lispm-agents-show-function #'ignore))
      (unwind-protect
          (let* ((agent (lispm-start 'assistant project))
                 (chat (lispm-chat agent))
                 (office (with-current-buffer chat (lispm-office-switch))))
            (should (buffer-live-p office))
            (with-current-buffer office
              (should (derived-mode-p 'lispm-office-mode))
              (should (string-match-p "Office legend" (lispm-office-legend))))
            (let ((lispm-kit-i18n--catalogs nil)
                  (lispm-language 'fr))
              (with-current-buffer office
                (lispm-office-refresh)
                (should (string-match-p "Bureau LispM" (buffer-string)))
                (should (string-match-p "Légende du Bureau" (lispm-office-legend))))
              (let ((insp (lispm-office-inspect-open (list 'lispm (lispm-agent-id agent)))))
                (unwind-protect
                    (with-current-buffer insp
                      (should (string-match-p "Projet:[[:space:]]+" (buffer-string))))
                  (when (buffer-live-p insp) (kill-buffer insp))))))
        (dolist (buf (copy-sequence lispm-office--buffers))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

(ert-deftest lispm-usability-audit-test-sandbox-node-version-gate ()
  "Sandbox rejects Node.js < 22.12.0 instead of reporting ready."
  (should-not (lispm-sandbox--node-version-supported-p "v18.20.4\n"))
  (should-not (lispm-sandbox--node-version-supported-p "v20.17.0\n"))
  (should-not (lispm-sandbox--node-version-supported-p "v22.11.0\n"))
  (should (lispm-sandbox--node-version-supported-p "v22.12.0\n"))
  (should (lispm-sandbox--node-version-supported-p "v23.5.0\n"))
  (lispm-test-env
    (let* ((bin (make-temp-file "lispm-fake-node-" t))
           (old-node (expand-file-name "node" bin))
           (lispm-sandbox-srt-program nil)
           (lispm-sandbox--node-cache nil)
           (lispm-sandbox--install-failure nil))
      (unwind-protect
          (progn
            (with-temp-file old-node
              (insert "#!/bin/sh\necho v20.11.1\n"))
            (set-file-modes old-node #o755)
            (make-directory (lispm-sandbox--directory "srt/node_modules/@anthropic-ai/sandbox-runtime") t)
            (with-temp-file (lispm-sandbox--package-file "package.json")
              (insert (format "{\"version\": %S}\n" lispm-sandbox-srt-version)))
            (let ((exec-path (list bin "/bin" "/usr/bin")))
              (should-not (lispm-sandbox--srt))
              (lispm-sandbox-install)
              (should (equal (car (lispm-sandbox-srt-status)) 'failed))
              (should (string-match-p "22\\.12" (cdr (lispm-sandbox-srt-status))))))
        (delete-directory bin t)))))

(provide 'lispm-usability-audit-test)
;;; lispm-usability-audit-test.el ends here
