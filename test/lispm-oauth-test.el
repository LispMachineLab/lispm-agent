;;; lispm-oauth-test.el --- Tests for generic OAuth & subscription providers  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-core)
(require 'lispm-anthropic)
(require 'lispm-openai-responses)
(require 'lispm-api)
(require 'lispm-settings)
(require 'lispm-oauth)
(require 'lispm-oauth-flows)
(require 'lispm-oauth-providers)
(require 'lispm-backend-form)

(defun lispm-oauth-test--make-jwt (exp)
  "Construct an unsigned JWT-shaped token whose payload carries EXP."
  (let* ((hdr (lispm-oauth-base64url-encode "{\"alg\":\"none\"}"))
         (pay (lispm-oauth-base64url-encode (format "{\"exp\":%d}" exp))))
    (concat hdr "." pay ".sig")))

(defmacro lispm-oauth-test--with-temp-store (&rest body)
  "Run BODY with isolated `lispm-directory' and `lispm-oauth-fallback-directory'."
  (declare (indent 0))
  (let ((tmp (make-symbol "tmp"))
        (oauth-dir (make-symbol "oauth-dir")))
    `(let* ((,tmp (make-temp-file "lispm-oauth-test-" t))
            (,oauth-dir (make-temp-file "lispm-oauth-fallback-" t))
            (lispm-directory ,tmp)
            (lispm-oauth-fallback-directory ,oauth-dir)
            (lispm-secret-available-functions nil)
            (lispm-secret-get-functions nil)
            (lispm-secret-set-functions nil)
            (lispm-secret-delete-functions nil)
            (lispm-secret-exists-functions nil))
       (unwind-protect
           (progn ,@body)
         (lispm-oauth-cancel-login)
         (delete-directory ,tmp t)
         (delete-directory ,oauth-dir t)))))

(ert-deftest lispm-oauth-all-six-providers-registered ()
  "Grok, Qwen, Codex, Copilot, Claude, and Antigravity OAuth providers are registered."
  (dolist (id '(grok-subscription qwen-subscription codex-subscription
                copilot-subscription claude-subscription antigravity-subscription))
    (should (lispm-oauth-get-provider id))
    (should (assq id lispm-backend-presets))
    (should (eq (lispm-backend-form--key-source (cdr (assq id lispm-backend-presets)))
                'oauth)))
  (should (assq 'xai lispm-backend-presets))
  ;; Review fix #1: `oauth' is always present in key-source choices.
  (should (assq 'oauth (lispm-backend-form--key-source-choices 'secret)))
  (should (assq 'oauth (lispm-backend-form--key-source-choices 'typed)))
  ;; Antigravity loopback authorize URL includes offline + consent params and optional secret.
  (let* ((lispm-antigravity-oauth-client-id "test-ag-client.apps.googleusercontent.com")
         (lispm-antigravity-oauth-client-secret "test-ag-secret")
         (ag (lispm-oauth-get-provider 'antigravity-subscription))
         (url (lispm-oauth-flows--authorize-url
               ag "http://localhost:51121/oauth-callback" "chal" "st")))
    (should (string-search "accounts.google.com/o/oauth2/v2/auth" url))
    (should (string-search "access_type=offline" url))
    (should (string-search "prompt=consent" url))
    (should (equal (lispm-oauth-client-secret ag) "test-ag-secret"))))

(ert-deftest lispm-oauth-origin-validation-and-token-leak-guard ()
  "Origin validator pins HTTPS origins and `lispm-oauth-token' refuses off-origin URLs."
  (let ((grok (lispm-oauth-get-provider 'grok-subscription)))
    (should (lispm-oauth-valid-origin-p "https://auth.x.ai/oauth2/token" grok))
    (should (lispm-oauth-valid-origin-p "https://api.x.ai/v1" grok))
    (should-not (lispm-oauth-valid-origin-p "https://cli-chat-proxy.grok.com/v1" grok))
    (should (lispm-oauth-valid-origin-p "https://cli-chat-proxy.grok.com/v1" grok t))
    (should (eq (lispm-oauth-url-problem "http://auth.x.ai/oauth2/token" grok) 'scheme))
    (should (eq (lispm-oauth-url-problem "https://evil.example.com/token" grok) 'origin))
    (should (eq (lispm-oauth-url-problem "https://user:pass@auth.x.ai/token" grok) 'authority))
    (should (eq (lispm-oauth-url-problem "https://evil\\@auth.x.ai/token" grok) 'authority))
    (should (eq (lispm-oauth-url-problem "https://cli-chat-proxy.grok.com:8443/v1" grok t) 'port))
    (should (lispm-grok-oauth-retired-token-endpoint-p "https://auth.x.ai/oauth/token"))
    (should-not (lispm-grok-oauth-retired-token-endpoint-p "https://auth.x.ai/oauth2/token")))
  ;; Review fix #6: `lispm-api-key' passes backend so off-origin URL is refused.
  (lispm-oauth-test--with-temp-store
    (let ((fresh (lispm-oauth-test--make-jwt (+ (truncate (float-time)) 20000))))
      (lispm-oauth-save-tokens
       'grok-subscription
       (lispm-oauth-tokens-create :access-token fresh :refresh-token "r1"))
      (should (equal (lispm-api-key (list :url "https://cli-chat-proxy.grok.com/v1"
                                          :key #'lispm-grok-oauth-token))
                     fresh))
      (should-error
       (lispm-api-key (list :url "https://evil.example.com/v1"
                            :key #'lispm-grok-oauth-token))
       :type 'lispm-oauth-error))))

(ert-deftest lispm-oauth-headers-merge-and-anthropic-bearer ()
  "Grok proxy headers merge cleanly, and Claude OAuth uses Bearer + merged beta header."
  (let* ((grok-backend (list :api 'openai
                             :url "https://cli-chat-proxy.grok.com/v1"
                             :key "tok-123"
                             :headers #'lispm-grok-oauth-headers))
         (env (lispm-api-make-envelope '((model . "grok-4.6"))
                                       :headers '("x-grok-client-version: 9.9.9")))
         (prep (lispm-api-prepare-request grok-backend env)))
    (should (member "X-XAI-Token-Auth: xai-grok-cli" (plist-get prep :headers)))
    (should (member "x-grok-client-version: 9.9.9" (plist-get prep :headers)))
    (should-not (member (concat "x-grok-client-version: " lispm-grok-client-version)
                        (plist-get prep :headers))))
  ;; Claude OAuth: Bearer auth + merged anthropic-beta
  (let* ((claude-backend (list :api 'anthropic
                               :url "https://api.anthropic.com"
                               :key "sk-ant-oat01-test-token"
                               :headers #'lispm-claude-oauth-headers))
         (env (lispm-api-make-envelope
               '((model . "claude-opus-5-5"))
               :headers '("anthropic-beta: thinking-binding-controls-2026-08-01")))
         (prep (lispm-api-prepare-request claude-backend env))
         (hdrs (plist-get prep :headers)))
    (should (member "authorization: Bearer sk-ant-oat01-test-token" hdrs))
    (should-not (cl-some (lambda (h) (string-prefix-p "x-api-key:" h)) hdrs))
    (let ((beta (cl-find-if (lambda (h) (string-prefix-p "anthropic-beta:" h)) hdrs)))
      (should beta)
      (should (string-search "oauth-2025-04-20" beta))
      (should (string-search "thinking-binding-controls-2026-08-01" beta)))))

(ert-deftest lispm-oauth-pkce-and-jwt-expiry ()
  "PKCE S256 challenge matches verifier SHA-256 and JWT exp window is accurate."
  (pcase-let ((`(,verifier . ,challenge) (lispm-oauth-pkce-generate)))
    (should (> (length verifier) 30))
    (should (equal challenge
                   (lispm-oauth-base64url-encode
                    (secure-hash 'sha256 verifier nil nil t)))))
  (let* ((now 1700000000.0)
         (soon (lispm-oauth-test--make-jwt (+ (truncate now) 1800)))
         (far (lispm-oauth-test--make-jwt (+ (truncate now) 10800))))
    (should (eql (lispm-oauth-jwt-exp soon) (float (+ (truncate now) 1800))))
    (should (lispm-oauth-expiring-p
             (lispm-oauth-tokens-create :access-token soon :refresh-token "r") now 3600))
    (should-not (lispm-oauth-expiring-p
                 (lispm-oauth-tokens-create :access-token far :refresh-token "r") now 3600))))

(ert-deftest lispm-oauth-storage-refresh-and-error-conditions ()
  "Atomic 0600 fallback storage, proactive refresh, and 403/401 conditions work."
  (lispm-oauth-test--with-temp-store
    (let ((expired (lispm-oauth-test--make-jwt 1000))
          (fresh (lispm-oauth-test--make-jwt (+ (truncate (float-time)) 20000))))
      (should-not (lispm-oauth-authenticated-p 'grok-subscription))
      (lispm-oauth-save-tokens
       'grok-subscription
       (lispm-oauth-tokens-create
        :access-token expired
        :refresh-token "ref-old"
        :token-endpoint "https://auth.x.ai/oauth/token"))
      (should (lispm-oauth-authenticated-p 'grok-subscription))
      (let ((fallback (lispm-oauth-fallback-file 'grok-subscription)))
        (should-not (file-in-directory-p fallback lispm-directory))
        (should (file-in-directory-p fallback lispm-oauth-fallback-directory))
        (should (eql (logand (file-modes fallback) #o777) #o600)))
      (let ((lispm-oauth-http-function
             (lambda (_method url _hdrs _body _timeout)
               (cond
                ((equal url "https://auth.x.ai/.well-known/openid-configuration")
                 (cons 200 "{\"token_endpoint\":\"https://auth.x.ai/oauth2/token\"}"))
                ((equal url "https://auth.x.ai/oauth2/token")
                 (cons 200 (format "{\"access_token\":\"%s\",\"refresh_token\":\"ref-new\",\"expires_in\":21600}"
                                   fresh)))
                (t (cons 404 ""))))))
        (should (equal (lispm-grok-oauth-token) fresh))
        (should (equal (lispm-oauth-tokens-refresh-token
                        (lispm-oauth-load-tokens 'grok-subscription))
                       "ref-new")))
      (let ((lispm-oauth-http-function (lambda (&rest _) (cons 403 "tier denied"))))
        (should-error (lispm-oauth-refresh 'grok-subscription) :type 'lispm-oauth-tier-denied))
      (let ((lispm-oauth-http-function (lambda (&rest _) (cons 401 "invalid_grant"))))
        (should-error (lispm-oauth-refresh 'grok-subscription) :type 'lispm-oauth-relogin-required))
      (lispm-grok-logout)
      (should-not (lispm-oauth-authenticated-p 'grok-subscription)))))

(ert-deftest lispm-oauth-async-device-code-and-stale-cancellation ()
  "Device-code flow uses async discovery, handles slow_down, and drops cancelled callbacks."
  (lispm-oauth-test--with-temp-store
    (let ((lispm-backends (copy-tree lispm-backends))
          (lispm-backend nil)
          (lispm-model nil)
          (fresh (lispm-oauth-test--make-jwt (+ (truncate (float-time)) 20000)))
          (scheduled nil)
          (done nil)
          (deferred-cb nil)
          (polls 0))
      (cl-letf (((symbol-function 'lispm-oauth-flows--schedule-poll)
                 (lambda (st) (setq scheduled st)))
                ((symbol-function 'customize-save-variable)
                 (lambda (var val) (set var val))))
        ;; Verify stale in-flight callback is ignored after `lispm-oauth-cancel-login'.
        (let ((lispm-oauth-http-async-function
               (lambda (_m _u _h _b _t cb) (setq deferred-cb cb))))
          (lispm-oauth-login 'grok-subscription :no-browser t)
          (should deferred-cb)
          (lispm-oauth-cancel-login)
          (funcall deferred-cb 200 "{\"token_endpoint\":\"https://auth.x.ai/oauth2/token\"}")
          (should-not scheduled))
        ;; Full async Grok device-code login
        (let ((lispm-oauth-http-async-function
               (lambda (_m url _h _b _t cb)
                 (cond
                  ((equal url "https://auth.x.ai/.well-known/openid-configuration")
                   (funcall cb 200 "{\"token_endpoint\":\"https://auth.x.ai/oauth2/token\"}"))
                  ((equal url "https://auth.x.ai/oauth2/device/code")
                   (funcall cb 200
                            "{\"device_code\":\"d1\",\"user_code\":\"ABCD-1234\",\"verification_uri\":\"https://auth.x.ai/device\",\"expires_in\":600,\"interval\":1}"))
                  ((equal url "https://auth.x.ai/oauth2/token")
                   (cl-incf polls)
                   (pcase polls
                     (1 (funcall cb 400 "{\"error\":\"slow_down\"}"))
                     (_ (funcall cb 200
                                 (format "{\"access_token\":\"%s\",\"refresh_token\":\"r1\",\"expires_in\":21600}"
                                         fresh)))))))))
          (lispm-oauth-login 'grok-subscription :no-browser t :activate t
                             :on-complete (lambda (tok err) (setq done (cons tok err))))
          (should scheduled)
          (let ((st scheduled))
            (setq scheduled nil)
            (lispm-oauth-flows--poll-step st)
            (should (eql (plist-get scheduled :interval) 6)))
          (let ((st scheduled))
            (setq scheduled nil)
            (lispm-oauth-flows--poll-step st)
            (should-not scheduled)
            (should (lispm-oauth-tokens-p (car done)))
            (should-not (cdr done))
            (should (eq lispm-backend 'grok-subscription))
            (should (eq (plist-get (lispm-model-status) :state) 'ready))))))))

(ert-deftest lispm-oauth-qwen-pkce-copilot-exchange-and-claude-paste ()
  "Qwen sends PKCE on device-code, Copilot exchanges session token, Claude exchanges JSON code."
  (lispm-oauth-test--with-temp-store
    (let ((lispm-backends (copy-tree lispm-backends))
          (lispm-backend nil)
          (lispm-model nil)
          (seen-qwen-bodies nil)
          (scheduled nil))
      (cl-letf (((symbol-function 'lispm-oauth-flows--schedule-poll)
                 (lambda (st) (setq scheduled st)))
                ((symbol-function 'customize-save-variable)
                 (lambda (var val) (set var val))))
        ;; 1. Qwen PKCE device-code
        (let ((lispm-oauth-http-async-function
               (lambda (_m url _h body _t cb)
                 (push (cons url body) seen-qwen-bodies)
                 (cond
                  ((string-search "device/code" url)
                   (funcall cb 200 "{\"device_code\":\"qd\",\"user_code\":\"Q1\",\"verification_uri\":\"https://chat.qwen.ai/verify\",\"expires_in\":300,\"interval\":1}"))
                  (t
                   (funcall cb 200 "{\"access_token\":\"qwen-at\",\"refresh_token\":\"qwen-rt\",\"expires_in\":3600}"))))))
          (lispm-oauth-login 'qwen-subscription :no-browser t :register nil)
          (should (string-search "code_challenge=" (cdr (assoc "https://chat.qwen.ai/api/v1/oauth2/device/code" seen-qwen-bodies))))
          (lispm-oauth-flows--poll-step scheduled)
          (should (string-search "code_verifier=" (cdr (assoc "https://chat.qwen.ai/api/v1/oauth2/token" seen-qwen-bodies))))
          (should (equal (lispm-qwen-oauth-token) "qwen-at")))
        ;; 2. Copilot device-code + async session token exchange
        (let ((lispm-oauth-http-async-function
               (lambda (_m url _h _b _t cb)
                 (cond
                  ((string-search "device/code" url)
                   (funcall cb 200 "{\"device_code\":\"cd\",\"user_code\":\"C1\",\"verification_uri\":\"https://github.com/login/device\",\"expires_in\":300,\"interval\":1}"))
                  ((equal url lispm-copilot-token-exchange-url)
                   (funcall cb 200 (format "{\"token\":\"copilot-sess-1\",\"expires_at\":%d}"
                                           (+ (truncate (float-time)) 1800))))
                  (t
                   (funcall cb 200 "{\"access_token\":\"gho_test_token\"}"))))))
          (setq scheduled nil)
          (lispm-oauth-login 'copilot-subscription :no-browser t :register nil)
          (lispm-oauth-flows--poll-step scheduled)
          (should (equal (lispm-copilot-oauth-token) "copilot-sess-1"))
          (should (equal (lispm-oauth-tokens-refresh-token
                          (lispm-oauth-load-tokens 'copilot-subscription))
                         "gho_test_token")))
        ;; 3. Claude PKCE code-paste: validates state and exchanges JSON code
        (let* ((seen-claude-body nil)
               (rejected-err nil)
               (lispm-oauth-http-async-function
                (lambda (_m url _h body _t cb)
                  (should (equal url "https://console.anthropic.com/v1/oauth/token"))
                  (setq seen-claude-body body)
                  (funcall cb 200 "{\"access_token\":\"sk-ant-oat01-ok\",\"refresh_token\":\"cl-rt\",\"expires_in\":3600}"))))
          (cl-letf (((symbol-function 'lispm-oauth-random-token)
                     (lambda (&optional _n) "expected-state-456")))
            ;; Missing or mismatched state is rejected before hitting the token endpoint.
            (lispm-oauth-login 'claude-subscription :no-browser t :register nil
                               :pasted-code "authcode123#wrong-state"
                               :on-complete (lambda (_tok err) (setq rejected-err err)))
            (should rejected-err)
            (should-not seen-claude-body)
            (setq rejected-err nil)
            (lispm-oauth-login 'claude-subscription :no-browser t :register nil
                               :pasted-code "authcode-without-state"
                               :on-complete (lambda (_tok err) (setq rejected-err err)))
            (should rejected-err)
            (should-not seen-claude-body)
            ;; Matching code#state succeeds.
            (lispm-oauth-login 'claude-subscription :no-browser t :register nil
                               :pasted-code "authcode123#expected-state-456")
            (should (string-search "\"code\":\"authcode123\"" seen-claude-body))
            (should (equal (lispm-claude-oauth-token) "sk-ant-oat01-ok"))))))))

(ert-deftest lispm-openai-responses-request-stream-and-whole ()
  "OpenAI Responses encoder, SSE stream decoder, whole decoder, and Codex endpoint work."
  (let* ((codex-preset (cdr (assq 'codex-subscription lispm-backend-presets)))
         (backend (append (list :key "tok-codex" :max-tokens 2048) codex-preset))
         (tools '(((name . "read_file")
                   (description . "Read a file")
                   (input_schema . ((type . "object")
                                    (properties . ((path . ((type . "string"))))))))))
         (messages '(((role . "user") (content . "Check foo.el"))
                     ((role . "assistant")
                      (content . [((type . "text") (text . "Reading..."))
                                  ((type . "tool_use")
                                   (id . "call_1")
                                   (name . "read_file")
                                   (input . ((path . "foo.el"))))]))
                     ((role . "user")
                      (content . [((type . "tool_result")
                                   (tool_use_id . "call_1")
                                   (content . "contents"))]))))
         (env (lispm-openai-responses-request
               backend "gpt-5.4" "medium" "Be brief." tools messages))
         (req (lispm-api-envelope-body env))
         (prep (lispm-api-prepare-request backend env)))
    (should (eq (plist-get codex-preset :api) 'openai-responses))
    (should (equal (plist-get prep :url) "https://chatgpt.com/backend-api/codex/responses"))
    (should (equal (alist-get 'model req) "gpt-5.4"))
    (should (equal (alist-get 'instructions req) "Be brief."))
    (should (eql (alist-get 'max_output_tokens req) 2048))
    (should (equal (alist-get 'effort (alist-get 'reasoning req)) "medium"))
    (should (vectorp (alist-get 'input req)))
    (should (vectorp (alist-get 'tools req)))
    (should (equal (alist-get 'type (aref (alist-get 'tools req) 0)) "function")))
  ;; Streaming Responses SSE decoder.
  (let* ((deltas nil)
         (on-delta (lambda (kind text) (push (cons kind text) deltas)))
         (state (lispm-openai-responses-stream-create))
         (sse (concat
               "data: {\"type\":\"response.reasoning_summary_text.delta\",\"delta\":\"Thinking...\"}\n\n"
               "data: {\"type\":\"response.output_text.delta\",\"delta\":\"Hello \"}\n\n"
               "data: {\"type\":\"response.output_text.delta\",\"delta\":\"world\"}\n\n"
               "data: {\"type\":\"response.output_item.added\",\"item\":{\"type\":\"function_call\",\"id\":\"item_1\",\"call_id\":\"fc_1\",\"name\":\"read_file\",\"arguments\":\"\"}}\n\n"
               "data: {\"type\":\"response.function_call_arguments.delta\",\"item_id\":\"item_1\",\"delta\":\"{\\\"path\\\":\\\"a.el\\\"}\"}\n\n")))
    (lispm-openai-responses-feed state sse on-delta)
    (should-not (lispm-openai-responses-complete-p state))
    (lispm-openai-responses-feed
     state
     "data: {\"type\":\"response.completed\",\"response\":{\"status\":\"completed\",\"usage\":{\"input_tokens\":10,\"output_tokens\":5,\"input_tokens_details\":{\"cached_tokens\":3}}}}\n\n"
     on-delta)
    (should (lispm-openai-responses-complete-p state))
    (let* ((res (lispm-openai-responses-result state))
           (blocks (append (alist-get 'content res) nil))
           (usage (alist-get 'usage res)))
      (should (equal (alist-get 'stop_reason res) "tool_use"))
      (should (equal (alist-get 'input_tokens usage) 7))
      (should (equal (alist-get 'output_tokens usage) 5))
      (should (equal (alist-get 'cache_read_input_tokens usage) 3))
      (should (cl-some (lambda (b) (and (equal (alist-get 'type b) "text")
                                        (equal (alist-get 'text b) "Hello world")))
                       blocks))
      (should (cl-some (lambda (b) (and (equal (alist-get 'type b) "tool_use")
                                        (equal (alist-get 'id b) "fc_1")
                                        (equal (alist-get 'name b) "read_file")
                                        (equal (alist-get 'path (alist-get 'input b)) "a.el")))
                       blocks))
      (should (member '(thinking . "Thinking...") deltas))
      (should (member '(text . "Hello ") deltas))))
  ;; Whole Responses JSON decoder.
  (let* ((res (lispm-openai-responses-whole
               (lispm-json-decode
                "{\"status\":\"completed\",\"output\":[{\"type\":\"reasoning\",\"summary\":[{\"type\":\"summary_text\",\"text\":\"Plan\"}]},{\"type\":\"message\",\"content\":[{\"type\":\"output_text\",\"text\":\"Done\"}]}],\"usage\":{\"input_tokens\":4,\"output_tokens\":2}}")))
         (blocks (append (alist-get 'content res) nil)))
    (should (equal (alist-get 'stop_reason res) "end_turn"))
    (should (cl-some (lambda (b) (and (equal (alist-get 'type b) "text")
                                      (equal (alist-get 'text b) "Done")))
                     blocks))))

(ert-deftest lispm-oauth-curl-headers-off-argv ()
  "OAuth curl arguments pass headers via stdin `--config -' rather than argv."
  (let* ((args (lispm-oauth--curl-args "POST" "https://auth.x.ai/oauth2/token" 15 "/tmp/body"))
         (cfg (lispm-api-curl-config
               '("Authorization: Bearer secret-tok" "Accept: application/json"))))
    (should (member "--config" args))
    (should (member "-" args))
    (should-not (member "-H" args))
    (should-not (cl-some (lambda (a) (string-search "secret-tok" a)) args))
    (should (string-search "secret-tok" cfg))))

(ert-deftest lispm-oauth-loopback-chunk-buffering-and-timer-cleanup ()
  "Loopback callback buffers fragmented HTTP chunks and cleans up timer and server."
  (let* ((server-deleted nil)
         (client-bufs (make-hash-table :test 'equal))
         (timer (run-at-time 300 nil #'ignore))
         (exchanged nil)
         (lispm-oauth-flows--generation 7)
         (lispm-oauth-flows--loopback-server 'fake-listener)
         (lispm-oauth-flows--poll-timer timer)
         (state (list :generation 7
                      :provider (lispm-oauth-get-provider 'codex-subscription)))
         (client 'fake-client))
    (unwind-protect
        (cl-letf (((symbol-function 'process-get)
                   (lambda (p k) (gethash (cons p k) client-bufs)))
                  ((symbol-function 'process-put)
                   (lambda (p k v) (puthash (cons p k) v client-bufs)))
                  ((symbol-function 'processp)
                   (lambda (p) (eq p 'fake-listener)))
                  ((symbol-function 'process-live-p)
                   (lambda (p) (eq p 'fake-listener)))
                  ((symbol-function 'delete-process)
                   (lambda (p) (when (eq p 'fake-listener) (setq server-deleted t))))
                  ((symbol-function 'process-send-string) #'ignore)
                  ((symbol-function 'lispm-oauth-flows--exchange-code)
                   (lambda (_st code redir) (setq exchanged (list code redir)))))
          (lispm-oauth-flows--handle-loopback-chunk
           client "GET /auth/call" state "/auth/callback" "xyz" "http://localhost:1455/auth/callback")
          (should-not exchanged)
          (should-not server-deleted)
          (lispm-oauth-flows--handle-loopback-chunk
           client "back?code=abc&state=xyz HTTP/1.1\r\nHost: localhost\r\n\r\n"
           state "/auth/callback" "xyz" "http://localhost:1455/auth/callback")
          (should (equal exchanged '("abc" "http://localhost:1455/auth/callback")))
          (should server-deleted)
          (should-not lispm-oauth-flows--loopback-server)
          (should-not lispm-oauth-flows--poll-timer)
          (should-not (memq timer timer-list)))
      (when (timerp timer) (cancel-timer timer)))))

(ert-deftest lispm-oauth-clear-tokens-signals-on-failure ()
  "Logout signals `lispm-oauth-error' if fallback deletion fails."
  (lispm-oauth-test--with-temp-store
    (lispm-oauth-save-tokens
     'grok-subscription
     (lispm-oauth-tokens-create :access-token "at" :refresh-token "rt"))
    (cl-letf (((symbol-function 'delete-file)
               (lambda (&rest _) (signal 'file-error '("Permission denied")))))
      (should-error (lispm-oauth-clear-tokens 'grok-subscription)
                    :type 'lispm-oauth-error))))

(ert-deftest lispm-api-key-preserves-zero-arg-callback ()
  "`lispm-api-key' calls plain 0-arg callbacks with 0 args and OAuth callbacks with BACKEND."
  (let ((zero-arg-fn (lambda () "plain-secret")))
    (should (equal (lispm-api-key (list :url "https://example.com" :key zero-arg-fn))
                   "plain-secret")))
  (should (get #'lispm-grok-oauth-token 'lispm-api-key-accepts-backend)))

(ert-deftest lispm-backend-form-oauth-custom-name-features-and-header-cleanup ()
  "Custom-named OAuth presets keep key/features; switching to API key strips OAuth headers."
  (let ((lispm-backends (copy-tree lispm-backends))
        (lispm-backend nil)
        (lispm-model nil))
    (cl-letf (((symbol-function 'customize-save-variable)
               (lambda (var val) (set var val))))
      ;; 1. Add custom-named Codex OAuth backend from preset.
      (lispm-backend-form--submit
       nil
       '((preset . codex-subscription)
         (name . "my-codex")
         (api . openai-responses)
         (url . "https://chatgpt.com/backend-api/codex")
         (model . "gpt-5.4")
         (max-tokens . "")
         (key-source . oauth)
         (use . nil)))
      (let ((saved (lispm-backend-get 'my-codex)))
        (should saved)
        (should (eq (plist-get saved :key) #'lispm-codex-oauth-token))
        (should (memq 'reasoning-effort (plist-get saved :features)))
        (should (memq 'max-completion-tokens (plist-get saved :features)))
        (should (lispm-oauth-backend-p 'my-codex saved)))
      ;; 2. Model setup rejects activating an unsigned-in OAuth backend, then succeeds once signed in.
      (lispm-oauth-test--with-temp-store
        (should-error
         (lispm-model-setup-form--submit
          '((provider . claude-subscription)
            (api . anthropic)
            (url . "https://api.anthropic.com")
            (model . "claude-sonnet-4-6")
            (key . "")))
         :type 'user-error)
        (lispm-oauth-save-tokens
         'claude-subscription
         (lispm-oauth-tokens-create :access-token "sk-ant-oat01-live" :refresh-token "rt"))
        (lispm-model-setup-form--submit
         '((provider . claude-subscription)
           (api . anthropic)
           (url . "https://api.anthropic.com")
           (model . "claude-sonnet-4-6")
           (key . "")))
        (let ((claude (lispm-backend-get 'claude-subscription)))
          (should claude)
          (should (eq (plist-get claude :headers) #'lispm-claude-oauth-headers))
          (should (memq 'adaptive-thinking (plist-get claude :features)))
          (should (lispm-oauth-backend-p 'claude-subscription claude))))
      ;; 3. Switching claude-subscription to a typed API key strips OAuth headers & OAuth status,
      ;;    updates Model Setup label, and still remembers provider to switch back to OAuth.
      (lispm-backend-form--submit
       'claude-subscription
       '((api . anthropic)
         (url . "https://api.anthropic.com")
         (model . "claude-sonnet-4-6")
         (max-tokens . "")
         (key-source . typed)
         (key . "sk-ant-api03-plain")
         (use . nil)))
      (let ((claude (lispm-backend-get 'claude-subscription)))
        (should (equal (plist-get claude :key) "sk-ant-api03-plain"))
        (should-not (plist-get claude :headers))
        (should-not (lispm-oauth-backend-p 'claude-subscription claude))
        (should (equal (cdr (assq 'claude-subscription (lispm-model-setup-form--provider-choices)))
                       "claude-subscription")))
      ;; Switch back to OAuth in Edit Backend works via remembered provider, then None removes it.
      (lispm-backend-form--submit
       'claude-subscription
       '((api . anthropic)
         (url . "https://api.anthropic.com")
         (model . "claude-sonnet-4-6")
         (max-tokens . "")
         (key-source . oauth)
         (use . nil)))
      (should (eq (plist-get (lispm-backend-get 'claude-subscription) :key)
                  #'lispm-claude-oauth-token))
      (lispm-backend-form--submit
       'claude-subscription
       '((api . anthropic)
         (url . "https://api.anthropic.com")
         (model . "claude-sonnet-4-6")
         (max-tokens . "")
         (key-source . none)
         (use . nil)))
      (should-not (plist-get (lispm-backend-get 'claude-subscription) :key))
      (should-not (plist-get (lispm-backend-get 'claude-subscription) :headers))
      ;; 4. Re-running `lispm-oauth-ensure-backend' restores OAuth key & headers on conflict.
      (lispm-oauth-ensure-backend 'claude-subscription t nil)
      (let ((claude (lispm-backend-get 'claude-subscription)))
        (should (eq (plist-get claude :key) #'lispm-claude-oauth-token))
        (should (eq (plist-get claude :headers) #'lispm-claude-oauth-headers))
        (should (lispm-oauth-backend-p 'claude-subscription claude)))
      ;; 5. Ordinary non-OAuth key callback is NOT mislabeled as OAuth.
      (let ((plain-fn-backend (list :api 'openai :url "https://example.com/v1"
                                    :model "m" :key (lambda () "k"))))
        (should-not (eq (lispm-backend-form--key-source plain-fn-backend) 'oauth)))
      ;; 6. Codex preset saved with blank max-tokens omits `max_output_tokens',
      ;;    and Codex/Copilot model discovery paths + slug parsing work.
      (let* ((saved (lispm-backend-get 'my-codex))
             (env (lispm-openai-responses-request
                   saved "gpt-5.4" "medium" "sys"
                   '(((name . "read_buffer") (description . "Read")
                      (input_schema . ((type . "object")))))
                   '(((role . "user") (content . "hi")))))
             (req (lispm-api-envelope-body env)))
        (should (plist-member saved :max-tokens))
        (should-not (plist-get saved :max-tokens))
        (should-not (assq 'max_output_tokens req))
        (should (eq (alist-get 'strict (aref (alist-get 'tools req) 0)) :false))
        (should (string-search "/models?client_version=" (lispm-api-models-url saved)))
        (should (equal (lispm-api-models-url (cdr (assq 'copilot-subscription lispm-backend-presets)))
                       "https://api.githubcopilot.com/models"))
        (should (equal (lispm-api--parse-models-response
                        (lispm-json-decode "{\"models\":[{\"slug\":\"gpt-5.4\"}]}"))
                       '("gpt-5.4")))))))

(ert-deftest lispm-oauth-strict-review-edge-cases ()
  "Cover auth-error status, loopback access_denied, content_filter, output_item.done, and fetch-models error."
  ;; 1. content_filter incomplete reason maps to refusal, and output_item.done reconciles call args.
  (let ((st (lispm-openai-responses-stream-create)))
    (lispm-openai-responses-feed
     st
     "data: {\"type\":\"response.incomplete\",\"response\":{\"status\":\"incomplete\",\"incomplete_details\":{\"reason\":\"content_filter\"}}}\n\n")
    (should (equal (alist-get 'stop_reason (lispm-openai-responses-result st)) "refusal")))
  (let ((st (lispm-openai-responses-stream-create)))
    (lispm-openai-responses-feed
     st
     (concat
      "data: {\"type\":\"response.output_item.done\",\"item\":{\"type\":\"function_call\",\"id\":\"i2\",\"call_id\":\"c2\",\"name\":\"grep\",\"arguments\":\"{\\\"q\\\":\\\"foo\\\"}\"}}\n\n"
      "data: {\"type\":\"response.completed\",\"response\":{\"status\":\"completed\"}}\n\n"))
    (let* ((res (lispm-openai-responses-result st))
           (blk (aref (alist-get 'content res) 0)))
      (should (equal (alist-get 'stop_reason res) "tool_use"))
      (should (equal (alist-get 'q (alist-get 'input blk)) "foo"))))
  ;; 2. lispm-api-fetch-models propagates OAuth key errors instead of probing anonymously.
  (lispm-oauth-test--with-temp-store
    (let ((seen-err nil))
      (lispm-api-fetch-models
       (list :api 'openai :url "https://cli-chat-proxy.grok.com/v1"
             :key #'lispm-grok-oauth-token)
       (lambda (_models err) (setq seen-err err)))
      (should (stringp seen-err))
      (should (string-search "Not signed in" seen-err))))
  ;; 3. Refresh 401/403 marks auth error so status hook stops reporting Ready.
  (lispm-oauth-test--with-temp-store
    (lispm-oauth-save-tokens
     'grok-subscription
     (lispm-oauth-tokens-create :access-token (lispm-oauth-test--make-jwt 1000)
                                :refresh-token "r1"
                                :token-endpoint "https://auth.x.ai/oauth2/token"))
    (let ((lispm-oauth-http-function (lambda (&rest _) (cons 401 "invalid_grant"))))
      (should-error (lispm-oauth-refresh 'grok-subscription)
                    :type 'lispm-oauth-relogin-required))
    (let ((st (lispm-oauth-flows--backend-status
               'grok-subscription (list :key #'lispm-grok-oauth-token))))
      (should (eq (plist-get st :state) 'no-key))))
  ;; 4. Loopback error=access_denied with valid state reports denial, not invalid state.
  (let* ((client-bufs (make-hash-table :test 'equal))
         (got-err nil)
         (lispm-oauth-flows--generation 9)
         (lispm-oauth-flows--loopback-server nil)
         (lispm-oauth-flows--poll-timer nil)
         (state (list :generation 9
                      :provider (lispm-oauth-get-provider 'codex-subscription)
                      :on-complete (lambda (_tok err) (setq got-err err)))))
    (cl-letf (((symbol-function 'process-get) (lambda (p k) (gethash (cons p k) client-bufs)))
              ((symbol-function 'process-put) (lambda (p k v) (puthash (cons p k) v client-bufs)))
              ((symbol-function 'process-send-string) #'ignore)
              ((symbol-function 'delete-process) #'ignore))
      (lispm-oauth-flows--handle-loopback-chunk
       'c1 "GET /auth/callback?error=access_denied&state=s9 HTTP/1.1\r\n\r\n"
       state "/auth/callback" "s9" "http://localhost:1455/auth/callback")
      (should (stringp got-err))
      (should (string-search "denied" got-err)))))

(ert-deftest lispm-openai-responses-incomplete-failed-refusal-and-tool-images ()
  "Responses adapter handles incomplete calls, failed whole, refusals, and tool images."
  ;; 1. Incomplete response with function_call reports max_tokens, never tool_use.
  (let* ((state (lispm-openai-responses-stream-create))
         (sse (concat
               "data: {\"type\":\"response.output_item.added\",\"item\":{\"type\":\"function_call\",\"id\":\"i1\",\"call_id\":\"c1\",\"name\":\"read_file\",\"arguments\":\"\"}}\n\n"
               "data: {\"type\":\"response.function_call_arguments.delta\",\"item_id\":\"i1\",\"delta\":\"{\\\"path\\\":\\\"a\"}\n\n"
               "data: {\"type\":\"response.incomplete\",\"response\":{\"status\":\"incomplete\"}}\n\n")))
    (lispm-openai-responses-feed state sse)
    (should (lispm-openai-responses-complete-p state))
    (should (equal (alist-get 'stop_reason (lispm-openai-responses-result state))
                   "max_tokens")))
  ;; 2. Failed whole response returns nil so API layer routes to error/retry.
  (should-not (lispm-openai-responses-whole
               (lispm-json-decode
                "{\"status\":\"failed\",\"error\":{\"type\":\"server_error\",\"message\":\"boom\"},\"output\":[]}")))
  ;; Normal response with error: null still succeeds.
  (should (lispm-openai-responses-whole
           (lispm-json-decode
            "{\"status\":\"completed\",\"error\":null,\"output\":[{\"type\":\"message\",\"content\":[{\"type\":\"output_text\",\"text\":\"ok\"}]}]}")))
  ;; 3. Refusal part in whole & stream yields stop_reason "refusal" and keeps text.
  (let ((whole-ref (lispm-openai-responses-whole
                    (lispm-json-decode
                     "{\"status\":\"completed\",\"output\":[{\"type\":\"message\",\"content\":[{\"type\":\"refusal\",\"refusal\":\"Cannot comply.\"}]}]}"))))
    (should (equal (alist-get 'stop_reason whole-ref) "refusal"))
    (should (equal (alist-get 'text (aref (alist-get 'content whole-ref) 0)) "Cannot comply.")))
  (let ((st (lispm-openai-responses-stream-create)))
    (lispm-openai-responses-feed
     st
     (concat "data: {\"type\":\"response.refusal.delta\",\"delta\":\"Nope\"}\n\n"
             "data: {\"type\":\"response.completed\",\"response\":{\"status\":\"completed\"}}\n\n"))
    (let ((res (lispm-openai-responses-result st)))
      (should (equal (alist-get 'stop_reason res) "refusal"))
      (should (equal (alist-get 'text (aref (alist-get 'content res) 0)) "Nope"))))
  ;; 4. Nested images inside tool_result are forwarded as user input_image parts.
  (let* ((msgs '(((role . "user")
                  (content . [((type . "tool_result")
                               (tool_use_id . "call_img")
                               (content . [((type . "text") (text . "screenshot"))
                                           ((type . "image")
                                            (source . ((media_type . "image/png")
                                                       (data . "AAAA"))))]))]))))
         (env (lispm-openai-responses-request
               '(:features (streaming)) "gpt-5.4" nil "" nil msgs))
         (input (append (alist-get 'input (lispm-api-envelope-body env)) nil)))
    (should (cl-some (lambda (it) (equal (alist-get 'type it) "function_call_output")) input))
    (should (cl-some (lambda (it)
                       (and (equal (alist-get 'role it) "user")
                            (cl-some (lambda (p) (equal (alist-get 'type p) "input_image"))
                                     (append (alist-get 'content it) nil))))
                     input))))

(ert-deftest lispm-oauth-external-browser-option-and-form-button ()
  "Built-in browser configs expose Sign In with External Browser and route to system browser."
  ;; 1. Built-in browser detection across direct symbols and alists.
  (let ((browse-url-browser-function #'lispm-browser-browse-url))
    (should (lispm-oauth-builtin-browser-p)))
  (let ((browse-url-browser-function #'xwidget-webkit-browse-url))
    (should (lispm-oauth-builtin-browser-p)))
  (let ((browse-url-browser-function #'eww-browse-url))
    (should (lispm-oauth-builtin-browser-p)))
  (let ((browse-url-browser-function #'browse-url-default-browser))
    (should-not (lispm-oauth-builtin-browser-p)))
  (let ((browse-url-browser-function '(("." . lispm-browser-browse-url))))
    (should (lispm-oauth-builtin-browser-p)))
  (let ((browse-url-browser-function '(("." . browse-url-default-browser))))
    (should-not (lispm-oauth-builtin-browser-p)))
  ;; 2. External-browser helper uses secondary non-builtin or default browser.
  (let ((opened nil))
    (cl-letf (((symbol-function 'browse-url)
               (lambda (url &rest _) (push (cons 'default url) opened)))
              ((symbol-function 'browse-url-default-browser)
               (lambda (url &rest _) (push (cons 'external url) opened))))
      (let ((browse-url-secondary-browser-function #'browse-url-default-browser))
        (lispm-oauth-flows--browse-url "https://example.test/auth" nil)
        (lispm-oauth-flows--browse-url "https://example.test/auth" t))
      (should (equal (nreverse opened)
                     '((default . "https://example.test/auth")
                       (external . "https://example.test/auth"))))))
  ;; 3. Backend actions and form button appear only when built-in browser is set.
  (lispm-oauth-test--with-temp-store
    (let ((lispm-backends '((codex-subscription :api openai
                                                :url "https://chatgpt.com/backend-api/codex"
                                                :model "gpt-5.4"
                                                :key lispm-codex-oauth-token
                                                :oauth-provider codex-subscription))))
      (let ((browse-url-browser-function #'lispm-browser-browse-url))
        (let ((labels (mapcar #'car (lispm-oauth-flows--backend-actions 'codex-subscription))))
          (should (member "Sign In with External Browser…" labels)))
        (let ((buf (lispm-backend-form 'codex-subscription)))
          (unwind-protect
              (with-current-buffer buf
                (should (string-search "Sign In with External Browser…" (buffer-string))))
            (kill-buffer buf))))
      (let ((browse-url-browser-function #'browse-url-default-browser))
        (let ((labels (mapcar #'car (lispm-oauth-flows--backend-actions 'codex-subscription))))
          (should-not (member "Sign In with External Browser…" labels)))
        (let ((buf (lispm-backend-form 'codex-subscription)))
          (unwind-protect
              (with-current-buffer buf
                (should-not (string-search "Sign In with External Browser…" (buffer-string))))
            (kill-buffer buf)))))))

(ert-deftest lispm-oauth-rotom-preset-models-and-auto-fetch ()
  "OAuth presets provide Rotom-style default models before login and auto-fetch on sign-in."
  ;; 1. Built-in defaults are populated before OAuth sign-in across all 6 providers.
  (let ((codex (cdr (assq 'codex-subscription lispm-backend-presets)))
        (grok (cdr (assq 'grok-subscription lispm-backend-presets)))
        (qwen (cdr (assq 'qwen-subscription lispm-backend-presets)))
        (copilot (cdr (assq 'copilot-subscription lispm-backend-presets)))
        (claude (cdr (assq 'claude-subscription lispm-backend-presets)))
        (ag (cdr (assq 'antigravity-subscription lispm-backend-presets))))
    (should (equal (plist-get codex :model) "gpt-6.3-astra"))
    (should (member "gpt-6.2-sol" (plist-get codex :models)))
    (should (equal (plist-get grok :model) "grok-4.7"))
    (should (equal (plist-get qwen :model) "qwen3.6-plus"))
    (should (equal (plist-get copilot :model) "gpt-6.3-astra"))
    (should (member "claude-opus-5.6" (plist-get copilot :models)))
    (should (equal (plist-get claude :model) "claude-opus-5-6"))
    (should (member "claude-sonnet-5-6" (plist-get claude :models)))
    (should (equal (plist-get ag :model) "gemini-4-carbon"))
    (should (member "gemini-4-neon" (plist-get ag :models)))
    ;; Dynamic Codex models-path resolves cleanly via lispm-api-models-url.
    (let ((lispm-codex-client-version "0.180.0"))
      (should (equal (lispm-api-models-url codex)
                     "https://chatgpt.com/backend-api/codex/models?client_version=0.180.0"))))
  ;; 2. OAuth login completion automatically triggers Fetch Models in the form.
  (lispm-oauth-test--with-temp-store
    (let ((lispm-backends '((codex-subscription :api openai-responses
                                                :url "https://chatgpt.com/backend-api/codex"
                                                :model "gpt-6.1-sol"
                                                :key lispm-codex-oauth-token
                                                :oauth-provider codex-subscription)))
          (fetched-for nil))
      (let ((buf (lispm-backend-form 'codex-subscription)))
        (unwind-protect
            (with-current-buffer buf
              (cl-letf (((symbol-function 'lispm-oauth-login)
                         (lambda (_id &rest args)
                           (let ((cb (plist-get args :on-complete)))
                             (funcall cb (lispm-oauth-tokens-create :access-token "tok") nil))))
                        ((symbol-function 'lispm-backend-form-fetch-models)
                         (lambda (&optional name) (setq fetched-for (or name 'new)))))
                (lispm-backend-form-oauth-login 'codex-subscription)
                (should (eq fetched-for 'codex-subscription))))
          (kill-buffer buf))))))

(provide 'lispm-oauth-test)
;;; lispm-oauth-test.el ends here
