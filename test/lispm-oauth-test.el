;;; lispm-oauth-test.el --- Tests for generic OAuth & subscription providers  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-core)
(require 'lispm-anthropic)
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
  "Run BODY with an isolated `lispm-directory' and no external secret store."
  (declare (indent 0))
  (let ((tmp (make-symbol "tmp")))
    `(let* ((,tmp (make-temp-file "lispm-oauth-test-" t))
            (lispm-directory ,tmp)
            (lispm-secret-available-functions nil)
            (lispm-secret-get-functions nil)
            (lispm-secret-set-functions nil)
            (lispm-secret-delete-functions nil)
            (lispm-secret-exists-functions nil))
       (unwind-protect
           (progn ,@body)
         (lispm-oauth-cancel-login)
         (delete-directory ,tmp t)))))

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
      (should (eql (logand (file-modes (lispm-oauth-fallback-file 'grok-subscription)) #o777) #o600))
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
        ;; 2. Copilot device-code + session token exchange
        (let ((lispm-oauth-http-async-function
               (lambda (_m url _h _b _t cb)
                 (if (string-search "device/code" url)
                     (funcall cb 200 "{\"device_code\":\"cd\",\"user_code\":\"C1\",\"verification_uri\":\"https://github.com/login/device\",\"expires_in\":300,\"interval\":1}")
                   (funcall cb 200 "{\"access_token\":\"gho_test_token\"}"))))
              (lispm-oauth-http-function
               (lambda (_m url _h _b _t)
                 (should (equal url lispm-copilot-token-exchange-url))
                 (cons 200 (format "{\"token\":\"copilot-sess-1\",\"expires_at\":%d}"
                                   (+ (truncate (float-time)) 1800))))))
          (setq scheduled nil)
          (lispm-oauth-login 'copilot-subscription :no-browser t :register nil)
          (lispm-oauth-flows--poll-step scheduled)
          (should (equal (lispm-copilot-oauth-token) "copilot-sess-1"))
          (should (equal (lispm-oauth-tokens-refresh-token
                          (lispm-oauth-load-tokens 'copilot-subscription))
                         "gho_test_token")))
        ;; 3. Claude PKCE code-paste (JSON token exchange)
        (let* ((seen-claude-body nil)
               (lispm-oauth-http-async-function
                (lambda (_m url _h body _t cb)
                  (should (equal url "https://console.anthropic.com/v1/oauth/token"))
                  (setq seen-claude-body body)
                  (funcall cb 200 "{\"access_token\":\"sk-ant-oat01-ok\",\"refresh_token\":\"cl-rt\",\"expires_in\":3600}"))))
          (lispm-oauth-login 'claude-subscription :no-browser t :register nil
                             :pasted-code "authcode123#state456")
          (should (string-search "\"code\":\"authcode123\"" seen-claude-body))
          (should (equal (lispm-claude-oauth-token) "sk-ant-oat01-ok")))))))

(provide 'lispm-oauth-test)
;;; lispm-oauth-test.el ends here
