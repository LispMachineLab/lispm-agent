;;; lispm-oauth-providers.el --- Built-in OAuth subscription providers  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Built-in OAuth subscription provider registrations on top of `lispm-oauth':
;;   - `grok-subscription'    : xAI Grok (SuperGrok / X Premium+, RFC 8628)
;;   - `qwen-subscription'    : Qwen (chat.qwen.ai, RFC 8628 + S256 PKCE)
;;   - `codex-subscription'   : OpenAI Codex (ChatGPT Plus/Pro, PKCE loopback)
;;   - `copilot-subscription' : GitHub Copilot (RFC 8628 + session token exchange)
;;   - `claude-subscription'  : Anthropic Claude (Pro/Max, PKCE code-paste)

;;; Code:

(require 'url-parse)
(require 'lispm-i18n)
(require 'lispm-core)
(require 'lispm-oauth)
(require 'lispm-oauth-flows)

;;;; 1. xAI Grok (SuperGrok / X Premium+)

(defcustom lispm-grok-oauth-client-id "b1a00492-073a-47ea-816f-4c329264a828"
  "Public OAuth client ID for xAI Grok subscription device-code login."
  :type 'string
  :group 'lispm)

(defcustom lispm-grok-client-version "1.0.67"
  "Client version header sent to `cli-chat-proxy.grok.com'."
  :type 'string
  :group 'lispm)

(defun lispm-grok-oauth-retired-token-endpoint-p (url)
  "Return non-nil when URL is the retired `https://auth.x.ai/oauth/token' path."
  (when-let* ((provider (lispm-oauth-get-provider 'grok-subscription))
              ((lispm-oauth-valid-origin-p url provider)))
    (let* ((parsed (url-generic-parse-url (string-trim url)))
           (host (downcase (or (url-host parsed) "")))
           (path (or (url-filename parsed) "")))
      (and (equal host "auth.x.ai")
           (member path '("/oauth/token" "/oauth/token/"))))))

(defun lispm-grok-oauth-headers (backend)
  "Return required Grok Build proxy headers for BACKEND, or nil."
  (let* ((url (plist-get backend :url))
         (provider (lispm-oauth-get-provider 'grok-subscription)))
    (when (and provider
               (lispm-oauth-valid-origin-p url provider t)
               (equal (downcase (or (url-host (url-generic-parse-url (string-trim url))) ""))
                      "cli-chat-proxy.grok.com"))
      (list "X-XAI-Token-Auth: xai-grok-cli"
            "x-authenticateresponse: authenticate-response"
            "x-grok-client-mode: headless"
            (concat "x-grok-client-version: " lispm-grok-client-version)
            "x-grok-client-identifier: grok-shell"))))

(defun lispm-grok-oauth-token (&optional backend)
  "Return a valid xAI Grok OAuth access token for BACKEND."
  (lispm-oauth-token 'grok-subscription backend))

;;;###autoload
(defun lispm-grok-login ()
  "Sign in to xAI Grok subscription via device-code OAuth."
  (interactive)
  (lispm-oauth-login 'grok-subscription :activate t))

;;;###autoload
(defun lispm-grok-logout ()
  "Sign out of xAI Grok subscription OAuth."
  (interactive)
  (lispm-oauth-logout 'grok-subscription))

(lispm-oauth-define-provider
 (lispm-oauth-provider-create
  :id 'grok-subscription
  :label (lispm-tr-noop "xAI Grok (OAuth)")
  :short-name "Grok"
  :flow 'device-code
  :api 'openai
  :base-url "https://cli-chat-proxy.grok.com/v1"
  :model "grok-4.7"
  :models '("grok-4.6" "grok-4.5" "grok-4.3" "grok-build-0.1")
  :features '(streaming stream-usage)
  :client-id (lambda () lispm-grok-oauth-client-id)
  :scope "openid profile email offline_access grok-cli:access api:access"
  :discovery-url "https://auth.x.ai/.well-known/openid-configuration"
  :device-code-url "https://auth.x.ai/oauth2/device/code"
  :allowed-hosts '("x.ai")
  :proxy-hosts '("cli-chat-proxy.grok.com")
  :retired-endpoint-p #'lispm-grok-oauth-retired-token-endpoint-p
  :headers-fn #'lispm-grok-oauth-headers
  :key-fn #'lispm-grok-oauth-token
  :refresh-skew 3600
  :tier-denied-hint "This Grok account may not be enabled for OAuth API access; use standard xAI API key mode (`xai') or check your subscription."))

;;;; 2. Qwen (chat.qwen.ai, RFC 8628 + S256 PKCE)

(defcustom lispm-qwen-oauth-client-id "f0304373b74a44d2b584a3fb70ca9e56"
  "Public OAuth client ID for Qwen subscription device-code login."
  :type 'string
  :group 'lispm)

(defun lispm-qwen-oauth-token (&optional backend)
  "Return a valid Qwen OAuth access token for BACKEND."
  (lispm-oauth-token 'qwen-subscription backend))

;;;###autoload
(defun lispm-qwen-login ()
  "Sign in to Qwen subscription via PKCE device-code OAuth."
  (interactive)
  (lispm-oauth-login 'qwen-subscription :activate t))

;;;###autoload
(defun lispm-qwen-logout ()
  "Sign out of Qwen subscription OAuth."
  (interactive)
  (lispm-oauth-logout 'qwen-subscription))

(lispm-oauth-define-provider
 (lispm-oauth-provider-create
  :id 'qwen-subscription
  :label (lispm-tr-noop "Qwen (OAuth)")
  :short-name "Qwen"
  :flow 'device-code
  :pkce t
  :api 'openai
  :base-url "https://portal.qwen.ai/v1"
  :model "qwen3.6-plus"
  :models '("qwen3.5-plus" "coder-model")
  :features '(streaming stream-usage)
  :client-id (lambda () lispm-qwen-oauth-client-id)
  :scope "openid profile email model.completion"
  :device-code-url "https://chat.qwen.ai/api/v1/oauth2/device/code"
  :token-url "https://chat.qwen.ai/api/v1/oauth2/token"
  :allowed-hosts '("qwen.ai")
  :key-fn #'lispm-qwen-oauth-token
  :refresh-skew 120))

;;;; 3. OpenAI Codex (ChatGPT Plus / Pro, PKCE Loopback)

(defcustom lispm-codex-oauth-client-id "app_EMoamEEZ73f0CkXaXp7hrann"
  "Public OAuth client ID for OpenAI Codex browser PKCE login."
  :type 'string
  :group 'lispm)

(defcustom lispm-codex-client-version nil
  "Optional `client_version' query value sent to Codex `/models'.
When nil, LispM detects the installed `codex' CLI version and falls back
to `lispm-codex--default-client-version'."
  :type '(choice (const :tag "Auto-detect from codex CLI" nil) string)
  :group 'lispm)

(defconst lispm-codex--default-client-version "0.180.0"
  "Fallback Codex CLI version for `/models' discovery when `codex' is absent.")

(defvar lispm-codex--detected-client-version 'unset
  "Cached version string detected from `codex --version', or nil.")

(defun lispm-codex--client-version ()
  "Return the Codex `client_version' string for `/models' discovery."
  (or (lispm-oauth-nonempty lispm-codex-client-version)
      (progn
        (when (eq lispm-codex--detected-client-version 'unset)
          (setq lispm-codex--detected-client-version
                (when-let* ((bin (executable-find "codex")))
                  (condition-case nil
                      (with-temp-buffer
                        (when (zerop (call-process bin nil t nil "--version"))
                          (when (string-match "\\([0-9]+\\.[0-9]+\\.[0-9]+\\)"
                                              (buffer-string))
                            (match-string 1 (buffer-string)))))
                    (error nil)))))
        lispm-codex--detected-client-version)
      lispm-codex--default-client-version))

(defun lispm-codex-models-path ()
  "Return the `/models' discovery path for OpenAI Codex OAuth."
  (concat "/models?client_version=" (lispm-codex--client-version)))

(defun lispm-codex-oauth-token (&optional backend)
  "Return a valid OpenAI Codex OAuth access token for BACKEND."
  (lispm-oauth-token 'codex-subscription backend))

;;;###autoload
(defun lispm-codex-login ()
  "Sign in to OpenAI Codex (ChatGPT Plus/Pro) via browser PKCE OAuth."
  (interactive)
  (lispm-oauth-login 'codex-subscription :activate t))

;;;###autoload
(defun lispm-codex-logout ()
  "Sign out of OpenAI Codex subscription OAuth."
  (interactive)
  (lispm-oauth-logout 'codex-subscription))

(lispm-oauth-define-provider
 (lispm-oauth-provider-create
  :id 'codex-subscription
  :label (lispm-tr-noop "OpenAI Codex (OAuth)")
  :short-name "Codex"
  :flow 'pkce-loopback
  :api 'openai-responses
  :base-url "https://chatgpt.com/backend-api/codex"
  :models-path #'lispm-codex-models-path
  :model "gpt-6.3-astra"
  :models '("gpt-6.2-sol" "gpt-6.2-astra" "gpt-6.1-sol" "gpt-6.1-terra"
            "gpt-6-astra" "gpt-6-sol" "gpt-6-luna")
  :features '(streaming reasoning-effort max-completion-tokens stream-usage)
  :client-id (lambda () lispm-codex-oauth-client-id)
  :scope "openid profile email offline_access"
  :authorize-url "https://auth.openai.com/oauth/authorize"
  :token-url "https://auth.openai.com/oauth/token"
  :callback-port 1455
  :callback-path "/auth/callback"
  :extra-auth-params '(("id_token_add_organizations" . "true"))
  :allowed-hosts '("openai.com" "chatgpt.com")
  :key-fn #'lispm-codex-oauth-token
  :refresh-skew 120))

;;;; 4. GitHub Copilot (RFC 8628 + Copilot Session Token Exchange)

(defcustom lispm-copilot-oauth-client-id "Iv1.b507a08c87ecfe98"
  "Public OAuth client ID for GitHub Copilot device-code login."
  :type 'string
  :group 'lispm)

(defconst lispm-copilot-token-exchange-url
  "https://api.github.com/copilot_internal/v2/token"
  "GitHub endpoint exchanging an OAuth token for a Copilot session token.")

(defun lispm-copilot-oauth-headers (backend)
  "Return required GitHub Copilot IDE headers for BACKEND, or nil."
  (let* ((url (plist-get backend :url))
         (provider (lispm-oauth-get-provider 'copilot-subscription)))
    (when (and provider (lispm-oauth-valid-origin-p url provider t))
      '("Copilot-Integration-Id: vscode-chat"
        "Editor-Version: vscode/1.99.0"
        "Editor-Plugin-Version: copilot-chat/0.26.7"
        "User-Agent: GitHubCopilotChat/0.26.7"
        "Openai-Intent: conversation-panel"))))

(defun lispm-copilot-oauth--exchange-headers (gh-token)
  "Return HTTP headers for exchanging GitHub OAuth GH-TOKEN."
  (list (concat "Authorization: token " gh-token)
        "Accept: application/json"
        "User-Agent: GithubCopilot/1.155.0"
        "Editor-Version: vscode/1.99.0"
        "Editor-Plugin-Version: copilot-chat/0.26.7"))

(defun lispm-copilot-oauth--parse-exchange (gh-token status body)
  "Parse Copilot exchange response STATUS and BODY for GH-TOKEN into tokens."
  (cond
   ((memq status '(401 403))
    (signal 'lispm-oauth-relogin-required
            (list (format "GitHub Copilot token exchange failed (HTTP %d); check subscription or run M-x lispm-copilot-login"
                          status))))
   ((not (eql status 200))
    (signal 'lispm-oauth-error
            (list (format "GitHub Copilot token exchange failed (HTTP %s): %s" status body))))
   (t
    (let* ((json (lispm-json-decode body))
           (session-token (and (consp json) (alist-get 'token json)))
           (expires-at (and (consp json) (alist-get 'expires_at json))))
      (unless (and (stringp session-token) (not (string-empty-p session-token)))
        (signal 'lispm-oauth-error
                (list "GitHub Copilot token exchange response missing token")))
      (lispm-oauth-tokens-create
       :access-token session-token
       :refresh-token gh-token
       :token-endpoint lispm-copilot-token-exchange-url
       :expires-at (and (numberp expires-at) (float expires-at))
       :last-refresh (format-time-string "%FT%TZ" nil t)
       :token-type "Bearer")))))

(defun lispm-copilot-oauth--exchange (_provider tokens)
  "Synchronously exchange GitHub OAuth TOKENS for a Copilot session token."
  (let* ((gh-token (or (lispm-oauth-tokens-refresh-token tokens)
                       (lispm-oauth-tokens-access-token tokens)))
         (resp (funcall lispm-oauth-http-function
                        "GET" lispm-copilot-token-exchange-url
                        (lispm-copilot-oauth--exchange-headers gh-token)
                        nil lispm-oauth-timeout)))
    (lispm-copilot-oauth--parse-exchange gh-token (car resp) (cdr resp))))

(defun lispm-copilot-oauth--exchange-async (_provider tokens callback)
  "Asynchronously exchange GitHub OAuth TOKENS and call CALLBACK `(FINAL ERR)'."
  (let ((gh-token (or (lispm-oauth-tokens-refresh-token tokens)
                      (lispm-oauth-tokens-access-token tokens))))
    (funcall lispm-oauth-http-async-function
             "GET" lispm-copilot-token-exchange-url
             (lispm-copilot-oauth--exchange-headers gh-token)
             nil lispm-oauth-timeout
             (lambda (status body)
               (condition-case err
                   (funcall callback
                            (lispm-copilot-oauth--parse-exchange gh-token status body)
                            nil)
                 (error (funcall callback nil (error-message-string err))))))))

(defun lispm-copilot-oauth-token (&optional backend)
  "Return a valid GitHub Copilot session token for BACKEND."
  (lispm-oauth-token 'copilot-subscription backend))

;;;###autoload
(defun lispm-copilot-login ()
  "Sign in to GitHub Copilot via device-code OAuth."
  (interactive)
  (lispm-oauth-login 'copilot-subscription :activate t))

;;;###autoload
(defun lispm-copilot-logout ()
  "Sign out of GitHub Copilot OAuth."
  (interactive)
  (lispm-oauth-logout 'copilot-subscription))

(lispm-oauth-define-provider
 (lispm-oauth-provider-create
  :id 'copilot-subscription
  :label (lispm-tr-noop "Copilot (OAuth)")
  :short-name "Copilot"
  :flow 'device-code
  :api 'openai
  :base-url "https://api.githubcopilot.com"
  :models-path "/models"
  :model "gpt-6.3-astra"
  :models '("gpt-6.2-sol" "claude-opus-5.6" "claude-sonnet-5.6" "claude-fable-5.2"
            "claude-haiku-5.5" "gemini-4-carbon" "gemini-4-neon" "gemini-helium")
  :features '(streaming stream-usage)
  :client-id (lambda () lispm-copilot-oauth-client-id)
  :scope "read:user"
  :device-code-url "https://github.com/login/device/code"
  :token-url "https://github.com/login/oauth/access_token"
  :allowed-hosts '("github.com" "githubcopilot.com")
  :headers-fn #'lispm-copilot-oauth-headers
  :key-fn #'lispm-copilot-oauth-token
  :exchange-fn #'lispm-copilot-oauth--exchange-async
  :refresh-fn #'lispm-copilot-oauth--exchange
  :refresh-skew 120))

;;;; 5. Anthropic Claude (Pro / Max, PKCE Code-Paste)

(defcustom lispm-claude-oauth-client-id "9d1c250a-e61b-44d9-88ed-5944d1962f5e"
  "Public OAuth client ID for Anthropic Claude PKCE login."
  :type 'string
  :group 'lispm)

(defun lispm-claude-oauth-headers (backend)
  "Return required Anthropic OAuth beta header for BACKEND, or nil."
  (let* ((url (plist-get backend :url))
         (provider (lispm-oauth-get-provider 'claude-subscription)))
    (when (and provider (lispm-oauth-valid-origin-p url provider t))
      '("anthropic-beta: oauth-2025-04-20"))))

(defun lispm-claude-oauth-token (&optional backend)
  "Return a valid Anthropic Claude OAuth access token for BACKEND."
  (lispm-oauth-token 'claude-subscription backend))

;;;###autoload
(defun lispm-claude-login ()
  "Sign in to Anthropic Claude subscription via PKCE OAuth."
  (interactive)
  (lispm-oauth-login 'claude-subscription :activate t))

;;;###autoload
(defun lispm-claude-logout ()
  "Sign out of Anthropic Claude subscription OAuth."
  (interactive)
  (lispm-oauth-logout 'claude-subscription))

(lispm-oauth-define-provider
 (lispm-oauth-provider-create
  :id 'claude-subscription
  :label (lispm-tr-noop "Claude (OAuth)")
  :short-name "Claude"
  :flow 'pkce-code-paste
  :api 'anthropic
  :base-url "https://api.anthropic.com"
  :model "claude-opus-5-6"
  :models '("claude-sonnet-5-6" "claude-fable-5-2" "claude-haiku-5-5")
  :features '(streaming adaptive-thinking fallbacks eager-input tool-errors)
  :client-id (lambda () lispm-claude-oauth-client-id)
  :scope "org:create_api_key user:profile user:inference"
  :authorize-url "https://claude.ai/oauth/authorize"
  :token-url "https://console.anthropic.com/v1/oauth/token"
  :token-content-type 'json
  :redirect-uri "https://console.anthropic.com/oauth/code/callback"
  :extra-auth-params '(("code" . "true"))
  :allowed-hosts '("anthropic.com" "claude.ai")
  :headers-fn #'lispm-claude-oauth-headers
  :key-fn #'lispm-claude-oauth-token
  :refresh-skew 300))

;;;; 6. Google Antigravity / Gemini (Google OAuth 2.0 PKCE Loopback)

(defcustom lispm-antigravity-oauth-client-id ""
  "Google OAuth 2.0 client ID for Antigravity / Gemini subscription login.
Falls back to environment variable `LISPM_ANTIGRAVITY_OAUTH_CLIENT_ID'."
  :type 'string
  :group 'lispm)

(defcustom lispm-antigravity-oauth-client-secret ""
  "Optional Google OAuth 2.0 client secret for Desktop OAuth clients.
Falls back to environment variable `LISPM_ANTIGRAVITY_OAUTH_CLIENT_SECRET'."
  :type 'string
  :group 'lispm)

(defun lispm-antigravity-oauth-token (&optional backend)
  "Return a valid Google Antigravity OAuth access token for BACKEND."
  (lispm-oauth-token 'antigravity-subscription backend))

;;;###autoload
(defun lispm-antigravity-login ()
  "Sign in to Google Antigravity / Gemini via browser PKCE OAuth."
  (interactive)
  (lispm-oauth-login 'antigravity-subscription :activate t))

;;;###autoload
(defun lispm-antigravity-logout ()
  "Sign out of Google Antigravity / Gemini OAuth."
  (interactive)
  (lispm-oauth-logout 'antigravity-subscription))

(lispm-oauth-define-provider
 (lispm-oauth-provider-create
  :id 'antigravity-subscription
  :label (lispm-tr-noop "Google Gemini (OAuth)")
  :short-name "Google Gemini"
  :flow 'pkce-loopback
  :api 'openai
  :base-url "https://generativelanguage.googleapis.com/v1beta/openai"
  :model "gemini-4-carbon"
  :models '("gemini-4-neon" "gemini-helium" "gemini-3.8-flash" "gemini-3.5-flash-lite")
  :features '(streaming stream-usage)
  :client-id (lambda ()
               (or (lispm-oauth-nonempty lispm-antigravity-oauth-client-id)
                   (getenv "LISPM_ANTIGRAVITY_OAUTH_CLIENT_ID")))
  :client-secret (lambda ()
                   (or (lispm-oauth-nonempty lispm-antigravity-oauth-client-secret)
                       (getenv "LISPM_ANTIGRAVITY_OAUTH_CLIENT_SECRET")))
  :scope (concat "openid "
                 "https://www.googleapis.com/auth/cloud-platform "
                 "https://www.googleapis.com/auth/userinfo.email "
                 "https://www.googleapis.com/auth/userinfo.profile "
                 "https://www.googleapis.com/auth/cclog "
                 "https://www.googleapis.com/auth/experimentsandconfigs")
  :authorize-url "https://accounts.google.com/o/oauth2/v2/auth"
  :token-url "https://oauth2.googleapis.com/token"
  :callback-port 51121
  :callback-path "/oauth-callback"
  :extra-auth-params '(("access_type" . "offline") ("prompt" . "consent"))
  :allowed-hosts '("google.com" "googleapis.com")
  :key-fn #'lispm-antigravity-oauth-token
  :refresh-skew 300))

(provide 'lispm-oauth-providers)
;;; lispm-oauth-providers.el ends here
