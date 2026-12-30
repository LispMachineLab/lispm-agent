;;; lispm-grok-oauth.el --- xAI Grok subscription OAuth  -*- lexical-binding: t; -*-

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

;; Authenticate LispM against xAI's Grok subscription OAuth (SuperGrok /
;; X Premium+) using the RFC 8628 device authorization flow against
;; `https://auth.x.ai'.  Inference requests route through xAI's Grok Build
;; proxy (`https://cli-chat-proxy.grok.com/v1') with the required client
;; headers, while standard pay-as-you-go API keys continue to use
;; `https://api.x.ai/v1'.
;;
;; Tokens are stored encrypted via LispM Auth (`lispm-secret-set') when
;; available, falling back to a 0600 JSON file under `lispm-directory'.
;; Access tokens (~6h TTL) refresh proactively before expiry.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-parse)
(require 'url-util)
(require 'lispm-i18n)
(require 'lispm-secrets)
(require 'lispm-core)
(require 'lispm-api)
(require 'lispm-settings)

;;;; Errors

(define-error 'lispm-grok-oauth-error "Grok OAuth error")
(define-error 'lispm-grok-oauth-tier-denied
              "Grok OAuth account is not authorized for API access"
              'lispm-grok-oauth-error)
(define-error 'lispm-grok-oauth-relogin-required
              "Grok OAuth re-authentication required"
              'lispm-grok-oauth-error)

;;;; Configuration

(defconst lispm-grok-oauth-issuer "https://auth.x.ai"
  "OIDC issuer for xAI Grok subscription authentication.")

(defconst lispm-grok-oauth-discovery-url
  (concat lispm-grok-oauth-issuer "/.well-known/openid-configuration")
  "OIDC discovery document URL for xAI OAuth.")

(defconst lispm-grok-oauth-device-code-url
  (concat lispm-grok-oauth-issuer "/oauth2/device/code")
  "RFC 8628 device authorization endpoint for xAI OAuth.")

(defconst lispm-grok-oauth-device-grant-type
  "urn:ietf:params:oauth:grant-type:device_code"
  "OAuth 2.0 device code grant type URN.")

(defconst lispm-grok-oauth-proxy-host "cli-chat-proxy.grok.com"
  "Host serving xAI Grok subscription OAuth inference.")

(defconst lispm-grok-oauth-default-base-url
  (concat "https://" lispm-grok-oauth-proxy-host "/v1")
  "Default inference base URL for Grok subscription OAuth.")

(defconst lispm-grok-oauth-secret-id 'lispm-grok-oauth
  "Secret store identifier for xAI Grok OAuth tokens.")

(defconst lispm-grok-oauth-default-model "grok-4.6"
  "Default model for the Grok subscription backend.")

(defconst lispm-grok-oauth-default-models
  '("grok-build-0.1" "grok-4.5" "grok-4.3" "grok-4.20-0309-reasoning")
  "Additional curated Grok models offered with the subscription backend.")

(defcustom lispm-grok-oauth-client-id "b1a00492-073a-47ea-816f-4c329264a828"
  "Public OAuth client identifier used for xAI Grok device-code login."
  :type 'string
  :group 'lispm)

(defcustom lispm-grok-oauth-scope
  "openid profile email offline_access grok-cli:access api:access"
  "OAuth scopes requested during xAI Grok subscription login."
  :type 'string
  :group 'lispm)

(defcustom lispm-grok-client-version "1.0.67"
  "Client version header sent to `cli-chat-proxy.grok.com'."
  :type 'string
  :group 'lispm)

(defcustom lispm-grok-oauth-refresh-skew 3600
  "Seconds before JWT expiry to proactively refresh xAI OAuth tokens."
  :type 'integer
  :group 'lispm)

(defcustom lispm-grok-oauth-timeout 20
  "HTTP timeout in seconds for xAI OAuth discovery and token requests."
  :type 'integer
  :group 'lispm)

;;;; Pure Model & Origin Validation

(cl-defstruct (lispm-grok-oauth-tokens (:constructor lispm-grok-oauth-tokens-create)
                                       (:copier nil))
  "Immutable snapshot of persisted xAI Grok OAuth credentials."
  access-token
  refresh-token
  token-endpoint
  expires-at
  last-refresh
  id-token
  (token-type "Bearer"))

(defun lispm-grok-oauth--nonempty (value)
  "Return trimmed VALUE when it is a non-blank string, else nil."
  (when (stringp value)
    (let ((trimmed (string-trim value)))
      (unless (string-empty-p trimmed) trimmed))))

(defun lispm-grok-oauth--xai-host-p (host)
  "Return non-nil when lowercased HOST is `x.ai' or a `*.x.ai' subdomain."
  (and (stringp host)
       (or (equal host "x.ai")
           (string-suffix-p ".x.ai" host))))

(defun lispm-grok-oauth-url-problem (url &optional allow-proxy)
  "Return a problem symbol if URL is not an allowed xAI HTTPS origin, else nil.
When ALLOW-PROXY is non-nil, `cli-chat-proxy.grok.com' on port 443 is allowed."
  (if (not (stringp url))
      'malformed
    (let* ((trimmed (string-trim url))
           (parsed (and (not (string-empty-p trimmed))
                        (url-generic-parse-url trimmed)))
           (scheme (and parsed (url-type parsed)))
           (host (and parsed (url-host parsed)))
           (port (and parsed (url-port-if-non-default parsed)))
           (user (and parsed (url-user parsed)))
           (pass (and parsed (url-password parsed))))
      (cond
       ((or (null parsed) (string-empty-p trimmed)) 'malformed)
       ((or (string-search "\\" trimmed) user pass
            (let ((after (and scheme (string-remove-prefix (concat scheme "://") trimmed))))
              (and after (string-search "@" (car (split-string after "/"))))))
        'authority)
       ((not (equal (downcase (or scheme "")) "https")) 'scheme)
       ((or (null host) (string-empty-p host)) 'host)
       ((and allow-proxy (equal (downcase host) lispm-grok-oauth-proxy-host))
        (if (and port (not (eql port 443))) 'port nil))
       ((not (lispm-grok-oauth--xai-host-p (downcase host))) 'origin)
       (t nil)))))

(defun lispm-grok-oauth-valid-origin-p (url &optional allow-proxy)
  "Return non-nil when URL is a valid HTTPS xAI origin.
When ALLOW-PROXY is non-nil, `cli-chat-proxy.grok.com' is also accepted."
  (null (lispm-grok-oauth-url-problem url allow-proxy)))

(defun lispm-grok-oauth-proxy-url-p (url)
  "Return non-nil when URL targets `https://cli-chat-proxy.grok.com'."
  (and (lispm-grok-oauth-valid-origin-p url t)
       (equal (downcase (or (url-host (url-generic-parse-url (string-trim url))) ""))
              lispm-grok-oauth-proxy-host)))

(defun lispm-grok-oauth-retired-token-endpoint-p (url)
  "Return non-nil when URL is the retired `https://auth.x.ai/oauth/token' path."
  (when (lispm-grok-oauth-valid-origin-p url)
    (let* ((parsed (url-generic-parse-url (string-trim url)))
           (host (downcase (or (url-host parsed) "")))
           (path (or (url-filename parsed) "")))
      (and (equal host "auth.x.ai")
           (member path '("/oauth/token" "/oauth/token/"))))))

(defun lispm-grok-oauth-headers (backend)
  "Return required Grok Build proxy headers for BACKEND, or nil.
Headers are added only when BACKEND's `:url' targets `cli-chat-proxy.grok.com'."
  (let ((url (plist-get backend :url)))
    (when (lispm-grok-oauth-proxy-url-p url)
      (list "X-XAI-Token-Auth: xai-grok-cli"
            "x-authenticateresponse: authenticate-response"
            "x-grok-client-mode: headless"
            (concat "x-grok-client-version: " lispm-grok-client-version)
            "x-grok-client-identifier: grok-shell"))))

(defun lispm-grok-oauth--base64url-decode (segment)
  "Decode URL-safe base64 string SEGMENT without padding requirements."
  (let* ((std (replace-regexp-in-string
               "_" "/" (replace-regexp-in-string "-" "+" segment t t) t t))
         (rem (% (length std) 4))
         (padded (if (zerop rem) std (concat std (make-string (- 4 rem) ?=)))))
    (base64-decode-string padded)))

(defun lispm-grok-oauth-jwt-exp (token)
  "Return numeric `exp' Unix timestamp from JWT TOKEN, or nil if absent."
  (when (and (stringp token) (string-search "." token))
    (let ((parts (split-string token "\\.")))
      (when (>= (length parts) 2)
        (condition-case nil
            (let* ((raw (lispm-grok-oauth--base64url-decode (nth 1 parts)))
                   (json (lispm-json-decode (decode-coding-string raw 'utf-8)))
                   (exp (and (consp json) (alist-get 'exp json))))
              (and (numberp exp) (float exp)))
          (error nil))))))

(defun lispm-grok-oauth-expiring-p (tokens &optional now skew)
  "Return non-nil when TOKENS should be refreshed at NOW with SKEW seconds."
  (let* ((now (or now (float-time)))
         (skew (max 0 (or skew lispm-grok-oauth-refresh-skew)))
         (access (lispm-grok-oauth-tokens-access-token tokens))
         (exp (or (lispm-grok-oauth-jwt-exp access)
                  (lispm-grok-oauth-tokens-expires-at tokens))))
    (and (numberp exp) (<= exp (+ now skew)))))

(defun lispm-grok-oauth--form-encode (alist)
  "Encode ALIST of (KEY . VALUE) strings as `application/x-www-form-urlencoded'."
  (mapconcat (pcase-lambda (`(,k . ,v))
               (concat (url-hexify-string k) "=" (url-hexify-string v)))
             alist "&"))

(defun lispm-grok-oauth--tokens-to-json (tokens)
  "Serialize `lispm-grok-oauth-tokens' struct TOKENS to a JSON string."
  (lispm-json-encode
   `((access_token . ,(lispm-grok-oauth-tokens-access-token tokens))
     (refresh_token . ,(lispm-grok-oauth-tokens-refresh-token tokens))
     ,@(when-let* ((ep (lispm-grok-oauth-tokens-token-endpoint tokens)))
         `((token_endpoint . ,ep)))
     ,@(when-let* ((exp (lispm-grok-oauth-tokens-expires-at tokens)))
         `((expires_at . ,exp)))
     ,@(when-let* ((lr (lispm-grok-oauth-tokens-last-refresh tokens)))
         `((last_refresh . ,lr)))
     ,@(when-let* ((id (lispm-grok-oauth-tokens-id-token tokens)))
         `((id_token . ,id)))
     (token_type . ,(or (lispm-grok-oauth-tokens-token-type tokens) "Bearer")))))

(defun lispm-grok-oauth--tokens-from-json (raw)
  "Parse JSON string RAW into a `lispm-grok-oauth-tokens' struct, or nil."
  (when (and (stringp raw) (not (string-blank-p raw)))
    (condition-case nil
        (let ((obj (lispm-json-decode raw)))
          (when (consp obj)
            (let ((access (lispm-grok-oauth--nonempty (alist-get 'access_token obj)))
                  (refresh (lispm-grok-oauth--nonempty (alist-get 'refresh_token obj))))
              (when (and access refresh)
                (lispm-grok-oauth-tokens-create
                 :access-token access
                 :refresh-token refresh
                 :token-endpoint (lispm-grok-oauth--nonempty (alist-get 'token_endpoint obj))
                 :expires-at (let ((v (alist-get 'expires_at obj))) (and (numberp v) (float v)))
                 :last-refresh (lispm-grok-oauth--nonempty (alist-get 'last_refresh obj))
                 :id-token (lispm-grok-oauth--nonempty (alist-get 'id_token obj))
                 :token-type (or (lispm-grok-oauth--nonempty (alist-get 'token_type obj))
                                 "Bearer"))))))
      (error nil))))

;;;; Token Storage Boundary

(defun lispm-grok-oauth-fallback-file ()
  "Return the 0600 fallback file path used when LispM Auth is unavailable."
  (expand-file-name "grok-oauth.json" lispm-directory))

(defun lispm-grok-oauth--read-fallback-file ()
  "Read raw JSON token string from the fallback file, or nil."
  (let ((file (lispm-grok-oauth-fallback-file)))
    (when (file-readable-p file)
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents file)
            (buffer-string))
        (file-error nil)))))

(defun lispm-grok-oauth--write-fallback-file (json)
  "Write JSON token payload to the fallback file with 0600 permissions."
  (let* ((file (lispm-grok-oauth-fallback-file))
         (dir (file-name-directory file))
         (coding-system-for-write 'utf-8-unix))
    (make-directory dir t)
    (with-temp-file file
      (insert json))
    (set-file-modes file #o600)))

(defun lispm-grok-oauth-load-tokens (&optional no-prompt)
  "Load stored `lispm-grok-oauth-tokens', or return nil.
NO-PROMPT non-nil avoids unlocking the secret store."
  (or (when-let* ((raw (condition-case nil
                           (lispm-secret-get lispm-grok-oauth-secret-id no-prompt)
                         (error nil))))
        (lispm-grok-oauth--tokens-from-json raw))
      (when-let* ((raw (lispm-grok-oauth--read-fallback-file)))
        (lispm-grok-oauth--tokens-from-json raw))))

(defun lispm-grok-oauth-save-tokens (tokens)
  "Persist `lispm-grok-oauth-tokens' TOKENS to LispM Auth or 0600 fallback."
  (let ((json (lispm-grok-oauth--tokens-to-json tokens)))
    (if (lispm-secret-available-p)
        (progn
          (lispm-secret-set lispm-grok-oauth-secret-id json)
          (let ((fallback (lispm-grok-oauth-fallback-file)))
            (when (file-exists-p fallback)
              (condition-case nil (delete-file fallback) (file-error nil)))))
      (lispm-grok-oauth--write-fallback-file json))
    tokens))

(defun lispm-grok-oauth-clear-tokens ()
  "Remove stored Grok OAuth tokens from both secret store and fallback file."
  (condition-case nil
      (lispm-secret-delete lispm-grok-oauth-secret-id)
    (error nil))
  (let ((fallback (lispm-grok-oauth-fallback-file)))
    (when (file-exists-p fallback)
      (condition-case nil (delete-file fallback) (file-error nil)))))

(defun lispm-grok-oauth-authenticated-p ()
  "Return non-nil when Grok OAuth credentials exist without prompting."
  (or (condition-case nil
          (lispm-secret-exists-p lispm-grok-oauth-secret-id)
        (error nil))
      (and (lispm-grok-oauth--tokens-from-json
            (lispm-grok-oauth--read-fallback-file))
           t)))

;;;; HTTP Transport Boundary (Sync & Async)

(defconst lispm-grok-oauth--status-marker "\n__LISPM_OAUTH_STATUS__:"
  "Sentinel printed by curl before the HTTP status code.")

(defun lispm-grok-oauth--parse-curl-output (output)
  "Split curl OUTPUT into `(STATUS . BODY)'."
  (let ((at (string-search lispm-grok-oauth--status-marker output)))
    (if at
        (cons (string-to-number
               (substring output (+ at (length lispm-grok-oauth--status-marker))))
              (string-trim (substring output 0 at)))
      (cons 0 (string-trim output)))))

(defun lispm-grok-oauth--curl-args (method url headers timeout)
  "Build curl command-line arguments for METHOD, URL, HEADERS, and TIMEOUT."
  (append (list lispm-curl-program "--silent" "--show-error"
                "--request" method
                "--connect-timeout" (number-to-string (min 15 timeout))
                "--max-time" (number-to-string timeout))
          (mapcan (lambda (h) (list "-H" h)) headers)
          (list "--write-out" (concat lispm-grok-oauth--status-marker "%{http_code}\n")
                url)))

(defun lispm-grok-oauth--curl-sync (method url headers body timeout)
  "Run synchronous HTTP METHOD request to URL with HEADERS, BODY, and TIMEOUT.
Return `(STATUS . RESPONSE-BODY)'."
  (let ((args (append (lispm-grok-oauth--curl-args method url headers timeout)
                      (when body (list "--data-binary" "@-")))))
    (with-temp-buffer
      (when body (insert body))
      (let ((coding-system-for-read 'utf-8)
            (coding-system-for-write 'utf-8-unix))
        (apply #'call-process-region (point-min) (point-max)
               (car args) t t nil (cdr args)))
      (lispm-grok-oauth--parse-curl-output (buffer-string)))))

(defun lispm-grok-oauth--curl-async (method url headers body timeout callback)
  "Run async HTTP METHOD request to URL with HEADERS, BODY, and TIMEOUT.
Call CALLBACK with `(STATUS RESPONSE-BODY)' when curl finishes."
  (let* ((args (append (lispm-grok-oauth--curl-args method url headers timeout)
                       (when body (list "--data-binary" "@-"))))
         (chunks nil)
         (proc (make-process
                :name "lispm-grok-oauth"
                :buffer nil
                :noquery t
                :connection-type 'pipe
                :coding '(utf-8 . utf-8-unix)
                :command args
                :filter (lambda (_p chunk) (push chunk chunks))
                :sentinel
                (lambda (p _ev)
                  (unless (process-live-p p)
                    (pcase-let ((`(,status . ,resp)
                                 (lispm-grok-oauth--parse-curl-output
                                  (apply #'concat (nreverse chunks)))))
                      (funcall callback status resp)))))))
    (when body
      (process-send-string proc body)
      (process-send-eof proc))
    proc))

(defvar lispm-grok-oauth-http-function #'lispm-grok-oauth--curl-sync
  "Function `(METHOD URL HEADERS BODY TIMEOUT)' returning `(STATUS . BODY)'.
Tests bind this to avoid real network requests.")

(defvar lispm-grok-oauth-http-async-function #'lispm-grok-oauth--curl-async
  "Function `(METHOD URL HEADERS BODY TIMEOUT CALLBACK)' for async requests.
Tests bind this to avoid real network requests.")

;;;; OIDC Discovery & Token Refresh

(defun lispm-grok-oauth--validate-endpoint (url field)
  "Validate discovery URL for FIELD is an allowed HTTPS xAI origin."
  (if (lispm-grok-oauth-valid-origin-p url)
      (string-trim url)
    (signal 'lispm-grok-oauth-error
            (list (format "xAI OIDC discovery returned invalid %s (%s)"
                          field (lispm-grok-oauth-url-problem url))))))

(defun lispm-grok-oauth--discover-token-endpoint ()
  "Fetch and validate `token_endpoint' from xAI OIDC discovery."
  (pcase-let ((`(,status . ,body)
               (funcall lispm-grok-oauth-http-function
                        "GET" lispm-grok-oauth-discovery-url
                        '("Accept: application/json") nil lispm-grok-oauth-timeout)))
    (unless (eql status 200)
      (signal 'lispm-grok-oauth-error
              (list (format "xAI OIDC discovery failed (HTTP %s)" status))))
    (let* ((json (condition-case err
                     (lispm-json-decode body)
                   (error (signal 'lispm-grok-oauth-error
                                  (list (format "xAI OIDC discovery invalid JSON: %s"
                                                (error-message-string err)))))))
           (endpoint (and (consp json)
                          (lispm-grok-oauth--nonempty (alist-get 'token_endpoint json)))))
      (unless endpoint
        (signal 'lispm-grok-oauth-error
                (list "xAI OIDC discovery response missing token_endpoint")))
      (lispm-grok-oauth--validate-endpoint endpoint "token_endpoint"))))

(defun lispm-grok-oauth--resolve-token-endpoint (cached)
  "Return validated token endpoint from CACHED value or fresh OIDC discovery."
  (let ((clean (lispm-grok-oauth--nonempty cached)))
    (if (and clean
             (lispm-grok-oauth-valid-origin-p clean)
             (not (lispm-grok-oauth-retired-token-endpoint-p clean)))
        clean
      (lispm-grok-oauth--discover-token-endpoint))))

(defun lispm-grok-oauth--tokens-from-response (json token-endpoint &optional fallback-refresh)
  "Build `lispm-grok-oauth-tokens' from OAuth token JSON and TOKEN-ENDPOINT.
When JSON omits a rotated refresh token, reuse FALLBACK-REFRESH."
  (let* ((access (lispm-grok-oauth--nonempty (alist-get 'access_token json)))
         (refresh (or (lispm-grok-oauth--nonempty (alist-get 'refresh_token json))
                      (lispm-grok-oauth--nonempty fallback-refresh)))
         (expires-in (alist-get 'expires_in json))
         (now (float-time))
         (expires-at (or (lispm-grok-oauth-jwt-exp access)
                         (and (numberp expires-in) (+ now (float expires-in))))))
    (unless access
      (signal 'lispm-grok-oauth-error
              (list "xAI OAuth token response missing access_token")))
    (unless refresh
      (signal 'lispm-grok-oauth-relogin-required
              (list "xAI OAuth token response missing refresh_token; run M-x lispm-grok-login")))
    (lispm-grok-oauth-tokens-create
     :access-token access
     :refresh-token refresh
     :token-endpoint token-endpoint
     :expires-at expires-at
     :last-refresh (format-time-string "%FT%TZ" nil t)
     :id-token (lispm-grok-oauth--nonempty (alist-get 'id_token json))
     :token-type (or (lispm-grok-oauth--nonempty (alist-get 'token_type json)) "Bearer"))))

(defun lispm-grok-oauth-refresh (&optional tokens)
  "Refresh xAI OAuth TOKENS, persist them, and return the updated struct."
  (let* ((current (or tokens (lispm-grok-oauth-load-tokens)))
         (refresh (and current (lispm-grok-oauth-tokens-refresh-token current))))
    (unless (lispm-grok-oauth--nonempty refresh)
      (signal 'lispm-grok-oauth-relogin-required
              (list "No Grok OAuth refresh token stored; run M-x lispm-grok-login")))
    (let* ((endpoint (lispm-grok-oauth--resolve-token-endpoint
                      (lispm-grok-oauth-tokens-token-endpoint current)))
           (form (lispm-grok-oauth--form-encode
                  `(("grant_type" . "refresh_token")
                    ("client_id" . ,lispm-grok-oauth-client-id)
                    ("refresh_token" . ,refresh))))
           (resp (funcall lispm-grok-oauth-http-function
                          "POST" endpoint
                          '("Content-Type: application/x-www-form-urlencoded"
                            "Accept: application/json")
                          form lispm-grok-oauth-timeout))
           (status (car resp))
           (body (cdr resp)))
      (cond
       ((eql status 403)
        (signal 'lispm-grok-oauth-tier-denied
                (list (concat "xAI token refresh failed with HTTP 403. "
                              "This Grok account may not be enabled for OAuth API access; "
                              "use standard xAI API key mode (`xai') or check your subscription."))))
       ((memq status '(400 401))
        (signal 'lispm-grok-oauth-relogin-required
                (list (format "xAI OAuth session expired (HTTP %d); run M-x lispm-grok-login" status))))
       ((not (eql status 200))
        (signal 'lispm-grok-oauth-error
                (list (format "xAI token refresh failed (HTTP %s): %s" status body))))
       (t
        (let* ((json (condition-case err
                         (lispm-json-decode body)
                       (error (signal 'lispm-grok-oauth-error
                                      (list (format "xAI refresh returned invalid JSON: %s"
                                                    (error-message-string err)))))))
               (updated (lispm-grok-oauth--tokens-from-response json endpoint refresh)))
          (lispm-grok-oauth-save-tokens updated)))))))

(defun lispm-grok-oauth-token ()
  "Return a valid xAI Grok OAuth access token, refreshing proactively if needed.
Suitable as the `:key' function of a `lispm-backends' entry."
  (let ((tokens (lispm-grok-oauth-load-tokens)))
    (unless tokens
      (user-error "%s" (lispm-tr "Not signed in to Grok subscription; run M-x lispm-grok-login")))
    (when (lispm-grok-oauth-expiring-p tokens)
      (setq tokens (lispm-grok-oauth-refresh tokens)))
    (lispm-grok-oauth-tokens-access-token tokens)))

;;;; Backend Registration & Settings Integration

(defun lispm-grok-oauth-backend-spec ()
  "Return the default `lispm-backends' plist for `grok-subscription'."
  (list :api 'openai
        :url lispm-grok-oauth-default-base-url
        :model lispm-grok-oauth-default-model
        :models (copy-sequence lispm-grok-oauth-default-models)
        :key #'lispm-grok-oauth-token
        :headers #'lispm-grok-oauth-headers
        :max-tokens nil
        :features '(streaming stream-usage)))

(defun lispm-grok-oauth-backend-p (name backend)
  "Return non-nil when backend NAME / BACKEND uses Grok subscription OAuth."
  (or (eq name 'grok-subscription)
      (eq (plist-get backend :key) #'lispm-grok-oauth-token)))

(defun lispm-grok-oauth-ensure-backend (&optional activate save)
  "Ensure `grok-subscription' exists in `lispm-backends'.
When ACTIVATE is non-nil, select it as the active model backend.
When SAVE is non-nil, persist settings."
  (unless (assq 'grok-subscription lispm-backends)
    (lispm-backend-add 'grok-subscription (lispm-grok-oauth-backend-spec) save))
  (when activate
    (lispm-set-model 'grok-subscription nil save)))

(defun lispm-grok-oauth--backend-status (name backend)
  "Report status of Grok subscription backend NAME / BACKEND for settings."
  (when (lispm-grok-oauth-backend-p name backend)
    (if (lispm-grok-oauth-authenticated-p)
        (list :state 'ready
              :message (lispm-tr "Ready; signed in to Grok subscription."))
      (list :state 'no-key
            :message (lispm-tr "Not signed in to Grok subscription.")))))

(defun lispm-grok-oauth--backend-actions (name)
  "Offer sign-in and sign-out actions for Grok subscription backend NAME."
  (let ((backend (and name (alist-get name lispm-backends))))
    (when (lispm-grok-oauth-backend-p name backend)
      (if (lispm-grok-oauth-authenticated-p)
          (list (list (lispm-tr "Re-authenticate Grok…")
                      #'lispm-grok-login
                      (lispm-tr "Start a new Grok subscription OAuth login."))
                (list (lispm-tr "Sign Out of Grok")
                      #'lispm-grok-logout
                      (lispm-tr "Remove stored Grok subscription OAuth tokens.")))
        (list (list (lispm-tr "Sign In with Grok…")
                    #'lispm-grok-login
                    (lispm-tr "Sign in with your SuperGrok or X Premium+ subscription.")))))))

(add-hook 'lispm-backend-status-functions #'lispm-grok-oauth--backend-status)
(add-hook 'lispm-backend-action-functions #'lispm-grok-oauth--backend-actions)

;;;; Non-Blocking Device-Code Login Flow

(defvar lispm-grok-oauth--poll-timer nil
  "Active timer polling xAI's token endpoint during device-code login.")

(defun lispm-grok-cancel-login ()
  "Cancel any in-progress Grok subscription device-code login."
  (interactive)
  (when (timerp lispm-grok-oauth--poll-timer)
    (cancel-timer lispm-grok-oauth--poll-timer)
    (setq lispm-grok-oauth--poll-timer nil)))

(defun lispm-grok-oauth--notify (on-status text)
  "Report status TEXT via ON-STATUS callback or `message'."
  (if (functionp on-status)
      (funcall on-status text)
    (message "%s" text)))

(defun lispm-grok-oauth--schedule-poll (state)
  "Schedule the next device-code poll using mutable session plist STATE."
  (lispm-grok-cancel-login)
  (let ((interval (max 1 (or (plist-get state :interval) 5))))
    (setq lispm-grok-oauth--poll-timer
          (run-at-time interval nil #'lispm-grok-oauth--poll-step state))))

(defun lispm-grok-oauth--poll-step (state)
  "Perform one async device-code token poll for login STATE."
  (setq lispm-grok-oauth--poll-timer nil)
  (let ((deadline (plist-get state :deadline))
        (on-status (plist-get state :on-status))
        (on-complete (plist-get state :on-complete)))
    (if (> (float-time) deadline)
        (let ((msg (lispm-tr "Grok login timed out. Start again to get a new code.")))
          (lispm-grok-oauth--notify on-status msg)
          (when (functionp on-complete) (funcall on-complete nil msg)))
      (let ((form (lispm-grok-oauth--form-encode
                   `(("grant_type" . ,lispm-grok-oauth-device-grant-type)
                     ("client_id" . ,lispm-grok-oauth-client-id)
                     ("device_code" . ,(plist-get state :device-code))))))
        (funcall lispm-grok-oauth-http-async-function
                 "POST" (plist-get state :token-endpoint)
                 '("Content-Type: application/x-www-form-urlencoded"
                   "Accept: application/json")
                 form lispm-grok-oauth-timeout
                 (lambda (status body)
                   (lispm-grok-oauth--handle-poll-response state status body)))))))

(defun lispm-grok-oauth--handle-poll-response (state status body)
  "Handle token poll HTTP STATUS and BODY for login STATE."
  (let* ((json (condition-case nil (lispm-json-decode body) (error nil)))
         (err-code (and (consp json) (alist-get 'error json)))
         (on-status (plist-get state :on-status))
         (on-complete (plist-get state :on-complete)))
    (cond
     ((eql status 200)
      (condition-case err
          (let ((tokens (lispm-grok-oauth--tokens-from-response
                         json (plist-get state :token-endpoint))))
            (lispm-grok-oauth-save-tokens tokens)
            (when (plist-get state :register)
              (lispm-grok-oauth-ensure-backend (plist-get state :activate) t))
            (run-hooks 'lispm-settings-change-hook)
            (let ((msg (lispm-tr "Signed in to Grok subscription.")))
              (lispm-grok-oauth--notify on-status msg)
              (when (functionp on-complete) (funcall on-complete tokens nil))))
        (error
         (let ((msg (error-message-string err)))
           (lispm-grok-oauth--notify on-status msg)
           (when (functionp on-complete) (funcall on-complete nil msg))))))
     ((equal err-code "authorization_pending")
      (lispm-grok-oauth--schedule-poll state))
     ((equal err-code "slow_down")
      (plist-put state :interval (+ (or (plist-get state :interval) 5) 5))
      (lispm-grok-oauth--schedule-poll state))
     ((member err-code '("expired_token" "access_denied"))
      (let ((msg (if (equal err-code "access_denied")
                     (lispm-tr "Grok login was denied.")
                   (lispm-tr "Grok login code expired. Start again."))))
        (lispm-grok-oauth--notify on-status msg)
        (when (functionp on-complete) (funcall on-complete nil msg))))
     (t
      (let ((msg (format "Grok login failed (HTTP %s): %s"
                         status (or (and (consp json) (alist-get 'error_description json))
                                    err-code body))))
        (lispm-grok-oauth--notify on-status msg)
        (when (functionp on-complete) (funcall on-complete nil msg)))))))

(defun lispm-grok-oauth--open-browser-p (no-browser)
  "Return non-nil when login should open a browser unless NO-BROWSER is non-nil."
  (and (not no-browser)
       (not noninteractive)
       (display-graphic-p)
       (not (getenv "SSH_CONNECTION"))
       (not (getenv "SSH_TTY"))))

;;;###autoload
(cl-defun lispm-grok-login (&key on-status on-complete (register t) activate no-browser)
  "Sign in to xAI Grok subscription via RFC 8628 device-code OAuth.
ON-STATUS receives progress strings; ON-COMPLETE receives `(TOKENS ERR)'.
When REGISTER is non-nil, ensures `grok-subscription' is in `lispm-backends'.
When ACTIVATE is non-nil, selects `grok-subscription' as the active backend.
When NO-BROWSER is non-nil, prints the URL without opening a browser."
  (interactive)
  (lispm-grok-cancel-login)
  (lispm-grok-oauth--notify on-status (lispm-tr "Starting Grok subscription sign-in…"))
  (let ((token-endpoint
         (condition-case err
             (lispm-grok-oauth--discover-token-endpoint)
           (error
            (let ((msg (error-message-string err)))
              (lispm-grok-oauth--notify on-status msg)
              (when (functionp on-complete) (funcall on-complete nil msg))
              nil)))))
    (when token-endpoint
      (let ((form (lispm-grok-oauth--form-encode
                   `(("client_id" . ,lispm-grok-oauth-client-id)
                     ("scope" . ,lispm-grok-oauth-scope)))))
        (funcall lispm-grok-oauth-http-async-function
                 "POST" lispm-grok-oauth-device-code-url
                 '("Content-Type: application/x-www-form-urlencoded"
                   "Accept: application/json")
                 form lispm-grok-oauth-timeout
                 (lambda (status body)
                   (lispm-grok-oauth--handle-device-code-response
                    status body token-endpoint
                    on-status on-complete register activate no-browser)))))))

(defun lispm-grok-oauth--handle-device-code-response
    (status body token-endpoint on-status on-complete register activate no-browser)
  "Handle device-code HTTP STATUS and BODY, then poll TOKEN-ENDPOINT.
Progress reports to ON-STATUS and completion to ON-COMPLETE; REGISTER,
ACTIVATE, and NO-BROWSER mirror `lispm-grok-login'."
  (if (not (eql status 200))
      (let ((msg (format "Grok device-code request failed (HTTP %s): %s" status body)))
        (lispm-grok-oauth--notify on-status msg)
        (when (functionp on-complete) (funcall on-complete nil msg)))
    (let* ((json (condition-case nil (lispm-json-decode body) (error nil)))
           (device-code (and (consp json) (lispm-grok-oauth--nonempty (alist-get 'device_code json))))
           (user-code (and (consp json) (lispm-grok-oauth--nonempty (alist-get 'user_code json))))
           (verify-url (and (consp json)
                            (or (lispm-grok-oauth--nonempty
                                 (alist-get 'verification_uri_complete json))
                                (lispm-grok-oauth--nonempty
                                 (alist-get 'verification_uri json)))))
           (expires-in (or (and (consp json) (numberp (alist-get 'expires_in json))
                                (alist-get 'expires_in json))
                           600))
           (interval (or (and (consp json) (numberp (alist-get 'interval json))
                              (alist-get 'interval json))
                         5)))
      (if (not (and device-code user-code verify-url))
          (let ((msg (lispm-tr "Grok device-code response was incomplete.")))
            (lispm-grok-oauth--notify on-status msg)
            (when (functionp on-complete) (funcall on-complete nil msg)))
        (when (and (not noninteractive) (fboundp 'kill-new))
          (kill-new user-code))
        (when (lispm-grok-oauth--open-browser-p no-browser)
          (browse-url verify-url))
        (lispm-grok-oauth--notify
         on-status
         (lispm-tr "Open %s and confirm code %s (waiting for authorization…)"
                   verify-url user-code))
        (lispm-grok-oauth--schedule-poll
         (list :device-code device-code
               :token-endpoint token-endpoint
               :interval interval
               :deadline (+ (float-time) expires-in)
               :on-status on-status
               :on-complete on-complete
               :register register
               :activate activate))))))

;;;###autoload
(defun lispm-grok-logout ()
  "Sign out of Grok subscription OAuth and remove stored tokens."
  (interactive)
  (lispm-grok-cancel-login)
  (lispm-grok-oauth-clear-tokens)
  (run-hooks 'lispm-settings-change-hook)
  (message "%s" (lispm-tr "Signed out of Grok subscription.")))

(provide 'lispm-grok-oauth)
;;; lispm-grok-oauth.el ends here
