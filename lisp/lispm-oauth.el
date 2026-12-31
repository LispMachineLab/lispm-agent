;;; lispm-oauth.el --- Generic OAuth 2.0 subscription runtime for LispM  -*- lexical-binding: t; -*-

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

;; Generic OAuth 2.0 subscription authentication runtime for LispM backends.
;; Providers (Grok, Qwen, OpenAI Codex, GitHub Copilot, Anthropic Claude)
;; register declaratively via `lispm-oauth-define-provider' and share:
;;   - Origin-pinned HTTPS URL validation (preventing Bearer token leaks)
;;   - Encrypted token persistence via LispM Auth (atomic 0600 file fallback)
;;   - JWT `exp' decoding and proactive token refresh
;;   - Generation-guarded non-blocking login flows:
;;       * `device-code'    (RFC 8628, with optional S256 PKCE)
;;       * `pkce-loopback'  (Authorization Code + PKCE on 127.0.0.1)
;;       * `pkce-code-paste' (Authorization Code + PKCE via pasted code)
;;   - Control Panel status and Sign In / Sign Out action hooks.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-parse)
(require 'url-util)
(require 'lispm-i18n)
(require 'lispm-util)
(require 'lispm-secrets)
(require 'lispm-core)
(require 'lispm-api)
(require 'lispm-settings)

;;;; Errors

(define-error 'lispm-oauth-error "LispM OAuth error")
(define-error 'lispm-oauth-tier-denied
              "OAuth account is not authorized for API access"
              'lispm-oauth-error)
(define-error 'lispm-oauth-relogin-required
              "OAuth re-authentication required"
              'lispm-oauth-error)

;;;; Configuration & Models

(defconst lispm-oauth-device-grant-type
  "urn:ietf:params:oauth:grant-type:device_code"
  "RFC 8628 OAuth 2.0 device code grant type URN.")

(defcustom lispm-oauth-timeout 20
  "HTTP timeout in seconds for OAuth discovery, login, and refresh requests."
  :type 'integer
  :group 'lispm)

(cl-defstruct (lispm-oauth-provider (:constructor lispm-oauth-provider-create)
                                    (:copier nil))
  "Declarative specification for an OAuth subscription provider."
  id                      ; symbol, e.g. `grok-subscription'
  label                   ; display label (translatable English string)
  short-name              ; short display name, e.g. "Grok"
  flow                    ; `device-code', `pkce-loopback', or `pkce-code-paste'
  api                     ; `openai' or `anthropic'
  base-url                ; default inference base URL
  models-path             ; optional custom `/models' path string or 0-arg fn
  model                   ; default model name
  models                  ; list of additional curated model names
  features                ; backend `:features' list
  client-id               ; string or 0-arg function returning client_id
  client-secret           ; optional string or 0-arg function returning client_secret
  scope                   ; OAuth scope string
  discovery-url           ; optional OIDC discovery URL
  device-code-url         ; RFC 8628 device code URL
  authorize-url           ; OAuth authorize URL (PKCE flows)
  token-url               ; OAuth token / refresh URL
  token-content-type      ; `form' (default) or `json'
  redirect-uri            ; fixed redirect URI (PKCE flows)
  callback-port           ; loopback port for `pkce-loopback'
  callback-path           ; loopback path for `pkce-loopback'
  extra-auth-params       ; extra (KEY . VALUE) alist for authorize URL
  pkce                    ; non-nil to attach S256 PKCE to `device-code'
  allowed-hosts           ; list of allowed domain suffixes (e.g. ("x.ai"))
  proxy-hosts             ; list of exact inference proxy hosts
  retired-endpoint-p      ; optional predicate (URL) -> non-nil if retired
  headers-fn              ; function (BACKEND) -> list of extra HTTP headers
  key-fn                  ; public 0/1-arg `:key' function symbol
  refresh-skew            ; proactive refresh window in seconds (default 120)
  refresh-fn              ; optional custom refresh (PROVIDER TOKENS) -> TOKENS
  exchange-fn             ; optional post-login exchange (PROVIDER TOKENS) -> TOKENS
  tier-denied-hint)       ; optional hint appended on HTTP 403 refresh failure

(cl-defstruct (lispm-oauth-tokens (:constructor lispm-oauth-tokens-create)
                                  (:copier nil))
  "Immutable snapshot of persisted OAuth credentials for one provider."
  access-token
  refresh-token
  token-endpoint
  expires-at
  last-refresh
  id-token
  (token-type "Bearer"))

;;;; Provider Registry

(defvar lispm-oauth--providers nil
  "Ordered alist of `(ID . LISPM-OAUTH-PROVIDER)' entries.")

(defun lispm-oauth-define-provider (spec)
  "Register `lispm-oauth-provider' SPEC in `lispm-oauth--providers'."
  (cl-check-type spec lispm-oauth-provider)
  (let ((id (lispm-oauth-provider-id spec))
        (key-fn (lispm-oauth-provider-key-fn spec)))
    (when (symbolp key-fn)
      (put key-fn 'lispm-api-key-accepts-backend t))
    (setq lispm-oauth--providers
          (append (assq-delete-all id (copy-sequence lispm-oauth--providers))
                  (list (cons id spec))))
    spec))

(defun lispm-oauth-get-provider (id)
  "Return the registered `lispm-oauth-provider' for symbol ID, or nil."
  (cdr (assq id lispm-oauth--providers)))

(defun lispm-oauth-list-providers ()
  "Return all registered `lispm-oauth-provider' structs in registration order."
  (mapcar #'cdr lispm-oauth--providers))

(defun lispm-oauth-provider-for-backend (name &optional backend)
  "Return the `lispm-oauth-provider' matching backend NAME or BACKEND, or nil.
When BACKEND is non-nil, derives OAuth membership from its `:key' function
rather than NAME alone so switching a backend to an API key stops treating
it as OAuth."
  (if backend
      (let ((key (plist-get backend :key)))
        (and (symbolp key)
             (cl-find-if (lambda (p) (eq (lispm-oauth-provider-key-fn p) key))
                         (lispm-oauth-list-providers))))
    (and name (lispm-oauth-get-provider name))))

(defun lispm-oauth-remembered-provider (name &optional backend)
  "Resolve OAuth provider for NAME or BACKEND even if switched off OAuth."
  (or (lispm-oauth-provider-for-backend name backend)
      (when-let* ((pid (and backend (plist-get backend :oauth-provider))))
        (lispm-oauth-get-provider pid))
      (and name (lispm-oauth-get-provider name))))

(defun lispm-oauth-headers-fn-p (fn)
  "Return non-nil when FN is a registered OAuth provider `:headers' function."
  (and fn
       (cl-some (lambda (p) (equal (lispm-oauth-provider-headers-fn p) fn))
                (lispm-oauth-list-providers))))

(defun lispm-oauth-backend-p (name &optional backend)
  "Return non-nil when backend NAME / BACKEND uses a registered OAuth provider."
  (and (lispm-oauth-provider-for-backend name backend) t))

(defun lispm-oauth-client-id (provider)
  "Resolve the OAuth `client_id' string for PROVIDER."
  (let* ((cid (lispm-oauth-provider-client-id provider))
         (val (lispm-oauth-nonempty (if (functionp cid) (funcall cid) cid))))
    (unless val
      (user-error "%s OAuth client_id is not configured"
                  (lispm-oauth-provider-short-name provider)))
    val))

(defun lispm-oauth-client-secret (provider)
  "Resolve optional OAuth `client_secret' string for PROVIDER, or nil."
  (let ((sec (lispm-oauth-provider-client-secret provider)))
    (lispm-oauth-nonempty (if (functionp sec) (funcall sec) sec))))

;;;; Pure Helpers: Origin Validation, PKCE, JWT, Encoding

(defun lispm-oauth-nonempty (value)
  "Return trimmed VALUE when it is a non-blank string, else nil."
  (when (stringp value)
    (let ((trimmed (string-trim value)))
      (unless (string-empty-p trimmed) trimmed))))

(defun lispm-oauth--host-allowed-p (host allowed-hosts)
  "Return non-nil when lowercased HOST matches any suffix in ALLOWED-HOSTS."
  (and (stringp host)
       (cl-some (lambda (suffix)
                  (let ((s (downcase suffix)))
                    (or (equal host s)
                        (string-suffix-p (concat "." s) host))))
                allowed-hosts)))

(defun lispm-oauth-url-problem (url provider &optional allow-proxy)
  "Return a problem symbol if URL is not an allowed HTTPS origin for PROVIDER.
When ALLOW-PROXY is non-nil, PROVIDER's `proxy-hosts' on port 443 are allowed."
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
       ((and allow-proxy
             (member (downcase host)
                     (mapcar #'downcase (lispm-oauth-provider-proxy-hosts provider))))
        (if (and port (not (eql port 443))) 'port nil))
       ((not (lispm-oauth--host-allowed-p (downcase host)
                                          (lispm-oauth-provider-allowed-hosts provider)))
        'origin)
       (t nil)))))

(defun lispm-oauth-valid-origin-p (url provider &optional allow-proxy)
  "Return non-nil when URL is a valid HTTPS origin for PROVIDER.
When ALLOW-PROXY is non-nil, PROVIDER's `proxy-hosts' are also accepted."
  (null (lispm-oauth-url-problem url provider allow-proxy)))

(defun lispm-oauth-base64url-encode (raw)
  "Encode unibyte string RAW as unpadded URL-safe base64."
  (let ((b64 (base64-encode-string raw t)))
    (replace-regexp-in-string
     "=+\\'" ""
     (replace-regexp-in-string
      "/" "_" (replace-regexp-in-string "+" "-" b64 t t) t t))))

(defun lispm-oauth-base64url-decode (segment)
  "Decode URL-safe base64 string SEGMENT without padding requirements."
  (let* ((std (replace-regexp-in-string
               "_" "/" (replace-regexp-in-string "-" "+" segment t t) t t))
         (rem (% (length std) 4))
         (padded (if (zerop rem) std (concat std (make-string (- 4 rem) ?=)))))
    (base64-decode-string padded)))

(defun lispm-oauth--os-random-bytes (n)
  "Return N cryptographically secure random unibyte bytes from the OS.
Signals `lispm-oauth-error' if no OS CSPRNG source is available."
  (let ((bytes
         (or (when (file-readable-p "/dev/urandom")
               (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (let ((coding-system-for-read 'no-conversion))
                   (when (eql 0 (call-process "dd" "/dev/urandom" t nil
                                              (format "bs=%d" n) "count=1"))
                     (let ((s (buffer-string)))
                       (and (>= (length s) n) (substring s 0 n)))))))
             (when-let* ((openssl (executable-find "openssl")))
               (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (let ((coding-system-for-read 'no-conversion))
                   (when (eql 0 (call-process openssl nil t nil
                                              "rand" (number-to-string n)))
                     (let ((s (buffer-string)))
                       (and (>= (length s) n) (substring s 0 n)))))))
             (when-let* ((py (or (executable-find "python3") (executable-find "python"))))
               (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (let ((coding-system-for-read 'no-conversion))
                   (when (eql 0 (call-process
                                 py nil t nil "-c"
                                 (format "import os,sys;sys.stdout.buffer.write(os.urandom(%d))" n)))
                     (let ((s (buffer-string)))
                       (and (>= (length s) n) (substring s 0 n))))))))))
    (unless (and (stringp bytes) (= (length bytes) n))
      (signal 'lispm-oauth-error
              (list "No OS cryptographic random source available for OAuth PKCE/state")))
    bytes))

(defun lispm-oauth-random-token (&optional bytes)
  "Return a cryptographically random URL-safe token of BYTES (default 32)."
  (lispm-oauth-base64url-encode
   (lispm-oauth--os-random-bytes (or bytes 32))))

(defun lispm-oauth-pkce-generate ()
  "Generate a fresh PKCE S256 pair `(VERIFIER . CHALLENGE)'."
  (let* ((verifier (lispm-oauth-random-token 32))
         (digest (secure-hash 'sha256 verifier nil nil t))
         (challenge (lispm-oauth-base64url-encode digest)))
    (cons verifier challenge)))

(defun lispm-oauth-jwt-exp (token)
  "Return numeric `exp' Unix timestamp from JWT TOKEN, or nil if absent."
  (when (and (stringp token) (string-search "." token))
    (let ((parts (split-string token "\\.")))
      (when (>= (length parts) 2)
        (condition-case nil
            (let* ((raw (lispm-oauth-base64url-decode (nth 1 parts)))
                   (json (lispm-json-decode (decode-coding-string raw 'utf-8)))
                   (exp (and (consp json) (alist-get 'exp json))))
              (and (numberp exp) (float exp)))
          (error nil))))))

(defun lispm-oauth-expiring-p (tokens &optional now skew)
  "Return non-nil when TOKENS should refresh at NOW within SKEW seconds."
  (let* ((now (or now (float-time)))
         (skew (max 0 (or skew 120)))
         (access (lispm-oauth-tokens-access-token tokens))
         (exp (or (lispm-oauth-jwt-exp access)
                  (lispm-oauth-tokens-expires-at tokens))))
    (and (numberp exp) (<= exp (+ now skew)))))

(defun lispm-oauth-form-encode (alist)
  "Encode ALIST of `(KEY . VALUE)' strings as `application/x-www-form-urlencoded'."
  (mapconcat (pcase-lambda (`(,k . ,v))
               (concat (url-hexify-string k) "=" (url-hexify-string v)))
             alist "&"))

(defun lispm-oauth--tokens-to-json (tokens)
  "Serialize `lispm-oauth-tokens' struct TOKENS to JSON."
  (lispm-json-encode
   `((access_token . ,(lispm-oauth-tokens-access-token tokens))
     ,@(when-let* ((rf (lispm-oauth-tokens-refresh-token tokens)))
         `((refresh_token . ,rf)))
     ,@(when-let* ((ep (lispm-oauth-tokens-token-endpoint tokens)))
         `((token_endpoint . ,ep)))
     ,@(when-let* ((exp (lispm-oauth-tokens-expires-at tokens)))
         `((expires_at . ,exp)))
     ,@(when-let* ((lr (lispm-oauth-tokens-last-refresh tokens)))
         `((last_refresh . ,lr)))
     ,@(when-let* ((id (lispm-oauth-tokens-id-token tokens)))
         `((id_token . ,id)))
     (token_type . ,(or (lispm-oauth-tokens-token-type tokens) "Bearer")))))

(defun lispm-oauth--tokens-from-json (raw)
  "Parse JSON string RAW into a `lispm-oauth-tokens' struct, or nil."
  (when (and (stringp raw) (not (string-blank-p raw)))
    (condition-case nil
        (let ((obj (lispm-json-decode raw)))
          (when (consp obj)
            (let ((access (lispm-oauth-nonempty (alist-get 'access_token obj)))
                  (refresh (lispm-oauth-nonempty (alist-get 'refresh_token obj))))
              (when (or access refresh)
                (lispm-oauth-tokens-create
                 :access-token access
                 :refresh-token refresh
                 :token-endpoint (lispm-oauth-nonempty (alist-get 'token_endpoint obj))
                 :expires-at (let ((v (alist-get 'expires_at obj))) (and (numberp v) (float v)))
                 :last-refresh (lispm-oauth-nonempty (alist-get 'last_refresh obj))
                 :id-token (lispm-oauth-nonempty (alist-get 'id_token obj))
                 :token-type (or (lispm-oauth-nonempty (alist-get 'token_type obj))
                                 "Bearer"))))))
      (error nil))))

;;;; Token Storage Boundary (Encrypted Secret Store + Atomic 0600 Fallback)

(defcustom lispm-oauth-fallback-directory
  (locate-user-emacs-file "lispm-oauth/")
  "Directory outside `lispm-directory' holding 0600 fallback OAuth tokens.
Kept outside `lispm-directory' so Git session archival never commits
plaintext OAuth credentials."
  :type 'directory
  :group 'lispm)

(defun lispm-oauth-secret-id (provider-id)
  "Return the LispM Auth secret identifier symbol for PROVIDER-ID."
  (intern (format "lispm-oauth-%s" provider-id)))

(defun lispm-oauth-fallback-file (provider-id)
  "Return the 0600 fallback file path for PROVIDER-ID."
  (expand-file-name (format "oauth-%s.json" provider-id)
                    lispm-oauth-fallback-directory))

(defun lispm-oauth--read-fallback-file (provider-id)
  "Read raw JSON token string for PROVIDER-ID from fallback file, or nil."
  (let ((file (lispm-oauth-fallback-file provider-id)))
    (when (file-readable-p file)
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents file)
            (buffer-string))
        (file-error nil)))))

(defun lispm-oauth--write-fallback-file (provider-id json)
  "Write JSON for PROVIDER-ID atomically with 0600 file permissions."
  (let* ((file (lispm-oauth-fallback-file provider-id))
         (dir (file-name-directory file))
         (coding-system-for-write 'utf-8-unix))
    (with-file-modes #o700
      (make-directory dir t))
    (set-file-modes dir #o700)
    (with-file-modes #o600
      (lispm-write-file-atomic file json))
    (set-file-modes file #o600)))

(defun lispm-oauth-load-tokens (provider-id &optional no-prompt)
  "Load stored `lispm-oauth-tokens' for PROVIDER-ID, or return nil.
NO-PROMPT non-nil avoids unlocking the encrypted secret store."
  (or (when-let* ((raw (condition-case nil
                           (lispm-secret-get (lispm-oauth-secret-id provider-id) no-prompt)
                         (error nil))))
        (lispm-oauth--tokens-from-json raw))
      (when-let* ((raw (lispm-oauth--read-fallback-file provider-id)))
        (lispm-oauth--tokens-from-json raw))))

(defvar lispm-oauth--auth-errors (make-hash-table :test #'eq)
  "Map of PROVIDER-ID to `(STATE . MESSAGE)' when refresh failed with 400/401/403.")

(defvar lispm-oauth--refreshing (make-hash-table :test #'eq)
  "Map of PROVIDER-ID to non-nil while a background token refresh is in flight.")

(defun lispm-oauth-auth-error (provider-id)
  "Return `(STATE . MESSAGE)' for PROVIDER-ID on auth error, else nil."
  (gethash provider-id lispm-oauth--auth-errors))

(defun lispm-oauth--set-auth-error (provider-id state message)
  "Record auth error STATE and MESSAGE for PROVIDER-ID and notify settings."
  (puthash provider-id (cons state message) lispm-oauth--auth-errors)
  (run-hooks 'lispm-settings-change-hook))

(defun lispm-oauth--clear-auth-error (provider-id)
  "Clear any recorded auth error for PROVIDER-ID."
  (when (gethash provider-id lispm-oauth--auth-errors)
    (remhash provider-id lispm-oauth--auth-errors)
    (run-hooks 'lispm-settings-change-hook)))

(defun lispm-oauth-save-tokens (provider-id tokens)
  "Persist `lispm-oauth-tokens' TOKENS for PROVIDER-ID."
  (let ((json (lispm-oauth--tokens-to-json tokens)))
    (if (lispm-secret-available-p)
        (progn
          (lispm-secret-set (lispm-oauth-secret-id provider-id) json)
          (let ((fallback (lispm-oauth-fallback-file provider-id)))
            (when (file-exists-p fallback)
              (condition-case nil (delete-file fallback) (file-error nil)))))
      (lispm-oauth--write-fallback-file provider-id json))
    (lispm-oauth--clear-auth-error provider-id)
    tokens))

(defun lispm-oauth-clear-tokens (provider-id)
  "Remove stored OAuth tokens for PROVIDER-ID from secret store and fallback.
Signal `lispm-oauth-error' if an existing credential cannot be deleted or
if the secret store is locked and deletion cannot be confirmed."
  (let ((id (lispm-oauth-secret-id provider-id))
        (fallback (lispm-oauth-fallback-file provider-id))
        (errors nil))
    (when (lispm-secret-available-p)
      (let* ((locked (and (fboundp 'lispm-auth-locked-p) (lispm-auth-locked-p)))
             (exists (condition-case nil (lispm-secret-exists-p id) (error t))))
        (when (or locked exists)
          (condition-case err
              (unless (lispm-secret-delete id)
                (push (if locked
                          (format "secret store is locked; unlock LispM Auth to remove %s" id)
                        (format "secret store did not delete %s" id))
                      errors))
            (error (push (error-message-string err) errors))))))
    (when (file-exists-p fallback)
      (condition-case err
          (delete-file fallback)
        (file-error (push (error-message-string err) errors))))
    (when errors
      (signal 'lispm-oauth-error
              (list (format "Failed to remove OAuth credentials for %s: %s"
                            provider-id (string-join (nreverse errors) "; ")))))
    (lispm-oauth--clear-auth-error provider-id)))

(defun lispm-oauth-authenticated-p (provider-id)
  "Return non-nil when credentials exist for PROVIDER-ID without prompting."
  (or (condition-case nil
          (lispm-secret-exists-p (lispm-oauth-secret-id provider-id))
        (error nil))
      (and (lispm-oauth--tokens-from-json
            (lispm-oauth--read-fallback-file provider-id))
           t)))

;;;; HTTP Transport Boundary (Sync & Async)

(defconst lispm-oauth--status-marker "\n__LISPM_OAUTH_STATUS__:"
  "Sentinel printed by curl before the HTTP status code.")

(defun lispm-oauth--parse-curl-output (output)
  "Split curl OUTPUT into `(STATUS . BODY)'."
  (let ((at (string-search lispm-oauth--status-marker output)))
    (if at
        (cons (string-to-number
               (substring output (+ at (length lispm-oauth--status-marker))))
              (string-trim (substring output 0 at)))
      (cons 0 (string-trim output)))))

(defun lispm-oauth--curl-args (method url timeout &optional body-file)
  "Build curl arguments for METHOD, URL, TIMEOUT, and optional BODY-FILE.
Headers are supplied via `--config -' on stdin so tokens stay off argv."
  (append (list lispm-curl-program "--silent" "--show-error"
                "--request" method
                "--connect-timeout" (number-to-string (min 15 timeout))
                "--max-time" (number-to-string timeout)
                "--config" "-")
          (when body-file (list "--data-binary" (concat "@" body-file)))
          (list "--write-out" (concat lispm-oauth--status-marker "%{http_code}\n")
                url)))

(defun lispm-oauth--write-temp-body (body)
  "Write BODY to a 0600 temporary file and return its path."
  (with-file-modes #o600
    (let ((file (make-temp-file "lispm-oauth-body-"))
          (coding-system-for-write 'utf-8-unix))
      (with-temp-file file
        (insert body))
      (set-file-modes file #o600)
      file)))

(defun lispm-oauth--curl-sync (method url headers body timeout)
  "Run synchronous HTTP METHOD request to URL with HEADERS, BODY, and TIMEOUT.
Return `(STATUS . RESPONSE-BODY)'."
  (let* ((config (lispm-api-curl-config headers))
         (body-file (and body (lispm-oauth--write-temp-body body)))
         (args (lispm-oauth--curl-args method url timeout body-file)))
    (unwind-protect
        (with-temp-buffer
          (insert config)
          (let ((coding-system-for-read 'utf-8)
                (coding-system-for-write 'utf-8-unix))
            (apply #'call-process-region (point-min) (point-max)
                   (car args) t t nil (cdr args)))
          (lispm-oauth--parse-curl-output (buffer-string)))
      (when (and body-file (file-exists-p body-file))
        (condition-case nil (delete-file body-file) (file-error nil))))))

(defun lispm-oauth--curl-async (method url headers body timeout callback)
  "Run async HTTP METHOD request to URL with HEADERS, BODY, and TIMEOUT.
Call CALLBACK with `(STATUS RESPONSE-BODY)' when curl finishes."
  (let* ((config (lispm-api-curl-config headers))
         (body-file (and body (lispm-oauth--write-temp-body body)))
         (args (lispm-oauth--curl-args method url timeout body-file))
         (chunks nil)
         (started nil)
         proc)
    (unwind-protect
        (progn
          (setq proc
                (make-process
                 :name "lispm-oauth"
                 :buffer nil
                 :noquery t
                 :connection-type 'pipe
                 :coding '(utf-8 . utf-8-unix)
                 :command args
                 :filter (lambda (_p chunk) (push chunk chunks))
                 :sentinel
                 (lambda (p _ev)
                   (unless (process-live-p p)
                     (when (and body-file (file-exists-p body-file))
                       (condition-case nil (delete-file body-file) (file-error nil)))
                     (pcase-let ((`(,status . ,resp)
                                  (lispm-oauth--parse-curl-output
                                   (apply #'concat (nreverse chunks)))))
                       (funcall callback status resp))))))
          (process-send-string proc config)
          (process-send-eof proc)
          (setq started t)
          proc)
      (unless started
        (when (and (processp proc) (process-live-p proc))
          (delete-process proc))
        (when (and body-file (file-exists-p body-file))
          (condition-case nil (delete-file body-file) (file-error nil)))))))

(defvar lispm-oauth-http-function #'lispm-oauth--curl-sync
  "Function `(METHOD URL HEADERS BODY TIMEOUT)' returning `(STATUS . BODY)'.
Tests bind this to avoid real network requests.")

(defvar lispm-oauth-http-async-function #'lispm-oauth--curl-async
  "Function `(METHOD URL HEADERS BODY TIMEOUT CALLBACK)' for async requests.
Tests bind this to avoid real network requests.")

;;;; OIDC Discovery & Token Refresh

(defun lispm-oauth-validate-endpoint (url provider field)
  "Validate discovery URL for PROVIDER and FIELD is an allowed HTTPS origin."
  (if (lispm-oauth-valid-origin-p url provider)
      (string-trim url)
    (signal 'lispm-oauth-error
            (list (format "%s OIDC discovery returned invalid %s (%s)"
                          (lispm-oauth-provider-short-name provider)
                          field (lispm-oauth-url-problem url provider))))))

(defun lispm-oauth--parse-discovery (provider status body)
  "Extract and validate `token_endpoint' from PROVIDER discovery STATUS and BODY."
  (unless (eql status 200)
    (signal 'lispm-oauth-error
            (list (format "%s OIDC discovery failed (HTTP %s)"
                          (lispm-oauth-provider-short-name provider) status))))
  (let* ((json (condition-case err
                   (lispm-json-decode body)
                 (error (signal 'lispm-oauth-error
                                (list (format "%s OIDC discovery invalid JSON: %s"
                                              (lispm-oauth-provider-short-name provider)
                                              (error-message-string err)))))))
         (endpoint (and (consp json)
                        (lispm-oauth-nonempty (alist-get 'token_endpoint json)))))
    (unless endpoint
      (signal 'lispm-oauth-error
              (list (format "%s OIDC discovery missing token_endpoint"
                            (lispm-oauth-provider-short-name provider)))))
    (lispm-oauth-validate-endpoint endpoint provider "token_endpoint")))

(defun lispm-oauth--resolve-token-endpoint-sync (provider cached)
  "Return validated token endpoint for PROVIDER from CACHED, static, or discovery."
  (let ((clean (lispm-oauth-nonempty cached))
        (retired-fn (lispm-oauth-provider-retired-endpoint-p provider)))
    (cond
     ((and clean
           (lispm-oauth-valid-origin-p clean provider)
           (not (and retired-fn (funcall retired-fn clean))))
      clean)
     ((lispm-oauth-provider-discovery-url provider)
      (pcase-let ((`(,status . ,body)
                   (funcall lispm-oauth-http-function
                            "GET" (lispm-oauth-provider-discovery-url provider)
                            '("Accept: application/json") nil lispm-oauth-timeout)))
        (lispm-oauth--parse-discovery provider status body)))
     ((lispm-oauth-provider-token-url provider)
      (lispm-oauth-validate-endpoint
       (lispm-oauth-provider-token-url provider) provider "token_url"))
     (t
      (signal 'lispm-oauth-error
              (list (format "%s has no token endpoint configured"
                            (lispm-oauth-provider-short-name provider))))))))

(defun lispm-oauth-resolve-token-endpoint-async (provider callback)
  "Resolve token endpoint for PROVIDER asynchronously; call CALLBACK `(URL ERR)'."
  (let ((disc (lispm-oauth-provider-discovery-url provider)))
    (if (not disc)
        (condition-case err
            (funcall callback
                     (lispm-oauth-validate-endpoint
                      (lispm-oauth-provider-token-url provider) provider "token_url")
                     nil)
          (error (funcall callback nil (error-message-string err))))
      (funcall lispm-oauth-http-async-function
               "GET" disc '("Accept: application/json") nil lispm-oauth-timeout
               (lambda (status body)
                 (condition-case err
                     (funcall callback
                              (lispm-oauth--parse-discovery provider status body)
                              nil)
                   (error (funcall callback nil (error-message-string err)))))))))

(defun lispm-oauth-encode-token-payload (provider alist)
  "Encode ALIST for PROVIDER's token endpoint; return `(HEADERS . BODY)'."
  (if (eq (lispm-oauth-provider-token-content-type provider) 'json)
      (cons '("Content-Type: application/json" "Accept: application/json")
            (lispm-json-encode
             (mapcar (pcase-lambda (`(,k . ,v)) (cons (intern k) v)) alist)))
    (cons '("Content-Type: application/x-www-form-urlencoded" "Accept: application/json")
          (lispm-oauth-form-encode alist))))

(defun lispm-oauth-tokens-from-response (provider json token-endpoint &optional fallback-refresh)
  "Build `lispm-oauth-tokens' for PROVIDER from JSON and TOKEN-ENDPOINT.
Reuses FALLBACK-REFRESH when JSON omits a rotated refresh token."
  (let* ((access (lispm-oauth-nonempty (alist-get 'access_token json)))
         (refresh (or (lispm-oauth-nonempty (alist-get 'refresh_token json))
                      (lispm-oauth-nonempty fallback-refresh)))
         (expires-in (alist-get 'expires_in json))
         (expires-at (or (lispm-oauth-jwt-exp access)
                         (and (numberp expires-in) (+ (float-time) (float expires-in))))))
    (unless access
      (signal 'lispm-oauth-error
              (list (format "%s OAuth token response missing access_token"
                            (lispm-oauth-provider-short-name provider)))))
    (lispm-oauth-tokens-create
     :access-token access
     :refresh-token refresh
     :token-endpoint token-endpoint
     :expires-at expires-at
     :last-refresh (format-time-string "%FT%TZ" nil t)
     :id-token (lispm-oauth-nonempty (alist-get 'id_token json))
     :token-type (or (lispm-oauth-nonempty (alist-get 'token_type json)) "Bearer"))))

(defun lispm-oauth-refresh (provider-id &optional tokens)
  "Refresh OAuth TOKENS for PROVIDER-ID, persist, and return updated struct."
  (let* ((provider (or (lispm-oauth-get-provider provider-id)
                       (signal 'lispm-oauth-error
                               (list (format "Unknown OAuth provider %s" provider-id)))))
         (current (or tokens (lispm-oauth-load-tokens provider-id)))
         (custom-refresh (lispm-oauth-provider-refresh-fn provider)))
    (unless current
      (signal 'lispm-oauth-relogin-required
              (list (format "Not signed in to %s; run M-x lispm-oauth-login"
                            (lispm-oauth-provider-short-name provider)))))
    (if custom-refresh
        (lispm-oauth-save-tokens provider-id (funcall custom-refresh provider current))
      (let ((refresh (lispm-oauth-tokens-refresh-token current)))
        (unless (lispm-oauth-nonempty refresh)
          (signal 'lispm-oauth-relogin-required
                  (list (format "No %s refresh token stored; run M-x lispm-oauth-login"
                                (lispm-oauth-provider-short-name provider)))))
        (let* ((endpoint (lispm-oauth--resolve-token-endpoint-sync
                          provider (lispm-oauth-tokens-token-endpoint current)))
               (encoded (lispm-oauth-encode-token-payload
                         provider
                         `(("grant_type" . "refresh_token")
                           ("client_id" . ,(lispm-oauth-client-id provider))
                           ,@(when-let* ((sec (lispm-oauth-client-secret provider)))
                               `(("client_secret" . ,sec)))
                           ("refresh_token" . ,refresh))))
               (resp (funcall lispm-oauth-http-function
                              "POST" endpoint (car encoded) (cdr encoded)
                              lispm-oauth-timeout))
               (status (car resp))
               (body (cdr resp))
               (name (lispm-oauth-provider-short-name provider)))
          (cond
           ((eql status 403)
            (let ((msg (concat (format "%s token refresh failed with HTTP 403." name)
                               (if-let* ((hint (lispm-oauth-provider-tier-denied-hint provider)))
                                   (concat " " hint)
                                 ""))))
              (lispm-oauth--set-auth-error provider-id 'tier-denied msg)
              (signal 'lispm-oauth-tier-denied (list msg))))
           ((memq status '(400 401))
            (let ((msg (format "%s OAuth session expired (HTTP %d); run M-x lispm-oauth-login"
                               name status)))
              (lispm-oauth--set-auth-error provider-id 'relogin-required msg)
              (signal 'lispm-oauth-relogin-required (list msg))))
           ((not (eql status 200))
            (signal 'lispm-oauth-error
                    (list (format "%s token refresh failed (HTTP %s): %s" name status body))))
           (t
            (let* ((json (condition-case err
                             (lispm-json-decode body)
                           (error (signal 'lispm-oauth-error
                                          (list (format "%s refresh invalid JSON: %s"
                                                        name (error-message-string err)))))))
                   (updated (lispm-oauth-tokens-from-response provider json endpoint refresh)))
              (lispm-oauth-save-tokens provider-id updated)))))))))

(defun lispm-oauth-refresh-async (provider-id &optional tokens)
  "Proactively refresh OAuth tokens for PROVIDER-ID in the background.
Coalesces concurrent refreshes for the same PROVIDER-ID."
  (when-let* ((provider (lispm-oauth-get-provider provider-id))
              ((not (gethash provider-id lispm-oauth--refreshing)))
              ((not (lispm-oauth-provider-refresh-fn provider)))
              (current (or tokens (lispm-oauth-load-tokens provider-id t)))
              (refresh (lispm-oauth-nonempty (lispm-oauth-tokens-refresh-token current))))
    (puthash provider-id t lispm-oauth--refreshing)
    (let* ((name (lispm-oauth-provider-short-name provider))
           (do-post
            (lambda (endpoint)
              (let ((encoded (lispm-oauth-encode-token-payload
                              provider
                              `(("grant_type" . "refresh_token")
                                ("client_id" . ,(lispm-oauth-client-id provider))
                                ,@(when-let* ((sec (lispm-oauth-client-secret provider)))
                                    `(("client_secret" . ,sec)))
                                ("refresh_token" . ,refresh)))))
                (funcall lispm-oauth-http-async-function
                         "POST" endpoint (car encoded) (cdr encoded) lispm-oauth-timeout
                         (lambda (status body)
                           (remhash provider-id lispm-oauth--refreshing)
                           (cond
                            ((eql status 403)
                             (lispm-oauth--set-auth-error
                              provider-id 'tier-denied
                              (concat (format "%s token refresh failed with HTTP 403." name)
                                      (if-let* ((hint (lispm-oauth-provider-tier-denied-hint provider)))
                                          (concat " " hint)
                                        ""))))
                            ((memq status '(400 401))
                             (lispm-oauth--set-auth-error
                              provider-id 'relogin-required
                              (format "%s OAuth session expired (HTTP %d); run M-x lispm-oauth-login"
                                      name status)))
                            ((eql status 200)
                             (condition-case nil
                                 (let* ((json (lispm-json-decode body))
                                        (updated (lispm-oauth-tokens-from-response
                                                  provider json endpoint refresh)))
                                   (lispm-oauth-save-tokens provider-id updated))
                               (error nil))))))))))
      (lispm-oauth-resolve-token-endpoint-async
       provider
       (lambda (endpoint err)
         (if (or err (not endpoint))
             (remhash provider-id lispm-oauth--refreshing)
           (condition-case nil
               (funcall do-post endpoint)
             (error (remhash provider-id lispm-oauth--refreshing)))))))))

(defun lispm-oauth-token (provider-id &optional backend)
  "Return a valid OAuth access token for PROVIDER-ID, refreshing if needed.
When BACKEND is non-nil, verifies its `:url' is on an allowed HTTPS origin
for PROVIDER-ID before returning the Bearer token.  Tokens within the
proactive refresh skew but not yet expired are returned immediately while
an asynchronous background refresh runs."
  (let ((provider (or (lispm-oauth-get-provider provider-id)
                      (user-error "Unknown OAuth provider %s" provider-id))))
    (when-let* ((url (and backend (plist-get backend :url))))
      (unless (lispm-oauth-valid-origin-p url provider t)
        (signal 'lispm-oauth-error
                (list (format "Refusing to send %s OAuth token to disallowed URL (%s)"
                              (lispm-oauth-provider-short-name provider)
                              (lispm-oauth-url-problem url provider t))))))
    (let ((tokens (lispm-oauth-load-tokens provider-id)))
      (unless tokens
        (user-error "%s" (lispm-tr "Not signed in to %s; run M-x lispm-oauth-login"
                                   (lispm-oauth-provider-short-name provider))))
      (cond
       ((or (not (lispm-oauth-nonempty (lispm-oauth-tokens-access-token tokens)))
            (lispm-oauth-expiring-p tokens nil 0))
        (setq tokens (lispm-oauth-refresh provider-id tokens)))
       ((lispm-oauth-expiring-p tokens nil (lispm-oauth-provider-refresh-skew provider))
        (if (lispm-oauth-provider-refresh-fn provider)
            (setq tokens (lispm-oauth-refresh provider-id tokens))
          (lispm-oauth-refresh-async provider-id tokens))))
      (lispm-oauth-tokens-access-token tokens))))

;;;; Backend Registration & Settings Integration

(defun lispm-oauth-backend-spec (provider-id &optional model models)
  "Return the default `lispm-backends' plist for registered PROVIDER-ID.
Optional MODEL and MODELS override the provider's static defaults."
  (let* ((p (or (lispm-oauth-get-provider provider-id)
                (error "Unknown OAuth provider %s" provider-id)))
         (primary (or model (lispm-oauth-provider-model p)))
         (extra (or models (copy-sequence (lispm-oauth-provider-models p)))))
    (append (list :api (or (lispm-oauth-provider-api p) 'openai)
                  :url (lispm-oauth-provider-base-url p)
                  :key (lispm-oauth-provider-key-fn p)
                  :oauth-provider provider-id
                  :max-tokens nil
                  :features (copy-sequence (or (lispm-oauth-provider-features p)
                                               '(streaming stream-usage))))
            (when (and (stringp primary) (not (string-empty-p primary)))
              (list :model primary))
            (when extra
              (list :models extra))
            (when-let* ((mp (lispm-oauth-provider-models-path p)))
              (list :models-path mp))
            (when-let* ((hdrs (lispm-oauth-provider-headers-fn p)))
              (list :headers hdrs)))))

(defun lispm-oauth-ensure-backend (provider-id &optional activate save model models)
  "Ensure PROVIDER-ID exists in `lispm-backends' and uses OAuth auth.
When ACTIVATE is non-nil, select it as the active model backend.
When SAVE is non-nil, persist settings.  Optional MODEL and MODELS seed
a newly registered backend when the provider discovers models live."
  (let ((existing (lispm-backend-get provider-id)))
    (cond
     ((null existing)
      (lispm-backend-add provider-id
                         (lispm-oauth-backend-spec provider-id model models)
                         save))
     ((not (lispm-oauth-backend-p provider-id existing))
      (let* ((p (or (lispm-oauth-get-provider provider-id)
                    (error "Unknown OAuth provider %s" provider-id)))
             (updated (copy-tree existing)))
        (cl-remf updated :key-env)
        (setq updated (plist-put updated :key (lispm-oauth-provider-key-fn p)))
        (when-let* ((mp (lispm-oauth-provider-models-path p)))
          (setq updated (plist-put updated :models-path mp)))
        (when-let* ((hdrs (lispm-oauth-provider-headers-fn p)))
          (setq updated (plist-put updated :headers hdrs)))
        (lispm-backend-change provider-id updated save)))))
  (when activate
    (lispm-set-model provider-id nil save)))


(defun lispm-oauth-preset-entries ()
  "Return `lispm-backend-presets' alist entries for all OAuth providers."
  (mapcar (lambda (p)
            (cons (lispm-oauth-provider-id p)
                  (append (list :label (lispm-oauth-provider-label p)
                                :api (or (lispm-oauth-provider-api p) 'openai)
                                :url (lispm-oauth-provider-base-url p)
                                :model (lispm-oauth-provider-model p)
                                :models (copy-sequence (lispm-oauth-provider-models p))
                                :features (copy-sequence (lispm-oauth-provider-features p))
                                :max-tokens nil
                                :key (lispm-oauth-provider-key-fn p)
                                :oauth-provider (lispm-oauth-provider-id p)
                                :key-source 'oauth)
                          (when-let* ((mp (lispm-oauth-provider-models-path p)))
                            (list :models-path mp))
                          (when-let* ((hdrs (lispm-oauth-provider-headers-fn p)))
                            (list :headers hdrs)))))
          (lispm-oauth-list-providers)))

(defun lispm-oauth-ready-p (provider-id)
  "Return non-nil when PROVIDER-ID is registered, signed in, and has no error."
  (and (lispm-oauth-get-provider provider-id)
       (lispm-oauth-authenticated-p provider-id)
       (not (lispm-oauth-auth-error provider-id))))

(provide 'lispm-oauth)
;;; lispm-oauth.el ends here
