;;; lispm-oauth-flows.el --- Non-blocking OAuth 2.0 login flows  -*- lexical-binding: t; -*-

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

;; Interactive, generation-guarded non-blocking OAuth 2.0 login flows
;; built on `lispm-oauth':
;;   - `device-code'     : RFC 8628 device authorization (+ optional S256 PKCE)
;;   - `pkce-loopback'   : Authorization Code + PKCE via 127.0.0.1 listener
;;   - `pkce-code-paste' : Authorization Code + PKCE via pasted code
;; Also registers generic backend status and Sign In / Sign Out actions
;; with `lispm-settings'.

;;; Code:

(require 'browse-url)
(require 'cl-lib)
(require 'subr-x)
(require 'url-util)
(require 'lispm-i18n)
(require 'lispm-core)
(require 'lispm-settings)
(require 'lispm-oauth)

;;;; Settings Integration

(defun lispm-oauth-flows--backend-status (name backend)
  "Report status for OAuth subscription backend NAME / BACKEND."
  (when-let* ((provider (lispm-oauth-provider-for-backend name backend)))
    (let* ((id (lispm-oauth-provider-id provider))
           (short (lispm-oauth-provider-short-name provider))
           (auth-err (lispm-oauth-auth-error id)))
      (cond
       (auth-err
        (list :state 'no-key :message (cdr auth-err)))
       ((lispm-oauth-authenticated-p id)
        (list :state 'ready
              :message (lispm-tr "Ready; signed in to %s subscription." short)))
       (t
        (list :state 'no-key
              :message (lispm-tr "Not signed in to %s subscription." short)))))))

(defun lispm-oauth-flows--builtin-browser-fn-p (fn)
  "Return non-nil when FN is an Emacs built-in browser handler."
  (and (symbolp fn)
       (or (eq (get fn 'browse-url-browser-kind) 'internal)
           (memq fn '(lispm-browser-browse-url
                      xwidget-webkit-browse-url
                      eww-browse-url)))))

(defun lispm-oauth-builtin-browser-p ()
  "Return non-nil when `browse-url-browser-function' uses a built-in browser."
  (let ((handler (bound-and-true-p browse-url-browser-function)))
    (cond
     ((symbolp handler)
      (lispm-oauth-flows--builtin-browser-fn-p handler))
     ((consp handler)
      (let ((fallback (or (cdr (assoc "." handler))
                          (cdr (assq t handler)))))
        (if fallback
            (lispm-oauth-flows--builtin-browser-fn-p fallback)
          (cl-some (lambda (entry)
                     (and (consp entry)
                          (lispm-oauth-flows--builtin-browser-fn-p (cdr entry))))
                   handler))))
     (t nil))))

(defun lispm-oauth-flows--browse-url (url external-browser)
  "Open URL in the configured browser, or external browser when EXTERNAL-BROWSER."
  (if external-browser
      (let ((secondary (bound-and-true-p browse-url-secondary-browser-function)))
        (if (and (functionp secondary)
                 (not (lispm-oauth-flows--builtin-browser-fn-p secondary)))
            (funcall secondary url)
          (browse-url-default-browser url)))
    (browse-url url)))

(defun lispm-oauth-flows--backend-actions (name)
  "Offer Sign In / Sign Out actions for OAuth subscription backend NAME."
  (let ((backend (and name (alist-get name lispm-backends))))
    (when-let* ((provider (lispm-oauth-provider-for-backend name backend)))
      (let ((id (lispm-oauth-provider-id provider))
            (short (lispm-oauth-provider-short-name provider))
            (builtin-p (lispm-oauth-builtin-browser-p)))
        (if (and (lispm-oauth-authenticated-p id)
                 (not (lispm-oauth-auth-error id)))
            (append
             (list (list (lispm-tr "Re-authenticate %s…" short)
                         (lambda () (lispm-oauth-login id :register nil))
                         (lispm-tr "Start a new %s subscription OAuth login." short)))
             (when builtin-p
               (list (list (lispm-tr "Re-authenticate %s in External Browser…" short)
                           (lambda () (lispm-oauth-login id :register nil :external-browser t))
                           (lispm-tr "Start a new %s subscription OAuth login in the system browser." short))))
             (list (list (lispm-tr "Sign Out of %s" short)
                         (lambda () (lispm-oauth-logout id))
                         (lispm-tr "Remove stored %s subscription OAuth tokens." short))))
          (append
           (list (list (lispm-tr "Sign In with %s…" short)
                       (lambda () (lispm-oauth-login id :register nil))
                       (lispm-tr "Sign in with your %s subscription." short)))
           (when builtin-p
             (list (list (lispm-tr "Sign In with External Browser…")
                         (lambda () (lispm-oauth-login id :register nil :external-browser t))
                         (lispm-tr "Sign in with your %s subscription in the system browser." short))))))))))

(add-hook 'lispm-backend-status-functions #'lispm-oauth-flows--backend-status)
(add-hook 'lispm-backend-action-functions #'lispm-oauth-flows--backend-actions)

;;;; Non-Blocking Login State Machine (Generation-Guarded)

(defvar lispm-oauth-flows--generation 0
  "Monotonic counter invalidating stale in-flight OAuth login callbacks.")

(defvar lispm-oauth-flows--poll-timer nil
  "Active timer for device-code polling or loopback login timeout.")

(defvar lispm-oauth-flows--loopback-server nil
  "Active local HTTP listener process for `pkce-loopback' OAuth flows.")

(defun lispm-oauth-cancel-login ()
  "Cancel any in-progress OAuth login, timer, and loopback listener."
  (interactive)
  (cl-incf lispm-oauth-flows--generation)
  (when (timerp lispm-oauth-flows--poll-timer)
    (cancel-timer lispm-oauth-flows--poll-timer)
    (setq lispm-oauth-flows--poll-timer nil))
  (when (and (processp lispm-oauth-flows--loopback-server)
             (process-live-p lispm-oauth-flows--loopback-server))
    (delete-process lispm-oauth-flows--loopback-server))
  (setq lispm-oauth-flows--loopback-server nil))

(defun lispm-oauth-flows--stale-p (generation)
  "Return non-nil when GENERATION no longer matches the active login."
  (not (eql generation lispm-oauth-flows--generation)))

(defun lispm-oauth-flows--notify (on-status text)
  "Report status TEXT via ON-STATUS callback or `message'."
  (if (functionp on-status)
      (funcall on-status text)
    (message "%s" text)))

(defun lispm-oauth-flows--open-browser-p (no-browser)
  "Return non-nil when login should open a browser unless NO-BROWSER is set."
  (and (not no-browser)
       (not noninteractive)
       (display-graphic-p)
       (not (getenv "SSH_CONNECTION"))
       (not (getenv "SSH_TTY"))))

(defun lispm-oauth-flows--complete (state final)
  "Persist FINAL tokens for login STATE and notify callbacks."
  (let* ((provider (plist-get state :provider))
         (id (lispm-oauth-provider-id provider))
         (short (lispm-oauth-provider-short-name provider))
         (on-status (plist-get state :on-status))
         (on-complete (plist-get state :on-complete)))
    (condition-case err
        (progn
          (lispm-oauth-save-tokens id final)
          (when (plist-get state :register)
            (lispm-oauth-ensure-backend id (plist-get state :activate) t))
          (run-hooks 'lispm-settings-change-hook)
          (let ((msg (lispm-tr "Signed in to %s subscription." short)))
            (lispm-oauth-flows--notify on-status msg)
            (when (functionp on-complete) (funcall on-complete final nil))))
      (error
       (let ((msg (error-message-string err)))
         (lispm-oauth-flows--notify on-status msg)
         (when (functionp on-complete) (funcall on-complete nil msg)))))))

(defun lispm-oauth-flows--finish (state tokens)
  "Run optional async exchange for TOKENS in login STATE, then persist."
  (let* ((gen (plist-get state :generation))
         (provider (plist-get state :provider))
         (on-status (plist-get state :on-status))
         (on-complete (plist-get state :on-complete))
         (exchange-fn (lispm-oauth-provider-exchange-fn provider)))
    (if (not exchange-fn)
        (lispm-oauth-flows--complete state tokens)
      (funcall exchange-fn provider tokens
               (lambda (final err)
                 (unless (lispm-oauth-flows--stale-p gen)
                   (if err
                       (progn
                         (lispm-oauth-flows--notify on-status err)
                         (when (functionp on-complete) (funcall on-complete nil err)))
                     (lispm-oauth-flows--complete state final))))))))

;;;; Flow 1: RFC 8628 Device Code (+ Optional PKCE)

(defun lispm-oauth-flows--schedule-poll (state)
  "Schedule the next device-code poll for login STATE."
  (when (timerp lispm-oauth-flows--poll-timer)
    (cancel-timer lispm-oauth-flows--poll-timer)
    (setq lispm-oauth-flows--poll-timer nil))
  (let ((interval (max 1 (or (plist-get state :interval) 5))))
    (setq lispm-oauth-flows--poll-timer
          (run-at-time interval nil #'lispm-oauth-flows--poll-step state))))

(defun lispm-oauth-flows--poll-step (state)
  "Perform one async device-code token poll for login STATE."
  (setq lispm-oauth-flows--poll-timer nil)
  (let ((gen (plist-get state :generation))
        (provider (plist-get state :provider))
        (on-status (plist-get state :on-status))
        (on-complete (plist-get state :on-complete)))
    (unless (lispm-oauth-flows--stale-p gen)
      (if (> (float-time) (plist-get state :deadline))
          (let ((msg (lispm-tr "%s login timed out. Start again to get a new code."
                               (lispm-oauth-provider-short-name provider))))
            (lispm-oauth-flows--notify on-status msg)
            (when (functionp on-complete) (funcall on-complete nil msg)))
        (let* ((params `(("grant_type" . ,lispm-oauth-device-grant-type)
                         ("client_id" . ,(lispm-oauth-client-id provider))
                         ("device_code" . ,(plist-get state :device-code))
                         ,@(when-let* ((v (plist-get state :code-verifier)))
                             `(("code_verifier" . ,v)))))
               (encoded (lispm-oauth-encode-token-payload provider params)))
          (funcall lispm-oauth-http-async-function
                   "POST" (plist-get state :token-endpoint)
                   (car encoded) (cdr encoded) lispm-oauth-timeout
                   (lambda (status body)
                     (unless (lispm-oauth-flows--stale-p gen)
                       (lispm-oauth-flows--handle-poll state status body)))))))))

(defun lispm-oauth-flows--handle-poll (state status body)
  "Handle device-code poll HTTP STATUS and BODY for login STATE."
  (let* ((provider (plist-get state :provider))
         (short (lispm-oauth-provider-short-name provider))
         (json (condition-case nil (lispm-json-decode body) (error nil)))
         (err-code (and (consp json) (alist-get 'error json)))
         (on-status (plist-get state :on-status))
         (on-complete (plist-get state :on-complete)))
    (cond
     ((and (eql status 200) (not err-code))
      (condition-case err
          (lispm-oauth-flows--finish
           state
           (lispm-oauth-tokens-from-response
            provider json (plist-get state :token-endpoint)))
        (error
         (let ((msg (error-message-string err)))
           (lispm-oauth-flows--notify on-status msg)
           (when (functionp on-complete) (funcall on-complete nil msg))))))
     ((equal err-code "authorization_pending")
      (lispm-oauth-flows--schedule-poll state))
     ((equal err-code "slow_down")
      (plist-put state :interval (+ (or (plist-get state :interval) 5) 5))
      (lispm-oauth-flows--schedule-poll state))
     ((member err-code '("expired_token" "access_denied"))
      (let ((msg (if (equal err-code "access_denied")
                     (lispm-tr "%s login was denied." short)
                   (lispm-tr "%s login code expired. Start again." short))))
        (lispm-oauth-flows--notify on-status msg)
        (when (functionp on-complete) (funcall on-complete nil msg))))
     (t
      (let ((msg (format "%s login failed (HTTP %s): %s"
                         short status
                         (or (and (consp json) (alist-get 'error_description json))
                             err-code body))))
        (lispm-oauth-flows--notify on-status msg)
        (when (functionp on-complete) (funcall on-complete nil msg)))))))

(defun lispm-oauth-flows--start-device-code (state)
  "Initiate async OIDC discovery and RFC 8628 device-code flow for STATE."
  (let ((gen (plist-get state :generation))
        (provider (plist-get state :provider))
        (on-status (plist-get state :on-status))
        (on-complete (plist-get state :on-complete)))
    (lispm-oauth-resolve-token-endpoint-async
     provider
     (lambda (token-endpoint err)
       (unless (lispm-oauth-flows--stale-p gen)
         (if err
             (progn
               (lispm-oauth-flows--notify on-status err)
               (when (functionp on-complete) (funcall on-complete nil err)))
           (let* ((pkce (when (lispm-oauth-provider-pkce provider)
                          (lispm-oauth-pkce-generate)))
                  (params `(("client_id" . ,(lispm-oauth-client-id provider))
                            ,@(when-let* ((sc (lispm-oauth-provider-scope provider)))
                                `(("scope" . ,sc)))
                            ,@(when pkce
                                `(("code_challenge" . ,(cdr pkce))
                                  ("code_challenge_method" . "S256")))))
                  (form (lispm-oauth-form-encode params)))
             (plist-put state :token-endpoint token-endpoint)
             (when pkce (plist-put state :code-verifier (car pkce)))
             (funcall lispm-oauth-http-async-function
                      "POST" (lispm-oauth-provider-device-code-url provider)
                      '("Content-Type: application/x-www-form-urlencoded"
                        "Accept: application/json")
                      form lispm-oauth-timeout
                      (lambda (status body)
                        (unless (lispm-oauth-flows--stale-p gen)
                          (lispm-oauth-flows--handle-device-code state status body)))))))))))

(defun lispm-oauth-flows--handle-device-code (state status body)
  "Handle device-code HTTP STATUS and BODY for STATE, then begin polling."
  (let ((provider (plist-get state :provider))
        (on-status (plist-get state :on-status))
        (on-complete (plist-get state :on-complete)))
    (if (not (eql status 200))
        (let ((msg (format "%s device-code request failed (HTTP %s): %s"
                           (lispm-oauth-provider-short-name provider) status body)))
          (lispm-oauth-flows--notify on-status msg)
          (when (functionp on-complete) (funcall on-complete nil msg)))
      (let* ((json (condition-case nil (lispm-json-decode body) (error nil)))
             (device-code (and (consp json) (lispm-oauth-nonempty (alist-get 'device_code json))))
             (user-code (and (consp json) (lispm-oauth-nonempty (alist-get 'user_code json))))
             (verify-url (and (consp json)
                              (or (lispm-oauth-nonempty (alist-get 'verification_uri_complete json))
                                  (lispm-oauth-nonempty (alist-get 'verification_uri json)))))
             (expires-in (or (and (consp json) (numberp (alist-get 'expires_in json))
                                  (alist-get 'expires_in json))
                             600))
             (interval (or (and (consp json) (numberp (alist-get 'interval json))
                                (alist-get 'interval json))
                           5)))
        (if (not (and device-code user-code verify-url))
            (let ((msg (lispm-tr "%s device-code response was incomplete."
                                 (lispm-oauth-provider-short-name provider))))
              (lispm-oauth-flows--notify on-status msg)
              (when (functionp on-complete) (funcall on-complete nil msg)))
          (when (and (not noninteractive) (fboundp 'kill-new))
            (kill-new user-code))
          (when (lispm-oauth-flows--open-browser-p (plist-get state :no-browser))
            (lispm-oauth-flows--browse-url verify-url (plist-get state :external-browser)))
          (lispm-oauth-flows--notify
           on-status
           (lispm-tr "Open %s and confirm code %s (waiting for authorization…)"
                     verify-url user-code))
          (plist-put state :device-code device-code)
          (plist-put state :interval interval)
          (plist-put state :deadline (+ (float-time) expires-in))
          (lispm-oauth-flows--schedule-poll state))))))

;;;; Flow 2 & 3: Authorization Code + PKCE (Loopback & Code-Paste)

(defun lispm-oauth-flows--authorize-url (provider redirect-uri pkce-challenge oauth-state)
  "Build authorize URL for PROVIDER with REDIRECT-URI, PKCE-CHALLENGE, OAUTH-STATE."
  (concat (lispm-oauth-provider-authorize-url provider)
          "?"
          (lispm-oauth-form-encode
           `(("response_type" . "code")
             ("client_id" . ,(lispm-oauth-client-id provider))
             ("redirect_uri" . ,redirect-uri)
             ("scope" . ,(lispm-oauth-provider-scope provider))
             ("code_challenge" . ,pkce-challenge)
             ("code_challenge_method" . "S256")
             ("state" . ,oauth-state)
             ,@(lispm-oauth-provider-extra-auth-params provider)))))

(defun lispm-oauth-flows--exchange-code (state code redirect-uri)
  "Exchange authorization CODE for login STATE using REDIRECT-URI and PKCE."
  (let* ((gen (plist-get state :generation))
         (provider (plist-get state :provider))
         (short (lispm-oauth-provider-short-name provider))
         (on-status (plist-get state :on-status))
         (on-complete (plist-get state :on-complete))
         (token-url (lispm-oauth-validate-endpoint
                     (lispm-oauth-provider-token-url provider) provider "token_url"))
         (params `(("grant_type" . "authorization_code")
                   ("client_id" . ,(lispm-oauth-client-id provider))
                   ,@(when-let* ((sec (lispm-oauth-client-secret provider)))
                       `(("client_secret" . ,sec)))
                   ("code" . ,code)
                   ("redirect_uri" . ,redirect-uri)
                   ("code_verifier" . ,(plist-get state :code-verifier))
                   ,@(when (eq (lispm-oauth-provider-token-content-type provider) 'json)
                       `(("state" . ,(plist-get state :oauth-state))))))
         (encoded (lispm-oauth-encode-token-payload provider params)))
    (funcall lispm-oauth-http-async-function
             "POST" token-url (car encoded) (cdr encoded) lispm-oauth-timeout
             (lambda (status body)
               (unless (lispm-oauth-flows--stale-p gen)
                 (if (not (eql status 200))
                     (let ((msg (format "%s token exchange failed (HTTP %s): %s"
                                        short status body)))
                       (lispm-oauth-flows--notify on-status msg)
                       (when (functionp on-complete) (funcall on-complete nil msg)))
                   (condition-case err
                       (let ((json (lispm-json-decode body)))
                         (lispm-oauth-flows--finish
                          state
                          (lispm-oauth-tokens-from-response provider json token-url)))
                     (error
                      (let ((msg (error-message-string err)))
                        (lispm-oauth-flows--notify on-status msg)
                        (when (functionp on-complete) (funcall on-complete nil msg)))))))))))

(defun lispm-oauth-flows--parse-query (query)
  "Parse URL QUERY string into an alist of `(KEY . VALUE)' decoded strings."
  (mapcar (lambda (pair)
            (let ((eq-pos (string-search "=" pair)))
              (if eq-pos
                  (cons (url-unhex-string (substring pair 0 eq-pos))
                        (url-unhex-string (substring pair (1+ eq-pos))))
                (cons (url-unhex-string pair) ""))))
          (split-string (or query "") "&" t)))

(defun lispm-oauth-flows--stop-loopback ()
  "Close the active loopback server and cancel its timeout timer."
  (when (timerp lispm-oauth-flows--poll-timer)
    (cancel-timer lispm-oauth-flows--poll-timer)
    (setq lispm-oauth-flows--poll-timer nil))
  (when (and (processp lispm-oauth-flows--loopback-server)
             (process-live-p lispm-oauth-flows--loopback-server))
    (delete-process lispm-oauth-flows--loopback-server))
  (setq lispm-oauth-flows--loopback-server nil))

(defun lispm-oauth-flows--handle-loopback-chunk (client chunk state path oauth-state redirect-uri)
  "Accumulate CHUNK from loopback CLIENT until a full HTTP request line arrives.
Validates PATH and OAUTH-STATE, stops the listener and timeout, and exchanges
the authorization code with REDIRECT-URI for login STATE."
  (let ((gen (plist-get state :generation)))
    (unless (lispm-oauth-flows--stale-p gen)
      (let* ((buf (concat (or (process-get client 'lispm-oauth-buf) "") chunk))
             (nl (string-search "\n" buf)))
        (process-put client 'lispm-oauth-buf buf)
        (when nl
          (let ((line (string-trim-right (substring buf 0 nl) "\r")))
            (when (string-match "\\`GET \\([^ \r\n]+\\) HTTP/" line)
              (let* ((req-url (match-string 1 line))
                     (qpos (string-search "?" req-url))
                     (req-path (if qpos (substring req-url 0 qpos) req-url))
                     (params (and qpos (lispm-oauth-flows--parse-query
                                        (substring req-url (1+ qpos)))))
                     (code (cdr (assoc "code" params)))
                     (err-code (cdr (assoc "error" params)))
                     (err-desc (cdr (assoc "error_description" params)))
                     (got-state (cdr (assoc "state" params)))
                     (provider (plist-get state :provider))
                     (short (lispm-oauth-provider-short-name provider))
                     (on-status (plist-get state :on-status))
                     (on-complete (plist-get state :on-complete)))
                (when (equal req-path path)
                  (let* ((state-ok (equal got-state oauth-state))
                         (denied (and state-ok (lispm-oauth-nonempty err-code)))
                         (ok (and state-ok (not denied) (lispm-oauth-nonempty code))))
                    (process-send-string
                     client
                     (concat "HTTP/1.1 200 OK\r\nContent-Type: text/html; charset=utf-8\r\nConnection: close\r\n\r\n"
                             (cond
                              (ok "<html><body><h3>Authorization received. Completing sign-in in LispM; you may close this tab.</h3></body></html>")
                              (denied "<html><body><h3>Authorization was denied. You may close this tab.</h3></body></html>")
                              (t "<html><body><h3>Authorization failed.</h3></body></html>"))))
                    (delete-process client)
                    (lispm-oauth-flows--stop-loopback)
                    (cond
                     (ok
                      (lispm-oauth-flows--exchange-code state code redirect-uri))
                     (denied
                      (let ((msg (format "%s login denied: %s"
                                         short (or (lispm-oauth-nonempty err-desc) err-code))))
                        (lispm-oauth-flows--notify on-status msg)
                        (when (functionp on-complete) (funcall on-complete nil msg))))
                     (t
                      (let ((msg (lispm-tr "%s login failed: invalid callback state." short)))
                        (lispm-oauth-flows--notify on-status msg)
                        (when (functionp on-complete) (funcall on-complete nil msg)))))))))))))))

(defun lispm-oauth-flows--start-pkce-loopback (state)
  "Start a loopback HTTP listener on 127.0.0.1 and open browser for STATE."
  (let* ((gen (plist-get state :generation))
         (provider (plist-get state :provider))
         (port (lispm-oauth-provider-callback-port provider))
         (path (or (lispm-oauth-provider-callback-path provider) "/auth/callback"))
         (redirect-uri (or (lispm-oauth-provider-redirect-uri provider)
                           (format "http://localhost:%d%s" port path)))
         (on-status (plist-get state :on-status))
         (on-complete (plist-get state :on-complete)))
    (condition-case err
        (let* ((pkce (lispm-oauth-pkce-generate))
               (oauth-state (lispm-oauth-random-token 16))
               (auth-url (lispm-oauth-flows--authorize-url
                          provider redirect-uri (cdr pkce) oauth-state)))
          (plist-put state :code-verifier (car pkce))
          (plist-put state :oauth-state oauth-state)
          (let ((srv (make-network-process
                      :name "lispm-oauth-callback"
                      :server t
                      :host "127.0.0.1"
                      :service port
                      :noquery t
                      :coding 'utf-8-unix
                      :filter
                      (lambda (client chunk)
                        (lispm-oauth-flows--handle-loopback-chunk
                         client chunk state path oauth-state redirect-uri)))))
            (setq lispm-oauth-flows--loopback-server srv)
            (setq lispm-oauth-flows--poll-timer
                  (run-at-time 300 nil
                               (lambda ()
                                 (unless (lispm-oauth-flows--stale-p gen)
                                   (lispm-oauth-cancel-login)
                                   (let ((msg (lispm-tr "%s login timed out. Start again to get a new code."
                                                        (lispm-oauth-provider-short-name provider))))
                                     (lispm-oauth-flows--notify on-status msg)
                                     (when (functionp on-complete) (funcall on-complete nil msg)))))))
            (when (lispm-oauth-flows--open-browser-p (plist-get state :no-browser))
              (condition-case nil
                  (lispm-oauth-flows--browse-url auth-url (plist-get state :external-browser))
                (error nil)))
            (lispm-oauth-flows--notify
             on-status
             (lispm-tr "Open %s in your browser to sign in to %s (waiting on %s)…"
                       auth-url (lispm-oauth-provider-short-name provider) redirect-uri))))
      (error
       (lispm-oauth-flows--stop-loopback)
       (let ((msg (error-message-string err)))
         (lispm-oauth-flows--notify on-status msg)
         (when (functionp on-complete) (funcall on-complete nil msg)))))))

(defun lispm-oauth-flows--start-pkce-code-paste (state)
  "Open authorize URL for STATE and prompt for the pasted authorization code."
  (let* ((provider (plist-get state :provider))
         (redirect-uri (lispm-oauth-provider-redirect-uri provider))
         (pkce (lispm-oauth-pkce-generate))
         (oauth-state (lispm-oauth-random-token 16))
         (auth-url (lispm-oauth-flows--authorize-url provider redirect-uri (cdr pkce) oauth-state))
         (short (lispm-oauth-provider-short-name provider))
         (on-status (plist-get state :on-status))
         (on-complete (plist-get state :on-complete)))
    (plist-put state :code-verifier (car pkce))
    (plist-put state :oauth-state oauth-state)
    (when (lispm-oauth-flows--open-browser-p (plist-get state :no-browser))
      (lispm-oauth-flows--browse-url auth-url (plist-get state :external-browser)))
    (lispm-oauth-flows--notify
     on-status
     (lispm-tr "Open %s and paste the authorization code for %s." auth-url short))
    (let* ((raw (or (plist-get state :pasted-code)
                    (read-string (format "%s authorization code (code#state): " short))))
           (trimmed (string-trim (or raw "")))
           (hash-pos (string-search "#" trimmed))
           (code (lispm-oauth-nonempty (if hash-pos (substring trimmed 0 hash-pos) trimmed)))
           (got-state (and hash-pos (lispm-oauth-nonempty (substring trimmed (1+ hash-pos))))))
      (cond
       ((not code)
        (let ((msg (lispm-tr "%s login cancelled: no authorization code provided." short)))
          (lispm-oauth-flows--notify on-status msg)
          (when (functionp on-complete) (funcall on-complete nil msg))))
       ((not (equal got-state oauth-state))
        (let ((msg (lispm-tr "%s login failed: invalid callback state." short)))
          (lispm-oauth-flows--notify on-status msg)
          (when (functionp on-complete) (funcall on-complete nil msg))))
       (t
        (lispm-oauth-flows--exchange-code state code redirect-uri))))))

(defun lispm-oauth-flows--ensure-providers ()
  "Ensure built-in OAuth providers are registered before interactive prompts."
  (unless (lispm-oauth-list-providers)
    (load "lispm-oauth-providers" t t)))

;;;; Interactive Entry Points

;;;###autoload
(cl-defun lispm-oauth-login (provider-id &key on-status on-complete
                                         (register t) activate no-browser
                                         external-browser pasted-code)
  "Sign in to registered OAuth subscription PROVIDER-ID.
ON-STATUS receives progress strings; ON-COMPLETE receives `(TOKENS ERR)'.
When REGISTER is non-nil, ensures PROVIDER-ID is in `lispm-backends'.
When ACTIVATE is non-nil, selects PROVIDER-ID as the active backend.
NO-BROWSER suppresses opening a browser; EXTERNAL-BROWSER opens the
authorization URL in the system's external browser instead of Emacs's
built-in browser; PASTED-CODE supplies the code non-interactively for
`pkce-code-paste' flows."
  (interactive
   (progn
     (lispm-oauth-flows--ensure-providers)
     (list (intern (completing-read
                    "OAuth provider: "
                    (mapcar (lambda (p) (symbol-name (lispm-oauth-provider-id p)))
                            (lispm-oauth-list-providers))
                    nil t)))))
  (lispm-oauth-flows--ensure-providers)
  (let ((provider (or (lispm-oauth-get-provider provider-id)
                      (user-error "Unknown OAuth provider %s" provider-id))))
    (lispm-oauth-cancel-login)
    (let* ((gen lispm-oauth-flows--generation)
           (state (list :provider provider
                        :generation gen
                        :on-status on-status
                        :on-complete on-complete
                        :register register
                        :activate activate
                        :no-browser no-browser
                        :external-browser external-browser
                        :pasted-code pasted-code)))
      (lispm-oauth-flows--notify
       on-status
       (lispm-tr "Starting %s subscription sign-in…"
                 (lispm-oauth-provider-short-name provider)))
      (pcase (lispm-oauth-provider-flow provider)
        ('device-code (lispm-oauth-flows--start-device-code state))
        ('pkce-loopback (lispm-oauth-flows--start-pkce-loopback state))
        ('pkce-code-paste (lispm-oauth-flows--start-pkce-code-paste state))
        (other (user-error "Unsupported OAuth flow %S" other))))))

;;;###autoload
(defun lispm-oauth-logout (provider-id)
  "Sign out of OAuth subscription PROVIDER-ID and remove stored tokens."
  (interactive
   (progn
     (lispm-oauth-flows--ensure-providers)
     (list (intern (completing-read
                    "Sign out of OAuth provider: "
                    (mapcar (lambda (p) (symbol-name (lispm-oauth-provider-id p)))
                            (lispm-oauth-list-providers))
                    nil t)))))
  (lispm-oauth-flows--ensure-providers)
  (let ((provider (or (lispm-oauth-get-provider provider-id)
                      (user-error "Unknown OAuth provider %s" provider-id))))
    (lispm-oauth-cancel-login)
    (lispm-oauth-clear-tokens provider-id)
    (run-hooks 'lispm-settings-change-hook)
    (message "%s" (lispm-tr "Signed out of %s subscription."
                            (lispm-oauth-provider-short-name provider)))))

(provide 'lispm-oauth-flows)
;;; lispm-oauth-flows.el ends here
