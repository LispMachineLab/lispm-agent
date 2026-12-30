;;; lispm-grok-oauth-test.el --- Tests for xAI Grok subscription OAuth  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-core)
(require 'lispm-api)
(require 'lispm-settings)
(require 'lispm-grok-oauth)
(require 'lispm-backend-form)

(defun lispm-grok-oauth-test--make-jwt (exp)
  "Construct an unsigned JWT-shaped token whose payload carries EXP."
  (let* ((hdr (replace-regexp-in-string
               "=+\\'" "" (base64url-encode-string "{\"alg\":\"none\"}")))
         (pay (replace-regexp-in-string
               "=+\\'" "" (base64url-encode-string (format "{\"exp\":%d}" exp)))))
    (concat hdr "." pay ".sig")))

(ert-deftest lispm-grok-oauth-origin-validation ()
  "Origin validator pins HTTPS x.ai and cli-chat-proxy.grok.com, rejecting leaks."
  (should (lispm-grok-oauth-valid-origin-p "https://auth.x.ai/oauth2/token"))
  (should (lispm-grok-oauth-valid-origin-p "https://api.x.ai/v1"))
  (should (lispm-grok-oauth-valid-origin-p "https://x.ai/oauth"))
  (should-not (lispm-grok-oauth-valid-origin-p "https://cli-chat-proxy.grok.com/v1"))
  (should (lispm-grok-oauth-valid-origin-p "https://cli-chat-proxy.grok.com/v1" t))
  (should (lispm-grok-oauth-proxy-url-p "https://cli-chat-proxy.grok.com/v1"))
  (should-not (lispm-grok-oauth-proxy-url-p "https://api.x.ai/v1"))
  ;; Security rejections
  (should (eq (lispm-grok-oauth-url-problem "http://auth.x.ai/oauth2/token") 'scheme))
  (should (eq (lispm-grok-oauth-url-problem "https://evil.example.com/token") 'origin))
  (should (eq (lispm-grok-oauth-url-problem "https://user:pass@auth.x.ai/token") 'authority))
  (should (eq (lispm-grok-oauth-url-problem "https://evil\\@auth.x.ai/token") 'authority))
  (should (eq (lispm-grok-oauth-url-problem "https://cli-chat-proxy.grok.com:8443/v1" t) 'port))
  ;; Retired token endpoint detection
  (should (lispm-grok-oauth-retired-token-endpoint-p "https://auth.x.ai/oauth/token"))
  (should (lispm-grok-oauth-retired-token-endpoint-p "https://auth.x.ai/oauth/token/"))
  (should-not (lispm-grok-oauth-retired-token-endpoint-p "https://auth.x.ai/oauth2/token")))

(ert-deftest lispm-grok-oauth-proxy-headers-and-api-merge ()
  "Grok proxy headers apply only to cli-chat-proxy.grok.com and let envelope headers win."
  (let* ((proxy-backend (list :api 'openai
                              :url "https://cli-chat-proxy.grok.com/v1"
                              :key "tok-123"
                              :headers #'lispm-grok-oauth-headers))
         (api-backend (list :api 'openai
                            :url "https://api.x.ai/v1"
                            :key "xai-key"
                            :headers #'lispm-grok-oauth-headers))
         (env (lispm-api-make-envelope '((model . "grok-4.6"))
                                       :headers '("x-grok-client-version: 9.9.9")))
         (prep-proxy (lispm-api-prepare-request proxy-backend env))
         (prep-api (lispm-api-prepare-request api-backend '((model . "grok-4.6")))))
    (should (member "X-XAI-Token-Auth: xai-grok-cli" (plist-get prep-proxy :headers)))
    (should (member "x-grok-client-identifier: grok-shell" (plist-get prep-proxy :headers)))
    (should (member "x-grok-client-version: 9.9.9" (plist-get prep-proxy :headers)))
    (should-not (member (concat "x-grok-client-version: " lispm-grok-client-version)
                        (plist-get prep-proxy :headers)))
    (should-not (member "X-XAI-Token-Auth: xai-grok-cli" (plist-get prep-api :headers)))))

(ert-deftest lispm-grok-oauth-jwt-exp-and-expiry-window ()
  "JWT exp decoding and proactive refresh skew window behave accurately."
  (let* ((now 1700000000.0)
         (soon-jwt (lispm-grok-oauth-test--make-jwt (+ (truncate now) 1800)))
         (far-jwt (lispm-grok-oauth-test--make-jwt (+ (truncate now) 10800)))
         (soon-tok (lispm-grok-oauth-tokens-create :access-token soon-jwt :refresh-token "r1"))
         (far-tok (lispm-grok-oauth-tokens-create :access-token far-jwt :refresh-token "r2")))
    (should (eql (lispm-grok-oauth-jwt-exp soon-jwt) (float (+ (truncate now) 1800))))
    (should-not (lispm-grok-oauth-jwt-exp "opaque-token"))
    (should (lispm-grok-oauth-expiring-p soon-tok now 3600))
    (should-not (lispm-grok-oauth-expiring-p far-tok now 3600))))

(ert-deftest lispm-grok-oauth-fallback-file-storage-and-refresh ()
  "Tokens persist to 0600 fallback file, proactively refresh, and surface 403/401 errors."
  (let* ((tmp (make-temp-file "lispm-grok-test-" t))
         (lispm-directory tmp)
         (lispm-secret-available-functions nil)
         (lispm-secret-get-functions nil)
         (lispm-secret-set-functions nil)
         (lispm-secret-delete-functions nil)
         (lispm-secret-exists-functions nil)
         (expired-jwt (lispm-grok-oauth-test--make-jwt 1000))
         (fresh-jwt (lispm-grok-oauth-test--make-jwt (+ (truncate (float-time)) 20000))))
    (unwind-protect
        (progn
          (should-not (lispm-grok-oauth-authenticated-p))
          (lispm-grok-oauth-save-tokens
           (lispm-grok-oauth-tokens-create
            :access-token expired-jwt
            :refresh-token "ref-old"
            :token-endpoint "https://auth.x.ai/oauth/token"))
          (should (lispm-grok-oauth-authenticated-p))
          (should (eql (logand (file-modes (lispm-grok-oauth-fallback-file)) #o777) #o600))
          ;; Proactive refresh re-discovers retired /oauth/token and rotates tokens
          (let* ((calls nil)
                 (lispm-grok-oauth-http-function
                  (lambda (method url _hdrs _body _timeout)
                    (push (cons method url) calls)
                    (cond
                     ((equal url lispm-grok-oauth-discovery-url)
                      (cons 200 "{\"token_endpoint\":\"https://auth.x.ai/oauth2/token\"}"))
                     ((equal url "https://auth.x.ai/oauth2/token")
                      (cons 200 (format "{\"access_token\":\"%s\",\"refresh_token\":\"ref-new\",\"expires_in\":21600}"
                                        fresh-jwt)))
                     (t (cons 404 ""))))))
            (should (equal (lispm-grok-oauth-token) fresh-jwt))
            (should (equal (lispm-grok-oauth-tokens-refresh-token
                            (lispm-grok-oauth-load-tokens))
                           "ref-new"))
            (should (assoc "GET" calls))
            (should (equal (cdr (assoc "POST" calls)) "https://auth.x.ai/oauth2/token")))
          ;; HTTP 403 signals structured tier-denied error
          (let ((lispm-grok-oauth-http-function (lambda (&rest _) (cons 403 "tier denied"))))
            (should-error (lispm-grok-oauth-refresh) :type 'lispm-grok-oauth-tier-denied))
          ;; HTTP 401 signals structured relogin-required error
          (let ((lispm-grok-oauth-http-function (lambda (&rest _) (cons 401 "invalid_grant"))))
            (should-error (lispm-grok-oauth-refresh) :type 'lispm-grok-oauth-relogin-required))
          ;; Logout clears tokens
          (lispm-grok-logout)
          (should-not (lispm-grok-oauth-authenticated-p)))
      (delete-directory tmp t))))

(ert-deftest lispm-grok-oauth-device-code-login-flow ()
  "Device-code login requests code, handles pending/slow_down, saves tokens, and registers backend."
  (let* ((tmp (make-temp-file "lispm-grok-login-" t))
         (lispm-directory tmp)
         (lispm-secret-available-functions nil)
         (lispm-secret-get-functions nil)
         (lispm-secret-set-functions nil)
         (lispm-secret-delete-functions nil)
         (lispm-secret-exists-functions nil)
         (lispm-backends (copy-tree lispm-backends))
         (lispm-backend nil)
         (lispm-model nil)
         (fresh-jwt (lispm-grok-oauth-test--make-jwt (+ (truncate (float-time)) 20000)))
         (statuses nil)
         (done-result nil)
         (poll-count 0)
         (scheduled-state nil))
    (unwind-protect
        (cl-letf (((symbol-function 'lispm-grok-oauth--schedule-poll)
                   (lambda (state) (setq scheduled-state state)))
                  ((symbol-function 'customize-save-variable)
                   (lambda (var val) (set var val))))
          (let ((lispm-grok-oauth-http-function
                 (lambda (_method url _hdrs _body _timeout)
                   (should (equal url lispm-grok-oauth-discovery-url))
                   (cons 200 "{\"token_endpoint\":\"https://auth.x.ai/oauth2/token\"}")))
                (lispm-grok-oauth-http-async-function
                 (lambda (_method url _hdrs _body _timeout cb)
                   (cond
                    ((equal url lispm-grok-oauth-device-code-url)
                     (funcall cb 200
                              (concat "{\"device_code\":\"dev-1\",\"user_code\":\"ABCD-1234\","
                                      "\"verification_uri\":\"https://auth.x.ai/device\","
                                      "\"verification_uri_complete\":\"https://auth.x.ai/device?code=ABCD-1234\","
                                      "\"expires_in\":600,\"interval\":1}")))
                    ((equal url "https://auth.x.ai/oauth2/token")
                     (cl-incf poll-count)
                     (pcase poll-count
                       (1 (funcall cb 400 "{\"error\":\"authorization_pending\"}"))
                       (2 (funcall cb 400 "{\"error\":\"slow_down\"}"))
                       (_ (funcall cb 200
                                   (format "{\"access_token\":\"%s\",\"refresh_token\":\"ref-1\",\"expires_in\":21600}"
                                           fresh-jwt)))))))))
            (lispm-grok-login
             :no-browser t
             :activate t
             :on-status (lambda (s) (push s statuses))
             :on-complete (lambda (tok err) (setq done-result (cons tok err))))
            (should scheduled-state)
            (should (cl-some (lambda (s) (string-search "ABCD-1234" s)) statuses))
            ;; Poll 1: authorization_pending
            (let ((st scheduled-state))
              (setq scheduled-state nil)
              (lispm-grok-oauth--poll-step st)
              (should scheduled-state)
              (should (eql (plist-get scheduled-state :interval) 1)))
            ;; Poll 2: slow_down increases interval by 5
            (let ((st scheduled-state))
              (setq scheduled-state nil)
              (lispm-grok-oauth--poll-step st)
              (should scheduled-state)
              (should (eql (plist-get scheduled-state :interval) 6)))
            ;; Poll 3: 200 OK completes login & registers backend
            (let ((st scheduled-state))
              (setq scheduled-state nil)
              (lispm-grok-oauth--poll-step st)
              (should-not scheduled-state)
              (should (lispm-grok-oauth-tokens-p (car done-result)))
              (should-not (cdr done-result))
              (should (assq 'grok-subscription lispm-backends))
              (should (eq lispm-backend 'grok-subscription))
              (should (eq (plist-get (lispm-model-status) :state) 'ready)))))
      (lispm-grok-cancel-login)
      (delete-directory tmp t))))

(ert-deftest lispm-grok-oauth-presets-and-settings-hooks ()
  "Both xAI API key and Grok subscription presets exist and report status/actions."
  (should (assq 'xai lispm-backend-presets))
  (should (assq 'grok-subscription lispm-backend-presets))
  (let* ((sub-preset (cdr (assq 'grok-subscription lispm-backend-presets)))
         (xai-preset (cdr (assq 'xai lispm-backend-presets))))
    (should (equal (plist-get xai-preset :url) "https://api.x.ai/v1"))
    (should (equal (plist-get sub-preset :url) lispm-grok-oauth-default-base-url))
    (should (eq (plist-get sub-preset :key) #'lispm-grok-oauth-token))
    (should (eq (plist-get sub-preset :headers) #'lispm-grok-oauth-headers))
    (should (eq (lispm-backend-form--key-source sub-preset) 'oauth))))

(provide 'lispm-grok-oauth-test)
;;; lispm-grok-oauth-test.el ends here
