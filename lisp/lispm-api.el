;;; lispm-api.el --- Model requests over curl, in either API shape  -*- lexical-binding: t; -*-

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

;; Model requests run as curl processes, so the Emacs event loop never
;; blocks.  `lispm-api-stream' starts one and reports back through
;; three callbacks: content as it arrives (for live display), the final
;; message, or an error.
;;
;; What differs between APIs lives in `lispm-api-shapes': how to build
;; a request, which path and headers to use, how to decode a response.
;; Two shapes are defined, OpenAI Chat Completions (lispm-openai.el)
;; and Anthropic Messages (lispm-anthropic.el).  Whatever the shape,
;; the runtime sees requests built from, and responses returned in, one
;; format: the Messages shape its transcripts parse into.

;;; Code:

(require 'auth-source)
(require 'url-parse)
(require 'lispm-core)
(require 'lispm-anthropic)
(require 'lispm-openai)
(require 'lispm-openai-responses)
(require 'lispm-control-protocol)

(defcustom lispm-api-kernel-sse-decode t
  "When non-nil, offload SSE decoding and delta coalescing to `lispm-kernel'."
  :type 'boolean
  :group 'lispm)

(defcustom lispm-curl-program "curl"
  "The curl executable."
  :type 'string
  :group 'lispm)

(defcustom lispm-api-max-retries 3
  "How often to retry a request that failed with a transient error."
  :type 'integer
  :group 'lispm)

(defvar lispm-api-function #'lispm-api-stream
  "Function performing a model request.
Called with BACKEND, REQUEST (a `lispm-api-envelope') and the keyword
callbacks :on-delta, :on-done and :on-error, as `lispm-api-stream'.
Tests replace it.")

(defconst lispm-api-shapes
  '((openai :path "/chat/completions"
            :request lispm-openai-request
            :headers lispm-openai-headers
            :stream lispm-openai-stream-create
            :feed lispm-openai-feed
            :started lispm-openai-stream-started
            :error lispm-openai-stream-error
            :complete lispm-openai-stream-complete-p
            :result lispm-openai-result
            :whole lispm-openai-whole)
    (openai-responses :path "/responses"
                      :request lispm-openai-responses-request
                      :headers lispm-openai-responses-headers
                      :stream lispm-openai-responses-stream-create
                      :feed lispm-openai-responses-feed
                      :started lispm-openai-responses-stream-started
                      :error lispm-openai-responses-stream-error
                      :complete lispm-openai-responses-complete-p
                      :result lispm-openai-responses-result
                      :whole lispm-openai-responses-whole)
    (anthropic :path "/v1/messages"
               :request lispm-anthropic-request
               :headers lispm-anthropic-headers
               :stream lispm-anthropic-stream-create
               :feed lispm-anthropic-feed
               :started lispm-anthropic-stream-message
               :error lispm-anthropic-stream-error
               :complete lispm-anthropic-stream-done
               :result lispm-anthropic-result
               :whole lispm-anthropic-whole))
  "API shapes, by name.  Each is a plist of:
  :path      appended to the backend's URL
  :request   (BACKEND MODEL EFFORT SYSTEM TOOLS MESSAGES) -> envelope
  :headers   (KEY EXTRA-HEADERS) -> list of \"Name: value\" strings
  :stream    () -> a fresh decoding state
  :feed      (STATE CHUNK ON-DELTA) decodes part of an event stream
  :started   (STATE) -> non-nil once events were decoded
  :error     (STATE) -> an error object received in the stream, or nil
  :complete  (STATE) -> non-nil once the whole response arrived
  :result    (STATE) -> the message, in Messages shape
  :whole     (JSON) -> the message of a response that was not streamed")

(defun lispm-backend-clean-endpoint-url (api url)
  "Strip trailing slashes and accidentally pasted endpoint paths from URL for API."
  (let ((clean (replace-regexp-in-string "/+\\'" "" (string-trim (or url "")))))
    (setq clean
          (cond
           ((string-suffix-p "/v1/chat/completions" clean)
            (concat (string-remove-suffix "/v1/chat/completions" clean)
                    (if (eq api 'openai) "/v1" "")))
           ((string-suffix-p "/chat/completions" clean)
            (string-remove-suffix "/chat/completions" clean))
           ((string-suffix-p "/responses" clean)
            (string-remove-suffix "/responses" clean))
           ((string-suffix-p "/v1/messages" clean)
            (concat (string-remove-suffix "/v1/messages" clean)
                    (if (eq api 'openai) "/v1" "")))
           ((string-suffix-p "/messages" clean)
            (string-remove-suffix "/messages" clean))
           (t clean)))
    (replace-regexp-in-string "/+\\'" "" clean)))

(defun lispm-backend-normalize-url (api url)
  "Normalize base URL for API (`openai' or `anthropic').
Strips trailing slashes, strips pasted `/chat/completions', `/v1/messages',
or `/messages' paths (preserving `/v1' for `openai'), and strips trailing
`/v1' for `anthropic' so appending `/v1/messages' never duplicates `/v1'."
  (let ((clean (lispm-backend-clean-endpoint-url api url)))
    (when (eq api 'anthropic)
      (setq clean (replace-regexp-in-string "/+\\'" "" (string-remove-suffix "/v1" clean))))
    clean))

(defun lispm-api--shape (backend)
  "The API shape BACKEND speaks."
  (let ((name (or (plist-get backend :api) 'anthropic)))
    (or (alist-get name lispm-api-shapes)
        (user-error "Unknown API shape %s (see `lispm-api-shapes')" name))))

(defun lispm-api--find-key (variable host)
  "An API key from the environment VARIABLE or auth-source entry for HOST."
  (or (and variable (getenv variable))
      (when-let* ((found (car (auth-source-search :host host :max 1))))
        (let ((secret (plist-get found :secret)))
          (if (functionp secret) (funcall secret) secret)))
      (user-error "No API key: set %s or add %s to auth-source"
                  (or variable "the key") host)))

(defun lispm-api-key (backend)
  "API key for BACKEND, or nil if it needs none."
  (let ((key (plist-get backend :key))
        (variable (plist-get backend :key-env)))
    (cond (variable (or (getenv variable) (user-error "No API key: set %s" variable)))
          ((null key) nil)
          ((stringp key) key)
          ((assq key lispm-key-sources)
           (apply #'lispm-api--find-key (cdr (assq key lispm-key-sources))))
          ((eq key 'auth-source)
           (lispm-api--find-key nil (url-host (url-generic-parse-url (plist-get backend :url)))))
          ((and (consp key) (eq (car key) 'secret))
           (or (lispm-secret-get (cdr key))
               (user-error "No API key: LispM's secret store has none for %s" (cdr key))))
          ((functionp key)
           (if (and (symbolp key) (get key 'lispm-api-key-accepts-backend))
               (funcall key backend)
             (funcall key)))
          (t (user-error "Bad :key in backend: %S" key)))))

(defconst lispm-api--openai-no-effort-regexp
  "\\`\\(?:chatgpt-4o\\|gpt-3\\.5\\|gpt-4\\(?:\\(?:o\\|\\.1\\|-turbo\\|-\\|$\\)\\)\\)"
  "Regexp matching OpenAI chat models that reject `reasoning_effort'.")

(defconst lispm-api--openai-high-max-regexp
  "\\`\\(?:o[134]\\(?:\\b\\|-\\)\\|gpt-5\\(?:\\.1\\(?:[^0-9]\\|\\'\\)\\|-mini\\|-nano\\|-chat\\|-pro\\|-20[0-9][0-9]\\|\\'\\)\\)"
  "Regexp matching OpenAI reasoning models whose maximum effort is `high'.")

(defconst lispm-api--anthropic-no-effort-regexp
  "\\`claude-\\(?:2\\|instant\\|3\\(?:\\.5\\|-5\\|-\\)\\)"
  "Regexp matching legacy Anthropic models without `output_config.effort'.")

(defun lispm-api--model-base-name (model)
  "Return the lowercased leaf model name of MODEL, stripping any vendor prefix."
  (when (and (stringp model) (not (string-empty-p model)))
    (downcase (car (last (split-string model "/" t))))))

(defun lispm-api-supported-efforts (backend &optional model)
  "Return ordered effort levels supported by BACKEND and MODEL, or nil.
A backend may declare `:efforts' explicitly (a list of level strings,
nil, or a function called with MODEL).  Otherwise:
- Anthropic backends support `low', `medium', `high', and `max' for
  Claude 4+ models, and nil for legacy Claude 2/3/3.5 models.
- OpenAI / OpenAI Responses backends with `reasoning-effort' in
  `:features' return nil for non-reasoning GPT-3.5/GPT-4/4o/4.1 models,
  `low'/`medium'/`high' for o1/o3/o4 models, and `low'/`medium'/`high'/
  `xhigh' for GPT-5+/6+ and other reasoning models.
- Other backends omit effort and return nil."
  (when backend
    (let ((model-name (lispm-api--model-base-name (or model (plist-get backend :model)))))
      (if (plist-member backend :efforts)
          (let ((spec (plist-get backend :efforts)))
            (if (functionp spec) (funcall spec model-name) spec))
        (let ((api (or (plist-get backend :api) 'anthropic))
              (features (plist-get backend :features)))
          (cond
           ((eq api 'anthropic)
            (unless (and model-name
                         (string-match-p lispm-api--anthropic-no-effort-regexp model-name))
              '("low" "medium" "high" "max")))
           ((and (memq api '(openai openai-responses))
                 (memq 'reasoning-effort features))
            (cond
             ((and model-name (string-match-p lispm-api--openai-no-effort-regexp model-name))
              nil)
             ((and model-name (string-match-p lispm-api--openai-high-max-regexp model-name))
              '("low" "medium" "high"))
             (t '("low" "medium" "high" "xhigh"))))
           (t nil)))))))

(defun lispm-api-effective-effort (backend effort &optional model)
  "Map canonical EFFORT to the wire value supported by BACKEND and MODEL, or nil.
When EFFORT is not directly supported, clamp to the nearest supported
level at or below EFFORT in `lispm-effort-levels' (or the lowest
supported level if none is below)."
  (when-let* ((effort (and (stringp effort) (not (string-empty-p effort)) effort))
              (supported (lispm-api-supported-efforts backend model)))
    (if (member effort supported)
        effort
      (let* ((idx (or (cl-position effort lispm-effort-levels :test #'equal) 0))
             (ranked (delq nil
                           (mapcar (lambda (lvl)
                                     (when-let* ((pos (cl-position lvl lispm-effort-levels
                                                                   :test #'equal)))
                                       (cons pos lvl)))
                                   supported)))
             (at-or-below (seq-filter (lambda (p) (<= (car p) idx)) ranked)))
        (cond
         (at-or-below (cdr (car (last (sort at-or-below (lambda (a b) (< (car a) (car b))))))))
         (ranked (cdr (car (sort ranked (lambda (a b) (< (car a) (car b)))))))
         (t (car supported)))))))

(defun lispm-api-request (backend model effort system tools messages)
  "Build a request for BACKEND in the shape it speaks.
MODEL, EFFORT and SYSTEM are strings; TOOLS and MESSAGES are lists of
alists in Messages shape.  EFFORT is normalized via
`lispm-api-effective-effort'.  Returns a `lispm-api-envelope'."
  (funcall (plist-get (lispm-api--shape backend) :request)
           backend model (lispm-api-effective-effort backend effort model)
           system tools messages))

;;;; Transport

(declare-function lispm-kernel-http-stream "lispm-kernel-exec")
(declare-function lispm-kernel-llm-stream "lispm-kernel-exec")

(defun lispm-api-curl-config (headers)
  "curl configuration sending HEADERS.
It is fed on stdin, so keys stay off the command line."
  (mapconcat (lambda (header)
               (when (string-match-p "[\r\n]" header)
                 (error "Invalid HTTP header: contains newline"))
               (format "header = \"%s\"\n"
                       (replace-regexp-in-string "[\"\\\\]" "\\\\\\&" header)))
             headers ""))

(defconst lispm-api--status-marker "\n__LISPM_HTTP_STATUS__:"
  "Separator curl prints before the HTTP status.")

(defun lispm-api--stream-locally (shape state headers payload url on-delta on-done on-error)
  "POST PAYLOAD to URL with HEADERS using a local curl process."
  (let ((file (make-temp-file "lispm-request-" nil ".json"))
        (curl-config (lispm-api-curl-config headers))
        (raw nil)
        (client-error nil)
        proc started)
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'binary))
            (with-temp-file file
              (set-buffer-multibyte nil)
              (insert (if (multibyte-string-p payload)
                          (encode-coding-string payload 'utf-8)
                        payload))))
          (setq proc
                (make-process
                 :name "lispm-api"
                 :buffer nil
                 :noquery t
                 :connection-type 'pipe
                 :coding '(utf-8 . utf-8-unix)
                 :command (list lispm-curl-program "--silent" "--show-error" "--no-buffer"
                                "-H" "Expect:"
                                "--connect-timeout" "30"
                                "--speed-limit" "1" "--speed-time" "600"
                                "--max-time" "900"
                                "--config" "-"
                                "--data-binary" (concat "@" file)
                                "--write-out" (concat lispm-api--status-marker "%{http_code}\n")
                                url)
                 :filter (lambda (_proc chunk)
                           (push chunk raw)
                           (unless client-error
                             (condition-case err
                                 (funcall (plist-get shape :feed) state chunk on-delta)
                               (error (setq client-error
                                            `((type . "client_error")
                                              (message . ,(error-message-string err))))))))
                 :sentinel (lambda (p _event)
                             (unless (process-live-p p)
                               (condition-case nil (delete-file file) (file-error nil))
                               (unless (process-get p 'lispm-aborted)
                                 (lispm-api--finish shape state client-error
                                                    (apply #'concat (nreverse raw))
                                                    on-done on-error))))))
          (process-send-string proc curl-config)
          (process-send-eof proc)
          (setq started t)
          proc)
      (unless started
        (when (and (processp proc) (process-live-p proc))
          (delete-process proc))
        (condition-case nil (delete-file file) (file-error nil))))))

(defun lispm-api--header-name (header)
  "Return the lowercased field name of HTTP HEADER string, or nil."
  (when-let* (((stringp header))
              (colon (string-search ":" header)))
    (downcase (string-trim (substring header 0 colon)))))

(defun lispm-api--header-value (header)
  "Return the trimmed value portion of HTTP HEADER string, or empty string."
  (if-let* (((stringp header))
            (colon (string-search ":" header)))
      (string-trim (substring header (1+ colon)))
    ""))

(defun lispm-api--merge-headers (defaults overrides)
  "Merge DEFAULTS and OVERRIDES HTTP header lists; OVERRIDES win by name.
Comma-separated `anthropic-beta' headers are combined instead of clobbered."
  (let* ((override-names (delq nil (mapcar #'lispm-api--header-name overrides)))
         (default-betas
          (delq nil (mapcar (lambda (h)
                              (when (equal (lispm-api--header-name h) "anthropic-beta")
                                (lispm-api--header-value h)))
                            defaults)))
         (merged-overrides
          (mapcar (lambda (h)
                    (if (and default-betas
                             (equal (lispm-api--header-name h) "anthropic-beta"))
                        (let* ((parts (append
                                       (mapcan (lambda (s) (split-string s "," t "[ \t]+"))
                                               default-betas)
                                       (split-string (lispm-api--header-value h) "," t "[ \t]+"))))
                          (concat "anthropic-beta: " (string-join (delete-dups parts) ",")))
                      h))
                  overrides)))
    (append (seq-remove (lambda (h)
                          (member (lispm-api--header-name h) override-names))
                        defaults)
            merged-overrides)))

(defun lispm-api--backend-headers (backend)
  "Return extra HTTP header strings configured on BACKEND."
  (let ((spec (plist-get backend :headers)))
    (cond ((functionp spec) (funcall spec backend))
          ((listp spec) spec)
          (t nil))))

(defun lispm-api-prepare-request (backend request)
  "Prepare REQUEST for BACKEND as a plist for HTTP transport or kernel actors.
Return a plist with keys `:dialect', `:url', `:headers', `:body', `:shape'."
  (let* ((env (if (lispm-api-envelope-p request)
                  request
                (lispm-api-make-envelope request)))
         (dialect (or (plist-get backend :api) 'anthropic))
         (shape (lispm-api--shape backend))
         (extra (lispm-api--merge-headers
                 (lispm-api--backend-headers backend)
                 (lispm-api-envelope-headers env)))
         (headers (funcall (plist-get shape :headers)
                           (lispm-api-key backend)
                           extra))
         (payload (lispm-json-encode (lispm-api-envelope-body env)))
         (url (concat (lispm-backend-normalize-url dialect (plist-get backend :url))
                      (plist-get shape :path))))
    (list :dialect dialect :url url :headers headers :body payload :shape shape)))

(cl-defun lispm-api-stream (backend request &key on-delta on-done on-error)
  "POST REQUEST to BACKEND and stream the response.
REQUEST is a `lispm-api-envelope' (or a bare request body alist for
direct transport callers).  Responses that are not streamed arrive
whole.  ON-DELTA receives (KIND STRING) as content streams in: KIND
text, thinking or tool (STRING being the tool's name); and
\(tool-input PLIST) as a tool call's input arrives, PLIST holding
its :id, :name and the :json received so far.  ON-DONE receives the
final message, in Messages shape; ON-ERROR a plist with :status,
:type and :message.  Return the curl process or kernel cancellation
function."
  (let* ((prep (lispm-api-prepare-request backend request))
         (dialect (plist-get prep :dialect))
         (shape (plist-get prep :shape))
         (state (funcall (plist-get shape :stream)))
         (headers (plist-get prep :headers))
         (payload (plist-get prep :body))
         (url (plist-get prep :url))
         (client-error nil))
    (or (and lispm-api-kernel-sse-decode
             (memq dialect '(openai anthropic))
             (fboundp 'lispm-kernel-llm-stream)
             (lispm-kernel-llm-stream
              dialect url headers payload
              on-delta
              (lambda (res)
                (let ((decoded (lispm-control-protocol-decode-llm-result res)))
                  (if (plist-get decoded :ok)
                      (funcall on-done (plist-get decoded :message))
                    (funcall on-error (plist-get decoded :error)))))
              :curl lispm-curl-program
              :fallback (lambda ()
                          (lispm-api--stream-locally
                           shape state headers payload url on-delta on-done on-error))))
        (and (fboundp 'lispm-kernel-http-stream)
             (lispm-kernel-http-stream
              url headers payload
              (lambda (chunk)
                (unless client-error
                  (condition-case err
                      (funcall (plist-get shape :feed) state chunk on-delta)
                    (error (setq client-error
                                 `((type . "client_error")
                                   (message . ,(error-message-string err))))))))
              (lambda (output)
                (lispm-api--finish shape state client-error output on-done on-error))
              :curl lispm-curl-program
              :fallback (lambda ()
                          (lispm-api--stream-locally
                           shape state headers payload url on-delta on-done on-error))))
        (lispm-api--stream-locally
         shape state headers payload url on-delta on-done on-error))))

(defconst lispm-api--http-reasons
  '((400 . "Bad Request") (401 . "Unauthorized") (403 . "Forbidden")
    (404 . "Not Found") (408 . "Request Timeout") (413 . "Payload Too Large")
    (429 . "Too Many Requests") (500 . "Internal Server Error")
    (502 . "Bad Gateway") (503 . "Service Unavailable") (504 . "Gateway Timeout"))
  "Standard HTTP reason phrases used when summarizing HTML error pages.")

(defun lispm-api--html-error-p (body)
  "Return non-nil when BODY looks like an HTML error page."
  (let ((case-fold-search t))
    (string-match-p "\\`[[:space:]]*\\(?:<!doctype[[:space:]]+html\\|<html\\b\\|<head\\b\\|<title\\b\\)"
                    (or body ""))))

(defun lispm-api-clean-error-body (status body)
  "Return a concise summary for HTTP STATUS and raw response BODY.
Converts raw HTML error pages into `HTTP <status>: <title or reason>'."
  (let ((trimmed (string-trim (or body ""))))
    (if (not (lispm-api--html-error-p trimmed))
        (lispm-truncate trimmed 500)
      (let* ((case-fold-search t)
             (raw-title (or (and (string-match "<title[^>]*>\\(\\(?:.\\|\n\\)*?\\)</title>" trimmed)
                                 (match-string 1 trimmed))
                            (and (string-match "<h1[^>]*>\\(\\(?:.\\|\n\\)*?\\)</h1>" trimmed)
                                 (match-string 1 trimmed))))
             (clean (and raw-title
                         (string-trim
                          (replace-regexp-in-string
                           "[ \t\r\n]+" " "
                           (replace-regexp-in-string "<[^>]+>" " " raw-title)))))
             (clean (and clean
                         (replace-regexp-in-string
                          (format "\\`\\(?:HTTP[ /0-9.]*\\)?%s[ \t:—|-]*" (or status ""))
                          "" clean)))
             (reason (if (and clean (not (string-empty-p clean)))
                         clean
                       (or (alist-get status lispm-api--http-reasons)
                           "HTML error response"))))
        (if (and status (> status 0))
            (format "HTTP %d: %s" status reason)
          reason)))))

(defun lispm-api-models-url (backend)
  "Return the `/models' discovery URL for BACKEND."
  (let* ((api (or (plist-get backend :api) 'openai))
         (base (lispm-backend-normalize-url api (plist-get backend :url)))
         (raw-path (plist-get backend :models-path))
         (custom-path (if (functionp raw-path) (funcall raw-path) raw-path)))
    (cond
     ((and (stringp custom-path) (not (string-empty-p custom-path)))
      (concat base (if (string-prefix-p "/" custom-path) custom-path (concat "/" custom-path))))
     ((eq api 'anthropic)
      (concat base "/v1/models"))
     (t
      (let ((path (url-filename (url-generic-parse-url base))))
        (if (or (string-empty-p path) (equal path "/"))
            (concat base "/v1/models")
          (concat base "/models")))))))

(defun lispm-api--parse-models-response (json)
  "Extract model identifier strings from decoded `/models' JSON."
  (let ((items (cond ((vectorp (alist-get 'data json))
                      (append (alist-get 'data json) nil))
                     ((vectorp (alist-get 'models json))
                      (append (alist-get 'models json) nil))
                     ((vectorp json) (append json nil)))))
    (delete-dups
     (delq nil
           (mapcar (lambda (item)
                     (let ((id (cond ((stringp item) item)
                                     ((consp item)
                                      (or (alist-get 'id item)
                                          (alist-get 'slug item)
                                          (alist-get 'name item))))))
                       (and (stringp id)
                            (not (string-empty-p id))
                            (string-remove-prefix "models/" id))))
                   items)))))

(defun lispm-api-fetch-models (backend callback)
  "Query BACKEND's `/models' endpoint asynchronously.
Calls CALLBACK with `(MODELS ERROR-STRING)'."
  (condition-case err
      (let* ((shape (lispm-api--shape backend))
             (needs-key (or (plist-get backend :key) (plist-get backend :key-env)))
             (key (if needs-key
                      (lispm-api-key backend)
                    (condition-case nil (lispm-api-key backend) (error nil))))
             (headers (seq-remove
                       (lambda (h) (string-prefix-p "content-type:" (downcase h)))
                       (funcall (plist-get shape :headers)
                                key
                                (lispm-api--backend-headers backend))))
             (curl-config (lispm-api-curl-config headers))
             (url (lispm-api-models-url backend))
             (raw nil)
             (proc
              (make-process
               :name "lispm-api-models"
               :buffer nil
               :noquery t
               :connection-type 'pipe
               :coding '(utf-8 . utf-8-unix)
               :command (list lispm-curl-program "--silent" "--show-error"
                              "--connect-timeout" "10" "--max-time" "15"
                              "--config" "-"
                              "--write-out" (concat lispm-api--status-marker "%{http_code}\n")
                              url)
               :filter (lambda (_p chunk) (push chunk raw))
               :sentinel
               (lambda (p _ev)
                 (unless (process-live-p p)
                   (let* ((output (apply #'concat (nreverse raw)))
                          (at (string-search lispm-api--status-marker output))
                          (status (and at (string-to-number
                                           (substring output (+ at (length lispm-api--status-marker))))))
                          (body (string-trim (if at (substring output 0 at) output)))
                          (json (condition-case nil (lispm-json-decode body) (json-error nil))))
                     (if (eql status 200)
                         (funcall callback (lispm-api--parse-models-response json) nil)
                       (let* ((err-obj (and (consp json) (alist-get 'error json)))
                              (msg (or (and (consp err-obj) (alist-get 'message err-obj))
                                       (and (stringp err-obj) err-obj)
                                       (lispm-api-clean-error-body status body))))
                         (funcall callback nil (if (string-empty-p msg) "Request failed" msg))))))))))
        (process-send-string proc curl-config)
        (process-send-eof proc)
        proc)
    (error
     (funcall callback nil (error-message-string err))
     nil)))

(defun lispm-api--error-plist (status err)
  "The error plist for HTTP STATUS and the error object or string ERR."
  (list :status status
        :type (or (and (consp err) (stringp (alist-get 'type err)) (alist-get 'type err))
                  "http_error")
        :message (cond ((stringp err) err)
                       ((and (consp err) (stringp (alist-get 'message err)))
                        (alist-get 'message err))
                       (t (format "%S" err)))))

(defun lispm-api--finish (shape state client-error output on-done on-error)
  "Report the outcome of a request in SHAPE whose decoding STATE produced OUTPUT.
CLIENT-ERROR is an error raised while decoding, if any."
  (let* ((at (let ((pos 0) found next)
               (while (setq next (string-search lispm-api--status-marker output pos))
                 (setq found next
                       pos (+ next (length lispm-api--status-marker))))
               found))
         (status (and at (string-to-number
                          (substring output (+ at (length lispm-api--status-marker))))))
         (body (string-trim (if at (substring output 0 at) output)))
         (err (or client-error (funcall (plist-get shape :error) state))))
    (cond
     ((and (eql status 200)
           (not (funcall (plist-get shape :started) state))
           (string-prefix-p "{" body))
      ;; A response that was not streamed.
      (let* ((json (condition-case nil (lispm-json-decode body) (json-error nil)))
             (message (and (consp json) (funcall (plist-get shape :whole) json))))
        (cond (message (funcall on-done message))
              ((and (consp json) (alist-get 'error json))
               (funcall on-error (lispm-api--error-plist status (alist-get 'error json))))
              (t (funcall on-error (list :status status :type "bad_response"
                                         :message (lispm-api-clean-error-body status body)))))))
     ((and (eql status 200) err)
      (funcall on-error (lispm-api--error-plist status err)))
     ((and (eql status 200) (funcall (plist-get shape :complete) state))
      (funcall on-done (funcall (plist-get shape :result) state)))
     ((eql status 200)
      (funcall on-error (list :status status :type "incomplete_stream"
                              :message "The response stream ended early")))
     ((or (null status) (zerop status) (eql status 100))
      (funcall on-error (list :status status :type "network_error"
                              :message (if (string-empty-p body) "curl failed" body))))
     (t
      (let ((json (condition-case nil (lispm-json-decode body) (json-error nil))))
        (funcall on-error
                 (lispm-api--error-plist
                  status (or (and (consp json) (alist-get 'error json))
                             (lispm-api-clean-error-body status body)))))))))

(defun lispm-api-retryable-p (err)
  "Non-nil if the error plist ERR is worth retrying."
  (let ((status (plist-get err :status))
        (msg (plist-get err :message)))
    (or (member (plist-get err :type)
                '("overloaded_error" "rate_limit_error" "api_error" "server_error"
                  "upstream_error" "network_error" "incomplete_stream"))
        (and (stringp msg) (string-prefix-p "curl: (" msg))
        (and status (or (= status 100) (= status 429) (>= status 500))))))

(provide 'lispm-api)
;;; lispm-api.el ends here
