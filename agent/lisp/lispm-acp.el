;;; lispm-acp.el --- Agent Client Protocol (ACP) JSON-RPC 2.0 client -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-agent
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

;; A UI-agnostic Emacs Lisp client for the Agent Client Protocol (ACP),
;; communicating over JSON-RPC 2.0 NDJSON through a pluggable transport
;; (subprocess stdio pipes by default, or a custom/kernel-hosted transport).
;;
;; Incoming chunks are accumulated in a dedicated internal frame buffer
;; so NDJSON splitting stays O(n) even across large multi-chunk frames.
;; Each live client transitions through explicit states:
;;
;;   starting --> ready <--> busy --> closed
;;
;; Callers register callbacks for streaming `session/update' events,
;; `session/request_permission' prompts, and optional client-side
;; `fs/read_text_file' / `fs/write_text_file' requests.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defconst lispm-acp-protocol-version 1
  "ACP protocol version advertised during `initialize'.")

(defconst lispm-acp-client-name "lispm-agent"
  "Client name advertised in ACP `clientInfo'.")

(defconst lispm-acp-client-version "0.29.5"
  "Client version advertised in ACP `clientInfo'.")

(defvar lispm-acp-request-timeout nil
  "Default timeout in seconds for ACP JSON-RPC requests, or nil for none.")

;;;; Structured conditions

(define-error 'lispm-acp-error "ACP client error")
(define-error 'lispm-acp-protocol-error "ACP protocol error" 'lispm-acp-error)
(define-error 'lispm-acp-closed-error "ACP client is closed" 'lispm-acp-error)
(define-error 'lispm-acp-timeout-error "ACP request timed out" 'lispm-acp-error)

;;;; Pluggable transport abstraction

(cl-defstruct (lispm-acp-transport (:constructor lispm-acp-transport-make))
  "Pluggable byte transport for an ACP JSON-RPC 2.0 connection.
SEND-FN sends one NDJSON string; CLOSE-FN tears down the transport;
LIVE-P-FN returns non-nil while the transport accepts writes; PROCESS
is the underlying Emacs process when backed by a local subprocess."
  send-fn
  close-fn
  live-p-fn
  process)

;;;; Client state model

;;; Invariant: `state' is one of `starting', `ready', `busy', or `closed'.
;;; Invariant: when `state' is `closed', `pending' is empty and `active-prompt-id' is nil.
(cl-defstruct (lispm-acp-client (:constructor lispm-acp-client--make))
  "State of a single ACP JSON-RPC 2.0 connection."
  transport
  process
  frame-buffer
  stderr-buffer
  program
  args
  directory
  (state 'starting)
  (next-id 1)
  pending
  protocol-version
  agent-capabilities
  agent-info
  session-id
  active-prompt-id
  on-update
  on-permission
  on-fs-read
  on-fs-write
  on-state-change
  on-exit)

;;;; Semantic predicates

(defun lispm-acp-live-p (client)
  "Return non-nil when CLIENT has a live transport and is not closed."
  (and (lispm-acp-client-p client)
       (not (eq (lispm-acp-client-state client) 'closed))
       (if-let* ((transport (lispm-acp-client-transport client))
                 (live-fn (lispm-acp-transport-live-p-fn transport)))
           (and (funcall live-fn) t)
         (let ((proc (lispm-acp-client-process client)))
           (and (processp proc) (process-live-p proc))))))

(defun lispm-acp-ready-p (client)
  "Return non-nil when CLIENT is live and ready to accept a new prompt."
  (and (lispm-acp-live-p client)
       (eq (lispm-acp-client-state client) 'ready)
       (stringp (lispm-acp-client-session-id client))))

(defun lispm-acp-busy-p (client)
  "Return non-nil when CLIENT is currently executing a prompt turn."
  (and (lispm-acp-live-p client)
       (eq (lispm-acp-client-state client) 'busy)))

;;;; Pure NDJSON framing & protocol encoding

;;; Pre: (and (stringp fragment) (stringp chunk))
;;; Post: returns (FRAMES . REMAINDER) where FRAMES is a list of complete
;;;       non-empty lines and REMAINDER holds any trailing unterminated bytes.
(defun lispm-acp-extract-frames (fragment chunk)
  "Split FRAGMENT concatenated with CHUNK into complete NDJSON frames.
Return a cons `(FRAMES . REMAINDER)'."
  (let* ((combined (concat fragment chunk))
         (len (length combined))
         (start 0)
         (pos nil)
         frames)
    (while (setq pos (string-search "\n" combined start))
      (let ((line (string-trim-right (substring combined start pos) "\r")))
        (unless (string-empty-p line)
          (push line frames)))
      (setq start (1+ pos)))
    (cons (nreverse frames)
          (if (< start len) (substring combined start) ""))))

(defun lispm-acp-encode-message (alist)
  "Encode JSON-RPC message ALIST as a single NDJSON line."
  (concat (json-serialize alist) "\n"))

(defun lispm-acp-decode-frame (line)
  "Decode one NDJSON LINE into a plist, or return nil if malformed."
  (condition-case nil
      (json-parse-string line
                         :object-type 'plist
                         :array-type 'list
                         :null-object nil
                         :false-object :false)
    (json-error nil)))

(defun lispm-acp-mcp-server-spec (name url &optional bearer-token)
  "Build an ACP `mcpServers' HTTP entry for NAME at URL.
When BEARER-TOKEN is non-nil, include an Authorization Bearer header."
  (let ((headers (if bearer-token
                     (vector `((name . "Authorization")
                               (value . ,(concat "Bearer " bearer-token))))
                   [])))
    `((type . "http")
      (name . ,name)
      (url . ,url)
      (headers . ,headers))))

(defun lispm-acp--content-text (content)
  "Extract plain text from an ACP content block or list CONTENT."
  (cond
   ((stringp content) content)
   ((and (listp content) (plist-member content :text))
    (or (plist-get content :text) ""))
   ((and (listp content) (plist-member content :content))
    (lispm-acp--content-text (plist-get content :content)))
   ((listp content)
    (mapconcat #'lispm-acp--content-text content ""))
   (t "")))

(defun lispm-acp-parse-update (params)
  "Normalize an ACP `session/update' notification PARAMS into an event plist.
The returned plist always has `:kind', `:session-id', and `:raw'."
  (let* ((session-id (plist-get params :sessionId))
         (update (or (plist-get params :update) params))
         (kind-str (or (plist-get update :sessionUpdate)
                       (plist-get update :type)
                       "unknown"))
         (kind (intern kind-str)))
    (pcase kind
      ((or 'agent_message_chunk 'agent_thought_chunk 'user_message_chunk)
       (list :kind kind
             :session-id session-id
             :text (lispm-acp--content-text (plist-get update :content))
             :raw update))
      ((or 'tool_call 'tool_call_update)
       (list :kind kind
             :session-id session-id
             :tool-call-id (plist-get update :toolCallId)
             :title (plist-get update :title)
             :tool-kind (plist-get update :kind)
             :status (plist-get update :status)
             :raw-input (plist-get update :rawInput)
             :content (plist-get update :content)
             :raw update))
      ('plan
       (list :kind 'plan
             :session-id session-id
             :entries (plist-get update :entries)
             :raw update))
      (_
       (list :kind kind
             :session-id session-id
             :raw update)))))

(defun lispm-acp-permission-option-id (options allow-p)
  "Select a matching `optionId' from ACP permission OPTIONS for ALLOW-P.
When ALLOW-P is non-nil, prefer `allow_once' then `allow_always'.
Otherwise prefer `reject_once' then `reject_always'."
  (let ((preferred (if allow-p
                       '("allow_once" "allow_always")
                     '("reject_once" "reject_always"))))
    (or (seq-some (lambda (wanted)
                    (when-let* ((opt (seq-find
                                      (lambda (o)
                                        (equal (plist-get o :kind) wanted))
                                      options)))
                      (plist-get opt :optionId)))
                  preferred)
        (when-let* ((fallback (if allow-p (car options) (car (last options)))))
          (plist-get fallback :optionId)))))

;;;; State transitions & transport effects

(defun lispm-acp--set-state (client new-state)
  "Transition CLIENT to NEW-STATE and notify `on-state-change'."
  (let ((old-state (lispm-acp-client-state client)))
    (unless (eq old-state new-state)
      (setf (lispm-acp-client-state client) new-state)
      (when-let* ((cb (lispm-acp-client-on-state-change client)))
        (with-demoted-errors "lispm-acp state callback: %S"
          (funcall cb client old-state new-state))))))

(defun lispm-acp--send-raw (client alist)
  "Serialize and write JSON-RPC message ALIST to CLIENT's transport."
  (unless (lispm-acp-live-p client)
    (signal 'lispm-acp-closed-error (list (lispm-acp-client-program client))))
  (let ((payload (lispm-acp-encode-message alist))
        (transport (lispm-acp-client-transport client)))
    (if (and transport (lispm-acp-transport-send-fn transport))
        (funcall (lispm-acp-transport-send-fn transport) payload)
      (process-send-string (lispm-acp-client-process client) payload))))

(defun lispm-acp--timeout-request (client id method)
  "Expire pending RPC request ID for METHOD on CLIENT."
  (let* ((pending (lispm-acp-client-pending client))
         (entry (gethash id pending)))
    (when entry
      (remhash id pending)
      (when (eql (lispm-acp-client-active-prompt-id client) id)
        (setf (lispm-acp-client-active-prompt-id client) nil)
        (when (lispm-acp-live-p client)
          (lispm-acp--set-state client 'ready)))
      (when-let* ((on-error (nth 1 entry)))
        (with-demoted-errors "lispm-acp timeout callback: %S"
          (funcall on-error
                   (list :code -32001
                         :message (format "ACP request %s timed out" method))))))))

(defun lispm-acp-request (client method params on-result &optional on-error timeout)
  "Send JSON-RPC request METHOD with PARAMS on CLIENT.
Call ON-RESULT with the result plist on success, or ON-ERROR with the
error plist on failure.  Optional TIMEOUT overrides `lispm-acp-request-timeout'
in seconds.  Return the integer request id."
  (let* ((id (lispm-acp-client-next-id client))
         (secs (or timeout lispm-acp-request-timeout))
         (timer (when (and (numberp secs) (> secs 0))
                  (run-at-time secs nil #'lispm-acp--timeout-request client id method))))
    (setf (lispm-acp-client-next-id client) (1+ id))
    (puthash id (list on-result on-error timer) (lispm-acp-client-pending client))
    (condition-case err
        (lispm-acp--send-raw client
                             `((jsonrpc . "2.0")
                               (id . ,id)
                               (method . ,method)
                               (params . ,(or params (make-hash-table)))))
      (error
       (when (timerp timer) (cancel-timer timer))
       (remhash id (lispm-acp-client-pending client))
       (signal (car err) (cdr err))))
    id))

(defun lispm-acp-notify (client method &optional params)
  "Send JSON-RPC notification METHOD with PARAMS on CLIENT."
  (lispm-acp--send-raw client
                       `((jsonrpc . "2.0")
                         (method . ,method)
                         (params . ,(or params (make-hash-table))))))

(defun lispm-acp-respond (client id result &optional error-alist)
  "Send JSON-RPC response for incoming request ID on CLIENT.
When ERROR-ALIST is non-nil, send an error response instead of RESULT."
  (when (lispm-acp-live-p client)
    (lispm-acp--send-raw client
                         (if error-alist
                             `((jsonrpc . "2.0")
                               (id . ,id)
                               (error . ,error-alist))
                           `((jsonrpc . "2.0")
                             (id . ,id)
                             (result . ,(or result (make-hash-table))))))))

(defun lispm-acp--handle-response (client msg)
  "Settle a pending request on CLIENT from JSON-RPC response MSG."
  (let* ((id (plist-get msg :id))
         (pending (lispm-acp-client-pending client))
         (entry (gethash id pending)))
    (when entry
      (remhash id pending)
      (let ((on-result (nth 0 entry))
            (on-error (nth 1 entry))
            (timer (nth 2 entry))
            (err (plist-get msg :error)))
        (when (timerp timer) (cancel-timer timer))
        (if err
            (when on-error
              (with-demoted-errors "lispm-acp error callback: %S"
                (funcall on-error err)))
          (when on-result
            (with-demoted-errors "lispm-acp result callback: %S"
              (funcall on-result (plist-get msg :result)))))))))

(defun lispm-acp--handle-agent-request (client msg)
  "Handle an incoming JSON-RPC request MSG sent by the agent to CLIENT."
  (let ((id (plist-get msg :id))
        (method (plist-get msg :method))
        (params (plist-get msg :params)))
    (pcase method
      ("session/request_permission"
       (if-let* ((cb (lispm-acp-client-on-permission client)))
           (let ((answered nil))
             (funcall cb client params
                      (lambda (outcome-alist)
                        (unless answered
                          (setq answered t)
                          (lispm-acp-respond client id
                                             `((outcome . ,outcome-alist)))))))
         (let ((reject-id (lispm-acp-permission-option-id
                           (plist-get params :options) nil)))
           (lispm-acp-respond
            client id
            `((outcome . ,(if reject-id
                              `((outcome . "selected") (optionId . ,reject-id))
                            '((outcome . "cancelled")))))))))
      ("fs/read_text_file"
       (if-let* ((cb (lispm-acp-client-on-fs-read client)))
           (condition-case err
               (lispm-acp-respond client id (funcall cb client params))
             (error
              (lispm-acp-respond client id nil
                                 `((code . -32000)
                                   (message . ,(error-message-string err))))))
         (lispm-acp-respond client id nil
                            '((code . -32601)
                              (message . "fs/read_text_file not supported")))))
      ("fs/write_text_file"
       (if-let* ((cb (lispm-acp-client-on-fs-write client)))
           (condition-case err
               (lispm-acp-respond client id (funcall cb client params))
             (error
              (lispm-acp-respond client id nil
                                 `((code . -32000)
                                   (message . ,(error-message-string err))))))
         (lispm-acp-respond client id nil
                            '((code . -32601)
                              (message . "fs/write_text_file not supported")))))
      (_
       (lispm-acp-respond client id nil
                          `((code . -32601)
                            (message . ,(format "Method not found: %s" method))))))))

(defun lispm-acp--dispatch (client msg)
  "Dispatch one decoded JSON-RPC message plist MSG for CLIENT."
  (let ((has-id (plist-member msg :id))
        (method (plist-get msg :method)))
    (cond
     ((and has-id (null method))
      (lispm-acp--handle-response client msg))
     ((and has-id method)
      (lispm-acp--handle-agent-request client msg))
     ((equal method "session/update")
      (when-let* ((cb (lispm-acp-client-on-update client)))
        (with-demoted-errors "lispm-acp update callback: %S"
          (funcall cb client (lispm-acp-parse-update (plist-get msg :params)))))))))

(defun lispm-acp--drain-frame-buffer (client chunk)
  "Append CHUNK into CLIENT's internal frame buffer and extract complete lines.
Operates in O(n) total time across arbitrary chunk splits."
  (let ((fbuf (lispm-acp-client-frame-buffer client))
        frames)
    (when (buffer-live-p fbuf)
      (with-current-buffer fbuf
        (goto-char (point-max))
        (insert chunk)
        (goto-char (point-min))
        (while (search-forward "\n" nil t)
          (let* ((eol (1- (point)))
                 (line (string-trim-right
                        (buffer-substring-no-properties (point-min) eol) "\r")))
            (delete-region (point-min) (point))
            (unless (string-empty-p line)
              (push line frames))))))
    (nreverse frames)))

(defun lispm-acp-receive-chunk (client chunk)
  "Feed incoming byte CHUNK from a transport into CLIENT for dispatch."
  (dolist (frame (lispm-acp--drain-frame-buffer client chunk))
    (when-let* ((msg (lispm-acp-decode-frame frame)))
      (lispm-acp--dispatch client msg))))

(defun lispm-acp--fail-pending (client reason)
  "Cancel timers and reject all pending RPC callbacks on CLIENT with REASON."
  (let ((pending (lispm-acp-client-pending client))
        callbacks)
    (maphash (lambda (_id entry)
               (when (timerp (nth 2 entry))
                 (cancel-timer (nth 2 entry)))
               (when (nth 1 entry)
                 (push (nth 1 entry) callbacks)))
             pending)
    (clrhash pending)
    (dolist (cb (nreverse callbacks))
      (with-demoted-errors "lispm-acp pending error callback: %S"
        (funcall cb (list :code -32000 :message reason))))))

(defun lispm-acp--cleanup-buffers (client)
  "Kill internal frame and stderr buffers owned by CLIENT."
  (dolist (buf (list (lispm-acp-client-frame-buffer client)
                     (lispm-acp-client-stderr-buffer client)))
    (when (buffer-live-p buf)
      (kill-buffer buf)))
  (setf (lispm-acp-client-frame-buffer client) nil
        (lispm-acp-client-stderr-buffer client) nil))

(defun lispm-acp-handle-transport-exit (client event)
  "Handle transport termination EVENT for CLIENT."
  (unless (eq (lispm-acp-client-state client) 'closed)
    (setf (lispm-acp-client-active-prompt-id client) nil)
    (lispm-acp--set-state client 'closed)
    (lispm-acp--fail-pending client (format "ACP transport exited: %s" (string-trim event)))
    (lispm-acp--cleanup-buffers client)
    (when-let* ((cb (lispm-acp-client-on-exit client)))
      (with-demoted-errors "lispm-acp exit callback: %S"
        (funcall cb client event)))))

(defun lispm-acp--make-stdio-transport (client program args dir buffer environment)
  "Spawn a stdio subprocess for CLIENT running PROGRAM with ARGS in DIR.
Attach the process to BUFFER with optional ENVIRONMENT and return a
`lispm-acp-transport'."
  (let* ((stderr (generate-new-buffer (format " *lispm-acp-stderr:%s*" program)))
         (default-directory dir)
         (process-environment (if environment
                                  (append environment process-environment)
                                process-environment))
         (proc (make-process
                :name (format "lispm-acp:%s" program)
                :buffer buffer
                :command (cons program args)
                :connection-type 'pipe
                :coding 'utf-8-unix
                :noquery t
                :stderr stderr
                :filter (lambda (_proc chunk)
                          (lispm-acp-receive-chunk client chunk))
                :sentinel (lambda (p event)
                            (unless (process-live-p p)
                              (lispm-acp-handle-transport-exit client event))))))
    (setf (lispm-acp-client-stderr-buffer client) stderr
          (lispm-acp-client-process client) proc)
    (lispm-acp-transport-make
     :process proc
     :send-fn (lambda (payload) (process-send-string proc payload))
     :live-p-fn (lambda () (and (processp proc) (process-live-p proc)))
     :close-fn (lambda ()
                 (when (and (processp proc) (process-live-p proc))
                   (delete-process proc))))))

;;;; Public lifecycle & ACP RPC API

(cl-defun lispm-acp-start (program &key args directory buffer environment
                                   transport on-update on-permission on-fs-read
                                   on-fs-write on-state-change on-exit)
  "Start an ACP client running PROGRAM with ARGS in DIRECTORY.
Return a `lispm-acp-client' struct.  When TRANSPORT is non-nil, use that
`lispm-acp-transport' (or a factory function receiving CLIENT) instead of
spawning a local stdio subprocess.  When BUFFER is non-nil, attach a stdio
subprocess to BUFFER so `get-buffer-process' sees it.  ENVIRONMENT prepends
extra env entries.  ON-UPDATE, ON-PERMISSION, ON-FS-READ, ON-FS-WRITE,
ON-STATE-CHANGE, and ON-EXIT register optional lifecycle callbacks."
  (let* ((dir (file-name-as-directory (expand-file-name (or directory default-directory))))
         (fbuf (generate-new-buffer (format " *lispm-acp-frames:%s*" program)))
         (client (lispm-acp-client--make
                  :program program
                  :args args
                  :directory dir
                  :frame-buffer fbuf
                  :state 'starting
                  :pending (make-hash-table :test #'eql)
                  :on-update on-update
                  :on-permission on-permission
                  :on-fs-read on-fs-read
                  :on-fs-write on-fs-write
                  :on-state-change on-state-change
                  :on-exit on-exit))
         (resolved-transport
          (cond
           ((functionp transport) (funcall transport client))
           ((lispm-acp-transport-p transport) transport)
           (t (lispm-acp--make-stdio-transport client program args dir buffer environment)))))
    (setf (lispm-acp-client-transport client) resolved-transport
          (lispm-acp-client-process client)
          (or (lispm-acp-client-process client)
              (lispm-acp-transport-process resolved-transport)))
    client))

(defun lispm-acp-initialize (client on-ready &optional on-error client-capabilities timeout)
  "Send ACP `initialize' handshake on CLIENT with CLIENT-CAPABILITIES.
Call ON-READY with the result plist on success or ON-ERROR on failure.
Optional TIMEOUT sets the request timeout in seconds."
  (let ((caps (or client-capabilities
                  `((fs . ((readTextFile . ,(if (lispm-acp-client-on-fs-read client) t :false))
                           (writeTextFile . ,(if (lispm-acp-client-on-fs-write client) t :false))))))))
    (lispm-acp-request
     client "initialize"
     `((protocolVersion . ,lispm-acp-protocol-version)
       (clientCapabilities . ,caps)
       (clientInfo . ((name . ,lispm-acp-client-name)
                      (version . ,lispm-acp-client-version))))
     (lambda (result)
       (setf (lispm-acp-client-protocol-version client)
             (plist-get result :protocolVersion)
             (lispm-acp-client-agent-capabilities client)
             (plist-get result :agentCapabilities)
             (lispm-acp-client-agent-info client)
             (plist-get result :agentInfo))
       (when on-ready (funcall on-ready result)))
     on-error timeout)))

(defun lispm-acp-session-new (client cwd &optional mcp-servers on-session on-error timeout)
  "Create a new ACP session on CLIENT in working directory CWD.
MCP-SERVERS is a list of server alists built by `lispm-acp-mcp-server-spec'.
Call ON-SESSION with the session result plist when ready, or ON-ERROR.
Optional TIMEOUT sets the request timeout in seconds."
  (lispm-acp-request
   client "session/new"
   `((cwd . ,(directory-file-name (expand-file-name cwd)))
     (mcpServers . ,(vconcat (or mcp-servers nil))))
   (lambda (result)
     (setf (lispm-acp-client-session-id client) (plist-get result :sessionId))
     (lispm-acp--set-state client 'ready)
     (when on-session (funcall on-session result)))
   on-error timeout))

(defun lispm-acp-session-load (client session-id cwd &optional mcp-servers on-session on-error timeout)
  "Load an existing ACP SESSION-ID on CLIENT in CWD with MCP-SERVERS.
Call ON-SESSION with the result plist when ready, or ON-ERROR on failure.
Optional TIMEOUT sets the request timeout in seconds."
  (lispm-acp-request
   client "session/load"
   `((sessionId . ,session-id)
     (cwd . ,(directory-file-name (expand-file-name cwd)))
     (mcpServers . ,(vconcat (or mcp-servers nil))))
   (lambda (result)
     (setf (lispm-acp-client-session-id client) session-id)
     (lispm-acp--set-state client 'ready)
     (when on-session (funcall on-session result)))
   on-error timeout))

(defun lispm-acp-prompt (client text &optional on-done on-error timeout)
  "Send prompt TEXT on CLIENT's active ACP session.
Transitions CLIENT to `busy' until `session/prompt' completes, then back
to `ready' and invokes ON-DONE with the result or ON-ERROR on failure.
Optional TIMEOUT sets the request timeout in seconds."
  (unless (lispm-acp-ready-p client)
    (signal 'lispm-acp-error
            (list (format "ACP client is not ready (state: %s)"
                          (lispm-acp-client-state client)))))
  (lispm-acp--set-state client 'busy)
  (let ((req-id
         (lispm-acp-request
          client "session/prompt"
          `((sessionId . ,(lispm-acp-client-session-id client))
            (prompt . [((type . "text") (text . ,text))]))
          (lambda (result)
            (setf (lispm-acp-client-active-prompt-id client) nil)
            (when (lispm-acp-live-p client)
              (lispm-acp--set-state client 'ready))
            (when on-done (funcall on-done result)))
          (lambda (err)
            (setf (lispm-acp-client-active-prompt-id client) nil)
            (when (lispm-acp-live-p client)
              (lispm-acp--set-state client 'ready))
            (when on-error (funcall on-error err)))
          timeout)))
    (setf (lispm-acp-client-active-prompt-id client) req-id)
    req-id))

(defun lispm-acp-cancel (client)
  "Send ACP `session/cancel' notification for CLIENT's active session."
  (when (and (lispm-acp-live-p client)
             (stringp (lispm-acp-client-session-id client)))
    (lispm-acp-notify client "session/cancel"
                      `((sessionId . ,(lispm-acp-client-session-id client))))))

(defun lispm-acp-stop (client)
  "Terminate CLIENT's ACP transport and settle all pending callbacks."
  (when (lispm-acp-client-p client)
    (setf (lispm-acp-client-active-prompt-id client) nil)
    (lispm-acp--set-state client 'closed)
    (lispm-acp--fail-pending client "ACP client stopped")
    (when-let* ((transport (lispm-acp-client-transport client))
                (close-fn (lispm-acp-transport-close-fn transport)))
      (with-demoted-errors "lispm-acp close transport: %S"
        (funcall close-fn)))
    (lispm-acp--cleanup-buffers client)))

(provide 'lispm-acp)
;;; lispm-acp.el ends here
