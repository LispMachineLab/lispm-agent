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
;; communicating over JSON-RPC 2.0 NDJSON on a subprocess's stdio pipes.
;;
;; Pure protocol framing and update normalization live outside process
;; side effects.  Each live client transitions through explicit states:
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

;;;; Structured conditions

(define-error 'lispm-acp-error "ACP client error")
(define-error 'lispm-acp-protocol-error "ACP protocol error" 'lispm-acp-error)
(define-error 'lispm-acp-closed-error "ACP client is closed" 'lispm-acp-error)

;;;; Client state model

;;; Invariant: `state' is one of `starting', `ready', `busy', or `closed'.
;;; Invariant: when `state' is `closed', `pending' is empty and `active-prompt-id' is nil.
(cl-defstruct (lispm-acp-client (:constructor lispm-acp-client--make))
  "State of a single ACP JSON-RPC 2.0 subprocess connection."
  process
  stderr-buffer
  program
  args
  directory
  (state 'starting)
  (next-id 1)
  pending
  (fragment "")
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
  "Return non-nil when CLIENT has a live process and is not closed."
  (and (lispm-acp-client-p client)
       (not (eq (lispm-acp-client-state client) 'closed))
       (let ((proc (lispm-acp-client-process client)))
         (and (processp proc) (process-live-p proc)))))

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
  "Serialize and write JSON-RPC message ALIST to CLIENT's subprocess."
  (unless (lispm-acp-live-p client)
    (signal 'lispm-acp-closed-error (list (lispm-acp-client-program client))))
  (process-send-string (lispm-acp-client-process client)
                       (lispm-acp-encode-message alist)))

(defun lispm-acp-request (client method params on-result &optional on-error)
  "Send JSON-RPC request METHOD with PARAMS on CLIENT.
Call ON-RESULT with the result plist on success, or ON-ERROR with the
error plist on failure.  Return the integer request id."
  (let ((id (lispm-acp-client-next-id client)))
    (setf (lispm-acp-client-next-id client) (1+ id))
    (puthash id (cons on-result on-error) (lispm-acp-client-pending client))
    (condition-case err
        (lispm-acp--send-raw client
                             `((jsonrpc . "2.0")
                               (id . ,id)
                               (method . ,method)
                               (params . ,(or params (make-hash-table)))))
      (error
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
      (let ((err (plist-get msg :error))
            (on-result (car entry))
            (on-error (cdr entry)))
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

(defun lispm-acp--process-filter (client chunk)
  "Process filter receiving CHUNK from CLIENT's subprocess stdout."
  (pcase-let* ((`(,frames . ,remainder)
                (lispm-acp-extract-frames (lispm-acp-client-fragment client) chunk)))
    (setf (lispm-acp-client-fragment client) remainder)
    (dolist (frame frames)
      (when-let* ((msg (lispm-acp-decode-frame frame)))
        (lispm-acp--dispatch client msg)))))

(defun lispm-acp--fail-pending (client reason)
  "Reject all pending RPC callbacks on CLIENT with REASON."
  (let ((pending (lispm-acp-client-pending client))
        callbacks)
    (maphash (lambda (_id entry)
               (when (cdr entry) (push (cdr entry) callbacks)))
             pending)
    (clrhash pending)
    (dolist (cb (nreverse callbacks))
      (with-demoted-errors "lispm-acp pending error callback: %S"
        (funcall cb (list :code -32000 :message reason))))))

(defun lispm-acp--process-sentinel (client event)
  "Process sentinel handling exit EVENT for CLIENT."
  (unless (process-live-p (lispm-acp-client-process client))
    (setf (lispm-acp-client-active-prompt-id client) nil)
    (lispm-acp--set-state client 'closed)
    (lispm-acp--fail-pending client (format "ACP process exited: %s" (string-trim event)))
    (when-let* ((cb (lispm-acp-client-on-exit client)))
      (with-demoted-errors "lispm-acp exit callback: %S"
        (funcall cb client event)))))

;;;; Public lifecycle & ACP RPC API

(cl-defun lispm-acp-start (program &key args directory buffer environment
                                   on-update on-permission on-fs-read
                                   on-fs-write on-state-change on-exit)
  "Start an ACP subprocess running PROGRAM with ARGS in DIRECTORY.
Return a `lispm-acp-client' struct.  When BUFFER is non-nil, attach the
subprocess to BUFFER so `get-buffer-process' sees it while stdout is
handled by the ACP frame filter.  ENVIRONMENT prepends extra env entries.
ON-UPDATE, ON-PERMISSION, ON-FS-READ, ON-FS-WRITE, ON-STATE-CHANGE, and
ON-EXIT register optional lifecycle callbacks."
  (let* ((dir (file-name-as-directory (expand-file-name (or directory default-directory))))
         (stderr (generate-new-buffer (format " *lispm-acp-stderr:%s*" program)))
         (client (lispm-acp-client--make
                  :program program
                  :args args
                  :directory dir
                  :stderr-buffer stderr
                  :state 'starting
                  :pending (make-hash-table :test #'eql)
                  :on-update on-update
                  :on-permission on-permission
                  :on-fs-read on-fs-read
                  :on-fs-write on-fs-write
                  :on-state-change on-state-change
                  :on-exit on-exit))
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
                          (lispm-acp--process-filter client chunk))
                :sentinel (lambda (_proc event)
                            (lispm-acp--process-sentinel client event)))))
    (setf (lispm-acp-client-process client) proc)
    client))

(defun lispm-acp-initialize (client on-ready &optional on-error client-capabilities)
  "Send ACP `initialize' handshake on CLIENT with CLIENT-CAPABILITIES.
Call ON-READY with the result plist on success or ON-ERROR on failure."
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
     on-error)))

(defun lispm-acp-session-new (client cwd &optional mcp-servers on-session on-error)
  "Create a new ACP session on CLIENT in working directory CWD.
MCP-SERVERS is a list of server alists built by `lispm-acp-mcp-server-spec'.
Call ON-SESSION with the session result plist when ready, or ON-ERROR."
  (lispm-acp-request
   client "session/new"
   `((cwd . ,(directory-file-name (expand-file-name cwd)))
     (mcpServers . ,(vconcat (or mcp-servers nil))))
   (lambda (result)
     (setf (lispm-acp-client-session-id client) (plist-get result :sessionId))
     (lispm-acp--set-state client 'ready)
     (when on-session (funcall on-session result)))
   on-error))

(defun lispm-acp-session-load (client session-id cwd &optional mcp-servers on-session on-error)
  "Load an existing ACP SESSION-ID on CLIENT in CWD with MCP-SERVERS.
Call ON-SESSION with the result plist when ready, or ON-ERROR on failure."
  (lispm-acp-request
   client "session/load"
   `((sessionId . ,session-id)
     (cwd . ,(directory-file-name (expand-file-name cwd)))
     (mcpServers . ,(vconcat (or mcp-servers nil))))
   (lambda (result)
     (setf (lispm-acp-client-session-id client) session-id)
     (lispm-acp--set-state client 'ready)
     (when on-session (funcall on-session result)))
   on-error))

(defun lispm-acp-prompt (client text &optional on-done on-error)
  "Send prompt TEXT on CLIENT's active ACP session.
Transitions CLIENT to `busy' until `session/prompt' completes, then back
to `ready' and invokes ON-DONE with the result or ON-ERROR on failure."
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
            (when on-error (funcall on-error err))))))
    (setf (lispm-acp-client-active-prompt-id client) req-id)
    req-id))

(defun lispm-acp-cancel (client)
  "Send ACP `session/cancel' notification for CLIENT's active session."
  (when (and (lispm-acp-live-p client)
             (stringp (lispm-acp-client-session-id client)))
    (lispm-acp-notify client "session/cancel"
                      `((sessionId . ,(lispm-acp-client-session-id client))))))

(defun lispm-acp-stop (client)
  "Terminate CLIENT's ACP subprocess and settle all pending callbacks."
  (when (lispm-acp-client-p client)
    (setf (lispm-acp-client-active-prompt-id client) nil)
    (lispm-acp--set-state client 'closed)
    (lispm-acp--fail-pending client "ACP client stopped")
    (when-let* ((proc (lispm-acp-client-process client)))
      (when (and (processp proc) (process-live-p proc))
        (delete-process proc)))
    (when-let* ((stderr (lispm-acp-client-stderr-buffer client)))
      (when (buffer-live-p stderr)
        (kill-buffer stderr)))))

(provide 'lispm-acp)
;;; lispm-acp.el ends here
