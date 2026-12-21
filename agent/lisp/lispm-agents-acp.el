;;; lispm-agents-acp.el --- ACP backend for external coding agents -*- lexical-binding: t; -*-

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

;; Integrates Agent Client Protocol (ACP) agents into `lispm-agents-define',
;; `lispm-agents-mcp', `lispm-agents-bridge', and `lispm-job'.
;;
;; Key runtime properties:
;;
;;   - `lispm-agents-acp-deliver' sends `session/prompt' immediately when
;;     ready or queues prompts in a FIFO buffer queue while starting/busy;
;;   - `lispm-agents-acp-answer' collects streamed `agent_message_chunk'
;;     text in a bounded `lispm-chunk-collector' and invokes its callback
;;     once `session/prompt' settles;
;;   - in-flight prompts register with `lispm-job' so unified cancellation
;;     (`lispm-job-cancel-owner' / `lispm-job-cancel-all') sends `session/cancel';
;;   - `session/request_permission' is non-blocking by default: requests queue
;;     in `pending-permissions', mark buffer status `(:state blocked :kind permission)'
;;     via `lispm-agents-status-functions', and resolve with `C-c C-a' / `C-c C-d';
;;   - streamed text inserts coalesce on `lispm-agents-acp-render-interval'
;;     to avoid per-token redraw pressure under concurrent agents;
;;   - `fs/read_text_file' and `fs/write_text_file' enforce the session's
;;     working directory boundary via `lispm-agents-context-visible-p'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-acp)
(require 'lispm-agents-context)
(require 'lispm-core)
(require 'lispm-job)
(require 'lispm-agents-core)
(require 'lispm-agents-terminals)
(require 'lispm-agents)
(require 'lispm-agents-mcp)

;;;; Configuration

(defvar lispm-agents-acp-permission-function nil
  "Optional function deciding ACP `session/request_permission' requests.
Called with `(BUFFER PARAMS)'.  May return an explicit `optionId' string,
non-nil to approve using the default allow option, or nil to reject.
When nil, permission requests enqueue asynchronously and resolve via
`lispm-agents-acp-approve' or `lispm-agents-acp-deny'.")

(defvar lispm-agents-acp-render-interval 0.025
  "Seconds to coalesce streamed ACP text chunks before inserting into buffer.
When nil or non-positive, chunks are inserted immediately.")

(defvar lispm-agents-acp-max-reply-bytes (* 2 1024 1024)
  "Maximum characters retained by `lispm-chunk-collector' per ACP turn reply.")

(defvar lispm-agents-acp-prompt-timeout nil
  "Optional timeout in seconds for ACP `session/prompt' requests.")

(defvar lispm-agents-acp--configs (make-hash-table :test #'eq)
  "Registered ACP agent configurations keyed by agent symbol.")

(defvar lispm-agents-acp--records (make-hash-table :test #'equal)
  "Known ACP session records keyed by `(AGENT . SESSION-ID)'.")

;;;; Per-session MCP server

(cl-defstruct (lispm-agents-acp-mcp (:include lispm-agents-mcp)
                                    (:constructor lispm-agents-acp-mcp--make))
  "Local HTTP MCP server bound to one ACP agent session buffer.")

(defun lispm-agents-acp--mcp-url (server)
  "Return the loopback MCP endpoint URL for SERVER."
  (format "http://127.0.0.1:%d/mcp" (lispm-agents-mcp-port server)))

;;;; Session state

(cl-defstruct (lispm-agents-acp-session (:constructor lispm-agents-acp-session--make))
  "Buffer-local runtime state for one live ACP agent session."
  agent
  config
  directory
  client
  mcp-server
  (queue nil)
  (reply-collector nil)
  (active-callback nil)
  (active-job nil)
  (pending-permissions nil)
  (pending-render nil)
  (render-timer nil)
  (pending-calls nil)
  (recent-calls nil)
  (turn-count 0)
  (turn-time nil)
  (turn-ended t))

(defvar-local lispm-agents-acp--session nil
  "The `lispm-agents-acp-session' struct for the current ACP buffer.")
(put 'lispm-agents-acp--session 'permanent-local t)

;;;; Semantic predicates & status

(defun lispm-agents-acp-buffer-p (buffer &optional agent)
  "Return non-nil when BUFFER is a live ACP session buffer.
When AGENT is non-nil, require that BUFFER belongs to AGENT."
  (and (buffer-live-p buffer)
       (when-let* ((sess (buffer-local-value 'lispm-agents-acp--session buffer)))
         (and (lispm-agents-acp-session-p sess)
              (or (null agent)
                  (eq (lispm-agents-acp-session-agent sess) agent))))))

(defun lispm-agents-acp-ready-p (buffer)
  "Return non-nil when the ACP agent in BUFFER is ready for a prompt."
  (and (lispm-agents-acp-buffer-p buffer)
       (let ((sess (buffer-local-value 'lispm-agents-acp--session buffer)))
         (lispm-acp-ready-p (lispm-agents-acp-session-client sess)))))

(defun lispm-agents-acp-pending-permissions (buffer)
  "Return the list of pending ACP permission plists for BUFFER."
  (when (lispm-agents-acp-buffer-p buffer)
    (copy-sequence
     (lispm-agents-acp-session-pending-permissions
      (buffer-local-value 'lispm-agents-acp--session buffer)))))

(defun lispm-agents-acp-buffer-status (buffer)
  "Return status plist for ACP BUFFER, or nil if BUFFER is not an ACP session.
Registered on `lispm-agents-status-functions'."
  (when (lispm-agents-acp-buffer-p buffer)
    (let* ((sess (buffer-local-value 'lispm-agents-acp--session buffer))
           (client (lispm-agents-acp-session-client sess)))
      (cond
       ((not (lispm-acp-live-p client)) nil)
       ((lispm-agents-acp-session-pending-permissions sess)
        '(:state blocked :kind permission))
       ((memq (lispm-acp-client-state client) '(starting busy))
        '(:state working))
       ((eq (lispm-acp-client-state client) 'ready)
        '(:state idle))))))

(add-hook 'lispm-agents-status-functions #'lispm-agents-acp-buffer-status)

;;;; Coalesced buffer rendering

(defun lispm-agents-acp--flush-render (buffer)
  "Flush queued text segments into ACP BUFFER in a single edit."
  (when (lispm-agents-acp-buffer-p buffer)
    (let ((sess (buffer-local-value 'lispm-agents-acp--session buffer)))
      (when-let* ((timer (lispm-agents-acp-session-render-timer sess)))
        (cancel-timer timer)
        (setf (lispm-agents-acp-session-render-timer sess) nil))
      (when-let* ((items (nreverse (lispm-agents-acp-session-pending-render sess))))
        (setf (lispm-agents-acp-session-pending-render sess) nil)
        (with-current-buffer buffer
          (let ((inhibit-read-only t)
                (at-end (= (point) (point-max))))
            (save-excursion
              (goto-char (point-max))
              (dolist (item items)
                (let ((start (point))
                      (text (car item))
                      (face (cdr item)))
                  (insert text)
                  (when face
                    (add-text-properties start (point) (list 'face face))))))
            (when at-end
              (goto-char (point-max)))))))))

(defun lispm-agents-acp--append (buffer text &optional face immediate)
  "Enqueue TEXT for ACP BUFFER with optional FACE.
When IMMEDIATE is non-nil or `lispm-agents-acp-render-interval' is nil,
flush immediately."
  (when (and (lispm-agents-acp-buffer-p buffer)
             (stringp text) (not (string-empty-p text)))
    (let ((sess (buffer-local-value 'lispm-agents-acp--session buffer)))
      (push (cons text face) (lispm-agents-acp-session-pending-render sess))
      (if (or immediate
              (not (and (numberp lispm-agents-acp-render-interval)
                        (> lispm-agents-acp-render-interval 0))))
          (lispm-agents-acp--flush-render buffer)
        (unless (lispm-agents-acp-session-render-timer sess)
          (setf (lispm-agents-acp-session-render-timer sess)
                (run-at-time lispm-agents-acp-render-interval nil
                             #'lispm-agents-acp--flush-render buffer)))))))

(defun lispm-agents-acp--append-line (buffer text &optional face immediate)
  "Append TEXT followed by a newline to ACP BUFFER with FACE and IMMEDIATE."
  (lispm-agents-acp--append buffer (concat text "\n") face immediate))

;;;; Work tracking & update handling

(defun lispm-agents-acp--record-tool-call (sess event)
  "Update SESS pending/recent tool call lists from ACP EVENT."
  (let* ((id (plist-get event :tool-call-id))
         (title (or (plist-get event :title) (plist-get event :tool-kind) "tool"))
         (status-str (or (plist-get event :status) "in_progress"))
         (done-p (member status-str '("completed" "failed" "cancelled")))
         (status (if done-p (intern status-str) 'running))
         (existing (seq-find (lambda (c) (equal (plist-get c :id) id))
                             (lispm-agents-acp-session-pending-calls sess)))
         (entry (list :id id
                      :name title
                      :input-summary (when-let* ((raw (plist-get event :raw-input)))
                                       (truncate-string-to-width
                                        (format "%s" raw) 120 nil nil "..."))
                      :status status)))
    (if done-p
        (progn
          (setf (lispm-agents-acp-session-pending-calls sess)
                (seq-remove (lambda (c) (equal (plist-get c :id) id))
                            (lispm-agents-acp-session-pending-calls sess)))
          (setf (lispm-agents-acp-session-recent-calls sess)
                (seq-take (cons entry (lispm-agents-acp-session-recent-calls sess)) 20)))
      (if existing
          (progn
            (setf (plist-get existing :name) title)
            (setf (plist-get existing :status) status))
        (setf (lispm-agents-acp-session-pending-calls sess)
              (append (lispm-agents-acp-session-pending-calls sess) (list entry)))))))

(defun lispm-agents-acp--handle-update (buffer _client event)
  "Handle normalized ACP update EVENT for BUFFER."
  (when (lispm-agents-acp-buffer-p buffer)
    (let ((sess (buffer-local-value 'lispm-agents-acp--session buffer)))
      (pcase (plist-get event :kind)
        ('agent_message_chunk
         (let ((text (or (plist-get event :text) "")))
           (when-let* ((collector (lispm-agents-acp-session-reply-collector sess)))
             (lispm-chunk-collector-push collector text))
           (lispm-agents-acp--append buffer text)))
        ('agent_thought_chunk
         (let ((text (or (plist-get event :text) "")))
           (lispm-agents-acp--append buffer text 'shadow)))
        ((or 'tool_call 'tool_call_update)
         (lispm-agents-acp--record-tool-call sess event)
         (lispm-agents-acp--append-line
          buffer
          (format "[tool %s: %s]"
                  (or (plist-get event :status) "running")
                  (or (plist-get event :title) (plist-get event :tool-call-id) "call"))
          'font-lock-comment-face)
         (lispm-emit-change buffer '(calls)))
        (_ nil)))))

;;;; Asynchronous permission & scoped filesystem callbacks

(defun lispm-agents-acp--permission-outcome (options decision)
  "Convert DECISION against OPTIONS into an ACP permission outcome alist."
  (let ((option-id (cond
                    ((stringp decision) decision)
                    (decision (lispm-acp-permission-option-id options t))
                    (t (lispm-acp-permission-option-id options nil)))))
    (if option-id
        `((outcome . "selected") (optionId . ,option-id))
      '((outcome . "cancelled")))))

(defun lispm-agents-acp--handle-permission (buffer _client params respond)
  "Handle ACP `session/request_permission' PARAMS for BUFFER via RESPOND.
Never blocks the process filter with a modal dialog; queues asynchronously
unless `lispm-agents-acp-permission-function' decides immediately."
  (when (lispm-agents-acp-buffer-p buffer)
    (let* ((sess (buffer-local-value 'lispm-agents-acp--session buffer))
           (options (plist-get params :options))
           (tool-call (plist-get params :toolCall))
           (title (or (plist-get tool-call :title)
                      (plist-get tool-call :kind)
                      "ACP tool action")))
      (if lispm-agents-acp-permission-function
          (let ((decision (funcall lispm-agents-acp-permission-function buffer params)))
            (funcall respond (lispm-agents-acp--permission-outcome options decision)))
        (let ((entry (list :id (or (plist-get tool-call :toolCallId) (lispm-agents-uuid))
                           :title title
                           :kind (plist-get tool-call :kind)
                           :raw-input (plist-get tool-call :rawInput)
                           :options options
                           :respond respond)))
          (setf (lispm-agents-acp-session-pending-permissions sess)
                (append (lispm-agents-acp-session-pending-permissions sess) (list entry)))
          (lispm-agents-acp--append-line
           buffer
           (format "[permission pending: %s (C-c C-a approve / C-c C-d deny)]" title)
           'warning t)
          (lispm-emit-change buffer '(status)))))))

(defun lispm-agents-acp-resolve-permission (buffer allow-p &optional option-id)
  "Resolve the oldest pending ACP permission request in BUFFER.
ALLOW-P approves when non-nil and rejects otherwise; explicit OPTION-ID
overrides the selected ACP option id.  Return non-nil if a request existed."
  (when (lispm-agents-acp-buffer-p buffer)
    (let* ((sess (buffer-local-value 'lispm-agents-acp--session buffer))
           (entry (pop (lispm-agents-acp-session-pending-permissions sess))))
      (when entry
        (let ((outcome (lispm-agents-acp--permission-outcome
                        (plist-get entry :options)
                        (or option-id allow-p))))
          (lispm-agents-acp--append-line
           buffer
           (format "[permission %s: %s]"
                   (if allow-p "approved" "denied")
                   (plist-get entry :title))
           'font-lock-comment-face t)
          (funcall (plist-get entry :respond) outcome)
          (lispm-emit-change buffer '(status))
          t)))))

(defun lispm-agents-acp-approve ()
  "Approve the oldest pending ACP permission request in the current buffer."
  (interactive)
  (unless (lispm-agents-acp-resolve-permission (current-buffer) t)
    (message "No pending ACP permission request")))

(defun lispm-agents-acp-deny ()
  "Deny the oldest pending ACP permission request in the current buffer."
  (interactive)
  (unless (lispm-agents-acp-resolve-permission (current-buffer) nil)
    (message "No pending ACP permission request")))

(defun lispm-agents-acp--resolve-scoped-path (directory raw-path)
  "Resolve RAW-PATH against DIRECTORY and verify it lies inside DIRECTORY."
  (let ((expanded (expand-file-name raw-path directory)))
    (unless (lispm-agents-context-visible-p directory expanded)
      (error "Path is outside session directory: %s" raw-path))
    expanded))

(defun lispm-agents-acp--slice-lines (content start-line limit)
  "Slice string CONTENT from 1-based START-LINE for at most LIMIT lines."
  (if (and (null start-line) (null limit))
      content
    (let* ((lines (split-string content "\n"))
           (offset (max 0 (1- (or start-line 1))))
           (tail (nthcdr offset lines))
           (sliced (if limit (seq-take tail (max 0 limit)) tail)))
      (string-join sliced "\n"))))

(defun lispm-agents-acp--handle-fs-read (directory _client params)
  "Handle ACP `fs/read_text_file' PARAMS bounded to DIRECTORY."
  (let* ((raw-path (or (plist-get params :path)
                       (error "Missing path in fs/read_text_file")))
         (file (lispm-agents-acp--resolve-scoped-path directory raw-path))
         (line (plist-get params :line))
         (limit (plist-get params :limit))
         (buf (find-buffer-visiting file))
         (content (if (buffer-live-p buf)
                      (with-current-buffer buf
                        (save-restriction
                          (widen)
                          (buffer-substring-no-properties (point-min) (point-max))))
                    (with-temp-buffer
                      (insert-file-contents file)
                      (buffer-string)))))
    `((content . ,(lispm-agents-acp--slice-lines content line limit)))))

(defun lispm-agents-acp--handle-fs-write (directory _client params)
  "Handle ACP `fs/write_text_file' PARAMS bounded to DIRECTORY."
  (let* ((raw-path (or (plist-get params :path)
                       (error "Missing path in fs/write_text_file")))
         (content (or (plist-get params :content) ""))
         (file (lispm-agents-acp--resolve-scoped-path directory raw-path))
         (coding-system-for-write 'utf-8-unix))
    (make-directory (file-name-directory file) t)
    (write-region content nil file nil 'silent)
    (when-let* ((buf (find-buffer-visiting file)))
      (when (and (buffer-live-p buf) (not (buffer-modified-p buf)))
        (with-current-buffer buf
          (revert-buffer :ignore-auto :noconfirm :preserve-modes))))
    (make-hash-table)))

;;;; Deterministic prompt delivery, FIFO queue, & lispm-job integration

(defun lispm-agents-acp--finish-active-job (sess)
  "Mark SESS's active `lispm-job' finished if one is registered."
  (when-let* ((job (lispm-agents-acp-session-active-job sess)))
    (setf (lispm-agents-acp-session-active-job sess) nil)
    (lispm-job-finish job)))

(defun lispm-agents-acp--send-now (buffer sess text callback)
  "Dispatch TEXT immediately on SESS in BUFFER and settle CALLBACK on finish."
  (let ((client (lispm-agents-acp-session-client sess)))
    (lispm-agents-acp--finish-active-job sess)
    (setf (lispm-agents-acp-session-reply-collector sess)
          (lispm-chunk-collector-create lispm-agents-acp-max-reply-bytes)
          (lispm-agents-acp-session-active-callback sess) callback
          (lispm-agents-acp-session-pending-calls sess) nil
          (lispm-agents-acp-session-turn-count sess)
          (1+ (lispm-agents-acp-session-turn-count sess))
          (lispm-agents-acp-session-turn-time sess) (float-time)
          (lispm-agents-acp-session-turn-ended sess) nil
          (lispm-agents-acp-session-active-job sess)
          (lispm-job-register buffer 'acp-prompt
                              (lambda () (lispm-acp-cancel client))
                              (list :agent (lispm-agents-acp-session-agent sess))))
    (lispm-agents-acp--append-line buffer (format "\n> %s\n" text) 'bold t)
    (lispm-emit-change buffer '(turn status))
    (lispm-acp-prompt
     client
     text
     (lambda (_result)
       (lispm-agents-acp--finish-turn buffer nil))
     (lambda (err)
       (lispm-agents-acp--finish-turn
        buffer (format "ACP prompt error: %s"
                       (or (plist-get err :message) err))))
     lispm-agents-acp-prompt-timeout)))

(defun lispm-agents-acp--finish-turn (buffer error-text)
  "Finalize the active turn in BUFFER, settle callback, and drain queue.
When ERROR-TEXT is non-nil, report it instead of streamed chunks."
  (when (lispm-agents-acp-buffer-p buffer)
    (lispm-agents-acp--flush-render buffer)
    (let* ((sess (buffer-local-value 'lispm-agents-acp--session buffer))
           (collector (lispm-agents-acp-session-reply-collector sess))
           (reply (or error-text
                      (if collector (lispm-chunk-collector-string collector) "")))
           (cb (lispm-agents-acp-session-active-callback sess)))
      (lispm-agents-acp--finish-active-job sess)
      (setf (lispm-agents-acp-session-reply-collector sess) nil
            (lispm-agents-acp-session-active-callback sess) nil
            (lispm-agents-acp-session-pending-calls sess) nil
            (lispm-agents-acp-session-turn-time sess) (float-time)
            (lispm-agents-acp-session-turn-ended sess) t)
      (when error-text
        (lispm-agents-acp--append-line buffer (format "\n[%s]" error-text) 'error t))
      (lispm-agents-acp--append buffer "\n" nil t)
      (lispm-emit-change buffer '(turn status calls))
      (when cb
        (with-demoted-errors "lispm-agents-acp answer callback: %S"
          (funcall cb reply)))
      (lispm-agents-acp--drain-queue buffer))))

(defun lispm-agents-acp--drain-queue (buffer)
  "Send the next queued prompt in BUFFER when its ACP client is ready."
  (when (lispm-agents-acp-ready-p buffer)
    (let ((sess (buffer-local-value 'lispm-agents-acp--session buffer)))
      (when-let* ((next (pop (lispm-agents-acp-session-queue sess))))
        (lispm-agents-acp--send-now buffer sess
                                    (plist-get next :text)
                                    (plist-get next :callback))))))

(defun lispm-agents-acp-deliver (buffer text &optional callback)
  "Deliver TEXT to the ACP agent in BUFFER.
Send immediately if the ACP session is ready and return non-nil;
otherwise enqueue in FIFO order and return nil.  When CALLBACK is
non-nil, call it with the agent's final reply text once the turn ends."
  (unless (lispm-agents-acp-buffer-p buffer)
    (error "Not a live ACP agent buffer: %s" buffer))
  (let* ((sess (buffer-local-value 'lispm-agents-acp--session buffer))
         (client (lispm-agents-acp-session-client sess)))
    (unless (lispm-acp-live-p client)
      (error "ACP session has ended"))
    (if (lispm-acp-ready-p client)
        (progn
          (lispm-agents-acp--send-now buffer sess text callback)
          t)
      (setf (lispm-agents-acp-session-queue sess)
            (append (lispm-agents-acp-session-queue sess)
                    (list (list :text text :callback callback))))
      nil)))

(defun lispm-agents-acp-answer (buffer text callback)
  "Deliver TEXT to ACP BUFFER and invoke CALLBACK with its final reply."
  (lispm-agents-acp-deliver buffer text callback))

(defun lispm-agents-acp-work-details (buffer)
  "Return the live work plist for ACP BUFFER without touching disk."
  (when (lispm-agents-acp-buffer-p buffer)
    (let ((sess (buffer-local-value 'lispm-agents-acp--session buffer)))
      (list :turn (format "acp-%d" (lispm-agents-acp-session-turn-count sess))
            :turn-time (lispm-agents-acp-session-turn-time sess)
            :time (or (lispm-agents-acp-session-turn-time sess) (float-time))
            :turn-ended (lispm-agents-acp-session-turn-ended sess)
            :pending-calls (copy-sequence (lispm-agents-acp-session-pending-calls sess))
            :recent-calls (copy-sequence (lispm-agents-acp-session-recent-calls sess))
            :files nil))))

;;;; Interactive mode & commands

(defvar-keymap lispm-agents-acp-mode-map
  :doc "Keymap for `lispm-agents-acp-mode'."
  "RET" #'lispm-agents-acp-prompt-interactive
  "i" #'lispm-agents-acp-prompt-interactive
  "C-c C-a" #'lispm-agents-acp-approve
  "C-c C-d" #'lispm-agents-acp-deny
  "C-c C-c" #'lispm-agents-acp-cancel-current
  "q" #'quit-window)

(define-derived-mode lispm-agents-acp-mode special-mode "LispM-ACP"
  "Major mode for interacting with an ACP coding agent inside Emacs."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t))

(defun lispm-agents-acp-prompt-interactive (text)
  "Prompt the user for TEXT and deliver it to the current ACP buffer."
  (interactive "sPrompt: ")
  (unless (string-blank-p text)
    (lispm-agents-acp-deliver (current-buffer) text)))

(defun lispm-agents-acp-cancel-current ()
  "Cancel the active ACP turn in the current buffer."
  (interactive)
  (when (lispm-agents-acp-buffer-p (current-buffer))
    (let ((sess lispm-agents-acp--session))
      (if-let* ((job (lispm-agents-acp-session-active-job sess)))
          (progn
            (setf (lispm-agents-acp-session-active-job sess) nil)
            (lispm-job-cancel job))
        (lispm-acp-cancel (lispm-agents-acp-session-client sess)))
      (lispm-agents-acp--append-line (current-buffer) "[cancelled]" 'warning t))))

;;;; Session lifecycle

(defun lispm-agents-acp--record-session (agent id cwd title started)
  "Store or update the ACP session record for AGENT and ID.
CWD, TITLE, and STARTED populate the session plist."
  (when id
    (let ((record (list :agent agent
                        :id id
                        :cwd cwd
                        :title title
                        :started started
                        :time (float-time)
                        :file nil)))
      (puthash (cons agent id) record lispm-agents-acp--records)
      record)))

(defun lispm-agents-acp--sessions (agent)
  "Return recorded ACP sessions for AGENT, newest first."
  (let (result)
    (maphash (lambda (key record)
               (when (eq (car key) agent)
                 (push record result)))
             lispm-agents-acp--records)
    (sort result (lambda (a b)
                   (> (or (plist-get a :time) 0)
                      (or (plist-get b :time) 0))))))

(defun lispm-agents-acp--cleanup-buffer ()
  "Stop the ACP client, timers, jobs, and context servers on buffer kill."
  (let ((buf (current-buffer)))
    (when-let* ((sess lispm-agents-acp--session))
      (when-let* ((timer (lispm-agents-acp-session-render-timer sess)))
        (cancel-timer timer)
        (setf (lispm-agents-acp-session-render-timer sess) nil))
      (setf (lispm-agents-acp-session-pending-permissions sess) nil)
      (lispm-agents-acp--finish-active-job sess)
      (setq lispm-agents-acp--session nil)
      (lispm-acp-stop (lispm-agents-acp-session-client sess)))
    (lispm-agents-context-release buf)))

(defun lispm-agents-acp--on-exit (buffer _client event)
  "Handle ACP transport exit EVENT for BUFFER."
  (when (buffer-live-p buffer)
    (when-let* ((sess (buffer-local-value 'lispm-agents-acp--session buffer)))
      (lispm-agents-acp--flush-render buffer)
      (setf (lispm-agents-acp-session-pending-permissions sess) nil)
      (lispm-agents-acp--finish-active-job sess))
    (lispm-agents-acp--append-line
     buffer (format "\n[ACP process exited: %s]" (string-trim event)) 'warning t)
    (lispm-agents-context-release buffer)
    (lispm-emit-change buffer '(agents status))))

(defun lispm-agents-acp--handshake (buffer sess mcp-specs started resume-session-id)
  "Perform ACP `initialize' and session creation for SESS in BUFFER.
Pass MCP-SPECS on `session/new' or `session/load' (when RESUME-SESSION-ID
is non-nil) and record STARTED on the session entry."
  (let* ((client (lispm-agents-acp-session-client sess))
         (agent (lispm-agents-acp-session-agent sess))
         (dir (lispm-agents-acp-session-directory sess))
         (name (or (plist-get (lispm-agents-acp-session-config sess) :name)
                   (symbol-name agent)))
         (on-ready
          (lambda (res)
            (when (buffer-live-p buffer)
              (let ((sid (or (plist-get res :sessionId) resume-session-id)))
                (with-current-buffer buffer
                  (setq lispm-agents-buffer-session-id sid))
                (lispm-agents-acp--record-session
                 agent sid dir
                 (format "%s · %s" name
                         (file-name-nondirectory (directory-file-name dir)))
                 started)
                (lispm-emit-change buffer '(agents key status))
                (lispm-agents-acp--drain-queue buffer)))))
         (on-err
          (lambda (err)
            (lispm-agents-acp--append-line
             buffer
             (format "[ACP session error: %s]" (or (plist-get err :message) err))
             'error t))))
    (lispm-acp-initialize
     client
     (lambda (_init)
       (when (buffer-live-p buffer)
         (if resume-session-id
             (lispm-acp-session-load client resume-session-id dir mcp-specs on-ready on-err)
           (lispm-acp-session-new client dir mcp-specs on-ready on-err))))
     (lambda (err)
       (lispm-agents-acp--append-line
        buffer
        (format "[ACP initialize error: %s]" (or (plist-get err :message) err))
        'error t)))))

(defun lispm-agents-acp-start (agent directory &optional resume-session-id transport)
  "Start an ACP session for AGENT in DIRECTORY; return its buffer.
When RESUME-SESSION-ID is non-nil, call `session/load' instead of
`session/new'.  Optional TRANSPORT overrides the agent's default transport."
  (let* ((config (or (gethash agent lispm-agents-acp--configs)
                     (error "Unknown ACP agent: %s" agent)))
         (dir (file-name-as-directory (expand-file-name directory)))
         (use-mcp (if (plist-member config :mcp) (plist-get config :mcp) t))
         (use-fs (if (plist-member config :fs) (plist-get config :fs) t))
         (name (or (plist-get config :name) (symbol-name agent)))
         (buffer (generate-new-buffer
                  (format "*%s:%s*" agent
                          (file-name-nondirectory (directory-file-name dir)))))
         (started (float-time))
         (mcp-server (when use-mcp
                       (lispm-agents-mcp-start
                        (format "lispm-acp-mcp:%s" agent)
                        #'lispm-agents-acp-mcp--make dir)))
         (mcp-specs (when mcp-server
                      (list (lispm-acp-mcp-server-spec
                             "emacs"
                             (lispm-agents-acp--mcp-url mcp-server)
                             (lispm-agents-mcp-token mcp-server)))))
         (env (when mcp-server
                (list (lispm-agents-mcp-bypass-proxy "NO_PROXY")
                      (lispm-agents-mcp-bypass-proxy "no_proxy"))))
         (client (lispm-acp-start
                  (plist-get config :program)
                  :args (plist-get config :args)
                  :directory dir
                  :buffer buffer
                  :environment env
                  :transport (or transport (plist-get config :transport))
                  :on-update (lambda (c ev) (lispm-agents-acp--handle-update buffer c ev))
                  :on-permission (lambda (c p r)
                                   (lispm-agents-acp--handle-permission buffer c p r))
                  :on-fs-read (when use-fs
                                (lambda (c p) (lispm-agents-acp--handle-fs-read dir c p)))
                  :on-fs-write (when use-fs
                                 (lambda (c p) (lispm-agents-acp--handle-fs-write dir c p)))
                  :on-state-change (lambda (_c _old _new)
                                     (when (buffer-live-p buffer)
                                       (lispm-emit-change buffer '(status))))
                  :on-exit (lambda (c ev) (lispm-agents-acp--on-exit buffer c ev))))
         (sess (lispm-agents-acp-session--make
                :agent agent :config config :directory dir
                :client client :mcp-server mcp-server)))
    (with-current-buffer buffer
      (lispm-agents-acp-mode)
      (setq default-directory dir
            lispm-agents-buffer-agent agent
            lispm-agents-buffer-session-id resume-session-id
            lispm-agents-buffer-launched started
            lispm-agents-acp--session sess)
      (add-hook 'kill-buffer-hook #'lispm-agents-acp--cleanup-buffer nil t)
      (lispm-agents-acp--append-line
       buffer (format "[%s · %s]" name (abbreviate-file-name dir)) 'bold t))
    (lispm-agents-context-bind (or mcp-server (lispm-agents-context-presence-make))
                               buffer)
    (lispm-agents-acp--handshake buffer sess mcp-specs started resume-session-id)
    (lispm-emit-change buffer '(agents))
    buffer))

;;;; Agent registration API

(cl-defun lispm-agents-acp-define (agent &key name program args key icon text-icon
                                         built-in command transport (mcp t) (fs t))
  "Register AGENT as an ACP-backed coding agent with `lispm-agents-define'.
NAME is its display name; PROGRAM and ARGS launch the ACP server.  KEY,
ICON, TEXT-ICON, BUILT-IN, and COMMAND pass through to `lispm-agents-define'.
Optional TRANSPORT supplies a custom `lispm-acp-transport' or factory.
While PROGRAM is not on PATH, AGENT is unavailable.  When MCP is non-nil,
attach a per-session HTTP MCP server via `session/new'.  When FS is non-nil,
serve scoped `fs/read_text_file' and `fs/write_text_file' callbacks."
  (let* ((display-name (or name (capitalize (symbol-name agent))))
         (cmd (or command (intern (format "lispm-agents-%s-new" agent))))
         (config (list :name display-name :program program :args args
                       :transport transport :mcp mcp :fs fs)))
    (puthash agent config lispm-agents-acp--configs)
    (unless (fboundp cmd)
      (fset cmd
            (lambda (&optional directory)
              (interactive)
              (lispm-agents-new agent directory))))
    (apply #'lispm-agents-define
           agent
           :name display-name
           :program program
           :command cmd
           :sessions (lambda () (lispm-agents-acp--sessions agent))
           :rename (lambda (session title)
                     (when-let* ((rec (gethash (cons agent (plist-get session :id))
                                               lispm-agents-acp--records)))
                       (plist-put rec :title title)))
           :new (lambda (directory) (lispm-agents-acp-start agent directory))
           :resume (lambda (session)
                     (lispm-agents-acp-start agent
                                             (plist-get session :cwd)
                                             (plist-get session :id)))
           :buffer-p (lambda (buffer) (lispm-agents-acp-buffer-p buffer agent))
           :send (lambda (buffer text)
                   (lispm-agents-acp-deliver buffer text))
           :submit (lambda (buffer text)
                     (lispm-agents-acp-deliver buffer text))
           :ready #'lispm-agents-acp-ready-p
           :deliver (lambda (buffer text)
                      (lispm-agents-acp-deliver buffer text))
           :answer #'lispm-agents-acp-answer
           :work-details #'lispm-agents-acp-work-details
           (append (when key (list :key key))
                   (when icon (list :icon icon))
                   (when text-icon (list :text-icon text-icon))
                   (when built-in (list :built-in built-in))))))

;;;; Built-in ACP adapter registrations (hidden unless on PATH)

(lispm-agents-acp-define 'codex-acp
                         :name "Codex (ACP)"
                         :program "codex-acp"
                         :text-icon "X")

(provide 'lispm-agents-acp)
;;; lispm-agents-acp.el ends here
