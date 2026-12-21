;;; lispm-acp-test.el --- Tests for ACP client and multi-agent backend -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Unit and end-to-end ERT tests for `lispm-acp.el' and `lispm-agents-acp.el'
;; using `test/fake_acp_server.py' over stdio pipes.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-acp)
(require 'lispm-agents-acp)
(require 'lispm-agents-bridge)

(defconst lispm-acp-test--server
  (expand-file-name "fake_acp_server.py"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Path to the deterministic Python fake ACP server.")

(defun lispm-acp-test--wait (pred &optional timeout)
  "Poll process output until PRED returns non-nil or TIMEOUT seconds pass."
  (let ((deadline (+ (float-time) (or timeout 5.0))))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall pred)))

;;;; Pure protocol & framing tests

(ert-deftest lispm-acp-test-extract-frames-handles-partial-and-crlf ()
  "NDJSON framing handles arbitrary chunk boundaries, CRLF, and blank lines."
  (pcase-let* ((`(,f1 . ,r1) (lispm-acp-extract-frames "" "{\"a\":1}\r\n\n{\"b\":"))
               (`(,f2 . ,r2) (lispm-acp-extract-frames r1 "2}\n{\"c\":3}\n")))
    (should (equal f1 '("{\"a\":1}")))
    (should (equal r1 "{\"b\":"))
    (should (equal f2 '("{\"b\":2}" "{\"c\":3}")))
    (should (equal r2 ""))))

(ert-deftest lispm-acp-test-parse-update-normalizes-events ()
  "ACP session/update payloads normalize into structured event plists."
  (let ((msg (lispm-acp-parse-update
              '(:sessionId "s1"
                :update (:sessionUpdate "agent_message_chunk"
                         :content (:type "text" :text "hello")))))
        (tool (lispm-acp-parse-update
               '(:sessionId "s1"
                 :update (:sessionUpdate "tool_call"
                          :toolCallId "tc1"
                          :title "Read file"
                          :status "in_progress")))))
    (should (eq (plist-get msg :kind) 'agent_message_chunk))
    (should (equal (plist-get msg :text) "hello"))
    (should (eq (plist-get tool :kind) 'tool_call))
    (should (equal (plist-get tool :tool-call-id) "tc1"))
    (should (equal (plist-get tool :status) "in_progress"))))

(ert-deftest lispm-acp-test-permission-option-selection ()
  "Permission option picker selects allow_once/reject_once accurately."
  (let ((opts '((:optionId "opt-a" :kind "allow_once")
                (:optionId "opt-r" :kind "reject_once"))))
    (should (equal (lispm-acp-permission-option-id opts t) "opt-a"))
    (should (equal (lispm-acp-permission-option-id opts nil) "opt-r"))))

(ert-deftest lispm-acp-test-mcp-server-spec ()
  "HTTP MCP server spec encodes URL and Bearer Authorization header."
  (let* ((spec (lispm-acp-mcp-server-spec "emacs" "http://127.0.0.1:9999/mcp" "tok-1"))
         (json-str (json-serialize spec))
         (parsed (json-parse-string json-str :object-type 'plist :array-type 'list)))
    (should (equal (plist-get parsed :type) "http"))
    (should (equal (plist-get parsed :name) "emacs"))
    (should (equal (plist-get parsed :url) "http://127.0.0.1:9999/mcp"))
    (should (equal (plist-get (car (plist-get parsed :headers)) :value) "Bearer tok-1"))))

;;;; End-to-end ACP backend & multi-agent bridge tests

(ert-deftest lispm-acp-test-e2e-stream-queue-and-work-details ()
  "ACP backend handshakes, streams updates, queues busy prompts, and tracks work."
  (let* ((dir (make-temp-file "lispm-acp-test-" t))
         (lispm-agents-defined (copy-sequence lispm-agents-defined))
         (replies nil)
         buf)
    (unwind-protect
        (progn
          (lispm-agents-acp-define 'test-acp
                                   :name "Test ACP"
                                   :program "python3"
                                   :args (list lispm-acp-test--server)
                                   :mcp t)
          (setq buf (lispm-agents-acp-start 'test-acp dir))
          ;; Enqueue a prompt while still starting; it should auto-drain once ready.
          (should-not (lispm-agents-acp-answer
                       buf "first" (lambda (r) (push r replies))))
          (should (lispm-acp-test--wait (lambda () (= (length replies) 1))))
          (should (equal (car replies) "echo:first"))
          (should (lispm-agents-acp-ready-p buf))
          ;; Verify MCP server was passed via session/new mcpServers.
          (should (lispm-agents-acp-answer
                   buf "MCP_INFO" (lambda (r) (push r replies))))
          (should (lispm-acp-test--wait (lambda () (= (length replies) 2))))
          (let ((info (json-parse-string (car replies) :object-type 'plist :array-type 'list)))
            (should (member "emacs" (plist-get info :names)))
            (should (string-prefix-p "http://127.0.0.1:" (car (plist-get info :urls)))))
          ;; Verify work-details reflects completed tool call and turn-ended.
          (let ((work (lispm-agents-acp-work-details buf)))
            (should (plist-get work :turn-ended))
            (should (null (plist-get work :pending-calls)))
            (should (seq-some (lambda (c) (equal (plist-get c :id) "tc-1"))
                              (plist-get work :recent-calls)))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (delete-directory dir t))))

(ert-deftest lispm-acp-test-e2e-permissions-and-scoped-fs ()
  "ACP backend enforces permission decisions and directory-scoped fs callbacks."
  (let* ((dir (make-temp-file "lispm-acp-fs-" t))
         (outside (make-temp-file "lispm-acp-outside-"))
         (inside (expand-file-name "hello.txt" dir))
         (lispm-agents-defined (copy-sequence lispm-agents-defined))
         (reply nil)
         buf file-buf)
    (unwind-protect
        (progn
          (with-temp-file inside (insert "disk-value"))
          (with-temp-file outside (insert "secret"))
          (setq file-buf (find-file-noselect inside))
          (with-current-buffer file-buf
            (erase-buffer)
            (insert "unsaved-buffer-value"))
          (lispm-agents-acp-define 'test-acp-fs
                                   :name "Test ACP FS"
                                   :program "python3"
                                   :args (list lispm-acp-test--server)
                                   :mcp nil)
          (setq buf (lispm-agents-acp-start 'test-acp-fs dir))
          (should (lispm-acp-test--wait (lambda () (lispm-agents-acp-ready-p buf))))
          ;; Permission allow vs reject.
          (let ((lispm-agents-acp-permission-function (lambda (_b _p) t)))
            (setq reply nil)
            (lispm-agents-acp-answer buf "PERM:ls" (lambda (r) (setq reply r)))
            (should (lispm-acp-test--wait (lambda () reply)))
            (should (equal reply "perm:allow-once")))
          (let ((lispm-agents-acp-permission-function (lambda (_b _p) nil)))
            (setq reply nil)
            (lispm-agents-acp-answer buf "PERM:rm" (lambda (r) (setq reply r)))
            (should (lispm-acp-test--wait (lambda () reply)))
            (should (equal reply "perm:reject-once")))
          ;; fs/read_text_file reads unsaved Emacs buffer content inside dir.
          (setq reply nil)
          (lispm-agents-acp-answer buf "READ:hello.txt" (lambda (r) (setq reply r)))
          (should (lispm-acp-test--wait (lambda () reply)))
          (should (equal reply "read:unsaved-buffer-value"))
          ;; fs/read_text_file rejects path traversal outside dir.
          (setq reply nil)
          (lispm-agents-acp-answer buf (concat "READ:" outside) (lambda (r) (setq reply r)))
          (should (lispm-acp-test--wait (lambda () reply)))
          (should (string-prefix-p "err:" reply))
          ;; fs/write_text_file writes inside dir.
          (setq reply nil)
          (lispm-agents-acp-answer buf "WRITE:out.txt::written-by-acp"
                                   (lambda (r) (setq reply r)))
          (should (lispm-acp-test--wait (lambda () reply)))
          (should (equal reply "wrote:ok"))
          (should (equal (with-temp-buffer
                           (insert-file-contents (expand-file-name "out.txt" dir))
                           (buffer-string))
                         "written-by-acp")))
      (when (buffer-live-p file-buf)
        (with-current-buffer file-buf (set-buffer-modified-p nil))
        (kill-buffer file-buf))
      (when (buffer-live-p buf) (kill-buffer buf))
      (delete-directory dir t)
      (when (file-exists-p outside) (delete-file outside)))))

(ert-deftest lispm-acp-test-e2e-cancel-and-bridge-peer ()
  "ACP session integrates as a lispm-agents-bridge peer and supports cancel."
  (let* ((dir (make-temp-file "lispm-acp-bridge-" t))
         (lispm-agents-defined (copy-sequence lispm-agents-defined))
         (reply nil)
         buf)
    (unwind-protect
        (progn
          (lispm-agents-acp-define 'test-acp-peer
                                   :name "Test ACP Peer"
                                   :program "python3"
                                   :args (list lispm-acp-test--server)
                                   :mcp nil)
          (setq buf (lispm-agents-acp-start 'test-acp-peer dir))
          (should (lispm-acp-test--wait (lambda () (lispm-agents-acp-ready-p buf))))
          ;; Bridge discovers ACP buffer as a peer with accurate idle state and :answer.
          (let* ((peers (lispm-agents-bridge-peers))
                 (peer (seq-find (lambda (p)
                                   (equal (lispm-peer-kind p) "Test ACP Peer"))
                                 peers)))
            (should peer)
            (should (equal (funcall (lispm-peer-state peer)) "idle"))
            (should (functionp (lispm-peer-answer peer)))
            (funcall (lispm-peer-answer peer) "ping-peer" (lambda (r) (setq reply r)))
            (should (lispm-acp-test--wait (lambda () reply)))
            (should (equal reply "echo:ping-peer")))
          ;; Cancel an in-flight slow prompt.
          (setq reply nil)
          (lispm-agents-acp-answer buf "SLOW_CANCEL" (lambda (r) (setq reply r)))
          (should (lispm-acp-test--wait
                   (lambda ()
                     (not (lispm-agents-acp-ready-p buf)))))
          (with-current-buffer buf
            (lispm-agents-acp-cancel-current))
          (should (lispm-acp-test--wait (lambda () reply)))
          (should (equal reply "cancelled-ok"))
          (should (lispm-agents-acp-ready-p buf)))
      (when (buffer-live-p buf) (kill-buffer buf))
      (delete-directory dir t))))

(provide 'lispm-acp-test)
;;; lispm-acp-test.el ends here
