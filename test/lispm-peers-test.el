;;; lispm-peers-test.el --- Tests for editor agents as peers  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for editor agents as peers.

;;; Code:

(require 'lispm-test-helpers)

;;;; The editor's agents as peers

(defun lispm-test--http-post (port token body)
  "POST the JSON BODY to /mcp of the local server on PORT with TOKEN.
Return the response's body, once the server has closed the connection."
  (let* ((response "")
         (process (make-network-process
                   :name "lispm-test-http" :host "127.0.0.1" :service port :coding 'binary
                   :filter (lambda (_process bytes) (setq response (concat response bytes)))
                   :sentinel #'ignore))
         (bytes (encode-coding-string body 'utf-8)))
    (process-send-string
     process (format "POST /mcp HTTP/1.1\r\nHost: 127.0.0.1\r\nAuthorization: Bearer %s\r\n\
Content-Type: application/json\r\nContent-Length: %d\r\n\r\n%s"
                     token (length bytes) bytes))
    (lispm-test--wait (lambda () (not (process-live-p process))))
    (delete-process process)
    (when-let* ((end (string-search "\r\n\r\n" response)))
      (decode-coding-string (substring response (+ end 4)) 'utf-8))))

(ert-deftest lispm-test-local-http-deferred ()
  "A handler may answer later, keeping `lispm-local-http-respond'."
  (let* ((server (lispm-local-http-serve
                  "lispm-test-deferred" #'always
                  (lambda (_method _path _headers body)
                    (let ((respond lispm-local-http-respond))
                      (run-at-time 0.05 nil (lambda () (funcall respond (list "200 OK" body)))))
                    'deferred)))
         (port (process-contact server :service)))
    (unwind-protect
        (should (equal (lispm-test--http-post port "x" "{\"later\":true}") "{\"later\":true}"))
      (delete-process server))))

(ert-deftest lispm-test-agents-several-servers ()
  "An agent's :context may give several servers: each points the agent at
itself, and all stop with the terminal."
  (let* ((made nil)
         (servers nil)
         (lispm-agents-context--servers nil)
         (lispm-agents-terminal-make-function
          (lambda (name program &rest args)
            (setq made (cons program args))
            (get-buffer-create (format "*%s*" name))))
         (lispm-agents-terminal-live-p-function #'buffer-live-p)
         (lispm-agents-terminal-modes '(fundamental-mode))
         (lispm-agents-show-function #'ignore))
    (lispm-test--with-agents
        `((tool :name "Tool" :program "emacs"
                :context ,(lambda (directory)
                            (setq servers
                                  (list (lispm-agents-mcp-start "lispm-test-a" #'lispm-agents-codex-mcp--make directory)
                                        (lispm-agents-mcp-start "lispm-test-b" #'lispm-agents-codex-mcp--make directory))))))
      (let* ((process-environment (copy-sequence process-environment))
             (buffer (lispm-agents-new 'tool temporary-file-directory)))
        (should (equal (lispm-agents-context-servers buffer) servers))
        (should (= (seq-count (lambda (arg) (string-prefix-p "mcp_servers.emacs.url=" arg)) (cdr made)) 2))
        (should (eq (lispm-agents-context-terminal (cadr servers)) buffer))
        (kill-buffer buffer)
        (should-not lispm-agents-context--servers)
        (should-not (seq-some (lambda (server) (process-live-p (lispm-agents-mcp-server server))) servers))))))

(ert-deftest lispm-test-agents-turn-ended ()
  "Claude's and Codex's transcripts tell when their turn ended: an answer
or an interruption ends it; a call of a tool, awaiting approval or
running, does not; nor does a session not begun."
  (let ((claude (lambda (&rest records) (lispm-agents-claude-turn-ended-p records)))
        (codex (lambda (&rest types)
                 (lispm-agents-codex-turn-ended-p
                  (mapcar (lambda (type) `(:type "event_msg" :payload (:type ,type))) types)))))
    (should (funcall claude '(:type "user" :message (:content "Hi."))
                     '(:type "assistant" :message (:stop_reason "end_turn"))
                     '(:type "last-prompt")))
    (should-not (funcall claude '(:type "assistant" :message (:stop_reason "tool_use"))))
    (should-not (funcall claude '(:type "assistant" :message (:stop_reason "tool_use"))
                         '(:type "user" :message (:content ((:type "tool_result"))))))
    (should (funcall claude '(:type "assistant" :message (:stop_reason "tool_use"))
                     '(:type "user" :message (:content ((:type "tool_result")
                                                        (:type "text" :text "[Request interrupted by user for tool use]"))))))
    (should-not (funcall claude))
    (should (funcall codex "task_started" "token_count" "task_complete"))
    (should (funcall codex "task_started" "turn_aborted"))
    (should-not (funcall codex "task_complete" "task_started" "exec_approval_request"))
    (should-not (funcall codex))))

(defvar lispm-test--known nil
  "Sessions `lispm-test--lookup' finds, in the tests of turns.")

(defun lispm-test--lookup (agent id)
  "Return AGENT's session ID in `lispm-test--known', or nil.
This is for `lispm-agents-session-lookup-functions'."
  (seq-find (lambda (session) (and (eq (plist-get session :agent) agent)
                                   (equal (plist-get session :id) id)))
            lispm-test--known))

(ert-deftest lispm-test-agents-known-turn ()
  "What was read in the background, saying whether a session's latest
turn ended, answers for it while the transcript is as it was read; once
it changed, the agent is at work.  Nothing known, or nothing said of
turns, leaves it to the transcript, as does a transcript other than the
one asked about."
  (let* ((directory (make-temp-file "lispm-test-turn" t))
         (file (expand-file-name "p/s.jsonl" directory))
         (lispm-test--known nil)
         (lispm-agents-session-lookup-functions (list #'lispm-test--lookup)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file) t)
          (write-region "{}\n" nil file nil 'silent)
          (let ((sessions (list (list :agent 'claude :id "s" :file file
                                      :time (lispm-agents-file-time file) :turn-ended t)
                                (list :agent 'claude :id "old" :file file
                                      :time (lispm-agents-file-time file)))))
            (setq lispm-test--known sessions)
            (should (equal (plist-get (lispm-agents-known-session 'claude "s") :id) "s"))
            (should-not (lispm-agents-known-session 'claude "none"))
            (should-not (lispm-agents-known-session 'codex "s"))
            (should (eq (lispm-agents-known-turn 'claude "s") 'ended))
            (should (eq (lispm-agents-known-turn 'claude "s" file) 'ended))
            (should-not (lispm-agents-known-turn 'claude "s" (expand-file-name "other.jsonl" directory)))
            (should-not (lispm-agents-known-turn 'claude "old"))
            (setf (plist-get (car sessions) :turn-ended) nil)
            (should (eq (lispm-agents-known-turn 'claude "s") 'working))
            (setf (plist-get (car sessions) :turn-ended) t)
            (set-file-times file (time-add (current-time) 10))
            (should (eq (lispm-agents-known-turn 'claude "s") 'working))
            (setq lispm-test--known nil)
            (should-not (lispm-agents-known-turn 'claude "s"))))
      (delete-directory directory t))))

(ert-deftest lispm-test-agents-ready-as-read-in-the-background ()
  "Claude's and Codex's terminals are ready as what was read in the
background says, their transcripts neither looked for nor read; without
its word, they are."
  (let* ((directory (make-temp-file "lispm-test-ready" t))
         (lispm-agents-claude-projects-directory (expand-file-name "projects/" directory))
         (lispm-agents-codex-sessions-directory (expand-file-name "sessions/" directory))
         (transcript (expand-file-name "p/s.jsonl" lispm-agents-claude-projects-directory))
         (rollout (expand-file-name "2026/10/25/rollout-1-abc.jsonl" lispm-agents-codex-sessions-directory))
         (claude (generate-new-buffer "*claude:test*"))
         (codex (generate-new-buffer "*codex:test*"))
         (lispm-test--known nil)
         (lispm-agents-session-lookup-functions (list #'lispm-test--lookup)))
    (unwind-protect
        (progn
          (dolist (file (list transcript rollout))
            (make-directory (file-name-directory file) t))
          ;; The transcripts say Claude is at work and Codex is done.
          (lispm-agents-append-json-line transcript '(:type "assistant" :message (:stop_reason "tool_use")))
          (lispm-agents-append-json-line rollout '(:type "event_msg" :payload (:type "task_complete")))
          (with-current-buffer claude (setq lispm-agents-buffer-session-id "s"))
          (with-current-buffer codex (setq lispm-agents-buffer-session-id "abc"))
          (setq lispm-test--known
                (list (list :agent 'claude :id "s" :file transcript
                            :time (lispm-agents-file-time transcript) :turn-ended t)
                      (list :agent 'codex :id "abc" :file rollout
                            :time (lispm-agents-file-time rollout) :turn-ended nil)))
          (cl-letf (((symbol-function 'lispm-agents-read-json-tail)
                     (lambda (_) (error "A transcript was read")))
                    ((symbol-function 'file-expand-wildcards)
                     (lambda (&rest _) (error "Claude's transcripts were looked for")))
                    ((symbol-function 'directory-files-recursively)
                     (lambda (&rest _) (error "Codex's rollouts were looked for"))))
            (should (lispm-agents-claude--ready-p claude))
            (should-not (lispm-agents-codex--ready-p codex))
            (should (equal (buffer-local-value 'lispm-agents-codex--rollout codex) rollout)))
          (setq lispm-test--known (mapcar (lambda (session)
                                            (let ((copy (copy-sequence session)))
                                              (cl-remf copy :turn-ended)
                                              copy))
                                          lispm-test--known))
          (should-not (lispm-agents-claude--ready-p claude))
          (should (lispm-agents-codex--ready-p codex)))
      (kill-buffer claude)
      (kill-buffer codex)
      (delete-directory directory t))))

(ert-deftest lispm-test-agents-claims-take-recent-sessions ()
  "A terminal learning its session takes the sessions read a while ago,
and looks again once a reader has newer ones, before ten seconds are up;
the picker's list wants them as they are now."
  (let* ((launched (float-time))
         (buffer (generate-new-buffer "*codex:project*"))
         (lispm-agents-terminal-modes '(fundamental-mode))
         (lispm-agents-terminal-live-p-function #'buffer-live-p)
         (asked nil)
         (recorded (lambda (agent sessions &optional recent)
                     (push (list agent recent) asked)
                     (unless recent (funcall sessions))))
         (lispm-agents-read-sessions-function recorded)
         (lispm-agents-sessions-arrived-hook nil))
    (add-hook 'lispm-agents-sessions-arrived-hook #'lispm-agents--claim-again)
    (unwind-protect
        (lispm-test--with-agents
            `((codex :name "Codex" :program "emacs"
                     :sessions ,(lambda ()
                                  (list (list :agent 'codex :id "0199" :cwd "/tmp/project/"
                                              :title "Fix the build" :time 2.0
                                              :started (+ launched 1))))))
          (with-current-buffer buffer
            (setq default-directory "/tmp/project/"
                  lispm-agents-buffer-agent 'codex
                  lispm-agents-buffer-launched launched))
          (should-not (lispm-agents-terminal-session-id buffer))
          (should (equal asked '((codex t))))
          (should-not (lispm-agents-terminal-session-id buffer))
          (should (= (length asked) 1))
          (lispm-agents-sessions-arrived)
          (setq lispm-agents-read-sessions-function #'lispm-agents-read-sessions)
          (should (equal (lispm-agents-terminal-session-id buffer) "0199"))
          (setq lispm-agents-read-sessions-function recorded
                asked nil)
          (lispm-agents-sessions-list)
          (should (equal asked '((codex nil)))))
      (kill-buffer buffer))))

(ert-deftest lispm-test-peers-named-and-listed ()
  "The editor's agents with a server are peers, named after their agent, a
number added to a name taken; each sees who is here, itself marked, as
LispM's agents see them; and is told so when it connects."
  (lispm-test-with-peers
    (let* ((boss (lispm-defagent boss "Delegates." :root project))
           (codex (lispm-test--peer 'codex project))
           (codex-2 (lispm-test--peer 'codex project))
           (hermes (lispm-test--peer 'hermes project)))
      (should (equal (mapcar #'lispm-peer-name (lispm-peers)) '("codex" "codex-2" "hermes")))
      (let ((listed (car (lispm-test--peer-call codex-2 "list_agents"))))
        (should (string-search "- boss (boss, in " listed))
        (should (string-search "- codex (Codex, in " listed))
        (should (string-search "- codex-2 (you) (Codex, in " listed))
        (should (string-match-p "- hermes (Hermes, in [^\n]*) \\[idle\\]" listed)))
      (push hermes lispm-test--busy)
      (should (string-match-p "- hermes (Hermes, in [^\n]*) \\[busy\\]"
                              (car (lispm-test--call boss "list_agents" nil))))
      (should (string-search "among them you are hermes."
                             (alist-get 'instructions
                                        (alist-get 'result (lispm-test--mcp hermes "initialize")))))
      ;; Every tool of LispM is served besides the read tools.
      (should (equal (seq-difference
                      (mapcar (lambda (tool) (alist-get 'name tool))
                              (alist-get 'tools (alist-get 'result (lispm-test--mcp codex "tools/list"))))
                      (mapcar #'lispm-tool-spec-name lispm-agents-mcp-tools))
                     '("list_agents" "send_message" "ask_agent" "reply" "search_tools" "skill" "call_tool")))
      ;; An ended terminal is a peer no more; a new one takes no name in use.
      (kill-buffer codex)
      (should (equal (mapcar #'lispm-peer-name (lispm-peers)) '("codex-2" "hermes")))
      (should (equal (lispm-peer-name (lispm-agents-bridge--peer (lispm-test--peer 'codex project)))
                     "codex")))))

(ert-deftest lispm-test-peers-message ()
  "LispM's agents and the editor's message each other; a message reaches an
editor's agent as its user's next one, sent."
  (lispm-test-with-peers
    (let ((boss (lispm-defagent boss :root project))
          (codex (lispm-test--peer 'codex project))
          (hermes (lispm-test--peer 'hermes project)))
      (setq lispm-test--scripts `((boss ,(lispm-test--msg "end_turn" (lispm-test--text "Noted.")))))
      (should (equal (lispm-test--call boss "send_message" '((to . "codex") (text . "Hello.")))
                     '("Delivered to codex." . nil)))
      (should (equal (lispm-test--sent codex 1)
                     '("[Message from boss]\nHello.\n\n(Answer, if need be, with your send_message tool, to boss.)⏎")))
      (should (string-prefix-p
               "Queued for boss (session "
               (car (lispm-test--peer-call codex "send_message" '((to . "boss") (text . "Hi."))))))
      (should (lispm-test--wait (lambda () (funcall (lispm-test--idle-p boss)))))
      (should (string-match-p "\\* Message from codex\nHi\\." (lispm-test--transcript boss)))
      (lispm-test--peer-call codex "send_message" '((to . "hermes") (text . "Psst.")))
      (should (string-prefix-p "[Message from codex]\nPsst." (car (lispm-test--sent hermes 1))))
      (should (cdr (lispm-test--peer-call codex "send_message" '((to . "codex") (text . "Me.")))))
      (should (cdr (lispm-test--peer-call codex "send_message" '((to . "nobody") (text . "?"))))))))

(ert-deftest lispm-test-peers-wait-till-free ()
  "An editor's agent is given a message only once it waits for its user's:
till then, as while a dialog of its own is up, messages queue, and it is
given them one at a time, each once it was seen at work on the last.  One
that cannot tell when it waits takes none."
  (lispm-test-with-peers
    (let ((boss (lispm-defagent boss :root project))
          (codex (lispm-test--peer 'codex project))
          (mute (lispm-test--peer 'mute project))
          (lispm-agents-bridge-settle-time 3600))
      (push codex lispm-test--busy)
      (should (equal (lispm-test--call boss "send_message" '((to . "codex") (text . "One.")))
                     '("codex is busy: it gets your message as soon as it is free." . nil)))
      (lispm-test--call boss "send_message" '((to . "codex") (text . "Two.")))
      (lispm-test--wait (lambda () nil) 0.1)
      (should-not (lispm-test--given codex))
      ;; Free, it is given the first, and not the second till seen at work.
      (setq lispm-test--busy nil)
      (should (string-prefix-p "[Message from boss]\nOne." (car (lispm-test--sent codex 1))))
      (lispm-test--wait (lambda () nil) 0.1)
      (should (= (length (lispm-test--given codex)) 1))
      (push codex lispm-test--busy)
      (lispm-test--wait (lambda () nil) 0.1)
      (setq lispm-test--busy nil)
      (should (string-prefix-p "[Message from boss]\nTwo." (cadr (lispm-test--sent codex 2))))
      (should-not (buffer-local-value 'lispm-agents-bridge--queue codex))
      (should-not lispm-agents-bridge--timer)
      ;; One whose agent has no :ready is sent nothing, nor asked.
      (should (string-search "takes no messages"
                             (car (lispm-test--call boss "send_message" '((to . "mute") (text . "Hi."))))))
      (should (string-search "takes no messages"
                             (car (lispm-test--peer-call codex "ask_agent" '((agent . "mute") (request . "?"))))))
      (should-not lispm-collab--requests)
      (should-not (lispm-test--given mute)))))

(ert-deftest lispm-test-peers-look-again-when-sessions-arrive ()
  "Messages waiting for an agent are looked at again as soon as a session
reader has newer sessions, which may tell that it is free."
  (lispm-test-with-peers
    (let ((boss (lispm-defagent boss :root project))
          (codex (lispm-test--peer 'codex project))
          (lispm-agents-bridge-poll-interval 3600))
      (push codex lispm-test--busy)
      (lispm-test--call boss "send_message" '((to . "codex") (text . "One.")))
      (should lispm-agents-bridge--timer)
      (setq lispm-test--busy nil)
      (lispm-test--wait (lambda () nil) 0.05)
      (should-not (lispm-test--given codex))
      (lispm-agents-sessions-arrived)
      (should (string-prefix-p "[Message from boss]\nOne." (car (lispm-test--sent codex 1)))))))

(ert-deftest lispm-test-peers-ask ()
  "Agents of every kind receive replies as messages without holding a call open.
A request asked of an editor's agent that ends is settled too."
  (lispm-test-with-peers
    (let ((boss (lispm-defagent boss :root project))
          (helper (lispm-defagent helper :root project))
          (codex (lispm-test--peer 'codex project))
          (hermes (lispm-test--peer 'hermes project)))
      (setq lispm-test--scripts
            `((boss ,(lispm-test--msg "tool_use"
                                      (lispm-test--tool "t1" "ask_agent"
                                                        '((agent . "codex") (request . "2+2?"))))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Asked Codex."))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "It is 4.")))
              (helper ,(lispm-test--msg "end_turn" (lispm-test--text "6")))))
      ;; A LispM agent asks an editor's agent, which replies.
      (lispm-tell boss "ask codex")
      (let* ((text (car (lispm-test--sent codex 1)))
             (id (progn (should (string-match "^\\[Request \\([^ ]+\\) from boss\\]" text))
                        (match-string 1 text))))
        (should (string-prefix-p "q" id))
        (should (string-search "2+2?" text))
        (should (lispm-test--wait (lispm-test--idle-p boss)))
        (should-not (lispm-agent-waiting-on boss))
        (should (cdr (lispm-test--peer-call hermes "reply" `((request . ,id) (text . "5")))))
        (should (equal (lispm-test--peer-call codex "reply" `((request . ,id) (text . "4")))
                       (cons (format "Your reply to request %s is delivered." id) nil))))
      (should (lispm-test--wait (lambda () (funcall (lispm-test--idle-p boss)))))
      (should (string-match-p "codex replied:\n4" (lispm-test--transcript boss)))
      ;; An editor's agent asks a LispM agent; the reply comes as a message.
      (should (string-prefix-p "Asked helper (request R1)."
                               (car (lispm-test--peer-call codex "ask_agent"
                                                           '((agent . "helper") (request . "2*3?"))))))
      (should (equal (cadr (lispm-test--sent codex 2)) "[Reply from helper to request R1]\n6⏎"))
      (should (string-match-p "\\* Message from codex\n2\\*3\\?" (lispm-test--transcript helper)))
      ;; An editor's agent asks another.
      (lispm-test--peer-call codex "ask_agent" '((agent . "hermes") (request . "Ready?")))
      (should (string-prefix-p "[Request R2 from codex]\nReady?" (car (lispm-test--sent hermes 1))))
      (lispm-test--peer-call hermes "reply" '((request . "R2") (text . "Yes.")))
      (should (equal (nth 2 (lispm-test--sent codex 3)) "[Reply from hermes to request R2]\nYes.⏎"))
      ;; One that ends leaves no request waiting.
      (lispm-test--peer-call codex "ask_agent" '((agent . "hermes") (request . "Still there?")))
      (kill-buffer hermes)
      (should (equal (nth 3 (lispm-test--sent codex 4))
                     "[Reply from hermes to request R3]\nhermes ended without replying.⏎"))
      (should-not lispm-collab--requests))))

(ert-deftest lispm-test-peers-skills-and-tools ()
  "The editor's agents find and load LispM's skills, and call their tools
under LispM's policy: reading at once, writing once the user allows it."
  (lispm-test-with-peers
    (let* ((store (expand-file-name "store-skills/" project))
           (lispm-skill-directories nil)
           (lispm-skill-sources (list (lambda () (list (list :directory store :origin "Test Store")))))
           (codex (lispm-test--peer 'codex project))
           (asked nil)
           (allow nil)
           (lispm-agents-confirm-function (lambda (question detail action)
                                            (push (list question detail action) asked)
                                            allow)))
      (lispm-test--write (expand-file-name "notes.org" store) lispm-test--notes-skill)
      (let ((found (lispm-test--peer-call codex "search_tools" '((query . "short notes")))))
        (should-not (cdr found))
        (should (string-prefix-p "Skills, which you load with skill:\n- skill notes (Test Store): Keep short notes"
                                 (car found))))
      (let ((loaded (car (lispm-test--peer-call codex "skill" '((name . "notes"))))))
        (should (string-prefix-p "Skill notes loaded; tools now available: lispm_test_notes_add, lispm_test_notes_count." loaded))
        (should (string-search "Call its tools with call_tool:\n- lispm_test_notes_add: Add a note.\n  input: {" loaded))
        (should (string-search "Count the notes with lispm_test_notes_count" loaded)))
      (should (equal (lispm-test--peer-call codex "call_tool" '((name . "lispm_test_notes_count")))
                     '("0 notes" . nil)))
      ;; A write waits for the user, who may refuse it.
      (should (equal (lispm-test--peer-call codex "call_tool"
                                            '((name . "lispm_test_notes_add") (input . ((text . "Buy milk.")))))
                     '("Denied: the user did not approve this call." . t)))
      (should (equal (car (car asked)) "Codex wants to run lispm_test_notes_add"))
      (should (string-search "Buy milk." (nth 1 (car asked))))
      (should-not lispm-test--notes)
      (setq allow t)
      ;; The input may come as the text of an object.
      (should (equal (lispm-test--peer-call codex "call_tool"
                                            '((name . "lispm_test_notes_add") (input . "{\"text\": \"Buy milk.\"}")))
                     '("Added." . nil)))
      (should (equal lispm-test--notes '("Buy milk.")))
      ;; LispM's agent of the terminal is none of LispM's running agents.
      (should-not (lispm-agents))
      ;; What is the agent's own, and what is not there, is not called so.
      (should (string-search "a tool of your own"
                             (car (lispm-test--peer-call codex "call_tool" '((name . "send_message"))))))
      (should (cdr (lispm-test--peer-call codex "call_tool" '((name . "no_such_tool")))))
      (should (cdr (lispm-test--peer-call codex "skill" '((name . "no-such-skill")))))
      ;; Over HTTP, a call answered later is answered on its connection.
      (let* ((server (lispm-agents-bridge--server codex))
             (response (json-parse-string
                        (lispm-test--http-post
                         (lispm-agents-mcp-port server) (lispm-agents-mcp-token server)
                         (json-serialize '((jsonrpc . "2.0") (id . 7) (method . "tools/call")
                                           (params . ((name . "call_tool")
                                                      (arguments . ((name . "lispm_test_notes_count"))))))))
                        :object-type 'alist)))
        (should (equal (alist-get 'id response) 7))
        (should (equal (alist-get 'text (aref (alist-get 'content (alist-get 'result response)) 0))
                       "1 notes"))))))

(ert-deftest lispm-test-peers-deliver-through-program ()
  "An editor's agent whose own program takes messages for it is given them
through its :deliver, busy or not, never in its composer; its :ready, if
any, only tells whether it is idle."
  (lispm-test-with-peers
    (let ((boss (lispm-defagent boss :root project))
          (delivered nil))
      (lispm-agents-define 'daemon :name "Daemon" :program "daemon"
                           :ready (lambda (terminal) (not (memq terminal lispm-test--busy)))
                           :deliver (lambda (terminal text) (push (cons terminal text) delivered) t))
      (lispm-agents-define 'post :name "Post" :program "post"
                           :deliver (lambda (terminal text) (push (cons terminal text) delivered) nil))
      (let ((daemon (lispm-test--peer 'daemon project))
            (post (lispm-test--peer 'post project))
            (codex (lispm-test--peer 'codex project)))
        (push daemon lispm-test--busy)
        (should (equal (lispm-test--call boss "send_message" '((to . "daemon") (text . "Hi.")))
                       '("Delivered to daemon." . nil)))
        (should (equal (car delivered)
                       (cons daemon "[Message from boss]\nHi.\n\n(Answer, if need be, with your send_message tool, to boss.)")))
        (should (equal (lispm-test--call boss "send_message" '((to . "post") (text . "Later.")))
                       '("post is busy: it gets your message as soon as it is free." . nil)))
        (should (eq (car (car delivered)) post))
        (should-not (lispm-test--given daemon))
        (should-not (lispm-test--given post))
        (let ((listed (car (lispm-test--call boss "list_agents" nil))))
          (should (string-match-p "- daemon (Daemon, in [^\n]*) \\[busy\\]" listed))
          (should (string-match-p "- post (Post, in [^\n]*) \\[takes messages\\]" listed)))
        ;; Asked, it replies with its reply tool, as any other.
        (lispm-test--peer-call codex "ask_agent" '((agent . "daemon") (request . "Ready?")))
        (should (string-prefix-p "[Request R1 from codex]\nReady?" (cdr (car delivered))))
        (lispm-test--peer-call daemon "reply" '((request . "R1") (text . "Yes.")))
        (should (equal (car (lispm-test--sent codex 1)) "[Reply from daemon to request R1]\nYes.⏎"))))))

(ert-deftest lispm-test-peers-answer-with-final-reply ()
  "An editor's agent served no tools is a peer all the same, bound to a
server serving nothing: messages reach it with no word of tools, its final
reply to a request answers it, and its end settles what it was asked."
  (lispm-test-with-peers
    (let ((boss (lispm-defagent boss :root project))
          (delivered nil)
          (answers nil))
      (lispm-agents-define 'remote :name "Remote" :program "remote"
                           :deliver (lambda (terminal text) (push (cons terminal text) delivered) t)
                           :answer (lambda (terminal text callback)
                                     (push (list terminal text callback) answers)))
      (let ((remote (generate-new-buffer "*remote:test*"))
            (codex (lispm-test--peer 'codex project)))
        (with-current-buffer remote
          (setq default-directory project
                lispm-agents-buffer-agent 'remote))
        (lispm-agents-context-bind (lispm-agents-context-presence-make) remote)
        (should (equal (mapcar #'lispm-peer-name (lispm-peers)) '("codex" "remote")))
        (should (cdr (lispm-test--peer-call codex "send_message" '((to . "nobody") (text . "?")))))
        (lispm-test--call boss "send_message" '((to . "remote") (text . "Hi.")))
        (should (equal (car delivered) (cons remote "[Message from boss]\nHi.")))
        ;; A LispM agent asks it and becomes idle before the final reply.
        (setq lispm-test--scripts
              `((boss ,(lispm-test--msg "tool_use"
                                        (lispm-test--tool "t1" "ask_agent"
                                                          '((agent . "remote") (request . "2+2?"))))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Asked Remote."))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "It is 4.")))))
        (lispm-tell boss "ask remote")
        (should (lispm-test--wait (lambda () answers)))
        (pcase-let ((`(,terminal ,text ,callback) (car answers)))
          (should (eq terminal remote))
          (should (string-match-p "^\\[Request q[^ ]+ from boss\\]\n2\\+2\\?" text))
          (should (string-suffix-p "your reply to this message is it.)" text))
          (should (lispm-test--wait (lispm-test--idle-p boss)))
          (should-not (lispm-agent-waiting-on boss))
          (funcall callback "4"))
        (should (lispm-test--wait (lambda () (funcall (lispm-test--idle-p boss)))))
        (should (string-match-p "remote replied:\n4" (lispm-test--transcript boss)))
        ;; An editor's agent asks it: the reply comes as a message.
        (lispm-test--peer-call codex "ask_agent" '((agent . "remote") (request . "Ready?")))
        (funcall (nth 2 (car answers)) "Yes.")
        (should (equal (car (lispm-test--sent codex 1)) "[Reply from remote to request R1]\nYes.⏎"))
        ;; A reply coming after the request was settled is dropped.
        (funcall (nth 2 (car answers)) "Yes, again.")
        (should (= (length (lispm-test--given codex)) 1))
        ;; One that ends leaves no request waiting.
        (lispm-test--peer-call codex "ask_agent" '((agent . "remote") (request . "Still there?")))
        (kill-buffer remote)
        (should (equal (cadr (lispm-test--sent codex 2))
                       "[Reply from remote to request R2]\nremote ended without replying.⏎"))
        (should-not lispm-collab--requests)
        (should (equal (mapcar #'lispm-peer-name (lispm-peers)) '("codex")))))))

(ert-deftest lispm-test-agents-uuid ()
  "An agent's server makes its token with no program, as uuidgen, which a
system may lack: a version 4 UUID, a new one each time."
  (let ((exec-path nil)
        (pattern "\\`[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4[0-9a-f]\\{3\\}-[89ab][0-9a-f]\\{3\\}-[0-9a-f]\\{12\\}\\'")
        (tokens nil))
    (dotimes (_ 8)
      (push (lispm-agents-uuid) tokens))
    (dolist (token tokens)
      (should (string-match-p pattern token)))
    (should (= (length (delete-dups tokens)) 8))
    ;; Without the system's random bytes, Emacs's.
    (cl-letf (((symbol-function 'insert-file-contents-literally)
               (lambda (&rest _) (signal 'file-missing '("Opening input file" "/dev/urandom")))))
      (should (string-match-p pattern (lispm-agents-uuid))))))

(ert-deftest lispm-test-agents-context-session-id ()
  "An agent's :context taking a second argument gets the session's id."
  (let* ((seen nil)
         (lispm-agents-context--servers nil)
         (lispm-agents-terminal-make-function
          (lambda (name _program &rest _args) (get-buffer-create (format "*%s*" name))))
         (lispm-agents-terminal-live-p-function #'buffer-live-p)
         (lispm-agents-terminal-modes '(fundamental-mode))
         (lispm-agents-show-function #'ignore))
    (lispm-test--with-agents
        `((tool :name "Tool" :program "emacs"
                :new-arguments ,(lambda () (list "s-1"))
                :context ,(lambda (directory id) (push (list directory id) seen) nil)))
      (let ((buffer (lispm-agents-new 'tool temporary-file-directory)))
        (unwind-protect
            (should (equal seen (list (list (file-name-as-directory temporary-file-directory) "s-1"))))
          (kill-buffer buffer))))))

(ert-deftest lispm-test-lispm-tool ()
  "An agent with a shell but no MCP client calls its server's tools with
bin/lispm-tool, which finds the server by the environment the server is
announced by: in plain text, the result printed, the status saying
whether the tool failed."
  (skip-unless (and (executable-find "curl") (file-executable-p lispm-agents-mcp-tool-program)))
  (lispm-test-with-peers
    (let* ((lispm-agents-mcp-peer-directory (expand-file-name "peers/" project))
           (lispm-agents-mcp--announced nil)
           (boss (lispm-defagent boss :root project))
           (shell (lispm-test--peer 'codex project))
           (server (lispm-agents-bridge--server shell))
           (file (lispm-agents-mcp-announce server "LISPM_TEST_AGENT" "a1"))
           (environment (list "LISPM_TEST_AGENT=a1"
                              (concat "LISPM_PEERS=" lispm-agents-mcp-peer-directory))))
      (should (equal (file-name-nondirectory file) "LISPM_TEST_AGENT=a1"))
      (should (= (file-modes file) #o600))
      (should (= (file-modes lispm-agents-mcp-peer-directory) #o700))
      (should-error (lispm-agents-mcp-announce server "1BAD" "a1"))
      (should-error (lispm-agents-mcp-announce server "LISPM_TEST_AGENT" "a/1"))
      ;; Asked nothing, it says what the agent is told, and the tools.
      (pcase-let ((`(,status . ,output) (lispm-test--lispm-tool environment nil)))
        (should (= status 0))
        (should (string-search "among them you are codex." output))
        (should (string-search "\n- send_message: Send a message" output)))
      (setq lispm-test--scripts `((boss ,(lispm-test--msg "end_turn" (lispm-test--text "Noted.")))))
      (let ((result (lispm-test--lispm-tool environment nil "send_message"
                                          "{\"to\": \"boss\", \"text\": \"Hi from a shell, λ.\"}")))
        (should (= (car result) 0))
        (should (string-prefix-p "Queued for boss (session " (cdr result))))
      (should (lispm-test--wait (lambda () (funcall (lispm-test--idle-p boss)))))
      (should (string-match-p "\\* Message from codex\nHi from a shell, λ\\." (lispm-test--transcript boss)))
      ;; The input may come on standard input.
      (pcase-let ((`(,status . ,output) (lispm-test--lispm-tool environment "{}" "list_agents" "-")))
        (should (= status 0))
        (should (string-search "- codex (you) (Codex, in " output)))
      ;; A tool's failure, a tool not there and an input not an object fail.
      (pcase-let ((`(,status . ,output)
                   (lispm-test--lispm-tool environment nil "send_message" "{\"to\": \"nobody\", \"text\": \"?\"}")))
        (should (= status 1))
        (should (string-search "No agent named nobody" output)))
      (should (equal (lispm-test--lispm-tool environment nil "no_such_tool")
                     '(1 . "There is no tool no_such_tool.\n")))
      (should (equal (lispm-test--lispm-tool environment nil "list_agents" "[1]")
                     '(1 . "The input is not a JSON object.\n")))
      ;; Elsewhere, or once the server stopped, there is none to reach.
      (should (= (car (lispm-test--lispm-tool (cdr environment) nil)) 2))
      (kill-buffer shell)
      (should-not (file-exists-p file))
      (should (= (car (lispm-test--lispm-tool environment nil)) 2)))))

(ert-deftest lispm-test-claude-mcp-server ()
  "A Claude terminal gets LispM's tools over an MCP server of its own,
which a config file readable by its owner alone names, deleted with it."
  (lispm-test--with-agents nil
    (lispm-agents-setup-claude)
    (should (eq (plist-get (lispm-agents-props 'claude) :context) #'lispm-agents-claude--context)))
  (should (featurep 'lispm-agents-bridge))
  (let* ((server (lispm-agents-claude--mcp-start temporary-file-directory))
         (config (lispm-agents-claude-mcp-config server)))
    (unwind-protect
        (progn
          (should (equal (lispm-agents-context-arguments server)
                         (list "--mcp-config" config "--allowedTools" "mcp__lispm")))
          (should (= (file-modes config) #o600))
          (let ((lispm (alist-get 'lispm (alist-get 'mcpServers (json-read-file config)))))
            (should (equal (alist-get 'url lispm)
                           (format "http://127.0.0.1:%d/mcp" (lispm-agents-mcp-port server))))
            (should (equal (alist-get 'Authorization (alist-get 'headers lispm))
                           (concat "Bearer " (lispm-agents-mcp-token server))))
            (should (equal (alist-get 'timeout lispm) lispm-agents-claude-tool-timeout)))
          (should (equal (lispm-agents-mcp-served-tools server) lispm-agents-mcp-extra-tools)))
      (lispm-agents-context-stop server))
    (should-not (file-exists-p config))))

(provide 'lispm-peers-test)
;;; lispm-peers-test.el ends here
