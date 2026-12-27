;;; lispm-mcp-server-bar-test.el --- Tests for MCP server and LispM bar  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for MCP server and LispM bar.

;;; Code:

(require 'lispm-test-helpers)

(defun lispm-test--rpc-text (message)
  "The text of the result of the tool call MESSAGE answers, or of its
error, and whether it failed: (TEXT . ERRORP)."
  (if-let* ((result (alist-get 'result message)))
      (cons (alist-get 'text (aref (alist-get 'content result) 0)) (alist-get 'isError result))
    (cons (alist-get 'message (alist-get 'error message)) t)))

(ert-deftest lispm-test-mcp-server ()
  "An agent outside LispM connects to its standing server, named in a file
only the user reads, with the token there: its session works in the
directory it names, where it has the read tools and LispM's tools under
LispM's policy, reading at once and evaluating once the user allows it,
but none of those talking with the agents."
  (lispm-test-with-mcp-server
    (let* ((asked nil)
           (allow nil)
           (lispm-agents-confirm-function (lambda (question detail action)
                                            (push (list question detail action) asked)
                                            allow))
           (auth `(("Authorization" . ,(concat "Bearer " token)) ("X-LispM-Directory" . ,project)))
           (session nil)
           (call (lambda (name arguments)
                   (lispm-test--rpc-text
                    (nth 2 (lispm-test--rpc port (cons (cons "Mcp-Session-Id" session) auth) "tools/call"
                                            `((name . ,name) (arguments . ,arguments)) 3))))))
      (should (= (file-modes lispm-mcp-server-file) #o600))
      (should (equal (lispm-mcp-server--read-file)
                     (list (format "http://127.0.0.1:%d" port) token (number-to-string (emacs-pid)))))
      ;; Without the token, or from a web page, nothing.
      (should (= (car (lispm-test--rpc port '(("Authorization" . "Bearer nope")) "initialize"
                                       lispm-test--initialize 1))
                 401))
      (should (= (car (lispm-test--rpc port (cons '("Origin" . "http://example.com") auth) "initialize"
                                       lispm-test--initialize 1))
                 401))
      ;; Initializing opens a session.
      (pcase-let ((`(,status ,headers ,message) (lispm-test--rpc port auth "initialize" lispm-test--initialize 1)))
        (should (= status 200))
        (setq session (cdr (assoc "mcp-session-id" headers)))
        (should session)
        (should (string-search (format "as claude-code, working in %s." (abbreviate-file-name
                                                                        (directory-file-name project)))
                               (alist-get 'instructions (alist-get 'result message)))))
      (should (= (car (lispm-test--rpc port (cons (cons "Mcp-Session-Id" session) auth)
                                       "notifications/initialized"))
                 202))
      ;; Asked without a session, or in one it no longer has, it says so.
      (pcase-let ((`(,status ,_ ,message) (lispm-test--rpc port auth "tools/list" nil 2)))
        (should (= status 400))
        (should (equal (alist-get 'id message) 2)))
      (should (= (car (lispm-test--rpc port (cons '("Mcp-Session-Id" . "gone") auth) "tools/list" nil 2)) 404))
      (should (= (car (lispm-test--http port "GET" "/mcp" auth)) 405))
      (let ((names (mapcar (lambda (tool) (alist-get 'name tool))
                           (alist-get 'tools (alist-get 'result
                                                        (nth 2 (lispm-test--rpc
                                                                port (cons (cons "Mcp-Session-Id" session) auth)
                                                                "tools/list" nil 2)))))))
        (dolist (name '("getOpenEditors" "getCurrentSelection" "read_buffer" "list_buffers" "eval_elisp"
                        "run_shell" "search_tools" "skill" "call_tool"))
          (should (member name names)))
        (dolist (name '("list_agents" "send_message" "ask_agent" "reply" "remember" "run_lisp"))
          (should-not (member name names)))
        (should (equal names (delete-dups (copy-sequence names)))))
      ;; Reading runs at once.
      (with-current-buffer (get-buffer-create "*lispm-test-outside*")
        (insert "Hello from Emacs, λ."))
      (unwind-protect
          (should (string-search "1\tHello from Emacs, λ."
                                 (car (funcall call "read_buffer" '((buffer . "*lispm-test-outside*"))))))
        (kill-buffer "*lispm-test-outside*"))
      ;; Evaluating waits for the user, who may refuse it.
      (should (equal (funcall call "eval_elisp" '((code . "(+ 1 2)") (why . "To add.")))
                     '("Denied: the user did not approve this call." . t)))
      (should (equal (car (car asked)) "Claude Code (outside LispM) wants to run eval_elisp"))
      (should (string-search "To add." (nth 1 (car asked))))
      (setq allow t)
      (should (equal (car (funcall call "eval_elisp" '((code . "(+ 1 2)") (why . "To add.")))) "=> 3"))
      ;; The agents' messages are none of its own, nor of call_tool's.
      (should (equal (funcall call "call_tool" '((name . "send_message")))
                     '("send_message is not called with call_tool" . t)))
      (should (equal (car (funcall call "call_tool" '((name . "describe_symbol")
                                                      (input . ((name . "lispm-mcp-server-mode"))))))
                     (car (lispm-test--call (lispm-agents-bridge-server-agent
                                             (gethash session lispm-mcp-server--sessions))
                                            "describe_symbol" '((name . "lispm-mcp-server-mode"))))))
      ;; It acts as an agent in its directory, none of LispM's running ones.
      (let ((agent (lispm-agents-bridge-server-agent (gethash session lispm-mcp-server--sessions))))
        (should (lispm-principal-p agent))
        (should-not (lispm-agent-p agent))
        (should (equal (lispm-principal-root agent) project))
        (should (eq (lispm-principal-name agent) 'claude-code)))
      (should-not (lispm-agents))
      ;; Ended, it is gone.
      (should (= (car (lispm-test--http port "DELETE" "/mcp" (cons (cons "Mcp-Session-Id" session) auth))) 200))
      (should-not (gethash session lispm-mcp-server--sessions))
      ;; The sessions used least lately end first, past those kept.
      (let ((lispm-mcp-server-max-sessions 2)
            (sessions (mapcar (lambda (_)
                                (cdr (assoc "mcp-session-id"
                                            (nth 1 (lispm-test--rpc port auth "initialize"
                                                                    lispm-test--initialize 1)))))
                              '(1 2))))
        (lispm-test--rpc port (cons (cons "Mcp-Session-Id" (car sessions)) auth) "ping" nil 4)
        (lispm-test--rpc port auth "initialize" lispm-test--initialize 1)
        (should (gethash (car sessions) lispm-mcp-server--sessions))
        (should-not (gethash (cadr sessions) lispm-mcp-server--sessions))))
    ;; Stopped, it names itself no more.
    (lispm-mcp-server-mode -1)
    (should-not (file-exists-p lispm-mcp-server-file))
    (should-not lispm-mcp-server--process)))

(ert-deftest lispm-test-mcp-server-first-emacs-keeps ()
  "The first Emacs to serve agents outside LispM keeps the file naming its
server while it runs; one coming after serves none, a batch Emacs none
of its own accord, and an Emacs stopping leaves a file another wrote."
  (lispm-test-env
    (let ((lispm-mcp-server-file (expand-file-name "mcp-server" tmp))
          (lispm-mcp-server-directory nil)
          (lispm-mcp-server-multi-instance nil)
          (lispm-mcp-server--owned-file nil)
          (lispm-mcp-server--instance-file nil)
          (lispm-mcp-server--sessions (make-hash-table :test #'equal))
          (lispm-mcp-server--process nil)
          (lispm-mcp-server--token nil)
          (lispm-mcp-server-mode nil)
          (write (lambda (text) (with-temp-file lispm-mcp-server-file (insert text)))))
      (unwind-protect
          (progn
            ;; An Emacs is told from another program by its process.
            (should (lispm-mcp-server--emacs-p (emacs-pid)))
            (let ((sleep (make-process :name "lispm-test-sleep" :command '("sleep" "30") :noquery t)))
              (unwind-protect
                  (should-not (lispm-mcp-server--emacs-p (process-id sleep)))
                (delete-process sleep)))
            (funcall write "http://127.0.0.1:1\nother\n99999\n")
            (cl-letf (((symbol-function 'lispm-mcp-server--emacs-p) (lambda (pid) (= pid 99999))))
              (lispm-mcp-server-mode 1)
              (should-not lispm-mcp-server-mode)
              (should-not lispm-mcp-server--process)
              (should (equal (nth 1 (lispm-mcp-server--read-file)) "other")))
            ;; Once that Emacs is gone, its process id another program's, this
            ;; one serves.
            (cl-letf (((symbol-function 'lispm-mcp-server--emacs-p) #'ignore))
              (lispm-mcp-server-mode 1))
            (should lispm-mcp-server-mode)
            (should (equal (nth 1 (lispm-mcp-server--read-file)) lispm-mcp-server--token))
            (should (= (file-modes lispm-mcp-server-file) #o600))
            (funcall write "http://127.0.0.1:2\nnewer\n12345\n")
            (lispm-mcp-server-mode -1)
            (should (equal (nth 1 (lispm-mcp-server--read-file)) "newer"))
            (lispm-mcp-server-maybe-start)
            (should-not lispm-mcp-server-mode))
        (lispm-mcp-server-mode -1)))))

(ert-deftest lispm-test-lispm-mcp ()
  "Any MCP client reaches LispM with bin/lispm-mcp, over stdio: it passes
each message to the server the file names, in a session of the
directory it runs in, writes each answer on a line, connects anew when
LispM has started again, and ends its session when the client is done.
bin/lispm-tool calls the same tools with no server of its own."
  (skip-unless (and (executable-find "curl") (file-executable-p lispm-mcp-server-program)))
  (lispm-test-with-mcp-server
    (let* ((output "")
           (lines (lambda () (split-string output "\n" t)))
           (environment (list (concat "LISPM_MCP_SERVER=" lispm-mcp-server-file)))
           (process-environment (append environment process-environment))
           (default-directory project)
           (errors (generate-new-buffer " *lispm-mcp errors*"))
           (process (make-process :name "lispm-mcp" :noquery t :connection-type 'pipe
                                  :command (list lispm-mcp-server-program)
                                  :stderr errors
                                  :filter (lambda (_process text) (setq output (concat output text)))
                                  :sentinel #'ignore))
           (send (lambda (id method &optional params)
                   (process-send-string
                    process (concat (json-serialize `((jsonrpc . "2.0") ,@(when id `((id . ,id)))
                                                      (method . ,method)
                                                      ,@(when params `((params . ,params)))))
                                    "\n"))))
           (answer (lambda (n)
                     (lispm-test--wait (lambda () (>= (length (funcall lines)) n)) 20)
                     (json-parse-string (nth (1- n) (funcall lines)) :object-type 'alist
                                        :null-object nil :false-object nil))))
      (unwind-protect
          (progn
            (funcall send 1 "initialize" lispm-test--initialize)
            (should (string-search "as claude-code, working in"
                                   (alist-get 'instructions (alist-get 'result (funcall answer 1)))))
            (funcall send nil "notifications/initialized")
            (funcall send 2 "tools/list")
            (should (seq-find (lambda (tool) (equal (alist-get 'name tool) "eval_elisp"))
                              (alist-get 'tools (alist-get 'result (funcall answer 2)))))
            (let ((session (car (hash-table-keys lispm-mcp-server--sessions))))
              (should (equal (file-truename (lispm-mcp-server-session-directory
                                             (gethash session lispm-mcp-server--sessions)))
                             (file-truename project))))
            ;; LispM starts again: the next message goes to a new session.
            (lispm-mcp-server-mode -1)
            (lispm-mcp-server-mode 1)
            (should (= (hash-table-count lispm-mcp-server--sessions) 0))
            (funcall send 3 "tools/call" '((name . "describe_symbol")
                                           (arguments . ((name . "lispm-mcp-server-mode")))))
            (let ((message (funcall answer 3)))
              (should (equal (alist-get 'id message) 3))
              (should (string-search "Serve this Emacs over MCP" (car (lispm-test--rpc-text message)))))
            (should (= (hash-table-count lispm-mcp-server--sessions) 1))
            ;; The client done, the session ends.
            (process-send-eof process)
            (lispm-test--wait (lambda () (not (process-live-p process))) 20)
            (should (= (process-exit-status process) 0))
            (should (= (hash-table-count lispm-mcp-server--sessions) 0))
            (should-not (string-search "lispm-mcp:" (with-current-buffer errors (buffer-string)))))
        (delete-process process)
        (kill-buffer errors))
      ;; bin/lispm-tool finds the same server, its calls those of the
      ;; commands of its directory.
      (pcase-let ((`(,status . ,text) (lispm-test--lispm-tool environment nil)))
        (should (= status 0))
        (should (string-search "you reach it from outside, as lispm-tool" text))
        (should (string-search "\n- eval_elisp: " text)))
      (should (string-search "Serve this Emacs over MCP"
                             (cdr (lispm-test--lispm-tool environment nil "describe_symbol"
                                                          "{\"name\": \"lispm-mcp-server-mode\"}"))))
      ;; Once LispM stops, there is none to reach.
      (lispm-mcp-server-mode -1)
      (should (= (car (lispm-test--lispm-tool environment nil)) 2))
      (let ((process (make-process :name "lispm-mcp" :noquery t :connection-type 'pipe
                                   :command (list lispm-mcp-server-program) :buffer nil
                                   :stderr (get-buffer-create " *lispm-mcp errors*")
                                   :sentinel #'ignore)))
        (process-send-string process "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"}\n")
        (lispm-test--wait (lambda () (not (process-live-p process))) 20)
        (should (= (process-exit-status process) 2))
        (should (string-search "no LispM serves agents outside it"
                               (with-current-buffer " *lispm-mcp errors*" (buffer-string))))
        (kill-buffer " *lispm-mcp errors*")))))

(defun lispm-test--bar-keys (keys)
  "Open the bar and type KEYS in its field, which must close it."
  (condition-case nil
      (execute-kbd-macro (vconcat (kbd "M-x lispm-ai RET") (kbd keys)))
    (quit nil)))

(ert-deftest lispm-test-bar-system-agent ()
  "LispM itself is one standing agent, of the system rather than a project."
  (lispm-test-with-bar
    (let ((agent (lispm-system-agent)))
      (should (lispm-system-agent-p agent))
      (should (eq (lispm-system-agent) agent))
      (should (eq (lispm-agent-role agent) 'system))
      (should (equal (lispm-agent-root agent) (file-name-as-directory project)))
      (should (string-match-p "You are LispM itself" (lispm-system-prompt agent)))
      ;; Its memory and tasks are the system's.
      (should (lispm-agent-system agent))
      (should (equal (lispm-memory-file agent) (expand-file-name "system/memory.org" lispm-directory)))
      ;; The project's own agents are others.
      (let ((default-directory project))
        (should-not (lispm--project-agent))
        (let ((other (lispm-start)))
          (should-not (lispm-system-agent-p other))
          (should (eq (lispm--project-agent) other)))))))

(ert-deftest lispm-test-bar-alone ()
  "With LispM Agent alone, the bar finds LispM's own skills and tools and
speaks of nothing else: no applications, no screen of a desktop."
  (lispm-test-with-bar
    (let ((lispm-bar-source-functions (list #'lispm-bar-skills #'lispm-bar-tools))
          (lispm-bar-open t))
      (lispm-bar-gather)
      (should-not (seq-find (lambda (thing) (eq (plist-get thing :kind) 'application)) lispm-bar-things))
      (should (lispm-bar-open-p))
      (should (string-match-p "^Find skills and tools, or ask LispM\\.$"
                              (substring-no-properties (lispm-bar--text))))
      (should-not (string-match-p "screen\\|desktop\\|menu bar" lispm-bar--instructions))
      (should (eq (symbol-function 'ai) #'lispm-ai)))))

(ert-deftest lispm-test-bar-finds ()
  "The bar finds applications, skills and tools as search_tools ranks them."
  (lispm-test-with-bar
    (should-not (lispm-bar-find "  "))
    (should (equal (plist-get (car (lispm-bar-find "stick")) :name) "Stickies"))
    ;; A misspelt word finds it too, by the same scorer.
    (should (equal (plist-get (car (lispm-bar-find "stikies")) :name) "Stickies"))
    (let ((found (lispm-bar-find "read file" 10)))
      (should (member "read_file" (mapcar (lambda (thing) (plist-get thing :name)) found)))
      (should (eq (plist-get (seq-find (lambda (thing) (equal (plist-get thing :name) "read_file")) found)
                             :kind)
                  'tool)))
    ;; A source that fails leaves the others to find.
    (let ((lispm-bar-source-functions (cons (lambda () (error "Broken")) lispm-bar-source-functions))
          (inhibit-message t))
      (lispm-bar-gather)
      (should (lispm-bar-find "stick")))))

(ert-deftest lispm-test-bar-draws ()
  "The bar asks LispM first, then shows what it found; opened out, under headings."
  (lispm-test-with-bar
    (let ((lispm-bar-open t))
      (lispm-bar--set-text "stick")
      (let ((text (substring-no-properties (lispm-bar--text))))
        (should (string-match-p "\\`❯ Ask LispM “stick”" text))
        (should (string-match-p "^  Stickies  Notes on the desktop.*Application$" text))
        (should (string-match-p "more · C-c C-o chat · C-g close" text)))
      (lispm-bar-next)
      (should (eq (plist-get (lispm-bar--chosen) :kind) 'application))
      (should (string-match-p "^❯ Stickies" (substring-no-properties (lispm-bar--text))))
      (lispm-bar-toggle)
      (let ((text (substring-no-properties (lispm-bar--text))))
        (should (string-match-p "^Applications$" text))
        (should (string-match-p "^Conversation$" text))
        (should (string-match-p "Nothing asked yet\\." text))))))

(ert-deftest lispm-test-bar-opens-applications ()
  "Return on an application found opens it and closes the bar."
  (lispm-test-with-bar
    (lispm-test--bar-keys "stick C-n RET")
    (should (equal opened '(stickies)))
    (should-not lispm-bar-open)
    (should-not (lispm-agent-inbox (lispm-system-agent)))))

(ert-deftest lispm-test-bar-asks ()
  "Return asks LispM what the field holds; the field stays open for the
reply, streamed in, and a skill chosen is named in the request."
  (lispm-test-with-bar
    (let* ((agent (lispm-system-agent))
           (deltas nil)
           (lispm-response-delta-functions
            (list (lambda (who kind text) (push (list (lispm-agent-name who) kind text) deltas)))))
      (setq lispm-test--scripts
            `((lispm ,(lispm-test--msg "end_turn" (lispm-test--text "Hello there.")))))
      (lispm-test--bar-keys "hi SPC LispM RET <escape>")
      (should (equal lispm-bar-history '("hi LispM")))
      (should (equal (car lispm-bar-asked) "hi LispM"))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal lispm-bar-reply "Hello there."))
      (should (equal deltas '((lispm text "streaming..."))))
      (should (string-match-p "^\\* User\nhi LispM$" (lispm-test--transcript agent)))
      (let ((lispm-bar-open t))
        (should (string-match-p "λ hi LispM\n⏺ Hello there\\."
                                (substring-no-properties (lispm-bar--text))))))))

(ert-deftest lispm-test-bar-answers-inline ()
  "A call LispM asks approval for is answered in the empty field, y or n."
  (lispm-test-with-bar
    (let ((agent (lispm-system-agent)))
      (setq lispm-test--scripts
            `((lispm ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "run_shell"
                                                                   '((command . "touch hi && echo hi") (why . "To greet."))))
                     ,(lispm-test--msg "end_turn" (lispm-test--text "Said hi.")))))
      (lispm-bar-ask "Greet")
      (should (lispm-test--wait (lambda () (lispm-waiting-calls agent))))
      (let ((lispm-bar-open t))
        (should (string-match-p "▌ Bash command: touch hi && echo hi\n  To greet\\.\n  Do you want to proceed\\? y yes · n no"
                                (substring-no-properties (lispm-bar--text)))))
      ;; Typed after other text, y is only a letter.
      (with-temp-buffer
        (insert "sa")
        (let ((last-command-event ?y)) (lispm-bar-yes))
        (should (equal (buffer-string) "say")))
      (should (lispm-waiting-calls agent))
      (with-temp-buffer
        (lispm-bar-yes))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal lispm-bar-reply "Said hi."))
      (should (string-match-p "^hi$" (lispm-test--transcript agent))))))

(ert-deftest lispm-test-bar-approval-message ()
  "LispM itself is answered in the bar: while it is open nothing else says
so, while it is closed a message names the key opening it."
  (lispm-test-with-bar
    (let ((agent (lispm-system-agent))
          (other (let ((default-directory project)) (lispm-start))))
      (let ((lispm-bar-open (selected-window)))
        (should (eq (lispm-bar--approval-message agent "run_shell") t)))
      (should (string-match-p "\\`LispM asks to use Bash: .* to answer\\'"
                              (lispm-bar--approval-message agent "run_shell")))
      (should-not (lispm-bar--approval-message other "run_shell")))))

(ert-deftest lispm-test-bar-without-a-model ()
  "With no model, the bar falls back to Lisp eval first while still opening
applications found and offering `Set up a model…' below."
  (lispm-test-with-bar
    (let* ((agent (lispm-system-agent))
           (setup 0)
           (lispm-bar-ready-function (lambda (_agent) nil))
           (lispm-bar-setup-function (lambda () (cl-incf setup))))
      (lispm-bar-ready-p)
      (let ((lispm-bar-open t))
        (lispm-bar-gather)
        (should (string-match-p "^Find applications, or evaluate Lisp\\.$"
                                (substring-no-properties (lispm-bar--text))))
        (lispm-bar--set-text "stick")
        ;; Line 0 defaults to Lisp eval; matched applications and model setup follow.
        (should-not (lispm-bar--chosen))
        (let ((text (substring-no-properties (lispm-bar--text))))
          (should (string-match-p "\\`❯ Evaluate Lisp “stick”" text))
          (should (string-match-p "^  Stickies  Notes on the desktop.*Application$" text))
          (should (string-match-p "^  Set up a model…  then LispM is asked “stick”" text))))
      ;; Return on line 0 evaluates Emacs Lisp in place and renders `=> result'.
      (lispm-test--bar-keys "(+ SPC 20 SPC 22) RET <escape>")
      (should (equal lispm-bar-evaluated '("(+ 20 22)" . "=> 42")))
      (should (= setup 0))
      (let ((lispm-bar-open t))
        (should (string-match-p "λ (\\+ 20 22)\n=> 42"
                                (substring-no-properties (lispm-bar--text)))))
      ;; Reader/evaluation errors are formatted cleanly without crashing the bar.
      (lispm-test--bar-keys "(1+ SPC \"bad\") RET <escape>")
      (should (string-prefix-p "error: " (cdr lispm-bar-evaluated)))
      ;; TAB completes Lisp symbols in the bar's field.
      (lispm-test--bar-keys "emacs-ver TAB RET <escape>")
      (should (equal (cdr lispm-bar-evaluated) (format "=> %S" emacs-version)))
      ;; Selecting a matched application still opens it and closes the bar.
      (lispm-test--bar-keys "take SPC a SPC note C-n RET")
      (should (equal opened '(stickies)))
      (should (= setup 0))
      ;; Choosing `Set up a model…' queues what was typed and opens model setup.
      (lispm-test--bar-keys "how SPC late SPC is SPC it C-p RET")
      (should (= setup 1))
      (should (equal lispm-bar-waiting '("how late is it" . "how late is it")))
      (should-not (lispm-agent-inbox agent))
      (setq lispm-test--scripts
            `((lispm ,(lispm-test--msg "end_turn" (lispm-test--text "Late.")))))
      (let ((inhibit-message t))
        (lispm-bar-model-ready))
      (should-not lispm-bar-waiting)
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal lispm-bar-reply "Late."))
      (should (string-match-p "^how late is it$" (lispm-test--transcript agent))))))

(ert-deftest lispm-test-bar-model-ready ()
  "LispM has a model when a backend can be named, its key variable set."
  (lispm-test-env
    (let ((lispm-system-agent-root project))
      (should (lispm-bar-model-ready-p (lispm-system-agent)))
      (let ((lispm-backend nil)
            (process-environment (append '("OPENAI_API_KEY" "ANTHROPIC_API_KEY") process-environment)))
        (should-not (lispm-bar-model-ready-p (lispm-system-agent))))
      (let ((lispm-backends (cons '(test :api anthropic :url "http://fake.invalid" :key-env "LISPM_TEST_KEY")
                                  lispm-backends))
            (process-environment (cons "LISPM_TEST_KEY" process-environment)))
        (should-not (lispm-bar-model-ready-p (lispm-system-agent)))
        (setenv "LISPM_TEST_KEY" "secret")
        (should (lispm-bar-model-ready-p (lispm-system-agent))))
      (let ((lispm-backends (cons '(sec :api openai :url "http://fake.invalid"
                                        :key (secret . lispm-backend-sec))
                                  lispm-backends))
            (lispm-backend 'sec)
            (secret nil))
        (cl-letf (((symbol-function 'lispm-secret-exists-p)
                   (lambda (id) (and (eq id 'lispm-backend-sec) secret))))
          (should-not (lispm-bar-model-ready-p (lispm-system-agent)))
          (setq secret "sk-secret")
          (should (lispm-bar-model-ready-p (lispm-system-agent))))))))

(provide 'lispm-mcp-server-bar-test)
;;; lispm-mcp-server-bar-test.el ends here
