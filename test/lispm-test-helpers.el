;;; lispm-test-helpers.el --- Shared test fixtures and helpers for lispm  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Shared test fixtures, fake API transport, and helper macros used across
;; the lispm ERT test files.

;;; Code:

(require 'ert)
;; TRAMP before ert-x: it then sets up the mock method of remote tests
;; (`ert-remote-temporary-file-directory').  What TRAMP learns in them is
;; never saved, over what the user's Emacs keeps.
(require 'tramp)
(setq tramp-persistency-file-name nil)
(require 'ert-x)
(require 'lispm)
(require 'lispm-agents-claude)
(require 'lispm-agents-codex)
(require 'lispm-terminal)
(require 'lispm-kit-i18n-check)

;; The words as the code writes them, whatever the computer's language:
;; a language without a catalog.  The tests of i18n speak others.
(setq lispm-language 'en)

;; Git in any test, not only in `lispm-test-env', acts on the repository
;; of its directory, even when the suite runs under a git hook.
(setq process-environment (lispm-git-environment))

(defvar lispm-test--dir (file-name-directory (or load-file-name buffer-file-name)))

(defvar lispm-test--scripts nil
  "Alist from agent name to the responses its requests get, in order.
A response is a message alist, a function of the request body
returning one, (error . PLIST), a failure with the :status, :type and
:message of PLIST, or `hang' (never answer).")

(defvar lispm-test--requests nil
  "Request bodies the fake API received, newest first.")


(defun lispm-test--agent-name (body)
  "Name of the agent whose request BODY this is."
  (let ((system (alist-get 'system body)))
    (and (stringp system)
         (string-match "You are \"\\([^\"]+\\)\"" system)
         (intern (match-string 1 system)))))

(defun lispm-test--fake-api (_backend request &rest callbacks)
  "Answer REQUEST from `lispm-test--scripts' through CALLBACKS."
  (let* ((body (if (lispm-api-envelope-p request)
                   (lispm-api-envelope-body request)
                 request))
         (_ (push body lispm-test--requests))
         (script (assq (lispm-test--agent-name body) lispm-test--scripts))
         (step (pop (cdr script))))
    (unless (eq step 'hang)
      (run-at-time 0.01 nil
                   (lambda ()
                     (cond
                      ((null step)
                       (funcall (plist-get callbacks :on-error)
                                '(:status 400 :type "test_error" :message "script exhausted")))
                      ((eq (car-safe step) 'error)
                       (funcall (plist-get callbacks :on-error) (cdr step)))
                      (t
                       (when-let* ((on-delta (plist-get callbacks :on-delta)))
                         (funcall on-delta 'text "streaming..."))
                       (funcall (plist-get callbacks :on-done)
                                (if (functionp step) (funcall step body) step)))))))
    nil))

(defun lispm-test--msg (stop &rest blocks)
  "An assistant message with BLOCKS that stopped for STOP."
  `((role . "assistant") (content . ,(vconcat blocks)) (stop_reason . ,stop)
    (usage (input_tokens . 10) (output_tokens . 5))))

(defun lispm-test--text (text) `((type . "text") (text . ,text)))

(defun lispm-test--thinking (text signature)
  `((type . "thinking") (thinking . ,text) (signature . ,signature)))

(defun lispm-test--tool (id name input)
  `((type . "tool_use") (id . ,id) (name . ,name) (input . ,input)))

(defmacro lispm-test-env (&rest body)
  "Run BODY with a scratch `lispm-directory', no agents and the fake model.
BODY can use `project', a scratch directory for agents to work in."
  (declare (indent 0))
  `(let* ((tmp (file-name-as-directory (make-temp-file "lispm-test-" t)))
          (lispm-directory (expand-file-name "home/" tmp))
          (lispm-workspace-directory (expand-file-name "workspaces/" tmp))
          (lispm-agents-state-file (expand-file-name "agent-sessions.eld" tmp))
          (lispm-agents-opened-times nil)
          (lispm-agents--archived 'unloaded)
          (project (expand-file-name "project/" tmp))
          (lispm-git nil)
          (lispm-merkle-auto-snapshot nil)
          ;; Titles are asked for in tests of their own.
          (lispm-auto-title nil)
          ;; Scripted responses are matched against Messages-shape requests.
          (lispm-backends (cons '(test :api anthropic :url "http://fake.invalid" :model "test-model")
                                lispm-backends))
          (lispm-backend 'test)
          (lispm--agents nil)
          (lispm--roles (copy-sequence lispm--roles))
          (lispm--role-files (copy-sequence lispm--role-files))
          (lispm--characters nil)
          (lispm-character-home (expand-file-name "character-home/" tmp))
          (lispm-api-function #'lispm-test--fake-api)
          (lispm-job--active nil)
          (lispm-state-change-functions (copy-sequence lispm-state-change-functions))
          (lispm-session-end-functions (copy-sequence lispm-session-end-functions))
          (lispm-agents-context-release-functions
           (copy-sequence lispm-agents-context-release-functions))
          (lispm-test--scripts nil)
          (lispm-test--requests nil)
          ;; Work waiting for idle time stays in the test, never to run
          ;; on in the user's Emacs once the scratch directory is gone.
          (lispm--idle-work (make-hash-table :test #'equal))
          (lispm-memory--recall-stats (make-hash-table :test #'equal))
          (lispm-git--partitions (make-hash-table :test #'equal))
          (lispm-workspace--registry (make-hash-table :test #'equal))
          ;; Run from git (a hook, rebase -x), the tests' git commands
          ;; would act on that repository rather than on their own.
          (process-environment (lispm-git-environment)))
     (make-directory project t)
     (unwind-protect
         (progn ,@body)
       (lispm-job-cancel-all)
       (dolist (a (lispm-agents)) (lispm-unwatch a))
       (maphash (lambda (_ timer) (cancel-timer timer)) lispm--idle-work)
       (when lispm-git--timer
         (cancel-timer lispm-git--timer)
         (setq lispm-git--timer nil))
       (maphash (lambda (_ slot)
                  (when-let* ((timer (plist-get slot :timer)))
                    (cancel-timer timer)))
                lispm-git--partitions)
       (clrhash lispm-git--partitions)
       (setq lispm-git--queue nil lispm-git--process nil lispm-git--retries 0)
       ;; Snapshots and git commits still running would outlive their directory.
       (dolist (p (process-list))
         (when (or (string-prefix-p "lispm-journal" (process-name p))
                   (string-prefix-p "lispm-git" (process-name p)))
           (delete-process p)))
       (dolist (b (buffer-list))
         (when (and (buffer-file-name b) (file-in-directory-p (buffer-file-name b) tmp))
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b)))
       (delete-directory tmp t))))

(defun lispm-test--wait (predicate &optional seconds)
  "Run the event loop until PREDICATE holds or SECONDS (default 5) pass."
  (let ((deadline (+ (float-time) (or seconds 5))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall predicate)))

(defun lispm-test--idle-p (agent)
  "Non-nil when AGENT is idle with nothing queued."
  (lambda () (and (eq (lispm-agent-state agent) 'idle) (null (lispm-agent-inbox agent)))))

(defun lispm-test--call (agent tool input)
  "Run TOOL on INPUT as AGENT; return (TEXT . ERRORP)."
  (let ((lispm-current-agent agent) result)
    (lispm-tool-invoke (lispm-get-tool tool) input
                       (lambda (text errorp) (setq result (cons text errorp))))
    result))

(defmacro lispm-test-with-blocking-delegation (&rest body)
  "Run BODY with a tool exercising the legacy blocking delegation API."
  (declare (indent 0))
  `(let ((lispm-tools--registry (copy-hash-table lispm-tools--registry)))
     (lispm-deftool lispm_test_delegate
         ((agent string "The agent or role.") (request string "The request."))
       "Delegate and keep this call pending until the answer arrives."
       :permission comm
       :async t
       (lispm-delegate lispm-current-agent agent request
                       (lambda (target reply)
                         (funcall done (lispm-collab--replied target reply)))
                       :call lispm-current-call)
       nil)
     ,@body))

(defun lispm-test--file (project name)
  "Contents of the file NAME in PROJECT."
  (lispm-file-text (expand-file-name name project)))

(defun lispm-test--transcript (agent)
  "AGENT's session buffer text."
  (with-current-buffer (lispm-agent-buffer agent)
    (buffer-substring-no-properties (point-min) (point-max))))

(defun lispm-test--previewed (agent &optional previews)
  "A predicate: AGENT awaits approval, its session showing PREVIEWS previews.
PREVIEWS is 1 by default.  A diff is previewed once the program making
it has run, a little after the call awaits approval."
  (lambda ()
    (and (eq (lispm-agent-state agent) 'waiting)
         (>= (lispm-test--count "^\\*\\*\\* Preview$" (lispm-test--transcript agent))
             (or previews 1)))))

(defmacro lispm-test--with-server (&rest body)
  "Run BODY with test/fake_messages_server.py listening.
BODY can use `port' and `log', the file the server records requests in."
  (declare (indent 0))
  `(progn
     (skip-unless (and (executable-find "python3") (executable-find "curl")))
     (let* ((log (make-temp-file "lispm-log"))
            (server (make-process :name "fake-messages" :noquery t
                                  :buffer (generate-new-buffer " *fake-messages*")
                                  :command (list "python3" (expand-file-name "fake_messages_server.py"
                                                                             lispm-test--dir)
                                                 log)))
            (output (lambda () (with-current-buffer (process-buffer server) (buffer-string)))))
       (unwind-protect
           (progn
             (should (lispm-test--wait (lambda () (string-match-p "^[0-9]+\n" (funcall output))) 10))
             (let ((port (string-to-number (funcall output))))
               (ignore port)
               ,@body))
         (delete-process server)
         (kill-buffer (process-buffer server))
         (delete-file log)))))


(defconst lispm-test--conversation
  (list '((role . "user") (content . [((type . "text") (text . "hi"))]))
        '((role . "assistant")
          (content . [((type . "thinking") (thinking . "") (signature . "s"))
                      ((type . "text") (text . "Reading."))
                      ((type . "tool_use") (id . "c1") (name . "read_file") (input (path . "a.txt")))
                      ((type . "tool_use") (id . "c2") (name . "list_buffers") (input))]))
        '((role . "user")
          (content . [((type . "tool_result") (tool_use_id . "c1") (content . "one"))
                      ((type . "tool_result") (tool_use_id . "c2") (content . "boom") (is_error . t))
                      ((type . "text") (text . "and then?"))])))
  "A Messages-shape conversation with parallel tool calls, a failure and a follow-up.")


(defmacro lispm-test-with-mcp (props &rest body)
  "Run BODY with the fake MCP server of test/ configured, with PROPS.
mcp.el waits for idle time, which batch Emacs never has; plain timers
stand in."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'run-with-idle-timer)
              (lambda (secs repeat function &rest args)
                (apply #'run-at-time secs repeat function args))))
     (let ((lispm-mcp-servers
            (list (append (list "fake" :command "python3"
                                :args (list (expand-file-name "fake_mcp_server.py" lispm-test--dir)))
                          ',props)))
           (mcp-server-wait-initial-time 0))
       (unwind-protect (progn ,@body)
         (lispm-mcp-stop)
         (clrhash lispm-mcp--failed)))))


(defconst lispm-test--dev-source
  (concat ";;; dev.el --- A fixture  -*- lexical-binding: t; -*-\n"
          "(defvar lispm-test-dev-var 1\n"
          "  \"A variable.\")\n"
          "(defcustom lispm-test-dev-option 'one\n"
          "  \"An option.\"\n"
          "  :type 'symbol :group 'lispm-test)\n"
          "(defface lispm-test-dev-face '((t :weight bold))\n"
          "  \"A face.\"\n"
          "  :group 'lispm-test)\n"
          "(defun lispm-test-dev-f (x)\n"
          "  \"Add one to X.\"\n"
          "  (+ x 1))\n"
          "(defun lispm-test-dev-g ()\n"
          "  \"Call `lispm-test-dev-f'.\"\n"
          "  (lispm-test-dev-f 2))\n"
          "(defun lispm-test-dev-closure ()\n"
          "  \"A closure over N.\"\n"
          "  (let ((n 7)) (lambda () n)))\n")
  "An Emacs Lisp file: its function lispm-test-dev-f is on lines 10-12.")

(defmacro lispm-test-with-dev (&rest body)
  "Run BODY in `lispm-test-env' with `file', the file dev.el of `project', loaded.
Its definitions, and any of a symbol named lispm-test-dev-*, are gone after."
  (declare (indent 0))
  `(lispm-test-env
     (let ((file (expand-file-name "dev.el" project)))
       (lispm-test--write file lispm-test--dev-source)
       (unwind-protect
           (progn
             (load file nil t t)
             ,@body)
         (mapatoms (lambda (symbol)
                     (when (string-prefix-p "lispm-test-dev-" (symbol-name symbol))
                       (fmakunbound symbol)
                       (makunbound symbol))))))))

(defun lispm-test--call-async (agent tool input)
  "Run the asynchronous TOOL on INPUT as AGENT; wait for (TEXT . ERRORP)."
  (let ((lispm-current-agent agent) result)
    (lispm-tool-invoke (lispm-get-tool tool) input
                       (lambda (text errorp &rest _) (setq result (cons text errorp))))
    (lispm-test--wait (lambda () result) 30)
    result))

(defun lispm-test--write (file text)
  "Write TEXT to FILE, making its directory."
  (make-directory (file-name-directory file) t)
  (with-temp-file file (insert text)))

(defun lispm-test--asked (agent)
  "Name of the tool of the first call AGENT awaits approval for."
  (when-let* ((id (car (lispm-waiting-calls agent))))
    (plist-get (lispm-asked (gethash id (lispm-agent-pending agent))) :name)))


(defmacro lispm-test-with-fake-srt (log &rest body)
  "Run BODY with a stand-in for srt bound to `lispm-sandbox-srt-program'.
It runs commands unconfined, after copying its settings to
settings.json in the directory LOG names, and appends the lines of
its control channel to the file control there."
  (declare (indent 1))
  `(let* ((,log (make-temp-file "lispm-srt-" t))
          (lispm-sandbox-srt-program (expand-file-name "srt" ,log))
          (lispm-sandbox--runs nil))
     (with-temp-file lispm-sandbox-srt-program
       (insert "#!/bin/sh\n"
               "log=" (shell-quote-argument ,log) "\n"
               "while [ \"$1\" != -- ]; do\n"
               "  [ \"$1\" = --settings ] && cp \"$2\" \"$log/settings.json\"\n"
               "  shift\n"
               "done\n"
               "shift\n"
               "while read -r line; do echo \"$line\" >> \"$log/control\"; done <&3 2>/dev/null &\n"
               "exec \"$@\"\n"))
     (set-file-modes lispm-sandbox-srt-program #o755)
     (unwind-protect (progn ,@body)
       (delete-directory ,log t))))

(defun lispm-test--json-file (file)
  "The JSON object in FILE, as an alist with lists for arrays."
  (with-temp-buffer
    (insert-file-contents file)
    (json-parse-buffer :object-type 'alist :array-type 'list)))

(defmacro lispm-test-with-remote (&rest body)
  "Run BODY in `lispm-test-env' with `remote', `project' as a remote directory.
It is reached through TRAMP's mock method, which Emacs's own tests of
remote files use (`ert-remote-temporary-file-directory'): a shell on
this machine.  Files are changed only through it, since TRAMP keeps
what it learns of them a while."
  (declare (indent 0))
  `(lispm-test-env
     (skip-unless (and ert-remote-temporary-file-directory
                       (string-prefix-p "/mock:" ert-remote-temporary-file-directory)))
     (let ((remote (concat (file-remote-p ert-remote-temporary-file-directory) project))
           ;; Listings show the files the agent made, without backups.
           (make-backup-files nil))
       (unwind-protect
           (progn ,@body)
         (dolist (b (buffer-list))
           (when (and (buffer-file-name b) (string-prefix-p remote (buffer-file-name b)))
             (with-current-buffer b (set-buffer-modified-p nil))
             (kill-buffer b)))
         (tramp-cleanup-connection (tramp-dissect-file-name remote) t t)))))

(defmacro lispm-test--never-asking (&rest body)
  "Run BODY, failing if it asks the user anything."
  (declare (indent 0))
  `(cl-letf* ((asked (lambda (&rest args) (error "Asked the user: %S" args)))
              ((symbol-function 'yes-or-no-p) asked)
              ((symbol-function 'y-or-n-p) asked)
              ((symbol-function 'ask-user-about-supersession-threat) asked)
              ((symbol-function 'read-char-choice) asked))
     ,@body))

(defvar lispm-test--disk-clock 0
  "Seconds ahead of now the last change on disk was dated.")

(defun lispm-test--change-on-disk (file text)
  "Make FILE hold TEXT, as another program would, a moment later."
  (call-process "sh" nil nil nil "-c" "printf %s \"$1\" > \"$2\"" "sh" text file)
  ;; Within a second, or two on some file systems, a file's time may not
  ;; tell the change: date each change ten seconds after the last.
  (set-file-times file (time-add nil (cl-incf lispm-test--disk-clock 10))))

(defun lispm-test--disk (file)
  "FILE's text on disk, whatever buffer visits it."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun lispm-test--crash (agent)
  "Save AGENT's session, then end it as an Emacs crash would.
The file keeps what was saved; whatever stopping the agent writes is
undone on disk.  Return the session file."
  (let* ((buffer (lispm-agent-buffer agent))
         (file (buffer-file-name buffer))
         (saved (progn (with-current-buffer buffer (save-buffer))
                       (with-temp-buffer (insert-file-contents file) (buffer-string)))))
    (kill-buffer buffer)
    (let ((coding-system-for-write 'utf-8))
      (write-region saved nil file nil 'silent))
    file))


(defun lispm-test--crash-all ()
  "End every live agent as an Emacs crash would; return nothing.
Their sessions are saved first, then every file under `lispm-directory'
is put back as it was then, undoing on disk whatever stopping the
agents wrote, and the agents are forgotten, standing ones too."
  (dolist (agent (lispm-agents))
    (when (buffer-live-p (lispm-agent-buffer agent))
      (with-current-buffer (lispm-agent-buffer agent) (save-buffer))))
  (let ((saved (mapcar (lambda (file)
                         (cons file (with-temp-buffer (insert-file-contents file) (buffer-string))))
                       (directory-files-recursively lispm-directory "" nil))))
    (dolist (agent (lispm-agents))
      (when (buffer-live-p (lispm-agent-buffer agent))
        (kill-buffer (lispm-agent-buffer agent))))
    (setq lispm--agents nil)
    (pcase-dolist (`(,file . ,text) saved)
      (unless (and (file-exists-p file)
                   (equal text (with-temp-buffer (insert-file-contents file) (buffer-string))))
        (let ((coding-system-for-write 'utf-8))
          (write-region text nil file nil 'silent))))))

(defun lispm-test--inbox (root)
  "The rendered Org projection of the inbox of the project at ROOT, or nil."
  (lispm-inbox-export-org root))


(defun lispm-test--failure (status type message)
  "A scripted response failing with STATUS, TYPE and MESSAGE."
  `(error :status ,status :type ,type :message ,message))

(defmacro lispm-test-with-conditions (&rest body)
  "Run BODY in `lispm-test-env', failed requests not retried, no handlers."
  (declare (indent 0))
  `(lispm-test-env
     (let ((lispm-api-max-retries 0)
           (lispm-condition-handlers nil)
           (lispm-unattended-condition-handlers nil))
       ,@body)))

(defun lispm-test--condition-id (agent)
  "Id of the condition AGENT waits at, once it does."
  (should (lispm-test--wait (lambda () (lispm-agent-condition agent))))
  (plist-get (lispm-agent-condition agent) :id))

(defun lispm-test--count (regexp string)
  "How many times REGEXP matches in STRING."
  (with-temp-buffer
    (insert string)
    (goto-char (point-min))
    (how-many regexp)))


(defvar lispm-worktree-directory)       ; of the worktree skill

(defun lispm-test--git (directory &rest args)
  "Run git ARGS in DIRECTORY; return its output, trimmed."
  (let ((default-directory directory))
    (with-temp-buffer
      (apply #'call-process "git" nil t nil
             "-c" "user.name=test" "-c" "user.email=test@lispm.invalid" "-c" "commit.gpgsign=false"
             args)
      (string-trim (buffer-string)))))

(defun lispm-test--git-repo (directory)
  "Make DIRECTORY a git repository with one commit; return it."
  (lispm-test--write (expand-file-name "README" directory) "hello\n")
  (lispm-test--git directory "init" "-q")
  (lispm-test--git directory "add" ".")
  (lispm-test--git directory "commit" "-q" "-m" "init")
  directory)

(defun lispm-test--sized (message tokens)
  "MESSAGE, reporting that its request held TOKENS input tokens."
  (cons `(usage (input_tokens . ,tokens) (output_tokens . 5))
        (assq-delete-all 'usage (copy-alist message))))

(defun lispm-test--form-field (key)
  "Move to the start of the field KEY of the form in this buffer."
  (let ((widget (alist-get key (lispm-ui-form-widgets))))
    (goto-char (or (widget-field-start widget) (widget-get widget :from)))))

(defun lispm-test--form-type (key text)
  "Type TEXT into the field KEY of the form in this buffer."
  (lispm-test--form-field key)
  (insert text))

(defun lispm-test--form-problem ()
  "The message the form in this buffer will not submit with, or nil."
  (condition-case err
      (progn (lispm-ui-form-submit) nil)
    (user-error (error-message-string err))))


(defun lispm-test--chat-text (chat)
  "The text of CHAT, brought up to date."
  (lispm-chat-redraw chat)
  (with-current-buffer chat (buffer-substring-no-properties (point-min) (point-max))))

(defun lispm-test--chat-type (chat text)
  "Write TEXT in CHAT's input and send it."
  (with-current-buffer chat
    (lispm-chat-set-input text)
    (lispm-chat-return)))

(defun lispm-test--chat-key (chat key)
  "Press KEY at the end of CHAT with its current prompt in view."
  (lispm-chat-redraw chat)
  (with-current-buffer chat
    (goto-char (point-max))
    ;; Batch buffers have no viewport.  Exercise real ID and key checks.
    (cl-letf (((symbol-function 'lispm-chat-answer-visible-p) #'always))
      (call-interactively (keymap-lookup lispm-chat-mode-map key)))))


(defun lispm-test--object (text part)
  "The object presented where PART first appears in TEXT."
  (get-text-property (string-search part text) 'lispm-object text))

(defmacro lispm-test-with-edits (&rest body)
  "Run BODY in `lispm-test-env', with edits shown as in an interactive Emacs."
  (declare (indent 0))
  `(lispm-test-env
     (let ((lispm-edits--in-batch t)
           (lispm-edits--shows nil)
           (lispm-edits--proposals nil)
           (lispm-edits--writing (make-hash-table :test #'equal)))
       (unwind-protect
           (progn ,@body)
         (lispm-edits--tick 1e10)
         (mapc (lambda (p) (lispm-edits--retire p nil)) lispm-edits--proposals)))))


(defun lispm-test--lisp (agent code)
  "Run the program CODE with run_lisp as AGENT, outside a turn; return (TEXT . ERRORP)."
  (let ((lispm-current-agent agent) result)
    (lispm-tool-invoke (lispm-get-tool "run_lisp") `((code . ,code))
                       (lambda (text errorp &optional _images) (setq result (cons text errorp))))
    (lispm-test--wait (lambda () result))
    result))


(defmacro lispm-test--with-settings (&rest body)
  "Run BODY in `lispm-test-env' with the settings' own variables bound, no
key in the environment, and Customize saving nothing: `saved' lists the
variables it was asked to save, the last first."
  (declare (indent 0))
  `(lispm-test-env
     (let ((lispm-model nil)
           (lispm-effort "medium")
           (lispm-default-policy (copy-tree lispm-default-policy))
           (lispm-trusted-skills nil)
           (lispm-compact-threshold 120000)
           (lispm-compact-idle 0.75)
           (lispm-memory-max-entries 200)
           (lispm-memory-max-tokens 30000)
           (lispm-memory-model nil)
           (lispm-episodes t)
           (lispm-skill-directories (list lispm-skills-builtin "~/.lispm/skills/"))
           (lispm-default-role 'assistant)
           (lispm-model-choices-functions nil)
           (lispm-backend-status-functions nil)
           (lispm-backend-action-functions nil)
           (lispm-settings-change-hook nil)
           (process-environment (seq-remove (lambda (entry) (string-match-p "_API_KEY=" entry))
                                            process-environment))
           (saved nil))
       (cl-letf (((symbol-function 'customize-save-variable)
                  (lambda (variable value &rest _)
                    (push variable saved)
                    (customize-set-variable variable value))))
         ,@body))))


(defvar lispm-test--agent-list-map (make-sparse-keymap)
  "A keymap of a list of the agents, where their keys are bound too.")

(defmacro lispm-test--with-agents (agents &rest body)
  "Run BODY with AGENTS, (AGENT . PROPERTIES), the only agents defined,
their keys bound in keymaps of the test's own: `lispm-agents-map''s
and that of a list of the agents.  The state of sessions is kept in a
scratch directory, never the user's."
  (declare (indent 1))
  `(let* ((lispm-agents-defined nil)
          (lispm-agents--keys nil)
          (lispm-agents-root-cache (make-hash-table :test #'equal))
          (lispm-agents-map (make-sparse-keymap))
          (lispm-test--agent-list-map (make-sparse-keymap))
          (lispm-agents-key-maps '(lispm-agents-map lispm-test--agent-list-map))
          (lispm-test--agents-state (make-temp-file "lispm-test-agents-" t))
          (lispm-agents-state-file (expand-file-name "agent-sessions.eld" lispm-test--agents-state))
          (lispm-agents--archived 'unloaded))
     (unwind-protect
         (progn
           (pcase-dolist (`(,agent . ,props) ,agents)
             (apply #'lispm-agents-define agent props))
           ,@body)
       (delete-directory lispm-test--agents-state t))))

(defvar lispm-test--typed nil
  "What fake agent terminals were given, newest first: (BUFFER . TEXT).")

(defvar lispm-test--busy nil
  "The fake agent terminals whose agents are at work, not waiting for input.")

(defvar lispm-test--notes nil
  "The notes of the skill of `lispm-test--notes-skill'.")

(defconst lispm-test--notes-skill
  (concat "#+title: Notes\n"
          "#+description: Keep short notes for the user.\n\n"
          "Count the notes with lispm_test_notes_count; add one with lispm_test_notes_add.\n\n"
          "#+begin_src emacs-lisp :lispm load\n"
          "(lispm-deftool lispm_test_notes_count () \"Count the notes.\" :permission read\n"
          "  (format \"%d notes\" (length lispm-test--notes)))\n"
          "(lispm-deftool lispm_test_notes_add ((text string \"The note.\")) \"Add a note.\"\n"
          "  :permission write\n  (push text lispm-test--notes) \"Added.\")\n"
          "#+end_src\n")
  "A skill with a reading tool and a writing one, for the editor's agents.")

(defmacro lispm-test-with-peers (&rest body)
  "Run BODY in `lispm-test-env' with fake terminals of the editor's agents.
`lispm-test--peer' makes one, with an MCP server; what it is given is
in `lispm-test--typed'."
  (declare (indent 0))
  `(lispm-test-env
     (let ((lispm-test--typed nil)
           (lispm-test--busy nil)
           (lispm-test--notes nil)
           (lispm-agents-bridge-poll-interval 0.02)
           (lispm-agents-bridge-settle-time 0)
           (lispm-agents-bridge--timer nil)
           (lispm-agents-terminal-modes '(fundamental-mode))
           (lispm-agents-terminal-live-p-function #'buffer-live-p)
           (lispm-agents-terminal-paste-function
            (lambda (buffer text) (push (cons buffer text) lispm-test--typed)))
           (lispm-agents-terminal-send-function
            (lambda (buffer text) (push (cons buffer text) lispm-test--typed)))
           (lispm-agents-submit-delay 0)
           (lispm-agents-context--servers nil)
           (lispm-collab--requests nil)
           (lispm-collab--request-count 0))
       (lispm-test--with-agents
           `((codex :name "Codex" :program "codex"
                    :ready ,(lambda (terminal) (not (memq terminal lispm-test--busy))))
             (hermes :name "Hermes" :program "hermes"
                     :ready ,(lambda (terminal) (not (memq terminal lispm-test--busy))))
             (mute :name "Mute" :program "mute"))
         (unwind-protect
             (progn ,@body)
           (dolist (terminal (delete-dups (mapcar #'car lispm-agents-context--servers)))
             (kill-buffer terminal)))))))

(defun lispm-test--peer (agent directory)
  "Make a fake terminal of AGENT in DIRECTORY, with an MCP server; return it."
  (let ((terminal (generate-new-buffer (format "*%s:test*" agent))))
    (with-current-buffer terminal
      (setq default-directory directory
            lispm-agents-buffer-agent agent))
    (lispm-agents-context-bind
     (lispm-agents-mcp-start "lispm-test-mcp" #'lispm-agents-codex-mcp--make directory) terminal)
    terminal))

(defun lispm-test--mcp (terminal method &optional params)
  "Send METHOD with PARAMS to the MCP server of TERMINAL; return the response."
  (let ((server (lispm-agents-bridge--server terminal)))
    (lispm-agents-context-handle server (lispm-agents-mcp-served-tools server)
                                 `((jsonrpc . "2.0") (id . 1) (method . ,method)
                                   ,@(when params `((params . ,params)))))))

(defun lispm-test--peer-call (terminal tool &optional arguments)
  "Call TOOL with ARGUMENTS as the agent of TERMINAL; return (TEXT . ERRORP).
A tool answering later is waited for."
  (let* ((result nil)
         (lispm-agents-context-answer
          (lambda (texts &optional errorp) (setq result (cons (string-join texts "\n") errorp))))
         (response (lispm-test--mcp terminal "tools/call"
                                    `((name . ,tool) (arguments . ,arguments)))))
    (unless (eq response 'deferred)
      (setq result (if-let* ((answer (alist-get 'result response)))
                       (cons (alist-get 'text (aref (alist-get 'content answer) 0))
                             (alist-get 'isError answer))
                     (cons (alist-get 'message (alist-get 'error response)) t))))
    (lispm-test--wait (lambda () result))
    result))

(defun lispm-test--given (terminal)
  "What TERMINAL's agent was given as messages, oldest first: the texts
pasted, each sent with Return."
  (let (texts)
    (pcase-dolist (`(,buffer . ,text) (reverse lispm-test--typed))
      (when (eq buffer terminal)
        (if (equal text "\r")
            (setf (car texts) (concat (car texts) "⏎"))
          (push text texts))))
    (nreverse texts)))

(defun lispm-test--sent (terminal count)
  "Wait until TERMINAL's agent was sent COUNT messages; return them."
  (lispm-test--wait (lambda ()
                      (let ((given (lispm-test--given terminal)))
                        (and (= (length given) count)
                             (string-suffix-p "⏎" (car (last given)))))))
  (lispm-test--given terminal))

(defun lispm-test--lispm-tool (environment input &rest arguments)
  "Run bin/lispm-tool with ARGUMENTS, ENVIRONMENT added to its own, and
INPUT, if non-nil, on its standard input, while this Emacs serves.
Return (STATUS . OUTPUT)."
  (let* ((output (generate-new-buffer " *lispm-tool*"))
         ;; Never the user's LispM, which it would reach failing a server
         ;; of the test's own.
         (process-environment (append environment
                                      (list (concat "LISPM_MCP_SERVER="
                                                    (expand-file-name "lispm-test-no-server"
                                                                      temporary-file-directory)))
                                      process-environment))
         (process (make-process :name "lispm-tool" :buffer output :noquery t
                                :connection-type 'pipe :sentinel #'ignore
                                :command (cons lispm-agents-mcp-tool-program arguments))))
    (when input
      (process-send-string process input))
    (process-send-eof process)
    (lispm-test--wait (lambda () (not (process-live-p process))) 20)
    ;; Output may still wait in the pipe once the process has exited.
    (while (accept-process-output process 0.05))
    (prog1 (cons (process-exit-status process)
                 (decode-coding-string (with-current-buffer output (buffer-string)) 'utf-8))
      (kill-buffer output))))


(defun lispm-test--http (port method path headers &optional body)
  "Send METHOD PATH with HEADERS, an alist, and BODY to the local server on
PORT.  Return (STATUS HEADERS BODY): the status code, the response's
headers, with downcased names, and its body."
  (let* ((response "")
         (process (make-network-process
                   :name "lispm-test-http" :host "127.0.0.1" :service port :coding 'binary
                   :filter (lambda (_process bytes) (setq response (concat response bytes)))
                   :sentinel #'ignore))
         (bytes (encode-coding-string (or body "") 'utf-8)))
    (process-send-string
     process (concat (format "%s %s HTTP/1.1\r\nHost: 127.0.0.1\r\n" method path)
                     (mapconcat (pcase-lambda (`(,name . ,value)) (format "%s: %s\r\n" name value))
                                headers "")
                     (format "Content-Length: %d\r\n\r\n" (length bytes))
                     bytes))
    (lispm-test--wait (lambda () (not (process-live-p process))))
    (delete-process process)
    (let ((end (string-search "\r\n\r\n" response)))
      (list (string-to-number (cadr (split-string response " ")))
            (lispm-local-http-headers (substring response 0 end))
            (decode-coding-string (substring response (+ end 4)) 'utf-8)))))

(defun lispm-test--rpc (port headers method &optional params id)
  "POST the MCP METHOD with PARAMS, a request ID or a notification, to /mcp
of the local server on PORT, with HEADERS.  Return (STATUS HEADERS
MESSAGE), MESSAGE the response parsed, or nil.  A call answered later
is waited for."
  (pcase-let ((`(,status ,response-headers ,body)
               (lispm-test--http port "POST" "/mcp" (cons '("Content-Type" . "application/json") headers)
                                 (json-serialize `((jsonrpc . "2.0") ,@(when id `((id . ,id)))
                                                   (method . ,method)
                                                   ,@(when params `((params . ,params))))))))
    (list status response-headers
          (and (not (string-empty-p body))
               (json-parse-string body :object-type 'alist :null-object nil :false-object nil)))))

(defconst lispm-test--initialize
  '((protocolVersion . "2025-06-18") (capabilities . ())
    (clientInfo . ((name . "claude-code") (title . "Claude Code") (version . "2.0.0"))))
  "The params of an MCP client's request to initialize.")

(defmacro lispm-test-with-mcp-server (&rest body)
  "Run BODY in `lispm-test-env' with the server for agents outside LispM
running, named in a file of the test's own; `port' and `token' are its."
  (declare (indent 0))
  `(lispm-test-env
     (let ((lispm-mcp-server-file (expand-file-name "mcp-server" tmp))
           (lispm-mcp-server-directory nil)
           (lispm-mcp-server--owned-file nil)
           (lispm-mcp-server--instance-file nil)
           (lispm-mcp-server--sessions (make-hash-table :test #'equal))
           (lispm-mcp-server--process nil)
           (lispm-mcp-server--token nil)
           (lispm-mcp-server-mode nil))
       (lispm-mcp-server-mode 1)
       (unwind-protect
           (let ((port (process-contact lispm-mcp-server--process :service))
                 (token lispm-mcp-server--token))
             (ignore port token)
             ,@body)
         (lispm-mcp-server-mode -1)))))


(defmacro lispm-test-with-bar (&rest body)
  "Run BODY in `lispm-test-env' with a bar of its own, drawn nowhere.
LispM itself works in `project'; the bar finds a fake application,
Stickies, whose opening `opened' records."
  (declare (indent 0))
  `(lispm-test-env
     (let* ((lispm-system-agent-root project)
            (opened nil)
            (lispm-bar-source-functions
             (list (lambda ()
                     (list (list :kind 'application :name "Stickies" :detail "Notes on the desktop"
                                 :fields '((3 . "Stickies") (1.5 . "Notes on the desktop"))
                                 :open (lambda () (push 'stickies opened)))))
                   #'lispm-bar-skills #'lispm-bar-tools))
            (lispm-bar-read-function #'funcall)
            (lispm-bar-show-function #'ignore)
            (lispm-bar-hide-function #'ignore)
            (lispm-bar-ready-function (lambda (_agent) t))
            (lispm-bar-open nil) (lispm-bar-asked nil) (lispm-bar-reply nil)
            (lispm-bar-evaluated nil)
            (lispm-bar-waiting nil) (lispm-bar--expanded nil) (lispm-bar-things nil)
            (lispm-bar--text "") (lispm-bar--found nil) (lispm-bar--choice 0)
            (lispm-bar-history nil))
       (unwind-protect
           (progn ,@body)
         (when (get-buffer lispm-bar-buffer-name)
           (kill-buffer lispm-bar-buffer-name))))))


(defmacro lispm-test-with-terminal (&rest body)
  "Run BODY in `lispm-test-env' with LispM's terminal in the selected
frame, LispM itself working in `project'; leave the terminal after."
  (declare (indent 0))
  `(lispm-test-env
     (let ((lispm-system-agent-root project)
           (lispm-terminal--frame nil) (lispm-terminal--saved nil)
           (lispm-terminal--listener nil) (lispm-terminal--agent nil)
           (lispm-terminal--recorded nil))
       (unwind-protect
           (progn (lispm-terminal) ,@body)
         (lispm-terminal-quit)))))

(provide 'lispm-test-helpers)
;;; lispm-test-helpers.el ends here
