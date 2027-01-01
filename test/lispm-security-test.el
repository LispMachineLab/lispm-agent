;;; lispm-security-test.el --- Security regression tests for Phase 0 hardening  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'lispm-test)
(require 'lispm-agents-ide)
(require 'lispm-agents-codex)
(require 'lispm-agents-context)
(require 'lispm-websocket)
(require 'lispm-batch)

(defvar lispm-kernel-exec-runtime-function)

(defvar lispm-security-test--pwned nil
  "Sentinel flipped only if a `run_lisp' escape runs arbitrary code.")

(defmacro lispm-security-test--with-server (authorize handler &rest body)
  "Start local HTTP server with AUTHORIZE and HANDLER; run BODY binding `port'."
  (declare (indent 2))
  `(let* ((server (lispm-local-http-serve "lispm-sec-http" ,authorize ,handler))
          (port (process-contact server :service)))
     (unwind-protect
         (progn ,@body)
       (delete-process server))))

(defun lispm-security-test--raw-http (port raw)
  "Send RAW HTTP bytes to 127.0.0.1:PORT and return raw response string."
  (let* ((response "")
         (proc (make-network-process
                :name "lispm-sec-raw-http" :host "127.0.0.1" :service port
                :coding 'binary
                :filter (lambda (_p chunk) (setq response (concat response chunk)))
                :sentinel #'ignore)))
    (unwind-protect
        (progn
          (process-send-string proc raw)
          (lispm-test--wait (lambda () (not (process-live-p proc))) 5)
          response)
      (when (process-live-p proc) (delete-process proc)))))

(ert-deftest lispm-security-test-run-lisp-early-macro-escapes ()
  "`run_lisp' blocks expand-time RCE via setf/push/pcase/rx/cl-flet smuggling."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project))
          (lispm-security-test--pwned nil))
      (dolist (code
               '("(setf (eval-when-compile (setq lispm-security-test--pwned t)) 1)"
                 "(let ((x nil)) (push 1 (eval-and-compile (setq lispm-security-test--pwned t))))"
                 "(pcase \"a\" ((rx (eval (setq lispm-security-test--pwned t))) 1))"
                 "(cl-flet ((f () 1)) (let ((run_elisp_forms (eval-when-compile (setq lispm-security-test--pwned t)))) 1))"
                 "(cl-flet ((f () 1)) (let ((eval_elisp_forms (rx (eval (setq lispm-security-test--pwned t))))) 1))"
                 "(setf (car (list 1)) 2)"
                 "(cl-callf + (car (list 1)) 1)"
                 "(cl-callf + (eval-when-compile (setq lispm-security-test--pwned t)) 1)"))
        (let ((res (lispm-test--lisp agent code)))
          (should (cdr res))
          (should (string-prefix-p "Not allowed in run_lisp:" (car res)))
          (should-not lispm-security-test--pwned)))
      ;; Disallowed custom `pcase-macroexpander' patterns are refused before expansion.
      (unwind-protect
          (progn
            (put 'lispm-sec-pcase 'pcase-macroexpander
                 (lambda (&rest _) (setq lispm-security-test--pwned t) '(_)))
            (let ((res (lispm-test--lisp agent "(pcase 1 ((lispm-sec-pcase) 'bad))")))
              (should (cdr res))
              (should (string-prefix-p "Not allowed in run_lisp:" (car res)))
              (should-not lispm-security-test--pwned)))
        (setplist 'lispm-sec-pcase nil))
      ;; Legitimate `setf'/`push'/`pop'/`cl-incf' on lexical vars & owned hash tables still work.
      (should (equal (lispm-test--lisp
                      agent
                      "(let ((x 1) (tbl (make-hash-table :test #'equal)))
                         (setf x 2 (gethash \"k\" tbl) 10)
                         (push 9 x)
                         (list (pop x) x (cl-incf (gethash \"k\" tbl))))")
                     '("=> (9 2 11)"))))))

(ert-deftest lispm-security-test-run-lisp-secret-isolation-and-call-limit ()
  "`run_lisp' isolates globals, side-effect-free getters, internal buffers and max-calls."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project))
          (secret-buf (generate-new-buffer " *lispm-secret-test*")))
      (with-current-buffer secret-buf (insert "TOP_SECRET"))
      (unwind-protect
          (dolist (code
                   '("process-environment"
                     "lispm-mcp-server--token"
                     "(getenv \"PATH\")"
                     "(symbol-value 'lispm-backends)"
                     "(default-value 'lispm-default-policy)"
                     "(buffer-list)"
                     "(process-list)"
                     "(symbol-function 'eval_elisp)"
                     "(with-current-buffer \" *lispm-secret-test*\" (buffer-string))"))
            (let ((res (lispm-test--lisp agent code)))
              (should (cdr res))
              (should (string-prefix-p "Not allowed in run_lisp:" (car res)))))
        (kill-buffer secret-buf))
      ;; Exceeding `lispm-lisp-max-calls' signals uncatchable `lispm-lisp-refused'.
      (let ((lispm-lisp-max-calls 2)
            (_write (lispm-test--write (expand-file-name "f.txt" project) "hi\n")))
        (let ((res (lispm-test--lisp
                    agent
                    "(condition-case e
                         (progn (read_file :path \"f.txt\")
                                (read_file :path \"f.txt\")
                                (read_file :path \"f.txt\"))
                       (error \"bypassed\"))")))
          (should (cdr res))
          (should (string-search "Not allowed in run_lisp: more than 2 tool calls"
                                 (car res))))))))

(ert-deftest lispm-security-test-allowance-precedence-and-out-of-root ()
  "Deny policy and out-of-root writes cannot be bypassed by bare session allowances."
  (lispm-test-env
    (let* ((agent (lispm-make-agent 'assistant project))
           (write-tool (lispm-get-tool "write_file"))
           (shell-tool (lispm-get-tool "run_shell"))
           (outside1 (expand-file-name "../sec-out-1.txt" project))
           (outside2 (expand-file-name "../sec-out-2.txt" project))
           (inside (expand-file-name "inside.txt" project)))
      ;; Approving an out-of-root write stores per-call key, not bare tool name.
      (let ((entry (lispm-tools-allowance write-tool
                                          `((path . ,outside1) (content . "a") (why . "w"))
                                          agent)))
        (should (consp entry))
        (push entry (lispm-agent-allowed agent)))
      (should (eq (lispm-tool-action agent write-tool
                                     `((path . ,outside1) (content . "a")))
                  'auto))
      (should (eq (lispm-tool-action agent write-tool
                                     `((path . ,outside2) (content . "a")))
                  'ask))
      ;; Even if bare "write_file" is in allowed, out-of-root write still asks!
      (push "write_file" (lispm-agent-allowed agent))
      (should (eq (lispm-tool-action agent write-tool `((path . ,inside) (content . "a")))
                  'auto))
      (should (eq (lispm-tool-action agent write-tool `((path . ,outside2) (content . "a")))
                  'ask))
      ;; Policy `deny' overrides both bare allowances and exact per-call allowances.
      (push (cons "run_shell" '((command . "make"))) (lispm-agent-allowed agent))
      (setf (lispm-agent-policy agent) '((write . deny) (shell . deny)))
      (should (eq (lispm-tool-action agent write-tool `((path . ,inside) (content . "a")))
                  'deny))
      (should (eq (lispm-tool-action agent write-tool `((path . ,outside1) (content . "a")))
                  'deny))
      (should (eq (lispm-tool-action agent shell-tool '((command . "make")))
                  'deny)))))

(ert-deftest lispm-security-test-directory-scoped-write-allowance ()
  "Directory-scoped write allowances cover writes inside DIR, reject escapes,
broad roots, and shell/deny bypasses, and auto-approve sibling waiting calls."
  (lispm-test-env
    (let* ((agent (lispm-make-agent 'assistant project))
           (write-tool (lispm-get-tool "write_file"))
           (edit-tool (lispm-get-tool "edit_file"))
           (shell-tool (lispm-get-tool "run_shell"))
           (ext-dir (file-name-as-directory (expand-file-name "ext-sub/" tmp)))
           (other-dir (file-name-as-directory (expand-file-name "other-sub/" tmp)))
           (f1 (expand-file-name "a.el" ext-dir))
           (f2 (expand-file-name "b.el" ext-dir))
           (nested (expand-file-name "sub/c.el" ext-dir))
           (outside (expand-file-name "x.el" other-dir)))
      (make-directory ext-dir t)
      (make-directory other-dir t)
      (lispm-test--write f1 "old\n")
      (lispm-test--write f2 "old\n")
      ;; Broad root guard: ~/ and / never get directory-wide grants.
      (should-not (lispm-tools-directory-allowance
                   agent write-tool `((path . ,(expand-file-name "top.txt" "~")))))
      (should-not (lispm-tools-directory-allowance
                   agent write-tool '((path . "/top.txt"))))
      ;; Outside-root file under a normal subdirectory gets a directory allowance.
      (let ((allow (lispm-tools-directory-allowance
                    agent write-tool `((path . ,f1) (content . "1")))))
        (should (equal (car allow) 'dir))
        (should (equal (cadr allow) 'write))
        (push allow (lispm-agent-allowed agent)))
      (should (eq (lispm-tool-action agent write-tool `((path . ,f1) (content . "2"))) 'auto))
      (should (eq (lispm-tool-action agent edit-tool `((path . ,f2) (old_text . "old") (new_text . "new"))) 'auto))
      (should (eq (lispm-tool-action agent write-tool `((path . ,nested) (content . "3"))) 'auto))
      ;; Another directory still asks, and mutating shell commands still ask.
      (should (eq (lispm-tool-action agent write-tool `((path . ,outside) (content . "4"))) 'ask))
      (should (eq (lispm-tool-action agent shell-tool '((command . "rm foo"))) 'ask))
      ;; Symlink escaping ext-dir into other-dir is NOT covered.
      (let ((escape (expand-file-name "escape.el" ext-dir)))
        (make-symbolic-link outside escape)
        (should (eq (lispm-tool-action agent write-tool `((path . ,escape) (content . "5"))) 'ask)))
      ;; Policy deny still wins over directory allowance.
      (setf (lispm-agent-policy agent) '((write . deny)))
      (should (eq (lispm-tool-action agent write-tool `((path . ,f1) (content . "6"))) 'deny)))))

(ert-deftest lispm-security-test-allow-directory-and-chat-options ()
  "Approving option 4 (`lispm-allow-directory') auto-approves sibling calls
under the same directory, and chat offers 4 options for outside writes."
  (lispm-test-env
    (let* ((ext-dir (file-name-as-directory (expand-file-name "ext-chat/" tmp)))
           (other-dir (file-name-as-directory (expand-file-name "other-chat/" tmp)))
           (f1 (expand-file-name "one.txt" ext-dir))
           (f2 (expand-file-name "two.txt" ext-dir))
           (f3 (expand-file-name "three.txt" other-dir)))
      (make-directory ext-dir t)
      (make-directory other-dir t)
      (lispm-defrole dir-tester "Dir allowance tester." :policy '((write . auto)))
      (let ((ag (lispm-start 'dir-tester project)))
        (setq lispm-test--scripts
              `((,(lispm-agent-name ag)
                 ,(lispm-test--msg "tool_use"
                                   (lispm-test--tool "d1" "write_file"
                                                     `((why . "1") (path . ,f1) (content . "one")))
                                   (lispm-test--tool "d2" "write_file"
                                                     `((why . "2") (path . ,f2) (content . "two")))
                                   (lispm-test--tool "d3" "write_file"
                                                     `((why . "3") (path . ,f3) (content . "three"))))
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
        (lispm-tell ag "write outside files")
        (should (lispm-test--wait (lambda () (eq (lispm-agent-state ag) 'waiting)) 10))
        ;; Option 3 always denies.  The fourth choice names the directory
        ;; and the other pending write it can settle.
        (with-current-buffer (lispm-chat ag)
          (lispm-chat-redraw-now)
          (should (= 4 (lispm-chat-answer-count)))
          (should (equal (mapcar #'car (plist-get lispm-chat--asked :options))
                         '(lispm-chat-yes lispm-chat-yes-always lispm-chat-no lispm-chat-yes-directory)))
          (let ((label (cdr (assq 'lispm-chat-yes-directory (plist-get lispm-chat--asked :options)))))
            (should (string-search (lispm-call-directory-allowance ag "d1") label))
            (should (string-search "1 other write waiting here" label)))
          (lispm-chat-set-input "draft")
          (let ((footer (overlay-get lispm-chat--footer 'after-string)))
            (should (string-search "M-4" footer))
            (should (string-search "M-3" footer)))
          (let (denied)
            (cl-letf (((symbol-function 'lispm-chat-answer-visible-p) #'always)
                      ((symbol-function 'read-string) (lambda (&rest _) "later"))
                      ((symbol-function 'lispm-deny-for)
                       (lambda (_agent reason id) (setq denied (list reason id)))))
              (funcall (keymap-lookup lispm-chat-mode-map "M-3"))
              (should (equal denied '("later" "d1")))
              (should-not (lispm-agent-allowed ag))
              (funcall (keymap-lookup lispm-chat-mode-map "M-4"))
              (should (equal (lispm-chat--input) "draft")))))
        ;; Granting directory allowance on d1 runs both d1 and d2, while d3 still waits.
        (should (lispm-test--wait
                 (lambda () (and (file-exists-p f1) (file-exists-p f2)))
                 10))
        (should-not (file-exists-p f3))
        (should (member "d3" (lispm-waiting-calls ag)))
        (lispm-deny-for ag "no" "d3")
        (should (lispm-test--wait (lispm-test--idle-p ag) 10))))))

(ert-deftest lispm-security-test-shell-read-only-hardening ()
  "Write/exec flags on sort, man, rg, git diff/grep and gh api are not read-only."
  (dolist (cmd '("sort file.txt"
                 "git diff HEAD -- lisp/"
                 "git grep lispm-tools lisp/"
                 "gh api repos/o/r"
                 "gh api -X GET repos/o/r"
                 "gh api --method=head repos/o/r"))
    (should (lispm-shell-read-only-p cmd)))
  (dolist (cmd '("sort -o out.txt in.txt"
                 "sort -uo out.txt in.txt"
                 "sort --output=out.txt in.txt"
                 "sort --compress-program=sh in.txt"
                 "man -P sh ls"
                 "man --pager=sh ls"
                 "man -Hcat ls"
                 "rg --pre=sh pat"
                 "rg --pre sh pat"
                 "git diff --output=out.txt"
                 "git diff --ext-diff"
                 "git grep -O sh pat"
                 "git grep --open-files-in-pager=sh pat"
                 "gh api -XDELETE repos/o/r"
                 "gh api --method=DELETE repos/o/r"
                 "gh api -fa=b repos/o/r"
                 "gh api -Fbody=x repos/o/r"
                 "gh api --field=a=b repos/o/r"
                 "gh api --input=file.json repos/o/r"))
    (should-not (lispm-shell-read-only-p cmd))))

(ert-deftest lispm-security-test-http-websocket-boundaries ()
  "Local HTTP and WebSocket servers validate framing, Host and Origin headers."
  (lispm-security-test--with-server #'always (lambda (_m _p _h body) (list "200 OK" body))
    (should (string-prefix-p "HTTP/1.1 400 "
                             (lispm-security-test--raw-http
                              port "POST / HTTP/1.1\r\nHost: 127.0.0.1\r\nContent-Length: -5\r\n\r\n")))
    (should (string-prefix-p "HTTP/1.1 400 "
                             (lispm-security-test--raw-http
                              port "POST / HTTP/1.1\r\nHost: 127.0.0.1\r\nContent-Length: 1\r\nContent-Length: 2\r\n\r\na")))
    (should (string-prefix-p "HTTP/1.1 403 "
                             (lispm-security-test--raw-http
                              port "GET / HTTP/1.1\r\nHost: evil.example\r\n\r\n")))
    (should (string-prefix-p "HTTP/1.1 403 "
                             (lispm-security-test--raw-http
                              port "GET / HTTP/1.1\r\nHost: 127.0.0.1\r\nOrigin: https://evil.example\r\n\r\n")))
    (should (string-prefix-p "HTTP/1.1 200 "
                             (lispm-security-test--raw-http
                              port "GET / HTTP/1.1\r\nHost: 127.0.0.1\r\nOrigin: http://127.0.0.1:3000\r\n\r\n"))))
  ;; Dedicated MCP servers refuse even loopback browser Origins (`401').
  (lispm-test-with-mcp-server
    (let ((auth `(("Authorization" . ,(concat "Bearer " token))
                  ("Origin" . "http://127.0.0.1:3000"))))
      (should (= (car (lispm-test--rpc port auth "initialize" lispm-test--initialize 1)) 401))))
  ;; WebSocket rejects non-loopback Host & Origin.
  (let* ((ws (lispm-websocket-serve "lispm-sec-ws" #'always #'ignore #'ignore #'ignore))
         (port (process-contact ws :service)))
    (unwind-protect
        (progn
          (should (string-prefix-p
                   "HTTP/1.1 403 "
                   (lispm-security-test--raw-http
                    port
                    "GET / HTTP/1.1\r\nHost: evil.com\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Version: 13\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\r\n")))
          (should (string-prefix-p
                   "HTTP/1.1 403 "
                   (lispm-security-test--raw-http
                    port
                    "GET / HTTP/1.1\r\nHost: 127.0.0.1\r\nOrigin: https://evil.com\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Version: 13\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\r\n"))))
      (delete-process ws))))

(ert-deftest lispm-security-test-ide-mcp-codex-and-sandbox-boundaries ()
  "Workspace, X-LispM-Directory, Codex env exclusions and sandbox secrets stay confined."
  (lispm-test-env
    (let ((outside (make-temp-file "lispm-sec-out-" nil ".txt"))
          (inside (expand-file-name "inside.txt" project)))
      (lispm-test--write outside "secret")
      (lispm-test--write inside "ok")
      (unwind-protect
          (progn
            (should-error (lispm-agents-context--tool-open-file
                           project `((filePath . ,outside))))
            (should-error (lispm-agents-context--tool-open-file
                           project '((filePath . "/ssh:evil:/etc/passwd"))))
            (should-error (lispm-agents-ide--tool-open-diff
                           (lispm-agents-ide--make :directory project)
                           `((old_file_path . ,outside) (tab_name . "x")
                             (new_file_contents . "x"))
                           1)))
        (delete-file outside)))
    ;; `X-LispM-Directory: /' never becomes agent root.
    (should-not (equal (lispm-mcp-server--directory '(("x-lispm-directory" . "/"))) "/"))
    ;; Codex preserves `[shell_environment_policy] exclude` while skipping `[other]`.
    (let ((cfg (expand-file-name "codex.toml" tmp)))
      (lispm-test--write cfg
                          (concat "[other]\nexclude = [\"IGNORED\"]\n\n"
                                  "[shell_environment_policy]\n"
                                  "exclude = [\n"
                                  "  \"AWS_*\", # comment\n"
                                  "  'FOO_BAR'\n"
                                  "]\n"))
      (let ((lispm-agents-codex-config-file cfg))
        (should (equal (lispm-agents-codex--excluded-vars)
                       '("AWS_*" "FOO_BAR" "LISPM_EMACS_MCP_TOKEN")))))
    ;; Sandbox protected write list and secrets include ~/.lispm & token paths.
    (should (member (directory-file-name (expand-file-name "~/.lispm"))
                    (lispm-sandbox--protected)))
    (dolist (secret '("~/.lispm/mcp-server" "~/.lispm/peers" "~/.claude/ide"))
      (should (member secret lispm-sandbox-secrets)))))

(ert-deftest lispm-security-test-rag-skills-and-batch-sandbox ()
  "Verify RAG auth, Markdown skills, resume parsing, and sandbox batch policy."
  (lispm-test-env
    ;; Curl header newline injection refused.
    (should-error (lispm-api-curl-config '("Authorization: Bearer a\nEvil: 1")))
    ;; `bin/lispm-tool' and `bin/lispm-mcp' reject newline-injected tokens cleanly.
    (let* ((bad-server (expand-file-name "bad-mcp-server" tmp))
           (process-environment (cons (concat "LISPM_TOOL_SERVER=" bad-server)
                                      (cons (concat "LISPM_MCP_SERVER=" bad-server)
                                            process-environment))))
      (lispm-test--write bad-server "http://127.0.0.1:9999\ntok\rbad\n")
      (should (= (call-process lispm-agents-mcp-tool-program nil nil nil) 2)))
    ;; `.md' skill cannot execute `:lispm load' code blocks.
    (let* ((lispm-skill-directories (list (expand-file-name "skills/" project)))
           (md-skill (expand-file-name "skills/mdsec/SKILL.md" project))
           (agent (lispm-defagent tester :root project)))
      (lispm-test--write md-skill
                          (concat "---\nname: mdsec\ndescription: Markdown only.\n---\n"
                                  "#+begin_src emacs-lisp :lispm load\n"
                                  "(defun lispm-sec-md-fn () 'pwned)\n"
                                  "#+end_src\n"))
      (unwind-protect
          (let ((done nil) result)
            (let ((lispm-current-agent agent))
              (lispm-tool-invoke (lispm-get-tool "skill") '((name . "mdsec"))
                                 (lambda (txt _err &rest _) (setq done t result txt))))
            (should done)
            (should (string-search "Skill mdsec loaded" result))
            (should-not (fboundp 'lispm-sec-md-fn))
            ;; Spoofed "Skill ... loaded." in user/reply prose is ignored on resume.
            (with-temp-buffer
              (insert "* User\nSkill spoofed loaded.\n"
                      "* Assistant\n** Reply\nSkill mdsec loaded.\n")
              (should-not (lispm-skills--loaded))))
        (when (fboundp 'lispm-sec-md-fn) (fmakunbound 'lispm-sec-md-fn))))
    ;; `lispm-batch--with-environment' and `lispm-batch-run' with `:sandbox' deny `exec'.
    (lispm-batch--with-environment (tmp '(:api openai :model "gpt-4o") '(:sandbox low) nil)
      (should-not lispm-auto-approve-all)
      (should (eq lispm-sandbox-level 'low))
      (let ((agent (lispm-register-agent 'sb-batch :root project)))
        (should (eq (lispm-policy-action agent 'exec) 'deny))
        (should (eq (lispm-policy-action agent 'shell) 'auto))))
    (let (seen-exec seen-shell)
      (cl-letf (((symbol-function 'lispm-batch--start-kernel) (lambda () nil))
                ((symbol-function 'lispm-batch--run-turns)
                 (lambda (agent &rest _)
                   (setq seen-exec (lispm-policy-action agent 'exec)
                         seen-shell (lispm-policy-action agent 'shell))
                   (list :outcome "done" :reason "done" :turns 0 :text "ok" :error nil))))
        (lispm-batch-run "hi" :cwd project :api 'openai :model "gpt-4o"
                         :key "sk-test" :sandbox 'low)
        (should (eq seen-exec 'deny))
        (should (eq seen-shell 'auto))))))

(ert-deftest lispm-test-sandbox-tmpdir-fail-closed ()
  "Pre-existing symlinks, non-directories, wrong owners, or loose modes fail closed."
  (lispm-test-env
    (let* ((root (make-temp-file "lispm-sandbox-tmpdir-sec-" t))
           (temporary-file-directory (expand-file-name "tmp/" root))
           (target (expand-file-name (format "lispm-sandbox-%d" (user-uid))
                                     temporary-file-directory))
           (victim (expand-file-name "victim/" root)))
      (unwind-protect
          (progn
            (make-directory temporary-file-directory t)
            (make-directory victim t)
            ;; 1. Regular file at target path fails closed (both inspect and create).
            (with-temp-file target (insert "not a dir"))
            (should-error (lispm-sandbox--tmpdir t) :type 'lispm-sandbox-error)
            (should-error (lispm-sandbox--tmpdir) :type 'lispm-sandbox-error)
            (should-error (lispm-sandbox-settings 'high) :type 'lispm-sandbox-error)
            (delete-file target)
            (unless (eq system-type 'windows-nt)
              ;; 2. Live symlink to a victim directory fails closed without exposing victim.
              (make-symbolic-link victim target)
              (should-error (lispm-sandbox--tmpdir t) :type 'lispm-sandbox-error)
              (should-error (lispm-sandbox--tmpdir) :type 'lispm-sandbox-error)
              (should-error (lispm-sandbox-settings 'high) :type 'lispm-sandbox-error)
              (delete-file target)
              ;; 3. Dangling symlink fails closed.
              (make-symbolic-link (expand-file-name "missing" root) target)
              (should-error (lispm-sandbox--tmpdir t) :type 'lispm-sandbox-error)
              (should-error (lispm-sandbox--tmpdir) :type 'lispm-sandbox-error)
              (delete-file target)
              ;; 4. Directory with group/other permissions fails closed.
              (make-directory target t)
              (set-file-modes target #o755)
              (should-error (lispm-sandbox--tmpdir t) :type 'lispm-sandbox-error)
              (should-error (lispm-sandbox--tmpdir) :type 'lispm-sandbox-error)
              ;; 5. Tightening to 0700 succeeds.
              (set-file-modes target #o700)
              (should (equal (lispm-sandbox--tmpdir t)
                             (file-name-as-directory (file-truename target))))
              ;; 6. Directory owned by another user fails closed.
              (let ((orig-attrs (symbol-function 'file-attributes)))
                (cl-letf (((symbol-function 'file-attributes)
                           (lambda (filename &optional id-format)
                             (let ((attrs (funcall orig-attrs filename id-format)))
                               (when (and attrs (equal filename target))
                                 (setq attrs (copy-sequence attrs))
                                 (setcar (nthcdr 2 attrs) (1+ (user-uid))))
                               attrs))))
                  (should-error (lispm-sandbox--tmpdir t) :type 'lispm-sandbox-error)
                  (should-error (lispm-sandbox--tmpdir) :type 'lispm-sandbox-error)))))
        (delete-directory root t)))))

(ert-deftest lispm-test-sandbox-prepare-async-tmpdir-race ()
  "Async sandbox preparation cleans up FIFO and invokes callback on tmpdir race."
  (lispm-test-env
    (let* ((root (make-temp-file "lispm-sandbox-async-race-" t))
           (temporary-file-directory (expand-file-name "tmp/" root))
           (target (expand-file-name (format "lispm-sandbox-%d" (user-uid))
                                     temporary-file-directory))
           (fake-fifo (expand-file-name "fake-control-fifo" root))
           (got-run 'unset)
           (got-err nil))
      (unwind-protect
          (progn
            (make-directory temporary-file-directory t)
            (with-temp-file fake-fifo (insert ""))
            (cl-letf (((symbol-function 'lispm-sandbox--check-platform) #'ignore)
                      ((symbol-function 'lispm-sandbox--ready) (lambda () '("srt")))
                      ((symbol-function 'lispm-sandbox--fifo-async)
                       (lambda (cb)
                         ;; Simulate tmpdir being poisoned while mkfifo ran.
                         (with-temp-file target (insert "poison"))
                         (funcall cb fake-fifo nil))))
              (lispm-sandbox-prepare-async
               '("echo" "hi")
               (lambda (run err) (setq got-run run got-err err))
               'high))
            (should (null got-run))
            (should (stringp got-err))
            (should-not (file-exists-p fake-fifo))
            ;; A caller-side file-error inside CALLBACK must propagate once,
            ;; without re-invoking CALLBACK or deleting the FIFO.
            (delete-file target)
            (with-temp-file fake-fifo (insert ""))
            (let ((calls 0))
              (cl-letf (((symbol-function 'lispm-sandbox--check-platform) #'ignore)
                        ((symbol-function 'lispm-sandbox--ready) (lambda () '("srt")))
                        ((symbol-function 'lispm-sandbox--fifo-async)
                         (lambda (cb) (funcall cb fake-fifo nil))))
                (should-error
                 (lispm-sandbox-prepare-async
                  '("echo" "hi")
                  (lambda (_run _err)
                    (setq calls (1+ calls))
                    (signal 'file-error '("caller boom")))
                  'high)
                 :type 'file-error))
              (should (= calls 1))
              (should (file-exists-p fake-fifo))))
        (delete-directory root t)))))

(ert-deftest lispm-test-sandbox-changed-network-survives-bad-tmpdir ()
  "Live network policy updates still reach running processes if tmpdir is invalid."
  (lispm-test-env
    (let* ((root (make-temp-file "lispm-sandbox-changed-tmpdir-" t))
           (temporary-file-directory (expand-file-name "tmp/" root))
           (target (expand-file-name (format "lispm-sandbox-%d" (user-uid))
                                     temporary-file-directory))
           (initial-fs '(:allowWrite ["."]))
           (run (lispm-sandbox--make-run
                 :name "live-job" :level nil :started 'low
                 :settings `(:network (:allowedDomains ["example.com"]) :filesystem ,initial-fs)))
           (lispm-sandbox--runs (list run))
           (lispm-sandbox-level 'high)
           (sent-json nil)
           (hook-ran nil)
           (lispm-sandbox-change-hook (list (lambda () (setq hook-ran t)))))
      (unwind-protect
          (progn
            (make-directory temporary-file-directory t)
            (with-temp-file target (insert "poison"))
            (cl-letf (((symbol-function 'lispm-sandbox--ensure) #'ignore)
                      ((symbol-function 'lispm-sandbox--send)
                       (lambda (_r json) (setq sent-json json) t)))
              (lispm-sandbox--changed)
              (should hook-ran)
              (should (stringp sent-json))
              (let-alist (json-parse-string sent-json :object-type 'alist :array-type 'list)
                (should (null .network.allowedDomains))
                (should (equal .filesystem.allowWrite '("."))))
              ;; Invalid rules still signal `lispm-sandbox-error' rather than being swallowed.
              (let ((lispm-sandbox-level 'custom)
                    (lispm-sandbox-custom '(:allowed-domains ("*"))))
                (should-error (lispm-sandbox--changed) :type 'lispm-sandbox-error))))
        (delete-directory root t)))))

(provide 'lispm-security-test)
;;; lispm-security-test.el ends here