;;; lispm-sandbox-test.el --- Tests for shell commands, sandbox, and services  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for shell commands, sandbox, and services.

;;; Code:

(require 'lispm-test-helpers)

;;;; Shell commands and remote roots

(ert-deftest lispm-test-shell-class ()
  "Shell commands have a class of their own, apart from Lisp.  A policy
that does not name it gives it what it gives exec, as ceilings recorded
before the split do."
  (lispm-test-env
    (let ((shell (lispm-get-tool "run_shell"))
          (elisp (lispm-get-tool "eval_elisp"))
          (action (lambda (policy class)
                    (let ((agent (lispm-make-agent 'assistant project)))
                      (setf (lispm-agent-policy agent) policy)
                      (lispm-policy-action agent class)))))
      (should (eq (lispm-tool-permission shell) 'shell))
      (should (eq (lispm-tool-permission elisp) 'exec))
      ;; Its calls say why, as those of exec do.
      (should (assq 'why (alist-get 'properties (alist-get 'input_schema (lispm-tool-schema shell)))))
      ;; Both ask by default, but for a command that only reads.
      (let ((agent (lispm-make-agent 'assistant project)))
        (should (eq (lispm-tool-action agent shell '((command . "make"))) 'ask))
        (should (eq (lispm-tool-action agent shell '((command . "ls"))) 'auto))
        (should (eq (alist-get 'shell (lispm-policy agent)) 'ask)))
      ;; A policy naming exec alone governs shell commands too ...
      (should (eq (funcall action '((exec . auto)) 'shell) 'auto))
      (should (eq (funcall action '((exec . deny)) 'shell) 'deny))
      ;; ... and one naming shell sets them apart.
      (should (eq (funcall action '((shell . auto)) 'shell) 'auto))
      (should (eq (funcall action '((shell . auto)) 'exec) 'ask))
      (should (eq (funcall action '((shell . deny) (exec . auto)) 'shell) 'deny))
      ;; So does a default policy customized before the split.
      (let ((lispm-default-policy '((read . auto) (exec . auto))))
        (should (eq (funcall action nil 'shell) 'auto)))
      ;; A ceiling recorded before the split bounds shell commands as it
      ;; bounds Lisp; one recorded since, by its own entry.
      (let ((agent (lispm-make-agent 'assistant project))
            (caller (lispm-make-agent 'assistant project)))
        (setf (lispm-agent-policy agent) '((shell . auto) (exec . auto))
              (lispm-agent-ceiling agent) '((read . auto) (exec . ask)))
        (should (eq (lispm-policy-action agent 'shell) 'ask))
        (setf (lispm-agent-policy caller) '((shell . auto)))
        (setf (lispm-agent-ceiling agent) (lispm-policy caller))
        (should (eq (alist-get 'shell (lispm-agent-ceiling agent)) 'auto))
        (should (eq (lispm-policy-action agent 'shell) 'auto))
        (should (eq (lispm-policy-action agent 'exec) 'ask))))))

(ert-deftest lispm-test-shell-allowance ()
  "Approving a shell command for good allows that exact command, unless the
agent's root is on another machine: there, the tool.  Lisp, which runs in
Emacs wherever the root is, is allowed call by call."
  (lispm-test-env
    (let ((agent (lispm-make-agent 'assistant project))
          (shell (lispm-get-tool "run_shell"))
          (input '((why . "w") (command . "make"))))
      (should (equal (lispm-tools-allowance shell input agent) '("run_shell" (command . "make"))))
      (should (equal (lispm-tools-allowance shell input) '("run_shell" (command . "make"))))
      ;; Remote, but this machine.
      (dolist (root (list "/sudo::/srv/" "/su::/srv/" "/ssh:localhost:/srv/"
                          (format "/ssh:%s:/srv/" (system-name))))
        (setf (lispm-agent-root agent) root)
        (should-not (lispm-tools-elsewhere-p root))
        (should (consp (lispm-tools-allowance shell input agent))))
      (dolist (root '("/ssh:vm:/work/" "/docker:box:/work/"))
        (setf (lispm-agent-root agent) root)
        (should (lispm-tools-elsewhere-p root))
        (should (equal (lispm-tools-allowance shell input agent) "run_shell"))
        (should (equal (lispm-tools-allowance (lispm-get-tool "eval_elisp") '((code . "1")) agent)
                       '("eval_elisp" (code . "1"))))))))

(ert-deftest lispm-test-shell-allowance-call-key ()
  "Remembering a command does not depend on argument order or its timeout.
The command stays exact, and stricter checks still ask."
  (lispm-test-env
    (let* ((agent (lispm-make-agent 'assistant project))
           (shell (lispm-get-tool "run_shell"))
           (lispm-sandbox-level 'none)
           (input '((timeout . 30) (why . "Build") (command . "make")))
           (original (copy-tree input)))
      (should (eq (lispm-tool-action agent shell input) 'ask))
      (push (lispm-tools-allowance shell input agent) (lispm-agent-allowed agent))
      (should (equal input original))
      (dolist (again '(((command . "make") (timeout . 30) (why . "Build again"))
                       ((timeout . 60) (command . "make"))
                       ((command . "make"))
                       ((command . "make") (timeout . :null))))
        (should (eq (lispm-tool-action agent shell again) 'auto)))
      (dolist (other '(((command . "make test") (timeout . 30))
                       ((command . "make ") (timeout . 30))
                       ((command . "make") (directory . "/tmp"))
                       ((command . "make") (timeout . "invalid"))))
        (should (eq (lispm-tool-action agent shell other) 'ask)))
      (let ((lispm-tool-action-functions (list (lambda (&rest _) '(ask . "Check again.")))))
        (should (equal (lispm-tool-decision agent shell '((command . "make") (timeout . 60)))
                       '(ask "Check again."))))
      ;; An allowance made before keys were normalized survives a code
      ;; reload in this Emacs; its data is neither rewritten nor widened.
      (setf (lispm-agent-allowed agent) '(("run_shell" (timeout . 30) (command . "make"))))
      (should (eq (lispm-tool-action agent shell '((command . "make"))) 'auto))
      (should (eq (lispm-tool-action agent shell '((command . "make test"))) 'ask))
      (should (equal (lispm-agent-allowed agent)
                     '(("run_shell" (timeout . 30) (command . "make"))))))))

(ert-deftest lispm-test-allowance-call-key-conservative ()
  "Exact approvals preserve duplicate arguments, nested values and code.
Only program-running tools treat timeout as an execution limit rather than input."
  (lispm-test-env
    (let* ((agent (lispm-make-agent 'assistant project))
           (tool (lispm-tool--create :name "custom_exec" :permission 'exec))
           (input '((payload (a . 1) (b . 2)) (timeout . 30) (code . "(+ 1 2)")))
           (original (copy-tree input)))
      (push (lispm-tools-allowance tool input agent) (lispm-agent-allowed agent))
      (should (equal input original))
      (should (eq (lispm-tool-action agent tool
                                    '((code . "(+ 1 2)") (why . "Again")
                                      (timeout . 30) (payload (a . 1) (b . 2))))
                  'auto))
      (dolist (other '(((payload (b . 2) (a . 1)) (timeout . 30) (code . "(+ 1 2)"))
                       ((payload (a . 1) (b . 2)) (timeout . 60) (code . "(+ 1 2)"))
                       ((payload (a . 1) (b . 2)) (timeout . 30) (code . "(+ 1  2)"))))
        (should (eq (lispm-tool-action agent tool other) 'ask)))
      (let ((shell (lispm-get-tool "run_shell"))
            (lispm-sandbox-level 'none)
            (duplicate '((command . "make") (timeout . 30) (timeout . 60))))
        (push (lispm-tools-allowance shell duplicate agent) (lispm-agent-allowed agent))
        (should (eq (lispm-tool-action agent shell duplicate) 'auto))
        (should (eq (lispm-tool-action agent shell '((command . "make") (timeout . 30))) 'ask))
        (should (eq (lispm-tool-action agent shell
                                      '((command . "make") (timeout . 60) (timeout . 30)))
                    'ask))))))

(ert-deftest lispm-test-shell-allowance-sandboxed ()
  "Approving a sandboxed shell command for good allows the tool, as it does
on another machine: a confined command cannot reach Emacs.  The allowance
holds only while the sandbox confines; with the level back at none, each
command asks again.  Lisp stays call by call."
  (lispm-test-env
    (require 'server)
    (let* ((agent (lispm-make-agent 'assistant project))
           (shell (lispm-get-tool "run_shell"))
           (elisp (lispm-get-tool "eval_elisp"))
           (input '((why . "w") (command . "make")))
           (server-socket-dir (expand-file-name "sockets" lispm-directory))
           (server-auth-dir (expand-file-name "auth/" lispm-directory))
           (lispm-sandbox-custom nil))
      (dolist (level '(low middle high custom))
        (let ((lispm-sandbox-level level))
          (should (lispm-sandbox-confines-p))
          (should (lispm-tools-apart-p agent))
          (should (equal (lispm-tools-allowance shell input agent) "run_shell"))
          (should (equal (lispm-tools-allowance elisp '((code . "1")) agent)
                         '("eval_elisp" (code . "1"))))))
      (let ((lispm-sandbox-level 'none))
        (should-not (lispm-sandbox-confines-p))
        (should-not (lispm-tools-apart-p agent))
        (should (equal (lispm-tools-allowance shell input agent) '("run_shell" (command . "make")))))
      ;; Rules that let commands out do not confine.
      (let ((lispm-sandbox-level 'custom))
        (let ((lispm-sandbox-custom '(:apple-events t)))
          (should-not (lispm-sandbox-confines-p))
          (should (consp (lispm-tools-allowance shell input agent))))
        (let ((lispm-sandbox-custom (list :unix-sockets (list server-socket-dir))))
          (should-not (lispm-sandbox-confines-p))
          (should (consp (lispm-tools-allowance shell input agent))))
        (let ((lispm-sandbox-custom '(:unix-sockets ("/var/run/docker.sock"))))
          (should-not (lispm-sandbox-confines-p))
          (should (consp (lispm-tools-allowance shell input agent))))
        (let ((lispm-sandbox-custom '(:local-binding t)))
          (should-not (lispm-sandbox-confines-p))
          (should (consp (lispm-tools-allowance shell input agent)))))
      ;; The sandbox confines this machine's commands: a root on another
      ;; machine is allowed as before, one reached through TRAMP on this
      ;; machine, which the sandbox cannot take, never.
      (let ((lispm-sandbox-level 'low))
        (setf (lispm-agent-root agent) "/ssh:vm:/work/")
        (should (equal (lispm-tools-allowance shell input agent) "run_shell"))
        (setf (lispm-agent-root agent) "/sudo::/srv/")
        (should (consp (lispm-tools-allowance shell input agent)))
        (setf (lispm-agent-root agent) project))
      ;; Allowed under the sandbox, the tool runs unasked while the sandbox
      ;; confines, asks again once the level is none, and runs again
      ;; once the sandbox is back.
      (let ((lispm-sandbox-level 'low))
        (push (lispm-tools-allowance shell input agent) (lispm-agent-allowed agent))
        (should (equal (lispm-agent-allowed agent) '("run_shell")))
        (should (eq (lispm-tool-action agent shell input) 'auto))
        (should (eq (lispm-tool-action agent shell '((command . "rm -rf x"))) 'auto)))
      (let ((lispm-sandbox-level 'none))
        (should (eq (lispm-tool-action agent shell input) 'ask))
        (should (eq (lispm-tool-action agent shell '((command . "rm -rf x"))) 'ask))
        (should (eq (lispm-tool-action agent shell '((command . "ls"))) 'auto))
        ;; Approved for good now, this exact command is allowed, no other.
        (push (lispm-tools-allowance shell input agent) (lispm-agent-allowed agent))
        (should (eq (lispm-tool-action agent shell input) 'auto))
        (should (eq (lispm-tool-action agent shell '((command . "rm -rf x"))) 'ask)))
      (let ((lispm-sandbox-level 'middle))
        (should (eq (lispm-tool-action agent shell '((command . "rm -rf x"))) 'auto)))
      ;; Only shell tools are checked again: another tool allowed as a
      ;; whole stays allowed at any level.
      (push "write_file" (lispm-agent-allowed agent))
      (let ((lispm-sandbox-level 'none))
        (should (eq (lispm-tool-action agent (lispm-get-tool "write_file")
                                       `((path . ,(expand-file-name "f" project)) (content . "x")))
                    'auto))))))

(ert-deftest lispm-test-shell-reads-unasked ()
  "A shell command that only reads is decided as reading is: unasked by
default, where a command that may write asks.  Any doubt asks."
  (lispm-test-env
    (let ((agent (lispm-make-agent 'assistant project))
          (shell (lispm-get-tool "run_shell")))
      (dolist (command '("ls -la" "git status" "git log --oneline -5" "git -C .. diff HEAD~1 -- lisp/"
                         "git branch --merged main" "git tag -l 'v*'" "git config user.name"
                         "git stash list" "git worktree list" "echo hi | wc -l" "ls && git status"
                         "head -20 f\ntail -5 f" "ls 2>/dev/null" "ls 2>&1" "wc -l < file"
                         "grep \">\" f" "grep -r \"a|b\" ." "echo '$(x)'" "echo ${HOME}" "ls *.{el,org}"
                         "find . -name x" "fd pattern" "gh pr view 1" "gh api repos/o/r" "env"
                         "sed -n '282,307p;409,443p' lisp/a.el; sed -n '15760,15848p' test/b.el; git status --short"
                         "sed -n 10,20p f" "sed -ne '/^(defun/p' f" "sed 's/a/b/g' f" "sed -E 's|x|y|;2d' f"
                         "sed -n '/start/,/end/p' f" "sed '$!N;P;D' f" "sed -n '1~2p' f" "sed 's/w/e/' f"
                         "sed --expression='5q' f" "sed -n '/x/{p;q}' f" "zcat f.gz | grep -A18 x"
                         "grep -n defun ../lispm-ui/p.el | head -65; sed -n '50,120p' ../lispm-ui/p.el"
                         "tail -65 /tmp/t.log; grep -n 'FAILED\\|unexpected' /tmp/t.log"
                         "FOO=1 ls" "/bin/ls" "/usr/bin/git status"
                         "/opt/homebrew/bin/timeout 10 git status"
                         "env LC_ALL=C nice -n 5 timeout 10 ls"))
        (should (lispm-shell-read-only-p command))
        (should (eq (lispm-tool-call-permission shell `((command . ,command))) 'read))
        (should (eq (lispm-tool-action agent shell `((command . ,command))) 'auto)))
      (dolist (command '("make" "rm -rf x" "git push" "git commit -m x" "git branch -d x" "git branch foo"
                         "git tag v1" "git config user.name x" "git stash pop" "git worktree add x"
                         "git remote add x y" "git -c core.pager=x log" "ls; rm x" "ls &" "ls > out"
                         "ls >> out" "cat `x`" "ls $(x)" "echo \"$(x)\"" "cat <(ls)" "(ls)" "{ ls; }"
                         "FOO=1" "LD_PRELOAD=x ls" "./ls" "../bin/ls" "/tmp/ls"
                         "ls \"unterminated" "" "   "
                         "find . -delete" "find . -exec rm {} \;" "fd -x rm" "env rm x" "xargs rm"
                         "sh -c ls" "sudo ls" "sed -i s/a/b/ f" "sed -i '' s/a/b/ f" "sed -ni p f"
                         "sed --in-place=.bak s/a/b/ f" "sed 's/a/b/w out' f" "sed -n '/x/w out' f"
                         "sed 's/a/b/e' f" "sed -f script.sed f" "sed 'e rm f' f" "sed" "sed -n"
                         "emacs -Q --batch --eval '(princ 1)'" "gh pr merge 1" "gh pr view 1 --web"
                         "gh api -X POST repos/o/r" "gh api repos/o/r -f a=b"))
        (should-not (lispm-shell-read-only-p command))
        (should (eq (lispm-tool-call-permission shell `((command . ,command))) 'shell))
        (should (eq (lispm-tool-action agent shell `((command . ,command))) 'ask)))
      ;; A call without a command is in the tool's class.
      (should (eq (lispm-tool-call-permission shell nil) 'shell))
      (should (eq (lispm-tool-action agent shell nil) 'ask))
      ;; The user's own readers read too; standard system paths resolve, relative/non-system paths ask.
      (let ((lispm-shell-read-only-programs '(("brew" . t))))
        (should (eq (lispm-tool-action agent shell '((command . "brew list"))) 'auto))
        (should (eq (lispm-tool-action agent shell '((command . "/opt/homebrew/bin/brew list"))) 'auto))
        (should (eq (lispm-tool-action agent shell '((command . "./brew list"))) 'ask))
        (should (eq (lispm-tool-action agent shell '((command . "/tmp/brew list"))) 'ask))
        (should (eq (lispm-tool-action agent shell '((command . "ls"))) 'ask)))
      ;; An agent that may not read may not run a reading command either.
      (setf (lispm-agent-policy agent) '((read . deny) (shell . auto)))
      (should (eq (lispm-tool-action agent shell '((command . "ls"))) 'deny))
      (should (eq (lispm-tool-action agent shell '((command . "make"))) 'auto))
      ;; Approving a reading command for good, where reading asks, allows
      ;; that exact command, as any command on this machine.
      (setf (lispm-agent-policy agent) '((read . ask)))
      (should (eq (lispm-tool-action agent shell '((command . "ls"))) 'ask))
      (should (equal (lispm-tools-allowance shell '((command . "ls")) agent) '("run_shell" (command . "ls")))))))

(ert-deftest lispm-test-shell-read-only-chains ()
  "Directory changes and comments leave every actual command under policy."
  (lispm-test-env
    (let ((agent (lispm-make-agent 'assistant project))
          (shell (lispm-get-tool "run_shell")))
      (dolist (command '("gh repo list LispMachineLab --limit 100 --json name; ls"
                         "cd /tmp && git status" "cd 'a b'; rg needle ."
                         "cd -P -- ../src && git diff" "cd -L .\npwd"
                         "cd -- -directory && ls" "cd - && ls" "cd && pwd"
                         "git status # inspect" "# inspect\ngit status"
                         "ls # $(unknown) ; rm ignored\ngit status"
                         "cd /tmp && # inspect\ngit status"
                         "git status \\\n# inspect\ngit diff"
                         "git sta\\\ntus" "git \"sta\\\ntus\""
                         "printf '%s' '# literal' a#b \\#literal"
                         "cd /tmp && env ls" "cd /tmp && /bin/ls"))
        (should (lispm-shell-read-only-p command))
        (should (eq (lispm-tool-action agent shell `((command . ,command))) 'auto)))
      (dolist (command '("gh repo create x" "gh repo clone o/r" "gh repo list --web"
                         "cd /tmp && rm x" "cd /tmp; git push"
                         "cd /tmp\nrm x" "cd /tmp && ls > out"
                         "cd --help" "cd -q /tmp" "cd old new"
                         "\"c\\d\" /tmp && ls" "git \"sta\\tus\""
                         "cd $(unknown) && ls" "cd `unknown` && ls"
                         "ls # inspect\nrm x" "ls # inspect \\\nrm x"
                         "ls \\\n# inspect\nrm x" "ls # inspect\nr\\\nm x"
                         "cat < /nonexistent\\ #not-comment; unknown-command"
                         "cat < '/nonexistent #not-comment'; unknown-command"
                         "cat < \"/nonexistent #not-comment\"; unknown-command"
                         "cat < $file" "cat <$(unknown-command)" "cat < /tmp/*"
                         "# no command" "cd /tmp && python3 -c 'print(1)'"
                         "cd /tmp && for x in a; do ls; done"
                         "cd /tmp && env rm x" "cd /tmp && ./ls"))
        (should-not (lispm-shell-read-only-p command))
        (should (eq (lispm-tool-action agent shell `((command . ,command))) 'ask))))))

(ert-deftest lispm-test-sandbox-levels ()
  "Each level gives srt settings stricter than the one before; none gives none.
No level lets commands write where Emacs and LispM keep their files."
  (lispm-test-env
    (let ((lispm-sandbox-allowed-domains '("example.com"))
          (lispm-sandbox-secrets '("~/.ssh")))
      (should-not (lispm-sandbox-settings 'none))
      (let-alist (json-parse-string (json-serialize (lispm-sandbox-settings 'low))
                                    :object-type 'alist :array-type 'list)
        (should (member "example.com" .network.allowedDomains))
        (should (member "registry.npmjs.org" .network.allowedDomains))
        (should (equal .filesystem.denyRead (append '("~/.ssh") (lispm-sandbox--server-places))))
        (should (member "." .filesystem.allowWrite))
        (should (member "~/.npm" .filesystem.allowWrite))
        (should (member "/tmp" .filesystem.allowWrite)))
      (let-alist (json-parse-string (json-serialize (lispm-sandbox-settings 'middle))
                                    :object-type 'alist :array-type 'list)
        (should (equal .network.allowedDomains '("example.com")))
        (should (member "/tmp" .filesystem.allowWrite))
        (should-not (member "~/.npm" .filesystem.allowWrite)))
      (let-alist (json-parse-string (json-serialize (lispm-sandbox-settings 'high))
                                    :object-type 'alist :array-type 'list)
        (should (null .network.allowedDomains))
        (should (equal .filesystem.denyRead (append '("~") (lispm-sandbox--server-places))))
        (should (member "." .filesystem.allowRead))
        ;; The project, and the sandbox's own temporary directory.
        (should (equal .filesystem.allowWrite (list "." (lispm-sandbox--tmpdir)))))
      (dolist (level '(low middle high))
        (let* ((filesystem (plist-get (lispm-sandbox-settings level) :filesystem))
               (protected (plist-get filesystem :denyWrite))
               (hidden (plist-get filesystem :denyRead)))
          (should (seq-contains-p protected (directory-file-name (expand-file-name lispm-directory))))
          (should (seq-contains-p protected (directory-file-name
                                             (expand-file-name user-emacs-directory))))
          ;; The Emacs server's socket and keys: neither read nor written.
          (should (lispm-sandbox--server-places))
          (dolist (place (lispm-sandbox--server-places))
            (should (seq-contains-p protected place))
            (should (seq-contains-p hidden place)))))
      (should (equal (lispm-sandbox-settings) (lispm-sandbox-settings lispm-sandbox-level)))
      (should-error (lispm-sandbox-settings 'extreme) :type 'lispm-sandbox-error))))

(ert-deftest lispm-test-sandbox-settings-creates-no-directories ()
  "Inspecting srt's settings makes no directories, even on Linux, where it
looks for srt's `vendor/seccomp' and names the sandbox's temporary directory.
The filesystem is left as it was found; the execution-time helpers still
make the directories they need, readable by the user alone."
  (lispm-test-env
    (let* ((tmp (make-temp-file "lispm-sandbox-settings-" t))
           (lispm-directory (expand-file-name "home/" tmp))
           (temporary-file-directory (expand-file-name "tmp/" tmp))
           (lispm-sandbox-srt-program nil)
           (snapshot (lambda () (directory-files-recursively tmp "" t))))
      (unwind-protect
          (progn
            (make-directory lispm-directory t)
            (make-directory temporary-file-directory t)
            ;; Linux exercises the vendor/seccomp probe; macOS does not, but
            ;; neither may create a directory.
            (dolist (type '(gnu/linux darwin))
              (let ((system-type type)
                    (system-configuration "x86_64-pc-linux-gnu"))
                (dolist (level '(low middle high custom))
                  (let ((before (funcall snapshot)))
                    (lispm-sandbox-settings level)
                    (should (equal (funcall snapshot) before))))))
            ;; The settings still name the temporary directory it will use.
            (let ((system-type 'gnu/linux)
                  (system-configuration "x86_64-pc-linux-gnu"))
              (let ((filesystem (plist-get (lispm-sandbox-settings 'high) :filesystem)))
                (should (equal (plist-get filesystem :allowWrite)
                               (vector "." (lispm-sandbox--tmpdir t))))))
            ;; Status inspection also creates no directories.
            (let ((before (funcall snapshot)))
              (lispm-sandbox-srt-status)
              (should (equal (funcall snapshot) before)))
            ;; Execution-time calls still make the directories they need,
            ;; owned and readable by the user alone (mode 700 on POSIX).
            (should-not (file-directory-p (lispm-sandbox--directory "run" t)))
            (dolist (name '(nil "run" "settings" "srt"))
              (let ((dir (lispm-sandbox--directory name)))
                (should (file-directory-p dir))
                (unless (eq system-type 'windows-nt)
                  (should (= (logand (file-modes dir) #o777) #o700)))))
            (let ((dir (lispm-sandbox--tmpdir)))
              (should (file-directory-p dir))
              (unless (eq system-type 'windows-nt)
                (should (= (logand (file-modes dir) #o777) #o700))))
            ;; The settings file is written into the created settings
            ;; directory, private as well.
            (let ((settings-file (lispm-sandbox--settings-file "{}")))
              (should (file-regular-p settings-file))
              (unless (eq system-type 'windows-nt)
                (should (= (logand (file-modes settings-file) #o777) #o600)))))
        (delete-directory tmp t)))))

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

(ert-deftest lispm-test-shell-short-option-classification ()
  "Short-option inspection handles ordinary sort/man flags without signaling."
  (should-not (lispm-shell--short-option-has-p '("-n") '(?o)))
  (should (lispm-shell--short-option-has-p '("-ro") '(?o)))
  (should-not (lispm-shell--short-option-has-p '("--" "-o") '(?o)))
  (should (lispm-shell-read-only-p "sort -n file.txt"))
  (should (lispm-shell-read-only-p "sort -rn file.txt"))
  (should (lispm-shell-read-only-p "sort -- -ro"))
  (should-not (lispm-shell-read-only-p "sort -ro out.txt file.txt"))
  (should-not (lispm-shell-read-only-p "sort -o out.txt file.txt"))
  (should-not (lispm-shell-read-only-p "sort --output=out.txt file.txt"))
  (should-not (lispm-shell-read-only-p "sort -n --out=out.txt file.txt"))
  (should-not (lispm-shell-read-only-p "sort -n --o out.txt file.txt"))
  (should-not (lispm-shell-read-only-p "sort -n --co=sh file.txt"))
  (should-not (lispm-shell-read-only-p "sort --compress-program=sh file.txt")))

(ert-deftest lispm-test-sandbox-linux-home-srt-seccomp ()
  "On Linux, `high'/custom sandboxes expose only verified `srt' `vendor/seccomp'."
  (lispm-test-env
    (let* ((fake-home (make-temp-file "lispm-srt-home-" t))
           (lispm-directory (expand-file-name ".lispm/" fake-home))
           (seccomp-dir (lispm-sandbox--package-file "vendor/seccomp"))
           (helper-bin (expand-file-name "x64/apply-seccomp" seccomp-dir))
           (adjacent-secret (expand-file-name "private-secret.txt" fake-home))
           (lispm-sandbox-srt-program nil))
      (unwind-protect
          (progn
            (make-directory (file-name-directory helper-bin) t)
            (with-temp-file adjacent-secret (insert "top-secret"))
            ;; 1. Empty vendor/seccomp without apply-seccomp binary is ignored.
            (let ((system-type 'gnu/linux)
                  (process-environment (cons (concat "HOME=" fake-home) process-environment)))
              (let-alist (json-parse-string
                          (json-serialize (lispm-sandbox-settings 'high))
                          :object-type 'alist :array-type 'list)
                (should-not (member (directory-file-name (file-truename seccomp-dir))
                                    .filesystem.allowRead))))
            ;; 2. Verified apply-seccomp binary is allowed under `high', without exposing $HOME.
            (with-temp-file helper-bin (insert "#!/bin/sh\n"))
            (let ((system-type 'gnu/linux)
                  (process-environment (cons (concat "HOME=" fake-home) process-environment)))
              (let-alist (json-parse-string
                          (json-serialize (lispm-sandbox-settings 'high))
                          :object-type 'alist :array-type 'list)
                (should (member (directory-file-name (file-truename seccomp-dir))
                                .filesystem.allowRead))
                (should-not (member fake-home .filesystem.allowRead))
                (should-not (member (directory-file-name (file-truename fake-home))
                                    .filesystem.allowRead))
                (should-not (member adjacent-secret .filesystem.allowRead)))
              ;; 3. Custom globs: repeated calls, zero-depth `**/', recursive `/*/**', and SRT brackets.
              (let ((lispm-sandbox-custom
                     (list :deny-read '("~/.lispm/archive[]" "~/.lispm/**/sandbox" "~/.lispm/*/**")
                           :allow-write '("."))))
                (dotimes (_ 2)
                  (let-alist (json-parse-string
                              (json-serialize (lispm-sandbox-settings 'custom))
                              :object-type 'alist :array-type 'list)
                    (should (member (directory-file-name (file-truename seccomp-dir))
                                    .filesystem.allowRead))
                    (should (member (file-truename helper-bin)
                                    .filesystem.allowRead)))))
              ;; Zero-depth `**/' matches `~/.lispm/sandbox' directly; `[]' and `[z-a]' are literal.
              (should (string-match-p (lispm-sandbox--glob-to-regexp "/a/**/b") "/a/b"))
              (should (string-match-p (lispm-sandbox--glob-to-regexp "/a/**/b") "/a/x/y/b"))
              (should (string-match-p (lispm-sandbox--glob-to-regexp "/a/archive[]") "/a/archive[]"))
              (should (string-match-p (lispm-sandbox--glob-to-regexp "/a/[!^]") "/a/!"))
              (should (string-match-p (lispm-sandbox--glob-to-regexp "/a/[!^]") "/a/^"))
              (should (string-match-p (lispm-sandbox--glob-to-regexp "/a/[z-a]") "/a/[z-a]")))
            ;; 4. Symlinked vendor/seccomp sets seccomp.applyPath only for matching arch.
            (let* ((sym-target (expand-file-name "real-seccomp" fake-home))
                   (sym-home (make-temp-file "lispm-srt-sym-" t))
                   (lispm-directory (expand-file-name ".lispm/" sym-home))
                   (sym-seccomp (lispm-sandbox--package-file "vendor/seccomp"))
                   (sym-bin (expand-file-name "x64/apply-seccomp" sym-target)))
              (unwind-protect
                  (progn
                    (make-directory (file-name-directory sym-bin) t)
                    (with-temp-file sym-bin (insert "#!/bin/sh\n"))
                    (make-directory (file-name-directory sym-seccomp) t)
                    (make-symbolic-link sym-target sym-seccomp)
                    (let ((system-type 'gnu/linux)
                          (system-configuration "x86_64-pc-linux-gnu")
                          (process-environment (cons (concat "HOME=" sym-home) process-environment)))
                      (let-alist (json-parse-string
                                  (json-serialize (lispm-sandbox-settings 'high))
                                  :object-type 'alist :array-type 'list)
                        (should (member (directory-file-name (expand-file-name sym-seccomp))
                                        .filesystem.allowRead))
                        (should (member (directory-file-name (file-truename sym-target))
                                        .filesystem.allowRead))
                        (should (equal (file-truename sym-bin) .seccomp.applyPath))))
                    ;; Wrong architecture must NOT emit x64 binary as seccomp.applyPath.
                    (let ((system-type 'gnu/linux)
                          (system-configuration "aarch64-unknown-linux-gnu")
                          (process-environment (cons (concat "HOME=" sym-home) process-environment)))
                      (let-alist (json-parse-string
                                  (json-serialize (lispm-sandbox-settings 'high))
                                  :object-type 'alist :array-type 'list)
                        (should-not .seccomp.applyPath))))
                (delete-directory sym-home t)))
            ;; 5. Brackets in HOME, literal existing bracketed deny path, and relative globs.
            (let* ((bracket-home (expand-file-name "home-[1]" fake-home))
                   (lispm-directory (expand-file-name ".lispm/" bracket-home))
                   (glob-seccomp (lispm-sandbox--package-file "vendor/seccomp"))
                   (glob-bin (expand-file-name "x64/apply-seccomp" glob-seccomp)))
              (make-directory (file-name-directory glob-bin) t)
              (with-temp-file glob-bin (insert "#!/bin/sh\n"))
              (let ((system-type 'gnu/linux)
                    (process-environment (cons (concat "HOME=" bracket-home) process-environment)))
                (let-alist (json-parse-string
                            (json-serialize (lispm-sandbox-settings 'high))
                            :object-type 'alist :array-type 'list)
                  (should (cl-some (lambda (entry)
                                     (and (listp entry)
                                          (equal (alist-get 'path entry)
                                                 (directory-file-name (file-truename glob-seccomp)))
                                          (eq (alist-get 'literal entry) t)))
                                   .filesystem.allowRead)))
                ;; Existing literal bracketed deny path matches even without `~'.
                (let ((lispm-sandbox-custom (list :deny-read (list bracket-home) :allow-write '("."))))
                  (let-alist (json-parse-string
                              (json-serialize (lispm-sandbox-settings 'custom))
                              :object-type 'alist :array-type 'list)
                    (should (cl-some (lambda (entry)
                                       (and (listp entry)
                                            (equal (alist-get 'path entry)
                                                   (directory-file-name (file-truename glob-seccomp)))
                                            (eq (alist-get 'literal entry) t)))
                                     .filesystem.allowRead))))
                ;; Relative glob resolves against `default-directory'.
                (let ((default-directory (file-name-as-directory bracket-home))
                      (lispm-sandbox-custom (list :deny-read '("./.lispm/**") :allow-write '("."))))
                  (let-alist (json-parse-string
                              (json-serialize (lispm-sandbox-settings 'custom))
                              :object-type 'alist :array-type 'list)
                    (should (cl-some (lambda (entry)
                                       (and (listp entry)
                                            (equal (alist-get 'path entry)
                                                   (directory-file-name (file-truename glob-seccomp)))
                                            (eq (alist-get 'literal entry) t)))
                                     .filesystem.allowRead))))))
            ;; 6. Non-Linux does not add vendor/seccomp.
            (let ((system-type 'darwin)
                  (process-environment (cons (concat "HOME=" fake-home) process-environment)))
              (let-alist (json-parse-string
                          (json-serialize (lispm-sandbox-settings 'high))
                          :object-type 'alist :array-type 'list)
                (should-not (member (directory-file-name (file-truename seccomp-dir))
                                    .filesystem.allowRead)))))
        (delete-directory fake-home t)))))

(ert-deftest lispm-test-sandbox-server-places ()
  "The Emacs server's places are its socket directory and its authentication
directory, as given and as they really are; a Unix socket rule that
covers either is refused, and a level with such a rule does not confine."
  (lispm-test-env
    (require 'server)
    (let* ((real (file-name-as-directory (make-temp-file "lispm-sockets-" t)))
           (link (expand-file-name "sockets" lispm-directory))
           (server-auth-dir (expand-file-name "auth/" lispm-directory))
           (server-socket-dir link))
      (unwind-protect
          (progn
            (make-directory lispm-directory t)
            (make-symbolic-link (directory-file-name real) link)
            (let ((places (lispm-sandbox--server-places)))
              (should (member link places))
              (should (member (directory-file-name (file-truename real)) places))
              (should (member (directory-file-name server-auth-dir) places))
              (should (= (length places) (length (seq-uniq places)))))
            (dolist (rules (list (list :unix-sockets (list link))
                                 (list :unix-sockets (list (expand-file-name "server" real)))
                                 (list :unix-sockets (list (directory-file-name lispm-directory)))
                                 (list :unix-sockets (list "/var/run/docker.sock" (expand-file-name "server" link)))
                                 '(:unix-sockets ("/"))))
              (let ((lispm-sandbox-custom rules))
                (should-error (lispm-sandbox-settings 'custom) :type 'lispm-sandbox-error)
                (should-not (lispm-sandbox-confines-p 'custom))))
            (let ((lispm-sandbox-custom '(:unix-sockets ("/var/run/docker.sock"))))
              (should (lispm-sandbox-settings 'custom))
              (should-not (lispm-sandbox-confines-p 'custom)))
            (let ((lispm-sandbox-custom '(:local-binding t)))
              (should (lispm-sandbox-settings 'custom))
              (should-not (lispm-sandbox-confines-p 'custom)))
            (should-not (lispm-sandbox-confines-p 'none))
            (should (lispm-sandbox-confines-p 'high)))
        (delete-directory real t)))))

(ert-deftest lispm-test-sandbox-custom ()
  "The level custom has the rules of `lispm-sandbox-custom', Middle's while
there are none; they reach every option srt has for them, and are checked."
  (lispm-test-env
    (let ((lispm-sandbox-custom nil)
          (lispm-sandbox-secrets '("~/.ssh" "~/.ssh")))
      (should (equal (lispm-sandbox-settings 'custom) (lispm-sandbox-settings 'middle)))
      ;; Settings leave the lists they are made of as they were.
      (should (equal lispm-sandbox-secrets '("~/.ssh" "~/.ssh")))
      (setq lispm-sandbox-custom
            '(:deny-read ("~/.ssh") :allow-read ("~/.ssh/config") :allow-write (".")
              :deny-write ("secrets") :allowed-domains ("github.com" "example.com")
              :denied-domains ("gist.github.com") :local-binding t
              :unix-sockets ("/var/run/docker.sock") :pty t :apple-events t))
      (let-alist (json-parse-string (json-serialize (lispm-sandbox-settings 'custom))
                                    :object-type 'alist :array-type 'list :false-object nil)
        (should (equal .network.allowedDomains '("github.com" "example.com")))
        (should (equal .network.deniedDomains '("gist.github.com")))
        (should (eq .network.allowLocalBinding t))
        (should (equal .network.allowUnixSockets '("/var/run/docker.sock")))
        (should (equal .filesystem.denyRead (append '("~/.ssh") (lispm-sandbox--server-places))))
        (should (equal .filesystem.allowRead '("~/.ssh/config")))
        (should (equal .filesystem.allowWrite (list "." (lispm-sandbox--tmpdir))))
        (should (equal (car .filesystem.denyWrite) "secrets"))
        (should (member (directory-file-name (expand-file-name lispm-directory))
                        .filesystem.denyWrite))
        (should (eq .allowPty t))
        (should (eq .allowAppleEvents t)))
      (should (equal (lispm-sandbox-level-description 'custom)
                     (concat "reads all but ~/.ssh (except ~/.ssh/config); writes .; "
                             "reaches github.com, example.com; uses local ports; "
                             "connects to /var/run/docker.sock; uses terminals; opens applications")))
      (should (string-prefix-p "sandbox Custom: reads all but ~/.ssh"
                               (lispm-sandbox-run-note
                                (lispm-sandbox--make-run :started 'custom :settings '(:network nil)))))
      ;; What srt would refuse, LispM refuses first, saying why.
      (dolist (rules '((:allowed-domains ("*")) (:allow-everything t) "rules"))
        (setq lispm-sandbox-custom rules)
        (should-error (lispm-sandbox-settings 'custom) :type 'lispm-sandbox-error))
      ;; Customizing starts from Middle's rules, or replaces them by a level's.
      (cl-letf (((symbol-function 'customize-variable) #'ignore))
        (setq lispm-sandbox-custom nil)
        (lispm-sandbox-customize)
        (should (equal lispm-sandbox-custom (lispm-sandbox-rules 'middle)))
        (lispm-sandbox-customize 'high)
        (should (equal (plist-get lispm-sandbox-custom :deny-read) '("~")))
        (should-not (eq (plist-get lispm-sandbox-custom :deny-read)
                        (plist-get (lispm-sandbox-rules 'high) :deny-read)))))))

(ert-deftest lispm-test-sandbox-run-shell ()
  "Shell commands run through srt at the level set, and a change of level
reaches a command that runs.  The result says what the sandbox allowed."
  (lispm-test-env
    (lispm-test-with-fake-srt log
      (let ((agent (lispm-defagent tester :root project))
            (lispm-sandbox-level 'middle)
            result)
        (let ((lispm-current-agent agent))
          (lispm-tool-invoke (lispm-get-tool "run_shell")
                             '((command . "echo hi; sleep 1; pwd"))
                             (lambda (text errorp) (setq result (cons text errorp)))))
        (should (lispm-test--wait (lambda () lispm-sandbox--runs) 5))
        (let ((run (car lispm-sandbox--runs)))
          (should (eq (lispm-sandbox-run-started run) 'middle))
          (should (file-exists-p (lispm-sandbox-run-fifo run)))
          ;; Set while the command runs, the level reaches it.
          (setq lispm-sandbox-level 'high)
          (should (lispm-test--wait (lambda () result) 10))
          (should (string-match-p
                   "\\`hi\n.*project/?\n\n?\\[exit status 0; sandbox Middle: reads all but secrets"
                   (car result)))
          (should-not (cdr result))
          ;; It started with Middle's settings, and was sent High's.
          (let-alist (lispm-test--json-file (expand-file-name "settings.json" log))
            (should (equal .filesystem.denyRead (append lispm-sandbox-secrets (lispm-sandbox--server-places)))))
          (should (lispm-test--wait
                   (lambda () (file-exists-p (expand-file-name "control" log)))))
          (let-alist (json-parse-string
                      (with-temp-buffer
                        (insert-file-contents (expand-file-name "control" log))
                        (buffer-string))
                      :object-type 'alist :array-type 'list)
            (should (equal .filesystem.denyRead (append '("~") (lispm-sandbox--server-places)))))
          ;; Once it has exited, its channel is gone.
          (should (lispm-test--wait (lambda () (null lispm-sandbox--runs))))
          (should-not (file-exists-p (lispm-sandbox-run-fifo run))))
        ;; At none, a command runs as before.
        (setq result nil lispm-sandbox-level 'none)
        (let ((lispm-current-agent agent))
          (lispm-tool-invoke (lispm-get-tool "run_shell") '((command . "echo plain"))
                             (lambda (text errorp) (setq result (cons text errorp)))))
        (should (lispm-test--wait (lambda () result)))
        (should (equal (car result) "plain\n\n[exit status 0]"))))))

(ert-deftest lispm-test-sandbox-unavailable ()
  "Without srt, a command that should be sandboxed fails rather than run outside it."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester :root project))
           (lispm-sandbox-level 'low)
           (lispm-sandbox-srt-program (expand-file-name "no-srt" project))
           (marker (expand-file-name "ran" project))
           (result (lispm-test--call agent "run_shell" `((command . ,(concat "touch " marker))))))
      (should (cdr result))
      (should (string-match-p "Sandbox unavailable: the srt program .*no-srt is not found" (car result)))
      (should-not (file-exists-p marker)))))

(ert-deftest lispm-test-sandbox-srt-status ()
  "srt's status says whether it runs, is being installed, or why it cannot be
had; the change hook hears an installation start and end."
  (lispm-test-with-fake-srt log
    (should (eq (lispm-sandbox-srt-status) 'ready)))
  (let ((lispm-sandbox-srt-program "lispm-test-no-srt"))
    (should (equal (lispm-sandbox-srt-status)
                   '(failed . "the srt program lispm-test-no-srt is not found"))))
  (lispm-test-env
    (let* ((bin (expand-file-name "bin" project))
           (npm (expand-file-name "npm" bin))
           (exec-path (cons bin exec-path))
           (lispm-sandbox-srt-program nil)
           (lispm-sandbox--installer nil)
           (lispm-sandbox--install-failure nil)
           (told 0)
           (lispm-sandbox-change-hook (list (lambda () (setq told (1+ told))))))
      (make-directory bin t)
      ;; An npm that cannot reach its registry.
      (with-temp-file npm
        (insert "#!/bin/sh\nread -r go\necho 'npm error network unreachable' >&2\nexit 1\n"))
      (set-file-modes npm #o755)
      (should-not (lispm-sandbox-srt-status))
      (lispm-sandbox-install)
      (should (eq (lispm-sandbox-srt-status) 'installing))
      (should (= told 1))
      (process-send-string lispm-sandbox--installer "go\n")
      (should (lispm-test--wait (lambda () (= told 2))))
      (should (equal (lispm-sandbox-srt-status)
                     '(failed . "srt could not be installed: npm error network unreachable"))))))

(ert-deftest lispm-test-sandbox-mcp ()
  "An MCP server started over stdio runs in the sandbox, at its own level if
it has one; a change of the level set then passes it by."
  (lispm-test-env
    (lispm-test-with-fake-srt log
      (lispm-test-with-mcp (:sandbox high)
        (let ((lispm-sandbox-level 'low))
          (lispm-mcp-start "fake")
          (should (lispm-test--wait (lambda () (lispm-get-tool "mcp__fake__echo")) 15))
          (let ((run (car lispm-sandbox--runs)))
            (should (equal (lispm-sandbox-run-name run) "the MCP server fake"))
            (should (eq (lispm-sandbox-run-level run) 'high)))
          (let-alist (lispm-test--json-file (expand-file-name "settings.json" log))
            (should (equal .filesystem.denyRead (append '("~") (lispm-sandbox--server-places)))))
          (setq lispm-sandbox-level 'middle)
          (lispm-sandbox--changed)
          (should-not (file-exists-p (expand-file-name "control" log)))
          (lispm-mcp-stop "fake")
          (should (lispm-test--wait (lambda () (null lispm-sandbox--runs)))))))))

(ert-deftest lispm-test-sandbox-chat ()
  "/sandbox sets the level, which every chat's header shows."
  (lispm-test-env
    (lispm-test-with-fake-srt _log
      (let* ((lispm-sandbox-level 'none)
             (agent (lispm-start nil project))
             (chat (lispm-chat agent)))
        (should-not (string-match-p "sandbox:" (lispm-test--chat-text chat)))
        (lispm-chat-command agent "/sandbox High")
        (should (eq lispm-sandbox-level 'high))
        (should (string-match-p "│   sandbox: High (/sandbox to change) +│" (lispm-test--chat-text chat)))
        (let ((lispm-sandbox-custom nil) edited)
          (lispm-chat-command agent "/sandbox custom")
          (should (string-match-p "│   sandbox: Custom (/sandbox to change) +│"
                                  (lispm-test--chat-text chat)))
          (cl-letf (((symbol-function 'customize-variable)
                     (lambda (variable) (setq edited variable))))
            (lispm-chat-command agent "/sandbox edit"))
          (should (eq edited 'lispm-sandbox-custom))
          (should (eq lispm-sandbox-level 'custom)))
        (should-error (lispm-chat-command agent "/sandbox extreme") :type 'user-error)))))

(ert-deftest lispm-test-sandbox-srt ()
  "The real srt, named by the environment variable LISPM_TEST_SRT, confines a
command: High lets it write only the project; Middle hides secrets."
  (skip-unless (and (getenv "LISPM_TEST_SRT") (file-executable-p (getenv "LISPM_TEST_SRT"))))
  (lispm-test-env
    (let* ((agent (lispm-defagent tester :root project))
           (lispm-sandbox-srt-program (getenv "LISPM_TEST_SRT"))
           (outside (make-temp-file "lispm-outside-" t))
           (secret (expand-file-name "key" outside)))
      (unwind-protect
          (progn
            (lispm-test--write secret "hidden")
            (let* ((lispm-sandbox-level 'high)
                   (res (lispm-test--wait-call-status
                         agent (format "echo in > in.txt && cat in.txt; echo out > %s/out.txt"
                                       outside)))
                   (result (car res))
                   (errorp (cdr res)))
              (should (string-match-p "\\`in\n" result))
              (should errorp)
              (should (string-match-p "sandbox High:" result))
              (should (file-exists-p (expand-file-name "in.txt" project)))
              (should-not (file-exists-p (expand-file-name "out.txt" outside))))
            (let* ((lispm-sandbox-level 'middle)
                   (lispm-sandbox-secrets (list outside))
                   (res (lispm-test--wait-call-status agent (concat "echo ok; cat " secret)))
                   (result (car res))
                   (errorp (cdr res)))
              (should (string-match-p "\\`ok\n" result))
              (should errorp)
              (should (string-match-p "sandbox Middle:" result))
              (should-not (string-match-p "hidden" result)))
            ;; Custom rules: the project is writable but for one file.
            (let* ((lispm-sandbox-level 'custom)
                   (lispm-sandbox-custom `(:deny-read (,outside) :allow-write (".")
                                           :deny-write ("locked.txt")))
                   (res (lispm-test--wait-call-status
                         agent (concat "echo a > free.txt && echo free; echo b > locked.txt; cat "
                                       secret)))
                   (result (car res))
                   (errorp (cdr res)))
              (should (string-match-p "\\`free\n" result))
              (should errorp)
              (should (file-exists-p (expand-file-name "free.txt" project)))
              (should-not (file-exists-p (expand-file-name "locked.txt" project)))
              (should-not (string-match-p "hidden" result))
              (should (string-match-p "sandbox Custom: reads all but" result))))
        (delete-directory outside t)))))

(defun lispm-test--wait-call-status (agent command)
  "Return `(TEXT . ERRORP)' for AGENT's run_shell COMMAND, once it has run."
  (let ((lispm-current-agent agent) done-res)
    (lispm-tool-invoke (lispm-get-tool "run_shell") `((command . ,command))
                       (lambda (text errorp) (setq done-res (cons text errorp))))
    (lispm-test--wait (lambda () done-res) 30)
    done-res))

(defun lispm-test--wait-call (agent command)
  "The output of AGENT's run_shell COMMAND, once it has run."
  (car (lispm-test--wait-call-status agent command)))

(ert-deftest lispm-test-sandbox-extra-rules ()
  "Rules on top of a level's add to what it lists and to what it allows,
at every level but none, and leave the level's own lists as they were."
  (let ((lispm-sandbox-allowed-domains '("example.com"))
        (lispm-sandbox-secrets '("~/.ssh"))
        (extra '(:allow-write ("/srv/data") :allowed-domains ("api.example.org")
                 :unix-sockets ("/srv/data/run.sock") :local-binding t)))
    (should-not (lispm-sandbox-settings 'none extra))
    (let-alist (json-parse-string (json-serialize (lispm-sandbox-settings 'middle extra))
                                  :object-type 'alist :array-type 'list)
      (should (equal .network.allowedDomains '("example.com" "api.example.org")))
      (should (equal .network.allowUnixSockets '("/srv/data/run.sock")))
      (should (eq .network.allowLocalBinding t))
      (should (member "." .filesystem.allowWrite))
      (should (member "/srv/data" .filesystem.allowWrite))
      (should (equal .filesystem.denyRead (append '("~/.ssh") (lispm-sandbox--server-places)))))
    (should (equal lispm-sandbox-allowed-domains '("example.com")))
    (should (equal (lispm-sandbox-merge-rules '(:pty t :allow-write (".")) '(:pty nil :allow-write ("b")))
                   '(:pty t :allow-write ("." "b"))))
    (should-error (lispm-sandbox-settings 'low '(:allow-everything t)) :type 'lispm-sandbox-error)))

(ert-deftest lispm-test-services ()
  "A service a package defines runs in the sandbox at its own level, with
the rules it needs on top, where and as it says; it stops when asked,
and tells how it ended.  One given no level runs at the level set and
takes its changes, its rules still on top.  Without srt it does not run
at all; undefined, it stops."
  (lispm-test-env
    (lispm-test-with-fake-srt log
      (let* ((lispm-services nil)
             (lispm-service-levels nil)
             (lispm-service--processes nil)
             (lispm-service--ended nil)
             (lispm-sandbox-level 'none)
             (settings (expand-file-name "settings.json" log))
             (before 0)
             (changed 0)
             (lispm-services-changed-hook (list (lambda () (setq changed (1+ changed))))))
        (make-directory project t)
        (lispm-define-service 'echo
          :name "Echo" :description "Says where it runs, then waits."
          :command (lambda () (list "sh" "-c" "echo started in $(pwd) with $LISPM_TEST_SERVICE; exec sleep 30"))
          :directory project
          :environment (lambda () (list "LISPM_TEST_SERVICE=its-environment"))
          :sandbox (lambda () '(:allow-write ("/srv/echo") :local-binding t))
          :before-start (lambda () (setq before (1+ before))))
        (should (equal (lispm-service-name 'echo) "Echo"))
        (should-not (lispm-service-status 'echo))
        (should-not (lispm-service-managed-p 'echo))
        ;; Its own level, Middle, with its rules on top.
        (lispm-service-set-level 'echo 'middle)
        (should (lispm-service-managed-p 'echo))
        (should (eq (lispm-service-level 'echo) 'middle))
        (let ((process (lispm-service-start 'echo)))
          (should (eq (lispm-service-status 'echo) 'running))
          (should (eq (lispm-service-start 'echo) process))
          (should (= before 1))
          (should (lispm-test--wait
                   (lambda () (with-current-buffer (lispm-service-buffer-name 'echo)
                                (string-match-p "started in .*project with its-environment"
                                                (buffer-string))))))
          (should (lispm-test--wait (lambda () (file-exists-p settings))))
          (let-alist (lispm-test--json-file settings)
            (should (member "/srv/echo" .filesystem.allowWrite))
            (should (eq .network.allowLocalBinding t))
            (should (equal .filesystem.denyRead (append lispm-sandbox-secrets (lispm-sandbox--server-places)))))
          (should (lispm-service-stop 'echo))
          (should-not (process-live-p process))
          (should (lispm-test--wait (lambda () (eq (car-safe (lispm-service-status 'echo)) 'exited)))))
        (should-not (lispm-service-stop 'echo))
        ;; No level of its own: it follows the level set, with its rules.
        (lispm-service-set-level 'echo nil)
        (should-not (lispm-service-managed-p 'echo))
        (setq lispm-sandbox-level 'low)
        (delete-file settings)
        (lispm-service-start 'echo)
        (should (lispm-test--wait (lambda () (file-exists-p settings))))
        (setq lispm-sandbox-level 'high)
        (cl-flet ((last-sent ()
                    (let ((control (expand-file-name "control" log)))
                      (when (file-exists-p control)
                        (car (last (with-temp-buffer
                                     (insert-file-contents control)
                                     (split-string (buffer-string) "\n" t))))))))
          (should (lispm-test--wait (lambda () (string-search "\"denyRead\":[\"~\"," (or (last-sent) "")))))
          (let-alist (json-parse-string (last-sent) :object-type 'alist :array-type 'list)
            (should (member "/srv/echo" .filesystem.allowWrite))
            (should (eq .network.allowLocalBinding t))))
        (lispm-service-stop 'echo)
        ;; Without srt, it fails rather than run outside the sandbox.
        (let ((lispm-sandbox-srt-program (expand-file-name "no-srt" project)))
          (should-error (lispm-service-start 'echo) :type 'lispm-sandbox-error)
          (should-not (lispm-service-process 'echo))
          (should (string-match-p "no-srt is not found" (cdr (lispm-service-status 'echo)))))
        ;; Undefined, a running service stops.
        (let ((process (lispm-service-start 'echo)))
          (lispm-undefine-service 'echo)
          (should-not (process-live-p process))
          (should-not (assq 'echo lispm-services))
          (should-error (lispm-service-start 'echo) :type 'user-error))
        (should (> changed 4))))))

(provide 'lispm-sandbox-test)
;;; lispm-sandbox-test.el ends here
