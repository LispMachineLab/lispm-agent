;;; lispm-remote-disk-test.el --- Tests for remote roots, interruption, and disk sync  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for remote roots, interruption, and disk sync.

;;; Code:

(require 'lispm-test-helpers)

(ert-deftest lispm-test-sandbox-remote ()
  "The sandbox confines processes of this machine: on a remote root, a
command it should confine fails."
  (lispm-test-with-remote
    (lispm-test-with-fake-srt _log
      (let* ((agent (lispm-make-agent 'assistant remote))
             (lispm-sandbox-level 'middle)
             (result (lispm-test--call agent "run_shell" '((command . "echo hi")))))
        (should (cdr result))
        (should (string-match-p "\\`Sandbox unavailable: it confines processes of this machine"
                                (car result)))))))

(ert-deftest lispm-test-remote-root ()
  "An agent whose root is remote reads, writes, lists, searches and runs
commands there; absolute paths name files there too."
  (lispm-test-with-remote
    (lispm-test--write (expand-file-name "a.txt" project) "alpha\nbeta\n")
    (let* ((agent (lispm-make-agent 'assistant remote))
           (write (lispm-get-tool "write_file")))
      (setf (lispm-agent-policy agent) '((write . auto) (shell . auto)))
      (should (equal (lispm-agent-root agent) remote))
      (let ((lispm-current-agent agent))
        (should (equal (lispm-tools-file "a.txt") (concat remote "a.txt")))
        ;; An absolute path naming no machine is on the root's.
        (should (equal (lispm-tools-file (expand-file-name "a.txt" project)) (concat remote "a.txt")))
        (should (equal (lispm-tools-file "[[file:/etc/hosts::3]]")
                       (concat (file-remote-p remote) "/etc/hosts"))))
      (should (string-match-p "1\talpha\n +2\tbeta"
                              (car (lispm-test--call agent "read_file" '((path . "a.txt"))))))
      ;; Writes under the root run unasked; outside it, they ask.
      (should (eq (lispm-tool-action agent write '((path . "b.txt"))) 'auto))
      (should (eq (lispm-tool-action agent write `((path . ,(expand-file-name "b.txt" project)))) 'auto))
      (should (eq (lispm-tool-action agent write '((path . "/etc/b.txt"))) 'ask))
      (should (eq (lispm-tool-action agent write `((path . ,(expand-file-name "b.txt" tmp)))) 'ask))
      (should-not (cdr (lispm-test--call agent "edit_file" '((path . "a.txt") (old_text . "beta")
                                                            (new_text . "gamma")))))
      (should-not (cdr (lispm-test--call agent "write_file" '((path . "sub/b.txt") (content . "b\n")))))
      (should (equal (lispm-test--disk (expand-file-name "a.txt" project)) "alpha\ngamma\n"))
      (should (equal (lispm-test--disk (expand-file-name "sub/b.txt" project)) "b\n"))
      (should (equal (car (lispm-test--call agent "list_directory" nil))
                     (concat (abbreviate-file-name remote) "\na.txt\nsub/")))
      (should (equal (car (lispm-test--call-async agent "search_files" '((pattern . "gam+a"))))
                     "a.txt:2:gamma"))
      ;; Commands run in the root, on its machine, with that machine's
      ;; shell, not the one Emacs runs locally.
      (let* ((shell-file-name "/nonexistent/shell")
             (result (lispm-test--call-async agent "run_shell" '((command . "ls -1; exit 2")))))
        (should (equal (car result) "a.txt\nsub\n\n[exit status 2]")))
      ;; What a command changed is seen at once: TRAMP forgets the
      ;; listing it had ...
      (lispm-test--call-async agent "run_shell" '((command . "echo c > c.txt")))
      (should (equal (car (lispm-test--call agent "list_directory" nil))
                     (concat (abbreviate-file-name remote) "\na.txt\nc.txt\nsub/")))
      ;; ... and buffers are reverted.
      (let ((buffer (find-buffer-visiting (concat remote "a.txt"))))
        (should buffer)
        (lispm-test--call-async agent "run_shell"
                                '((command . "printf 'changed\\n' > a.txt; touch -t 203001010000 a.txt")))
        (should (equal (with-current-buffer buffer (buffer-string)) "changed\n")))
      ;; A timed-out remote command kills its process group there too.
      (let ((result (lispm-test--call-async
                     agent "run_shell"
                     '((command . "sleep 30 & echo $! > child.pid; wait") (timeout . 1)))))
        (should (cdr result))
        (should (string-match-p "killed: timeout" (car result)))
        (let ((child (string-to-number (lispm-test--disk (expand-file-name "child.pid" project)))))
          (should (> child 0))
          (should (lispm-test--wait (lambda () (not (eql 0 (signal-process child 0)))) 3))))
      ;; Its turns have the in-memory journal only.
      (should-not (lispm-journal--top remote))
      (should-not (lispm-journal-records agent))
      ;; The model is told where it works and to keep the workspace clean.
      (should (string-match-p "Your shell commands run there" (lispm--environment-prompt agent)))
      (should (string-match-p "remove any temporary files" (lispm--environment-prompt agent))))))

(ert-deftest lispm-test-remote-turn ()
  "An agent started from a buffer of another machine works there: a whole turn,
told where it is, its command run there unasked under ((shell . auto))."
  (lispm-test-with-remote
    (lispm-test--write (expand-file-name "AGENTS.md" project) "Build with make.\n")
    (setq lispm-test--scripts
          `((assistant@project
             ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "run_shell"
                                                            '((why . "w") (command . "echo hi > d.txt"))))
             ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
    (let ((agent (let ((default-directory remote)) (lispm-start))))
      (should (equal (lispm-agent-root agent) remote))
      (setf (lispm-agent-policy agent) '((shell . auto)))
      (lispm-tell agent "make d")
      (should (lispm-test--wait (lispm-test--idle-p agent) 30))
      (should (equal (lispm-test--disk (expand-file-name "d.txt" project)) "hi\n"))
      (should (string-match-p "^\\*\\* DONE run_shell" (lispm-test--transcript agent)))
      (let ((system (format "%S" (alist-get 'system (car lispm-test--requests)))))
        (should (string-match-p "Build with make" system))
        (should (string-match-p "Your shell commands run there" system))))))

(ert-deftest lispm-test-remote-worktree ()
  "A linked git worktree on another machine is the project of its main worktree
there: the names its .git file and commondir give are names on that machine."
  (skip-unless (executable-find "git"))
  (lispm-test-with-remote
    (let* ((main (lispm-test--git-repo (file-truename project)))
           (linked (expand-file-name "../linked/" main))
           (host (file-remote-p remote)))
      (lispm-test--git main "worktree" "add" "-q" "-b" "side" linked)
      (should (equal (lispm-main-worktree (concat host linked)) (concat host main)))
      (should (equal (lispm-main-worktree (concat host linked "lisp/"))
                     (concat host main "lisp/"))))))

(ert-deftest lispm-test-tool-interrupted ()
  "C-g interrupts a call, also where Emacs inhibits quitting; the call fails."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project)))
      (lispm-register-tool
       (lispm-tool--create :name "lispm_test_quit" :description "Quit." :params nil
                           :function (lambda () (signal 'quit nil))))
      (unwind-protect
          (progn
            (should (equal (lispm-test--call agent "lispm_test_quit" nil)
                           (cons lispm-tools-interrupted t)))
            (should (equal (lispm-test--call agent "eval_elisp" '((code . "(signal 'quit nil)")))
                           (cons lispm-tools-interrupted t)))
            ;; Timers and process sentinels, where calls run, inhibit quitting.
            (should (equal (let ((inhibit-quit t))
                             (lispm-test--call agent "eval_elisp" '((code . "inhibit-quit"))))
                           '("=> nil" . nil)))
            ;; Input does not end a while-no-input around the call.
            (should (equal (let ((throw-on-input 'lispm-test-input))
                             (lispm-test--call agent "eval_elisp" '((code . "throw-on-input"))))
                           '("=> nil" . nil)))
            ;; The result is given once the tool has returned, and going on
            ;; with the turn cannot be interrupted.
            (let (inhibited)
              (lispm-tool-invoke (lispm-get-tool "eval_elisp") '((code . "1"))
                                 (lambda (_text _errorp) (setq inhibited inhibit-quit)))
              (should (eq inhibited t)))
            ;; What follows the tool is not interruptible either.
            (let (inhibited)
              (cl-letf* ((text (symbol-function 'lispm-tools--result-text))
                         ((symbol-function 'lispm-tools--result-text)
                          (lambda (value) (setq inhibited inhibit-quit) (funcall text value))))
                (lispm-test--call agent "describe_symbol" '((name . "car"))))
              (should (eq inhibited t)))
            ;; C-g while run_shell sets up stops the command too.
            (let (proc)
              (cl-letf* ((make (symbol-function 'make-process))
                         ((symbol-function 'make-process)
                          (lambda (&rest args)
                            (prog1 (setq proc (apply make args))
                              (setq quit-flag t)))))
                (should (equal (lispm-test--call agent "run_shell" '((command . "sleep 30")))
                               (cons lispm-tools-interrupted t))))
              (should-not quit-flag)
              (should-not (process-live-p proc)))
            ;; A C-g pressed before the call is left for what it was meant for.
            (let (result kept)
              (let ((inhibit-quit t))
                (setq quit-flag t)
                (setq result (lispm-test--call agent "eval_elisp" '((code . "(+ 1 2)")))
                      kept quit-flag
                      quit-flag nil))
              (should (equal result '("=> 3" . nil)))
              (should kept)))
        (remhash "lispm_test_quit" lispm-tools--registry)))))

(ert-deftest lispm-test-interrupted-call-in-turn ()
  "A call interrupted with C-g fails, and the turn goes on."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project :policy '((exec . auto))))
          reply)
      ;; As if C-g were pressed while the call runs: from the timer that
      ;; delivers the response, where quitting is inhibited.
      (setq lispm-test--scripts
            `((tester
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "t1" "eval_elisp"
                                                   '((why . "w")
                                                     (code . "(setq quit-flag t) (dotimes (_ 100000) (ignore)) 'finished"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Stopped.")))))
      (lispm-tell agent "loop" :callback (lambda (r) (setq reply r)))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should-not quit-flag)
      (should (equal reply "Stopped."))
      (should (string-match-p "^\\*\\* FAILED eval_elisp" (lispm-test--transcript agent)))
      (let ((results (alist-get 'content (aref (alist-get 'messages (car lispm-test--requests)) 2))))
        (should (string-match-p "Interrupted: the user pressed C-g"
                                (alist-get 'content (aref results 0))))))))

(ert-deftest lispm-test-files-changed-on-disk ()
  "Tools see a file as it is on disk although a buffer visits it, and never ask."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project :policy '((write . auto))))
          (file (expand-file-name "a.txt" project)))
      (lispm-test--never-asking
        (with-temp-file file (insert "one\n"))
        (find-file-noselect file)
        ;; A buffer without unsaved changes is reverted.
        (lispm-test--change-on-disk file "two\n")
        (should (equal (lispm-test--call agent "read_file" '((path . "a.txt")))
                       '("     1\ttwo" . nil)))
        (should (equal (with-current-buffer (find-buffer-visiting file) (buffer-string)) "two\n"))
        (lispm-test--change-on-disk file "three\n")
        (should (equal (lispm-test--call agent "edit_file"
                                         '((path . "a.txt") (old_text . "three") (new_text . "3")))
                       '("Replaced 1 occurrence in a.txt." . nil)))
        (should (equal (lispm-test--disk file) "3\n"))
        ;; Searches read the file, not an out-of-date buffer.
        (lispm-test--change-on-disk file "four\n")
        (let (result)
          (let ((lispm-current-agent agent))
            (lispm-tool-invoke (lispm-get-tool "search_files") '((pattern . "four"))
                               (lambda (text errorp) (setq result (cons text errorp)))))
          (should (lispm-test--wait (lambda () result)))
          (should (equal result '("a.txt:1:four" . nil))))
        ;; Unsaved changes and a change on disk: a conflict, reported, nothing lost.
        (with-current-buffer (find-buffer-visiting file)
          (revert-buffer t t t)
          (goto-char (point-max))
          (insert "mine\n"))
        (lispm-test--change-on-disk file "five\n")
        (let ((result (lispm-test--call agent "edit_file"
                                        '((path . "a.txt") (old_text . "five") (new_text . "5")))))
          (should (cdr result))
          (should (string-match-p "changed on disk.*unsaved changes" (car result))))
        (should (equal (lispm-test--disk file) "five\n"))
        (should (equal (with-current-buffer (find-buffer-visiting file) (buffer-string))
                       "four\nmine\n"))
        (should (string-match-p "\\`\\[open in Emacs, unsaved changes; the file changed on disk too\\]\n.*four"
                                (car (lispm-test--call agent "read_file" '((path . "a.txt"))))))
        ;; A file deleted on disk is gone, whatever its buffer holds.
        (with-current-buffer (find-buffer-visiting file) (revert-buffer t t t))
        (delete-file file)
        (should (string-match-p "No such file" (car (lispm-test--call agent "read_file" '((path . "a.txt"))))))
        (should (string-match-p "No such file"
                                (car (lispm-test--call agent "edit_file"
                                                       '((path . "a.txt") (old_text . "five")
                                                         (new_text . "5"))))))
        (should (equal (lispm-test--call agent "write_file" '((path . "a.txt") (content . "six\n")))
                       '("Created a.txt." . nil)))
        (should (equal (lispm-test--disk file) "six\n"))
        ;; Previews and the changes shown while a call is written change
        ;; nothing; they read an out-of-date buffer's file.
        (lispm-test--change-on-disk file "seven\n")
        (let ((lispm-current-agent agent)
              (edit '((path . "a.txt") (old_text . "seven") (new_text . "7"))))
          (should (equal (lispm-file-text file) "seven\n"))
          (should (string-match-p "^-seven\n\\+7"
                                  (lispm-tool-preview-text (lispm-get-tool "edit_file") edit)))
          (should-not (lispm-tool-would-change (lispm-get-tool "edit_file") edit))
          (should-not (lispm-tool-would-change (lispm-get-tool "write_file")
                                               '((path . "a.txt") (content . "8\n")))))
        (should (equal (with-current-buffer (find-buffer-visiting file) (buffer-string)) "six\n"))
        ;; A buffer whose file was deleted on disk is not saved back to it.
        (delete-file file)
        (should (string-match-p "deleted on disk"
                                (car (lispm-test--call agent "edit_buffer"
                                                       `((buffer . ,(buffer-name (find-buffer-visiting file)))
                                                         (old_text . "six") (new_text . "6"))))))
        (should-not (file-exists-p file))))))

(ert-deftest lispm-test-write-file-directory ()
  "write_file makes the directory a new file goes in, or says why it cannot.
When it cannot, nothing is left of the call: no buffer, no journal entry."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project :policy '((write . auto))))
          (locked (expand-file-name "locked/" project)))
      (lispm-test--never-asking
        (with-temp-file (expand-file-name "a.txt" project) (insert "a\n"))
        (make-directory locked)
        (set-file-modes locked #o555)
        (unwind-protect
            (dolist (case `(("a.txt/x" . "Cannot write a.txt/x: a.txt is not a directory")
                            ("a.txt/deeper/x" . "Cannot write a.txt/deeper/x: a.txt is not a directory")
                            ,@(unless (file-writable-p locked)
                                '(("locked/x" . "Cannot write locked/x: locked/ is not writable")
                                  ("locked/new/x" . "Cannot write locked/new/x: locked/new/ does not exist, \
and cannot be made: locked/ is not writable")))))
              (let ((file (expand-file-name (car case) project)))
                ;; Not even while the call is proposed.
                (let ((lispm-current-agent agent))
                  (should-error (lispm-tool-would-change (lispm-get-tool "write_file")
                                                         `((path . ,(car case)) (content . "x\n")))))
                (should-not (get-buffer "x"))
                (should (equal (lispm-test--call agent "write_file"
                                                 `((path . ,(car case)) (content . "x\n")))
                               (cons (cdr case) t)))
                (should-not (find-buffer-visiting file))
                (should-not (get-buffer "x"))))
          (set-file-modes locked #o755))
        (should-not (file-exists-p (expand-file-name "new" locked)))
        (should-not (lispm-agent-journal agent))
        ;; Outside the root too, named as they are.
        (unless (file-writable-p "/")
          (should (equal (lispm-test--call agent "write_file"
                                           '((path . "/lispm-nonexistent-dir/x") (content . "x\n")))
                         '("Cannot write /lispm-nonexistent-dir/x: /lispm-nonexistent-dir/ does not \
exist, and cannot be made: / is not writable" . t)))
          (should-not (get-buffer "x"))
          (should-not (lispm-agent-journal agent)))
        ;; A directory that can be made is, with its parents.
        (should (equal (lispm-test--call agent "write_file"
                                         '((path . "sub/deeper/x") (content . "x\n")))
                       '("Created sub/deeper/x." . nil)))
        (should (equal (lispm-test--disk (expand-file-name "sub/deeper/x" project)) "x\n"))))))

(ert-deftest lispm-test-calls-revert-buffers ()
  "After a call, buffers show what it did to their files."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project))
          (clean (expand-file-name "clean.txt" project))
          (edited (expand-file-name "edited.txt" project))
          result)
      (lispm-test--never-asking
        (with-temp-file clean (insert "old\n"))
        (with-temp-file edited (insert "old\n"))
        (find-file-noselect clean)
        (with-current-buffer (find-file-noselect edited) (insert "mine\n"))
        (let ((lispm-current-agent agent))
          (lispm-tool-invoke (lispm-get-tool "run_shell")
                             ;; touch -t: a later time than the buffers know, within a second.
                             '((command . "printf 'new\\n' > clean.txt; printf 'new\\n' > edited.txt; touch -t 203001010000 clean.txt edited.txt"))
                             (lambda (text errorp) (setq result (cons text errorp)))))
        (should (lispm-test--wait (lambda () result)))
        (should (equal (with-current-buffer (find-buffer-visiting clean) (buffer-string)) "new\n"))
        ;; Unsaved changes are left alone.
        (should (equal (with-current-buffer (find-buffer-visiting edited) (buffer-string)) "mine\nold\n"))
        ;; Not only after shell commands: after Lisp too; and the hooks the
        ;; reverts run know the agent did it.
        (let ((code (format "(call-process \"sh\" nil nil nil \"-c\" %S)"
                            (format "printf lisp > %s; touch -t 203101010000 %s"
                                    (shell-quote-argument clean) (shell-quote-argument clean))))
              reverted-by)
          (with-current-buffer (find-buffer-visiting clean)
            (add-hook 'after-revert-hook (lambda () (setq reverted-by lispm-current-agent)) nil t))
          (should-not (cdr (lispm-test--call agent "eval_elisp" `((code . ,code)))))
          (should (eq reverted-by agent)))
        (should (equal (with-current-buffer (find-buffer-visiting clean) (buffer-string)) "lisp"))
        ;; Not after calls that change no file.
        (lispm-test--change-on-disk clean "read\n")
        (lispm-test--call agent "list_buffers" nil)
        (should (equal (with-current-buffer (find-buffer-visiting clean) (buffer-string)) "lisp"))
        ;; Nor when the user would rather not.
        (let ((lispm-revert-after-calls nil))
          (lispm-test--call agent "eval_elisp" '((code . "1"))))
        (should (equal (with-current-buffer (find-buffer-visiting clean) (buffer-string)) "lisp"))
        ;; Nor buffers of files outside the agent's root.
        (let ((outside (make-temp-file "lispm-outside" nil ".txt" "out\n")))
          (unwind-protect
              (progn
                (find-file-noselect outside)
                (lispm-test--change-on-disk outside "changed\n")
                (lispm-test--call agent "eval_elisp" '((code . "1")))
                (should (equal (with-current-buffer (find-buffer-visiting outside) (buffer-string))
                               "out\n"))
                (should (equal (with-current-buffer (find-buffer-visiting clean) (buffer-string))
                               "read\n")))
            (kill-buffer (find-buffer-visiting outside))
            (delete-file outside)))
        ;; Session transcripts, whose positions the runtime holds, are not
        ;; reverted, not even for a tool: read as they are, not changed.
        (with-current-buffer (find-buffer-visiting clean) (setq-local lispm-session-mode t))
        (lispm-test--change-on-disk clean "changed\n")
        (lispm-test--call agent "eval_elisp" '((code . "1")))
        (should (string-match-p "\\`\\[the session of an agent, as LispM holds it; the file changed on disk\\]\n.*read"
                                (car (lispm-test--call agent "read_file" '((path . "clean.txt"))))))
        (should (string-match-p "the session of an agent"
                                (car (lispm-test--call agent "write_file"
                                                       '((path . "clean.txt") (content . "x"))))))
        (should (equal (with-current-buffer (find-buffer-visiting clean) (buffer-string)) "read\n"))
        (should (equal (lispm-test--disk clean) "changed\n"))))))

(ert-deftest lispm-test-unwritable-file ()
  "Tools say why they cannot change a file there already, and never ask.
Nothing is left of such a call: no buffer it visited, no journal
entry.  A buffer the user made writable is changed only while edits
are not saved: saving it would ask."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project :policy '((write . auto))))
          (file (expand-file-name "ro.txt" project))
          (calls '(("edit_file" . ((path . "ro.txt") (old_text . "a") (new_text . "b")))
                   ("write_file" . ((path . "ro.txt") (content . "b\n")))))
          (unwritable '("Cannot write ro.txt: it is not writable" . t)))
      (lispm-test--never-asking
        ;; A directory is no file to write or edit.
        (make-directory (expand-file-name "sub" project))
        (dolist (call '(("write_file" . ((path . "sub") (content . "x\n")))
                        ("edit_file" . ((path . "sub") (old_text . "x") (new_text . "y")))))
          (should (equal (lispm-test--call agent (car call) (cdr call))
                         '("Cannot write sub: it is a directory" . t))))
        (should-not (get-buffer "sub"))
        ;; Nor is a buffer the user made read-only changed.
        (with-temp-file file (insert "a\n"))
        (with-current-buffer (find-file-noselect file) (read-only-mode 1))
        (should (equal (lispm-test--call agent "edit_file" (cdar calls))
                       '("Cannot change buffer ro.txt: it is read-only" . t)))
        (kill-buffer (find-buffer-visiting file))
        (should-not (lispm-agent-journal agent))
        (set-file-modes file #o444)
        (unwind-protect
            ;; Root writes whatever the modes say.
            (unless (file-writable-p file)
              (dolist (call calls)
                ;; Not even while the call is proposed.
                (let ((lispm-current-agent agent))
                  (should-error (lispm-tool-would-change (lispm-get-tool (car call)) (cdr call))))
                (should (equal (lispm-test--call agent (car call) (cdr call)) unwritable))
                (should-not (find-buffer-visiting file)))
              ;; Open in Emacs, read-only as Emacs made it, or writable as
              ;; the user made it (C-x C-q): saving would ask all the same.
              (let ((buffer (find-file-noselect file)))
                (dolist (read-only '(t nil))
                  (with-current-buffer buffer (read-only-mode (if read-only 1 -1)))
                  (dolist (call `(("edit_buffer" . ((buffer . "ro.txt") (old_text . "a")
                                                    (new_text . "b")))
                                  ,@calls))
                    (let ((lispm-current-agent agent))
                      (should-error (lispm-tool-would-change (lispm-get-tool (car call))
                                                             (cdr call))))
                    (should (equal (lispm-test--call agent (car call) (cdr call)) unwritable))))
                (should (equal (with-current-buffer buffer (buffer-string)) "a\n"))
                (should-not (buffer-modified-p buffer))
                (should-not (lispm-agent-journal agent))
                ;; Edits not saved, the buffer the user made writable is
                ;; changed; saving it is up to them.
                (let ((lispm-save-edits nil))
                  (should (equal (lispm-test--call agent "edit_file" (cdar calls))
                                 '("Replaced 1 occurrence in ro.txt." . nil)))
                  (should (equal (with-current-buffer buffer (buffer-string)) "b\n"))
                  (should (buffer-modified-p buffer))
                  (should (lispm-agent-journal agent))
                  ;; Not one read-only, nor the file unless a buffer visits it.
                  (with-current-buffer buffer (read-only-mode 1))
                  (should (equal (lispm-test--call agent "write_file" (cdadr calls)) unwritable))
                  (with-current-buffer buffer (set-buffer-modified-p nil))
                  (kill-buffer buffer)
                  (should (equal (lispm-test--call agent "write_file" (cdadr calls)) unwritable))
                  (should-not (find-buffer-visiting file))))
              (should (equal (lispm-test--disk file) "a\n")))
          (set-file-modes file #o644))))))

(ert-deftest lispm-test-memory-changed-on-disk ()
  "Memory a person changed on disk, by hand or with git, is kept, without a question."
  (lispm-test-env
    (let ((agent (lispm-defagent keeper :root project)))
      (lispm-test--never-asking
        (lispm-test--call agent "remember" '((title . "First") (content . "a")))
        (let ((file (lispm-memory-file agent)))
          (lispm-test--change-on-disk file (concat (lispm-test--disk file) "* By hand\nb\n"))
          (should-not (cdr (lispm-test--call agent "remember" '((title . "Second") (content . "c")))))
          (let ((text (lispm-test--disk file)))
            (should (string-match-p "^\\* First$" text))
            (should (string-match-p "^\\* By hand$" text))
            (should (string-match-p "^\\* Second$" text)))
          ;; Unsaved changes, and a change on disk too: memory is read as
          ;; the user sees it, so sessions still start, but not changed.
          (with-current-buffer (find-buffer-visiting file)
            (goto-char (point-max))
            (insert "* Mine\nd\n"))
          (lispm-test--change-on-disk file (concat (lispm-test--disk file) "* On disk\ne\n"))
          (should (string-match-p "^- Mine$" (lispm-system-prompt agent)))
          (should (string-match-p "unsaved changes"
                                  (car (lispm-test--call agent "remember"
                                                         '((title . "Third") (content . "f"))))))
          (should-not (string-match-p "Third" (lispm-test--disk file)))
          ;; Emptied in Emacs: the header is not saved over the changed file.
          (let ((disk (lispm-test--disk file)))
            (with-current-buffer (find-buffer-visiting file) (erase-buffer))
            (lispm-system-prompt agent)
            (should (equal (lispm-test--disk file) disk))))))))

(ert-deftest lispm-test-memory-deleted-on-disk ()
  "Memory deleted on disk, by hand or with git, stays deleted."
  (lispm-test-env
    (let ((agent (lispm-defagent keeper :root project)))
      (lispm-test--never-asking
        (lispm-test--call agent "remember" '((title . "Old") (content . "a")))
        (let ((file (lispm-memory-file agent)))
          (should (find-buffer-visiting file))
          (delete-file file)
          (should (equal (car (lispm-test--call agent "recall" '((query . ""))))
                         "Memory is empty."))
          (lispm-test--call agent "remember" '((title . "New") (content . "b")))
          (let ((text (lispm-test--disk file)))
            (should (string-match-p "\\`#\\+title: Memory of " text))
            (should (string-match-p "^\\* New$" text))
            (should-not (string-match-p "^\\* Old$" text))))))))

(ert-deftest lispm-test-out-of-date-buffers-elsewhere ()
  "Instruction files, the turn diff and large files go by what is on disk."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project))
          (agents (expand-file-name "AGENTS.md" project))
          (a (expand-file-name "a.txt" project)))
      (lispm-test--never-asking
        ;; The system prompt has the instructions on disk, not in a stale buffer.
        (with-temp-file agents (insert "Old rules.\n"))
        (find-file-noselect agents)
        (lispm-test--change-on-disk agents "New rules.\n")
        (let ((prompt (lispm-system-prompt agent)))
          (should (string-match-p "New rules\\." prompt))
          (should-not (string-match-p "Old rules" prompt)))
        ;; The turn diff compares with what is on disk.
        (with-temp-file a (insert "a\n"))
        (setf (lispm-agent-turn agent) 1)
        (lispm-test--call agent "edit_file" '((path . "a.txt") (old_text . "a") (new_text . "A")))
        (lispm-test--change-on-disk a "on disk\n")
        (lispm-turn-diff agent)
        (should (string-match-p "^\\+on disk$" (with-current-buffer "*lispm-diff*" (buffer-string))))
        ;; A file too large to visit without asking is refused.
        (let ((large-file-warning-threshold 10)
              (big (expand-file-name "big.txt" project)))
          (with-temp-file big (insert (make-string 100 ?x) "\n"))
          (should (string-match-p "too large"
                                  (car (lispm-test--call agent "edit_file"
                                                         '((path . "big.txt") (old_text . "x")
                                                           (new_text . "y"))))))
          (should-not (find-buffer-visiting big)))))))

(ert-deftest lispm-test-revert-turn-conflict ()
  "A turn is reverted whole, or not at all while a file is in conflict."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project))
          (a (expand-file-name "a.txt" project))
          (b (expand-file-name "b.txt" project)))
      (lispm-test--never-asking
        (with-temp-file a (insert "a\n"))
        (with-temp-file b (insert "b\n"))
        (setf (lispm-agent-turn agent) 1)
        (lispm-test--call agent "edit_file" '((path . "a.txt") (old_text . "a") (new_text . "A")))
        (lispm-test--call agent "edit_file" '((path . "b.txt") (old_text . "b") (new_text . "B")))
        (with-current-buffer (find-buffer-visiting b)
          (goto-char (point-max))
          (insert "mine\n"))
        (lispm-test--change-on-disk b "disk\n")
        (should (string-match-p "Nothing reverted: b.txt"
                                (cadr (should-error (lispm-revert-turn agent) :type 'user-error))))
        (should (equal (lispm-test--disk a) "A\n"))
        ;; Once the user has settled it, the whole turn is reverted.
        (with-current-buffer (find-buffer-visiting b) (revert-buffer t t t))
        (lispm-revert-turn agent)
        (should (equal (lispm-test--disk a) "a\n"))
        (should (equal (lispm-test--disk b) "b\n"))))))

(provide 'lispm-remote-disk-test)
;;; lispm-remote-disk-test.el ends here
