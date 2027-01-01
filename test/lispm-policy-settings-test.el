;;; lispm-policy-settings-test.el --- Tests for Lisp policy, tool checks, and settings  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for Lisp policy, tool checks, and settings.

;;; Code:

(require 'lispm-test-helpers)

(ert-deftest lispm-test-lisp-computes ()
  "A program computes as Lisp does, and calls tools as functions."
  (lispm-test-env
    (lispm-test--write (expand-file-name "a.txt" project) "hello world\n")
    (let ((agent (lispm-defagent tester :root project)))
      (pcase-dolist (`(,code . ,expected)
                     '(("(mapcar (lambda (x) (* x x)) '(1 2 3))" . "=> (1 4 9)")
                       ("(cl-loop for i from 1 to 9 if (cl-oddp i) collect i)" . "=> (1 3 5 7 9)")
                       ("(pcase '(1 2) (`(,a ,b) (+ a b)))" . "=> 3")
                       ("(cl-block nil (dolist (x '(1 2 3)) (when (= x 2) (cl-return x))))" . "=> 2")
                       ("(letrec ((f (lambda (n) (if (< n 2) n (+ (funcall f (- n 1)) (funcall f (- n 2)))))))
                           (funcall f 10))"
                        . "=> 55")
                       ("(with-temp-buffer (insert \"abc\") (goto-char 1) (re-search-forward \"b\") (point))"
                        . "=> 3")
                       ;; Arguments that may be functions may be something else.
                       ("(list (alist-get \"a\" '((\"a\" . 1)) nil nil #'equal) (assoc \"b\" '((\"b\" . 2)) nil)
                               (sort (list 3 1 2) :lessp #'>) (locate-dominating-file \".\" \"no-such-file\"))"
                        . "=> (1 (\"b\" . 2) (3 2 1) nil)")
                       ;; Destructive functions work on a copy.
                       ("(let ((x (list 3 1 2))) (list (sort x #'<) (nreverse x) x))"
                        . "=> ((1 2 3) (2 1 3) (3 1 2))")
                       ("(princ \"hi\") (seq-filter (lambda (f) (string-suffix-p \".txt\" f)) (directory-files \".\"))"
                        . "hi\n=> (\"a.txt\")")))
        (should (equal (lispm-test--lisp agent code) (cons expected nil))))
      (should (equal (lispm-test--lisp agent "(string-trim (substring (read_file :path \"a.txt\") 7))")
                     '("Tool calls:\n- read_file a.txt\n\n=> hello world")))
      ;; A failed call signals an error the program may handle.
      (should (equal (lispm-test--lisp agent "(condition-case e (read_file :path \"no.txt\")
                                                (lispm-call-failed (car e)))")
                     '("Tool calls:\n- read_file no.txt (failed)\n\n=> lispm-call-failed")))
      (let ((result (lispm-test--lisp agent "(read_file :path \"no.txt\")")))
        (should (cdr result))
        (should (string-match-p "\\`Tool calls:\n- read_file no.txt (failed)\n\nTool call failed: read_file: No such file"
                                (car result)))))))

(ert-deftest lispm-test-lisp-refuses ()
  "A program acts only through tools: anything else it would do is refused."
  (lispm-test-env
    (lispm-test--write (expand-file-name "a" project) "keep me\n")
    (let ((agent (lispm-defagent tester :root project))
          (other (generate-new-buffer "other")))
      (with-current-buffer other (insert "text") (goto-char 3))
      (unwind-protect
          (progn
            (pcase-dolist (`(,code . ,why)
                           '(("(delete-file \"a\")" . "delete-file: it is not known")
                             ("(funcall (intern \"delete-file\") \"a\")" . "calling delete-file")
                             ("(assoc \"a\" '((\"a\")) 'delete-file)" . "calling delete-file")
                             ("(mapcar #'funcall (list #'delete-file))" . "calling delete-file")
                             ("(setq lispm-default-policy nil)" . "setting lispm-default-policy")
                             ("(let ((lispm-default-policy nil)) 1)" . "binding lispm-default-policy")
                             ("(setcdr (assq 'write lispm-default-policy) 'auto)" . "setcdr")
                             ("(eval-when-compile (delete-file \"a\"))" . "eval-when-compile")
                             ("(cl-flet ((f () 1)) (eval-when-compile (delete-file \"a\")))"
                              . "eval-when-compile")
                             ("(rx (eval (delete-file \"a\")))" . "eval")
                             ("(with-current-buffer \"other\" (insert \"x\"))" . "insert in other")
                             ("(with-current-buffer \"other\" (goto-char 1))" . "goto-char in other")
                             ("(condition-case nil (while t) (quit 1))" . "handling quit")
                             ("(throw 'exit nil)" . "throwing to exit")
                             ("(print 1 #'ignore)" . "print with argument 2")
                             ("(let ((x (list 1))) (match-data nil x))" . "match-data with argument 2")
                             ("lispm-default-policy" . "reading lispm-default-policy")
                             ("(sort (list 2 1) :key #'delete-file)" . "calling delete-file")
                             ("(read_file :path (propertize \"a\" 'face 'bold))" . "propertize")))
              (let ((result (lispm-test--lisp agent code)))
                (should (cdr result))
                (should (string-prefix-p (concat "Not allowed in run_lisp: " why) (car result)))))
            ;; Inside save-excursion point may move: it comes back.
            (should (equal (lispm-test--lisp agent "(with-current-buffer \"other\"
                                                      (save-excursion (goto-char 1) (looking-at \"te\")))")
                           '("=> t")))
            (should (= (with-current-buffer other (point)) 3))
            (should (equal (lispm-test--file project "a") "keep me\n")))
        (kill-buffer other)))))

(ert-deftest lispm-test-lisp-under-policy ()
  "A program's calls go through the policy: reads run, writes await approval.
The program waits; once a call is decided, it runs again, the calls
it made before keeping the results they had."
  (lispm-test-env
    (lispm-test--write (expand-file-name "a.txt" project) "hello world\n")
    (lispm-test--write (expand-file-name "b.txt" project) "bye world\n")
    (let ((agent (lispm-defagent tester :root project :policy '((exec . auto))))
          (code "(let (changed)
                   (dolist (f '(\"a.txt\" \"b.txt\"))
                     (when (string-search \"world\" (read_file :path f))
                       (condition-case e
                           (progn (edit_file :path f :old-text \"world\" :new-text \"lisp\")
                                  (push f changed))
                         (lispm-call-denied (princ (cadr e))))))
                   (princ (car (split-string (run_shell :command \"echo shell\") \"\\n\")))
                   changed)"))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "run_lisp" `((code . ,code))))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell agent "Greet lisp")
      (should (lispm-test--wait (lispm-test--previewed agent)))
      (should (equal (lispm-agent-status agent) "1 call awaits approval"))
      (should (equal (plist-get (lispm-asked (gethash "t1" (lispm-agent-pending agent))) :input)
                     '((path . "a.txt") (old_text . "world") (new_text . "lisp"))))
      (should (string-match-p "^\\*\\* WAITING run_lisp .*\n\\(?:.*\n\\)*\\*\\*\\* Asks: edit_file  a.txt\n\\(?:.*\n\\)*\\*\\*\\* Preview\n\\(?:.*\n\\)*\\+hello lisp"
                              (lispm-test--transcript agent)))
      (lispm-resolve agent "t1" 'approve)
      (should (lispm-test--wait (lambda () (equal (plist-get (lispm-asked (gethash "t1" (lispm-agent-pending agent)))
                                                             :input)
                                                  '((path . "b.txt") (old_text . "world") (new_text . "lisp"))))))
      (should (equal (lispm-test--file project "a.txt") "hello lisp\n"))
      (lispm-resolve agent "t1" 'deny "not b")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal (lispm-test--file project "b.txt") "bye world\n"))
      (let* ((messages (alist-get 'messages (car lispm-test--requests)))
             (result (aref (alist-get 'content (aref messages 2)) 0)))
        (should (equal (alist-get 'content result)
                       (concat "Tool calls:\n- read_file a.txt\n- edit_file a.txt\n- read_file b.txt\n"
                               "- edit_file b.txt (denied)\n- run_shell echo shell\n\n"
                               "edit_file: The user denied this call. Their reason: not bshell\n"
                               "=> (\"a.txt\")")))
        (should-not (alist-get 'is_error result)))
      (should (string-match-p "^\\*\\* DONE run_lisp" (lispm-test--transcript agent))))))

(ert-deftest lispm-test-lisp-replay ()
  "Run again after a call it waited for, a program gets the results its calls had.
They do not run again, even if what they read has changed since."
  (lispm-test-env
    (lispm-test--write (expand-file-name "a.txt" project) "hello world\n")
    (let ((agent (lispm-defagent tester :root project)))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "tool_use"
                                        (lispm-test--tool "t1" "run_lisp"
                                                          '((code . "(write_file :path \"b.txt\"
                                                                                 :content (read_file :path \"a.txt\"))"))))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Copied.")))))
      (lispm-tell agent "copy")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting))))
      (lispm-test--write (expand-file-name "a.txt" project) "changed\n")
      (lispm-resolve agent "t1" 'approve)
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal (lispm-test--file project "b.txt") "     1\thello world\n"))
      (should (string-match-p "Tool calls:\n- read_file a.txt\n- write_file b.txt\n\n=> Created b.txt."
                              (lispm-test--transcript agent))))))

(ert-deftest lispm-test-lisp-policy ()
  "A program may do no more than its agent: denied calls fail at once.
Running one is of the class `lisp', which an agent that may not read
is denied too, as programs read Emacs."
  (lispm-test-env
    (lispm-test--write (expand-file-name "a.txt" project) "hello world\n")
    (let ((agent (lispm-defagent tester :root project :policy '((write . deny)))))
      (should (equal (lispm-test--lisp agent "(condition-case e
                                                 (write_file :path \"b.txt\" :content \"x\")
                                               (lispm-call-denied (cadr e)))")
                     '("Tool calls:\n- write_file b.txt (denied)\n\n=> write_file: Denied by policy: tester may not use write tools.")))
      (should-not (file-exists-p (expand-file-name "b.txt" project))))
    (should (eq (lispm-policy-action (lispm-defagent t2 :root project :policy '((read . ask)))
                                     'lisp)
                'ask))
    (should (eq (lispm-policy-action (lispm-defagent t3 :root project) 'lisp) 'auto))
    (let ((agent (lispm-defagent t4 :root project :policy '((lisp . deny)))))
      (setq lispm-test--scripts
            `((t4 ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "run_lisp" '((code . "1"))))
                  ,(lispm-test--msg "end_turn" (lispm-test--text "OK.")))))
      (lispm-tell agent "go")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (string-match-p "^\\*\\* DENIED run_lisp" (lispm-test--transcript agent))))))

(ert-deftest lispm-test-lisp-abort ()
  "Stopping the turn stops the program: whatever it waited for, it goes no further."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project :policy '((exec . auto) (write . auto)))))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "tool_use"
                                        (lispm-test--tool "t1" "run_lisp"
                                                          '((code . "(run_shell :command \"sleep 2\")
                                                                     (write_file :path \"after.txt\" :content \"x\")")))))))
      (lispm-tell agent "go")
      (should (lispm-test--wait (lambda () (seq-some (lambda (p) (eq (process-get p 'lispm-agent) agent))
                                                     (process-list)))))
      (lispm-abort agent)
      (should (eq (lispm-agent-state agent) 'idle))
      (accept-process-output nil 0.3)
      (should-not (file-exists-p (expand-file-name "after.txt" project)))
      (should (string-match-p "^\\*\\* FAILED run_lisp" (lispm-test--transcript agent))))))

(ert-deftest lispm-test-lisp-chat-approval ()
  "The chat asks about a program's call as about any call; 2 allows its tool for good."
  (lispm-test-env
    (lispm-test--write (expand-file-name "a.txt" project) "one\ntwo\n")
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent)))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "tool_use"
                                        (lispm-test--tool "t1" "run_lisp"
                                                          '((code . "(edit_file :path \"a.txt\" :old-text \"one\" :new-text \"1\")
                                                                     (edit_file :path \"a.txt\" :old-text \"two\" :new-text \"2\")"))))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "ok")))))
      (lispm-test--chat-type chat "go")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting))))
      (let ((text (lispm-test--chat-text chat)))
        (should (string-match-p "│ Edit file · in the program Lisp runs" text))
        (should (string-match-p "│   \\+1 " text))
        (should (string-match-p "Do you want to make this edit to a\\.txt\\?" text))
        (should (string-match-p "2\\. Yes, and don't ask again for Update calls by this agent" text)))
      (lispm-test--chat-key chat "M-2")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal (lispm-agent-allowed agent) '("edit_file")))
      (should (equal (lispm-test--file project "a.txt") "1\n2\n")))))

;;;; Checks of tool calls

(defun lispm-test--watch-paths (_agent _tool input)
  "A check of tool calls: some files are watched, some refused."
  (pcase (and (consp input) (alist-get 'path input))
    ("asked.txt" '(ask . "That file is watched."))
    ("denied.txt" '(deny . "Not that file."))))

(defun lispm-test--refuse (_agent _tool _input)
  "A check of tool calls that refuses every call, saying nothing."
  'deny)

(ert-deftest lispm-test-tool-action-functions ()
  "Functions may have a call ask or refuse it, never let one through.
The strictest answer wins, with the reasons of those giving it; an
error, or an answer that is not one, asks."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester :root project :policy '((write . auto) (shell . deny))))
           (write (lispm-get-tool "write_file"))
           (asked '((path . "asked.txt")))
           (consulted 0)
           (count (lambda (&rest _) (cl-incf consulted) nil))
           (lispm-tool-action-functions (list count #'lispm-test--watch-paths)))
      ;; Nil leaves the call as LispM's rules decide it.
      (should (equal (lispm-tool-decision agent write '((path . "b.txt"))) '(auto)))
      (should (equal (lispm-tool-decision agent write asked) '(ask "That file is watched.")))
      (should (eq (lispm-tool-action agent write asked) 'ask))
      (should (equal (lispm-tool-decision agent write '((path . "denied.txt"))) '(deny "Not that file.")))
      (should (equal (lispm-tools-denial agent write '("Not that file.")) "Denied: Not that file."))
      ;; What LispM's rules deny is denied without asking anyone.
      (setq consulted 0)
      (should (equal (lispm-tool-decision agent (lispm-get-tool "run_shell") '((command . "make")))
                     '(deny)))
      (should (= consulted 0))
      (should (equal (lispm-tools-denial agent (lispm-get-tool "run_shell") nil)
                     "Denied by policy: tester may not use shell tools."))
      ;; The strictest answer wins; a bare one is given a reason.
      (let ((lispm-tool-action-functions (list #'lispm-test--watch-paths #'lispm-test--refuse)))
        (should (equal (lispm-tool-decision agent write asked)
                       '(deny "`lispm-test--refuse' refused it."))))
      ;; An error asks, and so does anything that is not an answer: `auto'
      ;; would relax what LispM decided.
      (let ((lispm-tool-action-functions (list (lambda (&rest _) (error "Broken")))))
        (should (equal (lispm-tool-decision agent write '((path . "b.txt")))
                       '(ask "A function of `lispm-tool-action-functions' failed: Broken."))))
      (let ((lispm-tool-action-functions (list (lambda (&rest _) 'auto))))
        (should (eq (lispm-tool-action agent write '((path . "b.txt"))) 'ask)))
      ;; A call the user allowed for good is asked about again.
      (push "write_file" (lispm-agent-allowed agent))
      (setf (lispm-agent-policy agent) '((write . ask)))
      (should (eq (lispm-tool-action agent write '((path . "b.txt"))) 'auto))
      (should (eq (lispm-tool-action agent write asked) 'ask)))))

(ert-deftest lispm-test-tool-action-reasons ()
  "A call a check refuses tells the model why; one it asks about shows why.
The reason is in the call's preview, in the chat's approval and in a
session reopened; approving a call for good approves no other call a
check still asks about."
  (lispm-test-env
    (let* ((lispm-tool-action-functions (list #'lispm-test--watch-paths))
           (default-directory project)
           (agent (lispm-start))
           (chat (lispm-chat agent)))
      (setq lispm-test--scripts
            `((assistant@project
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "t1" "write_file"
                                                   '((why . "w") (path . "denied.txt") (content . "x\n")))
                                 (lispm-test--tool "t2" "write_file"
                                                   '((why . "w") (path . "b.txt") (content . "b\n")))
                                 (lispm-test--tool "t3" "write_file"
                                                   '((why . "w") (path . "asked.txt") (content . "a\n")))))))
      (lispm-test--chat-type chat "go")
      (should (lispm-test--wait (lambda () (and (funcall (lispm-test--previewed agent 2))
                                                (= (length (lispm-waiting-calls agent)) 2)))))
      (let ((transcript (lispm-test--transcript agent)))
        (should (string-match-p "^\\*\\* DENIED write_file  denied\\.txt\n\\(?:.*\n\\)*?Denied: Not that file\\.$"
                                transcript))
        (should (string-match-p "^\\*\\*\\* Preview\n- That file is watched\\.\n#\\+begin_src diff\n" transcript)))
      (should (equal (plist-get (lispm-asked (gethash "t3" (lispm-agent-pending agent))) :reasons)
                     '("That file is watched.")))
      ;; Allowing writes for good runs b.txt's, not asked.txt's.
      (lispm-allow agent "t2")
      (should (lispm-test--wait (lambda () (equal (lispm-waiting-calls agent) '("t3")))))
      (should (string-match-p "│   That file is watched\\. +│" (lispm-test--chat-text chat)))
      ;; Reopened, the session still says why.
      (let* ((file (lispm-test--crash agent))
             (revived (lispm-resume-file file)))
        (should (equal (lispm-waiting-calls revived) '("t3")))
        (should (equal (plist-get (lispm-asked (gethash "t3" (lispm-agent-pending revived))) :reasons)
                       '("That file is watched.")))
        (push `(assistant@project ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))
              lispm-test--scripts)
        (lispm-resolve revived "t3" 'approve)
        (should (lispm-test--wait (lispm-test--idle-p revived)))
        (should (equal (lispm-test--file project "asked.txt") "a\n"))
        (should-not (file-exists-p (expand-file-name "denied.txt" project)))))))

(ert-deftest lispm-test-tool-action-in-programs ()
  "A program's calls are checked as the model's: refused, or asked about with why."
  (lispm-test-env
    (let ((lispm-tool-action-functions (list #'lispm-test--watch-paths))
          (agent (lispm-defagent tester :root project :policy '((write . auto)))))
      (should (equal (lispm-test--lisp agent "(condition-case e
                                                 (write_file :path \"denied.txt\" :content \"x\")
                                               (lispm-call-denied (cadr e)))")
                     '("Tool calls:\n- write_file denied.txt (denied)\n\n=> write_file: Denied: Not that file.")))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "tool_use"
                                        (lispm-test--tool "t1" "run_lisp"
                                                          '((code . "(write_file :path \"asked.txt\" :content \"a\")"))))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell agent "write")
      (should (lispm-test--wait (lispm-test--previewed agent)))
      (should (equal (plist-get (lispm-asked (gethash "t1" (lispm-agent-pending agent))) :reasons)
                     '("That file is watched.")))
      (should (string-match-p "^\\*\\*\\* Asks: write_file  asked\\.txt\n\\(?:.*\n\\)*\\*\\*\\* Preview\n- That file is watched\\.$"
                              (lispm-test--transcript agent)))
      (lispm-resolve agent "t1" 'approve)
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal (lispm-test--file project "asked.txt") "a\n")))))

(ert-deftest lispm-test-write-outside-root ()
  "Writes outside an agent's root ask, whatever its policy: by path or by buffer."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester :root project :policy '((write . auto))))
           (outside (expand-file-name "../outside.txt" project))
           (buffer (progn (lispm-test--write outside "x\n") (find-file-noselect outside))))
      (unwind-protect
          (progn
            (should (eq (lispm-tool-action agent (lispm-get-tool "edit_file") '((path . "in.txt"))) 'auto))
            (should (eq (lispm-tool-action agent (lispm-get-tool "edit_file") `((path . ,outside))) 'ask))
            (should (eq (lispm-tool-action agent (lispm-get-tool "edit_buffer")
                                           `((buffer . ,(buffer-name buffer))))
                        'ask))
            (should (eq (lispm-tool-action agent (lispm-get-tool "edit_buffer") '((buffer . "*scratch*")))
                        'auto)))
        (kill-buffer buffer)))))

(ert-deftest lispm-test-settings-model ()
  "The model offered and chosen: each backend's own and those it names,
those programs add for backends there are, the one chosen; choosing one
sets backend and model, the backend's own as nil, saved when asked."
  (lispm-test--with-settings
    (setf (alist-get 'test lispm-backends) '(:api anthropic :url "http://fake.invalid" :model "test-model"
                                                  :models ("test-small" "test-model")))
    (add-hook 'lispm-model-choices-functions
              (lambda () '((:backend test :model "test-large" :label "Large")
                           (:backend nowhere :model "lost"))))
    (let ((choices (lispm-model-choices)))
      (should (equal (seq-take choices 2) '((:backend test :model "test-model")
                                            (:backend test :model "test-small"))))
      (should (member '(:backend anthropic :model "claude-opus-5-5") choices))
      (should (member '(:backend test :model "test-large" :label "Large") choices))
      (should-not (seq-find (lambda (choice) (eq (plist-get choice :backend) 'nowhere)) choices)))
    (lispm-set-model 'anthropic "claude-sonnet-5-5")
    (should (eq lispm-backend 'anthropic))
    (should (equal lispm-model "claude-sonnet-5-5"))
    (should (equal (lispm-default-model) "claude-sonnet-5-5"))
    ;; A model of no backend's list is offered, being chosen.
    (should (member '(:backend anthropic :model "claude-sonnet-5-5") (lispm-model-choices)))
    (should-not saved)
    (lispm-set-model 'test "test-model" t)
    (should (eq lispm-backend 'test))
    (should-not lispm-model)
    (should (equal saved '(lispm-model lispm-backend)))
    (should-error (lispm-set-model 'nowhere nil) :type 'user-error)
    (lispm-set-effort "high" t)
    (should (equal lispm-effort "high"))
    (should (equal (lispm-effort-name "xhigh") "Extra high"))
    (should-error (lispm-set-effort "turbo") :type 'user-error)))

(ert-deftest lispm-test-settings-model-status ()
  "How the backend stands, told without asking anyone for a key, unless a
program tells it; and what programs offer to do about it."
  (lispm-test--with-settings
    (let ((status (lispm-model-status)))
      (should (equal (list (plist-get status :backend) (plist-get status :model) (plist-get status :effort)
                           (plist-get status :state))
                     '(test "test-model" "medium" ready)))
      (should (equal (plist-get status :message) "Ready; it needs no key.")))
    (setf (alist-get 'own lispm-backends) '(:api openai :url "https://own.example/v1" :model "m"
                                                 :key-env "LISPM_TEST_OWN_KEY"))
    (setq lispm-backend 'own)
    (let ((process-environment (cons "LISPM_TEST_OWN_KEY" process-environment)))
      (should (eq (plist-get (lispm-model-status) :state) 'no-key))
      (should (string-search "LISPM_TEST_OWN_KEY" (plist-get (lispm-model-status) :message))))
    (let ((process-environment (cons "LISPM_TEST_OWN_KEY=k" process-environment)))
      (should (eq (plist-get (lispm-model-status) :state) 'ready)))
    ;; auth-source is never asked: it may want a passphrase.
    (cl-letf (((symbol-function 'auth-source-search) (lambda (&rest _) (error "Asked auth-source"))))
      (setq lispm-backend 'anthropic)
      (let ((status (lispm-model-status)))
        (should (eq (plist-get status :state) 'unchecked))
        (should (string-search "ANTHROPIC_API_KEY" (plist-get status :message)))
        (should (string-search "api.anthropic.com" (plist-get status :message)))))
    (setq lispm-backend 'nowhere)
    (should (eq (plist-get (lispm-model-status) :state) 'unknown))
    (setq lispm-backend nil)
    (let ((status (lispm-model-status)))
      (should (eq (plist-get status :state) 'none))
      (should-not (plist-get status :model))
      (should (string-search "choose a model or set an API key" (plist-get status :message))))
    (let ((lispm-backends nil))
      (should (string-search "add one in LispM's settings" (plist-get (lispm-model-status) :message))))
    (add-hook 'lispm-backend-status-functions
              (lambda (name _backend) (and (null name) '(:state starting :message "Starting the gateway."))))
    (should (equal (plist-get (lispm-model-status) :message) "Starting the gateway."))
    (add-hook 'lispm-backend-action-functions
              (lambda (name) (list (list (format "Set Up %s…" (or name "a Backend")) #'ignore))))
    (should (equal (lispm-backend-actions) '(("Set Up a Backend…" ignore))))
    ;; Another program's hook that fails breaks nothing; one telling no
    ;; message has its state said.
    (let ((inhibit-message t))
      (add-hook 'lispm-backend-status-functions (lambda (&rest _) (error "Broken")) -90)
      (add-hook 'lispm-backend-action-functions (lambda (_) (error "Broken")) -90)
      (add-hook 'lispm-model-choices-functions (lambda () (error "Broken")))
      (should (equal (plist-get (lispm-model-status) :message) "Starting the gateway."))
      (should (equal (lispm-backend-actions) '(("Set Up a Backend…" ignore))))
      (should (listp (lispm-model-choices)))
      (add-hook 'lispm-backend-status-functions (lambda (&rest _) '(:state starting)) -95)
      (should (equal (plist-get (lispm-model-status) :message) "starting")))))

(ert-deftest lispm-test-settings-backends ()
  "Backends are added, changed and removed, kept for later starts; their
keys kept encrypted with them."
  (lispm-test--with-settings
    (let ((deleted nil))
      (cl-letf (((symbol-function 'lispm-secret-delete)
                 (lambda (id) (push id deleted) t)))
        (lispm-backend-add 'gateway '(:api openai :url " https://gateway.example/v1/ "
                                                :model " big-model " :features (streaming))
                           t)
        (let ((backend (lispm-backend-get 'gateway)))
          (should (eq (plist-get backend :api) 'openai))
          (should (equal (plist-get backend :url) "https://gateway.example/v1"))
          (should (equal (plist-get backend :model) "big-model"))
          (should (equal (plist-get backend :features) '(streaming))))
        ;; What it gives is a copy.
        (setf (plist-get (lispm-backend-get 'gateway) :url) "elsewhere")
        (should (equal (plist-get (lispm-backend-get 'gateway) :url)
                       "https://gateway.example/v1"))
        (should (memq 'lispm-backends saved))
        ;; Nor a name taken, one that cannot be, an API LispM does not
        ;; speak, an address, or no model.
        (should-error (lispm-backend-add 'gateway '(:api openai :url "https://x.example"
                                                             :model "m"))
                      :type 'user-error)
        (should-error (lispm-backend-add (intern "bad name")
                                         '(:api openai :url "https://x.example" :model "m"))
                      :type 'user-error)
        (should-error (lispm-backend-add 'gemini '(:api gemini :url "https://x.example"
                                                             :model "m"))
                      :type 'user-error)
        (should-error (lispm-backend-add 'nowhere '(:api openai :url "x.example" :model "m"))
                      :type 'user-error)
        (should-error (lispm-backend-add 'bare '(:api openai :url "https://x.example"))
                      :type 'user-error)
        ;; Changed in its place.
        (lispm-backend-change 'gateway '(:api anthropic :url "https://gateway.example/v2"
                                                 :model "small"
                                                 :key (secret . lispm-backend-gateway))
                              t)
        (should (eq (plist-get (lispm-backend-get 'gateway) :api) 'anthropic))
        (should (equal (plist-get (lispm-backend-get 'gateway) :key)
                       '(secret . lispm-backend-gateway)))
        (should-error (lispm-backend-change 'nowhere '(:api openai :url "https://x.example"
                                                                 :model "m"))
                      :type 'user-error)
        ;; Removed, its key with it once no other backend keeps it; and
        ;; the one agents used, leaving them none.
        (setq lispm-backend 'gateway
              lispm-model "small")
        (lispm-backend-remove 'gateway t)
        (should-not (lispm-backend-get 'gateway))
        (should-not lispm-backend)
        (should-not lispm-model)
        (should (equal deleted '(lispm-backend-gateway)))
        (should-error (lispm-backend-remove 'gateway) :type 'user-error)
        (lispm-backend-add 'a '(:api openai :url "https://a.example" :model "m"
                                        :key (secret . shared))
                           t)
        (lispm-backend-add 'b '(:api openai :url "https://b.example" :model "m"
                                        :key (secret . shared))
                           t)
        (lispm-backend-remove 'a t)
        (should (equal deleted '(lispm-backend-gateway)))
        (lispm-backend-remove 'b t)
        (should (equal deleted '(shared lispm-backend-gateway)))))))

(ert-deftest lispm-test-settings-backend-status-secret ()
  "A backend whose key is kept encrypted is ready when the store has it,
asked without decrypting or prompting."
  (lispm-test--with-settings
    (let ((lispm-backends '((gateway :api openai :url "https://gateway.example/v1" :model "m"
                                     :key (secret . lispm-backend-gateway))))
          (lispm-backend nil)
          (checked nil))
      (cl-letf (((symbol-function 'lispm-secret-get)
                 (lambda (&rest _) (error "Should not decrypt during status check")))
                ((symbol-function 'lispm-secret-exists-p)
                 (lambda (id) (push id checked) nil)))
        (should-not (lispm-backend-name))
        (setq lispm-backend 'gateway)
        (let ((status (lispm-model-status)))
          (should (eq (plist-get status :state) 'no-key))
          (should (equal (plist-get status :message)
                         "No key: set it in LispM's settings."))
          (should (equal checked '(lispm-backend-gateway lispm-backend-gateway)))))
      (cl-letf (((symbol-function 'lispm-secret-exists-p) (lambda (&rest _) t)))
        (let ((lispm-backend nil))
          (should (eq (lispm-backend-name) 'gateway)))
        (let ((status (lispm-model-status)))
          (should (eq (plist-get status :state) 'ready))
          (should (equal (plist-get status :message)
                         "Ready; its key is stored encrypted."))))
      ;; An error checking store availability reports no key at hand.
      (cl-letf (((symbol-function 'lispm-secret-exists-p) (lambda (&rest _) (error "Locked"))))
        (should (eq (plist-get (lispm-model-status) :state) 'no-key))))))

(ert-deftest lispm-test-settings-change-hook ()
  "The change hook runs once a setting changed, once for changes made
together, however they were made."
  (lispm-test--with-settings
    (let ((runs 0))
      (add-hook 'lispm-settings-change-hook (lambda () (setq runs (1+ runs))))
      (lispm-set-model 'anthropic "claude-sonnet-5-5")
      (setq lispm-git t)
      (should (lispm-test--wait (lambda () (null lispm-settings--timer)) 2))
      (should (= runs 1))
      (setq lispm-effort "low")
      (should (lispm-test--wait (lambda () (null lispm-settings--timer)) 2))
      (should (= runs 2))
      (should-error (lispm-settings-set 'lispm-max-steps 3)))))

(ert-deftest lispm-test-settings-permissions ()
  "The default policy's action for a class changes in its place, a class
it lacks added; a class split from another reads that one's action."
  (lispm-test--with-settings
    (setq lispm-default-policy '((read . auto) (exec . ask) (write . ask)))
    (should (eq (lispm-default-permission 'shell) 'ask))
    (should (eq (lispm-default-permission 'web) 'ask))
    (lispm-set-default-permission 'write 'auto t)
    (should (equal lispm-default-policy '((read . auto) (exec . ask) (write . auto))))
    (should (equal saved '(lispm-default-policy)))
    (lispm-set-default-permission 'shell 'deny)
    (should (equal lispm-default-policy '((read . auto) (exec . ask) (write . auto) (shell . deny))))
    (should (eq (lispm-default-permission 'shell) 'deny))
    (should-error (lispm-set-default-permission 'fly 'auto) :type 'user-error)
    (should-error (lispm-set-default-permission 'web 'sometimes) :type 'user-error)
    (should (equal (mapcar #'car lispm-permission-classes)
                   '(read memory comm lisp write shell exec mcp web)))
    (should (equal (lispm-permission-action-name 'auto) "Allow"))
    (should (equal (lispm-permission-class-description 'shell) "Run shell commands"))
    (setq lispm-trusted-skills '(("~/p/.lispm/skills/a.org" . "h1") ("~/q/.lispm/skills/b" . "h2")))
    (should (equal (lispm-trusted-skill-files) '("~/p/.lispm/skills/a.org" "~/q/.lispm/skills/b")))
    ;; Even once its file is gone.
    (lispm-untrust-skill "~/p/.lispm/skills/a.org")
    (should (equal lispm-trusted-skills '(("~/q/.lispm/skills/b" . "h2"))))))

(ert-deftest lispm-test-settings-permission-presets ()
  "Permission presets switch default policy and `lispm-auto-approve-all',
supporting Codex-style names and aliases."
  (lispm-test--with-settings
    (let ((lispm-auto-approve-all nil))
      (should (eq (lispm-permission-preset-named "read-only") 'read-only))
      (should (eq (lispm-permission-preset-named "workspace-write") 'auto))
      (should (eq (lispm-permission-preset-named "danger-full-access") 'full-access))
      (should (eq (lispm-permission-preset-named "yolo") 'full-access))
      (lispm-set-permission-preset 'read-only t)
      (should (eq (lispm-permission-preset) 'read-only))
      (should (eq (lispm-default-permission 'write) 'ask))
      (should-not lispm-auto-approve-all)
      (should (memq 'lispm-default-policy saved))
      (should (memq 'lispm-auto-approve-all saved))
      (lispm-set-permission-preset 'auto)
      (should (eq (lispm-permission-preset) 'auto))
      (should (eq (lispm-default-permission 'write) 'auto))
      (should-not lispm-auto-approve-all)
      (lispm-set-permission-preset 'full-access)
      (should (eq (lispm-permission-preset) 'full-access))
      (should lispm-auto-approve-all)
      (lispm-set-auto-approve-all nil t)
      (should-not lispm-auto-approve-all)
      (should (eq (lispm-permission-preset) 'auto))
      (lispm-set-default-permission 'web 'deny)
      (should-not (lispm-permission-preset))
      (should (equal (lispm-permission-preset-name nil) "Custom"))
      (should-error (lispm-set-permission-preset 'unknown) :type 'user-error))))

(ert-deftest lispm-test-chat-permissions ()
  "The `/permissions' chat command switches presets, reports status,
completes arguments, and governs outside-root write approval."
  (lispm-test--with-settings
    (let* ((lispm-auto-approve-all nil)
           (root (make-temp-file "lispm-perm-root-" t))
           (outside (make-temp-file "lispm-perm-out-" t))
           (agent (lispm-agent--create :name "perm-agent" :role 'assistant :root root))
           (edit-tool (lispm-get-tool "edit_file"))
           (in-input `((path . ,(expand-file-name "a.txt" root))))
           (out-input `((path . ,(expand-file-name "b.txt" outside))))
           (messages nil))
      (unwind-protect
          (cl-letf (((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages))))
            (lispm-chat-command agent "/permissions read-only")
            (should (eq (lispm-tool-action agent edit-tool in-input) 'ask))
            (should (eq (lispm-tool-action agent edit-tool out-input) 'ask))
            (lispm-chat-command agent "/permissions auto")
            (should (eq (lispm-tool-action agent edit-tool in-input) 'auto))
            (should (eq (lispm-tool-action agent edit-tool out-input) 'ask))
            (lispm-chat-command agent "/permissions full-access")
            (should (eq (lispm-tool-action agent edit-tool in-input) 'auto))
            (should (eq (lispm-tool-action agent edit-tool out-input) 'auto))
            (lispm-chat-command agent "/permissions status")
            (should (string-search "Full Access" (car messages)))
            (should (string-search "auto-approve-all: on" (car messages)))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (&rest _) "Read Only")))
              (lispm-chat-command agent "/permissions")
              (should (eq (lispm-permission-preset) 'read-only)))
            ;; Custom policy provides a non-nil default to `completing-read' and
            ;; ignores an empty selection instead of signaling an error.
            (lispm-set-default-permission 'web 'deny)
            (should-not (lispm-permission-preset))
            (let (seen-default)
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt _coll &optional _pred _req _init _hist def)
                           (setq seen-default def)
                           "")))
                (lispm-chat-command agent "/permissions")
                (should (equal seen-default "Auto"))
                (should-not (lispm-permission-preset))))
            (with-temp-buffer
              (setq-local lispm-chat-input-start (point-min))
              (insert "/permissions ")
              (let ((capf (lispm-chat-complete)))
                (should capf)
                (should (equal (nth 2 capf)
                               '("read-only" "auto" "full-access" "status"))))))
        (delete-directory root t)
        (delete-directory outside t)))))

(ert-deftest lispm-test-chat-effort-command ()
  "Session-scoped `/effort' inspects, validates, completes, resets on `/clear', and applies effort."
  (lispm-test--with-settings
    (let* ((lispm-effort "medium")
           (lispm-backends
            '((oa-supported :api openai :url "http://example.invalid/v1"
                            :model "m1" :features (streaming reasoning-effort))
              (oa-plain :api openai :url "http://example.invalid/v1"
                        :model "m2" :features (streaming))
              (anth-default :url "http://example.invalid" :model "c1" :features (streaming))))
           (root (make-temp-file "lispm-effort-root-" t))
           (a1 (lispm-agent--create :name 'effort-a1 :role 'assistant :root root
                                    :backend 'oa-supported :model "m1" :effort "low"
                                    :standing t))
           (a2 (lispm-agent--create :name 'effort-a2 :role 'assistant :root root
                                    :backend 'oa-plain :model "m2"))
           (a3 (lispm-agent--create :name 'effort-a3 :role 'assistant :root root
                                    :backend 'anth-default :model "c1"))
           (messages nil))
      (unwind-protect
          (cl-letf (((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages))))
            ;; 1. Inspect with no argument shows requested effort and client send status.
            (lispm-chat-command a1 "/effort")
            (should (string-search "low" (car messages)))
            (should (string-search "sent in requests" (car messages)))
            (should (string-search "may not confirm effective effort" (car messages)))
            (lispm-chat-command a2 "/effort")
            (should (string-search "not sent; omitted from requests" (car messages)))
            ;; Missing `:api' defaults to `anthropic', which always sends effort.
            (lispm-chat-command a3 "/effort")
            (should (string-search "sent in requests" (car messages)))
            ;; 2. Set effort on a1 (uninitialized standing agent); session opens first so override sticks.
            (lispm-chat-command a1 "/effort high")
            (should (buffer-live-p (lispm-agent-buffer a1)))
            (lispm-session-buffer a1)
            (should (equal (lispm-agent-session-effort a1) "high"))
            (should (equal (lispm-agent-effort a1) "low"))
            (should (equal (lispm-agent-effort* a1) "high"))
            (should-not (lispm-agent-session-effort a2))
            (should (equal lispm-effort "medium"))
            ;; 3. Next request includes `reasoning_effort' on supported backend, omits on unsupported.
            (let* ((env1 (lispm-api-request (lispm-backend (lispm-backend-name a1))
                                            (lispm-agent-model* a1)
                                            (lispm-agent-effort* a1) "sys" nil nil))
                   (body1 (lispm-api-envelope-body env1))
                   (env2 (lispm-api-request (lispm-backend (lispm-backend-name a2))
                                            (lispm-agent-model* a2)
                                            (lispm-agent-effort* a2) "sys" nil nil))
                   (body2 (lispm-api-envelope-body env2)))
              (should (equal (alist-get 'reasoning_effort body1) "high"))
              (should-not (assq 'reasoning_effort body2)))
            ;; 4. Invalid choice signals user-error and leaves previous selection intact.
            (should-error (lispm-chat-command a1 "/effort turbo") :type 'user-error)
            (should (equal (lispm-agent-effort* a1) "high"))
            ;; 5. Fresh session on standing agent clears session override back to role default.
            (lispm-session-buffer a1 t)
            (should-not (lispm-agent-session-effort a1))
            (should (equal (lispm-agent-effort* a1) "low"))
            ;; Adopting a different or missing session ID clears session-effort; same ID preserves it.
            (lispm-chat-command a1 "/effort max")
            (let ((same-id (lispm-agent-id a1)))
              (lispm--adopt-session-id a1 same-id)
              (should (equal (lispm-agent-session-effort a1) "max"))
              (lispm--adopt-session-id a1 nil)
              (should-not (lispm-agent-session-effort a1))
              (lispm-chat-command a1 "/effort max")
              (lispm--adopt-session-id a1 "20261228-000000-other")
              (should-not (lispm-agent-session-effort a1))
              (should (equal (lispm-agent-effort* a1) "low")))
            ;; Implicit fresh standing session (no recorded file, `new' nil) also clears override.
            (lispm-chat-command a1 "/effort high")
            (when (buffer-live-p (lispm-agent-buffer a1))
              (let ((file (buffer-file-name (lispm-agent-buffer a1))))
                (kill-buffer (lispm-agent-buffer a1))
                (when (and file (file-exists-p file))
                  (delete-file file))))
            (setf (lispm-agent-buffer a1) nil)
            (lispm-session-buffer a1)
            (should-not (lispm-agent-session-effort a1))
            (should (equal (lispm-agent-effort* a1) "low"))
            ;; 6. Chat completion offers `lispm-efforts' keys.
            (with-temp-buffer
              (setq-local lispm-chat-input-start (point-min))
              (insert "/effort ")
              (let ((capf (lispm-chat-complete)))
                (should capf)
                (should (equal (nth 2 capf) (mapcar #'car lispm-efforts))))))
        (when (buffer-live-p (lispm-agent-buffer a1))
          (kill-buffer (lispm-agent-buffer a1)))
        (delete-directory root t)))))

(ert-deftest lispm-test-settings-memory ()
  "Conversations are summed up past one of a few sizes, or the user's own;
the memory files and task lists are listed by their titles, the one
changed last first."
  (lispm-test--with-settings
    (should (eq (lispm-compact-size) 'medium))
    (lispm-set-compact-size 'large t)
    (should (= lispm-compact-threshold 240000))
    (should (equal saved '(lispm-compact-threshold)))
    (lispm-set-compact-size 'asked)
    (should-not lispm-compact-threshold)
    (should (eq (lispm-compact-size) 'asked))
    (setq lispm-compact-threshold 99999)
    (should-not (lispm-compact-size))
    (should-error (lispm-set-compact-size 'huge) :type 'user-error)
    (should (equal (lispm-compact-size-name 'small) "Small"))
    ;; Summed up at idle, or only as a turn starts; the user's own
    ;; fraction kept.
    (lispm-set-compact-idle nil t)
    (should-not lispm-compact-idle)
    (lispm-set-compact-idle t)
    (should (= lispm-compact-idle 0.75))
    (setq lispm-compact-idle 0.6)
    (lispm-set-compact-idle t)
    (should (= lispm-compact-idle 0.6))
    ;; A memory's size sets its entries and tokens together.
    (should (eq (lispm-memory-size) 'medium))
    (lispm-set-memory-size 'large t)
    (should (equal (list lispm-memory-max-entries lispm-memory-max-tokens) '(400 60000)))
    (should (equal (seq-take saved 2) '(lispm-memory-max-tokens lispm-memory-max-entries)))
    (lispm-set-memory-size 'unlimited)
    (should (equal (list lispm-memory-max-entries lispm-memory-max-tokens) '(nil nil)))
    (should (eq (lispm-memory-size) 'unlimited))
    (setq lispm-memory-max-entries 50)
    (should-not (lispm-memory-size))
    (should-error (lispm-set-memory-size 'huge) :type 'user-error)
    (should (equal (lispm-memory-size-name 'unlimited) "No limit"))
    ;; The model consolidating: one of the backend's, any, or the agent's.
    (should (member "test-model" (lispm-memory-model-choices)))
    (lispm-set-memory-model " small-model " t)
    (should (equal lispm-memory-model "small-model"))
    (lispm-set-memory-model "")
    (should-not lispm-memory-model)
    (dolist (variable '(lispm-compact-idle lispm-memory-max-entries lispm-memory-max-tokens
                        lispm-memory-model lispm-episodes))
      (should (memq variable lispm-settings-variables)))
    (should-error (lispm-read-memory-file) :type 'user-error)
    (let ((project (expand-file-name "projects/-x/memory.org" lispm-directory))
          (tasks (expand-file-name "projects/-x/tasks.org" lispm-directory))
          (role (expand-file-name "roles/assistant/memory.org" lispm-directory))
          (system (expand-file-name "system/memory.org" lispm-directory)))
      (dolist (file (list project tasks role system))
        (make-directory (file-name-directory file) t))
      (with-temp-file project (insert "#+title: Memory of ~/x\n* Fact\n"))
      (with-temp-file tasks (insert "* TODO Untitled\n"))
      (with-temp-file role (insert "#+title: Memory of the assistant role\n"))
      (with-temp-file system (insert "#+title: Memory of the system\n"))
      (set-file-times project (time-subtract nil 60))
      (set-file-times role (time-subtract nil 30))
      (set-file-times system (time-subtract nil 90))
      (should (equal (lispm-memory-files)
                     (list (cons "projects/-x/tasks.org" tasks)
                           (cons "Memory of the assistant role" role)
                           (cons "Memory of ~/x" project)
                           (cons "Memory of the system" system))))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Memory of ~/x")))
        (should (equal (lispm-read-memory-file) project))))))

(ert-deftest lispm-test-settings-roles-and-skills ()
  "The default role is one there is; directories of skills are added
last, once, and taken out, LispM's own told from the others."
  (lispm-test--with-settings
    (lispm-set-default-role "assistant" t)
    (should (eq lispm-default-role 'assistant))
    (should-error (lispm-set-default-role 'nobody) :type 'user-error)
    ;; LispM's own role is no default for other agents.
    (should (lispm-get-role 'system t))
    (should (memq 'assistant (mapcar #'lispm-role-name (lispm-default-role-choices))))
    (should-not (memq 'system (mapcar #'lispm-role-name (lispm-default-role-choices))))
    ;; A skill's name, from a file of its own or a directory's SKILL.org.
    (should (equal (lispm-skill-name "~/p/.lispm/skills/a.org") "a"))
    (should (equal (lispm-skill-name "~/q/.lispm/skills/b/SKILL.org") "b"))
    (let ((dir (file-name-as-directory (make-temp-file "lispm-skills-" t))))
      (unwind-protect
          (progn
            (with-temp-file (expand-file-name "a.org" dir) (insert "* a\n"))
            (with-temp-file (expand-file-name ".b.org" dir) (insert "* b\n"))
            (make-directory (expand-file-name "c" dir))
            (with-temp-file (expand-file-name "c/SKILL.org" dir) (insert "* c\n"))
            (make-directory (expand-file-name "d" dir))
            (should (= (lispm-skill-directory-count dir) 2))
            (should (= (lispm-skill-directory-count (expand-file-name "none/" dir)) 0))
            (lispm-add-skill-directory (directory-file-name dir))
            (should (equal (car (last lispm-skill-directories)) (abbreviate-file-name dir)))
            (should-error (lispm-add-skill-directory dir) :type 'user-error)
            (lispm-remove-skill-directory (directory-file-name dir) t)
            (should (equal lispm-skill-directories (list lispm-skills-builtin "~/.lispm/skills/")))
            (should (equal saved '(lispm-skill-directories lispm-default-role))))
        (delete-directory dir t)))
    (should (lispm-skill-directory-builtin-p lispm-skills-builtin))
    (should-not (lispm-skill-directory-builtin-p "~/.lispm/skills/"))))

(ert-deftest lispm-test-settings-mcp-servers ()
  "MCP servers are added, changed, queried for status and removed; skills
report their kind, tools and code, and new skills are created."
  (lispm-test--with-settings
    (let ((lispm-mcp-servers nil)
          (lispm-mcp-autostart t)
          (user-dir (file-name-as-directory (make-temp-file "lispm-user-skills-" t))))
      (unwind-protect
          (let ((lispm-write-skill-directory user-dir)
                (lispm-skill-directories (list lispm-skills-builtin user-dir)))
            (lispm-settings-mcp-add "peekaboo"
                                  '(:command " npx " :args ("-y" "@steipete/peekaboo" "mcp")
                                             :description " Screen tools " :sandbox none)
                                  t)
            (let ((config (lispm-settings-mcp-get "peekaboo")))
              (should (equal (plist-get config :command) "npx"))
              (should (equal (plist-get config :description) "Screen tools"))
              (should (eq (plist-get config :sandbox) 'none)))
            (should (equal (lispm-settings-mcp-status "peekaboo")
                           '(:state stopped :tools 0 :tool-names nil)))
            (should-error (lispm-settings-mcp-add "peekaboo" '(:command "npx")) :type 'user-error)
            (should-error (lispm-settings-mcp-add "bad name" '(:command "npx")) :type 'user-error)
            (should-error (lispm-settings-mcp-add "empty" '(:description "none")) :type 'user-error)
            (lispm-settings-mcp-change "peekaboo"
                                     '(:url " https://mcp.example/sse " :description "HTTP MCP" :defer nil)
                                     t)
            (should (equal (plist-get (lispm-settings-mcp-get "peekaboo") :url)
                           "https://mcp.example/sse"))
            (lispm-settings-mcp-remove "peekaboo" t)
            (should-not (lispm-settings-mcp-get "peekaboo"))
            (should (memq 'lispm-mcp-servers saved))
            ;; Creating a skill in the user's directory and inspecting it.
            (let ((file (lispm-create-skill "my-helper" "Help with notes." "* Steps\n\nDo it." "My Helper" t)))
              (should (file-regular-p file))
              (let ((skill (lispm-skills-find "my-helper" nil)))
                (should (eq (lispm-skill-kind skill) 'user))
                (should (equal (plist-get skill :title) "My Helper"))
                (should-not (lispm-skill-has-code-p skill))
                (should-not (lispm-skill-tools skill)))
              (lispm-delete-skill "my-helper")
              (should-not (file-exists-p file))))
        (delete-directory user-dir t)))))

(ert-deftest lispm-test-mcp-and-skill-forms ()
  "The MCP server form adds and changes stdio and HTTP servers, with presets;
the skill form creates a new skill file."
  (lispm-test--with-settings
    (let ((lispm-mcp-servers nil)
          (user-dir (file-name-as-directory (make-temp-file "lispm-form-skills-" t))))
      (unwind-protect
          (let ((lispm-write-skill-directory user-dir)
                (lispm-skill-directories (list lispm-skills-builtin user-dir)))
            (with-current-buffer (lispm-mcp-form)
              (should (equal (lispm-ui-form-title) (lispm-tr "Add MCP Server")))
              (lispm-mcp-form--apply-preset 'peekaboo)
              (should (equal (lispm-ui-form-value 'name) "peekaboo"))
              (should (equal (lispm-ui-form-value 'command) "npx"))
              (should (eq (lispm-ui-form-value 'sandbox) 'none))
              (lispm-ui-form-submit))
            (should (equal (plist-get (lispm-settings-mcp-get "peekaboo") :command) "npx"))
            (with-current-buffer (lispm-mcp-form "peekaboo")
              (should (equal (lispm-ui-form-title) (lispm-tr "MCP Server %s" "peekaboo")))
              (lispm-ui-form-set 'transport 'http 'url "https://mcp.example/v1")
              (lispm-ui-form-submit))
            (should (equal (plist-get (lispm-settings-mcp-get "peekaboo") :url)
                           "https://mcp.example/v1"))
            (with-current-buffer (lispm-skill-form)
              (should (equal (lispm-ui-form-title) (lispm-tr "New Skill")))
              (lispm-ui-form-set 'name "note-taker"
                                 'title "Note Taker"
                                 'description "Take structured notes."
                                 'instructions "* Notes\n\nWrite them down.")
              (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
                (lispm-ui-form-submit)))
            (should (file-regular-p (expand-file-name "note-taker.org" user-dir))))
        (delete-directory user-dir t)))))

(provide 'lispm-policy-settings-test)
;;; lispm-policy-settings-test.el ends here
