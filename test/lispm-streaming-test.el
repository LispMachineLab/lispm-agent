;;; lispm-streaming-test.el --- Tests for transcript, background jobs, streaming, and OpenAI  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for transcript, background jobs, streaming, and OpenAI.

;;; Code:

(require 'lispm-test-helpers)

;;;; Transcript

;;;; Programs run in the background

(ert-deftest lispm-test-exec-runs-programs-in-the-background ()
  (let* ((directory (make-temp-file "lispm-test-exec-" t))
         (default-directory (file-name-as-directory directory))
         (process-environment (cons "LISPM_EXEC_TEST=λ" process-environment))
         (heard nil))
    (unwind-protect
        (progn
          (lispm-exec "sh" '("-c" "printf '%s|%s|' \"$(pwd -P)\" \"$LISPM_EXEC_TEST\"; printf oops >&2; cat; exit 3")
                      (lambda (&rest got) (setq heard got))
                      :input "in \u4e2d")
          ;; Never before it returns.
          (should-not heard)
          (should (lispm-test--wait (lambda () heard)))
          (should (equal (list 3 (format "%s|λ|in \u4e2d" (file-truename directory)) "oops") heard)))
      (delete-directory directory t))))

(ert-deftest lispm-test-exec-says-what-did-not-run ()
  (let ((heard nil))
    (lispm-exec "lispm-no-such-program" nil (lambda (&rest got) (setq heard got)))
    (should-not heard)
    (should (lispm-test--wait (lambda () heard)))
    (should (stringp (car heard)))
    (should (equal '("" "") (cdr heard))))
  (let ((heard nil))
    (lispm-exec "sh" '("-c" "kill -TERM $$") (lambda (&rest got) (setq heard got)))
    (should (lispm-test--wait (lambda () heard)))
    (should (equal '("sh ended by signal 15" "" "") heard))))

(ert-deftest lispm-test-exec-program-gone-before-its-input-ends ()
  "A program gone before it is sent the end of its input calls back once, later.
So may diff be, which reads no input."
  (let ((heard nil)
        (send-eof (symbol-function 'process-send-eof)))
    (cl-letf (((symbol-function 'process-send-eof)
               (lambda (&optional process)
                 ;; Gone first: waiting so takes in no event.
                 (let ((deadline (+ (float-time) 5)))
                   (while (and (process-live-p process) (< (float-time) deadline))))
                 (funcall send-eof process))))
      (lispm-exec "sh" '("-c" "printf done; exit 3") (lambda (&rest got) (push got heard))))
    (should-not heard)
    (should (lispm-test--wait (lambda () heard)))
    (accept-process-output nil 0.1)
    (should (equal heard '((3 "done" ""))))))

(ert-deftest lispm-test-diff-in-the-background ()
  "Given a callback, `lispm-diff' runs diff in the background, through `lispm-exec'.
The diff is the one made while Emacs waits; it comes later, never
before the call returns, also when nothing changed.  A diff that could
not be made says why.  No file is left behind."
  (let* ((temporary-file-directory (file-name-as-directory (make-temp-file "lispm-test-diff-" t)))
         (heard nil)
         (hear (lambda (&rest got) (setq heard got))))
    (unwind-protect
        (progn
          (should-not (lispm-diff "a\nb\n" "a\nλ\n" "f.txt" hear))
          (should-not heard)
          (should (lispm-test--wait (lambda () heard)))
          (should (equal heard (list (lispm-diff "a\nb\n" "a\nλ\n" "f.txt"))))
          (should (string-match-p "\\`--- a/f\\.txt\n\\+\\+\\+ b/f\\.txt\n@@ .* @@\n a\n-b\n\\+λ\n\\'" (car heard)))
          (should-not (directory-files temporary-file-directory nil "lispm-"))
          (setq heard nil)
          (should-not (lispm-diff "same" "same" "f.txt" hear))
          (should-not heard)
          (should (lispm-test--wait (lambda () heard)))
          (should (equal heard '("(no changes)")))
          (setq heard nil)
          (let ((lispm-exec-function (lambda (_program _args callback &rest _)
                                       (run-at-time 0 nil callback "diff did not run" "" ""))))
            (lispm-diff "a" "b" "f.txt" hear)
            (should (lispm-test--wait (lambda () heard)))
            (should (equal heard '(nil "diff did not run"))))
          (should-not (directory-files temporary-file-directory nil "lispm-")))
      (delete-directory temporary-file-directory t))))

(ert-deftest lispm-test-exec-goes-through-its-function ()
  (let* ((ran nil)
         (lispm-exec-function (lambda (&rest arguments) (push arguments ran))))
    (lispm-exec "git" '("status") #'ignore :input "x")
    (should (equal (list (list "git" '("status") #'ignore :input "x")) ran))
    (lispm-exec "git" '("status") #'ignore :input "x" :timeout 5)
    (should (equal (car ran) (list "git" '("status") #'ignore :input "x" :timeout 5)))))

(ert-deftest lispm-test-exec-timeout-kills-process-group ()
  "A timed-out `lispm-exec' stops the whole process group, and `lispm-exec-kill'
signals negative `remote-pid' on TRAMP processes before restoring `remote-pid'."
  (let ((heard nil))
    (lispm-exec "sh" '("-c" "sleep 30 & echo $!; wait")
                (lambda (&rest got) (setq heard got))
                :timeout 0.2)
    (should (lispm-test--wait (lambda () heard) 5))
    (should (equal (car heard) "sh timed out after 0.2s"))
    (let ((child (string-to-number (string-trim (nth 1 heard)))))
      (should (> child 0))
      (should (lispm-test--wait (lambda () (not (eql 0 (signal-process child 0)))) 2))))
  (let* ((signals nil)
         (locked nil)
         (sentinel-saw-lock 'unset)
         (proc (make-process :name "lispm-test-remote" :command '("sh" "-c" "sleep 30")
                             :connection-type 'pipe :noquery t
                             :sentinel (lambda (_p _e)
                                         (setq sentinel-saw-lock locked)))))
    (unwind-protect
        (progn
          (process-put proc 'remote-pid 4242)
          (cl-letf (((symbol-function 'signal-process)
                     (lambda (p sig &optional _remote)
                       (push (list (if (processp p) (process-get p 'remote-pid) p) sig) signals)
                       (let ((locked t))
                         (kill-process proc)
                         (while (process-live-p proc)
                           (accept-process-output nil 0.01)))
                       0)))
            (lispm-exec-kill proc))
          (should (equal (process-get proc 'remote-pid) 4242))
          (should (member '(-4242 SIGKILL) signals))
          (should (null sentinel-saw-lock)))
      (lispm-exec-delete proc))))

(ert-deftest lispm-test-transcript-roundtrip ()
  "Model output survives rendering and parsing byte for byte."
  (let* ((tricky "* not a heading\n,* comma\n#+begin_src x\n#+end_src\nλ→∀\n\n")
         (content (list (lispm-test--thinking "" "sig-1")
                        (lispm-test--text tricky)
                        (lispm-test--thinking "Checking the file" "sig-2")
                        (lispm-test--tool "toolu_1" "read_file"
                                          '((path . "a.txt") (flag . :false) (n . 3)
                                            (list . ["x" "y"]) (obj) (none . :null)))
                        (lispm-test--tool "call-xyz-0" "list_buffers" nil)
                        '((type . "fallback") (from (model . "a")) (to (model . "b"))))))
    (with-temp-buffer
      (insert (lispm-transcript-header "t" '(("agent" . "t")))
              (lispm-transcript-section "System" "be brief\n* really")
              (lispm-transcript-section "User" "hello")
              "* Assistant\n")
      (org-mode)
      (goto-char (point-max))
      (let ((calls (lispm-transcript-insert-blocks content (lambda (_) "DONE"))))
        (should (equal (mapcar #'car calls) '("toolu_1" "call-xyz-0")))
        (pcase-dolist (`(,id . ,marker) calls)
          (goto-char (lispm-transcript-subtree-end marker 2))
          (insert (lispm-transcript-result (format "output of %s\n* starred\n" id)
                                           (equal id "call-xyz-0")))))
      (goto-char (point-max))
      (insert "* Notes\nmy own notes, not sent\n"
              "* User :ignore:\nnot sent either\n"
              "* User\nbye\n")
      (let* ((parsed (lispm-transcript-parse))
             (messages (plist-get parsed :messages)))
        (should (equal (plist-get parsed :system) "be brief\n* really"))
        (should (equal (plist-get parsed :last-role) "user"))
        (should (= (length messages) 3))
        (should (equal (alist-get 'content (nth 1 messages)) (vconcat content)))
        (should (equal (alist-get 'content (nth 2 messages))
                       (vector '((type . "tool_result") (tool_use_id . "toolu_1")
                                 (content . "output of toolu_1\n* starred\n"))
                               '((type . "tool_result") (tool_use_id . "call-xyz-0")
                                 (content . "output of call-xyz-0\n* starred\n")
                                 (is_error . t))
                               '((type . "text") (text . "bye")))))))))

(ert-deftest lispm-test-transcript-pending-and-prefixes ()
  "Calls without results are pending; messages from agents and events are labeled."
  (with-temp-buffer
    (insert (lispm-transcript-header "t" '(("agent" . "t")))
            (lispm-transcript-section "Message from boss" "do it")
            (lispm-transcript-section "Event: after-save-hook" "a.el saved")
            "* Assistant\n")
    (org-mode)
    (goto-char (point-max))
    (lispm-transcript-insert-blocks (list (lispm-test--tool "t1" "edit_file" '((path . "a"))))
                                    (lambda (_) "WAITING"))
    (let ((parsed (lispm-transcript-parse)))
      (should (equal (plist-get parsed :pending) '("t1")))
      (should (equal (alist-get 'content (car (plist-get parsed :messages)))
                     (vector '((type . "text") (text . "[Message from agent boss]\ndo it"))
                             '((type . "text") (text . "[Event: after-save-hook]\na.el saved"))))))
    ;; A call marked DONE whose result was deleted gets a placeholder.
    (goto-char (point-min))
    (re-search-forward "^\\*\\* WAITING")
    (lispm-transcript-set-state (line-beginning-position) "DONE")
    (let ((parsed (lispm-transcript-parse)))
      (should-not (plist-get parsed :pending))
      (should (equal (alist-get 'is_error (aref (alist-get 'content (nth 2 (plist-get parsed :messages))) 0))
                     t)))))

(ert-deftest lispm-test-transcript-parse-again ()
  "Parsing a session again reads only its last section anew while nothing
before it changed, and gives what a whole parse gives at every step: as
sections are added, as the last one grows, as an earlier one changes, at
the edge of what was kept, and as the last one goes."
  (with-temp-buffer
    (insert (lispm-transcript-header "t" '(("agent" . "t")))
            (lispm-transcript-section "System" "be brief")
            (lispm-transcript-section "User" "hello"))
    (org-mode)
    (cl-flet ((add-round (i)
                (goto-char (point-max))
                (insert "* Assistant\n")
                (pcase-dolist (`(,id . ,marker)
                               (lispm-transcript-insert-blocks
                                (list (lispm-test--text (format "Step %d" i))
                                      (lispm-test--tool (format "toolu_%d" i) "read_file" '((path . "a.txt"))))
                                (lambda (_) "DONE")))
                  (goto-char (lispm-transcript-subtree-end marker 2))
                  (insert (lispm-transcript-result (format "output %d\n" i) nil))))
              (check ()
                ;; What was kept, then the same read whole.
                (let ((again (lispm-transcript-parse))
                      (whole (let ((lispm-transcript--folded nil)) (lispm-transcript-parse))))
                  (should (equal again whole))
                  again)))
      (check)
      (dotimes (i 3)
        (add-round i)
        (check))
      ;; Kept: everything before the last section.
      (should (= (car lispm-transcript--folded)
                 (save-excursion (goto-char (point-max)) (re-search-backward "^\\* ") (point))))
      (goto-char (point-max))
      (insert "* User\nmore\n")
      (check)
      ;; The last section grows.
      (goto-char (point-max))
      (insert "and more\n")
      (let ((content (alist-get 'content (car (last (plist-get (check) :messages))))))
        (should (equal (alist-get 'text (aref content (1- (length content)))) "more\nand more")))
      ;; An earlier section changes: the system prompt, then a result.
      (goto-char (point-min))
      (re-search-forward "be brief")
      (insert " and kind")
      (should (equal (plist-get (check) :system) "be brief and kind"))
      (goto-char (point-min))
      (re-search-forward "output 1")
      (insert "!")
      (check)
      ;; Text inserted where the last section begins belongs to the one
      ;; before, here the user's.
      (goto-char (point-max))
      (insert "* User\nlast\n")
      (check)
      (goto-char (car lispm-transcript--folded))
      (insert "said at the edge\n")
      (should (string-search "said at the edge"
                             (format "%S" (plist-get (check) :messages))))
      ;; The last section goes.
      (delete-region (car lispm-transcript--folded) (point-max))
      (check))))

(ert-deftest lispm-test-transcript-sections ()
  "Other code reads a session through its sections: each of a kind its
title names, the user's inputs as requests carry them, and an assistant
section's parts, a cleared result read back whole."
  (with-temp-buffer
    (insert (lispm-transcript-header "t" '(("agent" . "t")))
            (lispm-transcript-section (lispm-transcript-title 'system) "Be brief.")
            (lispm-transcript-section (lispm-transcript-input-title '(:from "boss")) "do it")
            (lispm-transcript-section "Notes" "mine")
            (lispm-transcript-heading 'assistant)
            "** Reply\nOn it.\n"
            "** DONE read_file  a\n:PROPERTIES:\n:TOOL_ID:  t1\n:TOOL:     read_file\n:END:\n"
            "#+begin_src json\n{\"path\": \"a\"}\n#+end_src\n"
            "*** Result :cleared:\n#+begin_example\nold output\n#+end_example\n"
            "** Thinking: hm\n:PROPERTIES:\n:BLOCK:    thinking\n:END:\n"
            "#+begin_src json\n{\"type\": \"thinking\", \"thinking\": \"hm\"}\n#+end_src\n"
            (lispm-transcript-section (lispm-transcript-input-title '(:event "timer")) "tick")
            "* User :ignore:\nleft out\n")
    (org-mode)
    (let ((sections (lispm-transcript-sections)))
      (should (equal (mapcar (lambda (s) (list (plist-get s :kind) (plist-get s :arg))) sections)
                     '((system nil) (message "boss") (nil nil) (assistant nil) (event "timer") (user nil))))
      (should (equal (mapcar #'lispm-transcript-section-input sections)
                     '(nil "[Message from agent boss]\ndo it" nil nil "[Event: timer]\ntick" nil)))
      (should (plist-get (car (last sections)) :ignore))
      (pcase-let ((`(,reply ,call ,thinking) (lispm-transcript-parts (nth 3 sections))))
        (should (equal reply '(:kind text :text "On it.")))
        (should (equal (plist-get call :input) '((path . "a"))))
        (should (equal (plist-get call :result) "old output"))
        (should (plist-get call :cleared))
        (should (equal (plist-get thinking :block) '((type . "thinking") (thinking . "hm"))))))
    (should (equal (lispm-transcript-kind "event:  after-save-hook") '(event . "after-save-hook")))
    (goto-char (point-min))
    (should (re-search-forward (lispm-transcript-heading-regexp 'user 'event) nil t))
    (should (looking-at "tick"))))

;;;; Streaming

(defun lispm-test--sse (&rest events)
  "EVENTS as a server-sent event stream."
  (mapconcat (lambda (e) (format "event: %s\ndata: %s\n\n" (alist-get 'type e) (lispm-json-encode e)))
             events ""))

(ert-deftest lispm-test-sse-decoder ()
  "The decoder reassembles blocks from arbitrarily split chunks."
  (let ((stream (lispm-test--sse
                 '((type . "message_start")
                   (message (id . "m") (role . "assistant") (content . []) (stop_reason . :null)
                            (usage (input_tokens . 7))))
                 '((type . "content_block_start") (index . 0)
                   (content_block (type . "thinking") (thinking . "") (signature . "")))
                 '((type . "content_block_delta") (index . 0)
                   (delta (type . "thinking_delta") (thinking . "Looking")))
                 '((type . "content_block_delta") (index . 0)
                   (delta (type . "signature_delta") (signature . "abc")))
                 '((type . "content_block_stop") (index . 0))
                 '((type . "content_block_start") (index . 1)
                   (content_block (type . "tool_use") (id . "t1") (name . "x") (input)))
                 '((type . "content_block_delta") (index . 1)
                   (delta (type . "input_json_delta") (partial_json . "{\"a\": [1, ")))
                 '((type . "content_block_delta") (index . 1)
                   (delta (type . "input_json_delta") (partial_json . "2]}")))
                 '((type . "content_block_stop") (index . 1))
                 '((type . "content_block_start") (index . 2)
                   (content_block (type . "tool_use") (id . "t2") (name . "x") (input)))
                 '((type . "content_block_delta") (index . 2)
                   (delta (type . "input_json_delta") (partial_json . "{\"a\": tru")))
                 '((type . "content_block_stop") (index . 2))
                 '((type . "message_delta") (delta (stop_reason . "tool_use"))
                   (usage (output_tokens . 30)))
                 '((type . "message_stop")))))
    (dolist (size '(1 5 13 1000))
      (let ((sse (lispm-anthropic-stream-create)) deltas)
        (cl-loop for i from 0 below (length stream) by size
                 do (lispm-anthropic-feed sse (substring stream i (min (length stream) (+ i size)))
                                    (lambda (kind text) (push (cons kind text) deltas))))
        (let ((message (lispm-anthropic-result sse)))
          (should (lispm-anthropic-stream-done sse))
          (should (equal (alist-get 'stop_reason message) "tool_use"))
          (should (equal (alist-get 'input_tokens (alist-get 'usage message)) 7))
          (should (equal (alist-get 'output_tokens (alist-get 'usage message)) 30))
          (should (equal (aref (alist-get 'content message) 0)
                         '((type . "thinking") (thinking . "Looking") (signature . "abc"))))
          (should (equal (alist-get 'input (aref (alist-get 'content message) 1)) '((a . [1 2]))))
          (should (equal (alist-get 'lispm-invalid message) '("t2")))
          (should (equal (seq-remove (lambda (d) (eq (car d) 'tool-input)) (reverse deltas))
                         '((thinking . "Looking") (tool . "x") (tool . "x"))))
          ;; Each piece of a call's input is reported with what came before.
          (should (equal (seq-filter (lambda (d) (eq (car d) 'tool-input)) (reverse deltas))
                         '((tool-input :id "t1" :name "x" :json "{\"a\": [1, ")
                           (tool-input :id "t1" :name "x" :json "{\"a\": [1, 2]}")
                           (tool-input :id "t2" :name "x" :json "{\"a\": tru")))))))))

(ert-deftest lispm-test-fallback-cleanup ()
  "Before a fallback boundary only text blocks are kept."
  (should (equal (lispm-anthropic--after-fallback
                  (list (lispm-test--thinking "" "s") (lispm-test--text "partial")
                        (lispm-test--tool "t" "x" nil)
                        '((type . "fallback")) (lispm-test--text "rest")))
                 (list (lispm-test--text "partial") '((type . "fallback"))
                       (lispm-test--text "rest")))))

(ert-deftest lispm-test-default-backend ()
  "No backend is assumed: the first with an API key in the environment, else none."
  (lispm-test-env
    (let ((lispm-backends (eval (car (get 'lispm-backends 'standard-value)) t))
          (lispm-backend nil)
          (process-environment
           (seq-remove (lambda (v) (string-match-p "\\`\\(OPENAI\\|ANTHROPIC\\)_API_KEY=" v))
                       process-environment)))
      (should-not (lispm-backend-name))
      (setenv "ANTHROPIC_API_KEY" "sk-test")
      (should (eq (lispm-backend-name) 'anthropic))
      (setenv "OPENAI_API_KEY" "sk-test")
      (should (eq (lispm-backend-name) 'openai))
      ;; An empty variable holds no key.
      (setenv "OPENAI_API_KEY" "")
      (should (eq (lispm-backend-name) 'anthropic))
      (setenv "ANTHROPIC_API_KEY")
      ;; With none, a turn stops at once, saying what to set, and sends
      ;; nothing; stopping there ends it.
      (let ((agent (lispm-defagent tester "Test agent." :root project)))
        (lispm-tell agent "hello")
        (should (lispm-test--wait (lambda () (lispm-agent-condition agent))))
        (should (string-match-p "No model backend: add one to .lispm-backends."
                                (plist-get (lispm-agent-condition agent) :message)))
        (lispm-restart agent (plist-get (lispm-agent-condition agent) :id) 'abort)
        (should (lispm-test--wait (lispm-test--idle-p agent)))
        (should (string-match-p "^\\* Note\nNo model backend: add one to .lispm-backends."
                                (lispm-test--transcript agent)))
        (should-not lispm-test--requests)))))

(ert-deftest lispm-test-secret-store ()
  "LispM depends on LispM Auth for secrets, connected through the hooks."
  (should (featurep 'lispm-auth))
  (should (memq #'lispm-auth--secret-get lispm-secret-get-functions))
  (should (memq #'lispm-auth--secret-set lispm-secret-set-functions))
  (should (memq #'lispm-auth--secret-delete lispm-secret-delete-functions))
  (should (memq #'lispm-auth--secret-available lispm-secret-available-functions))
  (when (fboundp 'lispm-auth--secret-exists)
    (should (memq #'lispm-auth--secret-exists lispm-secret-exists-functions)))
  (let (lispm-secret-available-functions
        lispm-secret-exists-functions
        lispm-secret-get-functions
        lispm-secret-set-functions
        lispm-secret-delete-functions)
    (should-not (lispm-secret-available-p))
    (should-not (lispm-secret-exists-p 'nowhere))
    (should-not (lispm-secret-get 'nowhere))
    (should-error (lispm-secret-set 'nowhere "k") :type 'user-error)
    (should-not (lispm-secret-delete 'nowhere)))
  (let ((store nil)
        (asked nil))
    (let ((lispm-secret-available-functions (list (lambda () t)))
          (lispm-secret-exists-functions
           (list (lambda (id) (and (assq id store) t))))
          (lispm-secret-get-functions
           (list (lambda (id &optional no-prompt)
                   (push (list id no-prompt) asked)
                   (cdr (assq id store)))))
          (lispm-secret-set-functions
           (list (lambda (id secret)
                   (setf (alist-get id store) secret)
                   t)))
          (lispm-secret-delete-functions
           (list (lambda (id)
                   (prog1 (and (assq id store) t)
                     (setq store (assq-delete-all id store)))))))
      (should (lispm-secret-available-p))
      (should-not (lispm-secret-exists-p 'gateway))
      (lispm-secret-set 'gateway "sk-1")
      (should (lispm-secret-exists-p 'gateway))
      ;; Existence probe never touched `lispm-secret-get-functions'.
      (should-not asked)
      ;; Falling back to `lispm-secret-get' when `lispm-secret-exists-functions' is nil.
      (let ((lispm-secret-exists-functions nil))
        (should (lispm-secret-exists-p 'gateway))
        (should (equal asked '((gateway t)))))
      (setq asked nil)
      (should (equal (lispm-secret-get 'gateway t) "sk-1"))
      (should (equal (lispm-secret-get 'gateway) "sk-1"))
      ;; Told when it may ask for the password, and when not.
      (should (equal asked '((gateway nil) (gateway t))))
      (should (lispm-secret-delete 'gateway))
      (should-not (lispm-secret-exists-p 'gateway))
      (should-not (lispm-secret-get 'gateway t))
      (should-not (lispm-secret-delete 'gateway)))))

(ert-deftest lispm-test-secret-exists-avoids-decryption ()
  "Status probes use `lispm-secret-exists-p' without calling `lispm-secret-get'."
  (lispm-test--with-settings
    (setf (alist-get 'gateway lispm-backends)
          '(:api openai :url "https://gateway.example/v1" :model "m"
            :key (secret . lispm-backend-gateway)))
    (setq lispm-backend 'gateway)
    (let ((lispm-secret-exists-functions
           (list (lambda (id) (eq id 'lispm-backend-gateway))))
          (lispm-secret-get-functions
           (list (lambda (&rest _) (error "Must not decrypt during status probe")))))
      (should (lispm-secret-exists-p 'lispm-backend-gateway))
      (should (lispm-backend-key-at-hand-p (lispm-backend-get 'gateway)))
      (should (eq (plist-get (lispm-model-status) :state) 'ready)))))

(ert-deftest lispm-test-backend-key-secret ()
  "A backend's key may be kept in the secret store, asked for only as it
needs one."
  (let ((backend '(:api openai :url "https://gateway.example/v1" :model "m"
                    :key (secret . lispm-backend-gateway))))
    (let ((asked nil))
      (cl-letf (((symbol-function 'lispm-secret-get)
                 (lambda (id &optional no-prompt)
                   (push (list id no-prompt) asked)
                   "sk-1")))
        (should (equal (lispm-api-key backend) "sk-1"))
        ;; A request may have the store ask for the password.
        (should (equal asked '((lispm-backend-gateway nil))))))
    (cl-letf (((symbol-function 'lispm-secret-get) (lambda (&rest _) nil)))
      (should-error (lispm-api-key backend) :type 'user-error))))

(ert-deftest lispm-test-default-backend-secret ()
  "A backend whose key the secret store has is one whose key is at hand."
  (let ((lispm-backends '((gateway :api openai :url "https://gateway.example/v1" :model "m"
                                   :key (secret . lispm-backend-gateway))))
        (lispm-backend nil)
        (checked nil))
    (cl-letf (((symbol-function 'lispm-secret-get)
               (lambda (&rest _) (error "Should not call `lispm-secret-get'")))
              ((symbol-function 'lispm-secret-exists-p)
               (lambda (id)
                 (push id checked)
                 nil)))
      (should-not (lispm-backend-name)))
    (should (equal checked '(lispm-backend-gateway)))
    (cl-letf (((symbol-function 'lispm-secret-exists-p) (lambda (&rest _) t)))
      (should (eq (lispm-backend-name) 'gateway)))))

(ert-deftest lispm-test-request-features ()
  "First-party extensions are only sent to backends that support them."
  (let ((tools (list '((name . "t") (input_schema (type . "object")))))
        (messages (list `((role . "user")
                          (content . [((type . "tool_result") (tool_use_id . "x")
                                       (content . "boom") (is_error . t))])))))
    (let* ((env (lispm-api-request (alist-get 'anthropic lispm-backends)
                                   "claude-opus-5-5" "high" "sys" tools messages))
           (body (lispm-api-envelope-body env))
           (betas (plist-get (lispm-api-envelope-meta env) :betas)))
      (should (lispm-api-envelope-p env))
      (should (equal (alist-get 'thinking body)
                     '((type . "adaptive") (display . "updates")
                       (block_binding (prefix_mismatch_behavior . "drop_block")))))
      (should (equal (alist-get 'fallbacks body) "default"))
      (should (member "server-side-fallback-2026-07-01" betas))
      (should (equal (lispm-api-envelope-headers env)
                     (list (concat "anthropic-beta: " (string-join betas ",")))))
      (should (eq (alist-get 'eager_input_streaming (aref (alist-get 'tools body) 0)) t))
      (should (equal (aref (alist-get 'messages body) 0) (car messages))))
    (let* ((env (lispm-api-request '(:api anthropic :model "m")
                                   "gpt-5.5" "high" "sys" tools messages))
           (body (lispm-api-envelope-body env)))
      (should (lispm-api-envelope-p env))
      (should-not (assq 'thinking body))
      (should-not (assq 'fallbacks body))
      (should-not (lispm-api-envelope-headers env))
      (should (eq (alist-get 'stream body) :false))
      (should (equal (alist-get 'output_config body) '((effort . "high"))))
      (should-not (assq 'eager_input_streaming (aref (alist-get 'tools body) 0)))
      (should (equal (alist-get 'content (aref (alist-get 'messages body) 0))
                     [((type . "tool_result") (tool_use_id . "x") (content . "Error: boom"))])))))

(defun lispm-test--logged-requests (log)
  "Requests the fake server recorded in LOG, oldest first."
  (with-temp-buffer
    (insert-file-contents log)
    (mapcar #'lispm-json-decode (split-string (buffer-string) "\n" t))))

(ert-deftest lispm-test-curl-stream ()
  "The curl transport streams, decodes UTF-8 split across chunks and reports errors."
  (lispm-test--with-server
    (let ((backend (list :url (format "http://127.0.0.1:%d" port)
                         :key "test-key"))
          result err deltas)
      (lispm-api-stream backend
                        (lispm-api-make-envelope
                         '((model . "fake") (messages . [((role . "user") (content . "你好 λ→∀"))]))
                         :headers '("anthropic-beta: beta-a,beta-b"))
                        :on-delta (lambda (kind text) (push (cons kind text) deltas))
                        :on-done (lambda (m) (setq result m))
                        :on-error (lambda (e) (setq err e)))
      (should (lispm-test--wait (lambda () (or result err)) 10))
      (should-not err)
      (should (equal (alist-get 'stop_reason result) "tool_use"))
      (should (equal (append (alist-get 'content result) nil)
                     '(((type . "text") (text . "Hello, λ→∀"))
                       ((type . "tool_use") (id . "toolu_1") (name . "read_file")
                        (input (path . "a.txt"))))))
      (should (equal (mapconcat #'cdr (seq-filter (lambda (d) (eq (car d) 'text)) (reverse deltas)) "")
                     "Hello, λ→∀"))
      (let* ((logged (lispm-json-decode (with-temp-buffer
                                           (insert-file-contents log)
                                           (buffer-substring (point-min) (line-end-position)))))
             (headers (alist-get 'headers logged))
             (body (alist-get 'body logged)))
        (should (equal (alist-get 'path logged) "/v1/messages"))
        (should (equal (alist-get 'x-api-key headers) "test-key"))
        (should (equal (alist-get 'anthropic-beta headers) "beta-a,beta-b"))
        (should (equal (alist-get 'model body) "fake"))
        (should (equal (alist-get 'content (aref (alist-get 'messages body) 0)) "你好 λ→∀")))
      ;; Also verify that when `lispm-kernel-http-stream' intercepts the request,
      ;; the payload passed to it is a decoded multibyte string so `prin1-to-string'
      ;; does not emit raw octal byte escapes.
      (let (captured-payload)
        (cl-letf (((symbol-function 'lispm-kernel-http-stream)
                   (lambda (_url _headers payload _on-chunk _on-finish &rest _)
                     (setq captured-payload payload)
                     #'ignore)))
          (lispm-api-stream backend '((model . "fake") (messages . [((role . "user") (content . "我要你画一个蚂蚁骑自行车的网页图"))]))
                            :on-done #'ignore :on-error #'ignore)
          (should (stringp captured-payload))
          (should (multibyte-string-p captured-payload))
          (should (equal (alist-get 'content (aref (alist-get 'messages (lispm-json-decode captured-payload)) 0))
                         "我要你画一个蚂蚁骑自行车的网页图"))))
      (setq result nil err nil)
      (lispm-api-stream backend '((model . "fake") (stream . :false))
                        :on-done (lambda (m) (setq result m))
                        :on-error (lambda (e) (setq err e)))
      (should (lispm-test--wait (lambda () (or result err)) 10))
      (should-not err)
      (should (equal (mapcar (lambda (b) (alist-get 'input b)) (alist-get 'content result))
                     '(nil ((x . 1)) nil)))
      (setq result nil err nil)
      (lispm-api-stream backend '((model . "overloaded"))
                        :on-done (lambda (m) (setq result m))
                        :on-error (lambda (e) (setq err e)))
      (should (lispm-test--wait (lambda () (or result err)) 10))
      (should (equal err '(:status 529 :type "overloaded_error" :message "Overloaded")))
      (should (lispm-api-retryable-p err)))))

(ert-deftest lispm-test-openai-request ()
  "Messages-shape conversations become Chat Completions requests."
  (let* ((env (lispm-api-request '(:api openai :max-tokens 1000
                                  :features (streaming reasoning-effort stream-usage
                                             max-completion-tokens))
                                 "gpt-x" "low" "Be brief."
                                 (list (lispm-tool-schema (lispm-get-tool "read_file")))
                                 lispm-test--conversation))
         (body (lispm-api-envelope-body env)))
    (should (lispm-api-envelope-p env))
    (should-not (lispm-api-envelope-headers env))
    (should (eq (alist-get 'stream body) t))
    (should (equal (alist-get 'max_completion_tokens body) 1000))
    (should (equal (alist-get 'reasoning_effort body) "low"))
    (should (equal (alist-get 'stream_options body) '((include_usage . t))))
    (let ((tool (aref (alist-get 'tools body) 0)))
      (should (equal (alist-get 'type tool) "function"))
      (should (equal (alist-get 'name (alist-get 'function tool)) "read_file"))
      (should (equal (alist-get 'type (alist-get 'parameters (alist-get 'function tool))) "object")))
    (should (equal (alist-get 'messages body)
                   [((role . "system") (content . "Be brief."))
                    ((role . "user") (content . "hi"))
                    ((role . "assistant") (content . "Reading.")
                     (tool_calls . [((id . "c1") (type . "function")
                                     (function (name . "read_file") (arguments . "{\"path\":\"a.txt\"}")))
                                    ((id . "c2") (type . "function")
                                     (function (name . "list_buffers") (arguments . "{}")))]))
                    ((role . "tool") (tool_call_id . "c1") (content . "one"))
                    ((role . "tool") (tool_call_id . "c2") (content . "Error: boom"))
                    ((role . "user") (content . "and then?"))])))
  ;; Without features: the most widely understood request.
  (let* ((env (lispm-api-request '(:api openai) "m" "low" nil nil
                                 (list (car lispm-test--conversation))))
         (body (lispm-api-envelope-body env)))
    (should-not (lispm-api-envelope-headers env))
    (should (equal body `((model . "m") (max_tokens . ,lispm-max-tokens) (stream . :false)
                          (messages . [((role . "user") (content . "hi"))]))))))

(ert-deftest lispm-test-openai-decoder ()
  "Chat Completions streams are reassembled into Messages-shape messages."
  (let ((stream
         (concat
          (mapconcat
           (lambda (e) (format "data: %s\n\n" (lispm-json-encode e)))
           (list '((choices . [((index . 0) (delta (role . "assistant") (content . ""))
                                (finish_reason . :null))]))
                 '((choices . [((index . 0) (delta (reasoning_content . "Think")))]))
                 '((choices . [((index . 0) (delta (content . "Hel")))]))
                 '((choices . [((index . 0) (delta (content . "lo")))]))
                 '((choices . [((index . 0)
                                (delta (tool_calls . [((index . 0) (id . "c1") (type . "function")
                                                       (function (name . "read_file")
                                                                 (arguments . "{\"pa")))])))]))
                 '((choices . [((index . 0)
                                (delta (tool_calls . [((index . 1) (id . "c2")
                                                       (function (name . "x") (arguments . "{bad")))])))]))
                 '((choices . [((index . 0)
                                (delta (tool_calls . [((index . 0)
                                                       (function (arguments . "th\": 1}")))])))]))
                 '((choices . [((index . 0) (delta) (finish_reason . "tool_calls"))]))
                 '((choices . []) (usage (prompt_tokens . 9) (completion_tokens . 4)
                                         (prompt_tokens_details (cached_tokens . 2)))))
           "")
          "data: [DONE]\n\n")))
    (dolist (size '(1 7 1000))
      (let ((state (lispm-openai-stream-create)) deltas)
        (cl-loop for i from 0 below (length stream) by size
                 do (lispm-openai-feed state (substring stream i (min (length stream) (+ i size)))
                                       (lambda (kind text) (push (cons kind text) deltas))))
        (should (lispm-openai-stream-complete-p state))
        (let ((message (lispm-openai-result state)))
          (should (equal (alist-get 'content message)
                         [((type . "thinking") (thinking . "Think") (ephemeral . t))
                          ((type . "text") (text . "Hello"))
                          ((type . "tool_use") (id . "c1") (name . "read_file") (input (path . 1)))
                          ((type . "tool_use") (id . "c2") (name . "x") (input))]))
          (should (equal (alist-get 'stop_reason message) "tool_use"))
          (should (equal (alist-get 'lispm-invalid message) '("c2")))
          (should (equal (alist-get 'usage message)
                         '((input_tokens . 7) (output_tokens . 4) (cache_read_input_tokens . 2))))
          (should (equal (seq-remove (lambda (d) (eq (car d) 'tool-input)) (reverse deltas))
                         '((thinking . "Think") (text . "Hel") (text . "lo")
                           (tool . "read_file") (tool . "x"))))
          (should (equal (seq-filter (lambda (d) (eq (car d) 'tool-input)) (reverse deltas))
                         '((tool-input :id "c1" :name "read_file" :json "{\"pa")
                           (tool-input :id "c2" :name "x" :json "{bad")
                           (tool-input :id "c1" :name "read_file" :json "{\"path\": 1}")))))))))

(ert-deftest lispm-test-openai-turn ()
  "Whole agent turns against a Chat Completions server, streamed and not."
  (lispm-test-env
    (lispm-test--with-server
      (with-temp-file (expand-file-name "a.txt" project) (insert "hello\n"))
      (let ((lispm-api-function #'lispm-api-stream)
            (url (format "http://127.0.0.1:%d/v1" port)))
        ;; Input tokens are those not read from the cache, as in Messages.
        (pcase-dolist (`(,name ,features ,usage)
                       '((streamer (streaming reasoning-effort stream-usage) (30 14 10))
                         (whole (reasoning-effort) (40 14 0))))
          (push `(,name :api openai :url ,url :model "fake" :key "sk-test" :features ,features)
                lispm-backends)
          (let ((agent (lispm-register-agent name :root project :backend name))
                reply)
            (lispm-tell agent "Look around" :callback (lambda (r) (setq reply r)))
            (should (lispm-test--wait (lambda () reply) 10))
            ;; The final answer quotes both tool results.
            (should (string-prefix-p "Read:      1\thello | " reply))
            (should (string-match-p " | .*project/?\na\\.txt\\'" reply))
            (should (equal (lispm-agent-usage agent) usage))
            (let ((text (lispm-test--transcript agent)))
              (should (string-match-p "^\\*\\* Thinking: Plan: read, then list\\.$" text))
              (should (string-match-p "^\\*\\* Reply\nLooking λ→∀\\.\n" text))
              (should (string-match-p "^\\*\\* DONE read_file  a\\.txt$" text))
              (should (string-match-p "^\\*\\* DONE list_directory  \\.$" text)))
            (let* ((request (car (last (lispm-test--logged-requests log))))
                   (body (alist-get 'body request))
                   (messages (alist-get 'messages body)))
              (should (equal (alist-get 'path request) "/v1/chat/completions"))
              (should (equal (alist-get 'authorization (alist-get 'headers request)) "Bearer sk-test"))
              (should (equal (alist-get 'stream body) (if (memq 'streaming features) t :false)))
              (should (equal (alist-get 'reasoning_effort body) "medium"))
              (should (equal (mapcar (lambda (m) (alist-get 'role m)) messages)
                             '("system" "user" "assistant" "tool" "tool")))
              ;; The reasoning is shown, not sent back.
              (should (equal (alist-get 'content (aref messages 2)) "Looking λ→∀."))
              (should (equal (mapcar (lambda (c) (alist-get 'arguments (alist-get 'function c)))
                                     (alist-get 'tool_calls (aref messages 2)))
                             '("{\"path\":\"a.txt\"}" "{\"path\":\".\"}")))
              (should (equal (alist-get 'tool_call_id (aref messages 3)) "call_a"))
              (should (string-match-p "hello" (alist-get 'content (aref messages 3)))))))))))

(provide 'lispm-streaming-test)
;;; lispm-streaming-test.el ends here
