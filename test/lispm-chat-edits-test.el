;;; lispm-chat-edits-test.el --- Tests for commands, chat, and inline edits  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for commands, chat, and inline edits.

;;; Code:

(require 'lispm-test-helpers)

;;;; Commands

(ert-deftest lispm-test-commands ()
  "The user-facing commands run and show what they promise."
  (lispm-test-env
    (with-temp-file (expand-file-name "a.txt" project) (insert "x\n"))
    (let ((agent (lispm-defagent tester "Test agent." :root project :policy '((write . auto)))))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "tool_use"
                                        (lispm-test--tool "t1" "edit_file"
                                                          '((why . "w") (path . "a.txt")
                                                            (old_text . "x") (new_text . "y"))))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "ok")))))
      (lispm-tell agent "change x")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (lispm-turn-diff agent)
      (should (string-match-p "^-x\n\\+y" (with-current-buffer "*lispm-diff*" (buffer-string))))
      (lispm-show-request agent)
      (should (string-match-p "\"note\": \"Nothing to send"
                              (with-current-buffer "*lispm-request: tester*" (buffer-string))))
      (lispm-dashboard)
      (should (string-match-p "tester +tester +project +idle" (with-current-buffer "*lispm-agents*" (buffer-string))))
      (lispm-mode-line-mode 1)
      (unwind-protect
          (progn
            (should-not (lispm--mode-line))
            (lispm-set-state agent 'waiting)
            (should (equal (substring-no-properties (lispm--mode-line)) " λ[tester!]"))
            (lispm-set-state agent 'idle))
        (lispm-mode-line-mode -1))
      (kill-buffer "*lispm-diff*")
      (kill-buffer "*lispm-request: tester*")
      (kill-buffer "*lispm-agents*"))))

(ert-deftest lispm-test-chat-italics ()
  "Replies show Markdown emphasis, *TEXT* or _TEXT_, in italics, but not
inside words, as in 2*3*4 or snake_case, nor inside code."
  (let ((italic (lambda (text)
                  (let ((shown (lispm-chat--inline text)))
                    (list (substring-no-properties shown)
                          (apply #'string (seq-filter (lambda (i) (memq 'italic (ensure-list (get-text-property i 'face shown))))
                                                      (number-sequence 0 (1- (length shown)))))
                          shown)))))
    (pcase-let ((`(,text ,_ ,shown) (funcall italic "Playing *Calm* from _Quiet Rooms_.")))
      (should (equal text "Playing Calm from Quiet Rooms."))
      (should (memq 'italic (ensure-list (get-text-property 8 'face shown))))
      (should (memq 'italic (ensure-list (get-text-property 18 'face shown))))
      (should-not (get-text-property 0 'face shown)))
    (dolist (plain '("2*3*4 is 24" "run_shell and snake_case_names" "* a list item" "code `a*b*c` stays"))
      (pcase-let ((`(,text ,_ ,shown) (funcall italic plain)))
        (should (equal text (string-replace "`" "" plain)))
        (should-not (seq-some (lambda (i) (memq 'italic (ensure-list (get-text-property i 'face shown))))
                              (number-sequence 0 (1- (length shown)))))))
    (should (equal (car (funcall italic "**bold** and *it* and *more*")) "bold and it and more"))))

(ert-deftest lispm-test-chat-streaming-markdown ()
  "A reply streaming in is drawn from its complete lines, kept as drawn,
and its last line, as `lispm-chat-markdown' draws it whole with nothing
presented: at every step, inside code blocks and after them, and from
the start again for another reply."
  (with-temp-buffer
    (let ((text "# Plan\nRun `ls` and **then** *this*.\n[[buffer:*lispm assistant@project<2>*][Other chat]]\n[[file:**draft**.el::2][Draft]]\n```sh\nmake test\n\n```\nDone, see `README.md`.\n\nNext"))
      (dotimes (k (1+ (length text)))
        (let ((part (substring text 0 k)))
          (should (equal-including-properties (lispm-chat--streaming-markdown part)
                                              (lispm-chat-markdown part t)))))
      (should (equal (car lispm-chat-streamed) (string-remove-suffix "Next" text)))
      (should (equal-including-properties (lispm-chat--streaming-markdown "Other\n*reply*")
                                          (lispm-chat-markdown "Other\n*reply*" t))))))

(ert-deftest lispm-test-chat-org-link-targets ()
  "Markdown rendering preserves the literal targets of Org links."
  (lispm-test-env
    (let ((default-directory project))
      (dolist (name '("*lispm assistant@lisp_machine<2>*"
                      "**double stars**" "`literal`_name"))
        (let* ((link (format "[[buffer:%s][Other session]]" name))
               (shown (lispm-chat--present
                       (lispm-chat-markdown (concat "**Open** " link " and *continue*.")))))
          (should (equal (substring-no-properties shown) (concat "Open " link " and continue.")))
          (should (equal (lispm-test--object shown "Other session") (list 'buffer name)))))
      (dolist (name '("*draft*.el" "**draft**.el" "`draft`.el" "_draft_.el"))
        (let* ((file (expand-file-name name project))
               (link (format "[[file:%s::2][Draft]]" name)))
          (lispm-test--write file "one\ntwo\n")
          (let ((shown (lispm-chat--present (lispm-chat-markdown link))))
            (should (equal (substring-no-properties shown) link))
            (should (equal (lispm-test--object shown "Draft") (list 'file file 2)))))))))

(ert-deftest lispm-test-chat-live-reply-presented-once ()
  "A reply streaming in presents nothing it names: that is looked up once,
when it is complete."
  (let ((presented 0))
    (cl-letf (((symbol-function 'lispm-present-code) (lambda (code &rest _) (cl-incf presented) code))
              ((symbol-function 'lispm-present-text) (lambda (text &rest _) (cl-incf presented) text)))
      (with-temp-buffer
        (should (string-search "ls" (lispm-chat--item (list :kind 'text :text "Run `ls` now" :live t))))
        (should (= presented 0))
        (lispm-chat--item (list :kind 'text :text "Run `ls` now"))
        (should (= presented 2))))))

(ert-deftest lispm-test-chat-items ()
  "The chat reads the conversation, and only it, out of the org document."
  (with-temp-buffer
    (insert (lispm-transcript-header "t" '(("agent" . "t")))
            (lispm-transcript-section "System" "be brief")
            (lispm-transcript-section "Summary" "Earlier, we met.")
            (lispm-transcript-section "User" "* starred\nhello")
            "* User :ignore:\nnot sent\n"
            (lispm-transcript-section "Message from bob" "ping")
            (lispm-transcript-section "Event: timer" "tick")
            "* Assistant\n")
    (org-mode)
    (lispm-transcript-insert-blocks
     (list (lispm-test--thinking "Pondering deeply" "sig")
           (lispm-test--text "Let me look.")
           (lispm-test--tool "t1" "read_file" '((path . "a.txt"))))
     (lambda (_) "WAITING"))
    (insert (lispm-transcript-section "Note" "Continued elsewhere."))
    (let ((items (lispm-chat-items (current-buffer))))
      (should (equal (mapcar (lambda (i) (plist-get i :kind)) items)
                     '(summary user user event thought text tool note)))
      (should (equal (plist-get (nth 1 items) :text) "* starred\nhello"))
      (should (equal (plist-get (nth 2 items) :from) "bob"))
      (should (equal (plist-get (nth 4 items) :text) "Pondering deeply"))
      (should (equal (plist-get (nth 6 items) :state) "WAITING"))
      (should (equal (plist-get (nth 6 items) :input) '((path . "a.txt"))))))
  ;; A response streaming in.
  (with-temp-buffer
    (insert (lispm-transcript-section "User" "hi"))
    (let ((start (point-marker)))
      ;; Marked as `lispm--live-insert' marks what streams in.
      (insert "* Assistant\n"
              (propertize "weighing options" 'face 'shadow 'lispm-live 'thinking) "\n"
              (propertize "Here is a\n* heading-like line\n" 'lispm-live 'text)
              (propertize "-> edit_file ...\n" 'face 'shadow 'lispm-live '(tool . "edit_file")))
      (setq lispm--live (cons start (point-marker))))
    (let ((items (lispm-chat-items (current-buffer))))
      (should (equal (mapcar (lambda (i) (plist-get i :kind)) items) '(user thought text tool)))
      (should (equal (plist-get (nth 2 items) :text) "Here is a\n* heading-like line"))
      (should (equal (plist-get (nth 3 items) :state) "WRITING"))
      (should (equal (plist-get (nth 3 items) :name) "edit_file")))))

(ert-deftest lispm-test-chat-tools ()
  "Each tool's calls are shown as the chat's table says: under their name,
an MCP server's as SERVER:TOOL, a tool the table does not know by its own
name; long results are cut to a few lines and say how many more there are."
  (should (equal (lispm-chat-tool-name "read_file") "Read"))
  (should (equal (lispm-chat-tool-name "mcp__fake__echo") "fake:echo"))
  (should (equal (lispm-chat-tool-name "made_up") "made_up"))
  (should (equal (lispm-chat-tool-text "edit_definition" :question '((name . "foo")) nil "foo")
                 "Do you want to make this edit to foo?"))
  (should (equal (lispm-chat-tool-text "write_skill" :title '((name . "web")) nil nil)
                 "Write the skill web"))
  (should-not (lispm-chat-tool-text "read_file" :title nil nil nil))
  (should (equal (lispm-chat--preview '("a" "b") 3 nil) '("a" "b")))
  (let ((cut (lispm-chat--preview '("a" "b" "c" "d") 2 nil)))
    (should (equal (seq-take cut 2) '("a" "b")))
    (should (string-match-p "+2 lines" (nth 2 cut))))
  (should (equal (lispm-chat--preview '("a" "b" "c" "d") 2 t) '("a" "b" "c" "d"))))

(ert-deftest lispm-test-chat-streaming ()
  "A response streams into the chat; an edit before it still shows."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent))
           (session (lispm-agent-buffer agent)))
      (with-current-buffer session
        (goto-char (point-max))
        (insert "hello\n"))
      (lispm--live-begin agent)
      (lispm--live-insert agent 'text "Partial")
      (should (string-match-p "^λ >> hello\n\n⏺ Partial$" (lispm-test--chat-text chat)))
      (lispm--live-insert agent 'text " answer")
      (should (string-match-p "^⏺ Partial answer$" (lispm-test--chat-text chat)))
      ;; Only the items drawn now are remembered, not each step of the response.
      (with-current-buffer chat
        (should-not (seq-find (lambda (item) (equal (plist-get item :text) "Partial"))
                              (hash-table-keys lispm-chat-rendered))))
      (with-current-buffer session
        (goto-char (point-min))
        (search-forward "hello")
        (replace-match "howdy"))
      (should (string-match-p "^λ >> howdy$" (lispm-test--chat-text chat)))
      (lispm-turns-live-delete agent)
      (should-not (string-match-p "Partial" (lispm-test--chat-text chat))))))

(ert-deftest lispm-test-chat-shift-undo-keeps-boundaries-and-input ()
  "Move draft properties and deletions without editing a borrowed undo list."
  (let ((entries '(nil 10 ("a" . -11) (nil face italic 10 . 14)
                       (apply 1 10 11 ignore) nil)))
    (should (equal (lispm-chat--shift-undo entries -3 10)
                   '(nil 7 ("a" . -8) (nil face italic 7 . 11)
                         (apply 1 7 8 ignore) nil)))
    (should (= (cadr entries) 10))
    (should (eq (lispm-chat--shift-undo t 3 10) t))))

(ert-deftest lispm-test-chat-streaming-draft-undo-redo ()
  "Preserve draft edits and redo records while output grows and shrinks."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent)))
      (save-window-excursion
        (switch-to-buffer chat)
        (lispm--live-begin agent)
        (lispm--live-insert agent 'text "Start")
        (lispm-chat-redraw chat)
        (goto-char (point-max))
        (insert "text")
        (undo-boundary)
        (insert "x")
        (undo-boundary)
        (lispm--live-insert agent 'text "y")
        (lispm-chat-redraw chat)
        (undo-only 1)
        (should (equal (lispm-chat--input) "text"))
        (undo-boundary)
        (lispm--live-insert agent 'text (make-string 150 ?a))
        (lispm-chat-redraw chat)
        (let ((visible (buffer-substring (point-min) lispm-chat-input-start)))
          (undo-redo 1)
          (should (equal (lispm-chat--input) "textx"))
          (should (equal-including-properties
                   visible (buffer-substring (point-min) lispm-chat-input-start))))
        (undo-boundary)
        (lispm-turns-live-delete agent)
        (lispm-chat-redraw chat)
        (undo-only 1)
        (should (equal (lispm-chat--input) "text"))
        (lispm-chat-set-input "")))))

(ert-deftest lispm-test-chat-streaming-consecutive-undo ()
  "Keep both ordinary and selective undo on the draft between replies."
  (dolist (selective '(nil t))
    (lispm-test-env
      (let* ((agent (lispm-defagent tester "Test agent." :root project))
             (chat (lispm-chat agent))
             (transient-mark-mode t)
             (last-command nil)
             (this-command nil))
        (save-window-excursion
          (switch-to-buffer chat)
          (lispm--live-begin agent)
          (lispm--live-insert agent 'text "Start")
          (lispm-chat-redraw chat)
          (dolist (piece '("keep" "RED" "GREEN"))
            (insert piece)
            (undo-boundary))
          (when selective
            (push-mark (+ lispm-chat-input-start 4) t t))
          (undo-only 1)
          (should (equal (lispm-chat--input) "keepRED"))
          (undo-boundary)
          (deactivate-mark)
          (setq last-command this-command)
          (lispm--live-insert agent 'text " More output.")
          (lispm-chat-redraw chat)
          (let ((visible (buffer-substring (point-min) lispm-chat-input-start)))
            (undo-only 1)
            (should (equal-including-properties
                     visible (buffer-substring (point-min) lispm-chat-input-start)))
            (should (equal (lispm-chat--input) "keep")))
          (lispm-chat-set-input ""))))))

(ert-deftest lispm-test-chat-streaming-keeps-draft-and-output-selections ()
  "Preserve point and mark in a draft and in the unchanged live prefix."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent))
           (transient-mark-mode t))
      (save-window-excursion
        (switch-to-buffer chat)
        (lispm--live-begin agent)
        (lispm--live-insert agent 'text "A sentence. More text follows.")
        (lispm-chat-redraw chat)
        (lispm-chat-set-input "draft message")
        (goto-char (+ lispm-chat-input-start 2))
        (push-mark (+ lispm-chat-input-start 6) t t)
        (lispm--live-insert agent 'text " That is all.")
        (lispm-chat-redraw chat)
        (should (= (point) (+ lispm-chat-input-start 2)))
        (should (= (mark) (+ lispm-chat-input-start 6)))
        (goto-char (point-min))
        (search-forward "sentence")
        (push-mark (- (point) 8) t t)
        (let ((deactivate-mark nil))
          (lispm--live-insert agent 'text " One more thought.")
          (lispm-chat-redraw chat)
          (should-not deactivate-mark))
        (should (region-active-p))
        (should (equal (buffer-substring-no-properties
                        (region-beginning) (region-end)) "sentence"))
        (lispm-chat-set-input "")))))

(ert-deftest lispm-test-chat-streaming-markdown-keeps-selected-words ()
  "Closing inline Markdown keeps the selected occurrence and direction."
  (dolist (delimiter '("**" "`" "_"))
    (lispm-test-env
      (let* ((agent (lispm-defagent tester "Test agent." :root project))
             (chat (lispm-chat agent))
             (transient-mark-mode t)
             (backwards (equal delimiter "`")))
        (save-window-excursion
          (switch-to-buffer chat)
          (lispm--live-begin agent)
          (lispm--live-insert agent 'text (concat "word before " delimiter "word"))
          (lispm-chat-redraw chat)
          (goto-char (point-min))
          (search-forward "word before ")
          (let ((expected (point)))
            (search-forward "word")
            (push-mark (- (point) 4) t t)
            (when backwards (exchange-point-and-mark))
            (if (equal delimiter "_")
                ;; The answer can finish before the last scheduled redraw.
                (progn
                  (lispm-turns-live-delete agent)
                  (lispm-in-session agent
                    (lispm-session-newline)
                    (insert (lispm-transcript-heading 'assistant)
                            (lispm-transcript-body "word before _word_ after word."))))
              (lispm--live-insert agent 'text (concat delimiter " after word.")))
            (lispm-chat-redraw chat)
            (should (region-active-p))
            (should (= (region-beginning) expected))
            (should (eq (< (point) (mark)) backwards))
            (should (equal (buffer-substring-no-properties
                            (region-beginning) (region-end)) "word"))))))))

(ert-deftest lispm-test-chat-markdown-selection-tracks-delimiter-edits ()
  "Map each edge of a selection as Markdown delimiters appear or disappear."
  (dolist (example '(("_hidden_" "folder." "hidden" 1 "hidden")
                     ("*hidden*" "folder." "hidden" 1 "hidden")
                     ("**aaaa" "**!" "aa" 0 "aa")
                     ("take **apple" "** with milk" "take **apple" 0 "take apple")))
    (pcase-let ((`(,before ,suffix ,selected ,offset ,expected) example))
      (lispm-test-env
        (let* ((agent (lispm-defagent tester "Test agent." :root project))
               (chat (lispm-chat agent))
               (transient-mark-mode t))
          (save-window-excursion
            (switch-to-buffer chat)
            (lispm--live-begin agent)
            (lispm--live-insert agent 'text (concat "Find hidden files. Next value is " before))
            (lispm-chat-redraw chat)
            (goto-char (point-min))
            (search-forward "Next value is ")
            (let ((target (+ (point) offset)))
              (search-forward selected)
              (push-mark (- (point) (length selected)) t t)
              (exchange-point-and-mark)
              (lispm--live-insert agent 'text suffix)
              (lispm-chat-redraw chat)
              (should (region-active-p))
              (should (= (point) target))
              (should (= (mark) (+ target (length expected))))
              (should (equal (buffer-substring-no-properties (point) (mark)) expected)))))))))

(ert-deftest lispm-test-chat-echo-precedes-request-and-appears-once ()
  "Show a message before preparing the request, then show one transcript copy."
  (lispm-test-env
    (let* ((agent (lispm-start 'assistant project))
           (chat (lispm-chat agent))
           (lispm-turns-control-plane-function nil)
           (text "Show the local echo")
           (prepare (symbol-function 'lispm-request-body))
           (echo-count (lambda ()
                         (with-current-buffer chat
                           (count-matches text (point-min) lispm-chat-prompt-start))))
           prepared)
      (save-window-excursion
        (switch-to-buffer chat)
        (setq lispm-test--scripts
              `((,(lispm-agent-name agent)
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Reply.")))))
        (lispm-chat-schedule agent)
        (let ((timer lispm-chat--render-timer))
          (should (timerp timer))
          (cl-letf (((symbol-function 'lispm-request-body)
                     (lambda (subject)
                       (setq prepared (funcall echo-count))
                       (funcall prepare subject))))
            (lispm-test--chat-type chat text)
            (should-not (memq timer timer-list))
            (should-not lispm-test--requests)
            (should (= 1 (funcall echo-count)))
            (should (equal (lispm-chat--input) ""))
            (should (lispm-test--wait (lispm-test--idle-p agent)))))
        (should (= prepared 1))
        (should (= (length lispm-test--requests) 1))
        (lispm-chat-redraw chat)
        (should (= 1 (funcall echo-count)))
        (should (string-search "Reply." (buffer-string)))))))

(ert-deftest lispm-test-chat-send-stays-in-originating-chat ()
  "An observer switching chats during enqueue cannot overwrite another draft."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent))
           (other (lispm-chat (lispm-defagent worker "Other agent." :root project))))
      (save-window-excursion
        (with-current-buffer other (lispm-chat-set-input "Unsent"))
        (switch-to-buffer chat)
        (lispm-chat-set-input "Send this")
        (let ((lispm-change-functions
               (list (lambda (_subject _fields event)
                       (when (eq (plist-get event :type) 'message-queued)
                         (switch-to-buffer other))))))
          (lispm-chat-send))
        (with-current-buffer other
          (should (equal (lispm-chat--input) "Unsent"))
          (should-not lispm-chat--history)
          (lispm-chat-set-input ""))
        (with-current-buffer chat
          (should (equal (lispm-chat--input) ""))
          (should (equal lispm-chat--history '("Send this"))))))))

(ert-deftest lispm-test-chat-return-during-enqueue-keeps-one-draft ()
  "A second Return during notification neither sends nor consumes the draft."
  (dolist (reject '(nil t))
    (lispm-test-env
      (let* ((agent (lispm-defagent tester "Test agent." :root project))
             (chat (lispm-chat agent)))
        (save-window-excursion
          (switch-to-buffer chat)
          (lispm-chat-set-input "Once")
          (let ((lispm-change-functions
                 (list (lambda (_agent _fields event)
                         (when (eq (plist-get event :type) 'message-queued)
                           (let ((lispm-change-functions nil))
                             (lispm-chat-redraw chat)
                             (call-interactively (key-binding (kbd "RET"))))
                           (when reject (user-error "Queue unavailable")))))))
            (if reject
                (should-error (lispm-chat-send) :type 'user-error)
              (lispm-chat-send)))
          (when reject
            (should (equal (lispm-chat--input) "Once"))
            (should-not (lispm-agent-inbox agent))
            (should-not lispm-chat--history)
            (lispm-chat-send))
          (should (equal (lispm-chat--input) ""))
          (should (equal lispm-chat--history '("Once")))
          (should (= (length (lispm-agent-inbox agent)) 1)))))))

(ert-deftest lispm-test-chat-style-change-during-enqueue-is-not-a-new-draft ()
  "Restyling the input during notification must not leave it ready to resend."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent)))
      (save-window-excursion
        (switch-to-buffer chat)
        (setq lispm-chat--history '("Earlier"))
        (execute-kbd-macro "Hello")
        (execute-kbd-macro (kbd "M-p"))
        (should (equal (lispm-chat--input) "Earlier"))
        (execute-kbd-macro (kbd "M-n"))
        (should (equal (lispm-chat--input) "Hello"))
        (let ((lispm-change-functions
               (list (lambda (_agent _fields event)
                       (when (eq (plist-get event :type) 'message-queued)
                         (lispm-chat-redraw chat)
                         (with-current-buffer chat
                           (put-text-property lispm-chat-input-start (point-max) 'face 'bold)))))))
          (call-interactively (key-binding (kbd "RET"))))
        (should (equal (lispm-chat--input) ""))
        (call-interactively (key-binding (kbd "RET")))
        (should (= (length (lispm-agent-inbox agent)) 1))
        (should (equal lispm-chat--history '("Hello" "Earlier")))))))

(ert-deftest lispm-test-chat-nested-sends-distinguish-draft-revisions ()
  "Other chats and freshly written drafts can send during notification."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent))
           (worker (lispm-defagent worker "Other agent." :root project))
           (other (lispm-chat worker)))
      (save-window-excursion
        (switch-to-buffer chat)
        (lispm-chat-set-input "Hello")
        (let ((lispm-change-functions
               (list (lambda (_agent _fields event)
                       (when (eq (plist-get event :type) 'message-queued)
                         (let ((lispm-change-functions nil))
                           (with-current-buffer other
                             (lispm-chat-set-input "Hello")
                             (lispm-chat-send))
                           (lispm-chat-set-input "Next")
                           (lispm-chat-send)
                           ;; A new draft can have the same text as the first.
                           (lispm-chat-set-input "Hello")))))))
          (lispm-chat-send))
        (should (equal (lispm-chat--input) "Hello"))
        (should (equal (mapcar (lambda (entry) (plist-get entry :text))
                               (lispm-agent-inbox agent)) '("Hello" "Next")))
        (should (= (length (lispm-agent-inbox worker)) 1))
        (lispm-chat-set-input "")))))

(ert-deftest lispm-test-chat-failed-enqueue-preserves-draft ()
  "Keep the exact draft and avoid duplicate delivery after a failed enqueue."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent))
           (draft "  Keep this draft.  "))
      (save-window-excursion
        (switch-to-buffer chat)
        (lispm-chat-set-input draft)
        (let ((lispm-change-functions
               (list (lambda (_subject _fields event)
                       (when (eq (plist-get event :type) 'message-queued)
                         (lispm-chat-redraw chat)
                         (user-error "Queue unavailable"))))))
          (should-error (lispm-chat-send) :type 'user-error))
        (should (equal draft (lispm-chat--input)))
        (should-not (lispm-agent-inbox agent))
        (should-not lispm-chat--history)
        (should (zerop (count-matches "Keep this draft" (point-min) lispm-chat-prompt-start)))
        (lispm-chat-set-input "")))))

(ert-deftest lispm-test-chat-failed-enqueue-restores-persisted-inbox ()
  "A nested send may persist the outer entry before an observer rejects it."
  (lispm-test-env
    (let* ((lispm-save-sessions t)
           (agent (lispm-defagent tester "Test agent." :root project)))
      (lispm-session-buffer agent)
      (let ((lispm-change-functions
             (list (lambda (_subject _fields event)
                     (when (eq (plist-get event :type) 'message-queued)
                       (let ((lispm-change-functions nil))
                         (lispm-tell agent "Nested"))
                       (user-error "Queue unavailable"))))))
        (should-error (lispm-tell agent "Rejected") :type 'user-error))
      (dolist (entries (list (lispm-agent-inbox agent) (car (lispm-inbox-take agent))))
        (should (equal (mapcar (lambda (e) (plist-get e :text)) entries)
                       '("Nested")))))))

(ert-deftest lispm-test-chat-reentrant-drain-cannot-send-a-rejected-draft ()
  "A drain during notification must leave the provisional message unsent."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent))
           (lispm-turns-control-plane-function nil)
           (reply (lispm-test--msg "end_turn" (lispm-test--text "OK."))))
      (save-window-excursion
        (switch-to-buffer chat)
        (setq lispm-test--scripts `((tester ,reply ,reply)))
        (lispm-chat-set-input "Send once")
        (let ((lispm-change-functions
               (list (lambda (_subject _fields event)
                       (when (eq (plist-get event :type) 'message-queued)
                         (let ((lispm-change-functions nil))
                           (lispm-tell agent "Nested")
                           ;; Simulate a timer firing while the observer waits.
                           (lispm-turns-drain-inbox agent))
                         (user-error "Queue unavailable"))))))
          (should-error (lispm-chat-send) :type 'user-error))
        (should (equal (lispm-chat--input) "Send once"))
        (should (lispm-test--wait (lispm-test--idle-p agent)))
        (should (= (length lispm-test--requests) 1))
        (should-not (string-search "Send once" (lispm-test--transcript agent)))
        (lispm-chat-send)
        (should (lispm-test--wait (lispm-test--idle-p agent)))
        (should (= (length lispm-test--requests) 2))
        (with-current-buffer (lispm-agent-buffer agent)
          (should (= (count-matches "Send once" (point-min) (point-max)) 1)))))))

(ert-deftest lispm-test-chat-unseen-output-includes-new-questions ()
  "A reader above the prompt sees a new condition once, even without a reply."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent))
           (lispm-condition-handlers nil)
           (lispm-unattended-condition-handlers nil))
      (save-window-excursion
        (switch-to-buffer chat)
        (with-current-buffer (lispm-agent-buffer agent)
          (goto-char (point-max))
          (insert (lispm-transcript-section
                   "User" (apply #'concat (make-list 100 "Read this.\n")))))
        (lispm-chat-redraw chat)
        (goto-char (point-min))
        (set-window-start nil (point-min))
        (lispm-signal agent 'request-failed "Transport stopped")
        (lispm-chat-redraw chat)
        (should (string-match-p "Jump to bottom" (lispm-chat-jump-status-line)))
        (should lispm-chat-unseen-output)
        (lispm-chat-scroll-to-bottom)
        (goto-char (point-min))
        (set-window-start nil (point-min))
        (lispm-chat-choice-next)
        (should-not lispm-chat-unseen-output)))))

(ert-deftest lispm-test-chat-unseen-output-excludes-status ()
  "Show unseen output for a new reply and ignore elapsed time alone."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent)))
      (save-window-excursion
        (switch-to-buffer chat)
        (with-current-buffer (lispm-agent-buffer agent)
          (goto-char (point-max))
          (insert (lispm-transcript-section
                   "User" (apply #'concat (make-list 100 "Read this.\n")))))
        (setf (lispm-agent-state agent) 'requesting)
        (setq lispm-chat-busy-since (float-time))
        (lispm-chat-redraw chat)
        (goto-char (point-min))
        (set-window-start (selected-window) (point-min))
        (setq lispm-chat-busy-since (- lispm-chat-busy-since 3))
        (lispm-chat-redraw chat)
        (should (string-match-p "Jump to bottom" (lispm-chat-jump-status-line)))
        (should-not lispm-chat-unseen-output)
        (lispm--live-begin agent)
        (lispm--live-insert agent 'text "An actual update.")
        (lispm-chat-redraw chat)
        (should lispm-chat-unseen-output)
        (should (= (point) (point-min)))
        (lispm-chat-scroll-to-bottom)
        (should-not lispm-chat-unseen-output)
        (setf (lispm-agent-state agent) 'idle)))))

(ert-deftest lispm-test-live-segments ()
  "What streams into a response is read back as it came, each piece of its
kind; a call being written also says so as the agent's activity."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (_chat (lispm-chat agent))
           (session (lispm-agent-buffer agent)))
      (lispm--live-begin agent)
      (lispm--live-insert agent 'thinking "Let me see")
      (lispm--live-insert agent 'text "Here it is.")
      (lispm--live-insert agent 'tool "edit_file")
      (should (equal (lispm-live-segments session)
                     '((:kind thinking :text "Let me see")
                       (:kind text :text "Here it is.")
                       (:kind tool :name "edit_file"))))
      (should (equal (lispm-agent-activity agent) '(writing . "edit_file")))
      (should (equal (lispm-agent-status agent) "writing a edit_file call"))
      (lispm-turns-live-delete agent)
      (should-not (lispm-live-region session))
      (should-not (lispm-live-segments session)))))

(ert-deftest lispm-test-chat-turn ()
  "A turn through the chat: send, see the calls, approve with M-1, expand, commands."
  (lispm-test-env
    (with-temp-file (expand-file-name "a.txt" project) (insert "hello world\n"))
    (let* ((agent (lispm-start 'assistant project))
           (name (lispm-agent-name agent))
           (chat (lispm-chat agent))
           (session (lispm-agent-buffer agent)))
      (setq lispm-test--scripts
            `((,name
               ,(lispm-test--msg "tool_use" (lispm-test--text "Reading.")
                                 (lispm-test--tool "t1" "read_file" '((path . "a.txt"))))
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "t2" "edit_file"
                                                   '((why . "Greet Lisp") (path . "a.txt")
                                                     (old_text . "world") (new_text . "lisp"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Done, **greeted**.")))))
      ;; The org document is storage, out of sight; the chat is what shows.
      (should (string-prefix-p " " (buffer-name session)))
      (should (eq (buffer-local-value 'major-mode chat) 'lispm-chat-mode))
      (should (string-match-p "Welcome to LispM" (lispm-test--chat-text chat)))
      ;; The cursor is drawn where the input ends, not after the hints below it.
      (with-current-buffer chat
        (dolist (input '("" "typed"))
          (lispm-chat-set-input input)
          (let ((footer (overlay-get lispm-chat--footer 'after-string)))
            (should (= (overlay-start lispm-chat--footer) (point-max)))
            (should (get-text-property 0 'cursor footer))
            (should-not (eq (aref footer 0) ?\n))))
        (lispm-chat-set-input ""))
      (lispm-test--chat-type chat "Greet lisp")
      (should (lispm-test--wait (lispm-test--previewed agent)))
      (let ((text (lispm-test--chat-text chat)))
        (should (string-match-p "^λ >> Greet lisp$" text))
        (should (string-match-p "^⏺ Reading\\.$" text))
        (should (string-match-p "^  ▸ Read(a\\.txt)\n  ⎿  Read 1 line$" text))
        (should (string-match-p "  ▸ Update(a\\.txt)\n  ⎿  Waiting for your approval…" text))
        (should (string-match-p "│ Edit file" text))
        (should (string-match-p "│   -hello world" text))
        (should (string-match-p "│   \\+hello lisp" text))
        (should (string-match-p "Do you want to make this edit to a\\.txt\\?" text))
        (should (string-match-p "  1\\. Yes" text)))
      ;; The drawn conversation cannot be edited; typing there goes to the input.
      (with-current-buffer chat
        (goto-char (point-min))
        (should-error (insert "x") :type 'text-read-only))
      (lispm-test--chat-key chat "M-1")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (equal (lispm-test--file project "a.txt") "hello lisp\n"))
      (let ((text (lispm-test--chat-text chat)))
        (should (string-match-p
                 "  ▸ Update(a\\.txt)\n  ⎿  Updated a\\.txt with 1 addition and 1 removal" text))
        (should (string-match-p "^⏺ Done, greeted\\.$" text))
        (should-not (string-match-p "Do you want" text)))
      ;; TAB shows a result in full.
      (with-current-buffer chat
        (goto-char (point-min))
        (search-forward "Read(a.txt)")
        (lispm-chat-toggle))
      (should (string-match-p "⎿       1\thello world" (lispm-test--chat-text chat)))
      ;; Slash commands and history.
      (lispm-test--chat-type chat "/model other-model")
      (should (equal (lispm-agent-model agent) "other-model"))
      (with-current-buffer chat
        (lispm-chat-history-previous)
        (should (equal (lispm-chat--input) "/model other-model"))
        (lispm-chat-set-input ""))
      ;; Closing the chat ends the agent and its session.
      (kill-buffer chat)
      (should-not (buffer-live-p session))
      (should-not (lispm-get-agent name t)))))

;;;; Edits shown where they happen

(defun lispm-test--apply-hunks (old new hunks)
  "OLD with HUNKS, line ranges of OLD and NEW, replaced by NEW's lines."
  (let ((at 0) parts)
    (pcase-dolist (`(,of ,ot ,nf ,nt) hunks)
      (push (substring old at of) parts)
      (push (substring new nf nt) parts)
      (setq at ot))
    (push (substring old at) parts)
    (apply #'concat (nreverse parts))))

(ert-deftest lispm-test-edits-hunks ()
  "Changed lines are found as few, small hunks that turn the old text into the new."
  (pcase-dolist (`(,old ,new ,count)
                 '(("a\nb\nc\n" "a\nb\nc\n" 0)
                   ("a\nb\nc\n" "a\nB\nc\n" 1)
                   ("a\nb\nc\nd\ne\n" "A\nb\nc\nd\nE\n" 2)
                   ("a\nb\n" "a\nb\nc\n" 1)
                   ("a\nb\nc\n" "a\nc\n" 1)
                   ("" "x\ny" 1)
                   ("x\ny" "" 1)
                   ("a\nb" "a\nc" 1)
                   ("λ\n→\n∀\n" "λ\n∀\n→\n" 2)))
    (let ((hunks (lispm-edits--hunks old new)))
      (should (= (length hunks) count))
      (should (equal (lispm-test--apply-hunks old new hunks) new))))
  ;; One changed line in a long text is one small hunk.
  (let* ((old (mapconcat (lambda (i) (format "line %d\n" i)) (number-sequence 1 500) ""))
         (new (string-replace "line 250\n" "line two hundred fifty\n" old)))
    (pcase (lispm-edits--hunks old new)
      (`((,of ,ot ,nf ,nt))
       (should (equal (substring old of ot) "line 250\n"))
       (should (equal (substring new nf nt) "line two hundred fifty\n")))
      (hunks (ert-fail (list "Expected one hunk" hunks))))))

(ert-deftest lispm-test-edits-partial-json ()
  "The input of a call being written is read as far as it goes."
  (pcase-dolist (`(,json ,members)
                 '(("" nil)
                   ("{" nil)
                   ("{\"pa" nil)
                   ("{\"path\"" nil)
                   ("{\"path\": " nil)
                   ("{\"path\": \"a.txt\", \"content\": \"hel" ((path . "a.txt") (content . "hel")))
                   ("{\"content\": \"a\\nb\\" ((content . "a\nb")))
                   ("{\"content\": \"x\\u00" ((content . "x")))
                   ("{\"content\": \"x\\u00e9" ((content . "xé")))
                   ("{\"t\": \"say \\\"hi\\\" now" ((t . "say \"hi\" now")))
                   ("{\"t\": \"a\\\\" ((t . "a\\")))
                   ("{\"a\": tru" nil)
                   ("{\"a\": 12" nil)
                   ("{\"a\": 12, \"b\": true, \"c\": null" ((a . 12) (b . t) (c . :null)))
                   ("{\"a\": [1, 2], \"b\": {\"c\": \"d\"}, \"e\": \"f\"}"
                    ((a . [1 2]) (b . ((c . "d"))) (e . "f")))))
    (should (equal (lispm-edits--partial-json json) members))))

(defun lispm-test--edit-overlays (buffer)
  "The overlays showing edits in BUFFER, as (START END . PROPERTIES)."
  (with-current-buffer buffer
    (mapcar (lambda (o)
              (append (list (overlay-start o) (overlay-end o))
                      (cl-loop for key in '(face display before-string)
                               for value = (overlay-get o key)
                               when value append (list key (if (stringp value)
                                                               (substring-no-properties value)
                                                             value)))))
            (seq-filter (lambda (o) (overlay-get o 'lispm-edits))
                        (overlays-in (point-min) (point-max))))))

(ert-deftest lispm-test-edits-window ()
  "A change comes into view in place of another file, never over the chat."
  (lispm-test-with-edits
    (let ((a (find-file-noselect (expand-file-name "a.txt" project)))
          (b (find-file-noselect (expand-file-name "b.txt" project)))
          (chat (generate-new-buffer "*test chat*")))
      (unwind-protect
          (save-window-excursion
            (with-current-buffer chat (setq major-mode 'lispm-chat-mode))
            (delete-other-windows)
            (switch-to-buffer chat)
            ;; Only the chat in view: a window is split off for the file.
            (let ((window (lispm-edits--window a)))
              (should (eq (window-buffer window) a))
              (should (eq (window-buffer (selected-window)) chat)))
            ;; Another file in view: the change takes its place.
            (let ((window (lispm-edits--window b)))
              (should (eq (window-buffer window) b))
              (should-not (get-buffer-window a))
              (should (eq (window-buffer (selected-window)) chat))
              (should (= (length (window-list)) 2))))
        (kill-buffer chat)))))

(ert-deftest lispm-test-edits-typed-in ()
  "A change is typed in over what it replaced, then shows as it is."
  (lispm-test-with-edits
    (let ((file (expand-file-name "a.el" project))
          (agent (lispm-defagent tester "Test agent." :root project)))
      (lispm-test--write file "(defun a ()\n  1)\n\n(provide 'a)\n")
      (let ((buffer (find-file-noselect file)))
        (should (equal (lispm-test--call agent "edit_file" '((path . "a.el") (old_text . "  1)")
                                                              (new_text . "  \"one\"\n  2)")))
                       '("Replaced 1 occurrence in a.el." . nil)))
        ;; The text is the new one at once; only the display lags.
        (should (equal (lispm-test--file project "a.el")
                       "(defun a ()\n  \"one\"\n  2)\n\n(provide 'a)\n"))
        (should (get-buffer-window buffer))
        (let* ((show (car lispm-edits--shows))
               (start (lispm-edits--show-start show))
               (overlays (lispm-test--edit-overlays buffer)))
          (should (eq (lispm-edits--show-agent show) agent))
          (should (> (lispm-edits--show-type show) 0))
          ;; What was replaced lingers above the change.
          (should (seq-some (lambda (o) (equal (plist-get (cddr o) 'before-string) "  1)\n"))
                            overlays))
          ;; What is not typed in yet is hidden behind the agent's cursor.
          (should (seq-some (lambda (o) (string-match-p "λ tester" (or (plist-get (cddr o) 'display) "")))
                            overlays))
          (lispm-edits--tick (+ start (lispm-edits--show-type show) 0.01))
          (setq overlays (lispm-test--edit-overlays buffer))
          (should-not (seq-some (lambda (o) (plist-get (cddr o) 'display)) overlays))
          ;; Then it is over.
          (lispm-edits--tick (+ start 100))
          (should-not lispm-edits--shows)
          (should-not (lispm-test--edit-overlays buffer))
          (should-not lispm-edits--timer))))))

(ert-deftest lispm-test-edits-proposed ()
  "A call awaiting approval shows its change in place, until it is made or refused."
  (lispm-test-with-edits
    (lispm-test--write (expand-file-name "a.txt" project) "hello world\nbye\n")
    (let ((agent (lispm-defagent tester "Test agent." :root project)))
      (setq lispm-test--scripts
            `((tester
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "e1" "edit_file"
                                                   '((path . "a.txt") (old_text . "world")
                                                     (new_text . "lisp"))))
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "e2" "write_file"
                                                   '((path . "new.txt") (content . "fresh\n"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell agent "Greet lisp")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting))))
      (let* ((buffer (get-file-buffer (expand-file-name "a.txt" project)))
             (overlays (lispm-test--edit-overlays buffer)))
        ;; The line it would change, struck out; the new one below; who asks.
        (should (member '(1 13 face lispm-edits-proposed-removed) overlays))
        (should (seq-some (lambda (o) (equal (plist-get (cddr o) 'before-string) "hello lisp\n"))
                          overlays))
        (should (seq-some (lambda (o) (string-match-p "λ tester · awaiting approval"
                                                      (or (plist-get (cddr o) 'before-string) "")))
                          overlays))
        (should (equal (lispm-test--file project "a.txt") "hello world\nbye\n"))
        (lispm-resolve agent "e1" 'approve)
        ;; Made: the proposal goes, and the change, seen already, is not typed in again.
        (should (equal (lispm-test--file project "a.txt") "hello lisp\nbye\n"))
        (should-not (lispm-edits--proposal "e1"))
        (should (= (lispm-edits--show-type (car lispm-edits--shows)) 0)))
      ;; A new file is shown in a buffer made for it, which goes when refused.
      (should (lispm-test--wait (lambda () (lispm-edits--proposal "e2"))))
      (let ((buffer (lispm-edits--proposal-buffer (lispm-edits--proposal "e2"))))
        (should (seq-some (lambda (o) (string-match-p "awaiting approval \nfresh\n"
                                                      (or (plist-get (cddr o) 'before-string) "")))
                          (lispm-test--edit-overlays buffer)))
        (lispm-resolve agent "e2" 'deny "No new files.")
        (should (lispm-test--wait (lispm-test--idle-p agent)))
        (should-not (lispm-edits--proposal "e2"))
        (should-not (buffer-live-p buffer))
        (should-not (file-exists-p (expand-file-name "new.txt" project)))))))

(ert-deftest lispm-test-edits-proposed-reverted ()
  "A proposal over a buffer that is reverted is made again from its new text."
  (lispm-test-with-edits
    (let ((file (expand-file-name "a.txt" project))
          (agent (lispm-defagent tester "Test agent." :root project)))
      (lispm-test--write file "hello world\nbye\n")
      (setq lispm-test--scripts
            `((tester
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "e1" "edit_file"
                                                   '((path . "a.txt") (old_text . "world")
                                                     (new_text . "lisp"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-tell agent "Greet lisp")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting))))
      (should (equal (lispm-edits--proposal-text (lispm-edits--proposal "e1")) "hello lisp\nbye\n"))
      (lispm-test--change-on-disk file "hello world\nbye\nmore\n")
      (with-current-buffer (find-buffer-visiting file) (revert-buffer t t t))
      (should (equal (lispm-edits--proposal-text (lispm-edits--proposal "e1"))
                     "hello lisp\nbye\nmore\n"))
      ;; A call that no longer makes sense shows nothing.
      (lispm-test--change-on-disk file "hello there\n")
      (with-current-buffer (find-buffer-visiting file) (revert-buffer t t t))
      (should-not (lispm-edits--proposal "e1"))
      (should-not (lispm-test--edit-overlays (find-buffer-visiting file)))
      (lispm-resolve agent "e1" 'deny "Never mind.")
      (should (lispm-test--wait (lispm-test--idle-p agent))))))

(ert-deftest lispm-test-edits-streamed ()
  "While the model writes a call, the change grows in place as its input arrives."
  (lispm-test-with-edits
    (lispm-test--write (expand-file-name "a.txt" project) "one\ntwo\nthree\n")
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (pieces '("{\"path\": \"a.txt\", \"old_text\": \"two\\n\", \"new_te"
                     "xt\": \"deux\\nzw"
                     "ei\\n\"}"))
           (lispm-api-function
            (lambda (_backend _request &rest callbacks)
              ;; Stream the call's input, and never finish.
              (let ((json ""))
                (dolist (piece pieces)
                  (setq json (concat json piece))
                  (funcall (plist-get callbacks :on-delta) 'tool-input
                           (list :id "s1" :name "edit_file" :json json))))
              nil))
           (buffer (find-file-noselect (expand-file-name "a.txt" project))))
      (lispm-tell agent "Translate two")
      (should (lispm-test--wait (lambda () (lispm-edits--proposal "s1"))))
      (let ((p (lispm-edits--proposal "s1")))
        (should (lispm-edits--proposal-streaming p))
        (should (equal (lispm-edits--proposal-text p) "one\ndeux\nzwei\nthree\n"))
        (should (member '(5 9 face lispm-edits-proposed-removed) (lispm-test--edit-overlays buffer)))
        (should (seq-some (lambda (o) (string-match-p "λ tester · writing…"
                                                      (or (plist-get (cddr o) 'before-string) "")))
                          (lispm-test--edit-overlays buffer))))
      ;; The text cut short is shown as far as it goes.
      (lispm-edits--input agent (list :id "s1" :name "edit_file"
                                      :json "{\"path\": \"a.txt\", \"old_text\": \"two\\n\", \"new_text\": \"de"))
      (lispm-edits--written "s1")
      (should (equal (lispm-edits--proposal-text (lispm-edits--proposal "s1")) "one\ndethree\n"))
      ;; Stopped before it was done: nothing remains.
      (lispm-abort agent)
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should-not (lispm-edits--proposal "s1"))
      (should-not (lispm-test--edit-overlays buffer))
      (should (equal (lispm-test--file project "a.txt") "one\ntwo\nthree\n")))))

(provide 'lispm-chat-edits-test)
;;; lispm-chat-edits-test.el ends here
