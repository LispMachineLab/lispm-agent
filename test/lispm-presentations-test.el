;;; lispm-presentations-test.el --- Tests for presentations and the inspector  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for presentations and the inspector.

;;; Code:

(require 'lispm-test-helpers)

(ert-deftest lispm-test-presentations ()
  "Text names objects one acts on: files at a line, buffers, agents, symbols.
Tools take the places and buffers agents name as org links."
  (lispm-test-env
    (lispm-test--write (expand-file-name "lisp/a.el" project) "(defun a ())\n(defun b ())\n")
    (let* ((default-directory project)
           (agent (lispm-start))
           (a (expand-file-name "lisp/a.el" project))
           (text (lispm-present-text
                  "See lisp/a.el:2, [[file:lisp/a.el::1][a]], [[buffer:*scratch*]] and assistant@project; not.this, nofile.el:3."
                  project)))
      (should (equal (lispm-test--object text "lisp/a.el:2") (list 'file a 2)))
      (should (= (length (substring-no-properties text (string-search "lisp/a.el:2" text)
                                                  (next-single-property-change
                                                   (string-search "lisp/a.el:2" text) 'lispm-object text)))
                 (length "lisp/a.el:2")))
      (should (equal (lispm-test--object text "[[file:") (list 'file a 1)))
      (should (equal (lispm-test--object text "[[buffer:") '(buffer "*scratch*")))
      (should (equal (lispm-test--object text "assistant@project") '(agent "assistant@project")))
      (should-not (lispm-test--object text "not.this"))
      (should-not (lispm-test--object text "nofile.el"))
      (should (equal (get-text-property 0 'lispm-object (lispm-present-code "car")) '(symbol car)))
      (should (equal (get-text-property 0 'lispm-object (lispm-present-code "lisp/a.el:2" project))
                     (list 'file a 2)))
      ;; Acting on a place visits the file there.
      (save-window-excursion
        (lispm-act (list 'file a 2))
        (should (equal (buffer-file-name) a))
        (should (= (line-number-at-pos) 2)))
      ;; Tools resolve the references agents pass each other.
      (should (equal (lispm-tools-reference "[[file:lisp/a.el::2][a]]") '("lisp/a.el" . 2)))
      (should (equal (lispm-tools-reference "lisp/a.el") '("lisp/a.el")))
      (should (string-prefix-p "     2\t(defun b ())"
                               (car (lispm-test--call agent "read_file" '((path . "[[file:lisp/a.el::2]]"))))))
      (should (string-match-p "lisp-interaction-mode\\|fundamental-mode\\|point at"
                              (car (lispm-test--call agent "read_buffer" '((buffer . "[[buffer:*scratch*]]"))))))
      ;; A write outside the root asks, a link naming it or not.
      (setf (lispm-agent-policy agent) '((write . auto)))
      (should (eq (lispm-tool-action agent (lispm-get-tool "write_file")
                                     '((path . "[[file:/tmp/lispm-elsewhere.txt]]") (content . "x")))
                  'ask)))))

(ert-deftest lispm-test-chat-presentations ()
  "The chat shows objects: RET or a click on one acts on it."
  (lispm-test-env
    (with-temp-file (expand-file-name "a.txt" project) (insert "one\ntwo\n"))
    (let* ((agent (lispm-start 'assistant project))
           (chat (lispm-chat agent)))
      (setq lispm-test--scripts
            `((,(lispm-agent-name agent)
               ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "read_file" '((path . "a.txt"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Look at a.txt:2, `car` and `a.txt`.")))))
      (lispm-test--chat-type chat "Read a.txt")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (let ((a (expand-file-name "a.txt" project)))
        (lispm-chat-redraw chat)
        (with-current-buffer chat
          (goto-char (point-min))
          (search-forward "Read(a.txt)")
          (should (equal (lispm-object-at (- (point) 3)) (list 'file a nil)))
          (should (equal (lispm-object-at (- (point) 9)) '(tool "read_file")))
          (beginning-of-line)
          (should (equal (lispm-object-at) (list 'call (symbol-name (lispm-agent-name agent)) "t1")))
          (search-forward "car")
          (should (equal (lispm-object-at (1- (point))) '(symbol car)))
          ;; Code naming a file is the file, shown whole.
          (should (string-search "Look at a.txt:2, car and a.txt." (buffer-string)))
          (search-forward "a.txt")
          (should (equal (lispm-object-at (1- (point))) (list 'file a nil)))
          (goto-char (point-min))
          (search-forward "a.txt:2")
          (goto-char (match-beginning 0))
          (should (equal (lispm-object-at) (list 'file a 2)))
          (save-window-excursion
            (lispm-chat-return)
            (should (equal (buffer-file-name) a))
            (should (= (line-number-at-pos) 2))))))))

(ert-deftest lispm-test-chat-buffer-link-activation ()
  "RET and a click on a rendered buffer link select the other chat."
  (lispm-test-env
    (let* ((agent (lispm-start 'assistant project))
           (chat (lispm-chat agent))
           (other (lispm-start 'assistant project))
           (target (lispm-chat other))
           (link (format "[[buffer:%s][Other session]]" (buffer-name target))))
      (setq lispm-test--scripts
            `((,(lispm-agent-name agent)
               ,(lispm-test--msg "end_turn" (lispm-test--text link)))))
      (lispm-test--chat-type chat "Show the other session")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (lispm-chat-redraw chat)
      (save-window-excursion
        (pop-to-buffer chat)
        (goto-char (point-min))
        (search-forward link)
        (search-backward "Other session")
        (let* ((position (point))
               (map (get-text-property position 'keymap)))
          (should (equal (lispm-object-at position) (list 'buffer (buffer-name target))))
          (goto-char position)
          (lispm-chat-return)
          (should (eq (window-buffer (selected-window)) target))
          (should-not (eq (window-buffer (selected-window)) (lispm-agent-buffer other)))
          (pop-to-buffer chat)
          (should (eq (keymap-lookup map "<follow-link>") 'mouse-face))
          (funcall (keymap-lookup map "<mouse-2>")
                   (list 'mouse-2 (list (selected-window) position '(0 . 0) 0)))
          (should (eq (window-buffer (selected-window)) target))
          (should-not (eq (window-buffer (selected-window)) (lispm-agent-buffer other))))))))

(ert-deftest lispm-test-chat-subagent-and-place-links ()
  "Retired subagent headers, file line ranges/lists, suffix paths and Markdown links are clickable."
  (lispm-test-env
    (let ((wire (expand-file-name "crates/core/src/message/payload/wire.rs" project))
          (link-stage (expand-file-name "crates/core/src/swarm/callback/link_stage.rs" project))
          (inbound (expand-file-name "crates/core/src/swarm/callback/inbound.rs" project))
          (reassembly (expand-file-name "crates/core/src/swarm/callback/inbound/reassembly.rs" project))
          (executor (expand-file-name "crates/tui/src/executor.rs" project)))
      (dolist (f (list wire link-stage inbound reassembly executor))
        (lispm-test--write f "line1\nline2\nline3\n"))
      (clrhash lispm-present--project-cache)
      (let* ((boss (lispm-start 'assistant project))
             (chat (lispm-chat boss))
             (reply-body
              (concat "## 独立审查结论\n\n"
                      "- **解压界限**：`crates/core/src/message/payload/wire.rs:499–539` 使用固定上限。\n"
                      "- **内存计费**：`link_stage.rs:77–99,135,169` 将解压长度传递；`inbound.rs:310` 申请容量。\n"
                      "- **分片预留**：`inbound/reassembly.rs:188–195` 检查长度。\n"
                      "位置： [crates/tui/src/executor.rs:79](https://github.com/RingsNetwork/rings/blob/8fcfac36864ba0ef1424b8fd9a6825c54cdcd8d3/crates/tui/src/executor.rs#L79)\n"
                      "  [查看 GitHub 评论](https://github.com/RingsNetwork/rings/pull/1285#issuecomment-6972925951)")))
        (setq lispm-test--scripts
              `((assistant@project
                 ,(lispm-test--msg "tool_use"
                                   (lispm-test--tool "t1" "ask_agent"
                                                     '((agent . "assistant")
                                                       (request . "Review PR"))))
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Waiting for helper."))
                 ,(lispm-test--msg "end_turn" (lispm-test--text reply-body)))
                (assistant@project<2>
                 ,(lispm-test--msg "end_turn" (lispm-test--text reply-body)))))
        (lispm-test--chat-type chat "Run review")
        (should (lispm-test--wait (lambda ()
                                    (and (funcall (lispm-test--idle-p boss))
                                         (null (lispm-get-agent "assistant@project<2>" t))))))
        (lispm-chat-redraw chat)
        (with-current-buffer chat
          ;; 1. `[from assistant@project<2>]' is clickable even after retirement and jumps to subagent.
          (goto-char (point-min))
          (search-forward "[from assistant@project<2>]")
          (let ((pos (match-beginning 0)))
            (should (equal (lispm-object-at pos) '(agent "assistant@project<2>")))
            (save-window-excursion
              (pop-to-buffer chat)
              (goto-char pos)
              (lispm-chat-return)
              (should (eq (window-buffer (selected-window))
                          (lispm-chat (lispm-get-agent "assistant@project<2>"))))))
          ;; 2. Line ranges and comma-separated line lists on suffix/basename paths.
          (goto-char (point-min))
          (search-forward "crates/core/src/message/payload/wire.rs:499–539")
          (should (equal (lispm-object-at (match-beginning 0)) (list 'file wire 499)))
          (search-forward "link_stage.rs:77–99,135,169")
          (should (equal (lispm-object-at (match-beginning 0)) (list 'file link-stage 77)))
          (save-excursion
            (goto-char (match-beginning 0))
            (search-forward "135")
            (should (equal (lispm-object-at (match-beginning 0)) (list 'file link-stage 135)))
            (search-forward "169")
            (should (equal (lispm-object-at (match-beginning 0)) (list 'file link-stage 169))))
          (search-forward "inbound.rs:310")
          (should (equal (lispm-object-at (match-beginning 0)) (list 'file inbound 310)))
          (search-forward "inbound/reassembly.rs:188–195")
          (should (equal (lispm-object-at (match-beginning 0)) (list 'file reassembly 188)))
          ;; 3. Markdown link [crates/tui/src/executor.rs:79](https://github.com/...#L79).
          (search-forward "[crates/tui/src/executor.rs:79]")
          (should (equal (lispm-object-at (match-beginning 0)) (list 'file executor 79)))
          ;; 4. Markdown URL link opens in lispm-browser on click/RET and in default browser on Command-click.
          (search-forward "[查看 GitHub 评论]")
          (let* ((pos (match-beginning 0))
                 (url "https://github.com/RingsNetwork/rings/pull/1285#issuecomment-6972925951")
                 (map (get-text-property pos 'keymap))
                 (opened nil))
            (should (equal (lispm-object-at pos) (list 'url url)))
            (cl-letf (((symbol-function 'lispm-browser-available-p) (lambda () t))
                      ((symbol-function 'lispm-browser-open-url)
                       (lambda (u &optional _) (push (cons 'lispm-browser u) opened)))
                      ((symbol-function 'browse-url-default-browser)
                       (lambda (u &rest _) (push (cons 'default-browser u) opened))))
              (save-window-excursion
                (pop-to-buffer chat)
                (funcall (keymap-lookup map "<mouse-1>")
                         (list 'mouse-1 (list (selected-window) pos '(0 . 0) 0)))
                (funcall (keymap-lookup map "M-<mouse-1>")
                         (list 'M-mouse-1 (list (selected-window) pos '(0 . 0) 0)))
                (funcall (keymap-lookup map "s-<mouse-1>")
                         (list 's-mouse-1 (list (selected-window) pos '(0 . 0) 0))))
              (should (equal (nreverse opened)
                             (list (cons 'lispm-browser url)
                                   (cons 'default-browser url)
                                   (cons 'default-browser url)))))))))))

(ert-deftest lispm-test-ground ()
  "Code in replies is checked against this Emacs, as PceEmacs checks a
Prolog program: symbols nothing defines, calls with the wrong number of
arguments and files that are not there are found; what is there, words
Emacs knows and names the reply defines pass."
  (lispm-test-env
    (lispm-test--write (expand-file-name "lisp/a.el" project) "(defun a ())\n")
    ;; Made up, in a namespace this Emacs has.
    (should (equal (lispm-ground-check "lispm-test-made-up-zz") '(undefined "lispm-test-made-up-zz")))
    (should (equal (lispm-ground-check "#'lispm-test-made-up-zz") '(undefined "lispm-test-made-up-zz")))
    (should (equal (lispm-ground-check "(lispm-test-made-up-zz 1)") '(undefined "lispm-test-made-up-zz")))
    ;; Checking reads no made-up name into this Emacs.
    (should-not (intern-soft "lispm-test-made-up-zz"))
    ;; The namespace of cl-lib is cl-.
    (should (equal (lispm-ground-check "cl-test-made-up-zz") '(undefined "cl-test-made-up-zz")))
    ;; Defined, a word Emacs knows, no library's namespace, or defined by the
    ;; reply, with the names made from it.
    (should-not (lispm-ground-check "lispm-ground-check"))
    (should-not (lispm-ground-check "help-echo"))
    (dolist (word '("zzq-branch-name" "text-align" "font-size" "justify-content" "make-test" "emacs-plus"))
      (should-not (lispm-ground-check word)))
    (let ((defined (lispm-ground-definitions
                    "```\n(define-minor-mode lispm-test-made-up-zz\n  \"Doc.\")\n```")))
      (should-not (lispm-ground-check "lispm-test-made-up-zz" nil defined))
      (should-not (lispm-ground-check "lispm-test-made-up-zz-hook" nil defined)))
    ;; Not taken for symbols whatever the case of the buffer.
    (let ((case-fold-search t))
      (should-not (lispm-ground-check "Lispm-Test-Made-Up-Zz")))
    ;; A library on the load path, once it is there.
    (lispm-test--write (expand-file-name "lib/lispm-test-lib-zz.el" project) ";; Nothing.\n")
    (should (lispm-ground-check "lispm-test-lib-zz"))
    (let ((load-path (cons (expand-file-name "lib" project) load-path)))
      (should-not (lispm-ground-check "lispm-test-lib-zz")))
    ;; Calls: of a name some code mentions but nothing defines.
    (intern "lispm-test-mentioned-zz")
    (should-not (lispm-ground-check "lispm-test-mentioned-zz"))
    (should (equal (lispm-ground-check "(lispm-test-mentioned-zz)") '(undefined "lispm-test-mentioned-zz")))
    (should (equal (lispm-ground-check "(car x y)") '(arity car 2 (1 . 1))))
    (should (equal (lispm-ground-check "(message)") '(arity message 0 (1 . many))))
    (should-not (lispm-ground-check "(car x)"))
    (should-not (lispm-ground-check "(when a b c)"))
    (should-not (lispm-ground-check "(car x"))
    ;; Files, relative to the root.
    (should-not (lispm-ground-check "lisp/a.el:1" project))
    (should (equal (lispm-ground-check "lisp/b.el" project)
                   (list 'missing (expand-file-name "lisp/b.el" project))))
    (should (equal (lispm-ground-check "./b.txt" project)
                   (list 'missing (expand-file-name "b.txt" project))))
    ;; Not paths: a branch, a URL's path, a domain, a URL, a wildcard.
    (dolist (code '("origin/main" "/api/v1/users" "lispm.ai/install.sh" "https://lispm.ai/x.sh" "lisp/*.el"))
      (should-not (lispm-ground-check code project)))
    ;; Said in words, and shown on the code.
    (should (equal (lispm-ground-describe '(arity car 2 (1 . 1))) "car takes 1 argument; 2 given here"))
    (should (equal (lispm-ground-describe '(arity format 0 (1 . many)))
                   "format takes at least 1 argument; 0 given here"))
    (should (equal (lispm-ground-describe '(arity substring 4 (1 . 3)))
                   "substring takes 1 to 3 arguments; 4 given here"))
    (let ((shown (lispm-present-code "(car x y)")))
      (should (equal (get-text-property 0 'lispm-object shown) '(symbol car)))
      (should (equal (get-text-property 0 'lispm-ground shown) '(arity car 2 (1 . 1))))
      (should (memq 'lispm-ungrounded (ensure-list (get-text-property 0 'face shown))))
      (should (string-search "2 given here" (get-text-property 0 'help-echo shown))))
    (should (equal (get-text-property 0 'lispm-object (lispm-present-code "'car")) '(symbol car)))
    (let ((lispm-ground-code nil))
      (should-not (get-text-property 0 'lispm-ground (lispm-present-code "lispm-test-made-up-zz"))))))

(ert-deftest lispm-test-chat-ground ()
  "The chat marks code in replies that names what this Emacs lacks, but
not what the reply defines itself."
  (lispm-test-env
    (let* ((agent (lispm-start 'assistant project))
           (chat (lispm-chat agent)))
      (setq lispm-test--scripts
            `((,(lispm-agent-name agent)
               ,(lispm-test--msg "end_turn"
                                 (lispm-test--text
                                  (concat "Call `lispm-test-made-up-zz`, `(car 1 2)` and `lispm-test-defined-zz`:\n"
                                          "```\n(defun lispm-test-defined-zz () t)\n```"))))))
      (lispm-test--chat-type chat "Which?")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (lispm-chat-redraw chat)
      (with-current-buffer chat
        ;; The code is shown whole, without its backquotes.
        (should (string-search "Call lispm-test-made-up-zz, (car 1 2) and lispm-test-defined-zz:"
                               (buffer-string)))
        (goto-char (point-min))
        (search-forward "lispm-test-made-up-zz")
        (should (equal (get-text-property (1- (point)) 'lispm-ground) '(undefined "lispm-test-made-up-zz")))
        (search-forward "(car 1 2)")
        (should (equal (get-text-property (1- (point)) 'lispm-ground) '(arity car 2 (1 . 1))))
        (search-forward "lispm-test-defined-zz")
        (should-not (get-text-property (1- (point)) 'lispm-ground)))
      ;; Turned off, the chat drawn shows none.
      (let ((saved-buf (window-buffer (selected-window))))
        (unwind-protect
            (progn (set-window-buffer (selected-window) chat)
                   (customize-set-variable 'lispm-ground-code nil)
                   (with-current-buffer chat
                     (should-not (text-property-not-all (point-min) (point-max) 'lispm-ground nil))))
          (when (buffer-live-p saved-buf)
            (set-window-buffer (selected-window) saved-buf))
          (customize-set-variable 'lispm-ground-code t))))))

(ert-deftest lispm-test-inspector ()
  "The inspector shows an agent whole, for the user and for agents."
  (lispm-test-env
    (lispm-test-with-blocking-delegation
      (lispm-defrole reviewer "Reviews changes.")
      (let* ((default-directory project)
             (boss (lispm-start)))
        (setq lispm-test--scripts
              `((assistant@project ,(lispm-test--msg "tool_use"
                                                     (lispm-test--tool "t1" "lispm_test_delegate"
                                                                       '((agent . "reviewer")
                                                                         (request . "Looks good?")))))
                (reviewer@project hang)))
        (lispm-tell boss "get a review")
        (should (lispm-test--wait (lambda () (lispm-get-agent "reviewer@project" t))))
        (let ((reviewer (lispm-get-agent "reviewer@project")))
          (should (lispm-test--wait (lambda () (eq (lispm-agent-state reviewer) 'requesting))))
          (let ((text (lispm-inspect-text boss)))
            (should (string-match-p "^# Pending calls\nlispm_test_delegate reviewer  run$" text))
            (should (string-match-p "^waits on +reviewer@project$" text))
            (should (string-match-p "^policy +read auto, " text)))
          ;; Agents inspect each other with a tool.
          (let ((result (lispm-test--call boss "inspect_agent" '((agent . "reviewer@project")))))
            (should-not (cdr result))
            (should (string-match-p "^waited on by +assistant@project$" (car result)))
            (should (string-match-p "^ceiling +read auto" (car result)))
            (should (string-match-p "^handling +\\[from assistant@project\\] Looks good\\?$" (car result))))
          ;; In the inspector, the agents named are objects too.
          (with-current-buffer (lispm-inspect boss)
            (goto-char (point-min))
            (search-forward "waits on")
            (search-forward "reviewer@project")
            (should (equal (lispm-object-at (1- (point))) '(agent "reviewer@project")))
            (goto-char (1- (point)))
            (lispm-act-at-point)
            (should (equal (buffer-name) "*lispm inspect reviewer@project*")))
          (lispm-abort boss))))))

(ert-deftest lispm-test-return-value ()
  "A helper returns a value with its asynchronous reply, serialized as JSON."
  (lispm-test-env
    (lispm-defrole reviewer "Reviews changes.")
    (let* ((default-directory project)
           (boss (lispm-start)))
      (setq lispm-test--scripts
            `((assistant@project ,(lispm-test--msg "tool_use"
                                                   (lispm-test--tool "t1" "ask_agent"
                                                                     '((agent . "reviewer")
                                                                       (request . "Where is b?"))))
                                 ,(lispm-test--msg "end_turn" (lispm-test--text "Review requested."))
                                 ,(lispm-test--msg "end_turn" (lispm-test--text "Thanks.")))
              (reviewer@project ,(lispm-test--msg "tool_use"
                                                  (lispm-test--tool "r1" "return_value"
                                                                    '((value . ["[[file:a.el::3]]"]))))
                                ,(lispm-test--msg "end_turn" (lispm-test--text "Found one.")))))
      (lispm-tell boss "find b")
      (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p boss))
                                                (= (length lispm-test--requests) 5)))))
      (should (string-match-p (regexp-quote "reviewer@project replied:\nFound one.\n\nValue:\n[\"[[file:a.el::3]]\"]")
                              (lispm-test--transcript boss)))
      ;; Nobody waits for the reply of a turn the user started.
      (should (string-match-p "Nobody waits"
                              (car (lispm-test--call boss "return_value" '((value . 1)))))))))

(ert-deftest lispm-test-chat-box-wrap ()
  "Narrow boxes wrap whole lines, keeping indentation, diff markers and faces."
  (let* ((width 24)
         (text "  alpha beta gamma delta epsilon zeta eta theta")
         (box (lispm-chat-box (list nil text) width))
         (lines (split-string box "\n" t))
         (body (butlast (cdr lines))))
    (should (> (length body) 2))
    (should-not (string-search "…" box))
    (dolist (line lines) (should (= (string-width line) width)))
    (dolist (line body) (should (string-prefix-p "│   " line)))
    (should (equal (split-string (mapconcat (lambda (line) (substring line 4 -2)) body " "))
                   (split-string text)))
    (should (string-match-p "│   alpha beta gamma +│" box)))
  ;; No spaces to break at, and characters wider than one column.
  (dolist (marker '("+" "-" " " "@@"))
    (let* ((text (concat "  " (propertize (concat marker (make-string 35 ?界))
                                        'face 'lispm-chat-added)))
           (box (lispm-chat-box (list text) 23))
           (lines (split-string box "\n" t))
           (body (butlast (cdr lines))))
      (should (> (length body) 3))
      (should-not (string-search "…" box))
      (dolist (line lines) (should (= (string-width line) 23)))
      (dolist (line body)
        (should (string-prefix-p (concat "│   " marker) line))
        (should (eq (get-text-property 4 'face line) 'lispm-chat-added))
        (should (eq (get-text-property (+ 4 (length marker)) 'face line) 'lispm-chat-added)))
      (should (equal (mapconcat (lambda (line) (string-trim-right (substring line (+ 4 (length marker)) -2)))
                                body "")
                     (make-string 35 ?界)))))
  ;; Lines that fit, including empty lines, keep their original layout.
  (should (equal (lispm-chat-box '("  ok" nil "") 10)
                 "╭────────╮\n│   ok   │\n│        │\n╰────────╯\n")))

(ert-deftest lispm-test-chat-approval-wrap ()
  "Commands and diffs awaiting approval remain whole in a narrow chat."
  (lispm-test-env
    (cl-letf (((symbol-function 'lispm-chat-width) (lambda () 58)))
      (let* ((agent (lispm-defagent tester "Test agent." :root project))
             (chat (lispm-chat agent))
             (long (make-string 120 ?x))
             (command (concat "printf first\nvalue=" long "\nprintf last")))
        (lispm-test--write (expand-file-name "a.txt" project) "old\n")
        (setq lispm-test--scripts
              `((tester
                 ,(lispm-test--msg "tool_use"
                                   (lispm-test--tool "t1" "run_shell" `((why . "w") (command . ,command))))
                 ,(lispm-test--msg "tool_use"
                                   (lispm-test--tool "t2" "edit_file"
                                                     `((why . "w") (path . "a.txt")
                                                       (old_text . "old") (new_text . ,long))))
                 ,(lispm-test--msg "end_turn" (lispm-test--text "ok")))))
        (lispm-test--chat-type chat "go")
        (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting))))
        (let* ((text (lispm-test--chat-text chat))
               (lines (seq-filter (lambda (line) (string-prefix-p "│   " line))
                                  (split-string text "\n")))
               (shown (mapconcat (lambda (line) (string-trim-right (substring line 4 -2))) lines "")))
          ;; The separate tool summary and waiting status have ellipses.
          (should-not (string-match-p "^│.*…" text))
          (should (string-match-p "^│   printf first +│$" text))
          (should (string-match-p "^│   printf last +│$" text))
          (should (string-search (string-replace "\n" "" command) shown))
          (should (string-search "C-c C-y reviews the whole call in the transcript" text)))
        (lispm-test--chat-key chat "M-1")
        (should (lispm-test--wait (lispm-test--previewed agent)))
        (let* ((text (lispm-test--chat-text chat))
               (added (seq-filter (lambda (line) (string-prefix-p "│   +" line))
                                  (split-string text "\n"))))
          (should (equal (car (lispm-waiting-calls agent)) "t2"))
          (should-not (string-match-p "^│.*…" text))
          (should (> (length added) 2))
          (should (equal (mapconcat (lambda (line) (string-trim-right (substring line 5 -2))) added "") long))
          (should (string-search "C-c C-y reviews the whole call in the transcript" text)))
        (lispm-test--chat-key chat "M-1")
        (should (lispm-test--wait (lispm-test--idle-p agent)))
        (should (equal (lispm-test--file project "a.txt") (concat long "\n")))))))

(ert-deftest lispm-test-chat-review ()
  "C-c C-y reviews and approves the waiting call in its org transcript."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent))
           (transcript (lispm-agent-buffer agent)))
      (setq lispm-test--scripts
            `((tester
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "t1" "write_file"
                                                   '((why . "w") (path . "a.txt") (content . "written\n"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "ok")))))
      (lispm-test--chat-type chat "go")
      (should (lispm-test--wait (lispm-test--previewed agent)))
      (save-window-excursion
        (pop-to-buffer chat)
        (cl-letf (((symbol-function 'read-multiple-choice)
                   (lambda (&rest _)
                     (should (eq (current-buffer) transcript))
                     (should (derived-mode-p 'org-mode))
                     (should (equal (org-entry-get nil "TOOL_ID") "t1"))
                     (should-not (org-invisible-p (line-end-position)))
                     '(?y "yes" "Run this call"))))
          (lispm-test--chat-key chat "C-c C-y"))
        (should (eq (window-buffer (selected-window)) transcript))
        (should (lispm-test--wait (lispm-test--idle-p agent)))
        (with-selected-window (selected-window)
          (should (eq (current-buffer) transcript))
          (should (derived-mode-p 'org-mode))
          (should (equal (org-entry-get nil "TOOL_ID") "t1"))))
      (should (equal (lispm-test--file project "a.txt") "written\n")))))

(ert-deftest lispm-test-chat-review-empty ()
  "Reviewing with no call awaiting approval reports a user error."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent)))
      (with-current-buffer chat
        (should-error (lispm-chat-review) :type 'user-error)))))

(ert-deftest lispm-test-chat-approval-answers ()
  "2 approves a command for good, 3 denies with what to do instead."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent)))
      (setq lispm-test--scripts
            `((tester
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "t1" "run_shell" '((why . "w") (command . "touch one && echo one"))))
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "t2" "write_file"
                                                   '((why . "w") (path . "b.txt") (content . "b\n"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "ok")))))
      (lispm-test--chat-type chat "go")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting))))
      (should (string-match-p "│ Bash command +│\n│ +│\n│   touch one && echo one" (lispm-test--chat-text chat)))
      (should (string-match-p "2\\. Yes, and don't ask again for this exact command"
                              (lispm-test--chat-text chat)))
      (lispm-test--chat-key chat "M-2")
      ;; This command, not every command.
      (should (equal (lispm-agent-allowed agent) '(("run_shell" (command . "touch one && echo one")))))
      (should (lispm-test--wait (lambda () (and (eq (lispm-agent-state agent) 'waiting)
                                                (equal (car (lispm-waiting-calls agent)) "t2")))))
      (should (string-match-p "Do you want to write b\\.txt\\?" (lispm-test--chat-text chat)))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "use the scratch buffer")))
        (lispm-test--chat-key chat "M-3"))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should-not (file-exists-p (expand-file-name "b.txt" project)))
      (let ((text (lispm-test--chat-text chat)))
        (should (string-match-p "  ▸ Bash(touch one && echo one)\n  ⎿  one" text))
        (should (file-exists-p (expand-file-name "one" project)))
        (should (string-match-p "  ▸ Denied · Write(b\\.txt)\n  ⎿  The user denied this call\\. Their reason: use the scratch buffer"
                                text)))
      ;; A standing agent outlives its chat.
      (kill-buffer chat)
      (should (lispm-get-agent 'tester t)))))

(ert-deftest lispm-test-chat-eval-writes-note ()
  "An eval_elisp call whose code changes buffers or files says so in its
approval box and in the transcript's preview; one that computes does not."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent))
           (code (concat "(with-current-buffer (find-file-noselect \"lisp/x.el\")\n"
                         "  (erase-buffer) (insert \"new\") (save-buffer))")))
      (setq lispm-test--scripts
            `((tester
               ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "eval_elisp" `((why . "w") (code . ,code))))
               ,(lispm-test--msg "tool_use" (lispm-test--tool "t2" "eval_elisp" '((why . "w") (code . "(+ 1 2)"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "ok")))))
      (lispm-test--chat-type chat "go")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting))))
      (let ((text (lispm-test--chat-text chat)))
        (should (string-match-p "│ Evaluate Emacs Lisp +│\n│ +│\n│   (with-current-buffer" text))
        (should (string-match-p "This code changes buffers or files" text))
        (should (string-match-p "Do you want to evaluate this\\?" text)))
      (should (string-match-p "\\*\\*\\* Preview\n#\\+begin_src diff\nThis code changes buffers or files; it shows no diff, as the edit tools would\\. It names lisp/x\\.el\\."
                              (lispm-test--transcript agent)))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "use edit_file")))
        (lispm-test--chat-key chat "M-3"))
      (should (lispm-test--wait (lambda () (and (eq (lispm-agent-state agent) 'waiting)
                                                (equal (car (lispm-waiting-calls agent)) "t2")))))
      (let ((text (lispm-test--chat-text chat)))
        (should (string-match-p "│   (\\+ 1 2)" text))
        (should-not (string-match-p "This code changes buffers or files\\|\\*\\*\\* Preview" text)))
      (should-not (string-match-p "\\*\\*\\* Preview\n#\\+begin_src diff\n#\\+end_src" (lispm-test--transcript agent)))
      (lispm-test--chat-key chat "M-1")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should-not (file-exists-p (expand-file-name "lisp/x.el" project)))
      (should (string-match-p "  ▸ Denied · Eval(.*)\n  ⎿  The user denied this call\\. Their reason: use edit_file"
                              (lispm-test--chat-text chat)))
      (should (string-match-p "=> 3" (lispm-test--chat-text chat))))))

(ert-deftest lispm-test-chat-busy ()
  "While the agent works the chat shows it, queues what you send, and interrupts."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent)))
      (setq lispm-test--scripts '((tester hang)))
      (lispm-test--chat-type chat "first")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'requesting))))
      (lispm-test--chat-type chat "second")
      (let ((text (lispm-test--chat-text chat)))
        (should (string-match-p "Thinking… ([0-9]+s · C-c C-c to interrupt)" text))
        (should (string-match-p "^λ >> second\n  ⎿  queued" text)))
      (with-current-buffer chat (lispm-chat-interrupt))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (let ((text (lispm-test--chat-text chat)))
        (should-not (string-match-p "Thinking…" text))
        (should (string-match-p "Aborted by the user" text))))))

(ert-deftest lispm-test-chat-line-numbers ()
  "The welcome box and rules fit beside line numbers, and follow the room left."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent))
           (window (selected-window)))
      (cl-flet ((room ()
                  ;; The columns text can use: the body less the line numbers.
                  (with-selected-window window
                    (- (window-body-width window)
                       (ceiling (line-number-display-width 'columns)))))
                (widest ()
                  ;; The widest line drawn above the prompt.
                  (with-current-buffer chat
                    (apply #'max (mapcar #'string-width
                                         (split-string (buffer-substring-no-properties
                                                        (point-min) lispm-chat-prompt-start)
                                                       "\n"))))))
        (save-window-excursion
          (set-window-buffer window chat)
          ;; Margins narrow the body as a smaller window would.  Splitting
          ;; the window would too, but batch Emacs aborts when asked for the
          ;; line numbers of a window just split.
          (set-window-margins window 20 0)
          (with-current-buffer chat (display-line-numbers-mode 1))
          (should (> (with-selected-window window (line-number-display-width)) 0))
          (lispm-chat-redraw chat)
          (should (<= (widest) (room)))
          ;; A window that changes size is drawn at its new width.  Batch
          ;; Emacs does not run `window-size-change-functions', so this
          ;; calls the chat's own as they would.
          (let ((wide (widest)))
            (set-window-margins window 30 0)
            (lispm-chat--resized window)
            (should (lispm-test--wait (lambda () (< (widest) wide))))
            (should (<= (widest) (room))))
          ;; Line numbers turned off leave more room, drawn on.
          (let ((narrow (widest)))
            (with-current-buffer chat (display-line-numbers-mode -1))
            (should (lispm-test--wait (lambda () (> (widest) narrow))))
            (should (<= (widest) (room)))))))))

(ert-deftest lispm-test-chat-beginning-of-line-and-kill-line ()
  "C-a, C-e, and C-k respect the prompt and footer even under `visual-line-mode'."
  (lispm-test-env
    (let ((default-directory project))
      (save-window-excursion
        (switch-to-buffer (lispm))
        (should (bound-and-true-p visual-line-mode))
        (should (eq (key-binding (kbd "C-a")) #'lispm-chat-beginning-of-line))
        (should (eq (key-binding (kbd "C-e")) #'lispm-chat-end-of-line))
        (should (eq (key-binding (kbd "C-k")) #'lispm-chat-kill-line))
        (should (eq (get-text-property lispm-chat-prompt-start 'field)
                    'lispm-chat-prompt))
        ;; Single-line input: C-a stops after `λ >> ', C-e goes to end, and C-k kills input text.
        (let ((kill-ring nil))
          (goto-char (point-max))
          (insert "hello world")
          (execute-kbd-macro (kbd "C-a"))
          (should (= (point) lispm-chat-input-start))
          (execute-kbd-macro (kbd "C-e"))
          (should (= (point) (point-max)))
          (execute-kbd-macro (kbd "C-a"))
          (should (= (point) lispm-chat-input-start))
          (execute-kbd-macro (kbd "C-k"))
          (should (equal (lispm-chat--input) ""))
          (should (equal (car kill-ring) "hello world")))
        ;; Even if point somehow sits inside `λ >> ', C-a and C-k recover to input.
        (let ((kill-ring nil))
          (lispm-chat-set-input "secret command")
          (goto-char lispm-chat-prompt-start)
          (execute-kbd-macro (kbd "C-a"))
          (should (= (point) lispm-chat-input-start))
          (goto-char lispm-chat-prompt-start)
          (execute-kbd-macro (kbd "C-k"))
          (should (equal (lispm-chat--input) ""))
          (should (equal (car kill-ring) "secret command")))
        ;; Multi-line input: C-a/C-k on second line stays on second line.
        (let ((kill-ring nil))
          (lispm-chat-set-input "first\nsecond")
          (goto-char (point-max))
          (execute-kbd-macro (kbd "C-a"))
          (should (looking-at-p "second"))
          (execute-kbd-macro (kbd "C-k"))
          (should (equal (lispm-chat--input) "first\n"))
          (should (equal (car kill-ring) "second")))))))

(ert-deftest lispm-test-chat-commands ()
  "M-x lispm opens a chat; /clear starts over; the org interface remains."
  (lispm-test-env
    (let ((default-directory project))
      (with-current-buffer (lispm)
        (should (eq major-mode 'lispm-chat-mode))
        (let* ((agent lispm-chat-agent)
               (old-chat (current-buffer))
               (new-chat (lispm-chat-command agent "/clear")))
          (should-not (buffer-live-p old-chat))
          (should-not (lispm-get-agent (lispm-agent-name agent) t))
          (with-current-buffer new-chat
            (should (eq major-mode 'lispm-chat-mode))
            (should-not (eq lispm-chat-agent agent)))))
      (let ((lispm-interface 'org))
        (with-current-buffer (lispm)
          (should (bound-and-true-p lispm-session-mode)))))))

(ert-deftest lispm-test-chat-command-menu ()
  "A / shows the commands under the input as their name is written, the
first chosen; C-n and C-p choose, TAB completes, RET runs the one chosen."
  (lispm-test-env
    (let ((default-directory project))
      (with-current-buffer (lispm)
        (let ((footer (lambda () (substring-no-properties (overlay-get lispm-chat--footer 'after-string))))
              (help nil))
          (should-not (lispm-chat--menu))
          (should (string-match-p "/ for commands" (funcall footer)))
          (lispm-chat-set-input "/")
          (should (= (length (lispm-chat--menu)) (length lispm-chat-commands)))
          (should (string-match-p "^❯ /help +List commands and keys\n  /clear " (funcall footer)))
          (should-not (string-match-p "/ for commands" (funcall footer)))
          ;; At most `lispm-chat-menu-lines' show, around the one chosen.
          (should (= (length (split-string (funcall footer) "^  ?/\\|^❯ /")) (1+ lispm-chat-menu-lines)))
          (execute-kbd-macro (kbd "C-n C-n"))
          (should (string-match-p "^❯ /compact " (funcall footer)))
          (execute-kbd-macro (kbd "C-p"))
          (should (string-match-p "^❯ /clear " (funcall footer)))
          ;; Writing chooses the first again; names starting so come first.
          (execute-kbd-macro (kbd "C-e c o"))
          (should (equal (mapcar #'car (lispm-chat--menu)) '("compact" "cost")))
          (should (string-match-p "^❯ /compact " (funcall footer)))
          (execute-kbd-macro (kbd "<down> TAB"))
          (should (equal (lispm-chat--input) "/cost "))
          (should-not (lispm-chat--menu))
          (should (string-match-p "/ for commands" (funcall footer)))
          ;; Elsewhere in a name too; a name that matches none shows no menu.
          (lispm-chat-set-input "/script")
          (should (equal (mapcar #'car (lispm-chat--menu)) '("transcript")))
          (lispm-chat-set-input "/zz")
          (should-not (lispm-chat--menu))
          ;; RET runs the command chosen.
          (cl-letf (((symbol-function 'lispm-chat-help) (lambda (&rest _) (setq help t))))
            (lispm-chat-set-input "/he")
            (execute-kbd-macro (kbd "RET")))
          (should help)
          (should (equal (lispm-chat--input) ""))
          (should (equal (car lispm-chat--history) "/help")))))))

(provide 'lispm-presentations-test)
;;; lispm-presentations-test.el ends here
