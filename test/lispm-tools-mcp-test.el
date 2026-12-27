;;; lispm-tools-mcp-test.el --- Tests for tools, MCP, images, and Emacs helpers  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for tools, MCP, images, and Emacs helpers.

;;; Code:

(require 'lispm-test-helpers)

;;;; Tools

(ert-deftest lispm-test-tool-schema-and-validation ()
  (let* ((tool (lispm-get-tool "edit_file"))
         (schema (lispm-tool-schema tool))
         (input-schema (alist-get 'input_schema schema)))
    (should (equal (alist-get 'name schema) "edit_file"))
    (should (equal (alist-get 'required input-schema) ["why" "path" "old_text" "new_text"]))
    (should (equal (mapcar #'car (alist-get 'properties input-schema))
                   '(why path old_text new_text replace_all expected_hash)))
    (should (equal (lispm-tools-arguments tool '((path . "a") (old_text . "x") (new_text . "y")
                                                  (replace_all . :false) (why . "w")))
                   '("a" "x" "y" nil nil)))
    (should-error (lispm-tools-arguments tool '((path . 3) (old_text . "x") (new_text . "y"))))
    (should-error (lispm-tools-arguments tool '((path . "a"))))
    ;; read tools take no rationale
    (should-not (assq 'why (alist-get 'properties (alist-get 'input_schema
                                                             (lispm-tool-schema (lispm-get-tool "read_file"))))))))

(ert-deftest lispm-test-builtin-tools ()
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project :policy '((write . auto))))
          (file (expand-file-name "a.txt" project)))
      (with-temp-file file (insert "one\ntwo\nthree\n"))
      (should (equal (lispm-test--call agent "read_file" '((path . "a.txt") (offset . 2) (limit . 1)))
                     '("     2\ttwo\n[... 1 more line; continue with offset 3]" . nil)))
      ;; Reads see unsaved buffer edits.
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-max))
        (insert "four\n"))
      (should (string-match-p "unsaved changes.*\n\\(?:.*\n\\)*.*four"
                              (car (lispm-test--call agent "read_file" '((path . "a.txt"))))))
      (with-current-buffer (find-file-noselect file) (save-buffer))
      ;; Edits are exact, unique, one undo step, and journaled.
      (should (cdr (lispm-test--call agent "edit_file" '((path . "a.txt") (old_text . "zzz") (new_text . "y")))))
      (should (string-match-p "occurs 2 times"
                              (car (lispm-test--call agent "edit_file" '((path . "a.txt") (old_text . "e\n")
                                                                         (new_text . "E\n"))))))
      (should (equal (lispm-test--call agent "edit_file" '((path . "a.txt") (old_text . "two") (new_text . "2")))
                     '("Replaced 1 occurrence in a.txt." . nil)))
      (should (equal (lispm-test--file project "a.txt") "one\n2\nthree\nfour\n"))
      (should (equal (plist-get (cdr (car (cdr (assq 0 (lispm-agent-journal agent))))) :text)
                     "one\ntwo\nthree\nfour\n"))
      (with-current-buffer (find-file-noselect file)
        (let ((last-command nil)) (undo))
        (should (equal (buffer-string) "one\ntwo\nthree\nfour\n")))
      ;; Previews are diffs; nothing changes yet.  Given a callback, the
      ;; diff is made in the background, the same; a call that makes no
      ;; diff says why at once.
      (let ((lispm-current-agent agent)
            (tool (lispm-get-tool "edit_file"))
            (edit '((path . "a.txt") (old_text . "three") (new_text . "3")))
            heard)
        (should (string-match-p "^-three\n\\+3" (lispm-tool-preview-text tool edit)))
        (should-not (lispm-tool-preview-text tool edit (lambda (preview) (push preview heard))))
        (should-not heard)
        (should (lispm-test--wait (lambda () heard)))
        (should (equal heard (list (lispm-tool-preview-text tool edit))))
        (lispm-tool-preview-text tool '((path . "a.txt") (old_text . "zzz") (new_text . "y"))
                                 (lambda (preview) (push preview heard)))
        (should (equal (car heard) "(no preview: old_text was not found; read the file again, it may have changed)")))
      (should (string-match-p "=> 3" (car (lispm-test--call agent "eval_elisp" '((code . "(+ 1 2)"))))))
      (should (string-match-p "Function car"
                              (car (lispm-test--call agent "describe_symbol" '((name . "car"))))))
      ;; Permission: writes outside the root ask even when writes are auto.
      (should (eq (lispm-tool-action agent (lispm-get-tool "write_file") '((path . "b.txt"))) 'auto))
      (should (eq (lispm-tool-action agent (lispm-get-tool "write_file") '((path . "/tmp/x"))) 'ask))
      (should (eq (lispm-tool-action agent (lispm-get-tool "run_shell") nil) 'ask)))))

(ert-deftest lispm-test-search-regexps ()
  "Regexps in ripgrep's syntax become Emacs regexps; globs match paths."
  (let ((case-fold-search nil))
    (pcase-dolist (`(,pattern ,emacs ,string ,match)
                   '(("foo(bar|baz)\\d{2}" "foo\\(bar\\|baz\\)[0-9]\\{2\\}" "foobaz12" t)
                     ("^\\s*\\(defun" "^[[:space:]]*(defun" "  (defun" t)
                     ("(?:ab)+c" "\\(?:ab\\)+c" "ababc" t)
                     ("[^a-z]+$" "[^a-z]+$" "ABC" t)
                     ("[\\d.]+" "[0-9.]+" "3.14" t)
                     ("[a\\]]" "[]a]" "]" t)
                     ("a\\|b{x}" "a|b{x}" "a|b{x}" t)
                     ("\\w+@\\w+" "[[:alnum:]_]+@[[:alnum:]_]+" "assistant@lispm" t)
                     ("x{2,}" "x\\{2,\\}" "x" nil)))
      (should (equal (lispm-tools-emacs-regexp pattern) emacs))
      (should (eq (and (string-match-p emacs string) t) match))))
  (should-error (lispm-tools-emacs-regexp "foo(?=bar)"))
  (should-error (lispm-tools-emacs-regexp "a[b"))
  (pcase-dolist (`(,glob ,file ,match)
                 '(("*.el" "/r/a/b.el" t) ("*.el" "/r/a/b.elc" nil)
                   ("src/**/*.ts" "/r/src/x/y.ts" t) ("src/**/*.ts" "/r/src/y.ts" t)
                   ("*.{ts,tsx}" "/r/a.tsx" t) ("test/*" "/r/test/a/b" nil)))
    (should (eq (and (funcall (lispm-tools--glob-predicate glob "/r/") file) t) match))))

(defun lispm-test--search (agent input)
  "Run search_files on INPUT as AGENT and wait for its result."
  (let ((lispm-current-agent agent) result)
    (lispm-tool-invoke (lispm-get-tool "search_files") input
                       (lambda (text errorp) (setq result (cons text errorp))))
    (lispm-test--wait (lambda () result))
    result))

(ert-deftest lispm-test-search-files ()
  "search_files searches in Emacs: project files, open buffers, in slices."
  (lispm-test-env
    (let ((agent (lispm-defagent tester "Test agent." :root project))
          ;; One file per slice, so the search goes through the event loop.
          (lispm-tools--search-slice 0))
      (dolist (file '("a.el" "sub/b.el" "notes.txt" ".hidden/c.el"))
        (make-directory (file-name-directory (expand-file-name file project)) t)
        (with-temp-file (expand-file-name file project)
          (insert ";; header\n(defun lispm-demo-" (file-name-base file) " ()\n  \"Doc.\")\n")))
      (with-temp-file (expand-file-name "blob.bin" project)
        (set-buffer-multibyte nil)
        (insert "(defun lispm-demo-blob\0\0\0"))
      (should (equal (lispm-test--search agent '((pattern . "\\(defun lispm-demo-(a|b)\\b")))
                     '("a.el:2:(defun lispm-demo-a ()\nsub/b.el:2:(defun lispm-demo-b ()" . nil)))
      ;; Hidden directories and binary files are left out; globs and paths narrow.
      (should (equal (car (lispm-test--search agent '((pattern . "lispm-demo-\\w+") (glob . "*.txt"))))
                     "notes.txt:2:(defun lispm-demo-notes ()"))
      (should (equal (car (lispm-test--search agent '((pattern . "DOC") (path . "sub") (ignore_case . t))))
                     "sub/b.el:3:  \"Doc.\")"))
      (should (equal (car (lispm-test--search agent '((pattern . "(?i)doc") (path . "a.el"))))
                     "a.el:3:  \"Doc.\")"))
      (should (equal (car (lispm-test--search agent '((pattern . "no such text"))))
                     "No matches."))
      (should (equal (substring-no-properties
                      (lispm-chat--tool-title '(:name "search_files"
                                                :input ((pattern . "a|b") (path . "src") (glob . "*.el")))))
                     "Search(\"a|b\" in src, *.el)"))
      (should (cdr (lispm-test--search agent '((pattern . "a(?=b)")))))
      ;; Unsaved edits in a file's buffer are what is searched, as read_file shows them.
      (with-current-buffer (find-file-noselect (expand-file-name "a.el" project))
        (goto-char (point-max))
        (insert "(defun lispm-demo-unsaved ())\n"))
      (should (equal (car (lispm-test--search agent '((pattern . "demo-unsaved"))))
                     "a.el:4:(defun lispm-demo-unsaved ())"))
      ;; In a git project, the project's files are searched: .gitignore applies.
      (when (executable-find "git")
        (let ((default-directory (file-name-as-directory (expand-file-name "repo" project))))
          (make-directory default-directory)
          (call-process "git" nil nil nil "init" "-q")
          (with-temp-file ".gitignore" (insert "ignored.el\n"))
          (with-temp-file "ignored.el" (insert "(defun lispm-demo-ignored ())\n"))
          (with-temp-file "kept.el" (insert "(defun lispm-demo-kept ())\n")))
        (should (equal (car (lispm-test--search agent '((pattern . "lispm-demo-[ik]") (path . "repo"))))
                       "repo/kept.el:1:(defun lispm-demo-kept ())"))
        ;; Also when Emacs runs under git, which points GIT_DIR elsewhere.
        (let ((process-environment (cons (concat "GIT_DIR=" (expand-file-name "elsewhere/.git" project))
                                         process-environment)))
          (should (equal (car (lispm-test--search agent '((pattern . "lispm-demo-[ik]") (path . "repo"))))
                         "repo/kept.el:1:(defun lispm-demo-kept ())")))
        ;; A fallback on `project-find-functions' returning an unrelated
        ;; project or transient root (as `tabspaces-mode' does) does not
        ;; send a non-project search into `project--files-in-directory'.
        (let ((project-find-functions
               (append project-find-functions
                       (list (lambda (_dir)
                               (list 'vc 'Git (file-name-as-directory
                                               (expand-file-name "repo" project))))))))
          (should (equal (car (lispm-test--search agent '((pattern . "\\(defun lispm-demo-(a|b|c)\\b"))))
                         "a.el:2:(defun lispm-demo-a ()\nsub/b.el:2:(defun lispm-demo-b ()")))))))

(ert-deftest lispm-test-images-in-requests ()
  "Images of tool results are read in, the oldest dropped in batches."
  (let* ((dir (make-temp-file "lispm-images-" t))
         (files (cl-loop for i from 1 to 12
                         collect (let ((file (expand-file-name (format "%02d.png" i) dir)))
                                   (with-temp-file file (insert "png"))
                                   file)))
         (messages (mapcar (lambda (file)
                             `((role . "user")
                               (content . [((type . "tool_result") (tool_use_id . "x")
                                            (content . ,(vector (lispm-transcript--text-block "shot")
                                                                (lispm-media-image-block file))))])))
                           files))
         (lispm-context-images 5)
         (loaded (lispm-media-load-images messages))
         (blocks (mapcar (lambda (m) (aref (alist-get 'content (aref (alist-get 'content m) 0)) 1))
                         loaded)))
    (unwind-protect
        (progn
          ;; 12 images, 5 kept: 7 too many, dropped in a batch of 5.
          (should (equal (mapcar (lambda (b) (alist-get 'type b)) blocks)
                         '("text" "text" "text" "text" "text"
                           "image" "image" "image" "image" "image" "image" "image")))
          (should (equal (alist-get 'source (nth 11 blocks))
                         `((type . "base64") (media_type . "image/png")
                           (data . ,(base64-encode-string "png" t)))))
          ;; Chat Completions: tool messages are text; the images follow.
          (let ((out (lispm-openai--messages nil (last loaded 1))))
            (should (equal (alist-get 'role (nth 0 out)) "tool"))
            (should (equal (alist-get 'content (nth 0 out)) "shot"))
            (should (equal (alist-get 'role (nth 1 out)) "user"))
            (should (equal (alist-get 'url (alist-get 'image_url (aref (alist-get 'content (nth 1 out)) 1)))
                           (concat "data:image/png;base64," (base64-encode-string "png" t)))))
          ;; Results with images round-trip through the transcript.
          (with-temp-buffer
            (setq default-directory (file-name-as-directory dir))
            (insert "* User\nhi\n* Assistant\n")
            (insert (lispm-transcript--tool-use '((type . "tool_use") (id . "t1") (name . "snap") (input))
                                                "DONE"))
            (insert (lispm-transcript-result "Here." nil (list (car files)) dir))
            (should (string-match-p "^\\[\\[file:01\\.png\\]\\]$" (buffer-string)))
            (let ((result (aref (alist-get 'content (nth 2 (plist-get (lispm-transcript-parse) :messages))) 0)))
              (should (equal (alist-get 'type (aref (alist-get 'content result) 1)) "image")))))
      (delete-directory dir t))))

(ert-deftest lispm-test-media-parsed ()
  "An image or a video linked alone on a line of a user section, as an org
link or a Markdown image, goes to the model; other files are text."
  (let* ((dir (make-temp-file "lispm-media-" t))
         (png (expand-file-name "shot.png" dir)))
    (with-temp-file png (insert "png"))
    (with-temp-file (expand-file-name "clip.mp4" dir) (insert "not a video"))
    (unwind-protect
        (with-temp-buffer
          (setq default-directory (file-name-as-directory dir))
          (insert (format "* User\nLook at these\n[[file:%s]]\n![clip](clip.mp4)\n[[file:notes.txt]]\n" png))
          (let* ((lispm-ffmpeg nil) (lispm-ffprobe nil)
                 (content (append (alist-get 'content (car (plist-get (lispm-transcript-parse) :messages)))
                                  nil)))
            (should (equal (mapcar (lambda (b) (alist-get 'type b)) content) '("text" "image" "text")))
            (should (equal (alist-get 'text (nth 2 content))
                           "[video clip.mp4; ffmpeg is needed to see it]"))))
      (delete-directory dir t)))
  (should (equal (lispm-transcript-media-link "![shot](out/a.png)") "out/a.png"))
  (should (equal (lispm-transcript-media-link "[[file:~/clip.MOV]]  ") "~/clip.MOV"))
  (should-not (lispm-transcript-media-link "[[file:a.txt]]"))
  (should-not (lispm-transcript-media-link "see [[file:a.png]]")))

(ert-deftest lispm-test-chat-attach-context-menu ()
  "The chat menu offers Attach without replacing the usual edit commands."
  (with-temp-buffer
    (lispm-chat-mode)
    (should (memq #'lispm-chat-context-menu context-menu-functions))
    (let ((menu (make-sparse-keymap)))
      (define-key menu [copy] '(menu-item "Copy" kill-ring-save))
      (should (eq (lispm-chat-context-menu menu nil) menu))
      (should (eq (lookup-key menu [lispm-chat-attach]) #'lispm-chat-attach))
      (should (eq (lookup-key menu [copy]) #'kill-ring-save))))
  (with-temp-buffer
    (should-not (memq #'lispm-chat-context-menu context-menu-functions))))

(ert-deftest lispm-test-chat-attach-chooser ()
  "The UI chooser inserts a link without sending or losing the draft."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent))
           (file (expand-file-name "a picture.png" project))
           (asked nil)
           (lispm-ui-choose-file-function
            (lambda (&rest args) (setq asked args) file)))
      (with-current-buffer chat
        (lispm-chat-set-input "Explain this")
        ;; A context menu can be opened over the read-only prompt too.
        (goto-char (point-min))
        (call-interactively #'lispm-chat-attach)
        (should (equal (plist-get asked :directory) (lispm-chat-root)))
        (should (plist-get asked :preview))
        (should (equal (lispm-chat--input)
                       "Explain this\n[[file:a picture.png]]\n"))
        (let ((draft (lispm-chat--input))
              (before (point))
              (lispm-ui-choose-file-function #'ignore))
          (should (eq (condition-case nil
                          (call-interactively #'lispm-chat-attach)
                        (quit 'cancelled))
                      'cancelled))
          (should (equal (lispm-chat--input) draft))
          (should (= (point) before)))
        (should-not lispm-test--requests)))))

(ert-deftest lispm-test-media-in-chat ()
  "The user attaches an image, the agent reads one, a reply shows one: the
model sees each, and the chat shows them all."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent))
           (png (expand-file-name "shot.png" project))
           (result nil))
      (with-temp-file png (insert "png"))
      ;; read_file shows an image, as a result with the file.
      (let ((lispm-current-agent agent))
        (lispm-tool-invoke (lispm-get-tool "read_file") `((path . "shot.png"))
                           (lambda (text errorp &optional images) (setq result (list text errorp images)))))
      (should (equal result (list "[image shot.png]" nil (list png))))
      (setq lispm-test--scripts
            `((tester
               ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "read_file" '((path . "shot.png"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Here it is\n![shot](shot.png)")))))
      ;; C-c C-a attaches a file to the message being written: its link on a line of its own.
      (with-current-buffer chat
        (lispm-chat-attach png)
        (should (equal (lispm-chat--input) "[[file:shot.png]]\n"))
        (goto-char (point-max))
        (insert "Look")
        (lispm-chat-return))
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      ;; The model saw the user's image, and the one read_file read.
      (let ((first (car (last lispm-test--requests)))
            (second (car lispm-test--requests)))
        (should (equal (mapcar (lambda (b) (alist-get 'type b))
                               (alist-get 'content (aref (alist-get 'messages first) 0)))
                       '("text" "image")))
        (let ((result (seq-find (lambda (b) (equal (alist-get 'tool_use_id b) "t1"))
                                (seq-mapcat (lambda (m) (append (alist-get 'content m) nil))
                                            (alist-get 'messages second)))))
          (should (equal (mapcar (lambda (b) (alist-get 'type b)) (alist-get 'content result))
                         '("text" "image")))))
      (should (string-match-p "^\\*\\*\\* Result\n#\\+begin_example\n\\[image shot\\.png\\]\n#\\+end_example\n\\[\\[file:.*shot\\.png\\]\\]$"
                              (lispm-test--transcript agent)))
      ;; The chat: the attachment where the message links it, the call's
      ;; image behind TAB, the reply's where the reply linked it (named,
      ;; in batch).
      (let ((text (lispm-test--chat-text chat)))
        (should (string-match-p "λ >> \\[image [^\n]*shot\\.png\\]\n     Look\n" text))
        (should (string-match-p "⏺ Read(shot\\.png)\n  ⎿  \\[image shot\\.png\\]\n     1 image (TAB to show)" text))
        (should (string-match-p "⏺ Here it is\n  \\[image [^\n]*shot\\.png\\]\n" text)))
      ;; /attach PATH attaches too.
      (lispm-test--chat-type chat "/attach shot.png")
      (with-current-buffer chat
        (should (equal (lispm-chat--input) "[[file:shot.png]]\n"))))))

(ert-deftest lispm-test-media-link-from-root ()
  "A relative link in a user section names a file under the session's root
when none is next to the session; an absolute or a ~ link is itself."
  (let* ((dir (make-temp-file "lispm-media-" t))
         (root (file-name-as-directory (expand-file-name "root" dir)))
         (sessions (file-name-as-directory (expand-file-name "sessions" dir))))
    (make-directory root) (make-directory sessions)
    (with-temp-file (expand-file-name "a.png" root) (insert "png"))
    (with-temp-file (expand-file-name "b.png" sessions) (insert "png"))
    (unwind-protect
        (with-temp-buffer
          (setq default-directory sessions)
          (insert (format "#+lispm_root: %s\n* User\n[[file:a.png]]\n[[file:b.png]]\n[[file:%sc.png]]\n[[file:~/d.png]]\n"
                          root root))
          (should (equal (lispm-transcript-images (point-min) (point-max))
                         (list (expand-file-name "a.png" root) (expand-file-name "b.png" sessions)
                               (expand-file-name "c.png" root) (expand-file-name "~/d.png")))))
      (delete-directory dir t))))

(ert-deftest lispm-test-video-frames ()
  "A video reaches the model as frames ffmpeg takes across it, kept once
taken; over the limit, or without ffmpeg, it is a line of text."
  (skip-unless (and (executable-find "ffmpeg") (executable-find "ffprobe")))
  (lispm-test-env
    (let ((video (expand-file-name "clip.mp4" project))
          (lispm-video-frames 2))
      (should (zerop (call-process "ffmpeg" nil nil nil "-v" "error" "-y" "-f" "lavfi"
                                   "-i" "testsrc=duration=2:size=64x48:rate=5"
                                   "-pix_fmt" "yuv420p" video)))
      (should (equal (lispm-video-description video) "clip.mp4, 2.0 s, 64×48"))
      (should (equal (lispm-video--length 125) "2:05"))
      (let ((blocks (lispm-media-video-blocks video)))
        (should (equal (length blocks) 3))
        (should (equal (alist-get 'text (car blocks))
                       "[video clip.mp4, 2.0 s, 64×48; 2 frames follow, at 0.5 s, 1.5 s]"))
        (should (equal (alist-get 'media_type (alist-get 'source (nth 1 blocks))) "image/jpeg")))
      (should (equal (length (directory-files (lispm-video--cache video) nil "\\.jpg\\'")) 2))
      (should (file-exists-p (lispm-video-poster video)))
      (let* ((messages (list `((role . "user")
                               (content . ,(vector (lispm-transcript--text-block "see")
                                                   (lispm-media-image-block video))))))
             (types (lambda (loaded)
                      (mapcar (lambda (b) (alist-get 'type b))
                              (alist-get 'content (car loaded))))))
        (should (equal (funcall types (lispm-media-load-images messages))
                       '("text" "text" "image" "image")))
        (let ((lispm-ffmpeg nil))
          (let ((loaded (lispm-media-load-images messages)))
            (should (equal (funcall types loaded) '("text" "text")))
            (should (string-match-p "ffmpeg is needed"
                                    (alist-get 'text (aref (alist-get 'content (car loaded)) 1))))))))))

(ert-deftest lispm-test-mcp ()
  "An MCP server's tools are an agent's: they wait for it, take JSON, return images."
  (lispm-test-env
    (lispm-test-with-mcp (:defer nil)
      (let* ((default-directory project)
             ;; Opening the session starts the server.
             (agent (lispm-start)))
        (setf (lispm-agent-policy agent) '((mcp . auto)))
        (setq lispm-test--scripts
              `((assistant@project
                 ,(lispm-test--msg "tool_use"
                                   (lispm-test--tool "t1" "mcp__fake__echo"
                                                     '((text . "hi") (loud . :false))))
                 ,(lispm-test--msg "tool_use" (lispm-test--tool "t2" "mcp__fake__snap" nil))
                 ,(lispm-test--msg "tool_use" (lispm-test--tool "t3" "mcp__fake__fail" nil))
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
        (lispm-tell agent "Use the fake tools")
        (should (lispm-test--wait (lispm-test--idle-p agent) 15))
        ;; The first request waited for the server, so the session has its tools.
        (let ((first (car (last lispm-test--requests))))
          (should (seq-find (lambda (tool) (equal (alist-get 'name tool) "mcp__fake__echo"))
                            (alist-get 'tools first)))
          (should (equal (alist-get 'input_schema
                                    (seq-find (lambda (tool) (equal (alist-get 'name tool) "mcp__fake__snap"))
                                              (alist-get 'tools first)))
                         '((type . "object") (properties)))))
        (let ((transcript (lispm-test--transcript agent)))
          ;; JSON false reaches the server as false.
          (should (string-match-p "hi {\"loud\": false, \"text\": \"hi\"}" transcript))
          (should (string-match-p "^\\*\\* DONE mcp__fake__snap" transcript))
          (should (string-match-p "^\\*\\* FAILED mcp__fake__fail" transcript))
          (should (string-match-p (format "^\\[\\[file:%s\\.images/0001\\.png\\]\\]$"
                                          (regexp-quote (lispm-agent-id agent)))
                                  transcript)))
        (should (file-exists-p (expand-file-name "0001.png" (lispm-image-directory agent))))
        ;; The image went to the model.
        (let* ((messages (alist-get 'messages (car lispm-test--requests)))
               (snap (seq-find (lambda (block) (equal (alist-get 'tool_use_id block) "t2"))
                               (seq-mapcat (lambda (m) (append (alist-get 'content m) nil)) messages))))
          (should (equal (alist-get 'type (aref (alist-get 'content snap) 1)) "image")))
        ;; The chat shows the server's tools by name, and their images.
        (let ((text (lispm-test--chat-text (lispm-chat agent))))
          (should (string-match-p "⏺ fake:snap\n  ⎿  Here it is\\.\n     1 image (TAB to show)" text)))
        (lispm-mcp-stop)
        (should-not (lispm-get-tool "mcp__fake__echo"))))))

(ert-deftest lispm-test-mcp-register-functions ()
  "Functions may keep a server's tools back, or have their calls always ask.
The strictest answer for a tool wins; an error, or an answer that is
not one, has every tool ask."
  (let* ((tools (mapcar (lambda (name) (list :name name :description (concat name " things")))
                        '("plain" "asks" "hidden")))
         (seen nil)
         (kinds (lambda (server tools)
                  (push (cons server tools) seen)
                  '(("asks" . ask) ("hidden" . deny))))
         (register (lambda (&rest functions)
                     (let ((lispm-mcp-register-functions functions))
                       (lispm-mcp--register "srv" (vconcat tools)))
                     (mapcar (lambda (name)
                               (let ((tool (lispm-get-tool (concat "mcp__srv__" name))))
                                 (cond ((null tool) 'kept)
                                       ((lispm-tool-always-ask tool) 'ask)
                                       (t 'plain))))
                             '("plain" "asks" "hidden")))))
    (unwind-protect
        (progn
          (should (equal (funcall register kinds) '(plain ask kept)))
          ;; The functions get the server and its tools as it lists them.
          (should (equal seen (list (cons "srv" tools))))
          (should (equal (lispm-mcp-tool-origin "mcp__srv__asks") '("srv" . "asks")))
          (should (equal (lispm-mcp-tool-origin (lispm-get-tool "mcp__srv__plain")) '("srv" . "plain")))
          (should-not (lispm-mcp-tool-origin "mcp__srv__hidden"))
          (should-not (lispm-mcp-tool-origin "read_file"))
          (should (string-match-p "2 tools from MCP server srv; kept back: hidden"
                                  (with-current-buffer "*Messages*"
                                    (save-excursion (goto-char (point-max))
                                                    (buffer-substring (line-beginning-position 0)
                                                                      (point-max))))))
          ;; The strictest answer wins; an action alone answers for all.
          (should (equal (funcall register kinds (lambda (&rest _) '(("asks" . deny))))
                         '(plain kept kept)))
          (should (equal (funcall register (lambda (&rest _) 'ask)) '(ask ask ask)))
          (should (equal (funcall register (lambda (&rest _) (error "Broken")) kinds)
                         '(ask ask kept)))
          (should (equal (funcall register (lambda (&rest _) '(("asks" . auto)))) '(ask ask ask)))
          (should (equal (funcall register) '(plain plain plain))))
      (lispm-mcp--unregister "srv"))
    (should-not (lispm-get-tool "mcp__srv__plain"))
    (should-not (lispm-mcp-tool-origin "mcp__srv__plain"))))

(ert-deftest lispm-test-mcp-refresh ()
  "A running server's tools are registered again, looked at afresh."
  (lispm-test-with-mcp ()
    (let ((lispm-mcp-register-functions nil))
      (lispm-mcp-start "fake")
      (should (lispm-test--wait (lambda () (lispm-get-tool "mcp__fake__snap")) 15))
      (add-hook 'lispm-mcp-register-functions (lambda (_server _tools) '(("snap" . deny))))
      (lispm-mcp-refresh "fake")
      (should (lispm-test--wait (lambda () (not (lispm-get-tool "mcp__fake__snap"))) 15))
      (should (lispm-get-tool "mcp__fake__echo"))
      (should (lispm-mcp-running-p "fake")))))

(ert-deftest lispm-test-tool-search ()
  "Deferred tools are found with search_tools, then offered, also after a resume."
  (lispm-test-env
    (lispm-test-with-mcp (:description "Fake things for tests.")
      (let* ((default-directory project)
             (agent (lispm-start))
             (names (lambda (request) (mapcar (lambda (tool) (alist-get 'name tool))
                                              (alist-get 'tools request)))))
        ;; Nothing starts with the session.
        (should-not (lispm-mcp-running-p "fake"))
        (setq lispm-test--scripts
              `((assistant@project
                 ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "search_tools" '((query . "echo text"))))
                 ,(lispm-test--msg "tool_use" (lispm-test--tool "t2" "mcp__fake__echo" '((text . "on"))))
                 ,(lispm-test--msg "tool_use" (lispm-test--tool "t3" "search_tools"
                                                               '((query . "select:mcp__fake__snap"))))
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
        (setf (lispm-agent-policy agent) '((mcp . auto)))
        (lispm-tell agent "Use the fake things")
        (should (lispm-test--wait (lispm-test--idle-p agent) 15))
        (let ((requests (reverse lispm-test--requests)))
          ;; The first request offers the search, not the tools ...
          (should (member "search_tools" (funcall names (nth 0 requests))))
          (should-not (seq-some (lambda (name) (string-prefix-p "mcp__" name))
                                (funcall names (nth 0 requests))))
          (should (string-match-p "- fake: Fake things for tests\\."
                                  (alist-get 'description
                                             (seq-find (lambda (tool) (equal (alist-get 'name tool) "search_tools"))
                                                       (alist-get 'tools (nth 0 requests))))))
          ;; ... then the tool the search found, and only it ...
          (should (member "mcp__fake__echo" (funcall names (nth 1 requests))))
          (should-not (member "mcp__fake__snap" (funcall names (nth 1 requests))))
          ;; ... and one asked for by name.
          (should (member "mcp__fake__snap" (funcall names (nth 3 requests)))))
        (let ((transcript (lispm-test--transcript agent)))
          (should (string-match-p "^Tools now available: mcp__fake__echo\\.$" transcript))
          (should (string-match-p "^on {\"text\": \"on\"}$" transcript)))
        ;; A resumed session has them again, as its transcript says.
        (let ((file (buffer-file-name (lispm-agent-buffer agent))))
          (with-current-buffer (lispm-agent-buffer agent) (save-buffer))
          (lispm-retire agent)
          (let ((revived (lispm-resume-file file)))
            (should (equal (lispm-agent-loaded-tools revived) '("mcp__fake__echo" "mcp__fake__snap")))
            (should (member "mcp__fake__snap"
                            (mapcar #'lispm-tool-name (lispm-agent-tools* revived))))))))))

(ert-deftest lispm-test-tool-search-ranking ()
  "Keywords rank tools by their names, then descriptions; select: picks by name."
  (let ((tools (mapcar (lambda (spec)
                         (lispm-tool--create :name (car spec) :description (cdr spec) :deferred t))
                       '(("mcp__p__see" . "Captures a screenshot and an element map.")
                         ("mcp__p__click" . "Clicks on UI elements or coordinates.")
                         ("mcp__p__image" . "Screenshot only; use see for element detection.")
                         ("mcp__g__log" . "Shows the commit log.")))))
    (should (equal (mapcar #'lispm-tool-name (lispm-tools--find "screenshot" tools 5))
                   '("mcp__p__see" "mcp__p__image")))
    (should (equal (mapcar #'lispm-tool-name (lispm-tools--find "click screenshot" tools 1))
                   '("mcp__p__click")))
    (should (equal (mapcar #'lispm-tool-name (lispm-tools--find "mcp__p" tools 5))
                   '("mcp__p__see" "mcp__p__click" "mcp__p__image")))
    (should (equal (mapcar #'lispm-tool-name (lispm-tools--find "select:mcp__g__log, mcp__p__see" tools 1))
                   '("mcp__p__see" "mcp__g__log")))
    (should-not (lispm-tools--find "weather" tools 5))
    ;; A source's name keeps its tools; the other words rank them.
    (let ((sources (list (list :name "p" :provides (lambda (name) (string-prefix-p "mcp__p__" name))))))
      (should (equal (mapcar #'lispm-tool-name (lispm-tools--find "p click" tools 5 sources))
                     '("mcp__p__click")))
      (should (equal (mapcar #'lispm-tool-name (lispm-tools--find "p" tools 2 sources))
                     '("mcp__p__see" "mcp__p__click"))))))

(ert-deftest lispm-test-auto-title ()
  "An untitled session is titled by the model after its first turn, once."
  (lispm-test-env
    (let* ((lispm-auto-title t)
           (agent (lispm-defagent tester "Test agent." :root project))
           (asked 0)
           (lispm-api-function
            (lambda (backend request &rest callbacks)
              (let ((body (lispm-api-envelope-body request)))
                (if (not (string-prefix-p "You title conversations" (alist-get 'system body)))
                    (apply #'lispm-test--fake-api backend request callbacks)
                  (cl-incf asked)
                  (should-not (alist-get 'tools body))
                  (should (string-match-p "Say hello to Lisp"
                                          (alist-get 'text (aref (alist-get 'content (aref (alist-get 'messages body) 0)) 0))))
                  (run-at-time 0.01 nil (plist-get callbacks :on-done)
                               (lispm-test--msg "end_turn" (lispm-test--text "“向 Lisp 问好”。")))
                  nil)))))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "end_turn" (lispm-test--text "Hello, Lisp."))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Again.")))))
      (lispm-tell agent "Say hello to Lisp")
      (should (lispm-test--wait (lambda () (lispm-session-title agent))))
      (should (equal (lispm-session-title agent) "向 Lisp 问好"))
      (should (equal (plist-get (seq-find (lambda (s) (equal (plist-get s :id) (lispm-agent-id agent)))
                                          (lispm-sessions))
                                :title)
                     "向 Lisp 问好"))
      ;; Asked once; a title the user gives is kept.
      (lispm-rename-session (buffer-file-name (lispm-agent-buffer agent)) "Mine")
      (lispm-tell agent "Once more")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should (= asked 1))
      (should (equal (lispm-session-title agent) "Mine")))))

(ert-deftest lispm-test-title-language ()
  "Titles are asked for in `lispm-title-language', else in the user's language."
  (let ((lispm-title-language nil))
    (should (string-match-p "topic, in the language the user writes in\\. " (lispm-title--system))))
  (let ((lispm-title-language "English"))
    (should (string-match-p "topic, in English\\. " (lispm-title--system)))))

;;;; Emacs itself, and skills

(ert-deftest lispm-test-code-writes ()
  "Code that names a function changing buffers or files is seen to write,
with the files it names; a temporary buffer's text does not count, and
code that does not read is searched for the names."
  (lispm-test-env
    (should-not (lispm-tools-code-writes-p "(+ 1 2)"))
    (should-not (lispm-tools-code-writes-p "(with-temp-buffer (insert \"a\") (buffer-string))"))
    (should-not (lispm-tools-code-writes-p "(with-temp-buffer (insert-file-contents \"a.txt\") (buffer-string))"))
    (should-not (lispm-tools-code-writes-note "(+ 1 2)"))
    ;; The live case: a file rewritten in its buffer and saved.
    (let ((code (concat "(with-current-buffer (find-file-noselect \"lisp/x.el\")\n"
                        "  (goto-char (point-min)) (delete-region (point) (+ (point) 80))\n"
                        "  (insert \"new\") (save-buffer))")))
      (should (equal (lispm-tools-code-writes-p code) '(delete-region insert save-buffer)))
      (should (equal (lispm-tools-code-files code) '("lisp/x.el")))
      (should (equal (lispm-tools-code-writes-note code)
                     "This code changes buffers or files; it shows no diff, as the edit tools would. It names lisp/x.el.")))
    ;; Saving from a temporary buffer writes a file; a name passed as a
    ;; function writes as a call does.
    (should (equal (lispm-tools-code-writes-p "(with-temp-buffer (insert \"a\") (write-region nil nil \"~/o.txt\"))")
                   '(write-region)))
    (should (equal (lispm-tools-code-writes-p "(mapc #'delete-file (directory-files \"/tmp/x\" t \"\\\\.log$\"))")
                   '(delete-file)))
    ;; Strings that are not file names: with spaces, URLs, regexps.
    (should-not (lispm-tools-code-files "(message \"hello world\" \"http://x/y\" \"\\\\.el$\")"))
    (should (equal (lispm-tools-code-files "(list \"a.b\" \"~/.emacs.d\")") '("a.b" "~/.emacs.d")))
    ;; Circular syntax reads as a circle: walked once, the writer found once.
    (should (equal (lispm-tools-code-writes-p "'#1=(insert . #1#)") '(insert)))
    (should (equal (lispm-tools-code-writes-p "(progn #1=(save-buffer \"a.el\" . #1#) (insert \"x\"))")
                   '(save-buffer insert)))
    (should (equal (lispm-tools-code-files "'(delete-file #1=(\"a/b\" . #1#))") '("a/b")))
    (should (equal (lispm-tools-code-writes-p "'#1=[delete-region #1#]") '(delete-region)))
    ;; Unbalanced code: the names as words.
    (should (equal (lispm-tools-code-writes-p "(progn (save-buffer") '(save-buffer)))
    (should (equal (lispm-tools-code-writes-note "(progn (save-buffer")
                   "This code changes buffers or files; it shows no diff, as the edit tools would."))))

(ert-deftest lispm-test-eval-async ()
  "eval_elisp waits for a value promised with lispm-async."
  (lispm-test-env
    (let ((agent (lispm-defagent tester "Test agent." :root project))
          result)
      (let ((lispm-current-agent agent))
        (lispm-tool-invoke (lispm-get-tool "eval_elisp")
                           '((code . "(princ \"start\") (lispm-async (lambda (resolve) (run-at-time 0.05 nil resolve (* 6 7))))"))
                           (lambda (text errorp &rest _) (setq result (cons text errorp)))))
      (should-not result)
      (should (lispm-test--wait (lambda () result)))
      (should (equal result '("start\n=> 42" . nil)))
      (setq result nil)
      (let ((lispm-current-agent agent) (lispm-eval-timeout 0.1))
        (lispm-tool-invoke (lispm-get-tool "eval_elisp")
                           '((code . "(lispm-async #'ignore)"))
                           (lambda (text errorp &rest _) (setq result (cons text errorp)))))
      (should (lispm-test--wait (lambda () result)))
      (should (cdr result))
      (should (string-match-p "Timed out" (car result))))))

(ert-deftest lispm-test-apropos-and-info ()
  "apropos finds what Emacs can do; read_info reads its manuals."
  (lispm-test-env
    (let ((agent (lispm-defagent tester "Test agent." :root project)))
      (should (string-match-p "^lispm-tools-emacs-regexp (function) "
                              (car (lispm-test--call agent "apropos" '((pattern . "lispm emacs regexp"))))))
      (let ((variables (car (lispm-test--call agent "apropos" '((pattern . "lispm eval timeout") (kind . "variable"))))))
        (should (string-match-p "^lispm-eval-timeout (variable) Seconds eval_elisp waits" variables))
        (should-not (string-match-p "(function)" variables)))
      (should (string-match-p "Nothing matches" (car (lispm-test--call agent "apropos" '((pattern . "zzqqxx"))))))
      (should (string-match-p "\\`(eww)Top\n" (car (lispm-test--call agent "read_info" '((manual . "eww"))))))
      (should (string-match-p "\\`(eww)Basics\n" (car (lispm-test--call agent "read_info" '((manual . "eww") (search . "readable"))))))
      (should (string-match-p "\\* Elisp:" (car (lispm-test--call agent "read_info" nil))))
      (should (cdr (lispm-test--call agent "read_info" '((manual . "no-such-manual"))))))))

(provide 'lispm-tools-mcp-test)
;;; lispm-tools-mcp-test.el ends here
