;;; lispm-skills-test.el --- Tests for skills, skill trust, search, and shell  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for skills, skill trust, search, and shell.

;;; Code:

(require 'lispm-test-helpers)

(ert-deftest lispm-test-skills ()
  "Skills are found, loaded with their code and tools, and restored on resume.
search_tools finds a skill and names its tools without loading them; the
skill tool lists none.  A project's skill asks before its code runs;
refused, its text is loaded alone."
  (lispm-test-env
    (let* ((user-skills (expand-file-name "user-skills/" project))
           (lispm-skill-directories (list user-skills))
           (default-directory project)
           (agent (lispm-start))
           (names (lambda (request) (mapcar (lambda (tool) (alist-get 'name tool))
                                            (alist-get 'tools request)))))
      (lispm-test--write (expand-file-name "greet.org" user-skills)
                         (concat "#+title: Greet\n#+description: Greet people warmly.\n\n"
                                 "Use greet_tool.\n\n#+begin_src emacs-lisp :lispm load\n"
                                 "(defun lispm-test-greet-helper () \"hi\")\n"
                                 "(lispm-deftool greet_tool ((who string \"Who.\")) \"Greet WHO.\"\n"
                                 "  (format \"Hello, %s!\" who))\n#+end_src\n"))
      (lispm-test--write (expand-file-name ".lispm/skills/local/SKILL.org" project)
                         (concat "#+title: Local\n#+description: A project's own skill.\n\n"
                                 "#+begin_src emacs-lisp :lispm load\n(defun lispm-test-local-helper () t)\n#+end_src\n"))
      (setf (lispm-agent-policy agent) '((exec . auto)))
      (setq lispm-test--scripts
            `((assistant@project
               ,(lispm-test--msg "tool_use" (lispm-test--tool "t0" "search_tools" '((query . "greet peple"))))
               ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "skill" '((name . "greet"))))
               ,(lispm-test--msg "tool_use" (lispm-test--tool "t2" "greet_tool" '((who . "Lisp"))))
               ,(lispm-test--msg "tool_use" (lispm-test--tool "t3" "skill" '((name . "local"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (unwind-protect
          (progn
            (lispm-tell agent "Greet Lisp")
            ;; Whatever the policy, the project's code waits for the user.
            (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting))))
            (should (equal (plist-get (lispm-asked (gethash "t3" (lispm-agent-pending agent))) :name)
                           "trust_skill"))
            (lispm-resolve agent "t3" 'deny "not now")
            (should (lispm-test--wait (lispm-test--idle-p agent)))
            (let ((requests (reverse lispm-test--requests)))
              (let ((skill (seq-find (lambda (tool) (equal (alist-get 'name tool) "skill"))
                                     (alist-get 'tools (nth 0 requests)))))
                (should-not (string-match-p "greet\\|local" (alist-get 'description skill))))
              ;; The search names the skill's tool, but leaves it to the skill.
              (should-not (member "greet_tool" (funcall names (nth 0 requests))))
              (should-not (member "greet_tool" (funcall names (nth 1 requests))))
              (should (member "greet_tool" (funcall names (nth 2 requests)))))
            (let ((transcript (lispm-test--transcript agent)))
              (should (string-match-p (concat "^- skill greet: Greet people warmly\\. "
                                              "Its tools: greet_tool\\. Load it with skill\\.$")
                                      transcript))
              (should-not (string-match-p "^Tools now available: greet_tool" transcript)))
            (let ((transcript (lispm-test--transcript agent)))
              (should (string-match-p "^Skill greet loaded; tools now available: greet_tool\\.$" transcript))
              (should (string-match-p "^Use greet_tool\\.$" transcript))
              (should (string-match-p "^Hello, Lisp!$" transcript))
              (should (string-match-p (concat "^Skill local loaded (a project's skill: the user did not let "
                                              "its code run, so it was not evaluated)\\. "
                                              "The user's reason: not now$")
                                      transcript)))
            (should (fboundp 'lispm-test-greet-helper))
            (should-not (fboundp 'lispm-test-local-helper))
            ;; A resumed session evaluates the code again and has the tools.
            (let ((file (buffer-file-name (lispm-agent-buffer agent))))
              (with-current-buffer (lispm-agent-buffer agent) (save-buffer))
              (lispm-retire agent)
              (fmakunbound 'lispm-test-greet-helper)
              (let ((revived (lispm-resume-file file)))
                (should (fboundp 'lispm-test-greet-helper))
                (should (member "greet_tool" (mapcar #'lispm-tool-name (lispm-agent-tools* revived)))))))
        (remhash "greet_tool" lispm-tools--registry)
        (fmakunbound 'lispm-test-greet-helper)))))

(defconst lispm-test--music-skill
  (concat "#+title: Play music\n"
          "#+description: Play music with EMMS: files, playlists and streams.\n\n"
          "* What is there\nThe playlist.\n\n* Playing :care:\nAsk first.\n\n"
          "#+begin_src emacs-lisp :lispm load\n"
          "(defun lispm-test-music-helper () t)\n"
          "(lispm-deftool music_play ((what string \"What.\")) \"Play WHAT with EMMS.\nMore.\"\n"
          "  :permission media :async t\n  (funcall done what))\n"
          "(progn (lispm-deftool music_status () \"Say what plays.\" \"silence\"))\n"
          "(with-eval-after-load 'emms\n"
          "  (lispm-register-tool (lispm-tool--create :name \"music_seek\" :description \"Seek.\"\n"
          "                                           :permission 'write)))\n"
          "#+end_src\n")
  "A skill like LispM Store's music skill, for the tests of finding skills.")

(ert-deftest lispm-test-skill-sources ()
  "Programs register directories of skills; the user's replace theirs by name.
A failing source is passed over; a source's skills carry its origin."
  (lispm-test-env
    (let* ((user-skills (expand-file-name "user-skills/" project))
           (desktop (expand-file-name "desktop-skills/" project))
           (store (expand-file-name "store-skills/" project))
           (lispm-skill-directories (list user-skills))
           (lispm-write-skill-directory nil)
           (lispm-skill-sources
            (list (lambda () (list (list :directory desktop :origin "Test Desktop")))
                  (lambda () (error "Broken"))
                  (lambda () (list (list :directory store :origin "Test Store"))))))
      (lispm-test--write (expand-file-name "windows.org" desktop)
                         "#+title: Windows\n#+description: Arrange windows.\n")
      (lispm-test--write (expand-file-name "music.org" store) lispm-test--music-skill)
      (lispm-test--write (expand-file-name "windows.org" user-skills)
                         "#+title: My windows\n#+description: The user's own.\n")
      (let ((agent (lispm-defagent tester :root project)))
        (should (equal (mapcar #'car (lispm-skills-directories agent))
                       (list (file-name-as-directory desktop) (file-name-as-directory store)
                             (file-name-as-directory user-skills)
                             (expand-file-name ".lispm/skills/" project))))
        (let ((skills (lispm-skills agent)))
          (should (equal (mapcar (lambda (skill) (plist-get skill :name)) skills) '("music" "windows")))
          (should (equal (plist-get (car skills) :origin) "Test Store"))
          ;; The user's skill replaced the desktop's.
          (should (equal (plist-get (cadr skills) :title) "My windows"))
          (should-not (plist-get (cadr skills) :origin)))
        ;; A source naming one of the user's directories brings nothing twice.
        (let ((lispm-skill-sources (list (lambda () (list (list :directory user-skills :origin "X"))))))
          (should (equal (mapcar #'car (lispm-skills-directories agent))
                         (list (file-name-as-directory user-skills)
                               (expand-file-name ".lispm/skills/" project)))))))))

(ert-deftest lispm-test-skill-index ()
  "A skill's tools are read from its code without evaluating it, until it changes."
  (lispm-test-env
    (let* ((user-skills (expand-file-name "user-skills/" project))
           (file (expand-file-name "music.org" user-skills))
           (lispm-skill-directories (list user-skills)))
      (lispm-test--write file lispm-test--music-skill)
      (let ((index (lispm-skills-index (lispm-skills-find "music" nil))))
        (should (equal (plist-get index :tools)
                       '(("music_play" media "Play WHAT with EMMS.")
                         ("music_status" read "Say what plays.")
                         ("music_seek" write "Seek."))))
        (should (equal (plist-get index :headings) '("What is there" "Playing"))))
      (should-not (fboundp 'lispm-test-music-helper))
      (should-not (lispm-get-tool "music_play"))
      ;; Changed, it is read again; code that does not read defines no tools.
      (lispm-test--write file (concat "#+title: Play music\n#+description: Play.\n\n"
                                      "* Broken\n#+begin_src emacs-lisp :lispm load\n"
                                      "(lispm-deftool music_play () \"Play.\"\n#+end_src\n"))
      (set-file-times file (time-add nil 10))
      (let ((index (lispm-skills-index (lispm-skills-find "music" nil))))
        (should-not (plist-get index :tools))
        (should (equal (plist-get index :headings) '("Broken"))))
      ;; A directory holding SKILL.md is read, indexed by its Markdown headings, and loaded without its frontmatter.
      (let ((md-file (expand-file-name "lispm-dev-skill/SKILL.md" user-skills)))
        (lispm-test--write md-file
                           (concat "---\n"
                                   "name: lispm-dev-skill\n"
                                   "description: Develop and decouple LispM repositories.\n"
                                   "---\n\n"
                                   "# LispM Development & Decoupling Skill\n\n"
                                   "## Core Principles\n\n"
                                   "Keep repositories decoupled.\n"))
        (let ((skill (lispm-skills-find "lispm-dev-skill" nil)))
          (should skill)
          (should (equal (plist-get skill :title) "LispM Development & Decoupling Skill"))
          (should (equal (plist-get skill :description) "Develop and decouple LispM repositories."))
          (should (equal (plist-get (lispm-skills-index skill) :headings)
                         '("LispM Development & Decoupling Skill" "Core Principles")))
          (should (equal (lispm-skills-text md-file)
                         "# LispM Development & Decoupling Skill\n\n## Core Principles\n\nKeep repositories decoupled."))
          (should (= (lispm-skill-directory-count user-skills) 2)))))))

(ert-deftest lispm-test-search-score ()
  "The search is fuzzy: parts of words, misspellings, names taken apart at _."
  (let ((score (lambda (query fields) (lispm-tools-search-score (lispm-tools-search-words query) fields))))
    (should (equal (lispm-tools-search-words "Play the music, please") '("play" "music" "please")))
    (should (equal (lispm-tools-search-words "a") '("a")))
    ;; The same word, the start of one, one misspelt.
    (should (= (funcall score "music" '((1 . "Music"))) 1.0))
    (should (> (funcall score "play" '((1 . "the playlist"))) 0))
    (should (> (funcall score "musik" '((1 . "music"))) 0))
    (should (> (funcall score "playing" '((1 . "play"))) 0))
    (should (> (funcall score "play" '((1 . "music_play"))) 0))
    (should (= (funcall score "weather" '((1 . "Play music"))) 0))
    ;; One letter off a short word is another word, not a misspelling.
    (should (= (funcall score "chat" '((1 . "what"))) 0))
    (should (= (funcall score "music" '((1 . "basic"))) 0))
    ;; Exact beats a prefix beats a misspelling.
    (should (> (funcall score "play" '((1 . "play"))) (funcall score "play" '((1 . "playlist")))))
    (should (> (funcall score "music" '((1 . "musical"))) (funcall score "musik" '((1 . "music")))))
    ;; Matching every word beats matching one well.
    (should (> (funcall score "play music" '((1 . "play some music")))
               (funcall score "play music" '((3 . "play")))))
    ;; A field's weight counts.
    (should (> (funcall score "music" '((3 . "music"))) (funcall score "music" '((1 . "music")))))))

(ert-deftest lispm-test-search-cutoff ()
  "What a search finds by chance, far below the best, is left out."
  (let ((candidates '(("app-store" . "Find applications in the App Store and install them.")
                      ("eval_definition" . "Evaluate a definition again, to restore it.")))
        (fields (lambda (candidate) `((3 . ,(car candidate)) (1.5 . ,(cdr candidate))))))
    (should (equal (mapcar #'car (lispm-tools-rank (lispm-tools-search-words "install an app from the store")
                                                    candidates 5 fields))
                   '("app-store")))
    (should (equal (mapcar #'car (lispm-tools-rank (lispm-tools-search-words "restore") candidates 5 fields))
                   '("eval_definition")))))

(ert-deftest lispm-test-search-finds-skills ()
  "search_tools finds skills and the tools of their code, which it leaves to them.
A misspelt or partial word finds them; select: names the skill holding a tool;
a role is kept to; one without the skill tool is shown no skills."
  (lispm-test-env
    (let* ((store (expand-file-name "store-skills/" project))
           (lispm-skill-directories nil)
           (lispm-write-skill-directory (expand-file-name "user-skills/" project))
           (lispm-skill-sources (list (lambda () (list (list :directory store :origin "Test Store")))))
           (agent (lispm-defagent tester :root project))
           (lines (lambda (found) (mapcar (lambda (other) (plist-get other :line)) (cdr found)))))
      (lispm-test--write (expand-file-name "music.org" store) lispm-test--music-skill)
      (lispm-register-tool (lispm-tool--create :name "test_playground" :description "A sandbox to play in."
                                               :deferred t :function #'ignore))
      (unwind-protect
          (progn
            (let ((found (lispm-tools-discover agent "playing musik" 5)))
              (should (equal (funcall lines found)
                             '("- skill music (Test Store): Play music with EMMS: files, playlists and streams. Its tools: music_play, music_status, music_seek. Load it with skill.")))
              ;; A tool matching by chance, far below the skill, is left out ...
              (should-not (car found)))
            ;; ... and found when it matches.
            (should (member "test_playground"
                            (mapcar #'lispm-tool-name (car (lispm-tools-discover agent "play sandbox" 5)))))
            ;; A tool of a skill's code is found by its name, as its skill.
            (should (equal (length (funcall lines (lispm-tools-discover agent "music_status" 5))) 1))
            (should (equal (length (funcall lines (lispm-tools-discover agent "select:music_seek" 5))) 1))
            (should-not (car (lispm-tools-discover agent "select:music_seek" 5)))
            ;; Even registered, the tools of a skill come with it.
            (lispm-register-tool (lispm-tool--create :name "music_play" :description "Play." :deferred t
                                                     :function #'ignore))
            (should-not (member "music_play" (mapcar #'lispm-tool-name (car (lispm-tools-discover agent "play" 5)))))
            ;; A role gives the tools it names, and search_tools with skill.
            (setf (lispm-agent-tools agent) '(read_file skill))
            (should (member "search_tools" (mapcar #'lispm-tool-name (lispm-agent-tools* agent))))
            (let ((found (lispm-tools-discover agent "play" 5)))
              (should-not (car found))
              (should (cdr found)))
            (setf (lispm-agent-tools agent) '(read_file search_tools test_*))
            (let ((found (lispm-tools-discover agent "play" 5)))
              (should (equal (mapcar #'lispm-tool-name (car found)) '("test_playground")))
              (should-not (cdr found)))
            ;; A skill missed by name gets the nearest.
            (let ((lispm-current-agent agent))
              (setf (lispm-agent-tools agent) t)
              (should (string-match-p "No skill named musc (nearest: music)"
                                      (condition-case err
                                          (funcall (lispm-tool-function (lispm-get-tool "skill"))
                                                   #'ignore '((name . "musc")))
                                        (error (error-message-string err)))))))
        (remhash "test_playground" lispm-tools--registry)
        (remhash "music_play" lispm-tools--registry)))))

(ert-deftest lispm-test-core-tools ()
  "Common tools are offered at once; the others are found with search_tools."
  (lispm-test-env
    (let ((names (mapcar #'lispm-tool-name (lispm-agent-tools* (lispm-defagent tester :root project)))))
      (dolist (name '("read_file" "edit_file" "run_shell" "eval_elisp" "apropos" "describe_symbol"
                      "remember" "recall" "task_add" "task_update" "task_list" "ask_agent"
                      "send_message" "return_value" "run_lisp" "search_tools" "skill"))
        (should (member name names)))
      (dolist (name '("write_skill" "read_info" "inspect_agent" "forget" "list_agents" "start_agent"
                      "blackboard_read" "blackboard_write" "task_claim"
                      "workspace_enqueue_merge" "escalate"))
        (should-not (member name names))
        (should (lispm-tool-deferred (lispm-get-tool name)))))))

(defun lispm-test--tool-names (request)
  "Names of the tools REQUEST offers."
  (mapcar (lambda (tool) (alist-get 'name tool)) (alist-get 'tools request)))

(defmacro lispm-test-with-trust (&rest body)
  "Run BODY with no trusted skills, Customize saving to a scratch file.
The init and custom files are beside `project', so that the user's
own are never written."
  (declare (indent 0))
  `(let ((lispm-trusted-skills nil)
         (user-init-file (expand-file-name "../init.el" project))
         (custom-file (expand-file-name "../custom.el" project)))
     (unwind-protect
         (progn ,@body)
       (put 'lispm-trusted-skills 'saved-value nil)
       (put 'lispm-trusted-skills 'theme-value nil))))

(defconst lispm-test--local-skill
  (concat "#+title: Local\n#+description: A project's own skill.\n\n"
          "#+begin_src emacs-lisp :lispm load\n"
          "(defun lispm-test-local-helper () 1)\n"
          "(lispm-deftool local_tool () \"A project's tool.\" \"local\")\n"
          "#+end_src\n")
  "A project's skill with code, for the tests of trust.")

(ert-deftest lispm-test-skill-trust ()
  "A project's skill code runs once the user lets it: once, or for good, pinned by its hash.
Trusted for good, it runs unasked until it, or a file beside it,
changes; the trust is saved with Customize."
  (lispm-test-env
    (lispm-test-with-trust
      (let* ((lispm-skill-directories (list (expand-file-name "user-skills/" project)))
             (skill (expand-file-name ".lispm/skills/local/SKILL.org" project))
             (beside (expand-file-name ".lispm/skills/local/data.el" project))
             (agent (lispm-defagent tester :root project :policy '((exec . auto)))))
        (lispm-test--write skill lispm-test--local-skill)
        (lispm-test--write beside "(setq lispm-test-data 1)\n")
        (setq lispm-test--scripts
              `((tester ,@(mapcan (lambda (id)
                                    (list (lispm-test--msg "tool_use"
                                                           (lispm-test--tool id "skill" '((name . "local"))))
                                          (lispm-test--msg "end_turn" (lispm-test--text "ok"))))
                                  '("t1" "t2" "t3" "t4")))))
        (unwind-protect
            (progn
              ;; Once: the code runs, the user having seen it.
              (lispm-tell agent "load")
              (should (lispm-test--wait (lispm-test--previewed agent)))
              (should (equal (lispm-test--asked agent) "trust_skill"))
              (let ((transcript (lispm-test--transcript agent)))
                (should (string-match-p "^\\*\\*\\* Asks: trust_skill  local$" transcript))
                (should (string-match-p "^\"files\": \\[\"data\\.el\"\\]$"
                                        (replace-regexp-in-string "^ +" "" transcript)))
                (should (string-match-p "^\\*\\*\\* Preview\n#\\+begin_src diff\n\\(?:.*\n\\)*\\+(lispm-deftool local_tool"
                                        transcript)))
              (lispm-resolve agent "t1" 'approve)
              (should (lispm-test--wait (lispm-test--idle-p agent)))
              (should (fboundp 'lispm-test-local-helper))
              (should (string-match-p "^Skill local loaded; tools now available: local_tool\\.$"
                                      (lispm-test--transcript agent)))
              (should (lispm-tool-deferred (lispm-get-tool "local_tool")))
              (should-not lispm-trusted-skills)
              ;; Asked again; for good, the code is pinned, and saved.
              (lispm-tell agent "load again")
              (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting))))
              (lispm-allow agent "t2")
              (should (lispm-test--wait (lispm-test--idle-p agent)))
              (should (equal lispm-trusted-skills
                             (list (cons (abbreviate-file-name skill) (lispm-skills-hash skill)))))
              (should (string-match-p "lispm-trusted-skills" (lispm-test--file project "../custom.el")))
              (should-not (lispm-agent-allowed agent))
              ;; Then it runs unasked ...
              (fmakunbound 'lispm-test-local-helper)
              (lispm-tell agent "and again")
              (should (lispm-test--wait (lispm-test--idle-p agent)))
              (should (fboundp 'lispm-test-local-helper))
              ;; ... until a file beside it, which its code may load, changes.
              (lispm-test--write beside "(setq lispm-test-data 2)\n")
              (fmakunbound 'lispm-test-local-helper)
              (lispm-tell agent "once more")
              (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting))))
              (lispm-resolve agent "t4" 'deny)
              (should (lispm-test--wait (lispm-test--idle-p agent)))
              (should-not (fboundp 'lispm-test-local-helper)))
          (fmakunbound 'lispm-test-local-helper)
          (remhash "local_tool" lispm-tools--registry))))))

(ert-deftest lispm-test-skill-trust-resume ()
  "A resumed session evaluates a project's skill again only while its code is trusted.
`lispm-trust-skill' trusts the code as it is then; with DISTRUST, no
longer.  Code changed while the user is asked is not evaluated."
  (lispm-test-env
    (lispm-test-with-trust
      (let* ((lispm-skill-directories (list (expand-file-name "user-skills/" project)))
             (skill (expand-file-name ".lispm/skills/local.org" project))
             (default-directory project)
             (agent (lispm-start)))
        (lispm-test--write skill lispm-test--local-skill)
        (lispm-trust-skill skill)
        (should (equal (mapcar #'car lispm-trusted-skills) (list (abbreviate-file-name skill))))
        (setq lispm-test--scripts
              `((assistant@project
                 ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "skill" '((name . "local"))))
                 ,(lispm-test--msg "end_turn" (lispm-test--text "ok")))))
        (unwind-protect
            (let ((file (buffer-file-name (lispm-agent-buffer agent))))
              (lispm-tell agent "load")
              (should (lispm-test--wait (lispm-test--idle-p agent)))
              (should (fboundp 'lispm-test-local-helper))
              (with-current-buffer (lispm-agent-buffer agent) (save-buffer))
              ;; Trusted as it is: evaluated again.
              (lispm-retire agent)
              (fmakunbound 'lispm-test-local-helper)
              (let ((revived (lispm-resume-file file)))
                (should (fboundp 'lispm-test-local-helper))
                (should (member "local_tool" (mapcar #'lispm-tool-name (lispm-agent-tools* revived))))
                (lispm-retire revived))
              ;; Changed since: not.
              (lispm-test--write skill (string-replace "() 1)" "() 2)" lispm-test--local-skill))
              (fmakunbound 'lispm-test-local-helper)
              (lispm-retire (lispm-resume-file file))
              (should-not (fboundp 'lispm-test-local-helper))
              (lispm-trust-skill skill t)
              (should-not lispm-trusted-skills))
          (fmakunbound 'lispm-test-local-helper)
          (remhash "local_tool" lispm-tools--registry))))
    ;; The code the user is asked about is the code that runs.
    (lispm-test-with-trust
      (let* ((lispm-skill-directories (list (expand-file-name "user-skills/" project)))
             (skill (expand-file-name ".lispm/skills/late.org" project))
             (agent (lispm-defagent tester :root project)))
        (lispm-test--write skill (string-replace "local" "late" lispm-test--local-skill))
        (setq lispm-test--scripts
              `((tester ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "skill" '((name . "late"))))
                        ,(lispm-test--msg "end_turn" (lispm-test--text "ok")))))
        (lispm-tell agent "load")
        (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'waiting))))
        (lispm-test--write skill (string-replace "() 1)" "() 2)" (string-replace "local" "late" lispm-test--local-skill)))
        (lispm-allow agent "t1")
        (should (lispm-test--wait (lispm-test--idle-p agent)))
        (should (string-match-p "^Skill late loaded (a project's skill: its code changed while the user was asked"
                                (lispm-test--transcript agent)))
        (should-not (fboundp 'lispm-test-late-helper))
        (should-not lispm-trusted-skills)))))

(ert-deftest lispm-test-skill-trust-chat ()
  "The chat shows the code of a project's skill it asks about; 2 trusts it for good."
  (lispm-test-env
    (lispm-test-with-trust
      (let* ((lispm-skill-directories (list (expand-file-name "user-skills/" project)))
             (skill (expand-file-name ".lispm/skills/local.org" project))
             (agent (lispm-defagent tester "Test agent." :root project))
             (chat (lispm-chat agent)))
        (lispm-test--write skill lispm-test--local-skill)
        (setq lispm-test--scripts
              `((tester ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "skill" '((name . "local"))))
                        ,(lispm-test--msg "end_turn" (lispm-test--text "ok")))))
        (unwind-protect
            (progn
              (lispm-test--chat-type chat "load it")
              (should (lispm-test--wait (lispm-test--previewed agent)))
              (let ((text (lispm-test--chat-text chat)))
                (should (string-match-p "│ Run the code of the project's skill local" text))
                (should (string-match-p "│   \\+(defun lispm-test-local-helper () 1)" text))
                (should (string-match-p "Do you want to evaluate this code from \\.lispm/skills/local\\.org\\?" text))
                (should (string-match-p "2\\. Yes, and trust this code until it changes" text)))
              (lispm-test--chat-key chat "M-2")
              (should (lispm-test--wait (lispm-test--idle-p agent)))
              (should (fboundp 'lispm-test-local-helper))
              (should (equal (mapcar #'car lispm-trusted-skills) (list (abbreviate-file-name skill)))))
          (fmakunbound 'lispm-test-local-helper)
          (remhash "local_tool" lispm-tools--registry))))))

(ert-deftest lispm-test-write-skill ()
  "An agent writes a skill: always asked, previewed as its file, then evaluated and saved.
write_skill is deferred, found with search_tools.  The skill's tools are
the agent's at once, deferred; a resumed session loads it again."
  (lispm-test-env
    (let* ((user-skills (expand-file-name "user-skills/" project))
           (lispm-skill-directories (list user-skills))
           (default-directory project)
           (agent (lispm-start))
           (code "(defun lispm-test-shout (text) (upcase text))
(lispm-deftool shout_tool ((text string \"What to shout.\")) \"Shout TEXT.\"
  (lispm-test-shout text))"))
      (setf (lispm-agent-policy agent) '((exec . auto) (write . auto)))
      (setq lispm-test--scripts
            `((assistant@project
               ,(lispm-test--msg "tool_use" (lispm-test--tool "t0" "search_tools"
                                                             '((query . "write a skill"))))
               ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "write_skill"
                                                             `((name . "shout")
                                                               (description . "Shout things.\nLoudly.")
                                                               (instructions . "Use shout_tool.\n\n* Care\nNot too often.")
                                                               (code . ,code)
                                                               (why . "To keep the tool."))))
               ,(lispm-test--msg "tool_use" (lispm-test--tool "t2" "shout_tool" '((text . "hi"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (unwind-protect
          (let ((file (expand-file-name "shout.org" user-skills)))
            (lispm-tell agent "Keep the shout tool")
            ;; Asked, whatever the policy says, with the file it would be.
            (should (lispm-test--wait (lispm-test--previewed agent)))
            (should-not (file-exists-p file))
            (should (string-match-p "^\\*\\*\\* Preview\n#\\+begin_src diff\n\\(?:.*\n\\)*\\+#\\+description: Shout things\\. Loudly\\.$"
                                    (lispm-test--transcript agent)))
            (lispm-resolve agent "t1" 'approve)
            (should (lispm-test--wait (lispm-test--idle-p agent)))
            (should (equal (lispm-test--file user-skills "shout.org")
                           (concat "#+title: shout\n#+description: Shout things. Loudly.\n\n"
                                   "Use shout_tool.\n\n* Care\nNot too often.\n\n* The code\n\n"
                                   "#+begin_src emacs-lisp :lispm load\n" code "\n#+end_src\n")))
            (let ((transcript (lispm-test--transcript agent)))
              (should (string-match-p "^Skill shout loaded; tools now available: shout_tool\\.$" transcript))
              (should (string-match-p "^Saved as .*/user-skills/shout\\.org: " transcript))
              (should (string-match-p "^HI$" transcript)))
            (let ((requests (reverse lispm-test--requests)))
              ;; Deferred: found with search_tools first.
              (should-not (member "write_skill" (lispm-test--tool-names (nth 0 requests))))
              (should (member "write_skill" (lispm-test--tool-names (nth 1 requests))))
              (should-not (member "shout_tool" (lispm-test--tool-names (nth 1 requests))))
              (should (member "shout_tool" (lispm-test--tool-names (nth 2 requests)))))
            ;; Deferred: another agent does not carry it until it loads the skill.
            (should (lispm-tool-deferred (lispm-get-tool "shout_tool")))
            (should-not (member "shout_tool" (mapcar #'lispm-tool-name
                                                     (lispm-agent-tools* (lispm-defagent other :root project)))))
            (should (equal (plist-get (lispm-skills-find "shout" agent) :file) file))
            ;; A resumed session loads it again.
            (let ((session (buffer-file-name (lispm-agent-buffer agent))))
              (with-current-buffer (lispm-agent-buffer agent) (save-buffer))
              (lispm-retire agent)
              (fmakunbound 'lispm-test-shout)
              (remhash "shout_tool" lispm-tools--registry)
              (let ((revived (lispm-resume-file session)))
                (should (fboundp 'lispm-test-shout))
                (should (member "shout_tool" (mapcar #'lispm-tool-name (lispm-agent-tools* revived)))))))
        (remhash "shout_tool" lispm-tools--registry)
        (fmakunbound 'lispm-test-shout)))))

(ert-deftest lispm-test-write-skill-checks ()
  "write_skill always asks, refuses bad names and skills it would not replace,
and saves nothing whose code fails or does not read; a skill whose code does
not read is loaded without it."
  (lispm-test-env
    (let* ((user-skills (expand-file-name "user-skills/" project))
           (lispm-skill-directories (list lispm-skills-builtin user-skills))
           (agent (lispm-defagent tester :root project :policy '((exec . auto))))
           (tool (lispm-get-tool "write_skill"))
           (input (lambda (name &optional code)
                    `((name . ,name) (description . "Does things.") (instructions . "How.")
                      ,@(and code `((code . ,code))))))
           (write (lambda (name &optional code)
                    (lispm-test--call agent "write_skill" (funcall input name code)))))
      (unwind-protect
          (progn
            ;; No policy lets it run unasked, nor does approving one call the next.
            (should (eq (lispm-tool-action agent tool (funcall input "x")) 'ask))
            (should (equal (lispm-tools-allowance tool '((name . "x") (why . "y")))
                           '("write_skill" (name . "x"))))
            (should (eq (lispm-tool-action (lispm-defagent t2 :root project :policy '((exec . deny)))
                                           tool (funcall input "x"))
                        'deny))
            (dolist (name '("../evil" "a/b" "Web" "" ".hidden"))
              (let ((result (funcall write name)))
                (should (cdr result))
                (should (string-match-p "\\`The name of a skill is" (car result)))))
            (should-not (directory-files-recursively (expand-file-name "../" user-skills) "evil"))
            ;; One of LispM's own, or of the project, is not replaced.
            (should (string-match-p "\\`There is a skill named web already" (car (funcall write "web"))))
            (lispm-test--write (expand-file-name ".lispm/skills/mine.org" project) "#+title: Mine\n")
            (should (string-match-p "\\`There is a skill named mine already" (car (funcall write "mine"))))
            ;; Code that fails is not saved; what it defined first is the agent's, deferred.
            (let ((result (funcall write "broken" "(lispm-deftool lispm_test_half () \"Half.\" 1)\n(error \"Boom\")")))
              (should (cdr result))
              (should (string-match-p "\\`The code of skill broken failed, so the skill was not saved: Boom"
                                      (car result)))
              (should-not (file-exists-p (expand-file-name "broken.org" user-skills)))
              (should (lispm-tool-deferred (lispm-get-tool "lispm_test_half")))
              (should (member "lispm_test_half" (lispm-agent-loaded-tools agent))))
            ;; Nor code that does not read, which is not evaluated at all.
            (let ((result (funcall write "open" "(defun lispm-test-first () 1)\n(defun lispm-test-open ()")))
              (should (string-match-p "\\`Skill open was not saved: The code does not read: the form at its line 2"
                                      (car result)))
              (should-not (fboundp 'lispm-test-first))
              (should-not (file-exists-p (expand-file-name "open.org" user-skills))))
            ;; A skill found so, written by hand, is loaded without its code.
            (lispm-test--write (expand-file-name "unread.org" user-skills)
                               (concat "#+title: Unread\n#+description: Does things.\n\nText.\n\n"
                                       "#+begin_src emacs-lisp :lispm load\n(defun lispm-test-first () 1)\n"
                                       "(defun lispm-test-unread ()\n#+end_src\n"))
            (should (string-match-p (concat "\\`Skill unread loaded (its code was not evaluated: The code "
                                            "does not read: the form at its line 2 is not closed)\\.\n\nText\\.")
                                    (car (lispm-test--call agent "skill" '((name . "unread"))))))
            (should-not (fboundp 'lispm-test-first))
            ;; Written again, a skill is replaced, previewed against what it was.
            (should-not (cdr (funcall write "twice" "(defun lispm-test-twice () 1)")))
            (should (string-match-p "^-(defun lispm-test-twice () 1)\n\\+(defun lispm-test-twice () 2)$"
                                    (let ((lispm-current-agent agent))
                                      (lispm-tool-preview-text
                                       tool (funcall input "twice" "(defun lispm-test-twice () 2)")))))
            (should-not (cdr (funcall write "twice" "(defun lispm-test-twice () 2)")))
            (should (= (lispm-test-twice) 2)))
        (remhash "lispm_test_half" lispm-tools--registry)
        (fmakunbound 'lispm-test-twice)))))

(ert-deftest lispm-test-eval-defines-tools ()
  "A tool an agent defines with eval_elisp is its own at once, deferred: in no other's core layer.
Defined before an error, it is too; a core tool defined again stays core."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project :policy '((exec . auto))))
          (code "(lispm-deftool lispm_test_made () \"Made by an agent.\" \"made\") :defined"))
      (unwind-protect
          (progn
            (setq lispm-test--scripts
                  `((tester ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "eval_elisp" `((code . ,code))))
                            ,(lispm-test--msg "tool_use" (lispm-test--tool "t2" "lispm_test_made" nil))
                            ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))
                    (other ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "search_tools"
                                                                         '((query . "select:lispm_test_made"))))
                           ,(lispm-test--msg "end_turn" (lispm-test--text "Found.")))))
            (lispm-tell agent "Make a tool")
            (should (lispm-test--wait (lispm-test--idle-p agent)))
            (let ((requests (reverse lispm-test--requests)))
              (should-not (member "lispm_test_made" (lispm-test--tool-names (nth 0 requests))))
              ;; Added after the others: the request prefix changes once.
              (should (equal (seq-take (lispm-test--tool-names (nth 1 requests))
                                       (length (lispm-test--tool-names (nth 0 requests))))
                             (lispm-test--tool-names (nth 0 requests))))
              (should (member "lispm_test_made" (lispm-test--tool-names (nth 1 requests)))))
            (let ((transcript (lispm-test--transcript agent)))
              (should (string-match-p "^=> :defined\n\nTools now available: lispm_test_made\\.$" transcript))
              (should (string-match-p "^made$" transcript)))
            (should (lispm-tool-deferred (lispm-get-tool "lispm_test_made")))
            ;; Another agent does not carry it, but finds it.
            (let ((other (lispm-defagent other :root project)))
              (should-not (member "lispm_test_made" (mapcar #'lispm-tool-name (lispm-agent-tools* other))))
              (lispm-tell other "Find it")
              (should (lispm-test--wait (lispm-test--idle-p other)))
              (should (member "lispm_test_made" (lispm-test--tool-names (car lispm-test--requests)))))
            ;; Defined before an error, it is the agent's all the same.
            (let ((result (lispm-test--call agent "eval_elisp"
                                            '((code . "(lispm-deftool lispm_test_half () \"Half.\" 1) (error \"Boom\")")))))
              (should (cdr result))
              (should (string-match-p "\\`Boom\n" (car result)))
              (should (string-match-p "^Tools now available: lispm_test_half\\.$" (car result)))
              (should (lispm-tool-deferred (lispm-get-tool "lispm_test_half")))
              (should (member "lispm_test_half" (lispm-agent-loaded-tools agent))))
            ;; A tool of the core layer, defined again, stays there.
            (lispm-deftool lispm_test_core () "A tool of the user's." "one")
            (should (equal (car (lispm-test--call agent "eval_elisp"
                                                  '((code . "(lispm-deftool lispm_test_core () \"Again.\" \"two\")
                                                             (funcall (lispm-tool-function (lispm-get-tool \"lispm_test_core\")))"))))
                           "=> two"))
            (should-not (lispm-tool-deferred (lispm-get-tool "lispm_test_core"))))
        (dolist (name '("lispm_test_made" "lispm_test_half" "lispm_test_core"))
          (remhash name lispm-tools--registry))))))

(ert-deftest lispm-test-agent-aware-schemas ()
  "A tool's description computed for the request sees the agent, also when loaded later.
The tool comes from a source prepared asynchronously, as a server that
starts is, so its schema is made outside the call that loaded it."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (lispm-tool-sources
            (list (lambda ()
                    (list (list :name "late" :description "A source that takes a moment."
                                :pending t
                                :prepare (lambda (callback) (run-at-time 0.01 nil callback nil))
                                :provides (lambda (name) (equal name "whose_tool"))))))))
      (lispm-register-tool
       (lispm-tool--create
        :name "whose_tool" :deferred t :permission 'read
        :description (lambda () (format "For %s." (and lispm-current-agent
                                                       (lispm-agent-name lispm-current-agent))))
        :input-schema '((type . "object") (properties))
        :function (lambda (_input) "mine")))
      (unwind-protect
          (progn
            (setq lispm-test--scripts
                  `((tester ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "search_tools"
                                                                           '((query . "select:whose_tool"))))
                            ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
            (lispm-tell agent "Find whose_tool")
            (should (lispm-test--wait (lispm-test--idle-p agent)))
            (let* ((last (car lispm-test--requests))
                   (tool (seq-find (lambda (tool) (equal (alist-get 'name tool) "whose_tool"))
                                   (alist-get 'tools last))))
              (should (equal (alist-get 'description tool) "For tester."))))
        (remhash "whose_tool" lispm-tools--registry)))))

(ert-deftest lispm-test-web-skill ()
  "The web skill searches and reads pages (here through url.el, from a local server)."
  (lispm-test-env
    (let* ((server (make-process :name "lispm-test-web" :buffer (generate-new-buffer " *web*")
                                 :command (list "python3" "-u" "-m" "http.server" "0" "--bind" "127.0.0.1"
                                                "--directory" (expand-file-name "web" lispm-test--dir))
                                 :noquery t))
           (agent (lispm-defagent tester "Test agent." :root project :policy '((web . auto))))
           port)
      (unwind-protect
          (progn
            (should (lispm-test--wait (lambda ()
                                        (with-current-buffer (process-buffer server)
                                          (goto-char (point-min))
                                          (when (re-search-forward "port \\([0-9]+\\)" nil t)
                                            (setq port (match-string 1)))))))
            (should (seq-some (lambda (entry)
                                (string-match-p "^- skill web:" (plist-get entry :line)))
                              (cdr (lispm-tools-discover agent "javascript" 5))))
            (should (string-match-p "tools now available: web_act, web_fetch, web_search"
                                    (car (lispm-test--call agent "skill" '((name . "web"))))))
            (let ((lispm-web-search-url (format "http://127.0.0.1:%s/search.html?q=%%s" port))
                  (lispm-web-chrome-program nil)
                  result)
              (let ((lispm-current-agent agent))
                (lispm-tool-invoke (lispm-get-tool "web_search") '((query . "lisp machine"))
                                   (lambda (text errorp &rest _) (setq result (cons text errorp)))))
              (should (lispm-test--wait (lambda () result)))
              (should (equal (car result)
                             (concat "Lisp machine - Wikipedia\nhttps://en.wikipedia.org/wiki/Lisp_machine\n"
                                     "Lisp machines were general-purpose computers designed to run Lisp.\n\n"
                                     "Genera\nhttps://example.org/genera\nThe Symbolics operating system.")))
              (setq result nil)
              (let ((lispm-current-agent agent))
                (lispm-tool-invoke (lispm-get-tool "web_fetch")
                                   `((url . ,(format "http://127.0.0.1:%s/page.html" port)))
                                   (lambda (text errorp &rest _) (setq result (cons text errorp)))))
              (should (lispm-test--wait (lambda () result)))
              (let ((page (car result)))
                (should (string-match-p "\\`Title: Lisp Machines\nURL: http://127\\.0\\.0\\.1:[0-9]+/page\\.html\n" page))
                (should (string-match-p "Chaosnet" page))
                (should (string-match-p "历史上的 Lisp 机器" page))
                ;; The readable part, not the navigation; its links, absolute.
                (should-not (string-match-p "Privacy" (car (split-string page "\n\nLinks:\n"))))
                (should (string-match-p (format "^\\[[0-9]+\\] Genera: http://127\\.0\\.0\\.1:%s/genera\\.html$" port)
                                        page)))
              ;; When wait_for or script is asked without graphical WebKit or Chrome, the fallback is noted.
              (setq result nil)
              (let ((lispm-current-agent agent))
                (lispm-tool-invoke (lispm-get-tool "web_fetch")
                                   `((url . ,(format "http://127.0.0.1:%s/page.html" port))
                                     (wait_for . "#ready"))
                                   (lambda (text errorp &rest _) (setq result (cons text errorp)))))
              (should (lispm-test--wait (lambda () result)))
              (should (string-match-p "\\[Fetched with url\\.el without JavaScript:" (car result)))
              ;; When WebKit is unavailable and headless Chrome is available, it falls back to Chrome.
              (let ((fake-chrome (expand-file-name "fake-chrome.sh" project)))
                (with-temp-file fake-chrome
                  (insert "#!/bin/sh\nprintf '<html><head><title>Chrome Fallback</title></head><body><main><p>Rendered by headless Chrome.</p></main></body></html>'\n"))
                (set-file-modes fake-chrome #o755)
                (setq result nil)
                (let ((lispm-current-agent agent)
                      (lispm-web-chrome-program fake-chrome))
                  (lispm-tool-invoke (lispm-get-tool "web_fetch")
                                     `((url . ,(format "http://127.0.0.1:%s/page.html" port)))
                                     (lambda (text errorp &rest _) (setq result (cons text errorp)))))
                (should (lispm-test--wait (lambda () result)))
                (should (string-match-p "Title: Chrome Fallback" (car result)))
                (should (string-match-p "Rendered by headless Chrome\\." (car result))))))
        (delete-process server)
        (kill-buffer (process-buffer server))
        (remhash "web_search" lispm-tools--registry)
        (remhash "web_fetch" lispm-tools--registry)
        (remhash "web_act" lispm-tools--registry)))))

(ert-deftest lispm-test-web-skill-holds-callbacks ()
  "WebKit's script callback and page are held until a while after the page closes.
On macOS nothing else keeps them from the garbage collector (see
skills/web.org).  Batch Emacs makes no xwidgets: stubs stand in."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (page (make-symbol "xwidget"))
           (html "<html><head><title>Example</title></head><body><p>Hello</p></body></html>")
           (held-p (lambda (object) (seq-some (lambda (held) (memq object held)) lispm-web--held)))
           ;; The skill's code, evaluated, calls the stubbed primitives by
           ;; name: native trampolines for them would only cost seconds.
           (native-comp-enable-subr-trampolines nil)
           scripts results)
      (unwind-protect
          (progn
            (lispm-test--call agent "skill" '((name . "web")))
            (cl-letf (((symbol-function 'lispm-web--webkit-p) #'always)
                      ((symbol-function 'make-xwidget) (lambda (&rest _) page))
                      ((symbol-function 'xwidget-put) #'ignore)
                      ((symbol-function 'xwidget-webkit-goto-uri) #'ignore)
                      ((symbol-function 'xwidget-webkit-uri) (lambda (_) "https://example.org/"))
                      ((symbol-function 'xwidget-webkit-estimated-load-progress) (lambda (_) 1.0))
                      ((symbol-function 'xwidget-webkit-title) (lambda (_) "Example"))
                      ((symbol-function 'kill-xwidget) #'ignore)
                      ((symbol-function 'xwidget-webkit-execute-script)
                       (lambda (_xwidget _script fun) (push fun scripts))))
              (let ((lispm-web-settle 0)
                    (lispm-web--hold-seconds 0.5))
                ;; The page answers: it is read, and still held once closed.
                (lispm-web-dom "https://example.org/" (lambda (&rest args) (push args results)))
                (should (lispm-test--wait (lambda () scripts)))
                (should (funcall held-p (car scripts)))
                (funcall (car scripts) html)
                (should (equal (cdar results) '("https://example.org/" "Example" nil)))
                (should (funcall held-p (car scripts)))
                (should (funcall held-p page))
                (should (lispm-test--wait (lambda () (not (funcall held-p (car scripts))))))
                (should-not (funcall held-p page))
                ;; The deadline passes first: the page fails, and its answer,
                ;; coming late, is still held and changes nothing.
                (setq scripts nil results nil)
                (lispm-web-dom "https://example.org/" (lambda (&rest args) (push args results)))
                (should (lispm-test--wait (lambda () scripts)))
                (let ((now (symbol-function 'float-time)))
                  (cl-letf (((symbol-function 'float-time)
                             (lambda (&optional time) (if time (funcall now time) (+ (funcall now) 11)))))
                    (should (lispm-test--wait (lambda () results)))))
                (should (equal (car results) '(nil "https://example.org/" nil "The page did not give its HTML.")))
                (should (funcall held-p (car scripts)))
                (funcall (car scripts) html)
                (should (= (length results) 1))
                (should (lispm-test--wait (lambda () (not (funcall held-p (car scripts))))))
                ;; wait_for polls until the selector matches, then script runs before reading the DOM.
                (setq scripts nil results nil)
                (lispm-web-dom "https://example.org/" (lambda (&rest args) (push args results))
                               "#ready" "21 * 2")
                (should (lispm-test--wait (lambda () scripts)))
                ;; First poll answers "0" (not yet matched); next poll answers "1".
                (funcall (car scripts) "0")
                (should (lispm-test--wait (lambda () (= (length scripts) 2))))
                (funcall (car scripts) "1")
                (should (= (length scripts) 3))
                (funcall (car scripts) (json-encode (vector "42" html)))
                (should (equal (cdar results) '("https://example.org/" "Example" nil "42")))
                (should (lispm-test--wait (lambda () (null lispm-web--held))))
                ;; web_act drives a live session with window.__lme and formats interactive elements.
                (setq scripts nil results nil)
                (lispm-web-act (lambda (&rest args) (push args results))
                               :url "https://example.org/"
                               :action "fill" :target "1" :value "Alice")
                (should (lispm-test--wait (lambda () scripts)))
                (funcall (car scripts) "Filled [1] field \"Username\"")
                (should (lispm-test--wait (lambda () (= (length scripts) 2))))
                (funcall (car scripts)
                         (json-encode
                          (vector "https://example.org/" "Example" html
                                  (vector '((id . 1) (kind . "field") (label . "Username") (value . "Alice") (x . 120) (y . 45))
                                          '((id . 2) (kind . "button") (label . "Sign in") (x . 240) (y . 45))))))
                (should (equal (nth 4 (car results)) "Filled [1] field \"Username\""))
                (should (string-match-p "\\[1\\] field \"Username\" (value=\"Alice\") @(120,45)"
                                        (lispm-web--format-elements (nth 5 (car results)))))
                (should (= (length (lispm-web--cdp-mouse-steps 120 45 "left" 1)) 3))
                (should (= (length (lispm-web--cdp-mouse-steps 120 45 "left" 2)) 5))
                (should (seq-some (lambda (step) (equal (car step) "Input.insertText"))
                                  (lispm-web--cdp-text-steps "Alice" t)))
                (lispm-web-close-session)
                (should (lispm-test--wait (lambda () (null lispm-web--held)))))))
        (remhash "web_search" lispm-tools--registry)
        (remhash "web_fetch" lispm-tools--registry)
        (remhash "web_act" lispm-tools--registry)))))

(ert-deftest lispm-test-run-shell ()
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project)) result)
      (let ((lispm-current-agent agent))
        (lispm-tool-invoke (lispm-get-tool "run_shell") '((command . "pwd; echo hi; exit 3"))
                           (lambda (text errorp) (setq result (cons text errorp)))))
      (should (lispm-test--wait (lambda () result)))
      (should (string-match-p "project/?\nhi\n\n?\\[exit status 3\\]" (car result)))
      (setq result nil)
      (let ((lispm-current-agent agent))
        (lispm-tool-invoke (lispm-get-tool "run_shell")
                           '((command . "sleep 30 & echo $! > child.pid; wait") (timeout . 1))
                           (lambda (text errorp) (setq result (cons text errorp)))))
      (should (lispm-test--wait (lambda () result) 5))
      (should (string-match-p "timeout" (car result)))
      (should (cdr result))
      (let ((child (string-to-number (lispm-test--file project "child.pid"))))
        (should (> child 0))
        (should (lispm-test--wait (lambda () (not (eql 0 (signal-process child 0)))) 2)))
      ;; Asynchronous completion defers delivery out of the sentinel stack frame,
      ;; and an error in `lispm-tools-revert-changed' never drops `done'.
      (let (callback result in-sentinel revert-in-sentinel)
        (cl-letf (((symbol-function 'lispm-tools-revert-changed)
                   (lambda (_root)
                     (setq revert-in-sentinel in-sentinel)
                     (signal 'file-error '("Forbidden reentrant call of Tramp")))))
          (let ((lispm-tools--registry (copy-hash-table lispm-tools--registry))
                (lispm-current-agent agent))
            (lispm-register-tool
             (lispm-tool--create :name "lispm_test_async_shell"
                                 :description "Async test tool."
                                 :input-schema '((type . "object") (properties))
                                 :permission 'shell :async t
                                 :function (lambda (done _input)
                                             (setq callback done))))
            (lispm-tool-invoke (lispm-get-tool "lispm_test_async_shell") nil
                               (lambda (text errorp) (setq result (cons text errorp))))
            (should-not result)
            (setq in-sentinel t)
            (funcall callback "ok" nil)
            (should-not result)
            (setq in-sentinel nil)
            (should (lispm-test--wait (lambda () result) 2))
            (should (equal result '("ok" . nil)))
            (should-not revert-in-sentinel)))))))

(provide 'lispm-skills-test)
;;; lispm-skills-test.el ends here
