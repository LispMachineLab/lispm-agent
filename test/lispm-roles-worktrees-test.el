;;; lispm-roles-worktrees-test.el --- Tests for role files, skill install, worktrees, and collab  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for role files, skill install, worktrees, and collab.

;;; Code:

(require 'lispm-test-helpers)

;;;; Role files

(ert-deftest lispm-test-role-files ()
  "A role file defines a role: its keywords Lisp data, the text after them its instructions.
An earlier directory's file hides a later one's.  A file that is no role file, names
a backend or a model, or names a role defined in Lisp is left out; a role whose file
is gone is removed."
  (lispm-test-env
    (let* ((first (expand-file-name "../roles/" project))
           (second (expand-file-name "../more-roles/" project))
           (lispm-role-directories (list first second (expand-file-name "../nowhere/" project)))
           (reviewer (expand-file-name "reviewer.org" first))
           (problem (lambda (file text)
                      (cadr (should-error (lispm-roles--read (expand-file-name file first) text)
                                          :type 'user-error)))))
      ;; No directory is no error.
      (should-not (lispm-load-roles))
      (lispm-test--write reviewer
                         (concat "#+title: Reviewer\n#+description: Reviews changes.\n"
                                 "#+tools: (read_file \"search_files\")\n#+policy: ((write . deny))\n"
                                 "#+effort: high\n\nPoint out bugs.\n\n* Style\nBe brief.\n"))
      (lispm-test--write (expand-file-name "reviewer.org" second) "#+description: Hidden.\n")
      (lispm-test--write (expand-file-name "helper.org" second) "#+DESCRIPTION: Helps.\n#+effort: \"max\"\n")
      (lispm-test--write (expand-file-name "broken.org" first) "#+tools: (read_file\n")
      (lispm-test--write (expand-file-name "modeled.org" first) "#+model: \"some-model\"\n\nText.\n")
      (lispm-test--write (expand-file-name "assistant.org" first) "#+description: Not this one.\n")
      (lispm-test--write (expand-file-name "Shout.org" first) "#+description: Not this name.\n")
      (lispm-test--write (expand-file-name "notes.txt" first) "No role.\n")
      (should (equal (lispm-load-roles) '(reviewer helper)))
      (let ((role (lispm-get-role 'reviewer)))
        (should (equal (lispm-role-description role) "Reviews changes."))
        (should (equal (lispm-role-instructions role) "Point out bugs.\n\n* Style\nBe brief."))
        (should (equal (lispm-role-tools role) '(read_file "search_files")))
        (should (equal (lispm-role-policy role) '((write . deny))))
        (should (equal (lispm-role-effort role) "high"))
        (should-not (or (lispm-role-backend role) (lispm-role-model role)))
        (should (equal (lispm-role-file role) reviewer)))
      (let ((helper (lispm-get-role 'helper)))
        (should (equal (lispm-role-description helper) "Helps."))
        (should (eq (lispm-role-tools helper) t))
        (should (equal (lispm-role-effort helper) "max"))
        (should-not (lispm-role-instructions helper)))
      (should-not (seq-some (lambda (name) (lispm-get-role name t)) '(broken modeled Shout)))
      (should-not (lispm-role-file 'assistant))
      (should (equal (lispm-role-description (lispm-get-role 'assistant))
                     "A general assistant for whatever the user is doing in Emacs."))
      (should (string-match-p "#\\+tools: is not Lisp data" (funcall problem "x.org" "#+tools: (read_file\n")))
      (should (string-match-p "#\\+tools: is more than one Lisp object" (funcall problem "x.org" "#+tools: (a) (b)\n")))
      (should (string-match-p "#\\+tools: is t, for every tool, or a list" (funcall problem "x.org" "#+tools: 3\n")))
      (should (string-match-p "#\\+policy: is an alist" (funcall problem "x.org" "#+policy: ((write . maybe))\n")))
      (should (string-match-p "#\\+effort: is an effort level" (funcall problem "x.org" "#+effort: 3\n")))
      (should (string-match-p "#\\+backend: a role file names no backend or model"
                              (funcall problem "x.org" "#+backend: openai\n")))
      (should (string-match-p "#\\+title: is there twice" (funcall problem "x.org" "#+title: A\n#+title: B\n")))
      (should (string-match-p "\\`The name of a role is" (funcall problem "Shout.org" "")))
      (should (string-match-p "\\`A role file is NAME\\.org" (funcall problem "notes.txt" "")))
      ;; Its agents have what it says, and the user's model.
      (let ((agent (lispm-make-agent 'reviewer project)))
        (should (equal (lispm-agent-effort* agent) "high"))
        (should (equal (lispm-agent-model* agent) "test-model"))
        (should (equal (mapcar #'lispm-tool-name (lispm-agent-tools* agent)) '("read_file" "search_files")))
        (should (eq (lispm-policy-action agent 'write) 'deny))
        ;; Defined again in Lisp, the role is no longer its file's, nor loaded from it again.
        (lispm-defrole reviewer "In Lisp.")
        (should-not (lispm-role-file 'reviewer))
        (should (equal (lispm-load-roles) '(helper)))
        (should (equal (lispm-role-description (lispm-get-role 'reviewer)) "In Lisp."))
        (should (equal (lispm-agent-description agent) "In Lisp.")))
      ;; A role whose file is gone is removed.
      (delete-file (expand-file-name "helper.org" second))
      (should-not (lispm-load-roles))
      (should-not (lispm-get-role 'helper t))
      ;; Set with Customize, the directories are loaded again.
      (let ((third (expand-file-name "../third-roles/" project)))
        (lispm-test--write (expand-file-name "tester.org" third) "#+description: Tests.\n")
        (funcall (get 'lispm-role-directories 'custom-set) 'lispm-role-directories (list third))
        (should (equal (lispm-role-file 'tester) (expand-file-name "tester.org" third)))))))

(ert-deftest lispm-test-install-role ()
  "A role file is installed in the first role directory, and registered at once.
It is shown first, or the diff against the role file it replaces, and asked about;
with NOCONFIRM it is not.  What is installed is the text shown.  A role defined in
Lisp is not replaced, nor is a file that is no role file installed."
  (lispm-test-env
    (let* ((roles (expand-file-name "../roles/" project))
           (lispm-role-directories (list roles (expand-file-name "../more-roles/" project)))
           (download (expand-file-name "../download/" project))
           (source (expand-file-name "reviewer.org" download))
           (target (expand-file-name "reviewer.org" roles))
           (text "#+title: Reviewer\n#+description: Reviews changes.\n#+tools: (read_file)\n\nPoint out bugs.\n")
           (better (string-replace "Point out bugs." "Point out every bug." text))
           (answer nil)
           asked shown)
      (lispm-test--write source text)
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (prompt)
                   (push prompt asked)
                   (setq shown (with-current-buffer "*LispM role*"
                                 (buffer-substring-no-properties (point-min) (point-max))))
                   (if (functionp answer) (funcall answer) answer))))
        ;; Refused, nothing is installed.
        (should (string-match-p "\\`The role reviewer was not installed"
                                (cadr (should-error (lispm-install-role source) :type 'user-error))))
        (should (equal asked '("Install the role reviewer, as shown? ")))
        (should (equal shown text))
        (should-not (file-exists-p target))
        (should-not (lispm-get-role 'reviewer t))
        (setq answer t)
        (should (eq (lispm-install-role source) 'reviewer))
        (should (equal (lispm-test--disk target) text))
        (should (equal (lispm-role-file 'reviewer) target))
        (should (equal (lispm-role-instructions (lispm-get-role 'reviewer)) "Point out bugs."))
        ;; Replacing it shows the diff; its live agents take the new role on.
        (let ((agent (lispm-make-agent 'reviewer project)))
          (lispm-test--write source better)
          (setq asked nil)
          (should (eq (lispm-install-role source) 'reviewer))
          (should (equal asked '("Replace the role reviewer, as shown? ")))
          (should (string-match-p "^-Point out bugs\\.\n\\+Point out every bug\\.$" shown))
          (should (equal (lispm-test--disk target) better))
          (should (equal (lispm-agent-instructions agent) "Point out every bug.")))
        ;; What is installed is what was shown, whatever the file holds meanwhile.
        (lispm-test--write source text)
        (setq answer (lambda () (lispm-test--write source "#+description: Changed.\n") t))
        (lispm-install-role source)
        (should (equal (lispm-test--disk target) text)))
      ;; With NOCONFIRM nothing is asked.
      (lispm-test--write (expand-file-name "helper.org" download) "#+description: Helps.\n")
      (lispm-test--never-asking
        (should (eq (lispm-install-role (expand-file-name "helper.org" download) t) 'helper)))
      (should (file-exists-p (expand-file-name "helper.org" roles)))
      ;; A role defined in Lisp is not replaced.
      (lispm-defrole coder "In Lisp.")
      (dolist (name '("coder" "assistant"))
        (let ((file (expand-file-name (concat name ".org") download)))
          (lispm-test--write file "#+description: A role file.\n")
          (should (string-match-p (format "\\`There is a role named %s already, defined in Lisp" name)
                                  (cadr (should-error (lispm-test--never-asking (lispm-install-role file t))
                                                      :type 'user-error))))
          (should-not (file-exists-p (expand-file-name (concat name ".org") roles)))))
      (should (equal (lispm-role-description (lispm-get-role 'coder)) "In Lisp."))
      (lispm-test--write (expand-file-name "notes.txt" download) "#+description: No role.\n")
      (should-error (lispm-install-role (expand-file-name "notes.txt" download) t) :type 'user-error)
      ;; An installed role is loaded again whenever LispM loads.
      (lispm-unregister-role 'reviewer)
      (should-not (lispm-get-role 'reviewer t))
      (should (equal (lispm-load-roles) '(helper reviewer)))
      (should (equal (lispm-role-instructions (lispm-get-role 'reviewer)) "Point out bugs.")))))

(ert-deftest lispm-test-delete-role ()
  "Deleting a role deletes its file from every role directory, and unregisters it.
Live agents of the role keep what they had from it.  A role defined in Lisp, the
default role and one there is none of are not deleted; interactively, it asks first."
  (lispm-test-env
    (let* ((roles (expand-file-name "../roles/" project))
           (later (expand-file-name "../more-roles/" project))
           (lispm-role-directories (list roles later))
           (problem (lambda (name)
                      (cadr (should-error (lispm-test--never-asking (lispm-delete-role name))
                                          :type 'user-error)))))
      (lispm-test--write (expand-file-name "reviewer.org" roles) "#+description: Reviews.\n\nPoint out bugs.\n")
      (lispm-test--write (expand-file-name "reviewer.org" later) "#+description: Hidden.\n")
      (lispm-test--write (expand-file-name "helper.org" roles) "#+description: Helps.\n")
      (should (equal (lispm-load-roles) '(helper reviewer)))
      (let ((agent (lispm-make-agent 'reviewer project)))
        ;; Asked interactively; refused, nothing is deleted.
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil)))
          (should-error (funcall-interactively #'lispm-delete-role 'reviewer) :type 'user-error))
        (should (file-exists-p (expand-file-name "reviewer.org" roles)))
        (should (lispm-get-role 'reviewer t))
        (lispm-test--never-asking
          (should (eq (lispm-delete-role "reviewer") 'reviewer)))
        (should-not (lispm-get-role 'reviewer t))
        (should-not (lispm-role-file 'reviewer))
        (should-not (file-exists-p (expand-file-name "reviewer.org" roles)))
        (should-not (file-exists-p (expand-file-name "reviewer.org" later)))
        (should (equal (lispm-agent-description agent) "Reviews."))
        (should (equal (lispm-agent-instructions agent) "Point out bugs."))
        (should-error (lispm-make-agent 'reviewer project) :type 'user-error))
      (lispm-defrole coder "In Lisp.")
      (should (string-match-p "\\`The role assistant is LispM" (funcall problem 'assistant)))
      (should (string-match-p "\\`The role coder is defined in Lisp" (funcall problem 'coder)))
      (should (string-match-p "\\`No role named nobody" (funcall problem 'nobody)))
      (let ((lispm-default-role 'helper))
        (should (string-match-p "\\`The role helper is .lispm-default-role" (funcall problem 'helper))))
      (should (lispm-get-role 'coder t))
      (should (equal (lispm-role-file 'helper) (expand-file-name "helper.org" roles)))
      (should (file-exists-p (expand-file-name "helper.org" roles))))))

;;;; Installing skills

(defun lispm-test--shown (name)
  "The text of the buffer NAME, which is then killed; nil if there is none."
  (when-let* ((buffer (get-buffer name)))
    (prog1 (with-current-buffer buffer (buffer-substring-no-properties (point-min) (point-max)))
      (kill-buffer buffer))))

(ert-deftest lispm-test-install-skill ()
  "A skill, a file or a directory, is installed among the user's skills, and so trusted.
Its code is shown first, or the diff against the skill it replaces, and asked about;
with NOCONFIRM it is not.  Code changed meanwhile is not installed, nor is code that
does not read, a skill named as one of LispM's own, or one badly named."
  (lispm-test-env
    (let* ((user-skills (expand-file-name "../user-skills/" project))
           (lispm-skill-directories (list lispm-skills-builtin user-skills))
           (lispm-write-skill-directory nil)
           (download (expand-file-name "../download/" project))
           (greet (expand-file-name "greet.org" download))
           (greet-text (concat "#+title: Greet\n#+description: Greet people.\n\nUse it.\n\n"
                               "#+begin_src emacs-lisp :lispm load\n"
                               "(defun lispm-test-installed-greet () \"hi\")\n#+end_src\n"))
           (tools (expand-file-name "tools/" download))
           (installed (expand-file-name "tools/" user-skills))
           (agent (lispm-defagent tester :root project))
           (answer nil)
           asked)
      (lispm-test--write greet greet-text)
      (lispm-test--write (expand-file-name "SKILL.org" tools)
                         "#+description: Tools.\n\n#+begin_src emacs-lisp :lispm load\n(load \"helper\")\n#+end_src\n")
      (lispm-test--write (expand-file-name "helper.el" tools) "(setq lispm-test-x 1)\n")
      (lispm-test--write (expand-file-name "old.el" tools) "(setq lispm-test-y 1)\n")
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'yes-or-no-p)
                       (lambda (prompt)
                         (push prompt asked)
                         (if (functionp answer) (funcall answer) answer))))
              ;; Asked, showing its code; refused, nothing is installed.
              (should (string-match-p "\\`Skill greet was not installed"
                                      (cadr (should-error (lispm-install-skill greet) :type 'user-error))))
              (should (equal asked '("Install the skill greet, as shown? ")))
              (should (string-match-p "^(defun lispm-test-installed-greet () \"hi\")$"
                                      (lispm-test--shown "*LispM skill code*")))
              (should-not (file-exists-p (expand-file-name "greet.org" user-skills)))
              ;; Agreed, it is the user's skill, whose code agents evaluate unasked.
              (setq answer t)
              (should (equal (lispm-install-skill greet) "greet"))
              (should (equal (lispm-test--disk (expand-file-name "greet.org" user-skills)) greet-text))
              (let ((skill (lispm-skills-find "greet" agent)))
                (should (equal (plist-get skill :file) (expand-file-name "greet.org" user-skills)))
                (should (lispm-skill-trusted-p skill)))
              (should (string-prefix-p "Skill greet loaded."
                                       (car (lispm-test--call agent "skill" '((name . "greet"))))))
              (should (fboundp 'lispm-test-installed-greet))
              ;; A directory, with NOCONFIRM: nothing is asked.
              (lispm-test--never-asking
                (should (equal (lispm-install-skill tools t) "tools")))
              (should (equal (lispm-test--disk (expand-file-name "helper.el" installed)) "(setq lispm-test-x 1)\n"))
              (should (file-exists-p (expand-file-name "old.el" installed)))
              ;; Replacing it shows the diff, files beside it too, and replaces it whole.
              (lispm-test--write (expand-file-name "helper.el" tools) "(setq lispm-test-x 2)\n")
              (lispm-test--write (expand-file-name "data/new.txt" tools) "New.\n")
              (delete-file (expand-file-name "old.el" tools))
              (setq asked nil)
              (should (equal (lispm-install-skill tools) "tools"))
              (should (equal asked '("Replace the skill tools, as shown? ")))
              (let ((diff (lispm-test--shown "*LispM skill diff*")))
                (should (string-match-p "^\\+\\+\\+ b/tools/helper\\.el\n.*\n-(setq lispm-test-x 1)\n\\+(setq lispm-test-x 2)$"
                                        diff))
                (should (string-match-p "^\\+\\+\\+ b/tools/data/new\\.txt$" diff))
                (should (string-match-p "^-(setq lispm-test-y 1)$" diff))
                (should-not (string-match-p "SKILL\\.org" diff)))
              (should (equal (lispm-test--disk (expand-file-name "helper.el" installed)) "(setq lispm-test-x 2)\n"))
              (should (file-exists-p (expand-file-name "data/new.txt" installed)))
              (should-not (file-exists-p (expand-file-name "old.el" installed)))
              ;; Nothing is left of the copy it was put in place from.
              (should-not (directory-files user-skills nil "\\`\\.[^.]"))
              ;; Code changed while the user was asked is not installed.
              (setq answer (lambda ()
                             (lispm-test--write (expand-file-name "helper.el" tools) "(setq lispm-test-x 3)\n")
                             t))
              (should (string-match-p "\\`The code of skill tools changed while you were asked"
                                      (cadr (should-error (lispm-install-skill tools) :type 'user-error))))
              (should (equal (lispm-test--disk (expand-file-name "helper.el" installed)) "(setq lispm-test-x 2)\n")))
            ;; A skill installed as a directory replaces the file of that name.
            (lispm-test--write (expand-file-name "again/greet/SKILL.org" download) "#+description: Greet again.\n")
            (lispm-test--never-asking
              (should (equal (lispm-install-skill (expand-file-name "again/greet/" download) t) "greet")))
            (should-not (file-exists-p (expand-file-name "greet.org" user-skills)))
            (should (equal (plist-get (lispm-skills-find "greet" agent) :description) "Greet again."))
            ;; What is not installed.
            (let ((problem (lambda (name text)
                             (let ((file (expand-file-name name download)))
                               (lispm-test--write file text)
                               (prog1 (cadr (should-error (lispm-test--never-asking (lispm-install-skill file t))))
                                 (should-not (file-exists-p (expand-file-name (file-name-nondirectory file)
                                                                              user-skills))))))))
              (should (string-match-p "\\`Skill open was not installed: The code does not read"
                                      (funcall problem "open.org" (concat "#+description: Open.\n\n"
                                                                          "#+begin_src emacs-lisp :lispm load\n"
                                                                          "(defun lispm-test-open ()\n#+end_src\n"))))
              (should (string-match-p "\\`There is a skill named web already"
                                      (funcall problem "web.org" "#+description: Mine.\n")))
              (should (string-match-p "\\`The name of a skill is" (funcall problem "Bad.org" "#+description: Bad.\n")))
              (should (string-match-p "\\`A skill is NAME\\.org" (funcall problem "notes.txt" "Notes.\n"))))
            (lispm-test--write (expand-file-name "empty/README.org" download) "#+description: None.\n")
            (should (string-match-p "holds no SKILL\\.org"
                                    (cadr (should-error (lispm-install-skill (expand-file-name "empty/" download) t)
                                                        :type 'user-error))))
            (should-not (file-exists-p (expand-file-name "empty" user-skills))))
        (fmakunbound 'lispm-test-installed-greet)))))

(ert-deftest lispm-test-delete-skill ()
  "Deleting a skill deletes it from the user's skills, a file or a directory.
One of LispM's own, of a project or of another skill directory is not deleted, nor
is one badly named; interactively, it asks first."
  (lispm-test-env
    (let* ((user-skills (expand-file-name "../user-skills/" project))
           (other-skills (expand-file-name "../other-skills/" project))
           (lispm-skill-directories (list lispm-skills-builtin other-skills user-skills))
           (lispm-write-skill-directory nil)
           (agent (lispm-defagent tester :root project))
           (problem (lambda (name)
                      (cadr (should-error (lispm-test--never-asking (lispm-delete-skill name)))))))
      (lispm-test--write (expand-file-name "greet.org" user-skills) "#+description: Greet.\n")
      (lispm-test--write (expand-file-name "tools/SKILL.org" user-skills) "#+description: Tools.\n")
      (lispm-test--write (expand-file-name "tools/helper.el" user-skills) "(setq lispm-test-x 1)\n")
      (lispm-test--write (expand-file-name "theirs.org" other-skills) "#+description: Theirs.\n")
      (lispm-test--write (expand-file-name ".lispm/skills/mine.org" project) "#+description: Mine.\n")
      ;; Asked interactively; refused, nothing is deleted.
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil)))
        (should-error (funcall-interactively #'lispm-delete-skill "greet") :type 'user-error))
      (should (file-exists-p (expand-file-name "greet.org" user-skills)))
      (lispm-test--never-asking
        (should (equal (lispm-delete-skill "greet") "greet"))
        (should (equal (lispm-delete-skill "tools") "tools")))
      (should-not (file-exists-p (expand-file-name "greet.org" user-skills)))
      (should-not (file-exists-p (expand-file-name "tools/" user-skills)))
      (should-not (lispm-skills-find "greet" agent))
      (should (string-match-p "\\`Skill web is one of LispM" (funcall problem "web")))
      (should (string-match-p "\\`Skill theirs is in .*/other-skills/, not among" (funcall problem "theirs")))
      (should (string-match-p "\\`No skill named mine in" (funcall problem "mine")))
      (with-temp-buffer
        (setq-local lispm-chat-agent agent)
        (should (string-match-p "\\`Skill mine is the project" (funcall problem "mine"))))
      (should (string-match-p "\\`The name of a skill is" (funcall problem "../other-skills/theirs")))
      (should (lispm-skills-find "web" agent))
      (should (file-exists-p (expand-file-name "theirs.org" other-skills)))
      (should (file-exists-p (expand-file-name ".lispm/skills/mine.org" project))))))

(ert-deftest lispm-test-worktree-same-project ()
  "A linked git worktree is the project of its main worktree: same sessions, memory and tasks."
  (skip-unless (executable-find "git"))
  (lispm-test-env
    (let* ((main (lispm-test--git-repo (file-truename project)))
           (linked (expand-file-name "../linked/" main))
           (module (expand-file-name "../module/" main)))
      (lispm-test--git main "worktree" "add" "-b" "side" linked)
      (should (file-regular-p (expand-file-name ".git" linked)))
      (should (equal (lispm-main-worktree linked) main))
      (should (equal (lispm-main-worktree (expand-file-name "lisp/" linked))
                     (expand-file-name "lisp/" main)))
      (should (equal (lispm-main-worktree main) main))
      (should (equal (lispm-project-directory linked) (lispm-project-directory main)))
      ;; A submodule's .git is a file too, but it is a project of its own.
      (lispm-test--write (expand-file-name ".git" module) "gitdir: ../project/.git/modules/module\n")
      (should (equal (lispm-main-worktree module) module))
      (let ((here (lispm-defagent here :root main))
            (there (lispm-defagent there :root linked)))
        (lispm-test--call here "remember" '((title . "Shared") (content . "One project.")))
        (should (equal (car (lispm-test--call there "recall" '((query . "shared"))))
                       "## Shared\nOne project."))))))

(ert-deftest lispm-test-worktree-skill ()
  "worktree_ask starts a helper in a worktree asynchronously; replies arrive via inbox."
  (skip-unless (executable-find "git"))
  (lispm-test-env
    (lispm-defrole coder "Writes code." :policy '((write . auto)))
    (let* ((project (lispm-test--git-repo (file-truename project)))
           (boss (lispm-defagent boss :root project :policy '((write . auto))))
           (call (lambda (tool input &optional agent)
                   (let ((lispm-current-agent (or agent boss)) result)
                     (lispm-tool-invoke (lispm-get-tool tool) input
                                        (lambda (text errorp &rest _) (setq result (cons text errorp))))
                     (should (lispm-test--wait (lambda () result) 10))
                     result)))
           (trees (expand-file-name "../worktrees/" project))
           (tree (lambda (name) (expand-file-name (concat "project/" name "/") trees)))
           (branch-p (lambda (name)
                       (not (string-empty-p (lispm-test--git project "branch" "--list"
                                                             (concat "lispm/" name)))))))
      (should (string-match-p "tools now available: worktree_ask, worktree_list, worktree_reconcile, worktree_remove"
                              (car (lispm-test--call boss "skill" '((name . "worktree"))))))
      (unwind-protect
          (let ((lispm-worktree-directory trees))
            (setq lispm-test--scripts
                  `((boss ,(lispm-test--msg "end_turn" (lispm-test--text "Noted x."))
                          ,(lispm-test--msg "end_turn" (lispm-test--text "Noted y."))
                          ,(lispm-test--msg "end_turn" (lispm-test--text "Noted z.")))
                    (coder@x ,(lispm-test--msg "tool_use"
                                               (lispm-test--tool "c1" "write_file"
                                                                 '((why . "asked to") (path . "x.txt")
                                                                   (content . "from x\n"))))
                             ,(lispm-test--msg "end_turn" (lispm-test--text "Wrote x.txt.")))
                    (coder@y ,(lispm-test--msg "end_turn" (lispm-test--text "Nothing to do.")))
                    (coder@z ,(lispm-test--msg "tool_use"
                                               (lispm-test--tool "c2" "write_file"
                                                                 '((why . "asked to") (path . "z.txt")
                                                                   (content . "from z\n"))))
                             ;; The helper commits its work.
                             ,(lambda (_body)
                                (lispm-test--git (funcall tree "z") "add" ".")
                                (lispm-test--git (funcall tree "z") "commit" "-q" "-m" "Add z")
                                (lispm-test--msg "end_turn" (lispm-test--text "Committed."))))))
            ;; worktree_ask returns acceptance immediately; reply arrives in boss's inbox.
            (let ((result (funcall call "worktree_ask" '((why . "apart") (role . "coder")
                                                         (request . "Write x.txt") (name . "x")))))
              (should-not (cdr result))
              (should (string-match-p "\\`Request q[^ ]+ accepted by coder@x" (car result)))
              (should-not (lispm-agent-waiting-on boss)))
            (should (lispm-test--wait
                     (lambda ()
                       (and (equal (mapcar #'lispm-agent-name (lispm-agents)) '(boss))
                            (funcall (lispm-test--idle-p boss))
                            (string-match-p "coder@x replied:" (lispm-test--transcript boss))))
                     10))
            (should (string-match-p
                     (concat "coder@x replied:\nWrote x\\.txt\\.\n\nIts work is in the worktree "
                             ".*/worktrees/project/x/, on the branch lispm/x, made from [0-9a-f]\\{7\\}\\.\n"
                             "Uncommitted:\n\\?\\? x\\.txt\n")
                     (lispm-test--transcript boss)))
            (should (equal (lispm-test--file (funcall tree "x") "x.txt") "from x\n"))
            (should-not (file-exists-p (expand-file-name "x.txt" project)))
            (let ((helper (seq-find (lambda (body) (eq (lispm-test--agent-name body) 'coder@x))
                                    lispm-test--requests)))
              (should (string-match-p "You work in a git worktree of your own, .*/x/, on the branch lispm/x, made from HEAD"
                                      (format "%S" (alist-get 'messages helper)))))
            ;; The helper's session is one of the project's.
            (should (string-prefix-p (lispm-project-directory project)
                                     (plist-get (seq-find (lambda (s) (equal (plist-get s :agent) "coder@x"))
                                                          (lispm-sessions))
                                                :file)))
            (should (string-match-p "\\`- x: branch lispm/x, .*/x/ (uncommitted changes)\\'"
                                    (car (lispm-test--call-async boss "worktree_list" nil))))
            (should (cdr (funcall call "worktree_remove" '((why . "done") (name . "x")))))
            (should (file-exists-p (funcall tree "x")))
            (should (string-match-p "\\`Removed the worktree .*/x/ and its branch lispm/x\\.\\'"
                                    (car (funcall call "worktree_remove"
                                                  '((why . "drop") (name . "x") (force . t))))))
            (should-not (file-exists-p (funcall tree "x")))
            (should-not (funcall branch-p "x"))
            ;; A helper that changed nothing leaves nothing behind.
            (let ((result (funcall call "worktree_ask" '((why . "apart") (role . "coder")
                                                         (request . "Check y") (name . "y")))))
              (should-not (cdr result))
              (should (string-match-p "\\`Request q[^ ]+ accepted by coder@y" (car result))))
            (should (lispm-test--wait
                     (lambda ()
                       (and (equal (mapcar #'lispm-agent-name (lispm-agents)) '(boss))
                            (funcall (lispm-test--idle-p boss))
                            (string-match-p "coder@y replied:" (lispm-test--transcript boss))))
                     10))
            (should (string-match-p
                     (concat "coder@y replied:\nNothing to do\\.\n\n"
                             "It changed nothing, so its worktree and branch are removed\\.")
                     (lispm-test--transcript boss)))
            (should-not (file-exists-p (funcall tree "y")))
            (should-not (funcall branch-p "y"))
            ;; Committed work is merged from its branch, which then goes with its worktree.
            (let ((result (funcall call "worktree_ask" '((why . "apart") (role . "coder")
                                                         (request . "Write z.txt") (name . "z")))))
              (should-not (cdr result))
              (should (string-match-p "\\`Request q[^ ]+ accepted by coder@z" (car result))))
            (should (lispm-test--wait
                     (lambda ()
                       (and (equal (mapcar #'lispm-agent-name (lispm-agents)) '(boss))
                            (funcall (lispm-test--idle-p boss))
                            (string-match-p "coder@z replied:" (lispm-test--transcript boss))))
                     10))
            (let* ((transcript (lispm-test--transcript boss))
                   (start (string-match "coder@z replied:" transcript))
                   (reply (substring transcript start)))
              (should (string-match-p
                       "\nCommits:\n[0-9a-f]+ Add z\nChanges from [0-9a-f]\\{7\\}:\n z\\.txt | 1 \\+\n"
                       reply))
              (should-not (string-match-p "Uncommitted" reply)))
            (lispm-test--git project "merge" "-q" "--ff-only" "lispm/z")
            (should (equal (lispm-test--file project "z.txt") "from z\n"))
            (should (string-match-p "\\`Removed the worktree .*/z/ and its branch lispm/z\\.\\'"
                                    (car (funcall call "worktree_remove" '((why . "merged") (name . "z"))))))
            (should (equal (car (lispm-test--call-async boss "worktree_list" nil)) "No worktrees."))
            ;; Mistakes are reported before anything is made.
            (should (equal (funcall call "worktree_ask" '((why . "w") (role . "coder") (request . "r")
                                                          (base . "nope")))
                           '("No commit nope here" . t)))
            (should (equal (funcall call "worktree_ask" '((why . "w") (role . "poet") (request . "r")))
                           '("No role named poet; list_agents shows the roles" . t)))
            (should (equal (funcall call "worktree_ask" '((why . "w") (role . "coder") (request . "r")
                                                          (name . "../up")))
                           '("A worktree name is letters, digits, dots, dashes and underscores" . t)))
            (let ((plain (expand-file-name "../plain/" project)))
              (make-directory plain)
              (should (string-match-p "is not in a git repository\\'"
                                      (car (funcall call "worktree_ask" '((why . "w") (role . "coder")
                                                                          (request . "r"))
                                                    (lispm-defagent plain :root plain)))))))
        (dolist (name '("worktree_ask" "worktree_list" "worktree_remove" "worktree_reconcile"))
          (remhash name lispm-tools--registry))))))

(ert-deftest lispm-test-compaction ()
  "A long session is handed over: memory saved, a summary written, the turn continued."
  (lispm-test-env
    (let* ((default-directory project)
           (lispm-compact-threshold nil)
           (agent (lispm-start)))
      (setq lispm-test--scripts
            `((assistant@project
               ,(lispm-test--msg "end_turn" (lispm-test--text "Let's go to Kyoto."))
               ,(lispm-test--msg "tool_use" (lispm-test--tool "m1" "remember"
                                                              '((title . "Trip") (content . "Kyoto in May"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Saved."))
               ,(lispm-test--msg "end_turn" (lispm-test--text "The user plans a trip to Kyoto."))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Booked.")))))
      (lispm-tell agent "Plan a trip")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (let ((old (buffer-file-name (lispm-agent-buffer agent)))
            (lispm-compact-threshold 10))
        ;; The user types the next request; it is carried over to the continuation.
        (with-current-buffer (lispm-agent-buffer agent)
          (goto-char (point-max))
          (insert "Book it")
          (lispm-send))
        (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p agent))
                                                  (= (length lispm-test--requests) 5)))))
        (let* ((requests (reverse lispm-test--requests))
               (summary-request (nth 3 requests))
               (final (nth 4 requests)))
          ;; The summary is asked for without tools, after the whole conversation.
          (should-not (assq 'tools summary-request))
          (should (equal (alist-get 'text (aref (alist-get 'content (car (last (append (alist-get 'messages summary-request) nil)))) 0))
                         lispm--summary-prompt))
          ;; The continuation starts from the summary, followed by the request.
          (should (equal (alist-get 'messages final)
                         [((role . "user")
                           (content . [((type . "text")
                                        (text . "[Summary of the earlier conversation, handed over to this session]\nThe user plans a trip to Kyoto."))
                                       ((type . "text") (text . "Book it"))]))])))
        (let ((new (buffer-file-name (lispm-agent-buffer agent))))
          (should-not (equal new old))
          (should (string-match-p (regexp-quote (format "#+lispm_previous: [[file:%s]]" old))
                                  (lispm-file-text new)))
          (should (string-match-p "\\* Note\nContinued in \\[\\[file:" (lispm-file-text old)))
          (should (string-match-p "Booked\\." (lispm-file-text new)))
          (should (string-match-p "\\* Trip\n" (lispm-file-text (lispm-memory-file agent))))
          ;; Still one session, listed by its newest file under its first title.
          (should (equal (mapcar (lambda (s) (list (plist-get s :file) (plist-get s :title)))
                                 (lispm-sessions))
                         (list (list new "Plan a trip"))))
          (should-not (lispm-agent-compacting agent)))))))

(defun lispm-test--results (request)
  "The tool results REQUEST carries, as an alist (ID . CONTENT)."
  (cl-loop for message across (alist-get 'messages request)
           append (cl-loop for block across (alist-get 'content message)
                           when (equal (alist-get 'type block) "tool_result")
                           collect (cons (alist-get 'tool_use_id block)
                                         (alist-get 'content block)))))

(ert-deftest lispm-test-context-size ()
  "A session's size is the one the model reported, plus bytes written since."
  (lispm-test-env
    (let ((agent (lispm-defagent tester "Test agent." :root project)))
      (setq lispm-test--scripts
            `((tester ,(cons '(usage (input_tokens . 100) (cache_creation_input_tokens . 20)
                                     (cache_read_input_tokens . 3000) (output_tokens . 5))
                             (lispm-test--msg "end_turn" (lispm-test--text "One."))))))
      ;; Before any response, a token for every three bytes: here a
      ;; character, where the old count by characters said a third.
      (lispm-session-buffer agent)
      (let ((before (lispm--estimated-tokens agent)))
        (lispm-in-session agent (insert (make-string 300 ?∀)))
        (should (= (- (lispm--estimated-tokens agent) before) 300))
        (lispm-in-session agent (delete-char -300)))
      (lispm-tell agent "first")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      ;; Cached tokens count too; what was written since is estimated.
      (pcase-let ((`(,tokens . ,bytes) (lispm-agent-context agent)))
        (should (= tokens 3120))
        (should (= (lispm--estimated-tokens agent)
                   (+ 3120 (/ (- (lispm--session-bytes agent) bytes) 3))))))))

(ert-deftest lispm-test-context-size-hands-over ()
  "A session the model reports as large is handed over, though its text is short."
  (lispm-test-env
    (let ((lispm-compact-threshold 3000)
          (lispm-compact-save-memory nil)
          (agent (lispm-defagent tester "Test agent." :root project)))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "end_turn" (lispm-test--text "Small."))
                      ,(lispm-test--sized (lispm-test--msg "end_turn" (lispm-test--text "Large.")) 5000)
                      ,(lispm-test--msg "end_turn" (lispm-test--text "The summary."))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Three.")))))
      (lispm-tell agent "first")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (let ((old (lispm-agent-buffer agent)))
        (lispm-tell agent "second")
        (should (lispm-test--wait (lispm-test--idle-p agent)))
        ;; Reported as small, the session went on.
        (should (eq (lispm-agent-buffer agent) old))
        (lispm-tell agent "third")
        (should (lispm-test--wait (lispm-test--idle-p agent)))
        (should-not (eq (lispm-agent-buffer agent) old))
        (should (string-match-p "^\\* Summary\nThe summary\\.\n" (lispm-test--transcript agent)))
        ;; The sizes reported for the old session went with it.
        (should (< (car (lispm-agent-context agent)) 3000))))))

(ert-deftest lispm-test-clear-results ()
  "Past the threshold, older tool output is cleared first; the session is
handed over once nothing more can be."
  (lispm-test-env
    (let ((lispm-compact-threshold 3000)
          (lispm-compact-save-memory nil)
          (lispm-compact-keep-results 1)
          (lispm-compact-clear-at-least 1000)
          (agent (lispm-defagent tester "Test agent." :root project)))
      (dolist (name '("a" "b"))
        (with-temp-file (expand-file-name (concat name ".txt") project)
          (dotimes (i 100) (insert (format "%s-line %d %s\n" name i (make-string 80 ?x))))))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "tool_use" (lispm-test--tool "t1" "read_file"
                                                                     '((why . "look") (path . "a.txt"))))
                      ,(lispm-test--sized (lispm-test--msg "tool_use"
                                                           (lispm-test--tool "t2" "read_file"
                                                                             '((why . "look") (path . "b.txt"))))
                                          5000)
                      ,(lispm-test--sized (lispm-test--msg "end_turn" (lispm-test--text "Read both.")) 5000)
                      ,(lispm-test--msg "end_turn" (lispm-test--text "The summary."))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Next.")))))
      (lispm-tell agent "Read a and b")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (let ((requests (reverse lispm-test--requests)))
        ;; The request after the first result carried it whole; the one
        ;; after the second, grown past the threshold, only the newest.
        (should (string-match-p "a-line 99" (cdr (assoc "t1" (lispm-test--results (nth 1 requests))))))
        (let ((results (lispm-test--results (nth 2 requests))))
          (should (equal (cdr (assoc "t1" results)) lispm-transcript-cleared-text))
          (should (string-match-p "b-line 99" (cdr (assoc "t2" results))))))
      ;; The output stays in the session, tagged so that the user sees it.
      (let ((text (lispm-test--transcript agent)))
        (should (= (cl-count-if (lambda (line) (string-match-p "^\\*\\*\\* Result" line))
                                (split-string text "\n"))
                   2))
        (should (string-match-p "^\\*\\*\\* Result :cleared:\n#\\+begin_example\n *1\ta-line 0" text)))
      ;; Still past it, with nothing more to clear: handed over.
      (let ((old (lispm-agent-buffer agent)))
        (lispm-tell agent "Go on")
        (should (lispm-test--wait (lispm-test--idle-p agent)))
        (should-not (eq (lispm-agent-buffer agent) old))
        (should (string-match-p "^\\* Summary\nThe summary\\.\n\\* User\nGo on\n"
                                (lispm-test--transcript agent))))
      ;; Too small a gain is not worth the cache: nothing is cleared.
      (with-temp-buffer
        (insert "* Assistant\n** DONE read_file\n:PROPERTIES:\n:TOOL_ID:  t1\n:TOOL:     read_file\n:END:\n"
                "*** Result\n#+begin_example\nshort\n#+end_example\n"
                "** DONE read_file\n:PROPERTIES:\n:TOOL_ID:  t2\n:TOOL:     read_file\n:END:\n"
                "*** Result\n#+begin_example\nshort\n#+end_example\n")
        (setf (lispm-agent-buffer agent) (current-buffer))
        (should-not (lispm--clear-results agent))
        (should-not (string-match-p ":cleared:" (buffer-string)))
        (let ((lispm-compact-clear-at-least 0))
          (should (lispm--clear-results agent)))
        (should (equal (mapcar #'caddr (lispm-transcript-results)) '(t nil)))))))

(ert-deftest lispm-test-clear-bulky-results-preserves-small-reads ()
  "Bulky older outputs clear first so smaller file reads stay in context."
  (should (>= lispm-compact-keep-results 30))
  (lispm-test-env
    (let ((lispm-compact-keep-results 1)
          (lispm-compact-clear-at-least 1000)
          (lispm-compact-bulky-result-bytes 3000)
          (agent (lispm-defagent tester "Test agent." :root project)))
      (with-temp-buffer
        (insert "* Assistant\n"
                "** DONE read_file\n:PROPERTIES:\n:TOOL_ID:  t1\n:TOOL:     read_file\n:END:\n"
                "*** Result\n#+begin_example\n" (make-string 400 ?a) "\n#+end_example\n"
                "** DONE run_program\n:PROPERTIES:\n:TOOL_ID:  t2\n:TOOL:     run_program\n:END:\n"
                "*** Result\n#+begin_example\n" (make-string 4500 ?b) "\n#+end_example\n"
                "** DONE read_file\n:PROPERTIES:\n:TOOL_ID:  t3\n:TOOL:     read_file\n:END:\n"
                "*** Result\n#+begin_example\nlatest\n#+end_example\n")
        (setf (lispm-agent-buffer agent) (current-buffer))
        (should (lispm--clear-results agent))
        (should (equal (mapcar #'caddr (lispm-transcript-results)) '(nil t nil)))))))

(ert-deftest lispm-test-transcript-tag ()
  "Tags are added to a heading's own, once."
  (with-temp-buffer
    (insert "*** Result\n** Reply :keep:\n")
    (lispm-transcript-tag 12 "cleared")
    (lispm-transcript-tag 1 "cleared")
    (lispm-transcript-tag 1 "cleared")
    (should (equal (buffer-string) "*** Result :cleared:\n** Reply :keep:cleared:\n"))
    (should (equal (plist-get (lispm-transcript--heading 22) :tags) '("keep" "cleared")))))

(ert-deftest lispm-test-compaction-keeps-turns ()
  "A handover keeps the latest turns after the summary, if they are small enough."
  (lispm-test-env
    (let ((lispm-compact-threshold 3000)
          (agent (lispm-defagent tester "Test agent." :root project)))
      (setq lispm-test--scripts
            `((tester ,(lispm-test--msg "end_turn" (lispm-test--text "One."))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Two."))
                      ,(lispm-test--sized (lispm-test--msg "end_turn" (lispm-test--text "Three.")) 5000)
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Saved."))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "The summary."))
                      ,(lispm-test--msg "end_turn" (lispm-test--text "Four.")))))
      (dolist (input '("first" "second" "third"))
        (lispm-tell agent input)
        (should (lispm-test--wait (lispm-test--idle-p agent))))
      (lispm-tell agent "fourth")
      (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p agent))
                                                (= (length lispm-test--requests) 6)))))
      (let* ((requests (reverse lispm-test--requests))
             (summary-request (nth 4 requests))
             (final (nth 5 requests)))
        ;; The summary covers what comes before the turns kept.
        (should (equal (alist-get 'text (aref (alist-get 'content (car (last (append (alist-get 'messages summary-request) nil)))) 0))
                       (concat lispm--summary-prompt " "
                               (format lispm--summary-kept-prompt "second"))))
        (should (equal (mapcar (lambda (m) (mapconcat (lambda (b) (alist-get 'text b))
                                                      (alist-get 'content m) "|"))
                               (alist-get 'messages final))
                       '("[Summary of the earlier conversation, handed over to this session]\nThe summary.|second"
                         "Two." "third" "Three." "fourth"))))
      ;; The turn that saved memory for the handover is not kept.
      (should (string-match-p "^\\* Summary\nThe summary\\.\n\\* User\nsecond\n\\* Assistant\n\\*\\* Reply\nTwo\\.\n\\* User\nthird\n\\* Assistant\n\\*\\* Reply\nThree\\.\n\\* User\nfourth\n\\* Assistant\n\\*\\* Reply\nFour\\.\n\\* User\n\\'"
                              (lispm-test--transcript agent)))
      ;; Turns that would take more than a quarter of the threshold are
      ;; left to the summary, and so are conditions; one turn always is.
      (with-temp-buffer
        (insert "* System\nYou.\n* User\none\n* Assistant\nOne.\n"
                "* User\n" (make-string 3000 ?y) "\n* Assistant\nTwo.\n"
                "* User\nthree\n* Assistant\nThree.\n"
                "* DONE Condition: Response paused\n:PROPERTIES:\n:CONDITION: paused\n:END:\nPaused.\n"
                "* User\n")
        (setf (lispm-agent-buffer agent) (current-buffer))
        (should (equal (lispm--kept-turns agent)
                       '("* User\nthree\n* Assistant\nThree.\n" . "three")))
        (let ((lispm-compact-keep-turns 5)
              (lispm-compact-threshold 100000))
          (should (equal (cdr (lispm--kept-turns agent)) (concat (make-string 59 ?y) "…"))))
        (let ((lispm-compact-keep-turns 0))
          (should-not (lispm--kept-turns agent)))))))

;;;; Collaboration

(ert-deftest lispm-test-ask-agent ()
  (lispm-test-env
    (let ((boss (lispm-defagent boss "Delegates." :root project))
          (helper (lispm-defagent helper "Does arithmetic." :root project)))
      (setq lispm-test--scripts
            `((boss ,(lispm-test--msg "tool_use"
                                      (lispm-test--tool "t1" "ask_agent"
                                                        '((agent . "helper") (request . "2+2?"))))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Arithmetic requested."))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "It is 4.")))
              (helper ,(lispm-test--msg "end_turn" (lispm-test--text "4")))))
      (lispm-tell boss "ask helper")
      (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p boss))
                                                (funcall (lispm-test--idle-p helper))
                                                (= (length lispm-test--requests) 4)))))
      (should (string-match-p "\\* Message from boss\n2\\+2\\?" (lispm-test--transcript helper)))
      (let* ((requests (seq-filter (lambda (body) (eq (lispm-test--agent-name body) 'boss))
                                  (reverse lispm-test--requests)))
             (result (cdr (assoc "t1" (lispm-test--results (nth 1 requests))))))
        (should (string-match-p "Request q[^ ]+ accepted by helper" result))
        (should-not (string-match-p "helper replied" result)))
      (should (string-match-p "helper replied:\n4" (lispm-test--transcript boss)))
      (should-not (lispm-agent-waiting-on boss))
      ;; Each agent's system prompt introduces the other.
      (should (string-match-p "- helper: Does arithmetic." (alist-get 'system (car (last lispm-test--requests)))))
      ;; The legacy API still protects callers that explicitly wait.
      (setf (lispm-agent-waiting-on helper) (list boss))
      (should-error (lispm-delegate boss helper "?" #'ignore))
      (should (cdr (lispm-test--call boss "ask_agent" '((agent . "boss") (request . "?")))))
      (should (cdr (lispm-test--call boss "send_message" '((to . "boss") (text . "hi"))))))))

(ert-deftest lispm-test-ask-agents-in-parallel ()
  "Parallel requests return as messages, including a request back to the caller."
  (lispm-test-env
    (let ((boss (lispm-defagent boss :root project))
          (adder (lispm-defagent adder :root project))
          (doubler (lispm-defagent doubler :root project)))
      (setq lispm-test--scripts
            `((boss ,(lispm-test--msg "tool_use"
                                      (lispm-test--tool "t1" "ask_agent"
                                                        '((agent . "adder") (request . "2+2?")))
                                      (lispm-test--tool "t2" "ask_agent"
                                                        '((agent . "doubler") (request . "2*3?"))))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Asked both."))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Received."))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Received."))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Received.")))
              ;; Asking back is safe: neither request holds its caller's turn.
              (adder ,(lispm-test--msg "tool_use"
                                       (lispm-test--tool "a1" "ask_agent"
                                                         '((agent . "boss") (request . "Why?"))))
                     ,(lispm-test--msg "end_turn" (lispm-test--text "Waiting for the explanation."))
                     ,(lispm-test--msg "end_turn" (lispm-test--text "4")))
              (doubler ,(lispm-test--msg "end_turn" (lispm-test--text "6")))))
      (lispm-tell boss "ask both")
      (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p boss))
                                                (funcall (lispm-test--idle-p adder))
                                                (funcall (lispm-test--idle-p doubler))
                                                (= (length lispm-test--requests) 9)))))
      (should-not (string-match-p "deadlock" (lispm-test--transcript adder)))
      (should (string-match-p "boss replied:\nReceived\\." (lispm-test--transcript adder)))
      (should (string-match-p "adder replied:\n4" (lispm-test--transcript boss)))
      (should (string-match-p "doubler replied:\n6" (lispm-test--transcript boss)))
      (should-not (lispm-agent-waiting-on boss)))))

(provide 'lispm-roles-worktrees-test)
;;; lispm-roles-worktrees-test.el ends here
