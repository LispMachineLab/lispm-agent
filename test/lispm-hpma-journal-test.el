;;; lispm-hpma-journal-test.el --- HPMA Phase 1 journal provenance, 3-way revert, and role workspaces -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Witnesses for HPMA Phase 1 (#217):
;;   1. Per-turn touch-set provenance attribution across concurrent agents in a
;;      shared working tree (scoped write, read-only no-op, and unscoped shell
;;      with `:foreign' sibling exclusion), surviving Emacs restarts.
;;   2. Lock-free 3-way reverse merge on non-overlapping post-turn edits and
;;      structured `lispm-revert-conflict' all-or-nothing refusal on conflicts.
;;   3. Declarative `:workspace' policy (`isolated', `git-worktree', `cow-clone')
;;      on `lispm-defrole', role `.org' files, and standing `lispm-defagent's,
;;      including origin project resolution and restart persistence.

;;; Code:

(require 'ert)
(require 'lispm-test)
(require 'lispm-workspace)

(ert-deftest lispm-hpma-journal-test-shared-checkout-provenance ()
  "Overlapping turns in a shared checkout attribute and revert only each agent's edits."
  (skip-unless (executable-find "git"))
  (lispm-test-env
    (let* ((main (lispm-test--git-repo (file-truename project)))
           (agent-a (lispm-defagent coder-a :root main :policy '((write . auto))))
           (agent-b (lispm-defagent coder-b :root main :policy '((write . auto))))
           (reader (lispm-defagent rev-r :root main :policy '((read . auto)))))
      (lispm-test--write (expand-file-name "a.txt" main) "orig-a\n")
      (lispm-test--write (expand-file-name "b.txt" main) "orig-b\n")
      (lispm-test--git main "add" "a.txt" "b.txt")
      (lispm-test--git main "commit" "-q" "-m" "Seed a and b")
      ;; Begin all three turns in the same shared checkout before any finishes.
      (dolist (ag (list agent-a agent-b reader))
        (lispm-session-buffer ag)
        (setf (lispm-agent-turn ag) 1)
        (lispm-journal-begin ag))
      (should (lispm-test--wait
               (lambda ()
                 (cl-every (lambda (ag) (not (lispm-journal-busy-p ag)))
                           (list agent-a agent-b reader)))
               10))
      ;; Agent A edits a.txt, Agent B edits b.txt, Reader only reads a.txt,
      ;; and an external user modifies user.txt on disk mid-turn.
      (lispm-test--call agent-a "edit_file"
                        '((why . "edit a") (path . "a.txt")
                          (old_text . "orig-a") (new_text . "agent-a")))
      (lispm-test--call agent-b "edit_file"
                        '((why . "edit b") (path . "b.txt")
                          (old_text . "orig-b") (new_text . "agent-b")))
      (lispm-test--call reader "read_file" '((path . "a.txt")))
      (lispm-test--write (expand-file-name "user.txt" main) "human-note\n")
      (dolist (ag (list agent-a agent-b reader))
        (lispm-journal-end ag))
      (should (lispm-test--wait
               (lambda ()
                 (cl-every (lambda (ag) (not (lispm-journal-busy-p ag)))
                           (list agent-a agent-b reader)))
               10))
      ;; Reader touched zero files -> zero journal records despite concurrent repo writes.
      (should-not (lispm-journal-records reader))
      ;; Agent A's journal record and diff contain exclusively a.txt.
      (let* ((recs-a (lispm-journal-records agent-a))
             (changes-a (lispm-journal-changes (car recs-a)))
             (diff-a (lispm-journal-diff (car recs-a))))
        (should (= (length recs-a) 1))
        (should (equal (mapcar (lambda (c) (file-name-nondirectory (cdr c))) changes-a)
                       '("a.txt")))
        (should (string-search "+agent-a" diff-a))
        (should-not (string-search "agent-b" diff-a))
        (should-not (string-search "human-note" diff-a)))
      ;; Agent B's journal record contains exclusively b.txt.
      (let* ((recs-b (lispm-journal-records agent-b))
             (changes-b (lispm-journal-changes (car recs-b))))
        (should (= (length recs-b) 1))
        (should (equal (mapcar (lambda (c) (file-name-nondirectory (cdr c))) changes-b)
                       '("b.txt"))))
      ;; Provenance survives simulated Emacs crash/restart; reverting A leaves B and user.txt intact.
      (let ((file-a (buffer-file-name (lispm-agent-buffer agent-a))))
        (lispm-test--crash-all)
        (let ((revived-a (lispm-resume-file file-a)))
          (lispm-revert-turn revived-a)
          (should (equal (lispm-test--file main "a.txt") "orig-a\n"))
          (should (equal (lispm-test--file main "b.txt") "agent-b\n"))
          (should (equal (lispm-test--file main "user.txt") "human-note\n")))))))

(ert-deftest lispm-hpma-journal-test-unscoped-shell-excludes-sibling-touches ()
  "An unscoped shell turn excludes files explicitly edited by a concurrent sibling."
  (skip-unless (executable-find "git"))
  (lispm-test-env
    (let* ((main (lispm-test--git-repo (file-truename project)))
           (shell-ag (lispm-defagent sh-worker :root main :policy '((shell . auto))))
           (edit-ag (lispm-defagent ed-worker :root main :policy '((write . auto)))))
      (lispm-test--write (expand-file-name "sh.txt" main) "s0\n")
      (lispm-test--write (expand-file-name "ed.txt" main) "e0\n")
      (lispm-test--git main "add" "sh.txt" "ed.txt")
      (lispm-test--git main "commit" "-q" "-m" "Seed sh and ed")
      (dolist (ag (list shell-ag edit-ag))
        (lispm-session-buffer ag)
        (setf (lispm-agent-turn ag) 1)
        (lispm-journal-begin ag))
      (should (lispm-test--wait
               (lambda ()
                 (and (not (lispm-journal-busy-p shell-ag))
                      (not (lispm-journal-busy-p edit-ag))))
               10))
      (lispm-test--call shell-ag "run_shell"
                        '((why . "write sh") (command . "printf 's1\\n' > sh.txt")))
      (lispm-test--call edit-ag "edit_file"
                        '((why . "write ed") (path . "ed.txt")
                          (old_text . "e0") (new_text . "e1")))
      (lispm-journal-end shell-ag)
      (lispm-journal-end edit-ag)
      (should (lispm-test--wait
               (lambda ()
                 (and (not (lispm-journal-busy-p shell-ag))
                      (not (lispm-journal-busy-p edit-ag))))
               10))
      (should (equal (mapcar (lambda (c) (file-name-nondirectory (cdr c)))
                             (lispm-journal-changes (car (lispm-journal-records shell-ag))))
                     '("sh.txt")))
      (lispm-revert-turn shell-ag)
      (should (equal (lispm-test--file main "sh.txt") "s0\n"))
      (should (equal (lispm-test--file main "ed.txt") "e1\n")))))

(ert-deftest lispm-hpma-journal-test-three-way-revert-and-cas-conflict ()
  "Reverting preserves disjoint later edits via 3-way merge and refuses conflicting hunks."
  (skip-unless (executable-find "git"))
  (lispm-test-env
    (let* ((main (lispm-test--git-repo (file-truename project)))
           (shared (expand-file-name "shared.txt" main))
           (extra (expand-file-name "extra.txt" main))
           (agent-a (lispm-defagent rev-a :root main :policy '((write . auto)))))
      (lispm-test--write shared "alpha\nbeta\ngamma\ndelta\nepsilon\n")
      (lispm-test--write extra "keep\n")
      (lispm-test--git main "add" "shared.txt" "extra.txt")
      (lispm-test--git main "commit" "-q" "-m" "Initial multi-line file")
      ;; Turn 1: Agent A modifies line 1 of shared.txt.
      (setq lispm-test--scripts
            `((rev-a
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "t1" "edit_file"
                                                   '((why . "top") (path . "shared.txt")
                                                     (old_text . "alpha") (new_text . "ALPHA-A"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Done turn 1.")))))
      (lispm-tell agent-a "edit top")
      (should (lispm-test--wait
               (lambda () (and (funcall (lispm-test--idle-p agent-a))
                               (not (lispm-journal-busy-p agent-a))))
               10))
      ;; Subsequent non-overlapping edit at the bottom of shared.txt (and open buffer).
      (let ((buf (find-file-noselect shared)))
        (with-current-buffer buf
          (let ((inhibit-message t)) (revert-buffer t t t))
          (goto-char (point-max))
          (search-backward "epsilon")
          (replace-match "EPSILON-USER" t t)
          (let ((inhibit-message t)) (save-buffer)))
        ;; Reverting Agent A's turn reverse-merges ALPHA-A -> alpha while keeping EPSILON-USER!
        (lispm-revert-turn agent-a)
        (should (equal (lispm-test--disk shared)
                       "alpha\nbeta\ngamma\ndelta\nEPSILON-USER\n"))
        (with-current-buffer buf
          (should (equal (buffer-string)
                         "alpha\nbeta\ngamma\ndelta\nEPSILON-USER\n"))))
      ;; Turn 2: Agent A modifies extra.txt AND shared.txt, then user overwrites same line of shared.txt
      ;; AND modifies a newly created file created.txt -> all-or-nothing `lispm-revert-conflict'.
      (setq lispm-test--scripts
            `((rev-a
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "t2" "edit_file"
                                                   '((why . "ex") (path . "extra.txt")
                                                     (old_text . "keep") (new_text . "CHANGED-EXTRA")))
                                 (lispm-test--tool "t3" "edit_file"
                                                   '((why . "sh") (path . "shared.txt")
                                                     (old_text . "alpha") (new_text . "ALPHA-2")))
                                 (lispm-test--tool "t4" "write_file"
                                                   '((why . "new") (path . "created.txt")
                                                     (content . "v1\n"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Done turn 2.")))))
      (lispm-tell agent-a "turn 2")
      (should (lispm-test--wait
               (lambda () (and (funcall (lispm-test--idle-p agent-a))
                               (not (lispm-journal-busy-p agent-a))))
               10))
      ;; Conflicting edit on ALPHA-2 -> ALPHA-CONFLICT on disk (sync buffer first).
      (lispm-test--write shared "ALPHA-CONFLICT\nbeta\ngamma\ndelta\nEPSILON-USER\n")
      (when-let* ((b (find-buffer-visiting shared)))
        (with-current-buffer b (let ((inhibit-message t)) (revert-buffer t t t))))
      (should-error (lispm-revert-turn agent-a) :type 'lispm-revert-conflict)
      ;; All-or-nothing: extra.txt and created.txt were NOT partially reverted!
      (should (equal (lispm-test--disk extra) "CHANGED-EXTRA\n"))
      (should (equal (lispm-test--file main "created.txt") "v1\n"))
      ;; Even if shared.txt matches, modifying created.txt ("A") also blocks deletion cleanly.
      (lispm-test--write shared "ALPHA-2\nbeta\ngamma\ndelta\nEPSILON-USER\n")
      (when-let* ((b (find-buffer-visiting shared)))
        (with-current-buffer b (let ((inhibit-message t)) (revert-buffer t t t))))
      (lispm-test--write (expand-file-name "created.txt" main) "v1\nuser-added-more\n")
      (when-let* ((b (find-buffer-visiting (expand-file-name "created.txt" main))))
        (with-current-buffer b (let ((inhibit-message t)) (revert-buffer t t t))))
      (should-error (lispm-revert-turn agent-a) :type 'lispm-revert-conflict)
      (should (equal (lispm-test--disk extra) "CHANGED-EXTRA\n")))))

(ert-deftest lispm-hpma-journal-test-declarative-role-workspace-policy ()
  "Roles and standing agents with `:workspace isolated' auto-provision and persist workspaces."
  (skip-unless (executable-find "git"))
  (lispm-test-env
    ;; 1. Role file validation for #+workspace:
    (let ((role-dir (expand-file-name "roles/" tmp)))
      (make-directory role-dir t)
      (let ((lispm-role-directories (list role-dir)))
        (lispm-test--write
         (expand-file-name "iso_worker.org" role-dir)
         "#+title: Isolated Worker\n#+description: Works in isolated tree.\n#+policy: ((write . auto))\n#+workspace: isolated\n\nEdit safely.\n")
        (should (equal (lispm-load-roles) '(iso_worker)))
        (should (eq (lispm-role-workspace (lispm-get-role 'iso_worker)) 'isolated))
        ;; Invalid workspace keyword is rejected.
        (let ((bad (expand-file-name "bad_ws.org" tmp)))
          (lispm-test--write bad "#+workspace: invalid-mode\nBody.\n")
          (should-error (lispm-roles--read bad) :type 'user-error)))
      ;; 2. Standing agent in a Git repo auto-provisions an isolated git-worktree and resumes it.
      (let* ((main (lispm-test--git-repo (file-truename project)))
             (iso (lispm-defagent iso-standing :role 'iso_worker :root main)))
        (lispm-test--write (expand-file-name "app.el" main) ";; base\n")
        (lispm-test--git main "add" "app.el")
        (lispm-test--git main "commit" "-q" "-m" "Add app.el")
        (setq lispm-test--scripts
              `((iso-standing
                 ,(lispm-test--msg "tool_use"
                                   (lispm-test--tool "t1" "write_file"
                                                     '((why . "iso write") (path . "app.el")
                                                       (content . ";; isolated edit\n"))))
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Isolated done.")))))
        (lispm-tell iso "update app.el")
        (should (lispm-test--wait
                 (lambda () (and (funcall (lispm-test--idle-p iso))
                                 (not (lispm-journal-busy-p iso))))
                 15))
        (let ((ws (lispm-agent-workspace iso)))
          (should (lispm-workspace-p ws))
          (should (eq (lispm-workspace-kind ws) 'git-worktree))
          ;; Main checkout is completely untouched; isolated worktree has the edit.
          (should (equal (lispm-test--file main "app.el") ";; base\n"))
          (should (equal (lispm-test--file (lispm-agent-root iso) "app.el") ";; isolated edit\n"))
          ;; System prompt root path was updated during lazy Turn-1 workspace provisioning.
          (with-current-buffer (lispm-agent-buffer iso)
            (save-excursion
              (goto-char (point-min))
              (should (search-forward
                       (concat "- Your root directory is "
                               (abbreviate-file-name (lispm-agent-root iso)) ".")
                       nil t))))
          ;; Project directory still maps back to `main'.
          (should (equal (lispm-project-directory (lispm-agent-root iso))
                         (lispm-project-directory main)))
          ;; Simulated restart resumes the exact same standing session AND isolated workspace.
          (let ((ws-id (lispm-workspace-id ws)))
            (lispm-test--crash-all)
            (clrhash lispm-workspace--registry)
            (let ((revived (lispm-defagent iso-standing :role 'iso_worker :root main)))
              (lispm-session-buffer revived)
              (should (lispm-workspace-p (lispm-agent-workspace revived)))
              (should (equal (lispm-workspace-id (lispm-agent-workspace revived)) ws-id))
              (should (= (length (lispm-journal-records revived)) 1)))))))
    ;; 3. Non-git directory with `:workspace isolated' provisions `cow-clone' and maps origin project.
    (let ((plain (file-name-as-directory (expand-file-name "plain-proj/" tmp))))
      (make-directory plain t)
      (lispm-test--write (expand-file-name "note.txt" plain) "orig-note\n")
      (lispm-defrole cow-coder
        "CoW isolated coder."
        :policy '((write . auto))
        :workspace 'isolated)
      (let ((ag (lispm-start 'cow-coder plain)))
        (setq lispm-test--scripts
              `((,(lispm-agent-name ag)
                 ,(lispm-test--msg "tool_use"
                                   (lispm-test--tool "t1" "write_file"
                                                     '((why . "cow") (path . "note.txt")
                                                       (content . "cow-note\n"))))
                 ,(lispm-test--msg "end_turn" (lispm-test--text "CoW done.")))))
        (lispm-tell ag "edit note")
        (should (lispm-test--wait
                 (lambda () (and (funcall (lispm-test--idle-p ag))
                                 (not (lispm-journal-busy-p ag))))
                 15))
        (should (eq (lispm-workspace-kind (lispm-agent-workspace ag)) 'cow-clone))
        (should (equal (lispm-test--file plain "note.txt") "orig-note\n"))
        (should (equal (lispm-test--file (lispm-agent-root ag) "note.txt") "cow-note\n"))
        (should (equal (lispm-project-directory (lispm-agent-root ag))
                       (lispm-project-directory plain)))))))

(ert-deftest lispm-hpma-journal-test-fail-closed-and-ephemeral-cleanup ()
  "Isolation failure parks fail-closed at `workspace-failed', and clean ephemeral trees auto-clean."
  (skip-unless (executable-find "git"))
  (lispm-test-env
    (let ((main (lispm-test--git-repo (file-truename project))))
      (lispm-test--write (expand-file-name "main.txt" main) "intact\n")
      (lispm-test--git main "add" "main.txt")
      (lispm-test--git main "commit" "-q" "-m" "Seed main.txt")
      ;; 1. Pre-create a conflicting directory where standing agent `blocked-iso' expects its worktree.
      (let* ((blocker (expand-file-name "project/blocked-iso/" lispm-workspace-directory))
             (iso (lispm-defagent blocked-iso :root main
                    :workspace 'isolated :policy '((write . auto)))))
        (make-directory blocker t)
        (setq lispm-test--scripts
              `((blocked-iso
                 ,(lispm-test--msg "tool_use"
                                   (lispm-test--tool "t1" "write_file"
                                                     '((why . "iso") (path . "main.txt")
                                                       (content . "mutated\n"))))
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Done after retry.")))))
        (lispm-tell iso "Edit main.txt safely")
        (should (lispm-test--wait
                 (lambda ()
                   (and (eq (lispm-agent-state iso) 'waiting)
                        (eq (plist-get (lispm-agent-condition iso) :type)
                            'workspace-failed)))
                 10))
        ;; Fail-Closed: ZERO HTTP requests sent, policy NOT degraded to `shared', main untouched!
        (should (= (length lispm-test--requests) 0))
        (should (eq (lispm-agent-workspace-policy iso) 'isolated))
        (should (equal (lispm-test--file main "main.txt") "intact\n"))
        ;; Remove blocker and invoke `retry' restart -> provisions worktree and runs isolated!
        (delete-directory blocker t)
        (lispm-restart iso (plist-get (lispm-agent-condition iso) :id) 'retry nil)
        (should (lispm-test--wait
                 (lambda () (and (funcall (lispm-test--idle-p iso))
                                 (not (lispm-journal-busy-p iso))))
                 15))
        (should (lispm-workspace-p (lispm-agent-workspace iso)))
        (should (equal (lispm-test--file main "main.txt") "intact\n"))
        (should (equal (lispm-test--file (lispm-agent-root iso) "main.txt") "mutated\n")))
      ;; 2. Ephemeral `lispm-start' agents get unique workspace slugs and auto-remove when clean.
      (lispm-defrole eph-iso "Ephemeral isolated reader/writer."
        :policy '((read . auto) (write . auto))
        :workspace 'isolated)
      (let ((eph-clean (lispm-start 'eph-iso main))
            (eph-dirty (lispm-start 'eph-iso main)))
        (setq lispm-test--scripts
              `((,(lispm-agent-name eph-clean)
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Read only.")))
                (,(lispm-agent-name eph-dirty)
                 ,(lispm-test--msg "tool_use"
                                   (lispm-test--tool "w1" "write_file"
                                                     '((why . "keep") (path . "draft.txt")
                                                       (content . "unmerged\n"))))
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Wrote draft.")))))
        (lispm-tell eph-clean "inspect")
        (lispm-tell eph-dirty "draft")
        (should (lispm-test--wait
                 (lambda ()
                   (and (funcall (lispm-test--idle-p eph-clean))
                        (funcall (lispm-test--idle-p eph-dirty))
                        (not (lispm-journal-busy-p eph-clean))
                        (not (lispm-journal-busy-p eph-dirty))))
                 15))
        (let ((clean-path (lispm-workspace-path (lispm-agent-workspace eph-clean)))
              (dirty-path (lispm-workspace-path (lispm-agent-workspace eph-dirty))))
          (should-not (equal clean-path dirty-path))
          (should (file-directory-p clean-path))
          (should (file-directory-p dirty-path))
          ;; Closing clean ephemeral session reclaims its worktree; dirty ephemeral stays intact!
          (lispm-retire eph-clean)
          (lispm-retire eph-dirty)
          (should (lispm-test--wait (lambda () (not (file-exists-p clean-path))) 10))
          (should (file-directory-p dirty-path))
          (should (equal (lispm-test--file dirty-path "draft.txt") "unmerged\n")))))))

(ert-deftest lispm-hpma-journal-test-lazy-snapshot-skips-readonly-and-captures-write ()
  "Lazy snapshots skip read-only / peer-reply turns and capture before first write."
  (skip-unless (executable-find "git"))
  (lispm-test-env
    (let* ((repo (lispm-test--git-repo (file-truename project)))
           (lispm-journal-lazy t)
           (snapshot-calls 0))
      (lispm-test--write (expand-file-name "note.txt" repo) "v1\n")
      (lispm-test--git repo "add" "note.txt")
      (lispm-test--git repo "commit" "-q" "-m" "Init note")
      (lispm-defrole lazy-tester
        "Lazy snapshot tester."
        :policy '((write . auto)))
      (let* ((ag (lispm-start 'lazy-tester repo))
             (orig-snap (symbol-function 'lispm-journal--snapshot)))
        (cl-letf (((symbol-function 'lispm-journal--snapshot)
                   (lambda (&rest args)
                     (cl-incf snapshot-calls)
                     (apply orig-snap args))))
          ;; Turn 1: read-only / peer-reply turn takes ZERO snapshots.
          (setq lispm-test--scripts
                `((,(lispm-agent-name ag)
                   ,(lispm-test--msg "end_turn" (lispm-test--text "Acknowledged.")))))
          (lispm-tell ag "peer reply")
          (should (lispm-test--wait (lispm-test--idle-p ag) 10))
          (should (= snapshot-calls 0))
          (should-not (lispm-journal-records ag))
          ;; Turn 2: mutating write_file lazily triggers snapshot BEFORE writing,
          ;; producing a valid journal diff/undo record on turn end.
          (setq lispm-test--scripts
                `((,(lispm-agent-name ag)
                   ,(lispm-test--msg "tool_use"
                                     (lispm-test--tool "w1" "write_file"
                                                       '((why . "edit") (path . "note.txt")
                                                         (content . "v2\n"))))
                   ,(lispm-test--msg "end_turn" (lispm-test--text "Updated.")))))
          (lispm-tell ag "update note")
          (should (lispm-test--wait
                   (lambda () (and (funcall (lispm-test--idle-p ag))
                                   (not (lispm-journal-busy-p ag))))
                   15))
          (should (>= snapshot-calls 2))
          (should (= (length (lispm-journal-records ag)) 1))
          (should (equal (mapcar (lambda (c) (file-name-nondirectory (cdr c)))
                                 (lispm-journal-changes (car (lispm-journal-records ag))))
                         '("note.txt"))))))))

(ert-deftest lispm-hpma-journal-test-multi-repo-container-and-max-files ()
  "Multi-repo container directories and trees exceeding `lispm-journal-max-files' skip git snapshots."
  (skip-unless (executable-find "git"))
  (lispm-test-env
    ;; 1. Uncommitted container directory holding >=2 nested git repos returns nil from `--top'.
    (let ((container (file-name-as-directory (expand-file-name "umbrella/" tmp))))
      (make-directory container t)
      (lispm-test--git container "init" "-q")
      (let ((sub1 (expand-file-name "repo-a/" container))
            (sub2 (expand-file-name "repo-b/" container)))
        (make-directory sub1 t)
        (make-directory sub2 t)
        (lispm-test--git sub1 "init" "-q")
        (lispm-test--git sub2 "init" "-q")
        (should (lispm-journal--multi-repo-container-p container))
        (should-not (lispm-journal--top container))
        ;; A real single repo inside it still snapshots normally.
        (lispm-test--write (expand-file-name "a.txt" sub1) "hi\n")
        (lispm-test--git sub1 "add" "a.txt")
        (lispm-test--git sub1 "commit" "-q" "-m" "Init a")
        (should-not (lispm-journal--multi-repo-container-p sub1))
        (should (equal (lispm-journal--top sub1)
                       (file-name-as-directory (expand-file-name sub1))))
        ;; Non-git listing excludes nested git repos and .worktrees.
        (make-directory (expand-file-name ".worktrees/wt1" container) t)
        (lispm-test--write (expand-file-name ".worktrees/wt1/x.txt" container) "wt\n")
        (lispm-test--write (expand-file-name "top.txt" container) "top\n")
        (let ((listed (lispm-journal--list-non-git-files container)))
          (should (member "top.txt" listed))
          (should-not (member "repo-a/a.txt" listed))
          (should-not (member ".worktrees/wt1/x.txt" listed)))))
    ;; 2. Trees exceeding `lispm-journal-max-files' skip snapshot cleanly without error.
    (let* ((repo (lispm-test--git-repo (file-truename project)))
           (dir (lispm-journal--directory repo))
           (lispm-journal-max-files 1)
           (done nil)
           (got-commit 'unset))
      (lispm-test--write (expand-file-name "f1.txt" repo) "1\n")
      (lispm-test--write (expand-file-name "f2.txt" repo) "2\n")
      (lispm-journal--snapshot
       repo dir :index (expand-file-name "index-max" dir)
       :ref "refs/turns/max/1" :message "m" :author "a"
       :callback (lambda (_tree commit)
                   (setq got-commit commit done t)))
      (should (lispm-test--wait (lambda () done) 10))
      (should (null got-commit)))))

(ert-deftest lispm-hpma-journal-test-lazy-snapshot-approving-one-of-two-waiting-calls ()
  "Approving the first of two conflicting mutating calls while state is `waiting'
executes both calls in sequence instead of stranding the first call."
  (skip-unless (executable-find "git"))
  (lispm-test-env
    (let* ((repo (lispm-test--git-repo (file-truename project)))
           (lispm-journal-lazy t))
      (lispm-test--write (expand-file-name "seq.txt" repo) "aaa\nbbb\n")
      (lispm-test--git repo "add" "seq.txt")
      (lispm-test--git repo "commit" "-q" "-m" "Init seq")
      (lispm-defrole ask-writer
        "Writer requiring approval."
        :policy '((write . ask)))
      (let ((ag (lispm-start 'ask-writer repo)))
        (setq lispm-test--scripts
              `((,(lispm-agent-name ag)
                 ,(lispm-test--msg "tool_use"
                                   (lispm-test--tool "e1" "edit_file"
                                                     '((why . "first") (path . "seq.txt")
                                                       (old_text . "aaa") (new_text . "AAA")))
                                   (lispm-test--tool "e2" "edit_file"
                                                     '((why . "second") (path . "seq.txt")
                                                       (old_text . "bbb") (new_text . "BBB"))))
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Both edited.")))))
        (lispm-tell ag "edit both lines")
        (should (lispm-test--wait (lambda () (eq (lispm-agent-state ag) 'waiting)) 10))
        ;; Approve e1 while e2 is still `ask' (agent remains in `waiting' state).
        (lispm-approve-for ag "e1")
        (lispm-approve-for ag "e2")
        (should (lispm-test--wait
                 (lambda () (and (funcall (lispm-test--idle-p ag))
                                 (not (lispm-journal-busy-p ag))))
                 15))
        (should (equal (lispm-test--file repo "seq.txt") "AAA\nBBB\n"))))))

(provide 'lispm-hpma-journal-test)
;;; lispm-hpma-journal-test.el ends here
