;;; lispm-hpma-blackboard-test.el --- HPMA Phase 2 blackboard, leased task DAG, and merge queue tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Witnesses for HPMA Phase 2 (#218):
;;   1. Shared CAS blackboard (`blackboard.org'): replace/append modes,
;;      optimistic `:expected-revision' CAS conflicts, watcher notifications,
;;      and system-prompt topic listing.
;;   2. Lease-backed Task DAG (`tasks.org'): cycle rejection, `BLOCKED' ->
;;      `TODO' automatic unblocking, `lispm-task-ready-functions', exclusive
;;      `task_claim' leases, and expired-lease reclamation.
;;   3. Serialized Verified Workspace Merge Queue: FIFO serialized landing
;;      across concurrent workspaces, pre-ref-update test gate rejection on
;;      semantically broken merges, timeout enforcement, and workspace cleanup.

;;; Code:

(require 'ert)
(require 'lispm-test)
(require 'lispm-blackboard)
(require 'lispm-merge-queue)

(ert-deftest lispm-hpma-blackboard-test-cas-and-notifications ()
  "Shared blackboard enforces optimistic revision CAS, append, hooks, and prompt."
  (lispm-test-env
    (let* ((a1 (lispm-defagent arch :root project))
           (a2 (lispm-defagent impl :root project))
           (events nil))
      (let ((lispm-blackboard-change-functions
             (list (lambda (ag topic rev scope)
                     (push (list (lispm-principal-name ag) topic rev scope) events)))))
        (should (equal (lispm-blackboard-read a1) "Blackboard is empty."))
        ;; Create revision 1 with expected-revision 0.
        (should (= (lispm-blackboard-write a1 "API Contract" "GET /v1/items -> 200"
                                           :expected-revision 0
                                           :tags '("api" "v1"))
                   1))
        ;; Stale expected-revision 0 or 99, or omitted expected-revision in replace mode,
        ;; signals `lispm-blackboard-cas-error'.
        (should-error (lispm-blackboard-write a2 "API Contract" "clobber")
                      :type 'lispm-blackboard-cas-error)
        (should-error (lispm-blackboard-write a2 "API Contract" "clobber"
                                              :expected-revision 0)
                      :type 'lispm-blackboard-cas-error)
        (should-error (lispm-blackboard-write a2 "API Contract" "clobber"
                                              :expected-revision 99)
                      :type 'lispm-blackboard-cas-error)
        ;; Matching expected-revision 1 in append mode advances to revision 2.
        (should (= (lispm-blackboard-write a2 "API Contract" "Added pagination cursor."
                                           :mode 'append
                                           :expected-revision 1)
                   2))
        (let ((text (lispm-blackboard-read a1 "API Contract"))
              (listing (lispm-blackboard-read a1)))
          (should (string-search "[rev 2, by impl" text))
          (should (string-search "GET /v1/items -> 200" text))
          (should (string-search "Added pagination cursor." text))
          (should (string-search "- API Contract [rev 2, by impl]" listing)))
        ;; Tool round-trip and system prompt injection.
        (let ((res (car (lispm-test--call a1 "blackboard_write"
                                          '((topic . "Build Status")
                                            (content . "All green"))))))
          (should (string-search "revision 1" res)))
        (let ((prompt (lispm-system-prompt a2)))
          (should (string-search "# Shared blackboard" prompt))
          (should (string-search "API Contract [rev 2" prompt))
          (should (string-search "Build Status [rev 1" prompt)))
        (should (= (length events) 3))
        ;; Subagents are append-only on project blackboard; parent consolidates via replace!
        (let ((sub (lispm-make-agent (lispm-get-role 'impl) project :name 'sub-impl)))
          (setf (lispm-agent-parent sub) (lispm-agent-id a1)
                (lispm-agent-policy sub) '((memory . auto)))
          (unwind-protect
              (progn
                (should-error (lispm-blackboard-write sub "API Contract" "hijack"
                                                      :mode 'replace :expected-revision 2)
                              :type 'lispm-blackboard-error)
                (should-error (lispm-blackboard-write sub "Global" "hijack"
                                                      :mode 'append :scope 'system)
                              :type 'lispm-blackboard-error)
                (pcase-let ((`(,txt . ,errp)
                             (lispm-test--call sub "blackboard_write"
                                               '((topic . "API Contract")
                                                 (content . "hijack")
                                                 (mode . "replace")
                                                 (expected_revision . 2)))))
                  (should errp)
                  (should (string-search "append" txt)))
                ;; Subagent append succeeds; parent consolidates into rev 4!
                (pcase-let ((`(,txt . ,errp)
                             (lispm-test--call sub "blackboard_write"
                                               '((topic . "API Contract")
                                                 (content . "Proposed /v1/items?limit=50")))))
                  (should-not errp)
                  (should (string-search "revision 3" txt)))
                (should (= (lispm-blackboard-write
                            a1 "API Contract"
                            "GET /v1/items?cursor=&limit=50 -> 200"
                            :mode 'replace :expected-revision 3)
                           4)))
            (lispm-forget-agent sub)))))))

(ert-deftest lispm-hpma-blackboard-test-leased-task-dag ()
  "Task DAG enforces cycle-freedom, exclusive leases, expiry reclaim, and auto-unblocking."
  (lispm-test-env
    (let* ((w1 (lispm-defagent worker-1 :root project))
           (w2 (lispm-defagent worker-2 :root project))
           (unblocked-ids nil))
      (let ((lispm-task-ready-functions
             (list (lambda (_ag task)
                     (push (plist-get task :id) unblocked-ids)))))
        (let* ((t1 (lispm-tasks-add w1 "Design schema"))
               (t2 (lispm-tasks-add w1 "Implement store" "Needs schema" (list t1)))
               (t3 (lispm-tasks-add w1 "Write CLI" nil (list t2))))
          ;; t1 starts TODO; t2 and t3 start BLOCKED because dependencies are not DONE.
          (should (equal (plist-get (lispm-tasks--find w1 t1) :todo) "TODO"))
          (should (equal (plist-get (lispm-tasks--find w1 t2) :todo) "BLOCKED"))
          (should (equal (plist-get (lispm-tasks--find w1 t3) :todo) "BLOCKED"))
          ;; Cycle checks: self-dependency and 3-node cycle t1 -> t3 -> t2 -> t1 rejected!
          (should-error (lispm-tasks-update w1 t1 nil nil (list t1))
                        :type 'lispm-task-cycle-error)
          (should-error (lispm-tasks-update w1 t1 nil nil (list t3))
                        :type 'lispm-task-cycle-error)
          (should-error (lispm-tasks-add w1 "Bad dep" nil '("Tdeadbeef"))
                        :type 'lispm-task-error)
          ;; Claiming blocked task t2 fails with `lispm-task-claim-error'.
          (should-error (lispm-tasks-claim w2 t2) :type 'lispm-task-claim-error)
          ;; Auto-claim picks the only ready task t1 for w1; w2 gets nil (and explicit claim fails).
          (let ((c1 (lispm-tasks-claim w1 nil 300)))
            (should (equal (plist-get c1 :id) t1))
            (should (equal (plist-get c1 :todo) "NEXT"))
            (should (equal (plist-get c1 :owner) "worker-1")))
          (should-not (lispm-tasks-claim w2))
          (should-error (lispm-tasks-claim w2 t1) :type 'lispm-task-claim-error)
          ;; Simulate lease expiration -> w2 can now reclaim t1!
          (with-current-buffer (lispm-tasks-buffer w1 t)
            (let ((expected (lispm-file-sha256 (buffer-file-name))))
              (lispm-memory-commit-buffer
               (current-buffer)
               (lambda ()
                 (goto-char (plist-get (lispm-tasks--find w1 t1) :beg))
                 (org-entry-put nil "LEASE_UNTIL"
                                (format "%.0f" (- (float-time) 10))))
               expected)))
          (let ((reclaimed (lispm-tasks-claim w2 t1 300)))
            (should (equal (plist-get reclaimed :owner) "worker-2")))
          ;; Completing t1 automatically promotes t2 from BLOCKED -> TODO and fires ready hook!
          (setq unblocked-ids nil)
          (lispm-tasks-update w2 t1 "DONE" "Schema finalized")
          (should (equal unblocked-ids (list t2)))
          (should (equal (plist-get (lispm-tasks--find w1 t2) :todo) "TODO"))
          (should (equal (plist-get (lispm-tasks--find w1 t3) :todo) "BLOCKED"))
          ;; Preserve existing dependencies when calling 4-arg `lispm-tasks-update'.
          (lispm-tasks-update w1 t3 nil "Still waiting on store")
          (should (equal (plist-get (lispm-tasks--find w1 t3) :depends-on) (list t2)))
          ;; Adding an unfinished dependency to a TODO task automatically demotes it to BLOCKED.
          (let ((t4 (lispm-tasks-add w1 "Write docs")))
            (should (equal (plist-get (lispm-tasks--find w1 t4) :todo) "TODO"))
            (lispm-tasks-update w1 t4 nil nil (list t2))
            (should (equal (plist-get (lispm-tasks--find w1 t4) :todo) "BLOCKED"))
            (lispm-tasks-update w1 t4 nil nil nil)
            (should (equal (plist-get (lispm-tasks--find w1 t4) :todo) "TODO"))
            ;; Ephemeral worker holding an expired lease is automatically retired on takeover!
            (let ((ephem (lispm-make-agent (lispm-get-role 'worker-1) project
                                           :name 'ephem-zombie)))
              (setf (lispm-agent-parent ephem) (lispm-agent-id w1))
              (should (lispm-get-agent 'ephem-zombie t))
              (lispm-tasks-claim ephem t4 300)
              (with-current-buffer (lispm-tasks-buffer w1 t)
                (let ((expected (lispm-file-sha256 (buffer-file-name))))
                  (lispm-memory-commit-buffer
                   (current-buffer)
                   (lambda ()
                     (goto-char (plist-get (lispm-tasks--find w1 t4) :beg))
                     (org-entry-put nil "LEASE_UNTIL"
                                    (format "%.0f" (- (float-time) 10))))
                   expected)))
              (lispm-tasks-claim w2 t4 300)
              (should-not (lispm-get-agent 'ephem-zombie t)))))))))

(ert-deftest lispm-hpma-blackboard-test-verified-merge-queue ()
  "Merge queue serializes concurrent landings, blocks failing/hung tests, and advances target ref."
  (skip-unless (executable-find "git"))
  (lispm-test-env
    (let* ((main (lispm-test--git-repo (file-truename project)))
           (ws-store (expand-file-name "../mq-store/" main))
           (await (lambda (fn)
                    (let ((done nil) (res nil))
                      (funcall fn (lambda (r &optional _err) (setq res r done t)))
                      (should (lispm-test--wait (lambda () done) 15))
                      res))))
      ;; Seed repository with a contract: `a.txt` must say "ok", `b.txt` must say "ok",
      ;; and `broken.txt` must NOT exist.
      (lispm-test--write (expand-file-name "a.txt" main) "init\n")
      (lispm-test--write (expand-file-name "b.txt" main) "init\n")
      (lispm-test--write (expand-file-name "check.sh" main)
                         "#!/bin/sh\nset -e\n[ ! -f broken.txt ]\ngrep -q '^good' a.txt || grep -q '^init' a.txt\n")
      (set-file-modes (expand-file-name "check.sh" main) #o755)
      (lispm-test--git main "add" "a.txt" "b.txt" "check.sh")
      (lispm-test--git main "commit" "-q" "-m" "Seed repo with check.sh")
      (let ((ws-good-1 (funcall await
                                (lambda (cb)
                                  (lispm-workspace-create main cb :kind 'git-worktree
                                                          :name "g1" :directory ws-store))))
            (ws-bad (funcall await
                             (lambda (cb)
                               (lispm-workspace-create main cb :kind 'git-worktree
                                                       :name "bad" :directory ws-store))))
            (ws-good-2 (funcall await
                                (lambda (cb)
                                  (lispm-workspace-create main cb :kind 'git-worktree
                                                          :name "g2" :directory ws-store)))))
        ;; Edit disjoint files across all three worktrees:
        ;; 1. ws-good-1 updates a.txt -> "good-1\n" (passes check.sh)
        ;; 2. ws-bad adds broken.txt (merges cleanly syntactically, FAILS check.sh!)
        ;; 3. ws-good-2 updates b.txt -> "good-2\n" (passes check.sh on top of ws-good-1!)
        (lispm-test--write (expand-file-name "a.txt" (lispm-workspace-path ws-good-1)) "good-1\n")
        (lispm-test--write (expand-file-name "broken.txt" (lispm-workspace-path ws-bad)) "boom\n")
        (lispm-test--write (expand-file-name "b.txt" (lispm-workspace-path ws-good-2)) "good-2\n")
        ;; Enqueue all three simultaneously into the FIFO merge queue!
        (let (r1 rbad r2)
          (lispm-merge-queue-enqueue ws-good-1 (lambda (r) (setq r1 r))
                                     :verify-command "sh ./check.sh"
                                     :commit-uncommitted t
                                     :sync-worktree t)
          (lispm-merge-queue-enqueue ws-bad (lambda (r) (setq rbad r))
                                     :verify-command "sh ./check.sh"
                                     :commit-uncommitted t
                                     :sync-worktree t)
          (lispm-merge-queue-enqueue ws-good-2 (lambda (r) (setq r2 r))
                                     :verify-command "sh ./check.sh"
                                     :commit-uncommitted t
                                     :cleanup-on-merge t
                                     :sync-worktree t)
          (should (lispm-test--wait (lambda () (and r1 rbad r2)) 20))
          ;; ws-good-1 landed and verified!
          (should (eq (plist-get r1 :status) 'ok))
          (should (plist-get r1 :verified))
          ;; ws-bad was rejected by verification gate without advancing HEAD!
          (should (eq (plist-get rbad :status) 'verify-failed))
          ;; ws-good-2 landed on top of ws-good-1 and cleaned up its worktree!
          (should (eq (plist-get r2 :status) 'ok))
          (should (plist-get r2 :verified))
          (should (plist-get r2 :cleaned))
          (should-not (file-exists-p (lispm-workspace-path ws-good-2)))
          ;; Verify HEAD commit tree AND checked-out working tree/index on main match cleanly!
          (should (equal (string-trim (lispm-test--git main "show" "HEAD:a.txt")) "good-1"))
          (should (equal (string-trim (lispm-test--git main "show" "HEAD:b.txt")) "good-2"))
          (should (equal (lispm-test--file main "a.txt") "good-1\n"))
          (should (equal (lispm-test--file main "b.txt") "good-2\n"))
          (should (equal (string-trim (lispm-test--git main "status" "--porcelain")) ""))
          (should-not (member "broken.txt"
                              (split-string (lispm-test--git main "ls-tree" "--name-only" "HEAD")
                                            "\n" t))))
        ;; Queue key normalization maps nil, "HEAD", branch name, and full ref identically.
        (let ((branch-ref (lispm-merge-queue--git-head-ref main)))
          (should (string-prefix-p "refs/heads/" branch-ref))
          (let ((short (string-remove-prefix "refs/heads/" branch-ref)))
            (should (equal (lispm-merge-queue--key ws-bad nil)
                           (lispm-merge-queue--key ws-bad "HEAD")))
            (should (equal (lispm-merge-queue--key ws-bad nil)
                           (lispm-merge-queue--key ws-bad short)))
            (should (equal (lispm-merge-queue--key ws-bad nil)
                           (lispm-merge-queue--key ws-bad branch-ref)))))
        ;; Verify mandatory timeout kills hanging verify_command AND grandchild processes.
        (lispm-test--write (expand-file-name "broken.txt" (lispm-workspace-path ws-bad)) "still-here\n")
        (let* ((pid-file (expand-file-name "grandchild.pid" tmp))
               (rtmo (funcall await
                              (lambda (cb)
                                (lispm-merge-queue-enqueue
                                 ws-bad cb
                                 :verify-command (format "sleep 30 & echo $! > %s; wait"
                                                         (shell-quote-argument pid-file))
                                 :verify-timeout 0.4
                                 :commit-uncommitted t)))))
          (should (eq (plist-get rtmo :status) 'verify-failed))
          (should (plist-get rtmo :timed-out))
          (when (file-readable-p pid-file)
            (let ((gpid (string-to-number (string-trim (lispm-test--disk pid-file)))))
              (when (> gpid 0)
                (should (lispm-test--wait
                         (lambda () (not (eql 0 (signal-process gpid 0))))
                         2))))))))))

(ert-deftest lispm-hpma-blackboard-test-security-cow-and-lease-ownership ()
  "Verify `verify_command' shell-policy gating, CoW merged-tree verify, and lease ownership."
  (lispm-test-env
    ;; 1. `workspace_enqueue_merge' enforces shell policy, outside-root approval, and parent review.
    (let* ((tool (lispm-get-tool "workspace_enqueue_merge"))
           (other-proj (file-name-as-directory (expand-file-name "other-proj/" tmp)))
           (await-ws (lambda (dir name)
                       (let ((done :pending))
                         (lispm-workspace-create
                          dir (lambda (res &optional err)
                                (when err (error "%s" err))
                                (setq done res))
                          :kind 'cow-clone :name name)
                         (should (lispm-test--wait (lambda () (not (eq done :pending))) 10))
                         done))))
      (make-directory other-proj t)
      (lispm-defrole write-only-merger "May write in own root, may not run shell."
        :policy '((write . auto) (shell . deny)))
      (let* ((ws-own (funcall await-ws project "own-cw"))
             (ws-foreign (funcall await-ws other-proj "foreign-cw"))
             (parent (lispm-start 'write-only-merger project))
             (sub (lispm-start 'write-only-merger (lispm-workspace-path ws-own))))
        (lispm-set-parent sub (lispm-agent-id parent))
        ;; Parent rooted at `project' may merge `ws-own' (`auto'), cannot run `verify_command' (`deny'),
        ;; and must ask (`ask') before touching foreign `other-proj'!
        (should (eq (lispm-tool-action parent tool `((why . "merge own")
                                                     (workspace_id . ,(lispm-workspace-id ws-own))))
                    'auto))
        (should (eq (lispm-tool-action parent tool `((why . "run cmd")
                                                     (workspace_id . ,(lispm-workspace-id ws-own))
                                                     (verify_command . "id")))
                    'deny))
        (should (eq (lispm-tool-action parent tool `((why . "foreign")
                                                     (workspace_id . ,(lispm-workspace-id ws-foreign))))
                    'ask))
        ;; Isolated subagent is DENIED self-merging into outer `origin'; must defer to parent!
        (should (eq (lispm-tool-action sub tool `((why . "self merge")
                                                  (workspace_id . ,(lispm-workspace-id ws-own))))
                    'deny))))
    ;; 2. `cow-clone' runs `verify_command' on the merged candidate tree (origin + clone).
    (let* ((plain (file-name-as-directory (expand-file-name "cow-orig/" tmp)))
           (await (lambda (fn)
                    (let ((done :pending))
                      (funcall fn (lambda (res &optional err)
                                    (when err (error "%s" err))
                                    (setq done res)))
                      (should (lispm-test--wait (lambda () (not (eq done :pending))) 15))
                      done))))
      (make-directory plain t)
      (lispm-test--write (expand-file-name "part1.txt" plain) "one\n")
      (let ((ws (funcall await (lambda (cb) (lispm-workspace-create plain cb :kind 'cow-clone :name "cw")))))
        ;; Concurrent addition in origin + new file in clone: verify sees BOTH in merged tree!
        (lispm-test--write (expand-file-name "from-origin.txt" plain) "orig\n")
        (lispm-test--write (expand-file-name "from-clone.txt" (lispm-workspace-path ws)) "clone\n")
        (let ((res (funcall await
                            (lambda (cb)
                              (lispm-merge-queue-enqueue
                               ws cb
                               :verify-command "test -f from-origin.txt && test -f from-clone.txt")))))
          (should (eq (plist-get res :status) 'ok))
          (should (plist-get res :verified))
          (should (equal (lispm-test--file plain "from-clone.txt") "clone\n")))))
    ;; 3. Lease ownership blocks `lispm-tasks-update' from non-owners and releases on session end.
    (let ((a (lispm-defagent lease-a :role 'assistant :root project))
          (b (lispm-defagent lease-b :role 'assistant :root project)))
      (let ((tid (lispm-tasks-add a "Owned task")))
        (should (lispm-tasks-claim a tid 600))
        (should-error (lispm-tasks-update b tid "DONE" "hijack")
                      :type 'lispm-task-claim-error)
        ;; Session end releases unfinished NEXT lease so `b' can claim immediately.
        (lispm-tasks-release-owned a)
        (should (equal (plist-get (lispm-tasks-claim b tid 600) :owner) "lease-b"))))))

(provide 'lispm-hpma-blackboard-test)
;;; lispm-hpma-blackboard-test.el ends here
