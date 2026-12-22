;;; lispm-hpma-recall-test.el --- Tests for native multi-source recall and HPMA usability (#220)  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT tests verifying HPMA Phase 4 (#220) pure Emacs-native multi-source
;; `recall' (zero vectorization, zero external subprocesses) and multi-agent
;; integration invariants:
;;   1. Native buffer search over `episodes/*.org' and archived `sessions/*.org'
;;      (multi-word `regexp-opt', `|' ERE alternation via `lispm-tools-emacs-regexp',
;;      CJK, malformed-regex fallback, `* System' / `* Condition' / `:ignore:' /
;;      `:PROPERTIES:' / `**' tool-result & thinking exclusion, and live-session
;;      exclusion).
;;   2. Multi-source `recall' (`memory', `episodes', `sessions', `all') with
;;      zero disk writes on `memory.org'.
;;   3. System-agent `system/sessions/' recall, subagent `write_skill' guard,
;;      symlinked repository & partitioned-git canonicalization, project-scoped
;;      `lispm-workspace-resolve', and isolated subagent premature `DONE' guard.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm)
(require 'lispm-test)

;;;; 1. Native multi-source `recall' (`memory', `episodes', `sessions', `all')

(ert-deftest lispm-hpma-recall-test-multisource-native-recall ()
  "`recall' searches `memory', `episodes', and archived `sessions' natively."
  (lispm-test-env
    (let* ((agent (lispm-defagent archivist :root project))
           (proj-dir (lispm-project-directory project))
           (ep-dir (lispm-episodes-directory agent))
           (sess-dir (expand-file-name "sessions/" proj-dir))
           (archived (expand-file-name "20261001-120000-aaaa.org" sess-dir))
           (live-buf (lispm-session-buffer agent))
           (live-file (buffer-file-name live-buf)))
      (lispm-memory-remember agent "Compile Flags"
                             "Always pass byte-compile-error-on-warn in CI.")
      (make-directory ep-dir t)
      (with-temp-file (expand-file-name "2026-10-15.org" ep-dir)
        (insert "#+title: Episodes of 2026-10-15\n"
                "* 14:20 archivist\n"
                ":PROPERTIES:\n:AGENT: archivist_prop_noise\n:END:\n"
                "Diagnosed Redis lease renewal jitter under 50ms timeout.\n"))
      (with-temp-file (expand-file-name "2026-W41.org" ep-dir)
        (insert "#+title: Week 2026-W41\n"
                "* Summary\n"
                "完成了分布式账本快照校验与原子回滚。\n"))
      (make-directory sess-dir t)
      (with-temp-file archived
        (insert "#+title: Old session\n"
                "* System\n"
                "Frozen system boilerplate sentinel_only_in_system_prompt.\n"
                "* Summary\n"
                "Fixed WebSocket backpressure frame fragmentation bug.\n"
                "* User :ignore:\n"
                "ignored_draft_note_sentinel\n"
                "* User\n"
                "How did we tune keepalive?\n"
                "* Assistant\n"
                "** Thinking: internal thought\n"
                "#+begin_src json\n{\"thought\":\"raw_thinking_blob_sentinel\"}\n#+end_src\n"
                "** Reply\n"
                ",* Escaped heading: set SO_KEEPALIVE idle to 30s.\n"
                "** DONE read_file  calc.py\n"
                ":PROPERTIES:\n:TOOL_ID: call_1\n:END:\n"
                "*** Result\n"
                "#+begin_example\nraw_tool_result_dump_sentinel\n#+end_example\n"
                "** Reply\n"
                "Also enabled TCP_NODELAY_SECOND_REPLY_TOKEN after verifying.\n"))
      ;; Active session of BOTH `agent' AND a concurrent sibling agent must be excluded!
      (let* ((sibling (lispm-defagent sibling-worker :root project))
             (sib-buf (lispm-session-buffer sibling)))
        (dolist (pair (list (cons live-buf "dirty_live_session_secret_token")
                            (cons sib-buf "dirty_sibling_live_session_token")))
          (when (and (buffer-live-p (car pair)) (buffer-file-name (car pair)))
            (with-current-buffer (car pair)
              (let ((inhibit-read-only t))
                (goto-char (point-max))
                (insert "\n* User\n" (cdr pair) "\n")
                (let ((inhibit-message t) (lispm-inhibit-triggers t))
                  (save-buffer)))))))
      (let* ((mem-file (lispm-memory-file agent))
             (before-sha (lispm-file-sha256 mem-file)))
        ;; 1. Explicit `episodes' search (multi-word + CJK + skips `:PROPERTIES:').
        (should (string-match-p
                 "\\[Episode 2026-10-15\\] 14:20 archivist\nDiagnosed Redis lease"
                 (lispm-memory-recall agent "Redis renewal" nil "episodes")))
        (should (equal (lispm-memory-recall agent "archivist_prop_noise" nil "episodes")
                       "Nothing matches in the selected archive."))
        (should (string-match-p
                 "\\[Episode 2026-W41\\] Summary\n完成了分布式账本"
                 (lispm-memory-recall agent "分布式账本" nil "episodes")))
        ;; 2. Explicit `sessions' search finds `* Summary' and BOTH `** Reply' blocks
        ;;    (even after `** Thinking' and `** DONE read_file'), while excluding
        ;;    `* System', `:ignore:', `** Thinking', `*** Result', and ALL live sessions!
        (should (string-match-p
                 "\\[Session summary 20261001-120000-aaaa\\]\nFixed WebSocket backpressure"
                 (lispm-memory-recall agent "WebSocket fragmentation" nil "sessions")))
        (should (string-match-p
                 "\\[Session 20261001-120000-aaaa\\] Assistant\n\\* Escaped heading: set SO_KEEPALIVE"
                 (lispm-memory-recall agent "SO_KEEPALIVE" nil "sessions")))
        (should (string-match-p
                 "TCP_NODELAY_SECOND_REPLY_TOKEN"
                 (lispm-memory-recall agent "TCP_NODELAY_SECOND_REPLY_TOKEN" nil "sessions")))
        (dolist (noise '("sentinel_only_in_system_prompt"
                         "ignored_draft_note_sentinel"
                         "raw_thinking_blob_sentinel"
                         "raw_tool_result_dump_sentinel"
                         "dirty_live_session_secret_token"
                         "dirty_sibling_live_session_token"))
          (should (equal (lispm-memory-recall agent noise nil "sessions")
                         "Nothing matches in the selected archive.")))
        ;; 3. Regex alternation (`foo|bar') and malformed regex (`unclosed[bracket') fallback.
        (let ((rx-res (car (lispm-test--call
                            agent "recall"
                            '((query . "byte-compile|Redis|backpressure")
                              (source . "all"))))))
          (should (string-match-p "Compile Flags" rx-res))
          (should (string-match-p "Redis lease" rx-res))
          (should (string-match-p "backpressure" rx-res)))
        (should (string-match-p
                 "Nothing matches"
                 (lispm-memory-recall agent "unclosed[bracket" nil "episodes")))
        ;; 4. Default `recall' tool falls back to episodes/sessions when memory.org misses!
        (should (string-match-p
                 "Redis lease renewal"
                 (car (lispm-test--call agent "recall" '((query . "Redis"))))))
        ;; 5. Zero disk writes on `memory.org'.
        (should (equal (lispm-file-sha256 mem-file) before-sha))))))

;;;; 2. System-agent recall, subagent guards, symlink canonicalization & origin-scoped workspaces

(ert-deftest lispm-hpma-recall-test-system-sessions-guards-and-symlinks ()
  "System agent recalls `system/sessions/'; symlink & multi-project workspace invariants hold."
  (lispm-test-env
    ;; 1. System agent recalls both `system/sessions/' and retired `#+lispm_system: t' sessions.
    (let* ((sys (lispm-system-agent))
           (sys-sess (expand-file-name "sessions/" (lispm-system-directory)))
           (prior-sys (lispm-make-agent 'assistant project :system t))
           (prior-buf (lispm-session-buffer prior-sys)))
      (with-current-buffer prior-buf
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (insert "\n* Assistant\n** Reply\nConfigured PF_ANCHOR_FIREWALL_RULE on host.\n")
          (let ((inhibit-message t) (lispm-inhibit-triggers t))
            (save-buffer))))
      (lispm-retire prior-sys)
      (make-directory sys-sess t)
      (with-temp-file (expand-file-name "20261105-090000-sys1.org" sys-sess)
        (insert "* Summary\nConfigured launchd plist keepalive daemon.\n"))
      (should (string-match-p
               "launchd plist"
               (car (lispm-test--call sys "recall"
                                      '((query . "launchd|keepalive")
                                        (source . "sessions"))))))
      (should (string-match-p
               "PF_ANCHOR_FIREWALL_RULE"
               (car (lispm-test--call sys "recall"
                                      '((query . "PF_ANCHOR_FIREWALL_RULE")
                                        (source . "sessions")))))))
    ;; 2. Symlinked `lispm-directory' resolves partitioned git root accurately.
    (let* ((real-home (expand-file-name "real-home/" tmp))
           (sym-home (expand-file-name "sym-home" tmp))
           (proj-mem (expand-file-name "projects/demo/memory.org" real-home)))
      (make-directory (file-name-directory proj-mem) t)
      (with-temp-file proj-mem (insert "#+title: Demo\n"))
      (make-symbolic-link (directory-file-name real-home) sym-home)
      (let ((lispm-directory (file-name-as-directory sym-home))
            (lispm-git-scope 'partitioned))
        (should (file-equal-p (lispm-git--repo-root nil (list proj-mem))
                              (expand-file-name "projects/demo/" sym-home)))))
    ;; 3. Subagents are denied direct `write_skill' and directed to their parent agent.
    (lispm-defrole skill-worker :description "Worker" :tools '(write_skill))
    (let* ((lead (lispm-defagent skill-lead :role 'skill-worker :root project))
           (sub (lispm-make-agent (lispm-get-role 'skill-worker) project :name 'sub-sk)))
      (setf (lispm-agent-parent sub) (lispm-agent-id lead)
            (lispm-agent-policy sub) '((exec . auto)))
      (unwind-protect
          (pcase-let ((`(,txt . ,errp)
                       (lispm-test--call sub "write_skill"
                                         '((name . "demo-skill")
                                           (description . "Demo")
                                           (instructions . "Steps")))))
            (should errp)
            (should (string-search (lispm-agent-id lead) txt)))
        (lispm-forget-agent sub)))
    ;; 4. Symlinked repo root + multi-project origin-scoped `lispm-workspace-resolve' +
    ;;    isolated subagent premature `DONE' prevention.
    (when (executable-find "git")
      (let* ((real-repo (lispm-test--git-repo (expand-file-name "real-repo/" tmp)))
             (other-repo (lispm-test--git-repo (expand-file-name "other-repo/" tmp)))
             (sym-repo (expand-file-name "sym-repo" tmp))
             (created-ws nil)
             (other-ws nil))
        (make-symbolic-link (directory-file-name real-repo) sym-repo)
        (should (equal (lispm-journal--rel-path
                        (expand-file-name "README.md" real-repo)
                        (file-name-as-directory sym-repo))
                       "README.md"))
        (should (equal (lispm-journal--rel-path
                        (expand-file-name "sub/new.el" sym-repo)
                        real-repo)
                       "sub/new.el"))
        ;; Create identically named worktrees `"feat-div"' in two distinct projects!
        (lispm-workspace-create
         (file-name-as-directory sym-repo)
         (lambda (ws err) (when err (error "ws err: %s" err)) (setq created-ws ws))
         :kind 'git-worktree :name "feat-div")
        (lispm-workspace-create
         other-repo
         (lambda (ws err) (when err (error "ws err: %s" err)) (setq other-ws ws))
         :kind 'git-worktree :name "feat-div")
        (should (lispm-test--wait (lambda () (and created-ws other-ws)) 5))
        (should (equal (lispm-project-directory (file-name-as-directory sym-repo))
                       (lispm-project-directory (lispm-workspace-path created-ws))))
        ;; Origin scoping disambiguates identical short names across open projects!
        (should (eq (lispm-workspace-resolve "feat-div" sym-repo) created-ws))
        (should (eq (lispm-workspace-resolve "feat-div" other-repo) other-ws))
        (should (eq (lispm-workspace-resolve (lispm-workspace-path created-ws))
                    created-ws))
        (let* ((lead2 (lispm-defagent sym-lead :role 'skill-worker
                        :root (file-name-as-directory sym-repo)))
               (tid (lispm-tasks-add lead2 "Implement safe_div"))
               (sub2 (lispm-make-agent (lispm-get-role 'skill-worker)
                                       (lispm-workspace-path created-ws)
                                       :name 'sub-iso)))
          (lispm-workspace-attach sub2 created-ws)
          (setf (lispm-agent-parent sub2) (lispm-agent-id lead2))
          (unwind-protect
              (progn
                (lispm-tasks-claim sub2 tid 300)
                (should-error (lispm-tasks-update sub2 tid "DONE" "Premature close")
                              :type 'lispm-task-error)
                (lispm-tasks-update sub2 tid nil "Ready for parent review"))
            (lispm-forget-agent sub2)))))
    ;; 5. Multi-agent/unattended tools stay deferred for default single-agent sessions,
    ;;    are discoverable via `search_tools', and offer immediately when explicitly named in `:tools'.
    (let* ((daily (lispm-defagent daily-user :root project))
           (daily-names (mapcar #'lispm-tool-name (lispm-agent-tools* daily)))
           (collab-tools '("blackboard_read" "blackboard_write" "task_claim"
                           "workspace_enqueue_merge" "escalate")))
      (dolist (tname collab-tools)
        (should-not (member tname daily-names)))
      (dolist (pair '(("shared blackboard" . "blackboard_write")
                      ("claim task lease" . "task_claim")
                      ("merge queue reconcile" . "workspace_enqueue_merge")
                      ("unattended blocker" . "escalate")))
        (let ((found (mapcar #'lispm-tool-name
                             (car (lispm-tools-discover daily (car pair) 5)))))
          (should (member (cdr pair) found))))
      (lispm-test--call daily "search_tools"
                        '((query . "select:blackboard_read,workspace_enqueue_merge")))
      (let ((after-names (mapcar #'lispm-tool-name (lispm-agent-tools* daily))))
        (should (member "blackboard_read" after-names))
        (should (member "workspace_enqueue_merge" after-names))
        (should-not (member "task_claim" after-names)))
      ;; Explicit role `:tools' offers named deferred tools upfront, while wildcards stay deferred!
      (lispm-defrole coord-explicit :description "Coordinator"
        :tools '(read_file workspace_enqueue_merge task_claim "blackboard_*"))
      (let* ((coord (lispm-defagent coord-ag :role 'coord-explicit :root project))
             (cnames (mapcar #'lispm-tool-name (lispm-agent-tools* coord))))
        (should (member "workspace_enqueue_merge" cnames))
        (should (member "task_claim" cnames))
        (should-not (member "blackboard_read" cnames))
        (should (lispm-tools-allowed-p coord "blackboard_read"))))))

;;;; 3. Resident system agent startup, session/inbox restoration, and `list_agents'

(ert-deftest lispm-hpma-recall-test-resident-system-agent-startup ()
  "`lispm-system-agent' starts resident, appears in `list_agents', and restores session/inbox."
  (lispm-test-env
    (let* ((sys-root (file-name-as-directory (expand-file-name "sys-home/" tmp)))
           (lispm-system-agent-root sys-root)
           (lispm-save-sessions t))
      (make-directory sys-root t)
      ;; 0. `lispm-system-agent-autostart nil' suppresses automatic startup.
      (let ((noninteractive nil)
            (lispm-system-agent-autostart nil))
        (lispm-system-agent-maybe-start)
        (should-not (lispm-agents)))
      ;; 1. Fresh interactive startup declares `lispm' without creating an empty `.org' on disk,
      ;;    and project agents immediately see and reach `lispm' in `list_agents' and `# Other agents'.
      (let ((noninteractive nil))
        (lispm-system-agent-maybe-start))
      (let ((sys (lispm-get-agent 'lispm t)))
        (should sys)
        (should (lispm-system-agent-p sys))
        (should-not (buffer-live-p (lispm-agent-buffer sys)))
        (should-not (lispm-session-files-in "projects/*/sessions/*.org"))
        (let* ((proj-ag (lispm-start nil project))
               (prompt (lispm-system-prompt proj-ag))
               (listed (car (lispm-test--call proj-ag "list_agents" nil))))
          (should (string-search "- lispm (system," prompt))
          (should (string-search "- lispm (system," listed)))
        ;; 2. Run a turn on `lispm' that loads a deferred tool, save session, and crash Emacs.
        (lispm-session-buffer sys)
        (setf (lispm-agent-policy sys) '((read . auto)))
        (setq lispm-test--scripts
              `((lispm ,(lispm-test--msg
                         "tool_use"
                         (lispm-test--tool "st-1" "search_tools"
                                           '((query . "select:list_agents"))))
                       ,(lispm-test--msg "end_turn"
                                         (lispm-test--text "System agent online.")))))
        (lispm-tell sys "Status check")
        (should (lispm-test--wait (lispm-test--idle-p sys) 5))
        (lispm-save-session sys)
        (let ((saved-id (lispm-agent-id sys)))
          (lispm-test--crash-all)
          (should-not (lispm-agents))
          ;; Restart restores exact `:id', live session buffer, and loaded deferred tools!
          (let ((noninteractive nil))
            (lispm-system-agent-maybe-start))
          (let ((revived (lispm-get-agent 'lispm t)))
            (should revived)
            (should (equal (lispm-agent-id revived) saved-id))
            (should (buffer-live-p (lispm-agent-buffer revived)))
            (should (member "list_agents" (lispm-agent-loaded-tools revived)))
            ;; 3. Enqueue a pending inbox message, crash, and verify startup drains it!
            (lispm-inbox-enqueue sys-root saved-id 'lispm
                                 (list :id "i-boot-1" :from "peer-worker"
                                       :text "Sync finished"))
            (lispm-test--crash-all)
            (setq lispm-test--scripts
                  `((lispm ,(lispm-test--msg "end_turn"
                                             (lispm-test--text "Acknowledged sync.")))))
            (lispm-system-agent-start)
            (let ((woken (lispm-system-agent)))
              (should (lispm-test--wait
                       (lambda ()
                         (and (eq (lispm-agent-state woken) 'idle)
                              (equal (lispm-agent-last-reply woken)
                                     "Acknowledged sync.")))
                       5))
              ;; 4. Park `lispm' at `* WAITING Condition: Escalated', crash, and verify
              ;;    startup immediately restores `waiting' state and `lispm-agenda'!
              (lispm-tools-load woken '("escalate"))
              (setf (lispm-agent-policy woken) '((read . auto)))
              (setq lispm-test--scripts
                    `((lispm ,(lispm-test--msg
                               "tool_use"
                               (lispm-test--tool
                                "esc-sys" "escalate"
                                '((summary . "Approve global upgrade?")))))))
              (lispm-tell woken "Run global upgrade" :from "cron")
              (should (lispm-test--wait
                       (lambda () (eq (lispm-agent-state woken) 'waiting))
                       5))
              (lispm-save-session woken)
              (lispm-test--crash-all)
              (lispm-system-agent-start)
              (let ((parked (lispm-system-agent)))
                (should (eq (lispm-agent-state parked) 'waiting))
                (should (eq (plist-get (lispm-agent-condition parked) :type)
                            'escalated))
                (save-window-excursion
                  (lispm-agenda)
                  (with-current-buffer "*Org Agenda*"
                    (should (string-search "Condition: Escalated" (buffer-string))))
                  (when (get-buffer "*Org Agenda*")
                    (kill-buffer "*Org Agenda*")))))))))))

(provide 'lispm-hpma-recall-test)
;;; lispm-hpma-recall-test.el ends here
