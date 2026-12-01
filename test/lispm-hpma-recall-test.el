;;; lispm-hpma-recall-test.el --- Tests for grep-based multi-source recall and HPMA usability (#220)  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT tests verifying HPMA Phase 4 (#220) pure `rg'/`grep' recall (zero
;; vectorization) and multi-agent integration invariants:
;;   1. Real `rg'/`grep' execution over `episodes/*.org' and archived
;;      `sessions/*.org' (fixed-string words, `|' regex alternation, CJK,
;;      malformed-regex fallback, `* System' section exclusion, and active
;;      live-session exclusion).
;;   2. Multi-source `recall' (`memory', `episodes', `sessions', `all') with
;;      zero disk writes on `memory.org'.
;;   3. System-agent `system/sessions/' grep, subagent `write_skill' guard,
;;      symlinked repository canonicalization, workspace name/branch/path
;;      resolution, and isolated subagent premature `DONE' prevention.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm)
(require 'lispm-test)

;;;; 1. Multi-source `rg'/`grep' recall (`memory', `episodes', `sessions', `all')

(ert-deftest lispm-hpma-recall-test-multisource-grep-recall ()
  "`recall' greps `memory', `episodes', and archived `sessions' without touching disk."
  (lispm-test-env
    (let* ((agent (lispm-defagent archivist :root project))
           (proj-dir (lispm-project-directory project))
           (ep-dir (expand-file-name "episodes/" proj-dir))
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
                "* User\n"
                "How did we tune keepalive?\n"
                "* Assistant\n"
                "Set SO_KEEPALIVE idle to 30s.\n"))
      ;; Write a unique token into the LIVE active session file and verify it does NOT leak!
      (when (and live-file (buffer-live-p live-buf))
        (with-current-buffer live-buf
          (let ((inhibit-read-only t))
            (goto-char (point-max))
            (insert "\n* User\ndirty_live_session_secret_token\n")
            (let ((inhibit-message t) (lispm-inhibit-triggers t))
              (save-buffer)))))
      (let* ((mem-file (lispm-memory-file agent))
             (before-sha (lispm-file-sha256 mem-file)))
        ;; 1. Explicit `episodes' grep (multi-word + CJK).
        (should (string-match-p
                 "\\[Episode 2026-10-15\\]\\(?:.\\|\n\\)*Redis lease"
                 (lispm-memory-recall agent "Redis renewal" nil "episodes")))
        (should (string-match-p
                 "\\[Episode 2026-W41\\]\\(?:.\\|\n\\)*分布式账本"
                 (lispm-memory-recall agent "分布式账本" nil "episodes")))
        ;; 2. Explicit `sessions' grep finds both `* Summary' and archived dialogue,
        ;;    while excluding `* System' boilerplate and active live session!
        (should (string-match-p
                 "\\[Session summary 20261001-120000-aaaa\\]\\(?:.\\|\n\\)*backpressure"
                 (lispm-memory-recall agent "WebSocket fragmentation" nil "sessions")))
        (should (string-match-p
                 "SO_KEEPALIVE"
                 (lispm-memory-recall agent "SO_KEEPALIVE" nil "sessions")))
        (should (equal (lispm-memory-recall agent "sentinel_only_in_system_prompt" nil "sessions")
                       "Nothing matches in the selected archive."))
        (should (equal (lispm-memory-recall agent "dirty_live_session_secret_token" nil "sessions")
                       "Nothing matches in the selected archive."))
        ;; 3. Regex alternation (`foo|bar') and malformed regex (`arr[0') fallback.
        (let ((rx-res (car (lispm-test--call-async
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
                 (car (lispm-test--call-async agent "recall" '((query . "Redis"))))))
        ;; 5. Zero disk writes on `memory.org'.
        (should (equal (lispm-file-sha256 mem-file) before-sha))))))

;;;; 2. System-agent session grep, subagent skill guard, and symlink/workspace invariants

(ert-deftest lispm-hpma-recall-test-system-sessions-guards-and-symlinks ()
  "System agent greps `system/sessions/'; subagent & symlink invariants hold."
  (lispm-test-env
    ;; 1. System agent resolves `system/sessions/' without creating a bogus project slug.
    (let* ((sys (lispm-system-agent))
           (sys-sess (expand-file-name "sessions/" (lispm-system-directory))))
      (make-directory sys-sess t)
      (with-temp-file (expand-file-name "20261105-090000-sys1.org" sys-sess)
        (insert "* Summary\nConfigured launchd plist keepalive daemon.\n"))
      (should (string-match-p
               "launchd plist"
               (car (lispm-test--call-async sys "recall"
                                            '((query . "launchd|keepalive")
                                              (source . "sessions")))))))
    ;; 2. Subagents are denied direct `write_skill' and directed to their parent agent.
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
    ;; 3. Symlinked repo root + git-worktree resolve to identical project directory,
    ;; `lispm-journal--rel-path' never escapes via `../../', `lispm-workspace-resolve'
    ;; matches name/branch/path, and isolated subagents cannot prematurely close tasks.
    (when (executable-find "git")
      (let* ((real-repo (lispm-test--git-repo (expand-file-name "real-repo/" tmp)))
             (sym-repo (expand-file-name "sym-repo" tmp))
             (created-ws nil))
        (make-symbolic-link (directory-file-name real-repo) sym-repo)
        (should (equal (lispm-journal--rel-path
                        (expand-file-name "README.md" real-repo)
                        (file-name-as-directory sym-repo))
                       "README.md"))
        (should (equal (lispm-journal--rel-path
                        (expand-file-name "sub/new.el" sym-repo)
                        real-repo)
                       "sub/new.el"))
        (lispm-workspace-create
         (file-name-as-directory sym-repo)
         (lambda (ws err)
           (when err (error "ws err: %s" err))
           (setq created-ws ws))
         :kind 'git-worktree :name "feat-div")
        (should (lispm-test--wait (lambda () created-ws) 5))
        (should (equal (lispm-project-directory (file-name-as-directory sym-repo))
                       (lispm-project-directory (lispm-workspace-path created-ws))))
        (should (eq (lispm-workspace-resolve "feat-div") created-ws))
        (should (eq (lispm-workspace-resolve (lispm-workspace-branch created-ws))
                    created-ws))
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
            (lispm-forget-agent sub2)))))))

(provide 'lispm-hpma-recall-test)
;;; lispm-hpma-recall-test.el ends here
