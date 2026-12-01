;;; lispm-hpma-recall-test.el --- Tests for Layer-2 hybrid index and multi-source async recall (#220)  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT tests verifying HPMA Phase 4 (#220):
;;   1. Shared Layer-2 `lispm-index' tokenization (camelCase, snake/kebab,
;;      CJK bigrams/unigrams), BM25 + keyword/title ranking, cosine
;;      similarity, and stamp-cached chunking.
;;   2. Multi-source ranked `recall' across `memory.org', `episodes/*.org'
;;      (day/week/month), and archived session handover `* Summary' sections
;;      (for both project and system agents), preserving zero disk writes on
;;      `memory.org'.
;;   3. Asynchronous non-blocking `recall' embedding scoring + query-cache
;;      reuse, and parent-first subagent guard on `write_skill'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm)
(require 'lispm-test)

;;;; 1. Layer-2 `lispm-index' tokenizer, BM25, cosine, and caching

(ert-deftest lispm-hpma-recall-test-index-tokenize-bm25-and-cosine ()
  "Tokenizer splits camelCase, identifiers, and CJK n-grams; BM25 & cosine rank."
  (let ((toks (lispm-index-tokenize "parseJsonBody foo-bar_baz 持久化检索")))
    (should (member "parsejsonbody" toks))
    (should (member "parse" toks))
    (should (member "json" toks))
    (should (member "body" toks))
    (should (member "foo-bar_baz" toks))
    (should (member "foo" toks))
    (should (member "持久" toks))
    (should (member "检索" toks)))
  (should (< (abs (- (lispm-index-cosine-similarity [1.0 0.0] [1.0 0.0]) 1.0))
             1e-6))
  (should (< (abs (lispm-index-cosine-similarity [1.0 0.0] [0.0 1.0]))
             1e-6))
  (lispm-test-env
    (let ((doc (expand-file-name "arch.org" project)))
      (with-temp-file doc
        (insert "#+title: Architecture\n"
                "* Parser Pipeline  :wire:\n"
                "Uses parseJsonBody to decode frames.\n"
                "* Storage Engine\n"
                "Uses 持久化索引 for lock-free reads.\n"))
      (let ((chunks (lispm-index-file-chunks doc 500 'knowledge)))
        (should (= (length chunks) 2))
        ;; Subtoken `json' finds `parseJsonBody'.
        (let ((hits1 (lispm-index-search "json" chunks :limit 2)))
          (should (equal (plist-get (car hits1) :title) "Parser Pipeline")))
        ;; CJK bigram query finds `Storage Engine'.
        (let ((hits2 (lispm-index-search "持久化" chunks :limit 2)))
          (should (equal (plist-get (car hits2) :title) "Storage Engine")))))))

;;;; 2. Multi-source ranked `recall' (`memory', `episodes', `sessions', `all')

(ert-deftest lispm-hpma-recall-test-multisource-hybrid-recall ()
  "`recall' ranks across memory, episodes, and archived session summaries cleanly."
  (lispm-test-env
    (let* ((agent (lispm-defagent archivist :root project))
           (_ (lispm-session-buffer agent)))
      ;; 1. Populate `memory.org'.
      (lispm-test--call
       agent "remember"
       '((title . "Compile Flags")
         (content . "Always pass byte-compile-error-on-warn in CI.")
         (tags . ["build"])))
      ;; 2. Populate daily and weekly `episodes/*.org'.
      (let ((ep-dir (lispm-episodes-directory agent)))
        (make-directory ep-dir t)
        (with-temp-file (expand-file-name "2026-10-15.org" ep-dir)
          (insert "#+title: Episodes of 2026-10-15\n"
                  "* 14:00 archivist\n"
                  ":PROPERTIES:\n:CREATED: [2026-10-15 Thu 14:00]\n:END:\n"
                  "Investigated deadlocks in Redis lease renewal.\n"))
        (with-temp-file (expand-file-name "2026-W41.org" ep-dir)
          (insert "#+title: Episodes of the week 2026-W41\n"
                  "* 2026-W41\n"
                  ":PROPERTIES:\n:CREATED: [2026-10-12 Mon 09:00]\n:END:\n"
                  "Migrated 分布式账本快照 to atomic rename.\n")))
      ;; 3. Populate an archived session file containing a handover `* Summary'.
      (let* ((sess-dir (expand-file-name
                        "sessions/" (lispm-project-directory project)))
             (archived (expand-file-name "20261001-120000-aaaa.org" sess-dir)))
        (make-directory sess-dir t)
        (with-temp-file archived
          (insert "#+title: Old session\n"
                  "* System\nsys\n"
                  "* Summary\n"
                  "Fixed WebSocket backpressure frame fragmentation bug.\n"
                  "* User\nhi\n")))
      ;; Verify zero disk writes on `memory.org' during all recall modes.
      (let* ((mem-file (lispm-memory-file agent))
             (before-sha (lispm-file-sha256 mem-file)))
        ;; Explicit `episodes' search (English + CJK).
        (should (string-match-p
                 "\\[Episode 2026-10-15\\]\\(?:.\\|\n\\)*Redis lease"
                 (lispm-memory-recall agent "Redis renewal" nil "episodes")))
        (should (string-match-p
                 "\\[Episode 2026-W41\\]\\(?:.\\|\n\\)*分布式账本"
                 (lispm-memory-recall agent "分布式账本" nil "episodes")))
        ;; Explicit `sessions' search finds handover `* Summary'.
        (should (string-match-p
                 "\\[Session summary 20261001-120000-aaaa\\]\\(?:.\\|\n\\)*backpressure"
                 (lispm-memory-recall agent "WebSocket fragmentation" nil "sessions")))
        ;; Default `recall' tool falls back to episodes/sessions when memory misses!
        (should (string-match-p
                 "Redis lease renewal"
                 (car (lispm-test--call agent "recall" '((query . "Redis"))))))
        ;; Combined `all' source ranks memory + episodes + sessions together.
        (let ((combined (car (lispm-test--call
                              agent "recall"
                              '((query . "byte-compile Redis backpressure")
                                (source . "all"))))))
          (should (string-match-p "Compile Flags" combined))
          (should (string-match-p "Redis lease" combined))
          (should (string-match-p "backpressure" combined)))
        ;; Session summary retrieval caches by mtime/size without re-reading disk.
        (let ((reads 0))
          (cl-letf (((symbol-function 'lispm-file-text)
                     (let ((orig (symbol-function 'lispm-file-text)))
                       (lambda (f) (cl-incf reads) (funcall orig f)))))
            (should (= (length (lispm-memory--session-chunks agent)) 1))
            (should (= reads 0))))
        (should (equal (lispm-file-sha256 mem-file) before-sha))))))

;;;; 3. System-agent session recall, async embedding query cache, and subagent write_skill guard

(ert-deftest lispm-hpma-recall-test-system-sessions-async-cache-and-skill-guard ()
  "System agent reads `system/sessions/', async recall caches query vecs, subagents cannot write_skill."
  (lispm-test-env
    ;; 1. System agent resolves `system/sessions/' without creating a bogus project slug.
    (let* ((sys (lispm-system-agent))
           (sys-sess (expand-file-name "sessions/" (lispm-system-directory))))
      (make-directory sys-sess t)
      (with-temp-file (expand-file-name "20261105-090000-sys1.org" sys-sess)
        (insert "* Summary\nConfigured launchd plist keepalive daemon.\n"))
      (should (string-match-p
               "launchd plist"
               (car (lispm-test--call sys "recall"
                                      '((query . "launchd daemon")
                                        (source . "sessions")))))))
    ;; 2. Async embedding scores batch chunks + query and reuse `lispm-index-query-cache'.
    (let* ((lispm-embedding-model "test-embed-v1")
           (lispm-index-query-cache (make-hash-table :test #'equal))
           (idx-file (expand-file-name ".rag-index.eld" tmp))
           (backend '(:url "http://127.0.0.1:9/v1" :key "k"))
           (chunks (list (list :id "c1" :title "Compile Flags"
                               :text "byte-compile-error-on-warn"
                               :tokens '("compile" "flags"))))
           (http-calls 0)
           (res1 nil)
           (res2 nil))
      (cl-letf (((symbol-function 'lispm-index-fetch-embeddings-async)
                 (lambda (_b _m texts cb &optional _tmo)
                   (cl-incf http-calls)
                   (funcall cb (mapcar (lambda (_x) [1.0 0.0]) texts)))))
        (lispm-index-search-async "build-gate" chunks
                                  (lambda (r) (setq res1 r))
                                  :index-file idx-file
                                  :backend backend
                                  :model lispm-embedding-model)
        (should (= http-calls 1))
        (should (equal (plist-get (car res1) :id) "c1"))
        ;; Second identical query hits `.rag-index.eld' + `lispm-index-query-cache' with 0 HTTP calls!
        (lispm-index-search-async "build-gate" chunks
                                  (lambda (r) (setq res2 r))
                                  :index-file idx-file
                                  :backend backend
                                  :model lispm-embedding-model)
        (should (= http-calls 1))
        (should (equal (plist-get (car res2) :id) "c1"))))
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
    ;; 4. Symlinked repo root + git-worktree resolve to identical project directory,
    ;; `lispm-workspace-resolve' matches name/branch/path, and isolated subagents
    ;; cannot prematurely mark tasks DONE before parent merge.
    (when (executable-find "git")
      (let* ((real-repo (lispm-test--git-repo (expand-file-name "real-repo/" tmp)))
             (sym-repo (expand-file-name "sym-repo" tmp))
             (created-ws nil))
        (make-symbolic-link (directory-file-name real-repo) sym-repo)
        ;; `lispm-journal--rel-path' never escapes via `../../' across symlinked roots!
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
