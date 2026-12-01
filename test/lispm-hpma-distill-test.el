;;; lispm-hpma-distill-test.el --- Tests for HPMA Phase 4 hybrid index, deep recall, and skill distillation (#220)  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT tests verifying HPMA Phase 4 (#220):
;;   1. Shared Layer-2 `lispm-index' tokenization (camelCase, snake/kebab,
;;      CJK bigrams/unigrams), BM25 + keyword/title ranking, cosine
;;      similarity, and stamp-cached chunking.
;;   2. Multi-source ranked `recall' across `memory.org', `episodes/*.org'
;;      (day/week/month), and archived session handover `* Summary' sections,
;;      preserving zero disk writes on `memory.org'.
;;   3. Staged procedural skill distillation (`lispm-skill-distill'):
;;      trajectory mining with provenance links, zero-eval static validation
;;      rejecting malformed Lisp, `REJECTED' suppression, and explicit
;;      user-confirmed `lispm-promote-skill-candidate'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm)
(require 'lispm-test)

(defvar lispm-hpma-distill-test--canary nil
  "Canary variable ensuring static validation never evaluates candidate code.")

;;;; 1. Layer-2 `lispm-index' tokenizer, BM25, cosine, and caching

(ert-deftest lispm-hpma-distill-test-index-tokenize-bm25-and-cosine ()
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

(ert-deftest lispm-hpma-distill-test-multisource-hybrid-recall ()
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
        ;; Optional vector embedding hybrid boost works across `recall'.
        (let ((lispm-embedding-model "fake-embed")
              (lispm-embedding-function
               (lambda (_backend _model texts)
                 (mapcar (lambda (txt)
                           (if (string-match-p "Compile\\|build-gate" txt)
                               [1.0 0.0]
                             [0.0 1.0]))
                         texts))))
          (should (string-match-p
                   "Compile Flags"
                   (lispm-memory-recall agent "build-gate" nil "memory"))))
        (should (equal (lispm-file-sha256 mem-file) before-sha))))))

;;;; 3. Candidate skill distillation, static validation, and gated promotion

(ert-deftest lispm-hpma-distill-test-mining-validation-and-gated-promotion ()
  "Distillation stages trajectories safely without eval and promotes only on confirmation."
  (lispm-test-env
    (let* ((lispm-write-skill-directory (expand-file-name "user-skills/" tmp))
           (agent (lispm-defagent crafter :root project))
           (sess-dir (expand-file-name
                      "sessions/" (lispm-project-directory project)))
           (ep-dir (lispm-episodes-directory agent)))
      (make-directory sess-dir t)
      (make-directory ep-dir t)
      (with-temp-file (expand-file-name "2026-11-01.org" ep-dir)
        (insert "#+title: Episodes of 2026-11-01\n* 10:00 crafter\nRan grep then edit.\n"))
      ;; Record two completed sessions exhibiting the same 3-step tool workflow.
      (dolist (id '("20261101-100000-s1" "20261101-110000-s2"))
        (with-temp-file (expand-file-name (concat id ".org") sess-dir)
          (insert "#+title: Session " id "\n"
                  lispm-transcript-todo-line
                  "* User\nFix callers\n"
                  "* Assistant\n"
                  "** DONE search_files  foo\n"
                  ":PROPERTIES:\n:TOOL_ID: c1\n:TOOL: search_files\n:END:\n"
                  "#+begin_src json\n{\"pattern\": \"foo\"}\n#+end_src\n"
                  "*** Result\n#+begin_example\na.el:1:foo\n#+end_example\n"
                  "** DONE edit_file  a.el\n"
                  ":PROPERTIES:\n:TOOL_ID: c2\n:TOOL: edit_file\n:END:\n"
                  "#+begin_src json\n{\"path\": \"a.el\"}\n#+end_src\n"
                  "*** Result\n#+begin_example\nUpdated a.el\n#+end_example\n"
                  "** DONE run_shell  make test\n"
                  ":PROPERTIES:\n:TOOL_ID: c3\n:TOOL: run_shell\n:END:\n"
                  "#+begin_src json\n{\"command\": \"make test\"}\n#+end_src\n"
                  "*** Result\n#+begin_example\nOK\n#+end_example\n")))
      ;; 1. Mine and stage candidates via `lispm-distill-skills'.
      (let ((staged (lispm-distill-skills agent 2)))
        (should (= (length staged) 1))
        (let* ((cand (car staged))
               (name (plist-get cand :name))
               (text (lispm-file-text (plist-get cand :file))))
          (should (equal name "workflow-search_files-edit_file-run_shell"))
          (should (= (plist-get cand :occurrences) 2))
          (should (string-match-p "#\\+lispm_status: PENDING" text))
          (should (string-match-p "#\\+lispm_provenance: .*s1\\.org" text))))
      ;; 2. Static validation rejects malformed Lisp & unclosed src blocks WITHOUT eval.
      (setq lispm-hpma-distill-test--canary nil)
      (should-error
       (lispm-skill-distill-stage-candidate
        "broken-lisp" "Broken" "Invalid Lisp block."
        "Steps."
        :code "(setq lispm-hpma-distill-test--canary t)\n(defun unclosed (x")
       :type 'lispm-skill-distill-error)
      (should-not lispm-hpma-distill-test--canary)
      ;; Valid code candidate stages WITHOUT evaluating the canary!
      (lispm-skill-distill-stage-candidate
       "canary-skill" "Canary Skill" "Reusable helper skill."
       "* Usage\nUse `canary-helper'."
       :code "(setq lispm-hpma-distill-test--canary 'ran)\n(defun canary-helper () 42)")
      (should-not lispm-hpma-distill-test--canary)
      ;; 3. Promotion gate: declining `yes-or-no-p' aborts installation and keeps PENDING.
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) nil))
                ((symbol-function 'lispm-skills-show-code) #'ignore))
        (should-error (lispm-promote-skill-candidate "canary-skill" nil)))
      (should-not (file-exists-p
                   (expand-file-name "canary-skill.org"
                                     lispm-write-skill-directory)))
      (should (eq (plist-get (car (seq-filter
                                   (lambda (c)
                                     (equal (plist-get c :name) "canary-skill"))
                                   (lispm-skill-candidates)))
                             :status)
                  'pending))
      ;; Approving confirmation installs cleanly into `lispm-write-skill-directory'
      ;; with internal `#+lispm_*' headers stripped, and marks candidate APPROVED.
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) t))
                ((symbol-function 'lispm-skills-show-code) #'ignore))
        (should (equal (lispm-promote-skill-candidate "canary-skill" nil)
                       "canary-skill")))
      (let ((installed (expand-file-name "canary-skill.org"
                                         lispm-write-skill-directory)))
        (should (file-regular-p installed))
        (should-not (string-match-p "#\\+lispm_status:" (lispm-file-text installed))))
      (should (eq (plist-get (car (seq-filter
                                   (lambda (c)
                                     (equal (plist-get c :name) "canary-skill"))
                                   (lispm-skill-candidates)))
                             :status)
                  'approved))
      ;; 4. Rejecting the mined workflow prevents re-staging on later passes.
      (lispm-reject-skill-candidate "workflow-search_files-edit_file-run_shell")
      (should (null (lispm-distill-skills agent 2)))
      ;; 5. Path traversal names are rejected BEFORE touching files outside `skill-candidates/'.
      (let ((victim (expand-file-name "victim.org" lispm-directory)))
        (with-temp-file victim (insert "#+title: Keep intact\n"))
        (should-error (lispm-reject-skill-candidate "../victim")
                      :type 'lispm-skill-distill-error)
        (should-error (lispm-promote-skill-candidate "../victim" t)
                      :type 'lispm-skill-distill-error)
        (should (equal (lispm-file-text victim) "#+title: Keep intact\n")))
      ;; 6. Unrelated episode dates are excluded from candidate provenance; matching ones included.
      (let ((ep-dir (expand-file-name "episodes/" (lispm-project-directory project))))
        (make-directory ep-dir t)
        (with-temp-file (expand-file-name "1999-01-01.org" ep-dir)
          (insert "* Unrelated historical episode\n"))
        (let* ((pats (lispm-skill-distill-extract-patterns agent 2))
               (prov (plist-get (car pats) :provenance)))
          (should (seq-some (lambda (p) (string-search "2026-11-01.org" p)) prov))
          (should-not (seq-some (lambda (p) (string-search "1999-01-01.org" p)) prov))))
      ;; 7. Session summary retrieval caches by mtime/size without circular list mutation.
      (let ((ssum (expand-file-name "20261201-sum.org" sess-dir)))
        (with-temp-file ssum
          (insert "* Summary\nImplemented deterministic RRF fusion cache.\n"))
        (let ((reads 0))
          (cl-letf (((symbol-function 'lispm-file-text)
                     (let ((orig (symbol-function 'lispm-file-text)))
                       (lambda (f) (cl-incf reads) (funcall orig f)))))
            (should (= (length (lispm-memory--session-chunks agent)) 1))
            (should (= reads 3))
            (setq reads 0)
            (should (= (length (lispm-memory--session-chunks agent)) 1))
            (should (= reads 0))))))))

(provide 'lispm-hpma-distill-test)
;;; lispm-hpma-distill-test.el ends here
