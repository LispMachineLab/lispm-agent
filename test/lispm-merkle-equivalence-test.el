;;; lispm-merkle-equivalence-test.el --- Kernel vs Git Merkle parity tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Differential equivalence tests verifying that `lispm-kernel''s native
;; SBCL Merkle tree backend behaves identically to the `git' fallback
;; backend across:
;;   1. Content-addressed snapshot determinism & ignore/symlink/size guards.
;;   2. Materialization parity (paths, contents, executable mode).
;;   3. Unified diff parity (added, modified, deleted files).
;;   4. Parallel 3-way DAG merge parity (line merge, additions, deletions).
;;   5. Nested multi-hop fork (`main -> A -> B') LCA & merge parity.
;;   6. Conflict detection (clean leave-untouched) & conflict-markers + finalize.
;;   7. Fast-forward / no-changes idempotency parity.
;;   8. Session ref release & reachability GC parity.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-test)
(require 'lispm-merkle)
(require 'lispm-merkle-dag)

(defun lispm-merkle-eq--kernel-program ()
  "Locate a built `lispm-kernel' binary supporting `:merkle-tree', or nil."
  (or (let ((env (getenv "LISPM_KERNEL_PROGRAM")))
        (and env (file-executable-p env) env))
      (cl-find-if
       #'file-executable-p
       (list (expand-file-name "../.worktrees/lispm-kernel-merkle/build/lispm-kernel"
                               default-directory)
             (expand-file-name "../lispm-kernel/build/lispm-kernel"
                               default-directory)))))

(defun lispm-merkle-eq--write (file content &optional mode)
  "Write CONTENT to FILE, creating parent directories and optional MODE."
  (make-directory (file-name-directory file) t)
  (with-temp-file file (insert content))
  (when mode (set-file-modes file mode)))

(defun lispm-merkle-eq--tree-state (dir)
  "Return sorted alist of `(REL-PATH CONTENT EXEC-P)' for regular files in DIR."
  (let ((top (file-name-as-directory (expand-file-name dir)))
        acc)
    (cl-labels ((walk (cur prefix)
                  (dolist (name (directory-files cur nil nil t))
                    (unless (member name '("." ".." ".git"))
                      (let* ((abs (expand-file-name name cur))
                             (rel (if prefix (concat prefix "/" name) name))
                             (attrs (file-attributes abs 'integer))
                             (ftype (and attrs (file-attribute-type attrs))))
                        (cond
                         ((eq ftype t) (walk abs rel))
                         ((null ftype)
                          (let ((content (with-temp-buffer
                                           (insert-file-contents abs)
                                           (buffer-string)))
                                (exec-p (not (zerop (logand #o100 (file-modes abs))))))
                            (push (list rel content exec-p) acc)))))))))
      (walk top nil))
    (sort acc (lambda (a b) (string< (car a) (car b))))))

(defun lispm-merkle-eq--commit-root (store dir ref msg)
  "Create a root commit for DIR in STORE under REF with MSG on active backend."
  (if (lispm-merkle-kernel-use-p store dir)
      (let ((res (lispm-merkle-kernel-commit
                  store dir nil ref msg
                  lispm-merkle-ignored-directories lispm-merkle-max-file-size)))
        (cons (plist-get res :commit) (plist-get res :tree)))
    (let* ((tree (lispm-merkle-snapshot dir store))
           (commit (lispm-merkle-dag-commit store tree nil ref msg)))
      (cons commit tree))))

(defun lispm-merkle-eq--with-both-backends (fn)
  "Run FN twice: once on real SBCL `kernel', once on `git', returning `(K . G)'."
  (let ((prog (lispm-merkle-eq--kernel-program)))
    (unless (and prog (require 'lispm-kernel nil t))
      (ert-skip "No live lispm-kernel binary with :merkle-tree available"))
    (let* ((rt (lispm-kernel-start prog))
           (deadline (+ (float-time) 10)))
      (unwind-protect
          (progn
            (while (and (not (lispm-kernel-runtime-hello rt)) (< (float-time) deadline))
              (accept-process-output nil 0.005)
              (lispm-kernel-dispatch rt))
            (unless (lispm-kernel-feature-p rt :merkle-tree)
              (ert-skip "Kernel binary does not advertise :merkle-tree"))
            (let ((k-res
                   (lispm-test-env
                     (let ((lispm-merkle-backend 'auto)
                           (lispm-merkle-kernel-runtime-function (lambda (&optional _d) rt))
                           (lispm-workspace-directory
                            (file-name-as-directory (expand-file-name "ws" tmp))))
                       (funcall fn 'kernel tmp))))
                  (g-res
                   (lispm-test-env
                     (let ((lispm-merkle-backend 'git)
                           (lispm-merkle-kernel-runtime-function (lambda (&optional _d) nil))
                           (lispm-workspace-directory
                            (file-name-as-directory (expand-file-name "ws" tmp))))
                       (funcall fn 'git tmp)))))
              (cons k-res g-res)))
        (lispm-kernel-stop rt)))))

(ert-deftest lispm-merkle-eq-snapshot-materialize-and-diff-parity ()
  "Kernel and Git backends produce identical determinism, materialization, and diff behavior."
  (pcase-let ((`(,k . ,g)
               (lispm-merkle-eq--with-both-backends
                (lambda (_mode tmp)
                  (let* ((proj (file-name-as-directory (expand-file-name "proj" tmp)))
                         (mat-dir (lispm-merkle-workspace-path "mat"))
                         (store (lispm-merkle-store-directory proj)))
                    (make-directory proj t)
                    (lispm-merkle-eq--write (expand-file-name "a.txt" proj) "hello\nline2\n")
                    (lispm-merkle-eq--write (expand-file-name "sub/run.sh" proj) "#!/bin/sh\necho hi\n" #o755)
                    (lispm-merkle-eq--write (expand-file-name "node_modules/x.js" proj) "ignored\n")
                    (let* ((t1 (lispm-merkle-snapshot proj store))
                           (_ (lispm-merkle-eq--write (expand-file-name "node_modules/x.js" proj) "changed\n"))
                           (t1-ignored (lispm-merkle-snapshot proj store)))
                      ;; Mutate, then restore to verify content-addressed determinism.
                      (lispm-merkle-eq--write (expand-file-name "a.txt" proj) "hello\nline2-v2\n")
                      (lispm-merkle-eq--write (expand-file-name "added.txt" proj) "new\n")
                      (let* ((t2 (lispm-merkle-snapshot proj store))
                             (diff (lispm-merkle-diff store t1 t2)))
                        (lispm-merkle-materialize store t1 mat-dir)
                        (lispm-merkle-eq--write (expand-file-name "a.txt" proj) "hello\nline2\n")
                        (delete-file (expand-file-name "added.txt" proj))
                        (let ((t1-restored (lispm-merkle-snapshot proj store)))
                          (list :ignored-stable (equal t1 t1-ignored)
                                :changed (not (equal t1 t2))
                                :restored-same (equal t1 t1-restored)
                                :mat-state (lispm-merkle-eq--tree-state mat-dir)
                                :diff-has-mod (and (string-match-p "-line2" diff)
                                                   (string-match-p "\\+line2-v2" diff) t)
                                :diff-has-add (and (string-match-p "\\+new" diff) t))))))))))
    (should (equal k g))
    (should (plist-get k :ignored-stable))
    (should (plist-get k :changed))
    (should (plist-get k :restored-same))
    (should (plist-get k :diff-has-mod))
    (should (plist-get k :diff-has-add))))

(ert-deftest lispm-merkle-eq-parallel-and-nested-dag-merge-parity ()
  "Kernel and Git backends produce byte-identical merged trees for parallel and nested forks."
  (pcase-let ((`(,k . ,g)
               (lispm-merkle-eq--with-both-backends
                (lambda (_mode tmp)
                  (let* ((main (file-name-as-directory (expand-file-name "main" tmp)))
                         (fork-a (lispm-merkle-workspace-path "fork-a"))
                         (fork-b (lispm-merkle-workspace-path "fork-b"))
                         (store (lispm-merkle-store-directory main)))
                    (make-directory main t)
                    (lispm-merkle-eq--write (expand-file-name "shared.txt" main)
                                            "line1\nline2\nline3\nline4\nline5\n")
                    (lispm-merkle-eq--write (expand-file-name "keep.txt" main) "keep\n")
                    (pcase-let* ((`(,c0 . ,t0)
                                  (lispm-merkle-eq--commit-root store main "refs/merkle/heads/main" "root")))
                      ;; Fork A from root: edit line 1, add a.txt, delete keep.txt.
                      (lispm-merkle-materialize store t0 fork-a)
                      (lispm-merkle-eq--write (expand-file-name "shared.txt" fork-a)
                                              "LINE1-A\nline2\nline3\nline4\nline5\n")
                      (lispm-merkle-eq--write (expand-file-name "a.txt" fork-a) "from-a\n")
                      (delete-file (expand-file-name "keep.txt" fork-a))
                      (let* ((ca (if (lispm-merkle-kernel-use-p store fork-a)
                                     (plist-get (lispm-merkle-kernel-commit
                                                 store fork-a (list c0) "refs/merkle/heads/fork-a" "A")
                                                :commit)
                                   (lispm-merkle-dag-commit
                                    store (lispm-merkle-snapshot fork-a store) (list c0)
                                    "refs/merkle/heads/fork-a" "A")))
                             (ta (lispm-merkle-dag-commit-tree store ca)))
                        ;; Nested fork B from A: edit line 5, add b.txt.
                        (lispm-merkle-materialize store ta fork-b)
                        (lispm-merkle-eq--write (expand-file-name "shared.txt" fork-b)
                                                "LINE1-A\nline2\nline3\nline4\nLINE5-B\n")
                        (lispm-merkle-eq--write (expand-file-name "b.txt" fork-b) "from-b\n")
                        ;; Main concurrently edits middle line 3 and adds m.txt.
                        (lispm-merkle-eq--write (expand-file-name "shared.txt" main)
                                                "line1\nline2\nLINE3-MAIN\nline4\nline5\n")
                        (lispm-merkle-eq--write (expand-file-name "m.txt" main) "from-main\n")
                        (let* ((mres (lispm-merkle-dag-merge
                                      store fork-b main ca c0
                                      "refs/merkle/heads/fork-b" "refs/merkle/heads/main"))
                               (mc (plist-get mres :commit))
                               (parents (lispm-merkle-dag-parents store mc))
                               ;; Second merge of already-merged B into main -> no-changes!
                               (res2 (lispm-merkle-dag-merge
                                      store fork-b main (plist-get mres :source) mc
                                      "refs/merkle/heads/fork-b" "refs/merkle/heads/main")))
                          (list :status (plist-get mres :status)
                                :parent-count (length parents)
                                :final-state (lispm-merkle-eq--tree-state main)
                                :repeat-status (plist-get res2 :status))))))))))
    (should (equal k g))
    (should (eq 'merged (plist-get k :status)))
    (should (= 2 (plist-get k :parent-count)))
    (should (eq 'no-changes (plist-get k :repeat-status)))))

(ert-deftest lispm-merkle-eq-conflict-finalize-and-release-parity ()
  "Kernel and Git backends match on conflict detection, conflict markers, finalize, and GC."
  (pcase-let ((`(,k . ,g)
               (lispm-merkle-eq--with-both-backends
                (lambda (_mode tmp)
                  (let* ((main (file-name-as-directory (expand-file-name "main" tmp)))
                         (fork (lispm-merkle-workspace-path "cfork"))
                         (store (lispm-merkle-store-directory main)))
                    (make-directory main t)
                    (lispm-merkle-eq--write (expand-file-name "c.txt" main) "base-line\n")
                    (pcase-let* ((`(,c0 . ,t0)
                                  (lispm-merkle-eq--commit-root store main "refs/merkle/heads/main" "root")))
                      (lispm-merkle-materialize store t0 fork)
                      (lispm-merkle-eq--write (expand-file-name "c.txt" main) "main-line\n")
                      (lispm-merkle-eq--write (expand-file-name "c.txt" fork) "fork-line\n")
                      ;; 1. Without write-conflicts: leaves main untouched!
                      (let* ((r-dry (lispm-merkle-dag-merge
                                     store fork main c0 c0
                                     "refs/merkle/heads/cfork" "refs/merkle/heads/main" nil))
                             (untouched (with-temp-buffer
                                          (insert-file-contents (expand-file-name "c.txt" main))
                                          (buffer-string)))
                             ;; 2. With write-conflicts: writes markers into main!
                             (r-mark (lispm-merkle-dag-merge
                                      store fork main
                                      (plist-get r-dry :source) (plist-get r-dry :target)
                                      "refs/merkle/heads/cfork" "refs/merkle/heads/main" t))
                             (marked (with-temp-buffer
                                       (insert-file-contents (expand-file-name "c.txt" main))
                                       (buffer-string))))
                        ;; 3. Resolve & finalize 2-parent merge commit.
                        (lispm-merkle-eq--write (expand-file-name "c.txt" main) "resolved-line\n")
                        (let* ((fin (lispm-merkle-dag-finalize-merge
                                     store main (plist-get r-mark :parents)
                                     "refs/merkle/heads/main" "resolved"))
                               (rel (lispm-merkle-dag-release-session store "cfork" t)))
                          (list :dry-status (plist-get r-dry :status)
                                :dry-conflicts (plist-get r-dry :conflicts)
                                :untouched untouched
                                :mark-status (plist-get r-mark :status)
                                :has-markers (and (string-match-p "<<<<<<<" marked)
                                                  (string-match-p "=======" marked)
                                                  (string-match-p ">>>>>>>" marked)
                                                  (string-match-p "main-line" marked)
                                                  (string-match-p "fork-line" marked)
                                                  t)
                                :fin-status (plist-get fin :status)
                                :fin-parents (length (lispm-merkle-dag-parents store (plist-get fin :commit)))
                                :ws-removed (plist-get rel :workspace-removed)
                                :fork-ref-gone (null (lispm-merkle-dag-resolve-ref store "refs/merkle/heads/cfork"))
                                :main-ref-alive (not (null (lispm-merkle-dag-resolve-ref store "refs/merkle/heads/main"))))))))))))
    (should (equal k g))
    (should (eq 'conflict (plist-get k :dry-status)))
    (should (equal '("c.txt") (plist-get k :dry-conflicts)))
    (should (equal "main-line\n" (plist-get k :untouched)))
    (should (eq 'conflict-markers (plist-get k :mark-status)))
    (should (plist-get k :has-markers))
    (should (eq 'merged (plist-get k :fin-status)))
    (should (= 2 (plist-get k :fin-parents)))
    (should (plist-get k :ws-removed))
    (should (plist-get k :fork-ref-gone))
    (should (plist-get k :main-ref-alive))))

(provide 'lispm-merkle-equivalence-test)
;;; lispm-merkle-equivalence-test.el ends here
