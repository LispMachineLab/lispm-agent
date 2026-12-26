;;; lispm-merkle-dag.el --- Commit DAG, multi-branch LCA, and ORT merges  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Extends `lispm-merkle' from single-hop tree snapshots to a full
;; content-addressed Commit DAG inside the private bare `merkle.git' store.
;;
;; Every session turn can link to its parent commit (`-p PARENT'), and every
;; merge creates a true multi-parent commit (`-p TARGET -p SOURCE').  Git's
;; native ORT `merge-tree --write-tree' handles arbitrary DAG topologies:
;; parallel forks, nested forks (`main -> A -> B'), repeated branch syncs,
;; and criss-cross merges with virtual merge bases.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-transcript)
(require 'lispm-merkle)

(declare-function org-entry-get "org" (pom property &optional inherit literal-nil))

;;;; Commit & Ref Primitives

(defun lispm-merkle-dag-head-ref (session-id)
  "Return the validated DAG head ref name for SESSION-ID."
  (let ((ref (format "refs/merkle/heads/%s" session-id)))
    (unless (lispm-merkle-ref-p ref)
      (error "Invalid Merkle DAG session id: %S" session-id))
    ref))

(defun lispm-merkle-dag-resolve-ref (store-dir ref)
  "Return the commit OID currently pointed to by REF in STORE-DIR, or nil."
  (when (and (lispm-merkle-ref-p ref)
             (file-directory-p store-dir))
    (pcase-let ((`(,exit . ,out)
                 (lispm-merkle-git store-dir nil nil "rev-parse" "--verify" "--quiet" ref)))
      (let ((oid (string-trim out)))
        (when (and (eql exit 0) (lispm-merkle-oid-p oid))
          oid)))))

(defun lispm-merkle-dag-commit-tree (store-dir commit-oid)
  "Return the tree OID of validated COMMIT-OID in STORE-DIR, or nil."
  (when (and (lispm-merkle-oid-p commit-oid)
             (file-directory-p store-dir))
    (pcase-let ((`(,exit . ,out)
                 (lispm-merkle-git store-dir nil nil
                                   "rev-parse" "--verify" "--quiet"
                                   (concat commit-oid "^{tree}"))))
      (let ((oid (string-trim out)))
        (when (and (eql exit 0) (lispm-merkle-oid-p oid))
          oid)))))

(defun lispm-merkle-dag-parents (store-dir commit-oid)
  "Return the list of parent commit OIDs of COMMIT-OID in STORE-DIR."
  (when (and (lispm-merkle-oid-p commit-oid)
             (file-directory-p store-dir))
    (pcase-let ((`(,exit . ,out)
                 (lispm-merkle-git store-dir nil nil
                                   "rev-list" "--parents" "-n" "1" commit-oid)))
      (when (eql exit 0)
        (seq-filter #'lispm-merkle-oid-p
                    (cdr (split-string (string-trim out) "[ \t]+" t)))))))

(defun lispm-merkle-dag-commit (store-dir tree-oid parents &optional ref message)
  "Create an unsigned Commit DAG node for TREE-OID with PARENTS in STORE-DIR.
PARENTS is a list of validated parent commit OIDs (0, 1, or 2+).
When REF is non-nil, update REF atomically to the new commit OID.
Return the created commit OID."
  (unless (lispm-merkle-oid-p tree-oid)
    (error "Invalid Merkle tree OID: %S" tree-oid))
  (let* ((store (lispm-merkle-ensure-store store-dir))
         (clean-parents (delete-dups (seq-filter #'lispm-merkle-oid-p parents)))
         (p-args (cl-mapcan (lambda (p) (list "-p" p)) clean-parents))
         (args (append (list "-c" "commit.gpgSign=false"
                             "-c" "user.name=LispM"
                             "-c" "user.email=lispm@lispm.invalid"
                             "commit-tree" "--no-gpg-sign" tree-oid)
                       p-args
                       (list "-m" (or message "merkle snapshot")))))
    (pcase-let ((`(,exit . ,out) (apply #'lispm-merkle-git store nil nil args)))
      (unless (eql exit 0)
        (error "Merkle commit-tree failed: %s" (string-trim out)))
      (let ((commit (string-trim out)))
        (unless (lispm-merkle-oid-p commit)
          (error "Unexpected commit OID from git commit-tree: %s" commit))
        (when ref
          (unless (lispm-merkle-ref-p ref)
            (error "Invalid Merkle ref: %S" ref))
          (pcase-let ((`(,uexit . ,uout)
                       (lispm-merkle-git store nil nil "update-ref" ref commit)))
            (unless (eql uexit 0)
              (error "Merkle update-ref %s failed: %s" ref (string-trim uout)))))
        commit))))

(defun lispm-merkle-dag-lca (store-dir commit-a commit-b)
  "Return the lowest common ancestor commit OID of COMMIT-A and COMMIT-B, or nil."
  (when (and (lispm-merkle-oid-p commit-a)
             (lispm-merkle-oid-p commit-b)
             (file-directory-p store-dir))
    (pcase-let ((`(,exit . ,out)
                 (lispm-merkle-git store-dir nil nil "merge-base" commit-a commit-b)))
      (let ((oid (string-trim out)))
        (when (and (eql exit 0) (lispm-merkle-oid-p oid))
          oid)))))

(defun lispm-merkle-dag-commit-at (buffer &optional pos)
  "Return the most recent validated `:COMMIT:' OID at or before POS in BUFFER."
  (with-current-buffer buffer
    (save-excursion
      (save-restriction
        (widen)
        (let* ((target (or pos (point)))
               (org-p (derived-mode-p 'org-mode))
               (sections (lispm-transcript-sections))
               (last-commit nil))
          (dolist (s sections)
            (when (<= (plist-get s :start) target)
              (when-let* ((c (if org-p
                                 (org-entry-get (plist-get s :start) "COMMIT")
                               (cdr (assoc "COMMIT" (lispm-transcript-properties
                                                     (plist-get s :body)
                                                     (plist-get s :end))))))
                          ((lispm-merkle-oid-p c)))
                (setq last-commit c))))
          last-commit)))))

;;;; Multi-Branch / Nested / Criss-Cross DAG Merge

(defun lispm-merkle-dag--ensure-commit (store-dir dir parent-commit ref extra-paths label)
  "Snapshot DIR and return a commit OID in STORE-DIR, advancing REF when changed."
  (let* ((tree (lispm-merkle-snapshot dir store-dir nil extra-paths))
         (ptree (and parent-commit (lispm-merkle-dag-commit-tree store-dir parent-commit))))
    (cond
     ((and parent-commit (equal tree ptree))
      (when (and ref (lispm-merkle-ref-p ref))
        (lispm-merkle-git store-dir nil nil "update-ref" ref parent-commit))
      (cons parent-commit tree))
     (t
      (let ((commit (lispm-merkle-dag-commit
                     store-dir tree (and parent-commit (list parent-commit))
                     ref (format "merkle snapshot (%s)" label))))
        (cons commit tree))))))

(defun lispm-merkle-dag--merge-path-tables (store trees)
  "Return a combined hash-table of all paths across TREES in STORE."
  (let ((ht (make-hash-table :test #'equal)))
    (dolist (tree trees)
      (when (lispm-merkle-oid-p tree)
        (maphash (lambda (k v) (puthash k v ht))
                 (lispm-merkle-tree-paths store tree))))
    ht))

(defun lispm-merkle-dag-merge (store-dir source-dir target-dir
                                         source-parent target-parent
                                         &optional source-ref target-ref write-conflicts)
  "Perform a full Commit DAG merge of SOURCE-DIR into TARGET-DIR via STORE-DIR.
SOURCE-PARENT and TARGET-PARENT are the last known commit OIDs for each
branch (either may be nil for a fresh root, though DAG LCA requires a
common ancestor).  When SOURCE-REF or TARGET-REF is given, updates those
branch refs to the new commits.

Uses Git's ORT `merge-tree --write-tree <target-commit> <source-commit>'
so multi-hop nested forks, parallel branches, repeated syncs, and
criss-cross merges compute virtual merge bases automatically.

When WRITE-CONFLICTS is non-nil and a conflict occurs, materializes the
conflicted tree (including standard `<<<<<<<'/`======='/`>>>>>>>' markers)
into TARGET-DIR and returns `:status conflict-markers' with `:source' and
`:target' parent commit OIDs so the user or agent can resolve them and
finalize the 2-parent merge commit with `lispm-merkle-dag-finalize-merge'.

Returns a plist with `:status' (`no-changes', `merged', `conflict',
`conflict-markers', or `error')."
  (let* ((store (lispm-merkle-ensure-store store-dir))
         (sp-tree (and source-parent (lispm-merkle-dag-commit-tree store source-parent)))
         (tp-tree (and target-parent (lispm-merkle-dag-commit-tree store target-parent)))
         (extra (lispm-merkle-dag--merge-path-tables store (list sp-tree tp-tree)))
         (src-excluded (cdr (lispm-merkle-collect-files source-dir extra))))
    (if src-excluded
        (list :status 'error
              :excluded src-excluded
              :message (format "Fork contains unmerged oversized files or symlinks: %s"
                               (string-join src-excluded ", ")))
      (let* ((src (lispm-merkle-dag--ensure-commit store source-dir source-parent source-ref extra "source"))
             (tgt (lispm-merkle-dag--ensure-commit store target-dir target-parent target-ref extra "target"))
             (source-commit (car src))
             (source-tree (cdr src))
             (target-commit (car tgt))
             (target-tree (cdr tgt))
             (lca (lispm-merkle-dag-lca store source-commit target-commit)))
        (cond
         ((or (equal source-commit target-commit)
              (and lca (equal lca source-commit)))
          (list :status 'no-changes
                :lca lca :source source-commit :target target-commit
                :commit target-commit :tree target-tree))
         ((and lca (equal lca target-commit))
          ;; Clean fast-forward in DAG.
          (let* ((delta (lispm-merkle-apply-tree-delta store target-tree source-tree target-dir))
                 (merge-commit (lispm-merkle-dag-commit
                                store source-tree (list target-commit source-commit)
                                target-ref "merkle merge (fast-forward)")))
            (list :status 'merged :fast-forward t
                  :lca lca :source source-commit :target target-commit
                  :commit merge-commit :tree source-tree
                  :parents (list target-commit source-commit)
                  :written (plist-get delta :written)
                  :deleted (plist-get delta :deleted))))
         (t
          ;; Full ORT DAG merge (handles recursive/criss-cross virtual merge bases).
          (pcase-let* ((args (if lca
                                 (list "merge-tree" "--write-tree" target-commit source-commit)
                               ;; Unrelated histories fallback using target as base.
                               (list "merge-tree" "--write-tree"
                                     (concat "--merge-base=" target-tree)
                                     target-tree source-tree)))
                       (`(,exit . ,out) (apply #'lispm-merkle-git store nil nil args))
                       (lines (split-string out "\n" t))
                       (merged-tree (car lines)))
            (cond
             ((and (eql exit 0) (lispm-merkle-oid-p merged-tree))
              (let* ((delta (lispm-merkle-apply-tree-delta store target-tree merged-tree target-dir))
                     (merge-commit (lispm-merkle-dag-commit
                                    store merged-tree (list target-commit source-commit)
                                    target-ref "merkle merge")))
                (list :status 'merged
                      :lca lca :source source-commit :target target-commit
                      :commit merge-commit :tree merged-tree
                      :parents (list target-commit source-commit)
                      :written (plist-get delta :written)
                      :deleted (plist-get delta :deleted))))
             ((eql exit 1)
              (let ((conflicts (lispm-merkle-parse-conflicts out)))
                (if (and write-conflicts (lispm-merkle-oid-p merged-tree))
                    (let ((delta (lispm-merkle-apply-tree-delta
                                  store target-tree merged-tree target-dir)))
                      (list :status 'conflict-markers
                            :lca lca :source source-commit :target target-commit
                            :tree merged-tree
                            :parents (list target-commit source-commit)
                            :conflicts conflicts
                            :written (plist-get delta :written)
                            :deleted (plist-get delta :deleted)
                            :output out))
                  (list :status 'conflict
                        :lca lca :source source-commit :target target-commit
                        :conflicts conflicts :output out))))
             (t
              (list :status 'error :output out))))))))))

(defun lispm-merkle-dag-finalize-merge (store-dir target-dir parents &optional target-ref message)
  "Snapshot resolved TARGET-DIR and record a multi-parent merge commit for PARENTS.
Used after resolving conflict markers from `lispm-merkle-dag-merge'."
  (let* ((store (lispm-merkle-ensure-store store-dir))
         (ptrees (delq nil (mapcar (lambda (p) (lispm-merkle-dag-commit-tree store p)) parents)))
         (extra (lispm-merkle-dag--merge-path-tables store ptrees))
         (tree (lispm-merkle-snapshot target-dir store nil extra))
         (commit (lispm-merkle-dag-commit
                  store tree parents target-ref (or message "merkle merge (resolved)"))))
    (list :status 'merged :commit commit :tree tree :parents parents)))

;;;; Auto-link Turn Snapshots into Commit DAG

(defun lispm-merkle-dag--on-turn-recorded (agent buffer pos store tree-oid)
  "Link AGENT's newly recorded `:TREE:' at POS in BUFFER into the Commit DAG."
  (when (and (buffer-live-p buffer)
             (lispm-merkle-oid-p tree-oid))
    (let* ((id (and (fboundp 'lispm-agent-id) (lispm-agent-id agent)))
           (head-ref (and id (ignore-errors (lispm-merkle-dag-head-ref id))))
           (prev-commit (or (and head-ref (lispm-merkle-dag-resolve-ref store head-ref))
                            (lispm-merkle-dag-commit-at buffer (max (point-min) (1- pos)))))
           (prev-tree (and prev-commit (lispm-merkle-dag-commit-tree store prev-commit)))
           (commit (if (and prev-commit (equal prev-tree tree-oid))
                       prev-commit
                     (lispm-merkle-dag-commit
                      store tree-oid
                      (and prev-commit (list prev-commit))
                      head-ref
                      (format "turn (%s)" (or id "session"))))))
      (when (lispm-merkle-oid-p commit)
        (lispm-transcript-set-property pos "COMMIT" commit)))))

(add-hook 'lispm-merkle-after-record-functions #'lispm-merkle-dag--on-turn-recorded)

;;;; Visualization

(defun lispm-merkle-dag-graph (store-dir &optional max-count)
  "Return an ASCII graph of the Commit DAG in STORE-DIR."
  (let ((store (lispm-merkle-ensure-store store-dir)))
    (pcase-let ((`(,exit . ,out)
                 (lispm-merkle-git store nil nil
                                   "log" "--graph" "--all" "--decorate=short"
                                   "--format=%h%d %s"
                                   (format "-n%d" (or max-count 40)))))
      (if (eql exit 0)
          (if (string-empty-p (string-trim out))
              "(empty Merkle DAG)\n"
            out)
        (format "Merkle DAG error: %s\n" (string-trim out))))))

(provide 'lispm-merkle-dag)
;;; lispm-merkle-dag.el ends here
