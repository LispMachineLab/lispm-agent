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
(require 'lispm-merkle-kernel)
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
    (if (lispm-merkle-kernel-use-p store-dir)
        (lispm-merkle-kernel-resolve-ref store-dir ref)
      (pcase-let ((`(,exit . ,out)
                   (lispm-merkle-git store-dir nil nil "rev-parse" "--verify" "--quiet" ref)))
        (let ((oid (string-trim out)))
          (when (and (eql exit 0) (lispm-merkle-oid-p oid))
            oid))))))

(defun lispm-merkle-dag-commit-tree (store-dir commit-oid)
  "Return the tree OID of validated COMMIT-OID in STORE-DIR, or nil."
  (when (and (lispm-merkle-oid-p commit-oid)
             (file-directory-p store-dir))
    (if (lispm-merkle-kernel-use-p store-dir)
        (plist-get (lispm-merkle-kernel-commit-info store-dir commit-oid) :tree)
      (pcase-let ((`(,exit . ,out)
                   (lispm-merkle-git store-dir nil nil
                                     "rev-parse" "--verify" "--quiet"
                                     (concat commit-oid "^{tree}"))))
        (let ((oid (string-trim out)))
          (when (and (eql exit 0) (lispm-merkle-oid-p oid))
            oid))))))

(defun lispm-merkle-dag-parents (store-dir commit-oid)
  "Return the list of parent commit OIDs of COMMIT-OID in STORE-DIR."
  (when (and (lispm-merkle-oid-p commit-oid)
             (file-directory-p store-dir))
    (if (lispm-merkle-kernel-use-p store-dir)
        (plist-get (lispm-merkle-kernel-commit-info store-dir commit-oid) :parents)
      (pcase-let ((`(,exit . ,out)
                   (lispm-merkle-git store-dir nil nil
                                     "rev-list" "--parents" "-n" "1" commit-oid)))
        (when (eql exit 0)
          (seq-filter #'lispm-merkle-oid-p
                      (cdr (split-string (string-trim out) "[ \t]+" t))))))))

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
    (if (lispm-merkle-kernel-use-p store-dir)
        (lispm-merkle-kernel-lca store-dir commit-a commit-b)
      (pcase-let ((`(,exit . ,out)
                   (lispm-merkle-git store-dir nil nil "merge-base" commit-a commit-b)))
        (let ((oid (string-trim out)))
          (when (and (eql exit 0) (lispm-merkle-oid-p oid))
            oid))))))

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

(defun lispm-merkle-dag--kernel-ensure-commit (store dir parent-commit ref label)
  "Snapshot DIR on `lispm-kernel' and return `(COMMIT . TREE)'.
Reuses PARENT-COMMIT when DIR's tree is unchanged."
  (let* ((ign lispm-merkle-ignored-directories)
         (lim lispm-merkle-max-file-size)
         (tree (lispm-merkle-kernel-snapshot store dir nil ign lim))
         (ptree (and parent-commit (lispm-merkle-dag-commit-tree store parent-commit))))
    (if (and parent-commit (equal tree ptree))
        (cons parent-commit tree)
      (let ((res (lispm-merkle-kernel-commit
                  store dir (and parent-commit (list parent-commit))
                  ref (format "merkle snapshot (%s)" label) ign lim)))
        (cons (plist-get res :commit) (plist-get res :tree))))))

(defun lispm-merkle-dag--kernel-merge (store source-dir target-dir
                                             source-parent target-parent
                                             source-ref target-ref write-conflicts)
  "Execute Commit DAG merge via `lispm-kernel' native SBCL Merkle tree."
  (let* ((src (lispm-merkle-dag--kernel-ensure-commit store source-dir source-parent source-ref "source"))
         (tgt (lispm-merkle-dag--kernel-ensure-commit store target-dir target-parent target-ref "target"))
         (source-commit (car src))
         (target-commit (car tgt))
         (lca (lispm-merkle-kernel-lca store source-commit target-commit)))
    (if (or (equal source-commit target-commit)
            (and lca (equal lca source-commit)))
        (list :status 'no-changes
              :lca lca :source source-commit :target target-commit
              :commit target-commit :tree (cdr tgt))
      (let* ((res (lispm-merkle-kernel-merge
                   store target-commit source-commit target-dir
                   write-conflicts "merkle merge" target-ref))
             (st (plist-get res :status))
             (changed (plist-get res :changed)))
        (pcase st
          (:merged
           (list :status 'merged
                 :lca (plist-get res :lca)
                 :source source-commit :target target-commit
                 :commit (plist-get res :commit)
                 :tree (plist-get res :tree)
                 :parents (list target-commit source-commit)
                 :written changed :deleted nil))
          (:conflict
           (list :status (if write-conflicts 'conflict-markers 'conflict)
                 :lca (plist-get res :lca)
                 :source source-commit :target target-commit
                 :parents (list target-commit source-commit)
                 :conflicts (plist-get res :conflicts)
                 :written (and write-conflicts changed)))
          (_
           (list :status 'error :message (plist-get res :message))))))))

(defun lispm-merkle-dag-merge (store-dir source-dir target-dir
                                         source-parent target-parent
                                         &optional source-ref target-ref write-conflicts)
  "Perform a full Commit DAG merge of SOURCE-DIR into TARGET-DIR via STORE-DIR.
SOURCE-PARENT and TARGET-PARENT are the last known commit OIDs for each
branch (either may be nil for a fresh root, though DAG LCA requires a
common ancestor).  When SOURCE-REF or TARGET-REF is given, updates those
branch refs to the new commits.

Routes to `lispm-kernel' native SBCL Merkle tree when live, falling back
to Git's ORT `merge-tree --write-tree' otherwise.

When WRITE-CONFLICTS is non-nil and a conflict occurs, materializes the
conflicted tree (including standard `<<<<<<<'/`======='/`>>>>>>>' markers)
into TARGET-DIR and returns `:status conflict-markers' with `:source' and
`:target' parent commit OIDs so the user or agent can resolve them and
finalize the 2-parent merge commit with `lispm-merkle-dag-finalize-merge'.

Returns a plist with `:status' (`no-changes', `merged', `conflict',
`conflict-markers', or `error')."
  (let ((store (lispm-merkle-ensure-store store-dir)))
    (if (lispm-merkle-kernel-use-p store target-dir)
        (lispm-merkle-dag--kernel-merge
         store source-dir target-dir source-parent target-parent
         source-ref target-ref write-conflicts)
      (let* ((sp-tree (and source-parent (lispm-merkle-dag-commit-tree store source-parent)))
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
                  (list :status 'error :output out))))))))))))

(defun lispm-merkle-dag-finalize-merge (store-dir target-dir parents &optional target-ref message)
  "Snapshot resolved TARGET-DIR and record a multi-parent merge commit for PARENTS.
Used after resolving conflict markers from `lispm-merkle-dag-merge'."
  (let ((store (lispm-merkle-ensure-store store-dir)))
    (if (and (lispm-merkle-kernel-use-p store target-dir)
             (= (length parents) 2))
        (let ((res (lispm-merkle-kernel-finalize-merge
                    store target-dir (nth 0 parents) (nth 1 parents)
                    target-ref (or message "merkle merge (resolved)")
                    lispm-merkle-ignored-directories lispm-merkle-max-file-size)))
          (list :status 'merged
                :commit (plist-get res :commit)
                :tree (plist-get res :tree)
                :parents parents))
      (let* ((ptrees (delq nil (mapcar (lambda (p) (lispm-merkle-dag-commit-tree store p)) parents)))
             (extra (lispm-merkle-dag--merge-path-tables store ptrees))
             (tree (lispm-merkle-snapshot target-dir store nil extra))
             (commit (lispm-merkle-dag-commit
                      store tree parents target-ref (or message "merkle merge (resolved)"))))
        (list :status 'merged :commit commit :tree tree :parents parents)))))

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
                     (if (lispm-merkle-kernel-use-p store)
                         (plist-get
                          (lispm-merkle-kernel-commit
                           store (lispm-agent-root agent)
                           (and prev-commit (list prev-commit))
                           head-ref (format "turn (%s)" (or id "session"))
                           lispm-merkle-ignored-directories lispm-merkle-max-file-size)
                          :commit)
                       (lispm-merkle-dag-commit
                        store tree-oid
                        (and prev-commit (list prev-commit))
                        head-ref
                        (format "turn (%s)" (or id "session")))))))
      (when (lispm-merkle-oid-p commit)
        (lispm-transcript-set-property pos "COMMIT" commit)))))

(add-hook 'lispm-merkle-after-record-functions #'lispm-merkle-dag--on-turn-recorded)

;;;; Garbage Collection & Lifecycle Cleanup

(defcustom lispm-merkle-orphan-ttl-days 7
  "Days before an inactive hidden fork workspace is eligible for pruning."
  :type 'integer
  :group 'lispm-merkle)

(defun lispm-merkle-dag--delete-refs-with-prefix (store-dir prefix)
  "Delete all refs under PREFIX in STORE-DIR; return count deleted."
  (let ((deleted 0))
    (when (file-directory-p store-dir)
      (if (lispm-merkle-kernel-use-p store-dir)
          (setq deleted (lispm-merkle-kernel-delete-refs-with-prefix store-dir prefix))
        (pcase-let ((`(,exit . ,out)
                     (lispm-merkle-git store-dir nil nil
                                       "for-each-ref" "--format=%(refname)" prefix)))
          (when (eql exit 0)
            (dolist (ref (split-string out "\n" t))
              (when (lispm-merkle-ref-p ref)
                (lispm-merkle-unpin-ref store-dir ref)
                (cl-incf deleted)))))))
    deleted))

(defun lispm-merkle-dag-release-session (store-dir session-id &optional remove-workspace)
  "Release Merkle DAG refs owned by SESSION-ID in STORE-DIR and run GC.
Removes `refs/merkle/heads/<id>', `refs/merkle/forks/<id>', and all
`refs/merkle/<id>/*' turn refs.  When REMOVE-WORKSPACE is non-nil, also
removes SESSION-ID's hidden fork workspace if present.
Return plist `(:refs-removed N :workspace-removed BOOL)'."
  (let ((refs 0)
        (ws-removed nil))
    (when (and (stringp session-id) (not (string-empty-p session-id)))
      (when (and store-dir (lispm-merkle-store-path-p store-dir) (file-directory-p store-dir))
        (dolist (ref (list (format "refs/merkle/heads/%s" session-id)
                           (format "refs/merkle/forks/%s" session-id)))
          (when (and (lispm-merkle-ref-p ref)
                     (lispm-merkle-dag-resolve-ref store-dir ref))
            (lispm-merkle-unpin-ref store-dir ref)
            (cl-incf refs)))
        (let ((turn-prefix (format "refs/merkle/%s" session-id)))
          (when (lispm-merkle-ref-p (concat turn-prefix "/t"))
            (cl-incf refs (lispm-merkle-dag--delete-refs-with-prefix store-dir turn-prefix)))))
      (when remove-workspace
        (let ((ws (lispm-merkle-workspace-path session-id)))
          (when (file-directory-p ws)
            (ignore-errors (lispm-merkle-remove-workspace ws))
            (setq ws-removed (not (file-exists-p ws))))))
      (when (and store-dir (lispm-merkle-store-path-p store-dir) (file-directory-p store-dir))
        (lispm-merkle-gc store-dir)))
    (list :refs-removed refs :workspace-removed ws-removed)))

(defun lispm-merkle-dag-prune (store-dir live-ids &optional ttl-days)
  "Remove orphan hidden fork workspaces and unpin their refs in STORE-DIR.
Skips any fork id in LIVE-IDS or modified within TTL-DAYS (default
`lispm-merkle-orphan-ttl-days'; pass 0 to prune all inactive orphans).
Return plist `(:workspaces-removed N :refs-removed M)'."
  (let* ((forks-root (lispm-merkle-forks-root))
         (cutoff (- (float-time) (* (or ttl-days lispm-merkle-orphan-ttl-days) 86400.0)))
         (ws-count 0)
         (ref-count 0))
    (when (file-directory-p forks-root)
      (dolist (entry (directory-files forks-root nil "\\`[^.]"))
        (let* ((path (expand-file-name entry forks-root))
               (attrs (file-attributes path))
               (mtime (and attrs (float-time (file-attribute-modification-time attrs)))))
          (when (and (file-directory-p path)
                     (not (member entry live-ids))
                     (or (null mtime) (<= mtime cutoff)))
            (let ((res (lispm-merkle-dag-release-session store-dir entry t)))
              (when (plist-get res :workspace-removed) (cl-incf ws-count))
              (cl-incf ref-count (or (plist-get res :refs-removed) 0)))))))
    (when (and store-dir (lispm-merkle-store-path-p store-dir) (file-directory-p store-dir))
      (lispm-merkle-gc store-dir))
    (list :workspaces-removed ws-count :refs-removed ref-count)))

;;;; Visualization

(defun lispm-merkle-dag-graph (store-dir &optional max-count)
  "Return an ASCII graph of the Commit DAG in STORE-DIR."
  (let ((store (lispm-merkle-ensure-store store-dir)))
    (if (lispm-merkle-kernel-use-p store)
        (let ((graph (plist-get (lispm-merkle-kernel-graph store) :graph)))
          (if (or (null graph) (string-empty-p (string-trim graph)))
              "(empty Merkle DAG)\n"
            graph))
      (pcase-let ((`(,exit . ,out)
                   (lispm-merkle-git store nil nil
                                     "log" "--graph" "--all" "--decorate=short"
                                     "--format=%h%d %s"
                                     (format "-n%d" (or max-count 40)))))
        (if (eql exit 0)
            (if (string-empty-p (string-trim out))
                "(empty Merkle DAG)\n"
              out)
          (format "Merkle DAG error: %s\n" (string-trim out)))))))

(provide 'lispm-merkle-dag)
;;; lispm-merkle-dag.el ends here
