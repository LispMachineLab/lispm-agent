;;; lispm-workspace-merge.el --- Lock-free 3-way merge reconciliation for workspaces  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Lock-free 3-way merge reconciliation and conflict inspection for
;; `git-worktree' and `cow-clone' workspaces via `git merge-tree' and
;; compare-and-swap `git update-ref'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-exec)
(require 'lispm-util)
(require 'lispm-core)
(require 'lispm-workspace)

;;;; Lock-Free 3-Way Merge Reconciliation

(defun lispm-workspace--parse-merge-tree-conflict (output)
  "Parse `git merge-tree --write-tree --name-only --messages' conflict OUTPUT.
Return `(:tree TREE :conflicts LIST :messages STRING)'."
  (let* ((lines (split-string (or output "") "\n"))
         (tree (string-trim (or (pop lines) "")))
         conflicts)
    (while (and lines (not (string-empty-p (car lines))))
      (push (pop lines) conflicts))
    (when (and lines (string-empty-p (car lines)))
      (pop lines))
    (list :tree tree
          :conflicts (delete-dups (nreverse conflicts))
          :messages (string-trim (string-join lines "\n")))))

(defun lispm-workspace--read-raw-bytes (file)
  "Read raw unibyte contents of FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun lispm-workspace--apply-cow-writes (wspath dst-dir to-write deleted check-cas)
  "Apply `cow-clone' TO-WRITE and DELETED from WSPATH onto DST-DIR.
When CHECK-CAS is non-nil, verify each `(REL . EXPECTED)' SHA-256 on write."
  (let ((applied nil))
    (pcase-dolist (`(,rel . ,expected) to-write)
      (let* ((dst (expand-file-name rel dst-dir))
             (src (expand-file-name rel wspath))
             (coding-system-for-write 'binary))
        (if check-cas
            (lispm-write-file-atomic dst (lispm-workspace--read-raw-bytes src) expected)
          (lispm-write-file-atomic dst (lispm-workspace--read-raw-bytes src)))
        (push rel applied)))
    (dolist (rel deleted)
      (let ((dst (expand-file-name rel dst-dir)))
        (when (file-exists-p dst)
          (delete-file dst))
        (push rel applied)))
    (nreverse applied)))

(defun lispm-workspace--reconcile-cow (ws callback &optional verify-fn)
  "Reconcile `cow-clone' WS into its origin via SHA-256 CAS and VERIFY-FN."
  (pcase-let* ((id (lispm-workspace-id ws))
               (origin (lispm-workspace-origin ws))
               (wspath (lispm-workspace-path ws))
               (base (plist-get (lispm-workspace-metadata ws) :baseline))
               (`(,added ,modified ,deleted) (lispm-workspace-cow-changes ws))
               (conflicts nil)
               (to-write nil))
    (if (and (null added) (null modified) (null deleted))
        (funcall callback (list :status 'noop :workspace id))
      (dolist (rel added)
        (let ((orig-hash (lispm-file-sha256 (expand-file-name rel origin))))
          (cond ((null orig-hash) (push (cons rel :missing) to-write))
                ((not (equal orig-hash (lispm-file-sha256 (expand-file-name rel wspath))))
                 (push rel conflicts)))))
      (dolist (rel (append modified deleted))
        (let ((expected (cdr (assoc rel base #'equal))))
          (if (not (equal (lispm-file-sha256 (expand-file-name rel origin)) expected))
              (push rel conflicts)
            (when (member rel modified)
              (push (cons rel expected) to-write)))))
      (cond
       (conflicts
        (let ((sorted (sort (delete-dups conflicts) #'string<)))
          (funcall callback
                   (list :status 'conflict :conflicts sorted
                         :messages (format "Origin changed concurrently on: %s"
                                           (string-join sorted ", "))
                         :workspace id))))
       (verify-fn
        (let ((tmp-dir (make-temp-file "lispm-cow-verify-" t))
              (ordered (nreverse to-write)))
          (delete-directory tmp-dir t)
          (copy-directory origin tmp-dir t nil t)
          (lispm-workspace--apply-cow-writes wspath tmp-dir ordered deleted nil)
          (funcall
           verify-fn tmp-dir
           (lambda (ok-p vinfo)
             (when (file-exists-p tmp-dir)
               (ignore-errors (delete-directory tmp-dir t)))
             (if (not ok-p)
                 (funcall callback (append (list :status 'verify-failed :workspace id) vinfo))
               (lispm-workspace--reconcile-cow
                ws (lambda (res)
                     (funcall callback
                              (if (eq (plist-get res :status) 'ok)
                                  (append (plist-put res :verified t) vinfo)
                                res)))))))))
       (t
        (condition-case err
            (let ((applied (lispm-workspace--apply-cow-writes
                            wspath origin (nreverse to-write) deleted t)))
              (funcall callback (list :status 'ok :files applied :workspace id)))
          (error
           (funcall callback (list :status 'conflict
                                   :conflicts (append added modified deleted)
                                   :messages (error-message-string err)
                                   :workspace id)))))))))

(defun lispm-workspace--verify-git-commit (origin candidate-oid verify-fn callback)
  "Run VERIFY-FN (if non-nil) on a temp detached checkout of CANDIDATE-OID."
  (if (null verify-fn)
      (funcall callback t nil nil)
    (let ((tmp-wt (make-temp-file "lispm-mq-wt-" t)))
      (delete-directory tmp-wt t)
      (lispm-workspace-git-output
       origin (list "worktree" "add" "--detach" tmp-wt candidate-oid)
       (lambda (_out add-err)
         (if add-err
             (funcall callback nil nil add-err)
           (funcall
            verify-fn tmp-wt
            (lambda (ok-p vinfo)
              (lispm-workspace-git-output
               origin (list "worktree" "remove" "--force" tmp-wt)
               (lambda (_ro _rerr)
                 (when (file-exists-p tmp-wt)
                   (ignore-errors (delete-directory tmp-wt t)))
                 (funcall callback ok-p vinfo nil)))))))))))

(defun lispm-workspace--advance-origin-ref (origin resolved-ref new-oid target-oid
                                                   msg sync-worktree callback)
  "Advance RESOLVED-REF in ORIGIN from TARGET-OID to NEW-OID via CAS.
When SYNC-WORKTREE is non-nil and ORIGIN has RESOLVED-REF checked out,
update ORIGIN's index and working tree atomically via `read-tree -u -m'."
  (if (not sync-worktree)
      (lispm-workspace-git-output
       origin (list "update-ref" "-m" msg resolved-ref new-oid target-oid)
       (lambda (_uo uerr)
         (funcall callback (if uerr :cas-mismatch :ok) uerr)))
    (lispm-workspace-git-output
     origin '("rev-parse" "--is-bare-repository" "--symbolic-full-name" "HEAD")
     (lambda (info _herr)
       (let* ((lines (split-string (or info "") "\n" t))
              (checked-out-p (and (equal (car lines) "false")
                                  (equal (cadr lines) resolved-ref))))
         (if (not checked-out-p)
             (lispm-workspace-git-output
              origin (list "update-ref" "-m" msg resolved-ref new-oid target-oid)
              (lambda (_uo uerr)
                (funcall callback (if uerr :cas-mismatch :ok) uerr)))
           (lispm-workspace-git-output
            origin (list "rev-parse" "--verify" (concat resolved-ref "^{commit}"))
            (lambda (cur-oid rerr)
              (if (or rerr (not (equal cur-oid target-oid)))
                  (funcall callback :cas-mismatch
                           (or rerr "Target ref moved concurrently"))
                (lispm-workspace-git-output
                 origin (list "read-tree" "-u" "-m" target-oid new-oid)
                 (lambda (_ro rterr)
                   (if rterr
                       (funcall callback :worktree-conflict rterr)
                     (lispm-workspace-git-output
                      origin (list "update-ref" "-m" msg resolved-ref new-oid target-oid)
                      (lambda (_uo uerr)
                        (if (null uerr)
                            (funcall callback :ok nil)
                          (lispm-workspace-git-output
                           origin (list "read-tree" "-u" "-m" new-oid target-oid)
                           (lambda (_rb _rberr)
                             (funcall callback :cas-mismatch uerr))))))))))))))))))

(defun lispm-workspace--cas-update-ref (origin resolved-ref new-oid target-oid
                                              msg tree-oid source-oid fast-forward
                                              id verify-fn sync-wt attempts-left
                                              retry-fn callback)
  "Verify NEW-OID (when VERIFY-FN) and advance RESOLVED-REF in ORIGIN via CAS."
  (lispm-workspace--verify-git-commit
   origin new-oid verify-fn
   (lambda (ok-p vinfo verr)
     (cond
      (verr
       (funcall callback (list :status 'error :error verr :workspace id)))
      ((not ok-p)
       (funcall callback
                (append (list :status 'verify-failed :commit new-oid
                              :target-ref resolved-ref :workspace id)
                        vinfo)))
      (t
       (lispm-workspace--advance-origin-ref
        origin resolved-ref new-oid target-oid msg sync-wt
        (lambda (state uerr)
          (pcase state
            (:ok
             (funcall callback
                      (append (list :status 'ok :commit new-oid :tree tree-oid
                                    :target-ref resolved-ref :old-target target-oid
                                    :source source-oid :fast-forward fast-forward
                                    :workspace id)
                              (when verify-fn (cons :verified (cons t vinfo))))))
            (:worktree-conflict
             (funcall callback
                      (list :status 'conflict :target-ref resolved-ref
                            :target-oid target-oid :source source-oid
                            :conflicts nil :messages uerr :workspace id)))
            (_
             (if (> attempts-left 0)
                 (funcall retry-fn (1- attempts-left))
               (funcall callback
                        (list :status 'error :cas-failed t
                              :error uerr :workspace id))))))))))))

(defun lispm-workspace--merge-tree (origin target-oid source-oid resolved-ref
                                           msg id verify-fn sync-wt attempts-left
                                           retry-fn callback)
  "Compute a lock-free 3-way merge of TARGET-OID and SOURCE-OID in ORIGIN."
  (lispm-workspace-git-raw
   origin (list "merge-tree" "--write-tree" "--name-only" "--messages"
                target-oid source-oid)
   (lambda (mt-exit mt-out mt-err)
     (cond
      ((eql mt-exit 0)
       (let ((tree-oid (car (split-string mt-out "\n" t))))
         (lispm-workspace-git-output
          origin (list "-c" "commit.gpgSign=false"
                       "-c" "user.name=lispm"
                       "-c" "user.email=lispm@lispm.invalid"
                       "commit-tree" "--no-gpg-sign" tree-oid
                       "-p" target-oid "-p" source-oid "-m" msg)
          (lambda (new-commit cerr)
            (if cerr
                (funcall callback (list :status 'error :error cerr :workspace id))
              (lispm-workspace--cas-update-ref
               origin resolved-ref new-commit target-oid msg tree-oid source-oid
               nil id verify-fn sync-wt attempts-left retry-fn callback))))))
      ((eql mt-exit 1)
       (let ((parsed (lispm-workspace--parse-merge-tree-conflict mt-out)))
         (funcall callback
                  (append (list :status 'conflict
                                :target-ref resolved-ref
                                :target-oid target-oid
                                :source source-oid
                                :workspace id)
                          parsed))))
      (t
       (funcall callback
                (list :status 'error
                      :error (string-trim (if (string-empty-p mt-err) mt-out mt-err))
                      :workspace id)))))))

(defun lispm-workspace--cas-reconcile (origin source-oid resolved-ref msg id
                                            verify-fn sync-wt attempts-left callback)
  "Run one CAS reconciliation round for SOURCE-OID onto RESOLVED-REF in ORIGIN."
  (let ((retry (lambda (next)
                 (lispm-workspace--cas-reconcile
                  origin source-oid resolved-ref msg id verify-fn sync-wt
                  next callback))))
    (lispm-workspace-git-output
     origin (list "rev-parse" "--verify" (concat resolved-ref "^{commit}"))
     (lambda (target-oid ref-err)
       (if ref-err
           (funcall callback (list :status 'error :error ref-err :workspace id))
         (lispm-workspace-git-raw
          origin (list "merge-base" "--is-ancestor" source-oid target-oid)
          (lambda (anc-exit _out _err)
            (cond
             ((eql anc-exit 0)
              (funcall callback
                       (list :status 'noop :commit target-oid
                             :target-ref resolved-ref :source source-oid
                             :workspace id)))
             ((not (memq anc-exit '(0 1)))
              (funcall callback (list :status 'error
                                      :error "merge-base check failed"
                                      :workspace id)))
             (t
              (lispm-workspace-git-raw
               origin (list "merge-base" "--is-ancestor" target-oid source-oid)
               (lambda (ff-exit _out2 _err2)
                 (if (eql ff-exit 0)
                     (lispm-workspace--cas-update-ref
                      origin resolved-ref source-oid target-oid msg nil source-oid
                      t id verify-fn sync-wt attempts-left retry callback)
                   (lispm-workspace--merge-tree
                    origin target-oid source-oid resolved-ref msg id
                    verify-fn sync-wt attempts-left retry callback)))))))))))))

(defun lispm-workspace--prepare-source (wspath commit-uncommitted msg id callback)
  "Prepare WORKSPACE at WSPATH and pass `(SOURCE-OID ERR)' to CALLBACK.
COMMIT-UNCOMMITTED stages and commits dirty changes using MSG; ID identifies
the workspace for error context."
  (let ((read-head
         (lambda ()
           (lispm-workspace-git-output wspath '("rev-parse" "--verify" "HEAD^{commit}")
                                       callback))))
    (lispm-workspace-git-output
     wspath '("status" "--porcelain")
     (lambda (status st-err)
       (cond
        (st-err (funcall callback nil st-err))
        ((string-empty-p status) (funcall read-head))
        ((not commit-uncommitted)
         (funcall callback nil
                  "Workspace has uncommitted changes; commit them or pass :commit-uncommitted t"))
        (t
         (lispm-workspace-git-output
          wspath '("add" "-A")
          (lambda (_aout aerr)
            (if aerr
                (funcall callback nil aerr)
              (lispm-workspace-git-output
               wspath (list "-c" "commit.gpgSign=false"
                            "-c" "user.name=lispm"
                            "-c" "user.email=lispm@lispm.invalid"
                            "commit" "-q" "-m" (format "%s (auto-commit)" msg))
               (lambda (_cout cerr)
                 (if cerr
                     (funcall callback nil cerr)
                   (ignore id)
                   (funcall read-head)))))))))))))

(defun lispm-workspace-resolve-target-ref (origin target-ref callback)
  "Resolve TARGET-REF (nil or \"HEAD\" means current branch) in ORIGIN."
  (if (and (stringp target-ref)
           (not (string-empty-p target-ref))
           (not (equal target-ref "HEAD")))
      (funcall callback
               (if (string-prefix-p "refs/" target-ref)
                   target-ref
                 (concat "refs/heads/" target-ref))
               nil)
    (lispm-workspace-git-output
     origin '("symbolic-ref" "-q" "HEAD")
     (lambda (head-ref herr)
       (if herr
           (funcall callback nil "Origin HEAD is detached; specify :target-ref")
         (funcall callback (string-trim head-ref) nil))))))

(cl-defun lispm-workspace-reconcile (workspace callback &key target-ref message
                                               commit-uncommitted max-retries
                                               verify-function sync-worktree)
  "Reconcile WORKSPACE into TARGET-REF without locking origin.
Uses `git merge-tree --write-tree' and CAS `git update-ref' for
`git-worktree', or SHA-256 CAS writes for `cow-clone'.  Optional
VERIFY-FUNCTION is called with `(CANDIDATE-DIR DONE)' before advancing
origin; SYNC-WORKTREE also updates a checked-out origin tree."
  (let* ((ws (lispm-workspace-resolve workspace))
         (max-retries (or max-retries 4)))
    (cond
     ((null ws)
      (funcall callback (list :status 'error :error "Workspace not found")))
     ((eq (lispm-workspace-kind ws) 'shared)
      (funcall callback (list :status 'noop :workspace (lispm-workspace-id ws))))
     ((eq (lispm-workspace-kind ws) 'cow-clone)
      (lispm-workspace--reconcile-cow ws callback verify-function))
     (t
      (let* ((id (lispm-workspace-id ws))
             (origin (lispm-workspace-origin ws))
             (wspath (lispm-workspace-path ws))
             (branch (lispm-workspace-branch ws))
             (msg (or message (format "Merge %s" (or branch id)))))
        (lispm-workspace--prepare-source
         wspath commit-uncommitted msg id
         (lambda (source-oid serr)
           (if serr
               (funcall callback (list :status 'error :error serr :workspace id))
             (lispm-workspace-resolve-target-ref
              origin target-ref
              (lambda (resolved herr)
                (if herr
                    (funcall callback (list :status 'error :error herr :workspace id))
                  (lispm-workspace--cas-reconcile
                   origin source-oid resolved msg id verify-function
                   sync-worktree max-retries callback))))))))))))


(provide 'lispm-workspace-merge)
;;; lispm-workspace-merge.el ends here
