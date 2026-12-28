;;; lispm-merkle-kernel.el --- Kernel channel bridge for native SBCL Merkle tree  -*- lexical-binding: t; -*-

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

;; Bridges `lispm-merkle' and `lispm-merkle-dag' to `lispm-kernel''s native
;; SBCL Merkle tree over the kernel's S-expression message channel.
;; When no live kernel with `:merkle-tree' is available (or when operating on
;; an existing bare `merkle.git' store), callers fall back transparently to
;; the Git backend.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function lispm-kernel-live-p "lispm-kernel" (runtime))
(declare-function lispm-kernel-feature-p "lispm-kernel" (runtime feature))
(declare-function lispm-kernel-dispatching-p "lispm-kernel" (runtime))
(declare-function lispm-kernel-submit "lispm-kernel" (runtime job input &rest options))
(declare-function lispm-kernel-dispatch "lispm-kernel" (runtime))
(declare-function lispm-kernel-local-path "lispm-kernel" (path))
(declare-function lispm-kernel-exec-runtime "lispm-kernel-exec" (&optional job directory))
(declare-function lispm-kernel-exec--runtime "lispm-kernel-exec" (&optional job directory))

(defcustom lispm-merkle-backend 'auto
  "Storage and execution backend for `lispm-merkle'.
- `auto': use `lispm-kernel' native SBCL Merkle tree when live with
  `:merkle-tree', otherwise fall back transparently to `git'.
- `kernel': prefer `lispm-kernel' native Merkle tree (falling back to `git'
  if no live kernel is running).
- `git': force the bare `merkle.git' fallback backend."
  :type '(choice (const :tag "Auto (kernel when live, else git)" auto)
                 (const :tag "Kernel Merkle tree" kernel)
                 (const :tag "Git fallback" git))
  :group 'lispm)

(defcustom lispm-merkle-kernel-timeout 30
  "Seconds to wait for a synchronous `lispm-kernel' Merkle operation."
  :type 'number
  :group 'lispm)

(defvar lispm-merkle-kernel-runtime-function #'lispm-merkle-kernel--default-runtime
  "Function returning live `lispm-kernel-runtime' for optional directory, or nil.")

(defun lispm-merkle-kernel--default-runtime (&optional directory)
  "Return the active kernel runtime for DIRECTORY, or nil."
  (let ((finder (cond ((fboundp 'lispm-kernel-exec-runtime) #'lispm-kernel-exec-runtime)
                      ((fboundp 'lispm-kernel-exec--runtime) #'lispm-kernel-exec--runtime))))
    (when finder
      (or (funcall finder :merkle-snapshot directory)
          (funcall finder :exec directory)))))

(defun lispm-merkle-kernel--runtime-dispatching-p (rt)
  "Return non-nil when kernel runtime RT is actively dispatching a callback."
  (and rt
       (or (and (fboundp 'lispm-kernel-dispatching-p)
                (lispm-kernel-dispatching-p rt))
           (condition-case nil
               (and (fboundp 'lispm-kernel-runtime-dispatching)
                    (lispm-kernel-runtime-dispatching rt))
             (wrong-type-argument nil)))))

(defun lispm-merkle-kernel-dispatching-p (&optional directory)
  "Return non-nil when the Merkle kernel runtime for DIRECTORY is dispatching."
  (lispm-merkle-kernel--runtime-dispatching-p
   (lispm-merkle-kernel-runtime directory)))

(defun lispm-merkle-kernel-runtime (&optional directory)
  "Return live `lispm-kernel-runtime' supporting `:merkle-tree', or nil."
  (unless (eq lispm-merkle-backend 'git)
    (let ((rt (and lispm-merkle-kernel-runtime-function
                   (funcall lispm-merkle-kernel-runtime-function directory))))
      (when (and rt
                 (fboundp 'lispm-kernel-live-p)
                 (lispm-kernel-live-p rt)
                 (fboundp 'lispm-kernel-feature-p)
                 (lispm-kernel-feature-p rt :merkle-tree))
        rt))))

(defun lispm-merkle-kernel-active-p (&optional directory)
  "Return non-nil when Merkle operations should route to `lispm-kernel'."
  (and (lispm-merkle-kernel-runtime directory) t))

(defun lispm-merkle-kernel-store-p (store-dir)
  "Return non-nil when STORE-DIR is a native kernel store (not bare `merkle.git')."
  (when (stringp store-dir)
    (let ((dir (directory-file-name (expand-file-name store-dir))))
      (and (not (equal (file-name-nondirectory dir) "merkle.git"))
           (not (file-exists-p (expand-file-name "HEAD" dir)))))))

(defun lispm-merkle-kernel-use-p (store-dir &optional directory)
  "Return non-nil when STORE-DIR should be served by `lispm-kernel'."
  (and (lispm-merkle-kernel-active-p directory)
       (lispm-merkle-kernel-store-p store-dir)))

(defun lispm-merkle-kernel--path (path)
  "Normalize PATH to a local native namestring for the kernel."
  (let ((expanded (expand-file-name path)))
    (if (fboundp 'lispm-kernel-local-path)
        (lispm-kernel-local-path expanded)
      expanded)))

(defun lispm-merkle-kernel-submit (job payload callback &optional directory timeout)
  "Submit Merkle JOB with PAYLOAD asynchronously to `lispm-kernel'.
Calls CALLBACK with `(STATUS VALUE)' when complete.  Return request id or nil."
  (when-let* ((rt (lispm-merkle-kernel-runtime directory)))
    (lispm-kernel-submit
     rt job payload
     :timeout (or timeout lispm-merkle-kernel-timeout)
     :on-result (lambda (kind val)
                  (unless (eq kind 'chunk)
                    (funcall callback kind val))))))

(defun lispm-merkle-kernel-call (job payload &optional directory timeout)
  "Synchronously execute Merkle JOB with PAYLOAD on `lispm-kernel'.
Return `(STATUS . VALUE)', or nil if no live kernel is available.
Signals immediately if called while the resolved runtime is actively
dispatching a callback (prevents 30s dispatcher self-stall)."
  (when-let* ((rt (lispm-merkle-kernel-runtime directory)))
    (when (lispm-merkle-kernel--runtime-dispatching-p rt)
      (error "Synchronous lispm-merkle-kernel-call (%S) forbidden inside active kernel callback; use async API"
             job))
    (let* ((limit (or timeout lispm-merkle-kernel-timeout))
           (deadline (+ (float-time) limit))
           done status value)
      (lispm-kernel-submit
       rt job payload
       :timeout limit
       :on-result (lambda (kind val)
                    (unless (eq kind 'chunk)
                      (setq status kind value val done t))))
      (while (and (not done) (< (float-time) deadline))
        (accept-process-output nil 0.005)
        (when (fboundp 'lispm-kernel-dispatch)
          (lispm-kernel-dispatch rt)))
      (if done
          (cons status value)
        (cons 'timeout "Timed out waiting for lispm-kernel Merkle job")))))

;;;; High-Level Kernel Merkle Operations

(defun lispm-merkle-kernel-snapshot (store-dir root &optional ref ignore max-file-size)
  "Snapshot ROOT into STORE-DIR via `lispm-kernel' and return tree OID."
  (let* ((job (if ref 'merkle-commit 'merkle-snapshot))
         (payload `(:store ,(lispm-merkle-kernel--path store-dir)
                    :root ,(lispm-merkle-kernel--path root)
                    ,@(when ref (list :ref ref :message "merkle snapshot"))
                    ,@(when ignore (list :ignore ignore))
                    ,@(when max-file-size (list :max-file-size max-file-size))))
         (res (lispm-merkle-kernel-call job payload root)))
    (when (eq (car res) 'success)
      (plist-get (cdr res) :tree))))

(defun lispm-merkle-kernel-snapshot-async (store-dir root ref callback &optional ignore max-file-size)
  "Asynchronously snapshot ROOT into STORE-DIR via `lispm-kernel'.
Invokes CALLBACK with the resulting tree OID string or nil."
  (let ((payload `(:store ,(lispm-merkle-kernel--path store-dir)
                   :root ,(lispm-merkle-kernel--path root)
                   ,@(when ref (list :ref ref :message "merkle snapshot"))
                   ,@(when ignore (list :ignore ignore))
                   ,@(when max-file-size (list :max-file-size max-file-size)))))
    (lispm-merkle-kernel-submit
     (if ref 'merkle-commit 'merkle-snapshot)
     payload
     (lambda (status val)
       (funcall callback (and (eq status 'success) (plist-get val :tree))))
     root)))

(defun lispm-merkle-kernel-commit (store-dir root &optional parents ref message ignore max-file-size require-zero-skips)
  "Snapshot ROOT and create a Commit DAG node in STORE-DIR via `lispm-kernel'.
Return result plist `(:commit OID :tree OID :git-head H :git-head-changed B)'."
  (let* ((payload `(:store ,(lispm-merkle-kernel--path store-dir)
                    :root ,(lispm-merkle-kernel--path root)
                    ,@(when parents (list :parents parents))
                    ,@(when ref (list :ref ref))
                    ,@(when message (list :message message))
                    ,@(when ignore (list :ignore ignore))
                    ,@(when max-file-size (list :max-file-size max-file-size))
                    ,@(when require-zero-skips (list :require-zero-skips t))))
         (res (lispm-merkle-kernel-call 'merkle-commit payload root)))
    (unless (eq (car res) 'success)
      (error "Kernel merkle-commit failed: %S" (cdr res)))
    (cdr res)))

(defun lispm-merkle-kernel-commit-async (store-dir root callback
                                                   &optional parents ref message
                                                   ignore max-file-size
                                                   require-zero-skips directory)
  "Asynchronously commit ROOT into STORE-DIR via `lispm-kernel'.
Calls CALLBACK with `(STATUS VALUE)'.  Return request id or nil."
  (let ((payload `(:store ,(lispm-merkle-kernel--path store-dir)
                   :root ,(lispm-merkle-kernel--path root)
                   ,@(when parents (list :parents parents))
                   ,@(when ref (list :ref ref))
                   ,@(when message (list :message message))
                   ,@(when ignore (list :ignore ignore))
                   ,@(when max-file-size (list :max-file-size max-file-size))
                   ,@(when require-zero-skips (list :require-zero-skips t)))))
    (lispm-merkle-kernel-submit 'merkle-commit payload callback (or directory root))))

(defun lispm-merkle-kernel-materialize (store-dir tree-oid target-dir)
  "Materialize TREE-OID from STORE-DIR into TARGET-DIR via `lispm-kernel'."
  (let ((res (lispm-merkle-kernel-call
              'merkle-materialize
              `(:store ,(lispm-merkle-kernel--path store-dir)
                :tree ,tree-oid
                :target-dir ,(lispm-merkle-kernel--path target-dir))
              target-dir)))
    (unless (eq (car res) 'success)
      (error "Kernel merkle-materialize failed: %S" (cdr res)))
    (cdr res)))

(defun lispm-merkle-kernel-materialize-commit (store-dir commit-oid target-dir &optional directory)
  "Materialize COMMIT-OID from STORE-DIR into TARGET-DIR via `lispm-kernel'."
  (let ((res (lispm-merkle-kernel-call
              'merkle-materialize
              `(:store ,(lispm-merkle-kernel--path store-dir)
                :commit ,commit-oid
                :target-dir ,(lispm-merkle-kernel--path target-dir))
              directory)))
    (unless (eq (car res) 'success)
      (error "Kernel merkle-materialize failed: %S" (cdr res)))
    (cdr res)))

(defun lispm-merkle-kernel-materialize-commit-async (store-dir commit-oid target-dir callback &optional directory)
  "Asynchronously materialize COMMIT-OID from STORE-DIR into TARGET-DIR.
Calls CALLBACK with `(STATUS VALUE)'.  Return request id or nil."
  (lispm-merkle-kernel-submit
   'merkle-materialize
   `(:store ,(lispm-merkle-kernel--path store-dir)
     :commit ,commit-oid
     :target-dir ,(lispm-merkle-kernel--path target-dir))
   callback directory))

(defun lispm-merkle-kernel-diff (store-dir tree-a tree-b)
  "Return unified diff string between TREE-A and TREE-B via `lispm-kernel'."
  (let ((res (lispm-merkle-kernel-call
              'merkle-diff
              `(:store ,(lispm-merkle-kernel--path store-dir)
                :old-tree ,tree-a
                :new-tree ,tree-b
                :unified t))))
    (unless (eq (car res) 'success)
      (error "Kernel merkle-diff failed: %S" (cdr res)))
    (mapconcat (lambda (entry) (or (plist-get entry :diff) ""))
               (cdr res)
               "")))

(defun lispm-merkle-kernel-lca (store-dir commit-a commit-b)
  "Return lowest common ancestor commit OID of COMMIT-A and COMMIT-B."
  (let ((res (lispm-merkle-kernel-call
              'merkle-lca
              `(:store ,(lispm-merkle-kernel--path store-dir)
                :commit-a ,commit-a
                :commit-b ,commit-b))))
    (when (eq (car res) 'success)
      (plist-get (cdr res) :lca))))

(defun lispm-merkle-kernel-merge (store-dir target-commit source-commit
                                            &optional target-dir write-conflicts message ref)
  "Perform 3-way Commit DAG merge of SOURCE-COMMIT into TARGET-COMMIT via kernel."
  (let ((res (lispm-merkle-kernel-call
              'merkle-merge
              `(:store ,(lispm-merkle-kernel--path store-dir)
                :target ,target-commit
                :source ,source-commit
                ,@(when target-dir (list :target-dir (lispm-merkle-kernel--path target-dir)))
                ,@(when write-conflicts (list :write-conflicts t))
                ,@(when message (list :message message))
                ,@(when ref (list :ref ref)))
              target-dir)))
    (if (eq (car res) 'success)
        (cdr res)
      (list :status :error :message (format "%s" (cdr res))))))

(defun lispm-merkle-kernel-finalize-merge (store-dir target-dir target-commit source-commit
                                                     &optional ref message ignore max-file-size)
  "Snapshot resolved TARGET-DIR and record a 2-parent merge commit via kernel."
  (let ((res (lispm-merkle-kernel-call
              'merkle-finalize-merge
              `(:store ,(lispm-merkle-kernel--path store-dir)
                :target-dir ,(lispm-merkle-kernel--path target-dir)
                :target ,target-commit
                :source ,source-commit
                ,@(when ref (list :ref ref))
                ,@(when message (list :message message))
                ,@(when ignore (list :ignore ignore))
                ,@(when max-file-size (list :max-file-size max-file-size)))
              target-dir)))
    (unless (eq (car res) 'success)
      (error "Kernel merkle-finalize-merge failed: %S" (cdr res)))
    (cdr res)))

(defun lispm-merkle-kernel-graph (store-dir &optional refs)
  "Return the kernel `merkle-graph' plist for STORE-DIR."
  (let ((res (lispm-merkle-kernel-call
              'merkle-graph
              `(:store ,(lispm-merkle-kernel--path store-dir)
                ,@(when refs (list :refs refs))))))
    (when (eq (car res) 'success)
      (cdr res))))

(defun lispm-merkle-kernel-release (store-dir ref &optional signal-on-error)
  "Unpin REF from STORE-DIR via `lispm-kernel'.
When SIGNAL-ON-ERROR is non-nil, signal on kernel error instead of nil."
  (let ((res (lispm-merkle-kernel-call
              'merkle-release
              `(:store ,(lispm-merkle-kernel--path store-dir)
                :ref ,ref))))
    (unless (eq (car res) 'success)
      (when signal-on-error
        (error "Kernel merkle-release %s failed: %S" ref (cdr res))))
    (and (eq (car res) 'success)
         (not (null (plist-get (cdr res) :released))))))

(defun lispm-merkle-kernel-release-async (store-dir ref callback &optional directory)
  "Asynchronously unpin REF from STORE-DIR via `lispm-kernel'.
Calls CALLBACK with `(STATUS VALUE)'.  Return request id or nil."
  (lispm-merkle-kernel-submit
   'merkle-release
   `(:store ,(lispm-merkle-kernel--path store-dir)
     :ref ,ref)
   callback directory))

(defun lispm-merkle-kernel-gc (store-dir)
  "Run mark-and-sweep reachability GC on STORE-DIR via `lispm-kernel'."
  (let ((res (lispm-merkle-kernel-call
              'merkle-gc
              `(:store ,(lispm-merkle-kernel--path store-dir)))))
    (when (eq (car res) 'success)
      (cdr res))))

(defun lispm-merkle-kernel-resolve-ref (store-dir ref)
  "Return the commit OID pinned by REF in native STORE-DIR, or nil."
  (let ((file (expand-file-name ref (expand-file-name "refs" (expand-file-name store-dir)))))
    (when (file-regular-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (let ((oid (string-trim (buffer-string))))
          (when (string-match-p "\\`[0-9a-f]\\{64\\}\\'" oid)
            oid))))))

(defun lispm-merkle-kernel-commit-info (store-dir commit-oid)
  "Return metadata plist for COMMIT-OID from STORE-DIR via `merkle-graph', or nil."
  (when-let* ((data (lispm-merkle-kernel-graph store-dir))
              (commits (plist-get data :commits)))
    (cl-find-if (lambda (c) (equal (plist-get c :oid) commit-oid)) commits)))

(defun lispm-merkle-kernel-delete-refs-with-prefix (store-dir prefix)
  "Release all refs under PREFIX in native STORE-DIR; return count removed."
  (let* ((data (lispm-merkle-kernel-graph store-dir))
         (refs (plist-get data :refs))
         (slash-prefix (if (string-suffix-p "/" prefix) prefix (concat prefix "/")))
         (deleted 0))
    (dolist (pair refs)
      (let ((name (car pair)))
        (when (and (stringp name)
                   (or (equal name prefix)
                       (string-prefix-p slash-prefix name)))
          (when (lispm-merkle-kernel-release store-dir name)
            (cl-incf deleted)))))
    deleted))

(provide 'lispm-merkle-kernel)
;;; lispm-merkle-kernel.el ends here
