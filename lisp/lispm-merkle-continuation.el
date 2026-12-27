;;; lispm-merkle-continuation.el --- Durable continuation persistence in Merkle CAS -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Public Merkle CAS persistence contract for durable Algebraic Plan
;; continuations and their host workflow metadata:
;;
;;   - `lispm-merkle-continuation-store'
;;   - `lispm-merkle-continuation-load'
;;   - `lispm-merkle-continuation-list'
;;   - `lispm-merkle-continuation-release'
;;
;; Continuations are stored as 1-file trees + commits under the dedicated
;; namespace `refs/merkle/continuations/<session>/<id>', keeping them
;; reachable under native `gc-store' and completely isolated from
;; `lispm-merkle-keep-turns' session-turn pruning.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'lispm-merkle)

(defconst lispm-merkle-continuation--filename "continuation.eld"
  "Single file name inside a 1-file continuation Merkle tree.")

(defconst lispm-merkle-continuation-max-bytes (* 8 1024 1024)
  "Maximum encoded continuation payload size in bytes (under kernel 10 MiB cap).")

(defcustom lispm-merkle-continuation-git-timeout 15
  "Maximum seconds to wait for a Git subprocess in `lispm-merkle-continuation'."
  :type 'number
  :group 'lispm)

(defun lispm-merkle-continuation--safe-segment-p (seg)
  "Return non-nil when SEG is a safe single ref path segment."
  (and (stringp seg)
       (string-match-p "\\`[[:alnum:]_.-]+\\'" seg)
       (not (member seg '("." "..")))
       (not (string-match-p "\\.\\." seg))
       t))

(defun lispm-merkle-continuation-ref (session-id cont-id)
  "Return the validated Merkle ref for SESSION-ID and CONT-ID."
  (unless (and (lispm-merkle-continuation--safe-segment-p session-id)
               (lispm-merkle-continuation--safe-segment-p cont-id))
    (error "Invalid continuation session-id or cont-id: %S / %S" session-id cont-id))
  (let ((ref (format "refs/merkle/continuations/%s/%s" session-id cont-id)))
    (unless (lispm-merkle-ref-p ref)
      (error "Invalid continuation ref: %s" ref))
    ref))

(defun lispm-merkle-continuation--encode (payload)
  "Serialize PAYLOAD plist into a UTF-8 readable S-expression string."
  (let ((print-length nil)
        (print-level nil)
        (print-circle nil)
        (print-quoted nil))
    (prin1-to-string payload)))

(defun lispm-merkle-continuation--decode (text)
  "Parse serialized S-expression TEXT into a Lisp datum."
  (let* ((trimmed (string-trim text))
         (parsed (read-from-string trimmed)))
    (unless (= (cdr parsed) (length trimmed))
      (error "Trailing garbage in stored continuation payload"))
    (car parsed)))

(defconst lispm-merkle-continuation--git-safe-args
  (list "-c" (concat "core.hooksPath=" null-device)
        "-c" "core.fsmonitor=false"
        "-c" "core.symlinks=false"
        "-c" "core.autocrlf=false")
  "Git config overrides neutralizing hooks and symlink filters.")

(defun lispm-merkle-continuation--git (store-dir work-tree index-file &rest args)
  "Run hardened git ARGS against STORE-DIR, optional WORK-TREE and INDEX-FILE.
Enforces `lispm-merkle-continuation-git-timeout' so a hung git never stalls."
  (let* ((dir (expand-file-name store-dir))
         (wt (and work-tree (expand-file-name work-tree)))
         (idx (and index-file (expand-file-name index-file)))
         (env (append (list (concat "GIT_DIR=" (directory-file-name dir)))
                      (and wt (list (concat "GIT_WORK_TREE=" (directory-file-name wt))))
                      (and idx (list (concat "GIT_INDEX_FILE=" idx)))
                      (lispm-git-environment)))
         (process-environment env)
         (default-directory (or wt dir))
         (limit (if (and (numberp lispm-merkle-continuation-git-timeout)
                         (> lispm-merkle-continuation-git-timeout 0))
                    lispm-merkle-continuation-git-timeout
                  15))
         (buf (generate-new-buffer " *lispm-cont-git*")))
    (unwind-protect
        (let* ((proc (make-process
                      :name "lispm-cont-git"
                      :buffer buf
                      :command (cons "git" (append lispm-merkle-continuation--git-safe-args args))
                      :connection-type 'pipe
                      :sentinel #'ignore
                      :noquery t))
               (deadline (+ (float-time) limit)))
          (while (and (process-live-p proc) (< (float-time) deadline))
            (accept-process-output proc 0.05))
          (if (process-live-p proc)
              (progn
                (ignore-errors (delete-process proc))
                (cons 124 (format "git %s timed out after %ss" (car args) limit)))
            (while (accept-process-output proc 0.01))
            (cons (process-exit-status proc)
                  (with-current-buffer buf (buffer-string)))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(defun lispm-merkle-continuation--git-store (store ref text)
  "Store TEXT as a 1-file tree+commit pinned at REF in bare Git STORE."
  (let ((tmp-dir (make-temp-file "lispm-cont-tree-" t))
        (tmp-idx (expand-file-name (format "index-cont-%s-%d" (lispm-new-id) (random 100000))
                                   (expand-file-name store))))
    (unwind-protect
        (let ((data-file (expand-file-name lispm-merkle-continuation--filename tmp-dir)))
          (with-temp-file data-file
            (set-buffer-file-coding-system 'utf-8-unix)
            (insert text))
          (pcase-let ((`(,add-exit . ,add-out)
                       (lispm-merkle-continuation--git store tmp-dir tmp-idx
                                                       "add" "-f" "--" lispm-merkle-continuation--filename)))
            (unless (eql add-exit 0)
              (error "Merkle continuation git add failed: %s" (string-trim add-out))))
          (pcase-let ((`(,tree-exit . ,tree-out)
                       (lispm-merkle-continuation--git store tmp-dir tmp-idx "write-tree")))
            (unless (eql tree-exit 0)
              (error "Merkle continuation write-tree failed: %s" (string-trim tree-out)))
            (let ((tree-oid (string-trim tree-out)))
              (lispm-merkle-pin-tree store tree-oid ref))))
      (ignore-errors (delete-file tmp-idx))
      (ignore-errors (delete-directory tmp-dir t)))))

(defun lispm-merkle-continuation--git-load (store ref)
  "Load continuation payload text from REF in bare Git STORE, or nil if absent.
Signals on backend failure or timeout rather than conflating error with absence."
  (pcase-let ((`(,chk-exit . ,chk-out)
               (lispm-merkle-continuation--git store nil nil "show-ref" "--verify" "--quiet" ref)))
    (cond
     ((and (eql chk-exit 1) (string-empty-p (string-trim chk-out)))
      nil)
     ((eql chk-exit 0)
      (pcase-let ((`(,exit . ,out)
                   (lispm-merkle-continuation--git store nil nil "show"
                                                   (format "%s:%s" ref lispm-merkle-continuation--filename))))
        (unless (eql exit 0)
          (error "Merkle continuation git load %s failed: %s" ref (string-trim out)))
        out))
     (t
      (error "Merkle continuation git load %s check failed: %s" ref (string-trim chk-out))))))

(defun lispm-merkle-continuation--git-list (store session-id)
  "List continuation IDs under SESSION-ID in bare Git STORE."
  (let ((prefix (format "refs/merkle/continuations/%s/" session-id)))
    (pcase-let ((`(,exit . ,out)
                 (lispm-merkle-continuation--git store nil nil "for-each-ref"
                                                 "--format=%(refname)" prefix)))
      (when (eql exit 0)
        (delq nil
              (mapcar (lambda (line)
                        (when (string-prefix-p prefix line)
                          (substring line (length prefix))))
                      (split-string out "\n" t)))))))

(defun lispm-merkle-continuation--assert-not-dispatching (root)
  "Fail closed if called synchronously from inside an active kernel callback."
  (when (and (fboundp 'lispm-merkle-kernel-runtime)
             (fboundp 'lispm-kernel-runtime-dispatching))
    (let ((rt (lispm-merkle-kernel-runtime root)))
      (when (and rt
                 (condition-case nil
                     (lispm-kernel-runtime-dispatching rt)
                   (wrong-type-argument nil)))
        (error "Synchronous Merkle continuation call forbidden inside lispm-kernel callback; use -async API")))))

(defun lispm-merkle-continuation--validate-commit-result (res)
  "Validate native `merkle-commit' RES, rejecting skipped or malformed stats.
Requires nested `:stats' with integer `:files 1' and `:skipped 0' fail-closed."
  (let* ((commit (or (plist-get res :commit) (plist-get res :commit-oid)))
         (stats (plist-get res :stats))
         (skipped (and (consp stats) (plist-get stats :skipped)))
         (files (and (consp stats) (plist-get stats :files))))
    (unless (stringp commit)
      (error "Kernel Merkle continuation commit failed: %S" res))
    (unless (and (consp stats) (integerp files) (integerp skipped))
      (error "Kernel Merkle continuation commit missing valid :stats: %S" res))
    (unless (and (= files 1) (= skipped 0))
      (error "Kernel Merkle continuation commit invalid stats (files=%S skipped=%S): %S"
             files skipped res))
    commit))

(defun lispm-merkle-continuation--kernel-store (store ref text)
  "Store TEXT as a 1-file commit pinned at REF in native kernel Merkle STORE.
Uses `:require-zero-skips t' so skipped files never overwrite an existing REF."
  (let ((tmp-dir (make-temp-file "lispm-cont-kernel-" t)))
    (unwind-protect
        (let ((data-file (expand-file-name lispm-merkle-continuation--filename tmp-dir)))
          (with-temp-file data-file
            (set-buffer-file-coding-system 'utf-8-unix)
            (insert text))
          (let ((res (lispm-merkle-kernel-call
                      'merkle-commit
                      (list :store (expand-file-name store)
                            :root (expand-file-name tmp-dir)
                            :ref ref
                            :message "continuation snapshot"
                            :require-zero-skips t)
                      tmp-dir)))
            (unless (eq (car res) 'success)
              (error "Kernel Merkle continuation commit failed: %S" (cdr res)))
            (lispm-merkle-continuation--validate-commit-result (cdr res))))
      (ignore-errors (delete-directory tmp-dir t)))))

(defun lispm-merkle-continuation--kernel-load (store ref)
  "Load continuation payload text from REF in native kernel Merkle STORE.
Returns nil only on confirmed absence; signals on ref-read or materialize error."
  (let ((commit (lispm-merkle-kernel-resolve-ref store ref)))
    (when (stringp commit)
      (let ((tmp-dir (make-temp-file "lispm-cont-restore-" t)))
        (unwind-protect
            (let ((res (lispm-merkle-kernel-call
                        'merkle-materialize
                        (list :store (expand-file-name store)
                              :commit commit
                              :target-dir (expand-file-name tmp-dir)))))
              (unless (eq (car res) 'success)
                (error "Kernel Merkle continuation load %s failed: %S" ref (cdr res)))
              (let ((data-file (expand-file-name lispm-merkle-continuation--filename tmp-dir)))
                (unless (file-readable-p data-file)
                  (error "Kernel Merkle continuation %s missing payload file %s"
                         ref lispm-merkle-continuation--filename))
                (with-temp-buffer
                  (insert-file-contents data-file)
                  (buffer-string))))
          (ignore-errors (delete-directory tmp-dir t)))))))

(defun lispm-merkle-continuation-load-async (root session-id cont-id callback)
  "Asynchronously load persisted continuation for SESSION-ID and CONT-ID.
Safe inside `lispm-kernel' callbacks (no dispatcher re-entry or graph scan).
Calls CALLBACK once with `(STATUS VALUE)'; `(success nil)' means absent."
  (let ((sync-status nil)
        (sync-val nil)
        (dispatched nil)
        (cb-entered nil))
    (condition-case err
        (let* ((ref (lispm-merkle-continuation-ref session-id cont-id))
               (store (lispm-merkle-store-directory root)))
          (if (not (and store (file-directory-p store)))
              (setq sync-status 'success sync-val nil)
            (if (lispm-merkle-kernel-use-p store)
                (let ((commit (lispm-merkle-kernel-resolve-ref store ref)))
                  (if (not (stringp commit))
                      (setq sync-status 'success sync-val nil)
                    (let ((tmp-dir (make-temp-file "lispm-cont-restore-" t))
                          (transferred nil))
                      (unwind-protect
                          (progn
                            (when (lispm-merkle-kernel-submit
                                   'merkle-materialize
                                   (list :store (expand-file-name store)
                                         :commit commit
                                         :target-dir (expand-file-name tmp-dir))
                                   (lambda (status val)
                                     (let ((cb-st 'failed)
                                           (cb-val nil))
                                       (unwind-protect
                                           (if (eq status 'success)
                                               (condition-case rerr
                                                   (let ((data-file (expand-file-name
                                                                     lispm-merkle-continuation--filename
                                                                     tmp-dir)))
                                                     (unless (file-readable-p data-file)
                                                       (error "Missing continuation payload file %s"
                                                              lispm-merkle-continuation--filename))
                                                     (setq cb-st 'success
                                                           cb-val
                                                           (lispm-merkle-continuation--decode
                                                            (with-temp-buffer
                                                              (insert-file-contents data-file)
                                                              (buffer-string)))))
                                                 (error
                                                  (setq cb-st 'failed
                                                        cb-val (error-message-string rerr))))
                                             (setq cb-st 'failed cb-val (format "%s" val)))
                                         (ignore-errors (delete-directory tmp-dir t)))
                                       (setq cb-entered t dispatched t)
                                       (funcall callback cb-st cb-val)))
                                   root)
                              (setq transferred t dispatched t))
                            (unless transferred
                              (setq sync-status 'failed
                                    sync-val "No live lispm-kernel runtime for async Merkle load")))
                        (unless transferred
                          (ignore-errors (delete-directory tmp-dir t)))))))
              (setq dispatched t)
              (run-at-time 0 nil
                           (lambda ()
                             (let ((cb-st 'failed) (cb-val nil))
                               (condition-case gerr
                                   (let ((text (lispm-merkle-continuation--git-load store ref)))
                                     (setq cb-st 'success
                                           cb-val (when (stringp text)
                                                    (lispm-merkle-continuation--decode text))))
                                 (error (setq cb-st 'failed cb-val (error-message-string gerr))))
                               (funcall callback cb-st cb-val)))))))
      (error
       (when cb-entered
         (signal (car err) (cdr err)))
       (setq sync-status 'failed sync-val (error-message-string err))))
    (unless dispatched
      (funcall callback sync-status sync-val))))

(defun lispm-merkle-continuation-store (root session-id cont-id payload)
  "Persist durable continuation PAYLOAD under SESSION-ID and CONT-ID for ROOT.
Returns the commit OID pinning `refs/merkle/continuations/SESSION-ID/CONT-ID'."
  (let* ((ref (lispm-merkle-continuation-ref session-id cont-id))
         (text (lispm-merkle-continuation--encode payload))
         (nbytes (string-bytes text)))
    (when (> nbytes lispm-merkle-continuation-max-bytes)
      (error "Continuation payload exceeds %d-byte limit (%d bytes)"
             lispm-merkle-continuation-max-bytes nbytes))
    (let ((store (lispm-merkle-ensure-store (lispm-merkle-store-directory root))))
      (unless store
        (error "Unable to initialize Merkle store for %s" root))
      (if (lispm-merkle-kernel-use-p store)
          (progn
            (lispm-merkle-continuation--assert-not-dispatching root)
            (lispm-merkle-continuation--kernel-store store ref text))
        (lispm-merkle-continuation--git-store store ref text)))))

(defun lispm-merkle-continuation-store-async (root session-id cont-id payload callback)
  "Asynchronously persist continuation PAYLOAD under SESSION-ID and CONT-ID.
Safe inside `lispm-kernel' callbacks (avoids dispatcher re-entry).
Calls CALLBACK exactly once with `(STATUS VALUE)'."
  (let ((sync-status nil)
        (sync-val nil)
        (dispatched nil)
        (cb-entered nil))
    (condition-case err
        (let* ((ref (lispm-merkle-continuation-ref session-id cont-id))
               (text (lispm-merkle-continuation--encode payload))
               (nbytes (string-bytes text)))
          (when (> nbytes lispm-merkle-continuation-max-bytes)
            (error "Continuation payload exceeds %d-byte limit (%d bytes)"
                   lispm-merkle-continuation-max-bytes nbytes))
          (let ((store (lispm-merkle-ensure-store (lispm-merkle-store-directory root))))
            (unless store
              (error "Unable to initialize Merkle store for %s" root))
            (if (lispm-merkle-kernel-use-p store)
                (let ((tmp-dir (make-temp-file "lispm-cont-kernel-" t))
                      (transferred nil))
                  (unwind-protect
                      (let ((data-file (expand-file-name lispm-merkle-continuation--filename tmp-dir)))
                        (with-temp-file data-file
                          (set-buffer-file-coding-system 'utf-8-unix)
                          (insert text))
                        (when (lispm-merkle-kernel-submit
                               'merkle-commit
                               (list :store (expand-file-name store)
                                     :root (expand-file-name tmp-dir)
                                     :ref ref
                                     :message "continuation snapshot"
                                     :require-zero-skips t)
                               (lambda (status val)
                                 (ignore-errors (delete-directory tmp-dir t))
                                 (let ((cb-st 'failed) (cb-val nil))
                                   (if (eq status 'success)
                                       (condition-case verr
                                           (setq cb-st 'success
                                                 cb-val (lispm-merkle-continuation--validate-commit-result val))
                                         (error (setq cb-st 'failed cb-val (error-message-string verr))))
                                     (setq cb-st 'failed cb-val (format "%s" val)))
                                   (setq cb-entered t dispatched t)
                                   (funcall callback cb-st cb-val)))
                               root)
                          (setq transferred t dispatched t))
                        (unless transferred
                          (setq sync-status 'failed
                                sync-val "No live lispm-kernel runtime for async Merkle commit")))
                    (unless transferred
                      (ignore-errors (delete-directory tmp-dir t)))))
              (setq dispatched t)
              (run-at-time 0 nil
                           (lambda ()
                             (let ((cb-st 'failed) (cb-val nil))
                               (condition-case gerr
                                   (setq cb-st 'success
                                         cb-val (lispm-merkle-continuation--git-store store ref text))
                                 (error (setq cb-st 'failed cb-val (error-message-string gerr))))
                               (funcall callback cb-st cb-val)))))))
      (error
       (when cb-entered
         (signal (car err) (cdr err)))
       (setq sync-status 'failed sync-val (error-message-string err))))
    (unless dispatched
      (funcall callback sync-status sync-val))))

(defun lispm-merkle-continuation-load (root session-id cont-id)
  "Load persisted continuation payload for SESSION-ID and CONT-ID under ROOT.
Returns the decoded plist payload, or nil if absent."
  (let* ((ref (lispm-merkle-continuation-ref session-id cont-id))
         (store (lispm-merkle-store-directory root)))
    (when (and store (file-directory-p store))
      (let ((text (if (lispm-merkle-kernel-use-p store)
                      (progn
                        (lispm-merkle-continuation--assert-not-dispatching root)
                        (lispm-merkle-continuation--kernel-load store ref))
                    (lispm-merkle-continuation--git-load store ref))))
        (when (stringp text)
          (lispm-merkle-continuation--decode text))))))

(defun lispm-merkle-continuation-list (root session-id)
  "Return list of persisted continuation IDs for SESSION-ID under ROOT."
  (unless (lispm-merkle-continuation--safe-segment-p session-id)
    (error "Invalid continuation session-id: %S" session-id))
  (let ((store (lispm-merkle-store-directory root)))
    (when (and store (file-directory-p store))
      (if (lispm-merkle-kernel-use-p store)
          (let* ((prefix (format "refs/merkle/continuations/%s/" session-id))
                 (graph (ignore-errors (lispm-merkle-kernel-graph store)))
                 (refs (and graph (plist-get graph :refs))))
            (delq nil
                  (mapcar (lambda (entry)
                            (let ((name (cond
                                         ((stringp entry) entry)
                                         ((and (consp entry) (stringp (car entry))) (car entry))
                                         ((listp entry) (plist-get entry :name)))))
                              (when (and (stringp name) (string-prefix-p prefix name))
                                (substring name (length prefix)))))
                          refs)))
        (lispm-merkle-continuation--git-list store session-id)))))

(defun lispm-merkle-continuation-release (root session-id cont-id &optional expected-oid)
  "Delete the persisted continuation ref for SESSION-ID and CONT-ID under ROOT.
When EXPECTED-OID is non-nil, delete only if ref still points to EXPECTED-OID.
Returns non-nil when deleted, nil when absent/mismatched, and signals on error."
  (let* ((ref (lispm-merkle-continuation-ref session-id cont-id))
         (store (lispm-merkle-store-directory root)))
    (when (and store (file-directory-p store))
      (if (lispm-merkle-kernel-use-p store)
          (progn
            (lispm-merkle-continuation--assert-not-dispatching root)
            (let ((cur-oid (when expected-oid
                             (ignore-errors (lispm-merkle-kernel-resolve-ref store ref)))))
              (if (and expected-oid (not (equal cur-oid expected-oid)))
                  nil
                (let ((res (lispm-merkle-kernel-call
                            'merkle-release
                            (list :store (expand-file-name store) :ref ref))))
                  (unless (eq (car res) 'success)
                    (error "Merkle continuation release %s failed: %s" ref (cdr res)))
                  (not (null (plist-get (cdr res) :released)))))))
        (when (file-exists-p (expand-file-name "HEAD" (expand-file-name store)))
          (pcase-let ((`(,chk-exit . ,chk-out)
                       (lispm-merkle-continuation--git store nil nil "show-ref" "--verify" "--quiet" ref)))
            (cond
             ((eql chk-exit 0)
              (pcase-let ((`(,oid-exit . ,oid-out)
                           (lispm-merkle-continuation--git store nil nil "rev-parse" "--verify" ref)))
                (unless (eql oid-exit 0)
                  (error "Merkle continuation release %s resolve failed: %s" ref (string-trim oid-out)))
                (let ((old-oid (string-trim oid-out)))
                  (if (and expected-oid (not (equal old-oid expected-oid)))
                      nil
                    ;; Atomic compare-and-delete against OLD-OID so concurrent replacement is never lost.
                    (pcase-let ((`(,exit . ,out)
                                 (lispm-merkle-continuation--git store nil nil "update-ref" "-d" ref old-oid)))
                      (unless (eql exit 0)
                        (error "Merkle continuation release %s failed: %s" ref (string-trim out)))
                      t)))))
             ((and (eql chk-exit 1) (string-empty-p (string-trim chk-out)))
              nil)
             (t
              (error "Merkle continuation release %s check failed: %s"
                     ref (string-trim chk-out))))))))))

(defun lispm-merkle-continuation-release-async (root session-id cont-id callback &optional expected-oid)
  "Asynchronously delete persisted continuation ref for SESSION-ID and CONT-ID.
Safe inside `lispm-kernel' callbacks; calls CALLBACK once with `(STATUS VAL)'."
  (let ((sync-status nil)
        (sync-val nil)
        (dispatched nil)
        (cb-entered nil))
    (condition-case err
        (let* ((ref (lispm-merkle-continuation-ref session-id cont-id))
               (store (lispm-merkle-store-directory root)))
          (if (not (and store (file-directory-p store)))
              (setq sync-status 'success sync-val nil)
            (if (lispm-merkle-kernel-use-p store)
                (let ((cur-oid (when expected-oid
                                 (ignore-errors (lispm-merkle-kernel-resolve-ref store ref)))))
                  (if (and expected-oid (not (equal cur-oid expected-oid)))
                      (setq sync-status 'success sync-val nil)
                    (if (lispm-merkle-kernel-submit
                         'merkle-release
                         (list :store (expand-file-name store) :ref ref)
                         (lambda (status val)
                           (let ((cb-st (if (eq status 'success) 'success 'failed))
                                 (cb-val (if (eq status 'success)
                                             (not (null (plist-get val :released)))
                                           (format "%s" val))))
                             (setq cb-entered t dispatched t)
                             (funcall callback cb-st cb-val)))
                         root)
                        (setq dispatched t)
                      (setq sync-status 'failed
                            sync-val "No live lispm-kernel runtime for async Merkle release"))))
              (setq dispatched t)
              (run-at-time 0 nil
                           (lambda ()
                             (let ((cb-st 'failed) (cb-val nil))
                               (condition-case gerr
                                   (setq cb-st 'success
                                         cb-val (lispm-merkle-continuation-release
                                                 root session-id cont-id expected-oid))
                                 (error (setq cb-st 'failed cb-val (error-message-string gerr))))
                               (funcall callback cb-st cb-val)))))))
      (error
       (when cb-entered
         (signal (car err) (cdr err)))
       (setq sync-status 'failed sync-val (error-message-string err))))
    (unless dispatched
      (funcall callback sync-status sync-val))))

(provide 'lispm-merkle-continuation)
;;; lispm-merkle-continuation.el ends here
