;;; lispm-merkle-continuation-test.el --- Tests for Merkle CAS continuation persistence -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Unit tests for `lispm-merkle-continuation': Git and native SBCL Merkle
;; backend round-trips, turn-pruning isolation, compare-and-delete CAS
;; semantics, fail-closed stats/re-entry validation, and async APIs.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-core)
(require 'lispm-merkle)
(require 'lispm-merkle-continuation)

(ert-deftest lispm-merkle-continuation-test-git-roundtrip-and-prune-isolation ()
  "Git backend persists continuations isolated from session turn pruning."
  (let* ((tmp (make-temp-file "lispm-mc-git-" t))
         (lispm-directory (expand-file-name ".lispm-test" tmp))
         (ws (expand-file-name "ws" tmp)))
    (unwind-protect
        (progn
          (make-directory ws t)
          (make-directory lispm-directory t)
          (cl-letf (((symbol-function 'lispm-merkle-kernel-active-p) (lambda (_) nil)))
            (let ((payload (list :snapshot-v1 (list :version 1 :workflow-id "wf-1")
                                 :mac "abcd"
                                 :host-prompt "Approve?")))
              (should (stringp (lispm-merkle-continuation-store ws "sess-1" "cont-1" payload)))
              (should (equal '("cont-1") (lispm-merkle-continuation-list ws "sess-1")))
              (should (equal payload (lispm-merkle-continuation-load ws "sess-1" "cont-1")))
              ;; Turn pruning on session prefix must NOT delete refs/merkle/continuations/...
              (let ((lispm-merkle-keep-turns 0)
                    (store (lispm-merkle-store-directory ws)))
                (lispm-merkle--prune-turn-refs store "refs/merkle/sess-1/"))
              (should (equal payload (lispm-merkle-continuation-load ws "sess-1" "cont-1")))
              (should (lispm-merkle-continuation-release ws "sess-1" "cont-1"))
              (should-not (lispm-merkle-continuation-load ws "sess-1" "cont-1")))))
      (delete-directory tmp t))))

(ert-deftest lispm-merkle-continuation-test-git-cas-release-and-errors ()
  "Git release honors expected-oid CAS, idempotent double-release, and signals backend errors."
  (let* ((tmp (make-temp-file "lispm-mc-cas-" t))
         (lispm-directory (expand-file-name ".lispm-test" tmp))
         (ws (expand-file-name "ws" tmp)))
    (unwind-protect
        (progn
          (make-directory ws t)
          (make-directory lispm-directory t)
          (cl-letf (((symbol-function 'lispm-merkle-kernel-active-p) (lambda (_) nil)))
            (let ((oid (lispm-merkle-continuation-store ws "sess-cas" "c1" '(:v 1))))
              (should-not (lispm-merkle-continuation-release
                           ws "sess-cas" "c1" "0000000000000000000000000000000000000000"))
              (should (equal '(:v 1) (lispm-merkle-continuation-load ws "sess-cas" "c1")))
              (should (lispm-merkle-continuation-release ws "sess-cas" "c1" oid))
              ;; Second release on already-absent Git ref must return nil without signaling.
              (should-not (lispm-merkle-continuation-release ws "sess-cas" "c1"))
              (should-not (lispm-merkle-continuation-load ws "sess-cas" "c1"))))
          ;; Git backend error during continuation release signals instead of returning nil.
          (cl-letf (((symbol-function 'lispm-merkle-kernel-active-p) (lambda (_) nil))
                    ((symbol-function 'lispm-merkle-continuation--git)
                     (lambda (&rest _args) (cons 128 "fatal: bad object"))))
            (should-error (lispm-merkle-continuation-release ws "sess-1" "cont-1")))
          ;; Git load timeout signals error rather than returning nil absence.
          (cl-letf (((symbol-function 'lispm-merkle-kernel-active-p) (lambda (_) nil))
                    ((symbol-function 'lispm-merkle-continuation--git)
                     (lambda (&rest _args) (cons 124 "git show-ref timed out"))))
            (should-error (lispm-merkle-continuation-load ws "sess-1" "cont-1")))
          ;; Oversized payload is rejected before touching storage.
          (let ((lispm-merkle-continuation-max-bytes 64))
            (should-error (lispm-merkle-continuation-store ws "sess-1" "big" (make-string 200 ?a)))))
      (delete-directory tmp t))))

(ert-deftest lispm-merkle-continuation-test-native-kernel-roundtrip-and-validation ()
  "Native kernel Merkle backend round-trips and rejects malformed stats or re-entry."
  (let* ((tmp (make-temp-file "lispm-mc-native-" t))
         (lispm-directory (expand-file-name ".lispm-test" tmp))
         (ws (expand-file-name "ws" tmp)))
    (unwind-protect
        (progn
          (make-directory ws t)
          (make-directory lispm-directory t)
          ;; Native response format (:commit, :tree, (REF OID)) round-trip.
          (let ((saved-text nil)
                (stored-ref nil))
            (cl-letf (((symbol-function 'lispm-merkle-kernel-active-p) (lambda (_) t))
                      ((symbol-function 'lispm-merkle-kernel-use-p) (lambda (_ &optional _) t))
                      ((symbol-function 'lispm-merkle-kernel-resolve-ref)
                       (lambda (_store ref)
                         (when (equal ref stored-ref)
                           "0123456789abcdef0123456789abcdef01234567")))
                      ((symbol-function 'lispm-merkle-kernel-graph)
                       (lambda (_store)
                         (list :refs (list (list stored-ref "0123456789abcdef0123456789abcdef01234567")))))
                      ((symbol-function 'lispm-merkle-kernel-call)
                       (lambda (job payload &rest _args)
                         (pcase job
                           ('merkle-commit
                            (should (plist-get payload :require-zero-skips))
                            (setq stored-ref (plist-get payload :ref)
                                  saved-text (with-temp-buffer
                                               (insert-file-contents
                                                (expand-file-name "continuation.eld"
                                                                  (plist-get payload :root)))
                                               (buffer-string)))
                            (cons 'success
                                  (list :commit "0123456789abcdef0123456789abcdef01234567"
                                        :tree "fedcba9876543210fedcba9876543210fedcba98"
                                        :stats (list :files 1 :cached 0 :hashed 1 :skipped 0))))
                           ('merkle-materialize
                            (with-temp-file (expand-file-name "continuation.eld"
                                                              (plist-get payload :target-dir))
                              (insert saved-text))
                            (cons 'success (list :files 1)))
                           ('merkle-release
                            (if (equal (plist-get payload :ref) stored-ref)
                                (progn (setq stored-ref nil)
                                       (cons 'success (list :released t)))
                              (cons 'success (list :released nil))))
                           (_ (ert-fail (format "Unexpected kernel job: %S" job)))))))
              (let ((payload (list :snapshot-v1 (list :version 1 :workflow-id "wf-native")
                                   :mac "deadbeef")))
                (should (equal "0123456789abcdef0123456789abcdef01234567"
                               (lispm-merkle-continuation-store ws "sess-n" "c1" payload)))
                (should (equal '("c1") (lispm-merkle-continuation-list ws "sess-n")))
                (should (equal payload (lispm-merkle-continuation-load ws "sess-n" "c1")))
                (should (lispm-merkle-continuation-release ws "sess-n" "c1"))
                (should-not (lispm-merkle-continuation-release ws "sess-n" "c1"))
                (should-not (lispm-merkle-continuation-load ws "sess-n" "c1")))
              ;; Native backend error signals instead of returning nil.
              (cl-letf (((symbol-function 'lispm-merkle-kernel-call)
                         (lambda (_job _payload &rest _args)
                           (cons 'failed "native-io-error"))))
                (should-error (lispm-merkle-continuation-release ws "sess-n" "c1")))))
          ;; Reject skipped files using nested :stats.
          (cl-letf (((symbol-function 'lispm-merkle-kernel-active-p) (lambda (_) t))
                    ((symbol-function 'lispm-merkle-kernel-use-p) (lambda (_ &optional _) t))
                    ((symbol-function 'lispm-merkle-kernel-call)
                     (lambda (job _payload &rest _args)
                       (should (eq job 'merkle-commit))
                       (cons 'success
                             (list :commit "deadbeef" :tree "cafebabe"
                                   :stats (list :files 0 :cached 0 :hashed 0 :skipped 1))))))
            (should-error (lispm-merkle-continuation-store ws "sess-n" "empty" '(:a 1))))
          ;; Reject negative :stats fail-closed.
          (cl-letf (((symbol-function 'lispm-merkle-kernel-active-p) (lambda (_) t))
                    ((symbol-function 'lispm-merkle-kernel-use-p) (lambda (_ &optional _) t))
                    ((symbol-function 'lispm-merkle-kernel-call)
                     (lambda (_job _payload &rest _args)
                       (cons 'success (list :commit "deadbeef" :tree "cafebabe"
                                            :stats (list :files 1 :skipped -1))))))
            (should-error (lispm-merkle-continuation-store ws "sess-n" "negstats" '(:a 1))))
          ;; Synchronous native call inside active kernel dispatch fails immediately.
          (cl-letf (((symbol-function 'lispm-merkle-kernel-active-p) (lambda (_) t))
                    ((symbol-function 'lispm-merkle-kernel-use-p) (lambda (_ &optional _) t))
                    ((symbol-function 'lispm-merkle-kernel-runtime) (lambda (_) 'fake-rt))
                    ((symbol-function 'lispm-kernel-runtime-dispatching) (lambda (_) t)))
            (should-error (lispm-merkle-continuation-store ws "sess-n" "reenter" '(:a 1)))))
      (delete-directory tmp t))))

(ert-deftest lispm-merkle-continuation-test-async-store-and-single-callback ()
  "Async store avoids dispatcher stall and invokes throwing callback only once."
  (let* ((tmp (make-temp-file "lispm-mc-async-" t))
         (lispm-directory (expand-file-name ".lispm-test" tmp))
         (ws (expand-file-name "ws" tmp))
         (async-res nil)
         (cb-calls 0))
    (unwind-protect
        (progn
          (make-directory ws t)
          (make-directory lispm-directory t)
          (cl-letf (((symbol-function 'lispm-merkle-kernel-active-p) (lambda (_) t))
                    ((symbol-function 'lispm-merkle-kernel-use-p) (lambda (_ &optional _) t))
                    ((symbol-function 'lispm-merkle-kernel-submit)
                     (lambda (job _payload cb &rest _args)
                       (should (eq job 'merkle-commit))
                       (funcall cb 'success
                                (list :commit "aaaabbbbccccdddd" :tree "1111"
                                      :stats (list :files 1 :cached 0 :hashed 1 :skipped 0)))
                       1)))
            (lispm-merkle-continuation-store-async
             ws "sess-a" "c-async" '(:snapshot-v1 (:version 1) :mac "abcd")
             (lambda (st val) (setq async-res (cons st val))))
            (should (equal async-res '(success . "aaaabbbbccccdddd")))
            ;; Throwing callback is NOT called a second time with 'failed.
            (should-error
             (lispm-merkle-continuation-store-async
              ws "sess-a" "c-throw" '(:snapshot-v1 (:version 1) :mac "abcd")
              (lambda (_st _val)
                (setq cb-calls (1+ cb-calls))
                (error "caller-cb-boom"))))
            (should (= cb-calls 1))))
      (delete-directory tmp t))))

(provide 'lispm-merkle-continuation-test)
;;; lispm-merkle-continuation-test.el ends here
