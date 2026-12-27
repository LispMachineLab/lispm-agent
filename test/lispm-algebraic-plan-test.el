;;; lispm-algebraic-plan-test.el --- Tests for Algebraic Plan & Sandbox bridge -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-core)
(require 'lispm-sandbox)
(require 'lispm-algebraic-plan)
(require 'lispm-merkle-continuation)
(require 'lispm-turns)

(defun lispm-algebraic-plan-test--agent (id root)
  "Create a minimal test agent with ID and ROOT."
  (lispm-make-agent (lispm-role--create :name 'test-ap :instructions "test") root :id id))

(ert-deftest lispm-algebraic-plan-test-sandbox-derivation-and-high-home-exception ()
  "Derives Algebraic Sandbox policy from `lispm-sandbox', preserving `high' project under `~'."
  (let* ((home (expand-file-name "~"))
         (proj (expand-file-name "sub-proj-test" home))
         (lispm-sandbox-level 'high))
    (let ((pol (lispm-algebraic-plan-sandbox-policy proj :read-only)))
      (should (equal (plist-get pol :allow-effects) '(:read-fs)))
      (should (eq (plist-get pol :world-policy) :deny))
      (should-not (plist-get pol :stage-writes))
      (should (member (directory-file-name proj) (plist-get pol :allowed-roots)))
      ;; `~' must NOT appear in `:deny-paths' when project is under `~'.
      (should-not (member (directory-file-name home) (plist-get pol :deny-paths))))
    (let ((staged (lispm-algebraic-plan-sandbox-policy proj :staged)))
      (should (eq (plist-get staged :stage-writes) t))
      (should (equal (plist-get staged :allow-effects) '(:read-fs))))))

(ert-deftest lispm-algebraic-plan-test-feature-flag-check ()
  "Runtime discovery checks `:experimental-plan' advertised by `lispm-kernel'."
  (cl-letf (((symbol-function 'lispm-kernel-live-p) (lambda (_rt) t))
            ((symbol-function 'lispm-kernel-feature-p)
             (lambda (rt feat) (and (eq rt 'enabled-rt) (eq feat :experimental-plan)))))
    (should (lispm-algebraic-plan-runtime-supports-p 'enabled-rt))
    (should-not (lispm-algebraic-plan-runtime-supports-p 'disabled-rt))))

(ert-deftest lispm-algebraic-plan-test-path-a-batch-lifting ()
  "Path A lifts 2+ read/list/search calls, forwards offset/limit & grouped search, emits hooks."
  (let* ((tmp (make-temp-file "lispm-ap-lift-" t))
         (f1 (expand-file-name "a.txt" tmp))
         (f2 (expand-file-name "b.txt" tmp))
         (sub (expand-file-name "sub" tmp)))
    (unwind-protect
        (progn
          (make-directory sub t)
          (with-temp-file f1 (insert "alpha\nbeta\n"))
          (with-temp-file f2 (insert "gamma\n"))
          (let* ((agent (lispm-algebraic-plan-test--agent "a1" tmp))
                 (captured-plan nil)
                 (captured-sandbox nil)
                 (captured-owner nil)
                 (started-ids nil)
                 (hook-events '())
                 (results '())
                 (fallbacks '())
                 (lispm-tool-call-functions
                  (list (lambda (_ag phase tool _in _tx _er)
                          (push (list phase (lispm-tool-name tool) lispm-current-call) hook-events))))
                 (entries
                  (list
                   (cons "c1" (list :name "read_file"
                                    :input '((path . "a.txt") (offset . 2001) (limit . 50))))
                   (cons "c2" (list :name "list_directory" :input '((path . "."))))
                   (cons "c3" (list :name "search_files"
                                    :input '((pattern . "gamma") (path . ".") (ignore_case . t))))))
                 (lispm-sandbox-level 'high)
                 (lispm-algebraic-plan-runtime-function (lambda (_dir) 'fake-rt))
                 (lispm-algebraic-plan-runner-function
                  (lambda (_rt plan &rest args)
                    (setq captured-plan plan
                          captured-sandbox (plist-get args :sandbox)
                          captured-owner (plist-get args :owner))
                    (funcall (plist-get args :on-result)
                             'success
                             (list :ok t
                                   :results
                                   (list (list :id "c1" :value "lineA\nlineB")
                                         (list :id "c2" :value '("a.txt" "b.txt" "sub"))
                                         (list :id "c3"
                                               :value (list (list :file f2 :matches '((1 "gamma")))
                                                            (list :file f1 :large t)))))))))
            (cl-letf (((symbol-function 'lispm-kernel-live-p) (lambda (_) t))
                      ((symbol-function 'lispm-kernel-feature-p) (lambda (_ f) (eq f :experimental-plan)))
                      ((symbol-function 'lispm-kernel-exec-owner-id) (lambda (_) 42)))
              (let ((lifted (lispm-algebraic-plan-try-lift-batch
                             agent entries
                             (lambda (ids) (setq started-ids ids))
                             (lambda (id text errp) (push (list id text errp) results))
                             (lambda (id) (push id fallbacks)))))
                (should (equal lifted '("c1" "c2" "c3")))
                (should (equal started-ids '("c1" "c2" "c3")))
                (should (null fallbacks))
                (should (equal captured-owner 42))
                (should (eq (car captured-plan) :par))
                ;; Read op forwards :offset 2001 and :limit 50; search op has trailing / and :case-fold t.
                (let ((read-form (nth 1 captured-plan))
                      (search-form (nth 3 captured-plan)))
                  (should (equal (plist-get (cddr read-form) :offset) 2001))
                  (should (equal (plist-get (cddr read-form) :limit) 50))
                  (should (string-suffix-p "/" (plist-get (cddr search-form) :path)))
                  (should (eq (plist-get (cddr search-form) :case-fold) t)))
                (should (eq (plist-get captured-sandbox :world-policy) :deny))
                (let ((r1 (assoc "c1" results))
                      (r2 (assoc "c2" results))
                      (r3 (assoc "c3" results)))
                  (should-not (nth 2 r1))
                  (should (string-match-p "2001\tlineA" (nth 1 r1)))
                  (should (string-match-p "sub/" (nth 1 r2)))
                  (should (string-match-p "b\\.txt:1:gamma" (nth 1 r3)))
                  (should (string-match-p "skipped 1 large file" (nth 1 r3))))
                ;; Lifecycle hooks fired for all 3 lifted calls (start + finish = 6).
                (should (= 6 (length hook-events)))))))
      (delete-directory tmp t))))

(ert-deftest lispm-algebraic-plan-test-path-a-fallback-sync-error-and-sandbox-error ()
  "Transport and synchronous submit errors fall back; sandbox errors fail directly."
  (let* ((tmp (make-temp-file "lispm-ap-fb-" t))
         (f1 (expand-file-name "a.txt" tmp))
         (f2 (expand-file-name "b.txt" tmp)))
    (unwind-protect
        (progn
          (with-temp-file f1 (insert "a\n"))
          (with-temp-file f2 (insert "b\n"))
          (let* ((agent (lispm-algebraic-plan-test--agent "a2" tmp))
                 (entries (list (cons "c1" (list :name "read_file" :input '((path . "a.txt"))))
                                (cons "c2" (list :name "read_file" :input '((path . "b.txt"))))))
                 (lispm-algebraic-plan-runtime-function (lambda (_dir) 'fake-rt)))
            (cl-letf (((symbol-function 'lispm-kernel-live-p) (lambda (_) t))
                      ((symbol-function 'lispm-kernel-feature-p) (lambda (_ f) (eq f :experimental-plan))))
              ;; 1) Transport failure -> fallback per call.
              (let ((fallbacks '())
                    (lispm-algebraic-plan-runner-function
                     (lambda (_rt _plan &rest args)
                       (funcall (plist-get args :on-result) 'failed "kernel disconnected"))))
                (lispm-algebraic-plan-try-lift-batch
                 agent entries nil
                 (lambda (&rest _) (ert-fail "Should have fallen back"))
                 (lambda (id) (push id fallbacks)))
                (should (equal (sort fallbacks #'string<) '("c1" "c2"))))
              ;; 2) Synchronous submit error -> fallback per call (never hangs turn).
              (let ((fallbacks '())
                    (lispm-algebraic-plan-runner-function
                     (lambda (&rest _) (error "wire error"))))
                (lispm-algebraic-plan-try-lift-batch
                 agent entries nil
                 (lambda (&rest _) (ert-fail "Should have fallen back"))
                 (lambda (id) (push id fallbacks)))
                (should (equal (sort fallbacks #'string<) '("c1" "c2"))))
              ;; 3) Sandbox denial -> error delivered directly (no bypass fallback).
              (let ((errors '())
                    (lispm-algebraic-plan-runner-function
                     (lambda (_rt _plan &rest args)
                       (funcall (plist-get args :on-result)
                                'failed "Algebraic sandbox error: escapes :allowed-roots"))))
                (lispm-algebraic-plan-try-lift-batch
                 agent entries nil
                 (lambda (id text errp) (push (list id text errp) errors))
                 (lambda (_id) (ert-fail "Sandbox error must not fall back")))
                (should (= 2 (length errors)))
                (should (cl-every (lambda (e) (nth 2 e)) errors))))))
      (delete-directory tmp t))))

(ert-deftest lispm-algebraic-plan-test-path-b-run-plan-tool ()
  "Path B `run_plan' tool enforces `:experimental-plan', uses `success' status, and formats patches."
  (let* ((tmp (make-temp-file "lispm-ap-tool-" t))
         (tool (lispm-get-tool "run_plan"))
         (lispm-current-agent (lispm-algebraic-plan-test--agent "a3" tmp))
         (default-directory tmp))
    (unwind-protect
        (progn
          (should tool)
          ;; Disabled when :experimental-plan is off.
          (let ((got nil)
                (lispm-algebraic-plan-runtime-function (lambda (_dir) nil)))
            (lispm-tool-invoke tool '((plan . "(:call :echo :id \"e\" :value 1)"))
                               (lambda (text errp &optional _imgs) (setq got (list text errp))))
            (should (nth 1 got))
            (should (string-match-p "disabled" (nth 0 got))))
          ;; Active with staged mode and real `success' status.
          (let* ((got nil)
                 (seen-sandbox nil)
                 (lispm-algebraic-plan-runtime-function (lambda (_dir) 'fake-rt))
                 (lispm-algebraic-plan-runner-function
                  (lambda (_rt _plan &rest args)
                    (setq seen-sandbox (plist-get args :sandbox))
                    (funcall (plist-get args :on-result)
                             'success
                             (list :ok t
                                   :stats '(:waves 2 :deduped 1 :cache-hits 3)
                                   :results (list (list :id "w1" :value t))
                                   :staged-patches (list (list :path "x.txt" :content "hi")))))))
            (cl-letf (((symbol-function 'lispm-kernel-live-p) (lambda (_) t))
                      ((symbol-function 'lispm-kernel-feature-p) (lambda (_ f) (eq f :experimental-plan))))
              (lispm-tool-invoke tool '((plan . "(:perform :write-file :id \"w1\" :path \"x.txt\" :content \"hi\")")
                                        (mode . "staged"))
                                 (lambda (text errp &optional _imgs) (setq got (list text errp))))
              (should got)
              (should-not (nth 1 got))
              (should (eq (plist-get seen-sandbox :stage-writes) t))
              (should (string-match-p "2 waves, 1 deduped, 3 cache hits" (nth 0 got)))
              (should (string-match-p "staged-patches (1)" (nth 0 got))))))
      (delete-directory tmp t))))

(ert-deftest lispm-algebraic-plan-test-run-plan-hidden-when-disabled ()
  "`run_plan' is completely hidden from `lispm-tools-allowed-p' when disabled."
  (let* ((tmp (make-temp-file "lispm-ap-for-" t))
         (agent (lispm-principal--create :name 'test :id "a4" :root tmp :tools t)))
    (unwind-protect
        (progn
          (let ((lispm-algebraic-plan-runtime-function (lambda (_dir) nil)))
            (should-not (lispm-tools-allowed-p agent "run_plan")))
          (let ((lispm-algebraic-plan-runtime-function (lambda (_dir) 'fake-rt)))
            (cl-letf (((symbol-function 'lispm-kernel-live-p) (lambda (_) t))
                      ((symbol-function 'lispm-kernel-feature-p) (lambda (_ f) (eq f :experimental-plan))))
              (should (lispm-tools-allowed-p agent "run_plan")))))
      (delete-directory tmp t))))

(ert-deftest lispm-algebraic-plan-test-principal-struct-compat ()
  "Path A works with a bare `lispm-principal' (not only `lispm-agent')."
  (let* ((tmp (make-temp-file "lispm-ap-principal-" t))
         (principal (lispm-principal--create :name 'ext :id "ext-1" :root tmp :tools t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "p1.txt" tmp) (insert "p1\n"))
          (with-temp-file (expand-file-name "p2.txt" tmp) (insert "p2\n"))
          (let* ((seen-owner nil)
                 (results nil)
                 (lispm-algebraic-plan-runtime-function (lambda (_dir) 'fake-rt))
                 (lispm-algebraic-plan-runner-function
                  (lambda (_rt _plan &rest args)
                    (setq seen-owner (plist-get args :owner))
                    (funcall (plist-get args :on-result)
                             'success
                             (list :ok t
                                   :results (list (list :id "c1" :value "p1\n")
                                                  (list :id "c2" :value "p2\n")))))))
            (cl-letf (((symbol-function 'lispm-kernel-live-p) (lambda (_) t))
                      ((symbol-function 'lispm-kernel-feature-p) (lambda (_ f) (eq f :experimental-plan)))
                      ((symbol-function 'lispm-kernel-exec-owner-id) (lambda (id) (if (equal id "ext-1") 1001 4))))
              (let ((lifted
                     (lispm-algebraic-plan-try-lift-batch
                      principal
                      (list (cons "c1" (list :name "read_file" :input '((path . "p1.txt"))))
                            (cons "c2" (list :name "read_file" :input '((path . "p2.txt")))))
                      nil
                      (lambda (id text errp) (push (list id text errp) results))
                      (lambda (_id) (ert-fail "unexpected fallback")))))
                (should (equal lifted '("c1" "c2")))
                (should (= seen-owner 1001))
                (should (= (length results) 2))))))
      (delete-directory tmp t))))

(ert-deftest lispm-algebraic-plan-test-handler-loop-and-merkle-continuation ()
  "Verify outer handler loop for :llm/:human suspension and Merkle continuation CAS persistence."
  (let* ((tmp (make-temp-file "lispm-ap-cont-" t))
         (lispm-directory (expand-file-name ".lispm-test" tmp))
         (ws (expand-file-name "ws" tmp))
         (resumed-with nil)
         (final-status nil)
         (final-payload nil)
         (lispm-algebraic-plan-runner-function
          (lambda (_rt _plan &rest args)
            (should (plist-get args :allow-suspend))
            (funcall (plist-get args :on-result)
                     'success
                     (list :ok t
                           :status :suspended
                           :handle "kh-test-1"
                           :requests (list (list :id "l1" :effect :llm :op :llm-complete)
                                           (list :id "h1" :effect :human :op :human-approve))))))
         (lispm-algebraic-plan-resume-function
          (lambda (_rt &rest args)
            (setq resumed-with (plist-get args :resolutions))
            (funcall (plist-get args :on-result)
                     'success
                     (list :ok t
                           :status :completed
                           :results (list (list :id "out" :value "done"))
                           :staged-patches nil
                           :stats (list :waves 2 :deduped 0 :cache-hits 0))))))
    (unwind-protect
        (progn
          (make-directory ws t)
          (make-directory lispm-directory t)
          ;; 1. Outer handler loop resolves batched :llm and :human and resumes
          (lispm-algebraic-plan-run-with-handlers
           'fake-rt '(:call :echo :value 1)
           :root ws
           :on-llm (lambda (_req resolve) (funcall resolve "draft-text"))
           :on-human (lambda (_req resolve) (funcall resolve nil))
           :on-done (lambda (st pl) (setq final-status st final-payload pl)))
          (should (eq final-status 'success))
          (should (eq (plist-get final-payload :status) :completed))
          (should (equal resumed-with '((:id "l1" :value "draft-text")
                                        (:id "h1" :value nil))))
          ;; Suspended payload is never misformatted as completed
          (should (string-match-p "Plan suspended"
                                  (lispm-algebraic-plan--format-plan-payload
                                   (list :status :suspended :handle "kh-1" :requests '(1 2)))))
          ;; 2. Merkle continuation persistence round-trip & isolation from turn pruning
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
              (should-not (lispm-merkle-continuation-load ws "sess-1" "cont-1"))))
          ;; 3. Missing handler settles on-done exactly once and aborts abandoned handle (#14, #15)
          (let* ((done-count 0)
                 (aborted-handle nil)
                 (lispm-algebraic-plan-abort-function
                  (lambda (_rt handle &rest _args) (setq aborted-handle handle))))
            (lispm-algebraic-plan-run-with-handlers
             'fake-rt '(:call :echo :value 1)
             :root ws
             :on-llm (lambda (_req resolve) (funcall resolve "ok"))
             :on-human nil
             :on-done (lambda (st _pl)
                        (setq done-count (1+ done-count)
                              final-status st)))
            (should (= done-count 1))
            (should (eq final-status 'failed))
            (should (equal aborted-handle "kh-test-1")))
          ;; 4. Native kernel Merkle response format (:commit, :tree, (REF OID)) round-trip (#3, #16)
          (let ((saved-text nil)
                (stored-ref nil))
            (cl-letf (((symbol-function 'lispm-merkle-kernel-active-p) (lambda (_) t))
                      ((symbol-function 'lispm-merkle-kernel-use-p) (lambda (_ &optional _) t))
                      ((symbol-function 'lispm-merkle-kernel-commit)
                       (lambda (_store dir _parents ref _msg)
                         (setq stored-ref ref
                               saved-text (with-temp-buffer
                                            (insert-file-contents
                                             (expand-file-name "continuation.eld" dir))
                                            (buffer-string)))
                         (list :commit "0123456789abcdef0123456789abcdef01234567"
                               :tree "fedcba9876543210fedcba9876543210fedcba98"
                               :stats (list :files 1 :cached 0 :hashed 1 :skipped 0))))
                      ((symbol-function 'lispm-merkle-kernel-resolve-ref)
                       (lambda (_store ref)
                         (when (equal ref stored-ref)
                           "0123456789abcdef0123456789abcdef01234567")))
                      ((symbol-function 'lispm-merkle-kernel-commit-info)
                       (lambda (_store _commit)
                         (list :tree "fedcba9876543210fedcba9876543210fedcba98")))
                      ((symbol-function 'lispm-merkle-kernel-materialize)
                       (lambda (_store _tree target-dir)
                         (with-temp-file (expand-file-name "continuation.eld" target-dir)
                           (insert saved-text))
                         t))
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
              ;; Native backend error signals instead of returning nil (L1)
              (cl-letf (((symbol-function 'lispm-merkle-kernel-call)
                         (lambda (_job _payload &rest _args)
                           (cons 'failed "native-io-error"))))
                (should-error (lispm-merkle-continuation-release ws "sess-n" "c1")))))
          ;; 5. Handler that resolves then throws still aborts late suspended handle; quit is caught (H5)
          (let* ((done-count 0)
                 (aborted '())
                 (late-cb nil)
                 (lispm-algebraic-plan-runner-function
                  (lambda (_rt _plan &rest args)
                    (funcall (plist-get args :on-result)
                             'success
                             (list :ok t :status :suspended :handle "kh-first"
                                   :requests (list (list :id "l1" :effect :llm :op :llm-complete))))))
                 (lispm-algebraic-plan-resume-function
                  (lambda (_rt &rest args)
                    (setq late-cb (plist-get args :on-result))))
                 (lispm-algebraic-plan-abort-function
                  (lambda (_rt handle &rest _args) (push handle aborted))))
            (lispm-algebraic-plan-run-with-handlers
             'fake-rt '(:call :echo :value 1)
             :root ws
             :on-llm (lambda (_req resolve)
                       (funcall resolve "draft")
                       (signal 'quit nil))
             :on-done (lambda (st _pl)
                        (setq done-count (1+ done-count)
                              final-status st)))
            (should (= done-count 1))
            (should (eq final-status 'failed))
            (should (member "kh-first" aborted))
            ;; Late in-flight resume returning a new suspended handle is immediately aborted
            (should (functionp late-cb))
            (funcall late-cb 'success (list :ok t :status :suspended :handle "kh-leaked"
                                            :requests (list (list :id "l2" :effect :llm))))
            (should (member "kh-leaked" aborted))
            (should (= done-count 1)))
          ;; 6. Synchronous resume installing a second handle before handler throws aborts BOTH (H5)
          (let* ((done-count 0)
                 (aborted '())
                 (lispm-algebraic-plan-runner-function
                  (lambda (_rt _plan &rest args)
                    (funcall (plist-get args :on-result)
                             'success
                             (list :ok t :status :suspended :handle "kh-sync-1"
                                   :requests (list (list :id "l1" :effect :llm :op :llm-complete))))))
                 (lispm-algebraic-plan-resume-function
                  (lambda (_rt &rest args)
                    (funcall (plist-get args :on-result)
                             'success
                             (list :ok t :status :suspended :handle "kh-sync-2"
                                   :requests (list (list :id "h2" :effect :human :op :human-approve))))))
                 (lispm-algebraic-plan-abort-function
                  (lambda (_rt handle &rest _args) (push handle aborted))))
            (lispm-algebraic-plan-run-with-handlers
             'fake-rt '(:call :echo :value 1)
             :root ws
             :on-llm (lambda (_req resolve)
                       (funcall resolve "draft")
                       (error "post-resolve-crash"))
             :on-human (lambda (_req _resolve) nil)
             :on-done (lambda (st _pl)
                        (setq done-count (1+ done-count)
                              final-status st)))
            (should (= done-count 1))
            (should (eq final-status 'failed))
            (should (member "kh-sync-1" aborted))
            (should (member "kh-sync-2" aborted)))
          ;; 7. Git backend error during continuation release signals instead of returning nil (L1)
          (cl-letf (((symbol-function 'lispm-merkle-kernel-active-p) (lambda (_) nil))
                    ((symbol-function 'lispm-merkle-continuation--git)
                     (lambda (&rest _args) (cons 128 "fatal: bad object"))))
            (should-error (lispm-merkle-continuation-release ws "sess-1" "cont-1")))
          ;; 8. H5/A1: Native Merkle store rejects skipped/oversized payloads using real nested :stats
          (let ((lispm-merkle-continuation-max-bytes 64))
            (should-error (lispm-merkle-continuation-store ws "sess-1" "big" (make-string 200 ?a))))
          (cl-letf (((symbol-function 'lispm-merkle-kernel-active-p) (lambda (_) t))
                    ((symbol-function 'lispm-merkle-kernel-use-p) (lambda (_ &optional _) t))
                    ((symbol-function 'lispm-merkle-kernel-call)
                     (lambda (job _payload &rest _args)
                       (should (eq job 'merkle-commit))
                       (cons 'success
                             (list :commit "deadbeef" :tree "cafebabe"
                                   :stats (list :files 0 :cached 0 :hashed 0 :skipped 1))))))
            (should-error (lispm-merkle-continuation-store ws "sess-n" "empty" '(:a 1))))
          ;; Missing or negative :stats rejected fail-closed (A1)
          (cl-letf (((symbol-function 'lispm-merkle-kernel-active-p) (lambda (_) t))
                    ((symbol-function 'lispm-merkle-kernel-use-p) (lambda (_ &optional _) t))
                    ((symbol-function 'lispm-merkle-kernel-call)
                     (lambda (_job _payload &rest _args)
                       (cons 'success (list :commit "deadbeef" :tree "cafebabe"
                                            :stats (list :files 1 :skipped -1))))))
            (should-error (lispm-merkle-continuation-store ws "sess-n" "negstats" '(:a 1))))
          ;; A3: Synchronous native call inside active kernel dispatch fails immediately
          (cl-letf (((symbol-function 'lispm-merkle-kernel-active-p) (lambda (_) t))
                    ((symbol-function 'lispm-merkle-kernel-use-p) (lambda (_ &optional _) t))
                    ((symbol-function 'lispm-merkle-kernel-runtime) (lambda (_) 'fake-rt))
                    ((symbol-function 'lispm-kernel-runtime-dispatching) (lambda (_) t)))
            (should-error (lispm-merkle-continuation-store ws "sess-n" "reenter" '(:a 1))))
          ;; A9: Git load timeout signals error rather than returning nil absence
          (cl-letf (((symbol-function 'lispm-merkle-kernel-active-p) (lambda (_) nil))
                    ((symbol-function 'lispm-merkle-continuation--git)
                     (lambda (&rest _args) (cons 124 "git show-ref timed out"))))
            (should-error (lispm-merkle-continuation-load ws "sess-1" "cont-1")))
          ;; 9. H1/A6/A7: Async store & load avoid dispatcher stall; throwing callback runs only ONCE
          (let ((async-res nil)
                (cb-calls 0))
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
              ;; A7: Throwing callback is NOT called a second time with 'failed
              (should-error
               (lispm-merkle-continuation-store-async
                ws "sess-a" "c-throw" '(:snapshot-v1 (:version 1) :mac "abcd")
                (lambda (_st _val)
                  (setq cb-calls (1+ cb-calls))
                  (error "caller-cb-boom"))))
              (should (= cb-calls 1))))
          ;; 10. H6: Explicit cancellation hook settles on-done once and aborts handle
          (let* ((done-count 0)
                 (aborted nil)
                 (cancel-fn nil)
                 (lispm-algebraic-plan-runner-function
                  (lambda (_rt _plan &rest args)
                    (funcall (plist-get args :on-result)
                             'success
                             (list :ok t :status :suspended :handle "kh-cancel-1"
                                   :requests (list (list :id "h1" :effect :human :op :human-approve))))))
                 (lispm-algebraic-plan-abort-function
                  (lambda (_rt handle &rest _args) (setq aborted handle))))
            (setq cancel-fn
                  (lispm-algebraic-plan-run-with-handlers
                   'fake-rt '(:call :echo :value 1)
                   :root ws
                   :on-human (lambda (_req _resolve) nil) ;; never resolves
                   :on-done (lambda (st _pl)
                              (setq done-count (1+ done-count)
                                    final-status st))))
            (should (functionp cancel-fn))
            (funcall cancel-fn "user closed prompt")
            (should (= done-count 1))
            (should (eq final-status 'cancelled))
            (should (equal aborted "kh-cancel-1")))
          ;; 11. M3/A5: Git release with mismatched expected-oid preserves ref; double-release returns nil
          (cl-letf (((symbol-function 'lispm-merkle-kernel-active-p) (lambda (_) nil)))
            (let ((oid (lispm-merkle-continuation-store ws "sess-cas" "c1" '(:v 1))))
              (should-not (lispm-merkle-continuation-release ws "sess-cas" "c1" "0000000000000000000000000000000000000000"))
              (should (equal '(:v 1) (lispm-merkle-continuation-load ws "sess-cas" "c1")))
              (should (lispm-merkle-continuation-release ws "sess-cas" "c1" oid))
              ;; Second release on already-absent Git ref must return nil without signaling (A5)
              (should-not (lispm-merkle-continuation-release ws "sess-cas" "c1"))
              (should-not (lispm-merkle-continuation-load ws "sess-cas" "c1")))))
      (delete-directory tmp t))))

(provide 'lispm-algebraic-plan-test)
;;; lispm-algebraic-plan-test.el ends here
