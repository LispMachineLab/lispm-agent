;;; lispm-algebraic-plan-test.el --- Tests for Algebraic Plan & Sandbox bridge -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-core)
(require 'lispm-sandbox)
(require 'lispm-algebraic-plan)
(require 'lispm-turns)

(ert-deftest lispm-algebraic-plan-test-sandbox-derivation ()
  "Derives Algebraic Sandbox policy from existing `lispm-sandbox' settings."
  (let* ((tmp (make-temp-file "lispm-ap-sb-" t))
         (lispm-sandbox-level 'high))
    (unwind-protect
        (let ((pol (lispm-algebraic-plan-sandbox-policy tmp :read-only)))
          (should (equal (plist-get pol :allow-effects) '(:read-fs)))
          (should (eq (plist-get pol :world-policy) :deny))
          (should-not (plist-get pol :stage-writes))
          (should (member (directory-file-name (expand-file-name tmp))
                          (plist-get pol :allowed-roots)))
          (let ((staged (lispm-algebraic-plan-sandbox-policy tmp :staged)))
            (should (eq (plist-get staged :stage-writes) t))
            (should (equal (plist-get staged :allow-effects) '(:read-fs)))))
      (delete-directory tmp t))))

(defun lispm-algebraic-plan-test--agent (id root)
  "Create a minimal test agent with ID and ROOT."
  (lispm-make-agent (lispm-role--create :name 'test-ap :instructions "test") root :id id))

(ert-deftest lispm-algebraic-plan-test-path-a-batch-lifting ()
  "Path A lifts 2+ read/list/search calls into one (:par ...) plan and formats output."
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
                 (started-ids nil)
                 (results '())
                 (fallbacks '())
                 (entries
                  (list
                   (cons "c1" (list :name "read_file" :input (list (cons 'path "a.txt"))))
                   (cons "c2" (list :name "list_directory" :input (list (cons 'path "."))))
                   (cons "c3" (list :name "search_files" :input (list (cons 'pattern "gamma")
                                                                      (cons 'path "."))))))
                 (lispm-sandbox-level 'high)
                 (lispm-algebraic-plan-runtime-function (lambda (_dir) 'fake-rt))
                 (lispm-algebraic-plan-runner-function
                  (lambda (_rt plan &rest args)
                    (setq captured-plan plan
                          captured-sandbox (plist-get args :sandbox))
                    (funcall (plist-get args :on-result)
                             'ok
                             (list :ok t
                                   :results
                                   (list (list :id "c1" :value "alpha\nbeta\n")
                                         (list :id "c2" :value '("a.txt" "b.txt" "sub"))
                                         (list :id "c3" :value (list (list :file f2 :line 1 :text "gamma")))))))))
            (let ((lifted (lispm-algebraic-plan-try-lift-batch
                           agent entries
                           (lambda (ids) (setq started-ids ids))
                           (lambda (id text errp) (push (list id text errp) results))
                           (lambda (id) (push id fallbacks)))))
              (should (equal lifted '("c1" "c2" "c3")))
              (should (equal started-ids '("c1" "c2" "c3")))
              (should (null fallbacks))
              (should (eq (car captured-plan) :par))
              (should (= 3 (length (cdr captured-plan))))
              (should (eq (plist-get captured-sandbox :world-policy) :deny))
              (let ((r1 (assoc "c1" results))
                    (r2 (assoc "c2" results))
                    (r3 (assoc "c3" results)))
                (should-not (nth 2 r1))
                (should (string-match-p "1\talpha" (nth 1 r1)))
                (should (string-match-p "sub/" (nth 1 r2)))
                (should (equal (nth 1 r3) "b.txt:1:gamma"))))))
      (delete-directory tmp t))))

(ert-deftest lispm-algebraic-plan-test-path-a-fallback-and-sandbox-error ()
  "Transport errors fall back per call; sandbox errors fail directly."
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
            ;; 2) Sandbox denial -> error delivered directly (no bypass fallback).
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
              (should (cl-every (lambda (e) (nth 2 e)) errors)))))
      (delete-directory tmp t))))

(ert-deftest lispm-algebraic-plan-test-path-b-run-plan-tool ()
  "Path B `run_plan' tool enforces feature gate, parses plan, and formats staged patches."
  (let* ((tmp (make-temp-file "lispm-ap-tool-" t))
         (tool (lispm-get-tool "run_plan"))
         (lispm-current-agent (lispm-algebraic-plan-test--agent "a3" tmp))
         (default-directory tmp))
    (unwind-protect
        (progn
          (should tool)
          ;; Disabled when :plan-ir is off.
          (let ((got nil)
                (lispm-algebraic-plan-runtime-function (lambda (_dir) nil)))
            (lispm-tool-invoke tool '((plan . "(:call :echo :id \"e\" :value 1)"))
                               (lambda (text errp &optional _imgs) (setq got (list text errp))))
            (should (nth 1 got))
            (should (string-match-p "disabled" (nth 0 got))))
          ;; Active with staged mode.
          (let* ((got nil)
                 (seen-sandbox nil)
                (lispm-algebraic-plan-runtime-function (lambda (_dir) 'fake-rt))
                (lispm-algebraic-plan-runner-function
                 (lambda (_rt _plan &rest args)
                   (setq seen-sandbox (plist-get args :sandbox))
                   (funcall (plist-get args :on-result)
                            'ok
                            (list :ok t
                                  :stats '(:waves 2 :deduped 1 :cache-hits 3)
                                  :results (list (list :id "w1" :value t))
                                  :staged-patches (list (list :path "x.txt" :content "hi")))))))
            (lispm-tool-invoke tool '((plan . "(:perform :write-file :id \"w1\" :path \"x.txt\" :content \"hi\")")
                                      (mode . "staged"))
                               (lambda (text errp &optional _imgs) (setq got (list text errp))))
            (should got)
            (should-not (nth 1 got))
            (should (eq (plist-get seen-sandbox :stage-writes) t))
            (should (string-match-p "2 waves, 1 deduped, 3 cache hits" (nth 0 got)))
            (should (string-match-p "staged-patches (1)" (nth 0 got)))))
      (delete-directory tmp t))))

(provide 'lispm-algebraic-plan-test)
;;; lispm-algebraic-plan-test.el ends here
