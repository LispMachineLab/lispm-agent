;;; lispm-prolog-test.el --- Tests for lispm-prolog agent integration  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'lispm-roles)
(require 'lispm-tool-core)
(require 'lispm-tasks)
(require 'lispm-prolog)

(defconst lispm-prolog-test--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing `lispm-prolog-test.el'.")

(defun lispm-prolog-test--invoke (tool-name input)
  "Invoke registered tool TOOL-NAME with alist INPUT."
  (let ((tool (lispm-get-tool tool-name)))
    (should tool)
    (apply (lispm-tool-function tool) (lispm-tools-arguments tool input))))

(ert-deftest lispm-prolog-test-preset-resolution-and-formatting ()
  "Verify preset lookup and compact formatting for query and explain results."
  (should (equal "actionable_task(File, Id, Title)."
                 (lispm-prolog--resolve-query "actionable_tasks" nil)))
  (should (equal "custom(X)."
                 (lispm-prolog--resolve-query "actionable_tasks" "custom(X).")))
  (should-error (lispm-prolog--resolve-query "nonexistent" nil))
  (let ((qtxt (lispm-prolog-format-query-result
               '(:status success
                 :summary (:status :ok :steps 42 :truncated nil)
                 :solutions ((:bindings (("Id" "t-1") ("Title" "Ship"))))))))
    (should (string-match-p "Solutions: 1" qtxt))
    (should (string-match-p "Id=\"t-1\", Title=\"Ship\"" qtxt)))
  (let ((etxt (lispm-prolog-format-explain-result
               '(success . (:status :proved :steps 12
                            :bindings (("Id" "t-1"))
                            :derivation (:goal "actionable_task" :clause "head"
                                         :children ((:goal "heading" :clause "fact"))))))))
    (should (string-match-p "Proved (12 steps)" etxt))
    (should (string-match-p "- actionable_task" etxt))
    (should (string-match-p "  - heading" etxt))))

(ert-deftest lispm-prolog-test-graceful-error-without-kernel ()
  "Verify prolog_query signals an error (propagated to tool error channel) without a live kernel."
  (let ((lispm-prolog-runtime-function (lambda (&optional _dir) nil))
        (lispm-current-agent nil))
    (should-not (lispm-prolog-active-p))
    (let ((tool (lispm-get-tool "prolog_query")))
      (should tool)
      (should (lispm-tool-deferred tool))
      (should-error
       (lispm-prolog-test--invoke "prolog_query" '((preset . "actionable_tasks")))))))

(ert-deftest lispm-prolog-test-live-kernel-end-to-end ()
  "Verify `prolog_query' and `prolog_explain' with real `lispm-tasks-add', principals, inbox, and plugin rules."
  (let* ((repo-root (file-name-directory (directory-file-name lispm-prolog-test--dir)))
         (kernel-bin (expand-file-name "../lispm-kernel/build/lispm-kernel" repo-root)))
    (skip-unless (and (file-executable-p kernel-bin)
                      (require 'lispm-kernel nil t)
                      (require 'lispm-kernel-prolog nil t)))
    (let* ((tmp (make-temp-file "lispm-agent-prolog-" t))
           (proj-a (expand-file-name "proj-a" tmp))
           (proj-b (expand-file-name "proj-b" tmp))
           (lispm-directory (expand-file-name "store" tmp))
           (lispm-git nil)
           (rt (lispm-kernel-start kernel-bin))
           (lispm-prolog-runtime-function (lambda (&optional _dir) rt)))
      (unwind-protect
          (progn
            (make-directory proj-a t)
            (make-directory proj-b t)
            (let* ((lispm--roles (copy-alist lispm--roles))
                   (_ (lispm-register-role 'test-prolog-role :tools t))
                   (principal (lispm-make-principal "mcp-caller" proj-a :role 'test-prolog-role))
                   (lispm-current-agent principal)
                   ;; Create real tasks via lispm-tasks-add (persists :DEPENDS_ON:)
                   (id-base (lispm-tasks-add principal "Base task"))
                   (id-child (lispm-tasks-add principal "Blocked child" nil (list id-base)))
                   ;; Enqueue a partitioned inbox item (not legacy inbox.org)
                   (_ (lispm-inbox-enqueue proj-a "sess-1" "worker-1"
                                           '(:text "Review release checklist")))
                   ;; Create a second project with a colliding ID in all-scope
                   (proj-b-dir (lispm-project-directory proj-b)))
              (make-directory proj-b-dir t)
              (with-temp-file (expand-file-name "tasks.org" proj-b-dir)
                (insert (format "* TODO Other project task\n  :PROPERTIES:\n  :ID: %s\n  :OWNER: bob\n  :WORKSPACE: ws-x\n  :END:\n"
                                id-base)))
              ;; Wait for kernel hello
              (should (lispm-prolog--wait rt (lambda () (lispm-kernel-runtime-hello rt)) 5))
              (should (lispm-prolog-active-p proj-a))
              ;; 1. Project scope on policy principal: DEPENDS_ON blocks child, base is actionable
              (let* ((out1 (lispm-prolog-test--invoke
                            "prolog_query"
                            '((preset . "actionable_tasks") (scope . "project"))))
                     ;; 2. Partitioned inbox is projected
                     (out-inbox (lispm-prolog-test--invoke
                                 "prolog_query"
                                 '((query . "heading('inbox.org', _, _, _, _).")
                                   (scope . "project"))))
                     ;; 3. Plugin rules work in BOTH query and explain
                     (lispm-prolog-extra-rules-functions
                      (list (lambda (_agent _scope)
                              "plugin_ready(Id) :- actionable_task(_, Id, _).")))
                     (out-pq (lispm-prolog-test--invoke
                              "prolog_query"
                              `((query . ,(format "plugin_ready('%s')." id-base))
                                (scope . "project"))))
                     (out-pe (lispm-prolog-test--invoke
                              "prolog_explain"
                              `((query . ,(format "plugin_ready('%s')." id-base))
                                (scope . "project"))))
                     ;; 4. All-scope namespaces colliding IDs across projects
                     (out-all (lispm-prolog-test--invoke
                               "prolog_query"
                               '((query . "prop(Id, 'OWNER', 'bob').")
                                 (scope . "all")))))
                (should (string-match-p (regexp-quote (format "Id=%S" id-base)) out1))
                (should-not (string-match-p (regexp-quote (format "Id=%S" id-child)) out1))
                (should (string-match-p "Solutions: 1" out-inbox))
                (should (string-match-p "Solutions: 1" out-pq))
                (should (string-match-p "Proved" out-pe))
                (should (string-match-p "Solutions: 1" out-all))
                (should (string-match-p (regexp-quote (concat ":" id-base)) out-all)))))
        (lispm-kernel-stop rt)
        (delete-directory tmp t)))))

(ert-deftest lispm-prolog-test-default-off-and-truncation ()
  "Verify Prolog tools are opt-in (default off) and enforce token output truncation."
  (should-not (default-value 'lispm-prolog-enabled))
  (let ((lispm-prolog-enabled nil)
        (tool (lispm-get-tool "prolog_query")))
    (should tool)
    (should (lispm-tool-for tool))
    (should-not (funcall (lispm-tool-for tool) nil)))
  (let ((lispm-prolog-max-output-chars 40))
    (let ((out (lispm-prolog-format-query-result
                '(:status success
                  :summary (:status :ok :steps 10 :truncated nil)
                  :solutions ((:bindings (("Id" "very-long-task-identifier-1234567890"))))))))
      (should (string-match-p "output truncated" out)))))

(provide 'lispm-prolog-test)
;;; lispm-prolog-test.el ends here
