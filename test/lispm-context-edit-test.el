;;; lispm-context-edit-test.el --- Context draft safety tests -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later
(require 'ert)
(require 'cl-lib)
(require 'lispm-context-edit)

(defconst lispm-context-edit-test--text
  "#+lispm_id: immutable\n* System\nsecret system\n* User\nhello user\n* Assistant\n** Thinking: private\nPRIVATE-REASONING\n** Reply\npublic reply\n** DONE tool\n:PROPERTIES:\n:TOOL_ID: x\n:END:\nTOOL-PAYLOAD\n* Summary\nsummary body\n")

(defmacro lispm-context-edit-test--with-source (&rest body)
  (declare (indent 0) (debug t))
  `(let ((source (generate-new-buffer " *context-source*")) drafts)
     (unwind-protect
         (with-current-buffer source
           (insert lispm-context-edit-test--text)
           (buffer-enable-undo)
           ,@body)
       (dolist (draft drafts)
         (when (buffer-live-p draft)
           (with-current-buffer draft (set-buffer-modified-p nil))
           (kill-buffer draft)))
       (when (buffer-live-p source) (kill-buffer source)))))

(defun lispm-context-edit-test--region (text)
  (save-excursion
    (goto-char (point-min))
    (search-forward text)
    (cons (- (point) (length text)) (point))))

(defun lispm-context-edit-test--start (source text &optional agent)
  (with-current-buffer source
    (let ((span (lispm-context-edit-test--region text)))
      (lispm-context-edit-start source (car span) (cdr span) agent))))

(ert-deftest lispm-context-edit-test-agent-identity-conflict ()
  (lispm-context-edit-test--with-source
    (setq-local lispm-session-agent 'first)
    (cl-letf (((symbol-function 'lispm-agent-busy-p) (lambda (_) nil)))
      (should-error (lispm-context-edit-test--start source "hello user" 'other)
                    :type 'user-error)
      (let ((draft (lispm-context-edit-test--start source "hello user")))
        (push draft drafts)
        (setq-local lispm-session-agent 'second)
        (with-current-buffer draft
          (should-error (lispm-context-edit-apply) :type 'user-error))))))

(ert-deftest lispm-context-edit-test-public-only ()
  (lispm-context-edit-test--with-source
    (dolist (text '("hello user" "public reply" "summary body"))
      (push (lispm-context-edit-test--start source text) drafts))
    (dolist (text '("immutable" "secret system" "PRIVATE-REASONING"
                    "TOOL-PAYLOAD" ":TOOL_ID: x" "** Reply"))
      (should-error (lispm-context-edit-test--start source text) :type 'user-error))
    (let ((a (lispm-context-edit-test--region "hello user"))
          (b (lispm-context-edit-test--region "public reply")))
      (should-error (lispm-context-edit-start source (car a) (cdr b))
                    :type 'user-error))))

(ert-deftest lispm-context-edit-test-apply-rollback-and-audit ()
  (lispm-context-edit-test--with-source
    (let ((draft (lispm-context-edit-test--start source "public reply")))
      (push draft drafts)
      (with-current-buffer draft
        (erase-buffer) (insert "edited public reply")
        (should (equal (with-current-buffer source (buffer-string))
                       lispm-context-edit-test--text))
        (lispm-context-edit-apply)
        (should buffer-read-only)
        (lispm-context-edit-rollback))
      (should (equal (buffer-string) lispm-context-edit-test--text))
      (should (= (length lispm-context-edit--audit) 2))
      (dolist (record lispm-context-edit--audit)
        (should-not (string-match-p "PRIVATE-REASONING\\|TOOL-PAYLOAD"
                                    (prin1-to-string record)))))))

(ert-deftest lispm-context-edit-test-discard ()
  (lispm-context-edit-test--with-source
    (let ((draft (lispm-context-edit-test--start source "hello user")))
      (push draft drafts)
      (with-current-buffer draft
        (insert "replacement")
        (lispm-context-edit-discard))
      (should-not (buffer-live-p draft))
      (should (equal (buffer-string) lispm-context-edit-test--text))
      (should-not lispm-context-edit--audit))))

(ert-deftest lispm-context-edit-test-structural-injection ()
  (lispm-context-edit-test--with-source
    (dolist (text '("* System\ninjected" "#+lispm_id: changed"
                    ":PROPERTIES:\n:ID: bad\n:END:" "** Thinking\nprivate"))
      (let ((draft (lispm-context-edit-test--start source "hello user")))
        (push draft drafts)
        (with-current-buffer draft
          (erase-buffer) (insert text)
          (should-error (lispm-context-edit-apply) :type 'user-error))))
    (should (equal (buffer-string) lispm-context-edit-test--text))))

(ert-deftest lispm-context-edit-test-fragment-injection ()
  (lispm-context-edit-test--with-source
    (goto-char (point-max)) (insert "* User\n,* Safe\n")
    (let ((draft (lispm-context-edit-test--start source ",")))
      (push draft drafts)
      (with-current-buffer draft
        (erase-buffer)
        (should-error (lispm-context-edit-apply) :type 'user-error)))))

(ert-deftest lispm-context-edit-test-conflict-including-edit-revert ()
  (lispm-context-edit-test--with-source
    (let ((draft (lispm-context-edit-test--start source "hello user")))
      (push draft drafts)
      (goto-char (point-max)) (insert "x") (delete-char -1)
      (with-current-buffer draft
        (should-error (lispm-context-edit-apply) :type 'user-error))
      (should (equal (buffer-string) lispm-context-edit-test--text))
      (should-not lispm-context-edit--audit))))

(ert-deftest lispm-context-edit-test-rollback-conflict ()
  (lispm-context-edit-test--with-source
    (let ((draft (lispm-context-edit-test--start source "hello user")))
      (push draft drafts)
      (with-current-buffer draft
        (erase-buffer) (insert "new user")
        (lispm-context-edit-apply))
      (goto-char (point-max)) (insert "later")
      (let ((before (buffer-string)))
        (with-current-buffer draft
          (should-error (lispm-context-edit-rollback) :type 'user-error))
        (should (equal (buffer-string) before))))))

(ert-deftest lispm-context-edit-test-busy-at-every-gate ()
  (lispm-context-edit-test--with-source
    (let (busy)
      (cl-letf (((symbol-function 'lispm-agent-busy-p) (lambda (_) busy)))
        (setq busy t)
        (should-error (lispm-context-edit-test--start source "hello user" 'agent)
                      :type 'user-error)
        (setq busy nil)
        (let ((draft (lispm-context-edit-test--start source "hello user" 'agent)))
          (push draft drafts)
          (with-current-buffer draft
            (setq busy t)
            (should-error (lispm-context-edit-apply) :type 'user-error)
            (setq busy nil)
            (lispm-context-edit-apply)
            (setq busy t)
            (should-error (lispm-context-edit-rollback) :type 'user-error)))))))

(ert-deftest lispm-context-edit-test-audit-failure-preserves-source ()
  (lispm-context-edit-test--with-source
    (let ((draft (lispm-context-edit-test--start source "hello user")))
      (push draft drafts)
      (cl-letf (((symbol-function 'lispm-context-edit--snapshot)
                 (lambda (&rest _) (error "Audit unavailable"))))
        (with-current-buffer draft
          (erase-buffer) (insert "new")
          (should-error (lispm-context-edit-apply))))
      (should (equal (buffer-string) lispm-context-edit-test--text)))))

(ert-deftest lispm-context-edit-test-durable-versioned-public-audit ()
  (let ((dir (make-temp-file "context-audit-test" t)))
    (unwind-protect
        (lispm-context-edit-test--with-source
          (setq buffer-file-name (expand-file-name "session.org" dir))
          (let ((draft (lispm-context-edit-test--start source "hello user")))
            (push draft drafts)
            (with-current-buffer draft
              (erase-buffer) (insert "new user")
              (lispm-context-edit-apply)
              (lispm-context-edit-rollback))
            (let ((files (directory-files
                          (concat buffer-file-name ".context-audit/") t "\\.eld$")))
              (should (= (length files) 2))
              (dolist (file files)
                (with-temp-buffer
                  (insert-file-contents file)
                  (should-not (string-match-p "PRIVATE-REASONING\\|TOOL-PAYLOAD"
                                              (buffer-string)))
                  (let ((record (read (current-buffer))))
                    (should (= (plist-get record :version) 1))
                    (should (eq (plist-get record :phase) 'prepared))))))))
      (delete-directory dir t))))

(ert-deftest lispm-context-edit-test-diff-public-only ()
  (lispm-context-edit-test--with-source
    (let ((draft (lispm-context-edit-test--start source "public reply")) view)
      (push draft drafts)
      (unwind-protect
          (progn
            (with-current-buffer draft
              (insert "new ")
              (setq view (lispm-context-edit-diff)))
            (with-current-buffer view
              (should (string-match-p "public reply" (buffer-string)))
              (should-not (string-match-p "PRIVATE-REASONING\\|TOOL-PAYLOAD\\|immutable"
                                          (buffer-string)))))
        (when (buffer-live-p view) (kill-buffer view))))))

(ert-deftest lispm-context-edit-test-preserve-record-separator ()
  (lispm-context-edit-test--with-source
    (let ((draft (lispm-context-edit-test--start source "hello user\n")))
      (push draft drafts)
      (with-current-buffer draft
        (erase-buffer) (insert "new without newline")
        (should-error (lispm-context-edit-apply) :type 'user-error))
      (should (equal (buffer-string) lispm-context-edit-test--text)))))

(ert-deftest lispm-context-edit-test-atomic-failure-and-undo ()
  (lispm-context-edit-test--with-source
    (let ((draft (lispm-context-edit-test--start source "hello user")))
      (push draft drafts)
      (with-current-buffer draft (erase-buffer) (insert "new user"))
      (let ((fail (lambda (&rest _) (error "Change hook failure"))))
        (add-hook 'after-change-functions fail nil t)
        (unwind-protect
            (with-current-buffer draft (should-error (lispm-context-edit-apply)))
          (remove-hook 'after-change-functions fail t)))
      (should (equal (buffer-string) lispm-context-edit-test--text))
      (should (eq (with-current-buffer draft
                    (lispm-context-edit--state-status lispm-context-edit--state))
                  'draft)))
    ;; A successful application is one normal undo unit.
    (setq buffer-undo-list nil)
    (let ((draft (lispm-context-edit-test--start source "hello user")))
      (push draft drafts)
      (with-current-buffer draft
        (erase-buffer) (insert "new user") (lispm-context-edit-apply))
      (undo-boundary)
      (undo 1)
      (should (equal (buffer-string) lispm-context-edit-test--text)))))

(provide 'lispm-context-edit-test)
;;; lispm-context-edit-test.el ends here
