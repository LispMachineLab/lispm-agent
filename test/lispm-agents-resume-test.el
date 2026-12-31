;;; lispm-agents-resume-test.el --- Session opening notifications -*- lexical-binding: t; -*-

;;; Commentary:

;; A sidebar can use a matching native session without invalidating readers.

;;; Code:

(require 'ert)
(require 'lispm-agents)
(require 'lispm-test-helpers)

(ert-deftest lispm-test-agents-resume-notification-is-scoped ()
  "Report one confirmed resume and isolate nested and subsequent changes."
  (with-temp-buffer
    (let* ((target (current-buffer))
           (session '(:agent native :id "cold" :cwd "/tmp/" :title "Restored"))
           (lispm-agents-show-function
            (lambda (_) (should-not lispm-agents-resumed-session)))
           (events nil)
           (lispm-agents-sessions-changed-hook
            (list (lambda ()
                    (push lispm-agents-resumed-session events)
                    (when lispm-agents-resumed-session
                      (should (equal lispm-agents-buffer-title "Restored"))
                      (should (eq lispm-agents-buffer-session session))
                      (lispm-agents-toggle-archive-session session)
                      (should (equal lispm-agents-resumed-session (cons session target))))))))
      (lispm-test--with-agents
          `((native :name "Native"
                    :buffer-p ,(lambda (buffer) (eq buffer target))
                    :resume ,(lambda (item)
                               (setq lispm-agents-buffer-session-id (plist-get item :id))
                               target)))
        (should (eq (lispm-agents-resume-session session) target))
        (should (equal events (list nil (cons session target))))
        (should-not lispm-agents-resumed-session)
        ;; A live switch has no change event.  A new opening has no hint.
        (lispm-agents-resume-session session)
        (lispm-agents-show target)
        (should (equal events (list nil nil (cons session target))))))))

(ert-deftest lispm-test-agents-resume-rejects-mismatched-description ()
  "Never attach a stale description to a different agent or session."
  (with-temp-buffer
    (let* ((target (current-buffer))
           (lispm-agents-show-function #'ignore)
           (events nil)
           (lispm-agents-sessions-changed-hook
            (list (lambda () (push lispm-agents-resumed-session events)))))
      (lispm-test--with-agents
          `((native :name "Native" :buffer-p ,(lambda (buffer) (eq buffer target))))
        (setq lispm-agents-buffer-session-id "live")
        (lispm-agents-show target '(:agent native :id "old" :title "Stale"))
        (lispm-agents-show target '(:agent other :id "live" :title "Wrong agent"))
        (should (equal events '(nil nil)))
        (should-not lispm-agents-buffer-session)
        (should-not lispm-agents-buffer-title)))))

(ert-deftest lispm-test-agents-resume-preserves-newer-title ()
  "A stale list must not overwrite the metadata read by the resume callback."
  (with-temp-buffer
    (let* ((target (current-buffer))
           (file (make-temp-file "lispm-title-"))
           (session (list :agent 'lispm :id "cold" :title "Old" :time 0.0 :file file))
           (lispm-agents-show-function #'ignore)
           events
           (lispm-agents-sessions-changed-hook
            (list (lambda () (push lispm-agents-resumed-session events)))))
      (unwind-protect
          (lispm-test--with-agents
              `((lispm :name "Native" :buffer-p ,(lambda (b) (eq b target))))
            (setq lispm-agents-buffer-session-id "cold"
                  lispm-agents-buffer-title "Updated")
            (lispm-agents-show target session)
            (should (equal events '(nil)))
            (should (equal lispm-agents-buffer-title "Updated"))
            (should-not lispm-agents-buffer-session))
        (delete-file file)))))

(provide 'lispm-agents-resume-test)
;;; lispm-agents-resume-test.el ends here
