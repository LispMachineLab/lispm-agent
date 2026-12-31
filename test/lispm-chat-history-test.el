;;; lispm-chat-history-test.el --- Restoring a long transcript  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Use real transcript files and chat controls.  Advance pending batches
;; explicitly so the assertions do not depend on timer or machine speed.

;;; Code:

(require 'lispm-test-helpers)

(defun lispm-test--history-agent (root turns)
  "Restore an unopened session at ROOT with TURNS pairs of distinct messages."
  (let ((agent (lispm-defagent tester "Test agent." :root root)))
    (with-current-buffer (lispm-session-buffer agent)
      (goto-char (point-max))
      (dotimes (number turns)
        (insert (format "* User\nQuestion %d\n* Assistant\n** Reply\nAnswer %d.\n" number number)))
      (insert "* User\n"))
    (lispm-resume-file (lispm-test--crash agent))))

(ert-deftest lispm-test-history-renders-tail-once-and-preserves-approval-input ()
  "Bound formatting while making the entire item list available to approvals."
  (lispm-test-env
    (let* ((lispm-chat-initial-items 4)
           (agent (lispm-test--history-agent project 30))
           (formatter (symbol-function 'lispm-chat--item))
           (approval (symbol-function 'lispm-chat--approval))
           (calls 0) seen)
      (cl-letf (((symbol-function 'lispm-chat--item)
                 (lambda (item) (cl-incf calls) (funcall formatter item)))
                ((symbol-function 'lispm-chat--approval)
                 (lambda (owner items)
                   (setq seen items)
                   (funcall approval owner items))))
        (with-current-buffer (lispm-chat agent)
          (should (= calls 4))
          (should (= 60 (length seen)))
          (should (= lispm-chat-input-start (point-max)))
          (should-not (string-search "Question 0" (buffer-string)))
          (should (string-search "Answer 29." (buffer-string)))
          (lispm-chat-redraw-now)
          (should (= calls 4))
          (lispm-chat-history-more)
          (should (<= 5 calls 36))
          (should lispm-chat-pending-items)
          (lispm-chat-load-history)
          (should (= calls 60))
          (should-not lispm-chat-pending-items)
          (should (equal seen lispm-chat-drawn-items))
          (let ((complete (buffer-string)))
            (lispm-chat-redraw-now)
            (should (= calls 60))
            (should (equal-including-properties complete (buffer-string))))
          (should (= (count-matches "Question " (point-min) (point-max)) 30)))))))

(ert-deftest lispm-test-history-prepend-preserves-anchors-and-undo ()
  "Keep the reading position, region and a separately editable draft intact."
  (lispm-test-env
    (let* ((lispm-chat-initial-items 8)
           (chat (lispm-chat (lispm-test--history-agent project 40))))
      (save-window-excursion
        (switch-to-buffer chat)
        (goto-char (point-max))
        (insert "draft")
        (undo-boundary)
        (insert "!")
        (undo-boundary)
        (goto-char (point-min))
        (search-forward "Question 36")
        (set-mark (- (point) 11))
        (activate-mark)
        (set-window-start nil (line-beginning-position))
        (let ((before (- (point) (window-start))))
          (lispm-chat-history-more)
          (should (= before (- (point) (window-start))))
          (should (equal "Question 36" (buffer-substring-no-properties (mark) (point))))
          (should (get-text-property (mark) 'lispm-section-pos))
          (should-not lispm-chat-unseen-output))
        (deactivate-mark)
        (goto-char (1- (point-max)))
        (lispm-chat-load-history)
        (should (= (point) (1- (point-max))))
        (should (equal (lispm-chat--input) "draft!"))
        (undo-only 1)
        (should (equal (lispm-chat--input) "draft"))
        (undo-redo 1)
        (should (equal (lispm-chat--input) "draft!"))
        (lispm-chat-set-input "")))))

(ert-deftest lispm-test-history-edits-rebase-and-search-includes-old-messages ()
  "Do not insert stale items after editing the transcript during restoration."
  (lispm-test-env
    (let* ((lispm-chat-initial-items 4)
           (agent (lispm-test--history-agent project 25))
           (chat (lispm-chat agent)))
      (with-current-buffer (lispm-agent-buffer agent)
        (goto-char (point-min))
        (search-forward "Answer 0.")
        (replace-match "Changed first response." t t)
        (goto-char (point-max))
        (insert "Another question\n* Assistant\n** Reply\nFinal response.\n* User\n"))
      (with-current-buffer chat
        (should-not (lispm-chat-history-current-p))
        (lispm-chat-history-more)
        (should-not (string-search "Answer 0." (buffer-string)))
        (lispm-chat-redraw chat)
        (should (string-search "Final response." (buffer-string)))
        (should lispm-chat-pending-items)
        (let ((this-command 'isearch-backward))
          (run-hooks 'pre-command-hook))
        (should-not lispm-chat-pending-items)
        (should (search-backward "Changed first response." nil t))
        (should-not (string-search "Answer 0." (buffer-string)))
        (should (equal lispm-chat-drawn-items (lispm-chat-items (lispm-agent-buffer agent))))))))

(ert-deftest lispm-test-history-stops-hidden-and-restarts-on-display ()
  "Visiting a different chat pauses work, and closing discards its timer."
  (lispm-test-env
    (let* ((lispm-chat-initial-items 2)
           (agent (lispm-test--history-agent project 40))
           (chat (lispm-chat agent))
           (other (lispm-chat (lispm-defagent other "Other agent." :root project))))
      (save-window-excursion
        (switch-to-buffer chat)
        (lispm-chat--on-window-change (selected-window))
        (let ((timer lispm-chat--history-timer))
          (should (timerp timer))
          (lispm-chat--on-window-change (selected-window))
          (should (eq timer lispm-chat--history-timer)))
        (switch-to-buffer other)
        (let ((before (buffer-string)))
          (with-current-buffer chat (lispm-chat-history-cancel))
          (lispm-chat--history-pump chat #'lispm-chat-schedule)
          (should (= (length (buffer-local-value 'lispm-chat-drawn-items chat)) 2))
          (should-not (buffer-local-value 'lispm-chat--history-timer chat))
          (should (equal before (buffer-string))))
        (switch-to-buffer chat)
        (lispm-chat--on-window-change (selected-window))
        (should (timerp lispm-chat--history-timer))
        (lispm-chat-history-cancel)
        (cl-letf (((symbol-function 'input-pending-p) #'ignore))
          (lispm-chat--history-pump chat #'lispm-chat-schedule))
        (should (> (length lispm-chat-drawn-items) 2))
        (let ((timer lispm-chat--history-timer))
          (should (timerp timer))
          (kill-buffer chat)
          (should-not (memq timer timer-list))
          (lispm-chat--history-pump chat #'lispm-chat-schedule))))))

(ert-deftest lispm-test-history-pump-yields-and-ignores-stale-rendering ()
  "Do not commit a batch if the transcript changed while formatting it."
  (lispm-test-env
    (let* ((lispm-chat-initial-items 4)
           (agent (lispm-test--history-agent project 25))
           (chat (lispm-chat agent))
           (render (symbol-function 'lispm-chat-item-string))
           edited)
      (save-window-excursion
        (switch-to-buffer chat)
        (lispm-chat-history-cancel)
        (let ((before (buffer-string)))
          (cl-letf (((symbol-function 'input-pending-p) #'always))
            (lispm-chat--history-pump chat #'lispm-chat-schedule))
          (should (equal before (buffer-string)))
          (lispm-chat-history-cancel)
          (cl-letf (((symbol-function 'lispm-chat-item-string)
                     (lambda (item table)
                       (unless edited
                         (setq edited t)
                         (with-current-buffer (lispm-agent-buffer agent)
                           (goto-char (point-min))
                           (search-forward "Answer 0.")
                           (replace-match "Replacement." t t)))
                       (funcall render item table))))
            (lispm-chat-history-more))
          (should edited)
          (should (equal before (buffer-string))))
        (lispm-chat-load-history)
        (should-not lispm-chat-pending-items)
        (should (string-search "Replacement." (buffer-string)))
        (should-not (string-search "Answer 0." (buffer-string)))))))

(ert-deftest lispm-test-history-whole-buffer-copy-and-selective-undo ()
  "Complete history for whole-chat copy and leave unrelated undo alone."
  (lispm-test-env
    (let* ((lispm-chat-initial-items 2)
           (chat (lispm-chat (lispm-test--history-agent project 10))))
      (save-window-excursion
        (let ((undo-in-region t)
              (pending-undo-list (list '(4096 . 4100))))
          (with-current-buffer chat
            (should (local-variable-p 'undo-in-region))
            (should (local-variable-p 'pending-undo-list))
            (lispm-chat-history-more))
          (should (equal pending-undo-list '((4096 . 4100)))))
        (switch-to-buffer chat)
        (let ((this-command 'mark-whole-buffer))
          (run-hooks 'pre-command-hook))
        (should-not lispm-chat-pending-items)
        (should (string-search "Question 0" (filter-buffer-substring (point-min) (point-max))))))))

(ert-deftest lispm-test-history-opt-out-keeps-full-initial-buffer ()
  "Batch callers and users who disable paging get every message immediately."
  (lispm-test-env
    (let ((lispm-chat-initial-items nil))
      (with-current-buffer (lispm-chat (lispm-test--history-agent project 22))
        (should (= 44 (length lispm-chat-drawn-items)))
        (should-not lispm-chat--history-timer)
        (should-not lispm-chat-pending-items)))))

(ert-deftest lispm-test-history-search-at-point-and-frame-return ()
  "Resume after a hidden frame returns and search all earlier occurrences."
  (lispm-test-env
    (let* ((lispm-chat-initial-items 2)
           (chat (lispm-chat (lispm-test--history-agent project 15))))
      (save-window-excursion
        (switch-to-buffer chat)
        (lispm-chat-history-cancel)
        (let ((this-command 'next-line))
          (lispm-chat--before-history-command))
        (should (timerp lispm-chat--history-timer))
        (goto-char (point-max))
        (search-backward "Answer 14.")
        (let ((this-command 'isearch-forward-symbol-at-point))
          (lispm-chat--before-history-command))
        (should (looking-at "Answer 14"))
        (should (search-backward "Answer 0." nil t))
        (should-not lispm-chat--history-timer)))))

(ert-deftest lispm-test-history-retries-an-interrupted-tail ()
  "Only commit pending history once the replacement tail has been drawn."
  (lispm-test-env
    (let* ((lispm-chat-initial-items 2)
           (agent (lispm-test--history-agent project 10))
           (chat (lispm-chat agent)))
      (with-current-buffer (lispm-agent-buffer agent)
        (goto-char (point-max))
        (search-backward "Answer 9.")
        (replace-match "New final reply." t t))
      (with-current-buffer chat
        (cl-letf (((symbol-function 'lispm-chat--strings)
                   (lambda (&rest _) (signal 'file-error '("Interrupted rendering")))))
          (should-error (lispm-chat-redraw chat) :type 'file-error))
        (should-not (lispm-chat-history-current-p))
        (lispm-chat-redraw chat)
        (lispm-chat-load-history)
        (should (string-search "New final reply." (buffer-string)))
        (should-not (string-search "Answer 9." (buffer-string)))
        (should (equal lispm-chat-drawn-items (lispm-chat-items (lispm-agent-buffer agent))))))))

(ert-deftest lispm-test-history-indirect-isearch-sees-earliest-turn ()
  "Indirect search must include older turns and preserve its starting point."
  (lispm-test-env
    (let* ((lispm-chat-initial-items 2)
           (chat (lispm-chat (lispm-test--history-agent project 10))))
      (save-window-excursion
        (switch-to-buffer chat)
        ;; Fit the rule to the visible window before Isearch records point.
        (lispm-chat-redraw chat)
        (goto-char (point-max))
        (should lispm-chat-pending-items)
        (unwind-protect
            (progn
              (isearch-mode nil)
              (should-not lispm-chat-pending-items)
              (should (= isearch-opoint isearch-barrier (point-max)))
              (isearch-yank-string "Question 0")
              (should isearch-success)
              (should (looking-at "Question 0")))
          (when isearch-mode (isearch-done)))))))

(provide 'lispm-chat-history-test)
;;; lispm-chat-history-test.el ends here
