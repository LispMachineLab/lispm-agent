;;; lispm-transcript-resume-test.el --- Session restore and display tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Restore from real Org files and check the amount of work on the
;; synchronous path without relying on machine-dependent timings.

;;; Code:

(require 'lispm-test-helpers)
(require 'lispm-transcript-resume)

(ert-deftest lispm-transcript-resume-ordinary-file ()
  "Visit a finished history once without decoding it for skills or calls."
  (lispm-test-env
    (let* ((default-directory project)
           (agent (lispm-start))
           (scan (symbol-function 'lispm-transcript-resume--scan))
           (count 0))
      (with-current-buffer (lispm-agent-buffer agent)
        (goto-char (point-max))
        (dotimes (_ 100)
          (insert "Request\n* Assistant\n** Reply\nResponse\n* User\n")))
      (let ((file (lispm-test--crash agent)))
        (cl-letf (((symbol-function 'lispm-transcript-resume--scan)
                   (lambda () (cl-incf count) (funcall scan)))
                  ((symbol-function 'lispm-transcript-parse)
                   (lambda () (ert-fail "Decoded a completed session")))
                  ((symbol-function 'lispm-transcript-parts)
                   (lambda (_) (ert-fail "Decoded unrelated skill inputs")))
                  ((symbol-function 'lispm-session-refresh-merkle-badges)
                   (lambda () (ert-fail "Decorated a hidden transcript"))))
          (let ((restored (lispm-resume-file file)))
            (should (eq 'idle (lispm-agent-state restored)))
            (should (= count 1))
            (with-current-buffer (lispm-agent-buffer restored)
              (should-not lispm-session--display-ready)
              (should-not lispm-session--merkle-overlays))))))))

(ert-deftest lispm-transcript-resume-index-scope ()
  "Reuse one scan across hooks, preserving narrowing and invalidating on edits."
  (with-temp-buffer
    (let ((scan (symbol-function 'lispm-transcript-resume--scan))
          (count 0))
      (cl-letf (((symbol-function 'lispm-transcript-resume--scan)
                 (lambda () (cl-incf count) (funcall scan))))
        (insert "* User\nAsk\n* Assistant\n** DONE read_file\n")
        (should-not (lispm-transcript-resume-pending-p))
        (should-not (lispm-transcript-resume-skills-p))
        (should (= count 1))
        (insert "  :TOOL:\twrite_skill \t\n**   APPROVED  write_file\n* User\n")
        (save-restriction
          (narrow-to-region (1- (point-max)) (point-max))
          (goto-char (point-min))
          (string-match "A" "ABC")
          (let ((saved (match-data)))
            (should (lispm-transcript-resume-skills-p))
            (should (equal saved (match-data))))
          (should (lispm-transcript-resume-pending-p))
          (should (= (point) (1- (point-max)) (point-min))))
        (should (= count 2))
        (erase-buffer)
        (should-not (lispm-transcript-resume-pending-p))
        (should-not (lispm-transcript-resume-skills-p))
        (should (= count 3))
        (insert "* WAITING Condition: Paused\n* User\n")
        (with-restriction (1- (point-max)) (point-max) :label 'hidden-history
          (should-not (lispm-transcript-resume-pending-p)))
        (should (lispm-transcript-resume-pending-p))))))

(ert-deftest lispm-transcript-resume-skill-evidence ()
  "Require a real, successful skill call in a non-ignored assistant section."
  (with-temp-buffer
    (insert "* User\n:TOOL: skill\n")
    (should-not (lispm-skills--loaded))
    (dolist (case '(("skill" "read" "DONE" "") ("write_skill" "save" "DONE" "")
                    ("skill" "ignored" "DONE" " :ignore:") ("skill" "failed" "FAILED" "")))
      (pcase-let ((`(,tool ,name ,state ,tags) case))
        (insert "* Assistant" tags "\n"
                (lispm-transcript--tool-use
                 (lispm-test--tool name tool `((name . ,name))) state)
                (lispm-transcript-result (format "Skill %s loaded" name) nil))))
    (should (equal (lispm-skills--loaded) '("read" "save")))))

(ert-deftest lispm-transcript-resume-pending-evidence ()
  "Recover pending tools and restart headings even without an inbox file."
  (lispm-test-env
    (let* ((default-directory project)
           (agent (lispm-start))
           restored-calls restored-condition)
      (with-current-buffer (lispm-agent-buffer agent)
        (goto-char (point-max))
        (insert "Question\n* Assistant\n")
        (cl-letf (((symbol-function 'lispm--resume-turn)
                   (lambda (_agent entry calls condition)
                     (should-not entry)
                     (setq restored-calls calls restored-condition condition))))
          (dolist (state '("WAITING" "APPROVED" "RUNNING"))
            (let ((start (point)))
              (insert (lispm-transcript--tool-use
                       (lispm-test--tool "id" "read_file" '((path . "example"))) state))
              (lispm--resume-calls agent)
              (should (equal (plist-get (car restored-calls) :state) state))
              (delete-region start (point))))
          (insert (lispm-transcript-condition "Interrupted" "c1" 'interrupted
                                              '(retry abort) "No response" t))
          (lispm--resume-calls agent)
          (should-not restored-calls)
          (should (equal (plist-get restored-condition :restarts) '(retry abort))))))))

(ert-deftest lispm-transcript-resume-parser-spacing ()
  "A spelling accepted by the parser must also pass the resume filter."
  (with-temp-buffer
    (dolist (space '(" " "  " "   " "\t" " \t" "\t "))
      (dolist (separator '(" " "  " "\t" " \t"))
        (erase-buffer)
        (insert "* Assistant\n**" space "APPROVED" separator "read_file\n"
                ":PROPERTIES:\n:TOOL_ID: example\n:TOOL: read_file\n:END:\n")
        (when (plist-get (lispm-transcript-parse) :pending)
          (should (lispm-transcript-resume-pending-p)))
        (erase-buffer)
        (insert "*" space "WAITING" separator "Condition: Paused\n")
        (when (plist-get (lispm-transcript-parse) :condition)
          (should (lispm-transcript-resume-pending-p))))
      (dolist (tool '("skill" "write_skill"))
        (erase-buffer)
        (insert "* Assistant\n** DONE previous title\n"
                ":PROPERTIES:\n:TOOL_ID: example\n"
                space ":TOOL:" space tool space "\n:END:\n"
                "#+begin_src json\n{\"name\":\"example\"}\n#+end_src\n")
        (should (equal (lispm-skills--loaded) '("example")))))))

(ert-deftest lispm-transcript-resume-running-and-queued ()
  "Recover a queued request and finish an outstanding reply without TODOs."
  (lispm-test-env
    (let* ((default-directory project)
           (agent (lispm-start))
           (timer (symbol-function 'run-at-time))
           (queued '(:id "next" :text "Queued"))
           reply drain)
      (with-current-buffer (lispm-agent-buffer agent)
        (goto-char (point-max))
        (insert "Question\n* Assistant\n** Reply\nAnswer\n* User\n")
        (should-not (lispm-transcript-resume-pending-p))
        (cl-letf (((symbol-function 'lispm-inbox-take)
                   (lambda (_)
                     (cons (list queued)
                           (list :id "current" :callback (lambda (s) (setq reply s))))))
                  ((symbol-function 'run-at-time)
                   (lambda (time repeat fn &rest args)
                     (if (eq fn #'lispm-turns-drain-inbox)
                         (setq drain (car args))
                       (apply timer time repeat fn args)))))
          (lispm--resume-calls agent)
          (should (equal reply "Answer"))
          (should (equal (lispm-agent-inbox agent) (list queued)))
          (should (eq drain agent)))))))

(ert-deftest lispm-transcript-resume-visible-badges ()
  "Hidden saves defer badges until an ordinary Org window displays the file."
  (lispm-test-env
    (save-window-excursion
      (let* ((default-directory project)
             (agent (lispm-start))
             (buffer (lispm-agent-buffer agent))
             (window (selected-window))
             (other (window-buffer window)))
        (with-current-buffer buffer
          (goto-char (point-max))
          (insert "* Assistant\n:PROPERTIES:\n:TREE: 12345678abcdef\n:END:\n** Reply\nText\n")
          (save-buffer)
          (should (memq #'lispm-session-refresh-visible-badges window-buffer-change-functions))
          (lispm-session-refresh-visible-badges window)
          (should-not lispm-session--merkle-overlays)
          (set-window-buffer window buffer)
          (lispm-session-refresh-visible-badges window)
          (should lispm-session--display-ready)
          (should (= 1 (length lispm-session--merkle-overlays)))
          (let ((badge (car lispm-session--merkle-overlays)))
            (should (string-match-p "12345678" (overlay-get badge 'after-string)))
            (lispm-session-refresh-display)
            (should (eq badge (car lispm-session--merkle-overlays)))
            (set-window-buffer window other)
            (goto-char (point-min))
            (search-forward "12345678")
            (replace-match "abcdef12")
            (save-buffer)
            (should (eq badge (car lispm-session--merkle-overlays)))
            (set-window-buffer window buffer)
            (lispm-session-refresh-visible-badges window)
            (should-not (overlay-buffer badge))
            (should (string-match-p "abcdef12"
                                    (overlay-get (car lispm-session--merkle-overlays)
                                                 'after-string))))
          (lispm-session-mode -1)
          (should-not lispm-session--merkle-overlays)
          (should-not (memq #'lispm-session-refresh-visible-badges window-buffer-change-functions))
          (should-not (memq #'lispm-session-refresh-visible-badges after-save-hook)))))))

(provide 'lispm-transcript-resume-test)
;;; lispm-transcript-resume-test.el ends here
