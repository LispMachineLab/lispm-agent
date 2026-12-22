;;; lispm-request-context-test.el --- Request origin tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Exercise request-owned origins through the scripted runtime and durable inbox.

;;; Code:

(require 'lispm-test)

(ert-deftest lispm-request-context-test-queued-bar-inputs-own-their-source ()
  "Queued inputs retain their source and each turn captures context once."
  (lispm-test-with-bar
    (let* ((agent (lispm-system-agent))
           (lispm-bar-entrypoint nil)
           (captures nil)
           (lispm-request-context-functions
            (list (lambda (current)
                    (let ((source (lispm-request-source current)))
                      (push source captures)
                      (format "Source: %s" source))))))
      (setq lispm-test--scripts '((lispm hang hang hang)))
      (lispm-tell agent "Busy")
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'requesting))))
      (let ((lispm-bar-entrypoint 'surface-a)) (lispm-bar-ask "A"))
      (let ((lispm-bar-entrypoint 'surface-b)) (lispm-bar-ask "B"))
      (should (equal (mapcar (lambda (entry) (plist-get entry :source))
                            (lispm-agent-inbox agent))
                     '(surface-a surface-b)))
      (lispm--on-message agent (lispm-test--msg "end_turn" (lispm-test--text "Finished busy turn.")))
      (should (lispm-test--wait (lambda () (eq (lispm-request-source agent) 'surface-a))))
      (should (equal (car lispm-bar-asked) "B"))
      (should (string-search "Source: surface-a" (format "%S" (car lispm-test--requests))))
      (let ((context (lispm--request-context agent)))
        (setq lispm-bar-entrypoint 'unrelated-surface)
        (should (equal context (lispm--request-context agent)))
        (should (equal captures '(surface-a nil))))
      (lispm--on-message agent (lispm-test--msg "end_turn" (lispm-test--text "A done.")))
      (should (lispm-test--wait (lambda () (eq (lispm-request-source agent) 'surface-b))))
      (should (string-search "Source: surface-b" (format "%S" (car lispm-test--requests))))
      (should (equal captures '(surface-b surface-a nil))))))

(ert-deftest lispm-request-context-test-source-outlives-emacs ()
  "The sources of running and queued inputs survive session recovery."
  (lispm-test-env
    (let* ((agent (lispm-defagent worker :root project))
           (file (buffer-file-name (lispm-session-buffer agent)))
           (lispm-compact-save-memory nil))
      (setq lispm-test--scripts '((worker hang hang)))
      (lispm-tell agent "A" :source 'surface-a)
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'requesting))))
      (lispm-tell agent "B" :source 'surface-b)
      (setf (lispm-agent-compacting agent) t)
      (lispm--continue agent "Continue request A." t)
      (should-not (equal file (buffer-file-name (lispm-agent-buffer agent))))
      (setq file (buffer-file-name (lispm-agent-buffer agent)))
      (should (eq (lispm-request-source agent) 'surface-a))
      (lispm-test--crash-all)
      (setq lispm-test--scripts '((worker hang)))
      (let ((revived (lispm-resume-file file)))
        (should (eq (lispm-request-source revived) 'surface-a))
        (should (equal (mapcar (lambda (entry) (plist-get entry :source))
                              (lispm-agent-inbox revived))
                       '(surface-b)))
        (lispm-choose-restart-named revived 'continue)
        (should (lispm-test--wait (lambda () (eq (lispm-agent-state revived) 'requesting))))
        (should (eq (lispm-request-source revived) 'surface-a))))))

(ert-deftest lispm-request-context-test-coalescing-replaces-source-with-text ()
  "Event coalescing updates origin together with text, including nil."
  (lispm-test-env
    (let ((agent (lispm-defagent worker :root project)))
      (lispm-tell agent "A" :from "sender-a" :event "refresh" :source 'surface-a)
      (lispm-tell agent "B" :from "sender-b" :event "refresh" :source 'surface-b)
      (should (= (length (lispm-agent-inbox agent)) 1))
      (should (eq (plist-get (car (lispm-agent-inbox agent)) :source) 'surface-b))
      (lispm-tell agent "C" :event "refresh")
      (let ((saved (car (car (lispm-inbox-take agent)))))
        (should (equal (plist-get saved :text) "C"))
        (should (equal (plist-get saved :from) "sender-a"))
        (should (equal (plist-get saved :event) "refresh"))
        (should-not (plist-get saved :source)))
      (lispm-tell agent "First delivery" :id "stable" :source 'surface-a)
      (lispm-tell agent "Replay" :id "stable" :source 'surface-b)
      (let ((stable (cadr (lispm-agent-inbox agent))))
        (should (equal (plist-get stable :text) "First delivery"))
        (should (eq (plist-get stable :source) 'surface-a))))))

(ert-deftest lispm-request-context-test-suspended-request-retains-origin ()
  "A durable suspended request keeps its origin when its answer resumes it."
  (lispm-test-env
    (let ((agent (lispm-defagent worker :root project)))
      (lispm-session-buffer agent)
      (setf (lispm-agent-suspended agent)
            '((:id "original" :text "Ask helper" :source surface-a
               :awaiting (["reply-id" :null]))))
      (lispm-inbox-save agent)
      (setf (lispm-agent-suspended agent) nil)
      (lispm-inbox-take agent)
      (should (eq (plist-get (car (lispm-agent-suspended agent)) :source) 'surface-a))
      (setq lispm-test--scripts '((worker hang)))
      (lispm-tell agent "Helper answer" :answer-to "reply-id" :source 'helper)
      (should (lispm-test--wait (lambda () (eq (lispm-agent-state agent) 'requesting))))
      (should (eq (lispm-request-source agent) 'surface-a))
      (should-not (lispm-agent-suspended agent)))))

(ert-deftest lispm-request-context-test-model-setup-keeps-bar-origin ()
  "A pending Bar input cannot inherit a later host's entrypoint."
  (lispm-test-with-bar
    (let ((lispm-bar-entrypoint 'another-host)
          (lispm-bar-waiting '("Shown text" . "Pending request")))
      (lispm-bar-model-ready)
      (should (eq lispm-bar-entrypoint 'another-host))
      (should-not lispm-bar-waiting)
      (should (eq (plist-get (car (lispm-agent-inbox (lispm-system-agent))) :source) 'bar)))))

(ert-deftest lispm-request-context-test-rejects-nonsymbol-source ()
  "Invalid origin metadata is rejected before creating a session or input."
  (lispm-test-env
    (let ((agent (lispm-defagent worker :root project)))
      (should-error (lispm-tell agent "Invalid" :source '(:surface host))
                    :type 'wrong-type-argument)
      (should-not (lispm-agent-buffer agent))
      (should-not (lispm-agent-inbox agent)))))

(provide 'lispm-request-context-test)
;;; lispm-request-context-test.el ends here
