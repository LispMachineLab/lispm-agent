;;; lispm-session-org-test.el --- First transcript and Org links  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Exercise the first Org visit with a fresh module state regardless of
;; whether previous tests in this Emacs process have already used Org.

;;; Code:

(require 'lispm-test-helpers)

(defun lispm-test--org-session-file (root)
  "Write a closed native session under ROOT and return its filename."
  (let* ((agent (lispm-make-agent 'assistant root))
         (file (lispm-session-create-file agent)))
    (lispm-retire agent)
    file))

(ert-deftest lispm-test-org-cold-chat-defers-only-bundled-links ()
  "User modules and hooks still run before the chat transcript is displayed."
  (lispm-test-env
    (let* ((file (lispm-test--org-session-file project))
           (lispm-interface 'chat)
           (org-modules '(ol-gnus org-id ol-docview ol-eww))
           (org-modules-loaded nil)
           (loads nil)
           (init (symbol-function 'org-load-modules-maybe))
           (hook-count 0)
           (org-mode-hook (cons (lambda () (cl-incf hook-count)) org-mode-hook)))
      (cl-letf (((symbol-function 'org-load-modules-maybe)
                 (lambda (&optional force)
                   (when (or force (not org-modules-loaded))
                     (push org-modules loads))
                   (funcall init force))))
        (let ((buffer (lispm-agent-buffer (lispm-resume-file file))))
          (should (= hook-count 1))
          (should (equal loads '((org-id))))
          (should-not org-modules-loaded)
          (should (equal org-modules '(ol-gnus org-id ol-docview ol-eww)))
          (with-current-buffer buffer
            (lispm-session-refresh-display)
            (lispm-session-refresh-display)
            (should org-modules-loaded)
            (should (org-link-get-parameter "gnus" :follow)))
          (should (equal loads (list org-modules '(org-id)))))))))

(ert-deftest lispm-test-org-cold-chat-leaves-next-org-visit-intact ()
  "Killing a hidden chat leaves ordinary Org initialization ready to run."
  (lispm-test-env
    (let* ((file (lispm-test--org-session-file project))
           (lispm-interface 'chat)
           (org-modules '(ol-docview))
           (org-modules-loaded nil))
      (lispm-retire (lispm-resume-file file))
      (should-not org-modules-loaded)
      (with-temp-buffer (org-mode))
      (should org-modules-loaded)
      (should (org-link-get-parameter "docview" :follow)))))

(ert-deftest lispm-test-org-cold-chat-honors-interface-and-module-state ()
  "Org, opted-out, warmed and custom-only visits retain normal semantics."
  (dolist (settings '((org t nil (ol-gnus))
                      (chat nil nil (ol-gnus))
                      (chat t t (ol-gnus))
                      (chat t nil (org-id))))
    (lispm-test-env
      (pcase-let* ((`(,interface ,defer ,loaded ,modules) settings)
                   (lispm-interface interface)
                   (lispm-session-defer-link-modules defer)
                   (org-modules modules)
                   (org-modules-loaded loaded)
                   (seen nil)
                   (org-mode-hook (cons (lambda () (setq seen org-modules)) org-mode-hook)))
        (lispm-start 'assistant project)
        (should (eq seen modules))
        (should org-modules-loaded)))))

(ert-deftest lispm-test-org-cold-chat-unwinds-after-failed-visit ()
  "An interrupted file visit cannot globally disable optional link support."
  (let ((lispm-interface 'chat)
        (org-modules '(ol-gnus org-id))
        (org-modules-loaded nil))
    (cl-letf (((symbol-function 'find-file-noselect)
               (lambda (&rest _)
                 (should (equal org-modules '(org-id)))
                 (setq org-modules-loaded t)
                 (signal 'file-error '("Interrupted file visit")))))
      (should-error (lispm-resume-file "missing.org") :type 'file-error))
    (should-not org-modules-loaded)
    (should (equal org-modules '(ol-gnus org-id)))))

(provide 'lispm-session-org-test)
;;; lispm-session-org-test.el ends here
