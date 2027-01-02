;;; lispm-chat-layout-test.el --- Chat layout and session controls  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Exercise both display styles without creating frames or opening menus.

;;; Code:

(require 'lispm-test-helpers)

(ert-deftest lispm-test-chat-layout-at-split-window-widths ()
  "Fit the welcome box, editing controls and approval hints across languages."
  (lispm-test-env
    (let* ((agent (lispm-start 'assistant project))
           (chat (lispm-chat agent))
           (long (make-string 124 ?猫)))
      (setf (lispm-agent-model agent) long)
      (with-current-buffer chat
        (dolist (lispm-language '(en zh-Hans zh-Hant fr de ja))
          (dolist (width '(40 59 79 100))
            (dolist (graphic '(nil t))
              (cl-letf (((symbol-function 'lispm-chat-width) (lambda () width))
                        ((symbol-function 'display-graphic-p) (lambda (&rest _) graphic)))
                (let* ((header (lispm-chat-header agent))
                       (lines (split-string header "\n" t))
                       (controls (lispm-chat--editing-line width)))
                  (should (string-prefix-p "╭─" header))
                  (should (string-suffix-p "─╯\n" header))
                  (should (seq-every-p (lambda (s) (= (string-width s) (min 64 width))) lines))
                  (should (= (cl-count ?猫 header) (length long)))
                  (should (<= (string-width controls) width))
                  (should (string-search (if graphic "S-RET" "C-j") controls))
                  (should (string-search long (get-text-property 0 'help-echo controls)))
                  (should (keymapp (get-text-property 0 'keymap controls))))
                (dolist (count '(3 4))
                  (let ((hint (lispm-chat--decision-hint count width)))
                    (should (<= (string-width hint) width))
                    (should (string-search "M-3" hint))
                    (should (string-search "C-c C-y" hint))
                    (should (eq (not (string-search "M-4" hint)) (= count 3)))
                    (should-not (string-search "RET send" hint))))))))))))

(ert-deftest lispm-test-chat-welcome-box-shows-session-context ()
  "Show the original commands, project and effective model settings above the draft."
  (lispm-test-env
    (let* ((agent (lispm-start 'assistant project))
           (chat (lispm-chat agent)))
      (with-current-buffer chat
        (lispm-set-agent-session-effort agent "xhigh")
        (lispm-chat-redraw-now)
        ;; The role can wrap onto the next row of the 64-column box.
        (let* ((box (buffer-substring-no-properties (point-min) lispm-chat-prompt-start))
               (heading (replace-regexp-in-string " *│\n│ +" " " box)))
          (should (string-search "✻ Welcome to LispM!" heading))
          (should (string-search (symbol-name (lispm-agent-name agent)) heading))
          (should (string-search "/help for help, /model and /effort for this session" heading))
          (should (string-search "cwd: " heading))
          (should (string-search "project/" heading))
          (should (string-search "model: test-model via test · effort: high · role: assistant" heading))
          (should-not (string-search "xhigh" heading)))
        (setf (lispm-agent-model agent) "claude-3-5-sonnet")
        (let ((heading (lispm-chat-header agent)))
          (should (string-search "claude-3-5-sonnet via test" heading))
          (should-not (string-search "effort:" heading)))))))

(ert-deftest lispm-test-chat-model-and-effort-preserve-session-draft ()
  "Change settings through the shared picker and retain the exact draft."
  (lispm-test-env
    (let* ((agent (lispm-start 'assistant project))
           (chat (lispm-chat agent))
           (lispm-backends (cons '(another :api anthropic :model "sample-model" :key "test") lispm-backends))
           (lispm-ui-choose-function
            (lambda (choices _current _event _label)
              (list (car (or (assoc '(another . "sample-model") choices)
                             (assoc "high" choices)))))))
      (with-current-buffer chat
        (cl-letf (((symbol-function 'lispm-ui-popup-available-p) #'always))
          (lispm-chat-set-input "a draft")
          (backward-char 3)
          (call-interactively (keymap-lookup lispm-chat-mode-map "C-c m"))
          (should (equal (lispm-agent-model* agent) "sample-model"))
          (should (eq (lispm-backend-name agent) 'another))
          (call-interactively (keymap-lookup lispm-chat-mode-map "C-c e"))
          (should (equal (lispm-agent-session-effort agent) "high"))
          (let ((footer (overlay-get lispm-chat--footer 'after-string)))
            (should (string-search "sample-model" footer))
            (should (string-search "effort: high" footer)))
          (should (equal (lispm-chat--input) "a draft"))
          (should (= (point) (- (point-max) 3)))
          (let ((lispm-ui-choose-function #'ignore))
            (lispm-session-set-model)
            (should (equal (lispm-agent-model* agent) "sample-model")))
          (lispm-chat-set-input ""))))))

(ert-deftest lispm-test-chat-empty-model-picker-offers-setup ()
  "Offer model setup on demand when no backend is configured."
  (lispm-test-env
    (with-current-buffer (lispm-chat (lispm-start 'assistant project))
      (let ((opened 0))
        (cl-letf (((symbol-function 'lispm-model-choices) #'ignore)
                  ((symbol-function 'lispm-setup-model) (lambda () (cl-incf opened))))
          (let ((lispm-backend nil) (lispm-backends nil))
            (setf (lispm-agent-backend lispm-chat-agent) nil)
            (lispm-chat--refresh-footer)
            (should (string-search "no model backend" (lispm-chat-header lispm-chat-agent)))
            (should (string-search "Set up a model" (overlay-get lispm-chat--footer 'after-string)))
            (should (= opened 0))
            (lispm-session-set-model)
            (should (= opened 1))))))))

(ert-deftest lispm-test-chat-edit-near-top-of-long-draft ()
  "Do not follow the tail while the user edits the first row of a long draft."
  (lispm-test-env
    (let ((agent (lispm-start 'assistant project)))
      (save-window-excursion
        (switch-to-buffer (lispm-chat agent))
        (lispm-chat-set-input (apply #'concat (make-list 100 "draft\n")))
        (goto-char (+ lispm-chat-input-start 2))
        (set-window-start nil (point-min))
        (cl-letf (((symbol-function 'lispm-chat-follow)
                   (lambda (&rest _) (ert-fail "Attempt to follow the draft tail"))))
          (lispm--live-begin agent)
          (lispm--live-insert agent 'text "A new reply.")
          (lispm-chat-redraw (current-buffer)))
        (should (= (point) (+ lispm-chat-input-start 2)))
        (lispm-chat-set-input "")))))

(ert-deftest lispm-test-chat-wrapped-approval-requires-full-choice ()
  "A wrapped grant must show its scope before a direct shortcut can answer."
  (lispm-test-env
    (let* ((agent (lispm-start 'assistant project))
           (chat (lispm-chat agent))
           (dir (concat "/example/" (make-string 100 ?a) "/"))
           (call (list :name "write_file" :status 'ask :input '((path . "a.txt")))))
      (puthash "test-write" call (lispm-agent-pending agent))
      (save-window-excursion
        (switch-to-buffer chat)
        (cl-letf (((symbol-function 'lispm-chat-width) (lambda () 40))
                  ((symbol-function 'lispm-call-directory-allowance) (lambda (&rest _) dir))
                  ((symbol-function 'lispm-allow-directory)
                   (lambda (&rest _) (ert-fail "Executed a partly hidden choice"))))
          (lispm-chat-redraw-now)
          (let ((start (lispm-chat--answer-position 4)))
            (should start)
            (cl-letf (((symbol-function 'pos-visible-in-window-p)
                       (lambda (pos &rest _) (< pos (+ start 40)))))
              (should-not (lispm-chat-answer-visible-p 4))
              (should-error (lispm-chat-answer 4) :type 'user-error))
            (cl-letf (((symbol-function 'pos-visible-in-window-p) #'always))
              (should (lispm-chat-answer-visible-p 4)))))))))

(provide 'lispm-chat-layout-test)
;;; lispm-chat-layout-test.el ends here
