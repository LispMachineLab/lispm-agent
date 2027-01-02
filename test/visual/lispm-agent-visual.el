;;; lispm-agent-visual.el --- Graphical chat checks under Xvfb  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; Run in the private display from make test-visual.  Desktop supplies
;; the key driver, PNG capture, pixel checks and ERT report.  Load just
;; the Agent chat stack, without a model client or user configuration.

;;; Code:

(require 'ert)
(require 'lispm-core)
(require 'lispm-session)
(require 'lispm-chat)
(require 'lispm-chat-view)
(require 'lispm-chat-approval)
(require 'lispm-conditions)
(require 'lispm-desktop-automation-input)
(require 'lispm-desktop-visual)
(require 'lispm-ui-look-presets)

(defun lispm-agent-visual--open (role)
  "Show an isolated conversation for ROLE in the test frame."
  (let ((project (expand-file-name "~/project/")))
    (make-directory project t)
    (lispm-register-role role :effort "high")
    (switch-to-buffer (lispm-chat (lispm-start role project)))
    (setq-local mode-line-format nil cursor-type nil)
    (lispm-chat-redraw-now)
    (lispm-desktop-visual-wait-for-text "λ >>")))

(defun lispm-agent-visual--row (text)
  "Find the visible row containing TEXT in frame pixels."
  (let* ((hit (lispm-desktop-visual-wait-for-text text))
         (window (posn-window hit))
         (edges (window-inside-pixel-edges window)))
    (list (car edges) (+ (cadr edges) (cdr (posn-x-y hit)))
          (- (nth 2 edges) (car edges)) (frame-char-height))))

(ert-deftest lispm-agent-visual-welcome ()
  "Check the welcome frame and the distinct effects of typing and changing effort."
  :tags '(lispm-visual)
  (let ((lispm-sandbox-level 'high))
    (lispm-agent-visual--open 'assistant)
    (let* ((ready (lispm-desktop-visual-capture "welcome"))
           (top (lispm-agent-visual--row "╭─"))
           (bottom (lispm-agent-visual--row "─╯"))
           (prompt (lispm-agent-visual--row "λ >>"))
           (settings (lispm-agent-visual--row "effort: high"))
           (box (list (car top) (cadr top) (nth 2 top)
                      (- (+ (cadr bottom) (nth 3 bottom)) (cadr top)))))
      (should (< (cadr top) (cadr settings) (cadr bottom) (cadr prompt)))
      (dolist (text '("Welcome to LispM!" "assistant@project" "/help for help"
                      "/model and /effort" "cwd: ~/project/" "model: mini via demo"
                      "role: assistant" "sandbox: High (/sandbox to change)"))
        (lispm-desktop-visual-wait-for-text text))
      (lispm-desktop-automation-type "Draft 3")
      (lispm-desktop-visual-wait-for-text "Draft 3")
      (let ((typed (lispm-desktop-visual-capture "draft")))
        (lispm-desktop-visual-compare ready typed :region box)
        (lispm-desktop-visual-compare ready typed :region prompt :min 16 :max nil)
        (lispm-use-effort lispm-chat-agent "low")
        (lispm-desktop-visual-wait-for-text "effort: low")
        (let ((changed (lispm-desktop-visual-capture "effort")))
          (lispm-desktop-visual-compare typed changed :region settings :min 16 :max nil)
          (lispm-desktop-visual-compare typed changed :region prompt)
          (lispm-desktop-visual-wait-for-text "Draft 3"))))))

(ert-deftest lispm-agent-visual-approval ()
  "Check that selection paints one row and leaves the request unanswered."
  :tags '(lispm-visual)
  (lispm-agent-visual--open 'reviewer)
  (let ((pending (lispm-agent-pending lispm-chat-agent)))
    (puthash "preview" (list :name "run_shell" :status 'ask
                             :input '((command . "echo preview"))) pending)
    (lispm-chat-redraw-now)
    (let* ((row (lispm-agent-visual--row "1. Yes"))
           (deny (lispm-agent-visual--row "3. No"))
           (waiting (lispm-desktop-visual-capture "waiting")))
      (should-not (lispm-desktop-automation-text-positions "❯"))
      (lispm-desktop-automation-key "<down>")
      (lispm-desktop-visual-wait-for-text "❯ 1. Yes")
      (let ((selected (lispm-desktop-visual-capture "selected")))
        (lispm-desktop-visual-compare waiting selected :region row :min 8 :max nil)
        (lispm-desktop-visual-compare waiting selected :region deny)
        (should (eq 'ask (plist-get (gethash "preview" pending) :status)))))))

(defun lispm-agent-visual-main ()
  "Run the graphical checks only in the launcher's disposable process."
  (let ((output (getenv "LISPM_VISUAL_RUN"))
        (baseline (getenv "LISPM_VISUAL_REFERENCE")))
    (unless (and output (featurep 'lispm-desktop-visual-profile)
                 (eq window-system 'x) (fboundp 'x-export-frames))
      (error "Use make test-visual with graphical X11 Emacs and Cairo"))
    (lispm-ui-look-apply 'platinum)
    (let ((lispm-desktop-language 'en) (lispm-language 'en)
          (lispm-backend 'demo) (lispm-backends '((demo :api anthropic :model "mini")))
          (lispm-api-function (lambda (&rest _) (ert-fail "Unexpected model call")))
          (lispm-git nil) (lispm-merkle-auto-snapshot nil)
          (echo-keystrokes 0) (inhibit-message t))
      (kill-emacs (if (lispm-desktop-visual-run output baseline) 0 1)))))

(provide 'lispm-agent-visual)
;;; lispm-agent-visual.el ends here
