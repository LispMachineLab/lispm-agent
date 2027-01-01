;;; lispm-chat-jump-test.el --- Tests for chat scroll lock and floating jump pill  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Regression tests for upward scroll stability, pixel vscroll preservation,
;; floating child-frame jump pill lifecycle, and non-GUI status line caching.

;;; Code:

(require 'lispm-test-helpers)

(ert-deftest lispm-test-chat-status-preserves-host-header ()
  "Status installation never overwrites a host header or GUI header."
  (with-temp-buffer
    (setq-local header-line-format '(:eval (host-full-width-tabs)))
    (let ((header header-line-format))
      (lispm-chat-jump-install-status-line)
      (should (eq header header-line-format))))
  (with-temp-buffer
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t)))
      (lispm-chat-jump-install-status-line)
      (should-not header-line-format)))
  (with-temp-buffer
    (let ((lispm-office-enabled nil))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) nil)))
        (lispm-chat-jump-install-status-line)
        (should (equal header-line-format '((:eval (lispm-chat-jump-status-line))))))))
  (with-temp-buffer
    (let ((lispm-office-enabled t)
          (lispm-office-show-tabs t))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) nil)))
        (lispm-chat-jump-install-status-line)
        (should-not header-line-format)))))

(ert-deftest lispm-test-chat-status-redisplay-only-reads-cache ()
  "Header redisplay reads only cached text and never invalidates other frames."
  (with-temp-buffer
    (setq major-mode 'lispm-chat-mode)
    (let ((lispm-office-enabled nil))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) nil)))
        (lispm-chat-jump-install-status-line)
      (save-window-excursion
        (switch-to-buffer (current-buffer))
        (let ((updates 0))
          (cl-letf (((symbol-function 'lispm-chat-window-scrolled-up-p) (lambda (_) t))
                    ((symbol-function 'force-mode-line-update)
                     (lambda (&optional all)
                       (should-not all)
                       (setq updates (1+ updates)))))
            (lispm-chat-jump-refresh)
            (lispm-chat-jump-refresh)
            (should (= updates 1)))
          (cl-letf (((symbol-function 'lispm-chat-window-scrolled-up-p)
                     (lambda (_) (ert-fail "Visibility work during redisplay"))))
            (dotimes (_ 100)
              (should (string-match-p "Jump to bottom" (lispm-chat-jump-status-line)))))))))))

(ert-deftest lispm-test-chat-status-row-never-inserts-content ()
  "Refreshing the jump button never mutates buffer text, overlays, or viewport."
  (with-temp-buffer
    (lispm-chat-mode)
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (let ((text (buffer-string))
            (header header-line-format)
            (height (window-body-height))
            (start (window-start)))
        (cl-letf (((symbol-function 'lispm-chat-window-scrolled-up-p) (lambda (_) t)))
          (lispm-chat-jump-refresh)
          (should (string-match-p "Jump to bottom" (lispm-chat-jump-status-line)))
          (setq lispm-chat-unseen-output t)
          (lispm-chat-jump-refresh)
          (should (string-match-p "New output" (lispm-chat-jump-status-line))))
        (cl-letf (((symbol-function 'lispm-chat-window-scrolled-up-p) (lambda (_) nil)))
          (lispm-chat-jump-refresh)
          (should (equal (lispm-chat-jump-status-line) " ")))
        (should (eq header header-line-format))
        (should (= height (window-body-height)))
        (should (= start (window-start)))
        (should (equal text (buffer-string)))
        (should-not lispm-chat--jump-overlays)))))

(ert-deftest lispm-test-chat-reading-restores-pixel-offset ()
  "Reading restoration must retain the partial first-line pixel offset."
  (with-temp-buffer
    (insert "History\nPrompt\n")
    (setq-local lispm-chat-prompt-start (copy-marker (point-max)))
    (setq-local lispm-chat-input-start (copy-marker (point-max)))
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (goto-char (point-min))
      (let ((pixels 7))
        (cl-letf (((symbol-function 'lispm-chat-window-scrolled-up-p) (lambda (_) t))
                  ((symbol-function 'window-vscroll) (lambda (&rest _) pixels))
                  ((symbol-function 'set-window-vscroll)
                   (lambda (_win value &optional _pixelwise) (setq pixels value))))
          (let ((state (lispm-chat--window-state (selected-window))))
            (setq pixels 0)
            (lispm-chat--restore-window state nil)
            (should (= pixels 7))))))))

(ert-deftest lispm-test-chat-jump-refresh-cancels-pending-timer ()
  "A synchronous refresh must cancel the queued idle refresh it supersedes."
  (with-temp-buffer
    (let* ((pending (run-with-idle-timer 600 nil #'ignore))
           (lispm-chat--jump-timer pending))
      (unwind-protect
          (progn
            (lispm-chat-jump-refresh)
            (should-not lispm-chat--jump-timer)
            (should-not (memq pending timer-idle-list)))
        (cancel-timer pending)))))

(ert-deftest lispm-test-chat-scrolled-draft-does-not-follow-output ()
  "Scrolling away from a draft stays pinned and keeps point inside visible history."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent)))
      (save-window-excursion
        (switch-to-buffer chat)
        (with-current-buffer (lispm-agent-buffer agent)
          (goto-char (point-max))
          (insert (lispm-transcript-section
                   "User" (apply #'concat (make-list 100 "Read this.\n")))))
        (lispm-chat-redraw chat)
        ;; Wheel/scroll-bar scrolling can leave point in the off-screen draft.
        (goto-char (point-max))
        (set-window-start nil (point-min))
        (let ((start (window-start)))
          (should (lispm-chat-window-scrolled-up-p (selected-window)))
          (should (eq (cadr (lispm-chat--window-state (selected-window))) 'reading))
          (lispm--live-begin agent)
          (lispm--live-insert agent 'text "An incoming update.")
          (lispm-chat-redraw chat)
          (should (= (window-start) start))
          (should (= (window-point (selected-window)) start))
          (should lispm-chat-unseen-output))))))

(ert-deftest lispm-test-chat-long-drafts-hold-viewport-during-streaming ()
  "A prompt above the viewport means editing, including inside a wrapped line."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent))
           (transient-mark-mode t))
      (save-window-excursion
        (switch-to-buffer chat)
        (lispm--live-begin agent)
        (lispm--live-insert agent 'text "Start")
        (lispm-chat-redraw chat)
        (dolist (draft (list (make-string 4000 ?草)
                             (apply #'concat (make-list 100 "draft\n"))))
          (lispm-chat-set-input draft)
          (goto-char (- (point-max) 12))
          (push-mark (- (point-max) 6) t t)
          (set-window-start nil (- (point-max) 60))
          (let ((noninteractive nil))
            ;; Exercise the interactive visibility branch without a display.
            (cl-letf (((symbol-function 'pos-visible-in-window-p) #'ignore))
              (should-not (lispm-chat-window-scrolled-up-p (selected-window)))))
          (cl-letf (((symbol-function 'lispm-chat-follow)
                     (lambda (&rest _) (ert-fail "Recentered a long draft"))))
            (lispm--live-insert agent 'text " Additional text.")
            (lispm-chat-redraw chat))
          (should (= (point) (- (point-max) 12)))
          (should (= (mark) (- (point-max) 6)))
          (should (= (window-start) (- (point-max) 60)))
          (should (equal draft (lispm-chat--input)))
          (should-not lispm-chat-unseen-output)
          (should (equal (lispm-chat-jump-status-line) " "))
          (deactivate-mark))
        (lispm-chat-set-input "")))))

(ert-deftest lispm-test-chat-toggle-holds-title-and-never-reports-new-output ()
  "Keep the result under point on both TABs, even after reading deep inside."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent))
           (result (mapconcat (lambda (n) (format "%6d\tresult-%d" n n))
                              (number-sequence 1 100) "\n"))
           (items (list (list :kind 'tool :key "read-1" :name "read_file"
                              :input '((path . "sample.txt")) :state "DONE" :result result))))
      (save-window-excursion
        (switch-to-buffer chat)
        (cl-letf (((symbol-function 'lispm-chat--items) (lambda (_) items)))
          (lispm-chat-redraw chat)
          (lispm-chat-set-input "keep draft")
          (goto-char (point-min))
          (search-forward "sample.txt")
          (set-window-start nil (point-min))
          (should-not (lispm-chat-window-scrolled-up-p (selected-window)))
          (let ((pos (point)) (start (window-start)))
            (lispm-chat-toggle)
            (should (= pos (point)))
            (should (= start (window-start)))
            (should (equal "read-1" (get-text-property (point) 'lispm-chat-key)))
            (should (string-search "result-100" (buffer-string)))
            (should-not lispm-chat-unseen-output)
            (lispm-chat-toggle)
            (should (= pos (point)))
            (should-not (string-search "result-100" (buffer-string)))
            (should-not lispm-chat-unseen-output))
          (lispm-chat-toggle)
          (search-forward "result-90")
          (set-window-start nil (line-beginning-position -4))
          (lispm-chat-toggle)
          (should (equal "read-1" (get-text-property (point) 'lispm-chat-key)))
          (should (string-search "sample.txt" (buffer-substring-no-properties
                                                (line-beginning-position) (line-end-position))))
          (should-not lispm-chat-unseen-output)
          (should (equal (lispm-chat--input) "keep draft"))
          (lispm-chat-set-input ""))))))

(ert-deftest lispm-test-chat-forming-group-keeps-the-result-being-read ()
  "Completing a third tool must preserve a reader's viewport and selection."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent))
           (transient-mark-mode t)
           (state "RUNNING")
           (result (mapconcat (lambda (n) (format "%6d\tresult-%d" n n))
                              (number-sequence 1 100) "\n")))
      (save-window-excursion
        (switch-to-buffer chat)
        (cl-letf (((symbol-function 'lispm-chat--section-items)
                   (lambda (_beg _end)
                     (list '(:kind tool :name "run_shell" :key "first" :state "DONE")
                           (list :kind 'tool :name "read_file" :key "second" :state "DONE"
                                 :input '((path . "sample.txt")) :result result)
                           (list :kind 'tool :name "run_shell" :key "third" :state state)))))
          (setq lispm-chat-parsed nil)
          (lispm-chat-redraw chat)
          (goto-char (point-min))
          (search-forward "sample.txt")
          (lispm-chat-toggle)
          (search-forward "result-90")
          (push-mark (- (point) (length "result-90")) t t)
          (set-window-start nil (line-beginning-position -4))
          (let ((offset (- (point) (window-start))))
            (setq state "DONE" lispm-chat-parsed nil)
            (lispm-chat-redraw chat)
            (should (string-search "3 tools completed" (buffer-string)))
            (should (equal (get-text-property (point) 'lispm-chat-key) "second"))
            (should (equal (buffer-substring-no-properties (region-beginning) (region-end))
                           "result-90"))
            (should (= offset (- (point) (window-start)))))
          ;; Explicitly folding the group must win over its expanded child.
          (deactivate-mark)
          (goto-char (point-min))
          (search-forward "3 tools completed")
          (lispm-chat-toggle)
          (setq lispm-chat-parsed nil)
          (lispm-chat-redraw chat)
          (should-not (string-search "sample.txt" (buffer-string))))))))

(ert-deftest lispm-test-chat-history-anchor-tracks-shifted-group ()
  "A recreated group with an equal key keeps its row even if earlier text grew."
  (with-temp-buffer
    (insert "before\n" (propertize "Tools\nSecond row\n" 'lispm-chat-key (cons 'tools "first")))
    (search-backward "row")
    (let ((anchor (lispm-chat-history-anchor (point))))
      (erase-buffer)
      (insert "more lines\nthan before\n"
              (propertize "New heading\nSecond row\n" 'lispm-chat-key (cons 'tools "first")))
      (let ((pos (lispm-chat-history-position anchor (point-max))))
        (should (= (point) (point-max)))
        (should (= pos (search-backward "row")))))))

(ert-deftest lispm-test-chat-answer-anchor-follows-only-the-shown-request ()
  "Track a moving choice but never jump to another request's same number."
  (with-temp-buffer
    (let* ((token (make-symbol "request"))
           (choices (lambda (id)
                      (dolist (number '(1 2 3))
                        (insert "│ " (propertize (format "Choice %d" number)
                                                'lispm-chat-request id
                                                'lispm-chat-answer number)
                                " │\n")))))
      (funcall choices token)
      (search-backward "Choice 3")
      (let ((anchor (lispm-chat-history-anchor (point))))
        (erase-buffer)
        (insert "One new line.\n")
        (funcall choices token)
        (should (= (lispm-chat-history-position anchor (point-max))
                   (search-backward "Choice 3")))
        (erase-buffer)
        (funcall choices (make-symbol "request"))
        (let ((pos (lispm-chat-history-position anchor (point-max))))
          (should-not (get-text-property pos 'lispm-chat-answer)))))))

(ert-deftest lispm-test-chat-reading-pauses-before-prompt-leaves-viewport ()
  "Preserve a reader's point, reporting only changes that scroll out of view."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent)))
      (save-window-excursion
        (switch-to-buffer chat)
        (lispm--live-begin agent)
        (lispm--live-insert agent 'text "Opening sentence.")
        (lispm-chat-redraw chat)
        (goto-char (point-min))
        (search-forward "Opening")
        (set-window-start nil (point-min))
        (let ((pos (point)))
          (lispm--live-insert agent 'text " More.")
          (lispm-chat-redraw chat)
          (should (= pos (point)))
          (should-not lispm-chat-unseen-output)
          (lispm--live-insert agent 'text (apply #'concat (make-list 100 "More text.\n")))
          (lispm-chat-redraw chat)
          (should (= pos (point)))
          (should (= (window-start) (point-min)))
          (should lispm-chat-unseen-output)
          (lispm-chat-scroll-to-bottom)
          (should (= (point) (point-max)))
          (should-not lispm-chat-unseen-output))))))

(ert-deftest lispm-test-chat-gui-jump-frame-lifecycle ()
  "GUI floating pill is created once, cached across scrolls, hidden, and cleaned up."
  (with-temp-buffer
    (lispm-chat-mode)
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (let* ((win (selected-window))
             (parent (window-frame win))
             (pill-buf (generate-new-buffer " *test-pill*"))
             (pill-win 'fake-pill-window)
             (fake-frame (list :live t :visible nil :params nil :parent parent
                               :w 10 :h 10 :pos '(0 . 0)))
             (made 0) (sized 0) (positioned 0) (shown 0) (hidden 0) (deleted 0)
             (up t))
        (unwind-protect
            (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
                      ((symbol-function 'lispm-chat-window-scrolled-up-p) (lambda (_) up))
                      ((symbol-function 'lispm-chat--make-jump-frame)
                       (lambda (_w) (setq made (1+ made)) fake-frame))
                      ((symbol-function 'frame-live-p)
                       (lambda (f) (if (eq f fake-frame) (plist-get f :live) t)))
                      ((symbol-function 'frame-parent)
                       (lambda (f) (when (eq f fake-frame) (plist-get f :parent))))
                      ((symbol-function 'frame-visible-p)
                       (lambda (f) (when (eq f fake-frame) (plist-get f :visible))))
                      ((symbol-function 'frame-parameter)
                       (lambda (f p) (alist-get p (plist-get f :params))))
                      ((symbol-function 'set-frame-parameter)
                       (lambda (f p v)
                         (let ((al (plist-get f :params)))
                           (setf (alist-get p al) v)
                           (plist-put f :params al))))
                      ((symbol-function 'frame-root-window) (lambda (_) pill-win))
                      ((symbol-function 'window-buffer)
                       (lambda (w) (if (eq w pill-win) pill-buf (current-buffer))))
                      ((symbol-function 'set-window-point) (lambda (&rest _) nil))
                      ((symbol-function 'set-window-hscroll) (lambda (&rest _) nil))
                      ((symbol-function 'window-inside-pixel-edges)
                       (lambda (_) (list 0 20 600 400)))
                      ((symbol-function 'string-pixel-width) (lambda (_) 180))
                      ((symbol-function 'default-line-height) (lambda () 16))
                      ((symbol-function 'frame-pixel-width)
                       (lambda (f) (plist-get f :w)))
                      ((symbol-function 'frame-pixel-height)
                       (lambda (f) (plist-get f :h)))
                      ((symbol-function 'frame-position)
                       (lambda (f) (plist-get f :pos)))
                      ((symbol-function 'set-frame-size)
                       (lambda (f w h &optional _)
                         (plist-put f :w w) (plist-put f :h h)
                         (setq sized (1+ sized))))
                      ((symbol-function 'set-frame-position)
                       (lambda (f x y)
                         (plist-put f :pos (cons x y))
                         (setq positioned (1+ positioned))))
                      ((symbol-function 'make-frame-visible)
                       (lambda (f) (plist-put f :visible t) (setq shown (1+ shown))))
                      ((symbol-function 'make-frame-invisible)
                       (lambda (f &optional _) (plist-put f :visible nil) (setq hidden (1+ hidden))))
                      ((symbol-function 'delete-frame)
                       (lambda (f &optional _) (plist-put f :live nil) (setq deleted (1+ deleted)))))
              ;; First refresh creates, maps, and enforces pixel size after mapping.
              (lispm-chat-jump-refresh)
              (should (= made 1))
              (should (= sized 2))
              (should (= positioned 2))
              (should (= shown 1))
              (should-not lispm-chat--jump-overlays)
              ;; Repeated refresh at same scroll/geometry is a complete no-op.
              (lispm-chat-jump-refresh)
              (should (= made 1))
              (should (= sized 2))
              (should (= positioned 2))
              (should (= shown 1))
              ;; Scrolling back to bottom hides without destroying.
              (setq up nil)
              (lispm-chat-jump-refresh)
              (should (= hidden 1))
              (should (= deleted 0))
              ;; Cleanup deletes the frame and unregisters the buffer.
              (lispm-chat-jump-cleanup)
              (should (= deleted 1))
              (should-not lispm-chat--jump-frames)
              (should-not (memq (current-buffer) lispm-chat--jump-buffers)))
          (when (buffer-live-p pill-buf) (kill-buffer pill-buf)))))))

(ert-deftest lispm-test-chat-reconcile-prunes-multiple-buffers-safely ()
  "Reconciling multiple tracked chat buffers prunes all stale entries safely."
  (let ((b1 (generate-new-buffer " *test-chat-1*"))
        (b2 (generate-new-buffer " *test-chat-2*"))
        (saved lispm-chat--jump-buffers)
        (deleted 0))
    (unwind-protect
        (cl-letf (((symbol-function 'lispm-chat--delete-jump-frame)
                   (lambda (_) (setq deleted (1+ deleted)))))
          (with-current-buffer b1
            (setq-local lispm-chat--jump-frames (list (cons 'dead-win-1 'fake-f1))))
          (with-current-buffer b2
            (setq-local lispm-chat--jump-frames (list (cons 'dead-win-2 'fake-f2))))
          (setq lispm-chat--jump-buffers (list b1 b2))
          (lispm-chat--reconcile-jump-frames)
          (should (= deleted 2))
          (should-not lispm-chat--jump-buffers))
      (setq lispm-chat--jump-buffers saved)
      (when (buffer-live-p b1) (kill-buffer b1))
      (when (buffer-live-p b2) (kill-buffer b2)))))

(provide 'lispm-chat-jump-test)
;;; lispm-chat-jump-test.el ends here
