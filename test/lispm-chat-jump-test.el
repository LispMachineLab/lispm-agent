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
          (should (< (window-point (selected-window)) lispm-chat-prompt-start))
          (should lispm-chat-unseen-output))))))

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
