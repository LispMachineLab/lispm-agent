;;; lispm-chat-jump.el --- Floating jump-to-bottom pill for chat buffers  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Renders a zero-layout-shift jump-to-bottom button for `lispm-chat-mode':
;; - On graphic frames, floats a borderless, non-focusing child-frame pill at
;;   the top-right of the chat window body, leaving buffer text, overlays,
;;   `tab-line-format', `header-line-format', and `mode-line-format' untouched.
;; - On non-graphic frames (TTY/batch), installs a lightweight cached
;;   `header-line-format' only when no host header bar is already present.

;;; Code:

(require 'cl-lib)
(require 'lispm-i18n)
(require 'lispm-chat-view)

(defvar-local lispm-chat--jump-overlays nil
  "Deprecated body overlays (kept empty to avoid buffer layout shifts).")

(defvar-local lispm-chat--jump-frames nil
  "Alist of (WINDOW . CHILD-FRAME) floating jump-to-bottom pills for this chat.")

(defvar-local lispm-chat--jump-timer nil
  "Idle timer debouncing `lispm-chat-jump-refresh' after commands.")

(defvar-local lispm-chat--jump-target-window nil
  "Chat window targeted by a floating jump-to-bottom pill buffer.")

(defvar-local lispm-chat--jump-target-buffer nil
  "Chat buffer targeted by a floating jump-to-bottom pill buffer.")

(defvar lispm-chat--jump-buffers nil
  "Chat buffers currently owning one or more floating jump-to-bottom frames.")

(defun lispm-chat-scroll-to-bottom (&optional event)
  "Scroll the chat window to the bottom input prompt and focus it.
When invoked by mouse EVENT, select the clicked window first."
  (interactive (list last-input-event))
  (when (and event (mouse-event-p event))
    (when-let* ((win (posn-window (event-start event))))
      (when (window-live-p win)
        (select-window win))))
  (let ((win (if (eq (window-buffer (selected-window)) (current-buffer))
                 (selected-window)
               (get-buffer-window (current-buffer) t))))
    (setq lispm-chat-unseen-output nil)
    (goto-char (point-max))
    (when (window-live-p win)
      (set-window-point win (point-max))
      (lispm-chat-follow win))
    (lispm-chat-jump-refresh)))

(defvar-keymap lispm-chat-jump-button-map
  :doc "Keymap on the jump-to-bottom button in `lispm-chat-mode'."
  "<header-line> <mouse-1>" #'lispm-chat-scroll-to-bottom
  "<mouse-1>" #'lispm-chat-scroll-to-bottom
  "RET" #'lispm-chat-scroll-to-bottom)

(defvar-keymap lispm-chat--jump-frame-map
  :doc "Keymap inside a floating jump-to-bottom child-frame pill."
  "<down-mouse-1>" #'lispm-chat--jump-frame-click
  "<double-down-mouse-1>" #'lispm-chat--jump-frame-click
  "<triple-down-mouse-1>" #'lispm-chat--jump-frame-click
  "<mouse-1>" #'ignore
  "<double-mouse-1>" #'ignore
  "<triple-mouse-1>" #'ignore
  "<drag-mouse-1>" #'ignore)

(defun lispm-chat--jump-frame-click (event)
  "Jump the target chat window to bottom when its floating pill receives EVENT."
  (interactive "e")
  (when-let* ((posn (event-start event))
              (pill-win (posn-window posn))
              ((window-live-p pill-win)))
    (with-current-buffer (window-buffer pill-win)
      (let ((win lispm-chat--jump-target-window)
            (buf lispm-chat--jump-target-buffer))
        (when (and (window-live-p win) (buffer-live-p buf)
                   (eq (window-buffer win) buf))
          (select-frame-set-input-focus (window-frame win))
          (select-window win)
          (with-current-buffer buf
            (lispm-chat-scroll-to-bottom)))))))

(defun lispm-chat--jump-pill-string ()
  "Build the clickable jump-to-bottom pill shown when scrolled up."
  (let* ((keys "C-c C-b")
         (label (if lispm-chat-unseen-output
                    (lispm-tr "● New output · ↓ Jump to bottom (%s)" keys)
                  (lispm-tr "↓ Jump to bottom (%s)" keys))))
    (propertize (concat " " label " ")
                'face (if lispm-chat-unseen-output
                          '(:inherit lispm-chat-accent :inverse-video t :weight bold)
                        '(:inherit region :weight bold))
                'mouse-face 'highlight
                'pointer 'hand
                'keymap lispm-chat-jump-button-map)))

(defun lispm-chat-jump-status-line ()
  "Render the cached status row for non-GUI windows without a host header."
  ;; Redisplay must only read cached text, never trigger visibility/layout work.
  (let ((cached (window-parameter (selected-window) 'lispm-chat-status)))
    (if (eq (car-safe cached) (current-buffer)) (cdr cached) " ")))

(defun lispm-chat--status-header-owned-p ()
  "Return non-nil when this buffer's `header-line-format' is our status line."
  (equal header-line-format '((:eval (lispm-chat-jump-status-line)))))

(defun lispm-chat-jump-install-status-line ()
  "Install cached status header only on non-GUI frames with no host header."
  (when (and (not (display-graphic-p))
             (null header-line-format)
             (not (and (bound-and-true-p lispm-office-enabled)
                       (bound-and-true-p lispm-office-show-tabs))))
    (setq-local header-line-format '((:eval (lispm-chat-jump-status-line))))))

(defun lispm-chat--jump-frame-live-p (frame parent)
  "Return non-nil when child FRAME is live and still parented to PARENT."
  (and (frame-live-p frame) (eq (frame-parent frame) parent)))

(defun lispm-chat--delete-jump-frame (frame)
  "Delete floating jump pill FRAME and its dedicated buffer."
  (when (frame-live-p frame)
    (let ((buf (window-buffer (frame-root-window frame))))
      (delete-frame frame t)
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(defun lispm-chat--make-jump-frame (window)
  "Create a borderless, non-focusing floating jump pill child-frame for WINDOW."
  (let* ((chat-buf (current-buffer))
         (pill-buf (generate-new-buffer " *lispm-chat-jump*"))
         (frame (let ((after-make-frame-functions nil)
                      (before-make-frame-hook nil))
                  (make-frame
                   `((parent-frame . ,(window-frame window))
                     (minibuffer . nil)
                     (no-accept-focus . t)
                     (no-focus-on-map . t)
                     (undecorated . t)
                     (unsplittable . t)
                     (no-other-frame . t)
                     (skip-taskbar . t)
                     (internal-border-width . 0)
                     (child-frame-border-width . 1)
                     (left-fringe . 0)
                     (right-fringe . 0)
                     (vertical-scroll-bars . nil)
                     (horizontal-scroll-bars . nil)
                     (menu-bar-lines . 0)
                     (tool-bar-lines . 0)
                     (tab-bar-lines . 0)
                     (line-spacing . 0)
                     (cursor-type . nil)
                     (no-special-glyphs . t)
                     (desktop-dont-save . t)
                     (visibility . nil)
                     (width . 1)
                     (height . 1))))))
    (with-current-buffer pill-buf
      (setq-local mode-line-format nil
                  header-line-format nil
                  tab-line-format nil
                  cursor-type nil
                  cursor-in-non-selected-windows nil
                  display-line-numbers nil
                  truncate-lines t
                  line-spacing 0
                  auto-hscroll-mode nil
                  lispm-chat--jump-target-window window
                  lispm-chat--jump-target-buffer chat-buf)
      (use-local-map lispm-chat--jump-frame-map))
    (let ((root (frame-root-window frame)))
      (set-window-buffer root pill-buf)
      (set-window-dedicated-p root t)
      (set-window-fringes root 0 0)
      (set-window-margins root 0 0))
    frame))

(defun lispm-chat--sync-jump-frame (window up)
  "Show, reposition, or hide the floating jump-to-bottom pill over WINDOW.
When UP is non-nil, ensure the pill is visible at WINDOW's top-right edge."
  (let* ((parent (window-frame window))
         (entry (assq window lispm-chat--jump-frames))
         (frame (cdr entry)))
    (when (and frame (not (lispm-chat--jump-frame-live-p frame parent)))
      (lispm-chat--delete-jump-frame frame)
      (setq frame nil)
      (when entry (setcdr entry nil)))
    (if (not up)
        (when (and frame (frame-visible-p frame))
          (make-frame-invisible frame))
      (unless frame
        (setq frame (lispm-chat--make-jump-frame window))
        (if entry (setcdr entry frame)
          (push (cons window frame) lispm-chat--jump-frames))
        (cl-pushnew (current-buffer) lispm-chat--jump-buffers :test #'eq))
      (let* ((text (lispm-chat--jump-pill-string))
             (edges (window-inside-pixel-edges window))
             (left (nth 0 edges))
             (top (nth 1 edges))
             (right (nth 2 edges))
             (max-w (max 16 (- right left 12)))
             (pill-w (min max-w (+ (string-pixel-width text) 6)))
             (pill-h (+ (default-line-height) 4))
             (x (max (+ left 4) (- right pill-w 12)))
             (y (+ top 6))
             (key (list text x y pill-w pill-h)))
        (unless (and (frame-visible-p frame)
                     (equal (frame-parameter frame 'lispm-chat-jump-key) key)
                     (= (frame-pixel-width frame) pill-w)
                     (= (frame-pixel-height frame) pill-h)
                     (equal (frame-position frame) (cons x y)))
          (let* ((root (frame-root-window frame))
                 (bg (if lispm-chat-unseen-output
                         (face-foreground 'lispm-chat-accent parent t)
                       (face-background 'region parent t)))
                 (window-min-width 1)
                 (window-safe-min-width 1)
                 (window-min-height 1)
                 (window-safe-min-height 1)
                 (frame-resize-pixelwise t))
            (when (stringp bg)
              (set-frame-parameter frame 'background-color bg))
            (with-current-buffer (window-buffer root)
              (let ((inhibit-read-only t))
                (erase-buffer)
                (insert (propertize text 'keymap lispm-chat--jump-frame-map))))
            (set-window-point root 1)
            (set-window-hscroll root 0)
            (set-frame-size frame pill-w pill-h t)
            (set-frame-position frame x y)
            (unless (frame-visible-p frame)
              (make-frame-visible frame)
              ;; macOS AppKit can defer/clamp resizes on unmapped child-frames;
              ;; enforce the target pixel geometry immediately after mapping.
              (set-frame-size frame pill-w pill-h t)
              (set-frame-position frame x y))
            (set-frame-parameter frame 'lispm-chat-jump-key key)))))))

(defun lispm-chat--prune-jump-frames (&optional active-windows)
  "Delete floating jump frames for windows not in ACTIVE-WINDOWS or this chat."
  (let (kept)
    (dolist (entry lispm-chat--jump-frames)
      (let ((win (car entry))
            (frame (cdr entry)))
        (if (and (window-live-p win)
                 (eq (window-buffer win) (current-buffer))
                 (or (null active-windows) (memq win active-windows))
                 (lispm-chat--jump-frame-live-p frame (window-frame win)))
            (push entry kept)
          (lispm-chat--delete-jump-frame frame))))
    (setq lispm-chat--jump-frames (nreverse kept))
    (unless lispm-chat--jump-frames
      (setq lispm-chat--jump-buffers (remq (current-buffer) lispm-chat--jump-buffers)))))

(defun lispm-chat-jump-cleanup ()
  "Cancel jump timer and delete all floating jump frames for this chat."
  (when (timerp lispm-chat--jump-timer)
    (cancel-timer lispm-chat--jump-timer))
  (setq lispm-chat--jump-timer nil)
  (dolist (entry lispm-chat--jump-frames)
    (lispm-chat--delete-jump-frame (cdr entry)))
  (setq lispm-chat--jump-frames nil
        lispm-chat--jump-buffers (remq (current-buffer) lispm-chat--jump-buffers)))

(defun lispm-chat--reconcile-jump-frames (&optional _frame-or-window)
  "Hide or prune floating jump pills when windows switch buffers or resize."
  (when lispm-chat--jump-buffers
    (let (live)
      (dolist (buf (copy-sequence lispm-chat--jump-buffers))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (lispm-chat--prune-jump-frames)
            (when lispm-chat--jump-frames
              (push buf live)
              (lispm-chat-jump-schedule)))))
      (setq lispm-chat--jump-buffers (nreverse live)))))

(defun lispm-chat-jump-refresh (&optional _win _start)
  "Update jump-to-bottom floating pills (GUI) or cached status line (TTY)."
  ;; Redraws also refresh synchronously: do not orphan their queued callback.
  (when (timerp lispm-chat--jump-timer)
    (cancel-timer lispm-chat--jump-timer))
  (setq lispm-chat--jump-timer nil)
  (when (eq major-mode 'lispm-chat-mode)
    (let ((windows (get-buffer-window-list (current-buffer) nil t))
          any-up changed)
      (dolist (win windows)
        (let* ((up (lispm-chat-window-scrolled-up-p win))
               (text (if up (lispm-chat--jump-pill-string) " "))
               (cached (window-parameter win 'lispm-chat-status)))
          (when up (setq any-up t))
          (when (display-graphic-p (window-frame win))
            (lispm-chat--sync-jump-frame win up))
          (unless (and (eq (car-safe cached) (current-buffer))
                       (equal-including-properties (cdr cached) text))
            (set-window-parameter win 'lispm-chat-status (cons (current-buffer) text))
            (setq changed t))))
      (lispm-chat--prune-jump-frames windows)
      (unless any-up (setq lispm-chat-unseen-output nil))
      ;; Never invalidate other frames' headers/menus on ordinary scrolling.
      (when (and changed (lispm-chat--status-header-owned-p))
        (force-mode-line-update)))))

(defun lispm-chat-jump-schedule (&optional win _start)
  "Debounce jump-to-bottom updates for WIN without synchronous redisplay."
  (let ((buf (if (window-live-p win) (window-buffer win) (current-buffer))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (and (eq major-mode 'lispm-chat-mode)
                   (not (timerp lispm-chat--jump-timer)))
          (setq lispm-chat--jump-timer
                (run-with-idle-timer
                 0.04 nil
                 (lambda (b)
                   (when (buffer-live-p b)
                     (with-current-buffer b
                       (lispm-chat-jump-refresh))))
                 buf)))))))

(add-hook 'window-buffer-change-functions #'lispm-chat--reconcile-jump-frames)
(add-hook 'window-size-change-functions #'lispm-chat--reconcile-jump-frames)

(provide 'lispm-chat-jump)
;;; lispm-chat-jump.el ends here
