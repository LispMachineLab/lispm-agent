;;; lispm-desktop-auth-test.el --- Tests of the desktop's opening LispM's secrets  -*- lexical-binding: t; -*-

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

;; The desktop asks LispM Auth to open the store with the applications it
;; starts, and asks nothing when it starts none that declare secrets.
;; Opening the store itself is LispM Auth's tests': here only what the
;; desktop hands it is checked.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-desktop-deps)
(require 'lispm-desktop-auth)
(defvar lispm-auth-password-function)
(defvar lispm-auth-page-windowed)
(defvar lispm--auth-started)
(defvar lispm-desktop--set-up)
(defvar lispm-desktop-setup--in-progress)
(defvar lispm-desktop--screen)

(defun lispm-desktop-auth-test--skip-unless-lispm-auth ()
  "Skip unless LispM Auth is on `load-path', without loading it.
Loading it here would change what the panels of other tests show."
  (unless (locate-library "lispm-auth")
    (ert-skip "lispm-auth is not here")))

(ert-deftest lispm-desktop-auth-test-ensure-loads-lispm-auth ()
  "LispM Auth is loaded, from `load-path' or a checkout beside the desktop's."
  (lispm-desktop-auth-test--skip-unless-lispm-auth)
  (let (required)
    (cl-letf (((symbol-function 'require)
               (lambda (feature &rest _) (push feature required) t)))
      (should (lispm-desktop-auth-ensure))
      (should (equal required '(lispm-auth))))))

(ert-deftest lispm-desktop-auth-test-setup-hands-it-the-apps ()
  "The desktop starts with the applications it starts, the desktop first."
  (lispm-desktop-auth-test--skip-unless-lispm-auth)
  (let ((lispm--auth-started nil)
        started)
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-auth-start-apps)
               (lambda (apps) (setq started apps) t)))
      (lispm-desktop-auth-setup)
      (should (equal started '(desktop)))
      (should lispm--auth-started)
      (setq started nil)
      (lispm-desktop-auth-setup '(terminal))
      (should (equal started '(terminal))))))

(ert-deftest lispm-desktop-auth-test-setup-asks-nothing-with-no-apps ()
  "With no application to start, LispM Auth is asked to open nothing."
  (lispm-desktop-auth-test--skip-unless-lispm-auth)
  (let ((lispm-desktop-auth-apps nil)
        (started 'never))
    (cl-letf (((symbol-function 'lispm-auth-start-apps)
               (lambda (apps) (setq started apps) t)))
      (lispm-desktop-auth-setup)
      (should (eq started 'never)))))

;;;; Started out of sight, for an application opened on its own

(defconst lispm-desktop-auth-test--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "The test's directory, for reading the desktop's sources.")

(defvar lispm-desktop-auth-test--started nil
  "What LispM Auth was asked to start, oldest first.")

(defun lispm-desktop-auth-test--hidden (arguments body)
  "Run BODY with ARGUMENTS the command line, stubbing LispM Auth's starts.
The start functions record (start-apps APPS) and (start-app APP) in
`lispm-desktop-auth-test--started'."
  (let ((command-line-args arguments)
        (lispm-desktop-auth-test--started nil))
    (cl-letf (((symbol-function 'lispm-auth-start-apps)
               (lambda (apps)
                 (push (list 'start-apps apps)
                       lispm-desktop-auth-test--started)
                 t))
              ((symbol-function 'lispm-auth-start-app)
               (lambda (app)
                 (push (list 'start-app app)
                       lispm-desktop-auth-test--started)
                 t))
              ((symbol-function 'lispm-auth-app-requires-password-p) #'ignore)
              ((symbol-function 'lispm-desktop-auth-ensure-service) #'ignore)
              ((symbol-function 'lispm-desktop-auth-ensure) (lambda () t)))
      (funcall body)
      (nreverse lispm-desktop-auth-test--started))))

(ert-deftest lispm-desktop-auth-test-hidden-gomoku-judges-only-gomoku ()
  "Started out of sight for Gomoku, only Gomoku is judged: it declares
nothing, so no page is shown and no store is touched."
  (lispm-desktop-auth-test--skip-unless-lispm-auth)
  (should (equal (lispm-desktop-auth-test--hidden
                  '("Emacs" "--lispm-hidden" "--lispm-app=gomoku")
                  (lambda () (lispm-desktop-auth-setup)))
                 '((start-apps (gomoku))))))

(ert-deftest lispm-desktop-auth-test-hidden-lispm-opens-lispm ()
  "Started out of sight for LispM Agent, LispM is started, and so its
declaration is judged whichever the desktop's own is."
  (lispm-desktop-auth-test--skip-unless-lispm-auth)
  (should (equal (lispm-desktop-auth-test--hidden
                  '("Emacs" "--lispm-hidden" "--lispm-app=lispm")
                  (lambda () (lispm-desktop-auth-setup)))
                 '((start-app lispm))))
  (should (equal (lispm-desktop-auth-test--hidden
                  '("Emacs" "--lispm-hidden" "--lispm-app=lispm-agent")
                  (lambda () (lispm-desktop-auth-setup)))
                 '((start-app lispm)))))

(ert-deftest lispm-desktop-auth-test-hidden-without-an-app-asks-nothing ()
  "Started out of sight, naming no application, nothing is judged."
  (lispm-desktop-auth-test--skip-unless-lispm-auth)
  (should-not (lispm-desktop-auth-test--hidden
               '("Emacs" "--lispm-hidden")
               (lambda () (lispm-desktop-auth-setup)))))

(ert-deftest lispm-desktop-auth-test-password-pages-are-windows-only-on-their-own ()
  "LispM's own start asks for the password across the window, so the
page is not windowed there; an application opened on its own asks in a
window, and LispM Auth draws that one with the desktop's drawing."
  (let ((original (symbol-function 'fboundp)))
    (cl-letf (((symbol-function 'fboundp)
               (lambda (symbol)
                 (or (eq symbol 'lispm-auth-store-exists-p)
                     (funcall original symbol))))
              ((symbol-function 'require) (lambda (&rest _) t)))
      (unwind-protect
          (progn
            (let ((command-line-args '("Emacs")))
              (should (lispm-desktop-auth-ensure))
              (should (eq lispm-auth-page-window-draw-function
                          #'lispm-desktop-auth--setup-page-draw))
              (should-not lispm-auth-page-windowed))
            (let ((command-line-args '("Emacs" "--lispm-hidden"
                                       "--lispm-app=gomoku")))
              (should (lispm-desktop-auth-ensure))
              (should (eq lispm-auth-page-windowed t))))
        (setq lispm-auth-page-windowed nil
              lispm-auth-page-window-draw-function nil)))))

(ert-deftest lispm-desktop-auth-test-app-key-is-read ()
  "The application key is read in either form the command line allows."
  (should (eq (let ((command-line-args '("Emacs" "--lispm-app=gomoku")))
                (lispm-desktop-auth-command-line-app))
              'gomoku))
  (should (eq (let ((command-line-args '("Emacs" "--lispm-app" "tetris")))
                (lispm-desktop-auth-command-line-app))
              'tetris))
  (should-not (let ((command-line-args '("Emacs")))
                (lispm-desktop-auth-command-line-app))))

(ert-deftest lispm-desktop-auth-test-start-lispm-always-starts-lispm ()
  "Focus Mode and LispM's terminal start LispM itself, which always
declares, rather than the desktop, which Control Panels may revoke."
  (lispm-desktop-auth-test--skip-unless-lispm-auth)
  (let (started)
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-desktop-auth-ensure-service) #'ignore)
              ((symbol-function 'lispm-auth-start-app)
               (lambda (app) (setq started app) t))
              ((symbol-function 'lispm-auth-start-apps)
               (lambda (_apps) (ert-fail "the desktop's apps are not judged"))))
      (lispm-desktop-auth-start-lispm)
      (should (eq started 'lispm)))))

(ert-deftest lispm-desktop-auth-test-terminal-path-starts-lispm-before-terminal ()
  "`lispm-desktop--setup-terminal' opens LispM's secrets, for LispM, before
it puts the terminal on the frame."
  (let* ((file (expand-file-name "../lisp/lispm-desktop.el"
                                 lispm-desktop-auth-test--directory))
         (source (with-temp-buffer
                   (insert-file-contents file)
                   (buffer-string)))
         (start (string-match "(defun lispm-desktop--setup-terminal" source)))
    (should start)
    (let* ((end (or (string-match "\n(defun " source (match-end 0))
                    (length source)))
           (body (substring source start end))
           (auth (string-match "(lispm-desktop-auth-start-lispm)" body))
           (terminal (string-match
                      "^  (add-hook 'window-setup-hook #'lispm-desktop-start-as--open-terminal)"
                      body)))
      (should auth)
      (should terminal)
      (should (< auth terminal)))))

(ert-deftest lispm-desktop-auth-test-unavailable-service-warns-and-continues ()
  (let (warning)
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-desktop-auth-ensure-service)
               (lambda () (error "No service for this platform")))
              ((symbol-function 'display-warning)
               (lambda (_type text &rest _) (setq warning text))))
      (should-not (lispm-desktop-auth-prepare))
      (should (string-match-p "Password protection is unavailable" warning)))))

(ert-deftest lispm-desktop-auth-test-client-rejects-bad-digest ()
  (let* ((user-emacs-directory (make-temp-file "auth-client-test-" t))
         (load-path (copy-sequence load-path)))
    (unwind-protect
        (cl-letf (((symbol-function 'url-copy-file)
                   (lambda (_url file &rest _)
                     (with-temp-file file (insert "incorrect archive")))))
          (require 'url)
          (should-error (lispm-desktop-deps--auth-install))
          (should-not (file-exists-p (expand-file-name (concat "lispm-desktop-components/lispm-auth-" lispm-desktop-deps-auth-version) user-emacs-directory))))
      (delete-directory user-emacs-directory t))))

(ert-deftest lispm-desktop-auth-test-client-preserves-user-checkout ()
  (let ((load-path (copy-sequence load-path)) (installed nil))
    (cl-letf (((symbol-function 'locate-library) (lambda (&rest _) "/user/checkout/lispm-auth.el"))
              ((symbol-function 'lispm-desktop-deps--version) (lambda (_) '(0 2 5)))
              ((symbol-function 'lispm-desktop-deps--checkout) (lambda (_) "/user/checkout"))
              ((symbol-function 'lispm-desktop-deps--auth-install) (lambda () (setq installed t))))
      (lispm-desktop-deps-ensure-auth)
      (should-not installed))))

(ert-deftest lispm-desktop-auth-test-upgrades-unchanged-legacy-package ()
  (let* ((package-user-dir (make-temp-file "auth-elpa-" t))
         (main (expand-file-name "lispm-auth/lispm-auth.el" package-user-dir))
         installed)
    (unwind-protect
        (cl-letf (((symbol-function 'locate-library) (lambda (&rest _) main))
                  ((symbol-function 'lispm-desktop-deps--checkout) #'ignore)
                  ((symbol-function 'lispm-desktop-deps--auth-install) (lambda () (setq installed t)))
                  ((symbol-function 'lispm-desktop-deps--git)
                   (lambda (_dir &rest args)
                     (pcase (car args)
                       ("rev-parse" "7f56c31de638c084aaba409a1f3630324180cd9b")
                       ("remote" "https://github.com/LispMachineLab/lispm-auth")
                       ("status" "")))))
          (lispm-desktop-deps-ensure-auth)
          (should installed))
      (delete-directory package-user-dir t))))

(ert-deftest lispm-desktop-auth-test-pinned-client-release ()
  (require 'lispm-desktop-deps)
  (should (equal lispm-desktop-deps-auth-version "0.2.12"))
  (should (equal lispm-desktop-deps-auth-sha256
                 "c1e23185bb37982c3bd6da620d2b04f79922396306d3efba3f6606fcea6292b1"))
  (should (equal lispm-desktop-deps-auth-source-sha256
                 "dee0453641e62b7e28a13bb9ddbd700d71c80e0b05c98bc6a8bda99d1c32b203")))

(ert-deftest lispm-desktop-auth-test-service-is-installed-automatically ()
  (require 'lispm-auth)
  (let ((lispm-auth-service-program nil) (installed nil))
    (cl-letf (((symbol-function 'lispm-auth--service-program)
               (lambda () (if installed "/service" (signal 'lispm-auth-unavailable nil))))
              ((symbol-function 'lispm-auth-install-service)
               (lambda () (setq installed t)))
              ((symbol-function 'yes-or-no-p) (lambda (&rest _) (ert-fail "Unexpected confirmation"))))
      (should (equal (lispm-desktop-auth-ensure-service) "/service"))
      (should installed))))

(ert-deftest lispm-desktop-auth-test-explicit-service-is-not-replaced ()
  (require 'lispm-auth)
  (let ((lispm-auth-service-program "/missing/service"))
    (cl-letf (((symbol-function 'lispm-auth--service-program)
               (lambda () (signal 'lispm-auth-unavailable nil)))
              ((symbol-function 'lispm-auth-install-service)
               (lambda () (ert-fail "Unexpected installation"))))
      (should-error (lispm-desktop-auth-ensure-service) :type 'lispm-auth-unavailable))))

(ert-deftest lispm-desktop-auth-test-cancelled-required-store-stops-startup ()
  (let ((noninteractive nil))
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-auth-store-exists-p) (lambda () t))
              ((symbol-function 'lispm-auth-start-apps) #'ignore)
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_) t)))
      (should-error (lispm-desktop-auth-setup) :type 'user-error))))

(ert-deftest lispm-desktop-auth-test-cancelled-first-time-setup-continues ()
  (let ((noninteractive nil))
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-auth-store-exists-p) (lambda () nil))
              ((symbol-function 'lispm-auth-start-apps) #'ignore)
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_) t)))
      (should-not (lispm-desktop-auth-setup)))))

(ert-deftest lispm-desktop-auth-test-opt-out-does-not-stop-startup ()
  (let ((noninteractive nil))
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-auth-start-apps) #'ignore)
              ((symbol-function 'lispm-auth-app-requires-password-p) #'ignore))
      (should-not (lispm-desktop-auth-setup)))))

(ert-deftest lispm-desktop-auth-test-dialog-title-follows-operation ()
  (should (equal "Change Password"
                 (lispm-desktop-auth--setup-page-title '(:operation change :stage current))))
  (should (equal "Change Password"
                 (lispm-desktop-auth--setup-page-title '(:operation change :stage new))))
  (should (equal "Set a Password"
                 (lispm-desktop-auth--setup-page-title '(:operation setup :stage new)))))

(ert-deftest lispm-desktop-auth-test-lock-now-opens-lock-screen ()
  (let ((locked nil) (screen-shown nil))
    (cl-letf (((symbol-function 'lispm-desktop-auth-available-p) (lambda () t))
              ((symbol-function 'lispm-auth-store-exists-p) (lambda () t))
              ((symbol-function 'lispm-auth-locked-p) (lambda () locked))
              ((symbol-function 'lispm-auth-lock) (lambda () (setq locked t)))
              ((symbol-function 'lispm-desktop-auth--lock-screen)
               (lambda () (setq screen-shown locked))))
      (should (eq 'locked (lispm-desktop-auth-lock)))
      (should screen-shown))))

(ert-deftest lispm-desktop-auth-test-dialog-uses-native-password-reader ()
  (require 'lispm-auth)
  (let ((noninteractive nil)
        (lispm-auth-password-function #'read-passwd))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'make-frame)
               (lambda (&rest _) (ert-fail "Native input must not open a frame"))))
      (should (eq 'done (lispm-desktop-auth--call-in-dialog (lambda () 'done)))))))

(ert-deftest lispm-desktop-auth-test-dialog-windows-current-password-page ()
  (cl-letf (((symbol-function 'lispm-desktop-auth--call-in-dialog-1)
             (lambda (function) (funcall function))))
    (should (lispm-desktop-auth--call-in-dialog
             (lambda () lispm-auth-page-windowed)))))

(ert-deftest lispm-desktop-auth-test-lock-screen-retries-cancellation ()
  (let ((noninteractive nil)
        (locked t)
        (attempts 0))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil))
              ((symbol-function 'lispm-auth-locked-p) (lambda () locked))
              ((symbol-function 'lispm-auth-unlock)
               (lambda ()
                 (setq attempts (1+ attempts))
                 (if (= attempts 1) (signal 'quit nil) (setq locked nil))))
              ((symbol-function 'select-frame-set-input-focus) #'ignore))
      (lispm-desktop-auth--lock-screen)
      (should (= attempts 2))
      (should-not locked))))

(ert-deftest lispm-desktop-auth-test-password-button-hit-testing ()
  (let* ((window (selected-window))
         (width 560) (height 280)
         (margins (lispm-desktop-platinum-frame-margins))
         (left (nth 0 margins)) (top (nth 1 margins))
         (right (nth 2 margins)) (bottom (nth 3 margins))
         (x (/ (- width lispm-desktop-auth-setup-page-width) 2))
         (y (/ (- height lispm-desktop-auth-setup-page-height) 2))
         (cx (+ x left))
         (cy (+ y top lispm-ui-title-bar-height))
         (cw (- lispm-desktop-auth-setup-page-width left right))
         (ch (- lispm-desktop-auth-setup-page-height top bottom lispm-ui-title-bar-height))
         (bx (- (+ cx cw) lispm-desktop-auth--setup-page-margin))
         (by (- (+ cy ch) 30))
         point)
    (cl-letf (((symbol-function 'event-start) (lambda (_) 'position))
              ((symbol-function 'posn-window) (lambda (_) window))
              ((symbol-function 'posn-object-x-y) (lambda (_) point))
              ((symbol-function 'window-body-width) (lambda (&rest _) width))
              ((symbol-function 'window-body-height) (lambda (&rest _) height)))
      (setq point (cons (- bx 140) (+ by 5)))
      (should (eq 'cancel (lispm-desktop-auth--setup-page-event nil 'event)))
      (setq point (cons (- bx 50) (+ by 5)))
      (should (eq 'confirm (lispm-desktop-auth--setup-page-event nil 'event)))
      (setq point (cons (- bx 90) (- by 1)))
      (should-not (lispm-desktop-auth--setup-page-event nil 'event)))))

(ert-deftest lispm-desktop-auth-test-redraw-keeps-frame-colours ()
  (let ((colours '((background-color . "#aaaaaa") (foreground-color . "#111111")))
        (changes nil))
    (with-temp-buffer
      (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) nil))
                ((symbol-function 'frame-live-p) (lambda (_) t))
                ((symbol-function 'frame-pixel-width) (lambda (_) 560))
                ((symbol-function 'frame-pixel-height) (lambda (_) 280))
                ((symbol-function 'frame-parameter) (lambda (_ key) (alist-get key colours)))
                ((symbol-function 'set-frame-parameter)
                 (lambda (_ key value) (push (cons key value) changes)
                   (setf (alist-get key colours) value)))
                ((symbol-function 'lispm-desktop-auth--setup-page-palette)
                 (lambda () '(:desktop "#aaaaaa" :text "#111111")))
                ((symbol-function 'lispm-desktop-auth--setup-page-svg) #'ignore)
                ((symbol-function 'svg-image) (lambda (&rest _) 'image)))
        (lispm-desktop-auth--setup-page-draw '(:frame frame))
        (should-not changes)
        (setf (alist-get 'background-color colours) "#ffffff")
        (lispm-desktop-auth--setup-page-draw '(:frame frame))
        (should (equal changes '((background-color . "#aaaaaa"))))))))

(ert-deftest lispm-desktop-auth-test-lock-screen-selects-reader ()
  (require 'lispm-auth)
  (dolist (focus '(nil t))
    (let ((noninteractive nil) (locked t) reader)
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil))
                ((symbol-function 'lispm-desktop-started-as-terminal-p) (lambda () focus))
                ((symbol-function 'lispm-terminal-p) (lambda (&rest _) nil))
                ((symbol-function 'lispm-auth-locked-p) (lambda () locked))
                ((symbol-function 'lispm-auth-unlock)
                 (lambda () (setq reader lispm-auth-password-function locked nil)))
                ((symbol-function 'select-frame-set-input-focus) #'ignore))
        (lispm-desktop-auth--lock-screen)
        (should (eq reader (if focus #'read-passwd #'lispm-auth--read-password)))))))

(ert-deftest lispm-desktop-auth-test-field-caret-is-snug ()
  (let ((fills nil))
    (cl-letf (((symbol-function 'svg-rectangle) #'ignore)
              ((symbol-function 'svg-circle) #'ignore)
              ((symbol-function 'lispm-ui-svg-fill)
               (lambda (_svg x y w h _color)
                 (push (list x y w h) fills))))
      (lispm-desktop-auth--setup-page-field nil nil '(:password "") 40 100 440 22)
      (should (equal (car fills) '(47 105 1 12)))
      (setq fills nil)
      (lispm-desktop-auth--setup-page-field nil nil '(:password "123456") 40 100 440 22)
      (should (equal (car fills) '(101 105 1 12))))))

(ert-deftest lispm-desktop-auth-test-dialog-frame-omits-desktop-and-chrome ()
  (let ((noninteractive nil)
        (lispm-desktop-auth--minibuffer-password nil)
        (lispm-auth-password-function nil)
        (after-make-frame-functions '(unexpected-hook))
        (before-make-frame-hook '(unexpected-before))
        captured-params captured-after captured-before)
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'lispm-desktop-apps-screen) (lambda () 'screen))
              ((symbol-function 'frame-pixel-width) (lambda (_) 1280))
              ((symbol-function 'frame-pixel-height) (lambda (_) 800))
              ((symbol-function 'make-frame)
               (lambda (params)
                 (setq captured-params params
                       captured-after after-make-frame-functions
                       captured-before before-make-frame-hook)
                 'dialog-frame))
              ((symbol-function 'frame-root-window) (lambda (_) nil))
              ((symbol-function 'lispm-ui-popup-set-size) #'ignore)
              ((symbol-function 'make-frame-visible) #'ignore)
              ((symbol-function 'select-frame-set-input-focus) #'ignore)
              ((symbol-function 'select-frame) #'ignore)
              ((symbol-function 'frame-live-p) (lambda (_) nil)))
      (lispm-desktop-auth--call-in-dialog-1 #'ignore)
      (should-not captured-after)
      (should-not captured-before)
      (should (equal (alist-get 'width captured-params)
                     (cons 'text-pixels lispm-desktop-auth-setup-page-width)))
      (should (equal (alist-get 'height captured-params)
                     (cons 'text-pixels lispm-desktop-auth-setup-page-height)))
      (should (eql 0 (alist-get 'tab-bar-lines captured-params)))
      (should (eql 0 (alist-get 'menu-bar-lines captured-params)))
      (should (eql 0 (alist-get 'left-fringe captured-params)))
      (should (eql 0 (alist-get 'right-fringe captured-params))))))

(ert-deftest lispm-desktop-auth-test-i18n-translates-dialog-and-lock-page ()
  (require 'lispm-auth)
  (lispm-desktop-auth-ensure)
  (let ((lispm-desktop-language "zh-Hans"))
    (should (equal "设置密码"
                   (lispm-desktop-auth--setup-page-title '(:operation setup :stage new))))
    (should (equal "更改密码"
                   (lispm-desktop-auth--setup-page-title '(:operation change :stage current))))
    (should (equal "新密码："
                   (lispm-desktop-auth--setup-page-label '(:stage new))))
    (should (equal "当前密码："
                   (lispm-desktop-auth--setup-page-label '(:stage current))))
    (should (equal "每次启动时都会询问该密码，且无法找回。"
                   (lispm-desktop-auth--setup-page-answer '(:stage new))))
    (should (equal "密码错误。请重试（第 1 次，共 3 次）。"
                   (lispm-desktop-auth--setup-page-answer
                    '(:stage single :message "Wrong password.  Try again (1 of 3)."))))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
      (let ((lines (lispm-auth--page-lines '(:stage single :change t))))
        (should (cl-some (lambda (l) (string-search "加密密钥" l)) lines))
        (should (cl-some (lambda (l) (string-search "按回车解锁 LispM。" l)) lines))
        (should (cl-some (lambda (l) (string-search "回车确认" l)) lines))
        (should (cl-some (lambda (l) (string-search "C-p 更改密码" l)) lines))))))

(ert-deftest lispm-desktop-auth-test-non-encrypted-app-skips-auth-service ()
  "An application that does not require a password neither installs the
Auth service nor warns when `lispm-auth' is absent."
  (let ((command-line-args '("Emacs" "--lispm-hidden" "--lispm-app=gomoku"))
        (service-checked nil)
        (warned nil))
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_) nil))
              ((symbol-function 'lispm-desktop-auth-ensure-service)
               (lambda () (setq service-checked t)))
              ((symbol-function 'lispm-auth-start-apps) (lambda (apps) (equal apps '(gomoku)))))
      (should (lispm-desktop-auth-prepare))
      (should (lispm-desktop-auth-setup))
      (should-not service-checked))
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () nil))
              ((symbol-function 'display-warning)
               (lambda (&rest _) (setq warned t))))
      (should-not (lispm-desktop-auth-prepare))
      (should-not warned))))

(ert-deftest lispm-desktop-auth-test-page-show-clears-side-and-dedicated-windows ()
  "Showing the password page dismisses dedicated side windows and restores
them on hide, even when invoked while a dedicated side window is selected."
  (require 'lispm-auth)
  (lispm-desktop-auth-ensure)
  (save-window-excursion
    (set-frame-size (selected-frame) 80 24)
    (delete-other-windows)
    (let* ((main-buf (get-buffer-create " *test-main*"))
           (side-buf (get-buffer-create " *test-side*"))
           (page-buf (get-buffer-create " *LispM Password*")))
      (unwind-protect
          (progn
            (switch-to-buffer main-buf)
            (let ((side-win (display-buffer-in-side-window
                             side-buf '((side . top)
                                        (window-height . 4)
                                        (dedicated . t)
                                        (window-parameters
                                         (no-delete-other-windows . t)
                                         (no-other-window . t))))))
              (select-window side-win)
              (should (= (length (window-list)) 2))
              (should (window-dedicated-p (selected-window)))
              (let ((noninteractive nil)
                    (page (list :buffer page-buf :frame nil
                                :window-configuration nil
                                :frame-parameters nil
                                :password "" :first nil :stage 'single)))
                (cl-letf (((symbol-function 'redisplay) #'ignore))
                  (lispm-auth--page-show page))
                (should (= (length (window-list)) 1))
                (should (eq (window-buffer (selected-window)) page-buf))
                (should-not (window-dedicated-p (selected-window)))
                (should-not (window-parameter (selected-window) 'window-side))
                (lispm-auth--page-hide page)
                (should (= (length (window-list)) 2)))))
        (when (buffer-live-p page-buf) (kill-buffer page-buf))
        (when (buffer-live-p main-buf) (kill-buffer main-buf))
        (when (buffer-live-p side-buf) (kill-buffer side-buf))))))

(ert-deftest lispm-desktop-auth-test-service-install-opens-progress-ui ()
  "Installing the Auth service during setup opens the progress UI even on
subsequent starts."
  (require 'lispm-auth)
  (require 'lispm-desktop-assistant)
  (let ((noninteractive nil)
        (lispm-desktop-setup--in-progress t)
        (lispm-auth-service-program nil)
        (installed nil)
        (progress-shown nil))
    (cl-letf (((symbol-function 'lispm-auth--service-program)
               (lambda ()
                 (if installed "/service" (signal 'lispm-auth-unavailable nil))))
              ((symbol-function 'lispm-desktop-auth--existing-service-program) #'ignore)
              ((symbol-function 'lispm-desktop-assistant-ensure-progress)
               (lambda (&optional status) (setq progress-shown status)))
              ((symbol-function 'lispm-auth-install-service)
               (lambda () (setq installed t)))
              ((symbol-function 'redisplay) #'ignore))
      (should (equal (lispm-desktop-auth-ensure-service) "/service"))
      (should installed)
      (should (equal progress-shown "Installing LispM Auth service…")))))

(ert-deftest lispm-desktop-auth-test-service-update-prompts-and-falls-back ()
  "When an older Auth service exists, interactive startup asks Y/N and
keeps the existing binary when declined."
  (require 'lispm-auth)
  (require 'lispm-desktop-assistant)
  (let ((noninteractive nil)
        (lispm-auth-service-program nil)
        (prompted nil))
    (cl-letf (((symbol-function 'lispm-auth--service-program)
               (lambda ()
                 (or lispm-auth-service-program
                     (signal 'lispm-auth-unavailable nil))))
              ((symbol-function 'lispm-desktop-auth--existing-service-program)
               (lambda () "/existing/v0.2.0/lispm-auth-service"))
              ((symbol-function 'y-or-n-p)
               (lambda (prompt) (setq prompted prompt) nil))
              ((symbol-function 'lispm-auth-install-service)
               (lambda () (ert-fail "Should not force install when declined"))))
      (should (equal (lispm-desktop-auth-ensure-service)
                     "/existing/v0.2.0/lispm-auth-service"))
      (should (equal lispm-auth-service-program
                     "/existing/v0.2.0/lispm-auth-service"))
      (should prompted))))

(ert-deftest lispm-desktop-auth-test-confirm-update-modes ()
  "Desktop Mode (GUI/TUI) uses visual alert popups without overlapping the
setup progress window; Focus Mode uses y-or-n-p; setup buffers omit scroll bars."
  (require 'lispm-desktop-assistant)
  (require 'lispm-desktop-platinum-scroll)
  (require 'lispm-desktop-start-as)
  ;; 1. Desktop Mode with popup available -> calls lispm-ui-alert without opening progress window
  (let ((noninteractive nil)
        (lispm-desktop-setup--in-progress t)
        (lispm-desktop-started-as 'desktop)
        (progress-opened nil)
        (alert-called nil))
    (cl-letf (((symbol-function 'lispm-ui-popup-available-p) #'always)
              ((symbol-function 'frame-visible-p) #'always)
              ((symbol-function 'lispm-desktop-assistant-ensure-progress)
               (lambda (&rest _) (setq progress-opened t)))
              ((symbol-function 'lispm-ui-alert)
               (lambda (icon msg buttons &optional _detail)
                 (setq alert-called (list icon msg buttons))
                 'update)))
      (should (lispm-desktop-assistant-confirm-update
               "Update LispM Auth service to %s? " "v0.2.6"))
      (should-not progress-opened)
      (should (equal (car alert-called) 'note))
      (should (= (length (nth 2 alert-called)) 2))))
  ;; 2. Focus Mode -> calls y-or-n-p
  (let ((noninteractive nil)
        (lispm-desktop-started-as 'terminal)
        (yn-called nil))
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (prompt) (setq yn-called prompt) nil)))
      (should-not (lispm-desktop-assistant-confirm-update
                   "Update LispM Auth service to %s? " "v0.2.6"))
      (should yn-called)))
  ;; 3. Setup assistant and alert buffers do not receive Platinum scroll bars
  (dolist (name (list lispm-desktop-assistant-buffer-name
                      " *lispm-tty-alert*"
                      " *lispm-confirm-backdrop*"))
    (let ((buf (get-buffer-create name)))
      (unwind-protect
          (should (eq 'no (lispm-desktop-assistant--scroll-bar buf)))
        (kill-buffer buf)))))

(ert-deftest lispm-desktop-auth-test-apps-and-around-page-read-modes ()
  "Verify Solo App explicit app lists, Desktop on-demand dialog, Focus Mode, and TUI."
  ;; 1. Solo App (--lispm-hidden): explicit GIVEN is respected when no --lispm-app is set
  (let ((command-line-args '("emacs" "--lispm-hidden")))
    (should-not (lispm-desktop-auth--apps nil))
    (should (equal (lispm-desktop-auth--apps '(lispm)) '(lispm))))
  ;; 2. Focus Mode never opens a floating dialog in `lispm-desktop-auth--around-page-read'
  (let ((noninteractive nil)
        (lispm-auth-page-windowed t)
        (dialog-called nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'lispm-desktop-started-as-terminal-p) (lambda () t))
              ((symbol-function 'lispm-desktop-auth--call-in-dialog)
               (lambda (fn) (setq dialog-called t) (funcall fn))))
      (should (equal "pw"
                     (lispm-desktop-auth--around-page-read
                      (lambda (&rest _) "pw") "Prompt: " nil nil)))
      (should-not dialog-called)))
  ;; 3. Desktop Mode after setup opens a floating dialog even on the main screen frame
  (let ((noninteractive nil)
        (lispm-auth-page-windowed nil)
        (lispm-desktop-auth-started-hidden nil)
        (lispm-desktop--set-up t)
        (lispm-desktop-setup--in-progress nil)
        (lispm-desktop--screen (selected-frame))
        (dialog-called nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'lispm-desktop-started-as-terminal-p) (lambda () nil))
              ((symbol-function 'lispm-terminal-p) (lambda (&rest _) nil))
              ((symbol-function 'frame-parameter) (lambda (&rest _) nil))
              ((symbol-function 'lispm-desktop-auth--call-in-dialog)
               (lambda (fn) (setq dialog-called t) (funcall fn))))
      (should (equal "pw"
                     (lispm-desktop-auth--around-page-read
                      (lambda (&rest _) "pw") "Prompt: " nil nil)))
      (should dialog-called)))
  ;; 4. Desktop Mode resolves `lispm-desktop-apps-screen' when `lispm-desktop--screen' is nil
  (let ((noninteractive nil)
        (lispm-auth-page-windowed nil)
        (lispm-desktop-auth-started-hidden nil)
        (lispm-desktop--set-up t)
        (lispm-desktop-setup--in-progress nil)
        (lispm-desktop--screen nil)
        (dialog-called nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'lispm-desktop-apps-screen) #'selected-frame)
              ((symbol-function 'lispm-desktop-apps-hidden-p) (lambda (&rest _) nil))
              ((symbol-function 'lispm-desktop-started-as-terminal-p) (lambda () nil))
              ((symbol-function 'lispm-terminal-p) (lambda (&rest _) nil))
              ((symbol-function 'frame-parameter) (lambda (&rest _) nil))
              ((symbol-function 'lispm-desktop-auth--call-in-dialog)
               (lambda (fn) (setq dialog-called t) (funcall fn))))
      (should (equal "pw"
                     (lispm-desktop-auth--around-page-read
                      (lambda (&rest _) "pw") "Prompt: " nil nil)))
      (should dialog-called))))

(ert-deftest lispm-desktop-auth-test-auto-lock-triggers-lock-screen ()
  "When auto-lock locks the store in an interactive Desktop session, the lock screen opens."
  (let ((noninteractive nil)
        (lispm-desktop--set-up t)
        (lispm-desktop-setup--in-progress nil)
        (lispm-desktop-auth--locking nil)
        (locked t)
        (requires-pw t)
        (lock-screen-shown 0))
    (cl-letf (((symbol-function 'lispm-desktop-auth-started-hidden-p) (lambda () nil))
              ((symbol-function 'lispm-auth-locked-p) (lambda () locked))
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_) requires-pw))
              ((symbol-function 'lispm-desktop-auth--lock-screen)
               (lambda () (setq lock-screen-shown (1+ lock-screen-shown)))))
      (lispm-desktop-auth--on-auto-lock)
      (should (= lock-screen-shown 1))
      ;; If desktop does not require password, auto-lock leaves the UI unlocked
      ;; (on-demand prompts will use the floating dialog via `lispm-desktop-auth--around-page-read').
      (setq requires-pw nil)
      (lispm-desktop-auth--on-auto-lock)
      (should (= lock-screen-shown 1)))))

(ert-deftest lispm-desktop-auth-test-dialog-raises-above-modals ()
  "Auth floating dialog sets `top-visible' above modal forms and raises itself."
  (let ((noninteractive nil)
        (lispm-desktop-auth--minibuffer-password nil)
        (lispm-auth-password-function #'ignore)
        (lispm-desktop-form--modal-stack '(m1 m2))
        (captured-params nil)
        (actions nil)
        (fake-frame 'auth-dialog-frame)
        (fake-screen 'desktop-screen))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'lispm-desktop-apps-screen) (lambda () fake-screen))
              ((symbol-function 'lispm-desktop-auth-started-hidden-p) (lambda () nil))
              ((symbol-function 'framep) (lambda (f) (memq f (list fake-screen fake-frame))))
              ((symbol-function 'frame-live-p) (lambda (f) (memq f (list fake-screen fake-frame))))
              ((symbol-function 'frame-visible-p) (lambda (f) (eq f fake-screen)))
              ((symbol-function 'frame-pixel-width) (lambda (_) 1200))
              ((symbol-function 'frame-pixel-height) (lambda (_) 800))
              ((symbol-function 'lispm-desktop-auth--setup-page-palette) (lambda () nil))
              ((symbol-function 'lispm-ui-grey) (lambda (&rest _) "#dddddd"))
              ((symbol-function 'make-frame)
               (lambda (params) (setq captured-params params) fake-frame))
              ((symbol-function 'frame-root-window) (lambda (_) nil))
              ((symbol-function 'window-live-p) (lambda (_) nil))
              ((symbol-function 'lispm-ui-popup-set-size) #'ignore)
              ((symbol-function 'make-frame-visible)
               (lambda (f &rest _) (push (list 'visible f) actions)))
              ((symbol-function 'raise-frame)
               (lambda (f) (push (list 'raise f) actions)))
              ((symbol-function 'select-frame-set-input-focus)
               (lambda (f &rest _) (push (list 'focus f) actions)))
              ((symbol-function 'select-frame) #'ignore)
              ((symbol-function 'delete-frame) #'ignore)
              ((symbol-function 'select-window) #'ignore))
      (should (eq 'ok (lispm-desktop-auth--call-in-dialog-1 (lambda () 'ok))))
      (should (> (alist-get 'top-visible captured-params) (+ 30 (* 5 2))))
      (should (equal (nreverse actions)
                     `((visible ,fake-frame)
                       (raise ,fake-frame)
                       (focus ,fake-frame)))))))

(ert-deftest lispm-desktop-auth-test-cancelled-signals-distinct-user-error ()
  "Startup unlock cancellation signals `lispm-desktop-auth-cancelled' (a `user-error')."
  (should (memq 'user-error (get 'lispm-desktop-auth-cancelled 'error-conditions)))
  (let ((noninteractive nil)
        (lispm-desktop-auth--minibuffer-password nil))
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-desktop-auth-ensure-service) (lambda () "/service"))
              ((symbol-function 'lispm-auth-start-apps) (lambda (_) nil))
              ((symbol-function 'lispm-auth-start-app) (lambda (_ &optional _) nil))
              ((symbol-function 'lispm-auth-locked-p) (lambda () t))
              ((symbol-function 'lispm-auth-store-exists-p) (lambda () t))
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_) t))
              ((symbol-function 'lispm-desktop-auth--open-startup-store) #'ignore))
      (should-error (lispm-desktop-auth-setup) :type 'lispm-desktop-auth-cancelled)
      (should-error (lispm-desktop-auth-setup) :type 'user-error)
      (should-error (lispm-desktop-auth-start-lispm) :type 'lispm-desktop-auth-cancelled))))

(ert-deftest lispm-desktop-auth-test-reset-store-translations-and-command ()
  "Store reset strings translate cleanly and `lispm-desktop-auth-reset-store' delegates."
  (let ((lispm-desktop-language "zh-Hans")
        (reset-calls 0))
    (should (equal (lispm-desktop-auth--tr "C-r resets the store") "C-r 重置密钥库"))
    (should (equal (lispm-desktop-auth--tr "LispM Auth: store reset cancelled.")
                   "LispM Auth：已取消重置密钥库。"))
    (should (equal (lispm-desktop-auth--tr "LispM Auth: the secret store has been reset.")
                   "LispM Auth：密钥库已重置。"))
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-auth-store-exists-p) (lambda () t))
              ((symbol-function 'lispm-auth-reset-store)
               (lambda () (setq reset-calls (1+ reset-calls)) t)))
      (should (lispm-desktop-auth--page-resettable-p '(:stage single :reset t)))
      (should-not (lispm-desktop-auth--page-resettable-p '(:stage new)))
      (lispm-desktop-auth-reset-store)
      (should (= reset-calls 1)))))

(ert-deftest lispm-desktop-auth-test-fullscreen-lock-over-session-split-and-strip ()
  "Full-screen lock replaces a 2-column `[Session | File]' split and `*Emacs*'
strip with a single sole ` *LispM Password*' window, suppresses chrome
re-insertion while locked, and restores the split on unlock."
  (require 'lispm-auth)
  (require 'lispm-desktop-interface)
  (require 'lispm-desktop-editor)
  (lispm-desktop-auth-ensure)
  (save-window-excursion
    (set-frame-size (selected-frame) 120 36)
    (delete-other-windows)
    (let* ((display-buffer-alist
            '((lispm-desktop-main-area--astray-p lispm-desktop-main-area-display-file)
              (lispm-desktop-main-area--session-p lispm-desktop-main-area-display-session)))
           (switch-to-buffer-obey-display-actions t)
           (switch-to-buffer-in-dedicated-window 'pop)
           (session-buf (get-buffer-create " *test-session-chat*"))
           (file-buf (get-buffer-create " *test-edited-file*"))
           (strip-buf (get-buffer-create lispm-desktop-editor-strip-buffer-name))
           (page-buf (get-buffer-create " *LispM Password*"))
           (tmp-file (make-temp-file "lispm-lock-split-test-")))
      (unwind-protect
          (progn
            (with-current-buffer session-buf
              (setq-local lispm-desktop-conversation-buffer t))
            (with-current-buffer file-buf
              (setq buffer-file-name tmp-file))
            (with-current-buffer strip-buf
              (lispm-desktop-editor-strip-mode))
            (let* ((left-win (selected-window))
                   (right-win (split-window left-win nil 'right)))
              (set-window-buffer left-win session-buf)
              (set-window-buffer right-win file-buf)
              (display-buffer-in-side-window
               strip-buf '((side . top) (slot . 0) (window-height . 2) (dedicated . t)
                           (window-parameters (no-delete-other-windows . t)
                                              (no-other-window . t))))
              (select-window left-win)
              (should (= (length (window-list nil 'no-mini)) 3))
              ;; `lispm-desktop-main-area--astray-p' must exclude Auth and installer screens
              ;; even when `display-buffer-same-window' is requested from a session window.
              (with-current-buffer page-buf
                (lispm-auth-page-mode))
              (should-not (lispm-desktop-main-area--astray-p
                           page-buf '(display-buffer-same-window)))
              (let ((inst-buf (get-buffer-create " *LispM installation*"))
                    (asst-buf (get-buffer-create " *LispM Setup Assistant*")))
                (unwind-protect
                    (progn
                      (should-not (lispm-desktop-main-area--astray-p
                                   inst-buf '(display-buffer-same-window)))
                      (should-not (lispm-desktop-main-area--astray-p
                                   asst-buf '(display-buffer-same-window))))
                  (kill-buffer inst-buf)
                  (kill-buffer asst-buf)))
              ;; Trigger full-screen lock page show.
              (let ((noninteractive nil)
                    (lispm-auth-page-windowed nil)
                    (lispm-desktop-auth--locking t)
                    (page (list :buffer page-buf :frame nil
                                :window-configuration nil
                                :frame-parameters nil
                                :password "" :first nil :stage 'single)))
                (cl-letf (((symbol-function 'redisplay) #'ignore))
                  (lispm-auth--page-show page))
                (should (= (length (window-list nil 'no-mini)) 1))
                (should (eq (window-buffer (selected-window)) page-buf))
                (should-not (get-buffer-window strip-buf))
                ;; `lispm-desktop-editor--keep-chrome' must NOT re-add `*Emacs*' while locked
                ;; or while ` *LispM Password*' is displayed on the frame.
                (cl-letf (((symbol-function 'lispm-desktop-editor--in-workspace-p) #'always)
                          ((symbol-function 'lispm-desktop-apps-screen-p) #'always))
                  (lispm-desktop-editor--keep-chrome)
                  (should (= (length (window-list nil 'no-mini)) 1))
                  (should-not (get-buffer-window strip-buf))
                  (let ((lispm-desktop-auth--locking nil))
                    (lispm-desktop-editor--keep-chrome)
                    (should (= (length (window-list nil 'no-mini)) 1))
                    (should-not (get-buffer-window strip-buf))))
                ;; Unlocking restores both the 2-column split and `*Emacs*' strip.
                (lispm-auth--page-hide page)
                (should (= (length (window-list nil 'no-mini)) 3))
                (should (window-live-p (get-buffer-window session-buf)))
                (should (window-live-p (get-buffer-window file-buf)))
                (should (window-live-p (get-buffer-window strip-buf))))))
        (ignore-errors (delete-file tmp-file))
        (dolist (b (list page-buf strip-buf file-buf session-buf))
          (when (buffer-live-p b)
            (with-current-buffer b (set-buffer-modified-p nil))
            (kill-buffer b)))))))

(ert-deftest lispm-desktop-auth-test-on-demand-prompt-uses-dialog-across-frames ()
  "After desktop setup, on-demand password prompts open in the modal dialog
even from Coherence or non-screen frames, while fullscreen lock stays fullscreen."
  (let ((noninteractive nil)
        (lispm-auth-page-windowed nil)
        (lispm-desktop--set-up t)
        (lispm-desktop-setup--in-progress nil)
        (lispm-desktop--screen 'main-screen)
        (dialog-calls 0))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'selected-frame) (lambda () 'coherence-window-frame))
              ((symbol-function 'lispm-desktop-auth-started-hidden-p) (lambda () nil))
              ((symbol-function 'lispm-desktop-started-as-terminal-p) (lambda () nil))
              ((symbol-function 'lispm-terminal-p) (lambda (&rest _) nil))
              ((symbol-function 'frame-parameter)
               (lambda (f key)
                 (and (eq f 'coherence-window-frame)
                      (eq key 'lispm-desktop-out)
                      'main-screen)))
              ((symbol-function 'lispm-desktop-auth--call-in-dialog)
               (lambda (fn) (setq dialog-calls (1+ dialog-calls)) (funcall fn))))
      (should (equal "pw"
                     (lispm-desktop-auth--around-page-read
                      (lambda (&rest _) "pw") "Prompt: " nil nil)))
      (should (= dialog-calls 1))
      ;; Fullscreen lock (`lispm-auth--force-fullscreen' or `lispm-desktop-auth--locking')
      ;; bypasses the 520x240 dialog.
      (let ((lispm-auth--force-fullscreen t))
        (lispm-desktop-auth--around-page-read
         (lambda (&rest _) "pw") "Prompt: " nil nil))
      (should (= dialog-calls 1)))))

(ert-deftest lispm-desktop-auth-test-lock-screen-hides-descendants-and-coherence ()
  "Locking hides descendant child frames and app windows, temporarily unhides
a Coherence-hidden screen with `tab-bar-lines' 0, and restores them on unlock."
  (let* ((noninteractive nil)
         (locked t)
         (screen 'desktop-screen)
         (app-win 'coherence-app)
         (strip-child 'control-strip-frame)
         (scroll-child 'scrollbar-frame)
         (visibility (list (cons screen 'icon)
                           (cons app-win t)
                           (cons strip-child t)
                           (cons scroll-child t)))
         (params (list (cons screen
                             (list (cons 'lispm-desktop-hidden '(:undecorated t))
                                   (cons 'undecorated nil)
                                   (cons 'tab-bar-lines 1)))))
         (during-lock nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'selected-frame) (lambda () app-win))
              ((symbol-function 'lispm-desktop-auth--screen) (lambda () screen))
              ((symbol-function 'framep)
               (lambda (f) (memq f (list screen app-win strip-child scroll-child))))
              ((symbol-function 'frame-live-p)
               (lambda (f) (memq f (list screen app-win strip-child scroll-child))))
              ((symbol-function 'frame-list)
               (lambda () (list screen app-win strip-child scroll-child)))
              ((symbol-function 'frame-parent)
               (lambda (f) (and (memq f (list strip-child scroll-child)) screen)))
              ((symbol-function 'frame-visible-p)
               (lambda (f) (alist-get f visibility)))
              ((symbol-function 'frame-parameter)
               (lambda (f k) (alist-get k (alist-get f params))))
              ((symbol-function 'set-frame-parameter)
               (lambda (f k v) (setf (alist-get k (alist-get f params)) v)))
              ((symbol-function 'make-frame-visible)
               (lambda (f) (setf (alist-get f visibility) t)))
              ((symbol-function 'make-frame-invisible)
               (lambda (f &rest _) (setf (alist-get f visibility) nil)))
              ((symbol-function 'iconify-frame)
               (lambda (f) (setf (alist-get f visibility) 'icon)))
              ((symbol-function 'raise-frame) #'ignore)
              ((symbol-function 'select-frame-set-input-focus) #'ignore)
              ((symbol-function 'select-frame) #'ignore)
              ((symbol-function 'lispm-desktop-apps-windows) (lambda (_) (list app-win)))
              ((symbol-function 'lispm-desktop-platinum-hide-window)
               (lambda (f) (setf (alist-get f visibility) nil)))
              ((symbol-function 'lispm-desktop-platinum-show-window)
               (lambda (f) (setf (alist-get f visibility) t)))
              ((symbol-function 'lispm-desktop-started-as-terminal-p) (lambda () nil))
              ((symbol-function 'lispm-terminal-p) (lambda (&rest _) nil))
              ((symbol-function 'lispm-auth-locked-p) (lambda () locked))
              ((symbol-function 'lispm-auth-unlock-fullscreen)
               (lambda ()
                 (setq during-lock
                       (list :screen-visible (alist-get screen visibility)
                             :hidden-param (alist-get 'lispm-desktop-hidden
                                                      (alist-get screen params))
                             :tab-bar (alist-get 'tab-bar-lines
                                                 (alist-get screen params))
                             :app-visible (alist-get app-win visibility)
                             :strip-visible (alist-get strip-child visibility)
                             :scroll-visible (alist-get scroll-child visibility))
                       locked nil))))
      (lispm-desktop-auth--lock-screen)
      ;; During lock: screen unhidden, Coherence marker suspended, tab-bar 0, all children hidden.
      (should (equal during-lock
                     '(:screen-visible t :hidden-param nil :tab-bar 0
                       :app-visible nil :strip-visible nil :scroll-visible nil)))
      ;; After unlock: Coherence iconified state, tab-bar-lines, app window and children restored.
      (should (eq (alist-get screen visibility) 'icon))
      (should (equal (alist-get 'lispm-desktop-hidden (alist-get screen params))
                     '(:undecorated t)))
      (should (eql (alist-get 'tab-bar-lines (alist-get screen params)) 1))
      (should (eq (alist-get app-win visibility) t))
      (should (eq (alist-get strip-child visibility) t))
      (should (eq (alist-get scroll-child visibility) t)))))

(ert-deftest lispm-desktop-auth-test-fullscreen-lock-restores-dark-frame-colors ()
  "Full-screen lock on a visible graphic frame saves and restores dark-theme
`background-color', `foreground-color', and `fringe' when the page closes."
  (require 'lispm-auth)
  (lispm-desktop-auth-ensure)
  (save-window-excursion
    (let* ((noninteractive nil)
           (lispm-auth-page-windowed nil)
           (frame (selected-frame))
           (params (list (cons 'background-color "#282a36")
                         (cons 'foreground-color "#f8f8f2")))
           (fringe-bg "#282a36")
           (page (list :buffer nil :frame nil
                       :window-configuration nil
                       :frame-parameters nil
                       :password "" :first nil :stage 'single)))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                ((symbol-function 'frame-visible-p) (lambda (&rest _) t))
                ((symbol-function 'frame-parent) (lambda (&rest _) nil))
                ((symbol-function 'frame-parameter)
                 (lambda (_f k) (alist-get k params)))
                ((symbol-function 'set-frame-parameter)
                 (lambda (_f k v) (setf (alist-get k params) v)))
                ((symbol-function 'face-background)
                 (lambda (&rest _) fringe-bg))
                ((symbol-function 'set-face-background)
                 (lambda (_face color &rest _) (setq fringe-bg color)))
                ((symbol-function 'set-face-attribute) #'ignore)
                ((symbol-function 'lispm-auth--page-redraw) #'ignore)
                ((symbol-function 'redisplay) #'ignore))
        (unwind-protect
            (progn
              (lispm-auth--page-show page)
              (should-not (equal (alist-get 'background-color params) "#282a36"))
              (lispm-auth--page-hide page)
              (should (equal (alist-get 'background-color params) "#282a36"))
              (should (equal (alist-get 'foreground-color params) "#f8f8f2"))
              (should (equal fringe-bg "#282a36")))
          (when-let* ((b (get-buffer " *LispM Password*")))
            (kill-buffer b)))))))

(ert-deftest lispm-desktop-auth-test-prompt-active-blocks-assistant-and-installer ()
  "Background package refreshes during startup unlock never displace
` *LispM Password*' with Setup Assistant or the early installer screen."
  (require 'lispm-desktop-assistant)
  (require 'lispm-desktop-installer-screen)
  (save-window-excursion
    (delete-other-windows)
    (let ((noninteractive nil)
          (lispm-desktop-setup--in-progress t)
          (lispm-desktop-assistant--setup-stage "Preparing password protection")
          (page-buf (get-buffer-create " *LispM Password*"))
          (refreshed nil))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) page-buf)
            (should (lispm-desktop-auth-prompt-active-p))
            (cl-letf (((symbol-function 'daemonp) (lambda () nil))
                      ((symbol-function 'terminal-name) (lambda (&rest _) "ns"))
                      ((symbol-function 'lispm-desktop-assistant--focus-mode-p) (lambda () nil))
                      ((symbol-function 'lispm-desktop-assistant-available-p) (lambda () t)))
              (lispm-desktop-assistant--package-operation
               (lambda (&rest _) (setq refreshed t) 'ok) t)
              (lispm-desktop-assistant-ensure-progress "Preparing password protection")
              (lispm-desktop-installer-screen-ensure "Refreshing software sources..."))
            (should refreshed)
            (should (eq (window-buffer (selected-window)) page-buf))
            (should-not (get-buffer lispm-desktop-assistant-buffer-name))
            (should-not lispm-desktop-installer-screen--active))
        (lispm-desktop-assistant-close)
        (lispm-desktop-installer-screen-stop)
        (when (buffer-live-p page-buf)
          (kill-buffer page-buf))))))

(ert-deftest lispm-desktop-auth-test-background-timers-defer-while-auth-or-setup-active ()
  "Software Update and App Store background timers defer while setup or
an Auth prompt is active, and run once unlocked."
  (require 'lispm-desktop-update)
  (cl-letf (((symbol-function 'lispm-desktop-deps--requirements) #'ignore)
            ((symbol-function 'lispm-desktop-deps-ensure) #'ignore)
            ((symbol-function 'lispm-desktop-deps-ensure-auth) #'ignore))
    (require 'lispm-desktop-store)
    (require 'lispm-desktop))
  (let ((noninteractive nil)
        (lispm-desktop-update-check-automatically t)
        (lispm-desktop-update--checking nil)
        (lispm-desktop-update--checked nil)
        (lispm-desktop-auth--prompting t)
        (lispm-desktop-setup--in-progress nil)
        (checked 0)
        (store-ran 0)
        (scheduled nil)
        (idle-scheduled nil))
    (cl-letf (((symbol-function 'lispm-desktop-update-check)
               (lambda (&rest _) (setq checked (1+ checked))))
              ((symbol-function 'lispm-desktop-store--pending-defaults)
               (lambda () (setq store-ran (1+ store-ran)) nil))
              ((symbol-function 'run-at-time)
               (lambda (secs repeat fn &rest args)
                 (push (list secs repeat fn args) scheduled)
                 'mock-timer))
              ((symbol-function 'run-with-idle-timer)
               (lambda (secs repeat fn &rest args)
                 (push (list secs repeat fn args) idle-scheduled)
                 'mock-idle-timer)))
      (lispm-desktop-update--tick)
      (lispm-desktop-update--offer nil)
      (lispm-desktop-store--start-defaults)
      (should (= checked 0))
      (should (= store-ran 0))
      (should (= (length scheduled) 1))
      (should (= (length idle-scheduled) 2))
      (let ((lispm-desktop-auth--prompting nil))
        (lispm-desktop-update--tick)
        (lispm-desktop-store--start-defaults)
        (should (= checked 1))
        (should (= store-ran 1))))
    (let ((lispm-desktop-update--timer (run-at-time 3600 nil #'ignore)))
      (unwind-protect
          (progn
            (lispm-desktop--clear-startup-hooks)
            (should-not lispm-desktop-update--timer))
        (when (timerp lispm-desktop-update--timer)
          (cancel-timer lispm-desktop-update--timer))))))

(ert-deftest lispm-desktop-auth-test-will-prompt-p-gates-early-reveal ()
  "Return non-nil only when Auth will prompt interactively on a visible frame."
  (let ((lispm-desktop-auth-apps '(desktop)))
    (cl-letf (((symbol-function 'lispm-desktop-auth-started-hidden-p) (lambda () nil))
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_app) t))
              ((symbol-function 'lispm-auth-locked-p) (lambda () t)))
      ;; Batch mode never prompts interactively.
      (let ((noninteractive t))
        (should-not (lispm-desktop-auth-will-prompt-p)))
      ;; Interactive, non-hidden, password required, and locked -> prompts.
      (let ((noninteractive nil))
        (should (lispm-desktop-auth-will-prompt-p))))
    ;; Unlocked store -> no prompt.
    (cl-letf (((symbol-function 'lispm-desktop-auth-started-hidden-p) (lambda () nil))
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_app) t))
              ((symbol-function 'lispm-auth-locked-p) (lambda () nil)))
      (let ((noninteractive nil))
        (should-not (lispm-desktop-auth-will-prompt-p))))
    ;; App does not require a password -> no prompt.
    (cl-letf (((symbol-function 'lispm-desktop-auth-started-hidden-p) (lambda () nil))
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_app) nil))
              ((symbol-function 'lispm-auth-locked-p) (lambda () t)))
      (let ((noninteractive nil))
        (should-not (lispm-desktop-auth-will-prompt-p))))
    ;; Started hidden -> no prompt on the desktop frame.
    (cl-letf (((symbol-function 'lispm-desktop-auth-started-hidden-p) (lambda () t))
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_app) t))
              ((symbol-function 'lispm-auth-locked-p) (lambda () t)))
      (let ((noninteractive nil))
        (should-not (lispm-desktop-auth-will-prompt-p))))))

(ert-deftest lispm-desktop-auth-test-reveal-for-auth-replaces-scratch-before-reveal ()
  "Replace `*scratch*' with the desktop background before revealing for Auth."
  (cl-letf (((symbol-function 'lispm-desktop-deps--requirements) #'ignore)
            ((symbol-function 'lispm-desktop-deps-ensure) #'ignore)
            ((symbol-function 'lispm-desktop-deps-ensure-auth) #'ignore))
    (require 'lispm-desktop))
  (let ((scratch (get-buffer-create "*scratch*"))
        (bg (generate-new-buffer " *Desktop Background Test*"))
        (buffer-at-reveal nil))
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) scratch)
          (cl-letf (((symbol-function 'lispm-desktop-empty-buffer) (lambda () bg))
                    ((symbol-function 'lispm-desktop-early-reveal-frame)
                     (lambda ()
                       (setq buffer-at-reveal (window-buffer (selected-window))))))
            (lispm-desktop--reveal-for-auth)
            (should (eq buffer-at-reveal bg))
            (should (eq (window-buffer (selected-window)) bg))))
      (when (buffer-live-p bg)
        (kill-buffer bg)))))

(ert-deftest lispm-desktop-auth-test-blocks-emacsclient-while-locked ()
  "Reject `emacsclient' server requests while `lispm-desktop-auth--locking' is non-nil."
  (require 'server)
  (let ((orig-called 0)
        (sent nil)
        (deleted nil))
    (cl-letf (((symbol-function 'server-send-string)
               (lambda (_proc s) (push s sent)))
              ((symbol-function 'process-live-p)
               (lambda (_proc) t))
              ((symbol-function 'delete-process)
               (lambda (proc) (push proc deleted))))
      ;; While locked: reject with -error and close client process without calling orig.
      (let ((lispm-desktop-auth--locking t))
        (lispm-desktop-auth--guard-server-filter
         (lambda (_p _s) (setq orig-called (1+ orig-called)))
         'mock-client-proc
         "-eval (message \"pwned\")\n")
        (should (= orig-called 0))
        (should (= (length sent) 1))
        (should (string-prefix-p "-error " (car sent)))
        (should (equal deleted '(mock-client-proc))))
      ;; While unlocked: pass straight through to orig.
      (let ((lispm-desktop-auth--locking nil))
        (lispm-desktop-auth--guard-server-filter
         (lambda (_p _s) (setq orig-called (1+ orig-called)))
         'mock-client-proc
         "-eval (+ 1 2)\n")
        (should (= orig-called 1))))))

(ert-deftest lispm-desktop-auth-test-background-lock-does-not-steal-focus ()
  "Auto-locking while another OS app is focused must not raise or focus Emacs."
  (let* ((noninteractive nil)
         (screen 'desktop-screen)
         (focused-calls nil)
         (raised-calls nil)
         (bg-flag-during-lock nil)
         (locked t))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'selected-frame) (lambda () screen))
              ((symbol-function 'lispm-desktop-auth--screen) (lambda () screen))
              ((symbol-function 'framep) (lambda (f) (eq f screen)))
              ((symbol-function 'frame-live-p) (lambda (f) (eq f screen)))
              ((symbol-function 'frame-list) (lambda () (list screen)))
              ((symbol-function 'frame-parent) (lambda (_f) nil))
              ((symbol-function 'frame-visible-p) (lambda (_f) 'icon))
              ((symbol-function 'frame-focus-state) (lambda (_f) nil))
              ((symbol-function 'frame-parameter) (lambda (_f _k) nil))
              ((symbol-function 'set-frame-parameter) #'ignore)
              ((symbol-function 'make-frame-visible) #'ignore)
              ((symbol-function 'iconify-frame) #'ignore)
              ((symbol-function 'raise-frame)
               (lambda (f) (push f raised-calls)))
              ((symbol-function 'select-frame-set-input-focus)
               (lambda (f &rest _) (push f focused-calls)))
              ((symbol-function 'select-frame) #'ignore)
              ((symbol-function 'lispm-desktop-apps-windows) (lambda (_) nil))
              ((symbol-function 'lispm-desktop-started-as-terminal-p) (lambda () nil))
              ((symbol-function 'lispm-terminal-p) (lambda (&rest _) nil))
              ((symbol-function 'lispm-auth-locked-p) (lambda () locked))
              ((symbol-function 'lispm-auth-unlock-fullscreen)
               (lambda ()
                 (setq bg-flag-during-lock lispm-desktop-auth--background-lock
                       locked nil))))
      (lispm-desktop-auth--lock-screen)
      (should bg-flag-during-lock)
      (should (null raised-calls))
      (should (null focused-calls)))))

(ert-deftest lispm-desktop-auth-test-foreground-lock-focuses-screen ()
  "Locking while LispM holds OS focus raises and focuses the lock screen."
  (let* ((noninteractive nil)
         (screen 'desktop-screen)
         (focused-calls nil)
         (raised-calls nil)
         (bg-flag-during-lock 'unset)
         (locked t))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'selected-frame) (lambda () screen))
              ((symbol-function 'lispm-desktop-auth--screen) (lambda () screen))
              ((symbol-function 'framep) (lambda (f) (eq f screen)))
              ((symbol-function 'frame-live-p) (lambda (f) (eq f screen)))
              ((symbol-function 'frame-list) (lambda () (list screen)))
              ((symbol-function 'frame-parent) (lambda (_f) nil))
              ((symbol-function 'frame-visible-p) (lambda (_f) 'icon))
              ((symbol-function 'frame-focus-state) (lambda (_f) t))
              ((symbol-function 'frame-parameter) (lambda (_f _k) nil))
              ((symbol-function 'set-frame-parameter) #'ignore)
              ((symbol-function 'make-frame-visible) #'ignore)
              ((symbol-function 'iconify-frame) #'ignore)
              ((symbol-function 'raise-frame)
               (lambda (f) (push f raised-calls)))
              ((symbol-function 'select-frame-set-input-focus)
               (lambda (f &rest _) (push f focused-calls)))
              ((symbol-function 'select-frame) #'ignore)
              ((symbol-function 'lispm-desktop-apps-windows) (lambda (_) nil))
              ((symbol-function 'lispm-desktop-started-as-terminal-p) (lambda () nil))
              ((symbol-function 'lispm-terminal-p) (lambda (&rest _) nil))
              ((symbol-function 'lispm-auth-locked-p) (lambda () locked))
              ((symbol-function 'lispm-auth-unlock-fullscreen)
               (lambda ()
                 (setq bg-flag-during-lock lispm-desktop-auth--background-lock
                       locked nil))))
      (lispm-desktop-auth--lock-screen)
      (should-not bg-flag-during-lock)
      (should (equal raised-calls (list screen)))
      (should (memq screen focused-calls)))))

(provide 'lispm-desktop-auth-test)
;;; lispm-desktop-auth-test.el ends here
