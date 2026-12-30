;;; lispm-office-test.el --- Built-in Office view tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Loaded after `lispm-test.el'.  Covers `lispm-office-scope',
;; `lispm-office-actions', `lispm-office-inspect', and `lispm-office',
;; including default-on dispatch, header tabs, hit-testing, and zero idle cost.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-office)

(setq native-comp-enable-subr-trampolines nil)
(when (boundp 'comp-enable-subr-trampolines)
  (setq comp-enable-subr-trampolines nil))

(defmacro lispm-office-test--isolated (&rest body)
  "Run BODY with isolated Office buffers, layout file, and hooks."
  (declare (indent 0))
  `(let ((saved-enabled lispm-office-enabled)
         (saved-tabs lispm-office-show-tabs)
         (lispm-office-layout-file nil)
         (lispm-office-display-function #'ignore)
         (lispm-agents-work-display-function #'ignore)
         (lispm-agents-show-function #'ignore)
         (lispm-agents-root-cache (make-hash-table :test #'equal))
         (lispm-agents-roster-change-functions nil)
         (window-state-change-hook nil))
     (unwind-protect
         (progn
           (setq lispm-office-enabled t
                 lispm-office-show-tabs t)
           (lispm-office--apply-enabled)
           ,@body)
       (dolist (buf (copy-sequence lispm-office--buffers))
         (when (buffer-live-p buf) (kill-buffer buf)))
       (dolist (buf (copy-sequence lispm-office-inspect--buffers))
         (when (buffer-live-p buf) (kill-buffer buf)))
       (when (timerp lispm-office--timer)
         (cancel-timer lispm-office--timer)
         (setq lispm-office--timer nil))
       (setq lispm-office-enabled saved-enabled
             lispm-office-show-tabs saved-tabs)
       (lispm-office--apply-enabled))))

(ert-deftest lispm-office-test-scope-and-identities ()
  "Scope filtering shares work semantics and yields valid scene records."
  (lispm-test-with-peers
    (lispm-office-test--isolated
      (let* ((agent (lispm-start 'assistant project))
             (other (lispm-start 'assistant (expand-file-name "~")))
             (chat (lispm-chat agent))
             (terminal (lispm-test--peer 'mute project))
             (unclaimed (generate-new-buffer "*codex:unclaimed*"))
             (lispm-agents-terminal-modes '(fundamental-mode eat-mode))
             (lispm-agents-terminal-live-p-function #'buffer-live-p))
        (unwind-protect
            (progn
              (with-current-buffer unclaimed
                (setq default-directory project
                      lispm-agents-buffer-agent 'codex))
              (lispm-register-character 'office-bot :title "Office Bot")
              (setf (lispm-agent-character agent) 'office-bot)
              (let* ((scoped (lispm-office-scope-records
                              (directory-file-name project)))
                     (all (lispm-office-scope-records nil))
                     (agent-key (list 'lispm (lispm-agent-id agent)))
                     (other-key (list 'lispm (lispm-agent-id other)))
                     (rec (lispm-office-scope-find-record agent-key scoped)))
                (should rec)
                (should (lispm-ui-scene-key-p (plist-get rec :key)))
                (should (equal (plist-get rec :name) "Office Bot"))
                (should (eq (lispm-office-scope-conversation-buffer agent-key scoped) chat))
                (should-not (lispm-office-scope-find-record other-key scoped))
                (should (lispm-office-scope-find-record other-key all))
                (should (seq-some (lambda (r) (eq (plist-get r :buffer) terminal)) scoped))
                (should (seq-every-p (lambda (r) (lispm-ui-scene-key-p (plist-get r :key)))
                                     scoped))))
          (when (buffer-live-p unclaimed) (kill-buffer unclaimed)))))))

(ert-deftest lispm-office-test-actions-dispatch ()
  "Office action handlers validate targets and delegate cleanly."
  (lispm-test-with-peers
    (lispm-office-test--isolated
      (let* ((agent (lispm-start 'assistant project))
             (key (list 'lispm (lispm-agent-id agent)))
             (terminal (lispm-test--peer 'mute project))
             (tkey (lispm-agents-roster-key terminal))
             (shown nil)
             (told nil)
             (approved nil)
             (aborted nil)
             (inspected nil)
             (pasted nil))
        (cl-letf (((symbol-function 'lispm-agents-show)
                   (lambda (buf) (setq shown buf)))
                  ((symbol-function 'lispm-tell)
                   (lambda (target text &rest _) (setq told (list target text))))
                  ((symbol-function 'lispm-approve-for)
                   (lambda (target &optional _) (setq approved target)))
                  ((symbol-function 'lispm-abort)
                   (lambda (&optional target) (setq aborted target)))
                  ((symbol-function 'lispm-agents-terminal-submit)
                   (lambda (buf text) (setq pasted (list buf text)))))
          (lispm-office-action-dispatch 'open-chat key)
          (should (eq shown (lispm-chat agent)))
          (lispm-office-action-send-message key "Run checks")
          (should (equal told (list agent "Run checks")))
          (lispm-office-action-dispatch 'approve key)
          (should (eq approved agent))
          (lispm-office-action-dispatch 'abort key)
          (should (eq aborted agent))
          (lispm-office-action-dispatch 'inspect key (lambda (k) (setq inspected k)))
          (should (equal inspected key))
          (when tkey
            (lispm-office-action-send-message tkey "Status?")
            (should (equal pasted (list terminal "Status?")))))
        (should-error (lispm-office-action-open-chat '(lispm "missing-id"))
                      :type 'user-error)))))

(ert-deftest lispm-office-test-inspector-tabs-and-lazy-observer ()
  "Inspector renders all four tabs and detaches its observer on buffer kill."
  (lispm-test-env
    (lispm-office-test--isolated
      (let* ((agent (lispm-start 'assistant project))
             (key (list 'lispm (lispm-agent-id agent))))
        (should-not lispm-agents-roster-change-functions)
        (let ((buf (lispm-office-inspect-open key)))
          (should (buffer-live-p buf))
          (should (memq #'lispm-office-inspect--changed
                        lispm-agents-roster-change-functions))
          (with-current-buffer buf
            (should (derived-mode-p 'lispm-office-inspect-mode))
            (should (string-match-p "Kind:[[:space:]]+lispm" (buffer-string)))
            (dolist (spec '((mailbox . "No queued messages")
                            (calls . "No pending tool calls")
                            (activity . "#")
                            (overview . "Session:")))
              (lispm-office-inspect-select-tab (car spec))
              (should (eq lispm-office-inspect--tab (car spec)))
              (should (string-match-p (cdr spec) (buffer-string)))))
          (kill-buffer buf)
          (should-not (memq #'lispm-office-inspect--changed
                            lispm-agents-roster-change-functions)))))))

(ert-deftest lispm-office-test-mode-frame-persistence-and-lifecycle ()
  "Office composes immutable frames, toggles scope, persists, and cleans up."
  (lispm-test-env
    (let* ((dir (make-temp-file "lispm-office-seats-" t))
           (seats-file (expand-file-name "seats.eld" dir)))
      (unwind-protect
          (lispm-office-test--isolated
            (let* ((lispm-office-layout-file seats-file)
                   (agent (lispm-start 'assistant project))
                   (key (list 'lispm (lispm-agent-id agent)))
                   (buf nil))
              (setf (lispm-agent-state agent) 'acting)
              (setq buf (lispm-agents-open-project project))
              (should (buffer-live-p buf))
              (with-current-buffer buf
                (should (derived-mode-p 'lispm-office-mode))
                (should (equal lispm-office-scope (directory-file-name project)))
                (should (equal lispm-agents-work-directory (directory-file-name project)))
                (should (lispm-ui-scene-frame-p lispm-office--frame))
                (should (equal (lispm-ui-scene-hit-test
                                lispm-office--frame
                                (let* ((proj (lispm-ui-scene-frame-projection lispm-office--frame))
                                       (approve (car (lispm-ui-scene-frame-docket-hits
                                                      lispm-office--frame))))
                                  (if approve
                                      (* (plist-get proj :scale)
                                         (- (+ (plist-get approve :x) 2) (plist-get proj :x)))
                                    -1))
                                (let* ((proj (lispm-ui-scene-frame-projection lispm-office--frame))
                                       (approve (car (lispm-ui-scene-frame-docket-hits
                                                      lispm-office--frame))))
                                  (if approve
                                      (* (plist-get proj :scale)
                                         (- (+ (plist-get approve :y) 2) (plist-get proj :y)))
                                    -1)))
                               (when-let* ((first (car (lispm-ui-scene-frame-docket-hits
                                                        lispm-office--frame))))
                                 (list :action (plist-get first :action) :key key))))
                ;; Scope toggles to All Projects and back cleanly even under another default-directory.
                (let ((default-directory temporary-file-directory))
                  (lispm-office-toggle-scope)
                  (should (null lispm-office-scope))
                  (lispm-office-toggle-scope)
                  (should (equal lispm-office-scope (directory-file-name project))))
                (lispm-office-compact))
              (should (file-exists-p seats-file))
              (should (lispm-ui-scene-read seats-file))
              (should (timerp lispm-office--timer))
              (should (memq #'lispm-office--roster-changed
                            lispm-agents-roster-change-functions))
              (kill-buffer buf)
              (should-not lispm-office--buffers)
              (should-not lispm-office--timer)
              (should-not (memq #'lispm-office--roster-changed
                                lispm-agents-roster-change-functions))))
        (delete-directory dir t)))))

(defun lispm-office-test--members (root count)
  "Make COUNT isolated idle members in ROOT."
  (cl-loop for i from 1 to count
           collect (list :key (list 'demo (format "task-%d" i))
                         :name (format "Task %d" i)
                         :kind 'demo :root root :alive t :status '(:state idle))))

(defun lispm-office-test--fits-p (size)
  "Return non-nil if the scene's hit-test projection fits SIZE."
  (let ((projection (lispm-ui-scene-frame-projection lispm-office--frame)))
    (and (<= (plist-get projection :pixel-width) (+ (car size) 0.001))
         (<= (plist-get projection :pixel-height) (+ (cdr size) 0.001)))))

(ert-deftest lispm-office-test-fits-displayed-pane-and-refits-static-scene ()
  "Use the displayed window on open and respond to resizing without a tick."
  (lispm-test-env
    (lispm-office-test--isolated
      (save-window-excursion
        (let* ((members (lispm-office-test--members project 3))
               (pane (split-window (selected-window) nil 'right))
               (lispm-office-display-function
                (lambda (buffer) (set-window-buffer pane buffer))))
          (cl-letf (((symbol-function 'lispm-agents-roster) (lambda () members)))
            (with-current-buffer (lispm-office-open-project project)
              (should (eq (get-buffer-window) pane))
              (should-not (lispm-office--animated-p))
              (let ((size (lispm-office--scene-size))
                    (plan lispm-office--plan)
                    (frame lispm-office--frame))
                (should (equal size lispm-office--drawn-size))
                (should (lispm-office-test--fits-p size))
                (window-resize pane -5 t)
                (should-not (equal size (lispm-office--scene-size)))
                (cl-letf (((symbol-function 'lispm-agents-roster)
                           (lambda () (ert-fail "Roster read on resize")))
                          ((symbol-function 'lispm-office--write-layout)
                           (lambda (_) (ert-fail "Layout write on resize"))))
                  (run-hooks 'window-state-change-hook)
                  (should (eq plan lispm-office--plan))
                  (should-not (eq frame lispm-office--frame))
                  (should (lispm-office-test--fits-p (lispm-office--scene-size)))
                  (let ((refitted lispm-office--frame))
                    (run-hooks 'window-state-change-hook)
                    (should (eq refitted lispm-office--frame))))))))))))

(ert-deftest lispm-office-test-crowded-room-fits-narrow-pane ()
  "Keep the projected frame inside a narrow pane despite minimum desk size."
  (lispm-test-env
    (lispm-office-test--isolated
      (let ((members (lispm-office-test--members project 8))
            (size '(252 . 331)))
        (cl-letf (((symbol-function 'lispm-agents-roster) (lambda () members))
                  ((symbol-function 'lispm-office--scene-size) (lambda () size)))
          (with-current-buffer (lispm-office-open-project project)
            (should (lispm-office-test--fits-p size))
            (setq size '(112 . 96))
            (lispm-office--draw-current)
            (should (lispm-office-test--fits-p size))))))))

(ert-deftest lispm-office-test-crowded-room-keeps-click-targets ()
  "Narrow panes must still let users pick a member of the focused room."
  (lispm-test-env
    (lispm-office-test--isolated
      (save-window-excursion
        (let ((members (lispm-office-test--members project 10))
              (lispm-office-display-function #'switch-to-buffer)
              (size '(252 . 331)))
          (cl-letf (((symbol-function 'lispm-agents-roster) (lambda () members))
                    ((symbol-function 'lispm-office--scene-size) (lambda () size))
                    ((symbol-function 'lispm-office--graphic-p) #'always)
                    ((symbol-function 'lispm-ui-svg-image) (lambda (_) nil)))
            (with-current-buffer (lispm-office-open-project project)
              (should (lispm-office-test--fits-p size))
              (let* ((frame lispm-office--frame)
                     (projection (lispm-ui-scene-frame-projection frame))
                     (node (car (plist-get (lispm-ui-scene-frame-plan frame) :nodes)))
                     (center (lambda (axis extent)
                               (* (plist-get projection :scale)
                                  (+ (- (plist-get node axis) (plist-get projection axis))
                                     (/ (plist-get node extent) 2.0))))))
                (should (equal (lispm-ui-scene-hit-test
                                frame (funcall center :x :width) (funcall center :y :height))
                               (list :key (plist-get node :key)))))
              (setq size '(112 . 96))
              (lispm-office--draw-current)
              (should (lispm-office-test--fits-p size))
              (let* ((key '(demo "task-2"))
                     (row (text-property-search-forward 'lispm-office-key key t))
                     (pos (prop-match-beginning row))
                     (event (list 'mouse-1 (list (selected-window) pos '(0 . 0) 0))))
                (should (eq (key-binding [mouse-1] nil nil pos) #'lispm-office-click))
                (lispm-office-click event)
                (should (equal lispm-office--selected key))))))))))

(ert-deftest lispm-office-test-keeps-text-member-on-refresh-and-animation ()
  "Anchor the selected text row across roster changes and animation ticks."
  (lispm-test-env
    (lispm-office-test--isolated
      (save-window-excursion
        (let* ((members (lispm-office-test--members project 3))
               (lispm-office-display-function #'switch-to-buffer)
               (key '(demo "task-2")))
          (cl-letf (((symbol-function 'lispm-agents-roster) (lambda () members)))
            (with-current-buffer (lispm-office-open-project project)
              (setq lispm-office--view-mode 'text)
              (lispm-office--draw-current)
              (goto-char (point-min))
              (search-forward "Task 2")
              (let ((column (current-column)))
                (setq members (cdr members))
                (lispm-office-refresh)
                (should (equal (get-text-property (point) 'lispm-office-key) key))
                (should (equal lispm-office--selected key))
                (should (= column (current-column)))
                (setq lispm-office--events (list (list :at (float-time))))
                (let ((phase lispm-office--phase))
                  (lispm-office--tick)
                  (should (= lispm-office--phase (1+ phase))))
                (should (equal (get-text-property (point) 'lispm-office-key) key))
                (should (= column (current-column)))
                (setq members (cdr members))
                (lispm-office-refresh)
                (should-error (lispm-office--key-at-point) :type 'user-error)))))))))

(ert-deftest lispm-office-test-split-panes-keep-action-targets ()
  "Refitting one pane must not redirect actions in the other pane."
  (lispm-test-env
    (lispm-office-test--isolated
      (save-window-excursion
        (let ((members (lispm-office-test--members project 4))
              (lispm-office-display-function #'switch-to-buffer)
              approved aborted)
          (cl-letf (((symbol-function 'lispm-agents-roster) (lambda () members))
                    ((symbol-function 'lispm-office-action-approve)
                     (lambda (key) (setq approved key)))
                    ((symbol-function 'lispm-office-action-abort)
                     (lambda (key) (setq aborted key))))
            (lispm-office-open-project project)
            (setq lispm-office--view-mode 'text)
            (let* ((left (selected-window))
                   (right (split-window-right)))
              (lispm-office--redraw-view)
              (goto-char (point-min))
              (search-forward "Task 2")
              (set-window-start left (line-beginning-position))
              (let ((column (current-column)))
                (select-window right)
                (goto-char (point-min))
                (search-forward "Task 3")
                (window-resize right -4 t)
                (run-hooks 'window-state-change-hook)
                (select-window left)
                (run-hooks 'window-state-change-hook)
                (call-interactively (key-binding (kbd "y")))
                (should (equal approved '(demo "task-2")))
                (should (= column (current-column)))
                (should (= (window-start left) (line-beginning-position)))
                (select-window right)
                (call-interactively (key-binding (kbd "x")))
                (should (equal aborted '(demo "task-3")))
                ;; Losing the left target must not expose the right one.
                (setq members (cddr members))
                (lispm-office-refresh)
                (select-window left)
                (should-error (lispm-office-abort) :type 'user-error)
                (should-error (lispm-office-approve) :type 'user-error)))))))))

(defun lispm-office-test--highlight ()
  "Return the key of the visibly marked member, checking arrow and face."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward "^> " nil t)
      (should (eq (get-text-property (point) 'face) 'highlight))
      (prog1 (get-text-property (point) 'lispm-office-key)
        (should-not (re-search-forward "^> " nil t))))))

(ert-deftest lispm-office-test-motion-follows-point-without-rebuilding ()
  "Native movement updates the visible target without recomposing the scene."
  (lispm-test-env
    (lispm-office-test--isolated
      (save-window-excursion
        (let ((members (lispm-office-test--members project 4))
              (lispm-office-display-function #'switch-to-buffer)
              approved)
          (cl-letf (((symbol-function 'lispm-agents-roster) (lambda () members))
                    ((symbol-function 'lispm-office--graphic-p) #'ignore)
                    ((symbol-function 'lispm-office-action-approve)
                     (lambda (key) (setq approved (list key (lispm-office-test--highlight))))))
            (lispm-office-open-project project)
            (search-forward "Task 2")
            (lispm-office-refresh)
            (let ((column (current-column))
                  (before (point)))
              (cl-letf (((symbol-function 'lispm-ui-scene-compose)
                         (lambda (&rest _) (ert-fail "Scene rebuilt on motion")))
                        ((symbol-function 'lispm-agents-roster)
                         (lambda () (ert-fail "Roster read on motion"))))
                (execute-kbd-macro (kbd "C-n"))
                (should (equal (lispm-office-test--highlight) '(demo "task-3")))
                (should-not (get-text-property before 'face))
                (should (= (current-column) column))
                (should (eq (key-binding [mouse-1] nil nil (point)) #'lispm-office-click))
                (execute-kbd-macro (kbd "C-p"))
                (should (= before (point)))
                (should (equal (lispm-office-test--highlight) '(demo "task-2")))
                (execute-kbd-macro (kbd "M-<"))
                (should-not (lispm-office-test--highlight))
                (should-error (lispm-office-approve) :type 'user-error)))
            ;; A direct command can bypass the command loop between edits.
            (search-forward "Task 3")
            (call-interactively (key-binding (kbd "y")))
            (should (equal approved '((demo "task-3") (demo "task-3"))))))))))

(ert-deftest lispm-office-test-pane-targets-survive-graphical-round-trips ()
  "Keep each pane's own cursor and viewport when SVG replaces text temporarily."
  (lispm-test-env
    (dolist (transition '(toggle resize remove navigate click))
      (lispm-office-test--isolated
        (save-window-excursion
          (let ((members (lispm-office-test--members project 10))
                (lispm-office-display-function #'switch-to-buffer)
                (size '(112 . 96))
                (left (selected-window))
                (right-key '(demo "task-3"))
                approved)
            (cl-letf (((symbol-function 'lispm-agents-roster) (lambda () members))
                      ((symbol-function 'lispm-office--scene-size) (lambda () size))
                      ((symbol-function 'lispm-office--graphic-p)
                       (lambda () (not (eq lispm-office--view-mode 'text))))
                      ((symbol-function 'lispm-ui-svg-image) (lambda (_) nil))
                      ((symbol-function 'lispm-office-action-approve)
                       (lambda (key) (setq approved key))))
              (lispm-office-open-project project)
              (when (eq transition 'toggle)
                (lispm-office-toggle-view)
                (setq size '(1000 . 720)))
              (let ((right (split-window-right)))
                (search-forward "Task 2")
                (set-window-start left (line-beginning-position))
                (lispm-office-refresh)
                (let ((column (current-column)))
                  (select-window right)
                  (goto-char (point-min))
                  (search-forward "Task 3")
                  (lispm-office-refresh)
                  (if (eq transition 'toggle)
                      (lispm-office-toggle-view)
                    (setq size '(1000 . 720))
                    (run-hooks 'window-state-change-hook))
                  (should-not lispm-office--text-view)
                  ;; Switching panes in the image must use each pane's desk.
                  (select-window left)
                  (run-hooks 'window-state-change-hook)
                  (should (equal lispm-office--selected '(demo "task-2")))
                  (select-window right)
                  (run-hooks 'window-state-change-hook)
                  (should (equal lispm-office--selected right-key))
                  (pcase transition
                    ('remove
                     (setq members (cddr members))
                     (lispm-office-refresh))
                    ('navigate
                     (lispm-office-next)
                     (setq right-key (lispm-office--key-at-point))
                     (should-not (equal right-key '(demo "task-3"))))
                    ('click
                     (setq right-key '(demo "task-4"))
                     (cl-letf (((symbol-function 'lispm-office--hit)
                                (lambda (_) (list :key right-key))))
                       (lispm-office-click (list 'mouse-1 (list right 1 '(1 . 1) 0))))))
                  (if (eq transition 'toggle)
                      (lispm-office-toggle-view)
                    (setq size '(112 . 96))
                    (run-hooks 'window-state-change-hook))
                  (should lispm-office--text-view)
                  (should (equal (lispm-office-test--highlight) right-key))
                  (select-window left)
                  (run-hooks 'window-state-change-hook)
                  (if (eq transition 'remove)
                      (should-error (lispm-office-approve) :type 'user-error)
                    (should (= column (current-column)))
                    (should (= (window-start left) (line-beginning-position)))
                    (call-interactively (key-binding (kbd "y")))
                    (should (equal approved '(demo "task-2"))))
                  (should (equal (get-text-property (window-point right) 'lispm-office-key)
                                 right-key)))))))))))

(ert-deftest lispm-office-test-graphic-first-keeps-both-desks ()
  "A pane that has never shown text also retains its own graphical selection."
  (lispm-test-env
    (lispm-office-test--isolated
      (save-window-excursion
        (let ((members (lispm-office-test--members project 4))
              (lispm-office-display-function #'switch-to-buffer)
              (left (selected-window))
              approved)
          (cl-letf (((symbol-function 'lispm-agents-roster) (lambda () members))
                    ((symbol-function 'lispm-office--scene-size) (lambda () '(1000 . 720)))
                    ((symbol-function 'lispm-office--graphic-p)
                     (lambda () (not (eq lispm-office--view-mode 'text))))
                    ((symbol-function 'lispm-ui-svg-image) (lambda (_) nil))
                    ((symbol-function 'lispm-office-action-approve)
                     (lambda (key) (setq approved key))))
            (lispm-office-open-project project)
            (should-not lispm-office--text-view)
            (let ((right (split-window-right))
                  (first (lispm-office--key-at-point)))
              (select-window right)
              (run-hooks 'window-state-change-hook)
              (lispm-office-next)
              (let ((second (lispm-office--key-at-point)))
                (should-not (equal first second))
                (select-window left)
                (run-hooks 'window-state-change-hook)
                (lispm-office-approve)
                (should (equal approved first))
                (lispm-office-toggle-view)
                (should (equal (lispm-office-test--highlight) first))
                (select-window right)
                (lispm-office-approve)
                (should (equal approved second))))))))))

(ert-deftest lispm-office-test-empty-roster-cannot-redirect-actions ()
  "An empty roster must not cause automatic selection of a replacement member."
  (lispm-test-env
    (lispm-office-test--isolated
      (save-window-excursion
        (let ((lispm-office-display-function #'switch-to-buffer)
              (members nil)
              aborted)
          (cl-letf (((symbol-function 'lispm-agents-roster) (lambda () members))
                    ((symbol-function 'lispm-office--graphic-p) #'ignore)
                    ((symbol-function 'lispm-office-action-abort)
                     (lambda (key) (setq aborted key))))
            (lispm-office-open-project project)
            (setq members (lispm-office-test--members project 1))
            (lispm-office-refresh)
            (should (equal (lispm-office-test--highlight) '(demo "task-1")))
            (setq members nil)
            (lispm-office-refresh)
            (setq members (cdr (lispm-office-test--members project 2)))
            (lispm-office-refresh)
            (should-error (lispm-office-abort) :type 'user-error)
            (should-not aborted)
            (should-not (lispm-office-test--highlight))))))))

(defun lispm-office-test--click-room (id)
  "Click room ID on the displayed map through its actual hit test."
  (let* ((frame lispm-office--frame)
         (rooms (plist-get (lispm-ui-scene-frame-plan frame) :rooms))
         (tile (seq-find (lambda (room) (equal (plist-get room :id) id)) rooms))
         (projection (lispm-ui-scene-frame-projection frame))
         (coordinate (lambda (axis)
                       (floor (* (plist-get projection :scale)
                                 (- (+ (plist-get tile axis) 10)
                                    (plist-get projection axis))))))
         (xy (cons (funcall coordinate :x) (funcall coordinate :y))))
    (should (equal (lispm-ui-scene-hit-test frame (car xy) (cdr xy)) (list :room id)))
    (let ((position (list (selected-window) 1 xy 0 nil 1 nil '(image :type svg) xy)))
      (lispm-office-click (list 'mouse-1 position)))))

(ert-deftest lispm-office-test-map-has-no-actionable-desks ()
  "A map contains rooms only, while its text counterpart still lists agents."
  (lispm-test-env
    (lispm-office-test--isolated
      (save-window-excursion
        (let ((members (lispm-office-test--members project 4))
              (lispm-office-display-function #'switch-to-buffer)
              approved)
          (cl-letf (((symbol-function 'lispm-agents-roster) (lambda () members))
                    ((symbol-function 'lispm-office--scene-size) (lambda () '(1800 . 1200)))
                    ((symbol-function 'lispm-office--graphic-p)
                     (lambda () (not (eq lispm-office--view-mode 'text))))
                    ((symbol-function 'lispm-ui-svg-image) #'ignore)
                    ((symbol-function 'lispm-office-action-approve)
                     (lambda (key) (setq approved key))))
            (lispm-office nil)
            (let ((key (lispm-office--key-at-point)))
              (dotimes (_ 4) (lispm-office-zoom-out))
              (should (eq (lispm-ui-scene-frame-level lispm-office--frame) 'map))
              (should-not lispm-office--text-view)
              (should-error (lispm-office-approve) :type 'user-error)
              (should-not approved)
              (lispm-office-next)
              (should-error (lispm-office--key-at-point) :type 'user-error)
              (lispm-office-toggle-view)
              (should lispm-office--text-view)
              (lispm-office-approve)
              (should (equal approved key)))))))))

(ert-deftest lispm-office-test-focusing-room-disarms-hidden-pane ()
  "A saved desk from a different room must never receive an approval."
  (lispm-test-env
    (lispm-office-test--isolated
      (save-window-excursion
        (let ((members (lispm-office-test--members project 4))
              (lispm-office-display-function #'switch-to-buffer)
              (left (selected-window))
              dispatched)
          (dolist (member (cddr members))
            (setf (plist-get member :root) (expand-file-name "other" project)))
          (cl-letf (((symbol-function 'lispm-agents-roster) (lambda () members))
                    ((symbol-function 'lispm-office--scene-size) (lambda () '(1800 . 1200)))
                    ((symbol-function 'lispm-office--graphic-p)
                     (lambda () (not (eq lispm-office--view-mode 'text))))
                    ((symbol-function 'lispm-ui-svg-image) #'ignore)
                    ((symbol-function 'lispm-office-action-approve)
                     (lambda (key) (setq dispatched key)))
                    ((symbol-function 'lispm-office-action-abort)
                     (lambda (key) (setq dispatched key))))
            (lispm-office nil)
            (lispm-office-toggle-view)
            (let ((right (split-window-right)))
              (goto-char (point-min))
              (search-forward "Task 2")
              (lispm-office-refresh)
              (select-window right)
              (goto-char (point-min))
              (search-forward "Task 3")
              (lispm-office-refresh)
              (let ((room (get-text-property (point) 'lispm-office-room)))
                (lispm-office-toggle-view)
                (dotimes (_ 4) (lispm-office-zoom-out))
                (lispm-office-test--click-room room)
                (should (equal (lispm-ui-scene-frame-room-id lispm-office--frame) room)))
              (should (equal (lispm-office--key-at-point) '(demo "task-3")))
              (select-window left)
              (run-hooks 'window-state-change-hook)
              (should-error (call-interactively (key-binding (kbd "y"))) :type 'user-error)
              (should-error (lispm-office-abort) :type 'user-error)
              (should-not dispatched)
              (should-not lispm-office--selected)
              (lispm-office-next)
              (lispm-office-approve)
              (should (member dispatched '((demo "task-3") (demo "task-4"))))
              (select-window right)
              (should (equal (lispm-office--key-at-point) '(demo "task-3"))))))))))

(ert-deftest lispm-office-test-background-pane-has-its-own-point ()
  "An unfocused pane starts on a desk and keeps its target through refresh."
  (lispm-test-env
    (lispm-office-test--isolated
      (save-window-excursion
        (let* ((members (lispm-office-test--members project 3))
               (pane (split-window-right))
               (lispm-office-display-function
                (lambda (buffer) (set-window-buffer pane buffer))))
          (cl-letf (((symbol-function 'lispm-agents-roster) (lambda () members))
                    ((symbol-function 'lispm-office--graphic-p) #'ignore))
            (with-current-buffer (lispm-office-open-project project)
              (should (equal (get-text-property (window-point pane) 'lispm-office-key)
                             '(demo "task-1")))
              (with-selected-window pane
                (search-forward "Task 2"))
              (setq members (cdr members))
              (lispm-office-refresh)
              (with-selected-window pane
                (should (equal (lispm-office--key-at-point) '(demo "task-2")))))))))))

(ert-deftest lispm-office-test-text-heading-is-inert ()
  "A text heading cannot approve or abort the last selected desk."
  (lispm-test-env
    (lispm-office-test--isolated
      (let ((members (lispm-office-test--members project 2)))
        (cl-letf (((symbol-function 'lispm-agents-roster) (lambda () members)))
          (with-current-buffer (lispm-office-open-project project)
            (setq lispm-office--view-mode 'text)
            (lispm-office--draw-current)
            (should (lispm-office--key-at-point))
            (goto-char (point-min))
            (should-error (lispm-office--key-at-point) :type 'user-error)
            (lispm-office-refresh)
            (should-error (lispm-office--key-at-point) :type 'user-error)))))))

(ert-deftest lispm-office-test-default-on-tabs-and-zero-idle-overhead ()
  "Office is enabled by default, attaches chat tabs passively, and toggles off."
  (lispm-test-env
    (lispm-office-test--isolated
      (should (eq (default-value 'lispm-office-enabled) t))
      (let* ((agent (lispm-start 'assistant project))
             (chat (lispm-chat agent)))
        (with-current-buffer chat
          (should (equal header-line-format '(:eval (lispm-office--header-line))))
          (let ((row (lispm-office--header-line)))
            (should (stringp row))
            (should (not (string-empty-p row)))))
        ;; Zero idle overhead while only conversations exist.
        (should-not lispm-agents-roster-change-functions)
        (should-not lispm-office--timer)
        ;; Never clobbers host-owned header-line-format.
        (with-temp-buffer
          (setq-local header-line-format "host-bar")
          (lispm-office--maybe-attach-header)
          (should (equal header-line-format "host-bar")))
        ;; Toggling off restores fallback to native `lispm-agents-work-mode'.
        (let ((lispm-agents-work--buffers nil)
              (opened nil))
          (unwind-protect
              (progn
                (should-not (lispm-office-toggle))
                (setq opened (lispm-agents-open-project project))
                (should (with-current-buffer opened
                          (derived-mode-p 'lispm-agents-work-mode)))
                (should-not (with-current-buffer chat header-line-format))
                (should (lispm-office-toggle))
                (let ((office (lispm-agents-open-project project)))
                  (should (with-current-buffer office
                            (derived-mode-p 'lispm-office-mode)))))
            (when (buffer-live-p opened) (kill-buffer opened))))))))

(ert-deftest lispm-office-test-header-mouse-bindings ()
  "Tabs keep left clicks as mouse-1 and also accept explicit middle clicks."
  (with-temp-buffer
    (let ((row (lispm-office--header-line)))
      (dolist (tab '(conversation office))
        (let* ((idx (text-property-any 0 (length row) 'lispm-office-tab tab row))
               (map (and idx (get-text-property idx 'keymap row))))
          (should idx)
          ;; `follow-link t' turns a short left click into mouse-2 before
          ;; key dispatch, silently breaking a mouse-1-only tab map.
          (should-not (get-text-property idx 'follow-link row))
          (dolist (button '(mouse-1 mouse-2))
            (should (eq (lookup-key map (vector 'header-line button))
                        #'lispm-office--click-header-tab)))
          (should (eq (lookup-key map [header-line down-mouse-1]) #'ignore)))))))

(ert-deftest lispm-office-test-header-mouse-dispatch-in-clicked-window ()
  "Both buttons dispatch each tab in the clicked, not the selected, window."
  (save-window-excursion
    (let ((chat (generate-new-buffer " *office-header-click-test*")))
      (unwind-protect
          (let* ((selected (selected-window))
                 (clicked (split-window selected nil 'below))
                 (calls nil))
            (set-window-buffer clicked chat)
            (cl-letf (((symbol-function 'lispm-office--switch-to-office)
                       (lambda () (push (list 'office (current-buffer) (selected-window)) calls)))
                      ((symbol-function 'lispm-office--switch-to-conversation)
                       (lambda () (push (list 'conversation (current-buffer) (selected-window)) calls))))
              (let ((row (with-current-buffer chat (lispm-office--header-line))))
                (dolist (tab '(office conversation))
                  (let* ((idx (text-property-any 0 (length row) 'lispm-office-tab tab row))
                         (map (get-text-property idx 'keymap row)))
                    (dolist (button '(mouse-1 mouse-2))
                      (let* ((posn (list clicked 'header-line '(0 . 0) 0
                                         (cons row idx)))
                             (event (list button posn))
                             (command (lookup-key map (vector 'header-line button))))
                        (funcall command event)
                        (should (equal (car calls) (list tab chat clicked)))
                        (should (eq (selected-window) selected)))))))))
        (kill-buffer chat)))))

(provide 'lispm-office-test)
;;; lispm-office-test.el ends here
