;;; lispm-desktop-agent-list.el --- The agent session sidebar  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-desktop
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

;; The agents view of the left sidebar: the recorded and running sessions
;; of the agents (`lispm-agents-define'), grouped by project, a session
;; an agent started under the session that started it, with per-session
;; actions; the row of the session being worked on stands out.  The
;; agents and their sessions are lispm-desktop-ai.el's; this file only
;; lists them.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-desktop-core)
(require 'lispm-desktop-ai)
(require 'lispm-desktop-sidebar)
(require 'lispm-desktop-popup)
(require 'lispm-desktop-i18n)
(require 'lispm-ui-frp)
(require 'lispm-agents-work)

(declare-function lispm-desktop-term-status "lispm-desktop-term" (&optional buffer))
(declare-function lispm-desktop-term-status-label "lispm-desktop-term" (record &optional brief))
(declare-function lispm-agents-session-model-resumable-p "lispm-agents" (session))
(declare-function lispm-agents-session-opened-time "lispm-agents" (session))
(declare-function lispm-desktop-editor-splash-buffer "lispm-desktop-editor" ())
(declare-function lispm-system-agent-p "lispm-core" (agent))

;;;; Agent session sidebar

(defconst lispm-desktop-agent-list-buffer-name "*Agents*"
  "Name of the agent sidebar buffer.")

(defconst lispm-desktop-agent-list-project-preview 5
  "Number of recorded sessions an unexpanded project group shows.")

(defconst lispm-desktop-agent-list-fold-age (* 7 86400)
  "Seconds of inactivity after which a project group starts folded.")

(defvar-local lispm-desktop-agent-list--folds nil
  "Alist of directory keys to an explicit folded state chosen by the user.
Directories absent from it use `lispm-desktop-agent-list--default-folded-p'.")

(defvar-local lispm-desktop-agent-list--expanded nil
  "Directory keys whose groups list every session instead of a preview.")

(defvar lispm-desktop-agent-list-state-signal (lispm-ui-signal nil #'equal)
  "Reactive FRP signal snapshotting the agent sidebar's view and session state.")

(defvar lispm-desktop-agent-list-event-stream (lispm-ui-stream)
  "Reactive discrete event stream emitting agent session and status events.")

(defun lispm-desktop-agent-list--default-folded-p (group now)
  "Return non-nil when GROUP starts folded at time NOW.
Groups without running terminals and idle for
`lispm-desktop-agent-list-fold-age' fold."
  (and (null (plist-get group :running))
       (> (- now (max (plist-get group :time) (or (plist-get group :opened) 0)))
          lispm-desktop-agent-list-fold-age)))

(defun lispm-desktop-agent-list--folded-p (group now)
  "Return non-nil when GROUP is folded at time NOW."
  (let ((choice (assoc (plist-get group :key) lispm-desktop-agent-list--folds)))
    (if choice (cdr choice) (lispm-desktop-agent-list--default-folded-p group now))))

(defun lispm-desktop-agent-list--toggle-fold (group)
  "Fold GROUP when it is unfolded and unfold it otherwise, then re-render."
  (setq lispm-desktop-agent-list--folds
        (cons (cons (plist-get group :key)
                    (not (lispm-desktop-agent-list--folded-p group (float-time))))
              (assoc-delete-all (plist-get group :key) lispm-desktop-agent-list--folds)))
  (lispm-desktop-agent-list--redraw))

(defun lispm-desktop-agent-list--toggle-expanded (directory)
  "List every session of DIRECTORY's group, or only a preview again."
  (setq lispm-desktop-agent-list--expanded
        (if (member directory lispm-desktop-agent-list--expanded)
            (delete directory lispm-desktop-agent-list--expanded)
          (cons directory lispm-desktop-agent-list--expanded)))
  (lispm-desktop-agent-list--redraw))

(defvar-local lispm-desktop-agent-list--opened nil
  "The sessions whose sub sessions are shown, as (AGENT . ID).
A session's sub sessions, those it started, see
`lispm-agents-session-tree', are hidden under it until the user opens
it.")

(defun lispm-desktop-agent-list--opened-p (session)
  "Return non-nil when SESSION's sub sessions are shown."
  (member (cons (plist-get session :agent) (plist-get session :id))
          lispm-desktop-agent-list--opened))

(defun lispm-desktop-agent-list--set-opened (session open)
  "Show SESSION's sub sessions when OPEN, else hide them, in the sidebar
drawn again."
  (let ((key (cons (plist-get session :agent) (plist-get session :id))))
    (setq lispm-desktop-agent-list--opened
          (if open
              (cons key (delete key lispm-desktop-agent-list--opened))
            (delete key lispm-desktop-agent-list--opened))))
  (lispm-desktop-agent-list--redraw))

(defun lispm-desktop-agent-list--running-label (buffer)
  "Return the label of running agent BUFFER in the sidebar: what its
agent says it is doing, see `lispm-agents-buffer-status', a terminal's
program or one of LispM's agents, else \"running\"."
  (if-let* ((record (and buffer (lispm-agents-buffer-status buffer))))
      (lispm-desktop-term-status-label record t)
    (propertize (lispm-desktop-tr "running") 'face 'success)))

(defvar-keymap lispm-desktop-agent-list-entry-map
  :doc "Keymap on session entries: button keys plus the context menu."
  :parent button-map
  "<down-mouse-3>" #'ignore
  "<mouse-3>" #'lispm-desktop-agent-list-context-menu)

(defun lispm-desktop-agent-list--ordered-rows (buffers trees)
  "Merge unrecorded BUFFERS and recorded session TREES in opening order.
Unknown timestamps sort last, with stable keys breaking ties so focusing
a terminal cannot change its position."
  (mapcar
   #'caddr
   (sort
    (mapcar (lambda (row)
              (if (bufferp row)
                  (list (or (buffer-local-value 'lispm-agents-buffer-launched row) 0)
                        (concat "buffer:" (buffer-name row)) row)
                (let ((session (car row)))
                  (list (if (fboundp 'lispm-agents-session-opened-time)
                            (lispm-agents-session-opened-time session)
                          (or (plist-get session :started) 0))
                        (format "%s:%s" (plist-get session :agent) (plist-get session :id))
                        row))))
            (append buffers trees))
    (lambda (a b)
      (if (= (car a) (car b)) (string< (cadr a) (cadr b))
        (> (car a) (car b)))))))

(defun lispm-desktop-agent-list--insert-project (group now running-ids)
  "Insert project GROUP, its running terminals and a preview of its sessions.
NOW dates the sessions; RUNNING-IDS are the ids of sessions live terminals
run.  The project is a row with a disclosure triangle, as a folder in a
Finder list; its sessions are rows at the project's own indentation,
newest first."
  (let* ((folded (lispm-desktop-agent-list--folded-p group now))
         (directory (plist-get group :dir))
         (chats (plist-get group :chats))
         (sessions (plist-get group :sessions)))
    (lispm-desktop-sidebar-insert-group
     (not folded)
     (if chats (lispm-desktop-tr "Chats") (file-name-nondirectory directory))
     (lispm-agents-age (plist-get group :time) now)
     (apply-partially #'lispm-desktop-agent-list--toggle-fold group)
     (cond ((and folded chats) (lispm-desktop-tr "Open project-less conversations"))
           (folded (lispm-desktop-tr "Open %s" directory))
           (chats (lispm-desktop-tr "Close project-less conversations"))
           (t (lispm-desktop-tr "Close %s" directory)))
     (unless chats directory)
     (apply-partially #'lispm-agents-open-project directory)
     (if chats (lispm-desktop-tr "Open project-less conversations")
       (lispm-desktop-tr "Open %s" directory)))
    (unless folded
      ;; The sessions are a tree: one a session started goes under it,
      ;; and the preview counts recorded root sessions.  New terminals
      ;; without transcripts remain visible, merged in opening order.
      (let* ((expanded (member (plist-get group :key) lispm-desktop-agent-list--expanded))
             (trees (lispm-agents-session-tree sessions))
             (shown (if expanded trees
                      (seq-take trees lispm-desktop-agent-list-project-preview)))
             (unrecorded
              (seq-remove
               (lambda (buffer)
                 (when-let* ((id (buffer-local-value 'lispm-agents-buffer-session-id buffer)))
                   (seq-some (lambda (session)
                               (and (eq (plist-get session :agent) (lispm-agents-of-buffer buffer))
                                    (equal (plist-get session :id) id)))
                             sessions)))
               (plist-get group :running))))
        (dolist (row (lispm-desktop-agent-list--ordered-rows unrecorded shown))
          (if (bufferp row)
              (lispm-desktop-sidebar-insert-entry
               (lispm-agents-icon (lispm-agents-of-buffer row))
               (lispm-agents-buffer-label row)
               (lispm-desktop-agent-list--running-label row)
               (apply-partially #'lispm-agents-show row)
               (lispm-desktop-tr "Show this terminal")
               (list 'lispm-desktop-agent-list-buffer row) 0)
            (lispm-desktop-agent-list--insert-session row 0 now running-ids chats directory)))
        (when (or expanded (> (length trees) (length shown)))
          (lispm-desktop-sidebar-insert-entry
           ""
           (propertize (if expanded
                           (lispm-desktop-tr "Fewer")
                         (let ((more (- (length trees) (length shown))))
                           (lispm-desktop-tr-n "%d more…" "%d more…" more)))
                       'face '(:inherit (shadow lispm-ui-list)))
           nil
           (apply-partially #'lispm-desktop-agent-list--toggle-expanded (plist-get group :key))
           (lispm-desktop-tr "Toggle the full session list of this project")
           nil 0))))))

(defun lispm-desktop-agent-list--waiting-p (session running-ids)
  "Return non-nil when SESSION runs, its id among RUNNING-IDS, and its
agent waits for the user, see `lispm-agents-buffer-waiting-p'."
  (let ((id (plist-get session :id)))
    (and (member id running-ids)
         (lispm-agents-buffer-waiting-p (lispm-agents-session-buffer id)))))

(defun lispm-desktop-agent-list--session-help (session resumable location archived)
  "Return what the row of SESSION says of itself: that it is resumed, or
opened as its transcript when not RESUMABLE, in LOCATION when that is
non-nil, and ARCHIVED or not."
  (let ((agent (plist-get session :agent))
        (id (plist-get session :id)))
    (cond ((and resumable location archived)
           (lispm-desktop-tr "Resume %s session %s, in %s, archived (right-click for more)"
                             agent id location))
          ((and resumable location)
           (lispm-desktop-tr "Resume %s session %s, in %s (right-click for more)"
                             agent id location))
          ((and resumable archived)
           (lispm-desktop-tr "Resume %s session %s, archived (right-click for more)" agent id))
          (resumable
           (lispm-desktop-tr "Resume %s session %s (right-click for more)" agent id))
          ((and location archived)
           (lispm-desktop-tr "Open the transcript of %s session %s, in %s, archived (right-click for more)"
                             agent id location))
          (location
           (lispm-desktop-tr "Open the transcript of %s session %s, in %s (right-click for more)"
                             agent id location))
          (archived
           (lispm-desktop-tr "Open the transcript of %s session %s, archived (right-click for more)"
                             agent id))
          (t (lispm-desktop-tr "Open the transcript of %s session %s (right-click for more)"
                               agent id)))))

(defun lispm-desktop-agent-list--insert-session (tree depth now running-ids chats directory)
  "Insert the row of the session heading TREE, (SESSION . SUBTREES) as
`lispm-agents-session-tree' makes it, DEPTH levels in, and under it,
when the session is opened, see `lispm-desktop-agent-list--opened', the
rows of the sessions it started, a level further in.  A session that
started sessions has a disclosure triangle before its icon, in the
place of a level's indentation, which opens and closes it, as a
project's does.  NOW dates the sessions; RUNNING-IDS are the ids of
sessions live terminals run; CHATS says the project groups chats, else
DIRECTORY is its directory."
  (pcase-let* ((`(,session . ,subtrees) tree)
               (id (plist-get session :id))
               (archived (lispm-agents-archived-p session))
               (opened (and subtrees (lispm-desktop-agent-list--opened-p session) t))
               (waiting (lispm-desktop-agent-list--waiting-p session running-ids))
               (buffer (and (member id running-ids) (lispm-agents-session-buffer id)))
               (resumable (lispm-agents-session-resumable-p session))
               (location (lispm-agents-location-label
                          (plist-get session :cwd)
                          (if chats 'chats (expand-file-name directory))))
               (icon (lispm-agents-icon (plist-get session :agent))))
    (lispm-desktop-sidebar-insert-entry
     icon
     ;; A session waiting for the user stands out, as a mailbox's unread do.
     (cond (archived
            (propertize (plist-get session :title) 'face '(:inherit (shadow lispm-ui-list))))
           (waiting
            (propertize (plist-get session :title) 'face '(:inherit lispm-ui-list :weight bold)))
           (t (plist-get session :title)))
     (if (member id running-ids)
         (lispm-desktop-agent-list--running-label buffer)
       (lispm-agents-age (plist-get session :time) now))
     (apply-partially #'lispm-agents-resume-session session)
     (lispm-desktop-agent-list--session-help session resumable location archived)
     (list 'lispm-agents-session session 'keymap lispm-desktop-agent-list-entry-map
           'lispm-desktop-agent-list-buffer buffer)
     depth
     (when subtrees (lispm-ui-triangle opened))
     (when subtrees
       ;; The triangle is a button of its own within the row's.
       (list 'lispm-desktop-agent-list-triangle t
             'action (lambda (_) (lispm-desktop-agent-list--set-opened session (not opened)))
             'help-echo (if opened
                            (lispm-desktop-tr "Hide the sessions it started")
                          (lispm-desktop-tr "Show the sessions it started")))))
    (when opened
      (dolist (subtree subtrees)
        (lispm-desktop-agent-list--insert-session subtree (1+ depth) now running-ids chats directory)))))

(defvar-local lispm-desktop-agent-list--show-archived nil
  "Non-nil when this sidebar lists archived sessions too.")

(defun lispm-desktop-agent-list-toggle-show-archived ()
  "Show archived sessions in the sidebar, or hide them again."
  (interactive)
  (with-current-buffer lispm-desktop-agent-list-buffer-name
    (setq lispm-desktop-agent-list--show-archived (not lispm-desktop-agent-list--show-archived)))
  (lispm-desktop-agent-list--redraw))

(defvar lispm-desktop-agent-list--last-used nil
  "When each agent was last used, as (AGENT . TIME) in float seconds.")

(defun lispm-desktop-agent-list--agent-time (agent &optional sessions live)
  "Return the latest time AGENT was used across SESSIONS and LIVE buffers."
  (let ((time (or (alist-get agent lispm-desktop-agent-list--last-used) 0)))
    (dolist (buffer live)
      (when (eq (lispm-agents-of-buffer buffer) agent)
        (setq time (max time (or (buffer-local-value 'lispm-agents-buffer-launched buffer) 0)))))
    (dolist (session sessions)
      (when (eq (plist-get session :agent) agent)
        (setq time (max time
                        (if (fboundp 'lispm-agents-session-opened-time)
                            (lispm-agents-session-opened-time session)
                          0)
                        (or (plist-get session :time) 0)
                        (or (plist-get session :started) 0)))))
    (when (> time (or (alist-get agent lispm-desktop-agent-list--last-used) 0))
      (setf (alist-get agent lispm-desktop-agent-list--last-used) time))
    time))

(defun lispm-desktop-agent-list--mru-agents (agents &optional sessions live)
  "Return AGENTS, (AGENT . PROPS) entries, ordered most recently used first.
Ties keep the order of AGENTS."
  (let ((indexed (seq-map-indexed
                  (lambda (entry index)
                    (list (lispm-desktop-agent-list--agent-time (car entry) sessions live)
                          index entry))
                  agents)))
    (mapcar #'caddr
            (sort indexed
                  (lambda (a b)
                    (if (= (car a) (car b))
                        (< (cadr a) (cadr b))
                      (> (car a) (car b))))))))

(defun lispm-desktop-agent-list--new-action (entry)
  "Return the sidebar toolbar action starting a new session of ENTRY."
  (pcase-let ((`(,agent . ,props) entry))
    (list (concat (lispm-agents-icon agent) "+")
          (plist-get props :command)
          (lispm-desktop-tr "New %s session in the current project"
                            (plist-get props :name)))))

(defun lispm-desktop-agent-list--toolbar-actions (&optional agents sessions live)
  "Return the new-session toolbar actions for AGENTS.
The harnesses are ordered most recently used first, the first shown on
the combo button on the left and the rest reached from its menu; LispM's
own agent, when among AGENTS, always follows as a standalone button."
  (let* ((agents (or agents (lispm-agents-available)))
         (lispm (assq 'lispm agents))
         (others (lispm-desktop-agent-list--mru-agents
                  (if lispm (remq lispm agents) agents)
                  sessions live)))
    (append (when others
              (cons (lispm-desktop-agent-list--new-action (car others))
                    (when (cdr others)
                      (list (list "▾" #'lispm-desktop-agent-list-new-menu
                                  (lispm-desktop-tr "New Session")
                                  nil t)))))
            (when lispm
              (list (lispm-desktop-agent-list--new-action lispm))))))

(defun lispm-desktop-agent-list--new-menu-items (&optional agents sessions live)
  "Return the menu items for starting a session of any harness, most
recently used first."
  (let* ((agents (or agents (lispm-agents-available)))
         (sessions (or sessions (car (lispm-agents-sessions-snapshot))))
         (live (or live (lispm-agents-live-buffers)))
         (lispm (assq 'lispm agents))
         (harnesses (lispm-desktop-agent-list--mru-agents
                     (if lispm (remq lispm agents) agents)
                     sessions live)))
    (mapcar (pcase-lambda (`(,agent . ,props))
              (let ((command (plist-get props :command)))
                (list :label (concat (lispm-agents-icon agent) " "
                                     (lispm-desktop-tr "New %s Session" (plist-get props :name)))
                      :key (or (when (and (symbolp command) (commandp command))
                                 (when-let* ((keys (seq-find #'lispm-ui-menu-keyboard-p
                                                             (where-is-internal command))))
                                   (key-description keys)))
                               (plist-get props :key))
                      :action (lambda ()
                                (setf (alist-get agent lispm-desktop-agent-list--last-used)
                                      (float-time))
                                (lispm-desktop-agent-list--redraw)
                                (if (commandp command)
                                    (call-interactively command)
                                  (funcall command))))))
            (or harnesses agents))))

(defun lispm-desktop-agent-list--new-menu-xy ()
  "Return (X . Y) in the selected frame for the new-session menu: just
under the combo button on the agent sidebar's header line, or nil."
  (when-let* ((window (or (get-buffer-window lispm-desktop-agent-list-buffer-name)
                          (and (eq (buffer-local-value 'major-mode (window-buffer))
                                   'lispm-desktop-agent-list-mode)
                               (selected-window)))))
    (let ((body (window-body-pixel-edges window)))
      (cons (+ (nth 0 body) (string-pixel-width " "))
            (nth 1 body)))))

(defun lispm-desktop-agent-list-new-menu ()
  "Pop up a menu of the available harnesses, most recently used first, and
start a session of the one chosen."
  (interactive)
  (when-let* ((items (lispm-desktop-agent-list--new-menu-items)))
    (pcase-let ((`(,x . ,y) (lispm-desktop-agent-list--new-menu-xy)))
      (lispm-ui-menu items x y))))

(defun lispm-desktop-agent-list--info (sessions running reading &optional waiting)
  "Return the count on the sidebar's bottom edge: SESSIONS listed, RUNNING
terminals, WAITING of them waiting for the user, and, when READING, that
sessions are still being read."
  (seq-reduce (lambda (shown detail) (lispm-desktop-tr "%s, %s" shown detail))
              (delq nil (list (when (and waiting (> waiting 0))
                                (lispm-desktop-tr-n "%d waiting" "%d waiting" waiting))
                              (when (> running 0)
                                (lispm-desktop-tr-n "%d running" "%d running" running))
                              (when reading (lispm-desktop-tr "still reading…"))))
              (lispm-desktop-tr-n "%d session" "%d sessions" sessions)))

(defvar lispm-desktop-agent-list--rendering nil
  "Non-nil while `lispm-desktop-agent-list--render' reads snapshot sessions.")

(defun lispm-desktop-agent-list--render ()
  "Render the agent sidebar, grouped by working directory, into this buffer.
Archived sessions are left out unless `lispm-desktop-agent-list--show-archived',
the buffers of agents still running them with them: hidden, not stopped.
The sessions are those known now, see `lispm-agents-sessions-snapshot':
while a session reader has none yet, the window's bottom edge says the
sessions are still being read."
  (let* ((inhibit-read-only t)
         (lispm-desktop-agent-list--rendering t)
         (now (float-time))
         (snapshot (lispm-agents-sessions-snapshot))
         (all (car snapshot))
         (reading (cdr snapshot))
         (archived (seq-count #'lispm-agents-archived-p all))
         (sessions (if lispm-desktop-agent-list--show-archived all
                     (seq-remove #'lispm-agents-archived-p all)))
         (all-live (lispm-agents-live-buffers))
         ;; The agents talked to, idle or running; an archived session's
         ;; is hidden with the session.
         (live (seq-remove (lambda (buffer)
                             (and (not lispm-desktop-agent-list--show-archived)
                                  (lispm-agents-archived-p
                                   (list :agent (lispm-agents-of-buffer buffer)
                                         :id (buffer-local-value 'lispm-agents-buffer-session-id
                                                                 buffer)))))
                           all-live))
         (live-ids (lispm-agents-running-ids live))
         (running (seq-filter #'lispm-agents-running-p live)))
    ;; The agents' icons are Nerd Font glyphs where nerd-icons is; text
    ;; icons stand in elsewhere, see `lispm-agents-icon'.
    (require 'nerd-icons nil t)
    (erase-buffer)
    (lispm-desktop-sidebar-set-toolbar
     'agents #'lispm-desktop-agent-list-refresh
     (lispm-desktop-agent-list--toolbar-actions (lispm-agents-available)
                                                all all-live)
     ;; The archive toggle shows the archived count, pressed while archived
     ;; sessions are listed.
     (when (> archived 0)
       `((,(lispm-desktop-tr-n "%d Archived" "%d Archived" archived)
          lispm-desktop-agent-list-toggle-show-archived
          ,(if lispm-desktop-agent-list--show-archived
               (lispm-desktop-tr "Hide archived sessions")
             (lispm-desktop-tr "Show archived sessions"))
          ,lispm-desktop-agent-list--show-archived))))
    (setq lispm-desktop-platinum-info
          (lispm-desktop-agent-list--info (length sessions) (length running) reading
                                          (seq-count #'lispm-agents-buffer-waiting-p running)))
    (lispm-ui-signal-set
     lispm-desktop-agent-list-state-signal
     (list :sessions (length sessions)
           :running (length running)
           :reading reading
           :archived archived
           :show-archived lispm-desktop-agent-list--show-archived
           :folds (copy-alist lispm-desktop-agent-list--folds)
           :expanded (copy-sequence lispm-desktop-agent-list--expanded)))
    (lispm-desktop-sidebar-insert-columns (lispm-desktop-tr "Name") (lispm-desktop-tr "Modified"))
    (dolist (group (lispm-agents-group-by-directory sessions live))
      (lispm-desktop-agent-list--insert-project group now live-ids))
    (lispm-desktop-agent-list--mark-working)))

;;;; The session at work

(defun lispm-desktop-agent-list--working-buffer (frame)
  "Return the agent buffer being worked on in FRAME, or nil: of the agent
buffers FRAME's windows show, the one selected last.  It stays the one
while the sidebar, or a file beside it, has the keyboard."
  (seq-find (lambda (buffer)
              (and (get-buffer-window buffer frame) (lispm-agents-buffer-p buffer)))
            (buffer-list frame)))

(defun lispm-desktop-agent-list--mark-working ()
  "Mark the row of the agent buffer being worked on in this sidebar's
frame, see `lispm-desktop-agent-list--working-buffer': the running
session's row, else its terminal's.  A session not listed, as one under
a folded project or a closed session, marks no row."
  (let* ((window (or (get-buffer-window) (get-buffer-window nil t)))
         (buffer (lispm-desktop-agent-list--working-buffer
                  (if window (window-frame window) (selected-frame)))))
    (lispm-desktop-sidebar-mark-current
     (and buffer (text-property-any (point-min) (point-max)
                                    'lispm-desktop-agent-list-buffer buffer)))))

(defun lispm-desktop-agent-list--follow-work (&rest _)
  "Mark the row of the agent buffer being worked on anew, in the agent
sidebar where it exists.  This is a `window-selection-change-functions'
and `window-buffer-change-functions' function: the mark follows the
user from one session to another, without drawing the sidebar again."
  (when-let* ((list (get-buffer lispm-desktop-agent-list-buffer-name)))
    (with-current-buffer list
      (lispm-desktop-agent-list--mark-working))))

(defun lispm-desktop-agent-list--redraw ()
  "Re-render the agent sidebar, keeping point on the same line, with the
sessions as they are known: session readers are not asked to read anew,
see `lispm-agents-reread-sessions-hook'."
  (lispm-desktop-sidebar-refresh-list 'agents))

(defun lispm-desktop-agent-list-refresh ()
  "Read the sessions anew and re-render the agent sidebar, keeping point
on the same line.  Session readers read anew first, see
`lispm-agents-reread-sessions-hook'."
  (interactive)
  (run-hooks 'lispm-agents-reread-sessions-hook)
  (lispm-desktop-agent-list--redraw))

(defvar lispm-desktop-agent-list--refresh-timer nil
  "The idle timer of a pending sidebar re-render, or nil.")

(defun lispm-desktop-agent-list--refresh-when-idle ()
  "Re-render the agent sidebar once Emacs is idle, unless that is pending.
Reading transcripts can take seconds the first time, so the re-render
never runs inside the code that asked for it.  Session readers are not
asked to read anew, see `lispm-desktop-agent-list--redraw'."
  (unless lispm-desktop-agent-list--refresh-timer
    (setq lispm-desktop-agent-list--refresh-timer
          (run-with-idle-timer
           0.2 nil (lambda ()
                     (setq lispm-desktop-agent-list--refresh-timer nil)
                     (lispm-desktop-agent-list--redraw))))))

(defun lispm-desktop-agent-list-refresh-on-exit (&optional terminal &rest _)
  "Refresh the agent sidebar once Emacs is idle after an agent exits.
TERMINAL is the exited terminal's buffer or process; other terminals
leave the sidebar alone."
  (let ((buffer (if (processp terminal) (process-buffer terminal) terminal)))
    (when (lispm-agents-buffer-p buffer)
      (lispm-ui-stream-emit lispm-desktop-agent-list-event-stream (list :exit buffer))
      (lispm-desktop-agent-list--refresh-when-idle))))

(defvar-local lispm-desktop-agent-list--status-shown nil
  "The sidebar label of this agent terminal when its status last changed.")

(defun lispm-desktop-agent-list-refresh-on-status (buffer)
  "Refresh the agent sidebar once Emacs is idle when agent terminal BUFFER's
label there changed, see `lispm-desktop-agent-list--running-label'.
Progress alone changes no label, so it never re-renders the sidebar."
  (when (lispm-agents-buffer-p buffer)
    (let ((label (lispm-desktop-agent-list--running-label buffer)))
      (unless (equal label (buffer-local-value 'lispm-desktop-agent-list--status-shown buffer))
        (with-current-buffer buffer
          (setq lispm-desktop-agent-list--status-shown label))
        (lispm-ui-stream-emit lispm-desktop-agent-list-event-stream (list :status buffer label))
        (lispm-desktop-agent-list--refresh-when-idle)))))

;;;; Acting on the session at point

(defun lispm-desktop-agent-list-context-menu (event)
  "Pop up the actions for the session clicked by mouse EVENT.
It is drawn as Mac OS 9's contextual menus were, see `lispm-ui-menu'."
  (interactive "e")
  (let* ((posn (event-start event))
         (session (with-current-buffer (window-buffer (posn-window posn))
                    (get-text-property (posn-point posn) 'lispm-agents-session))))
    (when session
      (pcase-let ((`(,x . ,y) (lispm-desktop-popup-frame-xy event)))
        (lispm-ui-menu
         (mapcar (lambda (entry)
                   (if (eq entry 'separator)
                       entry
                     (list :label (car entry)
                           :action (lambda () (lispm-agents-session-act (cdr entry) session)))))
                 `(,@(when (lispm-agents-session-resumable-p session)
                       `((,(lispm-desktop-tr "Resume") . resume)))
                   ,@(when (and (fboundp 'lispm-agents-session-model-resumable-p)
                                (lispm-agents-session-model-resumable-p session)
                                (not (lispm-agents-session-buffer (plist-get session :id))))
                       `((,(lispm-desktop-tr "Resume with…") . resume-with)))
                   (,(lispm-desktop-tr "Rename…") . rename)
                   (,(if (lispm-agents-archived-p session)
                         (lispm-desktop-tr "Unarchive")
                       (lispm-desktop-tr "Archive"))
                    . archive)
                   (,(lispm-desktop-tr "Delete…") . delete)
                   separator
                   (,(lispm-desktop-tr "Copy Session ID") . copy)
                   (,(lispm-desktop-tr "Open Transcript") . transcript)
                   (,(lispm-desktop-tr "Open Directory") . directory)))
         (1+ x) (1+ y))))))

(defun lispm-desktop-agent-list--session-at-point ()
  "Return the session of the sidebar entry at point."
  (or (get-text-property (point) 'lispm-agents-session)
      (user-error (lispm-desktop-tr "No session at point"))))

(defun lispm-desktop-agent-list-rename ()
  "Rename the session at point."
  (interactive)
  (lispm-agents-rename-session (lispm-desktop-agent-list--session-at-point)))

(defun lispm-desktop-agent-list-toggle-archive ()
  "Archive or unarchive the session at point."
  (interactive)
  (lispm-agents-toggle-archive-session (lispm-desktop-agent-list--session-at-point)))

(defun lispm-desktop-agent-list-delete ()
  "Move the session at point to the system trash."
  (interactive)
  (lispm-agents-delete-session (lispm-desktop-agent-list--session-at-point)))

(defun lispm-desktop-agent-list-copy-id ()
  "Copy the id of the session at point."
  (interactive)
  (lispm-agents-session-act 'copy (lispm-desktop-agent-list--session-at-point)))

(defun lispm-desktop-agent-list--open-at-point (open)
  "Show the sessions the session at point started when OPEN, else hide them.
A session that started none is said to have."
  (let ((session (lispm-desktop-agent-list--session-at-point)))
    (unless (save-excursion
              (beginning-of-line)
              (text-property-any (point) (line-end-position) 'lispm-desktop-agent-list-triangle t))
      (user-error (lispm-desktop-tr "The session at point started no sessions")))
    (lispm-desktop-agent-list--set-opened session open)))

(defun lispm-desktop-agent-list-open-sub-sessions ()
  "Show the sessions the session at point started, under it."
  (interactive)
  (lispm-desktop-agent-list--open-at-point t))

(defun lispm-desktop-agent-list-close-sub-sessions ()
  "Hide the sessions the session at point started."
  (interactive)
  (lispm-desktop-agent-list--open-at-point nil))

(defvar-keymap lispm-desktop-agent-list-mode-map
  :doc "Keymap for the agent sidebar."
  :parent special-mode-map
  "+" #'lispm-desktop-agent-list-new-menu
  "g" #'lispm-desktop-agent-list-refresh
  "r" #'lispm-desktop-agent-list-rename
  "a" #'lispm-desktop-agent-list-toggle-archive
  "A" #'lispm-desktop-agent-list-toggle-show-archived
  "D" #'lispm-desktop-agent-list-delete
  "w" #'lispm-desktop-agent-list-copy-id
  "<right>" #'lispm-desktop-agent-list-open-sub-sessions
  "<left>" #'lispm-desktop-agent-list-close-sub-sessions
  "n" #'forward-button
  "p" #'backward-button
  "TAB" #'forward-button
  "<backtab>" #'backward-button)

(lispm-agents-add-key-map 'lispm-desktop-agent-list-mode-map)

(define-derived-mode lispm-desktop-agent-list-mode special-mode "Agents"
  "Sidebar listing the agents' running and recorded sessions.
Each agent adds the key starting it, see `lispm-agents-define'.
\\{lispm-desktop-agent-list-mode-map}"
  (lispm-desktop-sidebar-setup-buffer))

(defun lispm-desktop-agent-list--main-buffer-p (buffer)
  "Return non-nil when BUFFER is an agent session or work view."
  (and (buffer-live-p buffer)
       (not (eq (buffer-local-value 'major-mode buffer)
                'lispm-desktop-shell-empty-mode))
       (or (lispm-agents-buffer-p buffer)
           (and (local-variable-p 'lispm-desktop-conversation-buffer buffer)
                (buffer-local-value 'lispm-desktop-conversation-buffer buffer))
           (with-current-buffer buffer
             (derived-mode-p 'lispm-chat-mode
                             'lispm-session-mode
                             'lispm-agents-work-mode
                             'lispm-office-mode)))))

(defun lispm-desktop-agent-list--background-session-p (buffer)
  "Return non-nil when BUFFER is a background LispM session transcript.
Hidden space-prefixed buffers, `lispm-session-mode' transcripts in the
chat interface, and the standing system agent's auto-restored session
buffer must not replace the welcome screen on startup or mode switch."
  (and (buffer-live-p buffer)
       (or (string-prefix-p " " (buffer-name buffer))
           (and (local-variable-p 'lispm-session-mode buffer)
                (buffer-local-value 'lispm-session-mode buffer)
                (or (eq (bound-and-true-p lispm-interface) 'chat)
                    (when-let* (((local-variable-p 'lispm-session-agent buffer))
                                (agent (buffer-local-value 'lispm-session-agent buffer)))
                      (and (fboundp 'lispm-system-agent-p)
                           (lispm-system-agent-p agent))))))))

(defun lispm-desktop-agent-list--fallback-buffer-p (buffer)
  "Return non-nil when BUFFER is an interactive agent view for fallback."
  (and (lispm-desktop-agent-list--main-buffer-p buffer)
       (not (lispm-desktop-agent-list--background-session-p buffer))))

(defun lispm-desktop-agent-list--main-fallback ()
  "Return the most recent interactive agent buffer, or the welcome screen."
  (or (seq-find #'lispm-desktop-agent-list--fallback-buffer-p
                (buffer-list (selected-frame)))
      (seq-find #'lispm-desktop-agent-list--fallback-buffer-p
                (buffer-list))
      (and (fboundp 'lispm-desktop-editor-splash-buffer)
           (lispm-desktop-editor-splash-buffer))))

(lispm-desktop-sidebar-define-view
 'agents :title (lispm-desktop-tr-noop "Agents") :icon "robot" :command 'lispm-desktop-sidebar-agents
 :help (lispm-desktop-tr-noop "Agent sessions")
 :buffer lispm-desktop-agent-list-buffer-name
 :mode #'lispm-desktop-agent-list-mode
 :render #'lispm-desktop-agent-list--render
 :main-predicate #'lispm-desktop-agent-list--main-buffer-p
 :main-fallback #'lispm-desktop-agent-list--main-fallback)

(defun lispm-desktop-sidebar-agents ()
  "Show the agent sessions in the left sidebar, or hide them when shown."
  (interactive)
  (lispm-desktop-sidebar-select 'agents))

(keymap-set lispm-agents-map "a" #'lispm-desktop-sidebar-agents)

(defvar lispm-desktop-agent-list--session-cache (make-hash-table :test #'eq)
  "Short-TTL cache `(TIMESTAMP . SESSIONS)' for reader-less agents.")

(defun lispm-desktop-agent-list--clear-session-cache (&rest _)
  "Invalidate cached sessions of reader-less agents on explicit reread."
  (clrhash lispm-desktop-agent-list--session-cache))

(defun lispm-desktop-agent-list--cached-read-sessions (orig agent sessions &optional recent)
  "Reuse reader-less AGENT's SESSIONS within 15s during sidebar rendering.
Delegates to ORIG otherwise; RECENT is passed through."
  (if (or noninteractive (not lispm-desktop-agent-list--rendering))
      (funcall orig agent sessions recent)
    (let* ((now (float-time))
           (entry (gethash agent lispm-desktop-agent-list--session-cache)))
      (if (and entry (< (- now (car entry)) 15.0))
          (cdr entry)
        (let ((fresh (funcall orig agent sessions recent)))
          (puthash agent (cons now fresh) lispm-desktop-agent-list--session-cache)
          fresh)))))
(defun lispm-desktop-agent-list--agents-changed ()
  "Show the agents anew once Emacs is idle, where the sidebar lists them,
shown or not.  This is on `lispm-agents-changed-hook' and
`lispm-agents-sessions-arrived-hook'."
  (when (get-buffer lispm-desktop-agent-list-buffer-name)
    (lispm-desktop-agent-list--refresh-when-idle)))

(defun lispm-desktop-setup-agent-list ()
  "Keep the agents sidebar current: as agents and sessions change, as
session readers get newer sessions, as agent terminals exit or say
what they are doing, and as the user turns to another session."
  (add-function :around lispm-agents-read-sessions-function
                #'lispm-desktop-agent-list--cached-read-sessions)
  (add-hook 'lispm-agents-reread-sessions-hook
            #'lispm-desktop-agent-list--clear-session-cache)
  (add-hook 'lispm-agents-sessions-changed-hook
            #'lispm-desktop-agent-list--clear-session-cache)
  (add-hook 'window-selection-change-functions #'lispm-desktop-agent-list--follow-work)
  (add-hook 'window-buffer-change-functions #'lispm-desktop-agent-list--follow-work)
  (add-hook 'lispm-agents-changed-hook #'lispm-desktop-agent-list--agents-changed)
  (add-hook 'lispm-agents-sessions-arrived-hook #'lispm-desktop-agent-list--agents-changed)
  (add-hook 'lispm-agents-sessions-changed-hook #'lispm-desktop-agent-list-refresh)
  (add-hook 'eat-exit-hook #'lispm-desktop-agent-list-refresh-on-exit)
  (add-hook 'lispm-desktop-term-exit-functions #'lispm-desktop-agent-list-refresh-on-exit)
  (add-hook 'lispm-desktop-term-status-functions #'lispm-desktop-agent-list-refresh-on-status))

(provide 'lispm-desktop-agent-list)
;;; lispm-desktop-agent-list.el ends here
