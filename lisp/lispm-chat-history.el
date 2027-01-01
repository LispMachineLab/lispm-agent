;;; lispm-chat-history.el --- Progressive chat history and draft positions  -*- lexical-binding: t; -*-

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

;; Draw the newest messages first.  Insert older items immediately after
;; the header, leaving the visible tail, prompt and draft in place.  A
;; chat owns its pending items and timer, even across window changes.

;;; Code:

(require 'text-property-search)
(require 'lispm-chat-items)

(defvar-local lispm-chat-drawn nil
  "The strings shown before the prompt, in order.")

(defvar-local lispm-chat-input-start nil
  "Marker where the text being written starts.")

(defvar-local lispm-chat-parsed nil
  "The last parsed session snapshot.
The plist records :buffer and its :tick, the streaming start :live,
the :stable items preceding it, and the complete list of :items.")

(defvar-local lispm-chat-drawn-items nil
  "Transcript items in the last render, excluding controls and status.")

(defun lispm-chat-history-anchor (pos &optional changed-from)
  "Remember POS by item, line and character within the line.
Keep a plain position for unkeyed text and for the untouched prefix
before CHANGED-FROM, so streaming costs no walk through older messages."
  (cond
   ((and changed-from (< pos changed-from)) pos)
   ((get-text-property pos 'lispm-chat-request)
    (list 'answer (get-text-property pos 'lispm-chat-request)
          (get-text-property pos 'lispm-chat-answer) pos))
   (t
    (if-let* ((property (cond ((get-text-property pos 'lispm-chat-key) 'lispm-chat-key)
                              ((get-text-property pos 'lispm-section-pos) 'lispm-section-pos))))
        (let* ((beg (previous-single-property-change (1+ pos) property nil (point-min)))
               (line (save-excursion (goto-char pos) (max beg (line-beginning-position)))))
          (list property (get-text-property pos property) beg (count-lines beg line) (- pos line)))
      pos))))

(defun lispm-chat--anchor-start (property value old)
  "Locate an item by PROPERTY and VALUE, trying its OLD start first."
  (if (and (< old (point-max)) (equal value (get-text-property old property)))
      (previous-single-property-change (1+ old) property nil (point-min))
    (save-excursion
      (goto-char (point-min))
      (when-let* ((match (text-property-search-forward property value #'equal)))
        (prop-match-beginning match)))))

(defun lispm-chat-history-position (anchor limit)
  "Resolve ANCHOR in redrawn history ending at LIMIT.
When folding hides the anchored line, stay on that item's title."
  (pcase anchor
    ((pred integerp) (min anchor limit))
    (`(answer ,token ,number ,old)
     ;; The same number on a replacement request is a different action.
     ;; If the old request vanished, stay on the non-interactive box edge.
     (or (when-let* ((beg (text-property-any (point-min) limit 'lispm-chat-request token))
                     (row (text-property-any beg limit 'lispm-chat-answer number))
                     ((eq token (get-text-property row 'lispm-chat-request))))
           row)
         (save-excursion
           (goto-char (min old limit))
           (line-beginning-position))))
    (`(,property ,value ,old ,line ,column)
     (save-excursion
       (save-restriction
         (narrow-to-region (point-min) limit)
         (if-let* ((beg (lispm-chat--anchor-start property value old)))
             (let ((end (next-single-property-change beg property nil limit)))
               (narrow-to-region beg end)
               (goto-char beg)
               (forward-line line)
               (when (eobp)
                 (goto-char beg)
                 (when (eq (char-after) ?\n) (forward-char)))
               (min (1- end) (line-end-position) (+ (point) column)))
           (min old limit)))))))

(defun lispm-chat--shift-entry (entry delta threshold)
  "Move draft undo ENTRY at or past THRESHOLD by DELTA characters."
  (pcase entry
    ((pred integerp)
     (and (>= entry threshold) (+ entry delta)))
    (`(,(and beg (pred integerp)) . ,(and end (pred integerp)))
     (and (>= beg threshold) (cons (+ beg delta) (+ end delta))))
    (`(,(and text (pred stringp)) . ,(and pos (pred integerp)))
     (and (>= (abs pos) threshold)
          (cons text (if (< pos 0) (- pos delta) (+ pos delta)))))
    (`(nil ,property ,value ,beg . ,end)
     (and (>= beg threshold)
          (cl-list* nil property value (+ beg delta) (+ end delta))))
    (`(apply ,(and n (pred integerp)) ,beg ,end . ,rest)
     (and (>= beg threshold)
          (append (list 'apply n (+ beg delta) (+ end delta)) rest)))
    (_ entry)))

(defun lispm-chat--shift-undo (undo-list delta threshold &optional in-place)
  "Move draft edits in UNDO-LIST at or past THRESHOLD by DELTA.
With IN-PLACE, update the buffer's own list cells.  Emacs keys redo
records by cell identity and keeps pending undos as tails of that list.
Keep leading undo boundaries, including one just before a new edit."
  (if (or (not (consp undo-list)) (zerop delta))
      undo-list
    (let ((result (if in-place undo-list (copy-sequence undo-list)))
          previous)
      (cl-loop for cell on result
               for entry = (car cell)
               for shifted = (lispm-chat--shift-entry entry delta threshold)
               do (cond
                   ((or shifted (null entry))
                    (setcar cell shifted)
                    (setq previous cell))
                   (previous (setcdr previous (cdr cell)))
                   (t (setq result (cdr cell)))))
      result)))

(defun lispm-chat-shift-draft (old-input)
  "Adjust draft undo records for output inserted before OLD-INPUT."
  (let ((delta (- lispm-chat-input-start old-input)))
    ;; Ordinary pending undo shares the buffer list's tail.  Selective
    ;; undo can use a separate list.  Shift a copy before changing the
    ;; original in place so that even a shared tail moves only once.
    (when (and undo-in-region (consp pending-undo-list))
      (setq pending-undo-list
            (lispm-chat--shift-undo pending-undo-list delta old-input)))
    (setq buffer-undo-list
          (lispm-chat--shift-undo buffer-undo-list delta old-input t))))

(defcustom lispm-chat-initial-items (unless noninteractive 32)
  "Number of recent messages to format immediately in a new chat.
Older messages are added in small batches while the chat is visible.
Use nil for complete synchronous formatting, the default in batch mode."
  :type '(choice (const :tag "All messages" nil) (integer :tag "Recent messages"))
  :group 'lispm-chat)

(defvar-local lispm-chat-pending-items nil
  "Undrawn messages, newest first, in the current transcript snapshot.")

(defvar-local lispm-chat--history-source nil
  "Complete item list from which the pending messages were taken.")

(defvar-local lispm-chat--history-timer nil
  "One-shot timer for the next group of older messages in this chat.")

(defun lispm-chat-history-cancel ()
  "Stop pending history work for this view."
  (when (timerp lispm-chat--history-timer)
    (cancel-timer lispm-chat--history-timer)
    (setq lispm-chat--history-timer nil)))

(defun lispm-chat-history-plan (items)
  "Split ITEMS into (PENDING . VISIBLE) without committing the new draw.
PENDING is in reverse order for prepending batches.  VISIBLE is in
transcript order.  If formatting is interrupted, the old draw still
describes the text on screen and the next redraw retries the new tail.
Only a new view starts with a limited history.  Rebase pending items
when the transcript changes, without hiding already visible turns when
a new message arrives."
  (cond
   ((and lispm-chat-initial-items lispm-chat-pending-items
         (eq lispm-chat--history-source items))
    (cons lispm-chat-pending-items lispm-chat-drawn-items))
   ((or lispm-chat-pending-items (null lispm-chat-drawn))
    (let* ((limit (or lispm-chat-initial-items most-positive-fixnum))
           (count (max 0 (- (length items) (max 1 limit))))
           (skip (if lispm-chat-pending-items (min count (length lispm-chat-pending-items)) count)))
      (cons (nreverse (cl-subseq items 0 skip)) (nthcdr skip items))))
   (t (cons nil items))))

(defun lispm-chat-history-commit (items plan strings)
  "Record PLAN for ITEMS once STRINGS have reached the chat buffer."
  (setq lispm-chat-drawn strings
        lispm-chat-drawn-items (cdr plan)
        lispm-chat-pending-items (car plan)
        lispm-chat--history-source (and lispm-chat-pending-items items)))

(defun lispm-chat-history-current-p ()
  "Whether the chat still owns the transcript version awaiting display."
  (let ((buffer (plist-get lispm-chat-parsed :buffer)))
    (and lispm-chat-agent (eq (lispm-agent-view lispm-chat-agent) (current-buffer))
         (buffer-live-p buffer) (eq buffer (lispm-agent-buffer lispm-chat-agent))
         (eq lispm-chat--history-source (plist-get lispm-chat-parsed :items))
         (eql (buffer-modified-tick buffer) (plist-get lispm-chat-parsed :tick)))))

(defun lispm-chat--history-insert (items strings)
  "Prepend ITEMS and their formatted STRINGS without moving the visible tail.
Markers at the old first item follow their text, including the mark,
window starts and points in other windows.  Do not record a draft edit."
  (let ((old-input (marker-position lispm-chat-input-start))
        (start (+ (point-min) (length (car lispm-chat-drawn))))
        (deactivate-mark nil))
    (let ((buffer-undo-list t)
          (inhibit-read-only t)
          (inhibit-modification-hooks t))
      (save-excursion
        (goto-char start)
        (apply #'insert-before-markers strings)))
    (lispm-chat-shift-draft old-input)
    (setq lispm-chat-drawn (cons (car lispm-chat-drawn)
                                 (append strings (cdr lispm-chat-drawn)))
          lispm-chat-drawn-items (append items lispm-chat-drawn-items))))

(defun lispm-chat-history-more (&optional all)
  "Draw a small group of pending messages, or ALL for a history command.
No callback keeps an insertion position across an edit or window change."
  (let* ((pending lispm-chat-pending-items)
         (rest (and (lispm-chat-history-current-p) pending))
         (deadline (+ (float-time) 0.006))
         (limit 32)
         strings items)
    (while (and rest
                (or all (null items)
                    (and (> limit 0) (< (float-time) deadline) (not (input-pending-p)))))
      (let ((item (pop rest)))
        (push (lispm-chat-item-string item lispm-chat-rendered) strings)
        (push item items))
      (cl-decf limit))
    ;; Rendering can call media handlers.  Never install an obsolete batch.
    (when (and items (eq pending lispm-chat-pending-items) (lispm-chat-history-current-p))
      (lispm-chat--history-insert items strings)
      (setq lispm-chat-pending-items rest)
      (unless rest
        (setq lispm-chat--history-source nil)
        (lispm-chat-history-cancel)))))

(defun lispm-chat--history-pump (chat redraw)
  "Continue a visible CHAT, asking REDRAW to reconcile a changed transcript."
  (when (buffer-live-p chat)
    (with-current-buffer chat
      (setq lispm-chat--history-timer nil)
      (when (and lispm-chat-pending-items (get-buffer-window chat 'visible)
                 lispm-chat-agent (eq (lispm-agent-view lispm-chat-agent) chat)
                 (buffer-live-p (lispm-agent-buffer lispm-chat-agent)))
        (cond
         ;; A later command or window change resumes a restricted chat.
         ((or (buffer-narrowed-p) (bound-and-true-p isearch-mode)) nil)
         ((input-pending-p) (lispm-chat-history-schedule redraw))
         ;; Leave streaming edits to the coalesced redraw.  It schedules
         ;; another batch with the new snapshot once the edit is drawn.
         ((not (lispm-chat-history-current-p)) (funcall redraw lispm-chat-agent))
         (t
          (lispm-chat-history-more)
          (lispm-chat-history-schedule redraw)))))))

(defun lispm-chat-history-schedule (redraw)
  "Schedule a batch while visible, calling REDRAW with the agent on edits.
A one-shot timer leaves time for input between batches.  A hidden
chat stops scheduling until the next window change."
  (when (and lispm-chat-pending-items (not lispm-chat--history-timer)
             (get-buffer-window (current-buffer) 'visible))
    (setq lispm-chat--history-timer
          (run-at-time 0.012 nil #'lispm-chat--history-pump (current-buffer) redraw))))

(provide 'lispm-chat-history)
;;; lispm-chat-history.el ends here
