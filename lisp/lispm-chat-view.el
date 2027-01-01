;;; lispm-chat-view.el --- Chat transcript parsing, incremental redraw, and approval prompts  -*- lexical-binding: t; -*-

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

;; Org-to-item conversion, incremental chat buffer redrawing,
;; approval/restart prompt rendering, status spinner, and runtime
;; change hooks.

;;; Code:

(require 'lispm-core)
(require 'lispm-transcript)
(require 'lispm-runtime)
(require 'lispm-control-plane)
(require 'lispm-inspect)
(require 'lispm-sandbox)
(require 'lispm-chat-items)
(require 'lispm-chat-history)
(require 'lispm-chat-approval)

(defvar-local lispm-chat-prompt-start nil
  "Marker where the input prompt starts; everything before it is drawn.")

(defvar lispm-stage-prompt-position-function)

(defun lispm-chat-prompt-position (&optional buffer)
  "Return the prompt marker position in BUFFER (default current buffer), or nil."
  (let ((buf (or buffer (current-buffer))))
    (when (and (buffer-live-p buf)
               (local-variable-p 'lispm-chat-prompt-start buf))
      (let ((marker (buffer-local-value 'lispm-chat-prompt-start buf)))
        (when (markerp marker)
          (marker-position marker))))))

(setq lispm-stage-prompt-position-function #'lispm-chat-prompt-position)

(defvar-local lispm-chat--dirty 1
  "The first position of the session changed since it was last read.")

(defvar-local lispm-chat--render-timer nil
  "Pending redraw.")

(defvar-local lispm-chat-busy-since nil
  "When the agent started working, or nil while it is idle.")

(defvar-local lispm-chat-closing nil
  "Non-nil while this chat is being closed.")

(defcustom lispm-chat-defer-hidden-redraws t
  "When non-nil, defer redraws and spinner animation for hidden chat buffers."
  :type 'boolean
  :group 'lispm-chat)

(defvar-local lispm-chat--needs-redraw nil
  "Non-nil when a hidden chat buffer changed and should redraw once visible.")

(defvar lispm-chat--spinner-timer nil
  "Timer turning the spinners of busy agents.")

(defconst lispm-chat--spinner ["·" "✢" "✳" "✶" "✻" "✽" "✻" "✶" "✳" "✢"]
  "Frames of the working indicator.")


;;;; Reading the session

(defun lispm-chat--assistant-items (section)
  "Items of the assistant SECTION."
  (let (items)
    (dolist (part (lispm-transcript-parts section))
      (pcase (plist-get part :kind)
        ('text (push (list :kind 'text :text (plist-get part :text)) items))
        ('tool
         (push (list :kind 'tool
                     :key (plist-get part :id)
                     :name (plist-get part :name)
                     :state (plist-get part :state)
                     :input (plist-get part :input)
                     :result (plist-get part :result) :failed (plist-get part :error)
                     :preview (plist-get part :preview) :images (plist-get part :images)
                     :stopped (plist-get part :stopped))
               items))
        ('block
         (let ((block (plist-get part :block)))
           (cond
            ((lispm-thought-block-p block)
             (when-let* ((text (lispm-thought-block-text block)))
               (push (list :kind 'thought :key (format "thought@%d" (plist-get part :pos))
                           :text (string-trim text))
                     items)))
            ((equal (plist-get part :type) "fallback")
             (push (list :kind 'note :text (lispm-tr "A fallback model took over this response.")) items)))))))
    (nreverse items)))

(defun lispm-chat--live-items (buffer)
  "Items of the response streaming into the session BUFFER."
  (mapcar (lambda (segment)
            (pcase (plist-get segment :kind)
              ('text (list :kind 'text :text (plist-get segment :text) :live t))
              ('thinking (list :kind 'thought :key "thought@live" :text (plist-get segment :text) :live t))
              ('tool (list :kind 'tool :name (plist-get segment :name) :state "WRITING"))))
          (lispm-live-segments buffer)))

(defun lispm-chat--condition-note (section)
  "A note of the condition SECTION holds, once a restart settled it, or nil.
A condition still waiting is the prompt below the chat, not an item."
  (when-let* ((condition (lispm-transcript-section-condition section))
              (restart (plist-get condition :restart)))
    (list :kind 'note
          :text (format "%s\n↻ %s%s" (plist-get condition :message)
                        (lispm-restart-description condition restart)
                        (pcase (plist-get condition :value)
                          ('nil "")
                          (`(,backend . ,model)
                           (format ": %s%s" backend (if model (format ", %s" model) "")))
                          (value (format ": %s" value)))))))

(defun lispm-chat--section-items (beg end)
  "Items of the top-level sections of the current buffer between BEG and END."
  (let (items)
    (dolist (section (lispm-transcript-sections beg end))
      (let ((kind (plist-get section :kind))
            (section-pos (plist-get section :start))
            section-items)
        (if (plist-get section :ignore)
            ;; A response left out of the conversation, after it was cut
            ;; short or refused: say it was there.
            (when (eq kind 'assistant)
              (let ((text (mapconcat (lambda (i) (or (plist-get i :text) ""))
                                     (seq-filter (lambda (i) (eq (plist-get i :kind) 'text))
                                                 (lispm-chat--assistant-items section))
                                     " ")))
                (push (list :kind 'note
                            :text (if (string-blank-p text)
                                      (lispm-tr "A response, left out of the conversation.")
                                    (lispm-tr "Left out of the conversation: %s"
                                              (lispm-oneline text 70))))
                      section-items)))
          (pcase kind
            ('user
             (let ((text (lispm-transcript-section-text section)))
               (unless (string-empty-p text)
                 (push (list :kind 'user :text text
                             :images (lispm-transcript-images (plist-get section :body)
                                                               (plist-get section :end)))
                       section-items))))
            ('message
             (push (list :kind 'user :from (plist-get section :arg)
                         :text (lispm-transcript-section-text section)
                         :images (lispm-transcript-images (plist-get section :body)
                                                           (plist-get section :end)))
                   section-items))
            ('event
             (push (list :kind 'event :name (plist-get section :arg)
                         :text (lispm-transcript-section-text section))
                   section-items))
            ('from-lispm
             (push (list :kind 'user :from "LispM" :text (lispm-transcript-section-text section))
                   section-items))
            ('summary
             (push (list :kind 'summary :key (format "summary@%d" section-pos)
                         :text (lispm-transcript-section-text section))
                   section-items))
            ('note
             (push (list :kind 'note :text (lispm-transcript-section-text section)) section-items))
            ('condition
             (when-let* ((note (lispm-chat--condition-note section)))
               (push note section-items)))
            ('assistant
             (setq section-items (lispm-chat--assistant-items section)))))
        (dolist (item section-items)
          (push (append item (list :section-pos section-pos)) items))))
    (nreverse items)))

(defun lispm-chat--read (buffer &optional stable)
  "Items of the org session BUFFER, as (LIVE-START STABLE-ITEMS LIVE-ITEMS).
LIVE-START is where the response streaming in starts, or nil; the
stable items are those before it.  STABLE, if non-nil, are the stable
items, already known."
  (with-current-buffer buffer
    (save-excursion
      (save-restriction
        (widen)
        (let ((live (car (lispm-live-region buffer))))
          (list live
                (or stable (lispm-chat--section-items (point-min) (or live (point-max))))
                (and live (lispm-chat--live-items buffer))))))))

(defun lispm-chat-items (buffer)
  "The conversation in the org session BUFFER, as display items."
  (apply #'append (cdr (lispm-chat--read buffer))))

(defun lispm-chat--preserve-tool-groups (items)
  "Keep expanded calls and calls under a reader visible in new groups in ITEMS."
  (when lispm-chat-drawn-items
    (let (reading)
      (dolist (window (get-buffer-window-list (current-buffer) nil t))
        (let ((pos (window-point window)))
          (when (or (< pos lispm-chat-prompt-start) (lispm-chat-window-scrolled-up-p window))
            (push (get-text-property pos 'lispm-chat-key) reading)
            (push (get-text-property (window-start window) 'lispm-chat-key) reading))))
      (dolist (item items)
        (when-let* ((calls (plist-get item :calls))
                    (key (plist-get item :key))
                    ;; A stored nil means the user explicitly folded this group.
                    ((eq (gethash key lispm-chat-expanded 'unset) 'unset))
                    ((seq-some (lambda (call)
                                 (let ((id (plist-get call :key)))
                                   (or (gethash id lispm-chat-expanded) (member id reading))))
                               calls)))
          (puthash key t lispm-chat-expanded))))))

(defun lispm-chat--items (agent)
  "The items of AGENT's session, read again only as far as it changed.
While a response streams in, what precedes it is not read again
unless it was edited."
  (let ((buffer (lispm-agent-buffer agent)))
    (when (buffer-live-p buffer)
      (let* ((tick (buffer-modified-tick buffer))
             (old lispm-chat-parsed))
        (if (and (eq (plist-get old :buffer) buffer) (eql (plist-get old :tick) tick))
            (plist-get old :items)
          (let* ((live-start (car (lispm-live-region buffer)))
                 (reuse (and (eq (plist-get old :buffer) buffer) live-start
                             (eql (plist-get old :live) live-start)
                             (>= lispm-chat--dirty live-start)))
                 (read (lispm-chat--read buffer (and reuse (plist-get old :stable))))
                 (stable (if reuse (nth 1 read) (lispm-chat-group-tools (nth 1 read))))
                 (items (append stable (nth 2 read))))
            (unless reuse (lispm-chat--preserve-tool-groups stable))
            (setq lispm-chat-parsed (list :buffer buffer :tick tick :live (nth 0 read)
                                           :stable stable :items items)
                  lispm-chat--dirty most-positive-fixnum)
            items))))))


;;;; Status

(defun lispm-chat--status (agent)
  "The line saying what AGENT is doing, or nil when it is not working."
  (let ((state (lispm-agent-state agent)))
    (when (lispm-agent-working-p agent)
      (let* ((seconds (if lispm-chat-busy-since
                          (floor (- (float-time) lispm-chat-busy-since))
                        0))
             (frame (aref lispm-chat--spinner
                          (mod (floor (* 4 (float-time))) (length lispm-chat--spinner))))
             (status (or (lispm-agent-status agent) ""))
             (verb (cond ((eq state 'compacting) (lispm-tr "Compacting conversation…"))
                         ((eq state 'aborting) (lispm-tr "Stopping…"))
                         (t (pcase (lispm-agent-activity agent)
                              (`(running . ,tool) (lispm-tr "Running %s…" tool))
                              (`(writing . ,tool) (lispm-tr "Writing a call of %s…" tool))
                              ('retry (lispm-tr "Thinking… (%s)" status))
                              ((and 'waiting (guard (not (string-empty-p status))))
                               (concat (upcase (substring status 0 1)) (substring status 1) "…"))
                              (_ (lispm-tr "Thinking…")))))))
        (concat "\n"
                (propertize (concat frame " " verb) 'face 'lispm-chat-accent)
                (propertize (concat " " (lispm-tr "(%ds · C-c C-c to interrupt)" seconds)) 'face 'lispm-chat-dim)
                "\n")))))

(defun lispm-chat--queued (agent)
  "The inputs waiting for AGENT, or nil."
  (when-let* ((inbox (lispm-agent-inbox agent)))
    (concat "\n"
            (mapconcat (lambda (entry)
                         (propertize (lispm-chat-prompted
                                      (concat (cond ((plist-get entry :from)
                                                     (lispm-tr "[from %s] " (plist-get entry :from)))
                                                    ((plist-get entry :event)
                                                     (format "[%s] " (plist-get entry :event)))
                                                    (t ""))
                                              (plist-get entry :text)))
                                     'face 'lispm-chat-dim))
                       inbox "\n")
            (when (or (lispm-agent-busy-p agent) (cdr inbox))
              (propertize (concat "\n  ⎿  " (lispm-tr "queued; sent when the agent is free"))
                          'face 'lispm-chat-dim))
            "\n")))

(defun lispm-chat-rule ()
  "A rule across the chat."
  (propertize (make-string (lispm-chat-width) ?─) 'face 'lispm-chat-dim))

(defun lispm-chat--strings (agent items visible)
  "Render VISIBLE messages using all of AGENT's ITEMS for approval previews."
  (append (list (lispm-chat-read-only (lispm-chat-header agent)))
          (lispm-chat-item-strings visible)
          (mapcar #'lispm-chat-read-only
                  (delq nil (list (lispm-chat--queued agent)
                                  (lispm-chat-decision-prompt agent items)
                                  (lispm-chat--status agent)
                                  (propertize (concat "\n" (lispm-chat-rule) "\n")
                                              'lispm-chat-input-rule t))))))


;;;; Drawing


(defvar-local lispm-chat-unseen-output nil
  "Non-nil when new output arrived while the chat window was scrolled up.")


(defun lispm-chat--replace-output (pos new)
  "Replace the drawn suffix from POS with NEW, leaving draft history intact."
  (let* ((old-input (marker-position lispm-chat-input-start))
         (old-mark (mark t))
         (anchor (when (and old-mark (<= pos old-mark) (< old-mark lispm-chat-prompt-start))
                   (if (region-active-p) (lispm-chat-history-anchor old-mark) old-mark))))
    (let ((buffer-undo-list t)
          (deactivate-mark nil)
          (inhibit-read-only t)
          (inhibit-modification-hooks t))
      (save-excursion
        (delete-region pos lispm-chat-prompt-start)
        (goto-char pos)
        (apply #'insert new)))
    ;; Draft marks move automatically.  A selected result may have gained
    ;; a group heading above it, shifting both endpoints of the selection.
    (when anchor
      (set-marker (mark-marker) (lispm-chat-history-position anchor lispm-chat-prompt-start)))
    (lispm-chat-shift-draft old-input)))

(defun lispm-chat-window-scrolled-up-p (window)
  "Return non-nil if chat WINDOW is scrolled above its bottom prompt."
  (and (window-live-p window)
       (markerp lispm-chat-prompt-start)
       (let ((prompt (marker-position lispm-chat-prompt-start))
             (start (window-start window)))
         ;; A long draft can put the prompt above the first visible row.
         (and prompt (< start prompt)
              ;; Wheel and scroll-bar gestures may leave point in the draft.
              ;; Following depends on the viewport, not the cursor position.
              (if noninteractive
                  (> (count-lines start prompt)
                     (max 1 (- (window-body-height window) 2)))
                (not (pos-visible-in-window-p prompt window)))))))

(defun lispm-chat--window-state (window &optional changed-from)
  "Capture WINDOW's reading or draft position before redrawing from CHANGED-FROM."
  (let ((pos (window-point window))
        (start (window-start window)))
    (cond
     ;; A visible prompt does not imply following: TAB on a result should
     ;; keep the same item under point, even across another streaming redraw.
     ;; The divider belongs to the input.  Leaving point there (e.g. when
     ;; exiting insert mode) must not suspend following a visible prompt.
     ((or (lispm-chat-window-scrolled-up-p window)
          (and (< pos lispm-chat-prompt-start)
               (or (not (get-text-property pos 'lispm-chat-input-rule))
                   (and (eq window (selected-window)) (region-active-p)))))
      (let ((top (lispm-chat-history-anchor start changed-from)))
        ;; Wheel gestures can leave point in the off-screen draft.  Detect
        ;; that before the prompt moves, or new output may cover the old point.
        (list window 'reading (if (>= pos lispm-chat-prompt-start) top
                                (lispm-chat-history-anchor pos changed-from))
              top (window-vscroll window t))))
     ((and (>= start lispm-chat-prompt-start) (>= pos lispm-chat-input-start)
           (> (point-max) lispm-chat-input-start))
      (list window 'editing (- (point-max) pos) (- (point-max) start)
            (window-vscroll window t)))
     ((>= pos lispm-chat-input-start)
      (list window 'draft (- (point-max) pos)))
     (t (list window 'follow)))))

(defun lispm-chat--restore-viewport (window pos start vscroll)
  "Restore WINDOW's POS, first visible character START and pixel offset VSCROLL."
  (set-window-point window pos)
  (unless (= (window-start window) start)
    (set-window-start window start t))
  ;; Restore partial first-line visibility after restoring the text anchor.
  (unless (= (window-vscroll window t) vscroll)
    (set-window-vscroll window vscroll t)))

(defun lispm-chat--restore-window (state output-changed)
  "Restore window STATE and flag OUTPUT-CHANGED while reading history."
  (pcase state
    (`(,window editing ,offset ,top ,vscroll)
     (lispm-chat--restore-viewport window (- (point-max) offset) (- (point-max) top) vscroll))
    (`(,window reading ,pos ,start ,vscroll)
     (let* ((safe-start (lispm-chat-history-position start lispm-chat-prompt-start))
            (target (lispm-chat-history-position pos lispm-chat-prompt-start))
            (keep-region (and (eq window (selected-window)) (region-active-p)))
            (safe-point (if keep-region target (max safe-start target))))
       (lispm-chat--restore-viewport window safe-point safe-start vscroll)
       (when (and output-changed (lispm-chat-window-scrolled-up-p window))
         (setq lispm-chat-unseen-output t))))
    (`(,window ,mode . ,offset)
     (let ((target (if (eq mode 'draft) (- (point-max) (car offset)) (point-max))))
       (set-window-point window target)
       (when (eq window (selected-window)) (goto-char target))
       ;; Recentring on the end would scroll an earlier edit out of view
       ;; when the first rows of a long draft still share space with history.
       (when (= target (point-max)) (lispm-chat-follow window))))))

(defun lispm-chat--markdown-range (old new line beg end)
  "Map BEG to END in OLD to a range in NEW, starting at LINE.
Match consecutive runs of text, skipping only inline delimiters that
appeared or disappeared.  Never jump to another occurrence of a word."
  (let ((i line) (j line) start)
    (catch 'unrelated
      (while (< i end)
        (let* ((difference (compare-strings old i end new j nil))
               (same (if (eq difference t) (- end i) (1- (abs difference)))))
          (cond
           ((> same 0)
            ;; Anchor to the first selected character which survived.
            (when (and (not start) (< beg (+ i same)))
              (setq start (+ j (max 0 (- beg i)))))
            (cl-incf i same)
            (cl-incf j same))
           ((memq (aref old i) '(?* ?_ ?`)) (cl-incf i))
           ((and (< j (length new)) (memq (aref new j) '(?* ?_ ?`))) (cl-incf j))
           (t (throw 'unrelated nil)))))
      (cons (or start j) j))))

(defun lispm-chat--streaming-selection (pos old new)
  "Return moved (POINT . MARK) after inline Markdown changes in a live reply.
OLD and NEW are the changed strings at POS."
  (when (and old new (eq (window-buffer) (current-buffer)) (use-region-p)
             (<= pos (region-beginning))
             (<= (region-end) (+ pos (length old))))
    (let* ((beg (- (region-beginning) pos))
           (end (- (region-end) pos))
           (line (save-excursion
                   (goto-char (region-beginning))
                   (max 0 (- (line-beginning-position) pos))))
           (range (and (< line (length new))
                       (lispm-chat--markdown-range old new line beg end))))
      (when (and range (or (/= (car range) beg) (/= (cdr range) end)))
        (if (< (point) (mark))
            (cons (+ pos (car range)) (+ pos (cdr range)))
          (cons (+ pos (cdr range)) (+ pos (car range))))))))

(defun lispm-chat-redraw-now ()
  "Bring the current chat up to date, from the first string that changed."
  (setq lispm-chat--needs-redraw nil)
  (let* ((all (lispm-chat--items lispm-chat-agent))
         (plan (lispm-chat-history-plan all))
         (items (cdr plan))
         (prompt-changed (lispm-chat-prepare-prompt))
         (strings (lispm-chat--strings lispm-chat-agent all items))
         (old lispm-chat-drawn)
         ;; There is one string per item after the header.  Use the old
         ;; item's identity even if the new reply is already finalized.
         (previous (cons nil lispm-chat-drawn-items))
         (new strings)
         (pos (point-min)))
    (while (and old new (equal-including-properties (car old) (car new)))
      (setq pos (+ pos (length (car old))) old (cdr old) new (cdr new)
            previous (cdr previous)))
    (when (or old new)
      (let ((windows (mapcar (lambda (window) (lispm-chat--window-state window pos))
                             (get-buffer-window-list (current-buffer) nil t)))
            (output-changed (or prompt-changed
                                (not (equal items lispm-chat-drawn-items))))
            (selection (and (plist-get (car previous) :live)
                            (lispm-chat--streaming-selection pos (car old) (car new))))
            (in-input (>= (point) lispm-chat-input-start))
            (from-end (- (point-max) (point)))
            (here (point)))
        (lispm-chat--replace-output pos new)
        (goto-char (if in-input (- (point-max) from-end) (min here lispm-chat-prompt-start)))
        (dolist (state windows)
          (lispm-chat--restore-window state output-changed))
        (when selection
          (goto-char (car selection))
          (set-marker (mark-marker) (cdr selection)))))
    (lispm-chat-history-commit all plan strings)
    (when lispm-chat-update-footer-function
      (funcall lispm-chat-update-footer-function))
    (when lispm-chat-refresh-jump-bars-function
      (funcall lispm-chat-refresh-jump-bars-function))
    (lispm-chat-history-schedule #'lispm-chat-schedule)))

(setq lispm-chat-redraw-choice-function #'lispm-chat-redraw-now)

(defun lispm-chat-follow (window &optional lines)
  "Scroll WINDOW so that the input, and the LINES (3) below it, are in sight:
the hints, or the menu of / commands."
  (let ((posn (posn-at-point (point-max) window))
        (lines (or lines 3)))
    (when (or (null posn)
              (> (+ (cdr (posn-x-y posn)) (* lines (default-line-height)))
                 (window-body-height window t)))
      (with-selected-frame (window-frame window)
        (with-selected-window window
          (let ((saved (point)))
            (goto-char (point-max))
            (recenter (- lines))
            (goto-char saved)))))))

(defun lispm-chat-visible-p (chat)
  "Return non-nil when CHAT is visible in a window or deferral is disabled."
  (and (buffer-live-p chat)
       (or (not lispm-chat-defer-hidden-redraws)
           (and (get-buffer-window chat 'visible) t))))

(defun lispm-chat-redraw (chat)
  "Redraw CHAT now."
  (when (buffer-live-p chat)
    (with-current-buffer chat
      ;; An immediate echo supersedes any earlier coalesced redraw.
      (when (timerp lispm-chat--render-timer)
        (cancel-timer lispm-chat--render-timer))
      (setq lispm-chat--render-timer nil
            lispm-chat--needs-redraw nil)
      (when (and lispm-chat-agent (buffer-live-p (lispm-agent-buffer lispm-chat-agent)))
        (lispm-chat-redraw-now)))))

(defun lispm-chat-schedule (agent)
  "Redraw AGENT's chat shortly, once for a burst of changes."
  (let ((chat (and agent (lispm-agent-view agent))))
    (when (buffer-live-p chat)
      (with-current-buffer chat
        (if (lispm-chat-visible-p chat)
            (unless (timerp lispm-chat--render-timer)
              (setq lispm-chat--render-timer (run-at-time 0.05 nil #'lispm-chat-redraw chat)))
          (setq lispm-chat--needs-redraw t))))))

(defun lispm-chat--state-changed (agent)
  "Note when AGENT starts or stops working, and redraw its chat."
  (let ((chat (lispm-agent-view agent)))
    (when (buffer-live-p chat)
      (lispm-control-plane-set-viewport agent (lispm-chat-visible-p chat))
      (with-current-buffer chat
        (if (not (lispm-agent-working-p agent))
            (setq lispm-chat-busy-since nil)
          (unless lispm-chat-busy-since
            (setq lispm-chat-busy-since (float-time)))))
      (lispm-chat--animate)
      (lispm-chat-schedule agent))))

(defun lispm-chat--busy-agents ()
  "The agents working while their chat is visible."
  (seq-filter (lambda (a) (and (lispm-chat-visible-p (lispm-agent-view a))
                               (lispm-agent-working-p a)))
              (lispm-agents)))

(defun lispm-chat--on-window-change (frame-or-window)
  "Flush pending redraws and restart spinner for visible chats in FRAME-OR-WINDOW."
  (let ((any-busy nil)
        (seen (make-hash-table :test #'eq)))
    (walk-windows
     (lambda (win)
       (let ((buf (window-buffer win)))
         (when (and (buffer-live-p buf) (not (gethash buf seen)))
           (puthash buf t seen)
           (with-current-buffer buf
             (when (and (derived-mode-p 'lispm-chat-mode) lispm-chat-agent)
               (lispm-control-plane-set-viewport lispm-chat-agent t)
               (when lispm-chat--needs-redraw
                 (lispm-chat-redraw buf))
               (lispm-chat-history-schedule #'lispm-chat-schedule)
               (when (lispm-agent-working-p lispm-chat-agent)
                 (setq any-busy t)))))))
     'no-minibuf
     (and (framep frame-or-window) frame-or-window))
    (dolist (agent (lispm-agents))
      (let ((chat (lispm-agent-view agent)))
        (when (and (buffer-live-p chat) (not (gethash chat seen)))
          (lispm-control-plane-set-viewport agent (lispm-chat-visible-p chat)))))
    (when any-busy
      (lispm-chat--animate))))

(defun lispm-chat--animate ()
  "Keep the spinners of working agents turning, and stop when none is."
  (let ((busy (lispm-chat--busy-agents)))
    (cond ((and busy (not (timerp lispm-chat--spinner-timer)))
           (setq lispm-chat--spinner-timer
                 (run-at-time 0.25 0.25 (lambda ()
                                          (mapc #'lispm-chat-schedule (lispm-chat--busy-agents))
                                          (lispm-chat--animate)))))
          ((and (null busy) (timerp lispm-chat--spinner-timer))
           (cancel-timer lispm-chat--spinner-timer)
           (setq lispm-chat--spinner-timer nil)))))

(defun lispm-chat--transcript-changed (beg _end _length)
  "Note that the session in the current buffer changed from BEG; redraw its chat."
  (let ((chat (and lispm-session-agent (lispm-agent-view lispm-session-agent))))
    (when (buffer-live-p chat)
      (with-current-buffer chat
        (setq lispm-chat--dirty (min lispm-chat--dirty beg)))
      (lispm-chat-schedule lispm-session-agent))))

(defun lispm-chat-hide-transcript (buffer)
  "Give the org BUFFER a name that keeps it out of buffer lists."
  (with-current-buffer buffer
    (unless (string-prefix-p " " (buffer-name))
      (rename-buffer (format " *lispm transcript %s*" (file-name-base buffer-file-name)) t))))

(defun lispm-chat--watch-transcript ()
  "Redraw the chat when the session's org buffer changes; keep that buffer hidden."
  (when lispm-session-mode
    (add-hook 'after-change-functions #'lispm-chat--transcript-changed nil t)
    (when (and lispm-session-agent (buffer-live-p (lispm-agent-view lispm-session-agent)))
      (lispm-chat-hide-transcript (current-buffer)))))

(defun lispm-chat--session-ended (agent)
  "Close the chat of AGENT, whose session has closed."
  (when (lispm-agent-p agent)
    (let ((chat (lispm-agent-view agent)))
      (when (buffer-live-p chat)
        (setf (lispm-agent-view agent) nil)
        (with-current-buffer chat (setq lispm-chat-closing t))
        (kill-buffer chat)))))

(defun lispm-chat--sandbox-changed ()
  "Show the sandbox level now set in every chat."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'lispm-chat-mode) lispm-chat-agent)
        (if (lispm-chat-visible-p buffer)
            (lispm-chat-redraw-now)
          (setq lispm-chat--needs-redraw t))))))

(defun lispm-chat--draw-all-again ()
  "Draw every chat again, whole: in the language now spoken, with code
checked or not as `lispm-ground-code' now says."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'lispm-chat-mode) lispm-chat-agent)
        (setq lispm-chat-parsed nil
              lispm-chat-streamed nil)
        (when (hash-table-p lispm-chat-rendered)
          (clrhash lispm-chat-rendered))
        (if (lispm-chat-visible-p buffer)
            (lispm-chat-redraw-now)
          (setq lispm-chat--needs-redraw t))))))

(defun lispm-chat--on-media-ready (_file)
  "Invalidate cached item renderings and redraw chats when media previews finish."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'lispm-chat-mode) lispm-chat-agent)
        (setq lispm-chat-parsed nil
              lispm-chat-streamed nil)
        (when (hash-table-p lispm-chat-rendered)
          (clrhash lispm-chat-rendered))
        (lispm-chat-schedule lispm-chat-agent)))))

(add-hook 'lispm-chat-media-ready-functions #'lispm-chat--on-media-ready)
(add-hook 'window-buffer-change-functions #'lispm-chat--on-window-change)
(add-hook 'lispm-session-mode-hook #'lispm-chat--watch-transcript)
(add-hook 'lispm-state-change-functions #'lispm-chat--state-changed)
(add-hook 'lispm-session-end-functions #'lispm-chat--session-ended)
(add-hook 'lispm-sandbox-change-hook #'lispm-chat--sandbox-changed)
(add-hook 'lispm-language-changed-hook #'lispm-chat--draw-all-again)
(add-hook 'lispm-ground-change-hook #'lispm-chat--draw-all-again)
(add-hook 'lispm-settings-change-hook #'lispm-chat--draw-all-again)


(provide 'lispm-chat-view)

;;; lispm-chat-view.el ends here
