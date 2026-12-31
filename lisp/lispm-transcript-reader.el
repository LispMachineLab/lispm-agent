;;; lispm-transcript-reader.el --- Lightweight session timeline -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later
;;; Commentary:
;; Opt-in reading UI.  The source remains the authoritative editable transcript.
;; Only bounded metadata pages and explicitly requested bounded text are read.
;;; Code:
(require 'button)
(require 'lispm-transcript-page)
(require 'lispm-session)
(require 'lispm-util)
(defvar lispm-chat-open-function)
(declare-function lispm-session-fork-at-point "lispm-session-fork" (&optional pos isolate))
(declare-function lispm-review "lispm-approval" ())
(declare-function lispm-abort "lispm-approval" ())
(declare-function lispm-context-edit-start "lispm-context-edit"
                  (source beg end &optional agent))

(defgroup lispm-transcript-reader nil "Lightweight transcript reading." :group 'lispm)
(defcustom lispm-transcript-reader-enabled nil
  "Use the lightweight reader for peer Transcript tabs.
Raw Org editing and review commands remain available."
  :type 'boolean :group 'lispm-transcript-reader)
(defcustom lispm-transcript-reader-page-chars 65536
  "Maximum source characters searched per timeline page."
  :type 'natnum :group 'lispm-transcript-reader)
(defcustom lispm-transcript-reader-page-entries 40
  "Maximum headings shown per timeline page."
  :type 'natnum :group 'lispm-transcript-reader)
(defcustom lispm-transcript-reader-preview-chars 4096
  "Maximum characters read for a requested message preview."
  :type 'natnum :group 'lispm-transcript-reader)

(defface lispm-transcript-reader-link
  '((t (:box nil :underline t :inherit default)))
  "Unboxed navigation links, including in monochrome desktops."
  :group 'lispm-transcript-reader)

(defvar-local lispm-transcript-reader-source nil)
(defvar-local lispm-transcript-reader-page nil)
(defvar-local lispm-transcript-reader--dirty nil)
(defvar-local lispm-transcript-reader--views nil)
(defvar-local lispm-transcript-reader--preview nil)
(defvar-local lispm-transcript-reader--latest nil)
(defvar-local lispm-transcript-reader--append-only t)
(defvar-local lispm-transcript-reader--pending-changes 0)
(defvar-local lispm-transcript-reader--timer nil)

(defun lispm-transcript-reader--cancel-timer ()
  "Cancel this view's pending refresh, including when it is killed."
  (when (timerp lispm-transcript-reader--timer)
    (cancel-timer lispm-transcript-reader--timer))
  (setq lispm-transcript-reader--timer nil))

(defun lispm-transcript-reader--drain (view)
  "Refresh VIEW once if it still displays the latest page at its tail.
Hidden views, historical pages, edits and readers scrolled back never rerender.
The bounded page scan runs here, not inside source change hooks."
  (when (buffer-live-p view)
    (with-current-buffer view
      (lispm-transcript-reader--cancel-timer)
      (let ((windows (get-buffer-window-list view nil t)))
        (when (and lispm-transcript-reader--dirty
                   lispm-transcript-reader--latest
                   lispm-transcript-reader--append-only
                   (not lispm-transcript-reader--preview)
                   (buffer-live-p lispm-transcript-reader-source)
                   windows
                   (seq-every-p (lambda (window)
                                  (= (window-point window) (point-max)))
                                windows))
          (lispm-transcript-reader--render nil)
          (goto-char (point-max))
          (dolist (window windows)
            (set-window-point window (point-max))))))))

(defvar lispm-transcript-reader-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    map))

(define-key lispm-transcript-reader-mode-map (kbd "g") #'lispm-transcript-reader-refresh)
(define-key lispm-transcript-reader-mode-map (kbd "p") #'lispm-transcript-reader-older)
(define-key lispm-transcript-reader-mode-map (kbd "l") #'lispm-transcript-reader-latest)
(define-key lispm-transcript-reader-mode-map (kbd "o") #'lispm-transcript-reader-open-source)
(define-key lispm-transcript-reader-mode-map (kbd "e") #'lispm-transcript-reader-edit-context)
(define-key lispm-transcript-reader-mode-map (kbd "f") #'lispm-transcript-reader-fork)
(define-key lispm-transcript-reader-mode-map (kbd "C-c C-f") #'lispm-transcript-reader-fork)
(define-key lispm-transcript-reader-mode-map (kbd "C-c C-x f") #'lispm-transcript-reader-fork)
(define-key lispm-transcript-reader-mode-map (kbd "C-c C-y") #'lispm-transcript-reader-review)
(define-key lispm-transcript-reader-mode-map (kbd "C-c C-k") #'lispm-transcript-reader-abort)

(define-derived-mode lispm-transcript-reader-mode special-mode "Transcript"
  "Read a bounded transcript page.  RET expands a message; o opens raw Org.
p reads an older page; l returns to latest; g refreshes the current page.
f forks from the message at point; e opens a public context draft.
Reading alone never changes source or model context.
Review/fork/resume remain in the source.  Drafts require explicit apply."
  (add-hook 'kill-buffer-hook #'lispm-transcript-reader--cancel-timer nil t)
  (add-hook 'context-menu-functions #'lispm-transcript-reader-context-menu nil t)
  (setq-local truncate-lines nil)
  (setq-local display-line-numbers nil)
  (setq-local lispm-desktop-conversation-buffer t)
  (setq-local revert-buffer-function
              (lambda (&rest _) (lispm-transcript-reader-refresh))))

(defun lispm-transcript-reader--changed (beg end old-length)
  "Record a source change without scanning it or rebuilding any view.
Only insertions at the true source end are eligible for deferred tail-follow.
Counts describe change notifications, not messages or tokens."
  (let ((append-p (and (= old-length 0)
                       (= end (save-restriction (widen) (point-max))))))
    (dolist (view lispm-transcript-reader--views)
      (when (buffer-live-p view)
        (with-current-buffer view
          (setq lispm-transcript-reader--dirty t
                lispm-transcript-reader--append-only
                (and lispm-transcript-reader--append-only append-p)
                lispm-transcript-reader--pending-changes
                (1+ lispm-transcript-reader--pending-changes)
                mode-line-process
                (format " [%d source changes; l latest / g refresh]"
                        lispm-transcript-reader--pending-changes))
          (when (and (< beg end) append-p
                     (get-buffer-window view t)
                     (not lispm-transcript-reader--timer))
            (setq lispm-transcript-reader--timer
                  (run-with-idle-timer 0.15 nil
                                       #'lispm-transcript-reader--drain view))))))))

(defun lispm-transcript-reader--check ()
  (unless (buffer-live-p lispm-transcript-reader-source)
    (user-error "Transcript source was closed; reopen from Conversation"))
  (unless (lispm-transcript-page-current-p lispm-transcript-reader-page)
    (user-error "Source changed; press g before using these positions")))

(defconst lispm-transcript-reader-link-map
  (let ((map (copy-keymap button-map)))
    ;; Do not enter mouse-drag-region on press: it can consume the release
    ;; before the link's explicit mouse-1 action gets a chance to run.
    (define-key map [down-mouse-1] #'ignore)
    (define-key map [mouse-1] #'push-button)
    map)
  "Explicit left-click support for reader links on desktop surfaces.")

(defun lispm-transcript-reader--button (label action &rest properties)
  (apply #'insert-text-button label 'action action 'follow-link t
         'keymap lispm-transcript-reader-link-map
         'face 'lispm-transcript-reader-link properties))

(defun lispm-transcript-reader--render (before)
  (unless (buffer-live-p lispm-transcript-reader-source)
    (user-error "Transcript source was closed"))
  (let ((page (lispm-transcript-page lispm-transcript-reader-source before
                                    lispm-transcript-reader-page-chars
                                    lispm-transcript-reader-page-entries))
        (inhibit-read-only t))
    (lispm-transcript-reader--cancel-timer)
    (erase-buffer)
    (setq lispm-transcript-reader--latest (null before)
          lispm-transcript-reader--append-only t
          lispm-transcript-reader--pending-changes 0
          lispm-transcript-reader-page page
          lispm-transcript-reader--dirty nil
          lispm-transcript-reader--preview nil
          mode-line-process nil)
    (insert (format "Session: %s\nSource: %s\n\n"
                    (if lispm-session-agent (lispm-agent-id lispm-session-agent) "unbound")
                    (buffer-name lispm-transcript-reader-source)))
    (insert (if before "[History page — automatic tail-follow paused]\n"
              "[Latest page — tail-follow only when idle at end]\n")
            "RET preview | p older | l latest | g refresh | f fork | e public draft | o raw Org\n\n")
    (lispm-transcript-reader--button "Refresh" (lambda (_) (lispm-transcript-reader-refresh)))
    (insert "   ")
    (lispm-transcript-reader--button "Latest" (lambda (_) (lispm-transcript-reader-latest)))
    (insert "   ")
    (when (plist-get page :older-before)
      (lispm-transcript-reader--button "Older page" (lambda (_) (lispm-transcript-reader-older)))
      (insert "   "))
    (lispm-transcript-reader--button "Open / edit raw Org"
                                    (lambda (_) (lispm-transcript-reader-open-source)))
    (insert "\n\n")
    (when (plist-get page :partial-start)
      (insert "[Page begins inside a long record; older pages continue toward its heading.]\n\n"))
    (let (pending)
      (dolist (entry (plist-get page :entries))
        (let ((text (when (memq (plist-get entry :kind) '(user summary assistant))
                      (let ((lispm-transcript-reader-preview-chars 4096))
                        (condition-case nil
                            (lispm-transcript-reader--public-preview entry)
                          (user-error nil))))))
          (if (and (eq (plist-get entry :kind) 'assistant)
                   (or (null text) (string-empty-p (string-trim text))))
              (push entry pending)
            (when pending
              (lispm-transcript-reader--process-summary (nreverse pending))
              (setq pending nil))
            (lispm-transcript-reader--message entry text))))
      (when pending
        (lispm-transcript-reader--process-summary (nreverse pending))))
    (unless (plist-get page :entries)
      (insert "No top-level heading in this bounded page. Use Older page or raw Org.\n"))
    (goto-char (point-min))))

(defun lispm-transcript-reader--message (entry text)
  "Insert public ENTRY with TEXT directly readable and secondary actions."
  (lispm-transcript-reader--button
   (concat "+ " (plist-get entry :title))
   #'lispm-transcript-reader--expand 'entry entry)
  (when (eq (plist-get entry :kind) 'assistant)
    (insert "  ")
    (lispm-transcript-reader--button "[tools]" #'lispm-transcript-reader--tools
                                     'tool-entry entry))
  (insert "  ")
  (lispm-transcript-reader--button "[source]" #'lispm-transcript-reader--source-button
                                   'source-position (plist-get entry :start))
  (insert "  ")
  (lispm-transcript-reader--button
   "[fork]" #'lispm-transcript-reader--fork-button 'fork-entry entry)
  (insert "\n")
  (when text
    (insert text)
    (unless (string-suffix-p "\n" text) (insert "\n"))
    (when (>= (length text) 4096)
      (insert "[正文较长，按 o 阅读完整原文。]\n")))
  (insert "\n"))

(defun lispm-transcript-reader--process-summary (entries)
  "Insert one collapsed navigation summary for execution ENTRIES."
  (lispm-transcript-reader--button
   (format "工具执行过程（%d 条记录，点击查看） [tools]" (length entries))
   #'lispm-transcript-reader--process 'process-entries entries
   'tool-entry (car entries) 'entry (car entries))
  (insert "\n\n"))

(defun lispm-transcript-reader--process (button)
  "Show bounded per-record tool navigation for a collapsed process BUTTON."
  ;; Tool output or an incoming chat message may have appended since this
  ;; summary was drawn. Refresh safe append-only pages before using offsets.
  (unless (lispm-transcript-page-current-p lispm-transcript-reader-page)
    (unless (and lispm-transcript-reader--dirty
                 lispm-transcript-reader--append-only)
      (user-error "历史内容已修改，请按 g 刷新后重新选择执行过程"))
    (let* ((entry (car (button-get button 'process-entries)))
           (key (list (plist-get entry :start) (plist-get entry :title))))
      (lispm-transcript-reader-refresh)
      (setq button (lispm-transcript-reader--entry-button key))
      (unless (and button (button-get button 'process-entries))
        (user-error "页面已更新，请重新选择执行过程"))))
  (lispm-transcript-reader--check)
  (let ((entries (button-get button 'process-entries))
        (inhibit-read-only t))
    (when lispm-transcript-reader--preview
      (delete-region (nth 1 lispm-transcript-reader--preview)
                     (nth 2 lispm-transcript-reader--preview)))
    (save-excursion
      (goto-char (button-end button))
      (forward-line 1)
      (let ((start (point)))
        (cl-loop for entry in entries for index from 1 do
                 (lispm-transcript-reader--button
                  (format "  执行记录 %d [tools]" index)
                  #'lispm-transcript-reader--tools 'tool-entry entry
                  'tool-owner (button-start button))
                 (insert "  ")
                 (lispm-transcript-reader--button
                  "原文" #'lispm-transcript-reader--source-button
                  'source-position (plist-get entry :start))
                 (insert "\n"))
        (setq lispm-transcript-reader--preview
              (list (button-start button) start (point) 'process))))))

(defun lispm-transcript-reader--public-preview (entry)
  "Read bounded public text for ENTRY, including canonical Reply blocks.
Only exact Reply headings are recognized; other structured blocks stay hidden."
  (unless (memq (plist-get entry :kind) '(user summary assistant))
    (user-error "No public message preview for this record type"))
  (when-let* ((beg (plist-get entry :body)))
    (with-current-buffer lispm-transcript-reader-source
      (save-excursion
        (save-restriction
          (widen)
          (let* ((end (plist-get entry :end))
                 (scan-end (min end (+ beg lispm-transcript-reader-page-chars))))
            (goto-char beg)
            ;; Canonical assistant records store text under ** Reply.  Locate
            ;; it without reading or displaying any intervening block body.
            (when (eq (plist-get entry :kind) 'assistant)
              (unless (re-search-forward "^\\*\\* Reply\n" scan-end t)
                (user-error "No canonical public Reply within preview scan budget"))
              (setq beg (point)))
            (goto-char beg)
            (let ((bound (min end (+ beg lispm-transcript-reader-preview-chars))))
              (when (re-search-forward "^\\*"
                                       (min end (+ bound 1)) t)
                (setq bound (min bound (match-beginning 0))))
              (buffer-substring-no-properties beg bound))))))))

(defun lispm-transcript-reader--expand (button)
  "Show bounded public message text, leaving structured blocks unrendered."
  (lispm-transcript-reader--check)
  (let* ((entry (button-get button 'entry))
         (text (lispm-transcript-reader--public-preview entry))
         ;; Text buttons are integer ranges.  Removing an earlier preview
         ;; moves the clicked button: keep a marker before changing text.
         (button-position (copy-marker (button-start button)))
         (inhibit-read-only t))
    (if (and lispm-transcript-reader--preview
             (= (car lispm-transcript-reader--preview) (button-start button)))
        (progn
          (delete-region (nth 1 lispm-transcript-reader--preview)
                         (nth 2 lispm-transcript-reader--preview))
          (setq lispm-transcript-reader--preview nil))
      ;; One preview at a time keeps the rendered view bounded.
      (when lispm-transcript-reader--preview
        (delete-region (nth 1 lispm-transcript-reader--preview)
                       (nth 2 lispm-transcript-reader--preview)))
      (setq button (button-at button-position))
      (let ((start (save-excursion (goto-char (button-end button))
                                    (forward-line 1) (point))))
        (save-excursion
          (goto-char start)
          (insert "--- Public message preview ---\n")
          (insert (or text "[Heading exceeds preview budget.]\n"))
          (insert "\n--- End public preview ---\n"
                  "[Bounded preview; open source for complete record and tools.]\n\n")
          (setq lispm-transcript-reader--preview
                (list (button-start button) start (point))))))))

(defun lispm-transcript-reader--tools (button)
  "Expand a bounded tool-status list, with source links to results.
Use the existing single-preview slot so total rendered detail stays bounded."
  (lispm-transcript-reader--check)
  (let* ((entry (button-get button 'tool-entry))
         (metadata (lispm-transcript-tool-page
                    lispm-transcript-reader-page entry
                    lispm-transcript-reader-page-chars
                    lispm-transcript-reader-page-entries
                    (button-get button 'tool-cursor)))
         (position (copy-marker (or (button-get button 'tool-owner)
                                    (button-start button))))
         (inhibit-read-only t))
    (when lispm-transcript-reader--preview
      (delete-region (nth 1 lispm-transcript-reader--preview)
                     (nth 2 lispm-transcript-reader--preview))
      (setq lispm-transcript-reader--preview nil))
    (setq button (button-at position))
    (save-excursion
      (goto-char (button-end button))
      (forward-line 1)
      (let ((start (point)))
        (dolist (tool (plist-get metadata :tools))
          (insert "  ")
          (lispm-transcript-reader--button
           (plist-get tool :title) #'lispm-transcript-reader--source-button
           'source-position (plist-get tool :start))
          (dolist (result (plist-get tool :results))
            (insert "  ")
            (lispm-transcript-reader--button
             "[preview]" #'lispm-transcript-reader--result
             'result result 'owner (button-start button))
            (insert " ")
            (lispm-transcript-reader--button
             (concat "[" (plist-get result :title) " in source]")
             #'lispm-transcript-reader--source-button
             'source-position (plist-get result :start)))
          (insert "\n"))
        (unless (plist-get metadata :tools)
          (insert "[No tool heading found in this bounded region.]\n"))
        (when-let* ((next (plist-get metadata :next)))
          (insert "[Bounded tool page; more records may follow.]\n")
          (lispm-transcript-reader--button
           "[next tools page]" #'lispm-transcript-reader--tools
           'tool-entry entry 'tool-cursor next 'tool-owner (button-start button))
          (insert "  ")
          (lispm-transcript-reader--button
           "[first tools page]" #'lispm-transcript-reader--tools
           'tool-entry entry 'tool-owner (button-start button))
          (insert "\n"))
        (insert "\n")
        (setq lispm-transcript-reader--preview
              (list (button-start button) start (point) 'tools))))))

(defun lispm-transcript-reader--result (button)
  "Replace the detail area with one result chunk; do not accumulate pages."
  (lispm-transcript-reader--check)
  (let* ((result (button-get button 'result))
         (cursor (button-get button 'cursor))
         (owner (button-get button 'owner))
         (chunk (lispm-transcript-result-page
                 result cursor lispm-transcript-reader-preview-chars))
         (inhibit-read-only t))
    (when lispm-transcript-reader--preview
      (delete-region (nth 1 lispm-transcript-reader--preview)
                     (nth 2 lispm-transcript-reader--preview)))
    (save-excursion
      (goto-char owner)
      (forward-line 1)
      (let ((start (point)))
        (insert (plist-get chunk :text) "\n")
        (lispm-transcript-reader--button
         "[result in source]" #'lispm-transcript-reader--source-button
         'source-position (plist-get result :start))
        (insert "  ")
        (lispm-transcript-reader--button
         "[first chunk]" #'lispm-transcript-reader--result
         'result result 'owner owner)
        (when-let* ((next (plist-get chunk :next)))
          (insert "  ")
          (lispm-transcript-reader--button
           "[next chunk]" #'lispm-transcript-reader--result
           'result result 'cursor next 'owner owner))
        (insert "\n\n")
        ;; Explicit refresh returns to tool metadata, not stale chunk offsets.
        (setq lispm-transcript-reader--preview
              (list owner start (point) 'tools))))))

(defun lispm-transcript-reader--source-button (button)
  (lispm-transcript-reader-open-source (button-get button 'source-position)))

(defun lispm-transcript-reader--fork-entry (entry &optional isolate)
  "Fork `lispm-transcript-reader-source' at ENTRY's source heading.
With ISOLATE non-nil, materialize an isolated Merkle workspace."
  (unless (buffer-live-p lispm-transcript-reader-source)
    (user-error "Transcript source was closed; reopen from Conversation"))
  (unless (lispm-transcript-page-current-p lispm-transcript-reader-page)
    (unless (and lispm-transcript-reader--dirty
                 lispm-transcript-reader--append-only)
      (user-error "Source changed; press g before forking"))
    (let ((key (list (plist-get entry :start) (plist-get entry :title))))
      (lispm-transcript-reader-refresh)
      (let ((button (lispm-transcript-reader--entry-button key)))
        (unless button
          (user-error "Page updated; reselect the message to fork"))
        (setq entry (button-get button 'entry)))))
  (lispm-transcript-reader--check)
  (let ((pos (plist-get entry :start)))
    (unless (integerp pos)
      (user-error "Place point on a message entry to fork"))
    (require 'lispm-session-fork)
    (let ((forked (with-current-buffer lispm-transcript-reader-source
                    (lispm-session-fork-at-point pos isolate))))
      (pop-to-buffer (if (and (boundp 'lispm-chat-open-function)
                              (functionp lispm-chat-open-function))
                         (funcall lispm-chat-open-function forked)
                       (lispm-session-buffer forked)))
      forked)))

(defun lispm-transcript-reader--fork-button (button)
  "Fork the session at the message entry associated with BUTTON."
  (lispm-transcript-reader--fork-entry (button-get button 'fork-entry) current-prefix-arg))

(defun lispm-transcript-reader--entry-at (position)
  "Return the message entry plist covering POSITION, or nil."
  (when-let* ((anchor (lispm-transcript-reader--anchor position))
              (button (lispm-transcript-reader--entry-button (car anchor))))
    (button-get button 'entry)))

(defun lispm-transcript-reader-context-menu (menu click)
  "Add message-fork commands to the reader's right-click context MENU at CLICK."
  (when (buffer-live-p lispm-transcript-reader-source)
    (let* ((pos (or (and (consp click) (posn-point (event-start click))) (point)))
           (entry (and (integerp pos) (lispm-transcript-reader--entry-at pos))))
      (when (and entry (integerp (plist-get entry :start)))
        (define-key-after menu [lispm-transcript-reader-fork-sep] '(menu-item "--"))
        (define-key-after menu [lispm-transcript-reader-fork-here]
          `(menu-item ,(lispm-tr "Fork from here")
                      ,(lambda () (interactive)
                         (lispm-transcript-reader--fork-entry entry nil))))
        (define-key-after menu [lispm-transcript-reader-fork-here-isolated]
          `(menu-item ,(lispm-tr "Fork from here (isolated)")
                      ,(lambda () (interactive)
                         (lispm-transcript-reader--fork-entry entry t)))))))
  menu)

(defun lispm-transcript-reader-fork (&optional isolate)
  "Fork the conversation at the message entry at point.
With prefix argument ISOLATE, isolate the fork in a hidden Merkle workspace."
  (interactive "P")
  (let ((entry (lispm-transcript-reader--entry-at (point))))
    (unless entry
      (user-error "Place point on a message entry to fork"))
    (lispm-transcript-reader--fork-entry entry isolate)))

(defun lispm-transcript-reader-review ()
  "Open the source transcript and review any pending tool approval."
  (interactive)
  (lispm-transcript-reader-open-source)
  (when (fboundp 'lispm-review)
    (lispm-review)))

(defun lispm-transcript-reader-abort ()
  "Abort the running turn in the source transcript's session."
  (interactive)
  (unless (buffer-live-p lispm-transcript-reader-source)
    (user-error "Transcript source was closed"))
  (with-current-buffer lispm-transcript-reader-source
    (if (fboundp 'lispm-abort)
        (lispm-abort)
      (user-error "Abort command is not available"))))

(defun lispm-transcript-reader-edit-context ()
  "Draft an edit to the public message at point, not the execution log.
Only complete bounded User/Summary bodies or canonical Reply blocks qualify.
Use raw Org for advanced edits outside this deliberately narrow safe workflow."
  (interactive)
  (lispm-transcript-reader--check)
  (require 'lispm-context-edit)
  (let* ((anchor (lispm-transcript-reader--anchor (point)))
         (button (and anchor (lispm-transcript-reader--entry-button (car anchor))))
         (entry (and button (button-get button 'entry)))
         (source lispm-transcript-reader-source)
         (agent lispm-session-agent)
         (beg (plist-get entry :body))
         (end (plist-get entry :end)))
    (unless beg (user-error "Place point on a complete message entry"))
    (with-current-buffer source
      (save-excursion
        (save-restriction
          (widen)
          (when (> (- end beg) lispm-transcript-reader-page-chars)
            (user-error "Message exceeds edit scan budget; use raw Org"))
          (goto-char beg)
          (when (eq (plist-get entry :kind) 'assistant)
            (unless (re-search-forward "^\\*\\* Reply\n" end t)
              (user-error "No public Reply block in this entry"))
            (setq beg (point)))
          (goto-char beg)
          (when (re-search-forward "^\\*\\{1,3\\} " end t)
            (setq end (match-beginning 0))))))
    (lispm-switch-to-buffer-in-place
     (lispm-context-edit-start source beg end agent))))

(defun lispm-transcript-reader-open-source (&optional position)
  "Open the authoritative editable Org transcript at POSITION.
Edits use the existing context semantics; this is not a detached copy."
  (interactive)
  (when position (lispm-transcript-reader--check))
  (unless (buffer-live-p lispm-transcript-reader-source)
    (user-error "Transcript source was closed"))
  (lispm-switch-to-buffer-in-place lispm-transcript-reader-source)
  (when position (goto-char position)))

(defun lispm-transcript-reader--entry-button (key)
  "Find KEY's message button within the bounded rendered page."
  (let ((button (next-button (point-min))) found)
    (while (and button (not found))
      (let ((entry (button-get button 'entry)))
        (when (and entry
                   (equal key (list (plist-get entry :start)
                                    (plist-get entry :title))))
          (setq found button)))
      (setq button (next-button (button-end button))))
    found))

(defun lispm-transcript-reader--anchor (position)
  "Return a bounded page-relative entry key and offset for POSITION."
  (let ((button (next-button (point-min))) anchor)
    (while (and button (<= (button-start button) position))
      (when-let* ((entry (button-get button 'entry)))
        (setq anchor (list (list (plist-get entry :start)
                                (plist-get entry :title))
                           (- position (button-start button)))))
      (setq button (next-button (button-end button))))
    anchor))

(defun lispm-transcript-reader-refresh ()
  "Refresh this bounded page, retaining safe append-only reading state.
Entry keys use source offset plus title, valid only for unchanged or appended
sources.  Arbitrary edits deliberately discard anchors and expansion state."
  (interactive)
  (let* ((position (point))
         (safe (or (lispm-transcript-page-current-p lispm-transcript-reader-page)
                   (and lispm-transcript-reader--dirty
                        lispm-transcript-reader--append-only)))
         (anchor (and safe (lispm-transcript-reader--anchor position)))
         (expanded (and safe lispm-transcript-reader--preview
                        (car (lispm-transcript-reader--anchor
                              (car lispm-transcript-reader--preview)))))
         (preview-kind (nth 3 lispm-transcript-reader--preview))
         (before (and (not lispm-transcript-reader--latest)
                      (plist-get lispm-transcript-reader-page :end))))
    (lispm-transcript-reader--render
     (and before (buffer-live-p lispm-transcript-reader-source)
          (min before (with-current-buffer lispm-transcript-reader-source
                        (save-restriction (widen) (point-max))))))
    (when-let* ((button (and expanded
                            (lispm-transcript-reader--entry-button expanded))))
      (if (eq preview-kind 'process)
          (lispm-transcript-reader--process button)
        (if (eq preview-kind 'tools)
          (let ((tools (if (button-get button 'tool-entry)
                           button
                         (next-button (button-end button)))))
            (when (and tools (button-get tools 'tool-entry))
              (lispm-transcript-reader--tools tools)))
        (lispm-transcript-reader--expand button))))
    (if-let* ((button (and anchor
                          (lispm-transcript-reader--entry-button (car anchor)))))
        (goto-char (min (point-max) (+ (button-start button) (cadr anchor))))
      (goto-char (min position (point-max))))))

(defun lispm-transcript-reader-older ()
  "Read one older bounded page."
  (interactive)
  (lispm-transcript-reader--check)
  (if-let* ((before (plist-get lispm-transcript-reader-page :older-before)))
      (lispm-transcript-reader--render before)
    (message "Beginning of transcript")))

(defun lispm-transcript-reader-latest ()
  "Read the latest bounded page."
  (interactive)
  (lispm-transcript-reader--render nil))

(defun lispm-transcript-reader-buffer (agent)
  "Return AGENT's reusable lightweight reader, without displaying it."
  (let* ((source (lispm-session-buffer agent))
         (name (format "*Transcript %s*" (lispm-agent-id agent)))
         (view (get-buffer name)))
    (unless (and view (with-current-buffer view
                       (eq lispm-transcript-reader-source source)))
      (setq view (generate-new-buffer name))
      (with-current-buffer view
        (lispm-transcript-reader-mode)
        (setq-local lispm-session-agent agent
                    lispm-transcript-reader-source source)
        (lispm-transcript-reader--render nil))
      (with-current-buffer source
        (setq lispm-transcript-reader--views
              (cons view (seq-filter #'buffer-live-p lispm-transcript-reader--views)))
        (add-hook 'after-change-functions #'lispm-transcript-reader--changed nil t)))
    view))

(provide 'lispm-transcript-reader)
;;; lispm-transcript-reader.el ends here
