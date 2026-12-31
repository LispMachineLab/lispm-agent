;;; lispm-transcript-page.el --- Bounded transcript metadata pages -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; A read-only boundary for lightweight readers.  Unlike request parsing,
;; paging must not parse historical message bodies or activate Org display.
;; Offsets belong to a source character tick; callers must reject stale pages.
;; Bodies and structured content blocks are intentionally not returned here.

;;; Code:

(require 'cl-lib)
(require 'lispm-transcript)

(defun lispm-transcript-page (source &optional before max-chars max-sections)
  "Read bounded top-level metadata from SOURCE before BEFORE.
SOURCE is a live buffer.  BEFORE defaults to its end and is an exclusive
cursor.  MAX-CHARS (default 65536) bounds the source region searched;
MAX-SECTIONS (default 40) bounds entries returned, newest page first but
entries in chronological order.  Neither argument may be less than one.

Return a plist with :source, :tick, :start, :end, :entries and
:older-before.  Each entry has :start, :body, :end, :title, :kind and :arg.
Titles are capped at 256 characters; :body is nil if the heading exceeds
that budget.  A trailing entry's :end is the page
boundary, not necessarily the true end of its section.  :partial-start is
non-nil when the scan window begins inside a section.  Bodies are not read.

Use :older-before for the next older page, even if :entries is empty (for
example, a single tool output larger than the scan budget).  Nil means the
beginning was reached.  Check `lispm-transcript-page-current-p' before using
any positions after source edits.  This function does not attach hooks,
modify the source, initialize Org mode, or call the request parser."
  (unless (buffer-live-p source)
    (error "Transcript source is not live"))
  (let ((budget (or max-chars 65536))
        (limit (or max-sections 40)))
    (unless (and (integerp budget) (> budget 0)
                 (integerp limit) (> limit 0))
      (error "Transcript page budgets must be positive integers"))
    (with-current-buffer source
      (save-excursion
        (save-restriction
          (widen)
          (let* ((end (or before (point-max)))
                 (_ (unless (and (integerp end)
                                 (<= (point-min) end) (<= end (point-max)))
                      (error "Transcript page cursor is out of range")))
                 (lower (max (point-min) (- end budget)))
                 (next end)
                 entries)
            (goto-char end)
            (while (and (< (length entries) limit)
                        (re-search-backward "^\\* " lower t))
              (let* ((start (point))
                     ;; Bound even a malformed, megabyte-long heading.
                     (heading-limit (min next (+ start 258)))
                     (body (save-excursion
                             (goto-char start)
                             (when (search-forward "\n" heading-limit t) (point))))
                     (title-end (if body (1- body) heading-limit))
                     (title (buffer-substring-no-properties (+ start 2) title-end))
                     (kind (lispm-transcript-kind title)))
                (push (list :start start :body body :end next
                            :title title :kind (car kind) :arg (cdr kind))
                      entries)
                (setq next start)))
            (let ((cursor (if entries next lower)))
              (list :source source :tick (buffer-chars-modified-tick)
                    :start lower :end end :entries entries
                    :partial-start (and (> lower (point-min))
                                        (not (= lower next)))
                    :older-before (and (> cursor (point-min)) cursor)))))))))

(defun lispm-transcript-page-current-p (page)
  "Return non-nil if PAGE's source is live and its text has not changed."
  (let ((source (plist-get page :source)))
    (and (buffer-live-p source)
         (with-current-buffer source
           (eql (plist-get page :tick) (buffer-chars-modified-tick))))))

(defun lispm-transcript-tool-page (page entry &optional max-chars max-tools cursor)
  "Return bounded public tool metadata for ENTRY in current PAGE.
MAX-CHARS (default 65536) bounds scanned characters; MAX-TOOLS (default
40) bounds returned calls.  Only known state headings and direct Result/Error
children are returned, never bodies or other titles.

Pass the opaque :next as CURSOR to continue.  Even an empty :tools page can
have :next: it makes progress through a large body or incomplete heading.
A continued call appears in :tools only when a new result is discovered;
its :start identifies it across pages.  :current carries the current call.
At most two result links per call are retained.  :truncated means :next is
non-nil.  Cursors belong to the identical PAGE and ENTRY and reject edits."
  (unless (lispm-transcript-page-current-p page)
    (user-error "Transcript page is stale"))
  (unless (memq entry (plist-get page :entries))
    (error "Entry does not belong to this page"))
  (when (and cursor
             (not (and (eq (plist-get cursor :page) page)
                       (eq (plist-get cursor :entry) entry))))
    (user-error "Tool cursor belongs to another page or entry"))
  (let ((budget (or max-chars 65536)) (limit (or max-tools 40)))
    (unless (and (integerp budget) (> budget 0)
                 (integerp limit) (> limit 0))
      (error "Tool page budgets must be positive integers"))
    (with-current-buffer (plist-get page :source)
      (save-excursion
        (save-restriction
          (widen)
          (let* ((beg (plist-get entry :body))
                 (end (plist-get entry :end))
                 (pos (or (plist-get cursor :position) beg))
                 (line (or (plist-get cursor :line-start) pos))
                 (bound (and pos (min end (+ pos budget))))
                 ;; Never mutate a previous page or its cursor.
                 (current (copy-tree (plist-get cursor :current)))
                 tools (count 0) stopped)
            (when (and beg (eq (plist-get entry :kind) 'assistant))
              (unless (and (integerp pos) (integerp line)
                           (<= beg line pos) (<= pos end))
                (user-error "Tool cursor out of range"))
              (goto-char pos)
              (while (and (< (point) bound) (not stopped))
                (let* ((newline (search-forward "\n" bound t))
                       (finish (or newline (and (= bound end) end))))
                  (if (not finish)
                      (goto-char bound)
                    ;; An overlong line is inspected only for its structural
                    ;; prefix; its title is never copied or scanned again.
                    (let* ((start line)
                           (heading (save-excursion
                                      (goto-char start)
                                      (looking-at "\\(\\*\\{1,3\\}\\) ")))
                           (level (if heading (length (match-string 1))
                                    (save-excursion
                                      (goto-char start)
                                      (and (looking-at "\\*") 4))))
                           (title (and heading (<= (- finish start) 260)
                                       (buffer-substring-no-properties
                                        (+ start level 1)
                                        (if newline (1- finish) finish)))))
                      (cond
                       ((eql level 4) (setq current nil))
                       ((eql level 1) (setq stopped t))
                       ((eql level 2)
                        (setq current nil)
                        (when (and title
                                   (string-match-p
                                    "\\`\\(?:WAITING\\|APPROVED\\|RUNNING\\|DONE\\|DENIED\\|FAILED\\) [[:alnum:]_-]+\\(?: .*\\)?\\'"
                                    title))
                          (setq current (list :title title :start start :results nil))
                          (push current tools)
                          (setq count (1+ count))))
                       ((and current (eql level 3)
                             (member title '("Result" "Error" "Result :cleared:" "Error :cleared:"))
                             (< (length (plist-get current :results)) 2))
                        (plist-put current :results
                                   (append (plist-get current :results)
                                           (list (list :title title :start start
                                                       :body finish :end end
                                                       :source (current-buffer)
                                                       :tick (buffer-chars-modified-tick)))))
                        (unless (memq current tools)
                          (push current tools)
                          (setq count (1+ count)))))
                      (setq line finish)
                      (goto-char finish)
                      (when (>= count limit) (setq stopped 'limit))))))
              (setq pos (point)))
            (let ((next (and beg (eq (plist-get entry :kind) 'assistant)
                             (< pos end) (not (eq stopped t))
                             (list :page page :entry entry :position pos
                                   :line-start line :current current))))
              (list :tools (nreverse tools) :current current
                    :next next :truncated (and next t)))))))))

(defun lispm-transcript-result-page (result &optional cursor max-chars)
  "Read one bounded plain-text chunk of RESULT, starting at CURSOR.
RESULT comes from `lispm-transcript-tool-page'.  Return :text and :next;
:next is nil at a structural boundary.  Never parse Org or render links.
The first chunk requires the canonical example wrapper.  Unescaped headings
and example-end lines stop reading before other structured content.  CURSOR
must be the opaque :next returned by a previous call for this unchanged source.
Any unescaped star or #+ directive at line start ends the preview, including
deeper or malformed headings and block delimiters; this conservative boundary
prevents crossing into structured content."
  (unless (lispm-transcript-page-current-p result)
    (user-error "Tool result is stale; refresh the transcript"))
  (let ((budget (or max-chars 4096)))
    (unless (and (integerp budget) (> budget 0))
      (error "Result budget must be a positive integer"))
    (with-current-buffer (plist-get result :source)
      (save-excursion
        (save-restriction
          (widen)
          (let ((beg (plist-get result :body))
                (end (plist-get result :end)))
            (goto-char beg)
            (unless (looking-at "#\\+begin_example\n")
              (user-error "Result has no canonical example body; open source"))
            (setq beg (match-end 0))
            (when cursor
              (unless (and (listp cursor)
                           (eq (plist-get cursor :result) result)
                           (integerp (plist-get cursor :position))
                           (<= beg (plist-get cursor :position))
                           (< (plist-get cursor :position) end))
                (user-error "Result cursor out of range"))
              (setq beg (plist-get cursor :position)))
            (goto-char beg)
            (let* ((bound (min end (+ beg budget)))
                   (stop (when (re-search-forward
                                "^\\(?:\\*\\|#\\+\\)"
                                (min end (+ bound 32)) t)
                           (when (< (match-beginning 0) bound)
                             (match-beginning 0)))))
              (list :text (buffer-substring-no-properties beg (or stop bound))
                    :next (and (not stop) (< bound end)
                               (list :result result :position bound))))))))))

(provide 'lispm-transcript-page)
;;; lispm-transcript-page.el ends here
