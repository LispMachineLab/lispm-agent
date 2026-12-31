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

(defun lispm-transcript-tool-page (page entry &optional max-chars max-tools)
  "Return bounded public tool metadata for ENTRY in current PAGE.
Scan at most MAX-CHARS (default 65536) and return at most MAX-TOOLS
(default 40) calls.  Only known state headings and their direct Result/Error
children are returned; other block titles and all bodies remain unread.
Return :tools and :truncated.  Result entries carry source positions, not text.
Positions are valid only while `lispm-transcript-page-current-p' holds."
  (unless (lispm-transcript-page-current-p page)
    (user-error "Transcript page is stale"))
  (unless (memq entry (plist-get page :entries))
    (error "Entry does not belong to this page"))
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
                 (bound (and beg (min end (+ beg budget))))
                 tools current (count 0) stopped)
            (when (and beg (eq (plist-get entry :kind) 'assistant))
              (goto-char beg)
              (while (and (not stopped)
                          (re-search-forward "^\\(\\*\\{1,3\\}\\) " bound t))
                (let* ((level (length (match-string 1)))
                       (start (match-beginning 0))
                       (title-beg (point))
                       (line-end (save-excursion
                                   (when (search-forward "\n" (min bound (+ title-beg 256)) t)
                                     (1- (point)))))
                       (title (and line-end
                                   (buffer-substring-no-properties title-beg line-end))))
                  (cond
                   ((= level 1) (setq stopped t))
                   ((= level 2)
                    (setq current nil)
                    (when (and title
                               (string-match
                                "\\`\\(?:WAITING\\|APPROVED\\|RUNNING\\|DONE\\|DENIED\\|FAILED\\) [[:alnum:]_-]+\\(?: .*\\)?\\'"
                                title))
                      (if (>= count limit)
                          (setq stopped t)
                        (setq current (list :title title :start start :results nil))
                        (push current tools)
                        (setq count (1+ count)))))
                   ((and current (= level 3)
                         (member title '("Result" "Error" "Result :cleared:" "Error :cleared:")))
                    ;; At most one result and one error per call; malformed
                    ;; repetitions must not grow the rendered view unboundedly.
                    (when (< (length (plist-get current :results)) 2)
                      (plist-put current :results
                                 (append (plist-get current :results)
                                         (list (list :title title :start start
                                                     :body (1+ line-end)
                                                     :end end
                                                     :source (current-buffer)
                                                     :tick (buffer-chars-modified-tick)))))))))))
            (list :tools (nreverse tools)
                  :truncated (or stopped (null beg) (and bound (< bound end))))))))))

(defun lispm-transcript-result-page (result &optional cursor max-chars)
  "Read one bounded plain-text chunk of RESULT, starting at CURSOR.
RESULT comes from `lispm-transcript-tool-page'.  Return :text and :next;
:next is nil at a structural boundary.  Never parse Org or render links.
The first chunk requires the canonical example wrapper.  Unescaped headings
and example-end lines stop reading before other structured content.  CURSOR
must be the :next returned by a previous call for this unchanged source."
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
              (unless (and (integerp cursor) (<= beg cursor) (< cursor end))
                (user-error "Result cursor out of range"))
              (setq beg cursor))
            (goto-char beg)
            (let* ((bound (min end (+ beg budget)))
                   (stop (when (re-search-forward
                                "^\\(?:\\*\\{1,3\\} \\|#\\+end_example\\(?:\n\\|$\\)\\)"
                                (min end (+ bound 32)) t)
                           (when (< (match-beginning 0) bound)
                             (match-beginning 0)))))
              (list :text (buffer-substring-no-properties beg (or stop bound))
                    :next (and (not stop) (< bound end) bound)))))))))

(provide 'lispm-transcript-page)
;;; lispm-transcript-page.el ends here
