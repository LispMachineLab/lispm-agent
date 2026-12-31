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

(provide 'lispm-transcript-page)
;;; lispm-transcript-page.el ends here
