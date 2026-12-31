;;; lispm-transcript-resume.el --- Find transcript work needed at resume  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Skill restoration and approval recovery both run before the first view
;; appears.  Share one cheap test for histories which need neither.  Hits
;; still go through the usual parser, including its handling of ignored
;; sections, completed calls, conditions and skill trust.

;;; Code:

(require 'lispm-transcript)

(defconst lispm-transcript-resume--candidate
  (rx line-start
      (or (group (repeat 1 2 "*") (+ " ")
                 (or "WAITING" "APPROVED" "RUNNING") " ")
          (seq (* (any " \t")) ":TOOL:" (* (any " \t"))
               (optional "write_") "skill" (* (any " \t")) line-end)))
  "Necessary heading or property for a pending turn or a skill call.
The first group covers conditions and tools at either heading depth.
Match harmless extra candidates rather than deciding from a line alone
whether a tool ran or a restart is available.")

(defvar-local lispm-transcript-resume--index nil
  "Candidate flags for this buffer, keyed by its text modification tick.
Only the tick and two booleans survive the scan, never decoded payloads.")

(defun lispm-transcript-resume--scan ()
  "Find possible pending calls, conditions and skills in the whole file."
  (save-match-data
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (let ((case-fold-search nil) pending skills)
          (while (and (not (and pending skills))
                      (re-search-forward lispm-transcript-resume--candidate nil t))
            (if (match-beginning 1) (setq pending t) (setq skills t)))
          ;; A labelled restriction can survive `widen'.  Never reuse
          ;; a partial result after the caller leaves that restriction.
          (list :tick (unless (buffer-narrowed-p) (buffer-chars-modified-tick))
                :pending pending :skills skills))))))

(defun lispm-transcript-resume--candidates ()
  "Return the current buffer's candidate flags, rescanning after any edit."
  (unless (eql (plist-get lispm-transcript-resume--index :tick)
               (buffer-chars-modified-tick))
    (setq lispm-transcript-resume--index (lispm-transcript-resume--scan)))
  lispm-transcript-resume--index)

(defun lispm-transcript-resume-pending-p ()
  "Whether this transcript may have pending calls or a waiting condition.
A running inbox entry independently requires full turn reconstruction."
  (plist-get (lispm-transcript-resume--candidates) :pending))

(defun lispm-transcript-resume-skills-p ()
  "Whether this transcript may include a skill or write_skill tool call."
  (plist-get (lispm-transcript-resume--candidates) :skills))

(provide 'lispm-transcript-resume)
;;; lispm-transcript-resume.el ends here
