;;; lispm-context-edit.el --- Explicit public context drafts -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later
;;; Commentary:
;; Drafts contain only an explicitly selected public span, never a whole
;; transcript or an overlay on a request.  Applying edits the authoritative
;; source buffer; normal session saving remains the caller's responsibility.
;; Audit files contain only the selected public text and identity/hash metadata.
;;; Code:
(require 'cl-lib)
(require 'subr-x)
(require 'diff-mode)
(autoload 'lispm-agent-busy-p "lispm-core")
(defvar lispm-session-agent)

(cl-defstruct (lispm-context-edit--state
               (:constructor lispm-context-edit--make))
  source file agent beg end original tick hash status applied audit)
(defvar-local lispm-context-edit--state nil)
(defvar-local lispm-context-edit--audit nil
  "In-memory audit records for non-file session buffers.")

(defun lispm-context-edit--idle (agent)
  "Reject a busy AGENT."
  (when (and agent (lispm-agent-busy-p agent))
    (user-error "Agent is busy; context editing requires an idle agent")))

(defun lispm-context-edit--hash ()
  "Hash the complete authoritative buffer, without displaying it."
  (secure-hash 'sha256 (current-buffer)))

(defun lispm-context-edit--span (beg end)
  "Validate BEG END and return the containing public body bounds.
Only exact User/Summary headings and Reply children of Assistant qualify."
  (unless (and (integerp beg) (integerp end)
               (<= (point-min) beg) (< beg end) (<= end (point-max)))
    (user-error "Select a nonempty public body region"))
  (save-excursion
    (goto-char beg)
    (unless (re-search-backward "^\\*+ .*" nil t)
      (user-error "Not a public record"))
    (let ((heading (match-string-no-properties 0))
          (head (point)) body stop)
      (unless
          (or (member heading '("* User" "* Summary"))
              (and (equal heading "** Reply")
                   (save-excursion
                     (and (re-search-backward "^\\* .*" nil t)
                          (equal (match-string-no-properties 0)
                                 "* Assistant")))))
        (user-error "Only public User, Summary or Assistant Reply bodies are editable"))
      (goto-char head)
      (forward-line 1)
      ;; Metadata drawers are never part of an editable body.
      (when (looking-at ":PROPERTIES:[ \t]*$")
        (unless (re-search-forward "^:END:[ \t]*$" nil t)
          (user-error "Unterminated metadata drawer"))
        (forward-line 1))
      (setq body (point)
            stop (if (re-search-forward "^\\*+ " nil t)
                     (match-beginning 0) (point-max)))
      (unless (and (<= body beg) (<= end stop))
        (user-error "Selection crosses a record or metadata boundary"))
      (cons body stop))))

(defun lispm-context-edit--plain (text)
  "Reject TEXT containing structural Org syntax rather than public body text."
  (let ((case-fold-search t))
    (when (string-match-p
           "^\\(?:\\*+\\(?:[ \t]\\|$\\)\\|[ \t]*#\\+\\|[ \t]*:[[:alnum:]_@#%]+:[ \t]*$\\)"
           text)
      (user-error "Headings, directives and drawers are not editable public text"))))

(defun lispm-context-edit-start (source beg end &optional agent)
  "Draft SOURCE's public BEG END span; return a new draft buffer.
SOURCE is a live buffer.  AGENT defaults to its `lispm-session-agent'.
Identity metadata is kept outside the editable draft text."
  (unless (buffer-live-p source) (user-error "Source buffer is not live"))
  (let (state text)
    (with-current-buffer source
      (save-restriction
        (widen)
        (when (and agent (local-variable-p 'lispm-session-agent)
                   (not (eq agent lispm-session-agent)))
          (user-error "Explicit agent does not match source session"))
        (setq agent (or agent (and (boundp 'lispm-session-agent)
                                  lispm-session-agent)))
        (lispm-context-edit--idle agent)
        (lispm-context-edit--span beg end)
        (setq text (buffer-substring-no-properties beg end))
        (lispm-context-edit--plain text)
        (setq state (lispm-context-edit--make
                     :source source :file buffer-file-name :agent agent
                     :beg beg :end end :original text
                     :tick (buffer-chars-modified-tick)
                     :hash (lispm-context-edit--hash) :status 'draft))))
    (let ((draft (generate-new-buffer "*Context draft*")))
      (with-current-buffer draft
        (lispm-context-edit-mode)
        (insert text)
        (setq lispm-context-edit--state state)
        (set-buffer-modified-p nil))
      draft)))

(defun lispm-context-edit--get (status)
  "Return this draft's state, requiring STATUS."
  (unless (and (lispm-context-edit--state-p lispm-context-edit--state)
               (eq (lispm-context-edit--state-status lispm-context-edit--state)
                   status))
    (user-error "Context draft is not %s" status))
  lispm-context-edit--state)

(defun lispm-context-edit--check (state)
  "Check STATE identity, busy status, and source conflicts."
  (let ((source (lispm-context-edit--state-source state)))
    (unless (buffer-live-p source) (user-error "Source buffer was killed"))
    (lispm-context-edit--idle (lispm-context-edit--state-agent state))
    (with-current-buffer source
      (save-restriction
        (widen)
        (when (and (local-variable-p 'lispm-session-agent)
                   (not (eq lispm-session-agent
                            (lispm-context-edit--state-agent state))))
          (user-error "Source agent identity changed"))
        (when (and buffer-file-name (not (verify-visited-file-modtime (current-buffer))))
          (user-error "Source file changed on disk; resolve before applying"))
        (unless (and (equal buffer-file-name (lispm-context-edit--state-file state))
                     (= (buffer-chars-modified-tick)
                        (lispm-context-edit--state-tick state))
                     (equal (lispm-context-edit--hash)
                            (lispm-context-edit--state-hash state)))
          (user-error "Source changed; start a fresh draft"))
        (barf-if-buffer-read-only)))))

(defun lispm-context-edit--snapshot (state action before after)
  "Persist STATE's ACTION intent BEFORE changing public text to AFTER.
A versioned audit is a write-ahead intent, not a claim of successful mutation."
  (with-current-buffer (lispm-context-edit--state-source state)
    (let ((record (list :version 1 :action action :phase 'prepared
                        :time (format-time-string "%FT%T%z")
                        :source (or buffer-file-name (buffer-name))
                        :beg (lispm-context-edit--state-beg state)
                        :source-hash (lispm-context-edit--state-hash state)
                        :before before :after after)))
      (if buffer-file-name
          (let* ((dir (concat buffer-file-name ".context-audit/")) file)
            (make-directory dir t)
            (set-file-modes dir #o700)
            (setq file (make-temp-file (expand-file-name "v1-" dir) nil ".eld"))
            (condition-case err
                (with-temp-buffer
                  (let ((print-length nil) (print-level nil))
                    (prin1 record (current-buffer)))
                  (insert "\n")
                  (let ((coding-system-for-write 'utf-8-unix))
                    (write-region (point-min) (point-max) file nil 'silent)))
              (error (delete-file file) (signal (car err) (cdr err)))))
        (push record lispm-context-edit--audit)))))

(defun lispm-context-edit-diff ()
  "Show a public-only removed/added review of the draft; never the transcript."
  (interactive)
  (let* ((state (lispm-context-edit--get 'draft))
         (old (lispm-context-edit--state-original state))
         (new (buffer-substring-no-properties (point-min) (point-max)))
         (view (generate-new-buffer "*Context diff*")))
    (lispm-context-edit--plain new)
    (with-current-buffer view
      (insert "--- Selected public text (original)\n+++ Selected public text (draft)\n")
      (dolist (pair (list (cons "-" old) (cons "+" new)))
        (dolist (line (split-string (cdr pair) "\n"))
          (insert (car pair) line "\n")))
      (diff-mode)
      (setq buffer-read-only t))
    (display-buffer view)
    view))

(defun lispm-context-edit--replace (state before after)
  "Replace STATE's BEFORE with AFTER atomically after a final conflict check."
  (lispm-context-edit--check state)
  (with-current-buffer (lispm-context-edit--state-source state)
    (save-restriction
      (widen)
      (save-excursion
        (let ((beg (lispm-context-edit--state-beg state)))
          (unless (equal before (buffer-substring-no-properties
                                beg (+ beg (length before))))
            (user-error "Selected text changed"))
          (atomic-change-group
            (goto-char beg)
            (delete-region beg (+ beg (length before)))
            (insert after))
          (setf (lispm-context-edit--state-end state) (+ beg (length after))
                (lispm-context-edit--state-tick state) (buffer-chars-modified-tick)
                (lispm-context-edit--state-hash state) (lispm-context-edit--hash)))))))

(defun lispm-context-edit-apply ()
  "Explicitly apply this draft to the authoritative source buffer."
  (interactive)
  (let* ((state (lispm-context-edit--get 'draft))
         (text (buffer-substring-no-properties (point-min) (point-max)))
         (old (lispm-context-edit--state-original state)))
    (lispm-context-edit--check state)
    (lispm-context-edit--plain text)
    (with-current-buffer (lispm-context-edit--state-source state)
      (save-restriction
        (widen)
        (let* ((beg (lispm-context-edit--state-beg state))
               (end (lispm-context-edit--state-end state))
               (span (lispm-context-edit--span beg end)))
          ;; Validate concatenation too: partial-line edits must not assemble
          ;; a heading or directive from individually innocuous fragments.
          (let ((body (concat (buffer-substring-no-properties (car span) beg)
                              text
                              (buffer-substring-no-properties end (cdr span)))))
            (lispm-context-edit--plain body)
            (when (and (< (cdr span) (point-max))
                       (not (or (equal body "") (string-suffix-p "\n" body))))
              (user-error "Replacement must preserve the next record's line boundary"))))))
    (lispm-context-edit--snapshot state 'apply old text)
    (lispm-context-edit--replace state old text)
    (setf (lispm-context-edit--state-applied state) text
          (lispm-context-edit--state-status state) 'applied)
    (setq buffer-read-only t)
    (set-buffer-modified-p nil)))

(defun lispm-context-edit-discard ()
  "Discard an unapplied draft without changing its source."
  (interactive)
  (let ((state (lispm-context-edit--get 'draft)))
    (setf (lispm-context-edit--state-status state) 'discarded)
    (set-buffer-modified-p nil)
    (kill-buffer (current-buffer))))

(defun lispm-context-edit-rollback ()
  "Roll back this applied draft only if the source has not changed since."
  (interactive)
  (let* ((state (lispm-context-edit--get 'applied))
         (before (lispm-context-edit--state-applied state))
         (after (lispm-context-edit--state-original state)))
    (lispm-context-edit--check state)
    (lispm-context-edit--snapshot state 'rollback before after)
    (lispm-context-edit--replace state before after)
    (setf (lispm-context-edit--state-status state) 'rolled-back)))

(defvar lispm-context-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-d") #'lispm-context-edit-diff)
    (define-key map (kbd "C-c C-c") #'lispm-context-edit-apply)
    (define-key map (kbd "C-c C-k") #'lispm-context-edit-discard)
    (define-key map (kbd "C-c C-r") #'lispm-context-edit-rollback)
    map))
(define-derived-mode lispm-context-edit-mode text-mode "Context-Draft"
  "Edit selected public text.  C-c C-d reviews; C-c C-c explicitly applies.
C-c C-k discards; C-c C-r rolls back an unchanged applied source.
Source identity is not part of the editable text.  No request overlay is used.")

(provide 'lispm-context-edit)
;;; lispm-context-edit.el ends here
