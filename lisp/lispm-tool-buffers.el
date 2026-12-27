;;; lispm-tool-buffers.el --- Live buffer and disk synchronization for tools  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Live buffer visiting, disk synchronization, compare-and-swap revision
;; tracking, safe writing, and post-call buffer reversion for tool calls.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-core)
(defvar lispm-session-mode)
(defvar lispm-session-agent)

(defcustom lispm-save-edits t
  "Whether file edits by agents are saved to disk at once."
  :type 'boolean
  :group 'lispm)

(defcustom lispm-revert-after-calls t
  "Whether buffers are reverted after a call that may have changed files.
After each such call, the buffers without unsaved changes of the files
under the agent's root that changed on disk are reverted, so the user
sees what a shell command, Lisp or an MCP server did there.  Whatever
this says, a tool brings a buffer it uses up to date first."
  :type 'boolean
  :group 'lispm)

(defvar lispm-revert-skip-functions nil
  "Hook of predicates `(BUFFER AGENT)' skipping `lispm-tools-revert-changed'.
If any function returns non-nil for BUFFER after AGENT completes a call,
that buffer is not reverted on disk-change detection.")

(defvar lispm-tools-revert-paths nil
  "Dynamic scope restricting `lispm-tools-revert-changed' to affected paths.
May be nil (scan root), `none' (skip all), or a list of file paths.")

(defun lispm-tool-normalize-resource (resource)
  "Normalize RESOURCE key into canonical comparable form."
  (cond
   ((stringp resource)
    (let ((ref (condition-case nil
                   (if (bound-and-true-p lispm-current-agent)
                       (lispm-tools-file resource)
                     (expand-file-name (car (lispm-tools-reference resource))))
                 (error (expand-file-name resource)))))
      (if (file-remote-p ref)
          ref
        (condition-case nil (file-truename ref) (file-error ref)))))
   ((and (consp resource) (eq (car resource) 'buffer) (stringp (cdr resource)))
    (cons 'buffer
          (condition-case nil
              (lispm-tools-buffer-name (cdr resource))
            (error (cdr resource)))))
   (t resource)))

(defun lispm-journal-snapshot (buffer)
  "Record BUFFER's contents before the acting agent first changes it this turn."
  (when-let* ((agent lispm-current-agent)
              ((lispm-agent-p agent)))
    (let* ((turn (lispm-agent-turn agent))
           (cell (or (assq turn (lispm-agent-journal agent))
                     (car (push (list turn) (lispm-agent-journal agent))))))
      (unless (assq buffer (cdr cell))
        (with-current-buffer buffer
          (setcdr cell (cons (list buffer
                                   :name (buffer-name)
                                   :file buffer-file-name
                                   :existed (and buffer-file-name
                                                 (file-exists-p buffer-file-name))
                                   :text (save-restriction
                                           (widen)
                                           (buffer-substring-no-properties
                                            (point-min) (point-max))))
                             (cdr cell)))))
      (setf (lispm-agent-journal agent) (seq-take (lispm-agent-journal agent) 20)))))

(defun lispm-tools-root ()
  "Root directory of the acting agent."
  (if lispm-current-agent (lispm-principal-root lispm-current-agent) default-directory))

(defun lispm-tools-reference (path)
  "The file and line PATH refers to, as (FILE . LINE), LINE nil if none.
PATH is a file name, or an org link to a file, with a line or not, as
agents pass places to each other: [[file:FILE::LINE]], with a
description or not, or file:FILE::LINE."
  (if (string-match "\\`\\(?:\\[\\[\\)?file:\\([^]\n]+?\\)\\(?:::\\([0-9]+\\)\\)?\\(?:\\]\\(?:\\[[^]\n]*\\]\\)?\\]\\)?\\'"
                    path)
      (cons (match-string 1 path)
            (and (match-string 2 path) (string-to-number (match-string 2 path))))
    (cons path nil)))

(defun lispm-tools-buffer-name (name)
  "The name of the buffer NAME refers to: NAME, or that of a link [[buffer:NAME]]."
  (if (string-match "\\`\\[\\[buffer:\\([^]\n]+\\)\\]\\(?:\\[[^]\n]*\\]\\)?\\]\\'" name)
      (match-string 1 name)
    name))

(defun lispm-tools-file (path)
  "PATH expanded against the acting agent's root.
PATH may be a reference to a file (see `lispm-tools-reference').  On a
remote root, an absolute PATH that names no machine names a file on the
root's (see `lispm-expand-file-name'): the agent works there."
  (lispm-expand-file-name (substitute-in-file-name (car (lispm-tools-reference path)))
                           (lispm-tools-root)))

(defun lispm-tools-label (file)
  "FILE as shown in diffs: relative to the root when inside it."
  (if (file-in-directory-p file (lispm-tools-root))
      (file-relative-name file (lispm-tools-root))
    (abbreviate-file-name file)))


;;;; Buffers and the files on disk
;;
;; Tools read and change the buffer visiting a file, not the file, so
;; that agents see what the user sees.  Other programs change files
;; too: a shell command, git, the user's own shell.  So before a tool
;; changes or reads a buffer, the buffer is brought up to date with
;; its file, and never by asking the user, as Emacs would: one without
;; unsaved changes is reverted; one with them is in conflict with its
;; file, which a change reports to the model as an error.  Previews,
;; and the changes shown while a call is written, change nothing: they
;; go by `lispm-file-text'.  After a call that may have changed files,
;; the buffers of those under the agent's root that changed on disk are
;; reverted, so the user sees what it did (`lispm-revert-after-calls').

(defun lispm-tools-state (buffer)
  "What BUFFER is with respect to the file it visits; nothing is changed.
`current': up to date with it, or visiting no file.
`stale': out of date, without unsaved changes: reverting brings it
up to date.
`conflict': with unsaved changes, while the file changed on disk too.
`held': an agent's session transcript out of date with its file; the
runtime holds positions in it, so it is kept as it is.
`gone': without unsaved changes, while its file was deleted on disk."
  (with-current-buffer buffer
    (cond ((or (not buffer-file-name) (verify-visited-file-modtime buffer)) 'current)
          ((buffer-modified-p) 'conflict)
          ((bound-and-true-p lispm-session-mode) 'held)
          ((file-exists-p buffer-file-name) 'stale)
          (t 'gone))))

(defun lispm-tools-sync (buffer)
  "Bring BUFFER up to date with the file it visits, if that changed on disk.
A `stale' buffer is reverted; return its state then, as
`lispm-tools-state' tells it: `current', `conflict', `held' or `gone'."
  (let ((state (lispm-tools-state buffer)))
    (if (not (eq state 'stale))
        state
      (with-current-buffer buffer
        (let ((inhibit-message t))
          (revert-buffer t t t)))
      'current)))

(defun lispm-tools--conflict (buffer)
  "Signal that BUFFER cannot be changed: it is in conflict with its file.
Which to keep is the user's choice, not the model's."
  (error (if (buffer-modified-p buffer)
             "%s changed on disk, and its buffer in Emacs has unsaved changes; \
ask the user which to keep"
           "%s changed on disk, and its buffer is the session of an agent, which \
LispM keeps as it is; ask the user which to keep")
         (abbreviate-file-name (buffer-file-name buffer))))

(defun lispm-tools-find-file (file)
  "Visit FILE, asking nothing; an error if it is too large to.
Emacs asks before it visits a file larger than
`large-file-warning-threshold'; tools refuse instead, raising the ceiling
to 64 MiB for image and PDF viewer files."
  (let* ((size (file-attribute-size (file-attributes file)))
         (viewer-p (memq (lispm-document-kind file) '(image pdf)))
         (limit (and large-file-warning-threshold
                     (if viewer-p
                         (max large-file-warning-threshold (* 64 1024 1024))
                       large-file-warning-threshold))))
    (when (and size limit (> size limit))
      (error "%s is too large to open in Emacs (%s; see `large-file-warning-threshold')"
             (abbreviate-file-name file) (file-size-human-readable size)))
    (let ((large-file-warning-threshold nil))
      (find-file-noselect file t))))

(defun lispm-tools-visiting (file &optional conflicts)
  "The buffer visiting FILE, up to date with it, or nil.
Nil too if FILE was deleted on disk.  A buffer in conflict with FILE,
or held as it is (see `lispm-tools-state'), is an error, unless
CONFLICTS is non-nil: then it is returned as it is."
  (when-let* ((buffer (find-buffer-visiting file)))
    (pcase (lispm-tools-sync buffer)
      ('current buffer)
      ((or 'conflict 'held) (if conflicts buffer (lispm-tools--conflict buffer))))))

(defun lispm-tools-visit (file &optional conflicts)
  "A buffer visiting FILE, up to date with it; FILE is visited if need be.
A buffer whose file was deleted on disk is emptied, as the buffer of a
new file.  CONFLICTS is as for `lispm-tools-visiting'."
  (or (lispm-tools-visiting file conflicts)
      (when-let* ((buffer (find-buffer-visiting file)))
        (with-current-buffer buffer
          (let ((inhibit-read-only t))
            (erase-buffer))
          (set-buffer-modified-p nil)
          (clear-visited-file-modtime))
        buffer)
      (lispm-tools-find-file file)))

(defun lispm-tools-existing (file)
  "A buffer holding FILE's text, for a change to it; an error if there is none.
That is the buffer visiting FILE, up to date with it, which may hold a
new file's text not saved yet; else FILE, visited now.  A FILE that
cannot be written is an error, before it is visited (see
`lispm-tools-check-writable')."
  (lispm-tools-check-writable file)
  (or (lispm-tools-visiting file)
      (and (file-exists-p file) (lispm-tools-find-file file))
      (progn
        (unless (file-exists-p file)
          (lispm-tools-record-revision lispm-current-agent file :missing))
        (error "No such file: %s" (abbreviate-file-name file)))))

(defun lispm-tools-to-show (file &optional new)
  "A buffer to show a change to FILE in while it is proposed, or nil.
Nothing is changed for it: the buffer visiting FILE if it is up to
date with it; else, if no buffer visits FILE, FILE visited now, if it
exists or NEW is non-nil."
  (if-let* ((buffer (find-buffer-visiting file)))
      (and (eq (lispm-tools-state buffer) 'current) buffer)
    (and (or new (file-exists-p file))
         (lispm-tools-find-file file))))

(defun lispm-tools-buffer-file-text (buffer)
  "BUFFER's text, or its file's if BUFFER is out of date with it.
See `lispm-file-text'."
  (if-let* ((file (buffer-file-name buffer)))
      (lispm-file-text file)
    (lispm-tools-buffer-text buffer)))

(defvar lispm-tools--observed-revisions (make-hash-table :test #'eq :weakness 'key)
  "Agent -> hash table mapping canonical file path -> last observed SHA-256 hash.")

(defun lispm-tools-content-hash (text)
  "Return the SHA-256 hex digest of UTF-8 encoded TEXT."
  (secure-hash 'sha256 (encode-coding-string (or text "") 'utf-8)))

(defun lispm-tools-record-revision (agent file text)
  "Record for AGENT that FILE was observed holding content TEXT.
TEXT may be a string or `:missing' when FILE does not exist."
  (when (and agent file)
    (let* ((lispm-current-agent agent)
           (canon (lispm-tool-normalize-resource file))
           (tbl (or (gethash agent lispm-tools--observed-revisions)
                    (let ((new (make-hash-table :test #'equal)))
                      (puthash agent new lispm-tools--observed-revisions)
                      new))))
      (puthash canon (if (eq text :missing)
                         :missing
                       (lispm-tools-content-hash text))
               tbl))))

(defun lispm-tools-observed-revision (agent file)
  "Return the last observed SHA-256 hash for AGENT and FILE, or nil."
  (when-let* ((agent)
              (file)
              (tbl (gethash agent lispm-tools--observed-revisions)))
    (let ((lispm-current-agent agent))
      (gethash (lispm-tool-normalize-resource file) tbl))))

(defun lispm-tools--clear-revisions (agent)
  "Drop observed file revisions recorded for AGENT when its session ends."
  (remhash agent lispm-tools--observed-revisions))

(add-hook 'lispm-session-end-functions #'lispm-tools--clear-revisions)

(defun lispm-tools--file-missing-p (file)
  "Return non-nil when FILE neither exists on disk nor has unsaved buffer text."
  (and (not (file-exists-p file))
       (let ((buf (find-buffer-visiting file)))
         (not (and buf (buffer-modified-p buf))))))

(defun lispm-tools-check-cas (agent file current-text &optional expected-hash check-observed)
  "Verify MVCC/CAS preconditions before AGENT writes FILE with CURRENT-TEXT.
When EXPECTED-HASH is \"missing\", fail if FILE exists.
When EXPECTED-HASH is a SHA-256 hex string, fail unless CURRENT-TEXT matches it.
Otherwise when CHECK-OBSERVED is non-nil and AGENT previously observed FILE,
fail if FILE changed since AGENT last read it."
  (let ((actual (if (lispm-tools--file-missing-p file)
                    :missing
                  (lispm-tools-content-hash current-text))))
    (cond
     ((equal expected-hash "missing")
      (unless (eq actual :missing)
        (error "CAS conflict on %s: file already exists (expected missing)"
               (lispm-tools-label file))))
     ((stringp expected-hash)
      (cond
       ((eq actual :missing)
        (error "CAS conflict on %s: expected hash %s, but file does not exist; re-read before retrying"
               (lispm-tools-label file) expected-hash))
       ((not (equal expected-hash actual))
        (error "CAS conflict on %s: expected hash %s, current hash is %s; re-read before retrying"
               (lispm-tools-label file) expected-hash actual))))
     (check-observed
      (when-let* ((observed (lispm-tools-observed-revision agent file))
                  ((not (equal observed actual))))
        (cond
         ((eq actual :missing)
          (error "CAS conflict on %s: file was deleted since you last read it (observed %s); re-read before overwriting"
                 (lispm-tools-label file) observed))
         ((eq observed :missing)
          (error "CAS conflict on %s: file was created since you last checked it (current %s); re-read before overwriting"
                 (lispm-tools-label file) actual))
         (t
          (error "CAS conflict on %s: file changed since you last read it (observed %s, current %s); re-read before overwriting"
                 (lispm-tools-label file) observed actual))))))))

(defun lispm-tools-revert-changed (root &optional paths)
  "Revert stale buffers under ROOT (or PATHS when specified).
Respects dynamic `lispm-tools-revert-paths' and `lispm-revert-skip-functions'
so unrelated buffers and buffers holding sibling edit proposals stay untouched."
  (let ((scope (or paths lispm-tools-revert-paths)))
    (unless (eq scope 'none)
      (let* ((root (file-name-as-directory (expand-file-name root)))
             (allowed (when (consp scope)
                        (let ((tbl (make-hash-table :test #'equal)))
                          (dolist (p scope tbl)
                            (when (stringp p)
                              (puthash (lispm-tool-normalize-resource p) t tbl)))))))
        (dolist (buffer (buffer-list))
          (let ((file (buffer-file-name buffer)))
            (when (and file
                       (not (buffer-modified-p buffer))
                       (string-prefix-p root file)
                       (or (not allowed)
                           (gethash (lispm-tool-normalize-resource file) allowed))
                       (or (file-remote-p root) (not (file-remote-p file)))
                       (not (run-hook-with-args-until-success
                             'lispm-revert-skip-functions buffer lispm-current-agent))
                       (eq (lispm-tools-state buffer) 'stale))
              (with-demoted-errors "LispM: reverting a buffer: %S"
                (let ((old (lispm-tools-buffer-text buffer)))
                  (lispm-tools-sync buffer)
                  (let ((new (lispm-tools-buffer-text buffer)))
                    (unless (equal old new)
                      (run-hook-with-args 'lispm-buffer-change-functions buffer old new))))))))))))

(defun lispm-tools-set-text (buffer text)
  "Make BUFFER's text TEXT as one undo step, journaled and saved.
Then tell `lispm-buffer-change-functions'.  A BUFFER in conflict with
its file, or held as it is, is an error (see `lispm-tools-state'), and
so is a read-only one, before anything is journaled."
  (when (memq (lispm-tools-sync buffer) '(conflict held))
    (lispm-tools--conflict buffer))
  (when (and (buffer-local-value 'buffer-read-only buffer) (not inhibit-read-only))
    (error "Cannot change buffer %s: it is read-only" (buffer-name buffer)))
  (let ((old (lispm-tools-buffer-text buffer)))
    (lispm-tools--replace-text buffer text)
    (when (and lispm-current-agent (buffer-file-name buffer))
      (lispm-tools-record-revision lispm-current-agent (buffer-file-name buffer)
                                   (lispm-tools-buffer-text buffer)))
    ;; The change is made: whatever shows it must not undo the call.
    (with-demoted-errors "LispM: showing a change: %S"
      (run-hook-with-args 'lispm-buffer-change-functions buffer old text))))

(defun lispm-tools--replace-text (buffer text)
  "Make BUFFER's text TEXT as one undo step, journaled and saved."
  (with-current-buffer buffer
    (lispm-journal-snapshot buffer)
    (let ((source (generate-new-buffer " *lispm-new-text*" t))
          (keep-final-newline (or (zerop (buffer-size))
                                  (eq (char-before (point-max)) ?\n))))
      (unwind-protect
          (progn
            (with-current-buffer source (insert text))
            (save-restriction
              (widen)
              ;; One undo step of its own, apart from the user's edits.
              (undo-boundary)
              (with-undo-amalgamate
                (with-no-warnings (replace-buffer-contents source 1.0)))
              (undo-boundary)))
        (kill-buffer source))
      (when (and buffer-file-name lispm-save-edits)
        (make-directory (file-name-directory buffer-file-name) t)
        (let* ((inhibit-message t)
               (require-final-newline (and keep-final-newline require-final-newline))
               (make-backup-files nil)
               (select-safe-coding-system-function nil)
               (base (and buffer-file-coding-system
                          (coding-system-base buffer-file-coding-system)))
               (coding-system-for-write
                (or coding-system-for-write
                    (if (memq base '(nil undecided us-ascii))
                        (coding-system-change-text-conversion
                         (or buffer-file-coding-system 'utf-8-unix) 'utf-8)
                      buffer-file-coding-system))))
          (save-buffer))))))

(defun lispm-tools-buffer (name)
  "The live buffer NAME refers to (see `lispm-tools-buffer-name')."
  (let ((name (lispm-tools-buffer-name name)))
    (or (get-buffer name) (error "No buffer named %s" name))))

(defun lispm-tools-buffer-to-change (name)
  "The live buffer called NAME, up to date with its file if it visits one.
An error if it is in conflict with its file, or its file was deleted,
or cannot be written (see `lispm-tools-check-writable')."
  (let ((buffer (lispm-tools-buffer name)))
    (pcase (lispm-tools-sync buffer)
      ((or 'conflict 'held) (lispm-tools--conflict buffer))
      ('gone (error "%s was deleted on disk; buffer %s holds its old text"
                    (abbreviate-file-name (buffer-file-name buffer)) name))
      (_ (when-let* ((file (buffer-file-name buffer)))
           (lispm-tools-check-writable file))
         buffer))))

(defun lispm-tools-buffer-text (buffer)
  "All of BUFFER's text."
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (buffer-substring-no-properties (point-min) (point-max)))))


(defun lispm-tools-check-writable (file)
  "Signal an error if FILE is there and cannot be written; change nothing.
The error names FILE and the cause: it is a directory, or not writable.
Emacs visits a file that is not writable in a read-only buffer, and
asks before saving it once the user made that buffer writable, while
tools never ask.  But with `lispm-save-edits' off, edits are left to
the user to save: a buffer visiting FILE that is not read-only is no
error then."
  (let ((label (lispm-tools-label file)))
    (cond ((file-directory-p file)
           (error "Cannot write %s: it is a directory" label))
          ((or (not (file-exists-p file)) (file-writable-p file)))
          ((and (not lispm-save-edits)
                (when-let* ((buffer (find-buffer-visiting file)))
                  (not (buffer-local-value 'buffer-read-only buffer)))))
          (t (error "Cannot write %s: it is not writable" label)))))


(defun lispm-tools-check-new-file (file)
  "Signal an error if FILE is new and cannot be written; change nothing.
The error names FILE and the cause: a parent is not a directory, or
the directory to write FILE in, or to make that directory in, is not
writable.  A missing directory that can be made is no error."
  (unless (file-exists-p file)
    (let* ((directory (file-name-directory file))
           (parent (directory-file-name directory)))
      ;; The nearest of DIRECTORY and its parents that is there, whatever it is.
      (while (not (or (file-exists-p parent) (file-symlink-p parent)
                      (equal parent (file-name-directory parent))))
        (setq parent (directory-file-name (file-name-directory parent))))
      (let ((label (lispm-tools-label file))
            (where (lispm-tools-label (file-name-as-directory parent))))
        (cond ((not (file-directory-p parent))
               (error "Cannot write %s: %s is not a directory"
                      label (lispm-tools-label parent)))
              ((file-writable-p (file-name-as-directory parent)))
              ((file-directory-p directory)
               (error "Cannot write %s: %s is not writable" label where))
              (t
               (error "Cannot write %s: %s does not exist, and cannot be made: %s is not writable"
                      label (lispm-tools-label directory) where)))))))




(provide 'lispm-tool-buffers)
;;; lispm-tool-buffers.el ends here
