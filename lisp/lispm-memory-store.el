;;; lispm-memory-store.el --- Org memory storage, task lists, git commits, and prompt  -*- lexical-binding: t; -*-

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

;; Persistent memory and task storage backed by Org files under git,
;; git commit batching for `lispm-directory', and memory sections for
;; agent system prompts.

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'seq)
(require 'subr-x)
(require 'lispm-core)
(require 'lispm-transcript)
(require 'lispm-tool-builtins)

(defcustom lispm-git t
  "Whether to commit memory, tasks and finished turns to git.
The repository is `lispm-directory' itself."
  :type 'boolean
  :group 'lispm)

(defcustom lispm-memory-max-entries 200
  "Most entries a memory holds before it consolidates itself.
Past this, or past `lispm-memory-max-tokens', a memory (a project's, a
role's or the system's) is consolidated once a turn of an agent using
it has ended and Emacs is idle (`lispm-idle-delay'): a model brings it
back to three quarters of its budget, merging entries that say the
same, folding old entries seldom recalled into summary entries, and
dropping stale ones.  Each consolidation is a commit, which says what
was merged, folded or dropped, and why: `git revert' undoes it; so
memory is consolidated only while it is under git (`lispm-git').  A
memory is not tried again before it says something new, nor for some
hours after a plan that failed or freed nothing.  A system prompt
lists this many titles at most, of all the memories it lists, those
used most lately, and says how many more there are.  nil sets no
limit."
  :type '(choice (const :tag "No limit" nil) integer)
  :group 'lispm)

(defcustom lispm-memory-max-tokens 30000
  "Most tokens a memory holds before it consolidates itself.
A token is counted for every three bytes of its file.  See
`lispm-memory-max-entries'.  nil sets no limit."
  :type '(choice (const :tag "No limit" nil) integer)
  :group 'lispm)

(defcustom lispm-memory-model nil
  "Model consolidating memory and rolling up episodes, on the agent's backend.
A small, cheap model does; nil is the agent's own model."
  :type '(choice (const :tag "The agent's model" nil) string)
  :group 'lispm)

(defun lispm-memory-home (agent)
  "The scope of AGENT's own memory: `system', `self' or `project'.
An agent of the whole system (see `lispm-make-agent') works in no
project; its memory is the system's.  Nor does a character's own
conversation (see `lispm-character-home-p'), whose memory is the
character's."
  (cond ((lispm-agent-system agent) 'system)
        ((lispm-character-home-p agent) 'self)
        (t 'project)))

(defun lispm-memory-scope (agent scope)
  "SCOPE as AGENT has it: nil and `project' stand for its own memory.
An error for `self' if AGENT is no character's."
  (cond ((memq scope '(nil project)) (lispm-memory-home agent))
        ((and (eq scope 'self) (not (lispm-agent-character agent)))
         (error "You are no character, with a memory of your own: use project or role"))
        (t scope)))

(defun lispm-memory-scopes (agent)
  "The scopes of the memory AGENT reads, its own first: a list."
  (delete-dups (mapcar (lambda (scope) (lispm-memory-scope agent scope))
                       (if (lispm-agent-character agent) '(self project role) '(project role)))))

(defun lispm-memory-file (agent &optional scope role)
  "File of AGENT's memory in SCOPE.
SCOPE `project' (the default) is AGENT's own: its project's, shared by
the agents of the project, or, for an agent of the whole system, the
system's, as SCOPE `system' is; `role' is shared by the agents of its
role, or of ROLE, across projects; `self' is its character's, in all
of the character's conversations."
  (expand-file-name "memory.org"
                    (pcase (lispm-memory-scope agent scope)
                      ('role (lispm-role-directory (or role (lispm-agent-role agent))))
                      ('system (lispm-system-directory))
                      ('self (lispm-character-directory (lispm-agent-character agent)))
                      (_ (lispm-project-directory (lispm-agent-root agent))))))

(defun lispm-tasks-file (agent)
  "File of the tasks of AGENT's project, or of the system's for a system agent."
  (expand-file-name "tasks.org" (lispm-home-directory agent)))

(defun lispm-memory-visit (file header &optional to-change)
  "Buffer visiting FILE, created with HEADER if new.
The user may change the file too, by hand or with git, so a buffer out
of date is brought up to date first (see `lispm-tools-sync').  One
with unsaved changes while the file changed on disk too is read as it
is, being what the user sees, but cannot be changed: with TO-CHANGE,
that is an error."
  (let ((buffer (lispm-tools-visit file (not to-change))))
    (with-current-buffer buffer
      ;; Not over a file changed on disk: initialize atomically when absent.
      (when (and (zerop (buffer-size)) (eq (lispm-tools-state buffer) 'current))
        (insert header)
        (org-mode)
        (if (file-exists-p file)
            (lispm-memory-save buffer)
          (condition-case nil
              (progn
                (let ((coding-system-for-write (or coding-system-for-write 'utf-8-unix)))
                  (lispm-write-file-atomic file header :missing))
                (set-visited-file-modtime)
                (set-buffer-modified-p nil))
            (error (lispm-tools-sync buffer))))))
    buffer))

(defalias 'lispm-memory--visit #'lispm-memory-visit)

(defun lispm-memory-buffer (agent &optional scope role to-change)
  "Buffer of AGENT's memory in SCOPE, or of ROLE's (see `lispm-memory-file').
TO-CHANGE is as for `lispm-memory-visit'."
  (lispm-memory-visit (lispm-memory-file agent scope role)
                       (pcase (lispm-memory-scope agent scope)
                         ('role (format "#+title: Memory of the %s role\n"
                                        (or role (lispm-agent-role agent))))
                         ('system "#+title: Memory of the system\n")
                         ('self (format "#+title: Memory of %s\n"
                                        (if-let* ((character (lispm-agent-character* agent)))
                                            (lispm-character-title* character)
                                          (lispm-agent-character agent))))
                         (_ (format "#+title: Memory of %s\n"
                                    (abbreviate-file-name (lispm-agent-root agent)))))
                       to-change))

(defun lispm-memory--scope-entries (agent scope &optional role)
  "Entries of AGENT's memory in SCOPE (or ROLE's), without creating its file.
Each has its :scope (`project', `role', `system' or `self') and its
:file too."
  (let ((file (lispm-memory-file agent scope role))
        (scope (lispm-memory-scope agent scope)))
    (and (file-exists-p file)
         (mapcar (lambda (e) (plist-put (plist-put e :scope scope) :file file))
                 (lispm-memory-entries (lispm-memory-buffer agent scope role))))))

(defvar lispm-tasks-list-function nil
  "Function `(AGENT &optional INCLUDE-DONE)' formatting open tasks.")

(defvar lispm-memory--recall-stats (make-hash-table :test #'equal)
  "Canonical memory file path -> table of downcased title -> (DELTA . STAMP).")

(defun lispm-memory--recall-key (title)
  "Return canonical lookup key for memory TITLE."
  (downcase (string-trim (or title ""))))

(defun lispm-memory-recall-stat (file title)
  "Return pending in-memory `(DELTA . STAMP)' telemetry for FILE and TITLE."
  (when-let* ((canon (and file (expand-file-name file)))
              (tbl (gethash canon lispm-memory--recall-stats)))
    (gethash (lispm-memory--recall-key title) tbl)))

(defun lispm-memory-clear-recall-stats (file &optional title)
  "Clear pending in-memory recall telemetry for FILE, or just TITLE within it."
  (when-let* ((canon (and file (expand-file-name file)))
              (tbl (gethash canon lispm-memory--recall-stats)))
    (if title
        (progn
          (remhash (lispm-memory--recall-key title) tbl)
          (when (zerop (hash-table-count tbl))
            (remhash canon lispm-memory--recall-stats)))
      (remhash canon lispm-memory--recall-stats))))

(defun lispm-memory--overlay-recalls (file entries)
  "Return ENTRIES with pending in-memory recall telemetry overlaid for FILE."
  (if (not (and file (gethash (expand-file-name file) lispm-memory--recall-stats)))
      entries
    (mapcar (lambda (entry)
              (if-let* ((stat (lispm-memory-recall-stat file (plist-get entry :title))))
                  (let* ((copy (copy-sequence entry))
                         (old-recalls (or (plist-get copy :recalls) 0))
                         (old-recalled (plist-get copy :recalled))
                         (new-recalled (cdr stat)))
                    (plist-put copy :recalls (+ old-recalls (car stat)))
                    (when (or (null old-recalled) (string> new-recalled old-recalled))
                      (plist-put copy :recalled new-recalled))
                    copy)
                entry))
            entries)))

(defun lispm-memory-entries (buffer)
  "Top-level entries of the org BUFFER, as plists.
Keys: :title :tags :todo :id :body :beg :end, and the properties
:created :updated :recalled (timestamps, or nil) and :recalls (a
number)."
  (let ((entries
         (with-current-buffer buffer
           (save-excursion
             (save-restriction
               (widen)
               (goto-char (point-min))
               (let (starts)
                 (while (re-search-forward "^\\* " nil t)
                   (push (match-beginning 0) starts))
                 (cl-loop for (beg . rest) on (nreverse starts)
                          for end = (or (car rest) (point-max))
                          collect
                          (progn
                            (goto-char beg)
                            (list :title (org-get-heading t t t t)
                                  :tags (org-get-tags nil t)
                                  :todo (org-get-todo-state)
                                  :id (org-entry-get nil "ID")
                                  :created (org-entry-get nil "CREATED")
                                  :updated (org-entry-get nil "UPDATED")
                                  :recalled (org-entry-get nil "RECALLED")
                                  :recalls (string-to-number (or (org-entry-get nil "RECALLS") "0"))
                                  :depends-on (split-string (or (org-entry-get nil "DEPENDS_ON") "")
                                                            "[, \t]+" t)
                                  :owner (org-entry-get nil "OWNER")
                                  :lease-until (when-let* ((lu (org-entry-get nil "LEASE_UNTIL")))
                                                 (string-to-number lu))
                                  :workspace (org-entry-get nil "WORKSPACE")
                                  :revision (string-to-number (or (org-entry-get nil "REVISION") "0"))
                                  :author (org-entry-get nil "AUTHOR")
                                  :body (progn (org-end-of-meta-data t)
                                               (string-trim
                                                (org-unescape-code-in-string
                                                 (buffer-substring-no-properties
                                                  (min (point) end) end))))
                                  :beg beg :end end)))))))))
    (lispm-memory--overlay-recalls (buffer-file-name buffer) entries)))

(defalias 'lispm-memory--entries #'lispm-memory-entries)

(defun lispm-memory-save (buffer &optional expected-hash)
  "Atomically write BUFFER to disk, checking EXPECTED-HASH when non-nil."
  (with-current-buffer buffer
    (let* ((file (or buffer-file-name
                     (error "Buffer %s visits no file" (buffer-name buffer))))
           (base (and buffer-file-coding-system
                      (coding-system-base buffer-file-coding-system)))
           (coding (if (memq base '(nil undecided us-ascii))
                       'utf-8-unix
                     buffer-file-coding-system))
           (text (save-restriction
                   (widen)
                   (buffer-substring-no-properties (point-min) (point-max)))))
      (let ((coding-system-for-write (or coding-system-for-write coding)))
        (lispm-write-file-atomic file text expected-hash))
      (set-visited-file-modtime)
      (set-buffer-modified-p nil))))

(defun lispm-memory-commit-buffer (buffer fn &optional expected-hash)
  "Run FN mutating BUFFER and save atomically with SHA-256 CAS verification.
EXPECTED-HASH, when non-nil, overrides the baseline hash checked before saving.
Restore BUFFER's previous text and modified state on CAS conflict."
  (with-current-buffer buffer
    (let* ((file (or buffer-file-name
                     (error "Buffer %s visits no file" (buffer-name buffer))))
           (expected (or expected-hash (lispm-file-sha256 file) :missing))
           (was-modified (buffer-modified-p))
           (snapshot (save-restriction
                       (widen)
                       (buffer-substring-no-properties (point-min) (point-max)))))
      (cl-letf (((symbol-function 'ask-user-about-supersession-threat) #'ignore))
        (condition-case err
            (prog1 (funcall fn)
              (lispm-memory-save buffer expected))
          (error
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (save-restriction
                 (widen)
                 (let ((inhibit-read-only t))
                   (erase-buffer)
                   (insert snapshot)))
               (set-buffer-modified-p was-modified)))
           (signal (car err) (cdr err))))))))

(defun lispm-memory--tag (tag)
  "TAG made valid for org."
  (replace-regexp-in-string "[^[:alnum:]_@#%]" "_" (format "%s" tag)))

(defun lispm-memory-stamp (&optional time)
  "An inactive org timestamp for TIME, or for now."
  (format-time-string "[%Y-%m-%d %a %H:%M]" time))

(defun lispm-memory-entry-text (title tags properties content)
  "An entry of a memory file: TITLE with TAGS, PROPERTIES and CONTENT.
PROPERTIES is an alist (NAME . VALUE); those whose VALUE is nil are
left out."
  (concat "* " (lispm-oneline title 120)
          (if tags (format "  :%s:" (mapconcat #'lispm-memory--tag tags ":")) "")
          "\n:PROPERTIES:\n"
          (mapconcat (pcase-lambda (`(,name . ,value))
                       (if value
                           (format ":%s:%s%s\n" name
                                   (make-string (max 1 (- 9 (length name))) ?\s) value)
                         ""))
                     properties "")
          ":END:\n"
          (org-escape-code-in-string (string-trim content)) "\n"))

;;;; Memory

(defun lispm-memory-remember (agent title content &optional tags scope)
  "Store CONTENT under TITLE in AGENT's memory in SCOPE.
An entry of that title is replaced; when it was saved and recalled
stays on record."
  (let* ((scope (lispm-memory-scope agent scope))
         (buffer (lispm-memory-buffer agent scope nil t))
         (file (buffer-file-name buffer))
         (expected (or (lispm-file-sha256 file) :missing))
         (title (lispm-oneline title 120))
         (existing (seq-find (lambda (e) (string-equal-ignore-case (plist-get e :title) title))
                             (lispm-memory-entries buffer)))
         (stat (and existing (lispm-memory-recall-stat file title)))
         ;; The past of the entry replaced: when it was saved, recalled, merged.
         (past (and existing
                    (with-current-buffer buffer
                      (save-restriction
                        (widen)
                        (mapcar (lambda (name) (cons name (org-entry-get (plist-get existing :beg) name)))
                                '("CREATED" "RECALLED" "RECALLS" "MERGED")))))))
    (when stat
      (let* ((old-recalls (string-to-number (or (cdr (assoc "RECALLS" past)) "0")))
             (total-recalls (+ old-recalls (car stat)))
             (old-recalled (cdr (assoc "RECALLED" past)))
             (latest-recalled (if (and old-recalled (string> old-recalled (cdr stat)))
                                  old-recalled
                                (cdr stat))))
        (setf (alist-get "RECALLS" past nil nil #'equal) (number-to-string total-recalls))
        (setf (alist-get "RECALLED" past nil nil #'equal) latest-recalled)))
    (lispm-memory-commit-buffer
     buffer
     (lambda ()
       (save-excursion
         (save-restriction
           (widen)
           (if existing
               (progn (delete-region (plist-get existing :beg) (plist-get existing :end))
                      (goto-char (plist-get existing :beg)))
             (goto-char (point-max))
             (unless (bolp) (insert "\n")))
           (insert (lispm-memory-entry-text
                    title tags
                    `(("CREATED" . ,(or (cdr (assoc "CREATED" past)) (lispm-memory-stamp)))
                      ("UPDATED" . ,(and existing (lispm-memory-stamp)))
                      ,@(assoc-delete-all "CREATED" past))
                    content)))))
     expected)
    (lispm-memory-clear-recall-stats file title)
    (lispm-git-commit agent (format "%s: %s \"%s\"" (lispm-agent-name agent)
                                    (if existing "update memory" "remember") title)
                      (list file))
    (format "%s %s memory \"%s\"." (if existing "Updated" "Saved") scope title)))

(defun lispm-memory--label (entry)
  "Title of a memory ENTRY, with its tags and, for role memory and a
character's own, its scope."
  (concat (plist-get entry :title)
          (if (plist-get entry :tags)
              (format " [%s]" (string-join (plist-get entry :tags) ", "))
            "")
          (pcase (plist-get entry :scope)
            ('role " (role memory)")
            ('self " (your own)")
            (_ ""))))

(defun lispm-memory--format (entry)
  "ENTRY of a memory file as text for the model."
  (concat "## " (lispm-memory--label entry) "\n" (plist-get entry :body)))

(defun lispm-memory--note-recalls (entries)
  "Record in memory that ENTRIES were recalled now, without touching disk.
Telemetry accumulates lock-free per file/title and is folded into disk
only during explicit writes or asynchronous consolidation."
  (let ((stamp (lispm-memory-stamp)))
    (dolist (entry entries)
      (when-let* ((raw-file (plist-get entry :file))
                  (file (expand-file-name raw-file))
                  (title (plist-get entry :title)))
        (let* ((tbl (or (gethash file lispm-memory--recall-stats)
                        (let ((new (make-hash-table :test #'equal)))
                          (puthash file new lispm-memory--recall-stats)
                          new)))
               (key (lispm-memory--recall-key title))
               (prev (gethash key tbl)))
          (puthash key (cons (1+ (or (car prev) 0)) stamp) tbl))))))

(defun lispm-episodes-directory (agent)
  "Directory of AGENT's episodes: those of its project, or of the system.
A character's conversations, wherever they are, have the character's."
  (expand-file-name "episodes/"
                    (if (and (lispm-agent-p agent) (lispm-agent-character agent))
                        (lispm-character-directory (lispm-agent-character agent))
                      (lispm-home-directory agent))))

(defun lispm-memory--episode-files (agent)
  "Return readable `episodes/*.org' files for AGENT, newest first."
  (let ((dir (lispm-episodes-directory agent)))
    (when (file-directory-p dir)
      (seq-filter #'file-readable-p
                  (sort (directory-files dir t "\\`[0-9].*\\.org\\'") #'string>)))))

(defun lispm-memory--live-session-set ()
  "Return a hash-table set of `file-truename' paths of all active agent sessions."
  (let ((live (make-hash-table :test #'equal)))
    (dolist (ag (lispm-agents))
      (when-let* ((buf (lispm-agent-buffer ag))
                  ((buffer-live-p buf))
                  (file (buffer-file-name buf)))
        (puthash (file-truename file) t live)))
    live))

(defun lispm-memory--system-session-file-p (file)
  "Non-nil when session FILE carries `#+lispm_system: t' in its header."
  (with-temp-buffer
    (when (condition-case nil
              (progn (insert-file-contents file nil 0 1024) t)
            (file-error nil))
      (equal (cdr (assoc "system" (lispm-transcript-keywords))) "t"))))

(defun lispm-memory--session-files (agent)
  "Return readable archived `sessions/*.org' files for AGENT, newest first.
Excludes all active live sessions across `(lispm-agents)' so in-progress
turns of AGENT or its concurrent siblings never leak."
  (let* ((home-sess (expand-file-name "sessions/" (lispm-home-directory agent)))
         (sys-p (and (lispm-agent-p agent) (lispm-agent-system agent)))
         (live (lispm-memory--live-session-set))
         (seen (make-hash-table :test #'equal))
         files)
    (when (file-directory-p home-sess)
      (dolist (file (directory-files home-sess t "\\.org\\'"))
        (when (file-readable-p file)
          (let ((true (file-truename file)))
            (when (and (not (gethash true live))
                       (not (gethash true seen)))
              (puthash true t seen)
              (push file files))))))
    (when sys-p
      (dolist (file (file-expand-wildcards
                     (expand-file-name "projects/*/sessions/*.org" lispm-directory)
                     t))
        (when (file-readable-p file)
          (let ((true (file-truename file)))
            (when (and (not (gethash true live))
                       (not (gethash true seen))
                       (lispm-memory--system-session-file-p file))
              (puthash true t seen)
              (push file files))))))
    (sort files (lambda (a b)
                  (string> (file-name-nondirectory a)
                           (file-name-nondirectory b))))))

(defun lispm-memory--query-regex-p (query)
  "Non-nil when QUERY uses ERE metacharacters rather than plain words."
  (and (stringp query)
       (string-match-p "[]|.*+?^$[()\\\\]" query)
       t))

(defun lispm-memory--query-terms (query)
  "Extract lowercase search terms from QUERY for scoring and word matching."
  (split-string (downcase (or query ""))
                (if (lispm-memory--query-regex-p query)
                    "[]| \t\n,()*+?^$[\\\\]+"
                  "[ \t\n,]+")
                t))

(defun lispm-memory--query-regexp (query)
  "Compile QUERY (plain words or `rg'/`grep -E' syntax) to an Emacs regexp."
  (let ((raw (string-trim (or query ""))))
    (cond
     ((string-empty-p raw) nil)
     ((lispm-memory--query-regex-p raw)
      (condition-case nil
          (let ((re (lispm-tools-emacs-regexp raw)))
            (string-match-p re "")
            re)
        (error (regexp-quote raw))))
     (t
      (let ((words (split-string raw "[ \t\n,]+" t)))
        (if words (regexp-opt words) (regexp-quote raw)))))))

(defun lispm-memory--truncate-lines (text)
  "Unescape Org comma-quoting and truncate each line of TEXT to 300 columns."
  (mapconcat (lambda (ln) (truncate-string-to-width ln 300 nil nil "…"))
             (split-string (string-trim-right (org-unescape-code-in-string text)) "\n")
             "\n"))

(defun lispm-memory--skip-drawer (limit)
  "Advance past a leading `:PROPERTIES: ... :END:' drawer before LIMIT."
  (let ((case-fold-search t))
    (when (looking-at "[ \t]*:PROPERTIES:[ \t]*\n")
      (goto-char (match-end 0))
      (when (re-search-forward "^[ \t]*:END:[ \t]*\n?" limit t)
        (goto-char (match-end 0))))))

(defun lispm-memory--section-header (session-p base title kind)
  "Format output heading for archive file BASE under section TITLE and KIND."
  (cond
   ((not session-p)
    (if (and title (not (string-empty-p title)))
        (format "## [Episode %s] %s" base title)
      (format "## [Episode %s]" base)))
   ((eq kind 'summary)
    (format "## [Session summary %s]" base))
   ((and title (not (string-empty-p title)))
    (format "## [Session %s] %s" base title))
   (t (format "## [Session %s]" base))))

(defun lispm-memory--prose-spans (body-beg next-top session-p kind)
  "Return `(BEG . END)' prose spans inside `[BODY-BEG, NEXT-TOP)'.
In session `* Assistant' sections, collects both any lead text and all
`** Reply' subsections while skipping `** Thinking' and tool calls."
  (if (not session-p)
      (and (< body-beg next-top) (list (cons body-beg next-top)))
    (let ((first-l2 (save-excursion
                      (goto-char body-beg)
                      (if (re-search-forward "^\\*\\*+ " next-top t)
                          (match-beginning 0)
                        next-top)))
          spans)
      (when (< body-beg first-l2)
        (push (cons body-beg first-l2) spans))
      (when (eq kind 'assistant)
        (save-excursion
          (goto-char first-l2)
          (while (re-search-forward "^\\*\\* +Reply[ \t]*$" next-top t)
            (forward-line 1)
            (lispm-memory--skip-drawer next-top)
            (let ((rbeg (point))
                  (rend (if (re-search-forward "^\\*\\*+ " next-top t)
                            (match-beginning 0)
                          next-top)))
              (when (< rbeg rend)
                (push (cons rbeg rend) spans))
              (goto-char rend)))))
      (nreverse spans))))

(defun lispm-memory--scan-buffer (file order-idx regexp terms session-p max-hunks)
  "Search prose sections of archive FILE buffer for REGEXP; return hunk plists.
In session transcripts, searches `* Summary', `* User', and `** Reply'
prose while skipping `* System', `* Condition', `:ignore:' sections,
`:PROPERTIES:' drawers, `** Thinking', and `**'/`***' tool blocks."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((case-fold-search t)
            (base (file-name-base file))
            hunks)
        (while (and (< (length hunks) max-hunks)
                    (re-search-forward "^\\* +\\(.*\\)" nil t))
          (let* ((raw-title (string-trim (match-string-no-properties 1)))
                 (next-top (save-excursion
                             (if (re-search-forward "^\\* " nil t)
                                 (match-beginning 0)
                               (point-max))))
                 (clean-title (replace-regexp-in-string
                               "[ \t]+:[[:alnum:]_@#%:]+:[ \t]*\\'" "" raw-title))
                 (kind (and session-p (car-safe (lispm-transcript-kind clean-title))))
                 (ignored (or (string-match-p ":ignore:[ \t]*\\'" raw-title)
                              (and session-p
                                   (or (memq kind '(system condition))
                                       (string-prefix-p "WAITING " clean-title))))))
            (forward-line 1)
            (unless ignored
              (lispm-memory--skip-drawer next-top)
              (pcase-dolist (`(,span-beg . ,span-end)
                             (lispm-memory--prose-spans
                              (point) next-top session-p kind))
                (goto-char span-beg)
                (while (and (< (length hunks) max-hunks)
                            (< (point) span-end)
                            (re-search-forward regexp span-end t))
                  (let ((m-beg (match-beginning 0))
                        (m-end (match-end 0)))
                    (if (= m-beg m-end)
                        (forward-char 1)
                      (let* ((win-beg (save-excursion
                                        (goto-char m-beg)
                                        (forward-line -2)
                                        (max span-beg (point))))
                             (win-end (save-excursion
                                        (goto-char m-end)
                                        (forward-line 3)
                                        (min span-end (point))))
                             (body (lispm-memory--truncate-lines
                                    (buffer-substring-no-properties win-beg win-end)))
                             (low (downcase body))
                             (hits (cl-count-if (lambda (w) (string-search w low)) terms)))
                        (unless (string-empty-p body)
                          (push (list :score (max 1 hits)
                                      :order order-idx
                                      :text (concat (lispm-memory--section-header
                                                     session-p base clean-title kind)
                                                    "\n" body))
                                hunks))
                        (goto-char (max win-end (1+ m-beg)))))))))
            (goto-char next-top)))
        (nreverse hunks)))))

(defun lispm-memory--scan-one-file (file idx regexp terms scratch)
  "Scan archive FILE at order IDX using SCRATCH buffer when not visited."
  (let* ((canon (expand-file-name file))
         (session-p (equal (file-name-nondirectory
                            (directory-file-name (file-name-directory canon)))
                           "sessions"))
         (visiting (find-buffer-visiting canon)))
    (if (and (buffer-live-p visiting)
             (verify-visited-file-modtime visiting))
        (with-current-buffer visiting
          (lispm-memory--scan-buffer canon idx regexp terms session-p 10))
      (with-current-buffer scratch
        (let ((file-name-handler-alist
               (and (file-remote-p canon) file-name-handler-alist))
              (inhibit-file-name-handlers
               (append '(jka-compr-handler epa-file-handler)
                       inhibit-file-name-handlers))
              (inhibit-file-name-operation 'insert-file-contents)
              (coding-system-for-read 'utf-8))
          (erase-buffer)
          (when (condition-case nil
                    (progn (insert-file-contents canon) t)
                  (file-error nil))
            (lispm-memory--scan-buffer canon idx regexp terms session-p 10)))))))

(defun lispm-memory--rank-hunks (hunks limit)
  "Sort HUNKS by `(score DESC, order ASC)' and return up to LIMIT texts."
  (mapcar (lambda (h) (plist-get h :text))
          (seq-take (sort (copy-sequence hunks)
                          (lambda (a b)
                            (if (= (plist-get a :score) (plist-get b :score))
                                (< (plist-get a :order) (plist-get b :order))
                              (> (plist-get a :score) (plist-get b :score)))))
                    (or limit 20))))

(defun lispm-memory--search-files (query files &optional limit)
  "Synchronously search archive FILES for QUERY using native Emacs buffers."
  (when-let* (((consp files))
              (regexp (lispm-memory--query-regexp query)))
    (let ((terms (lispm-memory--query-terms query))
          (idx 0)
          all-hunks)
      (with-temp-buffer
        (let ((scratch (current-buffer)))
          (dolist (file files)
            (when-let* ((found (lispm-memory--scan-one-file
                                file idx regexp terms scratch)))
              (setq all-hunks (append all-hunks found)))
            (cl-incf idx))))
      (lispm-memory--rank-hunks all-hunks limit))))

(defun lispm-memory--search-files-sliced (agent query files limit callback)
  "Search FILES for QUERY in 15ms slices; finishes synchronously when fast."
  (let ((regexp (and (consp files) (lispm-memory--query-regexp query))))
    (if (not regexp)
        (funcall callback nil)
      (let ((terms (lispm-memory--query-terms query))
            (turn (and agent (lispm-agent-busy-p agent) (lispm-agent-turn agent)))
            (scratch (generate-new-buffer " *lispm-recall*" t))
            (queue (copy-sequence files))
            (idx 0)
            (all-hunks nil))
        (cl-labels
            ((step ()
               (condition-case err
                   (if (and turn (or (not (lispm-agent-busy-p agent))
                                     (/= turn (lispm-agent-turn agent))))
                       (when (buffer-live-p scratch) (kill-buffer scratch))
                     (let ((deadline (+ (float-time) 0.015)))
                       (while (progn
                                (when-let* ((file (pop queue)))
                                  (when-let* ((found (lispm-memory--scan-one-file
                                                      file idx regexp terms scratch)))
                                    (setq all-hunks (append all-hunks found)))
                                  (cl-incf idx))
                                (and queue (< (float-time) deadline))))
                       (if queue
                           (run-at-time 0 nil #'step)
                         (when (buffer-live-p scratch) (kill-buffer scratch))
                         (funcall callback (lispm-memory--rank-hunks all-hunks limit)))))
                 (error
                  (when (buffer-live-p scratch) (kill-buffer scratch))
                  (signal (car err) (cdr err))))))
          (step))))))

(defun lispm-memory--entry-haystack (entry)
  "Lowercase searchable text of memory ENTRY."
  (downcase (concat (plist-get entry :title) " "
                    (string-join (plist-get entry :tags) " ")
                    " " (plist-get entry :body))))

(defun lispm-memory--match-entries (entries query &optional any-word)
  "Match memory ENTRIES against QUERY using Emacs regexps or case-folded words.
When ANY-WORD is non-nil, rank entries matching at least one word."
  (let ((raw (string-trim (or query ""))))
    (cond
     ((or (null entries) (string-empty-p raw)) nil)
     ((lispm-memory--query-regex-p raw)
      (when-let* ((re (lispm-memory--query-regexp raw)))
        (let ((case-fold-search t))
          (seq-take (seq-filter (lambda (e)
                                  (string-match-p re (lispm-memory--entry-haystack e)))
                                entries)
                    20))))
     (t
      (let* ((words (split-string (downcase raw) "[ \t\n,]+" t))
             (exact (seq-filter
                     (lambda (e)
                       (let ((h (lispm-memory--entry-haystack e)))
                         (seq-every-p (lambda (w) (string-search w h)) words)))
                     entries)))
        (cond
         (exact (seq-take exact 20))
         (any-word
          (let (scored)
            (dolist (e entries)
              (let* ((h (lispm-memory--entry-haystack e))
                     (cnt (cl-count-if (lambda (w) (string-search w h)) words)))
                (when (> cnt 0)
                  (push (cons cnt e) scored))))
            (mapcar #'cdr
                    (seq-take (sort (nreverse scored)
                                    (lambda (a b) (> (car a) (car b))))
                              20))))))))))

(defun lispm-memory--parse-source (source)
  "Normalize optional `recall' SOURCE designator."
  (pcase source
    ((or 'nil 'default "default") nil)
    ((or 'memory "memory") 'memory)
    ((or 'episodes "episodes") 'episodes)
    ((or 'sessions "sessions") 'sessions)
    ((or 'all "all") 'all)
    (_ (error "Unknown recall source: %S" source))))

(defun lispm-memory--list-archive (ep-files sess-files)
  "List archive file names when `recall' is called with an empty query."
  (mapconcat (lambda (f)
               (let ((kind (if (equal (file-name-nondirectory
                                       (directory-file-name (file-name-directory f)))
                                      "episodes")
                               "episodes"
                             "sessions")))
                 (format "- [%s] %s" kind (file-name-base f))))
             (seq-take (append ep-files sess-files) 30)
             "\n"))

(defun lispm-memory--recall-with (agent query role source search-fn callback)
  "Run multi-source recall for AGENT using SEARCH-FN `(QUERY FILES LIMIT CB)'."
  (let* ((src (lispm-memory--parse-source source))
         (entries (when (memq src '(nil memory all))
                    (mapcan (lambda (scope)
                              (lispm-memory--scope-entries
                               agent scope
                               (and role (eq scope 'role)
                                    (lispm-role-name (lispm-get-role role)))))
                            (lispm-memory-scopes agent))))
         (raw (string-trim (or query "")))
         (titles (lambda (es)
                   (mapconcat (lambda (e) (concat "- " (lispm-memory--label e)))
                              es "\n"))))
    (cond
     ((memq src '(episodes sessions all))
      (let ((ep-files (when (memq src '(episodes all))
                        (lispm-memory--episode-files agent)))
            (sess-files (when (memq src '(sessions all))
                          (lispm-memory--session-files agent))))
        (cond
         ((and (null entries) (null ep-files) (null sess-files))
          (funcall callback
                   (pcase src
                     ('episodes "No episodes recorded yet.")
                     ('sessions "No archived session summaries yet.")
                     (_ "Memory is empty."))))
         ((string-empty-p raw)
          (funcall callback
                   (string-join
                    (delq nil
                          (list (and entries (funcall titles entries))
                                (and (or ep-files sess-files)
                                     (lispm-memory--list-archive
                                      ep-files sess-files))))
                    "\n")))
         (t
          (let ((mem-hits (when (eq src 'all)
                            (lispm-memory--match-entries entries raw t))))
            (funcall search-fn raw (append ep-files sess-files) 20
                     (lambda (arch-hits)
                       (when mem-hits (lispm-memory--note-recalls mem-hits))
                       (let ((parts (append (mapcar #'lispm-memory--format mem-hits)
                                            arch-hits)))
                         (funcall callback
                                  (if parts
                                      (string-join parts "\n\n")
                                    "Nothing matches in the selected archive."))))))))))
     ((and (null entries) (or (eq src 'memory) (string-empty-p raw)))
      (funcall callback "Memory is empty."))
     ((string-empty-p raw)
      (funcall callback (concat "All memories:\n" (funcall titles entries))))
     (t
      (let ((mem-hits (lispm-memory--match-entries entries raw nil)))
        (cond
         (mem-hits
          (lispm-memory--note-recalls mem-hits)
          (funcall callback (mapconcat #'lispm-memory--format mem-hits "\n\n")))
         ((null src)
          (funcall search-fn raw (append (lispm-memory--episode-files agent)
                                         (lispm-memory--session-files agent))
                   15
                   (lambda (arch-hits)
                     (funcall callback
                              (cond
                               (arch-hits (string-join arch-hits "\n\n"))
                               ((null entries) "Memory is empty.")
                               (t (concat "Nothing matches. All memories:\n"
                                          (funcall titles entries))))))))
         (t
          (funcall callback
                   (concat "Nothing matches. All memories:\n"
                           (funcall titles entries))))))))))

(defun lispm-memory-recall (agent query &optional role source)
  "Search AGENT's memory and/or historical archives for QUERY natively in Emacs.
ROLE overrides the role memory consulted.  SOURCE selects the corpus:
  nil (default) checks `memory' first, falling back to `episodes/*.org'
                and archived `sessions/*.org';
  `memory'      searches `memory.org' scopes only;
  `episodes'    searches `episodes/*.org' (day/week/month summaries);
  `sessions'    searches archived `sessions/*.org' (skipping `* System' & live);
  `all'         combines `memory.org' matches with `episodes' & `sessions'."
  (let (result)
    (lispm-memory--recall-with
     agent query role source
     (lambda (q files lim cb)
       (funcall cb (lispm-memory--search-files q files lim)))
     (lambda (text) (setq result text)))
    result))

(defun lispm-memory-recall-sliced (agent query callback &optional role source)
  "Search AGENT's memory and archives in 15ms slices; pass text to CALLBACK."
  (lispm-memory--recall-with
   agent query role source
   (apply-partially #'lispm-memory--search-files-sliced agent)
   callback))

(defun lispm-memory-forget (agent title)
  "Delete the entry TITLE from AGENT's own memory, or else its role memory.
A character's own memory comes first."
  (let* ((found (cl-loop for scope in (lispm-memory-scopes agent)
                         for file = (lispm-memory-file agent scope)
                         when (file-exists-p file)
                         do (let* ((buf (lispm-memory-buffer agent scope nil t))
                                   (hash (or (lispm-file-sha256 file) :missing))
                                   (hit (seq-find
                                         (lambda (e)
                                           (string-equal-ignore-case (plist-get e :title) title))
                                         (lispm-memory-entries buf))))
                              (when hit
                                (cl-return (list buf file hash hit))))))
         (buffer (nth 0 found))
         (file (nth 1 found))
         (expected (nth 2 found))
         (entry (nth 3 found)))
    (unless entry (error "No memory titled \"%s\"" title))
    (lispm-memory-commit-buffer
     buffer
     (lambda ()
       (save-restriction
         (widen)
         (delete-region (plist-get entry :beg) (plist-get entry :end))))
     expected)
    (lispm-memory-clear-recall-stats file title)
    (lispm-git-commit agent (format "%s: forget \"%s\"" (lispm-agent-name agent) title)
                      (list file))
    (format "Forgot \"%s\" (it remains in git history)." title)))

;;;; Git

(defcustom lispm-git-scope 'directory
  "Repository partitioning scope for archival commits under `lispm-directory'.
`directory' uses a single repository at `lispm-directory'.
`partitioned' creates independent per-scope Git repos for each project,
role, character, or system directory so writes never share `index.lock'."
  :type '(choice (const :tag "Single lispm-directory repo" directory)
                 (const :tag "Independent per-scope repos" partitioned))
  :group 'lispm)

(defcustom lispm-git-debounce 0.2
  "Seconds to batch explicit memory, task, or consolidation Git commits."
  :type 'number
  :group 'lispm)

(defcustom lispm-git-turn-delay 1.5
  "Seconds to coalesce low-priority turn-end archival snapshots."
  :type 'number
  :group 'lispm)

(defvar lispm-git--queue nil "Changes not yet committed: `(AUTHOR MESSAGE . PATHS)'.")
(defvar lispm-git--timer nil "Timer of the next commit.")
(defvar lispm-git--deadline nil "Epoch timestamp when `lispm-git--timer' is scheduled to fire.")
(defvar lispm-git--process nil "The git process running, if any.")
(defvar lispm-git--retries 0 "Consecutive `.git/index.lock' retry count for default repo.")
(defvar lispm-git--partitions (make-hash-table :test #'equal)
  "Partition repo root -> state plist (:queue :timer :deadline :process :retries).")

(defun lispm-git--default-repo ()
  "Return the canonical default archival repository root."
  (file-name-as-directory (expand-file-name lispm-directory)))

(defun lispm-git--repo-root (agent paths)
  "Select the Git repository root for AGENT and modified PATHS."
  (let ((base (lispm-git--default-repo)))
    (if (not (eq lispm-git-scope 'partitioned))
        base
      (or (when-let* ((first (car paths))
                      (canon (expand-file-name first))
                      (rel (cond
                            ((and (string-prefix-p base canon)
                                  (not (equal canon base)))
                             (file-relative-name canon base))
                            ((let ((t-base (file-name-as-directory (file-truename base)))
                                   (t-file (file-truename canon)))
                               (when (and (string-prefix-p t-base t-file)
                                          (not (equal t-file t-base)))
                                 (file-relative-name t-file t-base)))))))
            (cond
             ((string-match "\\`\\(\\(?:projects\\|roles\\|characters\\)/[^/]+/\\)" rel)
              (expand-file-name (match-string 1 rel) base))
             ((string-prefix-p "system/" rel)
              (expand-file-name "system/" base))))
          (when (lispm-agent-p agent)
            (file-name-as-directory (expand-file-name (lispm-home-directory agent))))
          base))))

(defun lispm-git--repo-slot (repo)
  "Return mutable state plist for REPO."
  (if (equal repo (lispm-git--default-repo))
      nil
    (or (gethash repo lispm-git--partitions)
        (let ((slot (list :queue nil :timer nil :deadline nil :process nil :retries 0)))
          (puthash repo slot lispm-git--partitions)
          slot))))

(defun lispm-git--slot-get (repo key)
  "Get KEY (`:queue', `:timer', `:deadline', `:process', or `:retries') for REPO."
  (if (equal repo (lispm-git--default-repo))
      (pcase key
        (:queue lispm-git--queue)
        (:timer lispm-git--timer)
        (:deadline lispm-git--deadline)
        (:process lispm-git--process)
        (:retries lispm-git--retries))
    (plist-get (gethash repo lispm-git--partitions) key)))

(defun lispm-git--slot-set (repo key value)
  "Set KEY to VALUE on REPO's state."
  (if (equal repo (lispm-git--default-repo))
      (pcase key
        (:queue (setq lispm-git--queue value))
        (:timer (setq lispm-git--timer value))
        (:deadline (setq lispm-git--deadline value))
        (:process (setq lispm-git--process value))
        (:retries (setq lispm-git--retries value)))
    (let ((slot (lispm-git--repo-slot repo)))
      (puthash repo (plist-put slot key value) lispm-git--partitions)))
  value)

(defun lispm-git--schedule (repo delay &optional urgent)
  "Schedule an async flush for REPO after DELAY seconds.
When URGENT is non-nil and an existing timer fires later, replace it."
  (let* ((existing (lispm-git--slot-get repo :timer))
         (existing-dl (lispm-git--slot-get repo :deadline))
         (wait (max 0.01 (or delay lispm-git-debounce)))
         (target (+ (float-time) wait)))
    (when (and existing urgent existing-dl (< target existing-dl))
      (cancel-timer existing)
      (lispm-git--slot-set repo :timer nil)
      (lispm-git--slot-set repo :deadline nil)
      (setq existing nil))
    (unless existing
      (lispm-git--slot-set repo :deadline target)
      (lispm-git--slot-set
       repo :timer (run-at-time wait nil #'lispm-git--flush repo)))))

(defun lispm-git-p ()
  "Non-nil if changes to `lispm-directory' are committed to git.
See `lispm-git'."
  (and lispm-git (executable-find "git") t))

(defun lispm-git-settled-p ()
  "Non-nil when every queued Git archival commit has finished."
  (and (null lispm-git--queue)
       (null lispm-git--timer)
       (null lispm-git--process)
       (catch 'busy
         (maphash (lambda (_repo slot)
                    (when (or (plist-get slot :queue)
                              (plist-get slot :timer)
                              (plist-get slot :process))
                      (throw 'busy nil)))
                  lispm-git--partitions)
         t)))

(defun lispm-git-commit (agent message &optional paths delay)
  "Record a change by AGENT, described by MESSAGE, for the next commit.
Optional PATHS lists files modified by this change; when every entry in a
batch specifies paths inside the repository root, only those paths are staged.
Optional DELAY overrides the batching delay (default `lispm-git-debounce')."
  (when (lispm-git-p)
    (let* ((repo (lispm-git--repo-root agent paths))
           (author (format "%s" (if (lispm-agent-p agent) (lispm-agent-name agent) agent)))
           (entry (cons author (cons message paths))))
      (lispm-git--slot-set repo :queue
                           (append (lispm-git--slot-get repo :queue) (list entry)))
      (lispm-git--schedule repo (or delay lispm-git-debounce) (null delay)))))

(defun lispm-git--pathspecs (repo entries)
  "Return relative pathspecs inside REPO when every entry lists paths."
  (let (all-paths
        (complete t))
    (dolist (e entries)
      (let ((ps (cddr e)))
        (if (null ps)
            (setq complete nil)
          (dolist (p ps)
            (let ((canon (expand-file-name p)))
              (if (file-in-directory-p canon repo)
                  (push (file-relative-name canon repo) all-paths)
                (setq complete nil)))))))
    (when complete
      (delete-dups (nreverse all-paths)))))

(defconst lispm-git--exclude-patterns
  '("*.images/" "journal.git/" "merkle.git/" "inbox/" "inbox.org"
    "inbox.org.migrated" "sandbox/" ".rag-index.eld")
  "Git exclude patterns maintained in `.git/info/exclude' for archival repos.")

(defun lispm-git--ensure-excludes (repo)
  "Ensure `lispm-git--exclude-patterns' are listed in REPO's `.git/info/exclude'."
  (let* ((info-dir (expand-file-name ".git/info" repo))
         (exclude-file (expand-file-name "exclude" info-dir))
         (existing (when (file-readable-p exclude-file)
                     (with-temp-buffer
                       (insert-file-contents exclude-file)
                       (split-string (buffer-string) "\r?\n" t))))
         (missing (seq-remove (lambda (pat) (member pat existing))
                              lispm-git--exclude-patterns)))
    (when missing
      (make-directory info-dir t)
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region (concat (mapconcat #'identity missing "\n") "\n")
                      nil exclude-file t 'silent)))))

(defun lispm-git--finish-flush (repo entries lock-conflict-p)
  "Finalize a flush for REPO and ENTRIES; retry when LOCK-CONFLICT-P."
  (lispm-git--slot-set repo :process nil)
  (let ((retries (or (lispm-git--slot-get repo :retries) 0)))
    (if (and lock-conflict-p (< retries 5))
        (progn
          (lispm-git--slot-set
           repo :queue (append entries (lispm-git--slot-get repo :queue)))
          (lispm-git--slot-set repo :retries (1+ retries))
          (lispm-git--schedule repo (* lispm-git-debounce (expt 2 retries))))
      (lispm-git--slot-set repo :retries 0)
      (if (lispm-git--slot-get repo :queue)
          (lispm-git--schedule repo lispm-git-debounce)
        (unless (or (equal repo (lispm-git--default-repo))
                    (lispm-git--slot-get repo :timer)
                    (process-live-p (lispm-git--slot-get repo :process)))
          (remhash repo lispm-git--partitions))))))

(defun lispm-git--run-async (repo pname args callback)
  "Run `git' with ARGS asynchronously in REPO under process name PNAME.
Tracks the process in REPO's `:process' slot and invokes CALLBACK with
`(STATUS OUTPUT)' once the process terminates."
  (let ((process-environment (lispm-git-environment))
        (default-directory repo)
        (buf (generate-new-buffer " *lispm-git*")))
    (condition-case err
        (lispm-git--slot-set
         repo :process
         (make-process
          :name pname :buffer buf :noquery t :connection-type 'pipe
          :command (cons "git" args)
          :sentinel
          (lambda (p _event)
            (unless (process-live-p p)
              (let ((status (process-exit-status p))
                    (output (when (buffer-live-p buf)
                              (with-current-buffer buf (buffer-string)))))
                (when (buffer-live-p buf) (kill-buffer buf))
                (when (eq (lispm-git--slot-get repo :process) p)
                  (lispm-git--slot-set repo :process nil))
                (with-demoted-errors "LispM: archival git: %S"
                  (funcall callback status output)))))))
      (error
       (when (buffer-live-p buf) (kill-buffer buf))
       (lispm-git--slot-set repo :process nil)
       (funcall callback -1 (error-message-string err))))))

(defun lispm-git--lock-conflict-p (repo output)
  "Return non-nil when REPO or OUTPUT indicates an active `.git/index.lock'."
  (or (string-search "index.lock" (or output ""))
      (file-exists-p (expand-file-name ".git/index.lock" repo))))

(defun lispm-git--stage-and-commit (repo pname entries author message pathspecs)
  "Stage PATHSPECS (or all changes) and commit ENTRIES in REPO asynchronously."
  (let* ((add-args (if pathspecs (append '("add" "-A" "--") pathspecs) '("add" "-A")))
         (commit-args (list "-c" (concat "user.name=" author)
                            "-c" (concat "user.email=" author "@lispm.invalid")
                            "commit" "-q" "-m" message))
         (stage
          (lambda ()
            (lispm-git--ensure-excludes repo)
            (if (file-exists-p (expand-file-name ".git/index.lock" repo))
                (lispm-git--finish-flush repo entries t)
              (lispm-git--run-async
               repo pname add-args
               (lambda (add-status add-out)
                 (if (not (eql add-status 0))
                     (lispm-git--finish-flush
                      repo entries (lispm-git--lock-conflict-p repo add-out))
                   (lispm-git--run-async
                    repo pname '("diff" "--cached" "--quiet")
                    (lambda (diff-status _diff-out)
                      (if (eql diff-status 0)
                          (lispm-git--finish-flush repo entries nil)
                        (lispm-git--run-async
                         repo pname commit-args
                         (lambda (commit-status commit-out)
                           (lispm-git--finish-flush
                            repo entries
                            (and (not (eql commit-status 0))
                                 (lispm-git--lock-conflict-p repo commit-out)))))))))))))))
    (if (file-directory-p (expand-file-name ".git" repo))
        (funcall stage)
      (lispm-git--run-async
       repo pname '("init" "-q")
       (lambda (init-status init-out)
         (if (not (eql init-status 0))
             (lispm-git--finish-flush
              repo entries (lispm-git--lock-conflict-p repo init-out))
           (funcall stage)))))))

(defun lispm-git--flush (&optional repo)
  "Commit queued changes for REPO (default `lispm-directory') asynchronously."
  (let ((repo (file-name-as-directory (expand-file-name (or repo (lispm-git--default-repo))))))
    (lispm-git--slot-set repo :timer nil)
    (lispm-git--slot-set repo :deadline nil)
    (let ((proc (lispm-git--slot-get repo :process))
          (queue (lispm-git--slot-get repo :queue)))
      (cond
       (proc
        (lispm-git--schedule repo lispm-git-debounce))
       (queue
        (let* ((entries queue)
               (authors (delete-dups (mapcar #'car entries)))
               (author (if (cdr authors) "lispm" (car authors)))
               (message (if (cdr entries)
                            (concat (format "%s: %d changes\n\n" author (length entries))
                                    (mapconcat #'cadr entries "\n"))
                          (cadar entries)))
               (pathspecs (lispm-git--pathspecs repo entries))
               (pname (if (equal repo (lispm-git--default-repo))
                          "lispm-git"
                        (format "lispm-git:%s" (file-name-nondirectory
                                                (directory-file-name repo))))))
          (lispm-git--slot-set repo :queue nil)
          (make-directory repo t)
          (lispm-git--stage-and-commit repo pname entries author message pathspecs)))))))

(defun lispm-git--on-kill-emacs ()
  "Cancel pending archival timers cleanly without blocking Emacs shutdown."
  (when lispm-git--timer
    (cancel-timer lispm-git--timer)
    (setq lispm-git--timer nil
          lispm-git--deadline nil))
  (maphash (lambda (repo slot)
             (when-let* ((timer (plist-get slot :timer)))
               (cancel-timer timer)
               (setq slot (plist-put slot :timer nil))
               (puthash repo (plist-put slot :deadline nil)
                        lispm-git--partitions)))
           lispm-git--partitions))

(add-hook 'kill-emacs-hook #'lispm-git--on-kill-emacs)

(defun lispm-git--commit-turn (agent _reply)
  "Schedule low-priority archival commit for AGENT's finished turn."
  (let* ((buf (lispm-agent-buffer agent))
         (file (and (buffer-live-p buf) (buffer-file-name buf))))
    (lispm-git-commit agent
                      (format "%s: turn %d" (lispm-agent-name agent)
                              (lispm-agent-turn agent))
                      (and file (list file))
                      lispm-git-turn-delay)))

(add-hook 'lispm-turn-end-functions #'lispm-git--commit-turn)

;;;; System prompt

(defun lispm-memory--time (stamp)
  "The org timestamp STAMP as a float time; 0 if it is nil or unreadable."
  (or (and stamp (ignore-errors (float-time (org-time-string-to-time stamp)))) 0))

(defun lispm-memory--last-used (entry)
  "When ENTRY was last used: recalled, updated or saved, as a float time."
  (max (lispm-memory--time (plist-get entry :recalled))
       (lispm-memory--time (plist-get entry :updated))
       (lispm-memory--time (plist-get entry :created))))

(defun lispm-memory--listing (memories)
  "Lines listing the titles of MEMORIES, lists of entries, for a system prompt.
Past `lispm-memory-max-entries' in all, those used least lately are
not listed, and a line after each memory says how many of its own
there are: none is left out unseen."
  (let* ((limit lispm-memory-max-entries)
         (all (apply #'append memories))
         (kept (if (and limit (> (length all) limit))
                   (seq-take (sort (copy-sequence all)
                                   (lambda (a b) (> (lispm-memory--last-used a)
                                                    (lispm-memory--last-used b))))
                             limit)
                 all)))
    (mapconcat
     (lambda (entries)
       (let* ((shown (seq-filter (lambda (e) (memq e kept)) entries))
              (hidden (- (length entries) (length shown))))
         (concat (mapconcat (lambda (e) (concat "- " (lispm-memory--label e))) shown "\n")
                 (cond ((zerop hidden) "")
                       (shown (format "\n- (%d more, used less lately, not listed here: `recall` finds them)"
                                      hidden))
                       (t (format "- (%d, used less lately, not listed here: `recall` finds them)"
                                  hidden))))))
     memories "\n")))

(defun lispm-memory--prompt (agent)
  "System prompt section listing AGENT's memories and its open tasks."
  (let ((memories (delq nil (mapcar (lambda (scope) (lispm-memory--scope-entries agent scope))
                                    (lispm-memory-scopes agent))))
        (tasks (if lispm-tasks-list-function
                   (funcall lispm-tasks-list-function agent)
                 "No tasks.")))
    (string-join
     (delq nil
           (list (when memories
                   (concat "# Your long-term memory\n"
                           "Titles of what was saved in earlier sessions; `recall` reads them.\n"
                           (lispm-memory--listing memories)))
                 (unless (equal tasks "No tasks.")
                   (concat (if (lispm-agent-system agent)
                               "# Open tasks\n"
                             "# Open tasks of this project\n")
                           tasks))))
     "\n\n")))

(add-hook 'lispm-system-prompt-functions #'lispm-memory--prompt)


(provide 'lispm-memory-store)

;;; lispm-memory-store.el ends here
