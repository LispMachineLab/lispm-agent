;;; lispm-session-fork.el --- Session forking, diffing, and Merkle merge  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Forking agent sessions at arbitrary transcript points (optionally into
;; isolated workspaces), diffing forks, and 3-way Merkle DAG merges.

;;; Code:

(require 'cl-lib)
(require 'diff-mode)
(require 'org)
(require 'seq)
(require 'subr-x)
(require 'lispm-i18n)
(require 'lispm-core)
(require 'lispm-workspace)
(require 'lispm-transcript)
(require 'lispm-journal)
(require 'lispm-merkle)
(require 'lispm-merkle-dag)
(require 'lispm-session-display)
(require 'lispm-session)

(defun lispm-session-fork-file (source-buffer &optional pos isolate)
  "Write a forked session file from SOURCE-BUFFER at POS and return its path.
Copies the transcript verbatim from the first top-level heading through
the end of the top-level section containing POS (default: point in
SOURCE-BUFFER), preserving role, root, scope, and ceiling while assigning
a fresh session id and agent name and recording `#+lispm_parent:'.
When ISOLATE is non-nil, fail closed if the Merkle workspace cannot be
materialized; otherwise materialize the `:TREE:' snapshot at POS into a
hidden workspace and record `#+lispm_merkle_*' keywords in the header."
  (with-current-buffer source-buffer
    (let* ((keywords (lispm-transcript-keywords))
           (role-name (cdr (assoc "role" keywords)))
           (agent-name (or (cdr (assoc "agent" keywords)) role-name))
           (prefix (and (or role-name agent-name) (lispm-transcript-prefix-at pos))))
      (unless (and role-name prefix)
        (user-error "%s" (lispm-tr "Not in an agent session (or its agent is not defined)")))
      (let* ((root (file-name-as-directory
                    (expand-file-name (or (cdr (assoc "root" keywords)) default-directory))))
             (origin-root (file-name-as-directory
                           (expand-file-name (or (cdr (assoc "merkle_origin" keywords)) root))))
             (dir (lispm-sessions-directory origin-root))
             (source-id (cdr (assoc "id" keywords)))
             (source-parent (cdr (assoc "parent" keywords)))
             (source-file (buffer-file-name source-buffer))
             (source-title (cdr (assoc "title" keywords)))
             (ceiling (cdr (assoc "ceiling" keywords)))
             (backend-kw (cdr (assoc "backend" keywords)))
             (model-kw (cdr (assoc "model" keywords)))
             (effort-kw (cdr (assoc "effort" keywords)))
             (system-kw (cdr (assoc "system" keywords)))
             (character-kw (cdr (assoc "character" keywords)))
             (new-id (lispm-new-id))
             (new-name (symbol-name (lispm-free-name agent-name)))
             (file (expand-file-name (concat new-id ".org") dir))
             (n 1)
             (merkle-store nil)
             (merkle-base nil)
             (merkle-base-commit nil)
             (merkle-base-ref nil)
             (fork-root root)
             (body (plist-get prefix :text))
             (sep (if (or (string-empty-p body) (string-suffix-p "\n" body)) "" "\n"))
             (iso-note "")
             (tail (if (eq (plist-get prefix :last-kind) 'user)
                       ""
                     (lispm-transcript-heading 'user)))
             (coding-system-for-write 'utf-8))
        (when isolate
          (when (or (file-remote-p root) (not (file-directory-p root)))
            (user-error "Cannot isolate fork for remote or missing directory: %s" root))
          (let ((raw-store (cdr (assoc "merkle_store" keywords))))
            (setq merkle-store
                  (if (and raw-store (lispm-merkle-store-path-p raw-store))
                      (expand-file-name raw-store)
                    (lispm-merkle-store-directory origin-root))))
          (setq merkle-base-ref (format "refs/merkle/forks/%s" new-id))
          (let* ((inclusive-end (max (plist-get prefix :start)
                                     (1- (plist-get prefix :end))))
                 (hist-tree (lispm-merkle-tree-at source-buffer inclusive-end))
                 (hist-commit (lispm-merkle-dag-commit-at source-buffer inclusive-end))
                 (src-head-ref (and source-id (ignore-errors (lispm-merkle-dag-head-ref source-id))))
                 (new-head-ref (lispm-merkle-dag-head-ref new-id)))
            (if hist-tree
                (setq merkle-base hist-tree)
              (setq merkle-base (lispm-merkle-snapshot root merkle-store)))
            (unless merkle-base
              (user-error "Cannot create Merkle snapshot for isolated fork"))
            (setq merkle-base-commit
                  (cond
                   ((and hist-commit
                         (equal (lispm-merkle-dag-commit-tree merkle-store hist-commit)
                                merkle-base))
                    hist-commit)
                   (t
                    (let ((c (lispm-merkle-dag-commit
                              merkle-store merkle-base nil nil
                              (format "merkle base (%s)" (or source-id "root")))))
                      (when (and src-head-ref
                                 (not (lispm-merkle-dag-resolve-ref merkle-store src-head-ref)))
                        (lispm-merkle-git merkle-store nil nil "update-ref" src-head-ref c))
                      c))))
            (lispm-merkle-git merkle-store nil nil "update-ref" merkle-base-ref merkle-base-commit)
            (lispm-merkle-git merkle-store nil nil "update-ref" new-head-ref merkle-base-commit))
          (setq fork-root (lispm-merkle-materialize
                           merkle-store merkle-base
                           (lispm-merkle-workspace-path new-id)
                           root))
          (setq iso-note
                (lispm-transcript-section
                 (lispm-transcript-title 'from-lispm)
                 (format (concat "This session was forked into an isolated workspace at %s. "
                                 "Relative paths resolve inside this workspace; operate on files "
                                 "under %s instead of %s.")
                         (expand-file-name fork-root)
                         (expand-file-name fork-root)
                         (expand-file-name origin-root))))
          ;; Keep an editable `* User` heading after the isolation notice.
          (when (string-match "\\* User[ \t]*\n?[ \t\n]*\\'" body)
            (setq body (substring body 0 (match-beginning 0))
                  sep (if (or (string-empty-p body) (string-suffix-p "\n" body)) "" "\n")))
          (setq tail (lispm-transcript-heading 'user)))
        (while (file-exists-p file)
          (setq file (expand-file-name (format "%s-%d.org" new-id (cl-incf n)) dir)))
        (write-region
         (concat (lispm-transcript-header
                  (format "%s %s" new-name (format-time-string "%Y-%m-%d %H:%M"))
                  `(("agent" . ,new-name)
                    ("id" . ,new-id)
                    ("role" . ,role-name)
                    ("root" . ,(abbreviate-file-name fork-root))
                    ,@(and source-parent `(("parent" . ,source-parent)))
                    ,@(and source-id `(("forked_from_id" . ,source-id)))
                    ,@(and source-file `(("forked_from" . ,(format "[[file:%s]]" source-file))))
                    ,@(and system-kw `(("system" . ,system-kw)))
                    ,@(and character-kw `(("character" . ,character-kw)))
                    ,@(and merkle-base `(("merkle_base" . ,merkle-base)
                                         ,@(and merkle-base-commit
                                                `(("merkle_base_commit" . ,merkle-base-commit)))
                                         ("merkle_origin" . ,(abbreviate-file-name origin-root))
                                         ("merkle_store" . ,(abbreviate-file-name merkle-store))
                                         ,@(and merkle-base-ref
                                                `(("merkle_base_ref" . ,merkle-base-ref)))))
                    ,@(and ceiling `(("ceiling" . ,ceiling)))
                    ,@(and backend-kw `(("backend" . ,backend-kw)))
                    ,@(and model-kw `(("model" . ,model-kw)))
                    ,@(and effort-kw `(("effort" . ,effort-kw)))
                    ,@(and source-title `(("title" . ,(lispm-oneline source-title 200))))))
                 body sep iso-note tail)
         nil file nil 'silent)
        file))))

(defun lispm-session-fork-at-point (&optional pos isolate)
  "Fork the current org session buffer at POS (default: point).
Writes a new session file holding the verbatim prefix through the
top-level section at POS and resumes it as a new agent; return the agent.
When ISOLATE is non-nil, materialize a hidden Merkle workspace for the fork."
  (lispm-resume-file (lispm-session-fork-file (current-buffer) pos isolate)))

(defun lispm-session--fork-merkle-info (agent)
  "Return validated plist `(:store :base :base-commit :origin :root :base-ref)'."
  (when-let* ((buf (lispm-agent-buffer agent))
              ((buffer-live-p buf))
              (kw (with-current-buffer buf (lispm-transcript-keywords)))
              (base (cdr (assoc "merkle_base" kw)))
              ((lispm-merkle-oid-p base))
              (origin (cdr (assoc "merkle_origin" kw)))
              (store (cdr (assoc "merkle_store" kw)))
              ((lispm-merkle-store-path-p store)))
    (let ((base-ref (cdr (assoc "merkle_base_ref" kw)))
          (base-commit (cdr (assoc "merkle_base_commit" kw))))
      (list :store (expand-file-name store)
            :base base
            :base-commit (and base-commit (lispm-merkle-oid-p base-commit) base-commit)
            :base-ref (and base-ref (lispm-merkle-ref-p base-ref) base-ref)
            :origin (file-name-as-directory (expand-file-name origin))
            :root (file-name-as-directory (expand-file-name (lispm-agent-root agent)))))))

(defun lispm-session--agent-dag-head (agent store)
  "Return the latest Commit DAG OID for AGENT in STORE, or nil."
  (let* ((id (and agent (lispm-agent-id agent)))
         (ref (and id (ignore-errors (lispm-merkle-dag-head-ref id))))
         (buf (and agent (lispm-agent-buffer agent))))
    (or (and ref (lispm-merkle-dag-resolve-ref store ref))
        (and (buffer-live-p buf)
             (lispm-merkle-dag-commit-at buf (with-current-buffer buf (point-max))))
        (when-let* ((info (and agent (lispm-session--fork-merkle-info agent))))
          (plist-get info :base-commit)))))

(defun lispm-session--record-merge-node (target-agent source-agent res)
  "Insert an Org `* Merge' DAG node into TARGET-AGENT's transcript for RES."
  (when-let* ((tbuf (and target-agent (lispm-agent-buffer target-agent)))
              ((buffer-live-p tbuf))
              (commit (plist-get res :commit))
              (tree (plist-get res :tree)))
    (let* ((parents (plist-get res :parents))
           (sbuf (and source-agent (lispm-agent-buffer source-agent)))
           (sfile (and (buffer-live-p sbuf) (buffer-file-name sbuf)))
           (sname (symbol-name (lispm-agent-name source-agent)))
           (sid (lispm-agent-id source-agent))
           (link (if sfile (format "[[file:%s][%s]]" sfile sname) sname))
           (summary (format "Merged %s (%d written, %d deleted)."
                            link
                            (length (plist-get res :written))
                            (length (plist-get res :deleted)))))
      (with-current-buffer tbuf
        (save-excursion
          (save-restriction
            (widen)
            (let* ((inhibit-read-only t)
                   (sections (lispm-transcript-sections))
                   (last-sec (car (last sections)))
                   (insert-pos (if (and last-sec
                                        (eq (plist-get last-sec :kind) 'user)
                                        (string-blank-p (buffer-substring-no-properties
                                                         (plist-get last-sec :body)
                                                         (plist-get last-sec :end))))
                                   (plist-get last-sec :start)
                                 (point-max)))
                   (heading-pos nil))
              (goto-char insert-pos)
              (unless (or (bobp) (eq (char-before) ?\n))
                (insert "\n"))
              (setq heading-pos (point))
              (insert "* Merge\n" summary "\n")
              (lispm-transcript-set-property heading-pos "COMMIT" commit)
              (lispm-transcript-set-property heading-pos "TREE" tree)
              (when parents
                (lispm-transcript-set-property heading-pos "PARENTS" (string-join parents " ")))
              (when sid
                (lispm-transcript-set-property heading-pos "MERGED_FROM" sid)))))
        (lispm-session-refresh-merkle-badges)
        (when (and (bound-and-true-p lispm-save-sessions)
                   (buffer-file-name tbuf)
                   (not (text-property-not-all (point-min) (point-max) 'lispm-live nil)))
          (let ((inhibit-message t)
                (lispm-inhibit-triggers t))
            (save-buffer)))))))

(defun lispm-session-fork-diff (agent)
  "Return unified diff of isolated fork AGENT against its Merkle base tree."
  (let ((info (or (lispm-session--fork-merkle-info agent)
                  (user-error "%s" (lispm-tr "Not in an agent session (or its agent is not defined)")))))
    (let* ((store (plist-get info :store))
           (base (plist-get info :base))
           (cur (lispm-merkle-snapshot (plist-get info :root) store)))
      (if cur (lispm-merkle-diff store base cur) ""))))

(defun lispm-session-fork-merge (agent &optional keep-workspace target-agent write-conflicts)
  "Merge isolated fork AGENT into TARGET-AGENT (default: origin directory).
Uses full Commit DAG ORT merging (`lispm-merkle-dag-merge') when commits
are present so parallel branches, nested forks, repeated syncs, and
criss-cross merges resolve via true DAG LCAs.  When WRITE-CONFLICTS is
non-nil, materializes conflict markers into the target directory.
On a clean merge back to origin, removes the hidden workspace unless
KEEP-WORKSPACE is non-nil or TARGET-AGENT is another live branch."
  (when (or (lispm-agent-busy-p agent) (lispm-agent-suspended agent))
    (user-error "%s" (lispm-tr "%s is busy" (lispm-agent-name agent))))
  (when (and target-agent
             (or (lispm-agent-busy-p target-agent) (lispm-agent-suspended target-agent)))
    (user-error "%s" (lispm-tr "%s is busy" (lispm-agent-name target-agent))))
  (let* ((info (or (lispm-session--fork-merkle-info agent)
                   (when target-agent
                     (let* ((tinfo (lispm-session--fork-merkle-info target-agent))
                            (root (file-name-as-directory (expand-file-name (lispm-agent-root agent)))))
                       (when tinfo
                         (list :store (plist-get tinfo :store)
                               :base (plist-get tinfo :base)
                               :base-commit (plist-get tinfo :base-commit)
                               :origin (plist-get tinfo :origin)
                               :root root))))
                   (user-error "%s" (lispm-tr "Not in an agent session (or its agent is not defined)"))))
         (source-root (plist-get info :root))
         (origin (plist-get info :origin))
         (target-dir (if target-agent
                         (file-name-as-directory (expand-file-name (lispm-agent-root target-agent)))
                       origin))
         (store (plist-get info :store))
         (fork-ws-p (and (file-directory-p source-root)
                         (file-directory-p (lispm-merkle-forks-root))
                         (file-in-directory-p (file-truename source-root)
                                              (file-truename (lispm-merkle-forks-root)))))
         (dirty (seq-filter #'buffer-modified-p (lispm-workspace-buffers source-root))))
    (unless (or fork-ws-p target-agent)
      (user-error "Fork %s is not rooted in an active Merkle workspace" (lispm-agent-name agent)))
    (when dirty
      (user-error "Unsaved buffers in fork workspace: %s"
                  (mapconcat #'buffer-name dirty ", ")))
    (let* ((resolved-target (or target-agent
                                (cl-find-if
                                 (lambda (a)
                                   (and (not (eq a agent))
                                        (equal (file-name-as-directory
                                                (expand-file-name (lispm-agent-root a)))
                                               target-dir)))
                                 (lispm-agents))))
           (src-ref (ignore-errors (lispm-merkle-dag-head-ref (lispm-agent-id agent))))
           (tgt-ref (if resolved-target
                        (ignore-errors (lispm-merkle-dag-head-ref (lispm-agent-id resolved-target)))
                      "refs/merkle/heads/origin"))
           (src-parent (lispm-session--agent-dag-head agent store))
           (tgt-parent (or (and resolved-target (lispm-session--agent-dag-head resolved-target store))
                           (lispm-merkle-dag-resolve-ref store tgt-ref)
                           (plist-get info :base-commit)))
           (res (if (and src-parent tgt-parent)
                    (lispm-merkle-dag-merge store source-root target-dir
                                            src-parent tgt-parent
                                            src-ref tgt-ref write-conflicts)
                  (lispm-merkle-merge-back store (plist-get info :base) source-root target-dir))))
      (when (eq (plist-get res :status) 'merged)
        (when resolved-target
          (lispm-session--record-merge-node resolved-target agent res))
        (when (and fork-ws-p (not keep-workspace) (not target-agent))
          (dolist (buf (lispm-workspace-buffers source-root))
            (unless (buffer-modified-p buf)
              (ignore-errors (kill-buffer buf))))
          (when-let* ((base-ref (plist-get info :base-ref)))
            (lispm-merkle-unpin-ref store base-ref))
          (lispm-merkle-dag-release-session store (lispm-agent-id agent) t)
          (ignore-errors (lispm-merkle-remove-workspace source-root))
          (setf (lispm-agent-root agent) origin)
          (when (buffer-live-p (lispm-agent-buffer agent))
            (with-current-buffer (lispm-agent-buffer agent)
              (setq default-directory origin)
              (lispm-session-set-keyword "root" (abbreviate-file-name origin))
              (dolist (kw '("merkle_base" "merkle_base_commit" "merkle_origin"
                            "merkle_store" "merkle_base_ref"))
                (lispm-session-delete-keyword kw))))
          (lispm-save-session agent)
          (lispm-merkle-gc store)))
      res)))

(defun lispm-session-context-menu (menu click)
  "Add fork-at-point commands to the Org transcript context MENU at CLICK."
  (when (bound-and-true-p lispm-session-mode)
    (let* ((pos (or (and (consp click) (posn-point (event-start click))) (point)))
           (buf (current-buffer))
           (show (lambda (fork)
                   (pop-to-buffer
                    (or (and (fboundp 'lispm-agent-display-buffer)
                             (funcall #'lispm-agent-display-buffer fork))
                        (lispm-agent-buffer fork))))))
      (when (integerp pos)
        (define-key-after menu [lispm-session-fork-sep] '(menu-item "--"))
        (define-key-after menu [lispm-session-fork-here]
          `(menu-item ,(lispm-tr "Fork from here")
                      ,(lambda () (interactive)
                         (funcall show (with-current-buffer buf
                                         (lispm-session-fork-at-point pos nil))))))
        (define-key-after menu [lispm-session-fork-here-isolated]
          `(menu-item ,(lispm-tr "Fork from here (isolated)")
                      ,(lambda () (interactive)
                         (funcall show (with-current-buffer buf
                                         (lispm-session-fork-at-point pos t)))))))))
  menu)

(setq lispm-session-context-menu-function #'lispm-session-context-menu)

(provide 'lispm-session-fork)
;;; lispm-session-fork.el ends here
