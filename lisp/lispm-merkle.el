;;; lispm-merkle.el --- Internal Merkle CAS, hidden workspaces, and 3-way merge  -*- lexical-binding: t; -*-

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

;; Content-addressed Merkle tree snapshots managed entirely inside LispM's
;; own storage (`projects/<project>/merkle.git'), compatible with Git's
;; object model yet independent of the user's repository (and usable on
;; non-git directories as well).
;;
;; Performance & security properties:
;;   - Git repositories enumerate files via `git ls-files --exclude-standard'
;;     (C speed + honors `.gitignore`, keeping `.env` and build artifacts out).
;;   - Persistent per-root index files reuse Git's stat cache so incremental
;;     snapshots hash only modified files.
;;   - Turn-end snapshots run asynchronously off Emacs's main thread.
;;   - Store paths, OIDs, refs, relative paths, and symlinks are strictly
;;     validated before any Git or filesystem operation.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-util)
(require 'lispm-core)
(require 'lispm-workspace)
(require 'lispm-transcript)

(defvar lispm-save-sessions)
(defvar lispm-inhibit-triggers)
(defvar lispm-session-turn-start)

(defconst lispm-merkle-empty-tree
  "4b825dc642cb6eb9a060e54bf8d69288fbee4904"
  "SHA-1 OID of the empty Git Merkle tree.")

(defconst lispm-merkle--git-safe-args
  '("-c" "core.hooksPath=/dev/null"
    "-c" "core.fsmonitor=false"
    "-c" "core.symlinks=false"
    "-c" "core.autocrlf=false")
  "Git config overrides neutralizing hooks, fsmonitor, and symlink filters.")

(defcustom lispm-merkle-auto-snapshot t
  "Whether to auto-commit a Merkle snapshot after each turn.
When non-nil, the resulting tree OID is stored in the `:TREE:' property
of the turn's `* Assistant' heading."
  :type 'boolean
  :group 'lispm)

(defcustom lispm-merkle-keep-turns 20
  "Maximum per-session turn refs retained under `refs/merkle/<session>/'."
  :type 'integer
  :group 'lispm)

(defcustom lispm-merkle-ignored-directories
  '(".git" "node_modules" "target" ".deps" ".venv" "venv"
    "__pycache__" ".next" "dist" "build" ".cache")
  "Directory basenames excluded from non-git Merkle tree snapshots."
  :type '(repeat string)
  :group 'lispm)

(defcustom lispm-merkle-max-file-size (* 2 1024 1024)
  "Maximum regular file size in bytes included in Merkle snapshots."
  :type 'integer
  :group 'lispm)

(defcustom lispm-merkle-clone-caches t
  "Whether to CoW-clone ignored cache directories into materialized forks."
  :type 'boolean
  :group 'lispm)

(defvar lispm-merkle--busy (make-hash-table :test #'eq :weakness 'key)
  "Map from `lispm-agent' to active async snapshot count.")

;;;; Validation Predicates

(defun lispm-merkle-oid-p (oid)
  "Return non-nil if OID is a valid 40- or 64-char hex Git object id."
  (and (stringp oid)
       (string-match-p "\\`[0-9a-f]\\{40\\}\\(?:[0-9a-f]\\{24\\}\\)?\\'" oid)
       t))

(defun lispm-merkle-ref-p (ref)
  "Return non-nil if REF is a safe LispM Merkle ref name."
  (and (stringp ref)
       (string-match-p "\\`refs/merkle/[[:alnum:]_./-]+\\'" ref)
       (not (string-match-p "\\.\\." ref))
       (not (string-suffix-p "/" ref))
       t))

(defun lispm-merkle--safe-rel-path-p (rel)
  "Return non-nil if REL is a safe relative path without `..' or `.git'."
  (and (stringp rel)
       (not (string-empty-p rel))
       (not (file-name-absolute-p rel))
       (not (string-prefix-p "/" rel))
       (let ((parts (split-string rel "/" nil)))
         (cl-every (lambda (seg)
                     (and (not (string-empty-p seg))
                          (not (member seg '("." ".." ".git")))))
                   parts))))

(defun lispm-merkle--path-has-symlink-p (target-dir rel)
  "Return non-nil if any existing prefix of REL under TARGET-DIR is a symlink."
  (let ((cur (directory-file-name (expand-file-name target-dir)))
        (found nil))
    (dolist (seg (split-string rel "/" t))
      (setq cur (expand-file-name seg cur))
      (when (file-symlink-p cur)
        (setq found t)))
    found))

(defun lispm-merkle--ignored-dir-p (name)
  "Return non-nil if directory basename NAME is excluded from snapshots."
  (member name lispm-merkle-ignored-directories))

(defun lispm-merkle--path-inside-p (path parent)
  "Return non-nil if canonical PATH equals or lies inside canonical PARENT."
  (when (and (stringp path) (stringp parent)
             (file-exists-p path) (file-exists-p parent))
    (let ((cp (directory-file-name (file-truename path)))
          (cpar (directory-file-name (file-truename parent))))
      (or (equal cp cpar)
          (file-in-directory-p cp cpar)))))

(defun lispm-merkle-store-path-p (store-dir)
  "Return non-nil if STORE-DIR is a trusted `merkle.git' inside `lispm-directory'."
  (when (stringp store-dir)
    (let* ((expanded (directory-file-name (expand-file-name store-dir)))
           (projects (file-name-as-directory
                      (expand-file-name "projects" (expand-file-name lispm-directory)))))
      (and (equal (file-name-nondirectory expanded) "merkle.git")
           (not (string-match-p "\\.\\." expanded))
           (file-in-directory-p expanded projects)
           t))))

(defun lispm-merkle-busy-p (agent)
  "Return non-nil if AGENT has an asynchronous Merkle snapshot in flight."
  (> (or (gethash agent lispm-merkle--busy) 0) 0))

;;;; Store Management

(defun lispm-merkle--auto-eligible-p (agent)
  "Return non-nil if AGENT's root is safe for automatic turn-end snapshots.
Excludes system agents, the user's home directory, remote roots, and
`lispm-directory' itself (unless inside `lispm-merkle-forks-root')."
  (let ((root (and (lispm-agent-p agent) (lispm-agent-root agent))))
    (and (stringp root)
         (not (lispm-agent-system agent))
         (not (file-remote-p root))
         (file-directory-p root)
         (not (equal (directory-file-name (file-truename root))
                     (directory-file-name (file-truename (expand-file-name "~")))))
         (or (lispm-merkle--path-inside-p root (lispm-merkle-forks-root))
             (not (lispm-merkle--path-inside-p root lispm-directory))))))

(defun lispm-merkle-store-directory (root)
  "Return the private Merkle CAS store directory for project ROOT."
  (let ((origin (or (lispm-workspace-origin-for-path root) root)))
    (expand-file-name "merkle.git" (lispm-project-directory origin))))

(defun lispm-merkle-ensure-store (store-dir)
  "Ensure a bare CAS repository exists at trusted STORE-DIR; return path."
  (when (and (stringp store-dir) (executable-find "git"))
    (let ((dir (expand-file-name store-dir)))
      (unless (lispm-merkle-store-path-p dir)
        (error "Refusing untrusted Merkle store path outside lispm-directory: %s" store-dir))
      (if (file-exists-p (expand-file-name "HEAD" dir))
          dir
        (make-directory dir t)
        (ignore-errors (set-file-modes dir #o700))
        (let ((process-environment (lispm-git-environment)))
          (when (zerop (call-process "git" nil nil nil "init" "-q" "--bare" dir))
            dir))))))

(defun lispm-merkle--git (store-dir work-tree index-file &rest args)
  "Run hardened git ARGS against STORE-DIR, optional WORK-TREE and INDEX-FILE.
Return `(EXIT-CODE . OUTPUT)'."
  (let* ((dir (expand-file-name store-dir))
         (wt (and work-tree (expand-file-name work-tree)))
         (idx (and index-file (expand-file-name index-file)))
         (env (append (list (concat "GIT_DIR=" (directory-file-name dir)))
                      (and wt (list (concat "GIT_WORK_TREE=" (directory-file-name wt))))
                      (and idx (list (concat "GIT_INDEX_FILE=" idx)))
                      (lispm-git-environment)))
         (process-environment env)
         (default-directory (or wt dir)))
    (with-temp-buffer
      (let ((exit (apply #'call-process "git" nil t nil
                         (append lispm-merkle--git-safe-args args))))
        (cons exit (buffer-string))))))

(defun lispm-merkle--temp-index (store-dir)
  "Return a unique temporary index filename inside STORE-DIR."
  (expand-file-name (format "index-tmp-%s-%d" (lispm-new-id) (random 100000))
                    (expand-file-name store-dir)))

(defun lispm-merkle--persistent-index (store-dir root)
  "Return a persistent stat-cached index filename in STORE-DIR for ROOT."
  (expand-file-name (format "index-%s" (lispm-workspace-path-slug root))
                    (expand-file-name store-dir)))

(defun lispm-merkle-unpin-ref (store-dir ref)
  "Delete validated REF in trusted Merkle CAS STORE-DIR if present."
  (when (and (lispm-merkle-store-path-p store-dir)
             (lispm-merkle-ref-p ref)
             (file-exists-p (expand-file-name "HEAD" (expand-file-name store-dir))))
    (lispm-merkle--git store-dir nil nil "update-ref" "-d" ref)))

;;;; File Enumeration & Snapshotting

(defun lispm-merkle--git-ls-files (top)
  "Return `(t . PATHS)' from `git ls-files' in Git repo TOP, or nil on failure."
  (when (and (file-exists-p (expand-file-name ".git" top))
             (executable-find "git"))
    (let ((process-environment (lispm-git-environment))
          (default-directory top))
      (with-temp-buffer
        (when (zerop (apply #'call-process "git" nil t nil
                            (append lispm-merkle--git-safe-args
                                    '("ls-files" "-z" "--cached" "--others" "--exclude-standard"))))
          (cons t (split-string (buffer-string) "\0" t)))))))

(defun lispm-merkle--classify-paths (top raw-paths)
  "Classify RAW-PATHS under TOP into `(INCLUDED . EXCLUDED)'."
  (let (included excluded)
    (dolist (rel raw-paths)
      (when (lispm-merkle--safe-rel-path-p rel)
        (let* ((abs (expand-file-name rel top))
               (attrs (file-attributes abs 'integer))
               (ftype (and attrs (file-attribute-type attrs))))
          (cond
           ((null attrs) nil)
           ((stringp ftype) (push rel excluded))
           ((null ftype)
            (if (<= (or (file-attribute-size attrs) 0) lispm-merkle-max-file-size)
                (push rel included)
              (push rel excluded)))))))
    (cons (sort included #'string<) (sort excluded #'string<))))

(defun lispm-merkle--walk-non-git (top)
  "Recursively scan non-git directory TOP and return `(INCLUDED . EXCLUDED)'."
  (let ((runtime-dir (and (file-exists-p lispm-directory)
                          (directory-file-name (file-truename lispm-directory))))
        included excluded)
    (cl-labels ((walk (dir prefix)
                  (dolist (entry (directory-files dir nil nil t))
                    (unless (or (member entry '("." ".." ".git"))
                                (string-prefix-p ".#" entry))
                      (let* ((abs (expand-file-name entry dir))
                             (rel (if prefix (concat prefix "/" entry) entry))
                             (attrs (file-attributes abs 'integer))
                             (ftype (and attrs (file-attribute-type attrs))))
                        (cond
                         ((null attrs) nil)
                         ((stringp ftype) (push rel excluded))
                         ((eq ftype t)
                          (unless (or (lispm-merkle--ignored-dir-p entry)
                                      (and runtime-dir
                                           (equal (directory-file-name (file-truename abs))
                                                  runtime-dir)))
                            (walk abs rel)))
                         ((<= (or (file-attribute-size attrs) 0)
                              lispm-merkle-max-file-size)
                          (push rel included))
                         (t (push rel excluded))))))))
      (walk top nil))
    (cons (sort included #'string<) (sort excluded #'string<))))

(defun lispm-merkle--collect-files (root)
  "Scan ROOT and return `(INCLUDED . EXCLUDED)' relative path lists.
Uses `git ls-files --exclude-standard' in Git repos to honor `.gitignore'
and avoid hashing secrets or build artifacts; falls back to directory walk
for non-git directories."
  (let* ((top (file-name-as-directory (expand-file-name root)))
         (git-res (lispm-merkle--git-ls-files top)))
    (if git-res
        (lispm-merkle--classify-paths top (cdr git-res))
      (lispm-merkle--walk-non-git top))))

(defun lispm-merkle--commit-tree (store-dir tree-oid &optional message)
  "Create an unsigned commit object for validated TREE-OID in STORE-DIR."
  (when (lispm-merkle-oid-p tree-oid)
    (pcase-let ((`(,exit . ,out)
                 (lispm-merkle--git
                  store-dir nil nil
                  "-c" "commit.gpgSign=false"
                  "-c" "user.name=LispM"
                  "-c" "user.email=lispm@lispm.invalid"
                  "commit-tree" "--no-gpg-sign" tree-oid
                  "-m" (or message "merkle snapshot"))))
      (when (eql exit 0)
        (string-trim out)))))

(defun lispm-merkle--prune-turn-refs (store-dir ref-prefix)
  "Retain at most `lispm-merkle-keep-turns' newest refs under REF-PREFIX."
  (pcase-let ((`(,exit . ,out)
               (lispm-merkle--git store-dir nil nil
                                  "for-each-ref" "--sort=-refname"
                                  "--format=%(refname)" ref-prefix)))
    (when (eql exit 0)
      (dolist (old (nthcdr lispm-merkle-keep-turns (split-string out "\n" t)))
        (when (lispm-merkle-ref-p old)
          (lispm-merkle--git store-dir nil nil "update-ref" "-d" old))))))

(defun lispm-merkle--sync-index (store top index files)
  "Update persistent INDEX in STORE for TOP to match FILES using stat cache."
  (let ((env (append (list (concat "GIT_DIR=" (directory-file-name store))
                           (concat "GIT_WORK_TREE=" (directory-file-name top))
                           (concat "GIT_INDEX_FILE=" index))
                     (lispm-git-environment)))
        (wanted (make-hash-table :test #'equal))
        stale)
    (dolist (f files) (puthash f t wanted))
    (when (file-exists-p index)
      (pcase-let ((`(,exit . ,out) (lispm-merkle--git store top index "ls-files" "-z")))
        (when (eql exit 0)
          (dolist (cur (split-string out "\0" t))
            (unless (gethash cur wanted)
              (push cur stale))))))
    (let ((process-environment env)
          (default-directory top))
      (when stale
        (with-temp-buffer
          (dolist (s stale) (insert s "\0"))
          (apply #'call-process-region (point-min) (point-max) "git" nil nil nil
                 (append lispm-merkle--git-safe-args
                         '("update-index" "--force-remove" "-z" "--stdin")))))
      (with-temp-buffer
        (dolist (f files) (insert f "\0"))
        (zerop (apply #'call-process-region (point-min) (point-max) "git" nil nil nil
                      (append lispm-merkle--git-safe-args
                              '("add" "-f" "--pathspec-from-file=-" "--pathspec-file-nul"))))))))

;;; Pre: (and (file-directory-p root) (not (file-remote-p root)))
;;; Post: Returns a 40-char tree OID in STORE-DIR, or nil if git is unavailable.
(defun lispm-merkle-snapshot (root &optional store-dir ref)
  "Snapshot directory ROOT into Merkle CAS STORE-DIR and return the tree OID.
Reuses a persistent stat-cached index in STORE-DIR so unchanged files are
not re-hashed.  When REF is non-nil, pin a commit object under REF."
  (when (and (stringp root) (not (file-remote-p root)) (file-directory-p root))
    (when (and ref (not (lispm-merkle-ref-p ref)))
      (error "Invalid Merkle ref: %s" ref))
    (when-let* ((store (lispm-merkle-ensure-store (or store-dir (lispm-merkle-store-directory root)))))
      (let* ((top (file-name-as-directory (expand-file-name root)))
             (files (car (lispm-merkle--collect-files top)))
             (index (lispm-merkle--persistent-index store top))
             tree-oid)
        (if (null files)
            (setq tree-oid lispm-merkle-empty-tree)
          (when (lispm-merkle--sync-index store top index files)
            (pcase-let ((`(,exit . ,out) (lispm-merkle--git store top index "write-tree")))
              (when (eql exit 0)
                (setq tree-oid (string-trim out))))))
        (when (and (lispm-merkle-oid-p tree-oid) ref)
          (when-let* ((commit (lispm-merkle--commit-tree store tree-oid "merkle snapshot")))
            (lispm-merkle--git store nil nil "update-ref" ref commit)))
        tree-oid))))

;;;; Asynchronous Turn-End Snapshots

(defconst lispm-merkle--async-script
  "set -e
GIT_SAFE='-c core.hooksPath=/dev/null -c core.fsmonitor=false -c core.symlinks=false -c core.autocrlf=false'
if [ -d .git ] || [ -f .git ]; then
  git $GIT_SAFE ls-files -z --cached --others --exclude-standard |
    xargs -0 sh -c 'for p in \"$@\"; do
      case \"$p\" in .git|.git/*|*/.git|*/.git/*|*..* ) continue ;; esac
      if [ -f \"$p\" ] && [ ! -L \"$p\" ]; then
        sz=$(wc -c < \"$p\" 2>/dev/null || echo 999999999)
        if [ \"$sz\" -le \"$LISPM_MAX_BYTES\" ]; then printf \"%s\\0\" \"$p\"; fi
      fi
    done' sh > \"$LISPM_LIST\"
else
  find . \\( -name .git -o -name node_modules -o -name target -o -name .deps -o -name .venv -o -name venv -o -name __pycache__ -o -name .next -o -name dist -o -name build -o -name .cache \\) -prune -o -type f -size -\"$LISPM_LIMIT\"c -print0 |
    sed -z 's|^\\./||' > \"$LISPM_LIST\" 2>/dev/null ||
  python3 -c 'import os,sys; lim=int(sys.argv[1]); ign=set(sys.argv[2].split(\":\")); rt=os.path.realpath(sys.argv[3]) if sys.argv[3] else \"\"; out=[]
for dp,dns,fns in os.walk(\".\"):
  dns[:]=[d for d in dns if d not in ign and (not rt or os.path.realpath(os.path.join(dp,d))!=rt)]
  for f in fns:
    if f == \".git\" or f.startswith(\".#\"): continue
    p=os.path.join(dp,f); rel=p[2:] if p.startswith(\"./\") else p
    if not os.path.islink(p) and os.path.isfile(p) and os.path.getsize(p)<=lim: out.append(rel)
sys.stdout.buffer.write((\"\\0\".join(sorted(out))+(\"\\0\" if out else \"\")).encode())' \"$LISPM_MAX_BYTES\" \"$LISPM_IGN\" \"$LISPM_RT\" > \"$LISPM_LIST\"
fi
if [ ! -s \"$LISPM_LIST\" ]; then
  echo 4b825dc642cb6eb9a060e54bf8d69288fbee4904
  exit 0
fi
git $GIT_SAFE add -u >/dev/null 2>&1 || true
git $GIT_SAFE add -f --pathspec-from-file=\"$LISPM_LIST\" --pathspec-file-nul >/dev/null
tree=$(git $GIT_SAFE write-tree)
if [ -n \"$LISPM_SAME\" ] && [ \"$tree\" = \"$LISPM_SAME\" ]; then
  echo \"$tree\"
  exit 0
fi
commit=$(git $GIT_SAFE -c commit.gpgSign=false -c user.name=LispM -c user.email=lispm@lispm.invalid commit-tree --no-gpg-sign \"$tree\" -m 'merkle snapshot')
git $GIT_SAFE update-ref \"$LISPM_REF\" \"$commit\"
git $GIT_SAFE for-each-ref --sort=-refname --format='%(refname)' \"$LISPM_REFS\" |
  tail -n +$((LISPM_KEEP + 1)) | while read -r r; do git $GIT_SAFE update-ref -d \"$r\"; done
echo \"$tree\""
  "Asynchronous shell pipeline taking a stat-cached Merkle snapshot.")

(defun lispm-merkle-snapshot-async (root store-dir ref same callback)
  "Take a stat-cached Merkle snapshot of ROOT in STORE-DIR asynchronously.
Pins under REF unless the tree matches SAME, prunes old refs, and calls
CALLBACK with the resulting tree OID or nil."
  (let* ((store (lispm-merkle-ensure-store store-dir))
         (top (file-name-as-directory (expand-file-name root)))
         (index (lispm-merkle--persistent-index store top))
         (list-file (expand-file-name (format "list-%s-%d" (lispm-new-id) (random 100000)) store))
         (env (append (list (concat "GIT_DIR=" (directory-file-name store))
                            (concat "GIT_WORK_TREE=" (directory-file-name top))
                            (concat "GIT_INDEX_FILE=" index)
                            (concat "LISPM_LIST=" list-file)
                            (concat "LISPM_MAX_BYTES=" (number-to-string lispm-merkle-max-file-size))
                            (concat "LISPM_LIMIT=" (number-to-string (1+ lispm-merkle-max-file-size)))
                            (concat "LISPM_IGN=" (string-join lispm-merkle-ignored-directories ":"))
                            (concat "LISPM_RT=" (if (file-exists-p lispm-directory)
                                                    (directory-file-name (file-truename lispm-directory))
                                                  ""))
                            (concat "LISPM_SAME=" (or same ""))
                            (concat "LISPM_REF=" ref)
                            (concat "LISPM_REFS=" (file-name-directory ref))
                            (concat "LISPM_KEEP=" (number-to-string lispm-merkle-keep-turns)))
                      (lispm-git-environment)))
         (process-environment env)
         (default-directory top)
         (buf (generate-new-buffer " *lispm-merkle*")))
    (make-process
     :name "lispm-merkle-snapshot" :buffer buf :noquery t
     :connection-type 'pipe
     :command (list "sh" "-c" lispm-merkle--async-script)
     :sentinel
     (lambda (proc _event)
       (unless (process-live-p proc)
         (with-demoted-errors "LispM: merkle async snapshot: %S"
           (let* ((ok (zerop (process-exit-status proc)))
                  (out (when (buffer-live-p buf)
                         (string-trim (with-current-buffer buf (buffer-string))))))
             (when (buffer-live-p buf) (kill-buffer buf))
             (when (file-exists-p list-file) (ignore-errors (delete-file list-file)))
             (funcall callback (and ok (lispm-merkle-oid-p out) out)))))))))

;;;; Org Transcript Integration

(defun lispm-merkle-tree-at (buffer &optional pos)
  "Return the most recent validated `:TREE:' OID at or before POS in BUFFER.
POS is an inclusive buffer position inside the desired prefix."
  (with-current-buffer buffer
    (save-excursion
      (save-restriction
        (widen)
        (let* ((target (or pos (point)))
               (sections (lispm-transcript-sections))
               (last-tree nil))
          (dolist (s sections)
            (when (<= (plist-get s :start) target)
              (when-let* ((tree (cdr (assoc "TREE" (lispm-transcript-properties
                                                    (plist-get s :body)
                                                    (plist-get s :end)))))
                          ((lispm-merkle-oid-p tree)))
                (setq last-tree tree))))
          last-tree)))))

(defun lispm-merkle--record-on-current-assistant (buffer min-pos tree-oid)
  "Record `:TREE: TREE-OID' on the finishing turn's `* Assistant' in BUFFER.
Only matches an `* Assistant' heading at or after MIN-POS."
  (when (and (buffer-live-p buffer) (lispm-merkle-oid-p tree-oid))
    (with-current-buffer buffer
      (save-excursion
        (save-restriction
          (widen)
          (let ((last-asst (car (last (seq-filter
                                       (lambda (s)
                                         (and (eq (plist-get s :kind) 'assistant)
                                              (>= (plist-get s :start) (or min-pos (point-min)))))
                                       (lispm-transcript-sections))))))
            (when last-asst
              (let ((inhibit-read-only t)
                    (pos (plist-get last-asst :start)))
                (goto-char pos)
                (forward-line 1)
                (if (looking-at "[ \t]*:PROPERTIES:[ \t]*$")
                    (lispm-transcript-set-property pos "TREE" tree-oid)
                  (insert ":PROPERTIES:\n:TREE: " tree-oid "\n:END:\n")))
              (when (and (bound-and-true-p lispm-save-sessions)
                         (buffer-file-name buffer))
                (let ((inhibit-message t)
                      (lispm-inhibit-triggers t)
                      (select-safe-coding-system-function nil)
                      (coding-system-for-write (or coding-system-for-write 'utf-8-unix)))
                  (save-buffer))))))))))

(defun lispm-merkle-record-turn (agent &optional _reply)
  "Auto-commit a Merkle snapshot of AGENT's root asynchronously at turn end.
Records `:TREE:' on the finishing turn's `* Assistant' heading."
  (when (and lispm-merkle-auto-snapshot
             (lispm-merkle--auto-eligible-p agent)
             (buffer-live-p (lispm-agent-buffer agent)))
    (with-demoted-errors "LispM: merkle snapshot: %S"
      (let* ((root (lispm-agent-root agent))
             (buf (lispm-agent-buffer agent))
             (kw (with-current-buffer buf (lispm-transcript-keywords)))
             (raw-store (cdr (assoc "merkle_store" kw)))
             (store (if (and raw-store (lispm-merkle-store-path-p raw-store))
                        (expand-file-name raw-store)
                      (lispm-merkle-store-directory root)))
             (turn-marker (with-current-buffer buf
                            (and (boundp 'lispm-session-turn-start)
                                 (consp lispm-session-turn-start)
                                 (cdr lispm-session-turn-start))))
             (min-pos (if (and (markerp turn-marker) (marker-position turn-marker))
                          (marker-position turn-marker)
                        (point-min)))
             (prev-tree (lispm-merkle-tree-at buf (with-current-buffer buf (point-max))))
             (ref (format "refs/merkle/%s/%s"
                          (lispm-agent-id agent)
                          (format-time-string "%Y%m%dT%H%M%S.%3N"))))
        (puthash agent (1+ (or (gethash agent lispm-merkle--busy) 0)) lispm-merkle--busy)
        (condition-case err
            (lispm-merkle-snapshot-async
             root store ref prev-tree
             (lambda (tree-oid)
               (let ((rem (max 0 (1- (or (gethash agent lispm-merkle--busy) 1)))))
                 (if (zerop rem)
                     (remhash agent lispm-merkle--busy)
                   (puthash agent rem lispm-merkle--busy)))
               (when tree-oid
                 (lispm-merkle--record-on-current-assistant buf min-pos tree-oid))))
          (error
           (remhash agent lispm-merkle--busy)
           (signal (car err) (cdr err))))))))

(add-hook 'lispm-turn-end-functions #'lispm-merkle-record-turn)

;;;; Hidden Materialized Workspaces

(defun lispm-merkle-forks-root ()
  "Return the root directory holding hidden materialized fork workspaces."
  (file-name-as-directory (expand-file-name "forks" lispm-workspace-directory)))

(defun lispm-merkle-workspace-path (fork-id)
  "Return the hidden materialized workspace path for FORK-ID."
  (file-name-as-directory (expand-file-name fork-id (lispm-merkle-forks-root))))

(defun lispm-merkle--clone-cache-dir (src dst)
  "CoW-clone ignored cache directory SRC to DST when supported.
Never creates a writable symlink back to SRC."
  (cond
   ((eq system-type 'darwin)
    (call-process "cp" nil nil nil "-c" "-R"
                  (directory-file-name src)
                  (directory-file-name dst)))
   ((eq system-type 'gnu/linux)
    (call-process "cp" nil nil nil "-a" "--reflink=always"
                  (directory-file-name src)
                  (directory-file-name dst)))))

(defun lispm-merkle-materialize (store-dir tree-oid target-dir &optional origin-dir)
  "Materialize validated TREE-OID from STORE-DIR into hidden TARGET-DIR.
Creates TARGET-DIR with `0700' permissions.  When ORIGIN-DIR and
`lispm-merkle-clone-caches' are non-nil, CoW-clone ignored cache
directories (excluding `.git') from ORIGIN-DIR into TARGET-DIR."
  (unless (lispm-merkle-oid-p tree-oid)
    (error "Invalid Merkle tree OID: %s" tree-oid))
  (let* ((store (or (lispm-merkle-ensure-store store-dir)
                    (error "Cannot open Merkle store %s" store-dir)))
         (forks-root (lispm-merkle-forks-root))
         (target (file-name-as-directory (expand-file-name target-dir)))
         (index (lispm-merkle--temp-index store)))
    (make-directory forks-root t)
    (ignore-errors (set-file-modes forks-root #o700))
    (make-directory target t)
    (ignore-errors (set-file-modes target #o700))
    (unwind-protect
        (unless (equal tree-oid lispm-merkle-empty-tree)
          (pcase-let ((`(,exit . ,out) (lispm-merkle--git store target index "read-tree" tree-oid)))
            (unless (eql exit 0)
              (error "Merkle read-tree %s failed: %s" tree-oid (string-trim out))))
          (pcase-let ((`(,exit . ,out) (lispm-merkle--git store target index "checkout-index" "-a" "-f")))
            (unless (eql exit 0)
              (error "Merkle checkout-index failed: %s" (string-trim out)))))
      (when (file-exists-p index)
        (ignore-errors (delete-file index))))
    (when (and lispm-merkle-clone-caches (stringp origin-dir) (file-directory-p origin-dir))
      (dolist (name lispm-merkle-ignored-directories)
        (unless (equal name ".git")
          (let ((src (expand-file-name name origin-dir))
                (dst (expand-file-name name target)))
            (when (and (file-directory-p src) (not (file-symlink-p src))
                       (not (file-exists-p dst)))
              (lispm-merkle--clone-cache-dir src dst))))))
    target))

(defun lispm-merkle-remove-workspace (target-dir)
  "Delete hidden fork workspace TARGET-DIR under `lispm-merkle-forks-root'."
  (when (and (stringp target-dir) (file-directory-p target-dir))
    (let ((forks-root (file-truename (lispm-merkle-forks-root)))
          (canon (file-truename target-dir)))
      (unless (and (file-in-directory-p canon forks-root)
                   (not (equal (directory-file-name canon) (directory-file-name forks-root))))
        (error "Refusing to remove directory outside Merkle forks root: %s" target-dir))
      (delete-directory canon t)
      t)))

;;;; Diff & 3-Way Merge Back

(defun lispm-merkle-diff (store-dir tree-a tree-b)
  "Return unified diff string between validated TREE-A and TREE-B in STORE-DIR."
  (unless (and (lispm-merkle-store-path-p store-dir)
               (lispm-merkle-oid-p tree-a)
               (lispm-merkle-oid-p tree-b))
    (error "Invalid Merkle diff arguments"))
  (pcase-let ((`(,exit . ,out)
               (lispm-merkle--git store-dir nil nil "diff" tree-a tree-b)))
    (if (eql exit 0) out "")))

(defun lispm-merkle--tree-paths (store-dir tree-oid)
  "Return hash table mapping relative path -> blob OID for TREE-OID."
  (let ((table (make-hash-table :test #'equal)))
    (when (and (lispm-merkle-oid-p tree-oid)
               (not (equal tree-oid lispm-merkle-empty-tree)))
      (pcase-let ((`(,exit . ,out)
                   (lispm-merkle--git store-dir nil nil "ls-tree" "-r" "-z" tree-oid)))
        (when (eql exit 0)
          (dolist (entry (split-string out "\0" t))
            (when (string-match "^[0-9]+ blob \\([0-9a-f]+\\)\t\\(.+\\)$" entry)
              (puthash (match-string 2 entry) (match-string 1 entry) table))))))
    table))

(defun lispm-merkle--batch-blob-hashes (target-dir rel-paths)
  "Hash existing regular files in REL-PATHS under TARGET-DIR in one Git call.
Returns a hash table mapping relative path -> blob OID."
  (let ((table (make-hash-table :test #'equal))
        existing)
    (dolist (rel rel-paths)
      (let ((abs (expand-file-name rel target-dir)))
        (when (and (file-regular-p abs) (not (file-symlink-p abs)))
          (push rel existing))))
    (setq existing (nreverse existing))
    (when existing
      (let ((process-environment (lispm-git-environment))
            (default-directory target-dir))
        (with-temp-buffer
          (dolist (rel existing) (insert rel "\n"))
          (when (zerop (apply #'call-process-region
                              (point-min) (point-max) "git" t t nil
                              (append lispm-merkle--git-safe-args
                                      '("hash-object" "--stdin-paths"))))
            (let ((hashes (split-string (buffer-string) "\n" t)))
              (cl-mapc (lambda (rel h) (puthash rel h table)) existing hashes))))))
    table))

(defun lispm-merkle--parse-name-status-z (output)
  "Parse NUL-delimited `git diff-tree -r -z --name-status' OUTPUT.
Return `(TO-WRITE . TO-DELETE)' lists of relative paths."
  (let ((tokens (split-string output "\0" t))
        to-write to-delete)
    (while tokens
      (let ((status (pop tokens))
            (path (pop tokens)))
        (when path
          (if (string-prefix-p "D" status)
              (push path to-delete)
            (push path to-write)))))
    (cons (nreverse to-write) (nreverse to-delete))))

(defun lispm-merkle--revalidate-origin (store-dir from-tree target-dir paths)
  "Return list of PATHS in TARGET-DIR whose disk state drifted from FROM-TREE.
Also rejects unsafe paths and symlink escapes."
  (let ((expected (lispm-merkle--tree-paths store-dir from-tree))
        (actual (lispm-merkle--batch-blob-hashes target-dir paths))
        drifted)
    (dolist (rel paths)
      (unless (and (lispm-merkle--safe-rel-path-p rel)
                   (not (lispm-merkle--path-has-symlink-p target-dir rel)))
        (error "Unsafe or symlinked merge target path: %s" rel))
      (let ((want (gethash rel expected))
            (abs (expand-file-name rel target-dir)))
        (cond
         ((null want)
          (when (file-exists-p abs)
            (push rel drifted)))
         (t
          (unless (equal (gethash rel actual) want)
            (push rel drifted))))))
    (nreverse drifted)))

(defun lispm-merkle--refresh-buffers (origin-dir paths)
  "Revert unmodified live Emacs buffers visiting PATHS under ORIGIN-DIR."
  (dolist (rel paths)
    (let* ((abs (expand-file-name rel origin-dir))
           (buf (find-buffer-visiting abs)))
      (when (and buf (not (buffer-modified-p buf)))
        (if (file-exists-p abs)
            (with-current-buffer buf
              (ignore-errors (revert-buffer t t t)))
          (ignore-errors (kill-buffer buf)))))))

(defun lispm-merkle--apply-tree-delta (store-dir from-tree to-tree target-dir)
  "Apply only the delta from FROM-TREE to TO-TREE onto TARGET-DIR.
Validates every path against `.git`/symlink escapes and revalidates disk
state against FROM-TREE in one batch before writing."
  (pcase-let ((`(,exit . ,out)
               (lispm-merkle--git store-dir nil nil
                                  "diff-tree" "-r" "-z" "--name-status"
                                  from-tree to-tree)))
    (unless (eql exit 0)
      (error "Merkle diff-tree failed: %s" (string-trim out)))
    (pcase-let* ((`(,to-write . ,to-delete) (lispm-merkle--parse-name-status-z out))
                 (all-paths (append to-write to-delete))
                 (drifted (lispm-merkle--revalidate-origin
                           store-dir from-tree target-dir all-paths)))
      (if drifted
          (list :status 'conflict :conflicts drifted
                :message "Origin files changed concurrently during merge")
        (dolist (rel to-delete)
          (let ((abs (expand-file-name rel target-dir)))
            (when (and (file-exists-p abs) (not (file-symlink-p abs)))
              (delete-file abs))))
        (when to-write
          (let ((index (lispm-merkle--temp-index store-dir)))
            (unwind-protect
                (progn
                  (pcase-let ((`(,re . ,ro)
                               (lispm-merkle--git store-dir target-dir index "read-tree" to-tree)))
                    (unless (eql re 0)
                      (error "Merkle read-tree %s failed: %s" to-tree (string-trim ro))))
                  (pcase-let ((`(,ce . ,co)
                               (apply #'lispm-merkle--git store-dir target-dir index
                                      "checkout-index" "-f" "--" to-write)))
                    (unless (eql ce 0)
                      (error "Merkle checkout-index failed: %s" (string-trim co)))))
              (when (file-exists-p index)
                (ignore-errors (delete-file index))))))
        (lispm-merkle--refresh-buffers target-dir all-paths)
        (list :status 'merged :written to-write :deleted to-delete)))))

(defun lispm-merkle--parse-conflicts (output)
  "Extract conflicting file paths from `git merge-tree --write-tree' OUTPUT."
  (let (conflicts)
    (dolist (line (split-string output "\n" t))
      (cond
       ((string-match "^[0-9]+ [0-9a-f]+ [123]\t\\(.+\\)$" line)
        (cl-pushnew (match-string 1 line) conflicts :test #'equal))
       ((string-match "^CONFLICT ([^)]+): .* in \\(.+\\)$" line)
        (cl-pushnew (string-trim (match-string 1 line)) conflicts :test #'equal))))
    (nreverse conflicts)))

(defun lispm-merkle-merge-back (store-dir base-tree fork-dir origin-dir)
  "3-way merge FORK-DIR into ORIGIN-DIR via BASE-TREE in trusted STORE-DIR.
Returns a plist with `:status' one of `no-changes', `merged', `conflict', or
`error'."
  (unless (and (lispm-merkle-store-path-p store-dir)
               (lispm-merkle-oid-p base-tree))
    (error "Invalid Merkle store or base tree OID"))
  (let* ((store (expand-file-name store-dir))
         (fork-scan (lispm-merkle--collect-files fork-dir))
         (fork-excluded (cdr fork-scan))
         (base-paths (lispm-merkle--tree-paths store base-tree))
         (dropped-excluded (seq-filter (lambda (p) (gethash p base-paths)) fork-excluded)))
    (if dropped-excluded
        (list :status 'error
              :excluded dropped-excluded
              :message (format "Fork files exceed snapshot limits or became symlinks: %s"
                               (string-join dropped-excluded ", ")))
      (let* ((fork-tree (lispm-merkle-snapshot fork-dir store))
             (current-tree (lispm-merkle-snapshot origin-dir store)))
        (cond
         ((or (null fork-tree) (null current-tree))
          (list :status 'error :message "Failed to snapshot fork or origin directory"))
         ((equal fork-tree base-tree)
          (list :status 'no-changes :base base-tree :fork fork-tree :current current-tree))
         (t
          (let ((base-c (lispm-merkle--commit-tree store base-tree "base"))
                (cur-c (lispm-merkle--commit-tree store current-tree "current"))
                (fork-c (lispm-merkle--commit-tree store fork-tree "fork")))
            (pcase-let ((`(,exit . ,out)
                         (lispm-merkle--git store nil nil
                                            "merge-tree" "--write-tree"
                                            (concat "--merge-base=" base-c)
                                            cur-c fork-c)))
              (cond
               ((eql exit 0)
                (condition-case err
                    (let* ((merged-tree (car (split-string out "\n" t)))
                           (applied (lispm-merkle--apply-tree-delta
                                     store current-tree merged-tree origin-dir)))
                      (if (eq (plist-get applied :status) 'conflict)
                          (append (list :base base-tree :fork fork-tree :current current-tree)
                                  applied)
                        (list :status 'merged
                              :base base-tree :fork fork-tree
                              :current current-tree :merged merged-tree
                              :written (plist-get applied :written)
                              :deleted (plist-get applied :deleted))))
                  (error (list :status 'error :message (error-message-string err)))))
               ((eql exit 1)
                (list :status 'conflict
                      :base base-tree :fork fork-tree :current current-tree
                      :conflicts (lispm-merkle--parse-conflicts out)
                      :output out))
               (t
                (list :status 'error :output out)))))))))))

(defun lispm-merkle-gc (store-dir)
  "Run `git gc --auto --quiet' in trusted Merkle CAS STORE-DIR."
  (when (and (lispm-merkle-store-path-p store-dir)
             (file-exists-p (expand-file-name "HEAD" (expand-file-name store-dir))))
    (car (lispm-merkle--git store-dir nil nil "gc" "--auto" "--quiet"))))

(provide 'lispm-merkle)
;;; lispm-merkle.el ends here
