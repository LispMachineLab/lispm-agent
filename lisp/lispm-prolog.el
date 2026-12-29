;;; lispm-prolog.el --- Agent Prolog query tools over Org workspaces  -*- lexical-binding: t; -*-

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

;; Connects `lispm-agent' to `lispm-kernel''s embedded Prolog engine
;; (`lispm-kernel-prolog').  Collects the active agent's Org workspace
;; (`tasks.org', `memory.org', `blackboard.org', `inbox.org'), bridges
;; optional Merkle changed files, and exposes deferred read-only tools
;; (`prolog_query' and `prolog_explain') plus an interactive command.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-core)
(require 'lispm-deftool-macros)
(require 'lispm-memory-store)
(require 'lispm-blackboard)
(require 'lispm-inbox)

(declare-function lispm-kernel-live-p "lispm-kernel" (runtime))
(declare-function lispm-kernel-feature-p "lispm-kernel" (runtime feature))
(declare-function lispm-kernel-dispatching-p "lispm-kernel" (runtime))
(declare-function lispm-kernel-dispatch "lispm-kernel" (runtime))
(declare-function lispm-kernel-exec-runtime "lispm-kernel-exec" (&optional job directory))
(declare-function lispm-kernel-prolog-query "lispm-kernel-prolog" (runtime &rest args))
(declare-function lispm-kernel-prolog-explain "lispm-kernel-prolog" (runtime &rest args))
(declare-function lispm-kernel-prolog-check "lispm-kernel-prolog" (runtime &rest args))

(defcustom lispm-prolog-enabled nil
  "When non-nil, expose embedded Prolog tools (`prolog_query', `prolog_explain')
to agents.  Disabled by default so agents incur zero extra prompt or runtime
overhead until opted in from the Control Panel or Customize."
  :type 'boolean
  :group 'lispm)

(defcustom lispm-prolog-timeout 15
  "Seconds to wait for a synchronous `lispm-kernel' Prolog query."
  :type 'number
  :group 'lispm)

(defcustom lispm-prolog-default-max-steps 100000
  "Default inference step budget for agent Prolog queries."
  :type 'integer
  :group 'lispm)

(defcustom lispm-prolog-default-max-solutions 30
  "Default solution limit for agent Prolog queries (kept compact for token budget)."
  :type 'integer
  :group 'lispm)

(defcustom lispm-prolog-max-output-chars 4096
  "Maximum characters returned to an agent from a single `prolog_query' call."
  :type 'integer
  :group 'lispm)

(defvar lispm-prolog-extra-files-functions nil
  "Hook of functions `(AGENT SCOPE)' returning extra Org file paths for Prolog.")

(defvar lispm-prolog-extra-rules-functions nil
  "Hook of functions `(AGENT SCOPE)' returning extra ISO Prolog rule strings.")

(defvar lispm-prolog-runtime-function #'lispm-prolog--default-runtime
  "Function returning a live `lispm-kernel-runtime' for optional directory, or nil.")

(defconst lispm-prolog-presets
  '(("actionable_tasks"    . "actionable_task(File, Id, Title).")
    ("dep_cycles"          . "dep_cycle(Id).")
    ("stale_notes"         . "stale_node(File, Id, Title, Path).")
    ("workspace_conflicts" . "workspace_conflict(Workspace, Agent1, Id1, Agent2, Id2).")
    ("waiting_approvals"   . "waiting_approval(TaskId, ApprovalId)."))
  "Named preset queries over the built-in LispM Prolog prelude.")

;;;; Runtime discovery

(defun lispm-prolog--default-runtime (&optional directory)
  "Return the active kernel runtime for DIRECTORY, or nil."
  (when (fboundp 'lispm-kernel-exec-runtime)
    (or (lispm-kernel-exec-runtime :prolog-query directory)
        (lispm-kernel-exec-runtime :exec directory))))

(defun lispm-prolog-runtime (&optional directory)
  "Return live `lispm-kernel-runtime' for DIRECTORY with `:prolog', or nil."
  (let ((rt (and lispm-prolog-runtime-function
                 (funcall lispm-prolog-runtime-function directory))))
    (when (and rt
               (fboundp 'lispm-kernel-live-p)
               (lispm-kernel-live-p rt)
               (fboundp 'lispm-kernel-feature-p)
               (lispm-kernel-feature-p rt :prolog))
      rt)))

(defun lispm-prolog-active-p (&optional directory)
  "Return non-nil when `lispm-kernel' Prolog is available for DIRECTORY."
  (and (lispm-prolog-runtime directory) t))

;;;; Org workspace collection

(defun lispm-prolog--agent-root (agent)
  "Return project root directory for AGENT or principal, or `default-directory'."
  (or (and (lispm-principal-p agent) (lispm-principal-root agent))
      default-directory))

(defun lispm-prolog--file-namespace (rel-path)
  "Return a short namespace prefix for REL-PATH under `lispm-directory', or nil."
  (when (string-match "\\`\\(projects\\|roles\\|characters\\)/\\([^/]+\\)/" rel-path)
    (format "%s/%s" (match-string 1 rel-path) (match-string 2 rel-path))))

(defun lispm-prolog--qualify-id-token (token prefix)
  "Qualify org ID TOKEN with PREFIX unless already qualified."
  (if (or (string-empty-p token) (string-match-p ":" token))
      token
    (concat prefix ":" token)))

(defun lispm-prolog--namespace-org-ids (text prefix)
  "Return Org TEXT with local IDs and ID references qualified by PREFIX."
  (if (or (null prefix) (string-empty-p prefix))
      text
    (let ((out text))
      ;; Qualify single-value :ID: and :APPROVAL: properties
      (setq out (replace-regexp-in-string
                 "^\\([ \t]*:\\(?:ID\\|APPROVAL\\):[ \t]+\\)\\([^ \t\r\n]+\\)"
                 (lambda (m)
                   (concat (match-string 1 m)
                           (lispm-prolog--qualify-id-token (match-string 2 m) prefix)))
                 out t t))
      ;; Qualify multi-token :DEPENDS: and :DEPENDS_ON: properties
      (setq out (replace-regexp-in-string
                 "^\\([ \t]*:\\(?:DEPENDS_ON\\|DEPENDS\\):[ \t]+\\)\\([^\r\n]+\\)"
                 (lambda (m)
                   (let* ((head (match-string 1 m))
                          (raw (string-trim (match-string 2 m)))
                          (toks (split-string raw "[, \t]+" t))
                          (qtoks (mapcar (lambda (tok)
                                           (lispm-prolog--qualify-id-token tok prefix))
                                         toks)))
                     (concat head (mapconcat #'identity qtoks " "))))
                 out t t))
      ;; Qualify [[id:TARGET]] and [[id:TARGET][DESC]] links
      (setq out (replace-regexp-in-string
                 "\\[\\[id:\\([^]\r\n]+\\)"
                 (lambda (m)
                   (concat "[[id:"
                           (lispm-prolog--qualify-id-token (match-string 1 m) prefix)))
                 out t t))
      out)))

(defun lispm-prolog--read-file-text (file)
  "Return UTF-8 text of FILE without modifying buffers."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents file))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun lispm-prolog--inbox-dir-spec (inbox-dir rel-path title root all-p)
  "Return a non-migrating Prolog file spec for partitioned INBOX-DIR.
Uses REL-PATH and TITLE, filtering to ROOT when non-nil, and namespaces
Org IDs when ALL-P is non-nil."
  (when-let* ((text (lispm-inbox-export-org-directory inbox-dir title root)))
    (let ((ns (when all-p (lispm-prolog--file-namespace rel-path))))
      (list :path rel-path
            :text (if ns (lispm-prolog--namespace-org-ids text ns) text)))))

(defun lispm-prolog--file-spec (file base-dir all-p)
  "Return a Prolog file spec for existing FILE relative to BASE-DIR.
Under ALL-P, namespace local Org IDs per project to prevent collisions."
  (let* ((abs (expand-file-name file))
         (rel (file-relative-name abs base-dir))
         (ns (when all-p (lispm-prolog--file-namespace rel))))
    (if ns
        (list :path rel
              :text (lispm-prolog--namespace-org-ids
                     (lispm-prolog--read-file-text abs) ns))
      abs)))

(defun lispm-prolog-workspace-files (agent &optional scope)
  "Collect existing Org workspace files for AGENT under SCOPE (`project' or `all').
Supports both `lispm-agent' and `lispm-principal' callers (e.g. MCP/bridge).
Return plist `(:workspace ID :root DIR :files SPECS)'."
  (let* ((all-p (eq scope 'all))
         (root (lispm-prolog--agent-root agent))
         (base-dir (if all-p
                       (expand-file-name lispm-directory)
                     (if (lispm-principal-p agent)
                         (expand-file-name (lispm-home-directory agent))
                       (expand-file-name root))))
         (seen (make-hash-table :test #'equal))
         (specs nil))
    (cl-labels ((add-file (f)
                  (when (and (stringp f) (file-exists-p f))
                    (let* ((abs (expand-file-name f))
                           (rel (file-relative-name abs base-dir)))
                      (unless (gethash rel seen)
                        (puthash rel t seen)
                        (push (lispm-prolog--file-spec abs base-dir all-p) specs)))))
                (add-inbox-dir (inbox-dir rel title filter-root)
                  (when (and (file-directory-p inbox-dir) (not (gethash rel seen)))
                    (when-let* ((spec (lispm-prolog--inbox-dir-spec
                                       inbox-dir rel title filter-root all-p)))
                      (puthash rel t seen)
                      (push spec specs)))))
      (when (lispm-principal-p agent)
        (dolist (f (list (lispm-tasks-file agent)
                         (if (lispm-agent-p agent)
                             (lispm-memory-file agent)
                           (expand-file-name "memory.org" (lispm-home-directory agent)))
                         (lispm-blackboard-file agent 'project)))
          (add-file f))
        (when root
          (let* ((inbox-dir (lispm-inbox-directory root))
                 (legacy-path (expand-file-name (lispm-inbox-file root)))
                 (rel (file-relative-name legacy-path base-dir)))
            (or (add-inbox-dir inbox-dir rel (abbreviate-file-name root) root)
                (add-file legacy-path)))))
      (when all-p
        (dolist (inbox-dir (file-expand-wildcards
                            (expand-file-name "projects/*/inbox" lispm-directory)))
          (when (file-directory-p inbox-dir)
            (let* ((proj-dir (file-name-directory (directory-file-name inbox-dir)))
                   (rel (file-relative-name (expand-file-name "inbox.org" proj-dir) base-dir)))
              (add-inbox-dir inbox-dir rel (abbreviate-file-name proj-dir) nil))))
        (dolist (pat '("projects/*/tasks.org" "projects/*/memory.org"
                       "projects/*/blackboard.org" "projects/*/inbox.org"
                       "system/tasks.org" "system/memory.org" "system/blackboard.org"
                       "roles/*/memory.org" "characters/*/tasks.org"
                       "characters/*/memory.org"))
          (dolist (f (file-expand-wildcards (expand-file-name pat lispm-directory)))
            (add-file f))))
      (dolist (fn lispm-prolog-extra-files-functions)
        (dolist (f (funcall fn agent scope))
          (add-file f))))
    (list :workspace (if all-p "lispm-all" (format "lispm-%s" (md5 base-dir)))
          :root base-dir
          :files (nreverse specs))))

(defun lispm-prolog--collect-extra-rules (agent scope rules)
  "Combine plugin rules for AGENT under SCOPE with explicit RULES."
  (let ((parts (delq nil (mapcar (lambda (fn) (funcall fn agent scope))
                                 lispm-prolog-extra-rules-functions))))
    (when (and (stringp rules) (not (string-empty-p (string-trim rules))))
      (setq parts (append parts (list rules))))
    (when parts
      (mapconcat #'identity parts "\n"))))

;;;; Synchronous RPC helpers

(defun lispm-prolog--wait (rt predicate timeout)
  "Pump kernel runtime RT until PREDICATE returns non-nil, up to TIMEOUT seconds."
  (let ((deadline (+ (float-time) (or timeout lispm-prolog-timeout))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.005)
      (when (fboundp 'lispm-kernel-dispatch)
        (lispm-kernel-dispatch rt)))
    (funcall predicate)))

(defun lispm-prolog--resolve-query (preset query)
  "Resolve PRESET or raw QUERY into an ISO Prolog query string."
  (cond
   ((and (stringp query) (not (string-empty-p (string-trim query))))
    (string-trim query))
   ((and (stringp preset) (not (string-empty-p preset)))
    (or (cdr (assoc preset lispm-prolog-presets))
        (error "Unknown Prolog preset %S; expected one of: %s"
               preset (mapconcat #'car lispm-prolog-presets ", "))))
   (t (error "Provide either `preset' or `query'"))))

(cl-defun lispm-prolog-run-query (agent &key preset query rules scope
                                        changed-files merkle
                                        max-steps max-solutions
                                        (prelude t) trace timeout)
  "Synchronously run a Prolog query for AGENT over its Org workspace.
Accepts PRESET or QUERY, optional RULES, SCOPE, CHANGED-FILES, MERKLE,
MAX-STEPS, MAX-SOLUTIONS, PRELUDE, TRACE, and TIMEOUT.  Returns plist
`(:status STATUS :summary PLIST :solutions LIST)'."
  (let* ((dir (lispm-prolog--agent-root agent))
         (rt (lispm-prolog-runtime dir)))
    (unless rt
      (error "Prolog kernel is not running (requires lispm-kernel with :prolog feature)"))
    (when (and (fboundp 'lispm-kernel-dispatching-p)
               (lispm-kernel-dispatching-p rt))
      (error "Synchronous lispm-prolog-run-query forbidden inside active kernel callback"))
    (unless (require 'lispm-kernel-prolog nil t)
      (error "Cannot load `lispm-kernel-prolog'"))
    (let* ((qstr (lispm-prolog--resolve-query preset query))
           (ws (lispm-prolog-workspace-files agent scope))
           (files (plist-get ws :files))
           (all-rules (lispm-prolog--collect-extra-rules agent scope rules))
           done status summary solutions)
      (lispm-kernel-prolog-query
       rt
       :workspace (plist-get ws :workspace)
       :files files
       :root (plist-get ws :root)
       :merkle merkle
       :changed-files changed-files
       :rules all-rules
       :query qstr
       :prelude prelude
       :max-steps (or max-steps lispm-prolog-default-max-steps)
       :max-solutions (or max-solutions lispm-prolog-default-max-solutions)
       :trace trace
       :timeout (or timeout lispm-prolog-timeout)
       :on-solution (lambda (sol) (push sol solutions))
       :on-result (lambda (kind val) (setq status kind summary val done t)))
      (unless (lispm-prolog--wait rt (lambda () done) timeout)
        (setq status 'timeout summary "Timed out waiting for prolog-query"))
      (list :status status
            :summary summary
            :solutions (nreverse solutions)
            :files-count (length files)))))

(cl-defun lispm-prolog-run-explain (agent &key preset query rules scope
                                          changed-files merkle
                                          max-steps (prelude t) timeout)
  "Synchronously run `prolog-explain' for AGENT over its Org workspace.
Accepts PRESET or QUERY, optional RULES, SCOPE, CHANGED-FILES, MERKLE,
MAX-STEPS, PRELUDE, and TIMEOUT.  Returns `(STATUS . VALUE)'."
  (let* ((dir (lispm-prolog--agent-root agent))
         (rt (lispm-prolog-runtime dir)))
    (unless rt
      (error "Prolog kernel is not running (requires lispm-kernel with :prolog feature)"))
    (when (and (fboundp 'lispm-kernel-dispatching-p)
               (lispm-kernel-dispatching-p rt))
      (error "Synchronous lispm-prolog-run-explain forbidden inside active kernel callback"))
    (unless (require 'lispm-kernel-prolog nil t)
      (error "Cannot load `lispm-kernel-prolog'"))
    (let* ((qstr (lispm-prolog--resolve-query preset query))
           (ws (lispm-prolog-workspace-files agent scope))
           (all-rules (lispm-prolog--collect-extra-rules agent scope rules))
           done status value)
      (lispm-kernel-prolog-explain
       rt
       :workspace (plist-get ws :workspace)
       :files (plist-get ws :files)
       :root (plist-get ws :root)
       :merkle merkle
       :changed-files changed-files
       :rules all-rules
       :query qstr
       :prelude prelude
       :max-steps (or max-steps lispm-prolog-default-max-steps)
       :timeout (or timeout lispm-prolog-timeout)
       :on-result (lambda (kind val)
                    (unless (eq kind 'chunk)
                      (setq status kind value val done t))))
      (if (lispm-prolog--wait rt (lambda () done) timeout)
          (cons status value)
        (cons 'timeout "Timed out waiting for prolog-explain")))))

;;;; Formatting

(defun lispm-prolog--format-bindings (bindings)
  "Format solution BINDINGS `((\"Var\" VAL) ...)' as a single line."
  (if (null bindings)
      "true"
    (mapconcat (lambda (pair) (format "%s=%S" (car pair) (cadr pair)))
               bindings ", ")))

(defun lispm-prolog--check-hint (agent query rules)
  "Run `prolog-check' for AGENT on QUERY and RULES; return hint or nil."
  (when-let* ((rt (lispm-prolog-runtime (lispm-prolog--agent-root agent)))
              ((not (and (fboundp 'lispm-kernel-dispatching-p)
                         (lispm-kernel-dispatching-p rt))))
              ((require 'lispm-kernel-prolog nil t)))
    (let (done status val)
      (lispm-kernel-prolog-check
       rt :rules rules :query query :prelude t :timeout 5
       :on-result (lambda (k v) (unless (eq k 'chunk) (setq status k val v done t))))
      (when (and (lispm-prolog--wait rt (lambda () done) 5)
                 (eq status 'success))
        (let ((msgs (append (mapcar (lambda (e) (plist-get e :message)) (plist-get val :errors))
                            (mapcar (lambda (w) (plist-get w :message)) (plist-get val :warnings)))))
          (when msgs
            (concat "\nDiagnostics:\n"
                    (mapconcat (lambda (m) (concat "- " m)) msgs "\n"))))))))

(defun lispm-prolog-format-query-result (result)
  "Format `lispm-prolog-run-query' RESULT plist into concise text for an agent."
  (let ((status (plist-get result :status))
        (summary (plist-get result :summary))
        (solutions (plist-get result :solutions)))
    (if (not (eq status 'success))
        (format "Prolog query failed (%s): %s" status summary)
      (let* ((header (format "Status: %s | Solutions: %d | Steps: %d%s"
                             (plist-get summary :status)
                             (length solutions)
                             (or (plist-get summary :steps) 0)
                             (if (plist-get summary :truncated) " (truncated)" "")))
             (body (if (null solutions)
                       (concat header "\nNo matching solutions.")
                     (concat header "\n"
                             (mapconcat (lambda (sol)
                                          (concat "- " (lispm-prolog--format-bindings
                                                        (plist-get sol :bindings))))
                                        solutions "\n")))))
        (if (and (integerp lispm-prolog-max-output-chars)
                 (> (length body) lispm-prolog-max-output-chars))
            (concat (substring body 0 lispm-prolog-max-output-chars)
                    "\n... (output truncated; narrow query or raise max_solutions)")
          body)))))

(defun lispm-prolog--format-derivation (node indent)
  "Format derivation tree NODE recursively at INDENT spaces."
  (let* ((pad (make-string indent ?\s))
         (goal (or (plist-get node :goal) "?"))
         (clause (plist-get node :clause))
         (kids (plist-get node :children))
         (line (format "%s- %s%s%s"
                       pad goal
                       (if clause (format "  <= %s" clause) "")
                       (if (plist-get node :truncated) " [truncated]" ""))))
    (if (null kids)
        line
      (concat line "\n"
              (mapconcat (lambda (k) (lispm-prolog--format-derivation k (+ indent 2)))
                         kids "\n")))))

(defun lispm-prolog-format-explain-result (res)
  "Format `lispm-prolog-run-explain' `(STATUS . VALUE)' RES into concise text."
  (let ((status (car res))
        (val (cdr res)))
    (if (not (eq status 'success))
        (format "Prolog explain failed (%s): %s" status val)
      (pcase (plist-get val :status)
        (:proved
         (concat (format "Proved (%d steps): %s\n"
                         (or (plist-get val :steps) 0)
                         (lispm-prolog--format-bindings (plist-get val :bindings)))
                 (lispm-prolog--format-derivation (plist-get val :derivation) 0)))
        (other
         (let ((failed (plist-get val :failed-goals)))
           (concat (format "Status: %s (%d steps)\n" other (or (plist-get val :steps) 0))
                   (if (null failed)
                       "No failure frontier recorded."
                     (concat "Failure frontier:\n"
                             (mapconcat (lambda (fg)
                                          (format "- [depth %d] %s (%s)"
                                                  (or (plist-get fg :depth) 0)
                                                  (plist-get fg :goal)
                                                  (plist-get fg :reason)))
                                        failed "\n"))))))))))

;;;; Agent deferred read-only tools

(defun lispm-prolog--tool-available-p (&optional agent)
  "Return non-nil when Prolog tools are enabled and active for AGENT."
  (and lispm-prolog-enabled
       (lispm-prolog-active-p (lispm-prolog--agent-root agent))))

(lispm-deftool prolog_query
    ((preset string "Named preset query over Org facts."
             :optional t
             :enum ("actionable_tasks" "dep_cycles" "stale_notes"
                    "workspace_conflicts" "waiting_approvals"))
     (query string "ISO Prolog query string (e.g. \"actionable_task(File, Id, Title).\")."
            :optional t)
     (rules string "Optional additional ISO Prolog rules for this query." :optional t)
     (scope string "Org workspace scope: current project or all LispM files."
            :optional t :enum ("project" "all"))
     (changed_files array "Optional list of changed file paths for file_changed/1."
                    :optional t :items (:type "string"))
     (max_solutions integer "Maximum number of solutions to return (default 30)."
                    :optional t))
  "Run a read-only bounded Prolog relational query over projected Org-mode facts
(`heading/5', `parent/2', `tag/2', `prop/3', `link/3', `timestamp/3', `file_changed/1').
Use for transitive task dependencies, cycle detection, stale notes after file edits,
or multi-agent workspace conflicts."
  :permission memory
  :deferred t
  :for #'lispm-prolog--tool-available-p
  :keywords '("prolog" "org query" "relational query" "dependencies"
              "dependency cycle" "stale memory" "workspace conflict")
  (let* ((cf (when changed_files (append changed_files nil)))
         (res (lispm-prolog-run-query
               lispm-current-agent
               :preset preset
               :query query
               :rules rules
               :scope (if (equal scope "all") 'all 'project)
               :changed-files cf
               :max-solutions max_solutions)))
    (unless (eq (plist-get res :status) 'success)
      (error "Prolog query failed (%s): %s"
             (plist-get res :status) (plist-get res :summary)))
    (let* ((txt (lispm-prolog-format-query-result res))
           (hint (when (and (stringp query) (null (plist-get res :solutions)))
                   (lispm-prolog--check-hint lispm-current-agent query rules))))
      (if hint (concat txt hint) txt))))

(lispm-deftool prolog_explain
    ((preset string "Named preset query to explain."
             :optional t
             :enum ("actionable_tasks" "dep_cycles" "stale_notes"
                    "workspace_conflicts" "waiting_approvals"))
     (query string "ISO Prolog query to explain (returns derivation tree or failure frontier)."
            :optional t)
     (rules string "Optional additional ISO Prolog rules." :optional t)
     (scope string "Org workspace scope: current project or all LispM files."
            :optional t :enum ("project" "all"))
     (changed_files array "Optional list of changed file paths for file_changed/1."
                    :optional t :items (:type "string")))
  "Explain why a Prolog goal over the Org workspace succeeded (derivation tree)
or failed (deepest failure frontier)."
  :permission memory
  :deferred t
  :for #'lispm-prolog--tool-available-p
  :keywords '("prolog explain" "why blocked" "derivation" "failure frontier")
  (let* ((cf (when changed_files (append changed_files nil)))
         (res (lispm-prolog-run-explain
               lispm-current-agent
               :preset preset
               :query query
               :rules rules
               :scope (if (equal scope "all") 'all 'project)
               :changed-files cf)))
    (unless (eq (car res) 'success)
      (error "Prolog explain failed (%s): %s" (car res) (cdr res)))
    (lispm-prolog-format-explain-result res)))

;;;; Interactive Emacs command

;;;###autoload
(defun lispm-prolog-query-interactive (query)
  "Run ISO Prolog QUERY over all LispM Org files and display results."
  (interactive
   (list (completing-read "Prolog query or preset: "
                          (mapcar #'car lispm-prolog-presets))))
  (let* ((is-preset (assoc query lispm-prolog-presets))
         (res (lispm-prolog-run-query
               nil
               :preset (when is-preset query)
               :query (unless is-preset query)
               :scope 'all))
         (text (lispm-prolog-format-query-result res)))
    (with-current-buffer (get-buffer-create "*LispM Prolog*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text "\n"))
      (special-mode)
      (display-buffer (current-buffer)))))

(provide 'lispm-prolog)
;;; lispm-prolog.el ends here
