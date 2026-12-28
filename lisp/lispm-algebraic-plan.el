;;; lispm-algebraic-plan.el --- Algebraic Plan & Sandbox bridge for lispm-agent -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;;
;;; Bridges `lispm-agent' with `lispm-kernel' Algebraic Plan IR and Algebraic
;;; Sandbox through a single shared execution and policy layer:
;;;
;;;   1. Sandbox derivation (`lispm-algebraic-plan-sandbox-policy'):
;;;      Derives an Algebraic Sandbox policy from existing `lispm-sandbox'
;;;      settings (`lispm-sandbox-level', `lispm-sandbox-rules') with zero
;;;      duplicate UI configuration.
;;;
;;;   2. Path A — Implicit batch auto-lifting (`lispm-algebraic-plan-try-lift-batch'):
;;;      When `Experimental: Algebraic Plan IR' (`:experimental-plan') is active
;;;      in `lispm-kernel' and an agent turn has 2+ unblocked read/list/search
;;;      calls ready to launch, lifts them into a single `(:par ...)' plan for
;;;      parallel SBCL waves, compile-time deduplication, and stamp caching.
;;;
;;;   3. Path B — Explicit `run_plan' tool:
;;;      Lets an agent submit a multi-step typed S-expression plan directly
;;;      (in `:read-only' or `:staged' zero-disk-write mode) under the same
;;;      Algebraic Sandbox policy.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-core)
(require 'lispm-documents)
(require 'lispm-sandbox)
(require 'lispm-deftool-macros)
(require 'lispm-tool-core)
(require 'lispm-tool-builtins)
(require 'lispm-merkle-continuation)

(defvar lispm-current-call)
(declare-function lispm-kernel-live-p "lispm-kernel" (runtime))
(declare-function lispm-kernel-feature-p "lispm-kernel" (runtime feature))
(declare-function lispm-kernel-exec-runtime "lispm-kernel-exec" (&optional job directory))
(declare-function lispm-kernel-exec-owner-id "lispm-kernel-exec" (owner))
(declare-function lispm-algebraic-sandbox "lispm-kernel-plan" (&rest args))
(declare-function lispm-kernel-plan-run "lispm-kernel-plan" (runtime plan &rest args))
(declare-function lispm-kernel-plan-export "lispm-kernel-plan" (runtime handle &rest args))
(declare-function lispm-kernel-plan-resume "lispm-kernel-plan" (runtime &rest args))
(declare-function lispm-kernel-plan-abort "lispm-kernel-plan" (runtime handle &rest args))

;;;; Runtime Discovery & Feature Gating

(defvar lispm-algebraic-plan-runtime-function nil
  "Optional test hook returning a live `lispm-kernel' runtime for DIRECTORY.")

(defvar lispm-algebraic-plan-runner-function nil
  "Optional test hook overriding `lispm-kernel-plan-run'.
Called as (FN RUNTIME PLAN &key ROOT USE-CACHE THREADS SANDBOX ON-RESULT OWNER).")

(defcustom lispm-algebraic-plan-auto-lift t
  "When non-nil and `lispm-kernel' advertises `:experimental-plan', lift
batches of 2+ unblocked read/list/search tool calls into a parallel plan."
  :type 'boolean
  :group 'lispm)

(defcustom lispm-algebraic-plan-threads 8
  "Worker thread ceiling passed to `lispm-kernel-plan-run' (clamped to 1..32)."
  :type 'integer
  :group 'lispm)

(defun lispm-algebraic-plan-runtime-supports-p (runtime)
  "Return non-nil when live RUNTIME advertises `:experimental-plan'."
  (and runtime
       (fboundp 'lispm-kernel-live-p)
       (lispm-kernel-live-p runtime)
       (fboundp 'lispm-kernel-feature-p)
       (lispm-kernel-feature-p runtime :experimental-plan)))

(defun lispm-algebraic-plan-continuations-supported-p (runtime)
  "Return non-nil when live RUNTIME advertises `:plan-continuations-v1'."
  (and (lispm-algebraic-plan-runtime-supports-p runtime)
       (lispm-kernel-feature-p runtime :plan-continuations-v1)))

(defun lispm-algebraic-plan-runtime (&optional directory)
  "Return live `lispm-kernel' runtime for DIRECTORY if `:experimental-plan' is on."
  (let ((rt (cond
             ((functionp lispm-algebraic-plan-runtime-function)
              (funcall lispm-algebraic-plan-runtime-function directory))
             ((and (require 'lispm-kernel-plan nil t)
                   (fboundp 'lispm-kernel-exec-runtime))
              (lispm-kernel-exec-runtime :plan-run directory))
             (t nil))))
    (when (and rt
               (or (and (functionp lispm-algebraic-plan-runtime-function)
                        (not (fboundp 'lispm-kernel-feature-p)))
                   (lispm-algebraic-plan-runtime-supports-p rt)))
      rt)))

(defun lispm-algebraic-plan-available-p (&optional directory)
  "Return non-nil when Algebraic Plan IR is active for DIRECTORY."
  (and (lispm-algebraic-plan-runtime directory) t))

;;;; Single-Config Sandbox Derivation (from `lispm-sandbox')

(defun lispm-algebraic-plan--concrete-path-p (entry)
  "Return non-nil when ENTRY is a concrete path string without glob wildcards."
  (and (stringp entry)
       (not (string-empty-p entry))
       (not (string-match-p "[*?\\[]" entry))))

(defun lispm-algebraic-plan--expand-rule-paths (entries root)
  "Expand concrete path strings in ENTRIES relative to ROOT."
  (let ((out '()))
    (dolist (entry entries)
      (when (lispm-algebraic-plan--concrete-path-p entry)
        (let ((expanded (directory-file-name (expand-file-name entry root))))
          (cl-pushnew expanded out :test #'equal))))
    (nreverse out)))

(defun lispm-algebraic-plan--path-covers-p (parent child)
  "Return non-nil when directory PARENT equals or is an ancestor of CHILD."
  (or (string= parent child)
      (string-prefix-p (file-name-as-directory parent) child)))

(defun lispm-algebraic-plan-sandbox-policy (root &optional preset)
  "Derive an Algebraic Sandbox plist for ROOT from existing `lispm-sandbox' config.
PRESET defaults to `:read-only' (may also be `:staged').  Reads
`lispm-sandbox-level' and `lispm-sandbox-rules' without introducing duplicate
UI configuration.  When `:allowed-roots' restricts access (e.g. `high' level
denying `~' while allowing the project root), deny entries that are ancestors
of an allowed root are omitted so the allowed exception stays readable."
  (let* ((eff-root (directory-file-name (expand-file-name (or root default-directory "."))))
         (eff-preset (or preset :read-only))
         (rules (and (fboundp 'lispm-sandbox-rules) (lispm-sandbox-rules)))
         (deny-read (and rules (plist-get rules :deny-read)))
         (allow-read (and rules (plist-get rules :allow-read)))
         (raw-denies (lispm-algebraic-plan--expand-rule-paths deny-read eff-root))
         (allowed-roots
          (cond
           (allow-read
            (let ((roots (lispm-algebraic-plan--expand-rule-paths allow-read eff-root)))
              (cl-pushnew eff-root roots :test #'equal)
              roots))
           ((eq lispm-sandbox-level 'high)
            (list eff-root))
           ((eq eff-preset :staged)
            (list eff-root))
           (t nil)))
         ;; In `high' sandbox, `:deny-read' contains `~' while `:allow-read'
         ;; carves out the project inside `~'.  Because `:allowed-roots'
         ;; already confines all access to those roots, drop any deny entry
         ;; that is an ancestor of an allowed root (preserving narrower denies
         ;; inside the root, e.g. `.git' or secrets).
         (deny-paths
          (if allowed-roots
              (cl-remove-if
               (lambda (d)
                 (cl-some (lambda (r) (lispm-algebraic-plan--path-covers-p d r))
                          allowed-roots))
               raw-denies)
            raw-denies))
         (allow-effects (if (eq eff-preset :interactive)
                            '(:read-fs :llm :human)
                          '(:read-fs)))
         (stage-writes (memq eff-preset '(:staged :interactive)))
         (plist (list :allow-effects allow-effects
                      :stage-writes (and stage-writes t)
                      :world-policy :deny)))
    (when deny-paths
      (setq plist (append plist (list :deny-paths deny-paths))))
    (when allowed-roots
      (setq plist (append plist (list :allowed-roots allowed-roots))))
    plist))

;;;; Shared Kernel Execution Helper

(defun lispm-algebraic-plan--owner-id (owner)
  "Convert agent OWNER into an integer kernel owner ID, or nil."
  (cond
   ((integerp owner) owner)
   ((and owner (fboundp 'lispm-kernel-exec-owner-id))
    (lispm-kernel-exec-owner-id owner))
   (t nil)))

(defun lispm-algebraic-plan--invoke (runtime plan root sandbox owner on-result)
  "Run PLAN on RUNTIME with ROOT, SANDBOX, OWNER, and deliver result to ON-RESULT."
  (let ((threads (max 1 (min 32 (if (integerp lispm-algebraic-plan-threads)
                                    lispm-algebraic-plan-threads
                                  8))))
        (owner-id (lispm-algebraic-plan--owner-id owner)))
    (if (functionp lispm-algebraic-plan-runner-function)
        (funcall lispm-algebraic-plan-runner-function
                 runtime plan
                 :root root
                 :use-cache t
                 :threads threads
                 :sandbox sandbox
                 :owner owner-id
                 :on-result on-result)
      (require 'lispm-kernel-plan)
      (lispm-kernel-plan-run runtime plan
                             :root root
                             :use-cache t
                             :threads threads
                             :sandbox sandbox
                             :owner owner-id
                             :on-result on-result))))

;;;; Path A: Implicit Auto-Lifting of Multi-Tool Batches

(defun lispm-algebraic-plan--unsaved-visiting-buffer-p (file)
  "Return non-nil when FILE is currently visited by a modified Emacs buffer."
  (let ((buf (find-buffer-visiting file)))
    (and buf (buffer-modified-p buf))))

(defun lispm-algebraic-plan--any-unsaved-under-p (dir)
  "Return non-nil if any modified Emacs file buffer lives under DIR."
  (let ((prefix (file-name-as-directory (expand-file-name dir))))
    (cl-some (lambda (buf)
               (and (buffer-modified-p buf)
                    (buffer-file-name buf)
                    (string-prefix-p prefix (expand-file-name (buffer-file-name buf)))))
             (buffer-list))))

(defun lispm-algebraic-plan--git-project-p (dir)
  "Return non-nil when DIR lies inside a git worktree (honoring `.gitignore')."
  (and (stringp dir)
       (locate-dominating-file dir ".git")
       t))

(defun lispm-algebraic-plan--lift-call-spec (agent id call)
  "Return a lift spec plist for AGENT's pending CALL (with ID), or nil."
  (let* ((name (plist-get call :name))
         (tool (or (plist-get call :tool) (lispm-get-tool name)))
         (input (plist-get call :input))
         (root (lispm-principal-root agent))
         (default-directory root)
         (lispm-current-agent agent)
         (parsed-args (and tool
                           (member name '("read_file" "list_directory" "search_files"))
                           (condition-case nil
                               (lispm-tools-arguments tool input)
                             (error :invalid)))))
    (when (and tool (listp parsed-args) (not (eq parsed-args :invalid)))
      (pcase name
        ("read_file"
         (pcase-let* ((`(,raw-path ,offset ,limit) parsed-args)
                      (file (and (stringp raw-path) (lispm-tools-file raw-path)))
                      (eff-offset (or offset (and (stringp raw-path)
                                                  (cdr (lispm-tools-reference raw-path)))
                                      1))
                      (eff-limit (or limit 2000))
                      (kind (and file
                                 (not (file-directory-p file))
                                 (not (file-remote-p file))
                                 (lispm-document-kind file))))
           (when (and file
                      (not (file-remote-p file))
                      (eq kind 'text)
                      (file-readable-p file)
                      (integerp eff-offset) (> eff-offset 0)
                      (integerp eff-limit) (> eff-limit 0)
                      (not (lispm-algebraic-plan--unsaved-visiting-buffer-p file)))
             (list :id id :name name :tool tool :input input :op :read-file
                   :form (list :perform :read-file :id id :path file
                               :offset eff-offset :limit eff-limit)
                   :meta (list :file file :offset eff-offset :limit eff-limit)))))
        ("list_directory"
         (pcase-let* ((`(,raw-path) parsed-args)
                      (dir (lispm-tools-file (or raw-path "."))))
           (when (and dir
                      (not (file-remote-p dir))
                      (file-directory-p dir))
             (list :id id :name name :tool tool :input input :op :list-dir
                   :form (list :perform :list-dir :id id :path (directory-file-name dir))
                   :meta (list :dir (file-name-as-directory dir))))))
        ("search_files"
         (pcase-let* ((`(,pattern ,raw-path ,glob ,ignore-case) parsed-args)
                      (target (lispm-tools-file (or raw-path ".")))
                      (is-dir (and target (file-directory-p target)))
                      (case-fold (or ignore-case (string-prefix-p "(?i)" pattern)))
                      (clean-pat (string-remove-prefix "(?i)" pattern)))
           ;; Only lift single-file searches or non-git directories so `.gitignore'
           ;; project filtering in `search_files' is always preserved.
           (when (and target
                      (not (file-remote-p target))
                      (file-exists-p target)
                      (or (not is-dir) (not (lispm-algebraic-plan--git-project-p target)))
                      (not (lispm-algebraic-plan--any-unsaved-under-p
                            (if is-dir target (file-name-directory target)))))
             (let* ((wire-path (if is-dir (file-name-as-directory target) target))
                    (form (list :perform :search-files :id id
                                :path wire-path :pattern clean-pat)))
               (when (and (stringp glob) (not (string-empty-p glob)))
                 (setq form (append form (list :glob glob))))
               (when case-fold
                 (setq form (append form (list :case-fold t))))
               (list :id id :name name :tool tool :input input :op :search-files
                     :form form
                     :meta (list :target target :root root))))))
        (_ nil)))))

(defun lispm-algebraic-plan--number-lines-from (text start-line)
  "Prefix each line of TEXT with 1-based line numbers starting at START-LINE."
  (if (string-empty-p text)
      ""
    (let* ((lines (split-string text "\n"))
           (n start-line)
           (out '()))
      (dolist (line lines)
        (push (format "%6d\t%s" n line) out)
        (setq n (1+ n)))
      (mapconcat #'identity (nreverse out) "\n"))))

(defun lispm-algebraic-plan--format-read-result (spec value)
  "Format kernel `:read-file' VALUE according to SPEC.
Does not record a bounded kernel slice as a full-file CAS revision."
  (let* ((meta (plist-get spec :meta))
         (offset (or (plist-get meta :offset) 1))
         (text (if (stringp value) value (format "%s" value))))
    (lispm-algebraic-plan--number-lines-from text offset)))

(defun lispm-algebraic-plan--format-list-dir-result (spec value)
  "Format kernel `:list-dir' VALUE matching `list_directory' tool output."
  (let* ((dir (plist-get (plist-get spec :meta) :dir))
         (entries (if (listp value) value '()))
         (shown (seq-take entries 500)))
    (concat (abbreviate-file-name dir) "\n"
            (mapconcat (lambda (entry)
                         (let ((name (if (stringp entry) entry (format "%s" entry))))
                           (if (and (not (string-suffix-p "/" name))
                                    (file-directory-p (expand-file-name name dir)))
                               (concat name "/")
                             name)))
                       shown "\n")
            (if (> (length entries) 500)
                (format "\n[... %d more]" (- (length entries) 500))
              ""))))

(defun lispm-algebraic-plan--format-search-result (spec value)
  "Format grouped kernel `:search-files' VALUE matching `search_files' output.
Handles `(:file PATH :matches ...)' and `(:file PATH :large t)' entries."
  (let* ((root (file-name-as-directory (expand-file-name (plist-get (plist-get spec :meta) :root))))
         (items (if (listp value) value '()))
         (max-matches (if (boundp 'lispm-search-max-matches) lispm-search-max-matches 200))
         (lines '())
         (count 0)
         (truncated nil)
         (large-files 0))
    (dolist (item items)
      (cond
       ((plist-get item :large)
        (setq large-files (1+ large-files)))
       ((plist-get item :matches)
        (let* ((file (or (plist-get item :file) ""))
               (rel (if (string-prefix-p root file)
                        (substring file (length root))
                      file)))
          (dolist (pair (plist-get item :matches))
            (if (>= count max-matches)
                (setq truncated t)
              (push (format "%s:%d:%s" rel (car pair) (cadr pair)) lines)
              (setq count (1+ count))))))))
    (let ((body (if (null lines)
                    "No matches."
                  (mapconcat #'identity (nreverse lines) "\n")))
          (notes '()))
      (when truncated
        (push (format "[truncated at %d matches]" max-matches) notes))
      (when (> large-files 0)
        (push (format "[skipped %d large file%s]" large-files (if (= large-files 1) "" "s"))
              notes))
      (if notes
          (concat body "\n" (mapconcat #'identity (nreverse notes) " "))
        body))))

(defun lispm-algebraic-plan--clamp-output (text)
  "Apply standard `lispm-tool-output-limit' truncation to TEXT."
  (let ((s (if (stringp text) text (format "%s" text))))
    (lispm-truncate (if (string-empty-p s) "(no output)" s)
                    lispm-tool-output-limit)))

(defun lispm-algebraic-plan--emit-lifecycle (agent spec text errorp)
  "Emit standard `start' and `finish' `lispm-tool-call-functions' hooks for SPEC."
  (let ((tool (plist-get spec :tool))
        (input (plist-get spec :input))
        (lispm-current-call (plist-get spec :id)))
    (when tool
      (run-hook-with-args 'lispm-tool-call-functions agent 'start tool input nil nil)
      (run-hook-with-args 'lispm-tool-call-functions agent 'finish tool input text errorp))))

(defun lispm-algebraic-plan--result-by-id (results id)
  "Look up result entry for call ID in kernel plan RESULTS list."
  (cl-find-if (lambda (entry) (equal (plist-get entry :id) id)) results))

(defun lispm-algebraic-plan-try-lift-batch (agent entries start-fn finish-fn fallback-fn)
  "Attempt to lift liftable calls in ENTRIES for AGENT into one parallel plan.
ENTRIES is a list of `(ID . CALL)' pairs already confirmed unblocked.
Returns the list of lifted call IDs (empty if fewer than 2 calls qualify or
`:experimental-plan' is not active).  Calls START-FN with the list of lifted
IDs before invoking the kernel, FINISH-FN as `(ID TEXT ERRORP)' for each
completed lifted call, or FALLBACK-FN as `(ID)' on transport/submit fallback."
  (let ((rt (and lispm-algebraic-plan-auto-lift
                 (lispm-algebraic-plan-runtime (lispm-principal-root agent)))))
    (when rt
      (let ((specs '()))
        (dolist (entry entries)
          (when-let* ((spec (lispm-algebraic-plan--lift-call-spec agent (car entry) (cdr entry))))
            (push spec specs)))
        (setq specs (nreverse specs))
        (when (>= (length specs) 2)
          (let* ((root (lispm-principal-root agent))
                 (plan (cons :par (mapcar (lambda (s) (plist-get s :form)) specs)))
                 (sandbox (lispm-algebraic-plan-sandbox-policy root :read-only))
                 (lifted-ids (mapcar (lambda (s) (plist-get s :id)) specs)))
            (when (functionp start-fn)
              (funcall start-fn lifted-ids))
            (condition-case nil
                (lispm-algebraic-plan--invoke
                 rt plan root sandbox (lispm-principal-id agent)
                 (lambda (status payload)
                   (cond
                    ((eq status 'success)
                     (let ((results (plist-get payload :results)))
                       (dolist (spec specs)
                         (let* ((id (plist-get spec :id))
                                (entry (lispm-algebraic-plan--result-by-id results id)))
                           (if (null entry)
                               (funcall fallback-fn id)
                             (let* ((val (plist-get entry :value))
                                    (raw-text
                                     (pcase (plist-get spec :op)
                                       (:read-file
                                        (lispm-algebraic-plan--format-read-result spec val))
                                       (:list-dir
                                        (lispm-algebraic-plan--format-list-dir-result spec val))
                                       (:search-files
                                        (lispm-algebraic-plan--format-search-result spec val))
                                       (_ (format "%S" val))))
                                    (text (lispm-algebraic-plan--clamp-output raw-text)))
                               (lispm-algebraic-plan--emit-lifecycle agent spec text nil)
                               (funcall finish-fn id text nil)))))))
                    ((and (stringp payload)
                          (string-match-p "Algebraic sandbox error" payload))
                     (let ((msg (lispm-algebraic-plan--clamp-output payload)))
                       (dolist (spec specs)
                         (lispm-algebraic-plan--emit-lifecycle agent spec msg t)
                         (funcall finish-fn (plist-get spec :id) msg t))))
                    (t
                     (dolist (id lifted-ids)
                       (funcall fallback-fn id))))))
              (error
               (dolist (id lifted-ids)
                 (funcall fallback-fn id))))
            lifted-ids))))))

;;;; Path B: Explicit `run_plan' Tool

(defun lispm-algebraic-plan--parse-sexp (plan-string)
  "Safely parse PLAN-STRING as a single Lisp S-expression form."
  (unless (and (stringp plan-string) (not (string-empty-p (string-trim plan-string))))
    (error "Plan must be a non-empty S-expression string"))
  (let* ((trimmed (string-trim plan-string))
         (parsed (read-from-string trimmed))
         (form (car parsed))
         (pos (cdr parsed)))
    (unless (= pos (length trimmed))
      (error "Unexpected trailing tokens in plan at offset %d" pos))
    (unless (consp form)
      (error "Plan must be a parenthesized S-expression form"))
    form))

;;;; Outer Algebraic Effect Handler Loop (for :llm / :human suspensions)

(defvar lispm-algebraic-plan-resume-function nil
  "Optional test hook overriding `lispm-kernel-plan-resume'.
Called as (FN RUNTIME &key HANDLE SNAPSHOT RESOLUTIONS ROOT ON-RESULT OWNER).")

(defun lispm-algebraic-plan--resume (runtime &rest args)
  "Invoke `lispm-kernel-plan-resume' or test hook on RUNTIME with ARGS."
  (if (functionp lispm-algebraic-plan-resume-function)
      (apply lispm-algebraic-plan-resume-function runtime args)
    (require 'lispm-kernel-plan)
    (apply #'lispm-kernel-plan-resume runtime args)))

(defvar lispm-algebraic-plan-export-function nil
  "Optional test hook overriding `lispm-kernel-plan-export'.
Called as (FN RUNTIME HANDLE &key OWNER ON-RESULT).")

(defun lispm-algebraic-plan--export (runtime handle &rest args)
  "Invoke `lispm-kernel-plan-export' or test hook on RUNTIME for HANDLE with ARGS."
  (if (functionp lispm-algebraic-plan-export-function)
      (apply lispm-algebraic-plan-export-function runtime handle args)
    (require 'lispm-kernel-plan)
    (apply #'lispm-kernel-plan-export runtime handle args)))

(defvar lispm-algebraic-plan-abort-function nil
  "Optional test hook overriding `lispm-kernel-plan-abort'.")

(defun lispm-algebraic-plan--abort (runtime handle &optional owner-id)
  "Best-effort abort of resident continuation HANDLE on RUNTIME for OWNER-ID."
  (when (and runtime (stringp handle))
    (ignore-errors
      (if (functionp lispm-algebraic-plan-abort-function)
          (funcall lispm-algebraic-plan-abort-function runtime handle :owner (or owner-id 0))
        (require 'lispm-kernel-plan)
        (lispm-kernel-plan-abort runtime handle :owner (or owner-id 0))))))

(defun lispm-algebraic-plan--release-persisted (root session-id cont-id &optional expected-oid)
  "Best-effort async release of CONT-ID under ROOT for SESSION-ID.
When EXPECTED-OID is non-nil, release only if the ref still matches it."
  (when (and (stringp session-id) (stringp cont-id))
    (ignore-errors
      (lispm-merkle-continuation-release-async
       root session-id cont-id #'ignore expected-oid))))

(defun lispm-algebraic-plan--persist-suspension
    (runtime root session-id handle payload owner-id still-active-p on-stored)
  "Export durable HANDLE from RUNTIME and store PAYLOAD under ROOT for SESSION-ID.
Uses OWNER-ID for the kernel export RPC.  Skips persistence if STILL-ACTIVE-P
returns nil when export completes; else calls ON-STORED with `(CONT-ID OID)'."
  (when (and (stringp session-id)
             (stringp handle)
             (plist-get (plist-get payload :replay-policy) :durable))
    (ignore-errors
      (lispm-algebraic-plan--export
       runtime handle
       :owner owner-id
       :on-result
       (lambda (status snapshot)
         (when (and (eq status 'success)
                    (consp snapshot)
                    (funcall still-active-p))
           (let ((record (list :snapshot snapshot
                               :handle handle
                               :workflow-id (plist-get payload :workflow-id)
                               :requests (plist-get payload :requests))))
             (lispm-merkle-continuation-store-async
              root session-id handle record
              (lambda (st oid)
                (when (and (eq st 'success) (stringp oid) (functionp on-stored))
                  (funcall on-stored handle oid)))))))))))

(cl-defun lispm-algebraic-plan--load-and-resume-durable
    (runtime &key root session-id cont-id sandbox consistency owner-id
             resolutions done-p on-loaded dispatch-fn handle-response-fn finish-fn)
  "Load durable CONT-ID under ROOT for SESSION-ID and resume on RUNTIME.
Forwards SANDBOX, CONSISTENCY, OWNER-ID, and optional RESOLUTIONS to
`lispm-algebraic-plan--resume'.  Checks DONE-P before acting, invokes
ON-LOADED with CONT-ID, uses DISPATCH-FN and HANDLE-RESPONSE-FN to drive
host effects, and settles errors via FINISH-FN."
  (lispm-merkle-continuation-load-async
   root session-id cont-id
   (lambda (status record)
     (unless (funcall done-p)
       (condition-case err
           (cond
            ((not (eq status 'success))
             (funcall finish-fn 'failed
                      (format "Failed to load durable continuation %s: %s"
                              cont-id record)))
            ((null record)
             (funcall finish-fn 'failed
                      (format "Durable continuation %s not found" cont-id)))
            ((not (consp record))
             (funcall finish-fn 'failed
                      (format "Malformed durable continuation record for %s" cont-id)))
            (t
             (funcall on-loaded cont-id)
             (let* ((snapshot (or (plist-get record :snapshot) record))
                    (saved-reqs (plist-get record :requests))
                    (resume-from-snapshot
                     (lambda (ordered)
                       (lispm-algebraic-plan--resume
                        runtime
                        :snapshot snapshot
                        :root root
                        :resolutions ordered
                        :sandbox sandbox
                        :consistency consistency
                        :owner owner-id
                        :on-result handle-response-fn))))
               (if resolutions
                   (funcall resume-from-snapshot resolutions)
                 (funcall dispatch-fn saved-reqs resume-from-snapshot)))))
         ((error quit)
          (funcall finish-fn 'failed
                   (if (eq (car err) 'quit)
                       "Quit"
                     (error-message-string err)))))))))

(cl-defun lispm-algebraic-plan-run-with-handlers
    (runtime plan &key root sandbox owner on-llm on-human on-done
             (consistency :snapshot) workflow-id (max-steps 16)
             (handler-timeout 300) (workflow-timeout 600)
             durable session-id resume-continuation-id resolutions)
  "Execute PLAN on RUNTIME with outer Emacs handlers for `:llm' and `:human'.
ON-LLM is `(fn REQ RESOLVE)' and ON-HUMAN is `(fn REQ RESOLVE)' where
RESOLVE is called with `(VAL)' once the host effect completes.
ON-DONE is called exactly once with `(STATUS PAYLOAD)' on terminal result.
HANDLER-TIMEOUT bounds each suspended wave in seconds (nil disables).
WORKFLOW-TIMEOUT bounds the entire workflow (default 600s, nil disables)
so superseded or abandoned RPCs never stay pending forever.
When DURABLE and SESSION-ID are non-nil, durable suspended waves are
exported and persisted via `lispm-merkle-continuation-store-async' and
released via `lispm-merkle-continuation-release-async' on completion,
explicit cancellation, or advance to a newer wave (preserved on timeout
or failure so the workflow can be resumed later).  When
RESUME-CONTINUATION-ID and SESSION-ID are non-nil, the persisted snapshot
is loaded via `lispm-merkle-continuation-load-async' and resumed (using
RESOLUTIONS directly or by dispatching its saved `:requests' to
ON-LLM/ON-HUMAN).
Returns a cancellation function `(fn &optional REASON)' that immediately
aborts any active continuation and settles ON-DONE with `cancelled'."
  (let ((steps 0)
        (done-called nil)
        (done-status nil)
        (active-handle nil)
        (persisted-ref nil)
        (handler-timer nil)
        (workflow-timer nil)
        (eff-root (or root default-directory "."))
        (owner-id (or (lispm-algebraic-plan--owner-id owner) 0)))
    (cl-labels
        ((cancel-timers ()
           (when (timerp handler-timer)
             (cancel-timer handler-timer)
             (setq handler-timer nil))
           (when (timerp workflow-timer)
             (cancel-timer workflow-timer)
             (setq workflow-timer nil)))
         (release-active-persisted ()
           (when persisted-ref
             (let ((cid (car persisted-ref))
                   (oid (cdr persisted-ref)))
               (setq persisted-ref nil)
               (lispm-algebraic-plan--release-persisted eff-root session-id cid oid))))
         (finish-once (status payload &optional abort-handle)
           (unless done-called
             (setq done-called t
                   done-status status)
             (cancel-timers)
             (when (memq status '(success cancelled))
               (release-active-persisted))
             (let ((prev active-handle))
               (setq active-handle nil)
               (when (not (eq status 'success))
                 (when (stringp prev)
                   (lispm-algebraic-plan--abort runtime prev owner-id))
                 (when (and (stringp abort-handle) (not (equal abort-handle prev)))
                   (lispm-algebraic-plan--abort runtime abort-handle owner-id))))
             (funcall on-done status payload)))
         (handler-for-effect (eff)
           (pcase eff
             (:llm on-llm)
             (:human on-human)
             (_ nil)))
         (dispatch-requests (requests resume-fn &optional abort-handle)
           (let ((missing-eff
                  (cl-some (lambda (r)
                             (let ((eff (plist-get r :effect)))
                               (unless (functionp (handler-for-effect eff)) eff)))
                           requests)))
             (cond
              ((null requests)
               (finish-once 'failed "Suspended plan returned empty :requests" abort-handle))
              (missing-eff
               (finish-once 'failed
                            (format "No host handler registered for suspended effect %S"
                                    missing-eff)
                            abort-handle))
              (t
               (let ((remaining (length requests))
                     (resolutions-tbl (make-hash-table :test #'equal))
                     (settled nil))
                 (when (and (numberp handler-timeout) (> handler-timeout 0))
                   (setq handler-timer
                         (run-at-time
                          handler-timeout nil
                          (lambda ()
                            (setq settled t)
                            (finish-once 'timeout
                                         (format "Host handler timed out after %ss"
                                                 handler-timeout)
                                         abort-handle)))))
                 (dolist (req requests)
                   (unless done-called
                     (let* ((req-id (plist-get req :id))
                            (handler (handler-for-effect (plist-get req :effect)))
                            (resolve-fn
                             (lambda (val)
                               (unless (or settled done-called (gethash req-id resolutions-tbl))
                                 (puthash req-id (list :id req-id :value val) resolutions-tbl)
                                 (setq remaining (1- remaining))
                                 (when (zerop remaining)
                                   (setq settled t)
                                   (when (timerp handler-timer)
                                     (cancel-timer handler-timer)
                                     (setq handler-timer nil))
                                   (let ((ordered (mapcar (lambda (r)
                                                            (gethash (plist-get r :id) resolutions-tbl))
                                                          requests)))
                                     (condition-case err
                                         (funcall resume-fn ordered)
                                       ((error quit)
                                        (finish-once 'failed
                                                     (if (eq (car err) 'quit)
                                                         "Quit"
                                                       (error-message-string err))
                                                     abort-handle)))))))))
                       (condition-case err
                           (funcall handler req resolve-fn)
                         ((error quit)
                          (setq settled t)
                          (finish-once 'failed
                                       (if (eq (car err) 'quit)
                                           "Quit"
                                         (error-message-string err))
                                       abort-handle)))))))))))
         (handle-response (status payload)
           (when (timerp handler-timer)
             (cancel-timer handler-timer)
             (setq handler-timer nil))
           (cond
            (done-called
             ;; If an in-flight resume returned a new suspended handle after we
             ;; already settled (e.g. a handler resolved and then threw/quit),
             ;; abort that handle immediately so it never leaks server-side.
             (when (and (eq status 'success)
                        (eq (plist-get payload :status) :suspended)
                        (stringp (plist-get payload :handle)))
               (lispm-algebraic-plan--abort runtime (plist-get payload :handle) owner-id))
             nil)
            ((not (eq status 'success))
             (finish-once status payload))
            ((eq (plist-get payload :status) :suspended)
             (setq steps (1+ steps))
             (release-active-persisted)
             (let ((handle (plist-get payload :handle))
                   (requests (plist-get payload :requests)))
               (setq active-handle handle)
               (if (> steps max-steps)
                   (finish-once 'failed
                                (format "Plan exceeded max suspension steps (%d)" max-steps)
                                handle)
                 (when (and durable (stringp session-id))
                   (lispm-algebraic-plan--persist-suspension
                    runtime eff-root session-id handle payload owner-id
                    (lambda () (and (not done-called) (equal active-handle handle)))
                    (lambda (cid oid)
                      (cond
                       ((and done-called (memq done-status '(success cancelled)))
                        (lispm-algebraic-plan--release-persisted eff-root session-id cid oid))
                       ((and (not done-called) (not (equal active-handle cid)))
                        (lispm-algebraic-plan--release-persisted eff-root session-id cid oid))
                       (t
                        (setq persisted-ref (cons cid oid)))))))
                 (dispatch-requests
                  requests
                  (lambda (ordered)
                    (lispm-algebraic-plan--resume
                     runtime
                     :handle handle
                     :root eff-root
                     :resolutions ordered
                     :consistency consistency
                     :owner owner-id
                     :on-result #'handle-response))
                  handle))))
            (t
             (setq active-handle nil)
             (finish-once 'success payload)))))
      (when (and (numberp workflow-timeout) (> workflow-timeout 0))
        (setq workflow-timer
              (run-at-time
               workflow-timeout nil
               (lambda ()
                 (finish-once 'timeout
                              (format "Plan workflow timed out after %ss" workflow-timeout))))))
      (cond
       ((and (stringp resume-continuation-id)
             (not (functionp lispm-algebraic-plan-resume-function))
             (not (lispm-algebraic-plan-continuations-supported-p runtime)))
        (finish-once 'failed "Kernel runtime does not advertise :plan-continuations-v1"))
       ((and (not (stringp resume-continuation-id))
             (not (functionp lispm-algebraic-plan-runner-function))
             (not (lispm-algebraic-plan-continuations-supported-p runtime)))
        (finish-once 'failed "Kernel runtime does not advertise :plan-continuations-v1"))
       ((stringp resume-continuation-id)
        (if (not (stringp session-id))
            (finish-once 'failed "Resuming a durable continuation requires :session-id")
          (lispm-algebraic-plan--load-and-resume-durable
           runtime
           :root eff-root
           :session-id session-id
           :cont-id resume-continuation-id
           :sandbox sandbox
           :consistency consistency
           :owner-id owner-id
           :resolutions resolutions
           :done-p (lambda () done-called)
           :on-loaded (lambda (cid) (setq persisted-ref (cons cid nil)))
           :dispatch-fn #'dispatch-requests
           :handle-response-fn #'handle-response
           :finish-fn #'finish-once)))
       (t
        (let ((threads (max 1 (min 32 (if (integerp lispm-algebraic-plan-threads)
                                          lispm-algebraic-plan-threads
                                        8)))))
          (condition-case err
              (if (functionp lispm-algebraic-plan-runner-function)
                  (funcall lispm-algebraic-plan-runner-function
                           runtime plan
                           :root eff-root
                           :use-cache t
                           :threads threads
                           :sandbox sandbox
                           :allow-suspend t
                           :consistency consistency
                           :workflow-id workflow-id
                           :owner owner-id
                           :on-result #'handle-response)
                (require 'lispm-kernel-plan)
                (lispm-kernel-plan-run runtime plan
                                       :root eff-root
                                       :use-cache t
                                       :threads threads
                                       :sandbox sandbox
                                       :allow-suspend t
                                       :consistency consistency
                                       :workflow-id workflow-id
                                       :owner owner-id
                                       :on-result #'handle-response))
            ((error quit)
             (finish-once 'failed
                          (if (eq (car err) 'quit)
                              "Quit"
                            (error-message-string err))))))))
      (lambda (&optional reason)
        (finish-once 'cancelled (or reason "Plan workflow cancelled"))))))

(defun lispm-algebraic-plan--format-plan-payload (payload)
  "Format a `lispm-kernel-plan-run' PAYLOAD into concise text for the agent."
  (if (eq (plist-get payload :status) :suspended)
      (format "Plan suspended (%s): %d pending host request(s)."
              (or (plist-get payload :handle) "no-handle")
              (length (plist-get payload :requests)))
    (let* ((stats (plist-get payload :stats))
           (results (plist-get payload :results))
           (patches (plist-get payload :staged-patches))
           (lines (list (format "Plan completed: %d waves, %d deduped, %d cache hits."
                                (or (plist-get stats :waves) 0)
                                (or (plist-get stats :deduped) 0)
                                (or (plist-get stats :cache-hits) 0)))))
      (dolist (entry results)
        (let* ((id (plist-get entry :id))
               (val (plist-get entry :value))
               (rendered (if (stringp val) val (format "%S" val))))
          (push (format "=== %s ===\n%s" id rendered) lines)))
      (when patches
        (push (format "=== staged-patches (%d) ===\n%S" (length patches) patches) lines))
      (mapconcat #'identity (nreverse lines) "\n\n"))))

(lispm-deftool run_plan
    ((plan string "Typed S-expression plan using seq, par, branch, returning, splice, perform (:read-file, :stat-file, :list-dir, :search-files, :write-file, :edit-file), handle, pure, fallback, retry, ref.")
     (mode string "Sandbox preset: \"read-only\" (default) or \"staged\" (zero disk writes; captures writes as staged patches)." :optional t))
  "Compile and execute an Algebraic Plan S-expression in `lispm-kernel'.
Automatically deduplicates identical reads, runs independent reads and searches
in parallel SBCL worker waves, serves unchanged files from the stamp cache, and
enforces the active Algebraic Sandbox policy derived from `lispm-sandbox'."
  :async t
  :permission read
  :deferred t
  :for (lambda (agent)
         (lispm-algebraic-plan-available-p
          (and agent (lispm-principal-root agent))))
  (let* ((agent lispm-current-agent)
         (root (lispm-tools-root))
         (rt (lispm-algebraic-plan-runtime root)))
    (if (null rt)
        (funcall done "Algebraic Plan IR is disabled. Enable Experimental: Algebraic Plan IR in LispM Control Panels > Kernel." t)
      (condition-case err
          (let* ((form (lispm-algebraic-plan--parse-sexp plan))
                 (preset (pcase (or mode "read-only")
                           ("read-only" :read-only)
                           ("staged" :staged)
                           (other (error "Unsupported run_plan mode %S (expected \"read-only\" or \"staged\")" other))))
                 (sandbox (lispm-algebraic-plan-sandbox-policy root preset)))
            (lispm-algebraic-plan--invoke
             rt form root sandbox (and agent (lispm-principal-id agent))
             (lambda (status payload)
               (if (eq status 'success)
                   (funcall done (lispm-algebraic-plan--format-plan-payload payload) nil)
                 (funcall done (format "%s" payload) t)))))
        (error
         (funcall done (error-message-string err) t))))))

(provide 'lispm-algebraic-plan)
;;; lispm-algebraic-plan.el ends here
