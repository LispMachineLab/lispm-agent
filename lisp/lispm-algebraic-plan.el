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
;;;      When `Experimental: Algebraic Plan IR' is active in `lispm-kernel' and
;;;      an agent turn has 2+ unblocked read/list/search calls ready to launch,
;;;      lifts them into a single `(:par ...)' plan for parallel SBCL waves,
;;;      compile-time deduplication, and mtime/size stamp caching.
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

(declare-function lispm-kernel-live-p "lispm-kernel" (runtime))
(declare-function lispm-kernel-feature-p "lispm-kernel" (runtime feature))
(declare-function lispm-kernel-exec--runtime "lispm-kernel-exec" (&optional job directory))
(declare-function lispm-algebraic-sandbox "lispm-kernel-plan" (&rest args))
(declare-function lispm-kernel-plan-run "lispm-kernel-plan" (runtime plan &rest args))

;;;; Runtime Discovery & Feature Gating

(defvar lispm-algebraic-plan-runtime-function nil
  "Optional test hook returning a live `lispm-kernel' runtime for DIRECTORY.")

(defvar lispm-algebraic-plan-runner-function nil
  "Optional test hook overriding `lispm-kernel-plan-run'.
Called as (FN RUNTIME PLAN &key ROOT USE-CACHE THREADS SANDBOX ON-RESULT OWNER).")

(defcustom lispm-algebraic-plan-auto-lift t
  "When non-nil and `lispm-kernel' advertises `:plan-ir', automatically lift
batches of 2+ unblocked read/list/search tool calls into a parallel plan."
  :type 'boolean
  :group 'lispm)

(defcustom lispm-algebraic-plan-threads 8
  "Worker thread ceiling passed to `lispm-kernel-plan-run'."
  :type 'integer
  :group 'lispm)

(defun lispm-algebraic-plan-runtime (&optional directory)
  "Return live `lispm-kernel' runtime for DIRECTORY when `:plan-ir' is active."
  (let ((rt (cond
             ((functionp lispm-algebraic-plan-runtime-function)
              (funcall lispm-algebraic-plan-runtime-function directory))
             ((and (require 'lispm-kernel-plan nil t)
                   (fboundp 'lispm-kernel-exec--runtime))
              (lispm-kernel-exec--runtime :plan-run directory))
             (t nil))))
    (when (and rt
               (or (functionp lispm-algebraic-plan-runtime-function)
                   (and (fboundp 'lispm-kernel-live-p)
                        (lispm-kernel-live-p rt)
                        (fboundp 'lispm-kernel-feature-p)
                        (lispm-kernel-feature-p rt :plan-ir))))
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
        (let ((expanded (expand-file-name entry root)))
          (cl-pushnew expanded out :test #'equal))))
    (nreverse out)))

(defun lispm-algebraic-plan-sandbox-policy (root &optional preset)
  "Derive an Algebraic Sandbox plist for ROOT from existing `lispm-sandbox' config.
PRESET defaults to `:read-only' (may also be `:staged').  Reads
`lispm-sandbox-level' and `lispm-sandbox-rules' without introducing duplicate
UI configuration."
  (let* ((eff-root (directory-file-name (expand-file-name (or root default-directory "."))))
         (eff-preset (or preset :read-only))
         (rules (and (fboundp 'lispm-sandbox-rules) (lispm-sandbox-rules)))
         (deny-read (and rules (plist-get rules :deny-read)))
         (allow-read (and rules (plist-get rules :allow-read)))
         (deny-paths (lispm-algebraic-plan--expand-rule-paths deny-read eff-root))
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
         (allow-effects (pcase eff-preset
                          (:read-only '(:read-fs))
                          (:staged '(:read-fs))
                          (_ '(:read-fs))))
         (stage-writes (eq eff-preset :staged))
         (plist (list :allow-effects allow-effects
                      :stage-writes stage-writes
                      :world-policy :deny)))
    (when deny-paths
      (setq plist (append plist (list :deny-paths deny-paths))))
    (when allowed-roots
      (setq plist (append plist (list :allowed-roots allowed-roots))))
    plist))

;;;; Shared Kernel Execution Helper

(defun lispm-algebraic-plan--invoke (runtime plan root sandbox owner on-result)
  "Run PLAN on RUNTIME with ROOT, SANDBOX, OWNER, and deliver result to ON-RESULT."
  (if (functionp lispm-algebraic-plan-runner-function)
      (funcall lispm-algebraic-plan-runner-function
               runtime plan
               :root root
               :use-cache t
               :threads lispm-algebraic-plan-threads
               :sandbox sandbox
               :owner owner
               :on-result on-result)
    (require 'lispm-kernel-plan)
    (lispm-kernel-plan-run runtime plan
                           :root root
                           :use-cache t
                           :threads lispm-algebraic-plan-threads
                           :sandbox sandbox
                           :owner owner
                           :on-result on-result)))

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

(defun lispm-algebraic-plan--input-get (input key)
  "Look up symbol or string KEY in alist/hash INPUT."
  (cond
   ((hash-table-p input)
    (or (gethash key input)
        (and (symbolp key) (gethash (symbol-name key) input))))
   ((listp input)
    (or (alist-get key input)
        (and (symbolp key) (alist-get (symbol-name key) input nil nil #'equal))))
   (t nil)))

(defun lispm-algebraic-plan--lift-call-spec (agent id call)
  "If pending CALL (with ID) for AGENT is safely liftable to Plan IR, return
a plist `(:id ID :op OP :form FORM :meta META)'; otherwise return nil."
  (let* ((name (plist-get call :name))
         (input (plist-get call :input))
         (root (lispm-agent-root agent))
         (default-directory root)
         (lispm-current-agent agent))
    (pcase name
      ("read_file"
       (let* ((raw-path (lispm-algebraic-plan--input-get input 'path))
              (offset (lispm-algebraic-plan--input-get input 'offset))
              (limit (lispm-algebraic-plan--input-get input 'limit)))
         (when (and (stringp raw-path) (not (string-empty-p raw-path)))
           (let* ((file (lispm-tools-file raw-path))
                  (eff-offset (or offset (cdr (lispm-tools-reference raw-path))))
                  (kind (and (not (file-directory-p file))
                             (not (file-remote-p file))
                             (lispm-document-kind file))))
             (when (and (not (file-remote-p file))
                        (eq kind 'text)
                        (file-readable-p file)
                        (not (lispm-algebraic-plan--unsaved-visiting-buffer-p file)))
               (list :id id
                     :name name
                     :op :read-file
                     :form (list :perform :read-file :id id :path file)
                     :meta (list :file file :offset eff-offset :limit limit)))))))
      ("list_directory"
       (let* ((raw-path (or (lispm-algebraic-plan--input-get input 'path) "."))
              (dir (and (stringp raw-path) (lispm-tools-file raw-path))))
         (when (and dir
                    (not (file-remote-p dir))
                    (file-directory-p dir))
           (list :id id
                 :name name
                 :op :list-dir
                 :form (list :perform :list-dir :id id :path (directory-file-name dir))
                 :meta (list :dir (file-name-as-directory dir))))))
      ("search_files"
       (let* ((pattern (lispm-algebraic-plan--input-get input 'pattern))
              (raw-path (or (lispm-algebraic-plan--input-get input 'path) "."))
              (glob (lispm-algebraic-plan--input-get input 'glob))
              (ignore-case (lispm-algebraic-plan--input-get input 'ignore-case)))
         (when (and (stringp pattern) (not (string-empty-p pattern))
                    (stringp raw-path))
           (let* ((target (lispm-tools-file raw-path))
                  (case-fold (or ignore-case (string-prefix-p "(?i)" pattern)))
                  (clean-pat (string-remove-prefix "(?i)" pattern)))
             (when (and (not (file-remote-p target))
                        (file-exists-p target)
                        (not (lispm-algebraic-plan--any-unsaved-under-p
                              (if (file-directory-p target) target (file-name-directory target)))))
               (let ((form (list :perform :search-files :id id
                                 :path target :pattern clean-pat)))
                 (when (and (stringp glob) (not (string-empty-p glob)))
                   (setq form (append form (list :glob glob))))
                 (when case-fold
                   (setq form (append form (list :case-fold t))))
                 (list :id id
                       :name name
                       :op :search-files
                       :form form
                       :meta (list :target target :root root))))))))
      (_ nil))))

(defun lispm-algebraic-plan--format-read-result (agent spec value)
  "Format kernel `:read-file' VALUE for AGENT according to SPEC."
  (let* ((meta (plist-get spec :meta))
         (file (plist-get meta :file))
         (offset (plist-get meta :offset))
         (limit (plist-get meta :limit))
         (text (if (stringp value) value (format "%s" value))))
    (when (fboundp 'lispm-tools-record-revision)
      (lispm-tools-record-revision agent file text))
    (lispm-tools-number-lines text offset limit)))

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
  "Format kernel `:search-files' VALUE matching `search_files' tool output."
  (let* ((root (file-name-as-directory (expand-file-name (plist-get (plist-get spec :meta) :root))))
         (items (if (listp value) value '())))
    (if (null items)
        "No matches."
      (mapconcat
       (lambda (item)
         (let* ((file (or (plist-get item :file) ""))
                (rel (if (string-prefix-p root file)
                         (substring file (length root))
                       file))
                (line (or (plist-get item :line) 0))
                (text (or (plist-get item :text) "")))
           (format "%s:%d:%s" rel line text)))
       items "\n"))))

(defun lispm-algebraic-plan--result-by-id (results id)
  "Look up result entry for call ID in kernel plan RESULTS list."
  (cl-find-if (lambda (entry) (equal (plist-get entry :id) id)) results))

(defun lispm-algebraic-plan-try-lift-batch (agent entries start-fn finish-fn fallback-fn)
  "Attempt to lift liftable calls in ENTRIES for AGENT into one parallel plan.
ENTRIES is a list of `(ID . CALL)' pairs already confirmed unblocked.
Returns the list of lifted call IDs (empty if fewer than 2 calls qualify or
`:plan-ir' is not active).  Calls START-FN with the list of lifted IDs before
invoking the kernel, FINISH-FN as `(ID TEXT ERRORP)' for each completed lifted
call, or FALLBACK-FN as `(ID)' on transport fallback."
  (let ((rt (and lispm-algebraic-plan-auto-lift
                 (lispm-algebraic-plan-runtime (lispm-agent-root agent)))))
    (when rt
      (let ((specs '()))
        (dolist (entry entries)
          (when-let* ((spec (lispm-algebraic-plan--lift-call-spec agent (car entry) (cdr entry))))
            (push spec specs)))
        (setq specs (nreverse specs))
        (when (>= (length specs) 2)
          (let* ((root (lispm-agent-root agent))
                 (plan (cons :par (mapcar (lambda (s) (plist-get s :form)) specs)))
                 (sandbox (lispm-algebraic-plan-sandbox-policy root :read-only))
                 (lifted-ids (mapcar (lambda (s) (plist-get s :id)) specs)))
            (when (functionp start-fn)
              (funcall start-fn lifted-ids))
            (lispm-algebraic-plan--invoke
             rt plan root sandbox (lispm-agent-id agent)
             (lambda (status payload)
               (cond
                ((eq status 'ok)
                 (let ((results (plist-get payload :results)))
                   (dolist (spec specs)
                     (let* ((id (plist-get spec :id))
                            (entry (lispm-algebraic-plan--result-by-id results id)))
                       (if (null entry)
                           (funcall fallback-fn id)
                         (let* ((val (plist-get entry :value))
                                (text (pcase (plist-get spec :op)
                                        (:read-file
                                         (lispm-algebraic-plan--format-read-result agent spec val))
                                        (:list-dir
                                         (lispm-algebraic-plan--format-list-dir-result spec val))
                                        (:search-files
                                         (lispm-algebraic-plan--format-search-result spec val))
                                        (_ (format "%S" val)))))
                           (funcall finish-fn id text nil)))))))
                ((and (stringp payload)
                      (string-match-p "Algebraic sandbox error" payload))
                 (dolist (id lifted-ids)
                   (funcall finish-fn id payload t)))
                (t
                 (dolist (id lifted-ids)
                   (funcall fallback-fn id))))))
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

(defun lispm-algebraic-plan--format-plan-payload (payload)
  "Format a `lispm-kernel-plan-run' PAYLOAD into concise text for the agent."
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
    (mapconcat #'identity (nreverse lines) "\n\n")))

(lispm-deftool run_plan
    ((plan string "Typed S-expression plan using seq, par, perform (:read-file, :stat-file, :list-dir, :search-files, :write-file, :edit-file), handle, pure, fallback, retry, ref.")
     (mode string "Sandbox preset: \"read-only\" (default) or \"staged\" (zero disk writes; captures writes as staged patches)." :optional t))
  "Compile and execute an Algebraic Plan S-expression in `lispm-kernel'.
Automatically deduplicates identical reads, runs independent reads and searches
in parallel SBCL worker waves, serves unchanged files from the stamp cache, and
enforces the active Algebraic Sandbox policy derived from `lispm-sandbox'."
  :async t
  :permission read
  :deferred t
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
             rt form root sandbox (and agent (lispm-agent-id agent))
             (lambda (status payload)
               (if (eq status 'ok)
                   (funcall done (lispm-algebraic-plan--format-plan-payload payload) nil)
                 (funcall done (format "%s" payload) t)))))
        (error
         (funcall done (error-message-string err) t))))))

(provide 'lispm-algebraic-plan)
;;; lispm-algebraic-plan.el ends here
