;;; lispm-budget.el --- Persistent token ledgers and pre-request quotas  -*- lexical-binding: t; -*-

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

;; Persistent hierarchical token accounting and pre-request token quota
;; enforcement for unattended and interactive agents (#219).
;;
;; Model Basis Proof:
;;   Domain: Multi-scope cumulative token quotas surviving Emacs restarts.
;;   Basis: (lispm-budget-record-usage, lispm-budget-usage,
;;           lispm-budget-check, lispm-budget-grant-allowance).
;;   1. Minimality: Removing persistent scope ledgers loses cross-restart
;;      token totals; removing session-parent attribution loses helper
;;      subtree caps; removing pre-request gating lets runaway loops send
;;      requests before stopping; removing allowances blocks interactive
;;      `extend-budget' recovery.
;;   2. Tightness: Every counter is an exact monotonic non-negative integer
;;      reported by the model API, bucketed by `(scope, YYYY-MM-DD)' and
;;      persisted atomically via SHA-256 CAS in `usage.eld'.
;;   3. Orthogonality: Pure token accounting and quota evaluation decoupled
;;      from provider billing, HTTP transport, tool execution, and UI.
;;   4. Canonicity: Single ledger format consulted at `lispm-turns-request'
;;      and updated via `lispm-usage-functions'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-core)
(require 'lispm-session)
(require 'lispm-turns)
(require 'lispm-conditions)

;;;; Customization

(defcustom lispm-budget-limits nil
  "Hierarchical token quotas checked before each model request.
Plist supporting any subset of keys (nil or omitted keys mean unlimited):
  `:turn-tokens'          max input+output tokens in a single turn
  `:subagent-tokens'      max daily input+output tokens for a helper subtree
  `:daily-project-tokens' max daily input+output tokens in the project
  `:daily-role-tokens'    max daily input+output tokens for the role
  `:daily-system-tokens'  max daily input+output tokens system-wide."
  :type '(plist :key-type symbol :value-type (choice (const nil) natnum))
  :group 'lispm)

(defcustom lispm-budget-default-extension 50000
  "Extra token headroom granted by `extend-budget' when no value is given."
  :type 'natnum
  :group 'lispm)

(defvar lispm-budget-day-function nil
  "Optional function returning current `YYYY-MM-DD' string (for testing).")

;;;; Internal turn and allowance state

(defvar lispm-budget--turn-usage (make-hash-table :test #'eq :weakness 'key)
  "Agent -> (TURN INPUT OUTPUT CACHED CACHE-WRITE) for the active turn.")

(defvar lispm-budget--allowances (make-hash-table :test #'eq :weakness 'key)
  "Agent -> (TURN . EXTRA-TOKENS) granted for `:turn-tokens' restarts.")

;;;; Pure predicates

(defun lispm-budget-today ()
  "Return the current local calendar day as `YYYY-MM-DD'."
  (if (functionp lispm-budget-day-function)
      (funcall lispm-budget-day-function)
    (format-time-string "%Y-%m-%d")))

(defun lispm-budget-exceeded-p (verdict)
  "Return non-nil when budget VERDICT indicates a quota violation."
  (and (consp verdict) (eq (plist-get verdict :status) :exceeded)))

(defun lispm-budget-ok-p (verdict)
  "Return non-nil when budget VERDICT permits sending the next request."
  (and (consp verdict) (eq (plist-get verdict :status) :ok)))

;;;; Persistent ledger I/O

(defun lispm-budget-ledger-file (scope &optional agent)
  "Return `usage.eld' path for SCOPE (`project', `role', or `system').
AGENT supplies project root or role name when SCOPE is not `system'."
  (expand-file-name
   "usage.eld"
   (pcase scope
     ('system (lispm-system-directory))
     ('role
      (unless agent
        (signal 'lispm-budget-error '("Role ledger requires an agent")))
      (lispm-role-directory (lispm-agent-role agent)))
     ('project
      (if (or (null agent) (lispm-agent-system agent))
          (lispm-system-directory)
        (lispm-project-directory (lispm-agent-root agent))))
     (_ (signal 'lispm-budget-error (list "Unknown budget scope" scope))))))

(defun lispm-budget--read-ledger (file)
  "Read persistent usage ledger plist from FILE, or return an empty ledger."
  (if (not (file-exists-p file))
      (list :version 1 :days nil)
    (condition-case nil
        (let ((data (car (read-from-string (lispm-file-text file)))))
          (if (and (consp data) (eql (plist-get data :version) 1))
              data
            (list :version 1 :days nil)))
      ((invalid-read-syntax end-of-file error)
       (list :version 1 :days nil)))))

(defun lispm-budget--cas-mutate-ledger (file transform-fn)
  "Atomically update ledger FILE via SHA-256 CAS retry using TRANSFORM-FN."
  (make-directory (file-name-directory file) t)
  (let ((print-length nil)
        (print-level nil)
        (print-circle nil)
        (done nil)
        (attempts 0)
        result)
    (while (not done)
      (let* ((expected (or (lispm-file-sha256 file) :missing))
             (ledger (lispm-budget--read-ledger file))
             (next (funcall transform-fn ledger)))
        (condition-case err
            (progn
              (lispm-write-file-atomic
               file (concat (prin1-to-string next) "\n") expected)
              (setq result next
                    done t))
          (error
           (setq attempts (1+ attempts))
           (when (>= attempts 8)
             (signal (car err) (cdr err)))))))
    result))

(defun lispm-budget--add-bucket (plist input output cached cache-write)
  "Return PLIST with INPUT, OUTPUT, CACHED, and CACHE-WRITE added."
  (let* ((p (copy-sequence plist))
         (in (+ (or (plist-get p :input) 0) input))
         (out (+ (or (plist-get p :output) 0) output))
         (cr (+ (or (plist-get p :cached) 0) cached))
         (cw (+ (or (plist-get p :cache-write) 0) cache-write)))
    (setq p (plist-put p :input in))
    (setq p (plist-put p :output out))
    (setq p (plist-put p :cached cr))
    (plist-put p :cache-write cw)))

(defun lispm-budget--update-ledger-file (file day input output cached cache-write
                                              &optional session-id parent-id)
  "Add token delta for DAY into FILE via CAS, recording SESSION-ID and PARENT-ID."
  (lispm-budget--cas-mutate-ledger
   file
   (lambda (ledger)
     (let* ((days (copy-sequence (plist-get ledger :days)))
            (entry (cdr (assoc day days)))
            (updated (lispm-budget--add-bucket
                      entry input output cached cache-write)))
       (when session-id
         (let* ((sessions (copy-sequence (plist-get updated :sessions)))
                (prev (cdr (assoc session-id sessions)))
                (next (lispm-budget--add-bucket
                       prev input output cached cache-write)))
           (when (or parent-id (plist-get prev :parent))
             (setq next (plist-put next :parent
                                   (or parent-id (plist-get prev :parent)))))
           (setf (alist-get session-id sessions nil nil #'equal) next)
           (setq updated (plist-put updated :sessions sessions))))
       (setf (alist-get day days nil nil #'equal) updated)
       ;; Retain at most 90 daily buckets to bound file size cleanly.
       (setq days (seq-take (sort days (lambda (a b) (string> (car a) (car b)))) 90))
       (list :version 1 :days days)))))

;;;; Public accounting & queries

(defun lispm-budget-record-usage (agent usage)
  "Persist exact response token USAGE alist for AGENT across ledgers."
  (when (and (lispm-agent-p agent) (consp usage))
    (let* ((in (max 0 (or (alist-get 'input_tokens usage) 0)))
           (out (max 0 (or (alist-get 'output_tokens usage) 0)))
           (cached (max 0 (or (alist-get 'cache_read_input_tokens usage) 0)))
           (cwrite (max 0 (or (alist-get 'cache_creation_input_tokens usage) 0)))
           (turn (lispm-agent-turn agent))
           (prev (gethash agent lispm-budget--turn-usage)))
      (when (> (+ in out cached cwrite) 0)
        (if (and prev (eql (nth 0 prev) turn))
            (puthash agent (list turn
                                 (+ (nth 1 prev) in)
                                 (+ (nth 2 prev) out)
                                 (+ (nth 3 prev) cached)
                                 (+ (nth 4 prev) cwrite))
                     lispm-budget--turn-usage)
          (puthash agent (list turn in out cached cwrite) lispm-budget--turn-usage))
        (let ((day (lispm-budget-today))
              (sid (lispm-agent-id agent))
              (pid (lispm-agent-parent agent))
              (sys-file (lispm-budget-ledger-file 'system agent))
              (proj-file (lispm-budget-ledger-file 'project agent))
              (role-file (lispm-budget-ledger-file 'role agent)))
          (lispm-budget--update-ledger-file sys-file day in out cached cwrite sid pid)
          (unless (equal proj-file sys-file)
            (lispm-budget--update-ledger-file
             proj-file day in out cached cwrite sid pid))
          (lispm-budget--update-ledger-file role-file day in out cached cwrite))))))

(defun lispm-budget-usage (scope &optional agent day)
  "Return token plist `(:input :output :tokens :cached :cache-write)' for SCOPE.
SCOPE is `turn', `subagent', `project', `role', or `system'.
DAY defaults to `lispm-budget-today'."
  (let ((day (or day (lispm-budget-today))))
    (pcase scope
      ('turn
       (let ((rec (and agent (gethash agent lispm-budget--turn-usage))))
         (if (and rec (eql (nth 0 rec) (lispm-agent-turn agent)))
             (list :input (nth 1 rec) :output (nth 2 rec)
                   :tokens (+ (nth 1 rec) (nth 2 rec))
                   :cached (nth 3 rec) :cache-write (nth 4 rec))
           (list :input 0 :output 0 :tokens 0 :cached 0 :cache-write 0))))
      ('subagent
       (lispm-budget--subagent-usage agent day))
      ((or 'project 'role 'system)
       (let* ((ledger (lispm-budget--read-ledger
                       (lispm-budget-ledger-file scope agent)))
              (bucket (cdr (assoc day (plist-get ledger :days))))
              (in (or (plist-get bucket :input) 0))
              (out (or (plist-get bucket :output) 0)))
         (list :input in :output out :tokens (+ in out)
               :cached (or (plist-get bucket :cached) 0)
               :cache-write (or (plist-get bucket :cache-write) 0))))
      (_ (signal 'lispm-budget-error (list "Unknown budget query scope" scope))))))

(defun lispm-budget--subagent-root-id (sid sessions)
  "Walk `:parent' links in SESSIONS to find SID's top-most helper root id."
  (let ((cur sid)
        (seen nil)
        (top nil))
    (while (and cur (not (member cur seen)))
      (push cur seen)
      (let ((parent (plist-get (cdr (assoc cur sessions)) :parent)))
        (when parent
          (setq top cur))
        (setq cur parent)))
    top))

(defun lispm-budget--descends-from-p (sid ancestor sessions)
  "Return non-nil if SID equals ANCESTOR or descends from ANCESTOR in SESSIONS."
  (let ((cur sid)
        (seen nil)
        (found nil))
    (while (and cur (not found) (not (member cur seen)))
      (if (equal cur ancestor)
          (setq found t)
        (push cur seen)
        (setq cur (plist-get (cdr (assoc cur sessions)) :parent))))
    found))

(defun lispm-budget--subagent-usage (agent day)
  "Return cumulative daily helper-tree token plist for helper AGENT on DAY."
  (if (not (and (lispm-agent-p agent) (lispm-agent-parent agent)))
      (list :input 0 :output 0 :tokens 0 :cached 0 :cache-write 0)
    (let* ((ledger (lispm-budget--read-ledger
                    (lispm-budget-ledger-file 'system agent)))
           (sessions (plist-get (cdr (assoc day (plist-get ledger :days)))
                                :sessions))
           (sid (lispm-agent-id agent))
           (tree-root (or (lispm-budget--subagent-root-id sid sessions) sid))
           (in 0) (out 0) (cached 0) (cwrite 0))
      (pcase-dolist (`(,id . ,props) sessions)
        (when (lispm-budget--descends-from-p id tree-root sessions)
          (cl-incf in (or (plist-get props :input) 0))
          (cl-incf out (or (plist-get props :output) 0))
          (cl-incf cached (or (plist-get props :cached) 0))
          (cl-incf cwrite (or (plist-get props :cache-write) 0))))
      (list :input in :output out :tokens (+ in out)
            :cached cached :cache-write cwrite))))

;;;; Allowances & quota evaluation

(defun lispm-budget--allowance-target (agent kind day)
  "Return `(FILE . KEY)' storing persistent daily allowance for AGENT and KIND."
  (pcase kind
    (:daily-project-tokens
     (cons (lispm-budget-ledger-file 'project agent) :daily-project-tokens))
    (:daily-role-tokens
     (cons (lispm-budget-ledger-file 'role agent) :daily-role-tokens))
    (:daily-system-tokens
     (cons (lispm-budget-ledger-file 'system agent) :daily-system-tokens))
    (:subagent-tokens
     (let* ((file (lispm-budget-ledger-file 'system agent))
            (ledger (lispm-budget--read-ledger file))
            (sessions (plist-get (cdr (assoc day (plist-get ledger :days)))
                                 :sessions))
            (sid (lispm-agent-id agent))
            (root (or (lispm-budget--subagent-root-id sid sessions) sid)))
       (cons file (cons :subagent-tokens root))))))

(defun lispm-budget-allowance (agent &optional kind day)
  "Return granted token headroom integer for AGENT on quota KIND."
  (let ((day (or day (lispm-budget-today)))
        (target-kind (or kind :daily-project-tokens)))
    (if (eq target-kind :turn-tokens)
        (let ((rec (gethash agent lispm-budget--allowances)))
          (if (and (consp rec) (eql (car rec) (lispm-agent-turn agent)))
              (cdr rec)
            0))
      (pcase-let* ((`(,file . ,akey)
                    (lispm-budget--allowance-target agent target-kind day))
                   (ledger (and file (lispm-budget--read-ledger file)))
                   (bucket (cdr (assoc day (plist-get ledger :days))))
                   (allows (plist-get bucket :allowances)))
        (or (cdr (assoc akey allows #'equal)) 0)))))

(defun lispm-budget-grant-allowance (agent &optional extra-tokens kind)
  "Grant AGENT additional token headroom on quota KIND (default exceeded kind)."
  (let* ((day (lispm-budget-today))
         (verdict (lispm-budget-check agent))
         (target-kind (or kind
                          (and (lispm-budget-exceeded-p verdict)
                               (plist-get verdict :kind))
                          :daily-project-tokens))
         (cur (lispm-budget-allowance agent target-kind day))
         (overage (if (and (lispm-budget-exceeded-p verdict)
                           (eq (plist-get verdict :kind) target-kind))
                      (max 0 (- (plist-get verdict :used)
                                (plist-get verdict :base-limit)))
                    cur))
         (delta (max 0 (or extra-tokens lispm-budget-default-extension)))
         (next (+ overage delta)))
    (if (eq target-kind :turn-tokens)
        (puthash agent (cons (lispm-agent-turn agent) next)
                 lispm-budget--allowances)
      (pcase-let ((`(,file . ,akey)
                   (lispm-budget--allowance-target agent target-kind day)))
        (lispm-budget--cas-mutate-ledger
         file
         (lambda (ledger)
           (let* ((days (copy-sequence (plist-get ledger :days)))
                  (bucket (copy-sequence (cdr (assoc day days))))
                  (allows (copy-sequence (plist-get bucket :allowances))))
             (setf (alist-get akey allows nil nil #'equal) next)
             (setq bucket (plist-put bucket :allowances allows))
             (setf (alist-get day days nil nil #'equal) bucket)
             (list :version 1 :days days))))))
    (list :kind target-kind :tokens next)))

(defun lispm-budget--check-token-rule (kind scope label base-limit agent day)
  "Check token quota KIND on SCOPE with BASE-LIMIT and scoped allowance."
  (when (and (numberp base-limit) (>= base-limit 0))
    (let* ((stats (lispm-budget-usage scope agent day))
           (used (plist-get stats :tokens))
           (extra (lispm-budget-allowance agent kind day))
           (limit (+ base-limit extra)))
      (when (>= used limit)
        (list :status :exceeded
              :kind kind
              :scope scope
              :used used
              :base-limit base-limit
              :limit limit
              :message (format "%s token budget reached (%d / %d tokens)."
                               label used limit))))))

(defun lispm-budget-check (agent &optional limits)
  "Evaluate token LIMITS (default `lispm-budget-limits') for AGENT.
Return `(:status :ok)' or `(:status :exceeded :kind ... :message ...)'."
  (let ((limits (or limits lispm-budget-limits)))
    (if (null limits)
        '(:status :ok)
      (let ((day (lispm-budget-today)))
        (or (lispm-budget--check-token-rule
             :turn-tokens 'turn "Turn"
             (plist-get limits :turn-tokens) agent day)
            (and (lispm-agent-parent agent)
                 (lispm-budget--check-token-rule
                  :subagent-tokens 'subagent "Delegated subagent"
                  (plist-get limits :subagent-tokens) agent day))
            (lispm-budget--check-token-rule
             :daily-project-tokens 'project "Daily project"
             (plist-get limits :daily-project-tokens) agent day)
            (lispm-budget--check-token-rule
             :daily-role-tokens 'role "Daily role"
             (plist-get limits :daily-role-tokens) agent day)
            (lispm-budget--check-token-rule
             :daily-system-tokens 'system "Daily system"
             (plist-get limits :daily-system-tokens) agent day)
            '(:status :ok))))))

(defun lispm-budget-summary (agent)
  "Return a concise human-readable daily project/system token summary for AGENT."
  (let* ((scope (if (lispm-agent-system agent) 'system 'project))
         (stats (lispm-budget-usage scope agent)))
    (format "%d tokens (%d in, %d out, %d from cache) today"
            (plist-get stats :tokens)
            (plist-get stats :input)
            (plist-get stats :output)
            (plist-get stats :cached))))

;;;; Condition & pre-request gate

(defun lispm-budget-restart-extend (agent _condition value)
  "Grant extra token allowance VALUE to AGENT and resume its request."
  (cond
   ((and (consp value) (plist-member value :tokens))
    (lispm-budget-grant-allowance agent (plist-get value :tokens)))
   ((numberp value)
    (lispm-budget-grant-allowance agent value))
   (t
    (lispm-budget-grant-allowance agent nil)))
  (lispm-turns-request agent))

(lispm-define-condition-type
 'budget-exceeded
 :title (lispm-tr-noop "Budget limit reached")
 :restarts `((extend-budget
              ,(lispm-tr-noop "Grant extra token budget and continue")
              lispm-budget-restart-extend)
             (use-model
              ,(lispm-tr-noop "Retry with another backend or model")
              lispm-conditions-restart-use-model lispm-read-model)
             (abort
              ,(lispm-tr-noop "Stop here")
              lispm-conditions-restart-abort)))

(defun lispm-budget--request-gate (agent)
  "Gate AGENT's next model request when a configured token quota is reached."
  (let ((verdict (lispm-budget-check agent)))
    (when (lispm-budget-exceeded-p verdict)
      (lispm-signal agent 'budget-exceeded (plist-get verdict :message))
      t)))

(add-hook 'lispm-usage-functions #'lispm-budget-record-usage)
;; Run after escalation/loop gates so explicit escalations and loops surface first.
(add-hook 'lispm-request-gate-functions #'lispm-budget--request-gate 50)

(provide 'lispm-budget)

;;; lispm-budget.el ends here
