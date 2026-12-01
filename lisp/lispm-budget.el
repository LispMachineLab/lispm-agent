;;; lispm-budget.el --- Persistent token/cost ledgers and pre-request quotas  -*- lexical-binding: t; -*-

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

;; Persistent hierarchical token and USD cost accounting and pre-request
;; budget enforcement for unattended and interactive agents (#219).
;;
;; Model Basis Proof:
;;   Domain: Multi-scope cumulative token/cost quotas surviving Emacs restarts.
;;   Basis: (lispm-budget-record-usage, lispm-budget-usage,
;;           lispm-budget-check, lispm-budget-grant-allowance).
;;   1. Minimality: Removing persistent scope ledgers loses cross-restart
;;      spend; removing session-parent attribution loses helper subtree caps;
;;      removing pre-request gating lets runaway loops bill before stopping;
;;      removing allowances blocks interactive `extend-budget' recovery.
;;   2. Tightness: Every counter is a monotonic non-negative number bucketed
;;      by `(scope, YYYY-MM-DD)' and persisted atomically in `usage.eld'.
;;   3. Orthogonality: Pure accounting and quota evaluation decoupled from
;;      HTTP transport, tool execution, and UI rendering.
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
  "Hierarchical token and cost quotas checked before each model request.
Plist supporting any subset of keys (nil or omitted keys mean unlimited):
  `:turn-tokens'          max input+output tokens in a single turn
  `:subagent-tokens'      max daily input+output tokens for a helper subtree
  `:daily-project-tokens' max daily input+output tokens in the project
  `:daily-role-tokens'    max daily input+output tokens for the role
  `:daily-system-tokens'  max daily input+output tokens system-wide
  `:daily-cost-usd'       max daily estimated USD spend in project/system."
  :type '(plist :key-type symbol :value-type (choice (const nil) number))
  :group 'lispm)

(defcustom lispm-budget-default-extension 50000
  "Extra token headroom granted by `extend-budget' when no value is given."
  :type 'natnum
  :group 'lispm)

(defcustom lispm-budget-default-cost-extension 1.0
  "Extra USD headroom granted by `extend-budget' when cost quota is hit."
  :type 'number
  :group 'lispm)

(defcustom lispm-budget-model-rates
  '(("opus" :input 15.0 :output 75.0 :cache-read 1.5 :cache-write 18.75)
    ("sonnet" :input 3.0 :output 15.0 :cache-read 0.3 :cache-write 3.75)
    ("haiku" :input 0.8 :output 4.0 :cache-read 0.08 :cache-write 1.0)
    ("gpt-4o-mini" :input 0.15 :output 0.6 :cache-read 0.075 :cache-write 0.15)
    ("gpt-4o" :input 2.5 :output 10.0 :cache-read 1.25 :cache-write 2.5)
    ("o3-mini" :input 1.1 :output 4.4 :cache-read 0.55 :cache-write 1.1))
  "Estimated USD rates per 1M tokens matched case-insensitively on model name."
  :type '(alist :key-type string :value-type plist)
  :group 'lispm)

(defcustom lispm-budget-default-rate
  '(:input 3.0 :output 15.0 :cache-read 0.3 :cache-write 3.75)
  "Fallback USD rates per 1M tokens when no `lispm-budget-model-rates' match."
  :type 'plist
  :group 'lispm)

(defvar lispm-budget-day-function nil
  "Optional function returning current `YYYY-MM-DD' string (for testing).")

;;;; Internal turn and allowance state

(defvar lispm-budget--turn-usage (make-hash-table :test #'eq :weakness 'key)
  "Agent -> (TURN INPUT OUTPUT CACHED COST-USD) for the active turn.")

(defvar lispm-budget--allowances (make-hash-table :test #'eq :weakness 'key)
  "Agent -> (:tokens EXTRA-TOKENS :cost-usd EXTRA-USD) granted by restarts.")

;;;; Pure pricing & predicates

(defun lispm-budget-today ()
  "Return the current local calendar day as `YYYY-MM-DD'."
  (if (functionp lispm-budget-day-function)
      (funcall lispm-budget-day-function)
    (format-time-string "%Y-%m-%d")))

(defun lispm-budget-rate-for-model (model)
  "Return rate plist `(:input :output :cache-read :cache-write)' for MODEL."
  (let ((case-fold-search t)
        (name (or model "")))
    (or (cdr (seq-find (lambda (entry)
                         (string-match-p (regexp-quote (car entry)) name))
                       lispm-budget-model-rates))
        lispm-budget-default-rate)))

(defun lispm-budget-estimate-cost (model input output &optional cached cache-write)
  "Estimate USD cost for MODEL given INPUT, OUTPUT, CACHED, and CACHE-WRITE."
  (let* ((rate (lispm-budget-rate-for-model model))
         (in-r (or (plist-get rate :input) 0.0))
         (out-r (or (plist-get rate :output) 0.0))
         (cr-r (or (plist-get rate :cache-read) 0.0))
         (cw-r (or (plist-get rate :cache-write) in-r)))
    (/ (+ (* (max 0 input) in-r)
          (* (max 0 output) out-r)
          (* (max 0 (or cached 0)) cr-r)
          (* (max 0 (or cache-write 0)) cw-r))
       1000000.0)))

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

(defun lispm-budget--add-bucket (plist input output cached cost-usd)
  "Return PLIST with INPUT, OUTPUT, CACHED, and COST-USD added monotonically."
  (let* ((p (copy-sequence plist))
         (in (+ (or (plist-get p :input) 0) input))
         (out (+ (or (plist-get p :output) 0) output))
         (cr (+ (or (plist-get p :cached) 0) cached))
         (usd (+ (or (plist-get p :cost-usd) 0.0) cost-usd)))
    (setq p (plist-put p :input in))
    (setq p (plist-put p :output out))
    (setq p (plist-put p :cached cr))
    (plist-put p :cost-usd usd)))

(defun lispm-budget--update-ledger-file (file day input output cached cost-usd
                                              &optional session-id parent-id)
  "Add usage delta for DAY into FILE via CAS, recording SESSION-ID and PARENT-ID."
  (lispm-budget--cas-mutate-ledger
   file
   (lambda (ledger)
     (let* ((days (copy-sequence (plist-get ledger :days)))
            (entry (cdr (assoc day days)))
            (updated (lispm-budget--add-bucket entry input output cached cost-usd)))
       (when session-id
         (let* ((sessions (copy-sequence (plist-get updated :sessions)))
                (prev (cdr (assoc session-id sessions)))
                (next (lispm-budget--add-bucket prev input output cached cost-usd)))
           (when (or parent-id (plist-get prev :parent))
             (setq next (plist-put next :parent (or parent-id (plist-get prev :parent)))))
           (setf (alist-get session-id sessions nil nil #'equal) next)
           (setq updated (plist-put updated :sessions sessions))))
       (setf (alist-get day days nil nil #'equal) updated)
       ;; Retain at most 90 daily buckets to bound file size cleanly.
       (setq days (seq-take (sort days (lambda (a b) (string> (car a) (car b)))) 90))
       (list :version 1 :days days)))))

;;;; Public accounting & queries

(defun lispm-budget-record-usage (agent usage)
  "Persist response USAGE alist for AGENT across turn and scope ledgers."
  (when (and (lispm-agent-p agent) (consp usage))
    (let* ((in (max 0 (or (alist-get 'input_tokens usage) 0)))
           (out (max 0 (or (alist-get 'output_tokens usage) 0)))
           (cached (max 0 (or (alist-get 'cache_read_input_tokens usage) 0)))
           (cwrite (max 0 (or (alist-get 'cache_creation_input_tokens usage) 0)))
           (model (and (lispm-backend-name agent)
                       (ignore-errors (lispm-agent-model* agent))))
           (usd (lispm-budget-estimate-cost model in out cached cwrite))
           (turn (lispm-agent-turn agent))
           (prev (gethash agent lispm-budget--turn-usage)))
      (when (> (+ in out cached cwrite) 0)
        (if (and prev (eql (nth 0 prev) turn))
            (puthash agent (list turn
                                 (+ (nth 1 prev) in)
                                 (+ (nth 2 prev) out)
                                 (+ (nth 3 prev) cached)
                                 (+ (nth 4 prev) usd))
                     lispm-budget--turn-usage)
          (puthash agent (list turn in out cached usd) lispm-budget--turn-usage))
        (let ((day (lispm-budget-today))
              (sid (lispm-agent-id agent))
              (pid (lispm-agent-parent agent))
              (sys-file (lispm-budget-ledger-file 'system agent))
              (proj-file (lispm-budget-ledger-file 'project agent))
              (role-file (lispm-budget-ledger-file 'role agent)))
          (lispm-budget--update-ledger-file sys-file day in out cached usd sid pid)
          (unless (equal proj-file sys-file)
            (lispm-budget--update-ledger-file proj-file day in out cached usd sid pid))
          (lispm-budget--update-ledger-file role-file day in out cached usd))))))

(defun lispm-budget-usage (scope &optional agent day)
  "Return usage plist `(:input :output :tokens :cached :cost-usd)' for SCOPE.
SCOPE is `turn', `subagent', `project', `role', or `system'.
DAY defaults to `lispm-budget-today'."
  (let ((day (or day (lispm-budget-today))))
    (pcase scope
      ('turn
       (let ((rec (and agent (gethash agent lispm-budget--turn-usage))))
         (if (and rec (eql (nth 0 rec) (lispm-agent-turn agent)))
             (list :input (nth 1 rec) :output (nth 2 rec)
                   :tokens (+ (nth 1 rec) (nth 2 rec))
                   :cached (nth 3 rec) :cost-usd (nth 4 rec))
           (list :input 0 :output 0 :tokens 0 :cached 0 :cost-usd 0.0))))
      ('subagent
       (lispm-budget--subagent-usage agent day))
      ((or 'project 'role 'system)
       (let* ((ledger (lispm-budget--read-ledger (lispm-budget-ledger-file scope agent)))
              (bucket (cdr (assoc day (plist-get ledger :days))))
              (in (or (plist-get bucket :input) 0))
              (out (or (plist-get bucket :output) 0)))
         (list :input in :output out :tokens (+ in out)
               :cached (or (plist-get bucket :cached) 0)
               :cost-usd (or (plist-get bucket :cost-usd) 0.0))))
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
  "Return cumulative daily helper-tree usage plist for helper AGENT on DAY."
  (if (not (and (lispm-agent-p agent) (lispm-agent-parent agent)))
      (list :input 0 :output 0 :tokens 0 :cached 0 :cost-usd 0.0)
    (let* ((ledger (lispm-budget--read-ledger (lispm-budget-ledger-file 'system agent)))
           (sessions (plist-get (cdr (assoc day (plist-get ledger :days))) :sessions))
           (sid (lispm-agent-id agent))
           (tree-root (or (lispm-budget--subagent-root-id sid sessions) sid))
           (in 0) (out 0) (cached 0) (usd 0.0))
      (pcase-dolist (`(,id . ,props) sessions)
        (when (lispm-budget--descends-from-p id tree-root sessions)
          (cl-incf in (or (plist-get props :input) 0))
          (cl-incf out (or (plist-get props :output) 0))
          (cl-incf cached (or (plist-get props :cached) 0))
          (cl-incf usd (or (plist-get props :cost-usd) 0.0))))
      (list :input in :output out :tokens (+ in out) :cached cached :cost-usd usd))))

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
    (:daily-cost-usd
     (cons (lispm-budget-ledger-file (if (lispm-agent-system agent) 'system 'project) agent)
           :daily-cost-usd))
    (:subagent-tokens
     (let* ((file (lispm-budget-ledger-file 'system agent))
            (ledger (lispm-budget--read-ledger file))
            (sessions (plist-get (cdr (assoc day (plist-get ledger :days))) :sessions))
            (sid (lispm-agent-id agent))
            (root (or (lispm-budget--subagent-root-id sid sessions) sid)))
       (cons file (cons :subagent-tokens root))))))

(defun lispm-budget-allowance (agent &optional kind day)
  "Return granted headroom for AGENT on quota KIND (or plist when KIND is nil)."
  (let ((day (or day (lispm-budget-today))))
    (cond
     ((null kind)
      (list :tokens (lispm-budget-allowance agent :daily-project-tokens day)
            :cost-usd (lispm-budget-allowance agent :daily-cost-usd day)))
     ((eq kind :turn-tokens)
      (let ((rec (gethash agent lispm-budget--allowances)))
        (if (and (consp rec) (eql (car rec) (lispm-agent-turn agent)))
            (cdr rec)
          0)))
     (t
      (pcase-let* ((`(,file . ,akey) (lispm-budget--allowance-target agent kind day))
                   (ledger (and file (lispm-budget--read-ledger file)))
                   (bucket (cdr (assoc day (plist-get ledger :days))))
                   (allows (plist-get bucket :allowances)))
        (or (cdr (assoc akey allows #'equal))
            (if (eq kind :daily-cost-usd) 0.0 0)))))))

(defun lispm-budget-grant-allowance (agent &optional extra-tokens extra-usd kind)
  "Grant AGENT additional headroom on quota KIND (default active exceeded kind)."
  (let* ((day (lispm-budget-today))
         (verdict (lispm-budget-check agent))
         (target-kind (or kind
                          (and (lispm-budget-exceeded-p verdict)
                               (plist-get verdict :kind))
                          (if (and extra-usd (null extra-tokens))
                              :daily-cost-usd
                            :daily-project-tokens)))
         (cur (lispm-budget-allowance agent target-kind day))
         (overage (if (and (lispm-budget-exceeded-p verdict)
                           (eq (plist-get verdict :kind) target-kind))
                      (max (if (eq target-kind :daily-cost-usd) 0.0 0)
                           (- (plist-get verdict :used)
                              (plist-get verdict :base-limit)))
                    cur)))
    (if (eq target-kind :turn-tokens)
        (let ((next (+ overage (max 0 (or extra-tokens lispm-budget-default-extension)))))
          (puthash agent (cons (lispm-agent-turn agent) next) lispm-budget--allowances)
          (list :kind target-kind :tokens next))
      (pcase-let* ((`(,file . ,akey) (lispm-budget--allowance-target agent target-kind day))
                   (delta (if (eq target-kind :daily-cost-usd)
                              (max 0.0 (or extra-usd lispm-budget-default-cost-extension))
                            (max 0 (or extra-tokens lispm-budget-default-extension))))
                   (next (+ overage delta)))
        (lispm-budget--cas-mutate-ledger
         file
         (lambda (ledger)
           (let* ((days (copy-sequence (plist-get ledger :days)))
                  (bucket (copy-sequence (cdr (assoc day days))))
                  (allows (copy-sequence (plist-get bucket :allowances))))
             (setf (alist-get akey allows nil nil #'equal) next)
             (setq bucket (plist-put bucket :allowances allows))
             (setf (alist-get day days nil nil #'equal) bucket)
             (list :version 1 :days days))))
        (if (eq target-kind :daily-cost-usd)
            (list :kind target-kind :cost-usd next)
          (list :kind target-kind :tokens next))))))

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
  "Evaluate quota LIMITS (default `lispm-budget-limits') for AGENT.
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
            (let ((base-usd (plist-get limits :daily-cost-usd)))
              (when (and (numberp base-usd) (>= base-usd 0))
                (let* ((scope (if (lispm-agent-system agent) 'system 'project))
                       (used (plist-get (lispm-budget-usage scope agent day) :cost-usd))
                       (extra-usd (lispm-budget-allowance agent :daily-cost-usd day))
                       (limit (+ base-usd extra-usd)))
                  (when (>= used limit)
                    (list :status :exceeded
                          :kind :daily-cost-usd
                          :scope scope
                          :used used
                          :base-limit base-usd
                          :limit limit
                          :message (format "Daily cost budget reached ($%.4f / $%.4f)."
                                           used limit))))))
            '(:status :ok))))))

(defun lispm-budget-summary (agent)
  "Return a concise human-readable daily project/system spend string for AGENT."
  (let* ((scope (if (lispm-agent-system agent) 'system 'project))
         (stats (lispm-budget-usage scope agent)))
    (format "%d tokens ($%.4f) today"
            (plist-get stats :tokens)
            (plist-get stats :cost-usd))))

;;;; Condition & pre-request gate

(defun lispm-budget-restart-extend (agent _condition value)
  "Grant extra token/cost allowance VALUE to AGENT and resume its request."
  (cond
   ((and (consp value) (or (plist-member value :tokens)
                           (plist-member value :cost-usd)))
    (lispm-budget-grant-allowance agent
                                  (plist-get value :tokens)
                                  (plist-get value :cost-usd)))
   ((numberp value)
    (lispm-budget-grant-allowance agent value nil))
   (t
    (lispm-budget-grant-allowance agent nil nil)))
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
  "Gate AGENT's next model request when a configured budget quota is reached."
  (let ((verdict (lispm-budget-check agent)))
    (when (lispm-budget-exceeded-p verdict)
      (lispm-signal agent 'budget-exceeded (plist-get verdict :message))
      t)))

(add-hook 'lispm-usage-functions #'lispm-budget-record-usage)
;; Run after escalation/loop gates so explicit escalations and loops surface first.
(add-hook 'lispm-request-gate-functions #'lispm-budget--request-gate 50)

(provide 'lispm-budget)

;;; lispm-budget.el ends here
