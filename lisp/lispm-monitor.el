;;; lispm-monitor.el --- Trajectory loop detector, stall circuit breaker, and escalate  -*- lexical-binding: t; -*-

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

;; Operational governance for unattended and long-horizon agents (#219):
;;   1. Pure sliding-window loop detector (`lispm-monitor-detect-loop')
;;      catching Period-1 (`A, A, A') and Period-2 (`A, B, A, B, A, B')
;;      tool-call cycles before burning `lispm-max-steps'.
;;   2. Unattended `lispm-every' timer stall circuit breaker suspending
;;      redundant no-op wakeups after `lispm-monitor-stall-limit' idle ticks
;;      and resuming automatically on new activity.
;;   3. First-class `escalate' tool and `escalated' / `loop-detected'
;;      conditions + restarts (`nudge', `escalate', `answer', `abort').
;;
;; Model Basis Proof:
;;   Domain: Intra-turn trajectory convergence, inter-turn timer liveness,
;;   and structured human escalation.
;;   Basis: (lispm-monitor-detect-loop, lispm-monitor-record-step,
;;           lispm-monitor-resume-triggers, escalate).
;;   1. Minimality: Raw `step-limit' cannot separate 30 productive edits from
;;      3 identical failing calls; timer triggers lack progress feedback;
;;      plain-text questions end unattended turns instead of parking in
;;      `lispm-agenda'.
;;   2. Tightness: Loop detection is a pure function over canonical
;;      `(tool-name sha256(canonical-input) error-p)' tuples; stall tracking
;;      counts consecutive zero-effect timer turns; escalation reuses Org
;;      `WAITING Condition: Escalated' headings.
;;   3. Orthogonality: Zero overlap with transport (`lispm-api') or memory
;;      storage (`lispm-memory-store').
;;   4. Canonicity: Single condition/restart representation across chat,
;;      transcript, `lispm-agenda', and crash recovery.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-core)
(require 'lispm-transcript)
(require 'lispm-tools)
(require 'lispm-journal)
(require 'lispm-session)
(require 'lispm-turns)
(require 'lispm-conditions)

;;;; Customization & hooks

(defcustom lispm-monitor-loop-threshold 3
  "Minimum consecutive repetitions triggering `loop-detected'.
Applies to both Period-1 (`A' repeated N times) and Period-2
\(`A, B' repeated N cycles, i.e. 2N steps).  Nil disables detection."
  :type '(choice (const :tag "Disabled" nil) natnum)
  :group 'lispm)

(defcustom lispm-monitor-stall-limit 3
  "Consecutive zero-progress `lispm-every' turns before pausing the timer.
Nil disables automatic stall suspension."
  :type '(choice (const :tag "Disabled" nil) natnum)
  :group 'lispm)

(defvar lispm-monitor-stall-functions nil
  "Abnormal hook run with `(AGENT TRIGGER-NAME STALL-COUNT)' on timer stall.")

;;;; Runtime state tables

(defvar lispm-monitor--trajectories (make-hash-table :test #'eq :weakness 'key)
  "Agent -> plist `(:turn TURN :steps STEPS :gated-len INT)'.")

(defvar lispm-monitor--turn-meta (make-hash-table :test #'eq :weakness 'key)
  "Agent -> plist `(:turn TURN :event EVENT :from FROM :progressed BOOL)'.")

(defvar lispm-monitor--stall-counts (make-hash-table :test #'eq :weakness 'key)
  "Agent -> alist `(TRIGGER-NAME . CONSECUTIVE-NOOP-COUNT)'.")

(defvar lispm-monitor--pending-escalations (make-hash-table :test #'eq :weakness 'key)
  "Agent -> plist `(:turn :call-id :summary :options :severity)' awaiting gate.")

(defconst lispm-monitor--productive-tools
  '("write_file" "edit_file" "edit_definition" "eval_elisp"
    "remember" "forget" "task_add" "task_update" "task_claim"
    "blackboard_write" "workspace_enqueue_merge" "worktree_reconcile"
    "send_message" "ask_agent" "start_agent" "return_value" "escalate")
  "Tool names whose non-error execution constitutes observable turn progress.")

;;;; 1. Pure canonicalization & trajectory loop detector

(defun lispm-monitor-canonicalize-input (object)
  "Return OBJECT with alist keys sorted recursively for deterministic hashing."
  (cond
   ((and (consp object) (consp (car object))
         (cl-every (lambda (kv) (and (consp kv) (or (symbolp (car kv))
                                                    (stringp (car kv)))))
                   object))
    (mapcar (lambda (kv)
              (cons (intern (format "%s" (car kv)))
                    (lispm-monitor-canonicalize-input (cdr kv))))
            (sort (copy-sequence object)
                  (lambda (a b)
                    (string< (format "%s" (car a)) (format "%s" (car b)))))))
   ((consp object)
    (cons (lispm-monitor-canonicalize-input (car object))
          (lispm-monitor-canonicalize-input (cdr object))))
   ((vectorp object)
    (vconcat (mapcar #'lispm-monitor-canonicalize-input object)))
   (t object)))

(defun lispm-monitor-input-hash (input)
  "Return deterministic SHA-256 hex digest of tool INPUT."
  (let ((print-length nil)
        (print-level nil))
    (secure-hash 'sha256
                 (prin1-to-string (lispm-monitor-canonicalize-input input)))))

(defun lispm-monitor-loop-verdict-p (verdict)
  "Return non-nil when VERDICT is a detected loop descriptor plist."
  (and (consp verdict) (memq (plist-get verdict :period) '(1 2)) t))

(defun lispm-monitor--distinct-step-nums (steps)
  "Count distinct model request step numbers across STEPS, when recorded."
  (let ((nums (delq nil (mapcar (lambda (s) (nth 4 s)) steps))))
    (if nums
        (length (delete-dups nums))
      (length steps))))

(defun lispm-monitor-detect-loop (steps &optional threshold)
  "Analyze chronological tool STEPS for Period-1 or Period-2 repetition.
Each element of STEPS is `(TOOL-NAME INPUT-HASH ERROR-P [READ-P STEP-NUM])'.
THRESHOLD defaults to `lispm-monitor-loop-threshold' (clamped >= 2).
Return nil or `(:period 1|2 :count K :tools LIST :error-p BOOL :message STR)'."
  (let ((k (and (or threshold lispm-monitor-loop-threshold)
                (max 2 (or threshold lispm-monitor-loop-threshold))))
        (len (length steps)))
    (when k
      (cond
       ;; Period-1: last K steps match `(NAME HASH ERROR-P)' across >= K model steps.
       ((and (>= len k)
             (let* ((tail (nthcdr (- len k) steps))
                    (sig (lambda (s) (list (nth 0 s) (nth 1 s) (nth 2 s))))
                    (first (car tail))
                    (first-sig (funcall sig first)))
               (and (>= (lispm-monitor--distinct-step-nums tail) k)
                    (cl-every (lambda (s) (equal (funcall sig s) first-sig))
                              (cdr tail))
                    (list :period 1
                          :count k
                          :tools (list (nth 0 first))
                          :error-p (nth 2 first)
                          :message
                          (format "Repeated identical %s%s `%s' %d times in a row."
                                  (if (nth 2 first) "failing " "")
                                  "tool call"
                                  (nth 0 first) k))))))
       ;; Period-2: last 2K steps alternate `(A, B, A, B, ...)' across >= K model steps.
       ((and (>= len (* 2 k))
             (let* ((tail (nthcdr (- len (* 2 k)) steps))
                    (sig (lambda (s) (list (nth 0 s) (nth 1 s) (nth 2 s))))
                    (a (nth 0 tail))
                    (b (nth 1 tail))
                    (sig-a (funcall sig a))
                    (sig-b (funcall sig b))
                    (ok (and (not (equal sig-a sig-b))
                             (>= (lispm-monitor--distinct-step-nums tail) k))))
               (cl-loop for s in tail
                        for idx from 0
                        always (and ok (equal (funcall sig s)
                                              (if (cl-evenp idx) sig-a sig-b)))
                        finally return
                        (when ok
                          (list :period 2
                                :count k
                                :tools (list (nth 0 a) (nth 0 b))
                                :error-p (or (nth 2 a) (nth 2 b))
                                :message
                                (format "Repeated alternating cycle `%s -> %s' %d times."
                                        (nth 0 a) (nth 0 b) k)))))))))))

(defun lispm-monitor-record-step (agent tool-name input errorp &optional read-p)
  "Append completed `(TOOL-NAME INPUT ERRORP READ-P)' step to AGENT's window."
  (unless (equal tool-name "escalate")
    (let* ((turn (lispm-agent-turn agent))
           (step-num (lispm-agent-steps agent))
           (cur (gethash agent lispm-monitor--trajectories))
           (steps (if (and cur (eql (plist-get cur :turn) turn))
                      (plist-get cur :steps)
                    nil))
           (step (list tool-name
                       (lispm-monitor-input-hash input)
                       (and errorp t)
                       (and read-p t)
                       step-num))
           (next (append steps (list step))))
      (puthash agent
               (list :turn turn
                     :steps next
                     :gated-len (if (and cur (eql (plist-get cur :turn) turn))
                                    (or (plist-get cur :gated-len) 0)
                                  0))
               lispm-monitor--trajectories))))

(defun lispm-monitor-clear-loop-window (agent)
  "Clear AGENT's current intra-turn loop window after a corrective `nudge'."
  (puthash agent (list :turn (lispm-agent-turn agent) :steps nil :gated-len 0)
           lispm-monitor--trajectories))

;;;; 2. Unattended `lispm-every' stall circuit breaker

(defun lispm-monitor--timer-trigger (agent event-name)
  "Return the timer trigger plist on AGENT matching EVENT-NAME, or nil."
  (and (stringp event-name)
       (seq-find (lambda (tr)
                   (and (equal (plist-get tr :name) event-name)
                        (or (plist-get tr :timer)
                            (plist-get tr :seconds)
                            (plist-get tr :stalled))))
                 (lispm-agent-triggers agent))))

(defun lispm-monitor--note-turn-meta (agent)
  "Capture current turn `:event' / `:from' metadata for AGENT when missing."
  (when (lispm-agent-p agent)
    (let* ((turn (lispm-agent-turn agent))
           (cur (gethash agent lispm-monitor--turn-meta))
           (entry (lispm-agent-entry agent)))
      (unless (and cur (eql (plist-get cur :turn) turn))
        (let ((event (plist-get entry :event))
              (from (plist-get entry :from)))
          (puthash agent (list :turn turn :event event :from from :progressed nil)
                   lispm-monitor--turn-meta)
          ;; Non-timer activity wakes any previously stalled `lispm-every' timers.
          (unless (and event (lispm-monitor--timer-trigger agent event))
            (lispm-monitor-resume-triggers agent)))))))

(defun lispm-monitor--mark-progress (agent)
  "Mark AGENT's active turn as having produced observable progress."
  (when (lispm-agent-p agent)
    (lispm-monitor--note-turn-meta agent)
    (when-let* ((cur (gethash agent lispm-monitor--turn-meta)))
      (puthash agent (plist-put (copy-sequence cur) :progressed t)
               lispm-monitor--turn-meta))))

(defun lispm-monitor-turn-progressed-p (agent &optional turn)
  "Return non-nil when AGENT's TURN produced file, task, memory, or msg work."
  (let* ((turn (or turn (lispm-agent-turn agent)))
         (meta (gethash agent lispm-monitor--turn-meta))
         (snap (alist-get turn (lispm-agent-snapshots agent))))
    (or (and meta (eql (plist-get meta :turn) turn) (plist-get meta :progressed))
        (and (alist-get turn (lispm-agent-journal agent)) t)
        (and (plist-get snap :after) t))))

(defun lispm-monitor--suspend-trigger (agent trigger count)
  "Pause timer TRIGGER of AGENT after COUNT consecutive no-op turns."
  (let ((name (plist-get trigger :name)))
    (when-let* ((timer (plist-get trigger :timer)))
      (cancel-timer timer))
    (setf (lispm-agent-triggers agent)
          (mapcar (lambda (tr)
                    (if (equal (plist-get tr :name) name)
                        (let ((copy (copy-sequence tr)))
                          (setq copy (plist-put copy :timer nil))
                          (setq copy (plist-put copy :stalled t))
                          (plist-put copy :stall-count count))
                      tr))
                  (lispm-agent-triggers agent)))
    ;; Drop any already-coalesced pending inbox event for the stalled timer.
    (setf (lispm-agent-inbox agent)
          (seq-remove (lambda (e) (equal (plist-get e :event) name))
                      (lispm-agent-inbox agent)))
    (lispm-inbox-save agent)
    (lispm-session-record-event
     agent "monitor"
     (format "Paused timer `%s' after %d consecutive zero-progress turns."
             name count))
    (lispm-save-session agent)
    (lispm-emit-change agent '(triggers status)
                       (list :type 'trigger-stalled :trigger name :count count))
    (run-hook-with-args 'lispm-monitor-stall-functions agent name count)))

(defun lispm-monitor-resume-triggers (agent &optional name)
  "Resume stalled `lispm-every' timer triggers on AGENT (matching NAME or all).
Return the list of resumed trigger names."
  (let ((agent (lispm-get-agent agent))
        resumed)
    (setf (lispm-agent-triggers agent)
          (mapcar (lambda (tr)
                    (let ((tr-name (plist-get tr :name))
                          (secs (plist-get tr :seconds))
                          (prompt (plist-get tr :prompt)))
                      (if (and (plist-get tr :stalled)
                               secs
                               (or (null name) (equal tr-name name)))
                          (let ((copy (copy-sequence tr)))
                            (push tr-name resumed)
                            (setf (alist-get tr-name
                                             (gethash agent lispm-monitor--stall-counts)
                                             nil nil #'equal)
                                  0)
                            (setq copy (plist-put copy :stalled nil))
                            (setq copy (plist-put copy :stall-count 0))
                            (plist-put
                             copy :timer
                             (run-at-time
                              secs secs
                              (lambda ()
                                (lispm-tell agent
                                            (if (functionp prompt) (funcall prompt) prompt)
                                            :event tr-name)))))
                        tr)))
                  (lispm-agent-triggers agent)))
    (when resumed
      (lispm-emit-change agent '(triggers status)
                         (list :type 'triggers-resumed :triggers (nreverse resumed))))
    resumed))

(defun lispm-monitor-stall-count (agent trigger-name)
  "Return current consecutive no-op count for AGENT's TRIGGER-NAME."
  (or (alist-get trigger-name (gethash agent lispm-monitor--stall-counts)
                 nil nil #'equal)
      0))

;;;; 3. `escalate' tool, conditions, and restarts

(defun lispm-monitor--format-escalation (summary options severity)
  "Format escalation body text from SUMMARY, OPTIONS list, and SEVERITY."
  (concat (format "[%s] %s" (or severity "medium") (string-trim summary))
          (if options
              (concat "\nOptions:\n"
                      (string-join
                       (cl-loop for opt in options
                                for idx from 1
                                collect (format "%d. %s" idx opt))
                       "\n"))
            "")))

(defun lispm-monitor-escalation-options (condition)
  "Extract option strings recorded in CONDITION's message body, if any."
  (let ((msg (or (plist-get condition :message) ""))
        opts)
    (when (string-match "\nOptions:\n\\(\\(?:.\\|\n\\)+\\)\\'" msg)
      (dolist (line (split-string (match-string 1 msg) "\n" t))
        (when (string-match "\\`[0-9]+\\. \\(.+\\)\\'" line)
          (push (match-string 1 line) opts))))
    (nreverse opts)))

(defun lispm-monitor-queue-escalation (agent summary &optional options severity)
  "Queue an `escalated' condition for AGENT with SUMMARY, OPTIONS, SEVERITY."
  (when (and (lispm-agent-p agent) (lispm-agent-parent agent))
    (signal 'lispm-monitor-error
            (list (format "Subagents may not escalate directly to the human; report the blocker and options back to parent session %s."
                          (lispm-agent-parent agent)))))
  (let* ((opts (seq-remove #'string-blank-p
                           (mapcar (lambda (x) (string-trim (format "%s" x)))
                                   (append options nil))))
         (sev (if (member severity '("low" "medium" "high")) severity "medium")))
    (puthash agent
             (list :turn (lispm-agent-turn agent)
                   :call-id lispm-current-call
                   :summary summary
                   :options opts
                   :severity sev)
             lispm-monitor--pending-escalations)
    "Escalation recorded; waiting for human guidance."))

(defun lispm-monitor--subagent-action (agent tool _input)
  "Direct subagents to report blockers to their parent instead of `escalate'."
  (when (and (lispm-agent-p agent)
             (lispm-agent-parent agent)
             (equal (lispm-tool-name tool) "escalate"))
    (cons 'deny
          (format "%s is a delegated subagent; report the ambiguity and options back to parent session %s instead of calling `escalate`."
                  (lispm-agent-name agent)
                  (lispm-agent-parent agent)))))

(add-hook 'lispm-tool-action-functions #'lispm-monitor--subagent-action)

(lispm-deftool escalate
    ((summary string "Concise summary of the decision, risk, or ambiguity.")
     (options array "Optional candidate options for the human to choose from."
              :optional t :items ((type . "string")))
     (severity string "Urgency level (default \"medium\")."
               :optional t :enum ("low" "medium" "high")))
  "Pause an unattended or autonomous turn and park it in `lispm-agenda' for
human guidance.  Use in background, timer, or autonomous runs when facing
high-risk irreversible actions or ambiguous requirements; in normal
interactive chat, ask the user directly in your reply instead."
  :permission read
  :deferred t
  :keywords '("human guidance" "unattended blocker" "pause turn")
  :concurrency 'editor
  (lispm-monitor-queue-escalation lispm-current-agent summary options severity))

(defun lispm-monitor-read-escalation-answer (agent)
  "Interactively read guidance for AGENT's pending `escalated' condition."
  (let* ((cond (lispm-asked-condition agent))
         (opts (and cond (lispm-monitor-escalation-options cond)))
         (raw (if opts
                  (completing-read (lispm-tr "Guidance for the agent: ") opts nil nil)
                (read-string (lispm-tr "Guidance for the agent: ")))))
    (when (string-blank-p raw)
      (user-error "%s" (lispm-tr "No guidance given")))
    (string-trim raw)))

(defun lispm-monitor--deliver-to-escalate-call (agent condition answer-text)
  "Rewrite the latest assistant step's pending `escalate' result before CONDITION.
Return non-nil only when the immediately preceding `* Assistant' section
contains an unanswered `escalate' call; never mutate earlier steps."
  (let ((marker (plist-get condition :marker))
        updated)
    (when (and (markerp marker) (marker-buffer marker))
      (lispm-in-session agent
        (save-excursion
          (let* ((turn-floor
                  (or (and (consp lispm-session-turn-start)
                           (eql (car lispm-session-turn-start) (lispm-agent-turn agent))
                           (markerp (cdr lispm-session-turn-start))
                           (marker-position (cdr lispm-session-turn-start)))
                      (save-excursion
                        (goto-char marker)
                        (if (re-search-backward
                             (lispm-transcript-heading-regexp 'user 'message 'event)
                             nil t)
                            (match-beginning 0)
                          (point-min)))))
                 (step-floor
                  (save-excursion
                    (goto-char marker)
                    (when (re-search-backward
                           (lispm-transcript-heading-regexp 'assistant)
                           turn-floor t)
                      (match-beginning 0)))))
            (when step-floor
              (goto-char marker)
              (when (re-search-backward "^:TOOL:[ \t]+escalate[ \t]*$" step-floor t)
                (when (re-search-backward "^\\*\\* " step-floor t)
                  (let* ((call-beg (point))
                         (call-end (lispm-transcript-subtree-end call-beg 2)))
                    (when (re-search-forward "^\\*\\*\\* \\(?:Result\\|Error\\)[ \t]*$"
                                             call-end t)
                      (let* ((res-beg (match-beginning 0))
                             (res-end (min call-end
                                           (lispm-transcript-subtree-end res-beg 3)))
                             (cur-text (buffer-substring-no-properties res-beg res-end))
                             (dir (and buffer-file-name
                                       (file-name-directory buffer-file-name))))
                        (when (string-search
                               "Escalation recorded; waiting for human guidance."
                               cur-text)
                          (delete-region res-beg res-end)
                          (goto-char res-beg)
                          (insert (lispm-transcript-result answer-text nil nil dir))
                          (setq updated t))))))))))))
    updated))

(defun lispm-monitor-restart-answer (agent condition value)
  "Deliver human guidance VALUE to AGENT and resume its turn from CONDITION."
  (let ((guidance (format "Human guidance: %s" (string-trim (format "%s" value)))))
    (if (lispm-monitor--deliver-to-escalate-call agent condition guidance)
        (progn
          (lispm-save-session agent)
          (lispm-turns-request agent))
      (lispm-conditions-tell-for-user agent guidance))))

(defun lispm-monitor-restart-nudge (agent condition _value)
  "Clear AGENT's loop window, inject a corrective hint for CONDITION, and retry."
  (lispm-monitor-clear-loop-window agent)
  (lispm-conditions-tell-for-user
   agent
   (format "Loop monitor (%s) Do not repeat the same tool call and arguments. \
Re-examine your assumptions, try a distinct approach, or %s if blocked."
           (plist-get condition :message)
           (if (lispm-agent-parent agent)
               (format "report the blocker back to parent session %s"
                       (lispm-agent-parent agent))
             "call `escalate` (which `search_tools` finds)"))))

(defun lispm-monitor-restart-escalate (agent condition _value)
  "Park AGENT at an `escalated' condition from `loop-detected' CONDITION."
  (lispm-monitor-clear-loop-window agent)
  (lispm-signal agent 'escalated
                (format "[high] Loop escalation: %s" (plist-get condition :message))))

(lispm-define-condition-type
 'loop-detected
 :title (lispm-tr-noop "Repeated tool loop detected")
 :restarts `((nudge
              ,(lispm-tr-noop "Inject a corrective hint and continue")
              lispm-monitor-restart-nudge)
             (escalate
              ,(lispm-tr-noop "Pause for human guidance")
              lispm-monitor-restart-escalate)
             (abort
              ,(lispm-tr-noop "Stop here")
              lispm-conditions-restart-abort)))

(lispm-define-condition-type
 'escalated
 :title (lispm-tr-noop "Escalated")
 :restarts `((answer
              ,(lispm-tr-noop "Reply with guidance and continue")
              lispm-monitor-restart-answer
              lispm-monitor-read-escalation-answer)
             (abort
              ,(lispm-tr-noop "Stop here")
              lispm-conditions-restart-abort)))

;;;; 4. Runtime hooks & request gates

(defun lispm-monitor--on-tool-call (agent phase tool input _result errorp)
  "Track intra-turn tool steps and progress for AGENT on TOOL PHASE."
  (when (and (lispm-agent-p agent) (eq phase 'finish) (lispm-tool-p tool))
    (let ((name (lispm-tool-name tool))
          (read-p (eq (lispm-tool-permission tool) 'read)))
      (lispm-monitor-record-step agent name input errorp read-p)
      (when (and (not errorp) (member name lispm-monitor--productive-tools))
        (lispm-monitor--mark-progress agent)))))

(defun lispm-monitor--on-buffer-change (_buffer _old _new)
  "Mark turn progress when `lispm-current-agent' modifies a buffer."
  (when (lispm-agent-p lispm-current-agent)
    (lispm-monitor--mark-progress lispm-current-agent)))

(defun lispm-monitor--on-change (subject fields _event)
  "Capture turn metadata when SUBJECT (`lispm-agent') begins a new turn."
  (when (and (lispm-agent-p subject) (memq 'turn fields))
    (lispm-monitor--note-turn-meta subject)))

(defun lispm-monitor--apply-stall-check (agent turn name)
  "Update stall counter for AGENT's timer NAME after TURN snapshot settles."
  (when-let* ((trigger (lispm-monitor--timer-trigger agent name)))
    (let* ((progressed (lispm-monitor-turn-progressed-p agent turn))
           (alist (copy-sequence (gethash agent lispm-monitor--stall-counts)))
           (next-count (if progressed
                           0
                         (1+ (or (alist-get name alist nil nil #'equal) 0)))))
      (setf (alist-get name alist nil nil #'equal) next-count)
      (puthash agent alist lispm-monitor--stall-counts)
      (when (and (not progressed)
                 lispm-monitor-stall-limit
                 (>= next-count (max 1 lispm-monitor-stall-limit)))
        (lispm-monitor--suspend-trigger agent trigger next-count)))))

(defun lispm-monitor--on-turn-end (agent _reply)
  "Update `lispm-every' stall counters when AGENT finishes a turn."
  (let* ((turn (lispm-agent-turn agent))
         (meta (gethash agent lispm-monitor--turn-meta))
         (event (and meta (eql (plist-get meta :turn) turn)
                     (plist-get meta :event)))
         (trigger (and event (lispm-monitor--timer-trigger agent event))))
    (remhash agent lispm-monitor--pending-escalations)
    (when trigger
      (let ((name (plist-get trigger :name)))
        (if (and (not (lispm-monitor-turn-progressed-p agent turn))
                 (lispm-journal-busy-p agent))
            (lispm-journal-on-ready
             agent (lambda () (lispm-monitor--apply-stall-check agent turn name)))
          (lispm-monitor--apply-stall-check agent turn name))))))

(defun lispm-monitor--request-gate (agent)
  "Pre-request gate checking pending `escalate' calls and tool-call loops."
  (lispm-monitor--note-turn-meta agent)
  (let ((esc (gethash agent lispm-monitor--pending-escalations)))
    (cond
     ((and esc (eql (plist-get esc :turn) (lispm-agent-turn agent)))
      (remhash agent lispm-monitor--pending-escalations)
      (lispm-signal agent 'escalated
                    (lispm-monitor--format-escalation
                     (plist-get esc :summary)
                     (plist-get esc :options)
                     (plist-get esc :severity)))
      t)
     (t
      (remhash agent lispm-monitor--pending-escalations)
      (let* ((traj (gethash agent lispm-monitor--trajectories))
             (steps (and traj (eql (plist-get traj :turn) (lispm-agent-turn agent))
                         (plist-get traj :steps)))
             (len (length steps))
             (gated (or (plist-get traj :gated-len) 0))
             (verdict (and (> len gated) (lispm-monitor-detect-loop steps))))
        (when (lispm-monitor-loop-verdict-p verdict)
          (puthash agent (plist-put (copy-sequence traj) :gated-len len)
                   lispm-monitor--trajectories)
          (lispm-signal agent 'loop-detected (plist-get verdict :message))
          t))))))

(add-hook 'lispm-tool-call-functions #'lispm-monitor--on-tool-call)
(add-hook 'lispm-buffer-change-functions #'lispm-monitor--on-buffer-change)
(add-hook 'lispm-change-functions #'lispm-monitor--on-change)
(add-hook 'lispm-turn-end-functions #'lispm-monitor--on-turn-end)
(add-hook 'lispm-request-gate-functions #'lispm-monitor--request-gate 10)

(provide 'lispm-monitor)

;;; lispm-monitor.el ends here
