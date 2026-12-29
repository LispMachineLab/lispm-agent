;;; lispm-agents-roster.el --- Live agent data and change notifications  -*- lexical-binding: t; -*-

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

;; A roster reads only live buffers and already known session metadata.
;; The inspector reads work and mailbox contents separately, on demand.
;; Changes collect until the next event-loop turn; message events keep
;; their order even when several changes cause just one notification.

;;; Code:

(require 'lispm-agents)
(require 'lispm-inspect)
(require 'lispm-agents-bridge)

(defvar lispm-agents-roster-change-functions nil
  "Abnormal hook run with (KEYS FIELDS EVENT) after roster changes.
KEYS are stable (KIND SESSION-ID) keys, including departed agents;
FIELDS name changed record fields or lazy work, such as `calls' and
`turn'.  EVENT is nil or a plist with :events,
the ordered events collected together, each with a unique :sequence.
Message events carry :id, :from, :to and :request-id when known.
Changes in one command, timer or process output are collected by a
single zero-delay timer, never an idle or repeating timer.  Observers
read `lispm-agents-roster' again, or its lazy details for an inspector.")

(defun lispm-agents-roster-notify (subject fields &optional event)
  "Report changes to SUBJECT's FIELDS, with optional one-shot EVENT.
SUBJECT is an agent, buffer, stable (KIND SESSION-ID) key, or nil when
the affected agents must be found by comparing snapshots.  FIELDS is
a list of symbols naming record fields; nil asks only for comparison.
EVENT is a plist, as `lispm-agents-roster-change-functions' describes.
Delegates to `lispm-emit-change' for registered observers."
  (when lispm-agents-roster-change-functions
    (lispm-emit-change subject fields event)))

(cl-defstruct (lispm-agents-roster--index
               (:constructor lispm-agents-roster--make-index) (:copier nil))
  "The identity and relation indexes shared by one snapshot."
  buffers                    ; live buffers, most recently used first
  keys                       ; buffer -> stable key, or nil while unknown
  by-key                     ; stable key -> buffer
  agents                     ; runtime agent, including bridge proxies -> buffer
  names                      ; agent name, peer name or LispM session id -> buffer
  parents                    ; bridge proxy session id -> terminal buffer
  sessions                   ; buffer -> already known session metadata
  archived                   ; effective archive keys for this live graph
  waits)                     ; buffer -> wait and request plist

(defvar lispm-agents-roster--index nil
  "The index shared during a snapshot, or nil outside it.")

(defvar-local lispm-agents-roster--terminal-data nil
  "The last status and mailbox summary observed for this terminal.")

(defun lispm-agents-roster--buffer-agent (buffer)
  "Return the native LispM agent of BUFFER, whether a session or a chat."
  (or (buffer-local-value 'lispm-session-agent buffer)
      (and (boundp 'lispm-chat-agent)
           (buffer-local-value 'lispm-chat-agent buffer))))

(defun lispm-agents-roster--agent (buffer)
  "Return the LispM agent acting in BUFFER, if any.
A terminal's bridge agent carries its delegations, but is never a
separate roster entry."
  (or (lispm-agents-roster--buffer-agent buffer)
      (lispm-agents-bridge-existing-agent buffer)))

(defun lispm-agents-roster--buffer-key (buffer)
  "Return BUFFER's known stable key without consulting a session reader."
  (let* ((agent (lispm-agents-roster--buffer-agent buffer))
         (kind (lispm-agents-of-buffer buffer))
         (id (if agent (lispm-agent-id agent)
               (buffer-local-value 'lispm-agents-buffer-session-id buffer))))
    (when (and kind id) (list kind id))))

(defun lispm-agents-roster-key (subject)
  "Return SUBJECT's stable (KIND SESSION-ID) key, or nil if unknown.
SUBJECT is an agent, buffer or a key already formed.  A fresh terminal
has no key until its session id is learned; no temporary identity is
invented for it.  This never asks a session reader to scan files."
  (cond ((lispm-principal-p subject)
         (let ((buffer (if lispm-agents-roster--index
                           (gethash subject (lispm-agents-roster--index-agents lispm-agents-roster--index))
                         (or (and (lispm-agent-p subject)
                                  (lispm-agents-buffer-p (lispm-agent-buffer subject))
                                  (lispm-agent-buffer subject))
                             (and (lispm-agent-p subject)
                                  (lispm-agents-buffer-p (lispm-agent-view subject))
                                  (lispm-agent-view subject))
                             (seq-find (lambda (buffer)
                                         (or (eq subject (lispm-agents-roster--buffer-agent buffer))
                                             (eq subject (lispm-agents-bridge-existing-agent buffer))))
                                       (lispm-agents-live-buffers))))))
           (if (buffer-live-p buffer) (lispm-agents-roster-key buffer)
             (when (lispm-principal-id subject) (list 'lispm (lispm-principal-id subject))))))
        ((buffer-live-p subject)
         (if lispm-agents-roster--index
             (gethash subject (lispm-agents-roster--index-keys lispm-agents-roster--index))
           (lispm-agents-roster--buffer-key subject)))
        ((and (consp subject) (symbolp (car subject))
              (stringp (cadr subject)) (null (cddr subject)))
         (copy-sequence subject))))

(defun lispm-agents-roster-buffer (key)
  "Return the live, unarchived buffer identified by KEY, or nil."
  (when key
    (let* ((index (or lispm-agents-roster--index
                      (lispm-agents-roster--build-index (lispm-agents-live-buffers))))
           (buffer (gethash key (lispm-agents-roster--index-by-key index))))
      (unless (gethash (lispm-agents-session-key (list :agent (car key) :id (cadr key)))
                       (lispm-agents-roster--index-archived index))
        buffer))))

(defun lispm-agents-roster--named-key (name)
  "Return the known key of agent or peer NAME for a source notification."
  (when name
    (if lispm-agents-roster--index
        (when-let* ((buffer (gethash (format "%s" name)
                                     (lispm-agents-roster--index-names lispm-agents-roster--index))))
          (lispm-agents-roster-key buffer))
      (if-let* ((agent (lispm-get-agent name t)))
          (lispm-agents-roster-key agent)
        (when-let* ((buffer (seq-find
                            (lambda (buffer)
                              (equal (format "%s" name)
                                     (lispm-agents-bridge-existing-name buffer)))
                            (lispm-agents-live-buffers))))
          (lispm-agents-roster-key buffer))))))

(defun lispm-agents-roster--build-index (buffers)
  "Index the identities and relations of BUFFERS once for a snapshot."
  (let* ((index (lispm-agents-roster--make-index
                 :buffers buffers :keys (make-hash-table :test #'eq)
                 :by-key (make-hash-table :test #'equal) :agents (make-hash-table :test #'eq)
                 :names (make-hash-table :test #'equal) :parents (make-hash-table :test #'equal)
                 :sessions (make-hash-table :test #'eq)
                 :waits (make-hash-table :test #'eq)))
         (names (lispm-agents-roster--index-names index)))
    (dolist (buffer buffers)
      (let ((key (lispm-agents-roster--buffer-key buffer))
            (agent (lispm-agents-roster--agent buffer)))
        (puthash buffer key (lispm-agents-roster--index-keys index))
        (when key
          (puthash key buffer (lispm-agents-roster--index-by-key index))
          (puthash buffer (or (lispm-agents-known-session (car key) (cadr key))
                              (buffer-local-value 'lispm-agents-buffer-session buffer))
                   (lispm-agents-roster--index-sessions index)))
        (when agent
          (puthash agent buffer (lispm-agents-roster--index-agents index))
          (puthash (symbol-name (lispm-principal-name agent)) buffer names)
          (when (lispm-principal-id agent) (puthash (lispm-principal-id agent) buffer names)))
        (when-let* ((name (lispm-agents-bridge-existing-name buffer)))
          (puthash name buffer names))
        (when-let* ((proxy (lispm-agents-bridge-existing-agent buffer)))
          (puthash (lispm-principal-id proxy) buffer (lispm-agents-roster--index-parents index)))))
    (setf (lispm-agents-roster--index-archived index) (lispm-agents-roster--archive-index index))
    (lispm-agents-roster--build-wait-index index)
    index))

(defun lispm-agents-roster--archive-index (index)
  "Resolve archives from INDEX's live parents without scanning transcripts.
Overlay known live relations on the last full session graph for this
snapshot only; a partial roster must not erase historical parent links."
  (let (sessions bridges)
    (dolist (buffer (lispm-agents-roster--index-buffers index))
      (when-let* ((key (gethash buffer (lispm-agents-roster--index-keys index))))
        (let* ((agent (lispm-agents-roster--buffer-agent buffer))
               (session (gethash buffer (lispm-agents-roster--index-sessions index)))
               (parent (if agent (lispm-agent-parent agent) (plist-get session :parent)))
               (proxy (and parent agent (gethash parent (lispm-agents-roster--index-parents index))))
               (parent-key (and proxy (gethash proxy (lispm-agents-roster--index-keys index)))))
          ;; Unknown terminal metadata cannot clear a cached relation.
          (when (or agent session)
            (push (list :agent (car key) :id (cadr key) :parent parent) sessions))
          (when parent-key
            (push (cons (lispm-agents-session-key (list :agent (car key) :id (cadr key)))
                        (lispm-agents-session-key (list :agent (car parent-key) :id (cadr parent-key))))
                  bridges)))))
    (lispm-agents-archive-map sessions :extra-edges bridges)))

(defun lispm-agents-roster--add-wait (index buffer field value)
  "Add VALUE to BUFFER's relation FIELD in INDEX, ignoring unknown values."
  (when (and buffer value)
    (let* ((table (lispm-agents-roster--index-waits index))
           (record (gethash buffer table))
           (values (plist-get record field)))
      (unless (member value values)
        (puthash buffer (plist-put record field (cons value values)) table)))))

(defun lispm-agents-roster--build-wait-index (index)
  "Index each delegation, inbox and peer request once in INDEX."
  (let ((lispm-agents-roster--index index)
        (names (lispm-agents-roster--index-names index))
        (agents (lispm-agents-roster--index-agents index)))
    (dolist (buffer (lispm-agents-roster--index-buffers index))
      (when-let* ((agent (lispm-agents-roster--agent buffer)))
        (dolist (target (lispm-principal-waiting-on agent))
          (lispm-agents-roster--add-wait index buffer :waits-on (lispm-agents-roster-key target))
          (lispm-agents-roster--add-wait index (gethash target agents) :waited-on-by
                                        (lispm-agents-roster-key buffer)))
        (when (and (lispm-agent-p agent) (lispm-agents-roster--buffer-agent buffer))
          (dolist (entry (cons (lispm-agent-entry agent)
                              (append (lispm-agent-inbox agent) (lispm-agent-suspended agent))))
            (when-let* ((id (or (plist-get entry :request-id) (plist-get entry :reply-to))))
              (lispm-agents-roster--add-wait index buffer :request-ids id)
              (lispm-agents-roster--add-wait
               index (gethash (format "%s" (plist-get entry :from)) names) :request-ids id))))))
    (dolist (request (lispm-collab-pending-requests))
      (let* ((metadata (nth 3 request))
             (from (gethash (format "%s" (plist-get metadata :from)) names))
             (to (gethash (format "%s" (or (plist-get metadata :to) (nth 1 request))) names)))
        (lispm-agents-roster--add-wait index from :request-ids (car request))
        (lispm-agents-roster--add-wait index to :request-ids (car request))
        (when to (lispm-agents-roster--add-wait index from :waits-on (lispm-agents-roster-key to)))
        (when from (lispm-agents-roster--add-wait index to :waited-on-by (lispm-agents-roster-key from)))))
    (maphash (lambda (buffer record)
               (dolist (field '(:waits-on :waited-on-by :request-ids))
                 (setq record (plist-put record field (nreverse (plist-get record field)))))
               (puthash buffer record (lispm-agents-roster--index-waits index)))
             (lispm-agents-roster--index-waits index))))

(defun lispm-agents-roster-waits (buffer)
  "Return BUFFER's :waits-on, :waited-on-by and :request-ids.
A snapshot builds the relation index once.  A standalone inspector
builds a fresh index so settled requests never remain cached."
  (let ((index (or lispm-agents-roster--index
                   (lispm-agents-roster--build-index (lispm-agents-live-buffers)))))
    (or (gethash buffer (lispm-agents-roster--index-waits index))
        (list :waits-on nil :waited-on-by nil :request-ids nil))))

(defun lispm-agents-roster--record (buffer)
  "Return the cheap roster record of live agent BUFFER, or nil if archived."
  (let* ((kind (lispm-agents-of-buffer buffer))
         (key (lispm-agents-roster-key buffer))
         (agent (lispm-agents-roster--buffer-agent buffer))
         (session (gethash buffer (lispm-agents-roster--index-sessions lispm-agents-roster--index)))
         (parent (if agent (lispm-agent-parent agent) (plist-get session :parent)))
         (parent-proxy (and parent agent
                            (gethash parent (lispm-agents-roster--index-parents lispm-agents-roster--index))))
         (character (and agent (lispm-agent-character agent)
                         (lispm-get-character (lispm-agent-character agent) t)))
         (props (lispm-agents-props kind))
         (status (lispm-agents-buffer-status buffer))
         (mailbox (if agent
                      (list :handling (and (lispm-agent-entry agent) t)
                            :queued (length (lispm-agent-inbox agent)))
                    (lispm-agents-bridge-mailbox-summary buffer))))
    (unless (and key (gethash (lispm-agents-session-key (list :agent kind :id (cadr key)))
                              (lispm-agents-roster--index-archived lispm-agents-roster--index)))
      (when (and lispm-agents-roster-change-functions (not agent)
                 (null (buffer-local-value 'lispm-agents-roster--terminal-data buffer)))
        (with-current-buffer buffer
          (setq lispm-agents-roster--terminal-data
                (lispm-inspect-copy-data (list :status status :mailbox mailbox)))))
      (append
       (list :key key :buffer buffer
             :name (if agent (symbol-name (lispm-agent-name agent))
                     (lispm-agents-buffer-label buffer))
             :kind kind
             :root (or (plist-get session :cwd)
                       (if agent (lispm-agent-root agent)
                         (buffer-local-value 'default-directory buffer)))
             :parent (if parent-proxy (lispm-agents-roster-key parent-proxy)
                       (and parent (list kind parent)))
             :alive (and (lispm-agents-alive-p buffer) t)
             :running (lispm-agents-running-p buffer)
             :status status
             :character (and agent (lispm-agent-character agent))
             :character-name (and character (lispm-character-title character))
             :app-character (and character (lispm-character-skill character) t)
             :avatar (and character (lispm-character-avatar character))
             :mailbox mailbox
             :actions (if agent '(tell send approve approve-all deny abort open-chat)
                        (append (when (or (plist-get props :ready) (plist-get props :deliver))
                                  '(send))
                                '(open-chat))))
       (lispm-agents-roster-waits buffer)))))

(defvar-local lispm-agents-roster--child-scan-pos nil
  "Buffer position up to which transcript child records were scanned.")

(defvar-local lispm-agents-roster--child-scan-tick nil
  "Modified-chars tick at the last transcript child scan.")

(defvar-local lispm-agents-roster--child-scan-records nil
  "Cached list of `(CHILD-ID . CHILD-NAME)' discovered in the current transcript.")

(defun lispm-agents-roster--scan-buffer-children (tbuf)
  "Return `(CHILD-ID . CHILD-NAME)' entries discovered in transcript TBUF.
Maintains incremental buffer-local scan state so unchanged buffers run in O(1)."
  (with-current-buffer tbuf
    (save-excursion
      (save-restriction
        (widen)
        (let ((max-pos (point-max))
              (tick (buffer-chars-modified-tick)))
          (if (and (integerp lispm-agents-roster--child-scan-pos)
                   (= lispm-agents-roster--child-scan-pos max-pos)
                   (eql lispm-agents-roster--child-scan-tick tick))
              lispm-agents-roster--child-scan-records
            (let* ((incremental (and (integerp lispm-agents-roster--child-scan-pos)
                                     (< lispm-agents-roster--child-scan-pos max-pos)))
                   (scan-start (if incremental
                                   (max (point-min) (- lispm-agents-roster--child-scan-pos 128))
                                 (point-min)))
                   (seen (make-hash-table :test #'equal))
                   (out nil))
              (when incremental
                (dolist (pair lispm-agents-roster--child-scan-records)
                  (puthash (car pair) t seen)
                  (push pair out)))
              (goto-char scan-start)
              (while (re-search-forward
                      "accepted by \\([^ \t\n(]+\\) (\\([0-9]\\{8\\}-[0-9]\\{6\\}-[0-9a-f]+\\))"
                      nil t)
                (let ((name (match-string-no-properties 1))
                      (id (match-string-no-properties 2)))
                  (unless (gethash id seen)
                    (puthash id t seen)
                    (push (cons id name) out))))
              (setq lispm-agents-roster--child-scan-pos max-pos
                    lispm-agents-roster--child-scan-tick tick
                    lispm-agents-roster--child-scan-records (nreverse out)))))))))

(defun lispm-agents-roster--retired-children (index)
  "Return records for retired child helpers of live sessions in INDEX."
  (let ((by-key (lispm-agents-roster--index-by-key index))
        (archived (lispm-agents-roster--index-archived index))
        (seen (make-hash-table :test #'equal))
        records)
    (save-match-data
      (dolist (buffer (lispm-agents-roster--index-buffers index))
        (when-let* ((agent (lispm-agents-roster--buffer-agent buffer))
                    (parent-key (gethash buffer (lispm-agents-roster--index-keys index)))
                    (tbuf (lispm-agent-buffer agent))
                    ((buffer-live-p tbuf)))
          (dolist (pair (lispm-agents-roster--scan-buffer-children tbuf))
            (let* ((child-id (car pair))
                   (child-name (cdr pair))
                   (child-key (list 'lispm child-id)))
              (unless (or (gethash child-key by-key)
                          (gethash child-key seen)
                          (gethash (lispm-agents-session-key
                                    (list :agent 'lispm :id child-id))
                                   archived))
                (puthash child-key t seen)
                (push (list :key child-key :buffer nil
                            :name child-name :kind 'lispm
                            :root (lispm-agent-root agent)
                            :parent parent-key
                            :alive nil :running nil
                            :status '(:state done :msg nil)
                            :character nil :character-name nil
                            :app-character nil :avatar nil
                            :mailbox '(:handling nil :queued 0)
                            :actions '(open-chat)
                            :waits-on nil :waited-on-by nil :request-ids nil)
                      records)))))))
    (nreverse records)))

(defun lispm-agents-roster ()
  "Return a plain snapshot of alive, unarchived agents, most recently used first.
Each plist has :key (KIND SESSION-ID), :buffer, :name, :kind, :root,
:parent (a key), :alive, :running, :status, :character (its name symbol),
:character-name (its display name), :app-character, :avatar, :mailbox
\(:handling boolean, :queued count), :waits-on and :waited-on-by (keys),
:request-ids and :actions (supported action symbols).  Unknown data is
nil, including a fresh terminal's key before it learns its session id.
No transcript, inbox file or diary is read; terminal metadata is already
known to a session reader or retained when sessions were listed.
Read work and mail contents lazily
with `lispm-agents-roster-details'.  Returned data may be changed by the
caller without changing agents; buffer objects still identify live buffers."
  (let ((lispm-agents-roster--index (lispm-agents-roster--build-index (lispm-agents-live-buffers))))
    (lispm-inspect-copy-data
     (append (delq nil (mapcar #'lispm-agents-roster--record
                               (lispm-agents-roster--index-buffers lispm-agents-roster--index)))
             (lispm-agents-roster--retired-children lispm-agents-roster--index)))))

;;;; Changes

(defvar lispm-agents-roster--timer nil
  "The single pending flush timer, or nil when there are no changes.")

(defvar lispm-agents-roster--keys nil
  "Stable keys explicitly changed before the next flush.")

(defvar lispm-agents-roster--fields nil
  "Record fields explicitly changed before the next flush.")

(defvar lispm-agents-roster--events nil
  "One-shot events collected before the next flush, newest first.")

(defvar lispm-agents-roster--sequence 0
  "Sequence number of the last one-shot event collected.")

(defvar lispm-agents-roster--previous nil
  "The snapshot delivered by the last flush, for appearance and departure.")

(defvar lispm-agents-roster--pending-buffers nil
  "Buffers explicitly changed before the next flush, including unknown ids.")

(defvar lispm-agents-roster--all nil
  "Non-nil when a source without affected identities requires a full snapshot.")

(defun lispm-agents-roster--identity (record)
  "Return RECORD's internal identity, its stable key or its unknown-id buffer."
  (or (plist-get record :key) (plist-get record :buffer)))

(defun lispm-agents-roster--collect (subject fields event)
  "Collect SUBJECT's FIELDS and EVENT for one event-loop notification."
  (when lispm-agents-roster-change-functions
    ;; A flush that ran after the last observer closed did no work.  Its
    ;; expired timer must not prevent a newly opened observer from updating.
    (when (and lispm-agents-roster--timer (not (memq lispm-agents-roster--timer timer-list)))
      (setq lispm-agents-roster--timer nil lispm-agents-roster--keys nil
            lispm-agents-roster--fields nil lispm-agents-roster--events nil
            lispm-agents-roster--pending-buffers nil lispm-agents-roster--all nil))
    (when-let* ((key (lispm-agents-roster-key subject)))
      (cl-pushnew (lispm-inspect-copy-data key) lispm-agents-roster--keys :test #'equal))
    (when-let* ((buffer (cond ((bufferp subject) subject)
                              ((lispm-agent-p subject)
                               (or (and (lispm-agents-buffer-p (lispm-agent-buffer subject))
                                        (lispm-agent-buffer subject))
                                   (and (lispm-agents-buffer-p (lispm-agent-view subject))
                                        (lispm-agent-view subject))
                                   (lispm-agent-buffer subject))))))
      (cl-pushnew buffer lispm-agents-roster--pending-buffers))
    (when (or (null subject) (memq 'agents fields)) (setq lispm-agents-roster--all t))
    (dolist (field fields) (cl-pushnew field lispm-agents-roster--fields))
    (when event
      (push (plist-put (lispm-inspect-copy-data event) :sequence
                       (cl-incf lispm-agents-roster--sequence))
            lispm-agents-roster--events))
    (unless lispm-agents-roster--timer
      (setq lispm-agents-roster--timer (run-at-time 0 nil #'lispm-agents-roster--flush)))))

(defun lispm-agents-roster--flush ()
  "Publish one batch, indexing old records and rebuilding only affected ones."
  (when lispm-agents-roster-change-functions
    (when lispm-agents-roster--timer (cancel-timer lispm-agents-roster--timer))
    (setq lispm-agents-roster--timer nil)
    (let* ((keys (nreverse lispm-agents-roster--keys))
           (fields (nreverse lispm-agents-roster--fields))
           (events (nreverse lispm-agents-roster--events))
           (pending lispm-agents-roster--pending-buffers)
           (all (or lispm-agents-roster--all (null lispm-agents-roster--previous)))
           (previous (make-hash-table :test #'equal))
           (by-buffer (make-hash-table :test #'eq))
           (changed (make-hash-table :test #'equal))
           (lispm-agents-roster--index (lispm-agents-roster--build-index (lispm-agents-live-buffers))))
      ;; Clear before running observers: their changes belong to the next batch.
      (setq lispm-agents-roster--keys nil lispm-agents-roster--fields nil
            lispm-agents-roster--events nil lispm-agents-roster--pending-buffers nil
            lispm-agents-roster--all nil)
      (dolist (record lispm-agents-roster--previous)
        (puthash (lispm-agents-roster--identity record) record previous)
        (puthash (plist-get record :buffer) record by-buffer))
      (let ((current (if all (make-hash-table :test #'equal) (copy-hash-table previous))))
        (if all
            (setq pending (lispm-agents-roster--index-buffers lispm-agents-roster--index))
          (dolist (key keys)
            (when-let* ((buffer (or (gethash key (lispm-agents-roster--index-by-key lispm-agents-roster--index))
                                    (plist-get (gethash key previous) :buffer))))
              (cl-pushnew buffer pending))))
        (dolist (buffer pending)
          (when-let* ((old (gethash buffer by-buffer)))
            (let ((id (lispm-agents-roster--identity old)))
              (remhash id current) (puthash id t changed)))
          (unless (eq (gethash buffer (lispm-agents-roster--index-keys lispm-agents-roster--index) 'absent) 'absent)
            (when-let* ((record (lispm-agents-roster--record buffer)))
              (let ((id (lispm-agents-roster--identity record)))
                (puthash id (lispm-inspect-copy-data record) current)
                (puthash id t changed)))))
        (when all (maphash (lambda (id _) (puthash id t changed)) previous))
        (maphash
         (lambda (id _)
           (let ((old (gethash id previous)) (new (gethash id current)))
             (unless (equal old new)
               (when-let* ((key (plist-get (or new old) :key)))
                 (cl-pushnew key keys :test #'equal))
               (if (and old new)
                   (let ((rest new))
                     (while rest
                       (unless (equal (plist-get old (car rest)) (cadr rest))
                         (cl-pushnew (intern (substring (symbol-name (car rest)) 1)) fields))
                       (setq rest (cddr rest))))
                 (cl-pushnew 'agents fields)))))
         changed)
        (setq lispm-agents-roster--previous
              (delq nil (mapcar (lambda (buffer)
                                  (gethash (or (lispm-agents-roster-key buffer) buffer) current))
                                (lispm-agents-roster--index-buffers lispm-agents-roster--index))))
        (when (or keys fields events)
          (run-hook-with-args 'lispm-agents-roster-change-functions keys fields
                              (and events (list :events events))))))))

(defun lispm-agents-roster--changed (&rest _)
  "Compare live agent data after a source announces a global change."
  (when lispm-agents-roster-change-functions (lispm-agents-roster-notify nil '(agents))))

(defun lispm-agents-roster--opened ()
  "Collect the appearance of the current LispM session buffer."
  (when lispm-agents-roster-change-functions
    (lispm-agents-roster-notify (current-buffer) '(agents))))

(defun lispm-agents-roster--state (agent &rest _)
  "Collect AGENT's state, work and mailbox changes."
  (when lispm-agents-roster-change-functions
    (lispm-agents-roster-notify agent '(status running calls mailbox turn))))

(defun lispm-agents-roster--input (agent &rest _)
  "Collect streamed call input from AGENT."
  (when lispm-agents-roster-change-functions (lispm-agents-roster-notify agent '(calls))))

(defun lispm-agents-roster--title (agent &rest _)
  "Collect the change to AGENT's display name."
  (when lispm-agents-roster-change-functions (lispm-agents-roster-notify agent '(name))))

(defun lispm-agents-roster--character (name &rest _)
  "Collect identity changes for the live conversations of character NAME."
  (when lispm-agents-roster-change-functions
    (dolist (agent (lispm-agents))
      (when (eq name (lispm-agent-character agent))
        (lispm-agents-roster-notify agent '(character character-name app-character avatar))))))

(defun lispm-agents-roster--sessions (&rest _)
  "Compare sessions and work after a transcript reader reports newer data."
  (when lispm-agents-roster-change-functions (lispm-agents-roster-notify nil '(agents calls))))

(defun lispm-agents-roster--terminal (&rest _)
  "Report only changes to the current terminal's status or mailbox summary."
  (when lispm-agents-roster-change-functions
    (when (lispm-agents-terminal-agent (current-buffer))
      (let* ((status (lispm-agents-buffer-status (current-buffer)))
             (old lispm-agents-roster--terminal-data)
             (_ (when (and (not (equal status (plist-get old :status)))
                            (memq (plist-get status :state) '(idle done)))
                  (lispm-agents-bridge-observe (current-buffer))))
             (mailbox (lispm-agents-bridge-mailbox-summary (current-buffer)))
             (data (list :status status :mailbox mailbox))
             fields)
        (unless (equal data old)
          (setq lispm-agents-roster--terminal-data (lispm-inspect-copy-data data))
          (when old
            (unless (equal status (plist-get old :status)) (push 'status fields))
            (unless (equal mailbox (plist-get old :mailbox)) (push 'mailbox fields))
            (lispm-agents-roster-notify (current-buffer) fields)))))))

(defun lispm-agents-roster--exited (process)
  "Collect the departure of the agent whose PROCESS exited."
  (when lispm-agents-roster-change-functions
    (lispm-agents-roster--closing (process-buffer process))))

(defun lispm-agents-roster--closing (&optional buffer &rest _)
  "Collect the departure of BUFFER, or the current buffer when absent."
  (when lispm-agents-roster-change-functions
    (let ((buffer (or buffer (current-buffer))))
      (when (and (buffer-live-p buffer) (lispm-agents-buffer-p buffer))
        (lispm-agents-roster-notify buffer '(alive agents))))))

(defun lispm-agents-roster-details (key)
  "Return the lazy work and mailbox snapshot of the agent named by KEY.
KEY is (KIND SESSION-ID), as `lispm-agents-roster' returns.  Return
nil for an absent or archived session.  :work holds :turn,
:pending-calls, :recent-calls (at most twenty, completed in this turn)
and :files, the files in this turn's in-memory journal.  Call records
have :id, :name, :input-summary and :status.  :mailbox holds :handling
and :queued entries, with their known sender, reply-to, time and text.
:waits-on, :waited-on-by and :request-ids describe delegation edges.
Terminal kinds may supply :work-details in `lispm-agents-define';
unknown work or a provider-owned mailbox is nil.  Unlike the cheap
roster this function may read one agent's current transcript and inbox.
The returned lists and strings belong to the caller."
  (when-let* ((buffer (lispm-agents-roster-buffer key)))
    (let* ((agent (or (buffer-local-value 'lispm-session-agent buffer)
                      (and (boundp 'lispm-chat-agent)
                           (buffer-local-value 'lispm-chat-agent buffer))))
           (data (and agent (lispm-inspect-data agent)))
           (work (if agent
                     (list :turn (lispm-agent-turn agent)
                           :pending-calls (mapcar (pcase-lambda (`(,id . ,call))
                                                   (lispm-inspect-call-data id call))
                                                 (plist-get data :pending))
                           :recent-calls (lispm-inspect-recent-calls agent)
                           :files (delete-dups
                                   (delq nil (mapcar (lambda (snapshot) (plist-get (cdr snapshot) :file))
                                                      (cdr (assq (lispm-agent-turn agent)
                                                                 (plist-get data :journal)))))))
                   (when-let* ((details (plist-get (lispm-agents-props (car key)) :work-details)))
                     (let ((work (funcall details buffer)))
                       (lispm-agents-bridge-observe-work buffer work)
                       work))))
           (mailbox (if agent (lispm-inspect-mailbox agent data)
                      (lispm-agents-bridge-mailbox buffer))))
      (lispm-inspect-copy-data
       (append (list :key key :work work :mailbox mailbox)
               (lispm-agents-roster-waits buffer))))))

(defun lispm-agents-roster--on-change (subject fields &optional event)
  "Forward observable changes from `lispm-change-functions' to roster collection.
Handles synthetic `mailbox-relation' events to resolve sender keys lazily."
  (when lispm-agents-roster-change-functions
    (if (eq (plist-get event :type) 'mailbox-relation)
        (progn
          (lispm-agents-roster--collect subject fields nil)
          (if-let* ((key (lispm-agents-roster--named-key (plist-get event :from))))
              (lispm-agents-roster--collect key '(request-ids) nil)
            (lispm-agents-roster--collect nil '(relations) nil)))
      (lispm-agents-roster--collect subject fields event))))

(add-hook 'lispm-change-functions #'lispm-agents-roster--on-change)

(add-hook 'lispm-state-change-functions #'lispm-agents-roster--state)
(add-hook 'lispm-turn-end-functions #'lispm-agents-roster--state)
(add-hook 'lispm-tool-input-functions #'lispm-agents-roster--input)
(add-hook 'lispm-response-delta-functions #'lispm-agents-roster--input)
(add-hook 'lispm-session-mode-hook #'lispm-agents-roster--opened)
(add-hook 'lispm-session-end-functions #'lispm-agents-roster--state)
(add-hook 'lispm-title-change-functions #'lispm-agents-roster--title)
(add-hook 'lispm-agents-changed-hook #'lispm-agents-roster--changed)
(add-hook 'lispm-agents-sessions-changed-hook #'lispm-agents-roster--changed)
(add-hook 'lispm-agents-sessions-arrived-hook #'lispm-agents-roster--sessions)
(add-hook 'lispm-character-change-functions #'lispm-agents-roster--character)
(add-hook 'lispm-agents-context-release-functions #'lispm-agents-roster--closing)
(add-hook 'eat-update-hook #'lispm-agents-roster--terminal)
(add-hook 'eat-exit-hook #'lispm-agents-roster--exited)
(add-hook 'kill-buffer-hook #'lispm-agents-roster--closing)

(provide 'lispm-agents-roster)
;;; lispm-agents-roster.el ends here
