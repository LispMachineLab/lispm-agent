;;; lispm-agents-kernel-sessions.el --- Kernel-backed async session readers for agents -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-agent
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

;; Bridges `lispm-agents' (Codex and Claude session readers) with the
;; shared `lispm-kernel' runtime managed by `lispm-kernel-desktop'.
;; Lives in `lispm-agent' (Layer 2) so `lispm-kernel' has zero reverse
;; dependency on `lispm-agent'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-agents)
(require 'lispm-agents-codex)
(require 'lispm-agents-claude)

(defvar lispm-kernel-sessions-mode)
(defvar lispm-kernel-desktop-cache-seconds)
(defvar lispm-kernel-desktop-scan-timeout)
(defvar lispm-kernel-desktop-start-hook)
(defvar lispm-kernel-desktop-stop-hook)
(defvar lispm-kernel-desktop-local-restarted-hook)
(defvar lispm-kernel-desktop-host-restarted-functions)
(defvar lispm-kernel-desktop-host-started-functions)

(declare-function lispm-kernel-ssh-host "ext:lispm-kernel" (path))
(declare-function lispm-kernel-same-host-p "ext:lispm-kernel" (runtime path))
(declare-function lispm-kernel-supersede "ext:lispm-kernel" (runtime owner generation))
(declare-function lispm-kernel-runtime-generations "ext:lispm-kernel" (runtime))
(declare-function lispm-kernel-scan-sessions "ext:lispm-kernel-sessions"
                  (runtime agent root callback &rest keys))
(declare-function lispm-kernel-desktop-peek-runtime "ext:lispm-kernel-desktop" (&optional root))
(declare-function lispm-kernel-desktop-root-runtime "ext:lispm-kernel-desktop" (root &optional check-mode))
(declare-function lispm-kernel-desktop-record-error "ext:lispm-kernel-desktop" (error))

(defconst lispm-agents-kernel-sessions--agents
  '((codex :owner 1 :root lispm-agents-codex-sessions-directory
           :index lispm-agents-codex-index-file
           :read lispm-agents-codex-sessions)
    (claude :owner 2 :root lispm-agents-claude-projects-directory
            :read lispm-agents-claude-sessions))
  "Specifications of agents whose sessions are read by the kernel.
Each entry maps an agent symbol to its owner id, root/index variables and
fallback reader.")

(defvar lispm-agents-kernel-sessions--cache (make-hash-table :test #'equal)
  "Cached session scans keyed by AGENT locally or `(AGENT . HOST)' remotely.
Each value is a plist `(:root :generation :sessions :known :time :turns
:request :started :retry-timer)'.")

(defvar lispm-agents-kernel-sessions--attached nil
  "Non-nil while this bridge currently owns the registered agent session readers.")

(defun lispm-agents-kernel-sessions--spec (agent property)
  "Return PROPERTY of AGENT in `lispm-agents-kernel-sessions--agents'."
  (plist-get (alist-get agent lispm-agents-kernel-sessions--agents) property))

(defun lispm-agents-kernel-sessions--value (agent property)
  "Return the value of the variable AGENT's PROPERTY names, nil while unbound."
  (let ((variable (lispm-agents-kernel-sessions--spec agent property)))
    (and variable (boundp variable) (symbol-value variable))))

(defun lispm-agents-kernel-sessions--cache-key (agent &optional root)
  "Return the cache key for AGENT at ROOT.
Local roots key directly on AGENT; remote SSH roots key on `(AGENT . HOST)'."
  (if-let* ((host (and (stringp root) (fboundp 'lispm-kernel-ssh-host)
                       (lispm-kernel-ssh-host root))))
      (cons agent host)
    agent))

(defun lispm-agents-kernel-sessions--key-agent (key)
  "Return the agent symbol encoded in cache KEY."
  (if (consp key) (car key) key))

(defun lispm-agents-kernel-sessions--forget-timer (entry)
  "Cancel ENTRY's retry timer."
  (when-let* ((timer (plist-get entry :retry-timer)))
    (cancel-timer timer)))

(defun lispm-agents-kernel-sessions--clear-local-cache ()
  "Cancel timers and remove local entries in `lispm-agents-kernel-sessions--cache'."
  (let (local-keys)
    (maphash (lambda (key entry)
               (unless (consp key)
                 (lispm-agents-kernel-sessions--forget-timer entry)
                 (push key local-keys)))
             lispm-agents-kernel-sessions--cache)
    (dolist (key local-keys)
      (remhash key lispm-agents-kernel-sessions--cache))))

(defun lispm-agents-kernel-sessions--clear-host-cache (host)
  "Cancel retry timers and remove cached scans belonging to remote SSH HOST."
  (let (host-keys)
    (maphash (lambda (key entry)
               (when (and (consp key) (equal (cdr key) host))
                 (lispm-agents-kernel-sessions--forget-timer entry)
                 (push key host-keys)))
             lispm-agents-kernel-sessions--cache)
    (dolist (key host-keys)
      (remhash key lispm-agents-kernel-sessions--cache))))

(defun lispm-agents-kernel-sessions--clear-all-caches ()
  "Cancel all retry timers and empty `lispm-agents-kernel-sessions--cache'."
  (maphash (lambda (_ entry) (lispm-agents-kernel-sessions--forget-timer entry))
           lispm-agents-kernel-sessions--cache)
  (clrhash lispm-agents-kernel-sessions--cache))

(defun lispm-agents-kernel-sessions--entry (runtime agent root)
  "Return AGENT's cache entry on RUNTIME for ROOT, advancing generation on change."
  (let* ((key (lispm-agents-kernel-sessions--cache-key agent root))
         (entry (gethash key lispm-agents-kernel-sessions--cache))
         (owner (lispm-agents-kernel-sessions--spec agent :owner)))
    (unless (and entry (equal root (plist-get entry :root)))
      (let* ((runtime-gen (or (and (fboundp 'lispm-kernel-runtime-generations)
                                   (gethash owner (lispm-kernel-runtime-generations runtime) 0))
                              0))
             (generation (1+ (max (or (plist-get entry :generation) 0) runtime-gen))))
        (when entry
          (lispm-agents-kernel-sessions--forget-timer entry)
          (lispm-kernel-supersede runtime owner generation))
        (setq entry (list :root root :generation generation))
        (puthash key entry lispm-agents-kernel-sessions--cache)))
    entry))

(defun lispm-agents-kernel-sessions--update (key generation &rest properties)
  "Set PROPERTIES on cache entry KEY while its generation equals GENERATION.
Return the updated entry, or nil when its generation has moved on."
  (let ((entry (gethash key lispm-agents-kernel-sessions--cache)))
    (when (and entry (eql generation (plist-get entry :generation)))
      (while properties
        (setq entry (plist-put entry (pop properties) (pop properties))))
      (puthash key entry lispm-agents-kernel-sessions--cache))))

(defun lispm-agents-kernel-sessions--arrived (key generation sessions summary)
  "Record SESSIONS and SUMMARY for cache KEY at GENERATION and notify listeners."
  (when (bound-and-true-p lispm-kernel-sessions-mode)
    (let ((entry (gethash key lispm-agents-kernel-sessions--cache)))
      (when (and entry (eql generation (plist-get entry :generation)))
        (when (or (plist-get summary :error) (plist-get summary :native-error))
          (lispm-kernel-desktop-record-error summary))
        (cond
         ((plist-get summary :cancelled)
          (lispm-agents-kernel-sessions--update key generation :request nil))
         ((eq (plist-get summary :rejected) 'capacity)
          ;; One retry timer per cache key; no retry within this call.
          (lispm-agents-kernel-sessions--update
           key generation :request 'retry
           :retry-timer (run-at-time 0.05 nil #'lispm-agents-kernel-sessions--retry key generation)))
         ((plist-get summary :rejected)
          (lispm-agents-kernel-sessions--update key generation :request nil))
         (t
          (let ((known (plist-get entry :known))
                (old (plist-get entry :sessions))
                (sessions (if (plist-get summary :error) (plist-get entry :sessions) sessions)))
            (lispm-agents-kernel-sessions--update
             key generation :request nil :time (float-time) :known t
             :turns (plist-get summary :turn-ended) :sessions sessions)
            ;; Read again as they were, they need not be drawn again.
            (unless (and known (equal sessions old))
              (lispm-agents-sessions-arrived)))))))))

(defun lispm-agents-kernel-sessions--scan (runtime agent &optional root)
  "Start a background session scan on RUNTIME for AGENT under ROOT."
  (require 'lispm-kernel-sessions)
  (let* ((root (or root (lispm-agents-kernel-sessions--value agent :root)))
         (key (lispm-agents-kernel-sessions--cache-key agent root))
         (entry (gethash key lispm-agents-kernel-sessions--cache))
         (generation (plist-get entry :generation))
         (settled nil)
         (_ (lispm-agents-kernel-sessions--update key generation :request 'starting
                                                  :started (float-time)))
         (request (lispm-kernel-scan-sessions
                   runtime agent (plist-get entry :root)
                   (lambda (sessions summary)
                     (setq settled t)
                     (lispm-agents-kernel-sessions--arrived key generation sessions summary))
                   :owner (lispm-agents-kernel-sessions--spec agent :owner) :generation generation
                   :index (let ((index (lispm-agents-kernel-sessions--value agent :index)))
                            (and (stringp index) (lispm-kernel-same-host-p runtime index) index))
                   :timeout (or (bound-and-true-p lispm-kernel-desktop-scan-timeout) 60)
                   :fallback (lispm-agents-kernel-sessions--spec agent :read))))
    (unless settled
      (lispm-agents-kernel-sessions--update key generation :request (or request 'fallback)))))

(defun lispm-agents-kernel-sessions--retry (key generation)
  "Retry scanning cache KEY at GENERATION after a capacity rejection."
  (when (and (bound-and-true-p lispm-kernel-sessions-mode)
             (lispm-agents-kernel-sessions--update key generation :request nil :retry-timer nil))
    (let* ((entry (gethash key lispm-agents-kernel-sessions--cache))
           (agent (lispm-agents-kernel-sessions--key-agent key))
           (root (or (plist-get entry :root) (lispm-agents-kernel-sessions--value agent :root))))
      (when-let* ((runtime (and root (lispm-kernel-desktop-root-runtime root))))
        (lispm-agents-kernel-sessions--scan runtime agent root)))))

(defun lispm-agents-kernel-sessions--stale-p (entry)
  "Return non-nil when ENTRY must be read anew and no reading is under way."
  (let ((request (plist-get entry :request))
        (scan-timeout (or (bound-and-true-p lispm-kernel-desktop-scan-timeout) 60))
        (cache-seconds (or (bound-and-true-p lispm-kernel-desktop-cache-seconds) 2)))
    (and (or (null request)
             ;; A reading whose answer never came is given up.
             (and (not (eq request 'retry))
                  (> (- (float-time) (or (plist-get entry :started) 0))
                     (* 2 scan-timeout))))
         (or (null (plist-get entry :time))
             (> (- (float-time) (plist-get entry :time)) cache-seconds)))))

(defun lispm-agents-kernel-sessions--read (agent)
  "Return AGENT's sessions as the kernel read them last, or `pending' before.
A missing or stale reading starts another in the background.  A missing
root, or no kernel running for its host, is read the agents' own way."
  (let* ((root (lispm-agents-kernel-sessions--value agent :root))
         (key (lispm-agents-kernel-sessions--cache-key agent root))
         (runtime (lispm-kernel-desktop-root-runtime root)))
    (if (null runtime)
        (funcall (lispm-agents-kernel-sessions--spec agent :read))
      (let ((entry (lispm-agents-kernel-sessions--entry runtime agent root)))
        (when (lispm-agents-kernel-sessions--stale-p entry)
          (lispm-agents-kernel-sessions--scan runtime agent root)
          (setq entry (gethash key lispm-agents-kernel-sessions--cache)))
        (if (plist-get entry :known)
            (copy-sequence (plist-get entry :sessions))
          'pending)))))

(defun lispm-agents-kernel-sessions--read-lately (agent)
  "Return AGENT's cached entry of any age, `pending' before first scan, or nil.
Triggers a background refresh when the cached entry is stale."
  (let* ((root (lispm-agents-kernel-sessions--value agent :root))
         (key (lispm-agents-kernel-sessions--cache-key agent root))
         (runtime (lispm-kernel-desktop-root-runtime root t)))
    (when runtime
      (let ((entry (lispm-agents-kernel-sessions--entry runtime agent root)))
        (when (lispm-agents-kernel-sessions--stale-p entry)
          (lispm-agents-kernel-sessions--scan runtime agent root)
          (setq entry (gethash key lispm-agents-kernel-sessions--cache)))
        (cond
         ((and (plist-get entry :known) (plist-get entry :turns)) entry)
         ((not (plist-get entry :known)) 'pending)
         (t nil))))))

(defun lispm-agents-kernel-sessions--current (read agent sessions &optional recent)
  "Return AGENT's cached sessions, else fall back to READ with SESSIONS.
Never blocks Emacs waiting on the kernel: returns the latest cached scan
\(triggering a background refresh when stale) or nil while the initial scan
is pending.  Calls READ with RECENT only when no eligible kernel runs."
  (pcase (and (assq agent lispm-agents-kernel-sessions--agents)
              (lispm-agents-kernel-sessions--read-lately agent))
    ('pending nil)
    ('nil (funcall read agent sessions recent))
    (entry (copy-sequence (plist-get entry :sessions)))))

(defun lispm-agents-kernel-sessions--lookup (agent id)
  "Return AGENT's session ID as the kernel read it last, or nil.
A stale reading starts another; none is waited for, nor read the
agents' own way.  This is on `lispm-agents-session-lookup-functions'."
  (when (assq agent lispm-agents-kernel-sessions--agents)
    (let ((entry (lispm-agents-kernel-sessions--read-lately agent)))
      (when (consp entry)
        (seq-find (lambda (session) (equal (plist-get session :id) id))
                  (plist-get entry :sessions))))))

(defun lispm-agents-kernel-sessions-invalidate ()
  "Read the sessions anew: supersede readings under way, keep showing the old.
This is on `lispm-agents-reread-sessions-hook'."
  (let (keys)
    (maphash (lambda (key _) (push key keys)) lispm-agents-kernel-sessions--cache)
    (dolist (key keys)
      (let* ((entry (gethash key lispm-agents-kernel-sessions--cache))
             (agent (lispm-agents-kernel-sessions--key-agent key))
             (owner (lispm-agents-kernel-sessions--spec agent :owner))
             (root (and entry (plist-get entry :root)))
             (runtime (and root (fboundp 'lispm-kernel-desktop-peek-runtime)
                           (lispm-kernel-desktop-peek-runtime root))))
        (when (and entry owner)
          (let ((generation (1+ (plist-get entry :generation))))
            (lispm-agents-kernel-sessions--forget-timer entry)
            (when runtime
              (lispm-kernel-supersede runtime owner generation))
            (puthash key (list :root root :generation generation
                               :sessions (plist-get entry :sessions)
                               :turns (plist-get entry :turns)
                               :known (plist-get entry :known))
                     lispm-agents-kernel-sessions--cache)))))))

(unless (fboundp 'lispm-kernel-desktop-invalidate)
  (define-obsolete-function-alias 'lispm-kernel-desktop-invalidate
    #'lispm-agents-kernel-sessions-invalidate "0.30.0"))

(defun lispm-agents-kernel-sessions--attach ()
  "Register kernel-backed session readers with `lispm-agents'."
  (unless (fboundp 'lispm-agents-add-session-reader)
    (user-error "This lispm-agent has no session readers; update it"))
  (dolist (spec lispm-agents-kernel-sessions--agents)
    (let ((agent (car spec)))
      (lispm-agents-add-session-reader
       agent (lambda () (lispm-agents-kernel-sessions--read agent)))))
  (when (boundp 'lispm-agents-read-sessions-function)
    (add-function :around lispm-agents-read-sessions-function
                  #'lispm-agents-kernel-sessions--current))
  (add-hook 'lispm-agents-session-lookup-functions #'lispm-agents-kernel-sessions--lookup)
  (add-hook 'lispm-agents-reread-sessions-hook #'lispm-agents-kernel-sessions-invalidate)
  (setq lispm-agents-kernel-sessions--attached t))

(defun lispm-agents-kernel-sessions--detach ()
  "Give sessions back to the agents' own readers and clear cached scans."
  (when lispm-agents-kernel-sessions--attached
    (setq lispm-agents-kernel-sessions--attached nil)
    (when (fboundp 'lispm-agents-remove-session-reader)
      (dolist (spec lispm-agents-kernel-sessions--agents)
        (lispm-agents-remove-session-reader (car spec))))
    (when (boundp 'lispm-agents-read-sessions-function)
      (remove-function lispm-agents-read-sessions-function
                       #'lispm-agents-kernel-sessions--current))
    (remove-hook 'lispm-agents-session-lookup-functions #'lispm-agents-kernel-sessions--lookup)
    (remove-hook 'lispm-agents-reread-sessions-hook #'lispm-agents-kernel-sessions-invalidate)
    (lispm-agents-kernel-sessions--clear-all-caches)
    (when (fboundp 'lispm-agents-sessions-arrived)
      (lispm-agents-sessions-arrived))))

(defun lispm-agents-kernel-sessions--host-started (_host _runtime)
  "Notify `lispm-agents' that a remote SSH host kernel is now live."
  (when (fboundp 'lispm-agents-sessions-arrived)
    (lispm-agents-sessions-arrived)))

(defun lispm-agents-kernel-sessions-setup ()
  "Hook `lispm-agents' session readers into `lispm-kernel-desktop' lifecycle."
  (add-hook 'lispm-kernel-desktop-start-hook #'lispm-agents-kernel-sessions--attach)
  (add-hook 'lispm-kernel-desktop-stop-hook #'lispm-agents-kernel-sessions--detach)
  (add-hook 'lispm-kernel-desktop-local-restarted-hook
            #'lispm-agents-kernel-sessions--clear-local-cache)
  (add-hook 'lispm-kernel-desktop-host-restarted-functions
            #'lispm-agents-kernel-sessions--clear-host-cache)
  (add-hook 'lispm-kernel-desktop-host-started-functions
            #'lispm-agents-kernel-sessions--host-started)
  (when (and (bound-and-true-p lispm-kernel-sessions-mode)
             (fboundp 'lispm-kernel-desktop-peek-runtime)
             (lispm-kernel-desktop-peek-runtime))
    (lispm-agents-kernel-sessions--attach)))

(defun lispm-agents-kernel-sessions-unload-function ()
  "Detach hooks and session readers before `unload-feature' runs."
  (remove-hook 'lispm-kernel-desktop-start-hook #'lispm-agents-kernel-sessions--attach)
  (remove-hook 'lispm-kernel-desktop-stop-hook #'lispm-agents-kernel-sessions--detach)
  (remove-hook 'lispm-kernel-desktop-local-restarted-hook
               #'lispm-agents-kernel-sessions--clear-local-cache)
  (remove-hook 'lispm-kernel-desktop-host-restarted-functions
               #'lispm-agents-kernel-sessions--clear-host-cache)
  (remove-hook 'lispm-kernel-desktop-host-started-functions
               #'lispm-agents-kernel-sessions--host-started)
  (lispm-agents-kernel-sessions--detach)
  nil)

(with-eval-after-load 'lispm-kernel-desktop
  (when (fboundp 'lispm-agents-kernel-sessions-setup)
    (lispm-agents-kernel-sessions-setup)))

(provide 'lispm-agents-kernel-sessions)
;;; lispm-agents-kernel-sessions.el ends here
