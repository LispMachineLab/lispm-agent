;;; lispm-kernel-desktop.el --- Shared kernel process lifecycle management -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-kernel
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

;; Manage the shared local and remote SSH `lispm-kernel' runtimes:
;; program lookup/acquisition, exponential restart backoff on early
;; exits, status reporting for UI panels, and lifecycle hooks that
;; higher-level consumers (such as `lispm-agents-kernel-sessions' in
;; `lispm-agent') attach to without creating a reverse dependency from
;; `lispm-kernel' back into `lispm-agent'.
;;
;; The library keeps its name, and its options theirs, from when LispM
;; Desktop held the agents.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'lispm-kernel)
(require 'lispm-kernel-program)

(define-error 'lispm-kernel-desktop-error "LispM kernel desktop error" 'lispm-kernel-error)

(defcustom lispm-kernel-desktop-program nil
  "The kernel program to run, a file, or nil to have one got.
nil downloads the program of these sources in the background when none
is there, checked against the SHA-256 pinned with the Lisp, or builds it
when `lispm-kernel-program-source' says so, see
`lispm-kernel-program-obtain'; a file is run as it is, nothing being
downloaded or built."
  :type '(choice (const :tag "Downloaded, checked" nil) file) :group 'lispm-kernel)

(defcustom lispm-kernel-desktop-cache-seconds 2
  "Seconds what the kernel read is shown before a reader has it read again."
  :type 'number :group 'lispm-kernel)

(defcustom lispm-kernel-desktop-wait-seconds 0
  "Obsolete; session lookups are strictly asynchronous and never wait."
  :type 'number :group 'lispm-kernel)
(make-obsolete-variable
 'lispm-kernel-desktop-wait-seconds
 "Session reads are strictly non-blocking and never wait on the main thread."
 "0.9.0")

(defcustom lispm-kernel-desktop-scan-timeout 60
  "Seconds the kernel may take reading before the agents' own reader is used."
  :type 'number :group 'lispm-kernel)

(defcustom lispm-kernel-desktop-restart-seconds 10
  "Minimum uptime in seconds before an exited kernel restarts immediately.
A kernel exiting sooner waits this many seconds, doubling on consecutive
early exits up to `lispm-kernel-desktop-restart-limit'."
  :type 'number :group 'lispm-kernel)

(defcustom lispm-kernel-desktop-restart-limit 600
  "Maximum backoff seconds before restarting a repeatedly exiting kernel.
See `lispm-kernel-desktop-restart-seconds'."
  :type 'number :group 'lispm-kernel)

(defcustom lispm-kernel-desktop-remote-hosts t
  "Non-nil to stage and run a kernel on each single-hop SSH host accessed."
  :type 'boolean :group 'lispm-kernel)

(defvar lispm-kernel-desktop-host-command-function nil
  "Optional function returning the kernel command for a remote SSH host.
Called with HOST (a TRAMP prefix); returns a command or nil to stage over SSH.")

(defvar lispm-kernel-desktop-last-error nil
  "Why the kernel could not run or read last, or nil.")

(defvar lispm-kernel-desktop-start-hook nil
  "Normal hook run after `lispm-kernel-sessions-mode' starts the local kernel.")

(defvar lispm-kernel-desktop-stop-hook nil
  "Normal hook run when `lispm-kernel-sessions-mode' stops the kernel.")

(defvar lispm-kernel-desktop-local-restarted-hook nil
  "Normal hook run when the local kernel is stopped before starting a fresh one.")

(defvar lispm-kernel-desktop-host-restarted-functions nil
  "Abnormal hook run with (HOST) when a remote SSH host kernel is replaced.")

(defvar lispm-kernel-desktop-host-started-functions nil
  "Abnormal hook run with (HOST RUNTIME) when a remote SSH host kernel starts.")

(defvar lispm-kernel-desktop--runtime nil
  "The local kernel runtime managed by `lispm-kernel-sessions-mode'.")

(defvar lispm-kernel-desktop--hosts (make-hash-table :test #'equal)
  "State table of remote kernel runtimes keyed by SSH TRAMP prefix.
Each value has `:runtime', `:staging', `:early-exits', `:restart-at' and
`:last-error'.")

(defvar lispm-kernel-desktop--early-exits 0
  "Consecutive local kernel exits before `lispm-kernel-desktop-restart-seconds'.")

(defvar lispm-kernel-desktop--restart-at nil
  "Next `float-time' when an exited local kernel may restart, or nil.")

;; The mode's name of when LispM Desktop held the agents.
(define-obsolete-variable-alias 'lispm-kernel-desktop-mode 'lispm-kernel-sessions-mode "0.4.0")
(defvar lispm-kernel-sessions-mode nil)

;;;; The kernel

(defun lispm-kernel-desktop--program ()
  "Return the kernel program path to run, or nil when unavailable.
Prefers `lispm-kernel-desktop-program', else `lispm-kernel-program-file'."
  (or lispm-kernel-desktop-program (lispm-kernel-program-file)))

(defun lispm-kernel-desktop--start-runtime (program)
  "Run PROGRAM as the shared local kernel."
  (setq lispm-kernel-desktop--runtime (lispm-kernel-start program)))

(defun lispm-kernel-desktop--restart-delay ()
  "Return backoff seconds before restarting an early-exiting local kernel.
Scales exponentially with `lispm-kernel-desktop--early-exits'."
  (min lispm-kernel-desktop-restart-limit
       (* lispm-kernel-desktop-restart-seconds
          (expt 2 (min 30 (max 0 (1- lispm-kernel-desktop--early-exits)))))))

(defun lispm-kernel-desktop--run-hook-safely (hook &rest args)
  "Run each function on HOOK with ARGS, isolating errors per listener."
  (dolist (fn (symbol-value hook))
    (condition-case err
        (apply fn args)
      (error (setq lispm-kernel-desktop-last-error err)))))

(defun lispm-kernel-desktop--start-again ()
  "Stop any local kernel, notify listeners, and start a fresh runtime.
Return the new runtime, or nil on failure while recording
`lispm-kernel-desktop-last-error'."
  (when lispm-kernel-desktop--runtime
    (lispm-kernel-stop lispm-kernel-desktop--runtime))
  (condition-case error
      (progn
        ;; What the old one read is gone with it: let consumers clear local caches.
        (lispm-kernel-desktop--run-hook-safely 'lispm-kernel-desktop-local-restarted-hook)
        (lispm-kernel-desktop--start-runtime
         (or (lispm-kernel-desktop--program)
             (signal 'lispm-kernel-desktop-error '("No lispm-kernel program is there"))))
        (setq lispm-kernel-desktop--restart-at nil)
        lispm-kernel-desktop--runtime)
    (error (setq lispm-kernel-desktop-last-error error
                 lispm-kernel-desktop--restart-at (+ (float-time) lispm-kernel-desktop-restart-seconds))
           nil)))

(defun lispm-kernel-desktop--runtime ()
  "Return the running local kernel runtime, restarting it when due, or nil.
Early exits respect `lispm-kernel-desktop--restart-delay'."
  (let ((runtime lispm-kernel-desktop--runtime))
    (cond ((null runtime) nil)
          ((lispm-kernel-live-p runtime) runtime)
          (t
           (unless lispm-kernel-desktop--restart-at
             ;; Its exit, seen for the first time.
             (let* ((exited (or (lispm-kernel-runtime-exited-at runtime) (float-time)))
                    (early (< (- exited (lispm-kernel-runtime-started runtime))
                              lispm-kernel-desktop-restart-seconds)))
               (setq lispm-kernel-desktop-last-error (lispm-kernel-why-not-running runtime)
                     lispm-kernel-desktop--early-exits (if early (1+ lispm-kernel-desktop--early-exits) 0)
                     lispm-kernel-desktop--restart-at
                     (if early (+ exited (lispm-kernel-desktop--restart-delay)) exited))))
           (when (>= (float-time) lispm-kernel-desktop--restart-at)
             (lispm-kernel-desktop--start-again))))))

(defun lispm-kernel-desktop-restart ()
  "Start the shared kernel again at once, its program as it is now.
A kernel that keeps exiting is tried again; while the program is being
downloaded or built, it starts once that is done."
  (interactive)
  (unless lispm-kernel-sessions-mode
    (user-error "Mode `lispm-kernel-sessions-mode' is off"))
  (setq lispm-kernel-desktop--early-exits 0)
  (cond (lispm-kernel-desktop--runtime
         (unless (lispm-kernel-desktop--start-again)
           (user-error "The kernel could not be started: %s"
                       (lispm-kernel-desktop--why lispm-kernel-desktop-last-error))))
        ((lispm-kernel-program-busy-p)
         (message "The kernel starts once its program is there"))
        (t (lispm-kernel-desktop--enable))))

(defun lispm-kernel-desktop--why (error)
  "Return ERROR, a sentence, an error or a summary, as a sentence."
  (cond ((stringp error) error)
        ((and (consp error) (symbolp (car error)) (get (car error) 'error-conditions))
         (error-message-string error))
        (t (format "%s" error))))

(defun lispm-kernel-desktop-record-error (error)
  "Record ERROR as `lispm-kernel-desktop-last-error'."
  (setq lispm-kernel-desktop-last-error error))

(defun lispm-kernel-desktop-status ()
  "Return the status form of the shared kernel for UI panels.
Possible values are `(off)', `(getting FRACTION)', `(running PROCESS SINCE)',
or `(exited WHY AT)'."
  (let ((runtime lispm-kernel-desktop--runtime))
    (cond ((not lispm-kernel-sessions-mode) '(off))
          ((and runtime (lispm-kernel-live-p runtime))
           (list 'running (lispm-kernel-runtime-process runtime) (lispm-kernel-runtime-started runtime)))
          (runtime
           ;; Seen as a reader would see it.
           (unless lispm-kernel-desktop--restart-at
             (lispm-kernel-desktop--runtime))
           (if (and lispm-kernel-desktop--runtime (lispm-kernel-live-p lispm-kernel-desktop--runtime))
               (lispm-kernel-desktop-status)
             (list 'exited (lispm-kernel-desktop--why lispm-kernel-desktop-last-error)
                   (or lispm-kernel-desktop--restart-at (float-time)))))
          (t (list 'getting (and (lispm-kernel-program-busy-p) lispm-kernel-program-progress))))))

(defun lispm-kernel-desktop--host-delay (early-exits)
  "Return backoff seconds for a host kernel with EARLY-EXITS in a row."
  (min lispm-kernel-desktop-restart-limit
       (* lispm-kernel-desktop-restart-seconds
          (expt 2 (min 30 (max 0 (1- early-exits)))))))

(defun lispm-kernel-desktop--start-host (host command)
  "Start a kernel for remote SSH HOST using COMMAND and store it."
  (let* ((state (gethash host lispm-kernel-desktop--hosts))
         (old (plist-get state :runtime))
         (started nil))
    (when old
      (lispm-kernel-stop old)
      (lispm-kernel-desktop--run-hook-safely 'lispm-kernel-desktop-host-restarted-functions host))
    (setq started
          (condition-case err
              (let ((runtime (lispm-kernel-start command host)))
                (puthash host (list :runtime runtime :staging nil
                                    :early-exits (or (plist-get state :early-exits) 0)
                                    :restart-at nil :last-error nil)
                         lispm-kernel-desktop--hosts)
                runtime)
            (error
             (let ((exits (1+ (or (plist-get state :early-exits) 0))))
               (puthash host (list :runtime nil :staging nil
                                   :early-exits exits
                                   :restart-at (+ (float-time) (lispm-kernel-desktop--host-delay exits))
                                   :last-error err)
                        lispm-kernel-desktop--hosts)
               nil))))
    (when started
      (lispm-kernel-desktop--run-hook-safely 'lispm-kernel-desktop-host-started-functions host started))
    started))

(defun lispm-kernel-desktop--host-runtime (host)
  "Return the running kernel for SSH HOST, starting or staging it if needed."
  (when (and host (lispm-kernel-ssh-host host))
    (let* ((state (gethash host lispm-kernel-desktop--hosts))
           (runtime (plist-get state :runtime)))
      (cond
       ((and runtime (lispm-kernel-live-p runtime))
        runtime)
       ((plist-get state :staging)
        nil)
       (t
        (when (and runtime (not (plist-get state :restart-at)))
          (let* ((exited (or (lispm-kernel-runtime-exited-at runtime) (float-time)))
                 (early (< (- exited (lispm-kernel-runtime-started runtime))
                           lispm-kernel-desktop-restart-seconds))
                 (exits (if early (1+ (or (plist-get state :early-exits) 0)) 0)))
            (setq state (list :runtime runtime :staging nil
                              :early-exits exits
                              :restart-at (if early (+ exited (lispm-kernel-desktop--host-delay exits)) exited)
                              :last-error (lispm-kernel-why-not-running runtime)))
            (puthash host state lispm-kernel-desktop--hosts)))
        (when (or (null (plist-get state :restart-at))
                  (>= (float-time) (plist-get state :restart-at)))
          (cond
           ((when-let* ((command (and lispm-kernel-desktop-host-command-function
                                      (funcall lispm-kernel-desktop-host-command-function host))))
              (lispm-kernel-desktop--start-host host command)))
           ((and lispm-kernel-desktop-remote-hosts
                 (null lispm-kernel-desktop-program))
            (puthash host (plist-put (copy-sequence state) :staging t)
                     lispm-kernel-desktop--hosts)
            (lispm-kernel-program-stage-ssh
             host
             (lambda (command problem)
               (if (not (and lispm-kernel-sessions-mode command))
                   (let ((exits (1+ (or (plist-get state :early-exits) 0))))
                     (puthash host (list :runtime nil :staging nil
                                         :early-exits exits
                                         :restart-at (+ (float-time)
                                                        (lispm-kernel-desktop--host-delay exits))
                                         :last-error (or problem "staging failed"))
                              lispm-kernel-desktop--hosts))
                 (lispm-kernel-desktop--start-host host command))))
            nil))))))))

(defun lispm-kernel-desktop-peek-runtime (&optional root)
  "Return the currently held runtime for ROOT without starting a new one."
  (if (and (stringp root) (file-remote-p root))
      (plist-get (gethash (lispm-kernel-ssh-host root) lispm-kernel-desktop--hosts) :runtime)
    lispm-kernel-desktop--runtime))

(defun lispm-kernel-desktop-root-runtime (root &optional check-mode)
  "Return the running kernel for ROOT, or nil when none runs for its host.
When CHECK-MODE is non-nil, require `lispm-kernel-sessions-mode' to be enabled."
  (when (and (stringp root)
             (or (file-remote-p root) (file-directory-p root)))
    (if check-mode
        (lispm-kernel-desktop-runtime root)
      (if (file-remote-p root)
          (lispm-kernel-desktop--host-runtime (lispm-kernel-ssh-host root))
        (lispm-kernel-desktop--runtime)))))

(defun lispm-kernel-desktop-runtime (&optional directory)
  "Return the running kernel for DIRECTORY when `lispm-kernel-sessions-mode' is on.
Restarts an exited kernel according to the mode's backoff schedule."
  (and lispm-kernel-sessions-mode
       (if (and (stringp directory) (file-remote-p directory))
           (lispm-kernel-desktop--host-runtime (lispm-kernel-ssh-host directory))
         (lispm-kernel-desktop--runtime))))

;;;; The mode

(defun lispm-kernel-desktop--start ()
  "Start the local kernel and notify lifecycle listeners."
  (unless lispm-kernel-desktop--runtime
    (setq lispm-kernel-desktop--early-exits 0
          lispm-kernel-desktop--restart-at nil)
    (lispm-kernel-desktop--start-runtime (lispm-kernel-desktop--program)))
  (run-hooks 'lispm-kernel-desktop-start-hook))

(defun lispm-kernel-desktop--unavailable ()
  "Signal that no program can be had, saying why."
  (setq lispm-kernel-desktop-last-error (or lispm-kernel-program-problem 'program-unavailable))
  (user-error "No lispm-kernel program available: %s"
              (or lispm-kernel-program-problem "none is there")))

(defun lispm-kernel-desktop--obtained (there)
  "Finish turning the mode on now that the program is THERE, or turn it off.
This is on `lispm-kernel-program-obtained-functions' while the mode waits
for the program."
  (remove-hook 'lispm-kernel-program-obtained-functions #'lispm-kernel-desktop--obtained)
  (when (and lispm-kernel-sessions-mode (not lispm-kernel-desktop--runtime))
    (condition-case error
        (if there (lispm-kernel-desktop--start) (lispm-kernel-desktop--unavailable))
      (error
       (lispm-kernel-sessions-mode -1)
       (message "%s" (error-message-string error))))))

(defun lispm-kernel-desktop--enable ()
  "Start the shared kernel now or once obtained."
  (if (or lispm-kernel-desktop--runtime lispm-kernel-desktop-program)
      (lispm-kernel-desktop--start)
    (pcase (lispm-kernel-program-obtain)
      ('ready (lispm-kernel-desktop--start))
      ('pending (add-hook 'lispm-kernel-program-obtained-functions #'lispm-kernel-desktop--obtained))
      (_ (lispm-kernel-desktop--unavailable)))))

(defun lispm-kernel-desktop--disable ()
  "Notify listeners and stop all managed kernel runtimes."
  (remove-hook 'lispm-kernel-program-obtained-functions #'lispm-kernel-desktop--obtained)
  (unwind-protect
      (lispm-kernel-desktop--run-hook-safely 'lispm-kernel-desktop-stop-hook)
    (when lispm-kernel-desktop--runtime
      (lispm-kernel-stop lispm-kernel-desktop--runtime))
    (maphash (lambda (_ state)
               (when-let* ((runtime (plist-get state :runtime)))
                 (lispm-kernel-stop runtime)))
             lispm-kernel-desktop--hosts)
    (clrhash lispm-kernel-desktop--hosts)
    (setq lispm-kernel-desktop--runtime nil
          lispm-kernel-desktop--restart-at nil)))

(define-minor-mode lispm-kernel-sessions-mode
  "Manage the shared local and remote `lispm-kernel' runtimes.
Uses the program named by `lispm-kernel-desktop-program', else obtains
the pinned prebuilt or local SBCL build in the background via
`lispm-kernel-program-obtain'.  Consumers such as
`lispm-agents-kernel-sessions' attach via `lispm-kernel-desktop-start-hook'
and `lispm-kernel-desktop-stop-hook'."
  :global t :group 'lispm-kernel
  (if (not lispm-kernel-sessions-mode)
      (lispm-kernel-desktop--disable)
    (condition-case error
        (lispm-kernel-desktop--enable)
      (error
       (setq lispm-kernel-sessions-mode nil)
       (lispm-kernel-desktop--disable)
       (signal (car error) (cdr error))))))

(define-obsolete-function-alias 'lispm-kernel-desktop-mode #'lispm-kernel-sessions-mode "0.4.0")

(defun lispm-kernel-desktop-unload-function ()
  "Stop managed runtimes and detach listeners before `unload-feature' runs."
  (when lispm-kernel-sessions-mode (lispm-kernel-sessions-mode -1))
  nil)

(provide 'lispm-kernel-desktop)
;;; lispm-kernel-desktop.el ends here
