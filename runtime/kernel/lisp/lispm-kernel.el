;;; lispm-kernel.el --- LispM's kernel, a Lisp beside Emacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-kernel
;; Version: 0.10.1
;; Package-Requires: ((emacs "30.1"))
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

;; The kernel is a Common Lisp program, SBCL's runtime and the kernel's
;; core in one executable, that does work Emacs should not wait on, on
;; threads of its own.  Emacs runs it as a process and the two talk in
;; S-expressions, one per line:
;;
;;   Emacs   (submit ID JOB INPUT :owner O :generation G :priority P)
;;           (cancel ID)  (supersede OWNER GENERATION)  (stats)
;;   kernel  (hello :protocol 1 ...)
;;           (chunk ID DATA) ... (done ID STATUS VALUE)
;;
;; `lispm-kernel-start' runs a kernel and returns its runtime;
;; `lispm-kernel-submit' asks it for a job, and the callback hears each
;; chunk and then, once, how the request ended: `success', `failed',
;; `cancelled' or `rejected' as the kernel says, `timeout' after
;; `lispm-kernel-request-timeout', or `lost' when the kernel exits first.
;; An owner's requests of an older generation than its current one are
;; cancelled and their callbacks hear nothing more.
;;
;; What the kernel writes wakes Emacs as any process output does, and is
;; taken in a slice at a time, `lispm-kernel-slice-seconds' long, giving
;; way to typing: by a timer, or by `lispm-kernel-scheduler', which a
;; host may set to a clock of its own, as LispM Desktop does to its frame
;; clock.  Callbacks run on Emacs's thread and cannot be preempted; they
;; should be short.
;; The program comes from lispm-kernel-program.el.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst lispm-kernel-protocol 1
  "The protocol this Lisp speaks; a kernel saying another is refused.")

(define-error 'lispm-kernel-error "LispM kernel error")
(define-error 'lispm-kernel-wire-error "Invalid kernel wire datum" 'lispm-kernel-error)
(define-error 'lispm-kernel-state-error "Kernel state error" 'lispm-kernel-error)

(defgroup lispm-kernel nil
  "LispM's kernel: background work done in a Lisp of its own."
  :group 'applications)

(defcustom lispm-kernel-slice-seconds 0.003
  "Seconds Emacs spends taking in the kernel's messages at a time.
It gives way to typing after them; one callback can take longer."
  :type 'number)

(defcustom lispm-kernel-request-timeout 60
  "Seconds a request may take before its callback hears `timeout'.
The kernel is asked to cancel it.  Nil waits for ever."
  :type '(choice (const :tag "Never" nil) number))

(defvar lispm-kernel-scheduler nil
  "Nil, or a function that schedules the taking in of a runtime's messages.
It is called with the runtime and returns non-nil when it took it; else a
timer does.  It calls `lispm-kernel-dispatch' later, with
`lispm-kernel-slice-seconds' bound to its budget.")

(defvar lispm-kernel-event-functions nil
  "Functions called with `(RUNTIME MESSAGE)' for kernel agent-plane events.")

(defvar lispm-kernel--runtimes nil
  "Runtimes not yet stopped, so unloading can stop them.")

(cl-defstruct (lispm-kernel-runtime (:constructor lispm-kernel--make-runtime)
                                    (:copier nil))
  "A kernel process and what Emacs keeps of its requests."
  process stderr program host hello socket-path event-handler
  (started (float-time))
  (next-id 0)
  ;; Lines received and not yet handled: INCOMING newest first, READY oldest first.
  (incoming nil) (ready nil)
  ;; Pieces of the line being received, newest first.
  (partial nil)
  timer expiry-timer
  (closed nil) (exited nil) exited-at (dispatching nil)
  (overruns 0) last-error
  (requests (make-hash-table :test #'eql))
  (generations (make-hash-table :test #'eql))
  ;; Callbacks waiting for (stats ...) and (pong ...), oldest first, with tail pointer.
  (waiters nil)
  (waiters-tail nil)
  ;; Earliest possible deadline.  Completing it early costs at most one wake.
  expiry-at)

(cl-defstruct (lispm-kernel--pending (:constructor lispm-kernel--pending) (:copier nil))
  "A request waiting for its final word."
  callback owner generation deadline)

;;;; Remote hosts and paths

(declare-function tramp-dissect-file-name "tramp" (name &optional nodefault))
(declare-function tramp-file-name-method "tramp" (vec))
(declare-function tramp-file-name-host "tramp" (vec))
(declare-function tramp-file-name-hop "tramp" (vec))

(defconst lispm-kernel-ssh-methods '("ssh" "scp" "sshx" "scpx")
  "TRAMP methods that connect directly to an SSH host.")

(defun lispm-kernel-ssh-host (path)
  "Return the TRAMP prefix of PATH when it names a single-hop SSH host, else nil."
  (when-let* (((stringp path))
              (prefix (file-remote-p path)))
    (require 'tramp)
    (with-demoted-errors "lispm-kernel-ssh-host: %S"
      (let* ((vec (tramp-dissect-file-name path))
             (method (tramp-file-name-method vec))
             (host (tramp-file-name-host vec))
             (hop (and (fboundp 'tramp-file-name-hop) (tramp-file-name-hop vec))))
        (and (member method lispm-kernel-ssh-methods)
             (null hop)
             (stringp host)
             (not (string-empty-p host))
             prefix)))))

(defun lispm-kernel-same-host-p (runtime path)
  "Return non-nil when PATH belongs to the same host as RUNTIME."
  (and runtime
       (equal (lispm-kernel-runtime-host runtime)
              (and (stringp path) (file-remote-p path)))))

(defun lispm-kernel-local-path (path)
  "Return PATH without its TRAMP remote prefix, if any."
  (if (and (stringp path) (file-remote-p path))
      (file-remote-p path 'localname)
    path))

(defun lispm-kernel-host-path (runtime path)
  "Return PATH on RUNTIME's host, adding RUNTIME's TRAMP prefix when remote."
  (let ((host (if (lispm-kernel-runtime-p runtime)
                  (lispm-kernel-runtime-host runtime)
                runtime)))
    (if (and (stringp host) (stringp path) (not (file-remote-p path)))
        (concat host path)
      path)))

;;;; Starting and stopping

(defun lispm-kernel-start (program &optional host)
  "Run the kernel PROGRAM and return its runtime.
PROGRAM is an executable file, or a command list (EXECUTABLE . ARGS) such
as an SSH command running the kernel on HOST (a TRAMP remote prefix, or
nil for this computer).  Its standard error goes to the buffer
\" *lispm-kernel*\" (or \" *lispm-kernel HOST*\" when HOST is given)."
  (let ((command (if (consp program) program (and (stringp program) (list program)))))
    (unless (and (consp command)
                 (cl-every #'stringp command)
                 (if (consp program)
                     (if (file-name-absolute-p (car command))
                         (file-executable-p (car command))
                       (executable-find (car command)))
                   (file-executable-p (car command))))
      (signal 'lispm-kernel-state-error
              (list (format "No kernel program to run: %S" program))))
    (let* ((runtime (lispm-kernel--make-runtime :program program :host host))
           (default-directory (expand-file-name "~/"))
           (buffer (get-buffer-create (if host (format " *lispm-kernel %s*" host) " *lispm-kernel*")))
           (stderr (make-pipe-process :name "lispm-kernel stderr" :buffer buffer :noquery t
                                      :coding 'utf-8-unix
                                      :filter #'lispm-kernel--stderr-filter)))
      (setf (lispm-kernel-runtime-stderr runtime) stderr
            (lispm-kernel-runtime-process runtime)
            (make-process :name (if host (format "lispm-kernel<%s>" host) "lispm-kernel")
                          :command command :connection-type 'pipe
                          :noquery t :coding 'utf-8-unix :stderr stderr
                          :filter (lambda (_process string) (lispm-kernel--filter runtime string))
                          :sentinel (lambda (process _event) (lispm-kernel--sentinel runtime process))))
      (push runtime lispm-kernel--runtimes)
      runtime)))

(defun lispm-kernel-connect (socket-path &optional host)
  "Connect to a persistent LispM kernel listening on Unix SOCKET-PATH.
Return a live `lispm-kernel-runtime' speaking over that socket.  HOST,
when given, names the TRAMP host prefix for remote path translation."
  (unless (and (stringp socket-path) (not (string-empty-p socket-path)))
    (signal 'lispm-kernel-state-error
            (list (format "Invalid kernel socket path: %S" socket-path))))
  (let ((runtime (lispm-kernel--make-runtime :program socket-path
                                            :socket-path socket-path
                                            :host host)))
    (setf (lispm-kernel-runtime-process runtime)
          (make-network-process
           :name (format "lispm-kernel<%s>" (file-name-nondirectory socket-path))
           :family 'local
           :service socket-path
           :coding 'utf-8-unix
           :noquery t
           :filter (lambda (_process string) (lispm-kernel--filter runtime string))
           :sentinel (lambda (process _event) (lispm-kernel--sentinel runtime process))))
    (push runtime lispm-kernel--runtimes)
    runtime))

(defun lispm-kernel-detach (runtime)
  "Close Emacs's socket connection to RUNTIME without stopping its daemon.
Active `P_agents' sessions inside the kernel stay alive for reconnect."
  (when runtime
    (lispm-kernel-stop runtime)))

(defun lispm-kernel-quit (runtime)
  "Ask RUNTIME's kernel daemon to shut down cleanly and close its client."
  (when (lispm-kernel-live-p runtime)
    (ignore-errors (lispm-kernel--send runtime '(quit))))
  (when runtime
    (lispm-kernel-stop runtime)))

(defun lispm-kernel-feature-p (runtime feature)
  "Return non-nil when live RUNTIME advertises capability FEATURE."
  (and (lispm-kernel-live-p runtime)
       (memq feature (plist-get (lispm-kernel-runtime-hello runtime) :features))
       t))

(defun lispm-kernel--stderr-filter (process string)
  "Keep the last 64 KiB of STRING printed by kernel PROCESS on standard error."
  (when (buffer-live-p (process-buffer process))
    (with-current-buffer (process-buffer process)
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (insert string)
        (when (> (buffer-size) 65536)
          (delete-region (point-min) (- (point-max) 65536)))))))

(defun lispm-kernel-live-p (runtime)
  "Return non-nil while RUNTIME's kernel runs and takes requests."
  (and runtime
       (not (lispm-kernel-runtime-closed runtime))
       (not (lispm-kernel-runtime-exited runtime))
       (process-live-p (lispm-kernel-runtime-process runtime))
       t))

(defun lispm-kernel-why-not-running (runtime)
  "Return why RUNTIME's kernel does not run, a sentence, or nil while it does.
A kernel whose exit Emacs has not heard of yet says so from its process."
  (unless (lispm-kernel-live-p runtime)
    (or (lispm-kernel-runtime-last-error runtime)
        (lispm-kernel-runtime-exited runtime)
        (and (lispm-kernel-runtime-closed runtime) "the kernel was stopped")
        (let ((process (lispm-kernel-runtime-process runtime)))
          (format "the kernel exited (%s %s)" (process-status process) (process-exit-status process))))))

(defun lispm-kernel-pending-p (runtime)
  "Return non-nil while RUNTIME has requests waiting or messages to take in."
  (and (not (lispm-kernel-runtime-closed runtime))
       (or (> (hash-table-count (lispm-kernel-runtime-requests runtime)) 0)
           (lispm-kernel-runtime-waiters runtime)
           (lispm-kernel--lines-p runtime))
       t))

(defun lispm-kernel--cancel-timers (runtime)
  "Cancel all active dispatch and expiry timers of RUNTIME."
  (dolist (timer (list (lispm-kernel-runtime-timer runtime) (lispm-kernel-runtime-expiry-timer runtime)))
    (when timer (cancel-timer timer)))
  (setf (lispm-kernel-runtime-timer runtime) nil
        (lispm-kernel-runtime-expiry-timer runtime) nil
        (lispm-kernel-runtime-expiry-at runtime) nil))

(defun lispm-kernel-stop (runtime)
  "Stop RUNTIME's kernel at once, without waiting for its work.
Callbacks waiting hear nothing more."
  (unless (lispm-kernel-runtime-closed runtime)
    (setf (lispm-kernel-runtime-closed runtime) t)
    (setq lispm-kernel--runtimes (delq runtime lispm-kernel--runtimes))
    (lispm-kernel--cancel-timers runtime)
    (clrhash (lispm-kernel-runtime-requests runtime))
    (setf (lispm-kernel-runtime-waiters runtime) nil
          (lispm-kernel-runtime-waiters-tail runtime) nil
          (lispm-kernel-runtime-incoming runtime) nil
          (lispm-kernel-runtime-ready runtime) nil
          (lispm-kernel-runtime-partial runtime) nil)
    (dolist (process (list (lispm-kernel-runtime-process runtime) (lispm-kernel-runtime-stderr runtime)))
      (when (process-live-p process)
        (delete-process process)))))

(defun lispm-kernel-unload-function ()
  "Stop every kernel before `unload-feature' removes this library."
  (mapc #'lispm-kernel-stop (copy-sequence lispm-kernel--runtimes))
  nil)

;;;; Sending

(defun lispm-kernel--wire-symbol-p (symbol)
  "Return non-nil when SYMBOL's name reads back as that symbol in the kernel.
Allowed characters are ASCII letters, digits and `_/*+<>=!?-', after the
leading colon for a keyword, not starting with `?' and not a number token
such as `1+' or `e1'."
  (let ((name (string-remove-prefix ":" (symbol-name symbol))))
    (and (string-match-p "\\`[a-zA-Z0-9_/*+<>=!-][a-zA-Z0-9_/*+<>=!?-]*\\'" name)
         (not (and (string-match-p "[0-9]" name)
                   (string-match-p "\\`[-+.eE0-9]+\\'" name))))))

(defun lispm-kernel--wire-p (datum &optional depth)
  "Return non-nil when DATUM at nesting DEPTH can cross the wire to the kernel.
Allowed values are integers, strings, plain symbols, proper lists and
vectors of them, nested at most 63 deep so the enclosing command is at
most 64 deep."
  (let ((depth (or depth 0)))
    (and (<= depth 63)
         (cond ((or (null datum) (eq datum t) (integerp datum) (stringp datum)) t)
               ((symbolp datum) (lispm-kernel--wire-symbol-p datum))
               ((consp datum)
                (and (proper-list-p datum)
                     (cl-every (lambda (item) (lispm-kernel--wire-p item (1+ depth))) datum)))
               ((vectorp datum)
                (cl-every (lambda (item) (lispm-kernel--wire-p item (1+ depth))) datum))))))

(defun lispm-kernel--plain (datum)
  "Return DATUM normalized for wire serialization.
Text properties are stripped from strings, and unibyte UTF-8 strings (such
as `json-serialize' output) are decoded into multibyte characters so
`prin1-to-string' does not emit raw octal byte escapes."
  (cond ((stringp datum)
         (let ((s (substring-no-properties datum)))
           (if (multibyte-string-p s)
               s
             (decode-coding-string s 'utf-8))))
        ((proper-list-p datum) (mapcar #'lispm-kernel--plain datum))
        ((and (vectorp datum) (not (stringp datum))) (vconcat (mapcar #'lispm-kernel--plain datum)))
        (t datum)))

(defun lispm-kernel--send (runtime form)
  "Send FORM to RUNTIME's kernel, on one line."
  (let ((print-escape-newlines t)
        (print-escape-control-characters t)
        (print-escape-nonascii nil)
        (print-escape-multibyte nil)
        (print-length nil)
        (print-level nil)
        (print-circle nil)
        ;; (quote x) as it is, not 'x, which the kernel does not read.
        (print-quoted nil)
        (print-integers-as-characters nil))
    (process-send-string (lispm-kernel-runtime-process runtime)
                         (concat (prin1-to-string form) "\n"))))

(cl-defun lispm-kernel-submit (runtime job input &key (owner 0) (generation 0) (priority 0)
                                       on-result (timeout lispm-kernel-request-timeout))
  "Ask RUNTIME's kernel for JOB, a symbol, with INPUT; return the request's id.
INPUT is made of integers, strings, plain symbols, lists and vectors.
ON-RESULT is called with KIND and VALUE for each `chunk' the job emits,
then once with how the request ended: `success' and its result,
`failed' and why, `cancelled', or `rejected' and why (`capacity',
`stale', `unknown-job'); `timeout' when it takes longer than TIMEOUT
seconds, the kernel being asked to cancel it; `lost' when the kernel
exits first.  OWNER's requests of a GENERATION older than one submitted
or superseded later are cancelled, and their callbacks hear nothing
more.  Of PRIORITY, -100 to 100, a higher one runs first."
  (unless (lispm-kernel-live-p runtime)
    (signal 'lispm-kernel-state-error '("The kernel is not running")))
  (setq input (lispm-kernel--plain input))
  (unless (and (symbolp job) (lispm-kernel--wire-p job) (lispm-kernel--wire-p input))
    (signal 'lispm-kernel-wire-error
            (list (format "Only integers, strings, symbols, lists and vectors go to the kernel: %S"
                          input))))
  (unless (and (integerp owner) (integerp generation) (integerp priority) (<= -100 priority 100))
    (signal 'lispm-kernel-wire-error
            '("Owner and generation are integers, priority one from -100 to 100")))
  (let ((generations (lispm-kernel-runtime-generations runtime)))
    (when (< generation (gethash owner generations 0))
      (signal 'lispm-kernel-state-error
              (list (format "Generation %s of owner %s is older than its current one"
                            generation owner))))
    (puthash owner generation generations))
  (let ((id (cl-incf (lispm-kernel-runtime-next-id runtime))))
    (puthash id (lispm-kernel--pending :callback on-result :owner owner :generation generation
                                       :deadline (and timeout (+ (float-time) timeout)))
             (lispm-kernel-runtime-requests runtime))
    (condition-case error
        (lispm-kernel--send runtime `(submit ,id ,job ,input :owner ,owner :generation ,generation
                                             :priority ,priority))
      ;; The kernel went away meanwhile: the request was never made.
      (error (remhash id (lispm-kernel-runtime-requests runtime))
             (signal (car error) (cdr error))))
    (when timeout
      (when-let* ((pending (gethash id (lispm-kernel-runtime-requests runtime))))
        (lispm-kernel--arm-expiry runtime (lispm-kernel--pending-deadline pending))))
    id))

(defun lispm-kernel-cancel (runtime id)
  "Ask RUNTIME's kernel to cancel request ID; its callback hears `cancelled'."
  (when (lispm-kernel-live-p runtime)
    (lispm-kernel--send runtime `(cancel ,id))))

(defun lispm-kernel-supersede (runtime owner generation)
  "Make GENERATION OWNER's current generation in RUNTIME.
Older requests of OWNER are cancelled, and their callbacks hear nothing more."
  (let ((generations (lispm-kernel-runtime-generations runtime)))
    (when (< generation (gethash owner generations 0))
      (signal 'lispm-kernel-state-error
              (list (format "Generation %s of owner %s is older than its current one"
                            generation owner))))
    (puthash owner generation generations))
  (when (lispm-kernel-live-p runtime)
    (lispm-kernel--send runtime `(supersede ,owner ,generation))))

(defun lispm-kernel--enqueue-waiter (runtime entry)
  "Append waiter ENTRY to RUNTIME's waiter queue in O(1) time."
  (let ((cell (list entry)))
    (if (lispm-kernel-runtime-waiters-tail runtime)
        (setcdr (lispm-kernel-runtime-waiters-tail runtime) cell)
      (setf (lispm-kernel-runtime-waiters runtime) cell))
    (setf (lispm-kernel-runtime-waiters-tail runtime) cell)))

(defun lispm-kernel--pop-waiter (runtime kind &optional exact)
  "Remove and return the oldest waiter for KIND in RUNTIME, or nil.
When EXACT is given, remove only that failed send, preserving reply order."
  (let ((prev nil)
        (cursor (lispm-kernel-runtime-waiters runtime))
        (found nil))
    (while (and cursor (not found))
      (if (and (eq (caar cursor) kind) (or (not exact) (eq (car cursor) exact)))
          (progn
            (setq found (car cursor))
            (if prev
                (setcdr prev (cdr cursor))
              (setf (lispm-kernel-runtime-waiters runtime) (cdr cursor)))
            (when (null (cdr cursor))
              (setf (lispm-kernel-runtime-waiters-tail runtime) prev)))
        (setq prev cursor
              cursor (cdr cursor))))
    found))

(defun lispm-kernel--ask (runtime kind form callback)
  "Send FORM to RUNTIME's kernel and pass the KIND reply tail to CALLBACK."
  (when (lispm-kernel-live-p runtime)
    (let ((entry (cons kind callback))
          (sent nil))
      (lispm-kernel--enqueue-waiter runtime entry)
      (unwind-protect
          (progn
            (lispm-kernel--send runtime form)
            (setq sent t))
        (unless sent
          (lispm-kernel--pop-waiter runtime kind entry))))))

(defun lispm-kernel-stats (runtime callback)
  "Call CALLBACK with a plist of what RUNTIME's kernel holds and has done."
  (lispm-kernel--ask runtime 'stats '(stats) (lambda (arguments) (funcall callback (car arguments)))))

(defun lispm-kernel-ping (runtime callback &rest data)
  "Call CALLBACK with DATA once RUNTIME's kernel has echoed it back."
  (lispm-kernel--ask runtime 'pong `(ping ,@data) callback))

(defun lispm-kernel-clear-caches (runtime)
  "Make RUNTIME's kernel forget what its jobs keep between requests."
  (when (lispm-kernel-live-p runtime)
    (lispm-kernel--send runtime '(clear-caches))))

(defun lispm-kernel-send-control (runtime form)
  "Validate and send control-plane FORM (without request id) to RUNTIME."
  (unless (lispm-kernel-live-p runtime)
    (signal 'lispm-kernel-state-error '("The kernel is not running")))
  (let ((plain (lispm-kernel--plain form)))
    (unless (lispm-kernel--wire-p plain)
      (signal 'lispm-kernel-wire-error
              (list (format "Control form is not wire-safe: %S" plain))))
    (lispm-kernel--send runtime plain)
    t))

;;;; Receiving

(defun lispm-kernel--filter (runtime string)
  "Queue the lines of STRING, output of RUNTIME's kernel, and schedule them."
  (unless (lispm-kernel-runtime-closed runtime)
    (let ((start 0) newline)
      (while (setq newline (string-search "\n" string start))
        (let ((piece (substring string start newline)))
          (push (if (lispm-kernel-runtime-partial runtime)
                    (prog1 (apply #'concat (nreverse (cons piece (lispm-kernel-runtime-partial runtime))))
                      (setf (lispm-kernel-runtime-partial runtime) nil))
                  piece)
                (lispm-kernel-runtime-incoming runtime)))
        (setq start (1+ newline)))
      (when (< start (length string))
        (push (substring string start) (lispm-kernel-runtime-partial runtime))))
    (lispm-kernel--schedule runtime)))

(defun lispm-kernel--sentinel (runtime process)
  "Note that RUNTIME's kernel PROCESS has exited."
  (unless (or (process-live-p process) (lispm-kernel-runtime-closed runtime))
    (setf (lispm-kernel-runtime-exited runtime)
          (format "the kernel exited (%s %s)" (process-status process) (process-exit-status process))
          (lispm-kernel-runtime-exited-at runtime) (float-time))
    (lispm-kernel--schedule runtime)))

(defun lispm-kernel--tick (runtime)
  "Run one scheduled dispatch slice for RUNTIME."
  (setf (lispm-kernel-runtime-timer runtime) nil)
  (lispm-kernel-dispatch runtime))

(defun lispm-kernel--schedule (runtime)
  "Have RUNTIME's messages taken in soon, by `lispm-kernel-scheduler' or a timer."
  (unless (or (lispm-kernel-runtime-closed runtime)
              (and lispm-kernel-scheduler (funcall lispm-kernel-scheduler runtime))
              (lispm-kernel-runtime-timer runtime))
    (setf (lispm-kernel-runtime-timer runtime)
          (run-at-time 0 nil #'lispm-kernel--tick runtime))))

(defun lispm-kernel--next-line (runtime)
  "Return the oldest line of RUNTIME not handled yet, removing it, or nil."
  (unless (lispm-kernel-runtime-ready runtime)
    (setf (lispm-kernel-runtime-ready runtime) (nreverse (lispm-kernel-runtime-incoming runtime))
          (lispm-kernel-runtime-incoming runtime) nil))
  (pop (lispm-kernel-runtime-ready runtime)))

(defun lispm-kernel--lines-p (runtime)
  "Return non-nil when RUNTIME has queued incoming or ready lines."
  (or (lispm-kernel-runtime-ready runtime) (lispm-kernel-runtime-incoming runtime)))

(defun lispm-kernel-dispatch (runtime)
  "Take in RUNTIME's messages for up to `lispm-kernel-slice-seconds'.
At least one message is processed per slice, yielding to pending input
afterwards and rescheduling any remainder.  Never re-enters itself."
  (unless (or (lispm-kernel-runtime-closed runtime) (lispm-kernel-runtime-dispatching runtime))
    (setf (lispm-kernel-runtime-dispatching runtime) t)
    (unwind-protect
        (let ((deadline (+ (float-time) (max 0 lispm-kernel-slice-seconds)))
              (first t))
          (while (and (not (lispm-kernel-runtime-closed runtime))
                      (lispm-kernel--lines-p runtime)
                      (or first (and (< (float-time) deadline) (not (input-pending-p)))))
            (setq first nil)
            (lispm-kernel--handle runtime (lispm-kernel--next-line runtime)))
          (unless (lispm-kernel-runtime-closed runtime)
            (lispm-kernel--expire runtime)
            (when (and (lispm-kernel-runtime-exited runtime) (not (lispm-kernel--lines-p runtime)))
              (lispm-kernel--abandon runtime))))
      (setf (lispm-kernel-runtime-dispatching runtime) nil)
      (when (and (not (lispm-kernel-runtime-closed runtime)) (lispm-kernel--lines-p runtime))
        (lispm-kernel--schedule runtime)))))

(defun lispm-kernel--handle (runtime line)
  "Act on LINE, one message of RUNTIME's kernel."
  (pcase (condition-case error
             (car (read-from-string line))
           (error (list 'unreadable (error-message-string error))))
    (`(hello . ,properties)
     (setf (lispm-kernel-runtime-hello runtime) properties)
     (unless (eql (plist-get properties :protocol) lispm-kernel-protocol)
       (setf (lispm-kernel-runtime-last-error runtime)
             (format "the kernel speaks protocol %S, not %S"
                     (plist-get properties :protocol) lispm-kernel-protocol))
       (lispm-kernel--abandon runtime)))
    (`(chunk ,id ,data) (lispm-kernel--deliver runtime id 'chunk data nil))
    (`(done ,id ,status ,value) (lispm-kernel--deliver runtime id status value t))
    (`(,(and kind (or 'stats 'pong)) . ,arguments)
     (when-let* ((waiter (lispm-kernel--pop-waiter runtime kind)))
       (lispm-kernel--call runtime (cdr waiter) arguments)))
    ((and message
          (guard (memq (car message)
                       '(turn-event editor-effect-request approval-request
                                    agent-snapshot agent-list))))
     (when-let* ((handler (lispm-kernel-runtime-event-handler runtime)))
       (lispm-kernel--call runtime handler message))
     (dolist (fn lispm-kernel-event-functions)
       (lispm-kernel--call runtime fn runtime message)))
    (message (setf (lispm-kernel-runtime-last-error runtime) message))))

(defun lispm-kernel--call (runtime function &rest arguments)
  "Call FUNCTION with ARGUMENTS, keeping an error it signals in RUNTIME."
  (when function
    (let ((started (float-time)))
      (condition-case error
          (apply function arguments)
        (error (setf (lispm-kernel-runtime-last-error runtime) error)))
      (when (> (- (float-time) started) lispm-kernel-slice-seconds)
        (cl-incf (lispm-kernel-runtime-overruns runtime))))))

(defun lispm-kernel--current-p (runtime pending)
  "Return non-nil when PENDING's generation is current in RUNTIME."
  (= (lispm-kernel--pending-generation pending)
     (gethash (lispm-kernel--pending-owner pending) (lispm-kernel-runtime-generations runtime) 0)))

(defun lispm-kernel--deliver (runtime id kind value final)
  "Deliver KIND and VALUE to request ID's callback in RUNTIME; FINAL ends it."
  (let ((pending (gethash id (lispm-kernel-runtime-requests runtime))))
    (when pending
      (when final
        (remhash id (lispm-kernel-runtime-requests runtime))
        (when (zerop (hash-table-count (lispm-kernel-runtime-requests runtime)))
          (lispm-kernel--disarm runtime)))
      (when (lispm-kernel--current-p runtime pending)
        (lispm-kernel--call runtime (lispm-kernel--pending-callback pending) kind value)))))

(defun lispm-kernel--disarm (runtime)
  "Cancel only the request deadline alarm of RUNTIME."
  (when-let* ((timer (lispm-kernel-runtime-expiry-timer runtime)))
    (cancel-timer timer))
  (setf (lispm-kernel-runtime-expiry-timer runtime) nil
        (lispm-kernel-runtime-expiry-at runtime) nil))

(defun lispm-kernel--arm-expiry (runtime deadline)
  "Move the single alarm earlier if DEADLINE precedes it in RUNTIME."
  (let ((at (lispm-kernel-runtime-expiry-at runtime)))
    (when (and deadline (or (not at) (< deadline at)))
      (lispm-kernel--disarm runtime)
      (setf (lispm-kernel-runtime-expiry-at runtime) deadline
            (lispm-kernel-runtime-expiry-timer runtime)
            (run-at-time (max 0 (- deadline (float-time))) nil
                         #'lispm-kernel--expire runtime t)))))

(defun lispm-kernel--earliest-deadline (runtime)
  "Return the earliest pending deadline in RUNTIME, or nil."
  (let (earliest)
    (maphash (lambda (_id pending)
               (when-let* ((d (lispm-kernel--pending-deadline pending)))
                 (when (or (not earliest) (< d earliest))
                   (setq earliest d))))
             (lispm-kernel-runtime-requests runtime))
    earliest))

(defun lispm-kernel--expire (runtime &optional alarm)
  "Settle expired requests in RUNTIME.  ALARM also handles early wakes.
A normal dispatch slice does no table walk until the cached lower bound."
  (when-let* ((at (lispm-kernel-runtime-expiry-at runtime))
              (now (float-time))
              ((or alarm (>= now at))))
    (lispm-kernel--disarm runtime)
    (let (expired next (settled-all nil))
      (maphash (lambda (id pending)
                 (when-let* ((d (lispm-kernel--pending-deadline pending)))
                   (cond ((<= d now) (push id expired))
                         ((or (not next) (< d next)) (setq next d)))))
               (lispm-kernel-runtime-requests runtime))
      ;; Arm before callbacks, which may stop the runtime or submit new work.
      (lispm-kernel--arm-expiry runtime next)
      (unwind-protect
          (progn
            (dolist (id (sort expired #'<))
              (when (gethash id (lispm-kernel-runtime-requests runtime))
                (condition-case err (lispm-kernel-cancel runtime id)
                  (error (setf (lispm-kernel-runtime-last-error runtime) err)))
                (lispm-kernel--deliver runtime id 'timeout nil t)))
            (setq settled-all t))
        (unless (or settled-all (lispm-kernel-runtime-closed runtime))
          (lispm-kernel--arm-expiry runtime (lispm-kernel--earliest-deadline runtime)))))))

(defun lispm-kernel--abandon (runtime)
  "End every request of RUNTIME with `lost': its kernel will not answer."
  (unless (lispm-kernel-runtime-last-error runtime)
    (setf (lispm-kernel-runtime-last-error runtime) (lispm-kernel-runtime-exited runtime)))
  (unless (lispm-kernel-runtime-exited runtime)
    (setf (lispm-kernel-runtime-exited runtime) (lispm-kernel-runtime-last-error runtime)))
  (unless (lispm-kernel-runtime-exited-at runtime)
    (setf (lispm-kernel-runtime-exited-at runtime) (float-time)))
  (let (ids)
    (maphash (lambda (id _) (push id ids)) (lispm-kernel-runtime-requests runtime))
    (dolist (id (sort ids #'<))
      (lispm-kernel--deliver runtime id 'lost nil t)))
  (setf (lispm-kernel-runtime-waiters runtime) nil
        (lispm-kernel-runtime-waiters-tail runtime) nil)
  (lispm-kernel--cancel-timers runtime)
  (when (process-live-p (lispm-kernel-runtime-process runtime))
    (delete-process (lispm-kernel-runtime-process runtime)))
  (let ((stderr (lispm-kernel-runtime-stderr runtime)))
    (when (process-live-p stderr)
      ;; What it said last, read before its pipe goes.
      (accept-process-output stderr 0 nil t)
      (delete-process stderr))))

(provide 'lispm-kernel)
;;; lispm-kernel.el ends here
