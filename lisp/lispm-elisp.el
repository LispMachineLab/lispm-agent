;;; lispm-elisp.el --- Elisp workers launched by LispM Kernel -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; run_elisp asks the optional LispM Kernel to start a fresh batch Emacs.
;; Only code and text cross the process boundary; the user's live Emacs
;; remains the domain of eval_elisp.  Keep the kernel request's id so
;; aborting a turn cancels that worker, never the shared kernel.

;;; Code:

(require 'lispm-job)
(require 'lispm-tools)

(declare-function lispm-kernel-live-p "lispm-kernel" (runtime))
(declare-function lispm-kernel-runtime-hello "lispm-kernel" (runtime))
(declare-function lispm-kernel-submit "lispm-kernel" (runtime job input &rest keys))
(declare-function lispm-kernel-cancel "lispm-kernel" (runtime id))
(declare-function lispm-kernel-exec-owner-id "lispm-kernel-exec" (&optional owner))
(defvar lispm-kernel-exec-runtime-function)

(defcustom lispm-elisp-program (expand-file-name invocation-name invocation-directory)
  "Emacs executable LispM Kernel starts for run_elisp."
  :type 'file
  :group 'lispm)

(defconst lispm-elisp--worker
  (expand-file-name "lispm-elisp-worker.el"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Bootstrap loaded by the worker, without the user's init file.")

(cl-defstruct (lispm-elisp--job (:constructor lispm-elisp--job-create) (:copier nil))
  "One agent's kernel request, and the bounded output received so far."
  agent runtime id done collector handle finished)

(defun lispm-elisp--active-jobs ()
  "Return active `lispm-elisp--job' records managed by `lispm-job'."
  (mapcar #'lispm-job-data (lispm-job-active nil 'elisp)))

(defconst lispm-elisp--recovery-hint
  "Enable LispM Kernel with :exec (e.g., lispm-kernel-desktop-mode) and retry run_elisp; use eval_elisp only for short live-editor queries."
  "Actionable recovery guidance when no exec worker runtime is available.")

(declare-function lispm-kernel-desktop-peek-runtime "lispm-kernel-desktop" (&optional root))
(declare-function lispm-kernel-desktop-runtime "lispm-kernel-desktop" (&optional root))
(declare-function lispm-kernel-exec--sessions-runtime "lispm-kernel-exec" (&optional directory))

(defconst lispm-elisp--program-recovery-hint
  "Set lispm-elisp-program to an executable absolute Emacs path and retry run_elisp."
  "Recovery guidance when `lispm-elisp-program' is missing or not executable.")

(defconst lispm-elisp--handshake-recovery-hint
  "Wait for the LispM Kernel handshake to complete and retry run_elisp."
  "Recovery guidance while a live kernel's initial hello is still pending.")

(defvar lispm-elisp-peek-runtime-function nil
  "Optional side-effect-free function returning a live exec kernel runtime.
Bound by callers such as `lispm-batch--with-environment' so `runtime_status'
can inspect an already-started runtime without invoking starting providers.")

(defun lispm-elisp--resolved-program ()
  "Return the normalized local executable path for `lispm-elisp-program', or nil.
Rejects remote TRAMP paths and directories."
  (when (and (stringp lispm-elisp-program)
             (not (file-remote-p lispm-elisp-program))
             (file-name-absolute-p lispm-elisp-program))
    (let ((resolved (expand-file-name lispm-elisp-program)))
      (when (and (not (file-remote-p resolved))
                 (file-regular-p resolved)
                 (file-executable-p resolved))
        resolved))))

(defun lispm-elisp--peek-runtime ()
  "Return `(ok . RUNTIME)' or `(unpeekable . nil)' without starting a kernel."
  (cond
   ((functionp lispm-elisp-peek-runtime-function)
    (cons 'ok (ignore-errors (funcall lispm-elisp-peek-runtime-function))))
   ((and (featurep 'lispm-kernel-exec)
         (boundp 'lispm-kernel-exec-runtime-function)
         lispm-kernel-exec-runtime-function)
    (cond
     ((memq lispm-kernel-exec-runtime-function
            '(lispm-kernel-desktop-runtime lispm-kernel-exec--sessions-runtime))
      (cons 'ok
            (when (and (fboundp 'lispm-kernel-desktop-peek-runtime)
                       (not (autoloadp (symbol-function 'lispm-kernel-desktop-peek-runtime)))
                       (or (eq lispm-kernel-exec-runtime-function #'lispm-kernel-desktop-runtime)
                           (bound-and-true-p lispm-kernel-desktop-mode)))
              (ignore-errors (lispm-kernel-desktop-peek-runtime)))))
     (t (cons 'unpeekable nil))))))

(defun lispm-elisp-worker-status ()
  "Return an alist of `run_elisp' worker readiness without loading libraries."
  (let* ((exec-ok (and (lispm-elisp--resolved-program) t))
         (peek (lispm-elisp--peek-runtime))
         (unpeekable (eq (car peek) 'unpeekable))
         (runtime (and (eq (car peek) 'ok) (cdr peek)))
         (live (and runtime (fboundp 'lispm-kernel-live-p)
                    (lispm-kernel-live-p runtime)))
         (hello (and live (fboundp 'lispm-kernel-runtime-hello)
                     (lispm-kernel-runtime-hello runtime)))
         (has-exec (and hello (memq :exec (plist-get hello :jobs))))
         (reason (cond
                  ((not exec-ok) "Emacs executable not found")
                  ((and (not (functionp lispm-elisp-peek-runtime-function))
                        (not (featurep 'lispm-kernel-exec)))
                   "lispm-kernel-exec not loaded")
                  (unpeekable "custom runtime provider cannot be peeked")
                  ((not live) "no live kernel runtime")
                  ((null hello) "kernel handshake pending")
                  ((not has-exec) "kernel lacks :exec job")
                  (t nil)))
         (ready (null reason))
         (recovery (cond (ready :null)
                         ((not exec-ok) lispm-elisp--program-recovery-hint)
                         ((and live (null hello)) lispm-elisp--handshake-recovery-hint)
                         (t lispm-elisp--recovery-hint))))
    (list (cons 'ready (if ready t :false))
          (cons 'reason (or reason :null))
          (cons 'active_workers (length (lispm-elisp--active-jobs)))
          (cons 'recovery recovery))))

(defun lispm-elisp--runtime ()
  "Return a running kernel that accepts exec jobs, or signal an error.
No worker is started in Emacs when the kernel is unavailable."
  (unless (require 'lispm-kernel-exec nil t)
    (error "run_elisp requires LispM Kernel. %s" lispm-elisp--recovery-hint))
  (let ((runtime (and lispm-kernel-exec-runtime-function
                      (funcall lispm-kernel-exec-runtime-function))))
    (unless (and runtime (lispm-kernel-live-p runtime)
                 (memq :exec (plist-get (lispm-kernel-runtime-hello runtime) :jobs)))
      (error "run_elisp requires a running LispM Kernel with :exec support. %s"
             lispm-elisp--recovery-hint))
    runtime))

(defun lispm-elisp--environment (directory)
  "The worker's environment in DIRECTORY, respecting Emacs's overrides."
  (let* ((remote (file-remote-p directory))
         (cwd (directory-file-name (if remote temporary-file-directory directory)))
         (seen (make-hash-table :test #'equal))
         (entries (if remote
                      (list (concat "LISPM_ELISP_ROOT=" (file-name-as-directory directory))
                            (concat "PWD=" cwd))
                    (list (concat "PWD=" cwd)))))
    (puthash "PWD" t seen)
    (puthash "LISPM_ELISP_ROOT" t seen)
    (dolist (entry process-environment)
      (let* ((equals (string-search "=" entry))
             (name (if equals (substring entry 0 equals) entry)))
        (unless (gethash name seen)
          (puthash name t seen)
          (when equals (push entry entries)))))
    (nreverse entries)))

(defun lispm-elisp--stop-kernel (job)
  "Abort JOB's kernel request if one was submitted."
  (setf (lispm-elisp--job-finished job) t)
  (when (lispm-elisp--job-id job)
    (ignore-errors
      (lispm-kernel-cancel (lispm-elisp--job-runtime job) (lispm-elisp--job-id job)))))

(defun lispm-elisp--cancel (job)
  "Cancel JOB alone and ignore any later messages about it."
  (if-let* ((handle (lispm-elisp--job-handle job)))
      (lispm-job-cancel handle)
    (lispm-elisp--stop-kernel job)))

(defun lispm-elisp--result (job kind value)
  "Take one kernel message, KIND and VALUE, for JOB."
  (unless (lispm-elisp--job-finished job)
    (if (eq kind 'chunk)
        (lispm-chunk-collector-push (lispm-elisp--job-collector job) value)
      (when (if-let* ((handle (lispm-elisp--job-handle job)))
                (lispm-job-finish handle)
              t)
        (setf (lispm-elisp--job-finished job) t)
        (let* ((collector (lispm-elisp--job-collector job))
               (output (lispm-chunk-collector-string collector))
               (errors (and (eq kind 'success)
                            (lispm-tools-strip-benign-stderr (plist-get value :stderr))))
               (ok (and (eq kind 'success) (eql (plist-get value :exit) 0)))
               (status (unless ok
                         (if (eq kind 'success)
                             (format "Worker %s %s"
                                     (if (plist-member value :signal) "signal" "exit")
                                     (or (plist-get value :signal) (plist-get value :exit)))
                           (format "Kernel worker %s: %s" kind value)))))
          (funcall (lispm-elisp--job-done job)
                   (string-join
                    (delq nil (list status output
                                    (and (lispm-chunk-collector-truncated-p collector)
                                         "[Worker output truncated]")
                                    (and errors (not (string-empty-p errors)) errors)))
                    "\n")
                   (not ok)))))))

(defun lispm-elisp--start (agent code timeout done)
  "Run CODE for AGENT in a kernel child for TIMEOUT seconds; call DONE."
  (let* ((timeout (or timeout 120))
         (directory (lispm-principal-root agent))
         (remote (file-remote-p directory))
         (cwd (directory-file-name (if remote temporary-file-directory directory))))
    (unless (and (integerp timeout) (<= 1 timeout 86400))
      (error "timeout must be an integer from 1 to 86400 seconds"))
    (unless (file-directory-p cwd)
      (error "No worker directory: %s" directory))
    (let ((program (or (lispm-elisp--resolved-program)
                       (error "No Emacs executable for run_elisp: %s" lispm-elisp-program))))
      (let* ((runtime (lispm-elisp--runtime))
             (collector (lispm-chunk-collector-create (max 0 lispm-tool-output-limit)))
             (job (lispm-elisp--job-create :agent agent :runtime runtime :done done
                                           :collector collector))
             (print-escape-newlines t)
             (print-escape-control-characters t))
        ;; Keep the id before C-g can unwind a submission that reached
        ;; the kernel.  The error/quit handler can then cancel it.
        (lispm-tools-with-async-start (lispm-elisp--cancel job)
          (setf (lispm-elisp--job-handle job)
                (lispm-job-register agent 'elisp
                                    (lambda () (lispm-elisp--stop-kernel job))
                                    job))
          (setf (lispm-elisp--job-id job)
                (lispm-kernel-submit
                 runtime 'exec
                 (list :program program
                     :args (list "-Q" "--batch" "--load" lispm-elisp--worker
                                 "--funcall" "lispm-elisp-worker-main")
                     :cwd cwd
                     :env (lispm-elisp--environment directory)
                     :stdin (concat (prin1-to-string code) "\n")
                     :timeout timeout)
               :owner (if (fboundp 'lispm-kernel-exec-owner-id)
                          (lispm-kernel-exec-owner-id (and agent (lispm-principal-id agent)))
                        4)
                 :timeout (+ timeout 10)
                 :on-result (lambda (kind value) (lispm-elisp--result job kind value))))))))
  nil)

(lispm-deftool run_elisp
    ((code string "Emacs Lisp forms to run in a fresh kernel-managed worker.")
     (timeout integer "Seconds before the kernel stops the worker (default 120, maximum 86400)."
              :optional t))
  "Run Emacs Lisp in a NEW PROCESS launched by LispM Kernel and return printed
output and the last value. Prefer this isolated bounded worker for transcript
or file parsing, JSON/JSONL processing, loops and batch computation so the
user's interactive Emacs stays responsive. Check runtime_status first to see
exec_worker readiness before dispatch. Each call starts a clean batch Emacs
with lexical binding in your local root. It has built-in libraries, but none
of the user's live buffers, variables, loaded packages or agent tools; require
any other libraries explicitly. Use eval_elisp only when you need live editor
state, and run_lisp for short compositions of agent tools. Keep file changes
in the dedicated edit tools. Requires a running LispM Kernel with exec support.
A missing or busy kernel fails the call; there is no local execution fallback.
Aborting a native LispM turn or closing its session or an external agent's
terminal cancels the worker. This is process isolation, not a sandbox."
  :permission exec
  :async t
  :preview (lambda (code &optional _timeout) (lispm-tools-code-writes-note code))
  (lispm-elisp--start (or lispm-current-agent (error "run_elisp needs an agent")) code timeout done))

(defun lispm-elisp-unload-function ()
  "Stop workers before unloading their callbacks."
  (lispm-job-cancel-kind 'elisp)
  (lispm-tools-unregister "run_elisp")
  nil)

(provide 'lispm-elisp)
;;; lispm-elisp.el ends here
