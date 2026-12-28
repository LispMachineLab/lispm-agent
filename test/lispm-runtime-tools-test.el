;;; lispm-runtime-tools-test.el --- Runtime query tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Code:

(require 'lispm-runtime-tools)

(ert-deftest lispm-runtime-tools-test-buffer-tail-search ()
  "Log queries preserve editor state and retain original line numbers."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project)))
      (with-temp-buffer
        (insert "older\nError [x]\nrecent\nERROR [x]\nlast\n")
        (goto-char 12)
        (narrow-to-region 7 27)
        (let* ((before (list (point) (point-min) (point-max) (buffer-modified-p)))
               (call (lambda (&rest args)
                       (lispm-test--call agent "read_buffer"
                                        (cons (cons 'buffer (buffer-name)) args)))))
          (let ((result (funcall call '(tail . 3) '(query . "error [x]"))))
            (should-not (cdr result))
            (should (string-search "4\tERROR [x]" (car result)))
            (should-not (string-search "2\tError" (car result))))
          (should (string-search "5\tlast" (car (funcall call '(tail . 1)))))
          (should (string-search "2\tError [x]" (car (funcall call '(offset . 2) '(limit . 1)))))
          (should (string-search "No matching lines" (car (funcall call '(query . ".*")))))
          (should (equal before (list (point) (point-min) (point-max) (buffer-modified-p))))
          (dolist (args '(((tail . 1) (offset . 2)) ((tail . 0)) ((offset . 0))
                          ((limit . -1)) ((limit . 2001)) ((query . ""))))
            (should (cdr (apply call args)))))))))

(ert-deftest lispm-runtime-tools-test-buffer-output-bound ()
  "A huge line is never copied whole or allowed to hide the tail."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project))
          (lispm-tool-output-limit 500))
      (with-temp-buffer
        (insert (make-string 10000 ?x) "\nlast without newline")
        (let ((result (lispm-test--call agent "read_buffer" `((buffer . ,(buffer-name))))))
          (should (< (length (car result)) 500))
          (should (string-search "Buffer output truncated" (car result))))
        (let ((result (lispm-test--call agent "read_buffer"
                                       `((buffer . ,(buffer-name)) (tail . 1)))))
          (should (string-search "2\tlast without newline" (car result))))
        (erase-buffer)
        (should-not (cdr (lispm-test--call agent "read_buffer"
                                          `((buffer . ,(buffer-name)) (tail . 2)))))))))

(ert-deftest lispm-runtime-tools-test-symbol-bindings-and-source ()
  "Symbol queries distinguish default/local values and loaded provenance."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project))
          (file (expand-file-name "probe.el" project))
          (load-history (copy-sequence load-history)))
      (lispm-test--write file
                         ";;; -*- lexical-binding: t; -*-\n(defvar lispm-runtime-test-probe 1)\n(defun lispm-runtime-test-probe () 1)\n")
      (unwind-protect
          (progn
            (load file nil t t)
            (with-temp-buffer
              (set (make-local-variable 'lispm-runtime-test-probe) 9)
              (let ((default (lispm-test--call agent "describe_symbol" '((name . "lispm-runtime-test-probe"))))
                    (local (lispm-test--call agent "describe_symbol"
                                            `((name . "lispm-runtime-test-probe") (buffer . ,(buffer-name))))))
                (should (string-search "Binding: default\nValue: 1" (car default)))
                (should (string-search "Binding: buffer-local" (car local)))
                (should (string-search "Value: 9" (car local)))
                (should (string-search (concat "Loaded defvar from: " file) (car local)))
                (should (string-search (concat "Loaded defun from: " file) (car local))))
              (should (cdr (lispm-test--call agent "describe_symbol"
                                            '((name . "lispm-runtime-test-probe") (buffer . "no-such-buffer")))))))
        (makunbound 'lispm-runtime-test-probe)
        (fmakunbound 'lispm-runtime-test-probe)))))

(ert-deftest lispm-runtime-tools-test-no-load-and-provenance ()
  "Discovery distinguishes loaded and available copies without executing one."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester :root project))
           (file (expand-file-name "lispm-test-runtime-probe.el" project))
           (load-path (cons project load-path))
           (load-history (cons '("/previous/lispm-test-runtime-probe.elc") load-history)))
      (lispm-test--write file "(error \"Discovery must not load me\")\n")
      (let* ((result (lispm-test--call agent "runtime_status"
                                     '((libraries . ["lispm-test-runtime-probe" "lispm-no-such-library"])))))
        (should-not (cdr result))
        (let* ((data (lispm-json-decode (car result)))
               (libs (append (alist-get 'libraries data) nil)))
          (should (equal (alist-get 'emacs_version data) emacs-version))
          (should (equal (alist-get 'pid data) (emacs-pid)))
          (should (equal (alist-get 'loaded_file (car libs)) "/previous/lispm-test-runtime-probe.elc"))
          (should (equal (alist-get 'available_file (car libs)) file))
          (should-not (eq (alist-get 'loaded (cadr libs)) t))))
      (dolist (input '(((libraries . ["../lispm"])) ((libraries . [1]))))
        (should (cdr (lispm-test--call agent "runtime_status" input))))
      (let* ((lispm-tool-output-limit 500)
             (result (lispm-test--call agent "runtime_status" nil)))
        (should-not (cdr result))
        (should (<= (length (car result)) 500))
        (should (eq (alist-get 'libraries_truncated (lispm-json-decode (car result))) t))))))

(ert-deftest lispm-runtime-tools-test-exec-worker-readiness ()
  "runtime_status reports exec_worker readiness and recovery guidance without loading."
  (lispm-test-env
    (let ((agent (lispm-defagent tester :root project)))
      ;; Unavailable kernel reports ready=false with actionable recovery hint.
      (cl-letf (((symbol-function 'lispm-elisp-worker-status)
                 (lambda ()
                   '((ready . :false)
                     (reason . "no live kernel runtime")
                     (active_workers . 0)
                     (recovery . "Enable LispM Kernel with :exec and retry run_elisp.")))))
        (let* ((res (lispm-test--call agent "runtime_status" '((libraries . ["lispm-elisp"]))))
               (data (lispm-json-decode (car res)))
               (ew (alist-get 'exec_worker data)))
          (should-not (cdr res))
          (should-not (eq (alist-get 'ready ew) t))
          (should (equal (alist-get 'reason ew) "no live kernel runtime"))
          (should (string-search "run_elisp" (alist-get 'recovery ew)))))
      ;; Ready kernel reports ready=t and null recovery.
      (cl-letf (((symbol-function 'lispm-elisp-worker-status)
                 (lambda ()
                   '((ready . t) (reason . :null) (active_workers . 1) (recovery . :null)))))
        (let* ((res (lispm-test--call agent "runtime_status" '((libraries . ["lispm-elisp"]))))
               (data (lispm-json-decode (car res)))
               (ew (alist-get 'exec_worker data)))
          (should-not (cdr res))
          (should (eq (alist-get 'ready ew) t))
          (should (= (alist-get 'active_workers ew) 1))))
      ;; Non-starting peek: default sessions-runtime must NOT invoke `lispm-kernel-desktop-runtime'.
      (defvar lispm-kernel-exec-runtime-function)
      (defvar lispm-kernel-desktop-mode)
      (let ((lispm-kernel-exec-runtime-function #'lispm-kernel-exec--sessions-runtime)
            (lispm-kernel-desktop-mode t)
            (started nil))
        (cl-letf (((symbol-function 'featurep)
                   (lambda (f &optional _sub) (eq f 'lispm-kernel-exec)))
                  ((symbol-function 'lispm-kernel-desktop-runtime)
                   (lambda (&rest _) (setq started t) nil))
                  ((symbol-function 'lispm-kernel-exec--sessions-runtime)
                   (lambda (&rest _) (setq started t) nil))
                  ((symbol-function 'lispm-kernel-desktop-peek-runtime)
                   (lambda (&rest _) nil)))
          (let ((st (lispm-elisp-worker-status)))
            (should-not started)
            (should (eq (alist-get 'ready st) :false))
            (should (equal (alist-get 'reason st) "no live kernel runtime")))))
      ;; Missing, directory, or remote TRAMP executable gives executable-specific recovery hint.
      (dolist (bad (list "/no/such/emacs-binary" project "/ssh:example.invalid:/usr/bin/emacs"))
        (let ((lispm-elisp-program bad))
          (let ((st (lispm-elisp-worker-status)))
            (should (eq (alist-get 'ready st) :false))
            (should (string-search "lispm-elisp-program" (alist-get 'recovery st))))))
      ;; Batch peek provider (`lispm-elisp-peek-runtime-function') reports ready=t.
      (let ((lispm-elisp-peek-runtime-function (lambda () 'batch-rt)))
        (cl-letf (((symbol-function 'lispm-kernel-live-p) (lambda (_) t))
                  ((symbol-function 'lispm-kernel-runtime-hello)
                   (lambda (_) '(:jobs (:exec)))))
          (let ((st (lispm-elisp-worker-status)))
            (should (eq (alist-get 'ready st) t)))))
      ;; Pending handshake is distinguished from missing :exec job.
      (let ((lispm-kernel-exec-runtime-function #'lispm-kernel-desktop-runtime))
        (cl-letf (((symbol-function 'featurep)
                   (lambda (f &optional _sub) (eq f 'lispm-kernel-exec)))
                  ((symbol-function 'lispm-kernel-desktop-peek-runtime)
                   (lambda (&rest _) 'fake-rt))
                  ((symbol-function 'lispm-kernel-live-p) (lambda (_) t))
                  ((symbol-function 'lispm-kernel-runtime-hello) (lambda (_) nil)))
          (let ((st (lispm-elisp-worker-status)))
            (should (eq (alist-get 'ready st) :false))
            (should (equal (alist-get 'reason st) "kernel handshake pending")))))
      ;; Small output limit truncation must not mutate fallback recovery for later calls.
      (let ((orig (symbol-function 'lispm-elisp-worker-status)))
        (unwind-protect
            (progn
              (fmakunbound 'lispm-elisp-worker-status)
              (let ((lispm-tool-output-limit 450))
                (should-not (cdr (lispm-test--call agent "runtime_status" '((libraries . []))))))
              (let* ((res (lispm-test--call agent "runtime_status" '((libraries . []))))
                     (ew (alist-get 'exec_worker (lispm-json-decode (car res)))))
                (should (stringp (alist-get 'recovery ew)))))
          (fset 'lispm-elisp-worker-status orig))))))

(provide 'lispm-runtime-tools-test)
;;; lispm-runtime-tools-test.el ends here
