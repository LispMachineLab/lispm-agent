;;; lispm-windows-test.el --- ERT tests for native Windows support  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Unit tests verifying native Windows (`windows-nt') safety guards, path
;; validation, descriptor CRLF handling, diff fallback, and sandbox errors.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'lispm-util)
(require 'lispm-shell-classify)
(require 'lispm-merkle)
(require 'lispm-sandbox)
(require 'lispm-agents-ide)
(require 'lispm-agents-mcp)
(require 'lispm-agents-core)
(require 'lispm-mcp-server)

(ert-deftest lispm-windows-test-shell-classify-cmdproxy ()
  "On `windows-nt', local `cmdproxy.exe' and `cmd.exe' are never read-only."
  (let ((system-type 'windows-nt)
        (default-directory temporary-file-directory))
    (let ((shell-file-name "C:/emacs/libexec/cmdproxy.exe"))
      (should-not (lispm-shell-read-only-p "git status"))
      (should-not (lispm-shell-read-only-p "echo hello")))
    (let ((shell-file-name "cmd.exe"))
      (should-not (lispm-shell-read-only-p "ls -la")))
    (let ((shell-file-name "C:/Program Files/Git/bin/bash.exe"))
      (should (lispm-shell-read-only-p "git status")))))

(ert-deftest lispm-windows-test-merkle-safe-rel-path-rejects-windows-escapes ()
  "Merkle relative path validator rejects backslashes and drive prefixes."
  (should (lispm-merkle--safe-rel-path-p "src/main.el"))
  (should-not (lispm-merkle--safe-rel-path-p "src\\main.el"))
  (should-not (lispm-merkle--safe-rel-path-p "..\\secret"))
  (should-not (lispm-merkle--safe-rel-path-p "C:foo"))
  (should-not (lispm-merkle--safe-rel-path-p "c:/Windows/System32/cmd.exe"))
  (should-not (lispm-merkle--safe-rel-path-p "D:relative/path")))

(ert-deftest lispm-windows-test-agents-ide-lock-running-in-windows ()
  "IDE lock file sets `runningInWindows' to true on `windows-nt' and false elsewhere."
  (let* ((tmp (make-temp-file "lispm-win-ide-" t))
         (lispm-agents-ide-lock-directory (file-name-as-directory tmp))
         (session (lispm-agents-ide--make
                   :port 41234
                   :token "tok-win-test"
                   :directory tmp)))
    (unwind-protect
        (progn
          (let ((system-type 'windows-nt))
            (cl-letf (((symbol-function 'w32-convert-standard-filename) #'identity))
              (lispm-agents-ide--write-lock session)))
          (let* ((lock (lispm-agents-ide--lock-file session))
                 (json (with-temp-buffer
                         (insert-file-contents lock)
                         (json-parse-buffer :object-type 'alist :false-object :false))))
            (should (eq (alist-get 'runningInWindows json) t)))
          (let ((system-type 'gnu/linux))
            (lispm-agents-ide--write-lock session))
          (let* ((lock (lispm-agents-ide--lock-file session))
                 (json (with-temp-buffer
                         (insert-file-contents lock)
                         (json-parse-buffer :object-type 'alist :false-object :false))))
            (should (eq (alist-get 'runningInWindows json) :false))))
      (delete-directory tmp t))))

(ert-deftest lispm-windows-test-sandbox-signals-error ()
  "Sandbox prepare, prepare-async, and install signal `lispm-sandbox-error' on Windows."
  (let ((system-type 'windows-nt)
        (lispm-sandbox-level 'low))
    (should-error (lispm-sandbox-prepare '("git" "status") 'low)
                  :type 'lispm-sandbox-error)
    (should-error (lispm-sandbox-prepare-async '("git" "status") #'ignore 'low)
                  :type 'lispm-sandbox-error)
    (should-error (lispm-sandbox-install)
                  :type 'lispm-sandbox-error)
    ;; Level `none' must still work on Windows.
    (let ((run (lispm-sandbox-prepare '("git" "status") 'none)))
      (should (lispm-sandbox-run-p run))
      (should-not (lispm-sandbox-run-settings run)))))

(ert-deftest lispm-windows-test-eat-make-errors-on-windows ()
  "Calling `lispm-agents-eat-make' on Windows signals a clear `user-error'."
  (let ((system-type 'windows-nt))
    (should-error (lispm-agents-eat-make "test" "cmd.exe")
                  :type 'user-error)))

(ert-deftest lispm-windows-test-mcp-announce-sanitizes-colon ()
  "Peer announce replaces `:' with `_' on `windows-nt' to avoid illegal NTFS names."
  (let* ((tmp (make-temp-file "lispm-win-peers-" t))
         (lispm-agents-mcp-peer-directory tmp)
         (lispm-agents-mcp--announced nil)
         (server (lispm-mcp-server--session-make
                  :port 41235 :token "tok-peer" :directory tmp)))
    (unwind-protect
        (let ((system-type 'windows-nt))
          (cl-letf (((symbol-function 'w32-convert-standard-filename) #'identity))
            (let ((file (lispm-agents-mcp-announce server "AGENT_ID" "ns:peer:1")))
              (should (file-exists-p file))
              (should (equal (file-name-nondirectory file) "AGENT_ID=ns_peer_1")))))
      (delete-directory tmp t))))

(ert-deftest lispm-windows-test-mcp-descriptor-crlf ()
  "MCP descriptor reader strips CRLF line endings cleanly."
  (let ((tmp (make-temp-file "lispm-win-desc-")))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'raw-text-dos))
            (write-region "http://127.0.0.1:9999\r\ntoken-123\r\n42\r\n" nil tmp nil 'silent))
          (should (equal (lispm-mcp-server--read-descriptor tmp)
                         '("http://127.0.0.1:9999" "token-123" "42"))))
      (delete-file tmp))))

(ert-deftest lispm-windows-test-diff-falls-back-to-git ()
  "`lispm-diff' falls back to `git diff --no-index' when `diff' is missing."
  (let ((orig-find (symbol-function 'executable-find)))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (prog &optional remote)
                 (if (equal prog "diff")
                     nil
                   (funcall orig-find prog remote)))))
      (let ((out (lispm-diff "alpha\n" "beta\n" "sample.txt")))
        (should (string-search "-alpha" out))
        (should (string-search "+beta" out))))))

(provide 'lispm-windows-test)
;;; lispm-windows-test.el ends here
