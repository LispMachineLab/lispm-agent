;;; lispm-chat-tools-test.el --- Tool results in chat  -*- lexical-binding: t; -*-

;; Copyright (C) 2027  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Exercise compact previews and folding without changing stored calls.

;;; Code:

(require 'lispm-test-helpers)

(ert-deftest lispm-test-chat-tool-preview-width ()
  "Bound long lines in columns, then recover the complete text on expansion."
  (with-temp-buffer
    (let* ((lispm-chat-expanded (make-hash-table :test #'equal))
           (lispm-chat-rendered (make-hash-table :test #'equal))
           (long (concat (make-string 40 ?界) (make-string 4000 ?x)))
           (result (concat long "\nsecond\n  third  "))
           (item (list :kind 'tool :key "t" :name "run_shell" :state "DONE"
                       :input (list (cons 'command long)) :result result))
           (width 40))
      (cl-letf (((symbol-function 'lispm-chat-width) (lambda () width)))
        (let ((narrow (car (lispm-chat-item-strings (list item)))))
          (should (string-search "(TAB to expand)" narrow))
          (dolist (line (split-string narrow "\n"))
            (should (<= (string-width line) width)))
          (setq width 80)
          (should (> (length (car (lispm-chat-item-strings (list item)))) (length narrow))))
        (let* ((lispm-chat-preview-lines 1)
               (short (lispm-chat--result-lines item nil)))
          (should (= (length short) 2))
          (should (string-search "+2 lines (TAB to expand)" (cadr short))))
        (puthash "t" t lispm-chat-expanded)
        (insert (car (lispm-chat-item-strings (list item))))
        (goto-char (point-min))
        (search-forward "  ⎿  ")
        (should (equal (lispm-chat-filter-buffer-substring (point) (1- (point-max))) result))))))

(ert-deftest lispm-test-chat-tool-states ()
  "Make denial and failure readable without color and keep both visible."
  (let ((done '(:kind tool :name "run_shell" :state "DONE" :key "ok")))
    (dolist (entry '(("DENIED" . "Denied · Bash") ("FAILED" . "Failed · Bash")
                     ("WAITING" . "Waiting for your approval…")))
      (let* ((item (list :kind 'tool :name "run_shell" :state (car entry) :key "other"))
             (items (list done done item done done)))
        (should (string-search (cdr entry) (lispm-chat--tool item)))
        (should (equal items (lispm-chat-group-tools items)))))
    (should-not (lispm-chat--successful-tool-p (append done '(:failed t))))
    (should-not (lispm-chat--successful-tool-p (append done '(:stopped "Stopped"))))))

(ert-deftest lispm-test-chat-tool-group ()
  "TAB opens a group and its members independently, preserving call actions."
  (lispm-test-env
    (dolist (file '("a.txt" "b.txt" "c.txt"))
      (with-temp-file (expand-file-name file project) (insert "Contents of " file "\n")))
    (let* ((agent (lispm-defagent tester "Test agent." :root project))
           (chat (lispm-chat agent)))
      (setq lispm-test--scripts
            `((tester
               ,(lispm-test--msg "tool_use"
                                 (lispm-test--tool "t1" "read_file" '((path . "a.txt")))
                                 (lispm-test--tool "t2" "read_file" '((path . "b.txt")))
                                 (lispm-test--tool "t3" "read_file" '((path . "c.txt"))))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
      (lispm-test--chat-type chat "Read all")
      (should (lispm-test--wait (lispm-test--idle-p agent)))
      (should-not (string-search "Read(b.txt)" (lispm-test--chat-text chat)))
      (with-current-buffer chat
        (goto-char (point-min))
        (search-forward "3 tools completed")
        (let* ((key (get-text-property (point) 'lispm-chat-key))
               (items (lispm-chat--items agent))
               (calls (seq-filter (lambda (item) (eq (plist-get item :kind) 'tool))
                                  (lispm-chat-items (lispm-agent-buffer agent)))))
          (should (= (length calls) 3))
          (should key)
          (lispm-chat-toggle)
          (goto-char (point-min))
          (search-forward "3 tools completed")
          (should (equal key (get-text-property (point) 'lispm-chat-key)))
          (search-forward "Read(b.txt)")
          (beginning-of-line)
          (should (equal (lispm-object-at) (list 'call (symbol-name (lispm-agent-name agent)) "t2")))
          (should (equal (get-text-property (point) 'lispm-chat-key) "t2"))
          (should (equal (get-text-property (point) 'lispm-section-pos)
                         (plist-get (cadr calls) :section-pos)))
          (lispm-chat-toggle)
          (should (string-search "Contents of b.txt" (buffer-string)))
          (should-not (string-search "Contents of a.txt" (buffer-string)))
          (goto-char (point-min))
          (search-forward "3 tools completed")
          (lispm-chat-toggle)
          (should-not (string-search "Read(b.txt)" (buffer-string)))
          (should (equal items lispm-chat-drawn-items))
          (should (equal items (lispm-chat--items agent))))))))

(provide 'lispm-chat-tools-test)
;;; lispm-chat-tools-test.el ends here
