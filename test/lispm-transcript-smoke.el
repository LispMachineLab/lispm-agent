;;; lispm-transcript-smoke.el --- Non-batch reader keyboard smoke -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later
(require 'lispm-transcript-reader)

(defun lispm-transcript-smoke-run ()
  "Exercise actual key dispatch in an independent graphical or TTY Emacs.
Exit with zero on success, one on failure.  Do not run in a user's Emacs."
  (let ((source (generate-new-buffer " *smoke source*"))
        (view (generate-new-buffer "*Transcript smoke*")))
    (condition-case err
        (progn
          (with-current-buffer source
            (insert "* User\nQuestion\n* Assistant\n** Reply\nPublic reply\n"
                    "** DONE run_program\n*** Result\n#+begin_example\n"
                    (make-string 10000 ?x) "\n#+end_example\n"))
          (with-current-buffer view
            (lispm-transcript-reader-mode)
            (setq lispm-transcript-reader-source source)
            (lispm-transcript-reader--render nil))
          (switch-to-buffer view)
          (delete-other-windows)
          (sit-for 0.2)
          (goto-char (point-min)) (search-forward "+ Assistant") (backward-char)
          (execute-kbd-macro (kbd "RET"))
          (unless (string-match-p "Public reply" (buffer-string))
            (error "RET did not expand canonical reply"))
          (execute-kbd-macro (kbd "g"))
          (goto-char (point-min)) (search-forward "[tools]") (backward-char)
          (execute-kbd-macro (kbd "RET"))
          (goto-char (point-min)) (search-forward "[preview]") (backward-char)
          (execute-kbd-macro (kbd "RET"))
          (goto-char (point-min)) (search-forward "[next chunk]") (backward-char)
          (execute-kbd-macro (kbd "RET"))
          (execute-kbd-macro (kbd "l"))
          (unless (= (length (window-list)) 1) (error "Reader split the window"))
          (goto-char (point-min)) (search-forward "+ User")
          (execute-kbd-macro (kbd "e"))
          (unless (derived-mode-p 'lispm-context-edit-mode)
            (error "Context draft entry failed"))
          (erase-buffer) (insert "Changed public question\n")
          (execute-kbd-macro (kbd "C-c C-c"))
          (unless (with-current-buffer source
                    (string-match-p "Changed public question" (buffer-string)))
            (error "Explicit context apply failed"))
          (execute-kbd-macro (kbd "C-c C-r"))
          (unless (with-current-buffer source
                    (string-match-p "Question" (buffer-string)))
            (error "Context rollback failed"))
          (switch-to-buffer view)
          (execute-kbd-macro (kbd "o"))
          (unless (eq (current-buffer) source) (error "Raw source navigation failed"))
          (message "TRANSCRIPT-SMOKE PASS display=%s" (if (display-graphic-p) "GUI" "TTY"))
          (kill-emacs 0))
      (error
       (message "TRANSCRIPT-SMOKE FAIL: %S" err)
       (kill-emacs 1)))))
;;; lispm-transcript-smoke.el ends here
