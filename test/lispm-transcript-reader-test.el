;;; lispm-transcript-reader-test.el --- Reader regressions -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later
(require 'lispm-test-helpers)
(require 'lispm-transcript-reader)
(require 'lispm-office)

(ert-deftest lispm-transcript-reader-test-collapsed-process-readable-dialogue ()
  (with-temp-buffer
    (let ((source (current-buffer)) (view (generate-new-buffer " *process-test*")))
      (insert "* User\nQuestion\n* Assistant\n** DONE one\n"
              "* Assistant\n** DONE two\n* Assistant\n** Reply\nAnswer\n")
      (unwind-protect
          (with-current-buffer view
            (lispm-transcript-reader-mode)
            (setq lispm-transcript-reader-source source)
            (lispm-transcript-reader--render nil)
            (should (string-match-p "Question" (buffer-string)))
            (should (string-match-p "Answer" (buffer-string)))
            (should (= 1 (how-many "工具执行过程" (point-min) (point-max))))
            (search-forward "工具执行过程")
            (lispm-transcript-reader--process (button-at (1- (point))))
            (should (string-match-p "执行记录 2" (buffer-string)))
            (let ((b (lispm-transcript-reader--entry-button
                      (car (lispm-transcript-reader--anchor (point))))))
              (should (eq #'ignore
                          (lookup-key (button-get b 'keymap) [down-mouse-1])))
              (should (eq #'push-button
                          (lookup-key (button-get b 'keymap) [mouse-1])))
              (with-current-buffer source
                (goto-char (point-max)) (insert "More public text\n"))
              (setq lispm-transcript-reader--dirty t
                    lispm-transcript-reader--append-only t)
              (lispm-transcript-reader--process b)
              (should (lispm-transcript-page-current-p lispm-transcript-reader-page)))
            (lispm-transcript-reader-refresh)
            (should (eq 'process (nth 3 lispm-transcript-reader--preview))))
        (kill-buffer view)))))

(ert-deftest lispm-transcript-reader-test-navigation-and-preview-boundaries ()
  (with-temp-buffer
    (let ((source (current-buffer))
          (view (generate-new-buffer " *reader-navigation-test*")))
      (insert "* User\nPublic question\n")
      (unwind-protect
          (with-current-buffer view
            (lispm-transcript-reader-mode)
            (setq lispm-transcript-reader-source source)
            (lispm-transcript-reader--render nil)
            (should-not display-line-numbers)
            (should (string-match-p "Public question" (buffer-string)))
            (should (search-forward "[Latest page" nil t))
            (should (search-forward "g refresh" nil t))
            (should (search-forward "Refresh" nil t))
            (should (button-at (1- (point))))
            (goto-char (point-min))
            (search-forward "+ User")
            (lispm-transcript-reader--expand (button-at (1- (point))))
            (should (string-match-p "--- Public message preview ---\nPublic question"
                                    (buffer-string)))
            (should (string-match-p "--- End public preview ---" (buffer-string)))
            (lispm-transcript-reader--render
             (with-current-buffer source (point-max)))
            (should (search-forward "[History page" nil t)))
        (kill-buffer view)))))

(ert-deftest lispm-transcript-reader-test-reuse-and-tab-identity ()
  (lispm-test-env
    (save-window-excursion
      (let* ((default-directory project)
             (agent (lispm-start))
             (chat (lispm-chat agent))
             (lispm-transcript-reader-enabled t)
             (window (selected-window))
             (count (length (window-list)))
             reader)
        (switch-to-buffer chat)
        (set-window-dedicated-p window t)
        (unwind-protect
            (progn
              (setq reader (lispm-office--switch-to-transcript))
              (should (derived-mode-p 'lispm-transcript-reader-mode))
              (should-not (derived-mode-p 'org-mode))
              (should buffer-read-only)
              (goto-char (point-max))
              (let ((pos (point)))
                (lispm-office--switch-to-conversation)
                (should (eq (current-buffer) chat))
                (lispm-office--switch-to-office)
                (should (eq (lispm-office--switch-to-transcript) reader))
                (should (= pos (point))))
              (should (eq lispm-session-agent agent))
              (should (= count (length (window-list))))
              (should (eq (window-dedicated-p window) t))
              (lispm-transcript-reader-open-source)
              (should (eq (current-buffer) (lispm-agent-buffer agent))))
          (set-window-dedicated-p window nil)
          (when (buffer-live-p reader) (kill-buffer reader)))))))

(ert-deftest lispm-transcript-reader-test-warm-switch-no-scan ()
  (lispm-test-env
    (let* ((default-directory project)
           (agent (lispm-start))
           (reader (lispm-transcript-reader-buffer agent)))
      (unwind-protect
          (cl-letf (((symbol-function 'lispm-transcript-page)
                     (lambda (&rest _) (ert-fail "Repeated page scan")))
                    ((symbol-function 'lispm-transcript-parse)
                     (lambda (&rest _) (ert-fail "Request parsing"))))
            (should (eq reader (lispm-transcript-reader-buffer agent)))
            (lispm-in-session agent (insert "\n* User\nNew input\n"))
            (should (buffer-local-value 'lispm-transcript-reader--dirty reader))
            (should (eq reader (lispm-transcript-reader-buffer agent)))
            (with-current-buffer reader
              (should-error (lispm-transcript-reader--check) :type 'user-error)))
        (kill-buffer reader)))))

(ert-deftest lispm-transcript-reader-test-preview-does-not-show-structured-blocks ()
  (with-temp-buffer
    (let ((source (current-buffer)))
      (insert "* Assistant\n** Reply\nPublic answer\n** Thinking\nHidden fixture\n")
      (let ((view (generate-new-buffer " *reader-test*")))
        (unwind-protect
            (with-current-buffer view
              (lispm-transcript-reader-mode)
              (setq lispm-transcript-reader-source source)
              (lispm-transcript-reader--render nil)
              (goto-char (point-min))
              (search-forward "+ Assistant")
              (lispm-transcript-reader--expand (button-at (1- (point))))
              (should (string-match-p "Public answer" (buffer-string)))
              (should-not (string-match-p "Hidden fixture" (buffer-string))))
          (kill-buffer view))))))

(ert-deftest lispm-transcript-reader-test-close-reopen-and-refresh ()
  (lispm-test-env
    (let* ((default-directory project)
           (agent (lispm-start))
           (reader (lispm-transcript-reader-buffer agent)))
      (kill-buffer reader)
      (setq reader (lispm-transcript-reader-buffer agent))
      (unwind-protect
          (progn
            (lispm-in-session agent (insert "\n* User\nLatest input\n"))
            (with-current-buffer reader
              (should lispm-transcript-reader--dirty)
              (lispm-transcript-reader-latest)
              (should-not lispm-transcript-reader--dirty)
              (should (lispm-transcript-page-current-p lispm-transcript-reader-page))
              (should (string-match-p "+ User" (buffer-string)))))
        (kill-buffer reader)))))

(ert-deftest lispm-transcript-reader-test-deferred-tail-and-scroll-back ()
  (save-window-excursion
    (with-temp-buffer
      (let ((source (current-buffer))
            (view (generate-new-buffer " *tail-reader-test*")))
        (insert "* User\nInitial\n")
        (unwind-protect
            (progn
              (with-current-buffer view
                (lispm-transcript-reader-mode)
                (setq lispm-transcript-reader-source source)
                (lispm-transcript-reader--render nil))
              (setq lispm-transcript-reader--views (list view))
              (add-hook 'after-change-functions #'lispm-transcript-reader--changed nil t)
              (switch-to-buffer view)
              (goto-char (point-max))
              (with-current-buffer source
                (goto-char (point-max))
                (insert "* Assistant\nNew reply\n"))
              (should lispm-transcript-reader--dirty)
              (lispm-transcript-reader--drain view)
              (should-not lispm-transcript-reader--dirty)
              (should (= (point) (point-max)))
              (should (string-match-p "工具执行过程" (buffer-string)))
              ;; A scrolled-back reader keeps its text and point unchanged.
              (goto-char (point-min))
              (let ((text (buffer-string)))
                (with-current-buffer source
                  (goto-char (point-max)) (insert "* User\nNext\n"))
                (lispm-transcript-reader--drain view)
                (should lispm-transcript-reader--dirty)
                (should (equal text (buffer-string)))
                (should (= (point) (point-min))))
              ;; Arbitrary history edits never qualify for automatic refresh.
              (lispm-transcript-reader-latest)
              (goto-char (point-max))
              (with-current-buffer source
                (goto-char (point-min)) (insert "Edited "))
              (lispm-transcript-reader--drain view)
              (should lispm-transcript-reader--dirty)
              (should-not lispm-transcript-reader--append-only)
              (should-error (lispm-transcript-reader--check) :type 'user-error))
          (kill-buffer view))))))

(ert-deftest lispm-transcript-reader-test-hidden-change-no-timer ()
  (with-temp-buffer
    (let ((source (current-buffer))
          (view (generate-new-buffer " *hidden-reader-test*")))
      (insert "* User\nInitial\n")
      (unwind-protect
          (progn
            (with-current-buffer view
              (lispm-transcript-reader-mode)
              (setq lispm-transcript-reader-source source)
              (lispm-transcript-reader--render nil))
            (setq lispm-transcript-reader--views (list view))
            (add-hook 'after-change-functions #'lispm-transcript-reader--changed nil t)
            (cl-letf (((symbol-function 'lispm-transcript-page)
                       (lambda (&rest _) (ert-fail "Scan in change hook"))))
              (goto-char (point-max))
              (dotimes (_ 100) (insert "x")))
            (with-current-buffer view
              (should (= lispm-transcript-reader--pending-changes 100))
              (should-not lispm-transcript-reader--timer)))
        (kill-buffer view)))))

(ert-deftest lispm-transcript-reader-test-refresh-expansion-and-button-relocation ()
  (with-temp-buffer
    (let ((source (current-buffer))
          (view (generate-new-buffer " *anchor-reader-test*")))
      (insert "* User\nFirst public text\n* Assistant\n** Reply\nSecond public text\n")
      (unwind-protect
          (progn
            (setq lispm-transcript-reader--views (list view))
            (add-hook 'after-change-functions #'lispm-transcript-reader--changed nil t)
            (with-current-buffer view
              (lispm-transcript-reader-mode)
              (setq lispm-transcript-reader-source source)
              (lispm-transcript-reader--render nil)
              (goto-char (point-min)) (search-forward "+ User")
              (lispm-transcript-reader--expand (button-at (1- (point))))
              (goto-char (point-min)) (search-forward "+ Assistant")
              (lispm-transcript-reader--expand (button-at (1- (point))))
              ;; The first record keeps its default excerpt, but its expanded
              ;; detail must be gone when the second record is expanded.
              (should (= 1 (how-many "First public text" (point-min) (point-max))))
              (should (string-match-p "Second public text" (buffer-string)))
              (goto-char (point-min)) (search-forward "Second public")
              (let ((anchor (lispm-transcript-reader--anchor (point))))
                (with-current-buffer source
                  (goto-char (point-max)) (insert "Streaming continuation\n"))
                (lispm-transcript-reader-refresh)
                (should lispm-transcript-reader--latest)
                (should lispm-transcript-reader--preview)
                (should (equal anchor (lispm-transcript-reader--anchor (point))))
                (should (string-match-p "Streaming continuation" (buffer-string))))
              ;; Historical rewrites must not reattach an old expansion.
              (with-current-buffer source
                (goto-char (point-min)) (insert "* User\nInserted history\n"))
              (lispm-transcript-reader-refresh)
              (should-not lispm-transcript-reader--preview)))
        (kill-buffer view)))))

(ert-deftest lispm-transcript-reader-test-tools-public-metadata-only ()
  (with-temp-buffer
    (let ((source (current-buffer))
          (view (generate-new-buffer " *tool-reader-test*")))
      (insert "* Assistant\n** Thinking: Private fixture\nHidden fixture\n"
              "** DONE read_file a.el\n*** Result\nPayload fixture\n")
      (unwind-protect
          (with-current-buffer view
            (lispm-transcript-reader-mode)
            (setq lispm-transcript-reader-source source)
            (lispm-transcript-reader--render nil)
            (goto-char (point-min)) (search-forward "[tools]")
            (lispm-transcript-reader--tools (button-at (1- (point))))
            (should (string-match-p "DONE read_file" (buffer-string)))
            (should (string-match-p "Result in source" (buffer-string)))
            (should-not (string-match-p "Private\\|Hidden\\|Payload fixture" (buffer-string)))
            (should (eq (nth 3 lispm-transcript-reader--preview) 'tools))
            (lispm-transcript-reader-refresh)
            (should (eq (nth 3 lispm-transcript-reader--preview) 'tools))
            (should (string-match-p "DONE read_file" (buffer-string))))
        (kill-buffer view)))))

(ert-deftest lispm-transcript-reader-test-result-next-replaces-detail ()
  (with-temp-buffer
    (let ((source (current-buffer))
          (view (generate-new-buffer " *result-reader-test*"))
          (lispm-transcript-reader-preview-chars 32))
      (insert "* Assistant\n** DONE run_program\n*** Result\n#+begin_example\n"
              (make-string 32 ?a) (make-string 32 ?b)
              "\n#+end_example\n** Thinking: private fixture\nHidden fixture\n")
      (unwind-protect
          (with-current-buffer view
            (lispm-transcript-reader-mode)
            (setq lispm-transcript-reader-source source)
            (lispm-transcript-reader--render nil)
            (goto-char (point-min)) (search-forward "[tools]")
            (lispm-transcript-reader--tools (button-at (1- (point))))
            (goto-char (point-min)) (search-forward "[preview]")
            (lispm-transcript-reader--result (button-at (1- (point))))
            (should (string-match-p (make-string 32 ?a) (buffer-string)))
            (goto-char (point-min)) (search-forward "[next chunk]")
            (lispm-transcript-reader--result (button-at (1- (point))))
            (should-not (string-match-p (make-string 32 ?a) (buffer-string)))
            (should (string-match-p (make-string 32 ?b) (buffer-string)))
            (should-not (string-match-p "Hidden\\|Thinking" (buffer-string)))
            (lispm-transcript-reader-refresh)
            (should (string-match-p "DONE run_program" (buffer-string)))
            (should (eq (nth 3 lispm-transcript-reader--preview) 'tools)))
        (kill-buffer view)))))

(ert-deftest lispm-transcript-reader-test-canonical-public-reply ()
  (with-temp-buffer
    (let ((source (current-buffer))
          (view (generate-new-buffer " *reply-reader-test*")))
      (insert "* Assistant\n** Thinking: private fixture\nHidden fixture\n"
              "** Reply\nPublic canonical reply\n** DONE read_file\n")
      (unwind-protect
          (with-current-buffer view
            (lispm-transcript-reader-mode)
            (setq lispm-transcript-reader-source source)
            (lispm-transcript-reader--render nil)
            (goto-char (point-min)) (search-forward "+ Assistant")
            (lispm-transcript-reader--expand (button-at (1- (point))))
            (should (string-match-p "Public canonical reply" (buffer-string)))
            (should-not (string-match-p "Hidden\\|Thinking\\|DONE read_file" (buffer-string))))
        (kill-buffer view)))))

(ert-deftest lispm-transcript-reader-test-context-entry-routing ()
  (require 'lispm-context-edit)
  (save-window-excursion
    (with-temp-buffer
      (let ((source (current-buffer))
            (view (generate-new-buffer " *edit-routing-test*")))
        (insert "* User\nOriginal public input\n* Assistant\n** Reply\nPublic reply\n")
        (unwind-protect
            (progn
              (switch-to-buffer view)
              (lispm-transcript-reader-mode)
              (setq lispm-transcript-reader-source source)
              (lispm-transcript-reader--render nil)
              (goto-char (point-min)) (search-forward "+ User")
              (cl-letf (((symbol-function 'lispm-context-edit-start)
                         (lambda (actual beg end &optional _agent)
                           (should (eq actual source))
                           (should (equal (with-current-buffer actual
                                            (buffer-substring-no-properties beg end))
                                          "Original public input\n"))
                           view)))
                (lispm-transcript-reader-edit-context)))
          (kill-buffer view))))))

(ert-deftest lispm-transcript-reader-test-tool-pages-replace-detail ()
  (with-temp-buffer
    (let ((source (current-buffer))
          (view (generate-new-buffer " *tool-pages-reader-test*"))
          (lispm-transcript-reader-page-entries 1))
      (insert "* Assistant\n** DONE first_call\n*** Result\n#+begin_example\nA\n#+end_example\n"
              "** DONE second_call\n*** Result\n#+begin_example\nB\n#+end_example\n")
      (unwind-protect
          (with-current-buffer view
            (lispm-transcript-reader-mode)
            (setq lispm-transcript-reader-source source)
            (lispm-transcript-reader--render nil)
            (goto-char (point-min)) (search-forward "[tools]")
            (lispm-transcript-reader--tools (button-at (1- (point))))
            (should (string-match-p "DONE first_call" (buffer-string)))
            (let ((tries 0))
              (while (and (< tries 8)
                          (not (string-match-p "DONE second_call" (buffer-string))))
                (goto-char (point-min)) (search-forward "[next tools page]")
                (lispm-transcript-reader--tools (button-at (1- (point))))
                (setq tries (1+ tries))))
            (should (string-match-p "DONE second_call" (buffer-string)))
            (should-not (string-match-p "DONE first_call" (buffer-string))))
        (kill-buffer view)))))

(ert-deftest lispm-transcript-reader-test-preview-fails-closed ()
  (with-temp-buffer
    (let ((source (current-buffer)))
      (dolist (heading '("System" "Note" "Condition" "Unknown" "Assistant"))
        (erase-buffer)
        (insert "* " heading "\nNonpublic fixture\n** Thinking\nHidden fixture\n")
        (let ((entry (car (plist-get (lispm-transcript-page source) :entries))))
          (with-temp-buffer
            (lispm-transcript-reader-mode)
            (setq lispm-transcript-reader-source source)
            (should-error (lispm-transcript-reader--public-preview entry)
                          :type 'user-error)))))))

(ert-deftest lispm-transcript-reader-test-preview-stops-at-any-star ()
  (dolist (boundary '("**** nested" "*malformed"))
    (with-temp-buffer
      (let ((source (current-buffer)))
        (insert "* Assistant\n** Reply\nPublic fixture\n" boundary "\nHidden fixture\n")
        (let ((entry (car (plist-get (lispm-transcript-page source) :entries))))
          (with-temp-buffer
            (lispm-transcript-reader-mode)
            (setq lispm-transcript-reader-source source)
            (let ((text (lispm-transcript-reader--public-preview entry)))
              (should (string-match-p "Public fixture" text))
              (should-not (string-match-p "Hidden\\|nested\\|malformed" text)))))))))

(ert-deftest lispm-transcript-reader-test-fork-and-session-keys ()
  "Fork buttons and keyboard shortcuts target the selected source heading."
  (with-temp-buffer
    (let* ((source (current-buffer))
           (view (generate-new-buffer " *reader-fork-test*"))
           (second-start nil)
           (calls nil)
           (opened nil)
           (lispm-chat-open-function (lambda (agent) (setq opened agent) source)))
      (insert "* User\nFirst turn\n")
      (setq second-start (point))
      (insert "* Assistant\n** Reply\nSecond turn\n")
      (unwind-protect
          (with-current-buffer view
            (lispm-transcript-reader-mode)
            (setq lispm-transcript-reader-source source)
            (lispm-transcript-reader--render nil)
            (should (eq (key-binding (kbd "f")) #'lispm-transcript-reader-fork))
            (should (eq (key-binding (kbd "C-c C-f")) #'lispm-transcript-reader-fork))
            (should (eq (key-binding (kbd "C-c C-x f")) #'lispm-transcript-reader-fork))
            (should (eq (key-binding (kbd "C-c C-y")) #'lispm-transcript-reader-review))
            (should (eq (key-binding (kbd "C-c C-k")) #'lispm-transcript-reader-abort))
            (cl-letf (((symbol-function 'lispm-session-fork-at-point)
                       (lambda (&optional pos isolate)
                         (push (list (current-buffer) pos isolate) calls)
                         'forked-agent))
                      ((symbol-function 'pop-to-buffer) #'ignore))
              (goto-char (point-min))
              (search-forward "+ Assistant")
              (search-forward "[fork]")
              (lispm-transcript-reader--fork-button (button-at (1- (point))))
              (should (equal (car calls) (list source second-start nil)))
              (should (eq opened 'forked-agent))
              ;; Keyboard `f` with prefix arg isolates the fork at point's entry.
              (goto-char (point-min))
              (search-forward "Second turn")
              (lispm-transcript-reader-fork '(4))
              (should (equal (car calls) (list source second-start '(4))))
              ;; Right-click context menu offers both normal and isolated fork.
              (should (memq #'lispm-transcript-reader-context-menu context-menu-functions))
              (let ((menu (lispm-transcript-reader-context-menu (make-sparse-keymap) nil)))
                (should (lookup-key menu [lispm-transcript-reader-fork-here]))
                (should (lookup-key menu [lispm-transcript-reader-fork-here-isolated]))
                (funcall (lookup-key menu [lispm-transcript-reader-fork-here]))
                (should (equal (car calls) (list source second-start nil)))
                (funcall (lookup-key menu [lispm-transcript-reader-fork-here-isolated]))
                (should (equal (car calls) (list source second-start t))))))
        (kill-buffer view)))))

(provide 'lispm-transcript-reader-test)
