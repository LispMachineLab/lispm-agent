;;; lispm-desktop-documents-test.el --- Tests for desktop PDF/Office routing and viewer UI  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Regression tests for Finder PDF/Office routing, viewer decoration suppression
;; (`image-mode' and `doc-view-mode'), and Platinum scroll bar viewer support.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'dired)
(require 'lispm-desktop-finder)
(require 'lispm-desktop-editor)
(require 'lispm-desktop-sidebar)
(require 'lispm-desktop-agent-list)
(require 'lispm-desktop-shells)
(require 'lispm-desktop-interface)
(require 'lispm-desktop-platinum-scroll)

(ert-deftest lispm-desktop-documents-test-finder-routing ()
  "Verify Finder routes PDFs, Office documents, and plain files appropriately."
  (let ((events nil)
        (webkit-p t)
        (soffice-p nil))
    (cl-letf (((symbol-function 'lispm-browser-available-p) (lambda () webkit-p))
              ((symbol-function 'lispm-browser-open-file)
               (lambda (f &optional _) (push (list 'webkit f) events)))
              ((symbol-function 'lispm-desktop-needs-ensure)
               (lambda (needs who then)
                 (push (list 'needs who (caar needs) (cadar needs)) events)
                 (funcall then t)))
              ((symbol-function 'lispm-desktop-editor-open-file)
               (lambda (f) (push (list 'editor-open-file f) events)))
              ((symbol-function 'lispm-finder--open-external)
               (lambda (f) (push (list 'external f) events)))
              ((symbol-function 'executable-find)
               (lambda (prog) (and (equal prog "soffice") soffice-p "/usr/bin/soffice"))))
      ;; 1. PDF with `auto' and WebKit available opens in WebKit.
      (let ((lispm-desktop-pdf-viewer 'auto))
        (lispm-desktop-finder--edit "/tmp/paper.pdf"))
      (should (equal (nreverse events) '((webkit "/tmp/paper.pdf"))))
      ;; 2. PDF with `auto' and no WebKit checks `pdftoppm' need and opens in editor Files mode.
      (setq events nil webkit-p nil)
      (let ((lispm-desktop-pdf-viewer 'auto))
        (lispm-desktop-finder--edit "/tmp/paper.pdf"))
      (should (equal (nreverse events)
                     '((needs "Emacs" program "pdftoppm")
                       (editor-open-file "/tmp/paper.pdf"))))
      ;; 3. PDF with `system' opens externally.
      (setq events nil)
      (let ((lispm-desktop-pdf-viewer 'system))
        (lispm-desktop-finder--edit "/tmp/paper.pdf"))
      (should (equal (nreverse events) '((external "/tmp/paper.pdf"))))
      ;; 4. Office `.docx' without `soffice' opens externally; with `soffice', in editor Files mode.
      (setq events nil soffice-p nil)
      (lispm-desktop-finder--edit "/tmp/report.docx")
      (should (equal (nreverse events) '((external "/tmp/report.docx"))))
      (setq events nil soffice-p t)
      (lispm-desktop-finder--edit "/tmp/report.docx")
      (should (equal (nreverse events) '((editor-open-file "/tmp/report.docx"))))
      ;; 5. Plain file always opens in editor Files mode.
      (setq events nil)
      (lispm-desktop-finder--edit "/tmp/notes.org")
      (should (equal (nreverse events) '((editor-open-file "/tmp/notes.org")))))))

(ert-deftest lispm-desktop-documents-test-home-always-opens-in-files-mode ()
  "Opening files from Home switches out of Agents/Shells/hidden into Files mode."
  (let* ((file-a (make-temp-file "lispm-home-open-a-" nil ".el"))
         (file-b (make-temp-file "lispm-home-open-b-" nil ".org"))
         (file-c (make-temp-file "lispm-home-open-c-" nil ".txt"))
         (agent-buf (generate-new-buffer " *test-home-agent*"))
         (stage-buf (generate-new-buffer "*lispm-stage-home*"))
         (finder-buf (generate-new-buffer " *test-finder-origin*"))
         (files-shown nil)
         (activated 0)
         (lispm-desktop-sidebar--main-memory (make-hash-table :test #'equal))
         (lispm-desktop-sidebar-prepare-function nil)
         (lispm-desktop-editor--views '(("Home" . agents)))
         (opened-a nil)
         (opened-b nil)
         (opened-c nil))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (tab-bar-rename-tab "Home")
          (with-current-buffer agent-buf
            (rename-buffer "*test-home-agent*" t)
            (setq-local lispm-desktop-conversation-buffer t))
          (cl-letf (((symbol-function 'lispm-desktop-editor-activate)
                     (lambda () (cl-incf activated)))
                    ((symbol-function 'lispm-desktop-editor-frame) #'selected-frame)
                    ((symbol-function 'lispm-desktop-sidebar--files-visible-p)
                     (lambda () files-shown))
                    ((symbol-function 'lispm-desktop-sidebar--files-show)
                     (lambda () (setq files-shown t)))
                    ((symbol-function 'lispm-desktop-sidebar--files-hide)
                     (lambda () (setq files-shown nil)))
                    ((symbol-function 'lispm-desktop-sidebar--treemacs-matches-main-p)
                     (lambda () t))
                    ((symbol-function 'lispm-desktop-agent-list--render) #'ignore)
                    ((symbol-function 'lispm-desktop-shell-list--render) #'ignore))
            ;; 0. Failed/cancelled `find-file-noselect' never activates the editor
            ;; and preserves `lispm-finder--had-focus'.
            (setq lispm-finder--had-focus t)
            (let ((quit-caught nil))
              (cl-letf (((symbol-function 'find-file-noselect)
                         (lambda (&rest _) (signal 'quit nil))))
                (condition-case nil
                    (lispm-desktop-finder--edit file-a)
                  (quit (setq quit-caught t))))
              (should quit-caught))
            (should (= activated 0))
            (should lispm-finder--had-focus)
            ;; 1. Start in Agents mode with agent session + stage split, called while
            ;; `finder-buf' is current: current-buffer persists on `opened-a',
            ;; `lispm-finder--had-focus' resets to nil, and residual stage window
            ;; parameters on a surviving window are cleared.
            (lispm-desktop-sidebar-select 'agents)
            (let* ((main (lispm-desktop-platinum-main-window))
                   (stage-win (split-window main nil 'right)))
              (set-window-buffer main agent-buf)
              (set-window-parameter main 'lispm-ui-stage t)
              (set-window-parameter stage-win 'lispm-stage t)
              (set-window-buffer stage-win stage-buf)
              (select-window main))
            (set-buffer finder-buf)
            (lispm-desktop-finder--edit file-a)
            (setq opened-a (get-file-buffer file-a))
            (should (= activated 1))
            (should-not lispm-finder--had-focus)
            (should (buffer-live-p opened-a))
            (should (eq (current-buffer) opened-a))
            (should files-shown)
            (should (eq (lispm-desktop-sidebar-current-view) 'files))
            (should (eq (lispm-ui-signal-get lispm-desktop-sidebar-view-signal) 'files))
            (should (= (length (lispm-desktop-platinum-main-windows)) 1))
            (should (eq (window-buffer (selected-window)) opened-a))
            (should-not (window-parameter (selected-window) 'lispm-stage))
            (should-not (window-parameter (selected-window) 'lispm-ui-stage))
            (should-not (get-buffer-window agent-buf))
            (should-not (get-buffer-window stage-buf))
            (should-not (assoc "Home" lispm-desktop-editor--views))
            ;; 2. Opening a second file while ALREADY in Files mode keeps Files open
            ;; and cleans any stray session split.
            (let ((session-split (split-window (selected-window) nil 'left)))
              (set-window-buffer session-split agent-buf))
            (lispm-desktop-finder--edit file-b)
            (setq opened-b (get-file-buffer file-b))
            (should files-shown)
            (should (eq (lispm-desktop-sidebar-current-view) 'files))
            (should (= (length (lispm-desktop-platinum-main-windows)) 1))
            (should (eq (window-buffer (selected-window)) opened-b))
            (should-not (get-buffer-window agent-buf))
            ;; 3. With two split file windows, Home opens into the MRU/rightmost file
            ;; window rather than overwriting the leftmost file buffer.
            (let* ((left-win (selected-window))
                   (right-win (split-window left-win nil 'right)))
              (set-window-buffer left-win opened-a)
              (set-window-buffer right-win opened-b)
              (select-window right-win)
              (lispm-desktop-finder--edit file-c)
              (setq opened-c (get-file-buffer file-c))
              (should (eq (window-buffer left-win) opened-a))
              (should (eq (window-buffer right-win) opened-c))
              (should (eq (selected-window) right-win))
              (delete-window right-win))
            ;; 4. Switching back to Agents restores the remembered agent session.
            (lispm-desktop-sidebar-select 'agents)
            (should (eq (window-buffer (lispm-desktop-platinum-main-window)) agent-buf))
            ;; 5. `lispm-desktop-editor-display' routes `dired-mode' buffers into
            ;; Files mode without stealing `selected-window' when `select' is nil,
            ;; and `lispm-desktop-editor--file-workspace' enters project workspaces.
            (let ((dired-buf (generate-new-buffer "*test-dired-dir*"))
                  (entered nil)
                  (shown-alone nil))
              (unwind-protect
                  (progn
                    (with-current-buffer dired-buf
                      (setq default-directory (temporary-file-directory))
                      (dired-mode (temporary-file-directory)))
                    (cl-letf (((symbol-function 'project-current)
                               (lambda (&rest _) '(vc Git "/tmp/demo-proj/.worktrees/wt-1/")))
                              ((symbol-function 'project-root)
                               (lambda (_p) "/tmp/demo-proj/.worktrees/wt-1/"))
                              ((symbol-function 'lispm-agents-project-root)
                               (lambda (_dir) "/tmp/demo-proj"))
                              ((symbol-function 'lispm-desktop-workspace-enter)
                               (lambda (name root)
                                 (setq entered (cons name root))
                                 t))
                              ((symbol-function 'lispm-desktop-workspace-show-alone)
                               (lambda (b) (setq shown-alone b))))
                      (lispm-desktop-editor-display dired-buf nil)
                      (should (equal entered '("demo-proj" . "/tmp/demo-proj")))
                      (should (eq shown-alone dired-buf))
                      (should (eq (lispm-desktop-sidebar-current-view) 'files)))
                    ;; With two file windows, `lispm-desktop-editor-display' (`select=nil')
                    ;; records the buffer in the frame `buffer-list' without stealing focus.
                    (let* ((unlisted (generate-new-buffer "test-unlisted-file.el"))
                           (left-win (selected-window))
                           (right-win (split-window left-win nil 'right)))
                      (unwind-protect
                          (progn
                            (with-current-buffer unlisted
                              (setq buffer-file-name "/tmp/test-unlisted-file.el"))
                            (set-frame-parameter nil 'buffer-list
                                                 (delq unlisted (frame-parameter nil 'buffer-list)))
                            (set-window-buffer left-win opened-a)
                            (set-window-buffer right-win opened-b)
                            (select-window right-win)
                            (cl-letf (((symbol-function 'lispm-desktop-platinum-main-window)
                                       (lambda (&optional _) left-win)))
                              (lispm-desktop-editor-display unlisted nil)
                              (should (eq (window-buffer left-win) unlisted))
                              (should (eq (selected-window) right-win))
                              (should (memq unlisted (frame-parameter nil 'buffer-list)))))
                        (when (window-live-p right-win) (delete-window right-win))
                        (when (buffer-live-p unlisted)
                          (with-current-buffer unlisted (setq buffer-file-name nil))
                          (kill-buffer unlisted)))))
                (when (buffer-live-p dired-buf) (kill-buffer dired-buf))))))
      (dolist (b (list opened-a opened-b opened-c agent-buf stage-buf finder-buf
                       (get-buffer lispm-desktop-agent-list-buffer-name)
                       (get-buffer lispm-desktop-shell-list-buffer-name)))
        (when (buffer-live-p b) (kill-buffer b)))
      (ignore-errors (delete-file file-a))
      (ignore-errors (delete-file file-b))
      (ignore-errors (delete-file file-c)))))

(ert-deftest lispm-desktop-documents-test-viewer-decorations ()
  "Verify `lispm-desktop-disable-viewer-decorations' disables line numbers and hl-line."
  (require 'hl-line)
  (with-temp-buffer
    (display-line-numbers-mode 1)
    (visual-line-mode 1)
    (hl-line-mode 1)
    (lispm-desktop-disable-viewer-decorations)
    (should-not display-line-numbers-mode)
    (should-not visual-line-mode)
    (should-not global-hl-line-mode)
    (should-not hl-line-mode)))

(ert-deftest lispm-desktop-documents-test-platinum-scroll-doc-view ()
  "Platinum scroll bar computes proportional thumbs and navigates pages in `doc-view-mode'."
  (with-temp-buffer
    (setq major-mode 'doc-view-mode)
    (let ((current-page 2)
          (jumped nil))
      (cl-letf (((symbol-function 'window-buffer) (lambda (_) (current-buffer)))
                ((symbol-function 'image-mode-window-get)
                 (lambda (prop &optional _) (and (eq prop 'page) current-page)))
                ((symbol-function 'doc-view-last-page-number) (lambda () 10))
                ((symbol-function 'doc-view-goto-page) (lambda (p) (setq jumped p)))
                ((symbol-function 'doc-view-next-page) (lambda (&optional _) (setq jumped 'next)))
                ((symbol-function 'doc-view-previous-page) (lambda (&optional _) (setq jumped 'prev))))
        (let ((thumb (lispm-desktop-platinum--window-thumb (selected-window) 200)))
          (should (consp thumb))
          (should (> (car thumb) 0)))
        (funcall (lispm-desktop-platinum--scroll-step-fn (selected-window) t 'page))
        (should (eq jumped 'next))
        (funcall (lispm-desktop-platinum--scroll-step-fn (selected-window) nil 'page))
        (should (eq jumped 'prev))
        (lispm-desktop-platinum--scroll-to-fraction (selected-window) 0.0)
        (should (= jumped 1))
        (lispm-desktop-platinum--scroll-to-fraction (selected-window) 0.5)
        (should (= jumped 5))
        (lispm-desktop-platinum--scroll-to-fraction (selected-window) 1.0)
        (should (= jumped 10))))))

(ert-deftest lispm-desktop-documents-test-files-agents-files-restores-file ()
  "Switching Files -> Agents -> Files restores the opened file buffer.
Regression test for #254: agent buffers (including `lispm-session-mode' or
`lispm-agents-buffer-p' buffers without `lispm-desktop-conversation-buffer')
must never satisfy `lispm-desktop-sidebar--editable-buffer-p' or displace the
file buffer opened via `find-file'."
  (let* ((file (make-temp-file "lispm-sidebar-restore-" nil ".el"))
         (agent-buf (generate-new-buffer "*Agent Session*"))
         (shell-empty (generate-new-buffer "*Shells*"))
         (files-shown t)
         (lispm-desktop-sidebar--main-memory (make-hash-table :test #'equal))
         (lispm-desktop-sidebar-prepare-function nil)
         (opened nil))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (tab-bar-rename-tab "Home")
          (with-current-buffer agent-buf
            (setq major-mode 'lispm-session-mode))
          (with-current-buffer shell-empty
            (setq major-mode 'lispm-desktop-shell-empty-mode))
          (should-not (lispm-desktop-sidebar--editable-buffer-p agent-buf))
          (should-not (lispm-desktop-sidebar--editable-buffer-p shell-empty))
          (cl-letf (((symbol-function 'lispm-desktop-sidebar--files-visible-p)
                     (lambda () files-shown))
                    ((symbol-function 'lispm-desktop-sidebar--files-show)
                     (lambda () (setq files-shown t)))
                    ((symbol-function 'lispm-desktop-sidebar--files-hide)
                     (lambda () (setq files-shown nil)))
                    ((symbol-function 'lispm-desktop-sidebar--treemacs-matches-main-p)
                     (lambda () t))
                    ((symbol-function 'lispm-desktop-agent-list--render) #'ignore)
                    ((symbol-function 'lispm-desktop-agent-list--main-fallback)
                     (lambda () agent-buf)))
            ;; 1. Open file in Files mode, switch to Agents, then back to Files.
            (setq opened (find-file file))
            (should (eq (window-buffer (lispm-desktop-platinum-main-window)) opened))
            (lispm-desktop-sidebar-select 'agents)
            (should (eq (window-buffer (lispm-desktop-platinum-main-window)) agent-buf))
            (lispm-desktop-sidebar-select 'files)
            (should (eq (window-buffer (lispm-desktop-platinum-main-window)) opened))
            ;; 2. Hidden sidebar (from-view nil): open file, switch to Agents, then Files.
            (setq files-shown nil)
            (lispm-desktop-sidebar--hide-all)
            (clrhash lispm-desktop-sidebar--main-memory)
            (set-window-buffer (lispm-desktop-platinum-main-window) opened)
            (lispm-desktop-sidebar-select 'agents)
            (should (eq (window-buffer (lispm-desktop-platinum-main-window)) agent-buf))
            (lispm-desktop-sidebar-select 'files)
            (should (eq (window-buffer (lispm-desktop-platinum-main-window)) opened))))
      (dolist (b (list opened agent-buf shell-empty
                       (get-buffer lispm-desktop-agent-list-buffer-name)))
        (when (buffer-live-p b) (kill-buffer b)))
      (ignore-errors (delete-file file)))))

(ert-deftest lispm-desktop-agents-startup-keeps-splash-over-background-session ()
  "Selecting Agents with only background session transcripts shows `*GNU Emacs*'."
  (let* ((splash (generate-new-buffer "*Test GNU Emacs*"))
         (bg-session (generate-new-buffer "2026-12-19-lispm.org"))
         (hidden-transcript (generate-new-buffer " *lispm transcript 2026-12-19*"))
         (chat-buf (generate-new-buffer "*lispm demo*"))
         (fake-sys-agent (list :system t))
         (lispm-interface 'chat)
         (lispm-desktop-sidebar--main-memory (make-hash-table :test #'equal))
         (lispm-desktop-sidebar-prepare-function nil))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (tab-bar-rename-tab "Home")
          (with-current-buffer bg-session
            (setq-local lispm-session-mode t)
            (setq-local lispm-session-agent fake-sys-agent))
          (with-current-buffer hidden-transcript
            (setq-local lispm-session-mode t)
            (setq-local lispm-session-agent fake-sys-agent))
          (with-current-buffer chat-buf
            (setq major-mode 'lispm-chat-mode))
          (cl-letf (((symbol-function 'lispm-desktop-editor-splash-buffer)
                     (lambda () splash))
                    ((symbol-function 'lispm-system-agent-p)
                     (lambda (a) (eq a fake-sys-agent)))
                    ((symbol-function 'lispm-agents-buffer-p)
                     (lambda (b) (memq b (list bg-session hidden-transcript))))
                    ((symbol-function 'lispm-desktop-agent-list--render) #'ignore))
            ;; Kill interactive chat so only background transcripts remain.
            (kill-buffer chat-buf)
            (set-window-buffer (lispm-desktop-platinum-main-window) splash)
            (lispm-desktop-sidebar--hide-all)
            (lispm-desktop-sidebar-select 'agents)
            (should (eq (window-buffer (lispm-desktop-platinum-main-window)) splash))
            ;; Even in org interface, standing system agent's background session
            ;; must not hijack the welcome screen.
            (let ((lispm-interface 'org))
              (should (eq (lispm-desktop-agent-list--main-fallback) splash)))
            ;; Once an interactive chat buffer exists, fallback selects it.
            (setq chat-buf (generate-new-buffer "*lispm demo*"))
            (with-current-buffer chat-buf
              (setq major-mode 'lispm-chat-mode))
            (should (eq (lispm-desktop-agent-list--main-fallback) chat-buf))))
      (dolist (b (list splash bg-session hidden-transcript chat-buf
                       (get-buffer lispm-desktop-agent-list-buffer-name)))
        (when (buffer-live-p b) (kill-buffer b))))))

(provide 'lispm-desktop-documents-test)
;;; lispm-desktop-documents-test.el ends here
