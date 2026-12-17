;;; lispm-desktop-preview-test.el --- Tests for automatic right-split preview  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT tests covering classification, image path resolution, Markdown/Org/LaTeX/SVG
;; rendering with embedded images, right-split window reuse, focus preservation,
;; user-close suppression, cleanup on kill, and image-file display routing.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-desktop-preview)

(defconst lispm-desktop-preview-test--tiny-png
  (base64-decode-string
   "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==")
  "Valid 1x1 PNG binary payload for local image tests.")

(defun lispm-desktop-preview-test--write-png (dir name)
  "Write a valid 1x1 PNG named NAME in DIR and return its path."
  (let ((path (expand-file-name name dir))
        (coding-system-for-write 'no-conversion))
    (with-temp-file path
      (set-buffer-multibyte nil)
      (insert lispm-desktop-preview-test--tiny-png))
    path))

(ert-deftest lispm-desktop-preview-test-buffer-kind ()
  "Verify `lispm-desktop-preview-buffer-kind' classifies all supported formats."
  (dolist (spec '(("notes.md" text-mode markdown)
                  ("readme.mkd" text-mode markdown)
                  ("doc.markdown" text-mode markdown)
                  ("plan.org" text-mode org)
                  ("paper.tex" text-mode latex)
                  ("thesis.latex" text-mode latex)
                  ("icon.svg" xml-mode svg-source)
                  ("photo.png" fundamental-mode image)
                  ("pic.jpg" fundamental-mode image)
                  ("init.el" emacs-lisp-mode nil)
                  ("plain.txt" text-mode nil)))
    (pcase-let ((`(,name ,mode ,expected) spec))
      (with-temp-buffer
        (setq buffer-file-name (expand-file-name name temporary-file-directory))
        (setq major-mode mode)
        (should (eq (lispm-desktop-preview-buffer-kind (current-buffer)) expected))))))

(ert-deftest lispm-desktop-preview-test-resolve-image ()
  "Verify local, `file://', and LaTeX extensionless image resolution."
  (let* ((dir (make-temp-file "lispm-preview-img-" t))
         (png (lispm-desktop-preview-test--write-png dir "diagram.png")))
    (unwind-protect
        (progn
          (should (equal (lispm-desktop-preview--resolve-image "diagram.png" dir) png))
          (should (equal (lispm-desktop-preview--resolve-image (concat "file://" png) dir) png))
          (should (equal (lispm-desktop-preview--resolve-image "diagram" dir t) png))
          (should-not (lispm-desktop-preview--resolve-image "https://example.com/a.png" dir))
          (should-not (lispm-desktop-preview--resolve-image "missing.png" dir)))
      (ignore-errors (delete-directory dir t)))))

(ert-deftest lispm-desktop-preview-test-render-markdown-with-images ()
  "Markdown preview renders headings, code, and embedded local images."
  (let* ((dir (make-temp-file "lispm-preview-md-" t))
         (png (lispm-desktop-preview-test--write-png dir "chart.png"))
         (src "# Report\n\nIntro paragraph.\n\n![Sales Chart](chart.png)\n\nInline <img src=\"chart.png\"> end.\n"))
    (unwind-protect
        (with-temp-buffer
          (lispm-desktop-preview--render-markdown src dir 400)
          (let ((text (buffer-string)))
            (should (string-match-p "Report" text))
            (should (string-match-p "Intro paragraph" text))
            (should (equal (get-text-property
                            (next-single-property-change (point-min) 'lispm-desktop-preview-image-path)
                            'lispm-desktop-preview-image-path)
                           png))))
      (ignore-errors (delete-directory dir t)))))

(ert-deftest lispm-desktop-preview-test-render-org-and-latex-with-images ()
  "Org and LaTeX previews render structure and resolve embedded local images."
  (let* ((dir (make-temp-file "lispm-preview-doc-" t))
         (png (lispm-desktop-preview-test--write-png dir "fig1.png")))
    (unwind-protect
        (progn
          ;; Org fallback renderer
          (with-temp-buffer
            (lispm-desktop-preview--render-org-fallback
             "#+TITLE: Study\n* Intro\n[[file:fig1.png][Figure 1]]\n" dir 400)
            (should (string-match-p "Study" (buffer-string)))
            (should (equal (get-text-property
                            (next-single-property-change (point-min) 'lispm-desktop-preview-image-path)
                            'lispm-desktop-preview-image-path)
                           png)))
          ;; LaTeX structural renderer with extensionless \includegraphics
          (with-temp-buffer
            (lispm-desktop-preview--render-latex-structural
             "\\documentclass{article}\n\\begin{document}\n\\section{Results}\n\\includegraphics[width=0.5\\linewidth]{fig1}\n\\end{document}\n"
             dir 400)
            (should (string-match-p "Results" (buffer-string)))
            (should (equal (get-text-property
                            (next-single-property-change (point-min) 'lispm-desktop-preview-image-path)
                            'lispm-desktop-preview-image-path)
                           png))))
      (ignore-errors (delete-directory dir t)))))

(ert-deftest lispm-desktop-preview-test-split-reuse-close-and-cleanup ()
  "Opening preview splits right, reuses the pane, keeps focus, and cleans up."
  (let* ((dir (make-temp-file "lispm-preview-win-" t))
         (md-a (expand-file-name "a.md" dir))
         (md-b (expand-file-name "b.org" dir))
         (lispm-desktop-preview-min-width 10)
         (buf-a nil)
         (buf-b nil))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (with-temp-file md-a (insert "# File A\n"))
          (with-temp-file md-b (insert "* File B\n"))
          (setq buf-a (find-file-noselect md-a)
                buf-b (find-file-noselect md-b))
          (let ((src-win (selected-window)))
            (set-window-buffer src-win buf-a)
            ;; 1. Opening preview splits a single right window without stealing focus.
            (lispm-desktop-preview-open buf-a)
            (should (eq (selected-window) src-win))
            (should (= (length (window-list nil 'no-mini)) 2))
            (let ((pwin (lispm-desktop-preview--find-window)))
              (should (window-live-p pwin))
              (should (lispm-desktop-preview-window-p pwin))
              (should (> (car (window-edges pwin)) (car (window-edges src-win))))
              ;; 2. Switching to another document reuses the same preview window.
              (set-window-buffer src-win buf-b)
              (lispm-desktop-preview-open buf-b)
              (should (= (length (window-list nil 'no-mini)) 2))
              (should (eq (lispm-desktop-preview--find-window) pwin))
              ;; 3. Explicit close deletes the preview window and marks user-closed.
              (lispm-desktop-preview-close)
              (should (= (length (window-list nil 'no-mini)) 1))
              (should (buffer-local-value 'lispm-desktop-preview--user-closed buf-b))
              ;; 4. Toggle re-opens and killing source cleans up its preview buffer.
              (with-current-buffer buf-b
                (lispm-desktop-preview-toggle))
              (should (= (length (window-list nil 'no-mini)) 2))
              (let ((pbuf (buffer-local-value 'lispm-desktop-preview--preview-buffer buf-b)))
                (should (buffer-live-p pbuf))
                (kill-buffer buf-b)
                (setq buf-b nil)
                (should-not (buffer-live-p pbuf))))))
      (dolist (b (list buf-a buf-b))
        (when (buffer-live-p b) (kill-buffer b)))
      (ignore-errors (delete-directory dir t)))))

(ert-deftest lispm-desktop-preview-test-image-display-routing ()
  "Opening an image while editing another file splits a right preview pane."
  (let* ((dir (make-temp-file "lispm-preview-imgr-" t))
         (src-file (expand-file-name "code.el" dir))
         (png-file (lispm-desktop-preview-test--write-png dir "shot.png"))
         (lispm-desktop-preview-auto t)
         (lispm-desktop-preview-min-width 10)
         (src-buf nil)
         (img-buf nil))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (with-temp-file src-file (insert "(message \"hi\")\n"))
          (setq src-buf (find-file-noselect src-file)
                img-buf (generate-new-buffer "shot.png"))
          (with-current-buffer img-buf
            (setq buffer-file-name png-file
                  major-mode 'image-mode))
          (let ((src-win (selected-window))
                (noninteractive nil))
            (set-window-buffer src-win src-buf)
            (should (lispm-desktop-preview--image-display-p img-buf nil))
            (let ((pwin (lispm-desktop-preview-display-image img-buf nil)))
              (should (window-live-p pwin))
              (should (lispm-desktop-preview-window-p pwin))
              (should (eq (window-buffer pwin) img-buf))
              (should (eq (window-buffer src-win) src-buf))
              (should (= (length (window-list nil 'no-mini)) 2)))
            ;; When current window already shows an image, do not split again.
            (set-window-buffer src-win img-buf)
            (should-not (lispm-desktop-preview--image-display-p img-buf nil))))
      (when (buffer-live-p img-buf)
        (with-current-buffer img-buf (setq buffer-file-name nil))
        (kill-buffer img-buf))
      (when (buffer-live-p src-buf) (kill-buffer src-buf))
      (ignore-errors (delete-directory dir t)))))

(ert-deftest lispm-desktop-preview-test-auto-customization-overrides ()
  "Auto-preview defaults to enabled and respects global, local, and per-type overrides."
  (should (eq (default-value 'lispm-desktop-preview-auto) t))
  (should (equal (default-value 'lispm-desktop-preview-auto-types)
                 '(markdown org latex svg-source image)))
  (with-temp-buffer
    (setq buffer-file-name (expand-file-name "doc.md" temporary-file-directory))
    (should (lispm-desktop-preview--auto-enabled-p (current-buffer)))
    ;; Global override to nil disables auto-preview.
    (let ((lispm-desktop-preview-auto nil))
      (should-not (lispm-desktop-preview--auto-enabled-p (current-buffer))))
    ;; Buffer-local override to nil disables auto-preview for this buffer only.
    (setq-local lispm-desktop-preview-auto nil)
    (should-not (lispm-desktop-preview--auto-enabled-p (current-buffer)))
    (kill-local-variable 'lispm-desktop-preview-auto)
    ;; Per-type override selectively excludes markdown while keeping org.
    (let ((lispm-desktop-preview-auto-types '(org latex)))
      (should-not (lispm-desktop-preview--auto-enabled-p (current-buffer)))
      (setq buffer-file-name (expand-file-name "doc.org" temporary-file-directory))
      (should (lispm-desktop-preview--auto-enabled-p (current-buffer))))))

(ert-deftest lispm-desktop-preview-test-latex-fast-pipeline-helpers ()
  "Verify Unicode detection, engine selection, preamble split, and SVG sorting."
  ;; 1. Smart engine selection: ASCII -> pdflatex, CJK/fontspec -> xelatex.
  (cl-letf (((symbol-function 'executable-find)
             (lambda (prog) (concat "/tex/" prog))))
    (let ((lispm-desktop-preview-latex-engine 'auto))
      (should (equal (lispm-desktop-preview--latex-engine
                      "\\documentclass{article}\n\\begin{document}Hi\\end{document}")
                     "/tex/pdflatex"))
      (should (equal (lispm-desktop-preview--latex-engine
                      "\\usepackage{fontspec}\n\\begin{document}Hi\\end{document}")
                     "/tex/xelatex"))
      (should (equal (lispm-desktop-preview--latex-engine
                      "\\documentclass{article}\n\\begin{document}中文\\end{document}")
                     "/tex/xelatex"))))
  ;; 2. Preamble / body split and deterministic .fmt key.
  (let* ((src "\\documentclass{article}\n\\usepackage{amsmath}\n\\begin{document}\n$E=mc^2$\n\\end{document}\n")
         (split (lispm-desktop-preview--split-latex src)))
    (should (consp split))
    (should (string-match-p "amsmath" (car split)))
    (should (string-prefix-p "\\begin{document}" (cdr split)))
    (should (equal (lispm-desktop-preview--latex-fmt-key "/tex/pdflatex" (car split))
                   (lispm-desktop-preview--latex-fmt-key "pdflatex" (car split)))))
  (should-not (lispm-desktop-preview--split-latex "No begin document here"))
  ;; 3. DVI / XDV / PDF command generation.
  (should (equal (lispm-desktop-preview--latex-command
                  "/tex/pdflatex" "/tmp/p.tex" "/tmp" 'dvi "abc123")
                 '("/tex/pdflatex" "-fmt" "abc123" "-output-format=dvi"
                   "-interaction=nonstopmode" "-halt-on-error"
                   "-output-directory" "/tmp" "/tmp/p.tex")))
  (should (equal (lispm-desktop-preview--latex-command
                  "/tex/xelatex" "/tmp/p.tex" "/tmp" 'xdv)
                 '("/tex/xelatex" "-no-pdf" "-interaction=nonstopmode"
                   "-halt-on-error" "-output-directory" "/tmp" "/tmp/p.tex")))
  ;; 4. Numerical sorting of page-*.svg files.
  (let ((dir (make-temp-file "lispm-preview-svg-sort-" t)))
    (unwind-protect
        (progn
          (dolist (n '(10 2 1))
            (with-temp-file (expand-file-name (format "page-%d.svg" n) dir)
              (insert "<svg/>")))
          (should (equal (mapcar #'file-name-nondirectory
                                 (lispm-desktop-preview--latex-page-svgs dir))
                         '("page-1.svg" "page-2.svg" "page-10.svg"))))
      (ignore-errors (delete-directory dir t)))))

(provide 'lispm-desktop-preview-test)
;;; lispm-desktop-preview-test.el ends here
