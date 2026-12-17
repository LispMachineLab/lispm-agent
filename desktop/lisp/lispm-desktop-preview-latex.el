;;; lispm-desktop-preview-latex.el --- Fast LaTeX preview backend (.fmt + dvisvgm)  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm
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

;; Fast asynchronous LaTeX preview pipeline for `lispm-desktop-preview':
;;
;; - Prefers `pdflatex' for ASCII/standard documents and switches to `xelatex'
;;   automatically when Unicode TeX packages or CJK text are present.
;; - Caches precompiled `pdflatex' preamble `.fmt' dumps keyed by SHA-256 of
;;   the preamble so incremental edits only compile the document body.
;; - Converts DVI/XDV directly to crisp vector SVG pages via `dvisvgm' and
;;   renders them in the preview buffer, avoiding `doc-view-mode'/`pdftoppm'
;;   disk rasterization overhead; falls back to PDF/`doc-view-mode' when
;;   `dvisvgm' is unavailable.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'lispm-desktop-markdown)

(declare-function doc-view-mode "doc-view" ())
(declare-function lispm-desktop-preview--resolve-image "lispm-desktop-preview" (source base-dir &optional latex-p))
(declare-function lispm-desktop-preview--insert-image "lispm-desktop-preview" (path alt max-width))
(declare-function lispm-desktop-preview--find-window "lispm-desktop-preview" (&optional frame))
(declare-function lispm-desktop-preview--buffer-for "lispm-desktop-preview" (source-buf))
(declare-function lispm-desktop-preview--max-image-width "lispm-desktop-preview" (window))

(defvar lispm-desktop-preview-latex-compile)
(defvar lispm-desktop-preview-latex-engine)
(defvar lispm-desktop-preview-latex-fmt-cache)
(defvar lispm-desktop-preview--latex-process)
(defvar lispm-desktop-preview--latex-dir)
(defvar lispm-desktop-preview--latex-pdf-buffer)
(defvar lispm-desktop-preview--latex-rendered)
(defvar lispm-desktop-preview--in-progress)

(defconst lispm-desktop-preview--latex-unicode-re
  "\\\\usepackage\\(?:\\[[^]]*\\]\\)?{[^}]*\\(?:fontspec\\|xeCJK\\|ctex\\|polyglossia\\)[^}]*}\\|[\x3000-\x9fff\xf900-\xfaff]"
  "Regexp matching LaTeX documents that require a Unicode TeX engine.")

(defun lispm-desktop-preview--latex-needs-unicode-p (source-text)
  "Return non-nil when LaTeX SOURCE-TEXT needs `xelatex' or `lualatex'."
  (and (stringp source-text)
       (string-match-p lispm-desktop-preview--latex-unicode-re source-text)
       t))

(defun lispm-desktop-preview--latex-engine (&optional source-text)
  "Return the TeX compiler path for SOURCE-TEXT, or nil when none exists."
  (let ((candidates
         (if (eq lispm-desktop-preview-latex-engine 'auto)
             (if (lispm-desktop-preview--latex-needs-unicode-p source-text)
                 '("xelatex" "lualatex" "tectonic" "pdflatex")
               '("pdflatex" "tectonic" "lualatex" "xelatex"))
           (list (symbol-name lispm-desktop-preview-latex-engine)))))
    (seq-some #'executable-find candidates)))

(defun lispm-desktop-preview--pdf-converter-available-p ()
  "Return non-nil when `doc-view-mode' has a PDF rasterizer installed."
  (seq-some #'executable-find '("pdftoppm" "gs" "mutool")))

(defun lispm-desktop-preview--latex-dvisvgm-p (engine)
  "Return non-nil when ENGINE can render via DVI/XDV and `dvisvgm'."
  (and (stringp engine)
       (executable-find "dvisvgm")
       (member (file-name-nondirectory engine) '("pdflatex" "xelatex"))
       t))

(defun lispm-desktop-preview--split-latex (source-text)
  "Split LaTeX SOURCE-TEXT into `(PREAMBLE . BODY)' at `\\begin{document}'.
Return nil when `\\begin{document}' is not present."
  (save-match-data
    (when (and (stringp source-text)
               (string-match "\\\\begin{document}" source-text))
      (let ((pos (match-beginning 0)))
        (cons (substring source-text 0 pos)
              (substring source-text pos))))))

(defun lispm-desktop-preview--latex-fmt-key (engine preamble)
  "Return a cache key for ENGINE and LaTeX PREAMBLE."
  (secure-hash 'sha256 (concat (file-name-nondirectory engine) "\0" preamble)))

(defun lispm-desktop-preview--latex-fmt-dir ()
  "Return the directory holding cached precompiled `.fmt' files."
  (let ((dir (expand-file-name "lispm-latex-fmt-cache" temporary-file-directory)))
    (unless (file-directory-p dir)
      (make-directory dir t))
    dir))

(defun lispm-desktop-preview--latex-page-svgs (out-dir)
  "Return `page-*.svg' files in OUT-DIR sorted by page number."
  (let ((files (directory-files out-dir t "\\`page-[0-9]+\\.svg\\'")))
    (sort files
          (lambda (a b)
            (let ((na (if (string-match "page-\\([0-9]+\\)\\.svg\\'" a)
                          (string-to-number (match-string 1 a)) 0))
                  (nb (if (string-match "page-\\([0-9]+\\)\\.svg\\'" b)
                          (string-to-number (match-string 1 b)) 0)))
              (< na nb))))))

(defun lispm-desktop-preview--render-latex-structural (source-text base-dir max-width &optional status)
  "Render LaTeX SOURCE-TEXT structurally with `\\includegraphics' images.
BASE-DIR resolves relative image paths, MAX-WIDTH bounds image width, and
optional STATUS is shown at the top."
  (when status
    (insert (propertize (concat status "\n\n") 'face 'shadow)))
  (dolist (line (split-string source-text "\n"))
    (cond
     ((string-match "\\\\\\(title\\|section\\*\\|section\\|subsection\\*\\|subsection\\|subsubsection\\*\\|subsubsection\\){\\([^}]+\\)}" line)
      (let* ((cmd (match-string 1 line))
             (text (match-string 2 line))
             (level (cond ((string-prefix-p "title" cmd) 1)
                          ((string-prefix-p "section" cmd) 1)
                          ((string-prefix-p "subsection" cmd) 2)
                          (t 3))))
        (insert (propertize text 'face (lispm-desktop-markdown-heading-face level)) "\n\n")))
     ((string-match "\\\\includegraphics\\(?:\\[[^]]*\\]\\)?{\\([^}]+\\)}" line)
      (let* ((src (match-string 1 line))
             (path (lispm-desktop-preview--resolve-image src base-dir t)))
        (lispm-desktop-preview--insert-image path src max-width)
        (insert "\n\n")))
     ((string-match-p "\\`[ \t]*\\(?:%\\|\\\\documentclass\\|\\\\usepackage\\|\\\\begin{document}\\|\\\\end{document}\\)" line)
      nil)
     (t
      (insert line "\n")))))

(defun lispm-desktop-preview--latex-command (engine tex-file out-dir &optional format fmt-name)
  "Return argv list to compile TEX-FILE into OUT-DIR using ENGINE.
FORMAT may be `dvi', `xdv', or `pdf'; FMT-NAME selects a precompiled `.fmt'."
  (let ((name (file-name-nondirectory engine)))
    (cond
     ((equal name "tectonic")
      (list engine "--outdir" out-dir tex-file))
     ((eq format 'xdv)
      (list engine "-no-pdf" "-interaction=nonstopmode" "-halt-on-error"
            "-output-directory" out-dir tex-file))
     ((eq format 'dvi)
      (append (list engine)
              (when fmt-name (list "-fmt" fmt-name))
              (list "-output-format=dvi" "-interaction=nonstopmode" "-halt-on-error"
                    "-output-directory" out-dir tex-file)))
     (t
      (list engine "-interaction=nonstopmode" "-halt-on-error"
            "-output-directory" out-dir tex-file)))))

(defun lispm-desktop-preview--source-preview-window (source-buf)
  "Return the live preview window on the frame showing SOURCE-BUF, or nil."
  (let* ((src-win (get-buffer-window source-buf t))
         (frame (if (window-live-p src-win)
                    (window-frame src-win)
                  (selected-frame))))
    (lispm-desktop-preview--find-window frame)))

(defun lispm-desktop-preview--show-latex-svgs (source-buf out-dir)
  "Render compiled SVG pages from OUT-DIR into SOURCE-BUF's preview buffer."
  (when (buffer-live-p source-buf)
    (let ((svgs (lispm-desktop-preview--latex-page-svgs out-dir))
          (preview-win (lispm-desktop-preview--source-preview-window source-buf)))
      (when (and svgs (window-live-p preview-win))
        (let* ((preview-buf (lispm-desktop-preview--buffer-for source-buf))
               (max-width (lispm-desktop-preview--max-image-width preview-win))
               (total (length svgs))
               (old-start (and (eq (window-buffer preview-win) preview-buf)
                               (window-start preview-win))))
          (with-current-buffer preview-buf
            (let ((inhibit-read-only t)
                  (idx 1))
              (erase-buffer)
              (dolist (svg svgs)
                (when (> total 1)
                  (insert (propertize (format "── Page %d / %d ──\n" idx total) 'face 'shadow)))
                (lispm-desktop-preview--insert-image svg (format "Page %d" idx) max-width)
                (insert "\n\n")
                (setq idx (1+ idx)))
              (setq-local lispm-desktop-preview--latex-rendered t)
              (goto-char (point-min))))
          (save-selected-window
            (let ((lispm-desktop-preview--in-progress t))
              (set-window-buffer preview-win preview-buf)
              (set-window-parameter preview-win 'lispm-desktop-preview t)
              (when (and old-start (<= old-start (1+ (buffer-size preview-buf))))
                (set-window-start preview-win old-start)))))))))

(defun lispm-desktop-preview--show-latex-pdf (source-buf pdf-file)
  "Display compiled PDF-FILE for SOURCE-BUF in its preview window without focus."
  (when (and (buffer-live-p source-buf)
             (file-readable-p pdf-file))
    (let ((preview-win (lispm-desktop-preview--source-preview-window source-buf)))
      (when (window-live-p preview-win)
        (let* ((existing (buffer-local-value 'lispm-desktop-preview--latex-pdf-buffer source-buf))
               (pdf-buf (if (and (buffer-live-p existing)
                                 (equal (buffer-file-name existing) pdf-file))
                            (with-current-buffer existing
                              (revert-buffer t t t)
                              existing)
                          (let ((auto-mode-alist (cons '("\\.pdf\\'" . doc-view-mode) auto-mode-alist)))
                            (find-file-noselect pdf-file t)))))
          (with-current-buffer source-buf
            (setq-local lispm-desktop-preview--latex-pdf-buffer pdf-buf))
          (save-selected-window
            (let ((lispm-desktop-preview--in-progress t))
              (set-window-buffer preview-win pdf-buf)
              (set-window-parameter preview-win 'lispm-desktop-preview t))))))))

(defun lispm-desktop-preview--run-latex-proc (source-buf command env on-exit)
  "Run async LaTeX COMMAND with ENV for SOURCE-BUF, calling ON-EXIT with status.
ON-EXIT is skipped if the process is superseded or terminated by a signal."
  (with-current-buffer source-buf
    (when (process-live-p lispm-desktop-preview--latex-process)
      (let ((stale lispm-desktop-preview--latex-process))
        (setq-local lispm-desktop-preview--latex-process nil)
        (delete-process stale)))
    (let ((process-environment env))
      (setq-local lispm-desktop-preview--latex-process
                  (make-process
                   :name "lispm-latex-preview"
                   :buffer nil
                   :noquery t
                   :command command
                   :sentinel
                   (lambda (proc _event)
                     (when (and (memq (process-status proc) '(exit signal))
                                (buffer-live-p source-buf))
                       (let ((current (eq (buffer-local-value
                                           'lispm-desktop-preview--latex-process
                                           source-buf)
                                          proc)))
                         (when current
                           (with-current-buffer source-buf
                             (setq-local lispm-desktop-preview--latex-process nil))
                           (when (eq (process-status proc) 'exit)
                             (funcall on-exit (= (process-exit-status proc) 0))))))))))))

(defun lispm-desktop-preview--run-dvisvgm (source-buf dvi-file out-dir env)
  "Convert DVI-FILE in OUT-DIR to SVG pages for SOURCE-BUF with ENV."
  (dolist (old (lispm-desktop-preview--latex-page-svgs out-dir))
    (ignore-errors (delete-file old)))
  (let ((dvisvgm (executable-find "dvisvgm")))
    (when (and dvisvgm (file-readable-p dvi-file))
      (lispm-desktop-preview--run-latex-proc
       source-buf
       (list dvisvgm "--no-fonts" "--page=1-"
             "-o" (expand-file-name "page-%p.svg" out-dir)
             dvi-file)
       env
       (lambda (ok)
         (when ok
           (lispm-desktop-preview--show-latex-svgs source-buf out-dir)))))))

(defun lispm-desktop-preview--latex-env (base-dir &optional fmt-dir)
  "Build `process-environment' for LaTeX with BASE-DIR and optional FMT-DIR."
  (let ((env (cons (format "TEXINPUTS=%s:%s"
                           (file-name-as-directory (or base-dir default-directory))
                           (or (getenv "TEXINPUTS") ""))
                   process-environment)))
    (if fmt-dir
        (cons (format "TEXFORMATS=%s:%s"
                      (file-name-as-directory fmt-dir)
                      (or (getenv "TEXFORMATS") ""))
              env)
      env)))

(defun lispm-desktop-preview--compile-latex-dvi (source-buf engine source-text out-dir env &optional fmt-name)
  "Compile SOURCE-TEXT via ENGINE in OUT-DIR with ENV and optional FMT-NAME.
Renders resulting DVI/XDV pages to SVG for SOURCE-BUF."
  (let* ((xdv-p (equal (file-name-nondirectory engine) "xelatex"))
         (fmt (if xdv-p 'xdv 'dvi))
         (tex-file (expand-file-name "preview.tex" out-dir))
         (out-file (expand-file-name (if xdv-p "preview.xdv" "preview.dvi") out-dir)))
    (with-temp-file tex-file
      (insert source-text))
    (lispm-desktop-preview--run-latex-proc
     source-buf
     (lispm-desktop-preview--latex-command engine tex-file out-dir fmt fmt-name)
     env
     (lambda (ok)
       (cond
        (ok (lispm-desktop-preview--run-dvisvgm source-buf out-file out-dir env))
        (fmt-name
         (let ((full (with-current-buffer source-buf
                       (buffer-substring-no-properties (point-min) (point-max)))))
           (lispm-desktop-preview--compile-latex-dvi
            source-buf engine full out-dir env nil))))))))

(defun lispm-desktop-preview--compile-latex-async (source-buf source-text base-dir)
  "Compile LaTeX SOURCE-TEXT for SOURCE-BUF asynchronously using BASE-DIR."
  (when-let* (((and lispm-desktop-preview-latex-compile
                    (not noninteractive)))
              (engine (lispm-desktop-preview--latex-engine source-text))
              (use-svg (lispm-desktop-preview--latex-dvisvgm-p engine))
              ((or use-svg (lispm-desktop-preview--pdf-converter-available-p))))
    (with-current-buffer source-buf
      (unless (and lispm-desktop-preview--latex-dir
                   (file-directory-p lispm-desktop-preview--latex-dir))
        (setq-local lispm-desktop-preview--latex-dir
                    (make-temp-file "lispm-latex-preview-" t))))
    (let* ((out-dir (buffer-local-value 'lispm-desktop-preview--latex-dir source-buf))
           (split (and use-svg
                       lispm-desktop-preview-latex-fmt-cache
                       (equal (file-name-nondirectory engine) "pdflatex")
                       (lispm-desktop-preview--split-latex source-text))))
      (cond
       (split
        (let* ((fmt-dir (lispm-desktop-preview--latex-fmt-dir))
               (key (lispm-desktop-preview--latex-fmt-key engine (car split)))
               (fmt-file (expand-file-name (concat key ".fmt") fmt-dir))
               (env (lispm-desktop-preview--latex-env base-dir fmt-dir)))
          (if (file-readable-p fmt-file)
              (lispm-desktop-preview--compile-latex-dvi
               source-buf engine (cdr split) out-dir env key)
            (let ((pre-file (expand-file-name (concat key ".tex") fmt-dir)))
              (with-temp-file pre-file
                (insert (car split) "\n\\dump\n"))
              (lispm-desktop-preview--run-latex-proc
               source-buf
               (list engine "-ini" "-output-format=dvi" "-interaction=nonstopmode"
                     "-output-directory" fmt-dir "-jobname" key "&latex" pre-file)
               env
               (lambda (ok)
                 (if (and ok (file-readable-p fmt-file))
                     (lispm-desktop-preview--compile-latex-dvi
                      source-buf engine (cdr split) out-dir env key)
                   (lispm-desktop-preview--compile-latex-dvi
                    source-buf engine source-text out-dir env nil))))))))
       (use-svg
        (lispm-desktop-preview--compile-latex-dvi
         source-buf engine source-text out-dir
         (lispm-desktop-preview--latex-env base-dir) nil))
       (t
        (let* ((tex-file (expand-file-name "preview.tex" out-dir))
               (pdf-file (expand-file-name "preview.pdf" out-dir))
               (env (lispm-desktop-preview--latex-env base-dir)))
          (with-temp-file tex-file
            (insert source-text))
          (lispm-desktop-preview--run-latex-proc
           source-buf
           (lispm-desktop-preview--latex-command engine tex-file out-dir 'pdf)
           env
           (lambda (ok)
             (when ok
               (lispm-desktop-preview--show-latex-pdf source-buf pdf-file))))))))))

(provide 'lispm-desktop-preview-latex)
;;; lispm-desktop-preview-latex.el ends here
