;;; lispm-desktop-preview.el --- Automatic right-split document and image preview  -*- lexical-binding: t; -*-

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

;; Automatic right-split preview pane for Markdown (.md, .mkd, .markdown),
;; Org (.org), LaTeX (.tex, .latex, .ltx), and image files in LispM Desktop.
;;
;; - Markdown renders via `lispm-desktop-markdown-parse' with inline local
;;   images, faces, code blocks, quotes, lists, and clickable links.
;; - Org exports via `ox-html' and renders via `shr' with local image
;;   rendering, falling back to a built-in structural renderer when needed.
;; - LaTeX shows an instant structural preview (including `\includegraphics'
;;   images) and, when a TeX engine and PDF converter are installed, compiles
;;   asynchronously into PDF displayed in `doc-view-mode'.
;; - Images: embedded images inside Markdown/Org/LaTeX render inline; SVG
;;   files edited as XML/text get a live rendered SVG preview; raster/image
;;   files opened while editing another document display in the right-split
;;   preview pane instead of replacing the current editor buffer.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-util)
(require 'lispm-desktop-markdown)
(require 'lispm-desktop-preview-latex)

(declare-function lispm-desktop-platinum-main-window-p "lispm-desktop-platinum-titlebar" (window))
(declare-function lispm-desktop-platinum-main-windows "lispm-desktop-platinum-titlebar" (&optional frame))
(declare-function lispm-desktop-terminal-buffer-p "lispm-desktop-interface" (buffer))
(declare-function lispm-desktop-disable-viewer-decorations "lispm-desktop-interface" ())
(declare-function org-export-as "ox" (backend &optional subtreep visible-only body-only ext-plist))
(declare-function shr-insert-document "shr" (dom))
(declare-function dom-attr "dom" (node attr))
(declare-function url-unhex-string "url-util" (str &optional allow-newlines))
(declare-function libxml-parse-html-region "xml.c" (start end &optional base-url discard-comments))
(declare-function doc-view-mode "doc-view" ())

(defvar shr-inhibit-images)
(defvar shr-blocked-images)
(defvar shr-external-rendering-functions)

(defgroup lispm-desktop-preview nil
  "Automatic right-split preview pane for documents and images."
  :group 'lispm-desktop
  :prefix "lispm-desktop-preview-")

(defcustom lispm-desktop-preview-auto t
  "When non-nil, automatically split a preview pane on the right.
Applies when opening Markdown, Org, LaTeX, SVG source, or image files
listed in `lispm-desktop-preview-auto-types'.  Can be overridden
globally in user config, via Customize, or buffer-locally."
  :type 'boolean
  :safe #'booleanp
  :group 'lispm-desktop-preview)

(defcustom lispm-desktop-preview-auto-types
  '(markdown org latex svg-source image)
  "Document and media kinds that automatically open a right-split preview.
Only takes effect when `lispm-desktop-preview-auto' is non-nil."
  :type '(set (const :tag "Markdown" markdown)
              (const :tag "Org" org)
              (const :tag "LaTeX" latex)
              (const :tag "SVG source" svg-source)
              (const :tag "Images" image))
  :group 'lispm-desktop-preview)

(defcustom lispm-desktop-preview-live-delay 0.6
  "Idle delay in seconds before refreshing a live preview after edits."
  :type 'number
  :group 'lispm-desktop-preview)

(defcustom lispm-desktop-preview-min-width 70
  "Minimum window width in columns required to split a preview pane on the right."
  :type 'integer
  :group 'lispm-desktop-preview)

(defcustom lispm-desktop-preview-latex-compile t
  "When non-nil, compile LaTeX buffers asynchronously to PDF when tools exist."
  :type 'boolean
  :group 'lispm-desktop-preview)

(defcustom lispm-desktop-preview-latex-engine 'auto
  "TeX engine used to compile LaTeX previews.
`auto' prefers `pdflatex' for speed and switches to `xelatex' when the
document uses Unicode TeX packages or CJK text."
  :type '(choice (const :tag "Auto-detect" auto)
                 (const :tag "pdfLaTeX" pdflatex)
                 (const :tag "XeLaTeX" xelatex)
                 (const :tag "LuaLaTeX" lualatex)
                 (const :tag "Tectonic" tectonic))
  :group 'lispm-desktop-preview)

(defcustom lispm-desktop-preview-latex-fmt-cache t
  "When non-nil, cache precompiled `pdflatex' preamble `.fmt' dumps."
  :type 'boolean
  :group 'lispm-desktop-preview)

;;;; Constants and Classification

(defconst lispm-desktop-preview--markdown-extensions '("md" "mkd" "markdown")
  "File extensions recognized as Markdown.")

(defconst lispm-desktop-preview--org-extensions '("org")
  "File extensions recognized as Org.")

(defconst lispm-desktop-preview--latex-extensions '("tex" "latex" "ltx")
  "File extensions recognized as LaTeX.")

(defconst lispm-desktop-preview--image-extensions
  '("png" "jpg" "jpeg" "gif" "webp" "svg" "bmp" "tiff" "tif" "ico" "avif")
  "File extensions recognized as images.")

(defconst lispm-desktop-preview--markdown-modes
  '(markdown-mode gfm-mode markdown-ts-mode)
  "Major modes recognized as Markdown.")

(defconst lispm-desktop-preview--org-modes '(org-mode)
  "Major modes recognized as Org.")

(defconst lispm-desktop-preview--latex-modes
  '(latex-mode LaTeX-mode tex-mode TeX-mode plain-tex-mode latex-ts-mode)
  "Major modes recognized as LaTeX.")

(defconst lispm-desktop-preview--svg-source-modes
  '(nxml-mode xml-mode sgml-mode)
  "Major modes editing SVG source text.")

(defvar-local lispm-desktop-preview--source-buffer nil
  "Source buffer associated with this preview buffer.")

(defvar-local lispm-desktop-preview--preview-buffer nil
  "Preview buffer associated with this source buffer.")

(defvar-local lispm-desktop-preview--user-closed nil
  "Non-nil when the user explicitly closed preview for this source buffer.")

(defvar-local lispm-desktop-preview--timer nil
  "Pending idle timer refreshing this source buffer's preview.")

(defvar-local lispm-desktop-preview--latex-process nil
  "Running async TeX compiler process for this source buffer.")

(defvar-local lispm-desktop-preview--latex-dir nil
  "Temporary build directory for this source buffer's LaTeX compilation.")

(defvar-local lispm-desktop-preview--latex-pdf-buffer nil
  "Compiled PDF buffer shown for this LaTeX source buffer.")

(defvar-local lispm-desktop-preview--latex-rendered nil
  "Non-nil when this preview buffer holds compiled LaTeX SVG pages.")

(defvar lispm-desktop-preview--in-progress nil
  "Non-nil while `lispm-desktop-preview' is updating windows.")

(defun lispm-desktop-preview-buffer-p (buffer)
  "Return non-nil when BUFFER is a LispM Desktop preview buffer."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (derived-mode-p 'lispm-desktop-preview-mode))))

(defun lispm-desktop-preview-window-p (window)
  "Return non-nil when WINDOW is a LispM Desktop preview window."
  (and (window-live-p window)
       (window-parameter window 'lispm-desktop-preview)
       t))

(defun lispm-desktop-preview--file-extension (buffer)
  "Return the lowercase file extension of BUFFER, or nil."
  (when-let* ((file (buffer-file-name buffer))
              (ext (file-name-extension file)))
    (downcase ext)))

(defun lispm-desktop-preview-buffer-kind (buffer)
  "Return the preview kind symbol for BUFFER, or nil when not previewable.
Kinds are `markdown', `org', `latex', `svg-source', and `image'."
  (when (and (buffer-live-p buffer)
             (not (lispm-desktop-preview-buffer-p buffer)))
    (let ((mode (buffer-local-value 'major-mode buffer))
          (ext (lispm-desktop-preview--file-extension buffer)))
      (cond
       ((or (apply #'provided-mode-derived-p mode lispm-desktop-preview--markdown-modes)
            (member ext lispm-desktop-preview--markdown-extensions))
        'markdown)
       ((or (apply #'provided-mode-derived-p mode lispm-desktop-preview--org-modes)
            (member ext lispm-desktop-preview--org-extensions))
        'org)
       ((or (apply #'provided-mode-derived-p mode lispm-desktop-preview--latex-modes)
            (member ext lispm-desktop-preview--latex-extensions))
        'latex)
       ((and (equal ext "svg")
             (apply #'provided-mode-derived-p mode lispm-desktop-preview--svg-source-modes))
        'svg-source)
       ((or (provided-mode-derived-p mode 'image-mode)
            (member ext lispm-desktop-preview--image-extensions))
        'image)))))

(defun lispm-desktop-preview-source-p (buffer)
  "Return non-nil when BUFFER is a text source document with a side preview."
  (memq (lispm-desktop-preview-buffer-kind buffer)
        '(markdown org latex svg-source)))

(defun lispm-desktop-preview--auto-enabled-p (buffer)
  "Return non-nil when automatic right-split preview is enabled for BUFFER."
  (when-let* (((buffer-live-p buffer))
              (kind (lispm-desktop-preview-buffer-kind buffer)))
    (and (buffer-local-value 'lispm-desktop-preview-auto buffer)
         (memq kind (buffer-local-value 'lispm-desktop-preview-auto-types buffer))
         t)))

;;;; Preview Major Mode

(defvar-keymap lispm-desktop-preview-mode-map
  :doc "Keymap for `lispm-desktop-preview-mode'."
  :parent special-mode-map
  "g" #'lispm-desktop-preview-refresh
  "q" #'lispm-desktop-preview-close
  "RET" #'lispm-desktop-preview-follow-link
  "<mouse-1>" #'lispm-desktop-preview-follow-link)

(define-derived-mode lispm-desktop-preview-mode special-mode "Preview"
  "Major mode for rendered Markdown, Org, LaTeX, and SVG previews.
\\{lispm-desktop-preview-mode-map}"
  (setq-local truncate-lines nil
              word-wrap t
              cursor-type nil)
  (when (fboundp 'lispm-desktop-disable-viewer-decorations)
    (lispm-desktop-disable-viewer-decorations))
  (visual-line-mode 1))

(defun lispm-desktop-preview-follow-link (&optional event)
  "Follow the link at point or mouse EVENT in a preview buffer."
  (interactive (list last-input-event))
  (let* ((pos (if (and event (consp event) (mouse-event-p event))
                  (posn-point (event-start event))
                (point)))
         (url (and (integer-or-marker-p pos)
                   (get-text-property pos 'lispm-desktop-markdown-link))))
    (when (stringp url)
      (if (string-match-p "\\`[a-zA-Z][a-zA-Z0-9+.-]*://" url)
          (browse-url url)
        (let* ((base (if (buffer-live-p lispm-desktop-preview--source-buffer)
                         (buffer-local-value 'default-directory
                                             lispm-desktop-preview--source-buffer)
                       default-directory))
               (target (expand-file-name url base)))
          (when (file-exists-p target)
            (find-file-other-window target)))))))

;;;; Image Resolution and Insertion

(defun lispm-desktop-preview--remote-uri-p (uri)
  "Return non-nil when URI refers to a remote or data resource."
  (and (stringp uri)
       (string-match-p "\\`\\(https?\\|ftp\\|data\\):" uri)))

(defun lispm-desktop-preview--strip-file-scheme (uri)
  "Strip leading `file://' or `file:' scheme and query/fragment from URI."
  (let* ((s (string-trim (or uri "")))
         (s (cond ((string-prefix-p "file://" s) (substring s 7))
                  ((string-prefix-p "file:" s) (substring s 5))
                  (t s)))
         (s (replace-regexp-in-string "[?#].*\\'" "" s)))
    (url-unhex-string s)))

(defun lispm-desktop-preview--resolve-image (source base-dir &optional latex-p)
  "Resolve image SOURCE relative to BASE-DIR to a local path, or nil.
When LATEX-P is non-nil and SOURCE has no extension, try common image
extensions."
  (when (and (stringp source)
             (not (string-empty-p (string-trim source)))
             (not (lispm-desktop-preview--remote-uri-p source)))
    (let* ((clean (lispm-desktop-preview--strip-file-scheme source))
           (base (or base-dir default-directory))
           (candidate (expand-file-name clean base)))
      (cond
       ((file-readable-p candidate) candidate)
       ((and latex-p (null (file-name-extension candidate)))
        (seq-some (lambda (ext)
                    (let ((full (concat candidate "." ext)))
                      (and (file-readable-p full) full)))
                  '("png" "jpg" "jpeg" "svg" "gif" "webp" "bmp")))))))

(defun lispm-desktop-preview--max-image-width (window)
  "Return pixel max-width for images inside preview WINDOW."
  (max 160
       (if (and (window-live-p window) (display-graphic-p))
           (- (window-body-width window t) 32)
         520)))

(defun lispm-desktop-preview--make-image (path max-width)
  "Create a scaled Emacs image object for local PATH up to MAX-WIDTH, or nil."
  (when (and (stringp path)
             (file-readable-p path)
             (display-graphic-p)
             (fboundp 'create-image))
    (condition-case nil
        (create-image path nil nil :max-width max-width)
      (error nil))))

(defun lispm-desktop-preview--insert-image (path alt max-width)
  "Insert image at PATH (scaled to MAX-WIDTH) or a placeholder using ALT."
  (let* ((label (if (and (stringp alt) (not (string-empty-p alt)))
                    alt
                  (if path (file-name-nondirectory path) "image")))
         (img (lispm-desktop-preview--make-image path max-width)))
    (if img
        (insert (propertize " "
                            'display img
                            'help-echo (or path label)
                            'lispm-desktop-preview-image-path path))
      (insert (propertize (format "[Image: %s]" label)
                          'face 'lispm-desktop-markdown-emphasis
                          'help-echo (or path label)
                          'lispm-desktop-preview-image-path path)))))

;;;; Markdown Renderer

(defconst lispm-desktop-preview--inline-img-re
  "!\\[\\([^]]*\\)\\](\\([^)\n]+\\))\\|<img[^>]*src=[\"']\\([^\"']+\\)[\"'][^>]*>"
  "Regexp matching inline Markdown or HTML images inside paragraphs.")

(defun lispm-desktop-preview--insert-inline-text (text base-dir max-width)
  "Insert inline TEXT, expanding embedded images against BASE-DIR.
Images are scaled up to MAX-WIDTH pixels."
  (let ((pos 0)
        (len (length text)))
    (while (< pos len)
      (if (string-match lispm-desktop-preview--inline-img-re text pos)
          (let* ((start (match-beginning 0))
                 (end (match-end 0))
                 (alt (or (match-string 1 text) ""))
                 (src (or (match-string 2 text) (match-string 3 text)))
                 (path (lispm-desktop-preview--resolve-image src base-dir)))
            (when (> start pos)
              (insert (substring text pos start)))
            (lispm-desktop-preview--insert-image path alt max-width)
            (setq pos end))
        (insert (substring text pos))
        (setq pos len)))))

(defun lispm-desktop-preview--insert-md-blocks (blocks base-dir max-width &optional prefix)
  "Insert Markdown BLOCKS with BASE-DIR and MAX-WIDTH.
PREFIX is prepended to each line when rendering nested quotes or lists."
  (let ((lead (or prefix "")))
    (dolist (block blocks)
      (pcase block
        (`(heading ,level ,text)
         (insert lead (propertize text 'face (lispm-desktop-markdown-heading-face level)) "\n\n"))
        (`(paragraph ,text)
         (insert lead)
         (lispm-desktop-preview--insert-inline-text text base-dir max-width)
         (insert "\n\n"))
        (`(image ,alt ,source)
         (insert lead)
         (lispm-desktop-preview--insert-image
          (lispm-desktop-preview--resolve-image source base-dir) alt max-width)
         (insert "\n\n"))
        (`(code ,lang ,text)
         (when (and (stringp lang) (not (string-empty-p lang)))
           (insert lead (propertize (format "[%s]\n" lang) 'face 'shadow)))
         (dolist (line (split-string text "\n"))
           (insert lead "  " (propertize line 'face 'lispm-desktop-markdown-code) "\n"))
         (insert "\n"))
        (`(blockquote ,inner)
         (lispm-desktop-preview--insert-md-blocks inner base-dir max-width (concat lead "│ ")))
        (`(list ,start ,items)
         (let ((index (or start 1)))
           (dolist (item items)
             (let ((bullet (if start (format "%d. " index) "• ")))
               (lispm-desktop-preview--insert-md-blocks item base-dir max-width
                                                        (concat lead bullet))
               (setq index (1+ index))))))
        (`(rule)
         (insert lead (propertize (make-string 48 ?─) 'face 'shadow) "\n\n"))))))

(defun lispm-desktop-preview--render-markdown (source-text base-dir max-width)
  "Render Markdown SOURCE-TEXT into the current preview buffer.
Resolve local images against BASE-DIR and scale up to MAX-WIDTH pixels."
  (let ((blocks (lispm-desktop-markdown-parse source-text)))
    (lispm-desktop-preview--insert-md-blocks blocks base-dir max-width)))

;;;; Org Renderer

(defun lispm-desktop-preview--shr-img-handler (base-dir max-width)
  "Return a `shr' `<img>' renderer resolving files against BASE-DIR.
Images are scaled up to MAX-WIDTH pixels."
  (lambda (dom)
    (let* ((src (dom-attr dom 'src))
           (alt (or (dom-attr dom 'alt) ""))
           (path (lispm-desktop-preview--resolve-image src base-dir)))
      (lispm-desktop-preview--insert-image path alt max-width)
      (insert "\n"))))

(defun lispm-desktop-preview--render-org-shr (source-text base-dir max-width)
  "Export Org SOURCE-TEXT to HTML and render via `shr' with local images.
Resolve images against BASE-DIR scaled to MAX-WIDTH pixels.
Return non-nil on success, or nil to trigger the fallback renderer."
  (when (and (fboundp 'libxml-parse-html-region)
             (require 'ox-html nil t)
             (require 'shr nil t))
    (condition-case nil
        (let* ((html (with-temp-buffer
                       (setq default-directory (or base-dir default-directory))
                       (insert source-text)
                       (delay-mode-hooks (org-mode))
                       (org-export-as 'html nil nil t
                                      '(:with-toc nil :section-numbers nil))))
               (dom (with-temp-buffer
                      (insert html)
                      (libxml-parse-html-region (point-min) (point-max))))
               (shr-inhibit-images nil)
               (shr-blocked-images nil)
               (shr-external-rendering-functions
                (cons (cons 'img (lispm-desktop-preview--shr-img-handler base-dir max-width))
                      (bound-and-true-p shr-external-rendering-functions))))
          (shr-insert-document dom)
          t)
      (error nil))))

(defconst lispm-desktop-preview--org-img-re
  "\\[\\[\\(?:file:\\)?\\([^]\n]+\\.\\(?:png\\|jpe?g\\|gif\\|webp\\|svg\\|bmp\\|tiff?\\)\\)\\]\\(?:\\[\\([^]\n]*\\)\\]\\)?\\]"
  "Regexp matching Org file image links.")

(defun lispm-desktop-preview--render-org-fallback (source-text base-dir max-width)
  "Render Org SOURCE-TEXT directly into the current buffer as a fallback.
Resolve local images against BASE-DIR and scale up to MAX-WIDTH pixels."
  (let ((in-src nil))
    (dolist (line (split-string source-text "\n"))
      (cond
       ((string-match "\\`#\\+\\(?:BEGIN_SRC\\|begin_src\\)\\(?:[ \t]+\\(.*\\)\\)?" line)
        (setq in-src t)
        (when-let* ((lang (match-string 1 line)))
          (insert (propertize (format "[%s]\n" (string-trim lang)) 'face 'shadow))))
       ((string-match-p "\\`#\\+\\(?:END_SRC\\|end_src\\)" line)
        (setq in-src nil)
        (insert "\n"))
       (in-src
        (insert "  " (propertize line 'face 'lispm-desktop-markdown-code) "\n"))
       ((string-match "\\`#\\+\\(?:TITLE\\|title\\):[ \t]*\\(.+\\)" line)
        (insert (propertize (match-string 1 line)
                            'face (lispm-desktop-markdown-heading-face 1))
                "\n\n"))
       ((string-match "\\`\\(\\*+\\)[ \t]+\\(.*\\)" line)
        (let ((level (length (match-string 1 line)))
              (title (match-string 2 line)))
          (insert (propertize title 'face (lispm-desktop-markdown-heading-face level)) "\n")))
       ((string-match lispm-desktop-preview--org-img-re line)
        (let* ((src (match-string 1 line))
               (alt (or (match-string 2 line) ""))
               (path (lispm-desktop-preview--resolve-image src base-dir)))
          (lispm-desktop-preview--insert-image path alt max-width)
          (insert "\n")))
       (t
        (insert line "\n"))))))

(defun lispm-desktop-preview--render-org (source-text base-dir max-width)
  "Render Org SOURCE-TEXT into the current preview buffer.
Resolve local images against BASE-DIR and scale up to MAX-WIDTH pixels."
  (unless (lispm-desktop-preview--render-org-shr source-text base-dir max-width)
    (lispm-desktop-preview--render-org-fallback source-text base-dir max-width)))

;;;; SVG Source Renderer

(defun lispm-desktop-preview--render-svg-source (source-text max-width)
  "Render raw SVG SOURCE-TEXT scaled to MAX-WIDTH into the preview buffer."
  (let ((img (and (display-graphic-p)
                  (fboundp 'create-image)
                  (condition-case nil
                      (create-image (encode-coding-string source-text 'utf-8)
                                    'svg t :max-width max-width)
                    (error nil)))))
    (if img
        (insert (propertize " " 'display img 'help-echo "SVG preview"))
      (insert (propertize "[SVG Preview]" 'face 'lispm-desktop-markdown-emphasis)))))

;;;; Window Management and Lifecycle

(defun lispm-desktop-preview--find-window (&optional frame)
  "Return the live right-split preview window on FRAME, or nil."
  (seq-find #'lispm-desktop-preview-window-p
            (window-list frame 'no-mini)))

(defun lispm-desktop-preview--ensure-window (source-window)
  "Return the preview window for SOURCE-WINDOW, splitting right if needed."
  (or (lispm-desktop-preview--find-window (window-frame source-window))
      (when (and (window-live-p source-window)
                 (>= (window-total-width source-window)
                     lispm-desktop-preview-min-width))
        (let ((win (split-window source-window nil 'right)))
          (set-window-parameter win 'lispm-desktop-preview t)
          win))))

(defun lispm-desktop-preview--buffer-for (source-buf)
  "Return or create the preview buffer dedicated to SOURCE-BUF."
  (with-current-buffer source-buf
    (if (buffer-live-p lispm-desktop-preview--preview-buffer)
        lispm-desktop-preview--preview-buffer
      (let ((buf (get-buffer-create (format "*Preview: %s*" (buffer-name source-buf)))))
        (with-current-buffer buf
          (unless (derived-mode-p 'lispm-desktop-preview-mode)
            (lispm-desktop-preview-mode))
          (setq-local lispm-desktop-preview--source-buffer source-buf))
        (setq-local lispm-desktop-preview--preview-buffer buf)
        buf))))

(defun lispm-desktop-preview--render-source (source-buf preview-win)
  "Render SOURCE-BUF into its preview buffer displayed in PREVIEW-WIN."
  (let* ((kind (lispm-desktop-preview-buffer-kind source-buf))
         (source-text (with-current-buffer source-buf
                        (buffer-substring-no-properties (point-min) (point-max))))
         (base-dir (with-current-buffer source-buf
                     (if buffer-file-name
                         (file-name-directory buffer-file-name)
                       default-directory)))
         (max-width (lispm-desktop-preview--max-image-width preview-win))
         (preview-buf (lispm-desktop-preview--buffer-for source-buf))
         (keep-latex (and (eq kind 'latex)
                          lispm-desktop-preview-latex-compile
                          (not noninteractive)
                          (or (buffer-local-value 'lispm-desktop-preview--latex-rendered preview-buf)
                              (when-let* ((pdf (buffer-local-value
                                                'lispm-desktop-preview--latex-pdf-buffer source-buf)))
                                (and (buffer-live-p pdf)
                                     (eq (window-buffer preview-win) pdf))))))
         (old-start (and (eq (window-buffer preview-win) preview-buf)
                         (window-start preview-win))))
    (unless keep-latex
      (with-current-buffer preview-buf
        (let ((inhibit-read-only t))
          (setq-local lispm-desktop-preview--latex-rendered nil)
          (erase-buffer)
          (pcase kind
            ('markdown (lispm-desktop-preview--render-markdown source-text base-dir max-width))
            ('org (lispm-desktop-preview--render-org source-text base-dir max-width))
            ('latex
             (let ((engine (lispm-desktop-preview--latex-engine source-text)))
               (lispm-desktop-preview--render-latex-structural
                source-text base-dir max-width
                (when (and lispm-desktop-preview-latex-compile
                           (not noninteractive)
                           engine
                           (or (lispm-desktop-preview--latex-dvisvgm-p engine)
                               (lispm-desktop-preview--pdf-converter-available-p)))
                  "Compiling LaTeX preview…"))))
            ('svg-source (lispm-desktop-preview--render-svg-source source-text max-width)))
          (goto-char (point-min))))
      (save-selected-window
        (let ((lispm-desktop-preview--in-progress t))
          (set-window-buffer preview-win preview-buf)
          (set-window-parameter preview-win 'lispm-desktop-preview t)
          (when (and old-start (<= old-start (1+ (buffer-size preview-buf))))
            (set-window-start preview-win old-start)))))
    (when (eq kind 'latex)
      (lispm-desktop-preview--compile-latex-async source-buf source-text base-dir))
    preview-buf))

(defun lispm-desktop-preview--cleanup-source ()
  "Clean up timers, temp dirs, and preview buffer when a source buffer dies."
  (when (timerp lispm-desktop-preview--timer)
    (cancel-timer lispm-desktop-preview--timer)
    (setq-local lispm-desktop-preview--timer nil))
  (when (process-live-p lispm-desktop-preview--latex-process)
    (let ((proc lispm-desktop-preview--latex-process))
      (setq-local lispm-desktop-preview--latex-process nil)
      (delete-process proc)))
  (when (and lispm-desktop-preview--latex-dir
             (file-directory-p lispm-desktop-preview--latex-dir))
    (ignore-errors (delete-directory lispm-desktop-preview--latex-dir t))
    (setq-local lispm-desktop-preview--latex-dir nil))
  (dolist (buf (list lispm-desktop-preview--preview-buffer
                     lispm-desktop-preview--latex-pdf-buffer))
    (when (buffer-live-p buf)
      (when-let* ((win (get-buffer-window buf t)))
        (when (and (lispm-desktop-preview-window-p win)
                   (> (length (window-list (window-frame win) 'no-mini)) 1))
          (ignore-errors (delete-window win))))
      (kill-buffer buf))))

(defun lispm-desktop-preview--schedule-refresh (&rest _)
  "Schedule a debounced preview refresh for the current source buffer."
  (when (and (lispm-desktop-preview-source-p (current-buffer))
             (not lispm-desktop-preview--user-closed)
             (lispm-desktop-preview--find-window (selected-frame)))
    (when (timerp lispm-desktop-preview--timer)
      (cancel-timer lispm-desktop-preview--timer))
    (let ((buf (current-buffer)))
      (setq-local lispm-desktop-preview--timer
                  (run-with-idle-timer
                   lispm-desktop-preview-live-delay nil
                   (lambda (b)
                     (when (buffer-live-p b)
                       (with-current-buffer b
                         (setq-local lispm-desktop-preview--timer nil))
                       (when-let* ((src-win (get-buffer-window b t))
                                   (win (lispm-desktop-preview--find-window (window-frame src-win))))
                         (lispm-desktop-preview--render-source b win))))
                   buf)))))

(defun lispm-desktop-preview--attach-source-hooks (buffer)
  "Install buffer-local live-update and cleanup hooks on source BUFFER."
  (with-current-buffer buffer
    (add-hook 'after-change-functions #'lispm-desktop-preview--schedule-refresh nil t)
    (add-hook 'after-save-hook #'lispm-desktop-preview-refresh nil t)
    (add-hook 'kill-buffer-hook #'lispm-desktop-preview--cleanup-source nil t)))

;;;; Interactive Commands

;;;###autoload
(defun lispm-desktop-preview-open (&optional buffer)
  "Open or refresh the right-split preview for BUFFER (default current)."
  (interactive)
  (let* ((source-buf (or buffer (current-buffer)))
         (source-win (or (get-buffer-window source-buf (selected-frame))
                         (selected-window))))
    (unless (lispm-desktop-preview-source-p source-buf)
      (user-error "No preview renderer for %s" (buffer-name source-buf)))
    (with-current-buffer source-buf
      (setq-local lispm-desktop-preview--user-closed nil))
    (lispm-desktop-preview--attach-source-hooks source-buf)
    (when-let* ((preview-win (lispm-desktop-preview--ensure-window source-win)))
      (lispm-desktop-preview--render-source source-buf preview-win))))

;;;###autoload
(defun lispm-desktop-preview-refresh ()
  "Refresh the active right-split preview for the current buffer."
  (interactive)
  (let* ((source-buf (if (lispm-desktop-preview-buffer-p (current-buffer))
                         lispm-desktop-preview--source-buffer
                       (current-buffer)))
         (preview-win (lispm-desktop-preview--find-window (selected-frame))))
    (when (and (buffer-live-p source-buf)
               (lispm-desktop-preview-source-p source-buf)
               (window-live-p preview-win))
      (lispm-desktop-preview--render-source source-buf preview-win))))

;;;###autoload
(defun lispm-desktop-preview-close ()
  "Close the right-split preview window."
  (interactive)
  (let* ((pwin (lispm-desktop-preview--find-window (selected-frame)))
         (source-buf
          (cond ((lispm-desktop-preview-buffer-p (current-buffer))
                 lispm-desktop-preview--source-buffer)
                ((lispm-desktop-preview-source-p (current-buffer))
                 (current-buffer))
                ((and (window-live-p pwin)
                      (lispm-desktop-preview-buffer-p (window-buffer pwin)))
                 (buffer-local-value 'lispm-desktop-preview--source-buffer
                                     (window-buffer pwin))))))
    (when (buffer-live-p source-buf)
      (with-current-buffer source-buf
        (setq-local lispm-desktop-preview--user-closed t)))
    (when (and (window-live-p pwin)
               (> (length (window-list (window-frame pwin) 'no-mini)) 1))
      (delete-window pwin))))

;;;###autoload
(defun lispm-desktop-preview-toggle ()
  "Toggle the right-split preview window for the current buffer."
  (interactive)
  (if (lispm-desktop-preview--find-window (selected-frame))
      (lispm-desktop-preview-close)
    (lispm-desktop-preview-open)))

;;;; Auto-Open Hooks and Image Routing

(defun lispm-desktop-preview--main-window-p (window)
  "Return non-nil when WINDOW is a non-preview main-area window."
  (and (window-live-p window)
       (not (window-minibuffer-p window))
       (not (lispm-desktop-preview-window-p window))
       (if (fboundp 'lispm-desktop-platinum-main-window-p)
           (lispm-desktop-platinum-main-window-p window)
         (not (window-parameter window 'window-side)))))

(defun lispm-desktop-preview--on-window-buffer-change (window-or-frame)
  "Auto-open or update the right preview pane after WINDOW-OR-FRAME changes."
  (when (and (not noninteractive)
             (not lispm-desktop-preview--in-progress))
    (let* ((win (if (windowp window-or-frame)
                    window-or-frame
                  (frame-selected-window window-or-frame)))
           (buf (and (window-live-p win) (window-buffer win))))
      (when (and (buffer-live-p buf)
                 (lispm-desktop-preview--main-window-p win)
                 (lispm-desktop-preview-source-p buf)
                 (lispm-desktop-preview--auto-enabled-p buf)
                 (not (buffer-local-value 'lispm-desktop-preview--user-closed buf)))
        (let ((lispm-desktop-preview--in-progress t))
          (lispm-desktop-preview--attach-source-hooks buf)
          (when-let* ((preview-win (lispm-desktop-preview--ensure-window win)))
            (lispm-desktop-preview--render-source buf preview-win)))))))

(defun lispm-desktop-preview--image-display-p (buffer-or-name _action)
  "Return non-nil when image BUFFER-OR-NAME belongs in the right preview pane."
  (when (and (not noninteractive)
             (not lispm-desktop-preview--in-progress))
    (when-let* ((buffer (get-buffer buffer-or-name))
                ((eq (lispm-desktop-preview-buffer-kind buffer) 'image))
                ((lispm-desktop-preview--auto-enabled-p buffer))
                (sel (selected-window))
                ((lispm-desktop-preview--main-window-p sel))
                (cur (window-buffer sel)))
      (and (not (eq cur buffer))
           (not (eq (lispm-desktop-preview-buffer-kind cur) 'image))
           (or (buffer-file-name cur)
               (and (not (string-prefix-p " " (buffer-name cur)))
                    (not (member (buffer-name cur)
                                 '("*scratch*" "*Welcome to LispM*")))))))))

(defun lispm-desktop-preview-display-image (buffer alist)
  "Display image BUFFER in the right-split preview pane, per ALIST.
This is a `display-buffer' action function."
  (let* ((lispm-desktop-preview--in-progress t)
         (win (lispm-desktop-preview--ensure-window (selected-window))))
    (when (window-live-p win)
      (set-window-dedicated-p win nil)
      (window--display-buffer buffer win 'reuse alist))))

(defun lispm-desktop-setup-preview ()
  "Enable automatic right-split previews for Markdown, Org, LaTeX, and images."
  (add-hook 'window-buffer-change-functions
            #'lispm-desktop-preview--on-window-buffer-change)
  (add-to-list 'display-buffer-alist
               '(lispm-desktop-preview--image-display-p
                 lispm-desktop-preview-display-image))
  (global-set-key (kbd "C-c P") #'lispm-desktop-preview-toggle))

(provide 'lispm-desktop-preview)
;;; lispm-desktop-preview.el ends here
