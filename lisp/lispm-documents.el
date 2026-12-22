;;; lispm-documents.el --- Document classification, extraction, and media caching  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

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

;; Canonical classification and content extraction for non-plain-text files
;; encountered by LispM tools and transcripts:
;;
;; - Partition every file into an orthogonal sum of kinds (`image', `video',
;;   `pdf', `office', `binary', `text') via `lispm-document-kind'.
;; - Normalize convertible (`heic', `tiff', `bmp', `ico') and oversized images
;;   into a content-addressed cache under `lispm-directory' so source folders
;;   stay untouched and API payload limits (5 MB / 8000 px) are respected.
;; - Extract paginated text or scanned page images from PDFs (`pdftotext',
;;   `pdftoppm', `mutool', `gs', `sips').
;; - Extract structured text from Office and e-book archives (`docx', `pptx',
;;   `xlsx', `odt', `epub', `doc', `rtf').
;; - Reject raw binary files from leaking NUL-laden byte streams into context.

;;; Code:

(require 'cl-lib)
(require 'dom)
(require 'seq)
(require 'subr-x)
(require 'xml)
(require 'lispm-core)

(defcustom lispm-image-max-bytes (* 3584 1024)
  "Maximum raw byte size of an image sent to a model before downsampling.
3.5 MiB raw encodes to ~4.67 MiB in base64, safely below 5 MB API limits."
  :type 'natnum
  :group 'lispm)

(defcustom lispm-image-max-dimension 2048
  "Maximum pixel width or height of an image sent to a model."
  :type 'natnum
  :group 'lispm)

(defcustom lispm-pdf-max-pages 5
  "Maximum number of scanned PDF pages rasterized into images per read."
  :type 'natnum
  :group 'lispm)

(defcustom lispm-pdf-dpi 150
  "Resolution in DPI when rasterizing scanned PDF pages for vision models."
  :type 'natnum
  :group 'lispm)

(defcustom lispm-pdf-context-chars 60000
  "Maximum extracted characters inlined when a PDF is attached in chat."
  :type 'natnum
  :group 'lispm)

(defconst lispm-document-web-image-types
  '(("png" . "image/png") ("jpg" . "image/jpeg") ("jpeg" . "image/jpeg")
    ("gif" . "image/gif") ("webp" . "image/webp"))
  "Image extensions natively accepted by multimodal model APIs.")

(defconst lispm-document-convertible-image-extensions
  '("heic" "heif" "tiff" "tif" "bmp" "ico" "pbm" "pgm" "ppm")
  "Image extensions converted to PNG or JPEG before sending to models.")

(defconst lispm-document-video-types
  '(("mp4" . "video/mp4") ("m4v" . "video/mp4") ("mov" . "video/quicktime")
    ("webm" . "video/webm") ("mkv" . "video/x-matroska") ("avi" . "video/x-msvideo"))
  "Video file extensions and their media types.")

(defconst lispm-document-office-extensions
  '("docx" "pptx" "xlsx" "odt" "ods" "odp" "epub" "doc" "rtf")
  "Rich document and e-book extensions with structured text extraction.")

;;;; Classification & Pure Predicates

(defun lispm-document-extension (file)
  "Return the lowercase extension of FILE, or the empty string."
  (downcase (or (file-name-extension file) "")))

(defun lispm-document-image-extension-p (extension)
  "Return non-nil when EXTENSION names a web or convertible image."
  (and (or (assoc extension lispm-document-web-image-types)
           (member extension lispm-document-convertible-image-extensions))
       t))

(defun lispm-binary-file-p (file)
  "Return non-nil when readable FILE contains NUL bytes in its first 8 KiB."
  (and (file-regular-p file)
       (file-readable-p file)
       (with-temp-buffer
         (set-buffer-multibyte nil)
         (insert-file-contents-literally file nil 0 8192)
         (not (null (string-search "\0" (buffer-string)))))))

;;; Basis: `lispm-document-kind' partitions readable files into
;;; `{image, video, pdf, office, binary, text}'.
(defun lispm-document-kind (file)
  "Return the canonical content kind symbol of FILE.
One of `image', `video', `pdf', `office', `binary', or `text'."
  (let ((ext (lispm-document-extension file)))
    (cond ((lispm-document-image-extension-p ext) 'image)
          ((assoc ext lispm-document-video-types) 'video)
          ((equal ext "pdf") 'pdf)
          ((member ext lispm-document-office-extensions) 'office)
          ((lispm-binary-file-p file) 'binary)
          (t 'text))))

(defun lispm-document-text-file-p (file)
  "Return non-nil when FILE is a plain text file suitable for buffer line views."
  (and (not (file-directory-p file))
       (eq (lispm-document-kind file) 'text)))

;;;; Content-Addressed Cache

(defun lispm-document-cache-dir (domain file &optional tag)
  "Return a content-addressed cache directory under DOMAIN for FILE and TAG."
  (let* ((attrs (file-attributes file))
         (stamp (format "%s\0%s\0%s\0%s"
                        (file-truename file)
                        (file-attribute-size attrs)
                        (and attrs (float-time (file-attribute-modification-time attrs)))
                        (or tag "")))
         (hash (substring (secure-hash 'sha1 stamp) 0 16))
         (dir (expand-file-name (format "cache/%s/%s/" domain hash) lispm-directory)))
    (make-directory dir t)
    dir))

;;;; Image Inspection & Normalization

(defun lispm-document--png-header-size (file)
  "Return `(WIDTH . HEIGHT)' from PNG IHDR of FILE, or nil."
  (when (and (file-readable-p file)
             (>= (or (file-attribute-size (file-attributes file)) 0) 24))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file nil 0 24)
      (let ((s (buffer-string)))
        (when (and (= (length s) 24)
                   (string-prefix-p "\x89PNG\r\n\x1a\n" s)
                   (equal (substring s 12 16) "IHDR"))
          (cl-flet ((u32 (off)
                      (logior (ash (aref s off) 24)
                              (ash (aref s (+ off 1)) 16)
                              (ash (aref s (+ off 2)) 8)
                              (aref s (+ off 3)))))
            (cons (u32 16) (u32 20))))))))

(defun lispm-document-image-dimensions (file)
  "Return `(WIDTH . HEIGHT)' in pixels for image FILE, or nil if unknown."
  (or (lispm-document--png-header-size file)
      (when (and (fboundp 'image-size) (display-images-p))
        (ignore-errors (image-size (create-image file) t)))
      (when (and (eq system-type 'darwin) (executable-find "sips")
                 (> (or (file-attribute-size (file-attributes file)) 0) 64))
        (with-temp-buffer
          (when (zerop (call-process "sips" nil t nil
                                     "-g" "pixelWidth" "-g" "pixelHeight"
                                     (expand-file-name file)))
            (goto-char (point-min))
            (let ((w (and (re-search-forward "pixelWidth:[ \t]*\\([0-9]+\\)" nil t)
                          (string-to-number (match-string 1))))
                  (h (and (re-search-forward "pixelHeight:[ \t]*\\([0-9]+\\)" nil t)
                          (string-to-number (match-string 1)))))
              (and w h (> w 0) (> h 0) (cons w h))))))))

(defun lispm-document--convert-image (source target format max-dim &optional ffmpeg)
  "Convert SOURCE to TARGET in FORMAT bounded by MAX-DIM using `sips' or FFMPEG."
  (let ((src (expand-file-name source))
        (dst (expand-file-name target))
        (ff (or ffmpeg (executable-find "ffmpeg"))))
    (and (or (when (and (eq system-type 'darwin) (executable-find "sips"))
               (and (zerop (apply #'call-process "sips" nil nil nil
                                  `(,@(when (and max-dim (> max-dim 0))
                                        (list "-Z" (number-to-string max-dim)))
                                    "-s" "format" ,format
                                    ,@(when (equal format "jpeg") '("-s" "formatOptions" "82"))
                                    ,src "--out" ,dst)))
                    (file-readable-p dst)
                    (> (or (file-attribute-size (file-attributes dst)) 0) 0)))
             (when ff
               (let ((vf (and max-dim (> max-dim 0)
                              (format "scale='min(%d,iw)':'min(%d,ih)':force_original_aspect_ratio=decrease"
                                      max-dim max-dim))))
                 (and (zerop (apply #'call-process ff nil nil nil
                                    `("-v" "error" "-y" "-i" ,src
                                      ,@(when vf (list "-vf" vf))
                                      "-frames:v" "1"
                                      ,@(when (equal format "jpeg") '("-q:v" "4"))
                                      ,dst)))
                      (file-readable-p dst)
                      (> (or (file-attribute-size (file-attributes dst)) 0) 0)))))
         dst)))

(defun lispm-document-image-as-png (file &optional ffmpeg)
  "Convert image FILE to a cached PNG via `sips' or FFMPEG."
  (let* ((dir (lispm-document-cache-dir "image" file "png"))
         (out (expand-file-name "converted.png" dir)))
    (if (file-readable-p out)
        out
      (lispm-document--convert-image file out "png" nil ffmpeg))))

(defun lispm-document-prepare-image (file &optional ffmpeg)
  "Return `(PATH . MEDIA-TYPE)' ready for base64 encoding from image FILE.
Convertible formats and oversized images are normalized in cache via `sips'
or FFMPEG according to `lispm-image-max-bytes' and `lispm-image-max-dimension'."
  (let* ((ext (lispm-document-extension file))
         (web-type (cdr (assoc ext lispm-document-web-image-types)))
         (bytes (or (file-attribute-size (file-attributes file)) 0))
         (dims (when (or (not web-type) (> bytes 65536))
                 (lispm-document-image-dimensions file)))
         (oversize-p (or (> bytes lispm-image-max-bytes)
                         (and dims (> (max (car dims) (cdr dims)) lispm-image-max-dimension)))))
    (if (and web-type (not oversize-p))
        (cons file web-type)
      (let* ((fmt (if oversize-p "jpeg" "png"))
             (ext-out (if (equal fmt "jpeg") "jpg" "png"))
             (mtype (if (equal fmt "jpeg") "image/jpeg" "image/png"))
             (tag (format "%s-%d-%d" fmt lispm-image-max-dimension lispm-image-max-bytes))
             (dir (lispm-document-cache-dir "image" file tag))
             (out (expand-file-name (concat "normalized." ext-out) dir)))
        (cond ((file-readable-p out)
               (cons out mtype))
              ((lispm-document--convert-image file out fmt lispm-image-max-dimension ffmpeg)
               (if (and (equal fmt "png")
                        (> (or (file-attribute-size (file-attributes out)) 0) lispm-image-max-bytes))
                   (let ((jpg (expand-file-name "normalized.jpg" dir)))
                     (if (lispm-document--convert-image file jpg "jpeg" lispm-image-max-dimension ffmpeg)
                         (cons jpg "image/jpeg")
                       (cons out mtype)))
                 (cons out mtype)))
              (web-type
               (cons file web-type)))))))

;;;; PDF Extraction & Scanned-Page Rasterization

(defun lispm-document-pdf-page-count (file)
  "Return the integer page count of PDF FILE when determinable, or nil."
  (or (when-let* ((pdfinfo (executable-find "pdfinfo")))
        (with-temp-buffer
          (when (zerop (call-process pdfinfo nil t nil (expand-file-name file)))
            (goto-char (point-min))
            (when (re-search-forward "^Pages:[ \t]+\\([0-9]+\\)" nil t)
              (string-to-number (match-string 1))))))
      (when (and (file-readable-p file)
                 (< (or (file-attribute-size (file-attributes file)) 0) (* 16 1024 1024)))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally file)
          (goto-char (point-min))
          (let ((n 0))
            (while (re-search-forward "/Type[ \t\r\n]*/Page\\(?:[^s[:alpha:]]\\|\\'\\)" nil t)
              (cl-incf n))
            (and (> n 0) n))))))

(defun lispm-document-format-pdf-pages (raw)
  "Format form-feed-delimited `pdftotext' RAW output with page headings."
  (let* ((pages (split-string raw "\f"))
         (pages (if (and (> (length pages) 1) (string-empty-p (car (last pages))))
                    (butlast pages)
                  pages))
         (idx 0)
         (parts nil))
    (dolist (page pages)
      (cl-incf idx)
      (let ((trimmed (string-trim-right page)))
        (unless (string-blank-p trimmed)
          (push (format "--- Page %d ---\n%s" idx trimmed) parts))))
    (and parts (string-join (nreverse parts) "\n\n"))))

(defun lispm-document-pdf-text (file)
  "Extract structured text with page markers from PDF FILE, or return nil."
  (let* ((dir (lispm-document-cache-dir "pdf" file "text"))
         (cached (expand-file-name "extracted.txt" dir)))
    (if (file-readable-p cached)
        (let ((text (with-temp-buffer
                      (insert-file-contents cached)
                      (buffer-string))))
          (and (not (string-blank-p text)) text))
      (let ((raw (cond ((executable-find "pdftotext")
                        (with-temp-buffer
                          (let ((coding-system-for-read 'utf-8))
                            (when (zerop (call-process "pdftotext" nil t nil
                                                       "-layout" "-enc" "UTF-8"
                                                       (expand-file-name file) "-"))
                              (buffer-string)))))
                       ((executable-find "mutool")
                        (with-temp-buffer
                          (let ((coding-system-for-read 'utf-8))
                            (when (zerop (call-process "mutool" nil t nil
                                                       "draw" "-q" "-F" "txt"
                                                       (expand-file-name file)))
                              (buffer-string))))))))
        (when raw
          (let ((formatted (or (lispm-document-format-pdf-pages raw) "")))
            (let ((coding-system-for-write 'utf-8))
              (write-region formatted nil cached nil 'silent))
            (and (not (string-blank-p formatted)) formatted)))))))

(defun lispm-document-pdf-images (file &optional first-page max-pages)
  "Rasterize pages of PDF FILE from FIRST-PAGE (default 1), at most MAX-PAGES."
  (let* ((total (lispm-document-pdf-page-count file))
         (start (max 1 (or first-page 1)))
         (count (max 1 (or max-pages lispm-pdf-max-pages)))
         (end (if total (min total (+ start count -1)) (+ start count -1)))
         (tag (format "img-%d-%d-%d" lispm-pdf-dpi start end))
         (dir (lispm-document-cache-dir "pdf" file tag))
         (existing (directory-files dir t "\\.png\\'")))
    (if existing
        (sort existing #'string<)
      (when (<= start end)
        (let ((src (expand-file-name file))
              (dpi (number-to-string lispm-pdf-dpi)))
          (cond ((executable-find "pdftoppm")
                 (call-process "pdftoppm" nil nil nil "-png" "-r" dpi
                               "-f" (number-to-string start)
                               "-l" (number-to-string end)
                               src (expand-file-name "page" dir)))
                ((executable-find "mutool")
                 (call-process "mutool" nil nil nil "draw" "-q" "-r" dpi
                               "-o" (expand-file-name "page-%03d.png" dir)
                               src (format "%d-%d" start end)))
                ((executable-find "gs")
                 (call-process "gs" nil nil nil "-q" "-dNOPAUSE" "-dBATCH" "-dSAFER"
                               "-sDEVICE=png16m" (concat "-r" dpi)
                               (format "-dFirstPage=%d" start)
                               (format "-dLastPage=%d" end)
                               (concat "-sOutputFile=" (expand-file-name "page-%03d.png" dir))
                               src))
                ((and (= start 1) (eq system-type 'darwin) (executable-find "sips"))
                 (call-process "sips" nil nil nil "-s" "format" "png"
                               src "--out" (expand-file-name "page-001.png" dir)))))
        (sort (directory-files dir t "\\.png\\'") #'string<)))))

(defun lispm-document-pdf-header (file)
  "Return a short metadata header `[PDF NAME, N pages]' for PDF FILE."
  (let ((pages (lispm-document-pdf-page-count file))
        (name (file-name-nondirectory file)))
    (if pages
        (format "[PDF %s, %d page%s]" name pages (if (= pages 1) "" "s"))
      (format "[PDF %s]" name))))

(defun lispm-document-read-pdf (file number-fn &optional offset limit context-images result-fn)
  "Read PDF FILE from OFFSET (at most LIMIT) via NUMBER-FN.
When text is absent and CONTEXT-IMAGES allows, pass page images to RESULT-FN."
  (let ((header (lispm-document-pdf-header file))
        (text (lispm-document-pdf-text file)))
    (if text
        (concat header "\n" (funcall number-fn text offset limit))
      (let* ((start-page (max 1 (or offset 1)))
             (page-limit (min (max 1 (or limit lispm-pdf-max-pages)) lispm-pdf-max-pages))
             (images (and (or (null context-images) (> context-images 0))
                          (lispm-document-pdf-images file start-page page-limit))))
        (cond ((and images result-fn)
               (funcall result-fn
                        (format "%s (scanned/image PDF; showing %d rendered page%s from page %d)"
                                header (length images) (if (= (length images) 1) "" "s") start-page)
                        images))
              ((and context-images (<= context-images 0))
               (format "%s (no extractable text layer, and image attachment is disabled for this text-only model)"
                       header))
              (t
               (format "%s (cannot extract text or render pages; install poppler `pdftotext'/`pdftoppm' or `mutool')"
                       header)))))))

;;;; Office & EPUB Structured Text Extraction

(defun lispm-document--zip-entries (file)
  "Return the list of member paths inside ZIP archive FILE, or nil."
  (when-let* ((unzip (executable-find "unzip")))
    (with-temp-buffer
      (when (zerop (call-process unzip nil t nil "-Z1" (expand-file-name file)))
        (split-string (buffer-string) "\r?\n" t)))))

(defun lispm-document--zip-member (file member)
  "Extract MEMBER from ZIP archive FILE as a UTF-8 string, or return nil."
  (when-let* ((unzip (executable-find "unzip")))
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8))
        (when (zerop (call-process unzip nil t nil "-p" (expand-file-name file) member))
          (buffer-string))))))

(defun lispm-document--xml-to-text (xml-string &optional para-re tab-re)
  "Convert XML-STRING into readable plain text, breaking at PARA-RE and TAB-RE."
  (let ((s xml-string))
    (when tab-re
      (setq s (replace-regexp-in-string tab-re "\t" s t t)))
    (when para-re
      (setq s (replace-regexp-in-string para-re "\n" s t t)))
    (setq s (replace-regexp-in-string "<[^>]+>" "" s t t))
    (setq s (xml-substitute-numeric-entities s))
    (dolist (pair '(("&lt;" . "<") ("&gt;" . ">") ("&quot;" . "\"")
                    ("&apos;" . "'") ("&nbsp;" . " ") ("&amp;" . "&")))
      (setq s (string-replace (car pair) (cdr pair) s)))
    (string-trim
     (replace-regexp-in-string "\n\\{3,\\}" "\n\n"
                               (replace-regexp-in-string "[ \t]+\n" "\n" s)))))

(defun lispm-document--dom-text (node)
  "Concatenate all text descendants of DOM NODE across Emacs 30 and 31."
  (cond ((null node) "")
        ((stringp node) node)
        ((consp node) (mapconcat #'lispm-document--dom-text (dom-children node) ""))
        (t "")))

(defun lispm-document--xlsx-shared-strings (xml-string)
  "Parse `xl/sharedStrings.xml' XML-STRING into a vector of strings."
  (if (not (and xml-string (fboundp 'libxml-parse-xml-region)))
      []
    (let ((dom (with-temp-buffer
                 (insert xml-string)
                 (libxml-parse-xml-region (point-min) (point-max)))))
      (vconcat (mapcar #'lispm-document--dom-text (dom-by-tag dom 'si))))))

(defun lispm-document--xlsx-sheet-text (xml-string shared)
  "Extract tab-separated rows from worksheet XML-STRING using SHARED strings."
  (if (not (and xml-string (fboundp 'libxml-parse-xml-region)))
      (lispm-document--xml-to-text (or xml-string "") "</row>" "</c>")
    (let* ((dom (with-temp-buffer
                  (insert xml-string)
                  (libxml-parse-xml-region (point-min) (point-max))))
           (rows (dom-by-tag dom 'row)))
      (mapconcat
       (lambda (row)
         (mapconcat
          (lambda (cell)
            (let ((kind (dom-attr cell 't))
                  (val (lispm-document--dom-text
                        (or (car (dom-by-tag cell 'v))
                            (car (dom-by-tag cell 'is))))))
              (if (and (equal kind "s") (not (string-empty-p val)))
                  (let ((idx (string-to-number val)))
                    (if (and (>= idx 0) (< idx (length shared)))
                        (aref shared idx)
                      val))
                val)))
          (dom-by-tag row 'c)
          "\t"))
       rows
       "\n"))))

(defun lispm-document--extract-zip-office (file ext)
  "Extract structured text from ZIP-based Office/e-book FILE of extension EXT."
  (let ((entries (lispm-document--zip-entries file)))
    (pcase ext
      ("docx"
       (when-let* ((xml (lispm-document--zip-member file "word/document.xml")))
         (lispm-document--xml-to-text xml "</w:\\(?:p\\|tr\\)>\\|<w:br[^>]*/?>" "</w:tc>")))
      ("pptx"
       (let* ((slides (seq-filter (lambda (e) (string-match-p "\\`ppt/slides/slide[0-9]+\\.xml\\'" e))
                                  entries))
              (sorted (sort slides
                            (lambda (a b)
                              (< (string-to-number (replace-regexp-in-string "[^0-9]" "" a))
                                 (string-to-number (replace-regexp-in-string "[^0-9]" "" b))))))
              (idx 0))
         (and sorted
              (mapconcat (lambda (s)
                           (cl-incf idx)
                           (format "--- Slide %d ---\n%s"
                                   idx
                                   (lispm-document--xml-to-text
                                    (or (lispm-document--zip-member file s) "")
                                    "</a:p>")))
                         sorted "\n\n"))))
      ("xlsx"
       (let* ((shared (lispm-document--xlsx-shared-strings
                       (lispm-document--zip-member file "xl/sharedStrings.xml")))
              (sheets (sort (seq-filter (lambda (e)
                                          (string-match-p "\\`xl/worksheets/sheet[0-9]+\\.xml\\'" e))
                                        entries)
                            #'string<))
              (idx 0))
         (and sheets
              (mapconcat (lambda (s)
                           (cl-incf idx)
                           (format "--- Sheet %d ---\n%s"
                                   idx
                                   (lispm-document--xlsx-sheet-text
                                    (lispm-document--zip-member file s) shared)))
                         sheets "\n\n"))))
      ((or "odt" "ods" "odp")
       (when-let* ((xml (lispm-document--zip-member file "content.xml")))
         (lispm-document--xml-to-text xml "</text:\\(?:p\\|h\\)>\\|</table:table-row>"
                                      "</table:table-cell>")))
      ("epub"
       (let ((docs (seq-filter (lambda (e) (string-match-p "\\.\\(?:x?html?\\|xml\\)\\'" e))
                               (seq-remove (lambda (e)
                                             (string-match-p "\\(?:META-INF/\\|\\.opf\\'\\|toc\\.ncx\\'\\)" e))
                                           entries))))
         (and docs
              (string-join
               (delq nil
                     (mapcar (lambda (d)
                               (let ((txt (lispm-document--xml-to-text
                                           (or (lispm-document--zip-member file d) "")
                                           "</\\(?:p\\|div\\|h[1-6]\\|li\\|tr\\)>\\|<br[^>]*/?>")))
                                 (and (not (string-blank-p txt)) txt)))
                             docs))
               "\n\n")))))))

(defun lispm-document-office-text (file)
  "Extract plain text from Office or e-book FILE, or return nil."
  (let ((ext (lispm-document-extension file)))
    (or (and (member ext '("docx" "pptx" "xlsx" "odt" "ods" "odp" "epub"))
             (let ((txt (lispm-document--extract-zip-office file ext)))
               (and txt (not (string-blank-p txt)) txt)))
        (when (and (eq system-type 'darwin) (executable-find "textutil")
                   (member ext '("doc" "docx" "rtf" "odt")))
          (with-temp-buffer
            (let ((coding-system-for-read 'utf-8))
              (when (zerop (call-process "textutil" nil t nil
                                         "-convert" "txt" "-stdout" (expand-file-name file)))
                (let ((txt (string-trim-right (buffer-string))))
                  (and (not (string-blank-p txt)) txt))))))
        (when (executable-find "pandoc")
          (with-temp-buffer
            (let ((coding-system-for-read 'utf-8))
              (when (zerop (call-process "pandoc" nil t nil (expand-file-name file) "-t" "plain"))
                (let ((txt (string-trim-right (buffer-string))))
                  (and (not (string-blank-p txt)) txt)))))))))

(defun lispm-document-read-office (file number-fn &optional offset limit)
  "Read Office FILE from OFFSET (at most LIMIT) as numbered text via NUMBER-FN."
  (let ((header (format "[Document %s]" (file-name-nondirectory file)))
        (text (lispm-document-office-text file)))
    (if text
        (concat header "\n" (funcall number-fn text offset limit))
      (format "%s (cannot extract text from .%s; install `unzip' or `pandoc')"
              header (lispm-document-extension file)))))

(provide 'lispm-documents)
;;; lispm-documents.el ends here
