;;; lispm-documents-test.el --- Tests for document classification, extraction, and media guards  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Regression and basis-law tests for `lispm-documents', `read_file' binary/PDF/Office
;; handling, image cache isolation, and external file actions.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm)

(defun lispm-documents-test--make-zip (zip-file entries)
  "Write ZIP-FILE containing alist ENTRIES of `(MEMBER-NAME . CONTENT)'."
  (let ((work (make-temp-file "lispm-zip-src-" t)))
    (unwind-protect
        (progn
          (pcase-dolist (`(,rel . ,body) entries)
            (let ((full (expand-file-name rel work))
                  (coding-system-for-write 'utf-8))
              (make-directory (file-name-directory full) t)
              (write-region body nil full nil 'silent)))
          (let ((default-directory work))
            (should (zerop (apply #'call-process "zip" nil nil nil
                                  "-q" (expand-file-name zip-file)
                                  (mapcar #'car entries))))))
      (delete-directory work t))))

(ert-deftest lispm-documents-test-kind-partition ()
  "Verify `lispm-document-kind' partitions image, video, pdf, office, binary, and text."
  (let* ((dir (make-temp-file "lispm-doc-kind-" t))
         (bin (expand-file-name "blob.dat" dir))
         (txt (expand-file-name "notes.txt" dir)))
    (unwind-protect
        (progn
          (with-temp-file bin
            (set-buffer-multibyte nil)
            (insert "ELF\0\x01\x02"))
          (with-temp-file txt
            (insert "hello\nworld\n"))
          (should (eq (lispm-document-kind "photo.png") 'image))
          (should (eq (lispm-document-kind "camera.HEIC") 'image))
          (should (eq (lispm-document-kind "scan.tiff") 'image))
          (should (eq (lispm-document-kind "clip.mp4") 'video))
          (should (eq (lispm-document-kind "paper.PDF") 'pdf))
          (should (eq (lispm-document-kind "spec.docx") 'office))
          (should (eq (lispm-document-kind "sheet.xlsx") 'office))
          (should (eq (lispm-document-kind "book.epub") 'office))
          (should (eq (lispm-document-kind bin) 'binary))
          (should (eq (lispm-document-kind txt) 'text))
          (should (lispm-document-text-file-p txt))
          (should-not (lispm-document-text-file-p bin))
          (should-not (lispm-document-text-file-p "paper.pdf")))
      (delete-directory dir t))))

(ert-deftest lispm-documents-test-binary-guard-and-spotlight ()
  "Verify `read_file' blocks NUL-byte binaries from leaking raw bytes and skips spotlight."
  (lispm-test-env
    (let* ((agent (lispm-defagent doc-reader "Reader." :root project))
           (bin (expand-file-name "compiled.wasm" project))
           (tool (lispm-get-tool "read_file"))
           (out nil))
      (with-temp-file bin
        (set-buffer-multibyte nil)
        (insert "\0asm\x01\0\0\0binary-payload"))
      (let ((lispm-current-agent agent))
        (lispm-tool-invoke tool '((path . "compiled.wasm"))
                           (lambda (text err &optional imgs)
                             (setq out (list text err imgs))))
        (should-not (nth 1 out))
        (should (string-match-p "\\`\\[binary file compiled\\.wasm," (car out)))
        (should-not (string-search "binary-payload" (car out)))
        (should-not (funcall (lispm-tool-spotlight tool) (car out) "compiled.wasm"))))))

(ert-deftest lispm-documents-test-office-docx-and-xlsx-read ()
  "Verify `read_file' extracts structured text from `.docx' and `.xlsx' archives."
  (skip-unless (and (executable-find "zip") (executable-find "unzip")))
  (lispm-test-env
    (let* ((agent (lispm-defagent office-reader "Reader." :root project))
           (docx (expand-file-name "memo.docx" project))
           (xlsx (expand-file-name "budget.xlsx" project))
           (tool (lispm-get-tool "read_file"))
           (res nil))
      (lispm-documents-test--make-zip
       docx
       '(("word/document.xml"
          . "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<w:document xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">
  <w:body>
    <w:p><w:r><w:t>First paragraph &amp; intro</w:t></w:r></w:p>
    <w:p><w:r><w:t>Second paragraph</w:t></w:r></w:p>
  </w:body>
</w:document>")))
      (lispm-documents-test--make-zip
       xlsx
       '(("xl/sharedStrings.xml"
          . "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<sst xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\">
  <si><t>Item</t></si>
  <si><t>Cost</t></si>
</sst>")
         ("xl/worksheets/sheet1.xml"
          . "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<worksheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\">
  <sheetData>
    <row r=\"1\"><c r=\"A1\" t=\"s\"><v>0</v></c><c r=\"B1\" t=\"s\"><v>1</v></c></row>
    <row r=\"2\"><c r=\"A2\" t=\"inlineStr\"><is><t>LispM</t></is></c><c r=\"B2\"><v>42</v></c></row>
  </sheetData>
</worksheet>")))
      (let ((lispm-current-agent agent))
        (lispm-tool-invoke tool '((path . "memo.docx"))
                           (lambda (text err &rest _) (setq res (cons text err))))
        (should-not (cdr res))
        (should (string-search "[Document memo.docx]" (car res)))
        (should (string-search "First paragraph & intro" (car res)))
        (should (string-search "Second paragraph" (car res)))
        (lispm-tool-invoke tool '((path . "budget.xlsx"))
                           (lambda (text err &rest _) (setq res (cons text err))))
        (should-not (cdr res))
        (should (string-search "--- Sheet 1 ---" (car res)))
        (should (string-search "Item\tCost" (car res)))
        (should (string-search "LispM\t42" (car res)))))))

(ert-deftest lispm-documents-test-pdf-read-and-transcript ()
  "Verify PDF text pagination, scanned-page image fallback, and transcript attachment."
  (lispm-test-env
    (let* ((agent (lispm-defagent pdf-reader "Reader." :root project))
           (pdf (expand-file-name "paper.pdf" project))
           (page-png (expand-file-name "page-1.png" project))
           (tool (lispm-get-tool "read_file"))
           (res nil))
      (with-temp-file pdf
        (set-buffer-multibyte nil)
        (insert "%PDF-1.4\n1 0 obj << /Type /Page >> endobj\n2 0 obj << /Type /Page >> endobj\n"))
      (with-temp-file page-png (insert "png"))
      ;; 1. Extracted text paginates by line offset/limit.
      (cl-letf (((symbol-function 'lispm-document-pdf-page-count) (lambda (_) 2))
                ((symbol-function 'lispm-document-pdf-text)
                 (lambda (_) (lispm-document-format-pdf-pages "Alpha\nBeta\fGamma\n"))))
        (let ((lispm-current-agent agent))
          (lispm-tool-invoke tool '((path . "paper.pdf") (offset . 1) (limit . 3))
                             (lambda (text err &optional imgs) (setq res (list text err imgs))))
          (should-not (nth 1 res))
          (should-not (nth 2 res))
          (should (string-search "[PDF paper.pdf, 2 pages]" (car res)))
          (should (string-search "--- Page 1 ---" (car res)))
          (should (string-search "continue with offset 4" (car res))))
        ;; Transcript attachment `[[file:paper.pdf]]' inlines extracted PDF text.
        (with-temp-buffer
          (setq default-directory (file-name-as-directory project))
          (insert "* User\nRead this\n[[file:paper.pdf]]\n")
          (let* ((msgs (plist-get (lispm-transcript-parse) :messages))
                 (blocks (append (alist-get 'content (car msgs)) nil)))
            (should (= (length blocks) 2))
            (should (string-search "Gamma" (alist-get 'text (nth 1 blocks)))))))
      ;; 2. Scanned PDF (nil text) falls back to rendered page images.
      (cl-letf (((symbol-function 'lispm-document-pdf-page-count) (lambda (_) 1))
                ((symbol-function 'lispm-document-pdf-text) (lambda (_) nil))
                ((symbol-function 'lispm-document-pdf-images) (lambda (&rest _) (list page-png))))
        (let ((lispm-current-agent agent)
              (lispm-context-images 5))
          (lispm-tool-invoke tool '((path . "paper.pdf"))
                             (lambda (text err &optional imgs) (setq res (list text err imgs))))
          (should-not (nth 1 res))
          (should (equal (nth 2 res) (list page-png)))
          (should (string-search "scanned/image PDF" (car res))))))))

(ert-deftest lispm-documents-test-image-cache-leaves-source-clean ()
  "Verify `lispm-image-as-png' and `lispm-document-prepare-image' write only to cache."
  (skip-unless (or (and (eq system-type 'darwin) (executable-find "sips"))
                   (executable-find "ffmpeg")))
  (lispm-test-env
    (let ((tiff (expand-file-name "sample.tiff" project))
          (sibling-png (expand-file-name "sample.png" project)))
      (if (executable-find "ffmpeg")
          (should (zerop (call-process "ffmpeg" nil nil nil "-v" "error" "-y"
                                       "-f" "lavfi" "-i" "color=c=blue:s=64x64:d=0.1"
                                       "-frames:v" "1" tiff)))
        ;; Create a tiny PBM and convert to TIFF via sips on macOS.
        (let ((pbm (expand-file-name "seed.pbm" project)))
          (with-temp-file pbm (insert "P1\n2 2\n1 0\n0 1\n"))
          (should (zerop (call-process "sips" nil nil nil "-s" "format" "tiff" pbm "--out" tiff)))))
      (let ((converted (lispm-image-as-png tiff))
            (prepared (lispm-document-prepare-image tiff)))
        (should (and converted (file-readable-p converted)))
        (should-not (file-exists-p sibling-png))
        (should (file-in-directory-p converted lispm-directory))
        (should (equal (cdr prepared) "image/png"))
        (should (file-in-directory-p (car prepared) lispm-directory))))))

(ert-deftest lispm-documents-test-inspect-act-external-file ()
  "Verify `lispm-act' with EXTERNAL opens a file via `lispm-open-with-system'."
  (let ((opened nil))
    (cl-letf (((symbol-function 'lispm-open-with-system)
               (lambda (f) (setq opened f))))
      (lispm-act '(file "/tmp/spec.pdf" 10) t)
      (should (equal opened "/tmp/spec.pdf")))))

(provide 'lispm-documents-test)
;;; lispm-documents-test.el ends here
