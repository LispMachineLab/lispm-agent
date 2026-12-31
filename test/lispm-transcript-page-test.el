;;; lispm-transcript-page-test.el --- Bounded paging tests -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later
(require 'ert)
(require 'cl-lib)
(require 'lispm-transcript-page)

(ert-deftest lispm-transcript-page-test-chronological-pages ()
  (with-temp-buffer
    (dotimes (i 1000) (insert (format "* User\nMessage %d\n" i)))
    (let* ((page (lispm-transcript-page (current-buffer) nil 4096 3))
           (entries (plist-get page :entries))
           (older (lispm-transcript-page (current-buffer)
                                        (plist-get page :older-before) 4096 3)))
      (should (= (length entries) 3))
      (should (< (plist-get (car entries) :start)
                 (plist-get (cadr entries) :start)))
      (should (= (plist-get (car (last (plist-get older :entries))) :end)
                 (plist-get (car entries) :start)))
      (should (lispm-transcript-page-current-p page))
      (goto-char (point-max)) (insert "new")
      (should-not (lispm-transcript-page-current-p page)))))

(ert-deftest lispm-transcript-page-test-large-output-budget ()
  (with-temp-buffer
    (insert "* Assistant\n** Tool: example\n" (make-string (* 2 1024 1024) ?x))
    (let ((calls 0) (original (symbol-function 're-search-backward)))
      (cl-letf (((symbol-function 'lispm-transcript-sections)
                 (lambda (&rest _) (ert-fail "Full section scan")))
                ((symbol-function 'lispm-transcript-parse)
                 (lambda (&rest _) (ert-fail "Request parser")))
                ((symbol-function 're-search-backward)
                 (lambda (regexp bound &rest args)
                   (setq calls (1+ calls))
                   (should (<= (- (point) bound) 4096))
                   (apply original regexp bound args))))
        (let ((page (lispm-transcript-page (current-buffer) nil 4096)))
          (should-not (plist-get page :entries))
          (should (= (- (plist-get page :end)
                        (plist-get page :older-before)) 4096))
          (should (= calls 1)))))))

(ert-deftest lispm-transcript-page-test-no-source-mutation-or-org ()
  (with-temp-buffer
    (insert "* User\nHello\n* Assistant\nReply\n")
    (goto-char 4)
    (narrow-to-region 2 8)
    (let ((pos (point)) (lo (point-min)) (hi (point-max))
          (tick (buffer-chars-modified-tick)))
      (lispm-transcript-page (current-buffer))
      (should (eq major-mode 'fundamental-mode))
      (should (= pos (point)))
      (should (= lo (point-min)))
      (should (= hi (point-max)))
      (should (= tick (buffer-chars-modified-tick))))))

(ert-deftest lispm-transcript-page-test-overlong-heading ()
  (with-temp-buffer
    (insert "* " (make-string 10000 ?x) "\nbody\n")
    (let ((page (lispm-transcript-page (current-buffer) nil 20000)))
      (let ((entry (car (plist-get page :entries))))
        (should (= (length (plist-get entry :title)) 256))
        (should-not (plist-get entry :body))))))

(ert-deftest lispm-transcript-page-test-dead-source-and-budgets ()
  (let ((source (generate-new-buffer " *page-test*")))
    (let ((page (lispm-transcript-page source)))
      (kill-buffer source)
      (should-not (lispm-transcript-page-current-p page))
      (should-error (lispm-transcript-page source))))
  (with-temp-buffer
    (should-error (lispm-transcript-page (current-buffer) nil 0))
    (should-error (lispm-transcript-page (current-buffer) 999))))

(ert-deftest lispm-transcript-page-test-tool-metadata-bounds-and-filter ()
  (with-temp-buffer
    (insert "* Assistant\n** Thinking: Private fixture\nSecret fixture\n"
            "** DONE read_file a.el\n*** Result\nPublic output\n"
            "** Thinking: More fixture\n*** Result\nNot a tool result\n"
            "** FAILED write_file b.el\n*** Error\nFailure\n")
    (let* ((page (lispm-transcript-page (current-buffer)))
           (entry (car (plist-get page :entries)))
           (data (lispm-transcript-tool-page page entry)))
      (should (= (length (plist-get data :tools)) 2))
      (should (= (length (plist-get (car (plist-get data :tools)) :results)) 1))
      (should-not (string-match-p "Private\\|Secret\\|Not a tool" (prin1-to-string data)))
      (should (= (length (plist-get (lispm-transcript-tool-page page entry nil 1) :tools)) 1))
      (should (plist-get (lispm-transcript-tool-page page entry 16) :truncated))
      (goto-char (point-max)) (insert "changed")
      (should-error (lispm-transcript-tool-page page entry) :type 'user-error))))

(ert-deftest lispm-transcript-page-test-tool-megabyte-payload ()
  (with-temp-buffer
    (insert "* Assistant\n** DONE run_program\n*** Result\n"
            (make-string (* 2 1024 1024) ?x))
    (let* ((page (lispm-transcript-page (current-buffer) nil (* 3 1024 1024)))
           (entry (car (plist-get page :entries)))
           (original (symbol-function 're-search-forward)))
      (cl-letf (((symbol-function 'lispm-transcript-parse)
                 (lambda (&rest _) (ert-fail "Request parsing")))
                ((symbol-function 're-search-forward)
                 (lambda (regexp bound &rest args)
                   (should (<= (- bound (point)) 1024))
                   (apply original regexp bound args))))
        (let ((data (lispm-transcript-tool-page page entry 1024)))
          (should (= (length (plist-get data :tools)) 1))
          (should (plist-get data :truncated))
          (should (< (length (prin1-to-string data)) 512)))))))

(ert-deftest lispm-transcript-page-test-result-chunks-and-structural-stop ()
  (with-temp-buffer
    (insert "* Assistant\n** DONE run_program\n*** Result\n#+begin_example\n"
            (make-string 10000 ?x)
            "\n#+end_example\n** Thinking: hidden fixture\nPrivate fixture\n")
    (let* ((page (lispm-transcript-page (current-buffer)))
           (entry (car (plist-get page :entries)))
           (data (lispm-transcript-tool-page page entry))
           (result (car (plist-get (car (plist-get data :tools)) :results)))
           (cursor nil) (total 0) chunk)
      (while (progn
               (setq chunk (lispm-transcript-result-page result cursor 127))
               (should (<= (length (plist-get chunk :text)) 127))
               (should-not (string-match-p "Thinking\\|Private\\|end_example"
                                           (plist-get chunk :text)))
               (setq total (+ total (length (plist-get chunk :text)))
                     cursor (plist-get chunk :next))))
      (should (= total 10001))
      (goto-char (point-max)) (insert "edit")
      (should-error (lispm-transcript-result-page result) :type 'user-error))))

(provide 'lispm-transcript-page-test)
