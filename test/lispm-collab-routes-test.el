;;; lispm-collab-routes-test.el --- Native recipient routes -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Code:

(require 'lispm-test-helpers)
(require 'lispm-collab-routes)

(ert-deftest lispm-collab-routes-caller-isolation-and-exact-recipients ()
  (lispm-test-env
    (let* ((caller (lispm-make-agent 'assistant project))
           (other (lispm-make-agent 'assistant project))
           (one (lispm-make-agent 'assistant project))
           (two (lispm-make-agent 'assistant project)))
      (lispm-collab-route-record caller "R1" one)
      (lispm-collab-route-record caller "R2" two)
      (lispm-collab-route-record other "R1" two)
      (with-temp-buffer
        (should (eq one (lispm-collab-route-target caller "R1")))
        (should (eq two (lispm-collab-route-target caller "R2")))
        (should (eq two (lispm-collab-route-target other "R1")))
        (should-error (lispm-collab-route-target other "R2")))
      (should-error (lispm-collab-route-record caller "R1" two))
      (should (eq one (lispm-collab-route-target caller "R1"))))))

(ert-deftest lispm-collab-routes-renamed-and-retired-name-reused ()
  (lispm-test-env
    (let* ((caller (lispm-make-agent 'assistant project))
           (target (lispm-make-agent 'assistant project))
           (name (lispm-agent-name target)))
      (lispm-collab-route-record caller "R1" target)
      (setf (lispm-agent-name target) 'renamed-recipient)
      (should (eq target (lispm-collab-route-target caller "R1")))
      (lispm-retire target)
      (let ((replacement (lispm-make-agent 'assistant project)))
        (setf (lispm-agent-name replacement) name)
        (cl-letf (((symbol-function 'lispm-resume-session)
                   (lambda (&rest _) (ert-fail "Route lookup must not resume"))))
          (should-error (lispm-collab-route-target caller "R1"))
          (should-error (lispm-collab-route-record caller "R2" target)))))))

(ert-deftest lispm-collab-routes-serialize-reload-from-header ()
  (lispm-test-env
    (let* ((lispm-save-sessions t)
           (caller (lispm-make-agent 'assistant project))
           (target (lispm-make-agent 'assistant project))
           (buffer (lispm-session-buffer caller))
           (file (buffer-file-name buffer)))
      (lispm-collab-route-record caller "request-\"quoted" target)
      (with-current-buffer buffer
        (should (equal (gethash "request-\"quoted"
                                (json-parse-string
                                 (cdr (assoc "collab_routes"
                                             (lispm-transcript-keywords)))))
                       (lispm-agent-id target))))
      ;; A fresh buffer and agent object have no in-memory route cache.
      (with-temp-buffer
        (insert-file-contents file)
        (let ((reloaded (lispm-agent--create :id (lispm-agent-id caller)
                                             :buffer (current-buffer))))
          (should (eq target (lispm-collab-route-target
                              reloaded "request-\"quoted"))))))))

(ert-deftest lispm-collab-routes-header-only-preserves-view-and-save-setting ()
  (lispm-test-env
    (let* ((lispm-save-sessions nil)
           (caller (lispm-make-agent 'assistant project))
           (target (lispm-make-agent 'assistant project))
           (buffer (lispm-session-buffer caller)))
      (with-current-buffer buffer
        (goto-char (point-max))
        (insert "* User\n#+lispm_collab_routes: {\"body\":\"not-a-route\"}\nbody\n")
        (let ((body-start (save-excursion
                            (goto-char (point-min))
                            (re-search-forward "^\\* User")
                            (line-beginning-position))))
          (narrow-to-region body-start (point-max))
          (goto-char (point-max))
          (let ((point-marker (point-marker))
                (start (copy-marker (point-min)))
                (end (copy-marker (point-max))))
            (lispm-collab-route-record caller "R1" target)
            (should (= (point) point-marker))
            (should (= (point-min) start))
            (should (= (point-max) end))
            (should (eq target (lispm-collab-route-target caller "R1")))
            (should-error (lispm-collab-route-target caller "body"))
            (should (= (point) point-marker))
            (should (buffer-narrowed-p))
            (should (= (point-min) start))
            (should (= (point-max) end))
            (should (buffer-modified-p))
            (with-temp-buffer
              (insert-file-contents (buffer-file-name buffer))
              (should-not (assoc "collab_routes" (lispm-transcript-keywords))))))))))

(ert-deftest lispm-collab-routes-send-request-queues-exact-target ()
  (lispm-test-env
    (let* ((caller (lispm-make-agent 'assistant project))
           (other (lispm-make-agent 'assistant project))
           (target (lispm-make-agent 'assistant (expand-file-name "recipient/" project)))
           (request "q01234567-89ab-cdef-0123-456789abcdef"))
      (make-directory (lispm-agent-root target) t)
      (lispm-session-buffer target)
      ;; Keep delivery queued, without an API request consuming the message.
      (setf (lispm-agent-state target) 'requesting
            (lispm-agent-state other) 'requesting)
      (lispm-collab-route-record caller request target)
      (with-temp-buffer
        (let ((receipt (lispm-collab-send caller request "follow-up")))
          (should (string-match-p (regexp-quote (lispm-agent-id target)) receipt))
          (should (string-match-p (regexp-quote (lispm-agent-root target)) receipt))
          (should (string-match-p "Not yet read" receipt))))
      (should (= 1 (length (lispm-agent-inbox target))))
      (should (equal "follow-up" (plist-get (car (lispm-agent-inbox target)) :text)))
      (should (equal (symbol-name (lispm-agent-name caller))
                     (plist-get (car (lispm-agent-inbox target)) :from)))
      (should-not (lispm-agent-inbox other)))))

(ert-deftest lispm-collab-routes-send-rejects-mismatch-and-unknown-before-delivery ()
  (lispm-test-env
    (let* ((caller (lispm-make-agent 'assistant project))
           (target (lispm-make-agent 'assistant project))
           (other (lispm-make-agent 'assistant project))
           (request "q01234567-89ab-cdef-0123-456789abcdef")
           (unknown "qffffffff-ffff-ffff-ffff-ffffffffffff"))
      (setf (lispm-agent-state target) 'requesting
            (lispm-agent-state other) 'requesting)
      (lispm-collab-route-record caller request target)
      (cl-letf (((symbol-function 'lispm-tell)
                 (lambda (&rest _) (ert-fail "Rejected route reached delivery"))))
        (should-error (lispm-collab-send caller (lispm-agent-name other)
                                               "wrong recipient" request))
        (should-error (lispm-collab-send caller unknown "unknown request")))
      (should-not (lispm-agent-inbox caller))
      (should-not (lispm-agent-inbox target))
      (should-not (lispm-agent-inbox other)))))

(ert-deftest lispm-collab-routes-uppercase-header-with-case-fold-disabled ()
  (lispm-test-env
    (let* ((caller (lispm-make-agent 'assistant project))
           (target (lispm-make-agent 'assistant project)))
      (with-current-buffer (lispm-session-buffer caller)
        (goto-char (point-min))
        (insert (format "#+LISPM_COLLAB_ROUTES: {\"old\":\"%s\"}\n"
                        (lispm-agent-id target)))
        (let ((case-fold-search nil))
          (lispm-collab-route-record caller "new" target)
          (should (eq target (lispm-collab-route-target caller "old")))
          (should (eq target (lispm-collab-route-target caller "new"))))
        (let ((case-fold-search t))
          (goto-char (point-min))
          (should (re-search-forward "^#\\+lispm_collab_routes:" nil t))
          (should-not (re-search-forward "^#\\+lispm_collab_routes:" nil t)))))))

(ert-deftest lispm-collab-routes-request-records-returned-id-for-follow-up ()
  (lispm-test-env
    (let* ((caller (lispm-make-agent 'assistant project))
           (other (lispm-make-agent 'assistant project))
           (target (lispm-make-agent 'assistant project)))
      (lispm-session-buffer target)
      (setf (lispm-agent-state target) 'requesting)
      (let ((receipt (lispm-collab-request caller (lispm-agent-name target)
                                          "original request")))
        (should (string-match "Request \\(q[[:xdigit:]-]+\\) accepted" receipt))
        (let ((request (match-string 1 receipt)))
          (should (eq target (lispm-collab-route-target caller request)))
          (should (string-match-p (regexp-quote (concat "to=" request)) receipt))
          (should (string-match-p (regexp-quote (lispm-agent-id target)) receipt))
          (should (equal request
                         (plist-get (car (lispm-agent-inbox target)) :request-id)))
          (lispm-collab-send caller request "follow-up to accepted request")
          (should (equal '("original request" "follow-up to accepted request")
                         (mapcar (lambda (entry) (plist-get entry :text))
                                 (lispm-agent-inbox target))))))
      (should-not (lispm-agent-inbox other)))))

(ert-deftest lispm-collab-routes-send-message-schema-optional-request-id ()
  (let* ((schema (alist-get 'input_schema
                            (lispm-tool-schema (lispm-get-tool "send_message"))))
         (property (alist-get 'request_id (alist-get 'properties schema))))
    (should (equal "string" (alist-get 'type property)))
    (should-not (member "request_id" (append (alist-get 'required schema) nil)))))

(ert-deftest lispm-collab-routes-empty-request-id-ignored ()
  "An empty string request_id is treated as absent, not as a route lookup."
  (lispm-test-env
    (let* ((caller (lispm-start 'assistant project))
           (other (lispm-start 'assistant project))
           (sent nil))
      (cl-letf (((symbol-function 'lispm-tell)
                 (lambda (agent text &rest props)
                   (push (list agent text props) sent))))
        (lispm-collab-send caller (lispm-agent-name other) "hello" "")
        (should (= (length sent) 1))
        (should (eq (caar sent) other))))))

(ert-deftest lispm-collab-routes-non-agent-caller-signals-clean-error ()
  "A non-agent caller using request-id routing gets a clear error, not a type crash."
  (lispm-test-env
    (let ((err (should-error
                (lispm-collab-send "external-peer" "q12345678-0000-0000-0000-000000000000" "hi"))))
      (should (eq (car err) 'error))
      (should (string-match-p "native agent caller" (cadr err))))))

(ert-deftest lispm-collab-routes-mismatch-does-not-spawn-character ()
  "A mismatched character name with request_id fails before spawning a character agent."
  (lispm-test-env
    (let* ((caller (lispm-start 'assistant project))
           (helper (lispm-start 'assistant project))
           (req "q12345678-1111-2222-3333-444444444444")
           (spawned nil))
      (lispm-collab-route-record caller req helper)
      (cl-letf (((symbol-function 'lispm-collab--character-agent)
                 (lambda (&rest _) (setq spawned t) nil)))
        (should-error (lispm-collab-send caller "Ada" "hi" req))
        (should-not spawned)))))

(provide 'lispm-collab-routes-test)
;;; lispm-collab-routes-test.el ends here
