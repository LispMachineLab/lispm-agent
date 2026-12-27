;;; lispm-turns-request.el --- Turn request construction and live streaming region  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Session tool-set freezing, request body and ambient context assembly,
;; and live streaming response region overlays in session buffers.

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'seq)
(require 'subr-x)
(require 'lispm-core)
(require 'lispm-agents)
(require 'lispm-transcript)
(require 'lispm-api)
(require 'lispm-tools)
(require 'lispm-session)

(defvar-local lispm--live nil
  "Live section bounds while streaming.")

(defvar-local lispm--live-kind nil
  "Kind of live section being streamed: `thinking' or `text'.")


(defun lispm-session-tools (agent)
  "Schemas of the tools AGENT's session offers the model.
Like the system prompt, they are frozen: taken when the session first
needs them and kept while it is open, so a tool defined or redefined
later, or a role redefined with other tools, does not change the
request prefix, which the prompt cache and the model's thinking are
bound to.  A new session, or a handover, takes the tools as they are
then.  Tools whose descriptions depend on the agent see it as
`lispm-current-agent'."
  (with-current-buffer (lispm-agent-buffer agent)
    (or lispm-session-agent-tools
        (setq lispm-session-agent-tools (let ((lispm-current-agent agent))
                             (mapcar #'lispm-tool-schema (lispm-agent-tools* agent)))))))

(defun lispm--extend-session-tools (agent)
  "Offer AGENT's session the tools it gained, after those it had.
Run from `lispm-tools-changed-functions' when an agent's tools grow in
the middle of a session, as when it finds deferred tools, loads a
skill or defines a tool itself.  The earlier tools keep their place;
the request prefix changes once."
  (when (lispm-agent-p agent)
    (let ((buffer (lispm-agent-buffer agent)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when lispm-session-agent-tools
            (let ((names (mapcar (lambda (schema) (alist-get 'name schema)) lispm-session-agent-tools)))
              (dolist (tool (lispm-agent-tools* agent))
                (unless (member (lispm-tool-name tool) names)
                  (setq lispm-session-agent-tools
                        (append lispm-session-agent-tools
                                (list (let ((lispm-current-agent agent))
                                        (lispm-tool-schema tool))))))))))))))

(add-hook 'lispm-tools-changed-functions #'lispm--extend-session-tools)

(defun lispm-turns-offers-tool-p (agent name)
  "Non-nil if AGENT's session offers the model the tool NAME."
  (seq-some (lambda (schema) (equal (alist-get 'name schema) name))
            (lispm-session-tools agent)))

(defun lispm--last-user-text-index (messages)
  "Return the index of the last user message in MESSAGES holding a text block."
  (let ((idx (1- (length messages)))
        (found nil))
    (while (and (>= idx 0) (not found))
      (let* ((m (nth idx messages))
             (content (and (equal (alist-get 'role m) "user")
                           (alist-get 'content m))))
        (if (and (vectorp content)
                 (seq-some (lambda (b) (equal (alist-get 'type b) "text")) content))
            (setq found idx)
          (setq idx (1- idx)))))
    found))

(defun lispm--request-context (agent &optional messages)
  "Return the live scenario context string for AGENT's current turn, or nil.
Captured once per turn from `lispm-request-context-functions' so every
request step within the same turn keeps an identical message prefix."
  (when lispm-request-context-functions
    (let ((turn (lispm-agent-turn agent))
          (buffer (lispm-agent-buffer agent)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (if (and (consp lispm-session-turn-context)
                   (eql (car lispm-session-turn-context) turn))
              (cddr lispm-session-turn-context)
            (let* ((parts (seq-remove
                           (lambda (s) (or (null s) (string-blank-p s)))
                           (mapcar (lambda (fn)
                                     (with-demoted-errors "LispM: request context: %S"
                                       (funcall fn agent)))
                                   lispm-request-context-functions)))
                   (text (and parts
                              (concat "[Current LispM scenario]\n"
                                      (string-join (mapcar #'string-trim parts) "\n"))))
                   (idx (and messages (lispm--last-user-text-index messages))))
              (setq lispm-session-turn-context (cons turn (cons idx text)))
              text)))))))

(defun lispm--attach-request-context (messages context &optional target-index)
  "Return MESSAGES with CONTEXT appended to the turn's user text message.
When TARGET-INDEX is a valid user text message index in MESSAGES, attach
CONTEXT there so mid-turn continuations preserve earlier steps' prefix;
otherwise attach to the last user text message.  Does not mutate MESSAGES."
  (if (or (null context) (string-empty-p context) (null messages))
      messages
    (let ((idx (if (and (integerp target-index)
                        (>= target-index 0)
                        (< target-index (length messages))
                        (let* ((m (nth target-index messages))
                               (c (and (equal (alist-get 'role m) "user")
                                       (alist-get 'content m))))
                          (and (vectorp c)
                               (seq-some (lambda (b) (equal (alist-get 'type b) "text")) c))))
                   target-index
                 (lispm--last-user-text-index messages))))
      (if (null idx)
          messages
        (cl-loop for m in messages
                 for i from 0
                 collect (if (= i idx)
                             (let ((content (alist-get 'content m)))
                               `((role . "user")
                                 (content . ,(vconcat content
                                                      (list `((type . "text")
                                                              (text . ,context)))))))
                           m))))))

(defun lispm-request-body (agent)
  "Request envelope for AGENT's next model call, a `lispm-api-envelope'.
Signal a `user-error' if the session cannot be sent as it is."
  (let ((parsed (with-current-buffer (lispm-agent-buffer agent) (lispm-transcript-parse))))
    (when (plist-get parsed :pending)
      (user-error "Tool calls still await a result: %s"
                  (string-join (plist-get parsed :pending) ", ")))
    (unless (or (equal (plist-get parsed :last-role) "user")
                ;; A paused response goes back as it is, for the model to resume.
                (and (lispm-agent-continuing agent)
                     (equal (plist-get parsed :last-role) "assistant")))
      (user-error "Nothing to send: write under a \"* User\" heading"))
    (let* ((raw-messages (plist-get parsed :messages))
           (context (lispm--request-context agent raw-messages))
           (target-idx (with-current-buffer (lispm-agent-buffer agent)
                         (and (consp lispm-session-turn-context)
                              (cadr lispm-session-turn-context))))
           (messages (lispm--attach-request-context raw-messages context target-idx)))
      (lispm-api-request (let ((backend (lispm-agent-backend* agent)))
                           (if-let* ((limit (lispm-agent-max-tokens agent)))
                               (plist-put (copy-sequence backend) :max-tokens limit)
                             backend))
                         (lispm-agent-model* agent)
                         (lispm-agent-effort* agent)
                         (plist-get parsed :system)
                         (lispm-session-tools agent)
                         messages))))

(defun lispm-turns-max-tokens (agent)
  "The output limit of AGENT's requests now."
  (or (lispm-agent-max-tokens agent)
      (plist-get (lispm-agent-backend* agent) :max-tokens)
      lispm-max-tokens))


(defmacro lispm--unsaved (&rest body)
  "Run BODY, which changes the current buffer, leaving it as modified as it was.
A response streaming into a session is shown, never saved: until it
is complete, the file holds what the request was made from, which is
what a session opened again after Emacs stopped takes up."
  (declare (indent 0) (debug t))
  (let ((modified (make-symbol "modified")))
    `(let ((,modified (buffer-modified-p))
           (create-lockfiles nil))
       (unwind-protect
           (progn ,@body)
         (restore-buffer-modified-p ,modified)))))

(defun lispm--live-begin (agent)
  "Open the region where AGENT's response streams in."
  (lispm-in-session agent
    (lispm--unsaved
      (lispm-session-newline)
      (let ((start (point-marker)))
        (insert (lispm-transcript-heading 'assistant))
        (setq lispm--live (cons start (copy-marker (point) t))
              lispm--live-kind nil)))))

(defun lispm--live-insert (agent kind text)
  "Show streamed content TEXT of KIND (text, thinking or tool) for AGENT."
  (lispm-in-session agent
    (when lispm--live
      (lispm--unsaved
        (goto-char (cdr lispm--live))
        (unless (eq kind lispm--live-kind)
          (lispm-session-newline)
          (setq lispm--live-kind kind))
        ;; Each piece says what it is, see `lispm-live-segments'.
        (pcase kind
          ('text (insert (propertize text 'lispm-live 'text)))
          ('thinking (insert (propertize text 'face 'shadow 'lispm-live 'thinking)))
          ('tool (insert (propertize (format "-> %s ...\n" text) 'face 'shadow
                                     'lispm-live (cons 'tool text))))))))
  (when (eq kind 'tool)
    (lispm-set-state agent 'requesting (format "writing a %s call" text)
                     (cons 'writing text)))
  (with-demoted-errors "LispM: %S"
    (run-hook-with-args 'lispm-response-delta-functions agent kind text)))

(defun lispm-live-region (buffer)
  "Where the response streaming into the session BUFFER is, or nil:
\(START . END), START where its heading starts."
  (let ((live (buffer-local-value 'lispm--live buffer)))
    (and live (cons (marker-position (car live))
                    (max (marker-position (car live)) (marker-position (cdr live)))))))

(defun lispm-live-segments (buffer)
  "What has streamed into the session BUFFER's response so far, in order.
Each is a plist: (:kind text :text TEXT), (:kind thinking :text TEXT) or
\(:kind tool :name NAME), a call being written."
  (when-let* ((region (lispm-live-region buffer)))
    (with-current-buffer buffer
      (save-excursion
        (save-restriction
          (widen)
          (let ((pos (progn (goto-char (car region)) (forward-line 1) (min (point) (cdr region))))
                (end (cdr region))
                segments)
            (while (< pos end)
              (let ((next (next-single-property-change pos 'lispm-live nil end))
                    (kind (get-text-property pos 'lispm-live)))
                (pcase kind
                  (`(tool . ,name) (push (list :kind 'tool :name name) segments))
                  ((pred symbolp)
                   (let ((text (string-trim (buffer-substring-no-properties pos next))))
                     (when (and kind (not (string-empty-p text)))
                       (push (list :kind kind :text text) segments)))))
                (setq pos next)))
            (nreverse segments)))))))

(defun lispm-turns-live-begin (agent)
  "Open the streamed live region in AGENT's session buffer."
  (lispm--live-begin agent))

(defun lispm-turns-live-insert (agent kind text)
  "Insert streamed TEXT of KIND (`text', `thinking', or `tool') for AGENT."
  (lispm--live-insert agent kind text))

(defun lispm-turns-live-delete (agent)
  "Remove AGENT's streamed region; the final message replaces it."
  (lispm-in-session agent
    (when lispm--live
      (lispm--unsaved
        (delete-region (car lispm--live) (max (car lispm--live) (cdr lispm--live))))
      (set-marker (car lispm--live) nil)
      (set-marker (cdr lispm--live) nil)
      (setq lispm--live nil))))

(provide 'lispm-turns-request)
;;; lispm-turns-request.el ends here
