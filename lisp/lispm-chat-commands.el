;;; lispm-chat-commands.el --- Slash commands and completion for LispM chat  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Slash command registry, command handlers (`/help', `/clear', `/fork',
;; `/model', `/sandbox', `/permissions', etc.), and completion-at-point
;; support for `lispm-chat-mode'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-i18n)
(require 'lispm-core)
(require 'lispm-transcript)
(require 'lispm-session-fork)
(require 'lispm-runtime)
(require 'lispm-memory)
(require 'lispm-inspect)
(require 'lispm-sandbox)
(require 'lispm-settings)
(require 'lispm-conditions)
(require 'lispm-util)
(require 'lispm-chat-items)
(require 'lispm-chat-approval)
(require 'lispm-chat-view)
(require 'lispm-ui-ask)

(defvar lispm-chat-open-function nil
  "Function `(AGENT)' returning or opening AGENT's chat buffer.")
(defvar lispm-transcript-reader-enabled)
(declare-function lispm-transcript-reader-buffer "lispm-transcript-reader" (agent))

(defun lispm-chat-in-input-p ()
  "Non-nil if point is in the text being written."
  (>= (point) lispm-chat-input-start))

(defun lispm-chat-slash-token (text)
  "Parse TEXT if it begins with a slash command token; return `(CMD . ARG)' or nil."
  (let ((case-fold-search nil))
    (when (string-match
           "\\`/\\([A-Za-z][A-Za-z0-9_-]*\\)\\(?:[ \t\n]+\\(\\(?:.\\|\n\\)*\\)\\|\\'\\)"
           text)
      (cons (downcase (match-string 1 text))
            (string-trim (or (match-string 2 text) ""))))))


;;;; Commands

(defconst lispm-chat-commands
  `(("help" lispm-chat-help ,(lispm-tr-noop "List commands and keys"))
    ("clear" lispm-chat-clear ,(lispm-tr-noop "Start a new conversation (this one stays on record)"))
    ("compact" lispm-chat-compact ,(lispm-tr-noop "Summarize the conversation and continue from the summary"))
    ("fork" lispm-chat-fork ,(lispm-tr-noop "Fork this conversation into a new session"))
    ("resume" lispm-chat-resume ,(lispm-tr-noop "Resume a recorded conversation here"))
    ("model" lispm-chat-model ,(lispm-tr-noop "Show the model, or switch with /model [BACKEND/]NAME or /model default"))
    ("effort" lispm-chat-effort ,(lispm-tr-noop "Show thinking effort, or switch with /effort LEVEL or /effort default"))
    ("sandbox" lispm-chat-sandbox ,(lispm-tr-noop "Choose the sandbox level; /sandbox edit, the Custom one's rules"))
    ("permissions" lispm-chat-permissions ,(lispm-tr-noop "Choose permission preset (read-only, auto, full-access), or /permissions status"))
    ("diff" lispm-chat-diff ,(lispm-tr-noop "Show what the agent changed in its last turn"))
    ("undo" lispm-chat-undo ,(lispm-tr-noop "Undo what the agent changed in its last turn"))
    ("memory" lispm-chat-memory ,(lispm-tr-noop "Open this project's memory"))
    ("cost" lispm-chat-cost ,(lispm-tr-noop "Show the tokens used"))
    ("agents" lispm-chat-agents ,(lispm-tr-noop "Show every agent"))
    ("inspect" lispm-chat-inspect ,(lispm-tr-noop "Inspect this agent, or /inspect NAME another"))
    ("attach" lispm-chat-attach-command ,(lispm-tr-noop "Attach a file to the next message; an image or a video the agent sees"))
    ("transcript" lispm-chat-transcript ,(lispm-tr-noop "Open the org transcript of this conversation"))
    ("exit" lispm-chat-exit ,(lispm-tr-noop "End this agent")))
  "The / commands: name, function of the agent and the argument, description.
The descriptions are English, translated where shown.")

(defconst lispm-chat--keys
  `(("RET" ,(lispm-tr-noop "send; on an object (a file, an agent...), act on it; on an item, show it in full"))
    ("S-RET, C-j" ,(lispm-tr-noop "new line"))
    ("TAB" ,(lispm-tr-noop "show the item at point in full; complete a / command"))
    ("C-n, C-p" ,(lispm-tr-noop "choose in the menu of / commands, or an answer to a prompt"))
    ("M-p, M-n" ,(lispm-tr-noop "previous and next messages sent"))
    ("C-c C-c" ,(lispm-tr-noop "interrupt the agent"))
    ("M-1…M-4" ,(lispm-tr-noop "answer a visible approval (3 denies, 4 allows directory writes when offered)"))
    ("C-c m" ,(lispm-tr-noop "Model"))
    ("C-c e" ,(lispm-tr-noop "Reasoning effort"))
    ("C-c M-w" ,(lispm-tr-noop "copy the code block at or before point without indentation"))
    ("C-c C-a" ,(lispm-tr-noop "attach a file: an image or a video the agent sees (pasting or dropping one attaches it too)"))
    ("C-c C-y" ,(lispm-tr-noop "review the call awaiting approval, in full, in the org transcript"))
    ("C-c C-f" ,(lispm-tr-noop "fork the conversation at the message at point, or the end"))
    ("C-c C-t" ,(lispm-tr-noop "the org transcript")))
  "The keys /help lists: (KEYS DESCRIPTION), the description English,
translated where shown.")

(defun lispm-chat-command (agent text)
  "Run the / command TEXT for AGENT."
  (let* ((slash (lispm-chat-slash-token text))
         (cmd (or (car slash) (downcase (car (split-string (substring text 1))))))
         (arg (if slash (cdr slash) (string-join (cdr (split-string (substring text 1))) " ")))
         (entry (assoc cmd lispm-chat-commands)))
    (unless entry
      (user-error "%s" (lispm-tr "No command /%s; /help lists commands" cmd)))
    (funcall (nth 1 entry) agent arg)))

(defun lispm-chat-help (_agent _argument)
  "Show the commands and keys of the chat."
  (with-help-window "*LispM help*"
    (princ (concat (lispm-tr "Commands") "\n\n"))
    (pcase-dolist (`(,name ,_ ,doc) lispm-chat-commands)
      (princ (format "  /%-11s %s\n" name (lispm-tr doc))))
    (princ (concat "\n" (lispm-tr "Keys") "\n\n"))
    (pcase-dolist (`(,keys ,doc) lispm-chat--keys)
      (princ (format "  %-11s %s\n" keys (lispm-tr doc))))))

(defun lispm-chat--replace (old new)
  "Show the chat of agent NEW where the chat of agent OLD is."
  (let ((windows (and (buffer-live-p (lispm-agent-view old))
                      (get-buffer-window-list (lispm-agent-view old) nil t)))
        (chat (funcall lispm-chat-open-function new)))
    (if windows
        (dolist (w windows) (lispm-switch-to-buffer-in-place chat w))
      (pop-to-buffer chat))
    chat))

(defun lispm-chat-clear (agent _argument)
  "Start a new conversation in place of AGENT's, which stays on record.
Return the chat of the new conversation."
  (lispm-stop-at-condition agent)
  (when (lispm-agent-busy-p agent)
    (user-error "%s" (lispm-tr "%s is busy; C-c C-c interrupts it" (lispm-agent-name agent))))
  (if (lispm-agent-standing agent)
      (let ((old (lispm-agent-buffer agent)))
        (lispm-save-session agent)
        (lispm-session-buffer agent t)
        (when (buffer-live-p old)
          (with-current-buffer old (setq lispm-session-agent nil))
          (kill-buffer old))
        (let ((chat (funcall lispm-chat-open-function agent)))
          (lispm-chat-redraw chat)
          (unless (get-buffer-window chat t)
            (pop-to-buffer chat))
          chat))
    (let* ((fresh (lispm-start (lispm-agent-role agent) (lispm-agent-root agent)))
           (chat (lispm-chat--replace agent fresh)))
      (lispm-retire agent)
      chat)))

(defun lispm-chat-compact (agent _argument)
  "Hand AGENT's conversation over to a summary of it."
  (lispm-stop-at-condition agent)
  (lispm-compact agent))

(defun lispm-chat--resolve-fork-target (buffer token)
  "Resolve turn-number or commit/tree-prefix TOKEN to a position in BUFFER."
  (with-current-buffer buffer
    (save-excursion
      (save-restriction
        (widen)
        (let* ((org-p (derived-mode-p 'org-mode))
               (sections (lispm-transcript-sections))
               (turns (seq-filter (lambda (s) (eq (plist-get s :kind) 'assistant))
                                  sections)))
          (cond
           ((string-match-p "\\`[0-9]+\\'" token)
            (let* ((n (string-to-number token))
                   (sec (and (> n 0) (nth (1- n) turns))))
              (unless sec
                (user-error "Turn %d not found (%d assistant turns in session)"
                            n (length turns)))
              (plist-get sec :start)))
           ((string-match-p "\\`[0-9a-fA-F]\\{4,40\\}\\'" token)
            (let* ((prefix (downcase token))
                   (match (seq-find
                           (lambda (s)
                             (let* ((start (plist-get s :start))
                                    (commit (if org-p
                                                (org-entry-get start "COMMIT")
                                              (cdr (assoc "COMMIT" (lispm-transcript-properties
                                                                    (plist-get s :body)
                                                                    (plist-get s :end))))))
                                    (tree (if org-p
                                              (org-entry-get start "TREE")
                                            (cdr (assoc "TREE" (lispm-transcript-properties
                                                                (plist-get s :body)
                                                                (plist-get s :end)))))))
                               (or (and (stringp commit) (string-prefix-p prefix (downcase commit)))
                                   (and (stringp tree) (string-prefix-p prefix (downcase tree))))))
                           sections)))
              (unless match
                (user-error "No turn matching commit or tree prefix %s" token))
              (plist-get match :start)))
           (t
            (user-error "Unknown /fork argument: %s (use turn number, commit prefix, or isolated)"
                        token))))))))

(defun lispm-chat-fork (agent &optional argument)
  "Fork AGENT's conversation at the message at point, turn number, or end.
ARGUMENT may combine a 1-based turn number or commit/tree prefix with
\"isolated\" / \"--isolated\" (for example `/fork 1 isolated').  Opens the
forked session's chat in a window and returns the forked agent."
  (let* ((tokens (and (stringp argument) (split-string (string-trim argument) "[ \t]+" t)))
         (iso-words '("isolated" "--isolated" "isolate"))
         (isolate (or current-prefix-arg
                      (cl-some (lambda (tok) (member (downcase tok) iso-words)) tokens)))
         (target-tok (cl-find-if-not (lambda (tok) (member (downcase tok) iso-words)) tokens))
         (buffer (lispm-agent-buffer agent))
         (section-pos (cond
                       (target-tok
                        (lispm-chat--resolve-fork-target buffer target-tok))
                       ((eq lispm-chat-agent agent)
                        (or (get-text-property (point) 'lispm-section-pos)
                            (and (> (point) (point-min))
                                 (get-text-property (1- (point)) 'lispm-section-pos))))))
         (forked (with-current-buffer buffer
                   (lispm-session-fork-at-point (or section-pos (point-max)) isolate))))
    (pop-to-buffer (funcall lispm-chat-open-function forked))
    forked))

(defun lispm-chat-fork-command ()
  "Fork the current chat conversation at the message at point, or at the end.
With a prefix argument, isolate the fork in a hidden Merkle workspace."
  (interactive)
  (unless lispm-chat-agent
    (user-error "%s" (lispm-tr "Not in an agent session (or its agent is not defined)")))
  (lispm-chat-fork lispm-chat-agent))

(defun lispm-chat-resume (agent _argument)
  "Resume a recorded conversation where AGENT's chat is."
  (unless lispm-read-session-function
    (user-error "Session selection is not available"))
  (let* ((session (funcall lispm-read-session-function (lispm-tr "Resume: ")))
         (resumed (lispm-resume-file (plist-get session :file))))
    (unless (eq resumed agent)
      (lispm-chat--replace agent resumed))))

(declare-function lispm-setup-model "lispm-backend-form" ())

(defun lispm-chat--parse-model-argument (agent argument)
  "Resolve `/model' ARGUMENT for AGENT to `reset' or `(BACKEND . MODEL)'."
  (let ((arg (string-trim argument)))
    (if (member (downcase arg) '("default" "reset"))
        'reset
      (let* ((current-backend (lispm-backend-name agent))
             (choices (lispm-chat--configured-model-choices agent))
             (matching (seq-filter (lambda (c) (equal (plist-get c :model) arg)) choices))
             (on-current (and current-backend
                              (seq-find (lambda (c) (eq (plist-get c :backend) current-backend))
                                        matching))))
        (if on-current
            (cons (or (lispm-agent-backend agent) current-backend) arg)
          (let* ((sep (string-match "\\`\\([[:alnum:]_.-]+\\)[/:]\\(.*\\)\\'" arg))
                 (prefix (and sep (intern (match-string 1 arg))))
                 (rest (and sep (string-trim (match-string 2 arg)))))
            (if (and prefix (lispm-backend prefix))
                (cons prefix (unless (string-empty-p rest) rest))
              (let* ((unique-other (and (= (length matching) 1)
                                        (plist-get (car matching) :backend)))
                     (inferred (or unique-other
                                   (unless current-backend
                                     (or (plist-get (car matching) :backend)
                                         (car (car lispm-backends)))))))
                (cons (or unique-other (lispm-agent-backend agent) inferred) arg)))))))))

(defun lispm-chat-model (agent argument)
  "Show AGENT's model, or switch it for this session to ARGUMENT.
ARGUMENT may be a model name, `BACKEND/MODEL', `BACKEND:MODEL', or
`default'/`reset' to clear the session override."
  (let ((arg (string-trim argument)))
    (if (string-empty-p arg)
        (if (lispm-backend-name agent)
            (let ((msg (if (lispm-agent-session-model-p agent)
                           (lispm-tr "%s uses %s via %s (session)"
                                     (lispm-agent-name agent)
                                     (lispm-agent-model* agent)
                                     (lispm-backend-name agent))
                         (lispm-tr "%s uses %s via %s (default)"
                                   (lispm-agent-name agent)
                                   (lispm-agent-model* agent)
                                   (lispm-backend-name agent)))))
              (message "%s" msg)
              msg)
          (if (and (not noninteractive) (not (bound-and-true-p ert--running-tests)))
              (progn
                (require 'lispm-backend-form)
                (lispm-setup-model))
            (pcase-let ((`(,backend . ,model) (lispm-read-model agent)))
              (lispm-session-buffer agent)
              (lispm-use-model agent backend model)
              (run-hook-with-args 'lispm-model-change-functions agent)
              (message "%s" (lispm-tr "%s uses %s via %s" (lispm-agent-name agent)
                                      (lispm-agent-model* agent) (lispm-backend-name agent))))))
      (pcase (lispm-chat--parse-model-argument agent arg)
        ('reset
         (lispm-session-buffer agent)
         (lispm-clear-session-model agent)
         (let* ((b (lispm-backend-name agent))
                (m (and b (lispm-agent-model* agent)))
                (msg (lispm-tr "%s model reset to default (%s via %s)"
                               (lispm-agent-name agent)
                               (or m "?")
                               (or b "?"))))
           (message "%s" msg)
           msg))
        (`(,backend . ,model)
         (if (and (lispm-agent-session-model-p agent)
                  (eq backend (lispm-agent-backend agent))
                  (equal model (lispm-agent-model agent)))
             (let ((msg (lispm-tr "%s uses %s via %s (session)"
                                  (lispm-agent-name agent)
                                  (or (and (lispm-backend-name agent) (lispm-agent-model* agent)) "?")
                                  (or (lispm-backend-name agent) "?"))))
               (message "%s" msg)
               msg)
           (lispm-session-buffer agent)
           (lispm-use-model agent backend model)
           (run-hook-with-args 'lispm-model-change-functions agent)
           (let* ((b (lispm-backend-name agent))
                  (msg (lispm-tr "%s now uses %s via %s for this session"
                                 (lispm-agent-name agent)
                                 (or (and b (lispm-agent-model* agent)) "?")
                                 (or b "?"))))
             (message "%s" msg)
             msg)))))))

(defun lispm-chat--effort-support (agent)
  "Return `sent', `omitted', or `unknown' for AGENT's backend effort field."
  (let ((backend (lispm-backend (lispm-backend-name agent))))
    (cond
     ((null backend) 'unknown)
     ((lispm-api-supported-efforts backend (lispm-agent-model* agent)) 'sent)
     (t 'omitted))))

(defun lispm-chat--effort-status-note (support)
  "Translated note describing whether effort is sent for SUPPORT."
  (pcase support
    ('sent (lispm-tr "sent in requests; provider may not confirm effective effort"))
    ('omitted (lispm-tr "not sent; omitted from requests"))
    (_ (lispm-tr "no backend configured"))))

(defun lispm-chat--effort-detail (agent requested)
  "Return translated backend send-status detail for AGENT and REQUESTED effort."
  (let* ((backend-name (lispm-backend-name agent))
         (backend (and backend-name (lispm-backend backend-name)))
         (effective (and backend
                         (lispm-api-effective-effort backend requested (lispm-agent-model* agent))))
         (note (if (and effective (not (equal effective requested)))
                   (lispm-tr "sent as %s in requests; provider may not confirm effective effort"
                             effective)
                 (lispm-chat--effort-status-note (lispm-chat--effort-support agent)))))
    (if backend-name (format "%s: %s" backend-name note) note)))

(defun lispm-chat-effort (agent argument)
  "Show AGENT's requested reasoning effort, or set it for this session to ARGUMENT.
Validates ARGUMENT against `lispm-efforts' (or `default'/`reset' to
clear) and persists it in the session transcript, leaving role/character
defaults, other agents, and `lispm-effort' unchanged."
  (let ((arg (string-trim argument)))
    (cond
     ((string-empty-p arg)
      (let* ((requested (lispm-agent-effort* agent))
             (detail (lispm-chat--effort-detail agent requested))
             (msg (if (lispm-agent-session-effort agent)
                      (lispm-tr "%s effort: %s (session; %s)"
                                (lispm-agent-name agent) requested detail)
                    (lispm-tr "%s effort: %s (default; %s)"
                              (lispm-agent-name agent) requested detail))))
        (message "%s" msg)
        msg))
     ((member (downcase arg) '("default" "reset"))
      (lispm-session-buffer agent)
      (lispm-use-effort agent nil)
      (let* ((requested (lispm-agent-effort* agent))
             (detail (lispm-chat--effort-detail agent requested))
             (msg (lispm-tr "%s effort reset to default (%s; %s)"
                            (lispm-agent-name agent) requested detail)))
        (message "%s" msg)
        msg))
     (t
      (let ((level (downcase arg)))
        (unless (assoc level lispm-efforts)
          (user-error "%s"
                      (lispm-tr "Unknown effort %s (expected one of: %s)"
                                arg (mapconcat #'car lispm-efforts ", "))))
        (lispm-session-buffer agent)
        (lispm-use-effort agent level)
        (let* ((detail (lispm-chat--effort-detail agent level))
               (msg (lispm-tr "%s effort set to %s for this session (%s)"
                              (lispm-agent-name agent) level detail)))
          (message "%s" msg)
          msg))))))

(defun lispm-chat--current-agent (&optional agent)
  "Return AGENT or the agent of the current chat or session buffer."
  (or agent
      (and (boundp 'lispm-chat-agent) lispm-chat-agent)
      (and (boundp 'lispm-session-agent) lispm-session-agent)
      (user-error "%s" (lispm-tr "Not in an agent session (or its agent is not defined)"))))

(defun lispm-chat--configured-model-choices (&optional agent)
  "Return `lispm-model-choices' filtered to configured backends (plus AGENT's)."
  (let ((cur-b (and agent (lispm-backend-name agent))))
    (seq-filter (lambda (c)
                  (let ((b (plist-get c :backend)))
                    (or (eq b cur-b)
                        (lispm-backend-configured-p b))))
                (lispm-model-choices))))

(defun lispm-chat--model-choices-alist (agent)
  "Return `lispm-ui-choose' alist of `((BACKEND . MODEL) . LABEL)' for AGENT."
  (let* ((choices (lispm-chat--configured-model-choices agent))
         (entries (mapcar (lambda (c)
                            (let ((b (plist-get c :backend))
                                  (m (plist-get c :model)))
                              (cons (cons b m) (format "%s  (%s)" m b))))
                          choices))
         (cur-b (lispm-backend-name agent))
         (cur-m (and cur-b (lispm-agent-model* agent))))
    (when (and cur-b cur-m (not (assoc (cons cur-b cur-m) entries)))
      (setq entries (cons (cons (cons cur-b cur-m) (format "%s  (%s)" cur-m cur-b)) entries)))
    (append entries (list (cons 'reset (lispm-tr "Default (reset override)"))))))

(defun lispm-chat--effort-choices-alist (&optional agent)
  "Return `lispm-ui-choose' alist of `(LEVEL . LABEL)' supported by AGENT."
  (let* ((backend (and agent (lispm-backend (lispm-backend-name agent))))
         (model (and agent backend (lispm-agent-model* agent)))
         (supported (if backend
                        (lispm-api-supported-efforts backend model)
                      (mapcar #'car lispm-efforts))))
    (when supported
      (append (delq nil
                    (mapcar (pcase-lambda (`(,key . ,name))
                              (when (member key supported)
                                (cons key (format "%s (%s)" (lispm-tr name) key))))
                            lispm-efforts))
              (list (cons 'reset (lispm-tr "Default (reset override)")))))))

(defun lispm-chat--apply-session-model (agent backend model)
  "Apply BACKEND and MODEL to AGENT's session, emit hooks, and notify."
  (lispm-session-buffer agent)
  (lispm-use-model agent backend model)
  (run-hook-with-args 'lispm-model-change-functions agent)
  (message "%s" (lispm-tr "%s now uses %s via %s for this session"
                          (lispm-agent-name agent)
                          (lispm-agent-model* agent)
                          (lispm-backend-name agent))))

(defun lispm-session-set-model (&optional agent position)
  "Interactively choose the backend and model for AGENT's current session.
Uses `lispm-ui-choose' at POSITION when a graphical popup menu is
available, falling back to `completing-read'.  Works in both chat and
org session transcript buffers."
  (interactive)
  (let* ((agent (lispm-chat--current-agent agent))
         (current-backend (lispm-backend-name agent))
         (current-model (and current-backend (lispm-agent-model* agent))))
    (cond
     ((and (not current-backend) (not (lispm-chat--configured-model-choices agent)))
      (require 'lispm-backend-form)
      (lispm-setup-model))
     ((and (fboundp 'lispm-ui-popup-available-p) (lispm-ui-popup-available-p))
      (when-let* ((picked (lispm-ui-choose (lispm-chat--model-choices-alist agent)
                                           (and current-backend current-model
                                                (cons current-backend current-model))
                                           position
                                           (lispm-tr "Session model"))))
        (let ((val (car picked)))
          (if (eq val 'reset)
              (lispm-chat-model agent "default")
            (lispm-chat--apply-session-model agent (car val) (cdr val))))))
     (t
      (let* ((choices (lispm-chat--configured-model-choices agent))
             (entries (append
                       (mapcar (lambda (c)
                                 (let ((b (plist-get c :backend))
                                       (m (plist-get c :model)))
                                   (cons (format "%s/%s" b m) (cons b m))))
                               choices)
                       (list (cons "default" 'reset))))
             (default-label (and current-backend current-model
                                 (format "%s/%s" current-backend current-model)))
             (picked (completing-read
                      (format-prompt (lispm-tr "Session model") default-label)
                      (mapcar #'car entries) nil nil nil nil default-label)))
        (unless (string-empty-p (string-trim picked))
          (let ((match (assoc picked entries)))
            (cond
             ((eq (cdr match) 'reset)
              (lispm-chat-model agent "default"))
             ((consp (cdr match))
              (lispm-chat--apply-session-model agent (cadr match) (cddr match)))
             (t
              (lispm-chat-model agent picked))))))))))

(defun lispm-session-set-effort (&optional agent position)
  "Interactively choose the thinking effort level for AGENT's current session.
Uses `lispm-ui-choose' at POSITION when a graphical popup menu is
available, falling back to `completing-read'.  Works in both chat and
org session transcript buffers."
  (interactive)
  (let* ((agent (lispm-chat--current-agent agent))
         (backend-name (lispm-backend-name agent))
         (backend (and backend-name (lispm-backend backend-name)))
         (model (and backend (lispm-agent-model* agent)))
         (supported (and backend (lispm-api-supported-efforts backend model)))
         (current (or (and backend (lispm-api-effective-effort backend (lispm-agent-effort* agent) model))
                      (lispm-agent-effort* agent))))
    (if (and backend (not supported))
        (message "%s" (lispm-tr "%s (%s) does not send thinking effort in requests"
                                (lispm-agent-name agent) backend-name))
      (if (and (fboundp 'lispm-ui-popup-available-p) (lispm-ui-popup-available-p))
          (when-let* ((picked (lispm-ui-choose (lispm-chat--effort-choices-alist agent)
                                               current
                                               position
                                               (lispm-tr "Thinking effort"))))
            (lispm-chat-effort agent (if (eq (car picked) 'reset) "default" (car picked))))
        (let* ((candidates (append (or supported (mapcar #'car lispm-efforts)) '("default")))
               (picked (completing-read
                        (format-prompt (lispm-tr "Session thinking effort") current)
                        candidates nil t nil nil current)))
          (unless (string-empty-p (string-trim picked))
            (lispm-chat-effort agent picked)))))))

(defun lispm-session-control-button (label fn agent help &optional face)
  "Return a clickable control string LABEL invoking FN on AGENT with click event.
HELP is the tooltip string; FACE overrides the default button face."
  (let ((map (make-sparse-keymap)))
    (define-key map [down-mouse-1] #'ignore)
    (define-key map [mouse-1]
      (lambda (event)
        (interactive "e")
        (funcall fn agent event)))
    (propertize label
                'face (or face 'lispm-chat-control)
                'mouse-face 'highlight
                'pointer 'hand
                'help-echo help
                'keymap map)))

(defun lispm-session-model-control (agent &optional face width)
  "Return a clickable model selector for AGENT using FACE.
When WIDTH is given, fit the label and keep the full model in the tooltip."
  (let* ((backend (lispm-backend-name agent))
         (model (if backend (or (lispm-agent-model* agent) "?") (lispm-tr "Set up a model…")))
         (full (if backend (lispm-tr "%s via %s" model backend) model))
         (room (and width (max 1 (- width 4))))
         (label (if (and room (> (string-width full) room))
                    (lispm-oneline model room)
                  full)))
    (lispm-session-control-button
     (format " %s ▾ " label) #'lispm-session-set-model agent
     (concat full "  " (lispm-tr "Click to switch model for this session (C-c m)"))
     face)))

(defun lispm-session-effort-control (agent &optional face)
  "Return a clickable thinking effort selector string for AGENT using FACE.
Returns nil when AGENT's backend does not send thinking effort."
  (when-let* ((backend-name (lispm-backend-name agent))
              (backend (lispm-backend backend-name))
              (effective (lispm-api-effective-effort backend
                                                     (or (lispm-agent-effort* agent) "medium")
                                                     (lispm-agent-model* agent))))
    (lispm-session-control-button
     (format " %s: %s ▾ " (lispm-tr "effort") effective)
     #'lispm-session-set-effort agent
     (lispm-tr "Click to switch thinking effort for this session (C-c e)")
     face)))

(defun lispm-chat-session-controls (agent width)
  "Fit AGENT's model and supported effort controls into WIDTH columns."
  (let* ((effort (lispm-session-effort-control agent))
         (suffix (if (and effort (<= (+ 11 (string-width effort)) width))
                     (concat " " effort) "")))
    (concat (lispm-session-model-control agent nil (- width (string-width suffix)))
            suffix)))

(defun lispm-chat-sandbox (_agent argument)
  "Choose the sandbox level of shell commands and MCP servers, or set ARGUMENT.
ARGUMENT edit edits the rules of the level Custom instead."
  (cond ((string-empty-p argument) (lispm-sandbox-set-level (lispm-sandbox-read-level)))
        ((equal (downcase argument) "edit") (lispm-sandbox-customize))
        (t (lispm-sandbox-set-level (or (lispm-sandbox-level-named argument) (intern (downcase argument)))))))

(defun lispm-chat-permissions (_agent argument)
  "Choose a permission preset, apply ARGUMENT, or show current status."
  (let ((arg (string-trim argument)))
    (cond ((string-empty-p arg)
           (when-let* ((preset (lispm-read-permission-preset)))
             (lispm-set-permission-preset preset)))
          ((member (downcase arg) '("status" "show"))
           (message "%s" (lispm-permission-status)))
          (t
           (lispm-set-permission-preset
            (or (lispm-permission-preset-named arg) (intern (downcase arg))))))))

(defun lispm-chat-diff (agent _argument)
  "Show what AGENT changed in its last turn."
  (lispm-turn-diff agent))

(defun lispm-chat-undo (agent _argument)
  "Undo what AGENT changed in its last turn."
  (when (yes-or-no-p (lispm-tr "Undo the changes %s made in its last turn? "
                               (lispm-agent-name agent)))
    (lispm-revert-turn agent)))

(defun lispm-chat-memory (agent _argument)
  "Open the memory of AGENT's project."
  (pop-to-buffer (lispm-memory-buffer agent)))

(defun lispm-chat-cost (agent _argument)
  "Show the tokens AGENT used."
  (pcase-let ((`(,in ,out ,cached) (lispm-agent-usage agent)))
    (message "%s" (lispm-tr "%s: %d input, %d output, %d cached tokens (%s)"
                       (lispm-agent-name agent) in out cached (lispm-agent-model* agent)))))

(defun lispm-chat-agents (_agent _argument)
  "Show every agent."
  (unless lispm-open-dashboard-function
    (user-error "Dashboard is not available"))
  (funcall lispm-open-dashboard-function))

(defun lispm-chat-transcript (agent &optional _argument)
  "Show the org transcript of AGENT's conversation.
When called from a chat buffer with header tabs active, switch in-place
so Transcript behaves as a peer tab alongside Conversation and Office."
  (interactive (list lispm-chat-agent))
  (let ((buffer (if (bound-and-true-p lispm-transcript-reader-enabled)
                    (progn (require 'lispm-transcript-reader)
                           (lispm-transcript-reader-buffer agent))
                  (lispm-session-buffer agent))))
    (with-current-buffer buffer
      (when buffer-file-name
        (rename-buffer (file-name-nondirectory buffer-file-name) t))
      (when (and (not (derived-mode-p 'lispm-transcript-reader-mode))
                 (fboundp 'lispm-session-refresh-display))
        (lispm-session-refresh-display)))
    (if (and (derived-mode-p 'lispm-chat-mode)
             (bound-and-true-p lispm-office-enabled)
             (bound-and-true-p lispm-office-show-tabs))
        (lispm-switch-to-buffer-in-place buffer)
      (pop-to-buffer buffer))))

(defun lispm-chat-review ()
  "Show the call awaiting approval in the org transcript, and decide."
  (interactive)
  (let ((agent lispm-chat-agent)
        (id (lispm-chat-waiting)))
    (let ((lispm-transcript-reader-enabled nil))
      (lispm-chat-transcript agent))
    (lispm-review-call agent id)))

(defun lispm-chat-inspect (agent argument)
  "Inspect AGENT, or the agent ARGUMENT names."
  (lispm-inspect (if (string-empty-p argument) agent (lispm-get-agent argument))))

(defun lispm-chat-exit (agent _argument)
  "End AGENT."
  (lispm-retire agent))

(defun lispm-chat--attach-completion-table (root)
  "Return a completion table of project and filesystem paths under ROOT."
  (let ((proj-files
         (when-let* ((proj (let ((default-directory root)) (project-current))))
           (mapcar (lambda (f) (file-relative-name f root)) (project-files proj)))))
    (completion-table-in-turn
     proj-files
     (lambda (string pred action)
       (let ((default-directory root))
         (completion-file-name-table string pred action))))))

(defun lispm-chat-complete ()
  "Complete `/command', command arguments, or `@character'."
  (when (lispm-chat-in-input-p)
    (let ((name (save-excursion
                  (skip-chars-backward "[:alnum:]_-" lispm-chat-input-start)
                  (and (eq (char-before) ?@) (point))))
          (arg-info (save-excursion
                      (goto-char lispm-chat-input-start)
                      (let ((case-fold-search t))
                        (when (looking-at "/\\(model\\|effort\\|sandbox\\|permissions\\|attach\\)[ \t]+")
                          (cons (downcase (match-string-no-properties 1))
                                (match-end 0)))))))
      (cond
       ((save-excursion
          (goto-char lispm-chat-input-start)
          (let ((case-fold-search nil))
            (looking-at "/[A-Za-z]*\\'")))
        (list (1+ lispm-chat-input-start) (point-max)
              (mapcar #'car lispm-chat-commands)
              :exclusive 'no))
       ((and arg-info (>= (point) (cdr arg-info)))
        (pcase (car arg-info)
          ("model"
           (let* ((choices (lispm-chat--configured-model-choices
                            (and (boundp 'lispm-chat-agent) lispm-chat-agent)))
                  (multi-backend (> (length (delete-dups (mapcar (lambda (c) (plist-get c :backend))
                                                                 choices)))
                                    1)))
             (list (cdr arg-info) (point)
                   (delete-dups
                    (append (delq nil (mapcar (lambda (c) (plist-get c :model)) choices))
                            (when multi-backend
                              (mapcar (lambda (c)
                                        (format "%s/%s" (plist-get c :backend) (plist-get c :model)))
                                      choices))
                            '("default")))
                   :exclusive 'no)))
          ("effort"
           (list (cdr arg-info) (point)
                 (mapcar #'car lispm-efforts)
                 :exclusive 'no))
          ("sandbox"
           (list (cdr arg-info) (point)
                 '("none" "low" "middle" "high" "custom" "edit")
                 :exclusive 'no))
          ("permissions"
           (list (cdr arg-info) (point)
                 '("read-only" "auto" "full-access" "status")
                 :exclusive 'no))
          ("attach"
           (list (cdr arg-info) (point)
                 (lispm-chat--attach-completion-table (lispm-chat-root))
                 :exclusive 'no))))
       ((and name (lispm-characters))
        (list name (point) (mapcar #'lispm-character-title* (lispm-characters))
              :exclusive 'no))))))

(provide 'lispm-chat-commands)
;;; lispm-chat-commands.el ends here
