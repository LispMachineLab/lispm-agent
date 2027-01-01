;;; lispm-chat-approval.el --- Chat approval and restart choices  -*- lexical-binding: t; -*-

;; Copyright (C) 2026, 2027 Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; The shown request owns the order, labels and actions of its choices.
;; A redraw may replace it, including by a nested request of the same
;; tool call.  No answer is selected until the user picks a row.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-i18n)
(require 'lispm-util)
(require 'lispm-core)
(require 'lispm-tool-core)
(require 'lispm-conditions)
(require 'lispm-approval)
(require 'lispm-runtime)
(require 'lispm-chat-items)
(require 'lispm-chat-history)

(defvar lispm-chat-redraw-choice-function nil
  "Function to redraw the chat after a change of selected prompt row.")

(defface lispm-chat-selected-answer
  '((((class mono)) :inverse-video t)
    (t :inherit highlight :weight bold))
  "Face of the explicitly selected answer, also indicated by an arrow."
  :group 'lispm-chat)

(defvar-local lispm-chat--choice nil
  "One-based number selected by the user in the shown prompt, or nil.")

(defvar-local lispm-chat--asked nil
  "Snapshot of the shown request, its options and a unique display token.")

(defvar-local lispm-chat--prompt-shown-at nil
  "Float timestamp when the current approval or condition prompt first appeared.")

(defvar-local lispm-chat--last-answer-key nil
  "Pair of the last answered request's token and the last key time.")

(defcustom lispm-chat-approval-grace-seconds 0.25
  "Seconds to pause bare answers on display and repeated keys between requests."
  :type 'number
  :group 'lispm-chat)

(defun lispm-chat--interactive-answer-p ()
  "Return non-nil for commands outside batch mode and keyboard macros."
  (and (not noninteractive) (not executing-kbd-macro) this-command))

(defun lispm-chat-prompt-in-grace-p ()
  "Return non-nil if a newly shown prompt is within its interactive grace window."
  (and (lispm-chat--interactive-answer-p)
       (numberp lispm-chat--prompt-shown-at)
       (> lispm-chat-approval-grace-seconds 0)
       (< (- (float-time) lispm-chat--prompt-shown-at)
          lispm-chat-approval-grace-seconds)))

(defun lispm-chat--check-answer-repeat (token)
  "Reject a key carried over from the previous request to TOKEN."
  (when-let* ((previous lispm-chat--last-answer-key)
              ((not (eq token (car previous))))
              (now (float-time))
              ((< (- now (cdr previous)) lispm-chat-approval-grace-seconds)))
    ;; Require a quiet interval so holding the key cannot outlast the guard.
    (setq lispm-chat--last-answer-key (cons (car previous) now))
    (user-error "%s" (lispm-tr "Prompt just appeared — press again to answer"))))

(defun lispm-chat-condition (&optional agent)
  "Return the condition the prompt asks about, AGENT's or a call's, if any."
  (let ((agent (or agent lispm-chat-agent)))
    (and agent (lispm-asked-condition agent))))

(defun lispm-chat-prompting-p ()
  "Return non-nil if the chat awaits approval or a restart."
  (and lispm-chat-agent (lispm-awaiting lispm-chat-agent)))

(defun lispm-chat--directory-option (agent id directory)
  "Describe AGENT's grant on DIRECTORY for ID and other waiting writes."
  (let ((others (cl-count-if
                 (lambda (other)
                   (and (not (equal other id))
                        (when-let* ((dir (lispm-call-directory-allowance agent other)))
                          (string-prefix-p directory dir))))
                 (lispm-waiting-calls agent))))
    (concat (lispm-tr "Yes, and allow writes under %s this session" directory)
            (when (> others 0)
              (concat " · " (lispm-tr-n "%d other write waiting here"
                                        "%d other writes waiting here" others))))))

(defun lispm-chat--approval-options (agent id name)
  "Return actions and labels for AGENT's call ID of the tool NAME."
  (let ((dir (lispm-call-directory-allowance agent id)))
    (append
     (list (cons 'lispm-chat-yes (lispm-tr "Yes"))
           (cons 'lispm-chat-yes-always
                 (pcase (lispm-call-allowance agent id)
                   (`(always . ,text) (lispm-tr text))
                   ('exact (lispm-tr (or (lispm-chat-tool-get name :exact)
                                         (lispm-tr-noop "Yes, and don't ask again for this exact call"))))
                   (_ (lispm-tr "Yes, and don't ask again for %s calls by this agent"
                                (lispm-chat-tool-name name)))))
           (cons 'lispm-chat-no (lispm-tr "No, and tell it what to do differently")))
     (when dir
       (list (cons 'lispm-chat-yes-directory (lispm-chat--directory-option agent id dir)))))))

(defun lispm-chat--pending-prompt ()
  "Snapshot the current request, retaining the identity of nested approvals."
  (let ((agent lispm-chat-agent)
        (condition (lispm-chat-condition)))
    (cond
     (condition
      (list :condition condition
            :options (mapcar (lambda (restart)
                               (cons restart (lispm-restart-description condition restart)))
                             (plist-get condition :restarts))))
     (agent
      (when-let* ((id (car (lispm-waiting-calls agent)))
                  (call (gethash id (lispm-agent-pending agent))))
        (list :id id :turn (lispm-agent-turn agent) :call call :asking (plist-get call :asking)
              :options (lispm-chat--approval-options agent id (plist-get (lispm-asked call) :name))))))))

(defun lispm-chat--same-prompt-p (shown current)
  "Return non-nil when SHOWN and CURRENT identify the same request and choices."
  (and (eq (plist-get shown :condition) (plist-get current :condition))
       (eq (plist-get shown :call) (plist-get current :call))
       (eq (plist-get shown :asking) (plist-get current :asking))
       (eql (plist-get shown :turn) (plist-get current :turn))
       (equal (plist-get shown :id) (plist-get current :id))
       (equal (plist-get shown :options) (plist-get current :options))))

(defun lispm-chat-prepare-prompt ()
  "Reset selection before rendering and return non-nil for a new request."
  (let ((current (lispm-chat--pending-prompt)))
    (unless (lispm-chat--same-prompt-p lispm-chat--asked current)
      (setq lispm-chat--choice nil
            lispm-chat--asked (and current (cl-list* :token (make-symbol "request") current))
            lispm-chat--prompt-shown-at (and current (float-time))))))

(defun lispm-chat-shown-condition ()
  "Return the condition in the displayed prompt, if any."
  (plist-get lispm-chat--asked :condition))

(defun lispm-chat-answer-count ()
  "Return the number of choices in the shown prompt."
  (length (plist-get lispm-chat--asked :options)))

(defun lispm-chat--answer-position (number)
  "Find the start of answer NUMBER belonging to the shown request."
  (when-let* ((token (plist-get lispm-chat--asked :token))
              (start (text-property-any (point-min) lispm-chat-input-start
                                        'lispm-chat-request token)))
    (text-property-any start lispm-chat-input-start 'lispm-chat-answer number)))

(defun lispm-chat-answer-visible-p (number)
  "Return non-nil if the selected window shows the entire answer NUMBER."
  (and (eq (window-buffer) (current-buffer))
       (when-let* ((pos (lispm-chat--answer-position number))
                   (end (text-property-any pos lispm-chat-input-start 'lispm-chat-answer-end number)))
         (and (pos-visible-in-window-p pos)
              (pos-visible-in-window-p end)))))

(defun lispm-chat-selected-answer-p ()
  "Return non-nil when point is on the selected, visible answer."
  (and lispm-chat--choice
       (< (point) lispm-chat-input-start)
       (eql lispm-chat--choice (get-text-property (point) 'lispm-chat-answer))
       (eq (plist-get lispm-chat--asked :token) (get-text-property (point) 'lispm-chat-request))
       (lispm-chat-answer-visible-p lispm-chat--choice)))

(defun lispm-chat--check-prompt (shown)
  "Refuse a stale SHOWN request, even if replaced while reading a reason."
  (unless (and shown (eq shown lispm-chat--asked)
               (lispm-chat--same-prompt-p shown (lispm-chat--pending-prompt)))
    (user-error "%s" (lispm-tr "Prompt changed — review it again"))))

(defun lispm-chat--check-answer (number)
  "Check that NUMBER still answers the visible request and return its call ID."
  (let ((shown lispm-chat--asked))
    (unless (and (<= 1 number (lispm-chat-answer-count))
                 (lispm-chat-answer-visible-p number))
      (user-error "%s" (lispm-tr "Select a visible answer first")))
    (lispm-chat--check-prompt shown)
    (plist-get shown :id)))

(defun lispm-chat-waiting ()
  "Return the ID of the call the displayed prompt asks about."
  (if-let* ((id (plist-get lispm-chat--asked :id)))
      (progn
        (lispm-chat--check-prompt lispm-chat--asked)
        id)
    (user-error "%s" (lispm-tr "Nothing awaits your approval"))))

(defun lispm-chat-restart (restart)
  "Choose RESTART for the condition in the displayed prompt."
  (let ((condition (lispm-chat-shown-condition)))
    (when-let* ((index (cl-position restart (plist-get condition :restarts))))
      (lispm-chat--check-answer (1+ index))
      (lispm-choose-restart-named lispm-chat-agent restart condition))))

(defun lispm-chat-yes ()
  "Approve once, or choose the displayed condition's first restart."
  (interactive)
  (if-let* ((condition (lispm-chat-shown-condition)))
      (lispm-chat-restart (car (plist-get condition :restarts)))
    (lispm-approve-for lispm-chat-agent (lispm-chat--check-answer 1))))

(defun lispm-chat-yes-always ()
  "Approve and remember the displayed call with its stated tool or exact scope."
  (interactive)
  (when-let* ((id (lispm-chat--check-answer 2)))
    (lispm-allow lispm-chat-agent id)))

(defun lispm-chat-yes-directory ()
  "Approve the call and allow writes under its directory this Emacs session."
  (interactive)
  (when-let* ((id (lispm-chat--check-answer 4)))
    (lispm-allow-directory lispm-chat-agent id)))

(defun lispm-chat-no ()
  "Deny the displayed call with an optional reason, or stop at the condition."
  (interactive)
  (if-let* ((condition (lispm-chat-shown-condition)))
      (lispm-chat-restart (lispm-stop-restart condition))
    (let ((id (lispm-chat--check-answer 3))
          (shown lispm-chat--asked)
          (reason (read-string (lispm-tr "What should it do instead? (optional) "))))
      (lispm-chat--check-prompt shown)
      (lispm-deny-for lispm-chat-agent reason id))))

(defun lispm-chat-answer (n)
  "Choose the displayed answer N, counting from 1, if offered."
  (when-let* ((action (car (nth (1- n) (plist-get lispm-chat--asked :options)))))
    (let ((from-end (and (>= (point) lispm-chat-input-start) (- (point-max) (point))))
          (token (and (lispm-chat--interactive-answer-p) (plist-get lispm-chat--asked :token)))
          (chat (current-buffer)))
      (when token (lispm-chat--check-answer-repeat token))
      (if (lispm-chat-shown-condition)
          (lispm-chat-restart action)
        (funcall action))
      (when (and token (buffer-live-p chat))
        (with-current-buffer chat
          (setq lispm-chat--last-answer-key (cons token (float-time)))))
      (when (eq chat (current-buffer))
        (goto-char (max lispm-chat-input-start (- (point-max) (or from-end 0)))))
      t)))

(defun lispm-chat-bare-answer (number)
  "Answer NUMBER only from a deliberately selected prompt row."
  (unless (lispm-chat-selected-answer-p)
    (user-error "%s" (lispm-tr "Select a visible answer first")))
  (if (lispm-chat-prompt-in-grace-p)
      (message "%s" (lispm-tr "Prompt just appeared — press again to answer"))
    (lispm-chat-answer number)))

(defun lispm-chat-choose ()
  "Give the explicitly selected answer to the prompt."
  (interactive)
  (lispm-chat-bare-answer lispm-chat--choice))

(defun lispm-chat--select-answer (number)
  "Mark NUMBER without answering, moving point to the displayed choice."
  (let ((shown lispm-chat--asked))
    (lispm-chat--check-prompt shown)
    (setq lispm-chat--choice number)
    (funcall lispm-chat-redraw-choice-function)
    (when-let* (((eq shown lispm-chat--asked))
                (pos (lispm-chat--answer-position number)))
      (goto-char pos))))

(defun lispm-chat-choice-next (&optional n)
  "Select the next answer in the prompt, or the Nth after."
  (interactive "p")
  (let* ((step (or n 1))
         (count (lispm-chat-answer-count))
         ;; Start at the nearest end when entering an unselected prompt.
         (base (or lispm-chat--choice (if (< step 0) 1 0))))
    (when (> count 0)
      (lispm-chat--select-answer (1+ (mod (+ (1- base) step) count))))))

(defun lispm-chat-choice-previous ()
  "Select the previous answer in the approval prompt."
  (interactive)
  (lispm-chat-choice-next -1))

(defun lispm-chat-click-answer (event)
  "Select the option clicked by EVENT without approving anything."
  (interactive "e")
  (let* ((start (event-start event))
         (pos (posn-point start)))
    (when-let* (((eq (posn-window start) (selected-window)))
                ((integerp pos))
                ((<= (point-min) pos (point-max)))
                ((< pos lispm-chat-input-start))
                ((eq (get-text-property pos 'lispm-chat-request) (plist-get lispm-chat--asked :token)))
                (number (get-text-property pos 'lispm-chat-answer)))
      (lispm-chat--select-answer number))))

(defvar-keymap lispm-chat-approval-map
  :doc "Keys on an approval or restart row."
  "<mouse-1>" #'lispm-chat-click-answer
  "y" (lambda () (interactive) (lispm-chat-bare-answer 1))
  "n" (lambda ()
        (interactive)
        (lispm-chat-bare-answer
         (if-let* ((condition (lispm-chat-shown-condition)))
             (1+ (cl-position (lispm-stop-restart condition) (plist-get condition :restarts)))
           3)))
  "RET" #'lispm-chat-choose
  "<up>" #'lispm-chat-choice-previous
  "<down>" #'lispm-chat-choice-next
  "C-p" #'lispm-chat-choice-previous
  "C-n" #'lispm-chat-choice-next)

(defun lispm-chat--options ()
  "Number the displayed choices and mark only an explicitly selected row."
  (cl-loop for (_ . label) in (plist-get lispm-chat--asked :options)
           for number from 1
           for chosen = (eql number lispm-chat--choice)
           for text = (propertize (format "%s %d. %s" (if chosen "❯" " ") number label)
                                  'face (and chosen 'lispm-chat-selected-answer)
                                  'lispm-chat-answer number
                                  'lispm-chat-request (plist-get lispm-chat--asked :token)
                                  'keymap lispm-chat-approval-map
                                  'mouse-face 'highlight
                                  'pointer 'hand)
           ;; A wrapped directory name may extend beyond the viewport.
           do (put-text-property (1- (length text)) (length text) 'lispm-chat-answer-end number text)
           collect text))

(defun lispm-chat--approval (_agent items)
  "Render the first call awaiting approval, or nil.
ITEMS are the session's items, where the call's preview is."
  (when-let* ((id (plist-get lispm-chat--asked :id))
              (call (plist-get lispm-chat--asked :call)))
    (let* ((asked (lispm-asked call))
           (name (plist-get asked :name))
           (input (and (consp (plist-get asked :input)) (plist-get asked :input)))
           (shown (lispm-chat-tool-name name))
           (path (or (alist-get 'path input) (alist-get 'buffer input)))
           (why (alist-get 'why input))
           (item (seq-find (lambda (i) (equal (plist-get i :key) id)) items))
           (preview (plist-get item :preview))
           (subject (if (eq (lispm-chat-tool-get name :subject) 'name) (alist-get 'name input) path))
           (body (pcase (lispm-chat-tool-get name :ask)
                   ('diff (lispm-chat-render-diff-lines (or preview (lispm-chat-input-diff input))))
                   ;; The definition, as the preview quotes it from its file.
                   ('preview (split-string (or preview "") "\n"))
                   ;; The file a skill would be, or a project's skill's code;
                   ;; a preview that failed says why.
                   ('skill (or (lispm-chat-render-diff-lines preview)
                               (and preview (split-string (string-trim preview) "\n"))))
                   ('command (split-string (or (alist-get 'command input) "") "\n"))
                   ('code (split-string (or (alist-get 'code input) "") "\n"))
                   (_ (split-string (lispm-json-pretty input) "\n"))))
           (title (concat (or (lispm-chat-tool-text name :title input preview subject)
                              (lispm-tr "Use %s" shown))
                          (if (and (plist-get call :asking) (not (lispm-chat-tool-get name :alone)))
                              (concat " · " (lispm-tr "in the program %s runs"
                                                      (lispm-chat-tool-name (plist-get call :name))))
                            "")))
           (question (or (lispm-chat-tool-text name :question input preview subject)
                         (lispm-tr "Do you want to proceed?")))
           ;; What saying yes leads to, beyond the call itself.
           (note (lispm-chat-tool-text name :note input preview subject)))
      (concat
       "\n"
       (lispm-chat-box
        (append (list (propertize title 'face 'bold) "")
                (mapcar (lambda (l) (concat "  " l)) (seq-take body 30))
                (and (> (length body) 30)
                     (list (propertize (concat "  " (lispm-tr-n "… +%d line" "… +%d lines" (- (length body) 30)))
                                       'face 'lispm-chat-dim)))
                ;; Why a check of this Emacs has it ask.
                (mapcan (lambda (reason)
                          (cons "" (mapcar (lambda (line)
                                             (propertize (concat "  " line) 'face 'lispm-chat-pending))
                                           (split-string (string-fill reason (- (lispm-chat-width) 8))
                                                         "\n"))))
                        (plist-get asked :reasons))
                (and (stringp why) (list "" (propertize (concat "  " why) 'face 'lispm-chat-dim)))
                (and note (list "" (propertize (concat "  " note) 'face 'lispm-chat-dim)))
                (list "" question)
                (lispm-chat--options)
                (list "" (propertize (lispm-tr "C-c C-y reviews the whole call in the transcript")
                                     'face 'lispm-chat-dim)))
        (lispm-chat-width) 'lispm-chat-pending)))))

(defun lispm-chat--condition-prompt ()
  "Render the current restart prompt, or nil."
  (when-let* ((condition (lispm-chat-shown-condition)))
    (let ((width (lispm-chat-width)))
      (concat
       "\n"
       (lispm-chat-box
        (append (list (propertize (lispm-tr (plist-get condition :title)) 'face 'bold) "")
                (mapcar (lambda (l) (concat "  " l))
                        (seq-take (split-string (string-fill (plist-get condition :message)
                                                             (- width 8))
                                                "\n")
                                  12))
                (list "" (lispm-tr "How do you want to go on?"))
                (lispm-chat--options))
        width 'lispm-chat-pending)))))

(defun lispm-chat-decision-prompt (agent items)
  "Render AGENT's approval or restart with previews from ITEMS, if any."
  (or (lispm-chat--approval agent items)
      (lispm-chat--condition-prompt)))

(provide 'lispm-chat-approval)
;;; lispm-chat-approval.el ends here
