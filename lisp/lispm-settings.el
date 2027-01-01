;;; lispm-settings.el --- LispM's settings, for a window of settings  -*- lexical-binding: t; -*-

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

;; LispM's core settings as a window of settings shows and changes them:
;;
;;   Model        the backend and model agents use unless they name one,
;;                their effort, and how the backend stands;
;;   Permissions  what the default policy lets tools of each class do,
;;                and the project skills whose code is trusted;
;;   Memory       how large a conversation grows before it is summed up,
;;                whether memory is saved first, git's history, and the
;;                memory files themselves;
;;   Roles and skills  the role agents start with, and the directories
;;                of skills.
;;
;; The settings are the variables of `lispm-settings-variables', set as
;; Customize sets them.  Each function here takes effect at once and,
;; given SAVE, keeps the change for later starts; names and notes come
;; in the language spoken.  However a setting changes, here, in
;; Customize or with setq, `lispm-settings-change-hook' runs, so that a
;; window showing it can draw it again.  How a window looks is its own
;; business: nothing here draws one.
;;
;; Programs providing models, a gateway's, say, hook in here rather than
;; into a window: `lispm-model-choices-functions' offer models to choose
;; from, `lispm-backend-status-functions' tell how a backend stands, and
;; `lispm-backend-action-functions' offer what can be done about one,
;; such as setting it up or giving it a key.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'url-parse)
(require 'lispm-core)
(require 'lispm-policy)
(require 'lispm-sandbox)
(require 'lispm-tool-permissions)
(require 'lispm-roles)
(require 'lispm-runtime)
(require 'lispm-memory)
(require 'lispm-episodes)
(require 'lispm-skills)

(defvar lispm-mcp-servers nil)
(defvar lispm-mcp-autostart t)
(declare-function lispm-mcp-connection-status "lispm-mcp" (name))
(declare-function lispm-mcp-live-p "lispm-mcp" (server))
(declare-function lispm-mcp-start "lispm-mcp" (&optional server))
(declare-function lispm-mcp-stop "lispm-mcp" (&optional server))

(defvar lispm-settings-variables
  '(lispm-backends lispm-backend lispm-model lispm-effort
    lispm-default-policy lispm-auto-approve-all lispm-trusted-skills
    lispm-compact-threshold lispm-compact-idle lispm-compact-save-memory lispm-git
    lispm-memory-max-entries lispm-memory-max-tokens lispm-memory-model lispm-episodes
    lispm-default-role lispm-role-directories lispm-skill-directories
    lispm-mcp-servers lispm-mcp-autostart)
  "LispM's settings, as `lispm-settings-set' sets them and
`lispm-settings-change-hook' watches them.")

(defvar lispm-settings-change-hook nil
  "Normal hook run after a setting of `lispm-settings-variables' changed.
It runs once the change is made, by the functions here, in Customize or
with setq, and once for changes made together.")

(defvar lispm-settings--timer nil
  "Timer running `lispm-settings-change-hook' once a change is made.")

(defun lispm-settings--changed ()
  "Run `lispm-settings-change-hook', a change being made."
  (setq lispm-settings--timer nil)
  (run-hooks 'lispm-settings-change-hook))

(defun lispm-settings--schedule ()
  "Schedule `lispm-settings-change-hook' to run once changes are done."
  (unless lispm-settings--timer
    (setq lispm-settings--timer (run-at-time 0 nil #'lispm-settings--changed))))

(defun lispm-settings--watch (_symbol _value operation where)
  "Have `lispm-settings-change-hook' run once a setting changed.
OPERATION and WHERE are those of `add-variable-watcher'."
  (when (and (memq operation '(set makunbound)) (null where) (null lispm-settings--timer))
    (setq lispm-settings--timer (run-at-time 0 nil #'lispm-settings--changed))))

(dolist (variable lispm-settings-variables)
  (add-variable-watcher variable #'lispm-settings--watch))

(defun lispm-settings-register-variable (variable)
  "Register optional plugin VARIABLE in `lispm-settings-variables'.
Attaches the settings change watcher so Control Panel toggles persist it."
  (unless (memq variable lispm-settings-variables)
    (setq lispm-settings-variables
          (append lispm-settings-variables (list variable)))
    (add-variable-watcher variable #'lispm-settings--watch))
  variable)

(add-hook 'lispm-skills-change-hook #'lispm-settings--schedule)
(add-hook 'lispm-mcp-change-hook #'lispm-settings--schedule)

(defun lispm-settings-set (variable value &optional save)
  "Set VARIABLE, one of `lispm-settings-variables', to VALUE, as Customize
sets it; SAVE it for later starts too."
  (unless (memq variable lispm-settings-variables)
    (error "%s is none of LispM's settings" variable))
  (if save
      (let ((inhibit-message t)
            (save-silently t))
        (customize-save-variable variable value))
    (customize-set-variable variable value)))

;;;; Model

(defun lispm-settings--call (function &rest arguments)
  "Call FUNCTION, of another program's hook, with ARGUMENTS: an error of
its is shown as a message and answers nil, so that it breaks no window
of settings."
  (condition-case err
      (apply function arguments)
    (error (message "%s: %s" function (error-message-string err))
           nil)))

(defvar lispm-model-choices-functions nil
  "Functions offering models to choose from, besides the backends' own.
Each is called with no arguments and returns a list of plists:
  :backend  a key of `lispm-backends'
  :model    the model's name, as the backend takes it
  :label    optionally, what to call it instead
A program providing models adds one, a gateway listing those it serves.")

(defvar lispm-backend-status-functions nil
  "Functions telling how a backend stands, before LispM guesses.
Each is called with the backend's name and plist, both nil when there is
no backend, and returns nil, leaving it to the next, or a plist with
:state and :message, as `lispm-model-status' gives them.")

(defvar lispm-backend-action-functions nil
  "Functions offering what can be done about the backend agents use.
Each is called with the backend's name, nil when there is none, and
returns a list of actions (LABEL FUNCTION HELP): LABEL names the action
in the language spoken, FUNCTION, called with no arguments, does it, and
HELP, if given, says more.  A window of settings shows each as a button:
setting a provider up, giving it a key.")

(defconst lispm-efforts
  `(("low" . ,(lispm-tr-noop "Low" "effort"))
    ("medium" . ,(lispm-tr-noop "Medium" "effort"))
    ("high" . ,(lispm-tr-noop "High" "effort"))
    ("xhigh" . ,(lispm-tr-noop "Extra high" "effort"))
    ("max" . ,(lispm-tr-noop "Max" "effort")))
  "The effort levels, the least first, as `lispm-effort' takes them, each
with its name in English; see `lispm-effort-name'.")

(defun lispm-effort-name (effort)
  "EFFORT, a level of `lispm-efforts', named in the language spoken."
  (if-let* ((name (cdr (assoc effort lispm-efforts))))
      (lispm-tr name)
    effort))

(defun lispm-default-model ()
  "The model agents that name none use, nil when there is no backend."
  (or lispm-model (plist-get (alist-get (lispm-backend-name) lispm-backends) :model)))

(defun lispm-model-choices ()
  "The models offered to choose from, as plists (:backend NAME :model
MODEL [:label LABEL]): each backend's own model, those its :models
names, those of `lispm-model-choices-functions', and the one chosen."
  (let ((choices (mapcan (pcase-lambda (`(,name . ,backend))
                           (mapcar (lambda (model) (list :backend name :model model))
                                   (delete-dups (delq nil (cons (plist-get backend :model)
                                                                (copy-sequence (plist-get backend :models)))))))
                         lispm-backends)))
    (run-hook-wrapped 'lispm-model-choices-functions
                      (lambda (function)
                        (setq choices (append choices (lispm-settings--call function)))
                        nil))
    (when-let* ((name (lispm-backend-name))
                (model (lispm-default-model)))
      (setq choices (append choices (list (list :backend name :model model)))))
    (seq-uniq (seq-filter (lambda (choice) (assq (plist-get choice :backend) lispm-backends)) choices)
              (lambda (a b) (and (eq (plist-get a :backend) (plist-get b :backend))
                                 (equal (plist-get a :model) (plist-get b :model)))))))

(defun lispm-set-model (backend model &optional save)
  "Have agents that name no model use MODEL of BACKEND, and SAVE it.
BACKEND is a key of `lispm-backends', nil for the first whose key is at
hand (see `lispm-backend').  MODEL nil, or the backend's own, follows
the backend's own.  Running agents take it from their next
request on, unless their role names a model or they switched to one."
  (when (and backend (not (assq backend lispm-backends)))
    (user-error "%s" (lispm-tr "Unknown backend %s (see `lispm-backends')" backend)))
  (lispm-settings-set 'lispm-backend backend save)
  ;; The backend's own model, once chosen: with BACKEND nil, the one the
  ;; environment then picks.
  (let ((own (plist-get (alist-get (lispm-backend-name) lispm-backends) :model)))
    (lispm-settings-set 'lispm-model (unless (equal model own) model) save)))

(defun lispm-set-effort (effort &optional save)
  "Have agents that name no effort level use EFFORT, and SAVE it.
EFFORT is a level of `lispm-efforts'."
  (unless (assoc effort lispm-efforts)
    (user-error "%s" (lispm-tr "No effort level %s: it is one of %s"
                               effort (mapconcat #'car lispm-efforts ", "))))
  (lispm-settings-set 'lispm-effort effort save))

;;;; Backends

(defconst lispm-backend-apis
  '((anthropic . "Anthropic-compatible")
    (openai . "OpenAI-compatible")
    (openai-responses . "OpenAI Responses"))
  "The APIs a backend may speak, and what to call each.")

(defun lispm-backend-api-name (api)
  "API, a key of `lispm-backend-apis', named in the language spoken."
  (lispm-tr (or (cdr (assq api lispm-backend-apis)) (format "%s" api))))

(defun lispm-backend-secret-id (name)
  "The ID of backend NAME's key in the secret store.
The store keeps the key, never `lispm-backends' itself."
  (intern (format "lispm-backend-%s" name)))

(defun lispm-backend-get (name)
  "The plist of backend NAME, or nil; a copy, safe to change."
  (when-let* ((entry (assq name lispm-backends)))
    (copy-tree (cdr entry))))

(defun lispm-backend-check-name (name)
  "Signal an error unless NAME can name a backend."
  (unless (and (symbolp name) name
               (string-match-p "\\`[[:alnum:]][[:alnum:]_.-]*\\'" (symbol-name name)))
    (user-error "%s" (lispm-tr "A backend needs a name of letters, digits, `-', `_' or `.'")))
  name)

(defun lispm-backend--normalize (backend)
  "BACKEND, a plist, with its address and model trimmed for keeping."
  (let ((backend (copy-tree backend)))
    (when (stringp (plist-get backend :url))
      (plist-put backend :url
                 (string-remove-suffix "/" (string-trim (plist-get backend :url)))))
    (when (stringp (plist-get backend :model))
      (plist-put backend :model (string-trim (plist-get backend :model))))
    backend))

(defun lispm-backend--check (backend)
  "Signal an error unless BACKEND, a plist, is one LispM can ask."
  (let ((api (plist-get backend :api))
        (url (plist-get backend :url))
        (model (plist-get backend :model)))
    (unless (assq api lispm-backend-apis)
      (user-error "%s" (lispm-tr "Unknown API shape %s (see `lispm-backend-apis')" api)))
    (unless (and (stringp url)
                 (string-match-p "\\`https?://[^/[:space:]]+" url))
      (user-error "%s" (lispm-tr "A backend's address starts with http:// or https://")))
    (unless (and (stringp model) (not (string-empty-p model)))
      (user-error "%s" (lispm-tr "A backend needs a model")))
    backend))

(defun lispm-backend-add (name backend &optional save)
  "Add BACKEND, a plist, as NAME, a symbol; SAVE it for later starts.
Signal an error when NAME is taken, or BACKEND is not one LispM can ask."
  (lispm-backend-check-name name)
  (when (assq name lispm-backends)
    (user-error "%s" (lispm-tr "There is already a backend %s" name)))
  (setq backend (lispm-backend--normalize backend))
  (lispm-backend--check backend)
  (lispm-settings-set 'lispm-backends
                      (append (copy-tree lispm-backends) (list (cons name backend)))
                      save))

(defun lispm-backend-change (name backend &optional save)
  "Make BACKEND, a plist, the one NAME names; SAVE it for later starts."
  (lispm-backend-check-name name)
  (unless (assq name lispm-backends)
    (user-error "%s" (lispm-tr "There is no backend %s" name)))
  (setq backend (lispm-backend--normalize backend))
  (lispm-backend--check backend)
  (lispm-settings-set 'lispm-backends
                      (mapcar (lambda (entry)
                                (if (eq (car entry) name)
                                    (cons name backend)
                                  entry))
                              lispm-backends)
                      save))

(defun lispm-backend-remove (name &optional save)
  "Remove backend NAME; SAVE the rest for later starts.
Its key is removed from the secret store once no other backend uses it."
  (let ((entry (assq name lispm-backends)))
    (unless entry
      (user-error "%s" (lispm-tr "There is no backend %s" name)))
    (let ((key (plist-get (cdr entry) :key)))
      (when (and (consp key) (eq (car key) 'secret)
                 (not (seq-some (lambda (other)
                                  (and (not (eq (car other) name))
                                       (equal (plist-get (cdr other) :key) key)))
                                lispm-backends)))
        (ignore-errors (lispm-secret-delete (cdr key)))))
    (when (eq lispm-backend name)
      (lispm-settings-set 'lispm-backend nil save)
      (lispm-settings-set 'lispm-model nil save))
    (lispm-settings-set 'lispm-backends
                        (assq-delete-all name (copy-tree lispm-backends))
                        save)))

(defun lispm-settings--backend-status (name backend)
  "How the backend NAME, of plist BACKEND, stands as far as LispM can tell
without asking anyone for its key: a plist of :state and :message, see
`lispm-model-status'."
  (let* ((key (plist-get backend :key))
         (variable (lispm-key-variable backend))
         (value (and variable (getenv variable)))
         (host (or (nth 2 (assq key lispm-key-sources))
                   (ignore-errors (url-host (url-generic-parse-url (plist-get backend :url)))))))
    (pcase-let
        ((`(,state ,message)
          (cond
           ((null name)
            (list 'none
                  (if lispm-backends
                      (lispm-tr "No model chosen: choose a model or set an API key in LispM's settings.")
                    (lispm-tr "No backend: add one in LispM's settings (`lispm-backends')."))))
           ((null backend)
            (list 'unknown (lispm-tr "Unknown backend %s (see `lispm-backends')" name)))
           ((and value (not (string-empty-p value)))
            (list 'ready (lispm-tr "Ready; its key comes from %s." variable)))
           ((plist-get backend :key-env)
            (list 'no-key (lispm-tr "No key: set %s." variable)))
           ((null key) (list 'ready (lispm-tr "Ready; it needs no key.")))
           ((and (consp key) (eq (car key) 'secret))
            (if (condition-case nil
                    (lispm-secret-exists-p (cdr key))
                  (error nil))
                (list 'ready (lispm-tr "Ready; its key is stored encrypted."))
              (list 'no-key (lispm-tr "No key: set it in LispM's settings."))))
           ((stringp key) (list 'ready (lispm-tr "Ready; its key is set.")))
           ((or (assq key lispm-key-sources) (eq key 'auth-source))
            (list 'unchecked
                  (if variable
                      (lispm-tr "%s is not set: its key is looked up in auth-source, for %s, as an agent first asks."
                                variable host)
                    (lispm-tr "Its key is looked up in auth-source, for %s, as an agent first asks." host))))
           ((functionp key) (list 'unchecked (lispm-tr "Its key is looked up as an agent first asks.")))
           (t (list 'no-key (lispm-tr "Bad :key in backend: %S" key))))))
      (list :state state :message message))))

(defun lispm-backend-configured-p (name &optional backend)
  "Non-nil when BACKEND named NAME is configured and ready to use.
Queries `lispm-backend-status-functions' and falls back to
`lispm-settings--backend-status'; only `:state ready' counts."
  (when-let* ((backend (or backend (alist-get name lispm-backends))))
    (let ((status (or (run-hook-wrapped 'lispm-backend-status-functions
                                        (lambda (function)
                                          (lispm-settings--call function name backend)))
                      (lispm-settings--backend-status name backend))))
      (eq (plist-get status :state) 'ready))))

(defun lispm-model-status ()
  "How the model agents that name none use stands, as a plist:
  :backend  the backend's name, nil when there is none
  :model    the model, nil when there is no backend
  :effort   the effort level, see `lispm-efforts'
  :state    `ready' when its key is at hand or it needs none;
            `unchecked' when its key is looked up as a request is
            made, in auth-source or by a function; `no-key' when it has
            none; `none' when no backend is chosen and none has a key at
            hand; `unknown' when `lispm-backend' names none of
            `lispm-backends'; or a state of a program's own
  :message  the state, said in the language spoken
The first of `lispm-backend-status-functions' answering tells the
state.  Nothing here asks for a key: auth-source may want a passphrase."
  (let* ((name (lispm-backend-name))
         (backend (alist-get name lispm-backends))
         (status (or (run-hook-wrapped 'lispm-backend-status-functions
                                       (lambda (function)
                                         (lispm-settings--call function name backend)))
                     (lispm-settings--backend-status name backend))))
    (list :backend name :model (and backend (lispm-default-model)) :effort lispm-effort
          :state (plist-get status :state)
          :message (or (plist-get status :message) (format "%s" (plist-get status :state))))))

(defun lispm-backend-actions ()
  "What can be done about the backend agents use, as the functions of
`lispm-backend-action-functions' offer it: (LABEL FUNCTION HELP) each."
  (let ((name (lispm-backend-name))
        (actions nil))
    (run-hook-wrapped 'lispm-backend-action-functions
                      (lambda (function)
                        (setq actions (append actions (lispm-settings--call function name)))
                        nil))
    actions))

;;;; Permissions

(defconst lispm-permission-classes
  `((read . ,(lispm-tr-noop "Read files, buffers and Emacs's state"))
    (memory . ,(lispm-tr-noop "Keep their own memory and tasks"))
    (comm . ,(lispm-tr-noop "Talk to other agents"))
    (lisp . ,(lispm-tr-noop "Run Lisp programs of tool calls"))
    (write . ,(lispm-tr-noop "Change files and buffers"))
    (shell . ,(lispm-tr-noop "Run shell commands"))
    (exec . ,(lispm-tr-noop "Evaluate any Lisp in Emacs"))
    (mcp . ,(lispm-tr-noop "Use the tools of MCP servers"))
    (web . ,(lispm-tr-noop "Search the web and fetch pages")))
  "The classes of tools a policy gives an action, as `lispm-default-policy'
names them, each with what its tools do, in English; see
`lispm-permission-class-description'.")

(defconst lispm-permission-actions
  `((auto . ,(lispm-tr-noop "Allow" "permission"))
    (ask . ,(lispm-tr-noop "Ask" "permission"))
    (deny . ,(lispm-tr-noop "Deny" "permission")))
  "The actions a policy gives a class of tools, the most permissive
first, each named in English; see `lispm-permission-action-name'.")

(defun lispm-permission-class-description (class)
  "What the tools of CLASS, one of `lispm-permission-classes', do, in the
language spoken."
  (if-let* ((description (alist-get class lispm-permission-classes)))
      (lispm-tr description)
    (symbol-name class)))

(defun lispm-permission-action-name (action)
  "ACTION, one of `lispm-permission-actions', named in the language spoken."
  (if-let* ((name (alist-get action lispm-permission-actions)))
      (lispm-tr name)
    (symbol-name action)))

(defun lispm-default-permission (class)
  "The action the default policy gives tools of CLASS: `auto', `ask' or
`deny'.  See `lispm-default-policy'."
  (or (lispm-policy-lookup class lispm-default-policy) 'ask))

(defun lispm-set-default-permission (class action &optional save)
  "Have the default policy give tools of CLASS the ACTION, and SAVE it.
CLASS is one of `lispm-permission-classes', ACTION `auto', `ask' or
`deny'.  A role's policy still overrides it for the role's agents."
  (unless (assq class lispm-permission-classes)
    (user-error "%s" (lispm-tr "No permission class %s: it is one of %s"
                               class (mapconcat (lambda (entry) (symbol-name (car entry)))
                                                lispm-permission-classes ", "))))
  (unless (assq action lispm-permission-actions)
    (user-error "%s" (lispm-tr "No policy action %s: it is auto, ask or deny" action)))
  (lispm-settings-set 'lispm-default-policy
                      (if (assq class lispm-default-policy)
                          (mapcar (lambda (entry) (if (eq (car entry) class) (cons class action) entry))
                                  lispm-default-policy)
                        (append lispm-default-policy (list (cons class action))))
                      save))

(defun lispm-set-auto-approve-all (flag &optional save)
  "Set `lispm-auto-approve-all' to non-nil FLAG or nil, and SAVE it."
  (lispm-settings-set 'lispm-auto-approve-all (and flag t) save))

(defconst lispm-permission-presets
  `((read-only
     :name ,(lispm-tr-noop "Read Only" "permission preset")
     :description ,(lispm-tr-noop "read files freely; ask before editing, running commands, or network access")
     :policy ((read . auto) (memory . auto) (comm . auto) (lisp . auto)
              (write . ask) (shell . ask) (exec . ask) (mcp . ask) (web . ask))
     :auto-approve-all nil
     :aliases ("readonly" "ask"))
    (auto
     :name ,(lispm-tr-noop "Auto" "permission preset")
     :description ,(lispm-tr-noop "allow edits and commands inside root; ask outside root and for always-ask tools")
     :policy ((read . auto) (memory . auto) (comm . auto) (lisp . auto)
              (write . auto) (shell . auto) (exec . auto) (mcp . auto) (web . auto))
     :auto-approve-all nil
     :aliases ("default" "workspace-write"))
    (full-access
     :name ,(lispm-tr-noop "Full Access" "permission preset")
     :description ,(lispm-tr-noop "allow all tool calls without asking, including outside root and always-ask tools")
     :policy ((read . auto) (memory . auto) (comm . auto) (lisp . auto)
              (write . auto) (shell . auto) (exec . auto) (mcp . auto) (web . auto))
     :auto-approve-all t
     :aliases ("danger-full-access" "yolo" "full" "all")))
  "Permission presets offered by `/permissions' and `lispm-set-permission-preset'.
Each entry is `(PRESET . PLIST)' with keys `:name', `:description',
`:policy', `:auto-approve-all', and `:aliases'.")

(defun lispm-permission-preset-name (preset)
  "Return the localized display name for permission PRESET."
  (if-let* ((spec (cdr (assq preset lispm-permission-presets))))
      (lispm-tr (plist-get spec :name))
    (if preset (symbol-name preset) (lispm-tr-in "permission preset" "Custom"))))

(defun lispm-permission-preset-description (preset)
  "Return the localized description for permission PRESET."
  (if-let* ((spec (cdr (assq preset lispm-permission-presets))))
      (lispm-tr (plist-get spec :description))
    ""))

(defun lispm-permission-preset ()
  "Return the active preset symbol from `lispm-permission-presets', or nil."
  (car (seq-find
        (lambda (entry)
          (let ((spec (cdr entry)))
            (and (eq (not (null lispm-auto-approve-all))
                     (not (null (plist-get spec :auto-approve-all))))
                 (seq-every-p (lambda (pair)
                                (eq (lispm-default-permission (car pair)) (cdr pair)))
                              (plist-get spec :policy)))))
        lispm-permission-presets)))

(defun lispm-permission-preset-named (name)
  "Return the preset symbol matching NAME (case-insensitive), or nil."
  (let ((needle (downcase (string-trim name))))
    (car (seq-find
          (lambda (entry)
            (let* ((preset (car entry))
                   (spec (cdr entry))
                   (label (plist-get spec :name))
                   (english (if (consp label) (car label) label)))
              (member needle
                      (append (list (symbol-name preset)
                                    (downcase english)
                                    (downcase (lispm-permission-preset-name preset)))
                              (plist-get spec :aliases)))))
          lispm-permission-presets))))

(defun lispm-read-permission-preset (&optional prompt)
  "Read a permission preset in the minibuffer, with PROMPT."
  (let* ((completion-ignore-case t)
         (completion-extra-properties
          (list :annotation-function
                (lambda (name)
                  (concat "  " (lispm-permission-preset-description
                                (lispm-permission-preset-named name))))))
         (active (lispm-permission-preset))
         (default-name (lispm-permission-preset-name (or active 'auto)))
         (chosen (completing-read
                  (or prompt (lispm-tr "Permissions (now %s): "
                                       (lispm-permission-preset-name active)))
                  (mapcar (lambda (entry) (lispm-permission-preset-name (car entry)))
                          lispm-permission-presets)
                  nil t nil nil default-name)))
    (lispm-permission-preset-named chosen)))

;;;###autoload
(defun lispm-set-permission-preset (preset &optional save)
  "Apply permission PRESET from `lispm-permission-presets'.
With optional SAVE (or prefix argument interactively), persist the change."
  (interactive (list (lispm-read-permission-preset) current-prefix-arg))
  (let ((spec (cdr (assq preset lispm-permission-presets))))
    (unless spec
      (user-error "%s" (lispm-tr "No permission preset %s: it is one of %s"
                                 preset
                                 (mapconcat (lambda (e) (symbol-name (car e)))
                                            lispm-permission-presets ", "))))
    (lispm-settings-set 'lispm-default-policy (copy-tree (plist-get spec :policy)) save)
    (lispm-set-auto-approve-all (plist-get spec :auto-approve-all) save)
    (message "%s" (lispm-tr "Permissions: %s: %s"
                            (lispm-permission-preset-name preset)
                            (lispm-permission-preset-description preset)))
    preset))

(defun lispm-permission-status ()
  "Return a concise summary of current permissions and sandbox level."
  (let ((preset (lispm-permission-preset)))
    (lispm-tr "Permissions: %s (auto-approve-all: %s, sandbox: %s)"
              (lispm-permission-preset-name preset)
              (if lispm-auto-approve-all (lispm-tr "on") (lispm-tr "off"))
              (lispm-sandbox-level-name lispm-sandbox-level))))

(defun lispm-trusted-skill-files ()
  "The files of the projects' skills whose code is trusted, see
`lispm-trusted-skills'."
  (mapcar #'car lispm-trusted-skills))

(defun lispm-untrust-skill (file)
  "Trust the code of the project's skill in FILE no longer, for good: an
agent loading it asks again.  FILE may be gone already."
  (lispm-skills-trust file nil))

;;;; Memory

(defconst lispm-compact-sizes
  `((small 60000 ,(lispm-tr-noop "Small" "conversation size")
           ,(lispm-tr-noop "summed up past 60,000 tokens: quicker, cheaper turns"))
    (medium 120000 ,(lispm-tr-noop "Medium" "conversation size")
            ,(lispm-tr-noop "summed up past 120,000 tokens"))
    (large 240000 ,(lispm-tr-noop "Large" "conversation size")
           ,(lispm-tr-noop "summed up past 240,000 tokens, for models with long contexts"))
    (asked nil ,(lispm-tr-noop "Only when asked" "conversation size")
           ,(lispm-tr-noop "summed up with /compact")))
  "The sizes a conversation may grow to before it is summed up, as a
window of settings offers them: (SIZE TOKENS NAME NOTE), TOKENS the
value of `lispm-compact-threshold', NAME and NOTE in English; see
`lispm-compact-size-name' and `lispm-compact-size-note'.")

(defun lispm-compact-size ()
  "The size of `lispm-compact-sizes' `lispm-compact-threshold' is, or nil
when it is one of the user's own."
  (car (seq-find (lambda (size) (equal (nth 1 size) lispm-compact-threshold))
                 lispm-compact-sizes)))

(defun lispm-compact-size-name (size)
  "SIZE, one of `lispm-compact-sizes', named in the language spoken."
  (lispm-tr (nth 2 (assq size lispm-compact-sizes))))

(defun lispm-compact-size-note (size)
  "What SIZE, one of `lispm-compact-sizes', means, in the language spoken."
  (lispm-tr (nth 3 (assq size lispm-compact-sizes))))

(defun lispm-set-compact-size (size &optional save)
  "Have conversations summed up past SIZE, one of `lispm-compact-sizes',
and SAVE it.  See `lispm-compact-threshold'."
  (unless (assq size lispm-compact-sizes)
    (user-error "%s" (lispm-tr "No size %s: it is one of %s"
                               size (mapconcat (lambda (entry) (symbol-name (car entry)))
                                               lispm-compact-sizes ", "))))
  (lispm-settings-set 'lispm-compact-threshold (nth 1 (assq size lispm-compact-sizes)) save))

(defun lispm-set-compact-idle (on &optional save)
  "Have long conversations summed up at idle when ON, else only as a turn
starts, and SAVE it.  See `lispm-compact-idle'."
  (lispm-settings-set 'lispm-compact-idle
                      (and on (if (numberp lispm-compact-idle)
                                  lispm-compact-idle
                                lispm-default-compact-idle))
                      save))

(defconst lispm-memory-sizes
  `((small 100 15000 ,(lispm-tr-noop "Small" "memory size")
           ,(lispm-tr-noop "consolidated past 100 entries or 15,000 tokens: shorter prompts"))
    (medium 200 30000 ,(lispm-tr-noop "Medium" "memory size")
            ,(lispm-tr-noop "consolidated past 200 entries or 30,000 tokens"))
    (large 400 60000 ,(lispm-tr-noop "Large" "memory size")
           ,(lispm-tr-noop "consolidated past 400 entries or 60,000 tokens: more remembered"))
    (unlimited nil nil ,(lispm-tr-noop "No limit" "memory size")
               ,(lispm-tr-noop "never consolidated; prompts list every title")))
  "The sizes a memory may grow to before it consolidates itself, as a
window of settings offers them: (SIZE ENTRIES TOKENS NAME NOTE), ENTRIES
and TOKENS the values of `lispm-memory-max-entries' and
`lispm-memory-max-tokens', NAME and NOTE in English; see
`lispm-memory-size-name' and `lispm-memory-size-note'.")

(defun lispm-memory-size ()
  "The size of `lispm-memory-sizes' the memory's budget is, or nil when it
is one of the user's own."
  (car (seq-find (lambda (size) (and (equal (nth 1 size) lispm-memory-max-entries)
                                     (equal (nth 2 size) lispm-memory-max-tokens)))
                 lispm-memory-sizes)))

(defun lispm-memory-size-name (size)
  "SIZE, one of `lispm-memory-sizes', named in the language spoken."
  (lispm-tr (nth 3 (assq size lispm-memory-sizes))))

(defun lispm-memory-size-note (size)
  "What SIZE, one of `lispm-memory-sizes', means, in the language spoken."
  (lispm-tr (nth 4 (assq size lispm-memory-sizes))))

(defun lispm-set-memory-size (size &optional save)
  "Have memories consolidated past SIZE, one of `lispm-memory-sizes', and
SAVE it.  See `lispm-memory-max-entries'."
  (unless (assq size lispm-memory-sizes)
    (user-error "%s" (lispm-tr "No size %s: it is one of %s"
                               size (mapconcat (lambda (entry) (symbol-name (car entry)))
                                               lispm-memory-sizes ", "))))
  (let ((entry (assq size lispm-memory-sizes)))
    (lispm-settings-set 'lispm-memory-max-entries (nth 1 entry) save)
    (lispm-settings-set 'lispm-memory-max-tokens (nth 2 entry) save)))

(defun lispm-memory-model-choices ()
  "The models offered to consolidate memory with, as strings: those of
`lispm-model-choices' on the backend agents use, which is the one they
consolidate on."
  (let ((backend (lispm-backend-name)))
    (delete-dups (delq nil (mapcar (lambda (choice)
                                     (and (eq (plist-get choice :backend) backend)
                                          (plist-get choice :model)))
                                   (lispm-model-choices))))))

(defun lispm-set-memory-model (model &optional save)
  "Have memory consolidated and episodes rolled up with MODEL, on the
backend agents use, and SAVE it; nil is each agent's own model.  See
`lispm-memory-model'."
  (lispm-settings-set 'lispm-memory-model
                      (and model (not (string-blank-p model)) (string-trim model))
                      save))

(defun lispm-settings--title (file)
  "The title of the org FILE, or its name in `lispm-directory'."
  (let ((line (lispm-first-line file)))
    (if (and line (string-match "\\`#\\+title:[ \t]*\\(.+\\)" line))
        (match-string 1 line)
      (file-relative-name file lispm-directory))))

(defun lispm-memory-files ()
  "The memory files and task lists there are under `lispm-directory', as
\(TITLE . FILE), the one changed last first: projects' memory and tasks,
roles' memory, and the system's memory and tasks."
  (let ((files (mapcan (lambda (pattern) (file-expand-wildcards (expand-file-name pattern lispm-directory)))
                       '("projects/*/memory.org" "projects/*/tasks.org" "roles/*/memory.org"
                         "system/memory.org" "system/tasks.org"))))
    (mapcar (lambda (file) (cons (lispm-settings--title file) file))
            (sort files (lambda (a b)
                          (time-less-p (file-attribute-modification-time (file-attributes b))
                                       (file-attribute-modification-time (file-attributes a))))))))

(defun lispm-read-memory-file (&optional prompt)
  "Read one of `lispm-memory-files' by its title, with PROMPT; return its file."
  (let ((files (or (lispm-memory-files)
                   (user-error "%s" (lispm-tr "No memory yet: agents write it as they learn")))))
    (cdr (assoc (completing-read (or prompt (lispm-tr "Memory: ")) files nil t) files))))

;;;###autoload
(defun lispm-open-memory (file)
  "Open FILE, one of LispM's memory files or task lists.
Interactively, it is chosen by its title, the one changed last first."
  (interactive (list (lispm-read-memory-file)))
  (pop-to-buffer (find-file-noselect file)))

;;;; Roles and skills

(defun lispm-default-role-choices ()
  "The roles agents may start with by default: every role but `system',
which only LispM itself has (see `lispm-system-agent')."
  (seq-remove (lambda (role) (eq (lispm-role-name role) 'system)) (lispm-roles)))

(defun lispm-set-default-role (role &optional save)
  "Have agents started without choosing a role be of ROLE, and SAVE it."
  (lispm-settings-set 'lispm-default-role (lispm-role-name (lispm-get-role role)) save))

(defun lispm-skill-directory-builtin-p (directory)
  "Non-nil when DIRECTORY holds LispM's own skills."
  (lispm-skills-same-file-p (file-name-as-directory directory)
                             (file-name-as-directory lispm-skills-builtin)))

(defun lispm-skill-directory-count (directory)
  "How many skills DIRECTORY holds, without reading them."
  (if (file-directory-p directory)
      (+ (length (directory-files directory nil "\\`[^.].*\\.org\\'"))
         (seq-count (lambda (dir)
                      (or (file-exists-p (expand-file-name "SKILL.org" dir))
                          (file-exists-p (expand-file-name "SKILL.md" dir))))
                    (seq-filter #'file-directory-p (directory-files directory t "\\`[^.]"))))
    0))

(defun lispm-add-skill-directory (directory &optional save)
  "Add DIRECTORY to `lispm-skill-directories', last, so that its skills
replace those of the same name in the others; SAVE it."
  (let ((directory (file-name-as-directory (abbreviate-file-name (expand-file-name directory)))))
    (when (seq-find (lambda (other) (lispm-skills-same-file-p (file-name-as-directory other) directory))
                    lispm-skill-directories)
      (user-error "%s" (lispm-tr "%s is already a directory of skills" directory)))
    (lispm-settings-set 'lispm-skill-directories (append lispm-skill-directories (list directory)) save)))

(defun lispm-remove-skill-directory (directory &optional save)
  "Take DIRECTORY out of `lispm-skill-directories', and SAVE it.
Its skills are left where they are."
  (lispm-settings-set 'lispm-skill-directories
                      (seq-remove (lambda (other)
                                    (lispm-skills-same-file-p (file-name-as-directory other)
                                                               (file-name-as-directory directory)))
                                  lispm-skill-directories)
                      save))

(defun lispm-skill-kind (skill)
  "Where SKILL, an entry of `lispm-skills', comes from: `builtin' for one
of LispM's own, `project' for a project's, `user' for one in
`lispm-write-skill-directory', `source' for one a program brings through
`lispm-skill-sources', else `directory'."
  (let ((file (plist-get skill :file)))
    (cond ((plist-get skill :project) 'project)
          ((and file (file-in-directory-p file lispm-skills-builtin)) 'builtin)
          ((and file (file-in-directory-p file (lispm-skills-write-directory))) 'user)
          ((plist-get skill :origin) 'source)
          (t 'directory))))

(defun lispm-skill-tools (skill)
  "The tools SKILL, an entry of `lispm-skills', defines:
\(NAME PERMISSION SUMMARY)s."
  (plist-get (lispm-skills-index skill) :tools))

(defun lispm-skill-has-code-p (skill)
  "Non-nil when SKILL, an entry of `lispm-skills', has code to evaluate."
  (when-let* ((file (plist-get skill :file))
              ((not (lispm-skills-md-p file)))
              ((file-readable-p file)))
    (and (lispm-skills-blocks (lispm-skills-file-text file)) t)))

;;;; MCP servers

(defun lispm-settings-mcp-get (name)
  "The plist of MCP server NAME, or nil; a copy, safe to change."
  (when-let* ((entry (assoc name lispm-mcp-servers)))
    (copy-tree (cdr entry))))

(defun lispm-settings-mcp-status (name)
  "How MCP server NAME stands: a plist (:state STATE :tools COUNT :tool-names).
STATE is `running', `starting', `failed' or `stopped'."
  (if (fboundp 'lispm-mcp-connection-status)
      (lispm-mcp-connection-status name)
    '(:state stopped :tools 0 :tool-names nil)))

(defun lispm-settings-mcp--check-name (name)
  "Signal an error unless NAME, a string, can name an MCP server."
  (let ((name (and (stringp name) (string-trim name))))
    (unless (and name (string-match-p "\\`[[:alnum:]][[:alnum:]_.-]*\\'" name))
      (user-error "An MCP server needs a name of letters, digits, `-', `_' or `.'"))
    name))

(defun lispm-settings-mcp--normalize (config)
  "CONFIG, a plist for an MCP server, trimmed for keeping."
  (let ((config (copy-tree config)))
    (dolist (key '(:command :url :description :token))
      (when (stringp (plist-get config key))
        (let ((trimmed (string-trim (plist-get config key))))
          (if (string-empty-p trimmed)
              (cl-remf config key)
            (plist-put config key trimmed)))))
    config))

(defun lispm-settings-mcp--check (config)
  "Signal an error unless CONFIG, a plist, describes an MCP server."
  (let ((command (plist-get config :command))
        (url (plist-get config :url)))
    (cond (url
           (unless (and (stringp url)
                        (string-match-p "\\`https?://[^/[:space:]]+" url))
             (user-error "An MCP server's address starts with http:// or https://")))
          ((or (not (stringp command)) (string-empty-p command))
           (user-error "An MCP server needs a command or an HTTP address")))
    config))

(defun lispm-settings-mcp-add (name config &optional save)
  "Add MCP server NAME with CONFIG, a plist, to `lispm-mcp-servers'; SAVE it."
  (setq name (lispm-settings-mcp--check-name name))
  (when (assoc name lispm-mcp-servers)
    (user-error "There is already an MCP server %s" name))
  (setq config (lispm-settings-mcp--check (lispm-settings-mcp--normalize config)))
  (lispm-settings-set 'lispm-mcp-servers
                      (append (copy-tree lispm-mcp-servers) (list (cons name config)))
                      save))

(defun lispm-settings-mcp-change (name config &optional save)
  "Make CONFIG, a plist, the one MCP server NAME has; SAVE it.
If NAME is running, restart it with its new configuration."
  (setq name (lispm-settings-mcp--check-name name))
  (unless (assoc name lispm-mcp-servers)
    (user-error "There is no MCP server %s" name))
  (setq config (lispm-settings-mcp--check (lispm-settings-mcp--normalize config)))
  (let ((was-live (and (fboundp 'lispm-mcp-live-p) (lispm-mcp-live-p name))))
    (when (and was-live (fboundp 'lispm-mcp-stop))
      (lispm-mcp-stop name))
    (lispm-settings-set 'lispm-mcp-servers
                        (mapcar (lambda (entry)
                                  (if (equal (car entry) name)
                                      (cons name config)
                                    entry))
                                lispm-mcp-servers)
                        save)
    (when (and was-live (fboundp 'lispm-mcp-start))
      (lispm-mcp-start name))))

(defun lispm-settings-mcp-remove (name &optional save)
  "Stop MCP server NAME and remove it from `lispm-mcp-servers'; SAVE the rest."
  (unless (assoc name lispm-mcp-servers)
    (user-error "There is no MCP server %s" name))
  (when (fboundp 'lispm-mcp-stop)
    (lispm-mcp-stop name))
  (lispm-settings-set 'lispm-mcp-servers
                      (seq-remove (lambda (entry) (equal (car entry) name))
                                  (copy-tree lispm-mcp-servers))
                      save))

(provide 'lispm-settings)
;;; lispm-settings.el ends here
