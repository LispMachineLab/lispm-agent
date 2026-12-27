;;; lispm-characters-test.el --- Tests for characters and character forms  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for characters and character forms.

;;; Code:

(require 'lispm-test-helpers)

;;;; Characters

(defun lispm-test--png (file)
  "Write a one-pixel PNG to FILE; return FILE."
  (let ((coding-system-for-write 'binary))
    (with-temp-file file
      (set-buffer-multibyte nil)
      (insert (base64-decode-string
               "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg=="))))
  file)

(ert-deftest lispm-test-character-file ()
  (lispm-test-env
    (let* ((changes nil)
           (lispm-character-change-functions
            (list (lambda (name change) (push (cons name change) changes))))
           (picture (lispm-test--png (expand-file-name "ada.png" project)))
           (ada (lispm-create-character
                 "Ada" :description "Reviews changes with care." :soul "Plain-spoken.\nLikes small diffs."
                 :avatar picture :role 'assistant
                 :endpoint '(:api openai :url "http://127.0.0.1:11434/v1" :key-env "LOCAL_KEY")
                 :model "qwen3"))
           (file (expand-file-name "characters/ada/character.org" lispm-directory)))
      (should (eq (lispm-get-character "@ada") ada))
      (should (eq (lispm-get-character "ADA") ada))
      (should (equal changes '((ada . defined))))
      (should (file-exists-p file))
      (should (equal (lispm-character-file ada) file))
      ;; The picture is copied in, named after what it holds.
      (should (string-match-p "/characters/ada/avatar-[[:xdigit:]]\\{8\\}\\.png\\'" (lispm-character-avatar ada)))
      (should (file-exists-p (lispm-character-avatar ada)))
      ;; What the file says is what was saved.
      (let ((read (lispm-characters--read file)))
        (should (equal (plist-get read :title) "Ada"))
        (should (equal (plist-get read :soul) "Plain-spoken.\nLikes small diffs."))
        (should (equal (plist-get read :endpoint)
                       '(:api openai :url "http://127.0.0.1:11434/v1" :key-env "LOCAL_KEY")))
        (should (eq (plist-get read :role) 'assistant)))
      ;; Changing one thing keeps the others.
      (lispm-save-character 'ada :model "qwen3.5")
      (should (equal (lispm-character-model ada) "qwen3.5"))
      (should (equal (lispm-character-soul ada) "Plain-spoken.\nLikes small diffs."))
      (should (lispm-character-avatar ada))
      ;; Made again by name, it is refused; so is a role's name.
      (should-error (lispm-create-character "Ada") :type 'user-error)
      (should-error (lispm-create-character "Assistant") :type 'user-error)
      ;; A key never goes into the file.
      (should-error (lispm-create-character "Bob" :endpoint '(:api openai :url "http://x" :key "sk-1"))
                    :type 'user-error)
      (should-not (lispm-get-character "bob" t))
      (should-not (file-exists-p (expand-file-name "characters/bob/character.org" lispm-directory)))
      ;; Saved by hand, the file is read again.
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-max))
        (insert "Fond of λ.\n")
        (save-buffer))
      (should (string-match-p "Fond of λ" (lispm-character-soul ada)))
      ;; Loaded again, characters whose files are gone are removed.
      (let ((lispm--characters nil))
        (should (equal (lispm-load-characters) '(ada)))
        (should (lispm-get-character "Ada" t)))
      (setq changes nil)
      (lispm-delete-character ada)
      (should-not (lispm-get-character "ada" t))
      (should-not (file-exists-p (expand-file-name "characters/ada/" lispm-directory)))
      (should (equal changes '((ada . removed)))))))

(ert-deftest lispm-test-character-chat ()
  "M-x lispm-character talks to a character; the chat completes @names."
  (lispm-test-env
    (lispm-create-character "Ada")
    (let ((default-directory project))
      (with-current-buffer (lispm-character "Ada")
        (should (eq major-mode 'lispm-chat-mode))
        (should (eq lispm-chat-agent (lispm-character-agent "Ada")))
        (lispm-chat-set-input "tell @A")
        (goto-char (point-max))
        (pcase-let ((`(,beg ,end ,table . ,_) (lispm-chat-complete)))
          (should (equal (buffer-substring-no-properties beg end) "A"))
          (should (equal (all-completions "A" table) '("Ada"))))
        (lispm-chat-set-input "/cl")
        (goto-char (point-max))
        (should (member "clear" (nth 2 (lispm-chat-complete))))))
    (let ((default-directory project))
      (with-current-buffer (lispm-character "Ada" t)
        (should (eq (lispm-agent-name lispm-chat-agent) 'ada@project))))))

(ert-deftest lispm-test-character-chat-says-who ()
  "A character's chat opens with who it is and where the conversation is,
not with LispM's welcome; its replies are marked as its."
  (lispm-test-env
    (lispm-create-character "Ada" :description "Reviews changes with care.")
    (setq lispm-test--scripts `((Ada ,(lispm-test--msg "end_turn" (lispm-test--text "Hello.")))))
    (let* ((home (lispm-character-agent "Ada"))
           (here (lispm-character-agent "Ada" project))
           (text (lambda (agent)
                   (let ((chat (lispm-chat agent)))
                     (lispm-chat-redraw chat)
                     (with-current-buffer chat (buffer-substring-no-properties (point-min) (point-max)))))))
      (let ((shown (funcall text home)))
        (should (string-prefix-p "Ada\nReviews changes with care.\nAt home · " shown))
        (should-not (string-match-p "Welcome to" shown)))
      (should (string-match-p (concat "^In " (regexp-quote (abbreviate-file-name (file-name-as-directory project))))
                              (funcall text here)))
      (lispm-tell home "Hi")
      (should (lispm-test--wait (lispm-test--idle-p home)))
      ;; Where no picture is shown, a reply is marked as any agent's.
      (should (string-match-p "^⏺ Hello\\.$" (funcall text home))))))

(defun lispm-test--form-press (key &optional nth)
  "Press the NTH (default first) widget of the field KEY, as Return would."
  (let ((widgets (seq-filter (lambda (widget) (eq (widget-get widget :lispm-form-key) key))
                             (lispm-test--form-buttons))))
    (widget-apply-action (nth (or nth 0) widgets))))

(defun lispm-test--form-buttons ()
  "The buttons of the form in this buffer, in order."
  (let (buttons)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when-let* ((widget (widget-at (point))))
          (unless (memq widget buttons) (push widget buttons)))
        (forward-char 1)))
    (nreverse buttons)))

(ert-deftest lispm-test-character-form ()
  "A character is made and changed in its form; an app's chooses its model alone."
  (lispm-test-env
    (let* ((picture (lispm-test--png (expand-file-name "ada.png" project)))
           (buffer (lispm-character-form)))
      (with-current-buffer buffer
        (lispm-test--form-type 'title "Ada")
        (lispm-test--form-type 'description "Reviews changes.")
        (lispm-test--form-type 'soul "Plain-spoken.")
        (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) picture)))
          (lispm-test--form-press 'avatar))
        (should (equal (lispm-ui-form-value 'avatar) picture))
        ;; Whatever shows the form may show the files to choose from.
        (let* ((asked nil)
               (lispm-ui-form-choose-file-function
                (lambda (type label file predicate)
                  (push (list type label file (and (funcall predicate picture) t) (funcall predicate "notes.txt"))
                        asked)
                  nil)))
          (lispm-test--form-press 'avatar)
          (should (equal asked `((picture ,(lispm-tr "Picture") ,picture t nil))))
          ;; None chosen, the picture stays.
          (should (equal (lispm-ui-form-value 'avatar) picture)))
        ;; An endpoint of its own asks for its address.
        (lispm-test--form-press 'thinks 2)
        (should-error (lispm-ui-form-submit) :type 'user-error)
        (lispm-test--form-type 'url "http://127.0.0.1:11434/v1")
        (lispm-test--form-type 'key-env "LOCAL_KEY")
        (lispm-test--form-type 'model "qwen3")
        (lispm-ui-form-submit))
      (let ((ada (lispm-get-character "ada")))
        (should (equal (lispm-character-soul ada) "Plain-spoken."))
        (should (equal (lispm-character-endpoint ada)
                       '(:api openai :url "http://127.0.0.1:11434/v1" :key-env "LOCAL_KEY")))
        (should (equal (lispm-character-model ada) "qwen3"))
        (should (lispm-character-avatar ada))
        ;; Changed in its form, back to LispM's model.
        (with-current-buffer (lispm-character-form ada)
          (should (equal (lispm-ui-form-value 'url) "http://127.0.0.1:11434/v1"))
          (lispm-test--form-press 'thinks 0)
          (should-not (assq 'url (lispm-ui-form-values)))
          (lispm-ui-form-submit))
        (should-not (lispm-character-endpoint ada))
        (should (equal (lispm-character-soul ada) "Plain-spoken."))
        (should (equal (lispm-character-model ada) "qwen3")))
      ;; An app's form has its model alone.
      (let ((lispm-characters--apps nil))
        (lispm-define-app-character 'notes :title "Notes" :skill "notes")
        (with-current-buffer (lispm-character-form "Notes")
          (should-not (alist-get 'title (lispm-ui-form-widgets)))
          ;; Optional RAG and ComfyUI fields are hidden until their checkboxes are ticked.
          (should-not (assq 'knowledge (lispm-ui-form-values)))
          (should-not (assq 'appearance (lispm-ui-form-values)))
          (lispm-test--form-type 'model "small-model")
          (lispm-ui-form-submit))
        (should (equal (lispm-character-model (lispm-get-character "notes")) "small-model"))
        (should-not (lispm-character-rag-enabled-p "notes"))
        (should-not (lispm-character-comfyui-enabled-p "notes"))
        (should (equal (lispm-file-text (expand-file-name "characters/notes/character.org"
                                                           lispm-directory))
                       "#+model: small-model\n"))
        ;; Ticking the optional capabilities in an app character's form enables them.
        (with-current-buffer (lispm-character-form "Notes")
          (lispm-test--form-press 'rag)
          (lispm-test--form-press 'comfyui)
          (should (assq 'knowledge (lispm-ui-form-values)))
          (should (assq 'appearance (lispm-ui-form-values)))
          (lispm-test--form-type 'appearance "pixel art notebook icon")
          (lispm-ui-form-submit))
        (should (lispm-character-rag-enabled-p "notes"))
        (should (lispm-character-comfyui-enabled-p "notes"))
        (should (equal (lispm-character-appearance (lispm-get-character "notes"))
                       "pixel art notebook icon"))))))

(ert-deftest lispm-test-backend-form ()
  "A backend is added and changed in its form: the API it speaks, where
it is, its models, and where its key comes from."
  (lispm-test--with-settings
    (let* ((store nil)
           (lispm-secret-available-functions (list (lambda () t)))
           (lispm-secret-exists-functions
            (list (lambda (id) (and (assq id store) t))))
           (lispm-secret-get-functions
            (list (lambda (id &optional _no-prompt) (cdr (assq id store)))))
           (lispm-secret-set-functions
            (list (lambda (id secret) (setf (alist-get id store) secret) t)))
           (lispm-secret-delete-functions
            (list (lambda (id)
                    (prog1 (and (assq id store) t)
                      (setq store (assq-delete-all id store)))))))
      (with-current-buffer (lispm-backend-form)
        (should (equal (lispm-ui-form-title) (lispm-tr "Add Backend")))
        ;; An OpenAI-compatible server, its key kept encrypted, is what
        ;; a new backend is at first.
        (should (eq (lispm-ui-form-value 'api) 'openai))
        (should (eq (lispm-ui-form-value 'key-source) 'secret))
        (should (assq 'key (lispm-ui-form-values)))
        (should-not (assq 'key-env (lispm-ui-form-values)))
        (should-not (lispm-ui-form-value 'use))
        (should (lispm-test--form-problem))
        ;; A name it may be known by, and not one there is.
        (lispm-ui-form-set 'name "test")
        (should (string-match-p "already a backend test" (lispm-test--form-problem)))
        (lispm-ui-form-set 'name "my gateway")
        (should (string-match-p "letters, digits" (lispm-test--form-problem)))
        ;; An address LispM can append its path to; a model.
        (lispm-ui-form-set 'name "my-gateway" 'url "127.0.0.1:11434/v1")
        (should (string-match-p "Starts with http" (lispm-test--form-problem)))
        (lispm-ui-form-set 'url "http://127.0.0.1:11434/v1/"
                           'model "qwen3-coder")
        (lispm-ui-form-set 'api 'anthropic)
        (lispm-test--form-type 'key "sk-1")
        (lispm-ui-form-submit))
      (let ((backend (lispm-backend-get 'my-gateway)))
        (should (eq (plist-get backend :api) 'anthropic))
        (should (equal (plist-get backend :url) "http://127.0.0.1:11434/v1"))
        (should (equal (plist-get backend :model) "qwen3-coder"))
        (should (equal (plist-get backend :features) '(streaming)))
        (should (equal (plist-get backend :key) '(secret . lispm-backend-my-gateway))))
      (should (equal (cdr (assq 'lispm-backend-my-gateway store)) "sk-1"))
      (should (memq 'lispm-backends saved))
      ;; Changed: its values as they are, its key never shown, kept when
      ;; left empty.
      (with-current-buffer (lispm-backend-form 'my-gateway)
        (should (equal (lispm-ui-form-title) (lispm-tr "Backend %s" 'my-gateway)))
        (should (eq (lispm-ui-form-value 'api) 'anthropic))
        (should (equal (lispm-ui-form-value 'url) "http://127.0.0.1:11434/v1"))
        (should (assq 'models (lispm-ui-form-values)))
        (should-not (lispm-ui-form-value 'models))
        (should (eq (lispm-ui-form-value 'key-source) 'secret))
        (should-not (lispm-ui-form-value 'key))
        (lispm-ui-form-set 'url "https://gateway.example/v1")
        (lispm-ui-form-submit))
      (should (equal (plist-get (lispm-backend-get 'my-gateway) :url)
                     "https://gateway.example/v1"))
      (should (equal (cdr (assq 'lispm-backend-my-gateway store)) "sk-1"))
      ;; A key typed replaces the one kept.
      (with-current-buffer (lispm-backend-form 'my-gateway)
        (lispm-test--form-type 'key "sk-2")
        (lispm-ui-form-submit))
      (should (equal (cdr (assq 'lispm-backend-my-gateway store)) "sk-2"))
      ;; Its key may come from the environment instead.
      (with-current-buffer (lispm-backend-form 'my-gateway)
        (lispm-ui-form-set 'key-source 'env)
        (should (assq 'key-env (lispm-ui-form-values)))
        (should-not (assq 'key (lispm-ui-form-values)))
        (should (string-match-p "fill this in" (lispm-test--form-problem)))
        (lispm-test--form-type 'key-env "GATEWAY_KEY")
        (lispm-ui-form-submit))
      (let ((backend (lispm-backend-get 'my-gateway)))
        (should (equal (plist-get backend :key-env) "GATEWAY_KEY"))
        (should-not (plist-get backend :key)))
      ;; Or not at all.
      (with-current-buffer (lispm-backend-form 'my-gateway)
        (lispm-ui-form-set 'key-source 'none)
        (lispm-ui-form-submit))
      (let ((backend (lispm-backend-get 'my-gateway)))
        (should-not (plist-get backend :key))
        (should-not (plist-get backend :key-env)))
      ;; Made the one agents that name no model use.
      (with-current-buffer (lispm-backend-form 'my-gateway)
        (lispm-test--form-press 'use)
        (lispm-ui-form-submit))
      (should (eq lispm-backend 'my-gateway))
      (should-not lispm-model)
      ;; Without a secret store, a new backend's key is typed here, and
      ;; there is no choice to keep it encrypted.
      (let ((lispm-secret-available-functions nil))
        (should-not (assq 'secret (lispm-backend-form--key-source-choices 'typed)))
        (with-current-buffer (lispm-backend-form)
          (should (eq (lispm-ui-form-value 'key-source) 'typed))
          (lispm-ui-form-set 'name "local" 'url "http://localhost:11434/v1" 'model "m")
          (lispm-test--form-type 'key "sk-local")
          (lispm-ui-form-submit))
        (should (equal (plist-get (lispm-backend-get 'local) :key) "sk-local")))
      ;; Presets fill in known providers, and built-in backends without
      ;; an environment key open ready to store an encrypted key.
      (let ((lispm-backend nil))
        (with-current-buffer (lispm-backend-form 'openai)
          (should (eq (lispm-ui-form-value 'key-source) 'secret))
          (should (assq 'key (lispm-ui-form-values)))
          (should (lispm-ui-form-value 'use))
          (kill-buffer))
        (with-current-buffer (lispm-backend-form)
          (lispm-backend-form--apply-preset 'ollama)
          (should (equal (lispm-ui-form-value 'name) "ollama"))
          (should (equal (lispm-ui-form-value 'url) "http://localhost:11434/v1"))
          (should (eq (lispm-ui-form-value 'key-source) 'none))
          (kill-buffer))))))

(ert-deftest lispm-test-model-setup-form ()
  "The model setup form configures an existing provider, a preset, or a
custom server and activates it; `lispm-maybe-setup-model' offers it once
when LispM starts without a model."
  (lispm-test--with-settings
    (let* ((store nil)
           (shown nil)
           (lispm-backend nil)
           (lispm-backends (cl-remove-if (lambda (b) (eq (car b) 'test))
                                         (copy-tree lispm-backends)))
           (lispm-secret-available-functions (list (lambda () t)))
           (lispm-secret-exists-functions
            (list (lambda (id) (and (assq id store) t))))
           (lispm-secret-get-functions
            (list (lambda (id &optional _no-prompt) (cdr (assq id store)))))
           (lispm-secret-set-functions
            (list (lambda (id secret) (setf (alist-get id store) secret) t)))
           (lispm-backend-form-show-function
            (lambda (buffer) (push buffer shown) buffer)))
      ;; Existing provider (OpenAI by default, first in `lispm-backends'):
      ;; only provider, model, and key fields shown; backend made active.
      (with-current-buffer (lispm-model-setup-form)
        (should (equal (lispm-ui-form-title) (lispm-tr "Set Up a Model")))
        (should (eq (lispm-ui-form-value 'provider) 'openai))
        (should-not (assq 'name (lispm-ui-form-values)))
        (should-not (assq 'api (lispm-ui-form-values)))
        (should-not (assq 'url (lispm-ui-form-values)))
        (should-not (assq 'models (lispm-ui-form-values)))
        (should-not (assq 'key-source (lispm-ui-form-values)))
        (lispm-test--form-type 'key "sk-openai-1")
        (lispm-ui-form-submit))
      (should (eq lispm-backend 'openai))
      (should (equal (cdr (assq 'lispm-backend-openai store)) "sk-openai-1"))
      (should (memq 'streaming (plist-get (lispm-backend-get 'openai) :features)))
      ;; Switching to a preset (Ollama) shows address, adds the backend and activates it.
      (with-current-buffer (lispm-model-setup-form)
        (lispm-ui-form-set 'provider 'ollama)
        (lispm-model-setup-form--select-provider 'ollama)
        (should (assq 'url (lispm-ui-form-values)))
        (should (equal (lispm-ui-form-value 'url) "http://localhost:11434/v1"))
        (should-not (assq 'key (lispm-ui-form-values)))
        (lispm-ui-form-submit))
      (should (eq lispm-backend 'ollama))
      (should (equal (plist-get (lispm-backend-get 'ollama) :url) "http://localhost:11434/v1"))
      ;; Custom provider shows name, api, url, model, adds it, and activates it.
      (with-current-buffer (lispm-model-setup-form)
        (lispm-ui-form-set 'provider 'custom)
        (lispm-model-setup-form--select-provider 'custom)
        (should (assq 'name (lispm-ui-form-values)))
        (should (assq 'api (lispm-ui-form-values)))
        (should (assq 'url (lispm-ui-form-values)))
        (should-not (assq 'models (lispm-ui-form-values)))
        (lispm-ui-form-set 'name "my-gw"
                           'url "https://gw.example/v1/"
                           'model "gw-model")
        (lispm-ui-form-submit))
      (should (eq lispm-backend 'my-gw))
      (should (equal (plist-get (lispm-backend-get 'my-gw) :url) "https://gw.example/v1"))
      ;; `lispm-maybe-setup-model' offers setup once when no model is ready.
      (setq lispm-backend nil
            store nil
            shown nil)
      (let ((lispm-setup-on-start t)
            (lispm--setup-offered nil)
            (noninteractive nil)
            (ert--running-tests nil))
        (lispm-maybe-setup-model)
        (should (= (length shown) 1))
        (should lispm--setup-offered)
        (lispm-maybe-setup-model)
        (should (= (length shown) 1))
        (mapc #'kill-buffer shown))
      ;; When a model backend is already configured, `lispm-maybe-setup-model'
      ;; does not offer setup, and calls `lispm-ensure-auth' once so standalone
      ;; LispM Agent.app launches unlock if needed while desktop/unlocked
      ;; launches remain a no-op.
      (setq lispm-backend 'ollama
            shown nil)
      (let ((lispm-setup-on-start t)
            (lispm--setup-offered nil)
            (lispm--auth-started nil)
            (noninteractive nil)
            (ert--running-tests nil)
            (auth-called 0))
        (cl-letf (((symbol-function 'lispm-ensure-auth)
                   (lambda () (cl-incf auth-called))))
          (lispm-maybe-setup-model)
          (should-not shown)
          (should (= auth-called 1))))
      ;; `lispm-ensure-auth' does not call `lispm-auth-start-app' when the
      ;; store is already unlocked or when `lispm-desktop-auth' manages the
      ;; visible desktop.
      (let ((noninteractive nil)
            (ert--running-tests nil)
            (lispm-secret-available-functions (list #'lispm-auth--secret-available))
            (started-apps nil))
        (cl-letf (((symbol-function 'lispm--ensure-auth-service) #'ignore)
                  ((symbol-function 'lispm-auth-store-exists-p) (lambda () t))
                  ((symbol-function 'lispm-auth-start-app)
                   (lambda (app) (push app started-apps) t)))
          (let ((lispm--auth-started nil))
            (cl-letf (((symbol-function 'lispm-auth-locked-p) (lambda () nil)))
              (lispm-ensure-auth)
              (should-not started-apps)))
          (let ((lispm--auth-started nil)
                (lispm-auth-page-window-draw-function #'ignore)
                (lispm-auth-page-windowed nil))
            (cl-letf (((symbol-function 'lispm-auth-locked-p) (lambda () t))
                      ((symbol-function 'lispm-auth--started-hidden-p) (lambda () nil)))
              (lispm-ensure-auth)
              (should-not started-apps)))))
      ;; `lispm-bar-setup-model' opens the setup form.
      (setq shown nil)
      (lispm-bar-setup-model)
      (should (= (length shown) 1))
      (mapc #'kill-buffer shown))))

(ert-deftest lispm-test-model-setup-form-rotom-optional-key ()
  "Rotom and keyless backends treat The key as optional and place point at
the end of Model so pasting or deleting replaces the old model cleanly."
  (lispm-test--with-settings
    (let* ((store nil)
           (key-fn (lambda () "rotom-dynamic-key"))
           (lispm-secret-available-functions (list (lambda () t)))
           (lispm-secret-exists-functions
            (list (lambda (id) (and (assq id store) t))))
           (lispm-secret-get-functions
            (list (lambda (id &optional _no-prompt) (cdr (assq id store)))))
           (lispm-secret-set-functions
            (list (lambda (id secret) (setf (alist-get id store) secret) t)))
           (lispm-backend-form-show-function #'identity)
           (transient-mark-mode t)
           (delete-selection-mode nil))
      ;; 1. Rotom with :key nil shows optional Key field, places cursor at
      ;; end of Model, supports M-a + paste replacement + DEL, and submits
      ;; with an empty Key.
      (let ((lispm-backends (copy-tree lispm-backends))
            (lispm-backend 'rotom)
            (lispm-model "gpt-6-sol"))
        (setf (alist-get 'rotom lispm-backends)
              (list :api 'openai :url "http://127.0.0.1:4141/v1"
                    :model "gpt-6-sol" :key nil))
        (let ((buf (lispm-model-setup-form)))
          (unwind-protect
              (save-window-excursion
                (switch-to-buffer buf)
                (should (assq 'key (lispm-ui-form-values)))
                (should (string-search
                         "Optional; leave it empty if the server asks for no key."
                         (buffer-substring-no-properties (point-min) (point-max))))
                (let ((model-widget (alist-get 'model (lispm-ui-form-widgets buf))))
                  (should (eq (lispm-ui-form--key-at (point)) 'model))
                  (should (= (point) (widget-field-text-end model-widget)))
                  (execute-kbd-macro (kbd "M-a"))
                  (let ((kill-ring '("grok-5.5"))
                        (kill-ring-yank-pointer nil))
                    (execute-kbd-macro (kbd "C-y")))
                  (should (equal (lispm-ui-form-value 'model) "grok-5.5"))
                  (execute-kbd-macro (kbd "DEL"))
                  (should (equal (lispm-ui-form-value 'model) "grok-5."))
                  (execute-kbd-macro "5")
                  (should (equal (lispm-ui-form-value 'model) "grok-5.5")))
                (lispm-ui-form-submit))
            (when (buffer-live-p buf) (kill-buffer buf))))
        (should (eq lispm-backend 'rotom))
        (should (equal (plist-get (lispm-backend-get 'rotom) :model) "grok-5.5"))
        (should (equal (lispm-default-model) "grok-5.5"))
        (should-not (plist-get (lispm-backend-get 'rotom) :key)))
      ;; 2. Rotom with a function :key preserves the function when Key is empty.
      (let ((lispm-backends (copy-tree lispm-backends))
            (lispm-backend 'rotom)
            (lispm-model "gpt-6-sol"))
        (setf (alist-get 'rotom lispm-backends)
              (list :api 'openai :url "http://127.0.0.1:4141/v1"
                    :model "gpt-6-sol" :key key-fn))
        (let ((buf (lispm-model-setup-form)))
          (unwind-protect
              (with-current-buffer buf
                (lispm-ui-form-set 'model "grok-5.5")
                (lispm-ui-form-submit))
            (when (buffer-live-p buf) (kill-buffer buf))))
        (should (eq (plist-get (lispm-backend-get 'rotom) :key) key-fn))
        (should (equal (plist-get (lispm-backend-get 'rotom) :model) "grok-5.5"))
        (should (equal (lispm-default-model) "grok-5.5")))
      ;; 3. Rotom with an unstored secret entry still focuses Model and submits cleanly.
      (let ((lispm-backends (copy-tree lispm-backends))
            (lispm-backend 'rotom)
            (lispm-model "gpt-6-sol"))
        (setf (alist-get 'rotom lispm-backends)
              (list :api 'openai :url "http://127.0.0.1:4141/v1"
                    :model "gpt-6-sol" :key '(secret . lispm-backend-rotom)))
        (let ((buf (lispm-model-setup-form)))
          (unwind-protect
              (with-current-buffer buf
                (should (eq (lispm-ui-form--key-at (point)) 'model))
                (lispm-ui-form-set 'model "grok-5.5")
                (lispm-ui-form-submit))
            (when (buffer-live-p buf) (kill-buffer buf))))
        (should (equal (plist-get (lispm-backend-get 'rotom) :model) "grok-5.5"))
        (should (equal (lispm-default-model) "grok-5.5"))
        (should-not (plist-get (lispm-backend-get 'rotom) :key)))
      ;; 4. Typing a key explicitly into Rotom's Key field stores it encrypted.
      (let ((lispm-backends (copy-tree lispm-backends))
            (lispm-backend 'rotom)
            (lispm-model "gpt-6-sol"))
        (setf (alist-get 'rotom lispm-backends)
              (list :api 'openai :url "http://127.0.0.1:4141/v1"
                    :model "gpt-6-sol" :key nil))
        (let ((buf (lispm-model-setup-form)))
          (unwind-protect
              (with-current-buffer buf
                (lispm-test--form-type 'key "rotom-tok-1")
                (lispm-ui-form-submit))
            (when (buffer-live-p buf) (kill-buffer buf))))
        (should (equal (cdr (assq 'lispm-backend-rotom store)) "rotom-tok-1"))
        (should (equal (plist-get (lispm-backend-get 'rotom) :key)
                       '(secret . lispm-backend-rotom))))
      ;; 5. Existing ollama backend (:key nil, no :key-source) also re-submits cleanly.
      (let ((lispm-backends (copy-tree lispm-backends))
            (lispm-backend 'ollama)
            (lispm-model "qwen3-coder"))
        (setf (alist-get 'ollama lispm-backends)
              (list :api 'openai :url "http://localhost:11434/v1"
                    :model "qwen3-coder"))
        (let ((buf (lispm-model-setup-form)))
          (unwind-protect
              (with-current-buffer buf
                (lispm-ui-form-set 'model "qwen3-coder:latest")
                (lispm-ui-form-submit))
            (when (buffer-live-p buf) (kill-buffer buf))))
        (should (equal (plist-get (lispm-backend-get 'ollama) :model) "qwen3-coder:latest"))
        (should (equal (lispm-default-model) "qwen3-coder:latest"))
        (should-not (plist-get (lispm-backend-get 'ollama) :key))))))

(ert-deftest lispm-test-character-names ()
  (should (eq (lispm-character-name-for "Ada Lovelace") 'ada-lovelace))
  (should (eq (lispm-character-name-for "  R2-D2! ") 'r2-d2))
  (should (eq (lispm-character-name-for "λx") (intern "λx")))
  (should-not (lispm-character-name-for "!!!")))

(ert-deftest lispm-test-character-conversations ()
  (lispm-test-env
    (lispm-create-character "Ada" :description "Reviews changes." :soul "Plain-spoken."
                            :endpoint '(:api anthropic :url "http://ada.invalid") :model "ada-model")
    (let* ((home (lispm-character-agent "Ada"))
           (here (lispm-character-agent "Ada" project)))
      ;; One conversation in each place, which goes on.
      (should (eq (lispm-agent-name home) 'ada))
      (should (eq (lispm-agent-name here) 'ada@project))
      (should (eq (lispm-character-agent "ada" project) here))
      (should (eq (lispm-character-agent "ada" lispm-character-home) home))
      (should (lispm-agent-standing here))
      (should (lispm-character-home-p home))
      (should-not (lispm-character-home-p here))
      (should (equal (lispm-agent-description here) "Reviews changes."))
      ;; It thinks with its own endpoint and model.
      (should (eq (lispm-backend-name here) '@ada))
      (should (equal (plist-get (lispm-agent-backend* here) :url) "http://ada.invalid"))
      (should (equal (lispm-agent-model* here) "ada-model"))
      ;; Its home is its own; a project's memory and tasks stay the project's.
      (should (equal (lispm-home-directory home) (lispm-character-directory 'ada)))
      (should (equal (lispm-home-directory here) (lispm-project-directory project)))
      ;; It knows who it is, and where it is.
      (let ((prompt (lispm-system-prompt here)))
        (should (string-prefix-p "You are \"Ada\": not a session but someone" prompt))
        (should (string-match-p "# Who you are\nPlain-spoken." prompt))
        (should (string-match-p "in the project at " prompt))
        (should (string-match-p "# Your other conversations\n- ada, in " prompt))
        (should (string-match-p "# Yourself, as you came to know it" prompt)))
      (should (string-match-p "This conversation is your own" (lispm-system-prompt home)))
      ;; Its session says whose it is, and is taken up again as its.
      (lispm-session-buffer here)
      (let ((file (buffer-file-name (lispm-agent-buffer here)))
            (id (lispm-agent-id here)))
        (should (string-match-p "^#\\+lispm_character: ada$" (lispm-test--transcript here)))
        (kill-buffer (lispm-agent-buffer here))
        (setq lispm--agents nil)
        (let ((again (lispm-resume-file file)))
          (should (eq (lispm-agent-character again) 'ada))
          (should (lispm-agent-standing again))
          (should (equal (lispm-agent-id again) id))
          (should (eq (lispm-character-agent "Ada" project) again)))
        ;; A declared conversation there resumes it too.
        (kill-buffer (lispm-agent-buffer (lispm-character-agent "Ada" project)))
        (setq lispm--agents nil)
        (let ((again (lispm-character-agent "Ada" project)))
          (lispm-session-buffer again)
          (should (equal (lispm-agent-id again) id)))))))

(ert-deftest lispm-test-character-memory ()
  (lispm-test-env
    (lispm-create-character "Ada")
    (let ((here (lispm-character-agent "Ada" project))
          (home (lispm-character-agent "Ada"))
          (other (lispm-start nil project)))
      (should (string-match-p "Saved self memory"
                              (car (lispm-test--call here "remember"
                                                     '((title . "The user likes λ")
                                                       (content . "Prefers small diffs.")
                                                       (scope . "self"))))))
      (should (file-exists-p (expand-file-name "characters/ada/memory.org" lispm-directory)))
      ;; Its own memory goes with it; the project's stays the project's.
      (lispm-test--call here "remember" '((title . "Build") (content . "make test")))
      (should (string-match-p "Prefers small diffs" (car (lispm-test--call home "recall" '((query . "λ"))))))
      (should (string-match-p "Nothing matches" (car (lispm-test--call home "recall" '((query . "make"))))))
      (should (string-match-p "make test" (car (lispm-test--call other "recall" '((query . "build"))))))
      (should (string-match-p "Nothing matches" (car (lispm-test--call other "recall" '((query . "λ"))))))
      (should (string-match-p "The user likes λ (your own)" (lispm-system-prompt here)))
      ;; Others have no memory of their own.
      (should (cdr (lispm-test--call other "remember" '((title . "x") (content . "y") (scope . "self"))))))))

(ert-deftest lispm-test-character-revises-itself ()
  (lispm-test-env
    (lispm-create-character "Ada" :soul "Plain-spoken.")
    (let ((here (lispm-character-agent "Ada" project))
          (other (lispm-start nil project)))
      ;; Only a character has the tool.
      (should (lispm-tools-allowed-p here "revise_self"))
      (should-not (lispm-tools-allowed-p other "revise_self"))
      (should (string-match-p "Revised"
                              (car (lispm-test--call here "revise_self"
                                                     '((text . "I check the tests first.")
                                                       (why . "I keep doing it."))))))
      (should (equal (lispm-character-self "ada") "I check the tests first."))
      (lispm-test--call here "revise_self" '((text . "I check the tests last.") (why . "Changed.")))
      (should (equal (lispm-character-self "ada") "I check the tests last."))
      (should (string-match-p "came to know it\nI check the tests last\\."
                              (lispm-system-prompt (lispm-character-agent "Ada"))))
      ;; Its soul stays the user's.
      (should (equal (lispm-character-soul (lispm-get-character "ada")) "Plain-spoken.")))))

(ert-deftest lispm-test-character-reached-by-name ()
  (lispm-test-env
    (lispm-create-character "Ada" :description "Reviews changes.")
    (let ((boss (lispm-defagent boss "Delegates." :root project)))
      (setq lispm-test--scripts
            `((boss ,(lispm-test--msg "tool_use"
                                      (lispm-test--tool "t1" "ask_agent"
                                                        '((agent . "@Ada") (request . "Look at a.el"))))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Asked Ada."))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Ada says it is fine.")))
              (Ada ,(lispm-test--msg "end_turn" (lispm-test--text "It is fine.")))))
      ;; Its colleagues are told who it is and how to reach it.
      (let ((prompt (lispm-system-prompt boss)))
        (should (string-match-p "Characters, who are someone" prompt))
        (should (string-match-p "^- Ada: Reviews changes\\.$" prompt)))
      (should (string-match-p "Characters, reached by name"
                              (car (lispm-test--call boss "list_agents" nil))))
      (lispm-tell boss "ask Ada")
      (let ((ada nil))
        (should (lispm-test--wait (lambda ()
                                    (setq ada (lispm-get-agent 'ada@project t))
                                    (and ada (funcall (lispm-test--idle-p boss))
                                         (funcall (lispm-test--idle-p ada))
                                         (= (length lispm-test--requests) 4)))))
        ;; It took the request up in the asker's project, in a conversation of its own.
        (should (equal (lispm-agent-root ada) (file-name-as-directory project)))
        (should (eq (lispm-agent-character ada) 'ada))
        (should (string-match-p "\\* Message from boss\nLook at a\\.el" (lispm-test--transcript ada)))
        (should (string-match-p "ada@project replied:\nIt is fine\\."
                                (lispm-test--transcript boss)))
        ;; Its diary has the turn, which its conversations elsewhere start with.
        (let ((days (directory-files (expand-file-name "characters/ada/episodes/" lispm-directory)
                                     nil "\\.org\\'")))
          (should (= (length days) 1)))
        (let ((prompt (lispm-system-prompt (lispm-character-agent "Ada"))))
          (should (string-match-p "# Your latest days" prompt))
          (should (string-match-p "boss asked: Look at a\\.el" prompt))
          (should (string-match-p "You replied: It is fine\\." prompt)))
        ;; Its conversations and its days are there to show.
        (let ((conversations (lispm-character-conversations "Ada")))
          (should (equal (mapcar (lambda (c) (plist-get c :agent)) conversations) '(ada@project)))
          (should (eq (plist-get (car conversations) :live) ada))
          (should-not (plist-get (car conversations) :home)))
        (let ((days (lispm-character-days "Ada")))
          (should (= (length days) 1))
          (should (string-match-p "boss asked: Look at a\\.el" (plist-get (car days) :text)))
          (should (string-match-p " ada@project\\'" (plist-get (car days) :title))))
        ;; send_message reaches the same conversation.
        (should (string-match-p "Delivered to Ada"
                                (car (lispm-test--call boss "send_message" '((to . "Ada") (text . "Thanks."))))))
        (should (lispm-test--wait (lambda () (string-match-p "Thanks\\." (lispm-test--transcript ada)))))
        ;; It does not ask itself.
        (should (cdr (lispm-test--call ada "send_message" '((to . "Ada") (text . "hi")))))))))

(ert-deftest lispm-test-character-apps ()
  "An app is a character whose soul is its skill, reached in its own conversation."
  (lispm-test-env
    (let* ((skills (expand-file-name "app-skills/" project))
           (lispm-skill-directories (list skills))
           (lispm-characters--apps nil)
           (boss (lispm-defagent boss "Delegates." :root project)))
      (lispm-test--write (expand-file-name "notes.org" skills)
                         (concat "#+title: Notes\n#+description: Keep notes.\n\n"
                                 "Keep each note short.\n\n#+begin_src emacs-lisp :lispm load\n"
                                 "(lispm-deftool note_add ((text string \"The note.\")) \"Add a note.\"\n"
                                 "  (format \"Noted: %s\" text))\n#+end_src\n"))
      (unwind-protect
          (let* ((notes (lispm-define-app-character 'notes :title "Notes" :skill "notes"
                                                    :description "Keeps notes."))
                 (agent (lispm-character-agent notes)))
            (should (lispm-character-app-p "Notes"))
            ;; Its skill is its soul, and its tools are its own from the start.
            (should (member "note_add" (lispm-agent-loaded-tools agent)))
            (should (member "note_add" (mapcar #'lispm-tool-name (lispm-agent-tools* agent))))
            (let ((prompt (lispm-system-prompt agent)))
              (should (string-match-p "# What you are for\nYou are the app Notes" prompt))
              (should (string-match-p "Keep each note short\\." prompt)))
            ;; Asked from a project, it answers in its own conversation.
            (setq lispm-test--scripts
                  `((boss ,(lispm-test--msg "tool_use"
                                            (lispm-test--tool "t1" "ask_agent"
                                                              '((agent . "@Notes") (request . "Note λ"))))
                          ,(lispm-test--msg "end_turn" (lispm-test--text "Asked Notes."))
                          ,(lispm-test--msg "end_turn" (lispm-test--text "Noted.")))
                    (Notes ,(lispm-test--msg "end_turn" (lispm-test--text "Kept.")))))
            ;; Others are told of apps apart, and of their two faces.
            (let ((prompt (lispm-system-prompt boss)))
              (should (string-match-p "Apps are characters too, of two faces" prompt))
              (should (string-match-p "^- and 1 apps, which list_agents names$" prompt)))
            (cl-letf (((symbol-function 'lispm-agents-context-terminal) (lambda (_s) (current-buffer)))
                      ((symbol-function 'lispm-agents-bridge-name) (lambda (_b) "claude-1")))
              (should (string-match-p "Apps are characters too, which list_agents names\\."
                                      (lispm-agents-context-instructions (lispm-agents-codex-mcp--make)))))
            (should (string-match-p "^- Notes (app): Keeps notes\\.$"
                                    (car (lispm-test--call boss "list_agents" nil))))
            (lispm-tell boss "note it")
            (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p boss))
                                                      (funcall (lispm-test--idle-p agent))
                                                      (= (length lispm-test--requests) 4)))))
            (should (string-match-p "\\* Message from boss\nNote λ" (lispm-test--transcript agent)))
            (should-not (lispm-get-agent 'notes@project t))
            ;; What the user chooses for it goes into its file, and comes first.
            (lispm-save-character 'notes :model "small-model")
            (let ((file (expand-file-name "characters/notes/character.org" lispm-directory)))
              (should (equal (lispm-file-text file) "#+model: small-model\n")))
            (should (equal (lispm-character-model notes) "small-model"))
            (should (equal (lispm-character-title notes) "Notes"))
            (should (equal (lispm-character-skill notes) "notes"))
            (should (equal (lispm-agent-model* agent) "small-model"))
            ;; Loaded again, the file alone makes no character until the app is back.
            (let ((lispm--characters nil)
                  (lispm-characters--apps nil))
              (should-not (lispm-load-characters))
              (should-not (lispm-get-character "notes" t))
              (lispm-define-app-character 'notes :title "Notes" :skill "notes")
              (should (equal (lispm-character-model (lispm-get-character "notes")) "small-model")))
            ;; Uninstalled, it is a character no more.
            (lispm-remove-app-character 'notes)
            (should-not (lispm-get-character "notes" t)))
        (remhash "note_add" lispm-tools--registry)))))

(ert-deftest lispm-test-character-rag-and-comfyui ()
  "A character searches its hybrid RAG knowledge base (BM25, Lorebook
triggers and `/v1/embeddings' vectors) and generates images via ComfyUI."
  (lispm-test-env
    (let* ((plain (lispm-create-character "Bob" :description "Plain character."))
           (plain-agent (lispm-character-agent plain))
           (ext-doc (expand-file-name "handbook.md" project))
           (_ (lispm-test--write ext-doc "# Style Guide\n\nAlways write ERT tests before merging.\n"))
           (ada (lispm-create-character
                 "Ada"
                 :description "Reviews changes."
                 :appearance "1girl, pixel art portrait, glasses"
                 :workflow "portrait.json"
                 :knowledge ext-doc))
           (agent (lispm-character-agent ada)))
      ;; 0. Without RAG or ComfyUI enabled, neither tool set is exposed.
      (should-not (lispm-character-rag-enabled-p plain))
      (should-not (lispm-character-comfyui-enabled-p plain))
      (should-not (member "rag_search" (mapcar #'lispm-tool-name (lispm-agent-tools* plain-agent))))
      (should-not (member "knowledge_add" (mapcar #'lispm-tool-name (lispm-agent-tools* plain-agent))))
      (should-not (member "generate_image" (mapcar #'lispm-tool-name (lispm-agent-tools* plain-agent))))
      ;; 1. Knowledge addition and BM25 + Lorebook trigger search.
      (should (member "rag_search" (mapcar #'lispm-tool-name (lispm-agent-tools* agent))))
      (should (member "knowledge_add" (mapcar #'lispm-tool-name (lispm-agent-tools* agent))))
      (should (member "generate_image" (mapcar #'lispm-tool-name (lispm-agent-tools* agent))))
      (lispm-test--call agent "knowledge_add"
                        '((title . "Rings Architecture")
                          (content . "Rings uses WebRTC and DHT for peer-to-peer transport.")
                          (keywords . "rings, webrtc, p2p")))
      (let ((res (car (lispm-test--call agent "rag_search" '((query . "webrtc transport"))))))
        (should (string-match-p "Rings Architecture" res))
        (should (string-match-p "peer-to-peer transport" res)))
      (let ((res2 (car (lispm-test--call agent "rag_search" '((query . "ERT tests"))))))
        (should (string-match-p "Style Guide" res2)))
      ;; 2. Hybrid vector embedding search + caching in .rag-index.eld.
      (lispm-save-character 'ada :embedding-model "text-embedding-3-small")
      (let* ((embed-calls 0)
             (lispm-embedding-function
              (lambda (_backend _model texts)
                (cl-incf embed-calls)
                (mapcar (lambda (txt)
                          (if (string-match-p "webrtc\\|Rings" txt)
                              [1.0 0.0 0.0]
                            [0.0 1.0 0.0]))
                        texts))))
        (let ((hits (lispm-character-rag-search 'ada "webrtc" 1)))
          (should (= (length hits) 1))
          (should (equal (plist-get (car hits) :title) "Rings Architecture"))
          (should (= embed-calls 2)))
        ;; Second search reuses cached chunk vectors from .rag-index.eld (only 1 call for query).
        (let ((hits (lispm-character-rag-search 'ada "webrtc" 1)))
          (should (= (length hits) 1))
          (should (= embed-calls 3)))
        (should (file-exists-p (lispm-characters--rag-index-file 'ada))))
      ;; 3. System prompt includes knowledge base summary.
      (should (string-match-p "# Your knowledge base (RAG)" (lispm-system-prompt agent)))
      ;; 4. ComfyUI image generation prepends appearance, passes workflow, and updates avatar.
      (let* ((pic (lispm-test--png (expand-file-name "gen.png" project)))
             (seen nil)
             (lispm-comfyui-generate-function
              (lambda (prompt &rest args)
                (setq seen (cons prompt args))
                (funcall (plist-get args :callback) (list pic) nil))))
        (lispm-character-generate-avatar 'ada "smiling at desk")
        (should (equal (car seen) "1girl, pixel art portrait, glasses, smiling at desk"))
        (should (equal (plist-get (cdr seen) :workflow) "portrait.json"))
        (should (lispm-character-avatar (lispm-get-character 'ada)))
        (should (file-exists-p (lispm-character-avatar (lispm-get-character 'ada))))))))

(ert-deftest lispm-test-ask-agents-in-parallel ()
  "Parallel requests return as messages, including a request back to the caller."
  (lispm-test-env
    (let ((boss (lispm-defagent boss :root project))
          (adder (lispm-defagent adder :root project))
          (doubler (lispm-defagent doubler :root project)))
      (setq lispm-test--scripts
            `((boss ,(lispm-test--msg "tool_use"
                                      (lispm-test--tool "t1" "ask_agent"
                                                        '((agent . "adder") (request . "2+2?")))
                                      (lispm-test--tool "t2" "ask_agent"
                                                        '((agent . "doubler") (request . "2*3?"))))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Asked both."))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Received."))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Received."))
                    ,(lispm-test--msg "end_turn" (lispm-test--text "Received.")))
              ;; Asking back is safe: neither request holds its caller's turn.
              (adder ,(lispm-test--msg "tool_use"
                                       (lispm-test--tool "a1" "ask_agent"
                                                         '((agent . "boss") (request . "Why?"))))
                     ,(lispm-test--msg "end_turn" (lispm-test--text "Waiting for the explanation."))
                     ,(lispm-test--msg "end_turn" (lispm-test--text "4")))
              (doubler ,(lispm-test--msg "end_turn" (lispm-test--text "6")))))
      (lispm-tell boss "ask both")
      (should (lispm-test--wait (lambda () (and (funcall (lispm-test--idle-p boss))
                                                (funcall (lispm-test--idle-p adder))
                                                (funcall (lispm-test--idle-p doubler))
                                                (= (length lispm-test--requests) 9)))))
      (should-not (string-match-p "deadlock" (lispm-test--transcript adder)))
      (should (string-match-p "boss replied:\nReceived\\." (lispm-test--transcript adder)))
      (should (string-match-p "adder replied:\n4" (lispm-test--transcript boss)))
      (should (string-match-p "doubler replied:\n6" (lispm-test--transcript boss)))
      (should-not (lispm-agent-waiting-on boss)))))

(provide 'lispm-characters-test)
;;; lispm-characters-test.el ends here
