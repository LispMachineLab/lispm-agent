;;; lispm-desktop-packages.el --- The packages every session runs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-desktop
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

;; The packages every session runs: completion (Vertico, Orderless,
;; Consult, Embark, Corfu), the theme and mode line, tab-bar workspaces,
;; and Evil when the editing style is vim (see `lispm-desktop-editing-style').

;;; Code:

(require 'lispm-desktop-core)
(require 'lispm-desktop-i18n)
;; Before the declarations below expand: Emacs 30 loads it only at the
;; first `:ensure' it meets, savehist's, so `use-package-always-ensure'
;; never installed the packages declared before, Magit and Vertico.
(require 'use-package-ensure)
(declare-function lispm-desktop-deps--refresh "lispm-desktop-deps" (missing))
(declare-function lispm-desktop-deps-prefetch-packages "lispm-desktop-deps" (requirements))
(declare-function lispm-desktop-deps-flush-deferred-compiles "lispm-desktop-deps" (&optional sync))
(defvar lispm-desktop-deps--fast-install-active)
(defvar exec-path-from-shell-check-startup-files)
(defvar corfu-auto-prefix)
(defvar corfu-auto-delay)
(defvar global-corfu-modes)
(defvar yas-use-menu)

(declare-function lispm-desktop-tab-bar-tab-name "lispm-desktop-interface" (tab _i))
(declare-function flymake-diagnostics "flymake" (&optional beg end))
(declare-function flymake-diagnostic-text "flymake" (diag))
(declare-function flymake-eldoc-function "flymake" (report-doc &rest _))
(defvar eldoc-documentation-functions)

(defun lispm-desktop-flymake-active-p ()
  "Return non-nil when Flymake diagnostics should echo at point."
  (and (bound-and-true-p flymake-mode)
       (not (minibufferp))
       (not (region-active-p))))

(defun lispm-desktop-flymake-diagnostics-text (&optional pos)
  "Return formatted Flymake diagnostic text at POS, or nil when none exist.
POS defaults to point."
  (let ((target (or pos (point)))
        (rendered nil))
    (save-excursion
      (goto-char target)
      (when (fboundp 'flymake-eldoc-function)
        (flymake-eldoc-function
         (lambda (doc &rest plist)
           (setq rendered (or doc (plist-get plist :echo))))))
      (if (and (stringp rendered) (not (string-empty-p rendered)))
          rendered
        (when (fboundp 'flymake-diagnostics)
          (when-let* ((diags (flymake-diagnostics target)))
            (mapconcat #'flymake-diagnostic-text diags "\n")))))))

(defun lispm-desktop-flymake-echo-at-point (&rest _)
  "Display Flymake diagnostics at point in the echo area when active.
This is advice after `mouse-set-point', and so not a command: its own
interactive form would replace that of `mouse-set-point', which would
then be called without the click's event."
  (when (lispm-desktop-flymake-active-p)
    (when-let* ((text (lispm-desktop-flymake-diagnostics-text)))
      (let ((message-log-max nil))
        (message "%s" text)))))

(defun lispm-desktop-flymake-prioritize-eldoc ()
  "Place `flymake-eldoc-function' ahead of other Eldoc sources in this buffer."
  (when (and (bound-and-true-p flymake-mode)
             (fboundp 'flymake-eldoc-function))
    (remove-hook 'eldoc-documentation-functions #'flymake-eldoc-function t)
    (add-hook 'eldoc-documentation-functions #'flymake-eldoc-function -10 t)))

(defun lispm-desktop-packages--refresh-missing ()
  "Refresh archive contents once and prefetch missing session packages in parallel."
  (when (fboundp 'lispm-desktop-deps--refresh)
    (let* ((candidates (append (when (or (lispm-desktop-macos-p) (lispm-desktop-linux-p))
                                 '(exec-path-from-shell))
                               '(which-key magit vertico marginalia orderless consult
                                 embark embark-consult corfu cape dracula-theme yasnippet
                                 tabspaces avy treemacs dirvish eat nerd-icons
                                 markdown-mode)
                               (when (eq lispm-desktop-editing-style 'vim)
                                 '(evil))))
           (missing (seq-remove #'package-installed-p candidates)))
      (when missing
        (let ((reqs (mapcar (lambda (pkg) (list pkg '(0))) missing)))
          (lispm-desktop-deps--refresh reqs)
          (when (and (bound-and-true-p lispm-desktop-deps--fast-install-active)
                     (fboundp 'lispm-desktop-deps-prefetch-packages))
            (lispm-desktop-deps-prefetch-packages reqs)))))))

(defun lispm-desktop-setup-completion-packages ()
  "Configure Orderless, Consult, Embark, Corfu, and Cape completion packages."
  (use-package orderless
    :init
    (setq completion-styles '(orderless basic)
          completion-category-defaults nil
          completion-category-overrides '((file (styles basic partial-completion)))))

  (use-package consult
    :bind (("M-s l" . consult-line)
           ("C-x b" . consult-buffer)
           ("C-x C-r" . consult-recent-file)
           ("M-y" . consult-yank-pop)
           ("M-g g" . consult-goto-line)
           ("M-g i" . consult-imenu)
           ("M-g o" . consult-outline)
           ("M-s r" . consult-ripgrep)
           ("M-s f" . consult-find)))

  (use-package embark
    :bind (("C-." . embark-act)
           ("C-;" . embark-dwim)
           ("C-h B" . embark-bindings))
    :init
    (setq prefix-help-command #'embark-prefix-help-command))

  (use-package embark-consult
    :after (embark consult)
    :hook (embark-collect-mode . consult-preview-at-point-mode))

  (use-package corfu
    :init
    (setq corfu-cycle t
          corfu-auto t
          corfu-auto-prefix 2
          corfu-auto-delay 0.1
          global-corfu-modes '(not lispm-ui-form-mode special-mode))
    (global-corfu-mode 1)
    :config
    (when (fboundp 'corfu-popupinfo-mode)
      (corfu-popupinfo-mode 1)))

  (use-package cape
    :after corfu
    :init
    (add-to-list 'completion-at-point-functions #'cape-file)
    (add-to-list 'completion-at-point-functions #'cape-dabbrev)))

(defun lispm-desktop-setup-evil-package ()
  "Configure Evil mode when `lispm-desktop-editing-style' is `vim'."
  (when (eq lispm-desktop-editing-style 'vim)
    (use-package evil
      :init
      ;; Evil edits files only: buffers whose major mode derives from
      ;; `prog-mode', `text-mode' or `conf-mode' start in Normal state, and every
      ;; other buffer (shells, terminals, dired, treemacs, magit, help, ...)
      ;; starts in Emacs state so Evil passes all key and mouse events through.
      ;; Evil resolves a buffer's state along the derived-mode chain.
      (setq evil-want-abbrev-expand-on-insert-exit nil
            evil-undo-system 'undo-redo
            evil-default-state 'emacs
            evil-normal-state-modes '(prog-mode text-mode conf-mode)
            evil-insert-state-modes nil
            evil-motion-state-modes nil
            evil-emacs-state-modes nil)
      (evil-mode 1)
      :config
      (dolist (map (list evil-normal-state-map
                         evil-visual-state-map
                         evil-insert-state-map
                         evil-emacs-state-map))
        (lispm-desktop-bind-clipboard-keys map)))))

(defun lispm-desktop-setup-common-packages ()
  "Set up common packages."
  (setq make-backup-files nil
        auto-save-default nil)
  (lispm-desktop-packages--refresh-missing)

  ;; A package is installed even when the `:if' of its declaration is
  ;; false, so a declaration that may not apply goes inside a `when'.
  (when (or (lispm-desktop-macos-p) (lispm-desktop-linux-p))
    ;; Opened from the Dock, or from the applications menu of a GNU/Linux
    ;; desktop, Emacs gets none of the shell's environment: take its PATH,
    ;; and the API keys LispM's agents use.  Installed in a batch Emacs
    ;; too, as the installer runs one, so that the first start has nothing
    ;; to fetch.
    (use-package exec-path-from-shell
      :if (lispm-desktop-gui-p)
      :init
      (setq exec-path-from-shell-check-startup-files nil)
      :config
      (dolist (variable '("OPENAI_API_KEY" "ANTHROPIC_API_KEY"))
        (add-to-list 'exec-path-from-shell-variables variable t))
      (exec-path-from-shell-initialize)))

  (use-package which-key
    :init (which-key-mode 1))

  (use-package magit
    :commands magit-status)

  (use-package vertico
    :init (vertico-mode 1))

  (use-package savehist
    :ensure nil
    :init (savehist-mode 1))

  (use-package marginalia
    :init (marginalia-mode 1))

  (lispm-desktop-setup-completion-packages)

  (use-package recentf
    :ensure nil
    :init
    (setq recentf-max-saved-items 200)
    (recentf-mode 1))

  (use-package saveplace
    :ensure nil
    :init (save-place-mode 1))

  (use-package flymake
    :ensure nil
    :hook ((prog-mode . flymake-mode)
           (flymake-mode . lispm-desktop-flymake-prioritize-eldoc))
    :init
    ;; Emacs runs no checker that executes a file's code unless the file is
    ;; trusted.  Only the configuration's own Lisp is: lispm-desktop, the init
    ;; files and the user's file; installed packages stay untrusted.  A
    ;; directory is matched as a prefix of the abbreviated file name, so it
    ;; is given abbreviated too.
    (setq trusted-content
          (append (list (abbreviate-file-name (expand-file-name "lisp/" lispm-desktop-directory)))
                  (delq nil (list user-init-file early-init-file lispm-desktop-user-file))
                  trusted-content))
    (setq flymake-no-changes-timeout nil
          flymake-show-diagnostics-at-end-of-line t)
    (advice-add 'mouse-set-point :after #'lispm-desktop-flymake-echo-at-point))

  (use-package project
    :ensure nil)

  ;; Both themes are at hand, so the Appearance menu switches between them.
  (use-package dracula-theme
    :defer t)
  (add-to-list 'custom-theme-load-path (expand-file-name "themes/" lispm-desktop-directory))
  (lispm-desktop-load-theme lispm-desktop-theme)
  (setq inhibit-compacting-font-caches t)

  (lispm-desktop-setup-evil-package)

  (use-package yasnippet
    :init
    (setq yas-use-menu nil)
    (yas-global-mode 1)))

(defun lispm-desktop-setup-tab-bar ()
  "Set up the tab bar, which the desktop's menu bar is drawn on, and its
tabs as workspaces, each owning its own buffers.  LispM's terminal has
neither."
  ;; The tab bar is the menu bar; its items come from `lispm-desktop-setup-platinum'.
  (use-package tab-bar
    :ensure nil
    :init
    (setq tab-bar-show t
          tab-bar-close-button-show nil
          tab-bar-tab-name-function #'lispm-desktop-tab-bar-tab-name)
    (tab-bar-mode 1)
    (tab-bar-history-mode 1))

  ;; Each tab is a workspace owning its own buffers; switching projects opens
  ;; the project in a workspace of its own.  A title bar's buffer menu and
  ;; `other-buffer' keep to the workspace's buffers; `C-x b' lists them all,
  ;; as in Emacs.
  (use-package tabspaces
    :demand t
    :init
    ;; Named in English, its title translated where shown, see
    ;; `lispm-desktop-editor-workspace-title'.
    (setq tabspaces-default-tab (lispm-desktop-tr-noop "Home")
          tabspaces-use-filtered-buffers-as-default t
          tabspaces-project-switch-opens-workspace t
          tabspaces-initialize-project-with-todo nil
          tabspaces-include-buffers '("*scratch*" "*Messages*")
          ;; A project's saved session goes with Emacs's own state, not into
          ;; the project, where it would show up as an untracked file.
          tabspaces-session-project-session-store (locate-user-emacs-file "tabspaces/"))
    (make-directory tabspaces-session-project-session-store t)
    :config
    (tabspaces-mode 1)
    ;; The first workspace is the default one; named explicitly, it no longer
    ;; takes the name of whatever buffer its main window shows.
    (tab-bar-rename-tab tabspaces-default-tab)))


(provide 'lispm-desktop-packages)
;;; lispm-desktop-packages.el ends here
