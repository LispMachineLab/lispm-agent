;;; lispm-desktop.el --- LispM's Emacs distribution  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-desktop
;; Version: 0.30.0
;; Package-Requires: ((emacs "30.1") (avy "0") (cape "0") (consult "0")
;;                    (corfu "0") (dirvish "0") (dracula-theme "0")
;;                    (eat "0") (embark "0") (embark-consult "0")
;;                    (exec-path-from-shell "0") (magit "0")
;;                    (marginalia "0") (markdown-mode "0") (nerd-icons "0")
;;                    (orderless "0") (tabspaces "0") (treemacs "0")
;;                    (vertico "0") (yasnippet "0"))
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

;; lispm-desktop is LispM's Emacs distribution: Emacs set up as a workspace
;; for coding agents, ready from the first start.
;;
;;   menu bar       the λ menu, a title per sidebar view, and the workspaces
;;                  in the Application menu, laid out as Mac OS 9's
;;   windows        each with a Mac OS 9 title bar: close, zoom, collapse
;;   left sidebar   files, agents, shells, open buffers, as Finder lists
;;   main area      agent chats and terminals on the left, files on the right
;;   workspaces     one per project, owning that project's buffers
;;   coherence      windows out on the computer's screen, the desktop in
;;                  the Dock (C-c h)
;;   on their own   each application one of the computer's own, in
;;                  ~/Applications/LispM Apps: opened from the Finder or
;;                  the Dock, it opens alone, the desktop out of sight
;;   loading        Mac OS 9's watch on the pointer while LispM is busy,
;;                  or loads something for what is in front
;;   agents         LispM's, running inside Emacs, and Claude Code and
;;                  Codex, each when its CLI is on PATH (C-c a); others,
;;                  as Hermes, are extensions from the App Store
;;   App Store      applications and extensions to install, from catalogs
;;   applications   the App Store's, each in a window with the desktop's
;;                  interface: buttons, status, menus, keys, boards drawn
;;   Console        the errors, warnings and notes LispM reported, kept
;;                  newest first, to filter, read and save
;;   Software Update  LispM kept up to date, checked daily and installed
;;                  as it quits, in Control Panels
;;   Startup        LispM opened at login, and startup items opened once
;;                  it has started: applications, documents, programs
;;                  run as services, commands; in Control Panels
;;   Sandbox        the commands and MCP servers agents start confined by
;;                  srt, at None, Low, Middle, High or rules of your own;
;;                  in Control Panels
;;   guide          a tour of all this, as Apple Guide gave one, the
;;                  first time LispM starts and from the Help menu (C-c ?)
;;   Focus Mode     LispM's terminal: the sessions, a listener and a who
;;                  line, used from the keyboard; entered at once (C-c T,
;;                  the Application menu), see lispm-desktop-lispm.el, or
;;                  LispM started in it instead of all this (the Startup
;;                  panel, or --start-as=terminal), see
;;                  lispm-desktop-start-as.el
;;
;; Its init.el runs `lispm-desktop-setup' and then the user's own file,
;; `lispm-desktop-user-file'.  An existing configuration can use it the same way:
;;
;;   (add-to-list 'load-path "~/src/lispm-desktop/lisp")
;;   (require 'lispm-desktop)
;;   (lispm-desktop-setup)
;;
;; The setup installs from the package archives the packages its
;; `use-package' declarations name.  Package-Requires above lists them,
;; for LispM.app's installer to count, but for those installed only once
;; chosen, as Evil, or where used, as EXWM.
;;
;; The first start asks for the editing style (`lispm-desktop-editing-style') and
;; the appearance (`lispm-desktop-theme') on a page filling the frame, see
;; lispm-desktop-assistant.el, and installs the icon font; then the guide
;; shows LispM around, see lispm-desktop-guide.el.

;;; Code:

(require 'lispm-desktop-core)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-proxy)
(require 'lispm-desktop-deps)
(unwind-protect
    (progn
      ;; LispM UI (including Kit and Prebuilt), which draws the forms and asks
      ;; what LispM and its applications ask; LispM's agent requires it too.
      (lispm-desktop-deps-ensure 'lispm-ui)
      ;; Built-in Finder lives under builtin/finder in the unified monorepo.
      (lispm-desktop-deps-ensure 'lispm-finder)
      ;; The browser is lispm-browser, which the desktop's browser files require.
      (lispm-desktop-deps-ensure 'lispm-browser)
      ;; Auth is installed before LispM Agent, which actively depends on it,
      ;; but cannot prevent Desktop from loading.
      (condition-case err
          (progn
            (lispm-desktop-deps-ensure-auth)
            (when (fboundp 'lispm-desktop-installer-screen-complete)
              (lispm-desktop-installer-screen-complete 'lispm-auth)))
        (error (display-warning 'lispm-desktop
                                (format "LispM Auth could not be installed: %s. Password protection is unavailable."
                                        (error-message-string err)) :warning)))
      ;; The editor's agents are lispm-agent's, which lispm-desktop-ai.el requires.
      (lispm-desktop-deps-ensure 'lispm))
  (when (and (bound-and-true-p lispm-desktop-deps--fast-install-active)
             (fboundp 'lispm-desktop-deps-flush-deferred-compiles))
    (lispm-desktop-deps-flush-deferred-compiles t))
  (when (fboundp 'lispm-desktop-installer-screen-stop-auto)
    (lispm-desktop-installer-screen-stop-auto))
  (when (and (not (bound-and-true-p lispm-desktop-setup--in-progress))
             (fboundp 'lispm-desktop-assistant-close))
    (lispm-desktop-assistant-close)))
(require 'lispm-desktop-keys)
(require 'lispm-desktop-packages)
(require 'lispm-desktop-interface)
(require 'lispm-desktop-frame)
(require 'lispm-desktop-term)
(require 'lispm-desktop-loading)
(require 'lispm-desktop-look)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-ui-compat)
(require 'lispm-desktop-popup)
(require 'lispm-desktop-assistant)
(require 'lispm-desktop-sidebar)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-coherence)
(require 'lispm-desktop-dir-locals)
(lispm-desktop-dir-locals-mend)
(require 'lispm-desktop-standalone)
(require 'lispm-desktop-browser)
(require 'lispm-desktop-browser-places)
(require 'lispm-desktop-surface)
(require 'lispm-desktop-win3)
(require 'lispm-desktop-genera)
(require 'lispm-desktop-os2)
(require 'lispm-desktop-glow)
(require 'lispm-desktop-glass)
(require 'lispm-desktop-editor)
(require 'lispm-desktop-buffer-manager)
(require 'lispm-desktop-workspaces)
(require 'lispm-desktop-finder)
(require 'lispm-desktop-settings)
(require 'lispm-desktop-update)
(require 'lispm-desktop-emacs)
(require 'lispm-desktop-startup)
(require 'lispm-desktop-start-as)
(require 'lispm-desktop-app-window)
(require 'lispm-desktop-needs)
(require 'lispm-desktop-store)
(require 'lispm-desktop-bundles)
(require 'lispm-desktop-console)
(require 'lispm-desktop-app-yeetube)
(require 'lispm-desktop-app-games)
(require 'lispm-desktop-app-skins)
(require 'lispm-desktop-app-stickies)
(require 'lispm-desktop-app-emms)
(require 'lispm-desktop-app-erc)
(require 'lispm-desktop-app-slack)
(require 'lispm-desktop-app-telega)
(require 'lispm-desktop-strip)
(require 'lispm-desktop-guide)
(require 'lispm-desktop-exwm)
(require 'lispm-desktop-languages)
(require 'lispm-desktop-preview)
(require 'lispm-desktop-ai)
(require 'lispm-desktop-agent-list)
(require 'lispm-desktop-shells)
(require 'lispm-desktop-lispm)
(require 'lispm-desktop-form)
(require 'lispm-desktop-characters)
(require 'lispm-desktop-auth)
(require 'lispm-desktop-bar)
(require 'lispm-agents-claude)
(require 'lispm-agents-codex)
(require 'lispm-desktop-kernel)

(defvar nerd-icons-font-family)
(declare-function nerd-icons-install-fonts "nerd-icons" (&optional pfx))
(declare-function server-running-p "server" (&optional name))
(declare-function server-start "server" (&optional leave-dead inhibit-prompt))
(declare-function lispm-desktop-installer-screen-fail "lispm-desktop-installer-screen" (stage))
(declare-function lispm-desktop-installer-screen-locked
                  "lispm-desktop-installer-screen" (&optional retry-fn reset-fn))

(defvar lispm-desktop-setup--in-progress nil
  "Non-nil while `lispm-desktop-setup' is running.")

(defcustom lispm-desktop-startup-view 'agents
  "Sidebar view shown when Emacs starts, or nil for none.
A key of `lispm-desktop-sidebar-views'."
  :type '(choice (const :tag "None" nil) symbol)
  :group 'lispm-desktop)

(defvar lispm-desktop-first-start nil
  "Non-nil when this start of LispM was its first, its questions asked.")

(defun lispm-desktop--first-start ()
  "Settle what the first start asks; return non-nil when this is it.
The editing style and the appearance not chosen yet are asked, see
`lispm-desktop-assistant-ask', and the answers saved with Customize;
the language first, along with them, while it is not chosen either.  A
batch Emacs asks nothing and saves nothing: the computer's language,
Emacs keys, Dracula; so it goes too when the questions are put off,
until the next start asks again."
  (when-let* ((questions (seq-remove (lambda (question) (symbol-value (car question)))
                                     lispm-desktop-assistant-questions)))
    (let* ((questions (if lispm-desktop-language
                          questions
                        (cons lispm-desktop-assistant-language-question questions)))
           (answers (unless noninteractive
                      ;; Started out of sight, LispM shows to ask.
                      (unless (frame-visible-p (selected-frame))
                        (make-frame-visible))
                      (lispm-desktop-assistant-ask questions))))
      ;; Customize's word on the file it wrote would sit under the page.
      (let ((inhibit-message t))
        (dolist (question questions)
          (if-let* ((answer (assq (car question) answers)))
              (customize-save-variable (car question) (cdr answer))
            (set-default (car question) (lispm-desktop-assistant-default question))))))
    t))

(defun lispm-desktop--icon-font-installed-p ()
  "Return non-nil when the icon font of nerd-icons is installed."
  (find-font (font-spec :family nerd-icons-font-family)))

(defun lispm-desktop-install-fonts ()
  "Install the icon font the sidebar, tabs and mode line draw with."
  (interactive)
  (require 'nerd-icons)
  (nerd-icons-install-fonts t))

(defun lispm-desktop--install-missing-fonts ()
  "On a graphical display, install the icon font when it is missing.
Nothing is asked: without it the sidebar, tabs and mode line show empty
boxes.  A download that fails, as offline, is only reported."
  (when (and (display-graphic-p) (not noninteractive))
    (require 'nerd-icons)
    (unless (lispm-desktop--icon-font-installed-p)
      (when (fboundp 'lispm-desktop-assistant-ensure-progress)
        (lispm-desktop-assistant-ensure-progress "Installing the icon font…"))
      (lispm-desktop-assistant-report (lispm-desktop-tr "Installing the icon font…"))
      (condition-case err
          (lispm-desktop-install-fonts)
        (error (lispm-desktop-console-error
                "LispM"
                (lispm-desktop-tr "The icon font could not be installed (%s); M-x lispm-desktop-install-fonts tries again"
                                  (error-message-string err))))))))

(defun lispm-desktop--show-startup-view ()
  "Show `lispm-desktop-startup-view' in the sidebar of the first frame."
  (when (and lispm-desktop-startup-view (not noninteractive)
             (not (lispm-desktop-sidebar-current-view)))
    (lispm-desktop-sidebar-select lispm-desktop-startup-view)))

(defun lispm-desktop--reveal-for-auth ()
  "Show the initial frame for an interactive password prompt without `*scratch*'.
Replace `*scratch*' in the selected window with `lispm-desktop-empty-buffer'
before revealing the frame so neither the pre-prompt draw nor restoring the
window configuration after unlock exposes `*scratch*'."
  (let ((window (selected-window)))
    (when (and (window-live-p window)
               (equal (buffer-name (window-buffer window)) "*scratch*")
               (fboundp 'lispm-desktop-empty-buffer))
      (set-window-buffer window (lispm-desktop-empty-buffer))))
  (when (fboundp 'lispm-desktop-early-reveal-frame)
    (lispm-desktop-early-reveal-frame)))

(defun lispm-desktop--setup-desktop (first)
  "Set Emacs up as the desktop; FIRST is non-nil at the first start."
  (lispm-desktop-assistant-progress 0 4 "Preparing common packages")
  ;; First, so that whatever is fetched next goes through it.
  (lispm-desktop-setup-proxy)
  (lispm-desktop-setup-common-packages)
  (lispm-desktop-assistant-progress 1 4 "Setting up the desktop")
  (lispm-desktop-setup-tab-bar)
  (lispm-desktop-setup-clipboard)
  (lispm-desktop-setup-keymapping)
  (lispm-desktop-setup-interface)
  (lispm-desktop-setup-term)
  (lispm-desktop-setup-loading)
  (lispm-desktop-setup-platinum)
  (lispm-desktop-setup-sidebar)
  (lispm-desktop-popup-enable)
  (lispm-desktop-setup-apps)
  (lispm-desktop-setup-coherence)
  (lispm-desktop-setup-standalone)
  (lispm-desktop-setup-desktop)
  (lispm-desktop-setup-editor)
  (lispm-desktop-setup-workspaces)
  (lispm-desktop-setup-finder)
  (lispm-desktop-setup-browser)
  (lispm-desktop-setup-browser-places)
  (lispm-desktop-setup-settings)
  (lispm-desktop-setup-update)
  (lispm-desktop-setup-emacs)
  (lispm-desktop-setup-startup)
  (lispm-desktop-setup-app-windows)
  (lispm-desktop-setup-app-ui)
  (lispm-desktop-setup-console)
  (lispm-desktop-setup-needs)
  (lispm-desktop-setup-app-games)
  (lispm-desktop-setup-store)
  (lispm-desktop-setup-bundles)
  (lispm-desktop-setup-strip)
  (lispm-desktop-setup-guide)
  (setq lispm-desktop--set-up t)
  (add-variable-watcher 'lispm-desktop-theme #'lispm-desktop--theme-changed)
  (lispm-desktop-assistant-progress 2 4 "Setting up appearance and language")
  (lispm-desktop-setup-look)
  (lispm-desktop-setup-glass)
  (lispm-desktop-setup-i18n)
  (lispm-desktop-setup-langs)
  (lispm-desktop-setup-preview)
  (when (and (bound-and-true-p lispm-desktop-deps--fast-install-active)
             (fboundp 'lispm-desktop-deps-flush-deferred-compiles))
    (lispm-desktop-deps-flush-deferred-compiles t))
  (lispm-desktop-setup-ai)
  (lispm-desktop-setup-agent-list)
  (lispm-desktop-setup-shells)
  (lispm-desktop-assistant-progress 3 4 "Finishing setup")
  ;; LispM is set up first, so its agent comes first; but the
  ;; others are set up even when it cannot be, as offline at a
  ;; first start that would install it.
  (lispm-desktop-form-setup)
  (condition-case err
      (progn (lispm-desktop-setup-lispm)
             (lispm-desktop-setup-characters))
    (error (lispm-desktop-console-error
            "LispM"
            (lispm-desktop-tr "LispM's agents are not set up: %s"
                              (error-message-string err)))))
  ;; After LispM's own, whose backends the first opening moves into the store.
  ;; When started hidden for a standalone application, defer password prompts
  ;; until `window-setup-hook' (`lispm-desktop-standalone--hide-at-start') so
  ;; `redisplay' during `init.el' never maps the hidden desktop frame.
  (lispm-desktop-assistant-progress 3 4 "Preparing password protection")
  (let ((prepared (lispm-desktop-auth-prepare)))
    (lispm-desktop--remove-package-assistant-advice)
    (if prepared
        (unless (lispm-desktop-auth-started-hidden-p)
          (when (lispm-desktop-auth-will-prompt-p)
            (lispm-desktop--reveal-for-auth))
          (lispm-desktop-auth-setup))
      (when (lispm-desktop-auth-started-hidden-p)
        (lispm-desktop-auth-ensure))))
  (lispm-agents-setup-claude)
  (lispm-agents-setup-codex)
  ;; After the agents, whose sessions it reads; off unless asked for.
  (lispm-desktop-setup-kernel)
  ;; After init, so personal.el can still set `lispm-desktop-window-manager'.
  (add-hook 'window-setup-hook #'lispm-desktop-setup-exwm)
  (add-hook 'window-setup-hook #'lispm-desktop--show-startup-view)
  (when first
    (lispm-desktop--install-missing-fonts))
  (lispm-desktop-assistant-progress 4 4 "Synchronous setup finished"))

(defun lispm-desktop--setup-terminal ()
  "Set Emacs up as LispM's terminal: as `lispm-desktop--setup-desktop'
does but for the desktop itself, its windows' chrome, menu bar, sidebar,
Finder, applications, workspaces, agents' windows and guide.  The
proxy, the packages and keys, the language, the theme and LispM's agents
are set up as there; then the first frame becomes the terminal, see
`lispm-desktop-start-as--open-terminal'."
  (lispm-desktop-assistant-progress 0 3 "Preparing common packages")
  (lispm-desktop-setup-proxy)
  (lispm-desktop-setup-common-packages)
  (lispm-desktop-assistant-progress 1 3 "Setting up terminal and language")
  (lispm-desktop-setup-clipboard)
  (lispm-desktop-setup-keymapping)
  (lispm-desktop-setup-plain-interface)
  (lispm-desktop-setup-update)
  (lispm-desktop-setup-emacs)
  (lispm-desktop-setup-startup)
  (setq lispm-desktop--set-up t)
  (add-variable-watcher 'lispm-desktop-theme #'lispm-desktop--theme-changed)
  (lispm-desktop-setup-i18n)
  (lispm-desktop-setup-langs)
  (lispm-desktop-setup-preview)
  (lispm-desktop-assistant-progress 2 3 "Finishing setup")
  (lispm-desktop-form-setup)
  (condition-case err
      (lispm-desktop-setup-lispm)
    (error (lispm-desktop-console-error
            "LispM"
            (lispm-desktop-tr "LispM's agents are not set up: %s"
                              (error-message-string err)))))
  ;; After LispM's own, whose backends the first opening moves into the store.
  ;; Focus Mode is LispM itself: it declares even when Control Panels has
  ;; revoked the desktop's declaration.
  (lispm-desktop-assistant-progress 2 3 "Preparing password protection")
  (lispm-desktop--remove-package-assistant-advice)
  (lispm-desktop-auth-start-lispm)
  (lispm-desktop-store-startup t)
  (lispm-desktop-setup-kernel)
  (add-hook 'window-setup-hook #'lispm-desktop-start-as--open-terminal)
  (lispm-desktop-assistant-progress 3 3 "Synchronous setup finished"))

(defun lispm-desktop--remove-package-assistant-advice ()
  "Detach Setup Assistant advice from package archive operations."
  (advice-remove 'package-refresh-contents #'lispm-desktop-assistant--package-operation)
  (advice-remove 'package-install-from-archive #'lispm-desktop-assistant--package-operation))

(defun lispm-desktop--clear-startup-hooks ()
  "Remove deferred `window-setup-hook' functions and timers after aborted setup."
  (when (and (boundp 'lispm-desktop-update--timer)
             (timerp lispm-desktop-update--timer))
    (cancel-timer lispm-desktop-update--timer)
    (setq lispm-desktop-update--timer nil))
  (when (fboundp 'lispm-desktop-early-reveal-frame)
    (lispm-desktop-early-reveal-frame))
  (dolist (fn '(lispm-desktop-activate
                lispm-desktop--show-startup-view
                lispm-desktop-start-as--open-terminal
                lispm-desktop-setup-exwm
                lispm-desktop-startup--after-start
                lispm-desktop-strip-show
                lispm-desktop-guide-first-time
                lispm-desktop-platinum-sync-menu-bar
                lispm-desktop-standalone--hide-at-start))
    (remove-hook 'window-setup-hook fn)))

(defun lispm-desktop--retry-setup ()
  "Retry `lispm-desktop-setup' after interactive unlock or store reset."
  (when (and (lispm-desktop-setup) after-init-time)
    (when (and (stringp lispm-desktop-user-file)
               (file-exists-p lispm-desktop-user-file))
      (load lispm-desktop-user-file nil t))
    (require 'server)
    (unless (server-running-p)
      (server-start))
    (run-hooks 'window-setup-hook)))

(defun lispm-desktop-setup ()
  "Set Emacs up as lispm-desktop: as the desktop, or as LispM's terminal
when LispM starts as that, see `lispm-desktop-start-as'."
  (let ((as (lispm-desktop-setup-start-as))
        (first (setq lispm-desktop-first-start (lispm-desktop--first-start)))
        (previously-set-up lispm-desktop--set-up)
        (lispm-desktop-setup--in-progress t)
        (completed nil)
        (locked nil)
        (failure nil))
    ;; The first start's page stays up while LispM is set up, and goes
    ;; however that ends.
    (unwind-protect
        (condition-case err
            (progn
              (when (and (not noninteractive)
                         (fboundp 'lispm-desktop-deps-enable-fast-install))
                (lispm-desktop-deps-enable-fast-install))
              (advice-add 'package-refresh-contents :around #'lispm-desktop-assistant--package-operation)
              (advice-add 'package-install-from-archive :around #'lispm-desktop-assistant--package-operation)
              (if (eq as 'terminal)
                  (lispm-desktop--setup-terminal)
                (lispm-desktop--setup-desktop first))
              (setq completed t))
          (lispm-desktop-auth-cancelled
           (if (or noninteractive (daemonp))
               (signal (car err) (cdr err))
             (setq locked t)))
          (error
           (if (or noninteractive (daemonp))
               (signal (car err) (cdr err))
             (setq failure (or lispm-desktop-assistant--setup-stage
                               "Preparing installation")))))
      (unless completed
        (setq lispm-desktop--set-up previously-set-up)
        (lispm-desktop--clear-startup-hooks))
      (lispm-desktop--remove-package-assistant-advice)
      (when (and (bound-and-true-p lispm-desktop-deps--fast-install-active)
                 (fboundp 'lispm-desktop-deps-disable-fast-install))
        (lispm-desktop-deps-disable-fast-install))
      (lispm-desktop-assistant-close))
    (cond
     (locked
      (require 'lispm-desktop-installer-screen)
      (lispm-desktop-installer-screen-locked
       #'lispm-desktop--retry-setup
       #'lispm-desktop-auth-reset-store))
     (failure
      (require 'lispm-desktop-installer-screen)
      (lispm-desktop-installer-screen-fail failure)))
    completed))


(provide 'lispm-desktop)
;;; lispm-desktop.el ends here
