;;; lispm-session-display.el --- Org transcript display and Merkle badges  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Inline Merkle `:TREE:'/`:COMMIT:' badge overlays, Org presentation
;; defaults, and initial subtree folding for session transcript buffers.

;;; Code:

(require 'org)
(require 'seq)
(require 'lispm-transcript)

(defvar lispm-session-mode)
(defvar lispm-interface)

(defcustom lispm-session-defer-link-modules t
  "Defer Gnus, DocView and Eww link support in hidden chat transcripts.
These optional Org integrations can load mail and browser packages
before the first chat is displayed.  The Transcript view and ordinary
Org visits still load the configured modules.  Set this to nil if your
`org-mode-hook' needs those link handlers even in a hidden transcript."
  :type 'boolean
  :group 'lispm)

(defconst lispm-session--link-modules '(ol-gnus ol-docview ol-eww)
  "Bundled links whose mail, document and browser backends can wait.")

(defun lispm-session-find-transcript-file (file)
  "Visit session FILE without selecting it and return its buffer.
In chat, let Org initialize user extensions and run hooks as usual,
deferring only expensive, display-specific link integrations.  Keep
Org's completion flag scoped to this visit so the next visible Org
buffer can initialize the complete module list."
  (if (and lispm-session-defer-link-modules
           (eq (bound-and-true-p lispm-interface) 'chat)
           (not org-modules-loaded)
           (seq-intersection org-modules lispm-session--link-modules))
      (let ((org-modules-loaded nil)
            (org-modules (seq-difference org-modules lispm-session--link-modules)))
        (find-file-noselect file))
    (find-file-noselect file)))

(defvar-local lispm-session--merkle-overlays nil
  "Inline Merkle `:TREE:' badge overlays on `* Assistant' headings.")

(defvar-local lispm-session--display-tick nil
  "Text modification tick of the last Transcript view badge refresh.")

(defvar-local lispm-session--display-ready nil
  "Non-nil after enabling display-only Org features for this buffer.")

(defvar-local lispm-session--folded-once nil
  "Non-nil after initial clean folding has run in this Org transcript.")

(defun lispm-session-clear-merkle-badges ()
  "Remove all inline Merkle `:TREE:' badge overlays in the current buffer."
  (mapc #'delete-overlay lispm-session--merkle-overlays)
  (setq lispm-session--merkle-overlays nil
        lispm-session--display-tick nil))

(defun lispm-session-refresh-merkle-badges ()
  "Render inline `◈ <oid>' badges on `* Assistant' headings with `:TREE:'."
  (when (and (bound-and-true-p lispm-session-mode) (derived-mode-p 'org-mode))
    (lispm-session-clear-merkle-badges)
    (save-excursion
      (save-restriction
        (widen)
        (dolist (sec (lispm-transcript-sections))
          (let* ((start (plist-get sec :start))
                 (kind (plist-get sec :kind))
                 (tree (org-entry-get start "TREE"))
                 (commit (org-entry-get start "COMMIT"))
                 (parents (org-entry-get start "PARENTS"))
                 (oid (or (and (stringp commit) (>= (length commit) 8) commit)
                          (and (stringp tree) (>= (length tree) 8) tree))))
            (when (and oid (or (eq kind 'assistant) parents))
              (goto-char start)
              (let* ((eol (line-end-position))
                     (ov (make-overlay eol eol nil t nil))
                     (short (substring oid 0 8))
                     (glyph (if parents "⑂" "◈"))
                     (face (if parents
                               '(:inherit font-lock-keyword-face :weight semi-bold)
                             '(:inherit font-lock-type-face :weight semi-bold))))
                (overlay-put ov 'lispm-merkle-badge t)
                (overlay-put ov 'after-string
                             (propertize (format "  %s %s" glyph short)
                                         'face face
                                         'help-echo (if parents
                                                        (format "Merkle merge %s (parents: %s)" oid parents)
                                                      (format "Merkle snapshot %s (C-u C-c C-x f to fork isolated)" oid))))
                (push ov lispm-session--merkle-overlays)))))))))

(defun lispm-session--prepare-org-display ()
  "Initialize Org display features once and refresh stale badges.
A chat can keep its transcript hidden for its whole lifetime.  Avoid
loading unused Org modules or registering that buffer with the global
Org indentation scanner until a window actually needs the transcript."
  (unless lispm-session--display-ready
    (org-load-modules-maybe)
    (unless noninteractive
      (when (require 'org-indent nil t)
        (org-indent-mode 1))
      (when (fboundp 'font-lock-ensure)
        (font-lock-flush)))
    (setq lispm-session--display-ready t))
  (unless (eql lispm-session--display-tick (buffer-chars-modified-tick))
    (lispm-session-refresh-merkle-badges)
    (setq lispm-session--display-tick (buffer-chars-modified-tick))))

(defun lispm-session-refresh-visible-badges (&optional window)
  "Prepare this transcript when WINDOW begins showing it.
A local window change hook also runs for the outgoing buffer.  Ignore
those calls.  With no WINDOW, check all frames after activation or save."
  (when (and (bound-and-true-p lispm-session-mode) (derived-mode-p 'org-mode)
             (if window
                 (eq (window-buffer window) (current-buffer))
               (get-buffer-window (current-buffer) t)))
    (save-match-data (lispm-session--prepare-org-display))))

(defun lispm-session-configure-org-display ()
  "Apply clean, readable Org-mode presentation settings for transcripts."
  (when (derived-mode-p 'org-mode)
    (setq-local org-hide-emphasis-markers t
                org-hide-leading-stars t
                org-pretty-entities t
                org-ellipsis " ▾"
                org-src-fontify-natively t
                org-fontify-quote-and-verse-blocks t
                line-spacing 0.15)
    (visual-line-mode 1)
    (when (bound-and-true-p display-line-numbers-mode)
      (display-line-numbers-mode -1))
    (lispm-session-refresh-visible-badges)))

(defun lispm-session-refresh-display ()
  "Refresh inline Merkle badges and apply clean initial folding on Transcript view."
  (when (and (bound-and-true-p lispm-session-mode) (derived-mode-p 'org-mode))
    (lispm-session--prepare-org-display)
    (when (and (not noninteractive) (not lispm-session--folded-once))
      (setq lispm-session--folded-once t)
      (save-excursion
        (save-restriction
          (widen)
          (dolist (sec (lispm-transcript-sections))
            (when (eq (plist-get sec :kind) 'system)
              (goto-char (plist-get sec :start))
              (ignore-errors (org-fold-hide-subtree)))))))))

(provide 'lispm-session-display)
;;; lispm-session-display.el ends here
