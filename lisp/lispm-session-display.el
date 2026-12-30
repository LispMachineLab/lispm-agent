;;; lispm-session-display.el --- Org transcript display and Merkle badges  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Inline Merkle `:TREE:'/`:COMMIT:' badge overlays, Org presentation
;; defaults, and initial subtree folding for session transcript buffers.

;;; Code:

(require 'org)
(require 'lispm-transcript)

(defvar lispm-session-mode)

(defvar-local lispm-session--merkle-overlays nil
  "Inline Merkle `:TREE:' badge overlays on `* Assistant' headings.")

(defvar-local lispm-session--display-tick nil
  "Text modification tick of the last Transcript view badge refresh.")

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
    (unless noninteractive
      (when (require 'org-indent nil t)
        (org-indent-mode 1))
      (when (fboundp 'font-lock-ensure)
        (font-lock-flush)))
    (lispm-session-refresh-merkle-badges)))

(defun lispm-session-refresh-display ()
  "Refresh inline Merkle badges and apply clean initial folding on Transcript view."
  (when (and (bound-and-true-p lispm-session-mode) (derived-mode-p 'org-mode))
    (unless (eql lispm-session--display-tick (buffer-chars-modified-tick))
      (lispm-session-refresh-merkle-badges)
      (setq lispm-session--display-tick (buffer-chars-modified-tick)))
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
