;;; lispm-office-selection.el --- Member selection across Office views  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; A text cursor belongs to its window.  While the buffer contains only an
;; image, keep these cursors by member key so resizing cannot redirect an
;; action to the desk last used in another window.

;;; Code:

(require 'cl-lib)
(require 'seq)

(defvar-local lispm-office-selection--panes nil
  "Saved (WINDOW CURSOR START) entries for the most recent text view.
Each anchor is a (KEY . OFFSET) pair, or nil for an inert heading.")

(defvar-local lispm-office-selection--rows nil
  "Member keys mapped to the first character of their current text row.")

(defun lispm-office-selection--anchor (pos)
  "Return the member and offset at POS, or nil on a heading."
  (when-let* ((key (get-text-property pos 'lispm-office-key)))
    (save-excursion
      (goto-char pos)
      (cons key (- pos (line-beginning-position))))))

(defun lispm-office-selection-capture ()
  "Remember each window's member and viewport before replacing the rows."
  (setq lispm-office-selection--panes
        (mapcar (lambda (window)
                  (list window
                        (lispm-office-selection--anchor (window-point window))
                        (lispm-office-selection--anchor (window-start window))))
                (get-buffer-window-list (current-buffer) nil t))
        lispm-office-selection--rows nil))

(defun lispm-office-selection-graphic-key (default)
  "Return this pane's saved member in the graphical view, or DEFAULT.
An explicitly empty cursor stays empty, even if another pane has a member."
  (pcase (assq (selected-window) lispm-office-selection--panes)
    (`(,_ ,cursor ,_) (car cursor))
    (_ default)))

(defun lispm-office-selection-choose (key previous)
  "Select KEY in the active pane, leaving new sibling panes on PREVIOUS."
  ;; When a split starts in SVG there may be no text anchors at all.
  ;; Snapshot every pane before the shared image changes its selection.
  (setq lispm-office-selection--panes
        (cl-loop for window in (get-buffer-window-list (current-buffer) nil t)
                 for saved = (alist-get window lispm-office-selection--panes)
                 for (cursor start) = saved
                 for member = (if (eq window (selected-window)) key
                                (if saved (car cursor) previous))
                 collect (list window
                               (if (equal member (car cursor)) cursor (cons member 0))
                               start))))

(defun lispm-office-selection-desks (plan room-id)
  "Return the desks in ROOM-ID, or all desks in PLAN for the overview."
  (let ((scope (if room-id
                   (seq-find (lambda (room) (equal room-id (plist-get room :id)))
                             (plist-get plan :rooms))
                 plan)))
    (plist-get scope :nodes)))

(defun lispm-office-selection-prune (nodes)
  "Forget closed panes and clear saved members missing from NODES."
  (setq lispm-office-selection--panes
        (cl-loop for (window cursor start) in lispm-office-selection--panes
                 when (and (window-live-p window)
                           (eq (window-buffer window) (current-buffer)))
                 collect (list window
                               (and (seq-find (lambda (node)
                                                (equal (car cursor) (plist-get node :key)))
                                              nodes)
                                    cursor)
                               start))))

(defun lispm-office-selection--index ()
  "Index the newly drawn rows for constant-time cursor and highlight changes."
  (let ((rows (make-hash-table :test #'equal))
        (pos (point-min)))
    (while (< pos (point-max))
      (when-let* ((key (get-text-property pos 'lispm-office-key)))
        (puthash key pos rows))
      (setq pos (next-single-property-change pos 'lispm-office-key nil (point-max))))
    rows))

(defun lispm-office-selection--position (anchor)
  "Resolve ANCHOR in the new rows, falling back to the inert title."
  (if-let* ((begin (gethash (car anchor) lispm-office-selection--rows)))
      (save-excursion
        (goto-char begin)
        (min (+ begin (cdr anchor)) (line-end-position)))
    (point-min)))

(defun lispm-office-selection-restore (selected column)
  "Restore the saved windows and select SELECTED at COLUMN in the active pane."
  (setq lispm-office-selection--rows (lispm-office-selection--index))
  (let ((active (cons selected column)))
    (dolist (window (get-buffer-window-list (current-buffer) nil t))
      (pcase-let ((`(,cursor ,start)
                   (or (alist-get window lispm-office-selection--panes)
                       (list (cons selected 0) nil))))
        (if (eq window (selected-window))
            (when (equal selected (car cursor))
              (setq active cursor))
          (set-window-point window (lispm-office-selection--position cursor)))
        (when start
          (set-window-start window (lispm-office-selection--position start) t))))
    (goto-char (lispm-office-selection--position active)))
  (setq lispm-office-selection--panes nil))

(defun lispm-office-selection--mark (key active)
  "Set the text arrow and face for KEY according to ACTIVE."
  (when-let* ((begin (gethash key lispm-office-selection--rows)))
    (goto-char begin)
    ;; The scene renderer prefixes each desk with a one-character marker.
    ;; Replace it in place to preserve the keymap, point and window markers.
    (subst-char-in-region begin (1+ begin) (if active ?\s ?>) (if active ?> ?\s) t)
    (put-text-property begin (1+ (line-end-position)) 'face (and active 'highlight))))

(defun lispm-office-selection-highlight (before after)
  "Move the text selection from BEFORE to AFTER without rebuilding the scene."
  (save-excursion
    (save-restriction
      (widen)
      (with-silent-modifications
        (lispm-office-selection--mark before nil)
        (lispm-office-selection--mark after t)))))

(provide 'lispm-office-selection)
;;; lispm-office-selection.el ends here
