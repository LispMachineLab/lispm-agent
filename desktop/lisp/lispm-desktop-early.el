;;; lispm-desktop-early.el --- Transition shim for split lispm-desktop -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(let* ((this-dir (file-name-directory (or load-file-name buffer-file-name)))
       (target (expand-file-name "../../../lispm-desktop/lisp/lispm-desktop-early.el" this-dir)))
  (if (file-readable-p target)
      (load target nil 'nomessage)
    (provide 'lispm-desktop-early)))
;;; lispm-desktop-early.el ends here
