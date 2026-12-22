;;; early-init.el --- Transition shim for split lispm-desktop -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(let* ((this-dir (file-name-directory (or load-file-name buffer-file-name)))
       (target (expand-file-name "../../lispm-desktop/early-init.el" this-dir)))
  (when (file-readable-p target)
    (load target nil 'nomessage)))
;;; early-init.el ends here
