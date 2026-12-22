;;; lispm-desktop-split-compat-test.el --- Tests for monorepo and 4-repo split resolution -*- lexical-binding: t; -*-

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

;; Verify that `lispm-desktop-deps--checkout-candidates' resolves all
;; LispM platform dependencies across both the unified monorepo layout
;; and the 4-repo split layout (`lispm-ui', `lispm-kernel',
;; `lispm-agent', `lispm-desktop').

;;; Code:

(require 'ert)
(require 'lispm-desktop-deps)
(require 'lispm-desktop-update-safety)

(ert-deftest lispm-desktop-deps-split-candidates-finder-bundled ()
  "Finder is discoverable both in monorepo and bundled inside standalone `lispm-desktop'."
  (let* ((spec (alist-get 'lispm-finder lispm-desktop-deps))
         (cands (lispm-desktop-deps--checkout-candidates spec "/tmp/sys/lispm-desktop/")))
    (should (member "/tmp/sys/lispm-desktop/builtin/finder" cands))
    (should (member "/tmp/sys/builtin/finder" cands))
    (should (member "/tmp/sys/lispm-finder" cands))))

(ert-deftest lispm-desktop-deps-split-candidates-auth-in-kernel ()
  "Auth is discoverable in monorepo, inside split `lispm-kernel/runtime/auth', and legacy `lispm-auth',
but never as a bare `lispm-kernel' directory without `runtime/auth'."
  (let* ((spec (alist-get 'lispm-auth lispm-desktop-deps))
         (cands (lispm-desktop-deps--checkout-candidates spec "/tmp/sys/lispm-desktop/")))
    (should (member "/tmp/sys/runtime/auth" cands))
    (should (member "/tmp/sys/lispm-kernel/runtime/auth" cands))
    (should (member "/tmp/sys/lispm-auth" cands))
    (should-not (member "/tmp/sys/lispm-kernel" cands))))

(ert-deftest lispm-desktop-update-safety-finds-bundled-finder-and-split-auth ()
  "Update safety preflight resolves bundled Finder and split Auth under `lispm-kernel/runtime/auth'."
  (let* ((root (make-temp-file "lispm-split-safety-" t))
         (desktop-dir (expand-file-name "sys/lispm-desktop/" root))
         (finder-file (expand-file-name "builtin/finder/lispm-finder.el" desktop-dir))
         (auth-file (expand-file-name "sys/lispm-kernel/runtime/auth/lispm-auth.el" root)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory finder-file) t)
          (make-directory (file-name-directory auth-file) t)
          (with-temp-file finder-file (insert ";;; lispm-finder.el --- test -*- lexical-binding: t; -*-\n"))
          (with-temp-file auth-file (insert ";;; lispm-auth.el --- test -*- lexical-binding: t; -*-\n"))
          (let ((load-path nil)
                (package-alist nil))
            (should (equal (lispm-desktop-update-safety--main
                            'lispm-finder (alist-get 'lispm-finder lispm-desktop-deps) desktop-dir)
                           finder-file))
            (should (equal (lispm-desktop-update-safety--main
                            'lispm-auth (alist-get 'lispm-auth lispm-desktop-deps) desktop-dir)
                           auth-file))))
      (delete-directory root t))))

(ert-deftest lispm-desktop-deps-split-candidates-ui-kernel-agent ()
  "UI, Kernel, and Agent resolve cleanly in both monorepo and sibling 4-repo checkouts."
  (let ((ui (lispm-desktop-deps--checkout-candidates
             (alist-get 'lispm-ui lispm-desktop-deps) "/tmp/sys/lispm-desktop/"))
        (kernel (lispm-desktop-deps--checkout-candidates
                 (alist-get 'lispm-kernel lispm-desktop-deps) "/tmp/sys/lispm-desktop/"))
        (agent (lispm-desktop-deps--checkout-candidates
                (alist-get 'lispm lispm-desktop-deps) "/tmp/sys/lispm-desktop/")))
    (should (member "/tmp/sys/sdk" ui))
    (should (member "/tmp/sys/lispm-ui" ui))
    (should (member "/tmp/sys/runtime/kernel/lisp" kernel))
    (should (member "/tmp/sys/lispm-kernel/runtime/kernel/lisp" kernel))
    (should (member "/tmp/sys/lispm-kernel/lisp" kernel))
    (should (member "/tmp/sys/agent/lisp" agent))
    (should (member "/tmp/sys/lispm-agent/lisp" agent))
    (should (member "/tmp/sys/lispm-agent/agent/lisp" agent))))

(provide 'lispm-desktop-split-compat-test)
;;; lispm-desktop-split-compat-test.el ends here
