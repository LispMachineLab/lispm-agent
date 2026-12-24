;;; lispm.el --- Compatibility facade for LispM Agent  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-agent
;; Version: 0.30.0
;; Package-Requires: ((emacs "30.1") (mcp "0.1") (eat "0.9") (lispm-ui "0.14.4") (lispm-auth "0.2.12") (lispm-kernel "0.11.2"))
;; Keywords: tools, ai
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

;; Backwards-compatible entrypoint for `lispm-agent'.
;; The LispM Agent layer's canonical feature is `lispm-agent'; this file
;; preserves `(require 'lispm)' and package metadata for existing setups.

;;; Code:

(require 'lispm-agent)

(provide 'lispm)
;;; lispm.el ends here
