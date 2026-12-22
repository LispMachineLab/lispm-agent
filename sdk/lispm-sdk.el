;;; lispm-sdk.el --- Unified LispM application SDK -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm
;; Version: 0.30.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: convenience, faces, tools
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

;; Unified application SDK for LispM applications, combining:
;; - `lispm-kit': command metadata, i18n, and declarative app shell.
;; - `lispm-ui': controls, forms, layout/split panes, tokens, icons,
;;   FRP, dialogs, and inline text span annotations.
;; - `lispm-prebuilt': SHA-256 verified native artifact lifecycle.
;; - `lispm-llm-provider': shared LLM backend config, async completion
;;   transport, and `lispm-ui-form' model setup dialog.
;;
;; Works in ordinary Emacs 30.1+ without any desktop shell or agent runtime.

;;; Code:

(require 'lispm-ui)
(require 'lispm-prebuilt)
(require 'lispm-llm-provider)

(provide 'lispm-sdk)
;;; lispm-sdk.el ends here
