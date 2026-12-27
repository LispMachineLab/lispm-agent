;;; lispm-test.el --- Compatibility umbrella for lispm ERT tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Loads shared test fixtures (`lispm-test-helpers') and the modular
;; sub-suites historically aggregated by `lispm-test.el'.  Domain tests
;; split from this file are loaded directly by `Makefile'.

;;; Code:

(require 'lispm-test-helpers)
(require 'lispm-collab-async-test)
(require 'lispm-roster-test)
(require 'lispm-agents-work-test)
(require 'lispm-roster-details-test)
(require 'lispm-roster-bridge-test)
(require 'lispm-roster-runtime-test)
(require 'lispm-roster-event-test)
(require 'lispm-agents-session-metadata-test)
(require 'lispm-agents-session-order-test)
(require 'lispm-agents-archive-tree-test)
(require 'lispm-native-session-order-test)
(require 'lispm-terminal-session-order-test)
(require 'lispm-batch-test)

(provide 'lispm-test)
;;; lispm-test.el ends here
