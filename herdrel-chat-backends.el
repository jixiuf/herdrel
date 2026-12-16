;;; herdrel-chat-backends.el --- Bundled chat backend registration -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Loads the chat backends bundled with Herdrel.  The agent-agnostic
;; chat core (`herdrel-chat') depends only on `herdrel-chat-backend';
;; this file is the single place that loads concrete backends.

;;; Code:

(require 'herdrel-chat-backend)
(require 'herdrel-chat-fx)

(provide 'herdrel-chat-backends)
;;; herdrel-chat-backends.el ends here
