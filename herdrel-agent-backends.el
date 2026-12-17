;;; herdrel-agent-backends.el --- Bundled agent backend registration -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Loads the agent backends bundled with Herdrel.  Chat core
;; (`herdrel-chat-session' and `herdrel-chat') and agent commands
;; depend only on `herdrel-agent-backend'; this file is the single
;; place that loads concrete backends.

;;; Code:

(require 'herdrel-agent-backend)
(require 'herdrel-agent-fx)

(provide 'herdrel-agent-backends)
;;; herdrel-agent-backends.el ends here
