;;; herdrel.el --- Native Emacs frontend for Herdr Core -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Author: ChyuWei
;; Version: 0.2.1
;; URL: https://github.com/ChyuWei/herdrel
;; Keywords: terminals, tools, processes
;; Package-Requires: ((emacs "28.1") (ghostel "0.65.0"))

;;; Commentary:

;; Native Emacs frontend for Herdr Core (`hc connect').
;;
;; This top-level entry point loads the full `herdrel' package:
;; - `herdrel-core': terminal, group, machine and file operations
;; - `herdrel-session': connection, event subscriptions and recovery
;; - `herdrel-commands': general commands, buffer context and readers
;; - `herdrel-ui': terminal/machine list buffers and menus
;; - `herdrel-extras': compose, `project.el', bookmarks/desktop, mode-line,
;;   TRAMP, file upload, and optional Evil integration
;; - `herdrel-chat': Org chat views and the chat backend registry
;;
;; Autoloaded commands in `herdrel-session', `herdrel-commands', `herdrel-ui' and
;; `herdrel-extras' can also be invoked independently without loading this
;; umbrella file first.

;;; Code:

(require 'herdrel-core)
(require 'herdrel-commands)
(require 'herdrel-ui)
(require 'herdrel-chat)
(require 'herdrel-chat-backends)
(require 'herdrel-agent-commands)
(require 'herdrel-extras)

(provide 'herdrel)
;;; herdrel.el ends here
