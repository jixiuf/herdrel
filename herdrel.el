;;; herdrel.el --- Native frontend for Herdr Core -*- lexical-binding: t; -*-

;; Copyright (C) 2026 ChyuWei
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Author: ChyuWei <weichangyuwcy@gmail.com>
;; Version: 0.2.2
;; URL: https://github.com/ChyuWei/herdrel
;; Keywords: terminals, tools, processes
;; Package-Requires: ((emacs "29.1") (ghostel "0.65.0") (jsonrpc "1.0.17"))

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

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
