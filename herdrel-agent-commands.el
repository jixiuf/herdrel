;;; herdrel-agent-commands.el --- Agent new/resume commands -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Backend-neutral commands for starting and resuming coding-agent
;; sessions through Herdr Core.  Agent-specific command construction
;; and session discovery live in registered backends; this layer only
;; prompts, sorts sessions and launches terminals.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'herdrel-core)
(require 'herdrel-commands)
(require 'herdrel-agent-backend)

(declare-function herdrel-chat-open-terminal "herdrel-chat" (address &optional backend))
(declare-function herdrel-chat--source-context "herdrel-chat" ())
(declare-function herdrel-chat--context-location "herdrel-chat" ())
(declare-function herdrel-chat--finish-session-switch "herdrel-chat" (source new-address))

(defun herdrel-agent--chat-context ()
  "Return (MACHINE . CWD) when the current buffer is a chat view, or nil."
  (when (fboundp 'herdrel-chat--context-location)
    (herdrel-chat--context-location)))

(defun herdrel-agent--chat-source ()
  "Return the current chat source context, unless cleanup is deferred."
  (when (and (not (and (boundp 'herdrel-chat--defer-session-cleanup)
                       (symbol-value 'herdrel-chat--defer-session-cleanup)))
             (fboundp 'herdrel-chat--source-context))
    (herdrel-chat--source-context)))

(defun herdrel-agent--finish-chat-switch (source address)
  "Clean up chat SOURCE after opening ADDRESS when applicable."
  (when (and source (fboundp 'herdrel-chat--finish-session-switch))
    (herdrel-chat--finish-session-switch source address)))

(defcustom herdrel-agent-open-chat t
  "When non-nil, open the Org chat view after starting or resuming an agent.
Set this to nil to keep the terminal view instead."
  :type 'boolean
  :group 'herdrel)

(defun herdrel-agent--backends (capability)
  "Return registered backends declaring CAPABILITY."
  (require 'herdrel-agent-backends)
  (cl-remove-if-not
   (lambda (entry)
     (and (consp entry)
          (herdrel-agent-backend-capability-p (cdr entry) capability)))
   herdrel-agent-backends))

(defun herdrel-agent-read-backend (capability)
  "Read an agent backend supporting CAPABILITY."
  (let ((entries (herdrel-agent--backends capability)))
    (unless entries
      (user-error "No agent backend supports %s" capability))
    (if (null (cdr entries))
        (caar entries)
      (let* ((alist (mapcar
                     (lambda (entry)
                       (let ((spec (cdr entry)))
                         (cons (or (plist-get spec :label) (car entry))
                               (car entry))))
                     entries))
             (label (completing-read
                     (format "Agent for %s: " capability) alist nil t)))
        (cdr (assoc label alist))))))

(defun herdrel-agent--backend-spec (backend capability)
  "Return backend spec for BACKEND after checking CAPABILITY."
  (require 'herdrel-agent-backends)
  (let ((spec (and (stringp backend) (herdrel-agent-backend-get backend))))
    (unless spec
      (user-error "Unknown agent backend: %S" backend))
    (unless (herdrel-agent-backend-capability-p spec capability)
      (user-error "Agent backend %s does not support %s" backend capability))
    spec))

(defun herdrel-agent--read-new-args ()
  "Read arguments for `herdrel-agent-new' using `herdrel-run' defaults."
  (herdrel-ensure-connected)
  (let* ((args (herdrel-read-run-args :line nil))
         (backend (herdrel-agent-read-backend 'new)))
    (list backend (nth 0 args) (nth 2 args) (nth 1 args) nil)))

(defun herdrel-agent--normalize-location (machine cwd)
  "Return (MACHINE . CWD) with local and TRAMP paths normalized.
A local tilde path is expanded.  A TRAMP CWD is stripped to its path on
the target machine; MACHINE is inferred from `herdrel-machine-tramp-alist'
when omitted."
  (let ((machine (herdrel--nonempty machine)))
    (if (and (stringp cwd) (file-remote-p cwd))
        (let* ((prefix (file-remote-p cwd))
               (mapped (herdrel--tramp-machine prefix))
               (target (or machine mapped)))
          (when (and target mapped (not (equal target mapped)))
            (user-error "TRAMP path %s maps to machine %s, not %s"
                        cwd mapped target))
          (unless target
            (user-error "TRAMP path %s needs a Core machine; configure `herdrel-machine-tramp-alist' or pass MACHINE"
                        cwd))
          (cons target (file-remote-p cwd 'localname)))
      (cons machine
            (if (and (not machine) (herdrel--nonempty cwd))
                (expand-file-name cwd)
              cwd)))))

(defun herdrel-agent--unique-terminal-name (base)
  "Return BASE or a numbered variant not used by any live Core terminal."
  (when (and (stringp base) (not (string-empty-p (string-trim base))))
    (let* ((base (string-trim base))
           (used (make-hash-table :test #'equal)))
      (dolist (record (herdrel-terminals :live t))
        (dolist (name (list (plist-get record :name)
                            (herdrel-terminal-field record 'name)))
          (when (and (stringp name) (not (string-empty-p name)))
            (puthash name t used))))
      (if (not (gethash base used))
          base
        (let ((n 2))
          (while (gethash (format "%s-%d" base n) used)
            (setq n (1+ n)))
          (format "%s-%d" base n))))))

(defun herdrel-agent--launch (command machine cwd group name task)
  "Launch COMMAND for an agent on MACHINE in CWD with GROUP, NAME and TASK.
COMMAND is a validated backend command plist.  Return the new Core
terminal address."
  (let* ((argv (plist-get command :argv))
         (line (plist-get command :line))
         (location (herdrel-agent--normalize-location
                    (or (plist-get command :machine) machine)
                    (or (plist-get command :cwd) cwd)))
         (machine (car location))
         (cwd (cdr location))
         (name (herdrel-agent--unique-terminal-name
                (or name (plist-get command :name))))
         (attach (not herdrel-agent-open-chat))
         (result
          (if argv
              (herdrel-create-terminal :on machine :cwd cwd
                                       :argv (vconcat argv)
                                       :name name :group group :task task
                                       :attach attach)
            (herdrel-create-terminal :on machine :cwd cwd
                                     :line line
                                     :name name :group group :task task
                                     :attach attach))))
    (car result)))

(defun herdrel-agent--terminal-settled-p (address &optional timeout)
  "Wait up to TIMEOUT seconds for Core state to report terminal ADDRESS."
  (let ((deadline (+ (float-time) (or timeout 2.0))))
    (while (and (not (herdrel-terminals :address address))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (herdrel-terminals :address address)))

(defun herdrel-agent--maybe-open-chat (address backend)
  "Open the chat view for ADDRESS using BACKEND when enabled.
A terminal view stays available when the backend cannot attach a chat."
  (when (and herdrel-agent-open-chat (stringp address))
    (condition-case err
        (herdrel-chat-open-terminal address backend)
      (error
       (if (and (string-match-p "Unknown terminal" (error-message-string err))
                (herdrel-agent--terminal-settled-p address))
           (condition-case err2
               (herdrel-chat-open-terminal address backend)
             (error
              (message "herdrel: opening terminal %s; chat view unavailable: %s"
                       address (error-message-string err2))
              (herdrel-open-terminal address)))
         (message "herdrel: opening terminal %s; chat view unavailable: %s"
                  address (error-message-string err))
         (herdrel-open-terminal address))))))

(defun herdrel-agent--open-terminal (address &optional backend)
  "Open ADDRESS as chat when enabled, otherwise as a terminal.
Optional BACKEND selects the chat backend directly."
  (if herdrel-agent-open-chat
      (condition-case err
          (herdrel-chat-open-terminal address backend)
        (error
         (message "herdrel: chat view unavailable for %s: %s"
                  address (error-message-string err))
         (herdrel-open-terminal address)))
    (herdrel-open-terminal address)))

;;;###autoload
(defun herdrel-agent-new (backend &optional machine cwd group name task)
  "Start a new agent session using BACKEND.
MACHINE nil means local execution; CWD nil uses Core's default
directory.  GROUP is an optional logical group, NAME an optional
terminal name, and TASK an optional initial message sent after launch.
Return the new Core terminal address."
  (interactive (herdrel-agent--read-new-args))
  (herdrel-ensure-connected)
  (let* ((source (herdrel-agent--chat-source))
         (location (herdrel-agent--normalize-location machine cwd))
         (machine (car location))
         (cwd (cdr location))
         (spec (herdrel-agent--backend-spec backend 'new))
         (ctx (list :backend backend :machine machine :cwd cwd))
         (command (herdrel-agent-backend-new-command
                   spec ctx (list :name name :group group :task task)))
         (address (herdrel-agent--launch command machine cwd group name task)))
    (herdrel-agent--maybe-open-chat address backend)
    (herdrel-agent--finish-chat-switch source address)
    address))

;;;###autoload
(defun herdrel-agent-resume-session (backend session)
  "Resume backend SESSION with BACKEND and return its Core terminal address.
When a live terminal is already attached to SESSION, open it instead
of starting a duplicate resume process."
  (herdrel-ensure-connected)
  (let* ((source (herdrel-agent--chat-source))
         (spec (herdrel-agent--backend-spec backend 'resume))
         (terminal (plist-get session :terminal))
         (address
          (if (and (stringp terminal)
                   (herdrel-terminals :address terminal :live t))
              (progn
                (herdrel-agent--open-terminal terminal backend)
                terminal)
            (let* ((location (herdrel-agent--normalize-location
                              (plist-get session :machine)
                              (plist-get session :cwd)))
                   (machine (car location))
                   (cwd (cdr location))
                   (ctx (list :backend backend :machine machine :cwd cwd))
                   (command (herdrel-agent-backend-resume-command
                             spec ctx session))
                   (launched (herdrel-agent--launch
                              command machine cwd nil nil nil)))
              (herdrel-agent--maybe-open-chat launched backend)
              launched))))
    (herdrel-agent--finish-chat-switch source address)
    address))

(defun herdrel-agent--sorted-sessions (sessions)
  "Return SESSIONS sorted by most recently updated first."
  (sort (copy-sequence sessions)
        (lambda (a b)
          (> (or (plist-get a :updated) 0)
             (or (plist-get b :updated) 0)))))

(defun herdrel-agent--session-completions (sessions)
  "Return a completion alist for generic SESSIONS."
  (mapcar
   (lambda (session)
     (let* ((id (or (plist-get session :id) ""))
            (title (or (plist-get session :title) ""))
            (cwd (or (plist-get session :cwd) ""))
            (state (or (plist-get session :state) ""))
            (label (format "%s  %s  [%s] %s"
                           id title state cwd)))
       (cons label session)))
   sessions))

(defcustom herdrel-agent-session-list-timeout 20
  "Seconds to wait for an interactive session-list request."
  :type 'number
  :group 'herdrel)

(defun herdrel-agent--list-sessions-sync (spec ctx)
  "List sessions for backend SPEC and CTX synchronously.
Return the same plist passed to the backend callback, or an :error plist
when the timeout expires."
  (let ((done nil)
        (result nil)
        (deadline (+ (float-time) herdrel-agent-session-list-timeout)))
    (herdrel-agent-backend-list-sessions
     spec ctx
     (lambda (value)
       (unless done
         (setq result value
               done t))))
    (while (and (not done) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (if done
        result
      (list :error
            (format "Timed out listing sessions after %s seconds"
                    herdrel-agent-session-list-timeout)))))

(defun herdrel-agent--read-resume-args ()
  "Read arguments for `herdrel-agent-resume' using run defaults.
By default the current workspace directory is used as the session
scope; a prefix argument lists sessions from all workspaces."
  (herdrel-ensure-connected)
  (let* ((all-workspaces (and current-prefix-arg t))
         (chat-context (herdrel-agent--chat-context))
         (context-machine (if chat-context
                              (car chat-context)
                            (herdrel-current-machine)))
         (context-cwd (if chat-context
                          (cdr chat-context)
                        (herdrel-current-directory)))
         (machine (if chat-context
                      (unless (eq context-machine 'local) context-machine)
                    (nth 0 (herdrel-read-run-args
                            :group nil :cwd nil :line nil :prompt-all nil))))
         (backend (herdrel-agent-read-backend 'resume))
         (cwd (unless all-workspaces
                (when (equal context-machine
                             (or (herdrel--nonempty machine) 'local))
                  context-cwd))))
    (list backend machine cwd all-workspaces)))

;;;###autoload
(defun herdrel-agent-resume (backend &optional machine cwd all-workspaces)
  "List resumable sessions for BACKEND on MACHINE and resume one.
By default list sessions for CWD's workspace; with ALL-WORKSPACES
non-nil list sessions from every workspace on MACHINE."
  (interactive (herdrel-agent--read-resume-args))
  (herdrel-ensure-connected)
  (let* ((location (herdrel-agent--normalize-location machine cwd))
         (machine (car location))
         (cwd (unless all-workspaces (cdr location)))
         (spec (herdrel-agent--backend-spec backend 'resume))
         (ctx (list :backend backend :machine machine :cwd cwd
                    :all-workspaces (and all-workspaces t)))
         (result (herdrel-agent--list-sessions-sync spec ctx))
         (error (plist-get result :error)))
    (if error
        (progn
          (message "herdrel: %s" error)
          nil)
      (let ((sessions (herdrel-agent--sorted-sessions
                       (or (plist-get result :sessions) nil))))
        (if (null sessions)
            (progn
              (message "herdrel: no sessions to resume for %s" backend)
              nil)
          (let* ((alist (herdrel-agent--session-completions sessions))
                 (choice (completing-read "Resume session: " alist nil t)))
            (when choice
              (herdrel-agent-resume-session
               backend (cdr (assoc choice alist))))))))))

(defun herdrel-agent--read-resume-last-args ()
  "Read arguments for `herdrel-agent-resume-last' using run defaults."
  (herdrel-ensure-connected)
  (let* ((chat-context (herdrel-agent--chat-context))
         (machine (if chat-context
                      (let ((context-machine (car chat-context)))
                        (unless (eq context-machine 'local) context-machine))
                    (nth 0 (herdrel-read-run-args
                            :group nil :cwd nil :line nil))))
         (backend (herdrel-agent-read-backend 'resume-last)))
    (list backend machine nil)))

;;;###autoload
(defun herdrel-agent-resume-last (backend &optional machine cwd)
  "Resume the latest session for BACKEND on MACHINE in CWD.
Return the new or attached Core terminal address."
  (interactive (herdrel-agent--read-resume-last-args))
  (herdrel-ensure-connected)
  (let* ((source (herdrel-agent--chat-source))
         (chat-context (herdrel-agent--chat-context))
         (context-machine (if chat-context
                              (car chat-context)
                            (herdrel-current-machine)))
         (context-cwd (if chat-context
                          (cdr chat-context)
                        (herdrel-current-directory)))
         (spec (herdrel-agent--backend-spec backend 'resume-last))
         (location (herdrel-agent--normalize-location
                    machine
                    (or cwd
                        (when (equal context-machine
                                     (or (herdrel--nonempty machine) 'local))
                          context-cwd))))
         (machine (car location))
         (cwd (cdr location))
         (ctx (list :backend backend :machine machine :cwd cwd))
         (command (herdrel-agent-backend-resume-last-command spec ctx))
         (address (herdrel-agent--launch command machine cwd nil nil nil)))
    (herdrel-agent--maybe-open-chat address backend)
    (herdrel-agent--finish-chat-switch source address)
    address))

(provide 'herdrel-agent-commands)
;;; herdrel-agent-commands.el ends here
