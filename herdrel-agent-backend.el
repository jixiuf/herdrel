;;; herdrel-agent-backend.el --- Agent backend registry and transport -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Agent backends register themselves here.  A backend describes how
;; to recognize its terminals, launch or resume sessions, and fetch
;; finished transcripts and in-progress turns through Core's
;; asynchronous RPC.  Chat views and agent commands know only this
;; interface.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'herdrel-core)
(require 'herdrel-rpc)

(defcustom herdrel-agent-backend-send-timeout 90
  "Default seconds to wait for Core terminal input delivery."
  :type 'number
  :group 'herdrel)

(defvar herdrel-agent-backends nil
  "Alist of (NAME . SPEC) agent backends.
SPEC is a plist with :match, :fetch, optional :live,
:on-core-event, :send, :keys, :prompt, :answer, :open, :close,
:list-sessions, :new-command, :resume-command, :resume-last-command and
:capabilities functions/values.  :open and :close receive CTX when a
session is opened or released.  :send receives (CTX TEXT ON-SUCCESS
ON-ERROR ON-TIMEOUT); :keys receives (CTX KEYS ON-SUCCESS ON-ERROR
ON-TIMEOUT).  :prompt receives (CTX RECORD) and returns a structured
blocked prompt plist or nil.  :answer receives (CTX ANSWER ON-SUCCESS
ON-ERROR ON-TIMEOUT), where ANSWER has :prompt, :selected numbers and
:text.  :list-sessions receives (CTX CALLBACK), where CTX may carry :cwd and
:all-workspaces for workspace scoping, and calls CALLBACK with a plist
`(:ok t :sessions SESSIONS)' or `(:error TEXT)'; each session plist has
:backend, :id, :title, :machine, :cwd, :updated, :state (`saved' or
`live'), :live, optional :pid and :terminal, and an opaque :ref.
:new-command receives (CTX OPTS), :resume-command receives (CTX SESSION)
and :resume-last-command receives (CTX), each returning a command plist
with :line or :argv (and optional :name, :cwd or :machine).
Declare :new, :resume, :resume-last and :list-sessions in
:capabilities when provided.")

(defun herdrel-agent-backend-register (name spec)
  "Register agent backend NAME with SPEC.
Replaces an existing backend with the same NAME."
  (setf (alist-get name herdrel-agent-backends nil nil #'equal) spec))

(defun herdrel-agent-backend-get (name)
  "Return the SPEC registered for backend NAME, or nil."
  (cdr (assoc name herdrel-agent-backends)))

(defun herdrel-agent-backend-for-terminal (record)
  "Return (NAME . SPEC) for the first backend matching terminal RECORD.
Return nil when no registered backend recognizes RECORD."
  (cl-find-if
   (lambda (entry)
     (let ((match (plist-get (cdr entry) :match)))
       (and (functionp match)
            (ignore-errors (funcall match record)))))
   herdrel-agent-backends))

(defun herdrel-agent-backend-capability-p (spec capability)
  "Return non-nil when backend SPEC declares CAPABILITY.
CAPABILITY may be a keyword such as :new or a symbol such as `new'."
  (let ((key (if (keywordp capability)
                 capability
               (intern (format ":%s" capability)))))
    (plist-get (plist-get spec :capabilities) key)))

(defun herdrel-agent-backend-shell-quote (text)
  "Quote TEXT for a POSIX shell."
  (concat "'" (replace-regexp-in-string "'" "'\\''" text t t) "'"))

(defun herdrel-agent-backend-login-argv (cwd command)
  "Return argv running COMMAND via the login shell after cd to CWD.
CWD may be nil or empty to keep Core's working directory."
  (let ((line (if (and (stringp cwd) (not (string-empty-p cwd)))
                  (concat "cd " (herdrel-agent-backend-shell-quote cwd)
                          " && " command)
                command)))
    (list "sh" "-c"
          "exec \"${SHELL:-/bin/sh}\" -lc \"$1\" </dev/null"
          "sh" line)))

(defun herdrel-agent-backend-new-command (spec ctx opts)
  "Return the launch command plist for backend SPEC with context CTX.
OPTS is a plist of launch options passed to the backend."
  (let ((fn (plist-get spec :new-command)))
    (unless (functionp fn)
      (user-error "Agent backend does not support starting new sessions"))
    (herdrel-agent-backend--validate-command (funcall fn ctx opts))))

(defun herdrel-agent-backend-resume-command (spec ctx session)
  "Return the resume command plist for backend SPEC, CTX and SESSION."
  (let ((fn (plist-get spec :resume-command)))
    (unless (functionp fn)
      (user-error "Agent backend does not support resuming sessions"))
    (herdrel-agent-backend--validate-command (funcall fn ctx session))))

(defun herdrel-agent-backend-resume-last-command (spec ctx)
  "Return the resume-last command plist for backend SPEC and CTX."
  (let ((fn (plist-get spec :resume-last-command)))
    (unless (functionp fn)
      (user-error "Agent backend does not support resuming the last session"))
    (herdrel-agent-backend--validate-command (funcall fn ctx))))

(defun herdrel-agent-backend--validate-command (command)
  "Validate backend COMMAND plist and return it."
  (unless (and (listp command)
               (let ((argv (plist-get command :argv))
                     (line (plist-get command :line)))
                 (or (and (or (vectorp argv) (listp argv))
                          (> (length argv) 0)
                          (cl-every #'stringp argv))
                     (and (stringp line) (not (string-empty-p line))))))
    (error "Backend returned an invalid command plist: %S" command))
  command)

(defun herdrel-agent-backend-list-sessions (spec ctx callback)
  "List resumable sessions for backend SPEC and CTX via CALLBACK."
  (let ((fn (plist-get spec :list-sessions)))
    (unless (functionp fn)
      (user-error "Agent backend does not support listing sessions"))
    (funcall fn ctx callback)))

(defun herdrel-agent-backend-decode (value)
  "Decode base64 string VALUE as UTF-8 text, or return nil."
  (when (stringp value)
    (condition-case nil
        (decode-coding-string (base64-decode-string value) 'utf-8)
      (error nil))))

(defun herdrel-agent-backend-send-text-async
    (ctx text on-success on-error on-timeout &optional force)
  "Send TEXT for CTX asynchronously through Core `terminal.send'.
ON-SUCCESS, ON-ERROR and ON-TIMEOUT receive the async outcomes.
When FORCE is non-nil, pass `:force t' to Core."
  (herdrel-ensure-connected)
  (let ((params (list :terminal (plist-get ctx :address)
                      :text text)))
    (when force
      (setq params (plist-put params :force t)))
    (herdrel-rpc-async-request
     herdrel--conn 'terminal.send params
     :success-fn on-success
     :error-fn on-error
     :timeout-fn on-timeout
     :timeout (or (plist-get ctx :send-timeout)
                  herdrel-agent-backend-send-timeout))))

(defun herdrel-agent-backend-send-keys-async
    (ctx keys on-success on-error on-timeout)
  "Send KEYS for CTX asynchronously through Core `terminal.keys'.
ON-SUCCESS, ON-ERROR and ON-TIMEOUT receive the async outcomes."
  (herdrel-ensure-connected)
  (herdrel-rpc-async-request
   herdrel--conn 'terminal.keys
   (list :terminal (plist-get ctx :address)
         :keys (vconcat keys))
   :success-fn on-success
   :error-fn on-error
   :timeout-fn on-timeout
   :timeout (or (plist-get ctx :send-timeout)
                herdrel-agent-backend-send-timeout)))

(defun herdrel-agent-backend-exec-result (result)
  "Convert machine.exec RESULT plist to a decoded plist, or nil.
The `:truncated' and `:timed-out' flags are preserved for callers that
need to detect Core output limits or timeouts."
  (when (listp result)
    (list :code (plist-get result :code)
          :stdout (herdrel-agent-backend-decode (plist-get result :stdout))
          :stderr (herdrel-agent-backend-decode (plist-get result :stderr))
          :truncated (eq (plist-get result :truncated) t)
          :timed-out (eq (plist-get result :timed_out) t))))

(defun herdrel-agent-backend-exec (ctx argv callback)
  "Run ARGV through Core's `machine.exec' for chat context CTX.
CTX has :machine and :cwd.  CALLBACK receives a decoded plist with
:code, :stdout and :stderr, or nil on transport failure/timeout."
  (let ((machine (plist-get ctx :machine))
        (cwd (plist-get ctx :cwd))
        (delivered nil))
    (cl-flet ((deliver (result)
                (unless delivered
                  (setq delivered t)
                  (funcall callback result))))
      (condition-case err
          (let ((params (list :argv (vconcat argv) :timeout 15)))
            (when machine (setq params (plist-put params :on machine)))
            (when cwd (setq params (plist-put params :cwd cwd)))
            (herdrel-ensure-connected)
            (herdrel-rpc-async-request
             herdrel--conn 'machine.exec params
             :timeout 15
             :success-fn (lambda (result)
                           (deliver (herdrel-agent-backend-exec-result result)))
             :error-fn (lambda (_error) (deliver nil))
             :timeout-fn (lambda () (deliver nil))))
        (error
         (if delivered
             (signal (car err) (cdr err))
           (deliver nil)))))))

(defun herdrel-agent-backend-exec-login (ctx command callback)
  "Run shell COMMAND through the login shell for chat context CTX.
CALLBACK is passed to `herdrel-agent-backend-exec'."
  (herdrel-agent-backend-exec
   ctx (herdrel-agent-backend-login-argv (plist-get ctx :cwd) command)
   callback))

(provide 'herdrel-agent-backend)
;;; herdrel-agent-backend.el ends here
