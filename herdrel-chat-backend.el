;;; herdrel-chat-backend.el --- Chat backend registry and transport -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Agent-specific chat backends register themselves here.  A backend
;; describes how to recognize its terminals and how to fetch finished
;; transcripts and in-progress turns through Core's asynchronous RPC.
;; The chat view and session manager know only this interface.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'herdrel-core)
(require 'herdrel-rpc)

(defcustom herdrel-chat-backend-send-timeout 90
  "Default seconds to wait for Core terminal input delivery."
  :type 'number
  :group 'herdrel)

(defvar herdrel-chat-backends nil
  "Alist of (NAME . SPEC) chat backends.
SPEC is a plist with :match, :fetch, optional :live,
:on-core-event, :send, :keys, :prompt, :answer, :open, :close and
:capabilities functions/values.  :open and :close receive CTX when a
session is opened or released.  :send receives (CTX TEXT ON-SUCCESS
ON-ERROR ON-TIMEOUT); :keys receives (CTX KEYS ON-SUCCESS ON-ERROR
ON-TIMEOUT).  :prompt receives (CTX RECORD) and returns a structured
blocked prompt plist or nil.  :answer receives (CTX ANSWER ON-SUCCESS
ON-ERROR ON-TIMEOUT), where ANSWER has :prompt, :selected numbers and
:text.")

(defun herdrel-chat-backend-register (name spec)
  "Register chat backend NAME with SPEC.
Replaces an existing backend with the same NAME."
  (setf (alist-get name herdrel-chat-backends nil nil #'equal) spec))

(defun herdrel-chat-backend-get (name)
  "Return the SPEC registered for backend NAME, or nil."
  (cdr (assoc name herdrel-chat-backends)))

(defun herdrel-chat-backend-for-terminal (record)
  "Return (NAME . SPEC) for the first backend matching terminal RECORD.
Return nil when no registered backend recognizes RECORD."
  (cl-find-if
   (lambda (entry)
     (let ((match (plist-get (cdr entry) :match)))
       (and (functionp match)
            (ignore-errors (funcall match record)))))
   herdrel-chat-backends))

(defun herdrel-chat-backend-capability-p (spec capability)
  "Return non-nil when backend SPEC declares CAPABILITY."
  (plist-get (plist-get spec :capabilities) capability))

(defun herdrel-chat-backend-shell-quote (text)
  "Quote TEXT for a POSIX shell."
  (concat "'" (replace-regexp-in-string "'" "'\\''" text t t) "'"))

(defun herdrel-chat-backend-login-argv (cwd command)
  "Return argv running COMMAND via the login shell after cd to CWD.
CWD may be nil or empty to keep Core's working directory."
  (let ((line (if (and (stringp cwd) (not (string-empty-p cwd)))
                  (concat "cd " (herdrel-chat-backend-shell-quote cwd)
                          " && " command)
                command)))
    (list "sh" "-c"
          "exec \"${SHELL:-/bin/sh}\" -lc \"$1\" </dev/null"
          "sh" line)))

(defun herdrel-chat-backend-decode (value)
  "Decode base64 string VALUE as UTF-8 text, or return nil."
  (when (stringp value)
    (condition-case nil
        (decode-coding-string (base64-decode-string value) 'utf-8)
      (error nil))))

(defun herdrel-chat-backend-send-text-async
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
                  herdrel-chat-backend-send-timeout))))

(defun herdrel-chat-backend-send-keys-async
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
                herdrel-chat-backend-send-timeout)))

(defun herdrel-chat-backend-exec-result (result)
  "Convert machine.exec RESULT plist to a decoded plist, or nil."
  (when (listp result)
    (list :code (plist-get result :code)
          :stdout (herdrel-chat-backend-decode (plist-get result :stdout))
          :stderr (herdrel-chat-backend-decode (plist-get result :stderr))
          :timed-out (plist-get result :timed_out))))

(defun herdrel-chat-backend-exec (ctx argv callback)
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
                           (deliver (herdrel-chat-backend-exec-result result)))
             :error-fn (lambda (_error) (deliver nil))
             :timeout-fn (lambda () (deliver nil))))
        (error
         (if delivered
             (signal (car err) (cdr err))
           (deliver nil)))))))

(defun herdrel-chat-backend-exec-login (ctx command callback)
  "Run shell COMMAND through the login shell for chat context CTX.
CALLBACK is passed to `herdrel-chat-backend-exec'."
  (herdrel-chat-backend-exec
   ctx (herdrel-chat-backend-login-argv (plist-get ctx :cwd) command)
   callback))

(provide 'herdrel-chat-backend)
;;; herdrel-chat-backend.el ends here
