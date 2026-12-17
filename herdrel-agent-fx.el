;;; herdrel-agent-fx.el --- fx agent backend for Herdrel -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; fx agent backend: resolves the live fx session for a terminal,
;; fetches committed turns with `fx session --json', polls the active
;; turn from the session log only while fx is working, and builds
;; new/resume commands and session lists for agent commands.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'herdrel-agent-backend)
(require 'herdrel-fx)

(defun herdrel-agent-fx--single-line (text)
  "Return TEXT flattened to one line, or an empty string."
  (if (stringp text)
      (replace-regexp-in-string "[\r\n]+" " " (string-trim text) t t)
    ""))

(defun herdrel-agent-fx--log-command (id)
  "Return the shell command tailing fx session ID's log, or nil."
  (when (stringp id)
    (let ((safe (replace-regexp-in-string "[^A-Za-z0-9_-]" "" id)))
      (when (and (not (string-empty-p safe))
                 (not (string-match-p "[\r\n]" safe)))
        (format "tail -n 400 \"${FX_HOME:-$HOME/.fx}/sessions/v2/%s/log.jsonl\" 2>/dev/null"
                safe)))))

(defun herdrel-agent-fx--valid-session-id (text)
  "Return a valid fx session id from TEXT, or nil."
  (when (stringp text)
    (let ((id (string-trim text)))
      (and (not (string-empty-p id))
           (string-match-p "\\`[A-Za-z0-9_-]+\\'" id)
           id))))

(defun herdrel-agent-fx--pid-session-command (pid)
  "Return the shell command looking up the fx session locked to PID.
Return nil when PID is not a positive integer."
  (when (and (integerp pid) (> pid 0))
    (let ((p (herdrel-agent-backend-shell-quote (number-to-string pid))))
      (concat
       "for f in \"${FX_HOME:-$HOME/.fx}/sessions/v2\"/*/lock; do "
       "[ -f \"$f\" ] || continue; "
       "p=$(tr -d ' \\n\\r' < \"$f\" 2>/dev/null); "
       "[ \"$p\" = " p " ] || continue; "
       "id=${f%/lock}; id=${id##*/}; "
       "[ -n \"$id\" ] && printf '%s\\n' \"$id\"; break; done"))))

(defun herdrel-agent-fx--fetch-detail-tail (ctx session id tail callback)
  "Fetch fx detail for SESSION ID in CTX using TAIL turns via CALLBACK.
If Core truncates the output, retry with fewer turns so the JSON stays
within Core's machine.exec output limit."
  ;; FIXME: Older turns beyond the largest --tail that fits Core's 8 MiB
  ;; stdout limit are not loaded.  fx already has ACP history paging
  ;; (`_meta.fx.historyPages' and `_fx/session/history', PR #4406); use
  ;; that or an equivalent fx session CLI cursor/page option to load
  ;; older pages on demand instead of only shrinking --tail.
  (let ((command (format "fx session %s --json --tail %d"
                         (herdrel-agent-backend-shell-quote id)
                         tail)))
    (herdrel-agent-backend-exec-login
     ctx command
     (lambda (result)
       (let ((code (and result (plist-get result :code)))
             (stdout (and result (plist-get result :stdout)))
             (stderr (and result (plist-get result :stderr)))
             (truncated (and result
                             (plist-get result :truncated))))
         (cond
          ((null result)
           (funcall callback (list :error "fx session request failed")))
          ((not (eql code 0))
           (funcall callback
                    (list :error
                          (format "fx session failed: %s"
                                  (or (herdrel-agent-fx--single-line stderr)
                                      "unknown error")))))
          ((and truncated (> tail 1))
           (herdrel-agent-fx--fetch-detail-tail
            ctx session id (max 1 (/ tail 2)) callback))
          (truncated
           (funcall callback
                    (list :error
                          (format "fx session %s output exceeds Core's machine.exec output limit"
                                  id))))
          (t
           (condition-case err
               (let ((detail (herdrel-fx-parse-detail stdout)))
                 (if detail
                     (funcall callback
                              (list :ok t
                                    :ref session
                                    :session-id id
                                    :state (or (plist-get session :state) "unknown")
                                    :model (plist-get session :model)
                                    :items (plist-get detail :items)))
                   (funcall callback
                            (list :error
                                  "fx session output not recognized"))))
             (error
              (funcall callback
                       (list :error
                             (format "fx chat error: %s"
                                     (error-message-string err)))))))))))))

(defun herdrel-agent-fx--fetch-detail (ctx session callback)
  "Fetch fx detail for SESSION in CTX and call CALLBACK with its result.
SESSION is a live fx session plist with at least :id."
  (let* ((tail (max 1 (or (plist-get ctx :tail) 200)))
         (id (plist-get session :id)))
    (herdrel-agent-fx--fetch-detail-tail ctx session id tail callback)))

(defun herdrel-agent-fx--no-session (_ctx callback)
  "Call CALLBACK with an empty snapshot when fx has no session yet."
  (funcall callback
           (list :ok t
                 :no-session t
                 :items nil)))
(defun herdrel-agent-fx--fetch-pid (ctx pid callback &optional on-missing)
  "Try the fx lock for PID in CTX and fetch its detail via CALLBACK.
Call ON-MISSING instead of returning no-session when no lock id is found."
  (let ((command (herdrel-agent-fx--pid-session-command pid)))
    (if (not command)
        (if on-missing
            (funcall on-missing)
          (herdrel-agent-fx--no-session ctx callback))
      (herdrel-agent-backend-exec-login
       ctx command
       (lambda (result)
         (let ((id (and result
                        (eql (plist-get result :code) 0)
                        (herdrel-agent-fx--valid-session-id
                         (plist-get result :stdout)))))
           (if (not id)
               (if on-missing
                   (funcall on-missing)
                 (herdrel-agent-fx--no-session ctx callback))
             (let ((session (list :id id :pid pid :state "unknown"
                                  :model nil :workspace-root (plist-get ctx :cwd)
                                  :updated 0 :agents nil)))
               (herdrel-agent-fx--fetch-detail ctx session callback)))))))))

(defun herdrel-agent-fx--fetch-sessions (ctx command callback)
  "Run sessions COMMAND for CTX and call CALLBACK with (PARSED RESULT ERR).
PARSED is the parsed live_sessions response or nil.  ERR is a parse
error string when parsing output failed."
  (herdrel-agent-backend-exec-login
   ctx command
   (lambda (result)
     (condition-case err
         (let ((parsed
                (and result
                     (eql (plist-get result :code) 0)
                     (herdrel-fx-parse-live-response
                      (plist-get result :stdout)))))
           (funcall callback parsed result nil))
       (error (funcall callback nil result (error-message-string err)))))))

(defun herdrel-agent-fx--fetch-with-sessions (ctx pid sessions callback)
  "Fetch the selected session from SESSIONS for CTX and PID via CALLBACK."
  (let ((session (herdrel-fx-select-session sessions pid
                                            (plist-get ctx :cwd))))
    (if session
        (herdrel-agent-fx--fetch-detail ctx session callback)
      (herdrel-agent-fx--no-session ctx callback))))

(defun herdrel-agent-fx--fetch (ctx callback)
  "Fetch an fx snapshot for CTX and call CALLBACK with a result plist."
  (let ((cwd (plist-get ctx :cwd))
        (pid (plist-get ctx :pid)))
    (herdrel-agent-fx--fetch-sessions
     ctx "fx sessions --live --all --json 2>/dev/null"
     (lambda (parsed _first-result _first-err)
       (let ((sessions (and parsed (plist-get parsed :sessions))))
         (if sessions
             (herdrel-agent-fx--fetch-with-sessions ctx pid sessions callback)
           (herdrel-agent-fx--fetch-sessions
            ctx "fx sessions --live --json 2>/dev/null"
            (lambda (parsed2 result2 parse-err2)
              (let ((sessions2 (and parsed2 (plist-get parsed2 :sessions)))
                    (missing-error
                     (cond
                      ((and parse-err2 (not parsed2))
                       (format "fx chat error: %s" parse-err2))
                      ((and result2
                            (let ((code (plist-get result2 :code)))
                              (and (integerp code) (not (eql code 0)))))
                       (format "fx sessions failed: %s"
                               (or (herdrel-agent-fx--single-line
                                    (plist-get result2 :stderr))
                                   "unknown error"))))))
                (cond
                 (sessions2
                  (herdrel-agent-fx--fetch-with-sessions
                   ctx pid sessions2 callback))
                 ((and (integerp pid) (> pid 0))
                  (herdrel-agent-fx--fetch-pid
                   ctx pid callback
                   (lambda ()
                     (if missing-error
                         (funcall callback
                                  (list :error missing-error))
                       (herdrel-agent-fx--no-session ctx callback)))))
                 (missing-error
                  (funcall callback (list :error missing-error)))
                 ((and (null parsed) (null parsed2))
                  (funcall callback
                           (list :error
                                 (format "Unrecognized fx sessions output in %s"
                                         (or cwd "this directory")))))
                 (t
                  (herdrel-agent-fx--no-session ctx callback))))))))))))

(defun herdrel-agent-fx--live (ctx callback)
  "Fetch the in-progress fx turn for CTX and call CALLBACK with it."
  (let* ((session (plist-get ctx :ref))
         (id (and session (plist-get session :id)))
         (command (and id (herdrel-agent-fx--log-command id))))
    (if (not command)
        (funcall callback (list :ok t :turn 0 :items nil :finished nil))
      (herdrel-agent-backend-exec-login
       ctx command
       (lambda (result)
         (condition-case err
             (if (and result (eql (plist-get result :code) 0))
                 (let ((turn (herdrel-fx-parse-live-turn
                              (plist-get result :stdout))))
                   (funcall callback
                            (list :ok t
                                  :turn (or (plist-get turn :turn) 0)
                                  :items (or (plist-get turn :items) nil)
                                  :finished (plist-get turn :finished))))
               (funcall callback (list :ok t :turn 0 :items nil :finished nil)))
           (error
            (funcall callback
                     (list :error
                           (format "fx chat error: %s"
                                   (error-message-string err)))))))))))

(defun herdrel-agent-fx--prompt (_ctx record)
  "Return a structured blocked prompt for RECORD, or nil."
  (let* ((status (and record (plist-get record :status)))
         (state (and (listp status) (plist-get status :state)))
         (kind (and (listp status) (plist-get status :kind)))
         (kind (and (stringp kind) (not (string-empty-p kind)) kind))
         (msg (and (listp status)
                   (or (plist-get status :msg)
                       (plist-get status :title)
                       "")))
         (msg (if (stringp msg) msg "")))
    (when (equal state "blocked")
      (let* ((parsed (herdrel-fx-parse-blocked-message msg))
             (options (plist-get parsed :options)))
        (list :key (concat (or kind "") "\0" msg)
              :title (or kind "blocked")
              :place (plist-get parsed :place)
              :prompt (plist-get parsed :prompt)
              :options options
              :multi (and (plist-get parsed :multi) t)
              :message msg)))))

(defun herdrel-agent-fx--answer-plan (answer)
  "Return an execution plan for blocked ANSWER, or signal `user-error'."
  (let* ((info (plist-get answer :prompt))
         (options (plist-get info :options))
         (selected (or (plist-get answer :selected) nil))
         (chosen (cl-remove-if-not
                  (lambda (option)
                    (memql (plist-get option :number) selected))
                  options))
         (freeform (cl-find-if (lambda (option)
                                 (plist-get option :freeform))
                               options))
         (text (string-trim (or (plist-get answer :text) ""))))
    (cond
     ((and (= (length chosen) 1)
           (null (plist-get (car chosen) :freeform))
           (string-empty-p text))
      (list :keys (list (number-to-string
                         (plist-get (car chosen) :number)))))
     ((null freeform)
      (user-error "This blocked prompt only accepts one of its choices"))
     (t
      (let* ((labels (delq nil
                           (mapcar (lambda (option)
                                     (unless (plist-get option :freeform)
                                       (plist-get option :label)))
                                   chosen)))
             (parts (append labels
                            (unless (string-empty-p text) (list text))))
             (reply (string-join parts "\n")))
        (when (string-empty-p reply)
          (user-error "Select a choice or type an answer"))
        (list :keys (list (number-to-string
                           (plist-get freeform :number)))
              :text reply))))))

(defun herdrel-agent-fx--answer
    (ctx answer on-success on-error on-timeout)
  "Answer blocked prompt ANSWER for CTX using fx's key/free-text protocol."
  (let ((plan (herdrel-agent-fx--answer-plan answer)))
    (herdrel-agent-backend-send-keys-async
     ctx (plist-get plan :keys)
     (lambda (result)
       (let ((reply (plist-get plan :text)))
         (if reply
             (herdrel-agent-backend-send-text-async
              ctx reply on-success on-error on-timeout t)
           (funcall on-success result))))
     on-error on-timeout)))

(defun herdrel-agent-fx--terminal-for-pid (machine pid)
  "Return the live Core terminal address matching MACHINE and PID, or nil."
  (when (and (integerp pid) (> pid 0))
    (cl-loop for record in (herdrel-terminals :live t)
             for address = (plist-get record :address)
             when (and (equal (herdrel-address-machine address) machine)
                       (eql (herdrel-fx-terminal-pid record) pid))
             return address)))

(defun herdrel-agent-fx--generic-session (saved live machine)
  "Build a generic resume record from fx SAVED and LIVE sessions for MACHINE."
  (let* ((id (or (plist-get saved :id) (plist-get live :id)))
         (saved-title (plist-get saved :title))
         (live-title (plist-get live :title))
         (title (cond ((and (stringp saved-title) (not (string-empty-p saved-title)))
                       saved-title)
                      ((and (stringp live-title) (not (string-empty-p live-title)))
                       live-title)
                      (t "")))
         (cwd (or (plist-get saved :workspace-root)
                  (plist-get live :workspace-root)))
         (pid (plist-get live :pid))
         (terminal (and pid (herdrel-agent-fx--terminal-for-pid machine pid))))
    (list :backend "fx"
          :id id
          :title title
          :machine machine
          :cwd cwd
          :updated (or (plist-get saved :updated)
                       (plist-get live :updated))
          :state (if live "live" "saved")
          :live (and live t)
          :pid pid
          :terminal terminal
          :ref (list :id id :workspace-root cwd :pid pid))))

(defun herdrel-agent-fx--merge-sessions (machine saved live)
  "Merge SAVED and LIVE fx sessions for MACHINE into generic records."
  (let ((live-by-id (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal))
        (result nil))
    (dolist (session live)
      (when-let* ((id (plist-get session :id)))
        (puthash id session live-by-id)))
    (dolist (session saved)
      (when-let* ((id (plist-get session :id)))
        (puthash id t seen)
        (push (herdrel-agent-fx--generic-session
               session (gethash id live-by-id) machine)
              result)))
    (dolist (session live)
      (when-let* ((id (plist-get session :id)))
        (unless (gethash id seen)
          (push (herdrel-agent-fx--generic-session nil session machine)
                result))))
    (sort (nreverse result)
          (lambda (a b)
            (> (or (plist-get a :updated) 0)
               (or (plist-get b :updated) 0))))))

(defun herdrel-agent-fx--sessions-command (scope cursor)
  "Return an fx saved-session list command for SCOPE and CURSOR."
  (format "fx sessions%s --json --limit 100%s"
          scope
          (if (stringp cursor)
              (format " --cursor %s"
                      (herdrel-agent-backend-shell-quote cursor))
            "")))

(defun herdrel-agent-fx--sessions-error (result)
  "Return an error message for fx sessions RESULT, or nil when usable."
  (cond
   ((null result)
    "fx sessions request failed")
   ((not (eql (plist-get result :code) 0))
    (format "fx sessions failed: %s"
            (or (herdrel-agent-fx--single-line (plist-get result :stderr))
                "unknown error")))
   ((not (herdrel-fx-parse-saved-response
          (plist-get result :stdout)))
    "fx sessions output not recognized")
   (t nil)))

(defun herdrel-agent-fx--collect-saved (ctx scope cursor seen saved callback)
  "Collect every saved fx session page for CTX, SCOPE and CURSOR.
SEEN is a hash of already-used cursors, SAVED accumulates session
records, and CALLBACK receives all saved records or an error plist."
  (herdrel-agent-backend-exec-login
   ctx (herdrel-agent-fx--sessions-command scope cursor)
   (lambda (saved-result)
     (let ((problem (herdrel-agent-fx--sessions-error saved-result)))
       (if problem
           (funcall callback (list :error problem))
         (let* ((response
                 (herdrel-fx-parse-saved-response
                  (plist-get saved-result :stdout)))
                (all (append saved (plist-get response :sessions)))
                (next (plist-get response :next-cursor)))
           (cond
            ((not (plist-get response :has-more))
             (funcall callback (list :ok t :sessions all)))
            ((not next)
             (funcall callback
                      (list :error
                            "fx sessions pagination is missing next_cursor")))
            ((gethash next seen)
             (funcall callback
                      (list :error
                            "fx sessions pagination returned a repeated cursor")))
            (t
             (puthash next t seen)
             (herdrel-agent-fx--collect-saved
              ctx scope next seen all callback)))))))))

(defun herdrel-agent-fx--list-sessions (ctx callback)
  "List fx sessions for CTX and call CALLBACK with a response plist.
CTX controls the workspace scope: without `:all-workspaces', run in
`:cwd' so fx lists the current workspace; with it, pass --all.  Saved
sessions are fetched across every cursor page.  The saved session list
is required; live session discovery is best effort."
  (let* ((machine (plist-get ctx :machine))
         (scope (if (plist-get ctx :all-workspaces) " --all" ""))
         (live-command (format "fx sessions --live%s --json" scope)))
    (herdrel-agent-backend-exec-login
     ctx live-command
     (lambda (live-result)
       (let ((live (and live-result
                        (eql (plist-get live-result :code) 0)
                        (herdrel-fx-parse-live
                         (plist-get live-result :stdout)))))
         (herdrel-agent-fx--collect-saved
          ctx scope nil (make-hash-table :test #'equal) nil
          (lambda (saved-result)
            (if (plist-get saved-result :error)
                (funcall callback
                         (list :error (plist-get saved-result :error)))
              (funcall callback
                       (list :ok t
                             :sessions
                             (herdrel-agent-fx--merge-sessions
                              machine
                              (plist-get saved-result :sessions)
                              live)))))))))))

(defun herdrel-agent-fx--new-command (_ctx opts)
  "Return the command plist starting a new fx session with OPTS."
  (list :line "fx"
        :name (or (plist-get opts :name) "fx")))

(defun herdrel-agent-fx--resume-command (_ctx session)
  "Return the command plist resuming fx SESSION."
  (let ((id (and (listp session) (plist-get session :id))))
    (unless (herdrel-agent-fx--valid-session-id id)
      (user-error "Invalid fx session id: %S" id))
    (list :line (format "fx session resume %s"
                        (herdrel-agent-backend-shell-quote id))
          :name "fx")))

(defun herdrel-agent-fx--resume-last-command (_ctx)
  "Return the command plist resuming the latest workspace fx session."
  (list :line "fx session resume last"
        :name "fx"))

(defun herdrel-agent-fx--on-core-event (_ctx event)
  "Return refresh actions for fx on Core EVENT.
CTX is ignored; fx re-resolves its live session on refresh."
  (let ((type (plist-get event :type)))
    (when (member type '("status" "turn" "foreground" "created"
                         "restarted" "title"))
      (list :refresh t
            :reset-ref (and (member type '("foreground" "created" "restarted"))
                            t)))))

(herdrel-agent-backend-register
 "fx"
 (list :label "fx"
       :match #'herdrel-fx-terminal-p
       :fetch #'herdrel-agent-fx--fetch
       :live #'herdrel-agent-fx--live
       :prompt #'herdrel-agent-fx--prompt
       :answer #'herdrel-agent-fx--answer
       :list-sessions #'herdrel-agent-fx--list-sessions
       :new-command #'herdrel-agent-fx--new-command
       :resume-command #'herdrel-agent-fx--resume-command
       :resume-last-command #'herdrel-agent-fx--resume-last-command
       :on-core-event #'herdrel-agent-fx--on-core-event
       :capabilities '(:live-poll t
                       :new t :resume t :resume-last t :list-sessions t)))

(provide 'herdrel-agent-fx)
;;; herdrel-agent-fx.el ends here
