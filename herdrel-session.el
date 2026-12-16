;;; herdrel-session.el --- Core connection and session lifecycle -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Owns the Core connection, event subscriptions, cached session data,
;; terminal buffer registry and recovery.  See herdrel-core.el for the
;; operations built on this session.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'herdrel-transport)
(require 'herdrel-rpc)
(require 'herdrel-state)
(require 'herdrel-vt)

;;; Customization

(defcustom herdrel-auto-reconnect t
  "When non-nil, automatically reconnect after an unexpected Core disconnect."
  :type 'boolean
  :group 'herdrel)

(defcustom herdrel-reconnect-delays '(1 2 4 8 15 30)
  "Backoff delays (in seconds) between automatic reconnection attempts."
  :type '(repeat number)
  :group 'herdrel)

(defcustom herdrel-document-name "herdrel"
  "Core document name owned by `herdrel' for logical group persistence.
Never use `herdr-app', which is private to Herdr App."
  :type 'string
  :group 'herdrel)

(defcustom herdrel-status-change-hook nil
  "Hook run with (ADDRESS OLD-STATUS NEW-STATUS RECORD) on status transitions."
  :type 'hook
  :group 'herdrel)

(defcustom herdrel-turn-finished-hook nil
  "Hook run with (ADDRESS TURN RECORD) when an agent finishes a turn."
  :type 'hook
  :group 'herdrel)

(defcustom herdrel-kill-buffer-on-exit nil
  "When to kill the buffer after Core marks its terminal finished.
With nil, keep the buffer.  With `success', kill it only on exit code zero.
With t, kill it on any final exit.  A child exiting inside a running shell
or a temporary loss of the connection does not end the terminal."
  :type '(choice (const :tag "Keep the buffer" nil)
                 (const :tag "Kill on successful exit" success)
                 (const :tag "Kill on any final exit" t))
  :group 'herdrel)

(defvar herdrel-ui-refresh-hook nil
  "Internal hook run whenever UI views (such as `herdrel-list') should refresh.")

;;; Session singleton state

(defvar herdrel--last-connection-error nil
  "Last connection failure or unexpected disconnect, for local diagnostics.")
(defvar herdrel--conn nil "Active global `herdrel-rpc-connection'.")
(defvar herdrel--state nil "Active global `herdrel-state'.")
(defvar herdrel--core-id nil "Core instance ID (`hello.core.id') of the active session.")
(defvar herdrel--connect-command nil
  "Explicit command list used for the active/last `herdrel-connect'.")
(defvar herdrel--connect-env nil
  "Snapshot of Core-targeting env vars from the last `herdrel-connect'.")
(defvar herdrel--machines nil "Cached list of `MachineView' plists from Core.")
(defvar herdrel--doc-version 0 "Version of cached `herdrel' document.")
(defvar herdrel--buffers (make-hash-table :test 'equal)
  "Map Core terminal address (string) -> live Emacs VT buffer.")
(defvar herdrel--seen-written (make-hash-table :test 'equal)
  "Map address -> last turn number for which we wrote `herdr.seen'.")

(defvar herdrel-seen-visible-functions nil
  "Functions called when visible buffers may have been seen.
Each function should mark applicable fresh views seen via
`herdrel-maybe-mark-seen'.")
(defvar herdrel--last-status (make-hash-table :test 'equal)
  "Map address -> last computed status word for transition hook detection.")
(defvar herdrel--reconnect-timer nil "Timer for scheduled reconnect attempt.")
(defvar herdrel--reconnect-attempt 0 "Consecutive reconnect attempt counter.")
(defvar herdrel--manual-disconnect nil "Non-nil after explicit `herdrel-disconnect'.")
(defvar herdrel--hooks-installed nil "Non-nil once global hooks are registered.")
(defvar herdrel--ui-refresh-timer nil "Coalescing timer for `herdrel-ui-refresh-hook'.")

(defconst herdrel--session-env-vars
  '("HC_SESSION" "HC_SOCKET" "XDG_RUNTIME_DIR" "XDG_STATE_HOME" "XDG_CONFIG_HOME")
  "Core-targeting env vars captured on connect for automatic reconnect.")

(defun herdrel--snapshot-connect-env ()
  "Capture current values of `herdrel--session-env-vars' as an alist."
  (mapcar (lambda (var) (cons var (getenv var)))
          herdrel--session-env-vars))

(defun herdrel--schedule-ui-refresh ()
  "Run `herdrel-ui-refresh-hook' once per burst of refresh requests."
  (unless herdrel--ui-refresh-timer
    (setq herdrel--ui-refresh-timer
          (run-at-time 0 nil
                       (lambda ()
                         (setq herdrel--ui-refresh-timer nil)
                         (run-hooks 'herdrel-ui-refresh-hook))))))

;;; Connection lifecycle & automatic recovery

(defun herdrel-connected-p ()
  "Return non-nil if `herdrel' has a live Core connection and event subscription."
  (and herdrel--conn
       (jsonrpc-running-p herdrel--conn)
       herdrel--state
       (integerp (herdrel-state-channel herdrel--state))))

(defun herdrel--cancel-reconnect ()
  "Cancel any pending reconnect timer."
  (when herdrel--reconnect-timer
    (cancel-timer herdrel--reconnect-timer)
    (setq herdrel--reconnect-timer nil)))

(defun herdrel--schedule-reconnect ()
  "Schedule an automatic reconnection attempt with exponential backoff."
  (when (and herdrel-auto-reconnect (not herdrel--manual-disconnect)
             (not herdrel--reconnect-timer))
    (let* ((idx (min herdrel--reconnect-attempt
                     (max 0 (1- (length herdrel-reconnect-delays)))))
           (delay (nth idx herdrel-reconnect-delays)))
      (setq herdrel--reconnect-attempt (1+ herdrel--reconnect-attempt))
      (setq herdrel--reconnect-timer
            (run-with-timer delay nil #'herdrel--attempt-reconnect)))))

(defun herdrel--connect-using-saved ()
  "Connect using previously captured `herdrel--connect-command' and env, if any."
  (if (or herdrel--connect-command herdrel--connect-env)
      (let ((process-environment (copy-sequence process-environment)))
        (dolist (pair herdrel--connect-env)
          (setenv (car pair) (cdr pair)))
        (herdrel-connect herdrel--connect-command))
    (herdrel-connect)))

(defun herdrel--attempt-reconnect ()
  "Timer callback attempting to reconnect to the same Herdr Core target."
  (setq herdrel--reconnect-timer nil)
  (unless (or herdrel--manual-disconnect (herdrel-connected-p))
    (condition-case err
        (progn
          (herdrel--connect-using-saved)
          (message "herdrel: reconnected to Herdr Core"))
      (error
       (message "herdrel: reconnect attempt %d failed (%s)"
                herdrel--reconnect-attempt (error-message-string err))
       (herdrel--schedule-reconnect)))))

(defun herdrel--shutdown-conn ()
  "Clear `herdrel--conn' and shut down the previous RPC connection safely."
  (when herdrel--conn
    (let ((old herdrel--conn))
      (setq herdrel--conn nil)
      (ignore-errors (jsonrpc-shutdown old)))))

;;; Terminal buffer lifecycle and reattachment

(defun herdrel--on-terminal-buffer-kill ()
  "Remove current terminal buffer from `herdrel--buffers' when killed."
  (when (and herdrel-vt--address
             (eq (gethash herdrel-vt--address herdrel--buffers) (current-buffer)))
    (remhash herdrel-vt--address herdrel--buffers)))

(defun herdrel--reattach-buffer (addr buf &optional resumed)
  "Reattach live VT buffer BUF to terminal ADDR preserving its observe mode.
RESUMED overrides `:resumed' (defaults to `(not observe)')."
  (let ((obs (buffer-local-value 'herdrel-vt--observe-p buf)))
    (herdrel-vt-attach herdrel--conn addr
                       :buffer buf :observe obs
                       :resumed (if (eq resumed 'auto) (not obs) resumed)
                       :on-close #'herdrel--on-vt-close)))

(defun herdrel--terminal-attachable-p (rec)
  "Return non-nil when terminal record REC is live and ready to attach."
  (and rec
       (equal (plist-get rec :state) "live")
       (not (member (plist-get rec :reason) '("signaled" "spawn_pending")))))

(defun herdrel--reattach-open-buffers ()
  "Reattach detached live Emacs VT buffers belonging to the current Core.
Skips buffers already attached on the active connection and refuses to
attach buffers whose `herdrel-vt--core-id' belongs to a different Core."
  (let (pairs)
    (maphash (lambda (addr buf)
               (if (buffer-live-p buf) (push (cons addr buf) pairs)
                 (remhash addr herdrel--buffers)))
             herdrel--buffers)
    (dolist (pair pairs)
      (let* ((addr (car pair))
             (buf (cdr pair))
             (buf-core (buffer-local-value 'herdrel-vt--core-id buf))
             (rec (and herdrel--state (herdrel-state-terminal herdrel--state addr))))
        (cond
         ((and (buffer-local-value 'herdrel-vt--channel buf)
               (eq (buffer-local-value 'herdrel-vt--conn buf) herdrel--conn))
          nil)
         ((and buf-core herdrel--core-id (not (equal buf-core herdrel--core-id)))
          (message "herdrel: skipping reattach of %s (buffer belongs to Core %s, connected to %s)"
                   addr buf-core herdrel--core-id))
         ((herdrel--terminal-attachable-p rec)
          (condition-case err
              (herdrel--reattach-buffer addr buf 'auto)
            (error
             (message "herdrel: reattach %s failed: %s"
                      addr (error-message-string err))))))))))

(defun herdrel--final-close-p (reason)
  "Return non-nil if Core's CLOSE payload REASON marks a finished terminal."
  ;; Core sets finished_ms for a final exit but leaves it null for a lost
  ;; program that may restart.  Empty detach acknowledgements lack it too.
  (and (listp reason) (integerp (plist-get reason :finished_ms))))

(defun herdrel--kill-on-exit-p (reason)
  "Return non-nil if Core's CLOSE payload REASON warrants killing the buffer."
  (and (herdrel--final-close-p reason)
       (pcase herdrel-kill-buffer-on-exit
         ('success (and (equal (plist-get reason :reason) "exited")
                        (eql (plist-get reason :exit_code) 0)))
         ('t t))))

(defun herdrel--kill-exited-buffer (buffer conn addr)
  "Kill BUFFER only if still detached from terminal ADDR on CONN."
  (when (and conn (eq conn herdrel--conn)
             (eq buffer (herdrel--live-buffer addr)))
    (with-current-buffer buffer
      (when (and (eq conn herdrel-vt--conn)
                 (equal addr herdrel-vt--address)
                 (not herdrel-vt--channel))
        (kill-buffer buffer)))))

(defun herdrel--on-vt-close (buffer reason)
  "Handle an attach stream closing for BUFFER with REASON.
On final exit, apply `herdrel-kill-buffer-on-exit' after the close hooks.
Otherwise, recover a live terminal after `size_control_lost' or `missed'."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((addr herdrel-vt--address)
             (conn herdrel-vt--conn)
             (lost-sc (equal (and (listp reason) (plist-get reason :reason))
                             "size_control_lost"))
             (after-missed (eq herdrel-vt--reattach-on-close conn)))
        (setq herdrel-vt--reattach-on-close nil)
        (cond
         ((herdrel--kill-on-exit-p reason)
          ;; Finish draining the VT queue and running close hooks first.
          (run-at-time 0 nil #'herdrel--kill-exited-buffer buffer conn addr))
         ((and (or lost-sc after-missed)
               (not (herdrel--final-close-p reason))
               (herdrel-connected-p)
               (eq conn herdrel--conn)
               addr)
          (run-at-time
           0 nil
           (lambda ()
             (when (and (buffer-live-p buffer)
                        (herdrel-connected-p)
                        (eq conn herdrel--conn)
                        (null (buffer-local-value 'herdrel-vt--channel buffer))
                        (or lost-sc
                            (herdrel--terminal-attachable-p
                             (and herdrel--state
                                  (herdrel-state-terminal herdrel--state addr)))))
               (ignore-errors
                 (herdrel--reattach-buffer addr buffer (if lost-sc nil 'auto))))))))))))

(defun herdrel--on-disconnect (conn event)
  "Handle unexpected drop EVENT of the active Core connection CONN."
  (when (eq conn herdrel--conn)
    (setq herdrel--conn nil)
    (unless herdrel--manual-disconnect
      (setq herdrel--last-connection-error
            (cons "Disconnected" (format "%s" event))))
    (run-hooks 'herdrel-ui-refresh-hook)
    (unless herdrel--manual-disconnect
      (message "herdrel: disconnected from Core (%s); will reconnect" event)
      (herdrel--schedule-reconnect))))

(defun herdrel--live-buffer (address)
  "Return the live Emacs VT buffer for ADDRESS belonging to the current Core."
  (when-let* ((buf (and address (gethash address herdrel--buffers))))
    (when (buffer-live-p buf)
      (let ((buf-core (buffer-local-value 'herdrel-vt--core-id buf)))
        (when (or (null buf-core)
                  (null herdrel--core-id)
                  (equal buf-core herdrel--core-id))
          buf)))))

(defun herdrel--current-buffer-address ()
  "Return `herdrel-vt--address' for the current buffer if it matches active Core.
Signals `user-error' if the buffer belongs to a different Core instance."
  (when (and (boundp 'herdrel-vt--address) herdrel-vt--address)
    (let ((buf-core (and (boundp 'herdrel-vt--core-id) herdrel-vt--core-id)))
      (when (and buf-core herdrel--core-id (not (equal buf-core herdrel--core-id)))
        (user-error "Buffer %s belongs to Core %s, not active Core %s"
                    (buffer-name) buf-core herdrel--core-id))
      herdrel-vt--address)))

;;; State events and recovery

(defun herdrel--on-state-change (state reason detail)
  "React to terminal snapshot or event REASON with DETAIL on STATE."
  (when (eq state herdrel--state)
    (pcase reason
      ('event
       (let* ((type (plist-get detail :type))
              (addr (plist-get detail :terminal))
              ;; Prefer the per-event immutable snapshot so deferred hook
              ;; dispatch never loses intermediate transitions or turn numbers.
              (rec (or (plist-get detail :_record)
                       (and addr (herdrel-state-terminal state addr))))
              (buf (herdrel--live-buffer addr)))
         ;; Sync `default-directory' on foreground/created/restarted.
         (when (and buf rec
                    (member type '("foreground" "created" "restarted")))
           (herdrel-vt-sync-cwd buf (herdrel-terminal-field rec 'cwd)
                                (herdrel-address-machine addr)))
         ;; Keep buffer name & per-agent OSC 52 allowlist synced.
         (when (and buf rec
                    (member type '("foreground" "status" "labels" "created" "restarted")))
           (herdrel-vt-sync-buffer-name buf rec)
           (herdrel-vt-sync-osc52 buf rec))
         (when (and buf rec (equal type "title")
                    (or herdrel-vt-buffer-name-function (memq 'title herdrel-vt-buffer-name-fields)))
           (herdrel-vt-sync-buffer-name buf rec))
         ;; Status transition hook.
         (when (and addr rec (member type '("status" "turn" "labels" "created" "restarted")))
           (let ((prev (gethash addr herdrel--last-status))
                 (cur (herdrel-terminal-field rec 'status)))
             (unless (equal prev cur)
               (puthash addr cur herdrel--last-status)
               (run-hook-with-args 'herdrel-status-change-hook addr prev cur rec))))
         ;; Clear stale `missed' reattach flag once a terminal finishes.
         (when (and buf rec (equal (plist-get rec :state) "finished"))
           (with-current-buffer buf
             (setq herdrel-vt--reattach-on-close nil)))
         ;; Turn finished: fire hook & mark seen if user is actively viewing it.
         (when (and addr rec (equal type "turn"))
           (let ((turn (plist-get rec :turn)))
             (run-hook-with-args 'herdrel-turn-finished-hook addr turn rec)
             (herdrel-maybe-mark-seen addr)))))
      ((or 'snapshot 'missed)
       (clrhash herdrel--last-status)
       (dolist (rec (herdrel-state-terminals-list state))
         (puthash (plist-get rec :address)
                  (herdrel-terminal-field rec 'status)
                  herdrel--last-status)
         (when-let* ((addr (plist-get rec :address))
                     (buf (herdrel--live-buffer addr)))
           (herdrel-vt-sync-cwd buf (herdrel-terminal-field rec 'cwd)
                                (herdrel-address-machine addr))
           (herdrel-vt-sync-buffer-name buf rec)
           (herdrel-vt-sync-osc52 buf rec))))
      ('closed
       (when (and herdrel--conn (not herdrel--manual-disconnect))
         (herdrel--shutdown-conn)
         (message "herdrel: event subscription closed; will reconnect")
         (herdrel--schedule-reconnect))))
    (herdrel--schedule-ui-refresh)))

(defun herdrel--cache-doc (result)
  "Cache the group document RESULT and refresh managed group names."
  (setq herdrel--doc (plist-get result :value)
        herdrel--doc-version (or (plist-get result :version) 0))
  (when (and herdrel--state
             (or herdrel-vt-buffer-name-function (memq 'group herdrel-vt-buffer-name-fields)))
    (maphash (lambda (addr _buf)
               (when-let* ((buf (herdrel--live-buffer addr))
                           (rec (herdrel-state-terminal herdrel--state addr)))
                 (herdrel-vt-sync-buffer-name buf rec)))
             herdrel--buffers)))

(defun herdrel--on-doc-change (state name version _machine)
  "Reload cached `herdrel' document NAME at VERSION when STATE matches."
  (when (and (eq state herdrel--state)
             (equal name herdrel-document-name)
             (or (null version) (> version herdrel--doc-version))
             (herdrel-connected-p))
    (herdrel-rpc-async-request
     herdrel--conn 'doc.get (list :name herdrel-document-name)
     :success-fn (lambda (res)
                   (when (eq state herdrel--state)
                     (herdrel--cache-doc res)
                     (herdrel--schedule-ui-refresh))))))

(defun herdrel--on-missed (state _seq)
  "Refetch watched documents and recover detached buffers for STATE after `missed'.
Marks currently-attached live buffers for reattach if their old attach stream
subsequently drains and closes while the terminal is still live."
  (when (and (eq state herdrel--state) (herdrel-connected-p))
    (let ((conn herdrel--conn))
      (maphash (lambda (addr buf)
                 (when (and (buffer-live-p buf)
                            (buffer-local-value 'herdrel-vt--channel buf)
                            (eq (buffer-local-value 'herdrel-vt--conn buf) conn)
                            (herdrel--terminal-attachable-p
                             (herdrel-state-terminal state addr)))
                   (with-current-buffer buf
                     (setq herdrel-vt--reattach-on-close conn))))
               herdrel--buffers))
    (run-at-time 0 nil
                 (lambda ()
                   (when (and (eq state herdrel--state) (herdrel-connected-p))
                     (ignore-errors (herdrel-refresh-doc))
                     (ignore-errors (herdrel-refresh-machines))
                     (herdrel--reattach-open-buffers))))))

(defun herdrel--on-terminal-lost (state addr _record)
  "Notify user when kept terminal ADDR on STATE becomes `lost'."
  (when (and (eq state herdrel--state) (herdrel--live-buffer addr))
    (message "herdrel: terminal %s lost; waiting for Core recovery" addr)))

(defun herdrel--on-terminal-restarted (state addr _record)
  "Automatically reattach open buffer for kept terminal ADDR on STATE."
  (when (and (eq state herdrel--state) (herdrel-connected-p))
    (when-let* ((buf (herdrel--live-buffer addr)))
      (run-at-time 0 nil
                   (lambda ()
                     (when (and (eq state herdrel--state) (buffer-live-p buf)
                                (eq (herdrel--live-buffer addr) buf) (herdrel-connected-p))
                       (condition-case err
                           (progn
                             (herdrel--reattach-buffer addr buf 'auto)
                             (message "herdrel: reattached restarted terminal %s" addr))
                         (error (message "herdrel: reattach restarted %s failed: %s"
                                         addr (error-message-string err))))))))))

;;; Focus and seen synchronization

(defun herdrel--buffer-visible-in-focused-frame-p (buffer)
  "Return non-nil if BUFFER is visibly displayed in an actively focused frame."
  (when (buffer-live-p buffer)
    (seq-some (lambda (win)
                (let ((fr (window-frame win)))
                  (and (frame-live-p fr)
                       (not (eq (frame-focus-state fr) nil)))))
              (get-buffer-window-list buffer nil t))))

(defun herdrel-maybe-mark-seen (address &optional force buffer)
  "Write `herdr.seen=<turn>' for ADDRESS if visibly shown in a focused frame.
BUFFER defaults to the terminal's VT buffer; callers such as chat
views may pass their own view buffer.  Writes at most once per turn
unless FORCE is non-nil."
  (when (and (herdrel-connected-p) herdrel--state (stringp address))
    (when-let* ((rec (herdrel-state-terminal herdrel--state address))
                (buf (or buffer (herdrel--live-buffer address)))
                ((or force (herdrel--buffer-visible-in-focused-frame-p buf))))
      (let* ((turn (or (plist-get rec :turn) 0))
             (cur-seen (herdrel-terminal-field rec 'seen-turn))
             (written (gethash address herdrel--seen-written)))
        (when (and (or force (not (eql written turn)))
                   (or (null cur-seen) (> turn cur-seen)))
          (puthash address turn herdrel--seen-written)
          (herdrel-rpc-async-request
           herdrel--conn 'terminal.label
           (list :terminal address
                 :labels (list :herdr.seen (number-to-string turn)))))))))

(defun herdrel--check-visible-seen (&rest _)
  "Check all visibly displayed `herdrel' buffers and mark seen if in foreground."
  (when (and (herdrel-connected-p) herdrel--state)
    (maphash (lambda (addr buf)
               (when (herdrel--buffer-visible-in-focused-frame-p buf)
                 (herdrel-maybe-mark-seen addr)))
             herdrel--buffers)
    (condition-case nil
        (run-hooks 'herdrel-seen-visible-functions)
      (error nil))))

;;; Session hooks

(defun herdrel--install-hooks ()
  "Register session hooks once."
  (unless herdrel--hooks-installed
    (setq herdrel--hooks-installed t)
    (add-hook 'herdrel-state-change-hook #'herdrel--on-state-change)
    (add-hook 'herdrel-state-doc-change-hook #'herdrel--on-doc-change)
    (add-hook 'herdrel-state-missed-hook #'herdrel--on-missed)
    (add-hook 'herdrel-state-terminal-lost-hook #'herdrel--on-terminal-lost)
    (add-hook 'herdrel-state-terminal-restarted-hook #'herdrel--on-terminal-restarted)
    (add-function :after after-focus-change-function #'herdrel--check-visible-seen)
    (add-hook 'window-selection-change-functions #'herdrel--check-visible-seen)
    (add-hook 'window-buffer-change-functions #'herdrel--check-visible-seen)))

;;; Public connection entry points

;;;###autoload
(defun herdrel-connect (&optional command)
  "Connect to Herdr Core, subscribe to events, and load groups & machines.
Optional COMMAND overrides `(list (herdrel-transport-find-hc) \"connect\")'."
  (interactive)
  (herdrel--install-hooks)
  (herdrel--cancel-reconnect)
  (setq herdrel--manual-disconnect nil
        herdrel--connect-command command
        herdrel--connect-env (herdrel--snapshot-connect-env))
  (herdrel--shutdown-conn)
  (condition-case err
      (herdrel--start-session command)
    (error
     (unless (herdrel-connected-p)
       (setq herdrel--last-connection-error
             (cons "Connection failed" (error-message-string err))))
     (signal (car err) (cdr err)))))

(defun herdrel--start-session (command)
  "Establish a Core session using COMMAND and subscribe to events."
  (let ((conn (herdrel-rpc-connect :name "herdrel" :command command
                                   :on-disconnect #'herdrel--on-disconnect))
        (st (herdrel-state-create)))
    (condition-case err
        (herdrel-state-subscribe st conn)
      (error (ignore-errors (jsonrpc-shutdown conn)) (signal (car err) (cdr err))))
    (let ((core-id (plist-get (plist-get (herdrel-rpc-hello-result conn) :core) :id)))
      (unless (equal core-id herdrel--core-id)
        (clrhash herdrel--seen-written)
        (setq herdrel--doc nil
              herdrel--doc-version 0
              herdrel--machines nil))
      (setq herdrel--conn conn
            herdrel--state st
            herdrel--last-connection-error nil
            herdrel--core-id core-id
            herdrel--reconnect-attempt 0))
    (herdrel--on-state-change st 'snapshot (herdrel-state-seq st))
    (ignore-errors (herdrel-refresh-machines))
    (ignore-errors (herdrel-refresh-doc))
    (herdrel--reattach-open-buffers)
    (run-hooks 'herdrel-ui-refresh-hook)
    conn))

;;;###autoload
(defun herdrel-disconnect ()
  "Explicitly disconnect from Herdr Core (Core terminals keep running)."
  (interactive)
  (setq herdrel--manual-disconnect t)
  (herdrel--cancel-reconnect)
  (when herdrel--state
    (ignore-errors (herdrel-state-unsubscribe herdrel--state)))
  (herdrel--shutdown-conn)
  (setq herdrel--state nil
        herdrel--core-id nil
        herdrel--connect-command nil
        herdrel--connect-env nil
        herdrel--last-connection-error nil
        herdrel--doc nil
        herdrel--doc-version 0
        herdrel--machines nil)
  (run-hooks 'herdrel-ui-refresh-hook))

(defun herdrel-ensure-connected ()
  "Ensure a live Core connection exists, reconnecting with saved target if any."
  (unless (herdrel-connected-p)
    (herdrel--connect-using-saved))
  herdrel--conn)

(defun herdrel--rpc (method &optional params timeout)
  "Ensure Core connection and invoke JSON-RPC METHOD with PARAMS and TIMEOUT."
  (herdrel-ensure-connected)
  (herdrel-rpc-request herdrel--conn method params timeout))

;;; Session cache refresh

(defun herdrel-refresh-doc ()
  "Fetch the latest `herdrel' logical-group document from Core."
  (when (herdrel-connected-p)
    (let ((res (herdrel-state-doc-get herdrel--conn herdrel-document-name)))
      (herdrel--cache-doc res)
      (run-hooks 'herdrel-ui-refresh-hook)
      herdrel--doc)))

;;;###autoload
(defun herdrel-refresh-machines ()
  "Fetch the latest `machine.list' from Core and notify open views."
  (interactive)
  (setq herdrel--machines (append (plist-get (herdrel--rpc 'machine.list) :machines) nil))
  (run-hooks 'herdrel-ui-refresh-hook)
  herdrel--machines)

(provide 'herdrel-session)
;;; herdrel-session.el ends here
