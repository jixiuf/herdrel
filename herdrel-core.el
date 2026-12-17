;;; herdrel-core.el --- Terminal, group, machine and file operations -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Non-interactive operations for Lisp callers and Herdrel commands.
;; Session owns the connection, subscriptions and caches.  Creating and
;; opening terminals also attaches and displays their Ghostel buffers.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'herdrel-session)

;;; Terminal queries

(cl-defun herdrel-terminals (&key address live)
  "Return a list of cached terminal plists in snapshot order.
Non-nil ADDRESS restricts the list to that terminal.  Non-nil LIVE
selects only running terminals.  Return nil if the cache is unavailable
or nothing matches.  Treat the returned records as read-only."
  (when herdrel--state
    (if address
        (when-let* ((record (herdrel-state-terminal herdrel--state address)))
          (when (or (not live) (equal (plist-get record :state) "live"))
            (list record)))
      (herdrel-state-terminals-list herdrel--state live))))

;;; Terminal creation, attachment and templates

(defcustom herdrel-default-env
  '(:TERM "xterm-256color" :COLORTERM "truecolor" :TERM_PROGRAM "herdr")
  "Default environment plist passed to `terminal.run'.
Uses `xterm-256color' (matching Herdr App) so system utilities like macOS
`/usr/bin/vim' and remote hosts work without needing `xterm-ghostty' terminfo."
  :type 'plist
  :group 'herdrel)

(defcustom herdrel-open-terminal-display 'same-window
  "How `herdrel-open-terminal' displays a terminal when no explicit action is set.
User rules in `display-buffer-alist' always take precedence.
- `same-window' (default): reuse an existing visible window if shown;
  otherwise display in the current window (full-frame when unsplit,
  preserving existing splits without forcing a 50/50 split).
- `fullscreen': reuse an existing visible window if shown; otherwise display
  and call `delete-other-windows' to occupy the full frame.
- `default': delegate directly to Emacs's standard `pop-to-buffer'."
  :type '(choice (const :tag "Reuse visible or current window" same-window)
                 (const :tag "Reuse visible or full frame" fullscreen)
                 (const :tag "Standard pop-to-buffer" default))
  :group 'herdrel)

(defun herdrel--display-placement (display-action)
  "Return the `pop-to-buffer' placement action for DISPLAY-ACTION.
DISPLAY-ACTION takes precedence; otherwise derive it from
`herdrel-open-terminal-display' while leaving user rules in
`display-buffer-alist' in control."
  (or display-action
      (unless (eq herdrel-open-terminal-display 'default)
        '((display-buffer-reuse-window
           display-buffer-same-window
           display-buffer-use-some-window)
          (reusable-frames . visible)))))

(defun herdrel--display-buffer (buffer &optional display-action)
  "Display BUFFER respecting `display-buffer-alist' and Herdrel placement.
Optional DISPLAY-ACTION overrides `herdrel-open-terminal-display' for this
call.  Return the selected window."
  (let* ((already-visible (get-buffer-window buffer t))
         (action (herdrel--display-placement display-action))
         (win (progn
                (pop-to-buffer buffer action)
                (selected-window))))
    (when (and (eq herdrel-open-terminal-display 'fullscreen)
               (not already-visible) (null display-action)
               (window-live-p win) (eq (window-buffer win) buffer)
               (not (window-parameter win 'window-side)))
      (delete-other-windows win))
    win))

(cl-defun herdrel-open-terminal (address &key observe resumed display-action)
  "Open or attach to Core terminal ADDRESS and display via `pop-to-buffer'.
OBSERVE attaches read-only without sizing; RESUMED joins passively without
claiming size control; DISPLAY-ACTION overrides `herdrel-open-terminal-display'.
Returns the terminal buffer."
  (herdrel-ensure-connected)
  (let* ((existing (herdrel--live-buffer address))
         (reuse (and existing
                     (buffer-local-value 'herdrel-vt--channel existing)
                     (eq (buffer-local-value 'herdrel-vt--conn existing) herdrel--conn)
                     (eq (buffer-local-value 'herdrel-vt--observe-p existing) (and observe t))))
         (buf (if reuse existing
                (let* ((sz (herdrel-vt-window-grid-size (selected-window)))
                       (new-buf (herdrel-vt-attach
                                 herdrel--conn address
                                 :buffer existing
                                 :cols (or (car sz) 80) :rows (or (cdr sz) 24)
                                 :observe observe :resumed resumed
                                 :on-close #'herdrel--on-vt-close)))
                  (puthash address new-buf herdrel--buffers)
                  (with-current-buffer new-buf
                    (add-hook 'kill-buffer-hook #'herdrel--on-terminal-buffer-kill nil t))
                  new-buf))))
    (herdrel--display-buffer buf display-action)
    (unless observe
      (herdrel-vt-sync-focus buf)
      (herdrel-maybe-mark-seen address))
    buf))

(defun herdrel--normalize-cwd (cwd)
  "Strip redundant trailing POSIX slashes from CWD without file handlers.
Preserve root paths such as \"/\", \"//\", and Windows drive roots like \"C:/\"."
  (cond
   ((string-match-p "\\`/+\\'" cwd)
    (if (equal cwd "//") "//" "/"))
   ((string-match-p "\\`[A-Za-z]:/+\\'" cwd)
    (substring cwd 0 3))
   (t
    (replace-regexp-in-string "/+\\'" "" cwd))))

(cl-defun herdrel-create-terminal (&key argv line template cwd name group on task
                                        (keep t) display-action (attach t))
  "Create a new Core terminal, optionally attach, and display it.
Supply ARGV, LINE or a Core TEMPLATE name.  With TEMPLATE, Core combines
the template body and TASK into its first message.  Otherwise Herdrel
sends TASK after attaching.  Omit all three launch options for a shell.
Pass CWD to the target machine ON without redundant trailing slashes.
NAME sets the terminal name, GROUP the logical group, KEEP process
retention (default t), DISPLAY-ACTION the placement and ATTACH non-nil
(default t) whether to create and display a terminal view.  Return
(ADDRESS . BUF); BUF is nil when ATTACH is nil."
  (when (and template (or argv line (not (herdrel--nonempty template))))
    (user-error "Supply a nonempty template name without argv or line"))
  (herdrel-vt-ensure-ghostel)
  (herdrel-ensure-connected)
  (let* ((sz (herdrel-vt-window-grid-size (selected-window)))
         (facts (herdrel-vt-collect-facts (selected-frame)))
         (env (copy-sequence herdrel-default-env))
         (bg (and (listp facts) (plist-get facts :bg)))
         (clean-name (and (stringp name) (let ((s (string-trim name)))
                                           (unless (string-empty-p s) s))))
         (labels (list :herdrel.client "emacs" :herdr.seen "0"))
         (params (list :env (if (and bg (not (plist-member env :COLORFGBG)))
                                (plist-put env :COLORFGBG
                                           (if (herdrel-color-light-p bg) "0;15" "15;0"))
                              env)
                       :keep (if keep t :json-false)
                       :size (list :cols (or (car sz) 80) :rows (or (cdr sz) 24))
                       :display facts)))
    (when clean-name
      (setq labels (plist-put labels :herdrel.name clean-name)
            params (plist-put params :name clean-name)))
    (setq params (plist-put params :labels labels))
    (cond (template
           (setq params (plist-put params :argv
                                   (if (herdrel--nonempty task)
                                       (vector template task)
                                     (vector template)))))
          (argv (setq params (plist-put params :argv (vconcat argv))))
          ((and (stringp line) (not (string-empty-p line)))
           (setq params (plist-put params :line line))))
    (when (and (stringp cwd) (not (string-empty-p cwd)))
      ;; Core seeds the child's PWD with this string; strip redundant trailing
      ;; slashes so shells like zsh do not inherit a trailing-slash PWD.
      (setq params (plist-put params :cwd (herdrel--normalize-cwd cwd))))
    (when (and (stringp on) (not (string-empty-p on)))
      (setq params (plist-put params :on on)))
    ;; Core can wait up to 60 seconds for a template's first status report.
    (let* ((timeout (when template (max 75 jsonrpc-default-request-timeout)))
           (res (herdrel-rpc-request herdrel--conn 'terminal.run params timeout))
           (first (plist-get res :first_message))
           (addr (or (and (stringp (plist-get res :address)) (plist-get res :address))
                     (error "Herdrel: terminal.run returned no address: %S" res))))
      (when (and first (not (eq (plist-get first :sent) t)))
        (display-warning 'herdrel
                         (format "Created terminal %s, but first message was not sent: %s"
                                 addr (or (plist-get first :reason) "unknown reason"))))
      (when (and (stringp group) (not (string-empty-p (string-trim group))))
        (condition-case err
            (herdrel-terminal-set-group addr group)
          (error
           (display-warning
            'herdrel
            (format "Created terminal %s, but could not confirm group %S: %s"
                    addr group (error-message-string err))))))
      (let ((buf (when attach
                   (herdrel-open-terminal addr :display-action display-action))))
        (when (and (not template) (herdrel--nonempty task))
          (herdrel-send-text addr task))
        (cons addr buf)))))

(defun herdrel-list-templates ()
  "Return list of `TemplateInfo' plists from Core `templates.list'."
  (append (plist-get (herdrel--rpc 'templates.list) :templates) nil))

;;; Terminal input and lifecycle

(defun herdrel-send-text (address text &optional force)
  "Send TEXT to Core terminal ADDRESS via `terminal.send'.
When FORCE is non-nil, pass `:force t' to bypass busy-input guards."
  (let ((params (list :terminal address :text text)))
    (when force (setq params (plist-put params :force t)))
    (herdrel--rpc 'terminal.send params)))

(defun herdrel-interrupt-terminal (address)
  "Send an interrupt signal to Core terminal ADDRESS."
  (herdrel--rpc 'terminal.interrupt (list :terminal address)))

(defun herdrel-kill-terminal (address)
  "Explicitly terminate Core terminal ADDRESS (ending its program)."
  (herdrel--rpc 'terminal.kill (list :terminal address)))

(defun herdrel-remove-terminal (address)
  "Remove finished terminal record ADDRESS from Core."
  (herdrel--rpc 'terminal.rm (list :terminal address)))

;;; Terminal names, unread state and pins

(defun herdrel--check-field-address (address)
  "Require a local or machine-qualified terminal ADDRESS before writing."
  (unless (and (stringp address)
               (string-match-p "\\`[^/[:space:]]+\\(?:/[^/[:space:]]+\\)?\\'" address))
    (user-error "Invalid terminal address: %S" address)))

(defun herdrel-rename-terminal (address new-name)
  "Set display name label `herdrel.name' to NEW-NAME for terminal ADDRESS."
  (herdrel--check-field-address address)
  (herdrel--rpc 'terminal.label
                (list :terminal address :labels (list :herdrel.name (or new-name "")))))

(defun herdrel--set-unread (address unread)
  "Set the seen turn for ADDRESS according to UNREAD, even without a VT."
  (herdrel--check-field-address address)
  (herdrel-ensure-connected)
  (let* ((rec (car (herdrel-terminals :address address)))
         (turn (or (plist-get rec :turn) 0)))
    (unless rec (user-error "Unknown terminal: %s" address))
    (when (and unread (<= turn 0))
      (user-error "Terminal %s has no completed turn to mark unread" address))
    (let ((seen (if unread (1- turn) turn)))
      (prog1 (herdrel--rpc 'terminal.label
                           (list :terminal address
                                 :labels (list :herdr.seen (number-to-string seen))))
        (puthash address seen herdrel--seen-written)))))

(defun herdrel-mark-unread (address)
  "Mark terminal ADDRESS unread by writing `herdr.seen=<turn - 1>'."
  (herdrel--set-unread address t))

(defun herdrel-set-pinned (address pinned)
  "Pin (PINNED non-nil -> `herdr.pinned=1') or unpin (`herdr.pinned=') ADDRESS."
  (herdrel--check-field-address address)
  (herdrel--rpc 'terminal.label
                (list :terminal address :labels (list :herdr.pinned (if pinned "1" "")))))

;;; Logical groups

(defun herdrel-groups ()
  "Return list of group plists `(:name STRING :terminals VECTOR)' from cached doc."
  (let ((gs (plist-get herdrel--doc :groups)))
    (if (sequencep gs) (append gs nil) nil)))

(defun herdrel-group-names ()
  "Return list of logical group names."
  (mapcar (lambda (g) (plist-get g :name)) (herdrel-groups)))

(defun herdrel--update-doc (transform-fn)
  "Apply TRANSFORM-FN to the `herdrel' document via CAS and update local cache."
  (herdrel-ensure-connected)
  (when (equal herdrel-document-name "herdr-app")
    (user-error "The herdr-app document is reserved for Herdr App"))
  (let ((res (herdrel-state-doc-cas-update
              herdrel--conn herdrel-document-name
              (lambda (cur)
                (funcall transform-fn (or cur '(:groups [])))))))
    (herdrel--cache-doc res)
    (run-hooks 'herdrel-ui-refresh-hook)
    herdrel--doc))

(defun herdrel-group-create (name)
  "Create logical group NAME in the `herdrel' Core document if absent."
  (when (or (not (stringp name)) (string-empty-p (string-trim name)))
    (user-error "Group name cannot be empty"))
  (let ((clean (string-trim name)))
    (herdrel--update-doc
     (lambda (doc)
       (let ((groups (append (plist-get doc :groups) nil)))
         (unless (seq-some (lambda (g) (equal (plist-get g :name) clean)) groups)
           (setq groups (append groups (list (list :name clean :terminals [])))))
         (list :groups (vconcat groups)))))))

(defun herdrel--relabel-group (old-name new-value)
  "Set `herdrel.group' to NEW-VALUE on all live terminals labeled OLD-NAME."
  (when herdrel--state
    (dolist (rec (herdrel-state-terminals-list herdrel--state t))
      (when (equal (herdrel-state-label rec "herdrel.group") old-name)
        (herdrel-rpc-async-request
         herdrel--conn 'terminal.label
         (list :terminal (plist-get rec :address)
               :labels (list :herdrel.group new-value)))))))

(defun herdrel-group-rename (old-name new-name)
  "Rename logical group OLD-NAME to NEW-NAME and update matching terminal labels."
  (let ((clean (string-trim new-name)))
    (when (string-empty-p clean)
      (user-error "New group name cannot be empty"))
    (herdrel--update-doc
     (lambda (doc)
       (list :groups
             (vconcat (mapcar (lambda (g)
                                (if (equal (plist-get g :name) old-name)
                                    (list :name clean :terminals (plist-get g :terminals))
                                  g))
                              (append (plist-get doc :groups) nil))))))
    (herdrel--relabel-group old-name clean)))

(defun herdrel-group-delete (name)
  "Remove logical group NAME from the `herdrel' document (terminals keep running)."
  (herdrel--update-doc
   (lambda (doc)
     (list :groups
           (vconcat (seq-remove (lambda (g) (equal (plist-get g :name) name))
                                (append (plist-get doc :groups) nil))))))
  (herdrel--relabel-group name ""))

(defun herdrel-terminal-set-group (address group)
  "Assign terminal ADDRESS to logical GROUP.
Pass nil or an empty string to remove the group.
Writes the authoritative `herdrel' document via CAS first and only updates
the derived `herdrel.group' label after the document write succeeds."
  (herdrel--check-field-address address)
  (herdrel-ensure-connected)
  (let ((clean (and (stringp group) (string-trim group))))
    (when (and clean (string-empty-p clean)) (setq clean nil))
    (herdrel--update-doc
     (lambda (doc)
       (let* ((found nil)
              (groups
               (mapcar
                (lambda (g)
                  (let* ((gname (plist-get g :name))
                         (terms (seq-remove (lambda (a) (equal a address))
                                            (append (plist-get g :terminals) nil))))
                    (when (and clean (equal gname clean))
                      (setq found t
                            terms (append terms (list address))))
                    (list :name gname :terminals (vconcat terms))))
                (append (plist-get doc :groups) nil))))
         (when (and clean (not found))
           (setq groups (append groups (list (list :name clean :terminals (vector address))))))
         (list :groups (vconcat groups)))))
    (herdrel-rpc-async-request
     herdrel--conn 'terminal.label
     (list :terminal address
           :labels (list :herdrel.group (or clean ""))))))

;;; Writable terminal fields

(defun herdrel-terminal-set-field (address field value)
  "Set FIELD on terminal ADDRESS to VALUE without prompting.
Use a string for `name' or `group', or nil to clear the override.
Use t or nil for `pinned' and `unread'.  Marking unread requires a
completed turn.  Marking read acknowledges the current cached turn.
Other fields from `herdrel-terminal-field' are read-only.
Core events update cached terminal records asynchronously."
  (pcase field
    ((or 'name 'group)
     (unless (or (null value) (stringp value))
       (user-error "Expected a string or nil for %s" field))
     (if (eq field 'group)
         (herdrel-terminal-set-group address value)
       (herdrel-rename-terminal address value)))
    ((or 'pinned 'unread)
     (unless (booleanp value)
       (user-error "Expected t or nil for %s" field))
     (cond ((eq field 'pinned) (herdrel-set-pinned address value))
           (value (herdrel-mark-unread address))
           (t (herdrel--set-unread address nil))))
    (_ (user-error "Unknown or read-only terminal field: %S" field))))

;;; Remote machines

(defun herdrel--machine-rpc (method params &optional timeout)
  "Invoke machine RPC METHOD with PARAMS/TIMEOUT and refresh machine list."
  (prog1 (herdrel--rpc method params timeout)
    (ignore-errors (herdrel-refresh-machines))))

(cl-defun herdrel-add-machine (target &key name via session temporary)
  "Register SSH TARGET or a custom VIA command with Core.
For VIA, pass nil as TARGET and supply NAME.  SSH defaults NAME to the
target host.  SESSION selects the remote Core session.  TEMPORARY marks
a short-lived machine without scheduling automatic removal."
  (let* ((target (and target (herdrel--nonempty (string-trim target))))
         (via (and via (not (string-blank-p via)) via))
         (name (and name (herdrel--nonempty (string-trim name))))
         (session (and session (herdrel--nonempty (string-trim session))))
         (params (cond ((and target via) (user-error "Choose either SSH or Via"))
                       (target (list :target target))
                       ((not via) (user-error "Provide an SSH target or Via command"))
                       ((not name) (user-error "Via requires a machine name"))
                       (t (list :via via)))))
    (when name (setq params (plist-put params :name name)))
    (when session (setq params (plist-put params :session session)))
    (when temporary (setq params (plist-put params :temporary t)))
    (herdrel--machine-rpc 'machine.add params 30)))

(defun herdrel-connect-machine (machine)
  "Reconnect remote MACHINE via `machine.connect'."
  (herdrel--machine-rpc 'machine.connect (list :machine machine) 30))

(defun herdrel-rename-machine (machine new-name)
  "Rename remote MACHINE to NEW-NAME via `machine.rename'."
  (herdrel--machine-rpc 'machine.rename (list :machine machine :new_name new-name)))

(defun herdrel-remove-machine (machine)
  "Forget remote MACHINE via `machine.rm' (remote programs keep running)."
  (herdrel--machine-rpc 'machine.rm (list :machine machine)))

;;; File reads and uploads

(defcustom herdrel-put-chunk-size (* 512 1024)
  "Raw byte chunk size for `terminal.put_chunk' uploads (max 1 MiB)."
  :type 'integer
  :group 'herdrel)

(cl-defun herdrel-read-file-via-core (path &key machine cwd offset limit)
  "Read file PATH through Core `file.read'.
Optional keywords MACHINE selects a remote host, CWD resolves relative
paths, OFFSET sets the starting byte offset, and LIMIT caps bytes read."
  (let ((params (list :path path)))
    (dolist (pair (list (cons :on machine) (cons :cwd cwd)
                        (cons :offset offset) (cons :limit limit)))
      (when (cdr pair) (setq params (plist-put params (car pair) (cdr pair)))))
    (herdrel--rpc 'file.read params)))

(defun herdrel--random-hex-id ()
  "Generate a 32-char lowercase hex transfer ID for `terminal.put_begin'."
  (mapconcat (lambda (_) (format "%08x" (random #x100000000))) '(1 2 3 4) ""))

(defun herdrel-put-bytes (address filename raw-bytes)
  "Upload unibyte RAW-BYTES named FILENAME to Core terminal ADDRESS.
Uses chunked `terminal.put_begin/chunk/finish' for local terminals when
`put_chunks' is advertised, else `terminal.put'.  Returns `PutResult'."
  (herdrel-ensure-connected)
  (let* ((raw (herdrel-transport--as-unibyte raw-bytes))
         (total (string-bytes raw))
         (use-chunks (and (not (herdrel-address-machine address))
                          (herdrel-rpc-feature-p herdrel--conn "put_chunks")
                          (> total 0))))
    (when (> total (* 8 1024 1024))
      (user-error "File %s (%d bytes) exceeds Core 8 MiB upload limit" filename total))
    (if use-chunks
        (let ((transfer (herdrel--random-hex-id))
              (chunk-sz (min (* 1024 1024) (max 1024 herdrel-put-chunk-size)))
              (offset 0)
              (finished nil))
          (herdrel--rpc 'terminal.put_begin
                        (list :terminal address :name filename
                              :bytes total :transfer transfer))
          (unwind-protect
              (progn
                (while (< offset total)
                  (let ((end (min total (+ offset chunk-sz))))
                    (herdrel--rpc 'terminal.put_chunk
                                  (list :transfer transfer :offset offset
                                        :data (base64-encode-string
                                               (substring raw offset end) t))
                                  30)
                    (setq offset end)))
                (prog1 (herdrel--rpc 'terminal.put_finish
                                     (list :transfer transfer) 30)
                  (setq finished t)))
            (unless finished
              (ignore-errors
                (herdrel--rpc 'terminal.put_abort (list :transfer transfer))))))
      (herdrel--rpc 'terminal.put
                    (list :terminal address :name filename
                          :data (base64-encode-string raw t))
                    30))))

(defun herdrel-put-local-file (address local-file)
  "Upload LOCAL-FILE to Core terminal ADDRESS and return `PutResult' plist."
  (let* ((expanded (expand-file-name local-file))
         (fname (file-name-nondirectory expanded))
         (bytes (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally expanded)
                  (buffer-string))))
    (herdrel-put-bytes address fname bytes)))

;;; Command execution

(cl-defun herdrel-exec-via-core (argv &key machine cwd (timeout 15))
  "Execute ARGV via Core `machine.exec' and return decoded stdout/stderr plist.
Optional keywords MACHINE targets a remote host, CWD sets the working
directory, and TIMEOUT sets execution timeout in seconds (default 15)."
  (let ((params (list :argv (vconcat argv))))
    (dolist (pair (list (cons :on machine) (cons :cwd cwd) (cons :timeout timeout)))
      (when (cdr pair) (setq params (plist-put params (car pair) (cdr pair)))))
    (let ((res (herdrel--rpc 'machine.exec params (or timeout 15))))
      (list :code (plist-get res :code)
            :signal (plist-get res :signal)
            :stdout (decode-coding-string
                     (base64-decode-string (or (plist-get res :stdout) ""))
                     'utf-8)
            :stderr (decode-coding-string
                     (base64-decode-string (or (plist-get res :stderr) ""))
                     'utf-8)
            :truncated (plist-get res :truncated)
            :timed_out (plist-get res :timed_out)))))

(provide 'herdrel-core)
;;; herdrel-core.el ends here
