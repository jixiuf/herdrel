;;; herdrel-chat.el --- Org chat view for fx sessions -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; An Org view of an fx coding agent session, fed asynchronously through
;; Herdr Core's `machine.exec' so it works for local and remote machines.
;; fx's CLI answers the questions, its session log supplies the turn in
;; progress, and `herdrel-org' converts the Markdown to Org text.
;;
;; The transcript is read-only; the buffer refreshes on a timer while it
;; exists and keeps the previous rendering when a refresh fails.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org)
(require 'herdrel-core)
(require 'herdrel-commands)
(require 'herdrel-rpc)
(require 'herdrel-org)
(require 'herdrel-fx)

(defcustom herdrel-chat-refresh-interval 2.0
  "Seconds between two refreshes of a Herdrel chat buffer."
  :type 'number
  :group 'herdrel)

(defcustom herdrel-chat-history-tail 200
  "Number of finished fx turns fetched for a chat buffer.
Smaller values read faster from large sessions."
  :type 'integer
  :group 'herdrel)

(defcustom herdrel-chat-show-tool-input nil
  "When non-nil, show each tool call's JSON input under its summary."
  :type 'boolean
  :group 'herdrel)

(defvar-local herdrel-chat--address nil
  "Terminal address this chat buffer follows.")

(defvar-local herdrel-chat--machine nil
  "Remote machine of `herdrel-chat--address', or nil for local.")

(defvar-local herdrel-chat--cwd nil
  "Working directory of the chat's terminal on its machine.")

(defvar-local herdrel-chat--terminal-pid nil
  "Process id of the chat's terminal, when Core reports one.")

(defvar-local herdrel-chat--session nil
  "Latest live fx session plist for this chat buffer, or nil.")

(defvar-local herdrel-chat--items nil
  "Chat items last rendered in this buffer.")

(defvar-local herdrel-chat--error nil
  "Last refresh error text, or nil.")

(defvar-local herdrel-chat--busy nil
  "Non-nil while a refresh request is in flight.")

(defvar-local herdrel-chat--generation 0
  "Counter marking the newest refresh; stale callbacks are ignored.")

(defvar-local herdrel-chat--timer nil
  "Repeat timer refreshing this chat buffer, or nil.")

(defun herdrel-chat--shell-quote (text)
  "Quote TEXT for a POSIX shell."
  (concat "'" (replace-regexp-in-string "'" "'\\''" text t t) "'"))

(defun herdrel-chat--login-argv (cwd command)
  "Return argv running COMMAND via the login shell after cd to CWD.
CWD may be nil or empty to keep Core's working directory."
  (let ((line (if (and (stringp cwd) (not (string-empty-p cwd)))
                  (concat "cd " (herdrel-chat--shell-quote cwd) " && " command)
                command)))
    (list "sh" "-c"
          "exec \"${SHELL:-/bin/sh}\" -lc \"$1\" </dev/null"
          "sh" line)))

(defun herdrel-chat--decode (value)
  "Decode base64 string VALUE as UTF-8 text, or return nil."
  (when (stringp value)
    (condition-case nil
        (decode-coding-string (base64-decode-string value) 'utf-8)
      (error nil))))

(defun herdrel-chat--exec-result (result)
  "Convert machine.exec RESULT plist to a decoded plist, or nil."
  (when (listp result)
    (list :code (plist-get result :code)
          :stdout (herdrel-chat--decode (plist-get result :stdout))
          :stderr (herdrel-chat--decode (plist-get result :stderr))
          :timed-out (plist-get result :timed_out))))

(defun herdrel-chat--exec-async (buffer argv callback)
  "Run ARGV on BUFFER's machine and call CALLBACK with its result.
CALLBACK receives a decoded plist with :code, :stdout and :stderr, or
nil when the request failed or timed out."
  (let ((machine (buffer-local-value 'herdrel-chat--machine buffer))
        (cwd (buffer-local-value 'herdrel-chat--cwd buffer))
        (delivered nil))
    (cl-flet ((deliver (result)
                (unless delivered
                  (setq delivered t)
                  (when (buffer-live-p buffer)
                    (funcall callback result)))))
      (condition-case nil
          (let ((params (list :argv (vconcat argv) :timeout 15)))
            (when machine (setq params (plist-put params :on machine)))
            (when cwd (setq params (plist-put params :cwd cwd)))
            (herdrel-ensure-connected)
            (herdrel-rpc-async-request
             herdrel--conn 'machine.exec params
             :timeout 15
             :success-fn (lambda (result)
                           (deliver (herdrel-chat--exec-result result)))
             :error-fn (lambda (_error) (deliver nil))
             :timeout-fn (lambda () (deliver nil))))
        (error (deliver nil))))))

(defun herdrel-chat--single-line (text)
  "Return TEXT on one line, or an empty string."
  (if (stringp text)
      (replace-regexp-in-string "[\r\n]+" " " (string-trim text) t t)
    ""))

(defun herdrel-chat--insert-heading (title id)
  "Insert Org heading TITLE tagged with chat item ID."
  (insert (propertize title 'herdrel-chat-item id) "\n"))

(defun herdrel-chat--insert-markdown (text)
  "Insert Markdown TEXT converted to Org at point."
  (when (stringp text)
    (let ((converted (herdrel-org-convert text 2)))
      (unless (string-empty-p converted)
        (insert converted)
        (unless (string-suffix-p "\n" converted)
          (insert "\n"))))))

(defun herdrel-chat--insert-item (item)
  "Insert the Org representation of chat ITEM at point."
  (let ((kind (plist-get item :kind))
        (id (plist-get item :id)))
    (pcase kind
      ('user
       (herdrel-chat--insert-heading "* You" id)
       (herdrel-chat--insert-markdown (plist-get item :text))
       (let ((images (or (plist-get item :images) 0)))
         (when (and (integerp images) (> images 0))
           (insert (format "[%d image%s attached]\n"
                           images (if (= images 1) "" "s")))))
       (insert "\n"))
      ('agent
       (herdrel-chat--insert-heading "* Assistant" id)
       (herdrel-chat--insert-markdown (plist-get item :text))
       (insert "\n"))
      ('reasoning
       (herdrel-chat--insert-heading "** Thinking" id)
       (herdrel-chat--insert-markdown (plist-get item :text))
       (insert "\n"))
      ('tool
       (let ((name (or (plist-get item :name) "tool"))
             (summary (plist-get item :summary))
             (state (plist-get item :state))
             (input (plist-get item :input)))
         (herdrel-chat--insert-heading
          (format "** Tool: %s%s" name
                  (cond ((eq state 'running) " (running)")
                        ((eq state 'failed) " (failed)")
                        (t "")))
          id)
         (unless (string-empty-p (string-trim (or summary "")))
           (insert (format ": %s\n"
                           (herdrel-chat--single-line summary))))
         (when (and herdrel-chat-show-tool-input
                    (stringp input) (not (string-empty-p input)))
           (insert "#+begin_src json\n" input "\n#+end_src\n"))
         (insert "\n")))
      ('notice
       (insert (format "- Note: %s\n\n"
                       (or (plist-get item :text) ""))))
      (_ nil))))

(defun herdrel-chat--status-line ()
  "Return the status text for the current chat buffer."
  (let* ((session herdrel-chat--session)
         (id (and session (plist-get session :id)))
         (state (and session (plist-get session :state)))
         (model (and session (plist-get session :model)))
         (parts (delq nil
                      (list (concat "fx: " (or herdrel-chat--address "?"))
                            id
                            (and (stringp state)
                                 (not (string-empty-p state))
                                 state)
                            (and (stringp model)
                                 (not (string-empty-p model))
                                 model)
                            (and (not session)
                                 (not herdrel-chat--error)
                                 "loading")
                            herdrel-chat--error))))
    (mapconcat #'identity parts " · ")))

(defun herdrel-chat--render (buffer items status)
  "Render ITEMS and STATUS header line in chat BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (was-end (or (= (point-min) (point-max)) (eobp)))
            (line (line-number-at-pos)))
        (erase-buffer)
        (if (null items)
            (insert (or status "No fx turns yet.") "\n")
          (dolist (item items)
            (herdrel-chat--insert-item item)))
        (goto-char (point-min))
        (if was-end
            (goto-char (point-max))
          (forward-line (1- line)))
        (setq-local header-line-format
                    (when (and (stringp status)
                               (not (string-empty-p status)))
                      (replace-regexp-in-string "%" "%%" status t t)))
        (set-buffer-modified-p nil)))))

(defun herdrel-chat--active-p (buffer generation)
  "Return non-nil when BUFFER is live and still at GENERATION."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (and (equal generation herdrel-chat--generation)
              herdrel-chat--busy))))

(defun herdrel-chat--guard (buffer generation thunk)
  "Run THUNK for chat BUFFER at GENERATION, reporting any error.
An error completes the refresh with its message so the buffer never
stays busy or stuck on an old waiting state."
  (condition-case err
      (funcall thunk)
    (error
     (when (herdrel-chat--active-p buffer generation)
       (herdrel-chat--complete buffer generation
                               (format "fx chat error: %s"
                                       (error-message-string err))
                               nil)))))

(defun herdrel-chat--complete (buffer generation error items)
  "Finish a refresh of chat BUFFER at GENERATION with ERROR and ITEMS.
Render ITEMS on success; on ERROR keep the previous rendering and put
ERROR into the header line."
  (when (herdrel-chat--active-p buffer generation)
    (with-current-buffer buffer
      (setq-local herdrel-chat--busy nil)
      (if error
          (progn
            (setq-local herdrel-chat--error error)
            (herdrel-chat--render buffer herdrel-chat--items
                                  (herdrel-chat--status-line)))
        (setq-local herdrel-chat--error nil)
        (setq-local herdrel-chat--items (or items nil))
        (herdrel-chat--render buffer herdrel-chat--items
                              (herdrel-chat--status-line))))))

(defun herdrel-chat--log-command (id)
  "Return the shell command tailing fx session ID's log, or nil."
  (when (stringp id)
    (let ((safe (replace-regexp-in-string "[^A-Za-z0-9_-]" "" id)))
      (when (and (not (string-empty-p safe))
                 (not (string-match-p "[\r\n]" safe)))
        (format "tail -n 400 \"${FX_HOME:-$HOME/.fx}/sessions/v2/%s/log.jsonl\" 2>/dev/null"
                safe)))))

(defun herdrel-chat--valid-session-id (text)
  "Return a valid fx session id from TEXT, or nil."
  (when (stringp text)
    (let ((id (string-trim text)))
      (and (not (string-empty-p id))
           (string-match-p "\\`[A-Za-z0-9_-]+\\'" id)
           id))))

(defun herdrel-chat--pid-session-command (pid)
  "Return the shell command looking up the fx session locked to PID.
Return nil when PID is not a positive integer."
  (when (and (integerp pid) (> pid 0))
    (let ((p (herdrel-chat--shell-quote (number-to-string pid))))
      (concat
       "for f in \"${FX_HOME:-$HOME/.fx}/sessions/v2\"/*/lock; do "
       "[ -f \"$f\" ] || continue; "
       "p=$(tr -d ' \\n\\r' < \"$f\" 2>/dev/null); "
       "[ \"$p\" = " p " ] || continue; "
       "id=${f%/lock}; id=${id##*/}; "
       "[ -n \"$id\" ] && printf '%s\\n' \"$id\"; break; done"))))

(defun herdrel-chat--handle-log (buffer generation items history-len result)
  "Finish chat BUFFER at GENERATION with ITEMS plus live log RESULT.
HISTORY-LEN is the number of finished turns already in ITEMS; a log turn
at or below it is finished and is not appended again."
  (when (herdrel-chat--active-p buffer generation)
    (let* ((turn (and result
                      (eql (plist-get result :code) 0)
                      (herdrel-fx-parse-live-turn
                       (plist-get result :stdout))))
           (live (and turn
                      (> (or (plist-get turn :turn) 0) history-len)
                      (plist-get turn :items))))
      (herdrel-chat--complete buffer generation nil
                              (append items live)))))

(defun herdrel-chat--request-live-turn (buffer generation session items history-len)
  "Request the log turn for fx SESSION into chat BUFFER at GENERATION.
ITEMS are already parsed finished turns and HISTORY-LEN their count."
  (let* ((id (plist-get session :id))
         (cwd (buffer-local-value 'herdrel-chat--cwd buffer))
         (comment (herdrel-chat--log-command id)))
    (if (not comment)
        (herdrel-chat--complete buffer generation nil items)
      (herdrel-chat--exec-async
       buffer
       (herdrel-chat--login-argv cwd comment)
       (lambda (result)
         (herdrel-chat--guard
          buffer generation
          (lambda ()
            (herdrel-chat--handle-log
             buffer generation items history-len result))))))))

(defun herdrel-chat--handle-detail (buffer generation session result)
  "Handle fx session detail RESULT for chat BUFFER at GENERATION.
SESSION is the live fx session plist."
  (when (herdrel-chat--active-p buffer generation)
    (let ((code (and result (plist-get result :code)))
          (stdout (and result (plist-get result :stdout)))
          (stderr (and result (plist-get result :stderr)))
          (items nil))
      (cond
       ((null result)
        (herdrel-chat--complete buffer generation
                                "fx session request failed" nil))
       ((not (eql code 0))
        (herdrel-chat--complete
         buffer generation
         (format "fx session failed: %s"
                 (or (herdrel-chat--single-line stderr) "unknown error"))
         nil))
       (t
        (let* ((detail (herdrel-fx-parse-detail stdout))
               (history-len (or (plist-get detail :history-len) 0))
               (state (plist-get session :state)))
          (setq items (plist-get detail :items))
          (if (member state '("working" "unknown" ""))
              (herdrel-chat--request-live-turn
               buffer generation session items history-len)
            (herdrel-chat--complete buffer generation nil items))))))))

(defun herdrel-chat--request-detail (buffer generation session cwd)
  "Request finished turns for fx SESSION into chat BUFFER at GENERATION.
CWD is the terminal's working directory."
  (when (herdrel-chat--active-p buffer generation)
    (herdrel-chat--exec-async
     buffer
     (herdrel-chat--login-argv
      cwd
      (format "fx session %s --json --tail %d"
              (herdrel-chat--shell-quote (plist-get session :id))
              herdrel-chat-history-tail))
     (lambda (detail)
       (herdrel-chat--guard
        buffer generation
        (lambda ()
          (herdrel-chat--handle-detail
           buffer generation session detail)))))))

(defun herdrel-chat--request-session-pid (buffer generation pid cwd)
  "Find the fx session locked to PID for chat BUFFER at GENERATION.
CWD is the terminal's working directory."
  (let ((command (herdrel-chat--pid-session-command pid)))
    (if (not command)
        (herdrel-chat--complete
         buffer generation
         (format "Waiting for a live fx session in %s" (or cwd "this directory"))
         nil)
      (herdrel-chat--exec-async
       buffer
       (herdrel-chat--login-argv cwd command)
       (lambda (result)
         (herdrel-chat--guard
          buffer generation
          (lambda ()
            (let ((id (and result
                           (eql (plist-get result :code) 0)
                           (herdrel-chat--valid-session-id
                            (plist-get result :stdout)))))
              (if (not id)
                  (herdrel-chat--complete
                   buffer generation
                   (format "Waiting for a live fx session in %s"
                           (or cwd "this directory"))
                   nil)
                (let ((session (list :id id :pid pid :state "unknown"
                                     :model nil :workspace-root cwd
                                     :updated 0 :agents nil)))
                  (when (buffer-live-p buffer)
                    (with-current-buffer buffer
                      (setq-local herdrel-chat--session session)))
                  (herdrel-chat--request-detail
                   buffer generation session cwd)))))))))))

(defun herdrel-chat--handle-live (buffer generation result)
  "Handle fx live sessions RESULT for chat BUFFER at GENERATION."
  (when (herdrel-chat--active-p buffer generation)
    (with-current-buffer buffer
      (let* ((code (and result (plist-get result :code)))
             (stdout (and result (plist-get result :stdout)))
             (stderr (and result (plist-get result :stderr)))
             (cwd herdrel-chat--cwd)
             (pid herdrel-chat--terminal-pid))
        (cond
         ((null result)
          (herdrel-chat--complete buffer generation
                                  "fx request failed" nil))
         ((not (eql code 0))
          (herdrel-chat--complete
           buffer generation
           (format "fx sessions failed: %s"
                   (or (herdrel-chat--single-line stderr) "unknown error"))
           nil))
         (t
          (let* ((parsed (herdrel-fx-parse-live-response stdout))
                 (sessions (plist-get parsed :sessions)))
            (cond
             ((not parsed)
              (herdrel-chat--complete
               buffer generation
               (format "Unrecognized fx sessions output in %s"
                       (or cwd "this directory"))
               nil))
             ((null sessions)
              (if (integerp pid)
                  (herdrel-chat--request-session-pid
                   buffer generation pid cwd)
                (herdrel-chat--complete
                 buffer generation
                 (format "Waiting for a live fx session in %s"
                         (or cwd "this directory"))
                 nil)))
             (t
              (let ((session (herdrel-fx-select-session sessions pid cwd)))
                (setq-local herdrel-chat--session session)
                (herdrel-chat--request-detail
                 buffer generation session cwd)))))))))))

(defun herdrel-chat--request-live (buffer generation cwd)
  "Ask fx for live sessions for chat BUFFER at GENERATION in CWD."
  (herdrel-chat--exec-async
   buffer
   (herdrel-chat--login-argv
    cwd
    "fx sessions --live --all --json 2>/dev/null || fx sessions --live --json")
   (lambda (result)
     (herdrel-chat--guard
      buffer generation
      (lambda ()
        (herdrel-chat--handle-live buffer generation result))))))

(defun herdrel-chat--refresh (buffer)
  "Start an asynchronous refresh of chat BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq-local herdrel-chat--busy t)
      (setq-local herdrel-chat--generation (1+ herdrel-chat--generation))
      (let ((generation herdrel-chat--generation)
            (address herdrel-chat--address))
        (condition-case err
            (progn
              (herdrel-ensure-connected)
              (let ((rec (car (herdrel-terminals :address address))))
                (if (not rec)
                    (herdrel-chat--complete
                     buffer generation "Terminal is no longer known to Core" nil)
                  (setq-local herdrel-chat--machine
                              (herdrel-address-machine address))
                  (setq-local herdrel-chat--cwd (herdrel-terminal-cwd rec))
                  (setq-local herdrel-chat--terminal-pid
                              (herdrel-fx-terminal-pid rec))
                  (herdrel-chat--request-live
                   buffer generation herdrel-chat--cwd))))
          (error
           (herdrel-chat--complete
            buffer generation
            (format "fx refresh failed: %s" (error-message-string err))
            nil)))))))

(defun herdrel-chat--timer-tick (buffer)
  "Refresh chat BUFFER from its timer when it is not busy."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (unless herdrel-chat--busy
        (herdrel-chat--refresh buffer)))))

(defun herdrel-chat--schedule (buffer)
  "Start the refresh timer for chat BUFFER if not already scheduled."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (unless (timerp herdrel-chat--timer)
        (setq-local herdrel-chat--timer
                    (run-at-time herdrel-chat-refresh-interval
                                 herdrel-chat-refresh-interval
                                 #'herdrel-chat--timer-tick buffer))))))

(defun herdrel-chat--cleanup ()
  "Cancel the refresh timer of the current chat buffer."
  (when (timerp herdrel-chat--timer)
    (cancel-timer herdrel-chat--timer))
  (setq-local herdrel-chat--timer nil))

(defvar herdrel-chat-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map org-mode-map)
    (define-key map (kbd "g") #'herdrel-chat-refresh)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `herdrel-chat-mode'.")

;;;###autoload
(define-derived-mode herdrel-chat-mode org-mode "Herdr-Chat"
  "Major mode for an Org view of an fx chat transcript.
The transcript is read-only and refreshed asynchronously by
`herdrel-chat-refresh'."
  (setq-local buffer-read-only t)
  (setq-local truncate-lines nil)
  (setq-local herdrel-chat--address nil)
  (setq-local herdrel-chat--machine nil)
  (setq-local herdrel-chat--cwd nil)
  (setq-local herdrel-chat--terminal-pid nil)
  (setq-local herdrel-chat--session nil)
  (setq-local herdrel-chat--items nil)
  (setq-local herdrel-chat--error nil)
  (setq-local herdrel-chat--busy nil)
  (setq-local herdrel-chat--generation 0)
  (setq-local herdrel-chat--timer nil)
  (add-hook 'kill-buffer-hook #'herdrel-chat--cleanup nil t))

;;;###autoload
(defun herdrel-chat-refresh ()
  "Refresh the current fx chat buffer from fx's CLI."
  (interactive)
  (unless (derived-mode-p 'herdrel-chat-mode)
    (user-error "Not in a Herdrel chat buffer"))
  (herdrel-chat--refresh (current-buffer)))

;;;###autoload
(defun herdrel-chat-open (address)
  "Open an Org chat view for fx terminal ADDRESS."
  (interactive (list (herdrel--current-or-read-terminal
                      "Chat with fx terminal: " t)))
  (herdrel-chat-open-terminal address))

;;;###autoload
(defun herdrel-chat-open-terminal (address)
  "Open or reuse the fx chat buffer for terminal ADDRESS.
Return the chat buffer."
  (herdrel-ensure-connected)
  (let ((rec (car (herdrel-terminals :address address))))
    (unless rec
      (user-error "Unknown terminal: %s" address))
    (unless (herdrel-fx-terminal-p rec)
      (user-error "Terminal %s is not running fx" address))
    (let* ((name (format "*herdrel-chat: %s*" address))
           (buffer (get-buffer-create name)))
      (with-current-buffer buffer
        (unless (derived-mode-p 'herdrel-chat-mode)
          (herdrel-chat-mode))
        (setq-local herdrel-chat--address address)
        (setq-local herdrel-chat--machine (herdrel-address-machine address))
        (setq-local herdrel-chat--cwd (herdrel-terminal-cwd rec))
        (setq-local herdrel-chat--terminal-pid (herdrel-fx-terminal-pid rec))
        (herdrel-chat--render buffer herdrel-chat--items
                              (herdrel-chat--status-line)))
      (pop-to-buffer buffer)
      (herdrel-chat--refresh buffer)
      (herdrel-chat--schedule buffer)
      buffer)))

(provide 'herdrel-chat)
;;; herdrel-chat.el ends here
