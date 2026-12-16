;;; herdrel-chat.el --- Org chat view for Herdrel terminals -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; An Org chat view for agent terminals managed by Herdr Core.
;;
;; Agent differences live in chat backends registered through
;; `herdrel-chat-backend'.  The session manager dispatches Core
;; terminal events to the backend, keeps at most one snapshot request
;; in flight per terminal, and lets streaming backends opt into short
;; polling only while the agent is working.  Views render incrementally:
;; unchanged items are never converted or reinserted, and the editable
;; input area at the bottom is never touched by transcript updates.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org)
(require 'herdrel-core)
(require 'herdrel-commands)
(require 'herdrel-rpc)
(require 'herdrel-org)
(require 'herdrel-fx)
(require 'herdrel-chat-backend)
(require 'herdrel-chat-fx)

(defcustom herdrel-chat-refresh-interval 2.0
  "Seconds between live polls while a chat agent is working.
Idle sessions are refreshed by Core events, not by this timer."
  :type 'number
  :group 'herdrel)

(defcustom herdrel-chat-live-poll-backoff 2.0
  "Multiplier applied to the live poll delay after an unchanged poll."
  :type 'number
  :group 'herdrel)

(defcustom herdrel-chat-live-poll-max-interval 6.0
  "Maximum seconds between live polls while the chat buffer is visible."
  :type 'number
  :group 'herdrel)

(defcustom herdrel-chat-hidden-poll-factor 3.0
  "Multiplier for live poll delay while no view of a session is visible."
  :type 'number
  :group 'herdrel)

(defcustom herdrel-chat-history-tail 200
  "Number of finished turns fetched for a chat buffer.
Smaller values read faster from large sessions."
  :type 'integer
  :group 'herdrel)

(defcustom herdrel-chat-show-tool-input nil
  "When non-nil, show each tool call's JSON input under its summary."
  :type 'boolean
  :group 'herdrel)

(defcustom herdrel-chat-show-tool-output nil
  "When non-nil, render each tool call's output in an Org example block."
  :type 'boolean
  :group 'herdrel)

(defcustom herdrel-chat-refresh-debounce 0.05
  "Seconds to coalesce multiple Core events before refreshing a session."
  :type 'number
  :group 'herdrel)

(defcustom herdrel-chat-catchup-delay 0.3
  "Initial delay in seconds before retrying a missing committed turn."
  :type 'number
  :group 'herdrel)

(defcustom herdrel-chat-catchup-max-delay 2.0
  "Maximum delay in seconds between missing-turn catch-up retries."
  :type 'number
  :group 'herdrel)

(defcustom herdrel-chat-catchup-max-attempts 8
  "Maximum catch-up retries for a turn missing from backend detail."
  :type 'integer
  :group 'herdrel)

(defcustom herdrel-chat-completion-verify-delay 0.5
  "Seconds before one verification refresh after a completion event."
  :type 'number
  :group 'herdrel)

(defcustom herdrel-chat-send-timeout 90
  "Seconds to wait for Core `terminal.send' to finish delivering text.
Core may wait up to about 60 seconds for a person's draft before
pasting, so this should stay well above that limit."
  :type 'number
  :group 'herdrel)

(defface herdrel-chat-prompt
  '((t :inherit font-lock-keyword-face))
  "Face for the chat input prompt."
  :group 'herdrel)

(cl-defstruct (herdrel-chat--session
               (:constructor herdrel-chat--make-session)
               (:copier nil))
  "State for one terminal's chat backend session."
  address backend spec machine cwd pid ref
  session-id state model history-len finished-items
  live-turn live-items finished-turn items
  (generation 0) in-flight pending-refresh live-in-flight (live-unchanged 0)
  poll-timer debounce-timer views last-error (loaded nil) (stale t)
  (catchup-attempts 0) verify-needed verify-pending (sending nil)
  no-session blocked-selection)

(defvar herdrel-chat--session-table (make-hash-table :test #'equal)
  "Map terminal addresses to `herdrel-chat--session' objects.")

;; Reloading this file may redefine the session struct.  Drop old
;; sessions so existing buffers reattach instead of hitting stale slots.
(when (boundp 'herdrel-chat--session-table)
  (maphash (lambda (_address session)
             (ignore-errors
               (herdrel-chat--session-cancel-all-timers session)))
           herdrel-chat--session-table))
(setq herdrel-chat--session-table (make-hash-table :test #'equal))

(defvar herdrel-chat--hook-installed nil
  "Non-nil once the Core state hook has been installed.")

(defvar herdrel-chat--send-counter 0
  "Monotonic counter used to identify chat send attempts.")

(defvar herdrel-chat-choice-keymap
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'herdrel-chat-toggle-choice-mouse)
    (define-key map (kbd "RET") #'herdrel-chat-toggle-choice-at-point)
    (define-key map (kbd "SPC") #'herdrel-chat-toggle-choice-at-point)
    map)
  "Keymap active on blocked-prompt choice lines.")

(defvar-local herdrel-chat--address nil
  "Terminal address this chat buffer follows.")

(defvar-local herdrel-chat--session nil
  "Chat session object followed by this buffer.")

(defvar-local herdrel-chat--transcript-end nil
  "Marker at the end of the transcript, immediately before the prompt.")

(defvar-local herdrel-chat--input-start nil
  "Marker at the start of the editable input area.")

(defvar-local herdrel-chat--rendered-items nil
  "Transcript items currently rendered in this buffer.")

(defvar-local herdrel-chat--item-markers nil
  "Markers at the start of each rendered transcript item.")

(defvar-local herdrel-chat--render-options nil
  "Tool rendering options used for the current chat transcript.")

(defun herdrel-chat--single-line (text)
  "Return TEXT flattened to one line, or an empty string."
  (if (stringp text)
      (replace-regexp-in-string "[\r\n]+" " " (string-trim text) t t)
    ""))

(defun herdrel-chat--terminal-pid (record)
  "Return the foreground or terminal pid stored on terminal RECORD, or nil."
  (let ((pid (or (plist-get (plist-get record :foreground) :pid)
                 (plist-get record :pid))))
    (and (integerp pid) (> pid 0) pid)))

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
             (command (plist-get item :command))
             (language (or (plist-get item :command-language) "sh"))
             (state (plist-get item :state))
             (input (plist-get item :input))
             (output (plist-get item :output)))
         (herdrel-chat--insert-heading
          (format "** Tool: %s%s" name
                  (cond ((eq state 'running) " (running)")
                        ((eq state 'failed) " (failed)")
                        (t "")))
          id)
         (if (and (stringp command)
                  (string-match-p "\n" (string-trim command)))
             (progn
               (insert (format "#+begin_src %s\n" language))
               (dolist (line (split-string
                              (string-trim command "\n")
                              "\n"))
                 (insert (herdrel-org-escape-block-line line) "\n"))
               (insert "#+end_src\n"))
           (unless (string-empty-p (string-trim (or summary "")))
             (insert (format ": %s\n"
                             (herdrel-chat--single-line summary)))))
         (when (and herdrel-chat-show-tool-input
                    (stringp input) (not (string-empty-p input)))
           (insert "#+begin_src json\n" input "\n#+end_src\n"))
         (when (and herdrel-chat-show-tool-output
                    (stringp output)
                    (not (string-blank-p output)))
           (insert "#+begin_example\n")
           (dolist (line (split-string
                          (string-trim-right
                           (replace-regexp-in-string "\r" "" output)
                           "\n+")
                          "\n"))
             (insert (herdrel-org-escape-block-line line) "\n"))
           (insert "#+end_example\n"))
         (insert "\n")))
      ('blocked
       (let* ((title (or (plist-get item :title) "blocked"))
              (place (plist-get item :place))
              (prompt (or (plist-get item :prompt) ""))
              (options (plist-get item :options))
              (selected (plist-get item :selected))
              (multi (plist-get item :multi)))
         (herdrel-chat--insert-heading
          (format "* Blocked: %s%s" title
                  (if place
                      (format " (Q%d of %d)" (car place) (cadr place))
                    ""))
          id)
         (unless (string-empty-p prompt)
           (insert prompt "\n\n"))
         (dolist (option options)
           (let* ((start (point))
                  (number (plist-get option :number))
                  (label (herdrel-chat--single-line
                          (or (plist-get option :label) ""))))
             (insert (format "- [%s] [%d] %s\n"
                             (if (memql number selected) "X" " ")
                             number label))
             (add-text-properties
              start (point)
              (list 'herdrel-chat-choice number
                    'mouse-face 'highlight
                    'keymap herdrel-chat-choice-keymap))))
         (when options
           (insert (if multi
                       "\nToggle any choices with mouse, RET or SPC, or type a free-text answer below. "
                     "\nToggle one choice with mouse, RET or SPC. ")
                   "Press C-c C-c to send.\n"))
         (insert "\n")))
      ('notice
       (insert (format "- Note: %s\n\n"
                       (or (plist-get item :text) ""))))
      (_ nil))))

(defun herdrel-chat--apply-read-only (start end)
  "Mark buffer text between START and END read-only."
  (when (< start end)
    (add-text-properties
     start end
     '(read-only t front-sticky (read-only) rear-nonsticky (read-only)))))

(defun herdrel-chat--render-items (buffer items)
  "Incrementally render ITEMS into chat BUFFER.
Items that already match the rendered prefix are left untouched."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((options (list herdrel-chat-show-tool-input
                            herdrel-chat-show-tool-output))
             (options-changed (not (equal options
                                          herdrel-chat--render-options)))
             (old (unless options-changed
                    (or herdrel-chat--rendered-items nil)))
             (markers (or herdrel-chat--item-markers nil))
             (old-len (if options-changed (length markers) (length old)))
             (new-len (length items))
             (k 0))
        (while (and (< k old-len) (< k new-len)
                    (equal (nth k old) (nth k items)))
          (setq k (1+ k)))
        (unless (and (= k old-len) (= k new-len))
          (let ((modified (buffer-modified-p))
                (buffer-undo-list t)
                (inhibit-modification-hooks t)
                (inhibit-read-only t))
            (save-excursion
              (when (< k old-len)
                (let ((start (marker-position (nth k markers)))
                      (end (marker-position herdrel-chat--transcript-end)))
                  (dolist (m (nthcdr k markers))
                    (set-marker m nil))
                  (setq markers (cl-subseq markers 0 k))
                  (delete-region start end)
                  (set-marker herdrel-chat--transcript-end start)))
              (goto-char (marker-position herdrel-chat--transcript-end))
              (let ((tail-start (point))
                    (new-markers nil))
                (dolist (item (nthcdr k items))
                  (push (copy-marker (point)) new-markers)
                  (herdrel-chat--insert-item item))
                (setq new-markers (nreverse new-markers))
                (set-marker herdrel-chat--transcript-end (point))
                (herdrel-chat--apply-read-only tail-start (point))
                (setq markers (append markers new-markers))))
            (setq-local herdrel-chat--rendered-items items)
            (setq-local herdrel-chat--item-markers markers)
            (setq-local herdrel-chat--render-options options)
            (set-buffer-modified-p modified)))))))

(defun herdrel-chat--core-record (session)
  "Return the cached Core terminal record for SESSION, or nil."
  (let ((state (and (boundp 'herdrel--state) herdrel--state))
        (address (herdrel-chat--session-address session)))
    (when (and (herdrel-state-p state) (stringp address))
      (herdrel-state-terminal state address))))

(defun herdrel-chat--core-raw-status (session)
  "Return Core's raw status string for SESSION, or nil."
  (when-let* ((record (herdrel-chat--core-record session)))
    (herdrel-terminal-field record 'raw-status)))

(defun herdrel-chat--core-blocked-p (session)
  "Return non-nil when Core reports SESSION's terminal as blocked."
  (equal (herdrel-chat--core-raw-status session) "blocked"))

(defun herdrel-chat--parse-blocked-message (message)
  "Parse fx blocked MESSAGE into place, prompt and options.
Return a plist (:place (CURRENT COUNT) :prompt STRING :options LIST).
Each option is a plist (:number N :label TEXT :freeform BOOL)."
  (let ((text (herdrel-chat--single-line (or message "")))
        (place nil))
    (when (string-match "\\`Q\\([0-9]+\\) of \\([0-9]+\\): \\(.*\\)\\'"
                        text)
      (setq place (list (string-to-number (match-string 1 text))
                        (string-to-number (match-string 2 text)))
            text (match-string 3 text)))
    (let ((first (string-match "\\[[0-9]+\\] " text)))
      (if (not first)
          (list :place place :prompt (string-trim text) :options nil)
        (let ((prompt (string-trim (substring text 0 first)))
              (rest (substring text first))
              (options nil))
          (while (string-match "\\`\\[\\([0-9]+\\)\\] " rest)
            (let* ((number (string-to-number (match-string 1 rest)))
                   (after (substring rest (match-end 0)))
                   (next (string-match " \\[[0-9]+\\] " after))
                   (label (string-trim (if next
                                           (substring after 0 next)
                                         after))))
              (push (list :number number
                          :label label
                          :freeform (and (string-match-p "(free text)" label) t))
                    options)
              (setq rest (if next (substring after (1+ next)) ""))))
          (list :place place :prompt prompt :options (nreverse options)))))))

(defun herdrel-chat--blocked-info (session)
  "Return parsed blocked prompt info for SESSION, or nil."
  (when (herdrel-chat--core-blocked-p session)
    (let* ((record (herdrel-chat--core-record session))
           (status (and record (plist-get record :status)))
           (kind (and (listp status) (plist-get status :kind)))
           (msg (and (listp status)
                     (or (plist-get status :msg)
                         (plist-get status :title)
                         "")))
           (parsed (herdrel-chat--parse-blocked-message msg)))
      (plist-put parsed :message (if (stringp msg) msg ""))
      (plist-put parsed :kind-label
                 (and (stringp kind) (not (string-empty-p kind)) kind)))))

(defun herdrel-chat--blocked-selected (session info)
  "Return selected option numbers for SESSION's blocked INFO."
  (let ((selection (herdrel-chat--session-blocked-selection session)))
    (if (and selection
             (equal (plist-get selection :message)
                    (plist-get info :message)))
        (or (plist-get selection :choices) nil)
      nil)))

(defun herdrel-chat--blocked-multi-p (info)
  "Return non-nil when blocked INFO allows multiple checkbox selections."
  (cl-some (lambda (option) (plist-get option :freeform))
           (plist-get info :options)))

(defun herdrel-chat--blocked-notice (session)
  "Return a blocked prompt item for SESSION, or nil."
  (when-let* ((info (herdrel-chat--blocked-info session)))
    (list :id "herdrel-chat-blocked"
          :kind 'blocked
          :title (or (plist-get info :kind-label) "blocked")
          :place (plist-get info :place)
          :prompt (plist-get info :prompt)
          :options (plist-get info :options)
          :selected (herdrel-chat--blocked-selected session info)
          :multi (herdrel-chat--blocked-multi-p info))))

(defun herdrel-chat--blocked-toggle (session number)
  "Toggle blocked-prompt choice NUMBER for SESSION."
  (let* ((info (herdrel-chat--blocked-info session)))
    (unless info
      (user-error "No blocked prompt in this chat"))
    (let* ((options (plist-get info :options))
           (option (cl-find number options
                            :key (lambda (item) (plist-get item :number)))))
      (unless option
        (user-error "Unknown choice: %s" number))
      (let* ((selected (herdrel-chat--blocked-selected session info))
             (multi (herdrel-chat--blocked-multi-p info))
             (next (if (memql number selected)
                       (delq number selected)
                     (if multi
                         (cons number selected)
                       (list number)))))
        (setf (herdrel-chat--session-blocked-selection session)
              (list :message (plist-get info :message)
                    :choices (sort next #'<)))
        (herdrel-chat--session-notify session)))))

(defun herdrel-chat-toggle-choice (number)
  "Toggle blocked-prompt choice NUMBER in the current chat buffer."
  (interactive (list (read-number "Toggle choice number: ")))
  (unless (derived-mode-p 'herdrel-chat-mode)
    (user-error "Not in a Herdrel chat buffer"))
  (unless herdrel-chat--session
    (user-error "Chat buffer is not attached to a session"))
  (herdrel-chat--blocked-toggle herdrel-chat--session number))

(defun herdrel-chat-toggle-choice-at-point ()
  "Toggle the blocked-prompt choice at point."
  (interactive)
  (let ((number (get-text-property (point) 'herdrel-chat-choice)))
    (unless number
      (user-error "No choice at point"))
    (herdrel-chat-toggle-choice number)))

(defun herdrel-chat-toggle-choice-mouse (event)
  "Toggle the blocked-prompt choice clicked by mouse EVENT."
  (interactive "e")
  (mouse-set-point event)
  (herdrel-chat-toggle-choice-at-point))

(defun herdrel-chat--core-status-word (session)
  "Return Core's derived status word for SESSION, or nil."
  (when-let* ((record (herdrel-chat--core-record session))
              (word (herdrel-terminal-field record 'status)))
    (and (stringp word) (not (string-empty-p word)) word)))

(defun herdrel-chat--core-status-part (session)
  "Return a propertized Core status part for SESSION, or nil."
  (when-let* ((record (herdrel-chat--core-record session))
              (word (herdrel-chat--core-status-word session)))
    (let* ((turn (or (plist-get record :turn) 0))
           (text (if (equal word "done")
                     (format "core: done#%d" turn)
                   (format "core: %s" word)))
           (face (cond
                  ((member word '("blocked" "error"))
                   'herdrel-status-blocked)
                  ((equal word "working") 'herdrel-status-working)
                  ((equal word "done") 'herdrel-status-done)
                  (t 'herdrel-status-idle))))
      (propertize text 'face face))))

(defun herdrel-chat--send-status-part (session)
  "Return a send status part for SESSION, or nil."
  (when-let* ((sending (herdrel-chat--session-sending session)))
    (if (eq (plist-get sending :state) 'verifying)
        "send: verifying"
      "send: pending")))

(defun herdrel-chat--status-line (session)
  "Return the status line text for chat SESSION."
  (let* ((address (herdrel-chat--session-address session))
         (id (herdrel-chat--session-session-id session))
         (state (herdrel-chat--session-state session))
         (model (herdrel-chat--session-model session))
         (error (herdrel-chat--session-last-error session))
         (backend (or (herdrel-chat--session-backend session) "chat"))
         (core-word (herdrel-chat--core-status-word session))
         (state-text
          (and (stringp state)
               (not (string-empty-p state))
               (not (equal state core-word))
               (if core-word
                   (format "%s: %s" backend state)
                 state)))
         (parts (delq nil
                      (list (concat backend ": " (or address "?"))
                            id
                            state-text
                            (and (stringp model)
                                 (not (string-empty-p model))
                                 model)
                            (and (herdrel-chat--session-no-session session)
                                 "no session yet")
                            (herdrel-chat--core-status-part session)
                            (herdrel-chat--send-status-part session)
                            (and (null id)
                                 (null state)
                                 (not error)
                                 "loading")
                            error))))
    (mapconcat #'identity parts " · ")))

(defun herdrel-chat--display-items (session)
  "Return transcript ITEMS for SESSION, or a status placeholder."
  (let ((items (herdrel-chat--session-items session))
        (blocked (herdrel-chat--blocked-notice session)))
    (cond
     ((and items blocked) (append items (list blocked)))
     (blocked (list blocked))
     (items items)
     ((and (herdrel-chat--session-no-session session)
           (not (herdrel-chat--session-last-error session)))
      nil)
     (t
      (list (list :id "herdrel-chat-status"
                  :kind 'notice
                  :text (or (herdrel-chat--session-last-error session)
                            (herdrel-chat--status-line session))))))))

(defun herdrel-chat--view-update (buffer session)
  "Update chat BUFFER from SESSION without touching its input area."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (herdrel-chat--render-items buffer (herdrel-chat--display-items session))
      (let ((status (herdrel-chat--status-line session)))
        (setq-local header-line-format
                    (when (and (stringp status)
                               (not (string-empty-p status)))
                      (replace-regexp-in-string "%" "%%" status t t)))))))

(defun herdrel-chat--view-init (buffer)
  "Initialize chat BUFFER with an editable prompt at the bottom."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (buffer-undo-list t))
        (erase-buffer)
        (insert (propertize "❯ " 'face 'herdrel-chat-prompt
                            'read-only t
                            'front-sticky t
                            'rear-nonsticky t
                            'field 'herdrel-chat-prompt))
        (setq-local herdrel-chat--input-start (copy-marker (point)))
        (setq-local herdrel-chat--transcript-end
                    (copy-marker (point-min) t))
        (setq-local herdrel-chat--rendered-items nil)
        (setq-local herdrel-chat--item-markers nil)
        (setq-local herdrel-chat--render-options nil)
        (goto-char (marker-position herdrel-chat--input-start))
        (set-buffer-modified-p nil)))))

(defun herdrel-chat--session-visible-p (session)
  "Return non-nil when at least one view of SESSION is visible."
  (cl-some (lambda (buffer)
             (and (buffer-live-p buffer)
                  (get-buffer-window buffer t)))
           (herdrel-chat--session-views session)))

(defun herdrel-chat--session-live-p (session)
  "Return non-nil when SESSION is active, registered and has views."
  (and session
       (eq (gethash (herdrel-chat--session-address session)
                    herdrel-chat--session-table)
           session)
       (cl-some #'buffer-live-p (herdrel-chat--session-views session))))

(defun herdrel-chat--session-ctx (session)
  "Return the backend context plist for SESSION."
  (list :address (herdrel-chat--session-address session)
        :backend (herdrel-chat--session-backend session)
        :machine (herdrel-chat--session-machine session)
        :cwd (herdrel-chat--session-cwd session)
        :pid (herdrel-chat--session-pid session)
        :ref (herdrel-chat--session-ref session)
        :tail herdrel-chat-history-tail))

(defun herdrel-chat--session-active-state-p (session)
  "Return non-nil when SESSION may still produce live updates."
  (when (not (herdrel-chat--session-no-session session))
    (let ((state (herdrel-chat--session-state session)))
      (or (null state)
          (member state '("" "working" "unknown"))))))

(defun herdrel-chat--last-user-text (items)
  "Return the trimmed text of the last user item in ITEMS, or nil."
  (when-let* ((user (car (last (cl-remove-if-not
                                (lambda (item)
                                  (eq (plist-get item :kind) 'user))
                                items))))
              (text (plist-get user :text)))
    (and (stringp text) (string-trim text))))

(defun herdrel-chat--last-item-text (items)
  "Return the trimmed text of the last item in ITEMS, or nil."
  (when-let* ((item (car (last items)))
              (text (or (plist-get item :text)
                        (plist-get item :summary))))
    (and (stringp text) (string-trim text))))

(defun herdrel-chat--live-committed-p (finished live)
  "Return non-nil when LIVE's turn is already present in FINISHED."
  (if-let* ((live-user (herdrel-chat--last-user-text live)))
      (equal live-user (herdrel-chat--last-user-text finished))
    (equal (herdrel-chat--last-item-text live)
           (herdrel-chat--last-item-text finished))))

(defun herdrel-chat--session-combine-items (session)
  "Combine finished and live items of SESSION into its display items."
  (let* ((finished (or (herdrel-chat--session-finished-items session) nil))
         (live-turn (herdrel-chat--session-live-turn session))
         (live (herdrel-chat--session-live-items session))
         (show-live (and live
                         (or (herdrel-chat--session-active-state-p session)
                             (herdrel-chat--session-finished-turn session)))))
    (if (and live-turn show-live)
        (append finished live)
      finished)))

(defun herdrel-chat--session-notify (session)
  "Notify every live view of SESSION to update its buffer."
  (dolist (buffer (herdrel-chat--session-views session))
    (when (buffer-live-p buffer)
      (herdrel-chat--view-update buffer session))))

(defun herdrel-chat--session-fresh-p (session)
  "Return non-nil when SESSION's rendered snapshot is current."
  (and (herdrel-chat--session-loaded session)
       (not (herdrel-chat--session-stale session))
       (not (herdrel-chat--session-in-flight session))
       (not (herdrel-chat--session-pending-refresh session))
       (not (timerp (herdrel-chat--session-debounce-timer session)))))

(defun herdrel-chat--core-settled-p (session)
  "Return non-nil when Core's status for SESSION is not actively working."
  (when-let* ((record (herdrel-chat--core-record session))
              (turn (plist-get record :turn)))
    (let ((raw (herdrel-terminal-field record 'raw-status)))
      (and (integerp turn) (> turn 0)
           (not (member raw '("working" "blocked" "error")))))))

(defun herdrel-chat--maybe-mark-seen-for-buffer (buffer session)
  "Mark SESSION's terminal seen when chat BUFFER visibly shows fresh output."
  (when (and (buffer-live-p buffer)
             (herdrel-chat--session-fresh-p session)
             (herdrel-chat--core-settled-p session)
             (herdrel--buffer-visible-in-focused-frame-p buffer))
    (herdrel-maybe-mark-seen (herdrel-chat--session-address session)
                             nil buffer)))

(defun herdrel-chat--maybe-mark-seen-for-session (session)
  "Mark SESSION seen through any visible, fresh chat view."
  (dolist (buffer (herdrel-chat--session-views session))
    (herdrel-chat--maybe-mark-seen-for-buffer buffer session)))

(defun herdrel-chat--check-visible-seen ()
  "Mark visible fresh chat views seen after focus or window changes."
  (maphash (lambda (_address session)
             (when (herdrel-chat--session-live-p session)
               (herdrel-chat--maybe-mark-seen-for-session session)))
           herdrel-chat--session-table))

(defun herdrel-chat--cancel-timer-field (session slot)
  "Cancel SESSION's timer stored in SLOT name and clear the field."
  (let ((timer (if (eq slot 'poll)
                   (herdrel-chat--session-poll-timer session)
                 (herdrel-chat--session-debounce-timer session))))
    (when (timerp timer)
      (cancel-timer timer))
    (if (eq slot 'poll)
        (setf (herdrel-chat--session-poll-timer session) nil)
      (setf (herdrel-chat--session-debounce-timer session) nil))))

(defun herdrel-chat--session-stop-live (session)
  "Stop SESSION's live poll timer."
  (herdrel-chat--cancel-timer-field session 'poll))

(defun herdrel-chat--session-close (session)
  "Release SESSION when it has no remaining views."
  (herdrel-chat--session-cancel-all-timers session)
  (setf (herdrel-chat--session-generation session)
        (1+ (or (herdrel-chat--session-generation session) 0))
        (herdrel-chat--session-in-flight session) nil
        (herdrel-chat--session-live-in-flight session) nil)
  (let ((address (herdrel-chat--session-address session)))
    (when (eq (gethash address herdrel-chat--session-table) session)
      (remhash address herdrel-chat--session-table))))

(defun herdrel-chat--session-cancel-all-timers (session)
  "Cancel all timers owned by SESSION."
  (herdrel-chat--cancel-timer-field session 'poll)
  (herdrel-chat--cancel-timer-field session 'debounce))

(defun herdrel-chat--session-refresh (session &optional delay)
  "Refresh SESSION's snapshot after optional DELAY seconds.
An in-flight fetch sets the pending flag so the newest state is fetched
again when the current request finishes."
  (when (herdrel-chat--session-live-p session)
    (if (and delay (> delay 0))
        (unless (timerp (herdrel-chat--session-debounce-timer session))
          (setf (herdrel-chat--session-debounce-timer session)
                (run-at-time
                 delay nil
                 (lambda ()
                   (setf (herdrel-chat--session-debounce-timer session) nil)
                   (herdrel-chat--session-refresh session)))))
      (herdrel-chat--cancel-timer-field session 'debounce)
      (if (herdrel-chat--session-in-flight session)
          (setf (herdrel-chat--session-pending-refresh session) t)
        (herdrel-chat--session-start-fetch session)))))

(defun herdrel-chat--session-force-refresh (session)
  "Refresh SESSION immediately, ignoring any pending debounce."
  (herdrel-chat--cancel-timer-field session 'debounce)
  (when (herdrel-chat--session-live-p session)
    (if (herdrel-chat--session-in-flight session)
        (setf (herdrel-chat--session-pending-refresh session) t)
      (herdrel-chat--session-start-fetch session))))

(defun herdrel-chat--session-start-fetch (session)
  "Start one asynchronous snapshot fetch for SESSION."
  (let* ((generation (1+ (herdrel-chat--session-generation session)))
         (spec (herdrel-chat--session-spec session))
         (fetch (plist-get spec :fetch)))
    (setf (herdrel-chat--session-generation session) generation
          (herdrel-chat--session-in-flight session) t
          (herdrel-chat--session-pending-refresh session) nil)
    (condition-case err
        (if (not (functionp fetch))
            (herdrel-chat--handle-fetch
             session generation
             (list :error "Chat backend has no fetch function"))
          (funcall fetch (herdrel-chat--session-ctx session)
                   (lambda (result)
                     (condition-case err
                         (herdrel-chat--handle-fetch
                          session generation result)
                       (error
                        (herdrel-chat--handle-callback-error
                         session generation err nil))))))
      (error
       (condition-case err
           (herdrel-chat--handle-fetch
            session generation
            (list :error
                  (format "chat refresh failed: %s"
                          (error-message-string err))))
         (error
          (herdrel-chat--handle-callback-error
           session generation err nil)))))))

(defun herdrel-chat--session-apply-result (session result)
  "Apply successful snapshot RESULT to SESSION."
  (let ((no-session (and (plist-get result :no-session) t)))
    (setf (herdrel-chat--session-no-session session) no-session)
    (when no-session
      (setf (herdrel-chat--session-ref session) nil
            (herdrel-chat--session-session-id session) nil
            (herdrel-chat--session-state session) nil
            (herdrel-chat--session-model session) nil
            (herdrel-chat--session-history-len session) 0
            (herdrel-chat--session-finished-items session) nil
            (herdrel-chat--session-live-turn session) nil
            (herdrel-chat--session-live-items session) nil
            (herdrel-chat--session-finished-turn session) nil
            (herdrel-chat--session-catchup-attempts session) 0
            (herdrel-chat--session-items session) nil)))
  (unless (plist-get result :no-session)
  (let* ((history-len (or (plist-get result :history-len) 0))
         (finished (or (plist-get result :items) nil))
         (old-live-turn (herdrel-chat--session-live-turn session))
         (old-live-items (herdrel-chat--session-live-items session))
         (finished-turn (herdrel-chat--session-finished-turn session))
         (active nil)
         (keep-live nil))
    (when (plist-member result :ref)
      (setf (herdrel-chat--session-ref session) (plist-get result :ref)))
    (when (plist-member result :session-id)
      (setf (herdrel-chat--session-session-id session)
            (plist-get result :session-id)))
    (when (plist-member result :state)
      (setf (herdrel-chat--session-state session)
            (plist-get result :state)))
    (when (plist-member result :model)
      (setf (herdrel-chat--session-model session)
            (plist-get result :model)))
    (setq active (herdrel-chat--session-active-state-p session))
    (setf (herdrel-chat--session-history-len session) history-len
          (herdrel-chat--session-finished-items session) finished)
    (setq keep-live (and old-live-turn old-live-items
                         (or active
                             (not (herdrel-chat--live-committed-p
                                   finished old-live-items)))))
    (if keep-live
        (progn
          (unless active
            (setq finished-turn
                  (if finished-turn
                      (max finished-turn old-live-turn)
                    old-live-turn))))
      (when old-live-turn
        (setf (herdrel-chat--session-live-turn session) nil
              (herdrel-chat--session-live-items session) nil
              (herdrel-chat--session-live-unchanged session) 0))
      (setq finished-turn nil)
      (setf (herdrel-chat--session-catchup-attempts session) 0))
    (setf (herdrel-chat--session-finished-turn session) finished-turn
          (herdrel-chat--session-items session)
          (herdrel-chat--session-combine-items session)))))

(defun herdrel-chat--handle-callback-error (session generation error live-p)
  "Report callback ERROR for SESSION at GENERATION.
LIVE-P non-nil means the failing callback was a live poll."
  (when (and (herdrel-chat--session-live-p session)
             (or live-p
                 (eql generation
                      (herdrel-chat--session-generation session))))
    (if live-p
        (setf (herdrel-chat--session-live-in-flight session) nil)
      (setf (herdrel-chat--session-in-flight session) nil))
    (setf (herdrel-chat--session-last-error session)
          (format "chat update error: %s" (error-message-string error))
          (herdrel-chat--session-stale session) t)
    (herdrel-chat--session-stop-live session)
    (herdrel-chat--session-notify session)))

(defun herdrel-chat--handle-fetch (session generation result)
  "Finish SESSION's fetch at GENERATION with RESULT."
  (when (and (herdrel-chat--session-live-p session)
             (eql generation (herdrel-chat--session-generation session))
             (herdrel-chat--session-in-flight session))
    (setf (herdrel-chat--session-in-flight session) nil)
    (let ((error (plist-get result :error)))
      (if error
          (progn
            (setf (herdrel-chat--session-last-error session)
                  (if (stringp error) error (format "%s" error))
                  (herdrel-chat--session-stale session) t)
            (herdrel-chat--session-stop-live session)
            (herdrel-chat--session-notify session)
            (when (herdrel-chat--session-pending-refresh session)
              (setf (herdrel-chat--session-pending-refresh session) nil)
              (herdrel-chat--session-refresh session 0.02)))
        (setf (herdrel-chat--session-last-error session) nil)
        (herdrel-chat--session-apply-result session result)
        (let* ((pending (herdrel-chat--session-pending-refresh session))
               (catchup (herdrel-chat--session-finished-turn session))
               (verify (and (not pending) (not catchup)
                            (herdrel-chat--session-verify-needed session))))
          (setf (herdrel-chat--session-loaded session) t)
          (cond
           (pending
            (setf (herdrel-chat--session-stale session) t))
           (catchup
            (setf (herdrel-chat--session-stale session) t
                  (herdrel-chat--session-verify-needed session) nil))
           (verify
            (setf (herdrel-chat--session-stale session) t
                  (herdrel-chat--session-verify-needed session) nil
                  (herdrel-chat--session-verify-pending session) t))
           (t
            (setf (herdrel-chat--session-stale session) nil)))
          (herdrel-chat--session-notify session)
          (herdrel-chat--reconcile-sending session)
          (unless (or pending catchup verify)
            (herdrel-chat--maybe-mark-seen-for-session session)))
        (herdrel-chat--session-after-fetch session)))))

(defun herdrel-chat--session-schedule-catchup (session)
  "Schedule a bounded retry for a finished turn missing from detail."
  (let ((attempts (or (herdrel-chat--session-catchup-attempts session) 0)))
    (if (>= attempts herdrel-chat-catchup-max-attempts)
        (progn
          (setf (herdrel-chat--session-finished-turn session) nil
                (herdrel-chat--session-catchup-attempts session) 0)
          (herdrel-chat--session-stop-live session))
      (let ((delay (min herdrel-chat-catchup-max-delay
                        (* herdrel-chat-catchup-delay
                           (expt 2 attempts)))))
        (setf (herdrel-chat--session-catchup-attempts session)
              (1+ attempts))
        (herdrel-chat--session-refresh session delay)))))

(defun herdrel-chat--session-after-fetch (session)
  "Start follow-up work for SESSION after a successful snapshot."
  (cond
   ((herdrel-chat--session-pending-refresh session)
    (setf (herdrel-chat--session-pending-refresh session) nil)
    (herdrel-chat--session-refresh session 0.02))
   ((herdrel-chat--session-finished-turn session)
    (herdrel-chat--session-stop-live session)
    (herdrel-chat--session-schedule-catchup session))
   ((herdrel-chat--session-verify-pending session)
    (setf (herdrel-chat--session-verify-pending session) nil)
    (herdrel-chat--session-stop-live session)
    (herdrel-chat--session-refresh session herdrel-chat-completion-verify-delay))
   ((and (herdrel-chat--session-active-state-p session)
         (functionp (plist-get (herdrel-chat--session-spec session) :live))
         (herdrel-chat-backend-capability-p
          (herdrel-chat--session-spec session) :live-poll))
    (herdrel-chat--session-schedule-live session 0.15))
   (t
    (herdrel-chat--session-stop-live session))))

(defun herdrel-chat--session-next-live-delay (session unchanged)
  "Return the next live poll delay for SESSION.
UNCHANGED non-nil means the last poll produced no new items."
  (let* ((base (max 0.2 (float herdrel-chat-refresh-interval)))
         (count (if unchanged
                    (1+ (or (herdrel-chat--session-live-unchanged session) 0))
                  0))
         (delay (* base (expt (max 1.0 (float herdrel-chat-live-poll-backoff))
                              count)))
         (max-delay (max base (float herdrel-chat-live-poll-max-interval))))
    (setf (herdrel-chat--session-live-unchanged session) count)
    (setq delay (min delay max-delay))
    (unless (herdrel-chat--session-visible-p session)
      (setq delay (* delay
                     (max 1.0 (float herdrel-chat-hidden-poll-factor)))))
    delay))

(defun herdrel-chat--session-schedule-live (session delay)
  "Schedule one live poll for SESSION after DELAY seconds."
  (herdrel-chat--session-stop-live session)
  (when (and (herdrel-chat--session-live-p session)
             (herdrel-chat--session-active-state-p session)
             (functionp (plist-get (herdrel-chat--session-spec session) :live))
             (herdrel-chat-backend-capability-p
              (herdrel-chat--session-spec session) :live-poll))
    (setf (herdrel-chat--session-poll-timer session)
          (run-at-time (max 0.05 delay) nil
                       #'herdrel-chat--session-live-tick session))))

(defun herdrel-chat--session-live-tick (session)
  "Run one live poll for SESSION when it still needs updates."
  (setf (herdrel-chat--session-poll-timer session) nil)
  (when (and (herdrel-chat--session-live-p session)
             (herdrel-chat--session-active-state-p session)
             (not (herdrel-chat--session-live-in-flight session)))
    (cond
     ((herdrel-chat--session-in-flight session)
      (herdrel-chat--session-schedule-live session herdrel-chat-refresh-interval))
     (t
      (let ((live (plist-get (herdrel-chat--session-spec session) :live))
            (generation (herdrel-chat--session-generation session)))
        (when (functionp live)
          (setf (herdrel-chat--session-live-in-flight session) t)
          (condition-case err
              (funcall live
                       (herdrel-chat--session-ctx session)
                       (lambda (result)
                         (condition-case err
                             (herdrel-chat--handle-live
                              session generation result)
                           (error
                            (herdrel-chat--handle-callback-error
                             session generation err t)))))
            (error
             (herdrel-chat--handle-callback-error
              session generation err t)
             (herdrel-chat--session-schedule-live
              session
              (herdrel-chat--session-next-live-delay session t))))))))))

(defun herdrel-chat--handle-live (session _generation result)
  "Finish SESSION's live poll with RESULT.
The live poll result is accepted even if a snapshot fetch bumped the
session generation while it was in flight."
  (when (and (herdrel-chat--session-live-p session)
             (herdrel-chat--session-live-in-flight session))
    (setf (herdrel-chat--session-live-in-flight session) nil)
    (when (and result (not (plist-get result :error)))
      (let* ((turn (or (plist-get result :turn) 0))
             (live-items (plist-get result :items))
             (finished (plist-get result :finished))
             (before (herdrel-chat--session-items session)))
        (setf (herdrel-chat--session-live-turn session) turn
              (herdrel-chat--session-live-items session) live-items)
        (cond
         ((and finished (integerp turn) live-items)
          (setf (herdrel-chat--session-finished-turn session) turn
                (herdrel-chat--session-catchup-attempts session) 0
                (herdrel-chat--session-stale session) t
                (herdrel-chat--session-items session)
                (herdrel-chat--session-combine-items session))
          (herdrel-chat--session-notify session)
          (herdrel-chat--session-stop-live session)
          (herdrel-chat--session-refresh session 0.05))
         (t
          (setf (herdrel-chat--session-items session)
                (herdrel-chat--session-combine-items session))
          (herdrel-chat--session-notify session)
          (herdrel-chat--reconcile-sending session)
          (let ((unchanged
                 (equal before (herdrel-chat--session-items session))))
            (herdrel-chat--session-schedule-live
             session
             (herdrel-chat--session-next-live-delay session unchanged)))))))
    (unless (and result (not (plist-get result :error)))
      (herdrel-chat--session-schedule-live
       session
       (herdrel-chat--session-next-live-delay session t)))))

(defun herdrel-chat--install-hooks ()
  "Install the Core state and visible-seen hooks used by chat sessions."
  (unless herdrel-chat--hook-installed
    (setq herdrel-chat--hook-installed t)
    (add-hook 'herdrel-state-change-hook #'herdrel-chat--on-core-state)
    (add-hook 'herdrel-seen-visible-functions
              #'herdrel-chat--check-visible-seen)))

(defun herdrel-chat--on-core-state (state reason detail)
  "React to Core state REASON with DETAIL for chat sessions."
  (when (and herdrel-chat--hook-installed
             (eq state herdrel--state))
    (pcase reason
      ((or 'snapshot 'missed)
       (maphash
        (lambda (_address session)
          (when (herdrel-chat--session-live-p session)
            (setf (herdrel-chat--session-stale session) t)
            (herdrel-chat--session-notify session)
            (herdrel-chat--session-refresh session 0.02)))
        herdrel-chat--session-table))
      ('disconnected
       (maphash
        (lambda (_address session)
          (setf (herdrel-chat--session-stale session) t)
          (herdrel-chat--session-stop-live session))
        herdrel-chat--session-table))
      ('event
       (let* ((address (plist-get detail :terminal))
              (session (and address
                            (gethash address herdrel-chat--session-table)))
              (record (or (plist-get detail :_record)
                          (and address (herdrel-state-terminal state address))))
              (type (plist-get detail :type)))
         (when session
           (when record
             (setf (herdrel-chat--session-cwd session)
                   (herdrel-terminal-cwd record)
                   (herdrel-chat--session-machine session)
                   (herdrel-address-machine address)
                   (herdrel-chat--session-pid session)
                   (herdrel-chat--terminal-pid record)))
           (herdrel-chat--session-notify session)
           (when (and (herdrel-chat--session-blocked-selection session)
                      (not (herdrel-chat--core-blocked-p session)))
             (setf (herdrel-chat--session-blocked-selection session) nil))
           (let* ((spec (herdrel-chat--session-spec session))
                  (handler (plist-get spec :on-core-event))
                  (event (list :type type :detail detail :record record))
                  (actions
                   (if (functionp handler)
                       (ignore-errors
                         (funcall handler (herdrel-chat--session-ctx session)
                                  event))
                     (when (member type '("status" "turn" "foreground"
                                          "created" "restarted"))
                       (list :refresh t
                             :reset-ref (and (member type '("foreground"
                                                           "created"
                                                           "restarted"))
                                             t))))))
             (when (plist-get actions :reset-ref)
               (setf (herdrel-chat--session-ref session) nil))
             (when (and record
                        (member type '("status" "turn"))
                        (let ((raw (herdrel-terminal-field record 'raw-status)))
                          (and (stringp raw)
                               (not (string-empty-p raw))
                               (not (member raw '("working" "blocked" "error"))))))
               (setf (herdrel-chat--session-verify-needed session) t))
             (when (plist-get actions :refresh)
               (setf (herdrel-chat--session-stale session) t)
               (when (herdrel-chat--session-in-flight session)
                 (setf (herdrel-chat--session-pending-refresh session) t))
               (herdrel-chat--session-refresh
                session herdrel-chat-refresh-debounce)))))))))

(defun herdrel-chat--session-for-terminal (address record)
  "Return or create the chat session for terminal RECORD at ADDRESS."
  (or (gethash address herdrel-chat--session-table)
      (let* ((matched (herdrel-chat-backend-for-terminal record))
             (backend (car matched))
             (spec (cdr matched)))
        (unless matched
          (user-error "Terminal %s has no registered chat backend" address))
        (let ((session
               (herdrel-chat--make-session
                :address address
                :backend backend
                :spec spec
                :machine (herdrel-address-machine address)
                :cwd (herdrel-terminal-cwd record)
                :pid (herdrel-chat--terminal-pid record))))
          (puthash address session herdrel-chat--session-table)
          (herdrel-chat--install-hooks)
          session))))

(defun herdrel-chat--view-register (buffer session)
  "Register chat BUFFER as a view of SESSION."
  (setf (herdrel-chat--session-views session)
        (cl-adjoin buffer (herdrel-chat--session-views session))))

(defun herdrel-chat--view-unregister (buffer)
  "Remove chat BUFFER from its session and close the session if unused."
  (let ((session herdrel-chat--session))
    (when session
      (setf (herdrel-chat--session-views session)
            (delq buffer (herdrel-chat--session-views session)))
      (unless (cl-some #'buffer-live-p (herdrel-chat--session-views session))
        (herdrel-chat--session-close session)))))

(defun herdrel-chat--cleanup ()
  "Release chat session state when the current buffer is killed."
  (herdrel-chat--view-unregister (current-buffer))
  (when (markerp herdrel-chat--transcript-end)
    (set-marker herdrel-chat--transcript-end nil))
  (when (markerp herdrel-chat--input-start)
    (set-marker herdrel-chat--input-start nil))
  (dolist (marker herdrel-chat--item-markers)
    (set-marker marker nil))
  (setq-local herdrel-chat--transcript-end nil)
  (setq-local herdrel-chat--input-start nil)
  (setq-local herdrel-chat--rendered-items nil)
  (setq-local herdrel-chat--item-markers nil))

(defun herdrel-chat--session-send-async
    (session text on-success on-error on-timeout)
  "Send TEXT for SESSION and invoke one of the async callbacks.
ON-SUCCESS receives the RPC result, ON-ERROR the error object and
ON-TIMEOUT takes no arguments."
  (let* ((spec (herdrel-chat--session-spec session))
         (send (plist-get spec :send)))
    (if (functionp send)
        (funcall send (herdrel-chat--session-ctx session) text
                 on-success on-error on-timeout)
      (herdrel-ensure-connected)
      (let ((params (list :terminal (herdrel-chat--session-address session)
                          :text text)))
        (when (herdrel-chat--core-blocked-p session)
          (setq params (plist-put params :force t)))
        (herdrel-rpc-async-request
         herdrel--conn 'terminal.send params
         :success-fn on-success
         :error-fn on-error
         :timeout-fn on-timeout
         :timeout herdrel-chat-send-timeout)))))

(defun herdrel-chat--session-send-keys-async
    (session keys on-success on-error on-timeout)
  "Send KEYS to SESSION asynchronously via Core `terminal.keys'.
ON-SUCCESS, ON-ERROR and ON-TIMEOUT behave as for async sends."
  (let* ((spec (herdrel-chat--session-spec session))
         (sender (plist-get spec :keys)))
    (if (functionp sender)
        (funcall sender (herdrel-chat--session-ctx session) keys
                 on-success on-error on-timeout)
      (herdrel-ensure-connected)
      (herdrel-rpc-async-request
       herdrel--conn 'terminal.keys
       (list :terminal (herdrel-chat--session-address session)
             :keys (vconcat keys))
       :success-fn on-success
       :error-fn on-error
       :timeout-fn on-timeout
       :timeout herdrel-chat-send-timeout))))

(defun herdrel-chat--input-text ()
  "Return the editable input text of the current chat buffer."
  (let ((start (marker-position herdrel-chat--input-start)))
    (if start
        (buffer-substring-no-properties start (point-max))
      "")))

(defun herdrel-chat--count-user-items (session)
  "Return the number of user transcript items in SESSION."
  (cl-count 'user (herdrel-chat--session-items session)
            :key (lambda (item) (plist-get item :kind))))

(defun herdrel-chat--new-user-message-p (session sending)
  "Return non-nil when SENDING's text appears in new SESSION user items."
  (let* ((users (cl-remove-if-not
                 (lambda (item) (eq (plist-get item :kind) 'user))
                 (herdrel-chat--session-items session)))
         (new (nthcdr (or (plist-get sending :user-count) 0) users))
         (wanted (string-trim (or (plist-get sending :text) ""))))
    (cl-some (lambda (item)
               (equal (string-trim (or (plist-get item :text) ""))
                      wanted))
             new)))

(defun herdrel-chat--restore-send-input (session text)
  "Restore TEXT into SESSION's source buffer input when it is empty.
Return non-nil when the text was restored; otherwise save it to the
kill ring and return nil."
  (let* ((sending (herdrel-chat--session-sending session))
         (buffer (or (and sending (plist-get sending :buffer))
                     (cl-find-if #'buffer-live-p
                                 (herdrel-chat--session-views session)))))
    (if (and (buffer-live-p buffer)
             (with-current-buffer buffer
               (and (derived-mode-p 'herdrel-chat-mode)
                    (markerp herdrel-chat--input-start)
                    (string-empty-p
                     (string-trim (herdrel-chat--input-text))))))
        (with-current-buffer buffer
          (let ((inhibit-read-only t)
                (buffer-undo-list t))
            (goto-char (marker-position herdrel-chat--input-start))
            (insert text)
            (set-buffer-modified-p t)
            (goto-char (point-max)))
          t)
      (kill-new text)
      nil)))

(defun herdrel-chat--send-current-p (session send-id)
  "Return non-nil when SESSION's current send id is SEND-ID."
  (and (herdrel-chat--session-live-p session)
       (let ((sending (herdrel-chat--session-sending session)))
         (and sending (eql send-id (plist-get sending :id))))))

(defun herdrel-chat--send-error-message (error)
  "Return a display string for send ERROR."
  (cond
   ((stringp error) error)
   ((and (listp error) (plist-get error :message))
    (let ((message (plist-get error :message)))
      (if (stringp message) message (format "%s" message))))
   (t (format "%s" error))))

(defun herdrel-chat--send-ambiguous-error-p (error)
  "Return non-nil when send ERROR leaves delivery outcome unknown."
  (or (null error)
      (and (listp error)
           (or (eql (plist-get error :code) -1)
               (let ((message (format "%s" (plist-get error :message))))
                 (string-match-p "Timed out\\|Connection lost\\|timed out"
                                 message))))))

(defun herdrel-chat--handle-send-success (session send-id _result)
  "Finish chat SESSION send SEND-ID successfully."
  (when (herdrel-chat--send-current-p session send-id)
    (setf (herdrel-chat--session-sending session) nil
          (herdrel-chat--session-last-error session) nil
          (herdrel-chat--session-blocked-selection session) nil)
    (herdrel-chat--session-notify session)
    (herdrel-chat--session-refresh session 0.15)
    (message "Sent to %s" (herdrel-chat--session-address session))))

(defun herdrel-chat--handle-send-timeout (session send-id)
  "Mark chat SESSION send SEND-ID as awaiting transcript verification."
  (when (herdrel-chat--send-current-p session send-id)
    (let ((sending (herdrel-chat--session-sending session)))
      (setf (herdrel-chat--session-sending session)
            (plist-put sending :state 'verifying)))
    (herdrel-chat--session-notify session)
    (message "herdrel: send timed out; checking transcript")
    (herdrel-chat--session-force-refresh session)))

(defun herdrel-chat--handle-send-error (session send-id error)
  "Handle send ERROR for chat SESSION send SEND-ID."
  (when (herdrel-chat--send-current-p session send-id)
    (let ((sending (herdrel-chat--session-sending session))
          (message (herdrel-chat--send-error-message error)))
      (if (herdrel-chat--send-ambiguous-error-p error)
          (progn
            (setf (herdrel-chat--session-sending session)
                  (plist-put sending :state 'verifying))
            (herdrel-chat--session-notify session)
            (message "herdrel: send outcome unknown (%s); checking transcript"
                     message)
            (herdrel-chat--session-force-refresh session))
        (let ((restored (herdrel-chat--restore-send-input
                         session (plist-get sending :text))))
          (setf (herdrel-chat--session-sending session) nil
                (herdrel-chat--session-last-error session)
                (format "Send failed: %s" message))
          (herdrel-chat--session-notify session)
          (message "herdrel: send failed: %s%s"
                   message
                   (if restored
                       " (input restored)"
                     " (text saved to kill ring)")))))))

(defun herdrel-chat--question-answered-p (session sending)
  "Return non-nil when SENDING's blocked prompt has been resolved."
  (let ((info (herdrel-chat--blocked-info session)))
    (or (null info)
        (not (equal (plist-get info :message)
                    (plist-get sending :message))))))

(defun herdrel-chat--reconcile-sending (session)
  "Resolve a pending or ambiguous SESSION send after a fresh snapshot.
A matching new user message or answered blocked prompt clears the
pending send even if the send RPC callback has not arrived; a
verifying send absent from the fresh transcript restores its input."
  (let ((sending (herdrel-chat--session-sending session)))
    (when (and sending
               (herdrel-chat--session-fresh-p session))
      (let ((confirmed
             (if (plist-get sending :question)
                 (herdrel-chat--question-answered-p session sending)
               (herdrel-chat--new-user-message-p session sending))))
        (cond
         (confirmed
          (let ((confirming (eq (plist-get sending :state) 'verifying)))
            (setf (herdrel-chat--session-sending session) nil
                  (herdrel-chat--session-last-error session) nil
                  (herdrel-chat--session-blocked-selection session) nil)
            (herdrel-chat--session-notify session)
            (if confirming
                (message "Sent to %s (confirmed)"
                         (herdrel-chat--session-address session))
              (message "Sent to %s" (herdrel-chat--session-address session)))))
         ((eq (plist-get sending :state) 'verifying)
          (let ((text (plist-get sending :text))
                (restored (herdrel-chat--restore-send-input
                           session (plist-get sending :text))))
            (setf (herdrel-chat--session-sending session) nil
                  (herdrel-chat--session-last-error session)
                  "Send failed: timed out; input restored")
            (herdrel-chat--session-notify session)
            (message "herdrel: send not found in transcript; %s"
                     (if restored
                         "input restored"
                       (format "text saved to kill ring: %s"
                               (if (stringp text) text "")))))))))))

(defvar herdrel-chat-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map org-mode-map)
    (define-key map (kbd "C-c C-c") #'herdrel-chat-send)
    (define-key map (kbd "C-c C-k") #'herdrel-chat-clear-input)
    (define-key map [remap revert-buffer] #'herdrel-chat-refresh)
    map)
  "Keymap for `herdrel-chat-mode'.")

;;;###autoload
(define-derived-mode herdrel-chat-mode org-mode "Herdr-Chat"
  "Major mode for an Org view of an agent chat transcript.
The transcript is read-only; the input area at the end is editable.
Send the input with `herdrel-chat-send' (\\[herdrel-chat-send])."
  (setq-local buffer-read-only nil)
  (setq-local truncate-lines nil)
  (setq-local herdrel-chat--address nil)
  (setq-local herdrel-chat--session nil)
  (setq-local herdrel-chat--transcript-end nil)
  (setq-local herdrel-chat--input-start nil)
  (setq-local herdrel-chat--rendered-items nil)
  (setq-local herdrel-chat--item-markers nil)
  (add-hook 'kill-buffer-hook #'herdrel-chat--cleanup nil t))

;;;###autoload
(defun herdrel-chat-refresh (&optional _ignore-auto _noconfirm _preserve-modes)
  "Refresh the current chat buffer immediately.
Optional arguments IGNORE-AUTO, NOCONFIRM and PRESERVE-MODES are
accepted for `revert-buffer' remapping."
  (interactive)
  (unless (derived-mode-p 'herdrel-chat-mode)
    (user-error "Not in a Herdrel chat buffer"))
  (cond
   ((herdrel-chat--session-live-p herdrel-chat--session)
    (herdrel-chat--session-force-refresh herdrel-chat--session))
   ((and herdrel-chat--address
         (herdrel-connected-p)
         (herdrel-terminals :address herdrel-chat--address))
    (herdrel-chat-open-terminal herdrel-chat--address))
   (t
    (user-error "Chat buffer is not attached to a live session"))))

(defun herdrel-chat--blocked-answer-plan (session info text)
  "Return a send plan for blocked INFO using selected choices and TEXT.
Return plist (:keys KEYS [:text ANSWER]), or signal `user-error' for an
invalid selection."
  (let* ((options (plist-get info :options))
         (selected (herdrel-chat--blocked-selected session info))
         (chosen (cl-remove-if-not
                  (lambda (option)
                    (memql (plist-get option :number) selected))
                  options))
         (freeform (cl-find-if (lambda (option)
                                 (plist-get option :freeform))
                               options))
         (text (string-trim (or text ""))))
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
             (answer (string-join parts "\n")))
        (when (string-empty-p answer)
          (user-error "Select a choice or type an answer"))
        (list :keys (list (number-to-string
                           (plist-get freeform :number)))
              :text answer))))))

(defun herdrel-chat--send-blocked-plan (session plan send-id)
  "Execute blocked-prompt answer PLAN for SESSION and SEND-ID."
  (herdrel-chat--session-send-keys-async
   session (plist-get plan :keys)
   (lambda (result)
     (when (herdrel-chat--send-current-p session send-id)
       (let ((answer (plist-get plan :text)))
         (if answer
             (herdrel-chat--session-send-async
              session answer
              (lambda (res)
                (herdrel-chat--handle-send-success session send-id res))
              (lambda (error)
                (herdrel-chat--handle-send-error session send-id error))
              (lambda ()
                (herdrel-chat--handle-send-timeout session send-id)))
           (herdrel-chat--handle-send-success session send-id result)))))
   (lambda (error)
     (herdrel-chat--handle-send-error session send-id error))
   (lambda ()
     (herdrel-chat--handle-send-timeout session send-id))))

;;;###autoload
(defun herdrel-chat-send ()
  "Send the editable input or blocked prompt answer.
The input is removed immediately to prevent duplicate retries.  A
definite backend rejection restores it; a timeout or lost connection
waits for a fresh transcript snapshot to confirm whether the text was
delivered."
  (interactive)
  (unless (derived-mode-p 'herdrel-chat-mode)
    (user-error "Not in a Herdrel chat buffer"))
  (unless herdrel-chat--session
    (user-error "Chat buffer is not attached to a session"))
  (let* ((session herdrel-chat--session)
         (start (marker-position herdrel-chat--input-start))
         (text (string-trim-right (herdrel-chat--input-text) "\n"))
         (blocked-info (herdrel-chat--blocked-info session))
         (plan (and blocked-info
                    (plist-get blocked-info :options)
                    (herdrel-chat--blocked-answer-plan
                     session blocked-info text))))
    (unless start
      (user-error "Chat input area is not initialized"))
    (unless (or plan (not (string-empty-p text)))
      (user-error "Nothing to send"))
    (when (herdrel-chat--session-sending session)
      (user-error "A previous message is still being sent"))
    (let ((send-id (cl-incf herdrel-chat--send-counter)))
      (setf (herdrel-chat--session-sending session)
            (append
             (list :id send-id
                   :text text
                   :state 'pending
                   :buffer (current-buffer)
                   :user-count
                   (herdrel-chat--count-user-items session))
             (when plan
               (list :question t
                     :message (plist-get blocked-info :message)))))
      (let ((inhibit-read-only t)
            (buffer-undo-list t))
        (delete-region start (point-max))
        (goto-char start)
        (set-buffer-modified-p nil))
      (herdrel-chat--session-notify session)
      (condition-case err
          (if plan
              (herdrel-chat--send-blocked-plan session plan send-id)
            (herdrel-chat--session-send-async
             session text
             (lambda (result)
               (herdrel-chat--handle-send-success
                session send-id result))
             (lambda (error)
               (herdrel-chat--handle-send-error
                session send-id error))
             (lambda ()
               (herdrel-chat--handle-send-timeout
                session send-id))))
        (error
         (let ((restored (herdrel-chat--restore-send-input
                          session text))
               (message (error-message-string err)))
           (setf (herdrel-chat--session-sending session) nil
                 (herdrel-chat--session-last-error session)
                 (format "Send failed: %s" message))
           (herdrel-chat--session-notify session)
           (user-error "Send failed: %s%s"
                       message
                       (if restored
                           " (input restored)"
                         " (text saved to kill ring)"))))))))

;;;###autoload
(defun herdrel-chat-clear-input ()
  "Clear the editable input area of the current chat buffer."
  (interactive)
  (unless (derived-mode-p 'herdrel-chat-mode)
    (user-error "Not in a Herdrel chat buffer"))
  (let ((start (marker-position herdrel-chat--input-start)))
    (when start
      (let ((inhibit-read-only t)
            (buffer-undo-list t))
        (delete-region start (point-max))
        (goto-char start)
        (set-buffer-modified-p nil)))))

;;;###autoload
(defun herdrel-chat-open (address)
  "Open an Org chat view for terminal ADDRESS."
  (interactive (list (herdrel--current-or-read-terminal
                      "Chat with terminal: " t)))
  (herdrel-chat-open-terminal address))

;;;###autoload
(defun herdrel-chat-open-terminal (address)
  "Open or reuse the chat buffer for terminal ADDRESS.
Return the chat buffer."
  (herdrel-ensure-connected)
  (let ((record (car (herdrel-terminals :address address))))
    (unless record
      (user-error "Unknown terminal: %s" address))
    (let* ((matched (herdrel-chat-backend-for-terminal record))
           (session (herdrel-chat--session-for-terminal address record))
           (name (format "*herdrel-chat: %s*" address))
           (buffer (get-buffer-create name)))
      (unless matched
        (user-error "Terminal %s has no registered chat backend" address))
      (setf (herdrel-chat--session-machine session)
            (herdrel-address-machine address)
            (herdrel-chat--session-cwd session)
            (herdrel-terminal-cwd record)
            (herdrel-chat--session-pid session)
            (herdrel-chat--terminal-pid record))
      (with-current-buffer buffer
        (unless (derived-mode-p 'herdrel-chat-mode)
          (herdrel-chat-mode))
        (when buffer-read-only
          (read-only-mode -1))
        (setq-local buffer-read-only nil)
        (setq-local herdrel-chat--address address)
        (setq-local herdrel-chat--session session)
        (unless (markerp herdrel-chat--transcript-end)
          (herdrel-chat--view-init buffer))
        (herdrel-chat--view-register buffer session)
        (herdrel-chat--view-update buffer session))
      (pop-to-buffer buffer)
      (herdrel-chat--session-refresh session)
      buffer)))

(provide 'herdrel-chat)
;;; herdrel-chat.el ends here
