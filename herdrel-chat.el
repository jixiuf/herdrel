;;; herdrel-chat.el --- Org chat view for Herdrel terminals -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Org chat view, editing commands and backend entry points.  Session
;; state and event handling live in `herdrel-chat-session'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org)
(require 'herdrel-core)
(require 'herdrel-commands)
(require 'herdrel-rpc)
(require 'herdrel-org)
(require 'herdrel-agent-backend)
(require 'herdrel-chat-session)

(declare-function herdrel-agent-new "herdrel-agent-commands"
                  (backend &optional machine cwd group name task))
(declare-function herdrel-agent-resume "herdrel-agent-commands"
                  (backend &optional machine cwd all-workspaces))

(defface herdrel-chat-prompt
  '((t :inherit font-lock-keyword-face))
  "Face for the chat input prompt."
  :group 'herdrel)

(defvar herdrel-chat-choice-keymap
  (let ((map (make-sparse-keymap)))
    ;; Repeated clicks on the same position arrive as double/triple click
    ;; events, which do not fall back to the `mouse-1' binding.
    (dolist (key '([mouse-1] [double-mouse-1] [triple-mouse-1]))
      (define-key map key #'herdrel-chat-toggle-choice-mouse))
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

(defvar-local herdrel-chat--rendered-turn-count nil
  "Number of turns rendered last time, for auto-folding new turns.")

(defun herdrel-chat--single-line (text)
  "Return TEXT flattened to one line, or an empty string."
  (if (stringp text)
      (replace-regexp-in-string "[\r\n]+" " " (string-trim text) t t)
    ""))

(defun herdrel-chat--heading-summary (text)
  "Return a single heading line summarizing TEXT, or nil.
Skip blank lines and Markdown code fences; return nil when TEXT has
no non-fence content."
  (when (stringp text)
    (catch 'found
      (dolist (line (split-string (replace-regexp-in-string "\r" "" text)
                                  "\n"))
        (let ((clean (string-trim line)))
          (unless (or (string-empty-p clean)
                      (string-match-p "\\`\\(?:```\\|~~~\\)" clean))
            (throw 'found (herdrel-chat--single-line clean)))))
      nil)))

(defun herdrel-chat--insert-heading (title id)
  "Insert Org heading TITLE tagged with chat item ID."
  (insert (propertize title 'herdrel-chat-item id) "\n"))

(defun herdrel-chat--insert-markdown (text &optional level)
  "Insert Markdown TEXT converted to Org at point, headings at LEVEL."
  (when (stringp text)
    (let ((converted (herdrel-org-convert text (or level 2))))
      (unless (string-empty-p converted)
        (insert converted)
        (unless (string-suffix-p "\n" converted)
          (insert "\n"))))))

(defun herdrel-chat--insert-item (item &optional turn-start)
  "Insert the Org representation of chat ITEM at point.
TURN-START non-nil means ITEM begins a turn and gets a top-level heading."
  (let ((kind (plist-get item :kind))
        (id (plist-get item :id)))
    (pcase kind
      ('user
       (let ((summary (herdrel-chat--heading-summary (plist-get item :text))))
         (herdrel-chat--insert-heading
          (format "%s You%s"
                  (if turn-start "*" "**")
                  (if summary (concat ": " summary) ""))
          id))
       (herdrel-chat--insert-markdown (plist-get item :text)
                                      (if turn-start 2 3))
       (let ((images (or (plist-get item :images) 0)))
         (when (and (integerp images) (> images 0))
           (insert (format "[%d image%s attached]\n"
                           images (if (= images 1) "" "s")))))
       (insert "\n"))
      ('agent
       (let ((summary (herdrel-chat--heading-summary (plist-get item :text))))
         (herdrel-chat--insert-heading
          (format "%s Assistant%s"
                  (if turn-start "*" "**")
                  (if summary (concat ": " summary) ""))
          id))
       (herdrel-chat--insert-markdown (plist-get item :text)
                                      (if turn-start 2 3))
       (insert "\n"))
      ('reasoning
       (herdrel-chat--insert-heading
        (if turn-start "* Thinking" "*** Thinking") id)
       (herdrel-chat--insert-markdown (plist-get item :text)
                                      (if turn-start 2 4))
       (insert "\n"))
      ('tool
       (let ((name (or (plist-get item :name) "tool"))
             (summary (plist-get item :summary))
             (command (plist-get item :command))
             (language (or (plist-get item :command-language) "sh"))
             (state (plist-get item :state))
             (input (plist-get item :input))
             (output (plist-get item :output)))
         (let ((title-summary
                (unless (string-empty-p (string-trim (or summary "")))
                  (herdrel-chat--single-line summary))))
           (herdrel-chat--insert-heading
            (format "%s Tool: %s%s%s"
                    (if turn-start "*" "***")
                    name
                    (if title-summary (concat ": " title-summary) "")
                    (cond ((eq state 'running) " (running)")
                          ((eq state 'failed) " (failed)")
                          (t "")))
            id))
         (when (and (stringp command)
                    (string-match-p "\n" (string-trim command)))
           (insert (format "#+begin_src %s\n" language))
           (dolist (line (split-string
                          (string-trim command "\n")
                          "\n"))
             (insert (herdrel-org-escape-block-line line) "\n"))
           (insert "#+end_src\n"))
         (when (and herdrel-chat-show-tool-input
                    (stringp input) (not (string-empty-p input)))
           (insert "#+begin_src json\n" input "\n#+end_src\n"))
         (when (and herdrel-chat-show-tool-output
                    (stringp output)
                    (not (string-blank-p output)))
           (let* ((text (string-trim-right
                         (replace-regexp-in-string "\r" "" output)
                         "\n+"))
                  (lines (split-string text "\n"))
                  (total (length lines))
                  (limit (and (integerp herdrel-chat-tool-output-lines)
                              (> herdrel-chat-tool-output-lines 0)
                              herdrel-chat-tool-output-lines)))
             (when (and limit (> total limit))
               (setq lines (append (cl-subseq lines 0 limit)
                                   (list (format "... [%d more lines]"
                                                 (- total limit))))))
             (insert "#+begin_example\n")
             (dolist (line lines)
               (insert (herdrel-org-escape-block-line line) "\n"))
             (insert "#+end_example\n"))
           (insert "\n"))))
      ('question
       (let* ((title (or (plist-get item :title) "Question"))
              (prompt (or (plist-get item :prompt) ""))
              (options (plist-get item :options))
              (selected (plist-get item :selected))
              (answer (plist-get item :answer))
              (summary (herdrel-chat--heading-summary prompt)))
         (herdrel-chat--insert-heading
          (format "%s %s%s"
                  (if turn-start "*" "***")
                  title
                  (if summary (concat ": " summary) ""))
          id)
         (unless (string-empty-p prompt)
           (herdrel-chat--insert-markdown prompt (if turn-start 2 4))
           (insert "\n"))
         (dolist (option options)
           (let* ((number (plist-get option :number))
                  (label (herdrel-chat--single-line
                          (or (plist-get option :label) "")))
                  (description (plist-get option :description))
                  (description
                   (and (stringp description)
                        (not (string-blank-p description))
                        (herdrel-chat--single-line description))))
             (insert (format "- [%s] [%d] %s%s\n"
                             (if (memql number selected) "X" " ")
                             number label
                             (if description
                                 (concat " — " description)
                               "")))))
         (when (and (stringp answer) (not (string-empty-p answer)))
           (unless (null options)
             (insert "\n"))
           (if (string-match-p "\n" answer)
               (progn
                 (insert "Answer:\n#+begin_example\n")
                 (dolist (line (split-string answer "\n"))
                   (insert (herdrel-org-escape-block-line line) "\n"))
                 (insert "#+end_example\n"))
             (insert (format "Answer: %s\n"
                             (herdrel-chat--single-line answer)))))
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
           (herdrel-chat--insert-markdown prompt 2)
           (insert "\n"))
         (dolist (option options)
           (let* ((start (point))
                  (number (plist-get option :number))
                  (label (herdrel-chat--single-line
                          (or (plist-get option :label) ""))))
             (insert (format "- [%s] [%d] %s\n"
                             (if (memql number selected) "X" " ")
                             number label))
             (add-text-properties start (point)
                                  (list 'herdrel-chat-choice number))
             ;; Org font-lock removes the `keymap' and `mouse-face' text
             ;; properties, so attach the choice keymap with an overlay.
             (let ((overlay (make-overlay start (point))))
               (overlay-put overlay 'keymap herdrel-chat-choice-keymap)
               (overlay-put overlay 'mouse-face 'highlight)
               (overlay-put overlay 'herdrel-chat-choice number)
               (overlay-put overlay 'herdrel-chat-choice-overlay t))))
         (when options
           (insert (if multi
                       "\nToggle any choices with mouse, RET, SPC or C-c C-c, or type a free-text answer below. "
                     "\nToggle one choice with mouse, RET, SPC or C-c C-c. ")
                   "Press C-c C-c in the input area to send.\n"))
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

(defun herdrel-chat--item-starts-turn-p (item previous first-p)
  "Return non-nil when ITEM starts a turn after PREVIOUS.
FIRST-P is non-nil when ITEM is the first transcript item."
  (cond
   (first-p t)
   ((or (plist-member item :turn)
        (plist-member previous :turn))
    (not (equal (plist-get item :turn)
                (plist-get previous :turn))))
   (t (eq (plist-get item :kind) 'user))))

(defun herdrel-chat--turn-start-indices (items)
  "Return item indices in ITEMS that begin a chat turn."
  (let ((starts nil)
        (index 0)
        (previous nil))
    (dolist (item items)
      (when (herdrel-chat--item-starts-turn-p item previous (= index 0))
        (push index starts))
      (setq previous item
            index (1+ index)))
    (nreverse starts)))

(defun herdrel-chat--fold-marker-range (marker end)
  "Fold the Org section beginning at heading MARKER up to END."
  (when (and (markerp marker) (marker-position marker)
             (integerp end) (> end (marker-position marker)))
    (save-excursion
      (goto-char marker)
      (when (looking-at-p "^\\*+ ")
        (let* ((from (line-end-position))
               ;; Keep the newline before END visible so the following
               ;; heading or prompt stays on its own line when folded.
               (to (if (and (> end (point-min))
                            (eq (char-after (1- end)) ?\n))
                       (1- end)
                     end))
               (modified (buffer-modified-p)))
          (when (< from to)
            (let ((inhibit-read-only t)
                  (buffer-undo-list t))
              (condition-case nil
                  (if (fboundp 'org-fold-region)
                      (org-fold-region from to t 'outline)
                    (put-text-property from to 'invisible 'outline))
                (error nil))
              (set-buffer-modified-p modified))))))))

(defun herdrel-chat--maybe-auto-fold-turns (items)
  "Fold ITEMS' turns older than the latest two after a new turn arrives."
  (when herdrel-chat-auto-fold-old-turns
    (let* ((starts (herdrel-chat--turn-start-indices items))
           (count (length starts))
           (previous herdrel-chat--rendered-turn-count))
      (setq-local herdrel-chat--rendered-turn-count count)
      (when (and previous (> count previous))
        (let ((fold-count (- count 2)))
          (when (> fold-count 0)
            (let ((markers herdrel-chat--item-markers))
              (dolist (index (cl-subseq starts 0 fold-count))
                (let* ((next-index (nth (1+ (cl-position index starts))
                                        starts))
                       (end-marker (if next-index
                                       (nth next-index markers)
                                     herdrel-chat--transcript-end)))
                  (herdrel-chat--fold-marker-range
                   (nth index markers)
                   (marker-position end-marker)))))))))))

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
                (inhibit-read-only t)
                (restore-point nil))
            (save-excursion
              (when (< k old-len)
                (let ((start (marker-position (nth k markers)))
                      (end (marker-position herdrel-chat--transcript-end)))
                  (when (and (>= (point) start) (< (point) end))
                    (setq restore-point (cons start (- (point) start))))
                  (dolist (m (nthcdr k markers))
                    (set-marker m nil))
                  (setq markers (cl-subseq markers 0 k))
                  (remove-overlays start end
                                   'herdrel-chat-choice-overlay t)
                  (delete-region start end)
                  (set-marker herdrel-chat--transcript-end start)))
              (goto-char (marker-position herdrel-chat--transcript-end))
              (let ((tail-start (point))
                    (new-markers nil)
                    (index k))
                (dolist (item (nthcdr k items))
                  (let* ((previous (and (> index 0)
                                        (nth (1- index) items)))
                         (turn-start
                          (herdrel-chat--item-starts-turn-p
                           item previous (= index 0))))
                    (push (copy-marker (point)) new-markers)
                    (herdrel-chat--insert-item item turn-start))
                  (setq index (1+ index)))
                (setq new-markers (nreverse new-markers))
                (set-marker herdrel-chat--transcript-end (point))
                (herdrel-chat--apply-read-only tail-start (point))
                (setq markers (append markers new-markers))
                ;; Tools start folded so only their command title is visible.
                (cl-loop for item in (nthcdr k items)
                         for index from k
                         when (eq (plist-get item :kind) 'tool)
                         do (let* ((marker (nth index markers))
                                   (end-marker (or (nth (1+ index) markers)
                                                   herdrel-chat--transcript-end)))
                              (herdrel-chat--fold-marker-range
                               marker (marker-position end-marker))))))
            ;; Keep point on the same option/text while a tail item is
            ;; redrawn (for example after toggling a blocked checkbox).
            (when restore-point
              (goto-char
               (min (+ (car restore-point) (cdr restore-point))
                    (max (car restore-point)
                         (1- (marker-position
                              herdrel-chat--transcript-end))))))
            (setq-local herdrel-chat--rendered-items items)
            (setq-local herdrel-chat--item-markers markers)
            (setq-local herdrel-chat--render-options options)
            (herdrel-chat--maybe-auto-fold-turns items)
            (set-buffer-modified-p modified)))))))

(defun herdrel-chat--blocked-notice (session)
  "Return a blocked prompt item for SESSION, or nil."
  (when-let* ((info (herdrel-chat--blocked-info session)))
    (list :id "herdrel-chat-blocked"
          :kind 'blocked
          :title (or (plist-get info :title) "blocked")
          :place (plist-get info :place)
          :prompt (plist-get info :prompt)
          :options (plist-get info :options)
          :selected (herdrel-chat--blocked-selected session info)
          :multi (herdrel-chat--blocked-multi-p info))))

(defun herdrel-chat-toggle-choice (number)
  "Toggle blocked-prompt choice NUMBER in the current chat buffer."
  (interactive (list (read-number "Toggle choice number: ")))
  (unless (derived-mode-p 'herdrel-chat-mode)
    (user-error "Not in a Herdrel chat buffer"))
  (unless herdrel-chat--session
    (user-error "Chat buffer is not attached to a session"))
  (herdrel-chat--blocked-toggle herdrel-chat--session number))

(defun herdrel-chat--input-position-p ()
  "Return non-nil when point is in the editable input area."
  (let ((start (and (markerp herdrel-chat--input-start)
                    (marker-position herdrel-chat--input-start))))
    (and start (>= (point) start))))

(defun herdrel-chat--choice-number-at-point ()
  "Return the blocked-prompt choice number at point, or nil.
Only active blocked-choice text or overlays carry the property; plain
checkbox-looking text in history or the input area is ignored."
  (unless (herdrel-chat--input-position-p)
    (or (get-char-property (point) 'herdrel-chat-choice)
        (get-text-property (point) 'herdrel-chat-choice))))

(defun herdrel-chat-toggle-choice-at-point ()
  "Toggle the blocked-prompt choice at point."
  (interactive)
  (let ((number (herdrel-chat--choice-number-at-point)))
    (unless number
      (user-error "No choice at point"))
    (herdrel-chat-toggle-choice number)))

(defun herdrel-chat-space ()
  "Toggle the blocked choice at point, or insert a space in the input area."
  (interactive)
  (let ((number (herdrel-chat--choice-number-at-point))
        (input-start (and (markerp herdrel-chat--input-start)
                          (marker-position herdrel-chat--input-start))))
    (cond
     (number
      (herdrel-chat-toggle-choice number))
     ((or (null input-start) (>= (point) input-start))
      (if (eq last-command-event ?\s)
          (self-insert-command 1)
        (insert " ")))
     (t
      (user-error "Move point to a checkbox line")))))

(defun herdrel-chat-ctrl-c-ctrl-c ()
  "Run the context action for the send key in a chat buffer.
On a blocked choice line, toggle that choice like `herdrel-chat-space';
otherwise send the current input with `herdrel-chat-send'."
  (interactive)
  (if (herdrel-chat--choice-number-at-point)
      (herdrel-chat-space)
    (herdrel-chat-send)))

(defun herdrel-chat-return ()
  "Toggle the blocked choice at point, or run `org-return'."
  (interactive)
  (let ((number (herdrel-chat--choice-number-at-point)))
    (if number
        (herdrel-chat-toggle-choice number)
      (org-return))))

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
        (remove-overlays (point-min) (point-max)
                         'herdrel-chat-choice-overlay t)
        (erase-buffer)
        ;; Start the prompt as a top-level Org heading so interactive
        ;; folding of the last transcript heading stops before this line.
        (insert (propertize "* ❯ " 'face 'herdrel-chat-prompt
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
        (setq-local herdrel-chat--rendered-turn-count nil)
        (goto-char (marker-position herdrel-chat--input-start))
        (set-buffer-modified-p nil)))))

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

(defun herdrel-chat--input-text ()
  "Return the editable input text of the current chat buffer."
  (let ((start (marker-position herdrel-chat--input-start)))
    (if start
        (buffer-substring-no-properties start (point-max))
      "")))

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

(defvar herdrel-chat-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map org-mode-map)
    (define-key map (kbd "SPC") #'herdrel-chat-space)
    (define-key map (kbd "RET") #'herdrel-chat-return)
    (define-key map (kbd "C-c C-c") #'herdrel-chat-ctrl-c-ctrl-c)
    (define-key map (kbd "C-c C-s") #'herdrel-agent-resume)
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

(defun herdrel-chat--send-blocked-answer (session info text send-id)
  "Send SESSION's blocked prompt answer from INFO and TEXT for SEND-ID."
  (let* ((spec (herdrel-chat--session-spec session))
         (answer-fn (plist-get spec :answer)))
    (unless (functionp answer-fn)
      (user-error "Chat backend cannot answer blocked prompts"))
    (funcall answer-fn
             (herdrel-chat--session-ctx session)
             (list :prompt info
                   :selected (herdrel-chat--blocked-selected session info)
                   :text text)
             (lambda (result)
               (herdrel-chat--handle-send-success session send-id result))
             (lambda (error)
               (herdrel-chat--handle-send-error session send-id error))
             (lambda ()
               (herdrel-chat--handle-send-timeout session send-id)))))

(defun herdrel-chat--source-context ()
  "Return (BUFFER . ADDRESS) when the current buffer is a chat view."
  (when (derived-mode-p 'herdrel-chat-mode)
    (cons (current-buffer) herdrel-chat--address)))

(defun herdrel-chat--context-location ()
  "Return (MACHINE . CWD) for the current chat view, or nil.
Use the session's machine and working directory rather than the chat
buffer's `default-directory', which may come from an unrelated buffer."
  (when (derived-mode-p 'herdrel-chat-mode)
    (let* ((session herdrel-chat--session)
           (address (or (and session (herdrel-chat--session-address session))
                        herdrel-chat--address))
           (record (and address (car (herdrel-terminals :address address))))
           (machine (or (and session (herdrel-chat--session-machine session))
                        (and record (herdrel-terminal-field record 'machine))
                        (and address (herdrel-address-machine address))))
           (machine (if (herdrel--nonempty machine) machine 'local))
           (cwd (or (and session (herdrel-chat--session-cwd session))
                    (and record (herdrel-terminal-field record 'cwd)))))
      (cons machine cwd))))

(defun herdrel-chat--finish-session-switch (source new-address)
  "Apply chat cleanup settings after switching SOURCE to NEW-ADDRESS.
SOURCE is (BUFFER . ADDRESS) captured from the previous chat view."
  (when source
    (let ((old-buffer (car source))
          (old-address (cdr source)))
      (when (and herdrel-chat-kill-old-buffer
                 (buffer-live-p old-buffer)
                 (not (eq old-buffer (current-buffer)))
                 (with-current-buffer old-buffer
                   (derived-mode-p 'herdrel-chat-mode)))
        (with-current-buffer old-buffer
          (set-buffer-modified-p nil))
        (kill-buffer old-buffer))
      (when (and herdrel-chat-kill-old-terminal
                 (stringp old-address)
                 (not (equal old-address new-address))
                 (herdrel-terminals :address old-address :live t))
        (condition-case err
            (progn
              (herdrel-kill-terminal old-address)
              (message "herdrel: killed old terminal %s" old-address))
          (error
           (message "herdrel: could not kill old terminal %s: %s"
                    old-address (error-message-string err))))))))

(defun herdrel-chat--start-new-session (session text)
  "Start a sibling session for SESSION and restore TEXT on failure.
The new session keeps SESSION's backend, machine, working directory
and logical group when they are available."
  (require 'herdrel-agent-commands)
  (let* ((old-buffer (current-buffer))
         (address (herdrel-chat--session-address session))
         (record (car (herdrel-terminals :address address)))
         (backend (herdrel-chat--session-backend session))
         (machine (or (herdrel-chat--session-machine session)
                      (and record (herdrel-terminal-field record 'machine))))
         (cwd (or (herdrel-chat--session-cwd session)
                  (and record (herdrel-terminal-field record 'cwd))))
         (group (and record (herdrel-terminal-field record 'group))))
    (condition-case err
        (let ((new-address
               (let ((herdrel-chat--defer-session-cleanup t))
                 (herdrel-agent-new backend machine cwd group))))
          (herdrel-chat--finish-session-switch
           (cons old-buffer address) new-address)
          (message "Started new session %s" new-address)
          new-address)
      (error
       (let ((restored (herdrel-chat--restore-send-input session text))
             (message (error-message-string err)))
         (setf (herdrel-chat--session-last-error session)
               (format "New session failed: %s" message))
         (herdrel-chat--session-notify session)
         (user-error "New session failed: %s%s"
                     message
                     (if restored
                         " (input restored)"
                       " (text saved to kill ring)")))))))

;;;###autoload
(defun herdrel-chat-send ()
  "Send the editable input or blocked prompt answer.
The input is removed immediately to prevent duplicate retries.  A
definite backend rejection restores it; a timeout or lost connection
waits for a fresh transcript snapshot to confirm whether the text was
delivered.  Sending `/new' starts a sibling agent session instead of
sending text to the current session."
  (interactive)
  (unless (derived-mode-p 'herdrel-chat-mode)
    (user-error "Not in a Herdrel chat buffer"))
  (unless herdrel-chat--session
    (user-error "Chat buffer is not attached to a session"))
  (let* ((session herdrel-chat--session)
         (start (marker-position herdrel-chat--input-start))
         (text (string-trim-right (herdrel-chat--input-text) "\n"))
         (blocked-info (herdrel-chat--blocked-info session))
         (answer-p (and blocked-info
                        (plist-get blocked-info :options)
                        (functionp (plist-get
                                    (herdrel-chat--session-spec session)
                                    :answer)))))
    (unless start
      (user-error "Chat input area is not initialized"))
    (unless (or answer-p (not (string-empty-p text)))
      (user-error "Nothing to send"))
    (when (herdrel-chat--session-sending session)
      (user-error "A previous message is still being sent"))
    (if (equal (string-trim text) "/new")
        (progn
          (let ((inhibit-read-only t)
                (buffer-undo-list t))
            (delete-region start (point-max))
            (goto-char start)
            (set-buffer-modified-p nil))
          (herdrel-chat--start-new-session session text))
      (let ((send-id (cl-incf herdrel-chat--send-counter)))
        (setf (herdrel-chat--session-sending session)
            (append
             (list :id send-id
                   :text text
                   :state 'pending
                   :buffer (current-buffer)
                   :user-count
                   (herdrel-chat--count-user-items session))
             (when answer-p
               (list :question t
                     :prompt-key (plist-get blocked-info :key)))))
      (let ((inhibit-read-only t)
            (buffer-undo-list t))
        (delete-region start (point-max))
        (goto-char start)
        (set-buffer-modified-p nil))
      (herdrel-chat--session-notify session)
      (condition-case err
          (if answer-p
              (herdrel-chat--send-blocked-answer
               session blocked-info text send-id)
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
                         " (text saved to kill ring)")))))))))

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
(defun herdrel-chat-open-terminal (address &optional backend)
  "Open or reuse the chat buffer for terminal ADDRESS.
Optional BACKEND selects a registered backend instead of matching the
terminal record.  Display placement honors `herdrel-open-terminal-display'
and `display-buffer-alist'.  Return the chat buffer."
  (require 'herdrel-agent-backends)
  (herdrel-ensure-connected)
  (let ((record (car (herdrel-terminals :address address))))
    (unless record
      (user-error "Unknown terminal: %s" address))
    (let* ((matched (if backend
                       (let ((spec (herdrel-agent-backend-get backend)))
                         (and spec (cons backend spec)))
                     (herdrel-agent-backend-for-terminal record)))
           (session (herdrel-chat--session-for-terminal address record backend))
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
      (herdrel-vt-sync-cwd buffer
                           (herdrel-chat--session-cwd session)
                           (herdrel-chat--session-machine session))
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
      (herdrel--display-buffer buffer)
      (herdrel-chat--session-refresh session)
      buffer)))
(provide 'herdrel-chat)
;;; herdrel-chat.el ends here
