;;; herdrel-ui.el --- Terminal and machine overviews for Herdrel -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Provides Emacs-native workflows over Herdr Core without external UI
;; dependencies:
;; - `herdrel-agents' / `herdrel-list': unified grouped overview of agents & terminals
;; - `herdrel-machines': remote machine overview
;; - View-specific actions, popup management and Transient menus
;; - Composable `herdrel-command-map' (claims zero global keybindings by default)

;;; Code:

(require 'cl-lib)
(require 'vtable)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'transient)
(require 'herdrel-commands)

;; Optional P2 commands defined in `herdrel-extras.el' (autoloaded).
(declare-function herdrel-send-context "herdrel-extras" ())
(declare-function herdrel-send-region "herdrel-extras" (beg end address &optional instruction))
(declare-function herdrel-compose "herdrel-extras" (&optional address draft fresh))
(declare-function herdrel-put-file "herdrel-extras" (address local-file &optional insert-path))
(declare-function herdrel-project-run "herdrel-extras" (&optional line))
(declare-function herdrel-project-switch "herdrel-extras" ())
(declare-function herdrel-project-list "herdrel-extras" ())
(declare-function herdrel-project-run-agent "herdrel-extras" ())
(declare-function herdrel-chat-open "herdrel-chat" (address))
(declare-function herdrel-agent-new "herdrel-agent-commands"
                  (backend &optional machine cwd group name task))
(declare-function herdrel-agent-resume "herdrel-agent-commands" (backend machine))

;;; Faces (using standard built-in inheritances)

(defface herdrel-agents-default
  '((t :inherit unspecified))
  "Base face for Agents and List.  Inherit `variable-pitch' for a UI font."
  :group 'herdrel)

(defface herdrel-agents-column-header
  '((t :inherit bold))
  "Face for the shared column headings in Agents and List."
  :group 'herdrel)

(defface herdrel-agents-section
  '((t :inherit bold))
  "Face for section headings in `herdrel-agents'."
  :group 'herdrel)

(defface herdrel-agents-badge-blocked
  '((t :inherit error :weight bold :inverse-video t))
  "Face for the `Needs you' urgency badge in `herdrel-agents'."
  :group 'herdrel)

;;; Shared overview display and key bindings

(defcustom herdrel-ui-popup-child-frame nil
  "When non-nil, display Agents, List and Machines in a shared child-frame.
Uses Emacs's built-in `display-buffer-in-child-frame' on GUI frames (zero
external packages) so opening the overview never splits or resizes terminal
windows.  Automatically falls back to `pop-to-buffer' on TTY frames.
User rules in `display-buffer-alist' always take precedence."
  :type 'boolean
  :group 'herdrel)

(defcustom herdrel-ui-child-frame-parameters
  '((width . 0.72) (height . 0.60) (left . 0.5) (top . 0.45)
    (minibuffer . nil) (no-accept-focus . nil) (undecorated . t)
    (internal-border-width . 10) (child-frame-border-width . 1)
    (left-fringe . 0) (right-fringe . 0)
    (vertical-scroll-bars . nil) (horizontal-scroll-bars . nil)
    (menu-bar-lines . 0) (tool-bar-lines . 0) (tab-bar-lines . 0))
  "Frame parameters passed to `display-buffer-in-child-frame' for popups.
Used when `herdrel-ui-popup-child-frame' is non-nil."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'herdrel)

(defun herdrel-ui--popup-frame-p (&optional frame)
  "Return non-nil if FRAME (default selected) is a `herdrel' popup child-frame."
  (let ((fr (or frame (selected-frame))))
    (and (frame-live-p fr)
         (frame-parameter fr 'herdrel-popup)
         (frame-parent fr)
         t)))

(defun herdrel-ui--find-popup-frame ()
  "Return an existing live `herdrel' popup child-frame, or nil."
  (seq-find #'herdrel-ui--popup-frame-p (frame-list)))

(defun herdrel-ui--reuse-popup (buffer _alist)
  "Display BUFFER in an existing Herdrel popup, or return nil."
  (when-let* ((frame (herdrel-ui--find-popup-frame))
              (window (frame-selected-window frame)))
    (set-window-buffer window buffer)
    window))

(defun herdrel-ui--display-buffer (buf)
  "Display overview BUF via `pop-to-buffer' or an optional child-frame.
When `herdrel-ui-popup-child-frame' is non-nil on a graphical frame, uses
`display-buffer-in-child-frame' (still respecting `display-buffer-alist').
Returns the window showing BUF, or nil if an already-open popup was toggled."
  (cond
   ((not (and herdrel-ui-popup-child-frame
              (display-graphic-p)
              (not noninteractive)))
    (pop-to-buffer buf))
   ;; Already inside the popup showing this exact buffer: dismiss cleanly.
   ((and (herdrel-ui--popup-frame-p) (eq (current-buffer) buf))
    (herdrel--dismiss-popup-frame)
    nil)
   (t
    ;; Apply side-window rules in the parent even when invoked from a popup.
    (let* ((parent (and (herdrel-ui--popup-frame-p) (frame-parent)))
           (params (cons '(herdrel-popup . t)
                         (assq-delete-all 'herdrel-popup
                                          (copy-alist herdrel-ui-child-frame-parameters))))
           (win (with-selected-frame (or parent (selected-frame))
                  (display-buffer
                   buf
                   (list '(herdrel-ui--reuse-popup display-buffer-in-child-frame)
                         (cons 'child-frame-parameters params))))))
      (when (window-live-p win)
        (select-frame-set-input-focus (window-frame win))
        (select-window win))
      win))))

(defun herdrel-ui--quit-window ()
  "Close the popup child-frame if inside one, otherwise call `quit-window'."
  (interactive)
  (unless (herdrel--dismiss-popup-frame)
    (quit-window)))

(defun herdrel-ui--bind-keys (bindings &optional map)
  "Bind `(KEY . CMD)' alist BINDINGS into MAP (default new sparse keymap)."
  (let ((km (or map (make-sparse-keymap))))
    (dolist (pair bindings km)
      (define-key km (kbd (car pair)) (cdr pair)))))

;;; Grouped Agents and List overview

(defcustom herdrel-agents-default-sort 'priority
  "Default grouping/sorting mode for `herdrel-agents' / `herdrel-list'.
- `priority': Pinned, Needs you, Done, Working, Idle, and optionally Finished.
- `group': Pinned, then Herdrel groups and unassigned terminals.
- `machine': Pinned, then local and remote machine sections."
  :type '(choice (const :tag "Priority (Needs you / Done / Working / Idle)" priority)
                 (const :tag "By Herdrel group" group)
                 (const :tag "By machine" machine))
  :group 'herdrel)

(defun herdrel-agents--positive-width-p (value)
  "Return non-nil if VALUE is a positive column width."
  (and (integerp value) (> value 0)))

(defcustom herdrel-agents-columns
  '(pin program group name cwd-name address status-duration status)
  "Ordered fields for top-level rows in `herdrel-agents' and `herdrel-list'.
Use FIELD for automatic sizing, (FIELD WIDTH) for a fixed width or
\(FIELD MIN MAX) for a range in positive display columns.  Append an
optional FORMATTER to any form, e.g. (cwd 10 40 my-format-path).
FORMATTER takes one display string and returns a string.  Missing cells
are skipped.  Column widths are measured after formatting.
Empty automatic columns, including `pin', disappear.  To keep the star
column visible, use (pin 1 2).  If the window cannot fit even the
minimum widths, they shrink too.  Sub-agent trees stay compact.
Use `cwd' for the working directory (local home abbreviated to ~) or
`cwd-name' for its last component.  The `status-duration' field measures
time in the terminal's current status, using Core timestamps when available."
  :type (let ((field `(choice ,@herdrel-terminal-field-choices
                              (const :tag "Pinned star" pin)
                              (const :tag "Status age" status-duration)
                              (const :tag "Status indicator" status)))
              (width '(natnum :tag "Width" :value 1
                              :type-error "Enter a positive integer"
                              :match-alternatives
                              (herdrel-agents--positive-width-p))))
          `(repeat
            (choice ,field
                    (list :tag "Auto" ,field)
                    (list :tag "Fixed" ,field ,width)
                    (list :tag "Range" ,field ,width ,width)
                    (list :tag "Auto with formatter" ,field function)
                    (list :tag "Fixed with formatter" ,field ,width function)
                    (list :tag "Range with formatter"
                          ,field ,width ,width function))))
  :group 'herdrel)

(defcustom herdrel-switch-sort 'recent
  "Order candidates in Switch and Project Switch.
`recent' uses the selected frame's buffer order.  Within each group,
pinned terminals come first and the current terminal comes last among
siblings.  Parents precede their children in the same group.
`priority' keeps the original pinned and status priority order."
  :type '(choice (const :tag "Recently used" recent)
                 (const :tag "Status priority" priority))
  :group 'herdrel)

(defcustom herdrel-switch-columns '(pin address program name cwd status)
  "Columns in `herdrel-switch' and `herdrel-project-switch'.
Use the same fields, widths and functions as `herdrel-agents-columns'.
Hidden fields remain searchable.  Include address to distinguish terminals."
  :type (get 'herdrel-agents-columns 'custom-type)
  :group 'herdrel)

(defvar herdrel-column-record nil
  "Current terminal record while calling a column function.
Treat this cached record as read-only.  Use `herdrel-terminal-field'
to look up another value on the same row.")

(defcustom herdrel-agents-column-separator " │ "
  "Separator between overview columns.
The default omits its trailing space in narrow windows.
Set to two spaces for a borderless overview."
  :type 'string
  :group 'herdrel)

(defcustom herdrel-agents-section-spacing nil
  "When non-nil, show a blank line between sections in Agents and List.
The gap is visual only, so cursor movement skips it."
  :type 'boolean
  :group 'herdrel)

(defcustom herdrel-agents-fold nil
  "When non-nil, initially fold all sections and sub-agent trees.
Manual folds take precedence.  Blocked helpers remain visible under
their parent when the section is open."
  :type 'boolean
  :group 'herdrel)

(defcustom herdrel-agents-include-non-agents nil
  "When non-nil, include live non-agent terminals in `herdrel-agents' by default."
  :type 'boolean
  :group 'herdrel)

(defvar herdrel-agents--changed (make-hash-table :test #'equal)
  "Map terminal address to `(STATUS . FLOAT-TIME)' of last status change.")

(defvar-local herdrel-agents--sort 'priority
  "Active overview grouping: `priority', `group' or `machine'.")
(defvar-local herdrel-agents--show-all nil
  "When non-nil, include all terminals (not just agents) in `*herdrel-agents*'.")
(defvar-local herdrel-agents--show-finished nil
  "When non-nil, include finished terminals in `*herdrel-agents*'.")
(defvar-local herdrel-agents--group-filter nil
  "Active logical group filter in `*herdrel-agents*', or nil.")
(defvar-local herdrel-agents--folded-sections nil
  "Hash table of explicit section fold choices in `*herdrel-agents*'.")
(defvar-local herdrel-agents--helper-folds nil
  "Hash table mapping parent address to explicit helper fold boolean.")
(defvar-local herdrel-agents--age-timer nil
  "Periodic 30-second timer refreshing relative durations in `*herdrel-agents*'.")
(defvar-local herdrel-agents--dirty nil
  "Non-nil when the overview needs a refresh on display.")

(defvar-local herdrel-agents--resize-timer nil
  "Pending check for a stable overview width during a graphical resize.")

(defvar-local herdrel-agents--last-pixel-frame nil
  "Frame used for pixel measurements, or nil for character layout.")

(defvar-local herdrel-agents--last-frame-width nil
  "Frame width at the last pixel layout, to distinguish drags from splits.")

(defvar-local herdrel-agents--last-width nil
  "Overview width at the last render.")

(defvar-local herdrel-agents--layout-window nil
  "Window whose width controls this overview until it stops showing it.")

(defvar-local herdrel-agents--formatter-errors nil
  "Formatter and error type pairs already reported in this overview.")

(defun herdrel-agents--canonical-status (record)
  "Return canonical status word for RECORD.
Returns \"finished\", \"blocked\", \"done\", \"working\", or \"idle\"."
  (if (equal (plist-get record :state) "finished")
      "finished"
    (pcase (herdrel-terminal-status-word record)
      ((or "blocked" "error") "blocked")
      ("done" "done")
      ("working" "working")
      (_ "idle"))))

(defun herdrel-agents--urgency (status)
  "Return numeric urgency rank for canonical STATUS."
  (pcase status
    ("blocked" 4)
    ("done" 3)
    ("working" 2)
    ("idle" 1)
    (_ 0)))

(defun herdrel-agents--agent-p (record &optional include-all include-finished)
  "Return non-nil if terminal RECORD belongs in `*herdrel-agents*'.
INCLUDE-ALL keeps non-agent terminals; INCLUDE-FINISHED keeps finished ones."
  (and (or (equal (plist-get record :state) "live")
           (and include-finished (equal (plist-get record :state) "finished")))
       (or include-all
           (not (null (plist-get record :status)))
           (let ((tpl (plist-get record :template)))
             (and (stringp tpl) (not (string-empty-p tpl)))))))

(defun herdrel-agents--track-changes (records now)
  "Record status transition timestamps for RECORDS at float time NOW."
  (let ((live (make-hash-table :test #'equal)))
    (dolist (rec records)
      (let* ((addr (plist-get rec :address))
             (st (herdrel-agents--canonical-status rec))
             (norm (if (equal st "done") "idle" st))
             (prev (gethash addr herdrel-agents--changed)))
        (puthash addr t live)
        (unless (and prev (equal (car prev) norm))
          (puthash addr (cons norm now) herdrel-agents--changed))))
    ;; Prune stale records older than 30 days.
    (let (stale)
      (maphash (lambda (addr entry)
                 (when (and (not (gethash addr live))
                            (> (- now (cdr entry)) (* 30 86400.0)))
                   (push addr stale)))
               herdrel-agents--changed)
      (dolist (a stale) (remhash a herdrel-agents--changed)))))

(defun herdrel-agents--status-duration (rec now)
  "Format time in REC's own status at NOW, in seconds since the epoch.
Fall back to the locally observed transition for older Core versions."
  (let* ((stamp (plist-get rec (if (equal (plist-get rec :state) "finished")
                                 :finished_ms :status_ms)))
         (since (if (and (numberp stamp) (> stamp 0))
                    (/ stamp 1000.0)
                  (cdr (gethash (plist-get rec :address) herdrel-agents--changed))))
         (mins (floor (max 0 (- now (or since now))) 60)))
    (cond
     ((< mins 1) "<1m")
     ((< mins 60) (format "%dm" mins))
     ((< mins (* 24 60)) (format "%dh" (/ mins 60)))
     (t (format "%dd" (/ mins (* 24 60)))))))

(defun herdrel-agents--build-helpers (parent families listed &optional lead)
  "Recursively build helper list `(REC STATUS PREFIX)' under PARENT.
FAMILIES maps parent address to child records; LISTED maps agent addresses
to canonical status; LEAD accumulates ancestor tree connector strings."
  (let* ((members (gethash parent families))
         (total (length members))
         (idx 0)
         (out nil))
    (dolist (child members)
      (setq idx (1+ idx))
      (let* ((last-p (= idx total))
             (caddr (plist-get child :address))
             (raw-st (or (gethash caddr listed)
                         (let ((s (herdrel-agents--canonical-status child)))
                           (if (equal s "done") "idle" s))))
             (branch (if last-p "└─ " "├─ "))
             (prefix (concat (apply #'concat lead) branch))
             (continuation (if last-p "" "│"))
             (indent (truncate-string-to-width
                      continuation (string-width branch) nil ?\s))
             (next-lead (append lead (list indent))))
        (push (list child raw-st prefix) out)
        (dolist (desc (herdrel-agents--build-helpers caddr families listed next-lead))
          (push desc out))))
    (nreverse out)))

(defun herdrel-agents--status-mark (status &optional compact record)
  "Return propertized right-side status mark for canonical STATUS.
Prefer the blocking kind reported by RECORD.  Otherwise COMPACT
shortens the generic `Needs you' mark."
  (pcase status
    ("blocked"
     (let ((report (plist-get record :status)))
       (propertize
        (pcase (cons (herdrel-terminal-field record 'raw-status)
                     (and (listp report) (plist-get report :kind)))
          (`("error" . ,_) " Err ")
          (`("blocked" . "permission") " Perm ")
          (`("blocked" . "question") " Ask ")
          (`("blocked" . "auth") " Auth ")
          (_ (if compact " ! " " Needs you ")))
        'face 'herdrel-agents-badge-blocked)))
    ("working"
     (propertize "◐" 'face 'herdrel-status-working))
    ("done"
     (propertize "●" 'face 'herdrel-status-done))
    ("finished"
     (propertize "×" 'face 'herdrel-status-idle))
    (_
     (propertize "○" 'face 'herdrel-status-idle))))

(defun herdrel-agents--max-urgency (items status-fn &optional initial)
  "Return highest-urgency status across ITEMS via STATUS-FN, starting from INITIAL."
  (seq-reduce (lambda (best item)
                (let ((st (funcall status-fn item)))
                  (if (> (herdrel-agents--urgency st) (herdrel-agents--urgency best))
                      st
                    best)))
              items
              initial))

(defun herdrel-agents--section-label (section-id)
  "Return human-readable section heading for priority SECTION-ID."
  (pcase section-id
    ("blocked" "Needs you")
    ("done" "Done")
    ("working" "Working")
    ("idle" "Idle")
    ("finished" "Finished")
    (_ section-id)))

(defun herdrel-agents--section-face (state)
  "Return face for section header with priority STATE."
  (pcase state
    ("blocked" 'herdrel-status-blocked)
    ("done" 'herdrel-status-done)
    ("working" 'herdrel-status-working)
    ((or "idle" "finished") 'herdrel-status-idle)
    (_ 'herdrel-agents-section)))

(cl-defstruct (herdrel-agents--column (:constructor herdrel-agents--column)
                                     (:conc-name herdrel-agents--col-))
  "One occurrence of a configured column, scoped to a single render."
  field index min max formatter fallback (measured 0) (width 1) (gap 0))

(defconst herdrel-agents--protected-fields
  '(address status-duration status badge)
  "Fields whose natural width is reserved before automatic text columns.")

(defconst herdrel-agents--trailing-fields
  (cons 'machine herdrel-agents--protected-fields)
  "Right-aligned suffix fields.  Machine names can shrink like other text.")

(defun herdrel-agents--parse-columns (&optional option)
  "Validate OPTION or `herdrel-agents-columns' and index each occurrence."
  (let ((option (or option 'herdrel-agents-columns))
        (index 0)
        columns)
    (dolist (spec (symbol-value option))
      (let* ((field (if (consp spec) (car spec) spec))
             (args (and (consp spec) (cdr spec)))
             (min (when (integerp (car-safe args)) (pop args)))
             (max (if (integerp (car-safe args)) (pop args) min))
             (fn (car-safe args)))
        (unless (and (or (memq field '(pin status-duration status))
                         (seq-some (lambda (choice)
                                     (eq field (car (last choice))))
                                   herdrel-terminal-field-choices))
                     (or (null min)
                         (and (herdrel-agents--positive-width-p min)
                              (<= min max)))
                     (or (null args)
                         (and (consp args)
                              (null (cdr args))
                              (functionp fn))))
          (user-error "Invalid %s entry: %S" option spec))
        (push (herdrel-agents--column :field field :index index :min min
                                      :max max :formatter fn)
              columns)
        (cl-incf index)))
    ;; The last two slots are for otherwise empty rows and helper badges.
    (nconc (nreverse columns)
           (list (herdrel-agents--column :field 'address :index index
                                         :fallback t)
                 (herdrel-agents--column :field 'badge :index (1+ index))))))

(defun herdrel-agents--format-cell (fn text)
  "Format plain TEXT with FN and use its original face as a fallback."
  (let ((value (when fn
                 (condition-case err
                     (funcall fn (substring-no-properties text))
                   (error
                    (let ((key (cons fn (car err))))
                      (unless (member key herdrel-agents--formatter-errors)
                        (push key herdrel-agents--formatter-errors)
                        (message "Herdrel column formatter failed: %s"
                                 (error-message-string err))))
                    nil)))))
    (when (stringp value)
      ;; A formatter may return a shared constant or style only part of it.
      (let ((face (get-text-property 0 'face text)))
        (setq text (copy-sequence value))
        (when face
          (add-face-text-property 0 (length text) face t text))))
    (replace-regexp-in-string "[[:cntrl:]]+" " " text)))

(defvar herdrel-agents--pixel-window nil
  "Graphical window used to measure a customized overview during rendering.")

(defun herdrel-agents--pixels (text)
  "Measure TEXT with the overview face on the layout frame."
  ;; Emacs 29 and 30 measure strings without buffer face remapping.
  (if (string-empty-p text) 0
    (let ((styled (copy-sequence text))
          (frame (window-frame herdrel-agents--pixel-window))
          (inhibit-modification-hooks t))
      (add-face-text-property 0 (length styled) 'herdrel-agents-default t styled)
      (if (eq frame (selected-frame))
          (string-pixel-width styled)
        (with-selected-frame frame
          (string-pixel-width styled))))))

(defun herdrel-agents--text-width (text)
  "Measure styled TEXT in frame columns, rounding up for alignment."
  (if-let* ((win herdrel-agents--pixel-window))
      (ceiling (herdrel-agents--pixels text) (frame-char-width (window-frame win)))
    (string-width text)))

(defun herdrel-agents--truncate (text width)
  "Fit TEXT into WIDTH frame columns, using an ellipsis when shortened."
  (cond
   ((<= width 0) "")
   ((<= (herdrel-agents--text-width text) width) text)
   ((< width (herdrel-agents--text-width "…")) ".")
   (herdrel-agents--pixel-window
    ;; Find the longest prefix that fits with an ellipsis.
    (let ((lo 0) (hi (length text)))
      (while (< (1+ lo) hi)
        (let ((mid (/ (+ lo hi) 2)))
          (if (<= (herdrel-agents--text-width
                   (concat (substring text 0 mid) "…")) width)
              (setq lo mid)
            (setq hi mid))))
      (concat (substring text 0 lo) "…")))
   (t (truncate-string-to-width text width nil nil "…"))))

(defun herdrel-agents--align-line (left right width status-x)
  "Fit LEFT before RIGHT at STATUS-X pixels or the edge of WIDTH columns."
  (if-let* ((win herdrel-agents--pixel-window))
      (let* ((unit (frame-char-width (window-frame win)))
             (mark (herdrel-agents--pixels right))
             (limit (- (* width unit) mark))
             (stop (and status-x (<= status-x limit) status-x))
             (target (if stop (list stop) `(- right 1 (,mark)))))
        (concat (herdrel-agents--truncate left (- (/ (or stop limit) unit) 2))
                (propertize " " 'display `(space :align-to ,target))
                right))
    (concat left
            (make-string (max 2 (- width (string-width left) (string-width right))) ?\s)
            right)))

(defun herdrel-agents--cells (columns rec status helpers now by-priority folded)
  "Collect and measure COLUMNS for REC, STATUS and HELPERS at NOW.
When BY-PRIORITY is non-nil, use compact marks.
Show a count for FOLDED helpers."
  (let* ((herdrel-column-record rec)
         (pinned (herdrel-terminal-pinned-p rec))
         (cells (make-vector (length columns) nil))
         populated)
    (dolist (col columns)
      (let* ((field (herdrel-agents--col-field col))
             (index (herdrel-agents--col-index col))
             (value
              (cond
               ((herdrel-agents--col-fallback col)
                (unless populated (plist-get rec :address)))
               ((eq field 'badge)
                (when helpers
                  (let ((top (herdrel-agents--max-urgency helpers #'cadr)))
                    (propertize (if folded (format "▸%d" (length helpers)) "▾")
                                'face (if (and folded top
                                               (not (equal top "idle")))
                                          (herdrel-agents--section-face top)
                                        'shadow)))))
               ((eq field 'pin)
                (when pinned (propertize "★" 'face 'herdrel-pinned)))
               ((eq field 'status-duration)
                (propertize (herdrel-agents--status-duration rec now)
                            'face 'shadow))
               ((eq field 'status)
                (herdrel-agents--status-mark status
                                             (and by-priority (not pinned)) rec))
               (t (when-let* ((text (herdrel-terminal-field rec field)))
                    (pcase field
                      ((or 'program 'agent)
                       (propertize text
                                   'face
                                   (if (member status '("idle" "finished"))
                                       'herdrel-status-idle
                                     'font-lock-function-name-face)))
                      ((or 'machine 'address 'title)
                       (propertize text 'face 'shadow))
                      ('cwd
                       (if (herdrel-address-machine (plist-get rec :address))
                           text
                         (abbreviate-file-name text)))
                      (_ text)))))))
        (when value
          (let ((text (herdrel-agents--format-cell
                       (herdrel-agents--col-formatter col) value)))
            (aset cells index text)
            (unless (string-empty-p text) (setq populated t))
            (setf (herdrel-agents--col-measured col)
                  (max (herdrel-agents--col-measured col)
                       (herdrel-agents--text-width text)))))))
    cells))

(defun herdrel-agents--column-name (field)
  "Return the overview header for FIELD."
  (pcase field
    ('pin "★")
    ('cwd "CWD")
    ('cwd-name "CWD Name")
    ('address "Addr")
    ('status-duration "Age")
    ('badge "▾")
    (_ (capitalize (symbol-name field)))))

(defun herdrel-agents--heading (field)
  "Return the styled column heading for FIELD."
  (propertize (herdrel-agents--column-name field)
              'face 'herdrel-agents-column-header))

(defun herdrel-agents--fit-columns (parsed width &optional compact)
  "Fit measured PARSED columns into WIDTH.
For COMPACT pickers, omit header widths and trailing alignment gaps."
  (let (columns minima growth divider)
    (dolist (col parsed)
      (let ((min (herdrel-agents--col-min col))
            (measured (herdrel-agents--col-measured col))
            (field (herdrel-agents--col-field col)))
        (when (or min (> measured 0))
          (let* ((natural (max measured
                               (if compact 0
                                 (herdrel-agents--text-width
                                  (herdrel-agents--heading field)))))
                 (base (or min
                           (and (memq field herdrel-agents--protected-fields)
                                natural)
                           1))
                 (target (if min
                             (min (herdrel-agents--col-max col) natural)
                           natural)))
            (push col columns)
            (when (> base 1) (push (cons (1- base) col) minima))
            (when (> target base) (push (cons (- target base) col) growth))))))
    ;; Start at one character each.  Meet minima before sharing spare
    ;; space, satisfying smaller requests first in both passes.
    (setq divider (if (and (equal herdrel-agents-column-separator " │ ")
                           (< width (* 8 (length columns))))
                      " │"
                    herdrel-agents-column-separator))
    (let* ((separators (* (herdrel-agents--text-width divider)
                          (1- (length columns))))
           (room (max 0 (- width separators (length columns)))))
      (dolist (batch (list minima growth))
        (let ((remaining (length batch)))
          (dolist (request (sort batch (lambda (a b) (< (car a) (car b)))))
            (let ((extra (min (car request) (/ room remaining))))
              (cl-incf (herdrel-agents--col-width (cdr request)) extra)
              (cl-decf room extra)
              (cl-decf remaining)))))
      ;; Put spare space before the metadata, outside any fixed or capped value.
      (let ((tail columns))
        (while (and tail (memq (herdrel-agents--col-field (car tail))
                               herdrel-agents--trailing-fields))
          (setq tail (cdr tail)))
        (when (and (not compact) tail (not (eq tail columns)))
          (setf (herdrel-agents--col-gap (car tail)) room))))
    (cons (nreverse columns) divider)))

(defun herdrel-agents--layout (parsed width)
  "Allocate shared columns from PARSED within WIDTH after measuring all rows."
  ;; Reserve the divider's leading space for native alignment padding
  ;; even when a full cell uses a fallback CJK font.
  ;; Vtable pads the final cell too.  Budget for the alignment space
  ;; below so that the row ends before the edge and its overlay preview
  ;; remains visible even when the last column is empty.
  (when (and herdrel-agents--pixel-window
             (string-prefix-p " " herdrel-agents-column-separator))
    (cl-decf width))
  (pcase-let ((`(,columns . ,divider) (herdrel-agents--fit-columns parsed width)))
    (list columns (propertize (string-remove-prefix " " divider) 'face 'shadow)
          (vconcat
           (cl-loop for col in columns
                    for prefix = (if (string-prefix-p " " divider) 1 0)
                    then (herdrel-agents--text-width divider)
                    collect (list (herdrel-agents--heading
                                   (herdrel-agents--col-field col))
                                  (+ prefix (herdrel-agents--col-width col)
                                     (herdrel-agents--col-gap col))
                                  nil :pad-right 0))))))

(defun herdrel-agents--status-x (layout)
  "Return the trailing status column's pixel position in LAYOUT, if any."
  (when (and layout herdrel-agents--pixel-window)
    (pcase-let ((`(,columns ,divider ,format) layout))
      ;; The parent printer aligns the divider, then prints the cell.
      (cl-loop with x = 0
               with unit = (frame-char-width (window-frame herdrel-agents--pixel-window))
               for (col . rest) on columns
               for descriptor across format
               when (and (> x 0) (eq (herdrel-agents--col-field col) 'status)
                         (cl-every (lambda (c)
                                     (memq (herdrel-agents--col-field c)
                                           herdrel-agents--trailing-fields))
                                   rest))
               return (+ (* x unit) (herdrel-agents--pixels divider))
               do (cl-incf x (cadr descriptor))))))

(defun herdrel-agents--fit-cell (col text)
  "Fit TEXT into COL, substituting a narrow star when necessary."
  (let ((width (herdrel-agents--col-width col)))
    (if (and (eq (herdrel-agents--col-field col) 'pin)
             (equal text "★") (> (herdrel-agents--text-width text) width))
        (propertize "*" 'face (get-text-property 0 'face text))
      (herdrel-agents--truncate text width))))

(defun herdrel-agents--entry (layout &optional cells)
  "Return a vector of labels for CELLS or the headings in LAYOUT."
  (pcase-let ((`(,columns ,divider ,format) layout))
    (vconcat
     (cl-loop for col in columns
              for descriptor across format
              for prefix = "" then divider
              for text = (if cells
                             (or (aref cells (herdrel-agents--col-index col)) "")
                           (car descriptor))
              ;; Fixed and capped values must not grow into the metadata gap.
              collect (concat prefix (herdrel-agents--fit-cell col text))))))

(defun herdrel-agents--print-entry (layout &optional address cells)
  "Print a terminal display row for ADDRESS and CELLS using LAYOUT."
  (let ((tabulated-list-format (nth 2 layout))
        (tabulated-list-padding 0)
        (start (point)))
    (tabulated-list-print-entry address (herdrel-agents--entry layout cells))
    (unless address
      (remove-list-of-text-properties
       start (point) '(tabulated-list-entry tabulated-list-id)))))

(defun herdrel-agents--insert-table (layout sections)
  "Insert the shared graphical table for SECTIONS according to LAYOUT.
Leave point before its first parent so headings and helpers can be
interleaved without including them in column measurements."
  (let* ((start (point))
         (frame (window-frame herdrel-agents--pixel-window))
         (rows (cl-loop for section in sections
                        append (cl-loop for row in (nth 2 section)
                                        collect (herdrel-agents--entry layout (car row)))))
         ;; An ordinary first row keeps the shared headings in the buffer
         ;; and leaves the header line available for the overview commands.
         (table (make-vtable :objects (cons (herdrel-agents--entry layout) rows)
                             :face 'herdrel-agents-default
                             :separator-width 0 :insert nil))
         (unit (frame-char-width frame)))
    (cl-loop for column in (vtable-columns table)
             for descriptor across (nth 2 layout)
             do (setf (vtable-column-width column)
                      (format "%dpx" (* unit (cadr descriptor)))))
    (if (eq frame (selected-frame))
        (vtable-insert table)
      (let ((buf (current-buffer)))
        (with-selected-frame frame
          (with-current-buffer buf
            (vtable-insert table)))))
    ;; Sorting or reverting a flat table would discard the group structure.
    (remove-list-of-text-properties start (point-max) '(keymap))
    (forward-line 1)))

(defun herdrel-switch--row (columns cells)
  "Align CELLS using shared COLUMNS without buffer-specific display properties."
  (string-trim-right
   (mapconcat
    (lambda (col)
      (let* ((value (or (aref cells (herdrel-agents--col-index col)) ""))
             (text (herdrel-agents--fit-cell
                    col (if (and (eq (herdrel-agents--col-field col) 'status)
                                 (not (herdrel-agents--col-formatter col)))
                            (string-trim value)
                          value))))
        (concat text (make-string (- (herdrel-agents--col-width col)
                                     (string-width text)) ?\s))))
    columns "  ")))

(defun herdrel-switch--candidate (rec row)
  "Keep REC searchable beyond the visible columns of ROW."
  (let* ((addr (plist-get rec :address))
         (report (plist-get rec :status))
         (fields (mapcar (lambda (field) (herdrel-terminal-field rec field))
                         '(program agent process name title group cwd status raw-status)))
         (terms (delq nil (cons (and (listp report) (plist-get report :kind)) fields))))
    ;; Keep address prefix completion and identity even for identical visible rows.
    (concat (propertize (concat addr " ") 'invisible t)
            row
            (propertize (concat " " (replace-regexp-in-string
                                     "[[:cntrl:]]+" " "
                                     (string-join (delete-dups terms) " ")))
                        'invisible t))))

(defun herdrel-switch--group-tree (members current)
  "Order MEMBERS by pin and recency with CURRENT last among siblings."
  (herdrel--terminal-tree
   (seq-sort-by (lambda (record)
                  (cond ((eq record current) 2)
                        ((herdrel-terminal-pinned-p record) 0)
                        (t 1)))
                #'< members)))

(defun herdrel-switch--recent (pairs)
  "Order PAIRS by frame recency and keep subtrees within their groups."
  (let ((by-buffer (make-hash-table :test #'eq))
        (groups (make-hash-table :test #'equal))
        unopened order)
    (dolist (record (mapcar #'car pairs))
      (if-let* ((buffer (herdrel--live-buffer (plist-get record :address))))
          (puthash buffer record by-buffer)
        (push record unopened)))
    ;; The first buffer encountered determines its group's position.
    (dolist (record (append (cl-loop for buf in (buffer-list (selected-frame))
                                     for rec = (gethash buf by-buffer)
                                     when rec collect rec)
                            (nreverse unopened)))
      (let ((group (herdrel--completion-group record)))
        (unless (gethash group groups)
          (push group order))
        (push record (gethash group groups))))
    (let ((current (gethash (current-buffer) by-buffer))
          trees deferred)
      ;; ORDER and each member list were accumulated in reverse.
      (dolist (group order)
        (let* ((members (nreverse (gethash group groups)))
               (tree (herdrel-switch--group-tree members current)))
          ;; Current sorts last among roots.  If it leads, it is the only
          ;; root, so offer the other groups before this entire subtree.
          (if (and current (eq current (caar tree)))
              (setq deferred tree)
            (push tree trees))))
      (apply #'append (append trees (list deferred))))))

(defun herdrel-switch--default (pairs)
  "Return a plain address from PAIRS, skipping the current terminal."
  (let ((first (plist-get (caar pairs) :address)))
    (if (and (cdr pairs) (eq (current-buffer) (herdrel--live-buffer first)))
        (plist-get (caadr pairs) :address)
      first)))

(defun herdrel-ui--read-switch (prompt pairs)
  "Read a terminal address with PROMPT from ordered terminal PAIRS."
  (unless pairs (user-error "No matching Herdr Core terminals"))
  (let* ((recent (eq herdrel-switch-sort 'recent))
         (pairs (if recent (herdrel-switch--recent pairs) pairs))
         (columns (herdrel-agents--parse-columns 'herdrel-switch-columns))
         (herdrel-agents--formatter-errors nil)
         (now (float-time))
         (rows (mapcar
                (lambda (pair)
                  (let ((rec (car pair)))
                    (herdrel-agents--cells columns rec (herdrel-agents--canonical-status rec)
                                           nil now t nil)))
                pairs))
         (width (max 1 (- (window-body-width (minibuffer-window)) 4)))
         (layout (let ((herdrel-agents-column-separator "  "))
                   (car (herdrel-agents--fit-columns columns width t))))
         (records (make-hash-table :test #'equal))
         (keys (cl-loop for (rec . _) in pairs for cells in rows
                        for key = (herdrel-switch--candidate
                                   rec (herdrel-switch--row layout cells))
                        do (puthash (plist-get rec :address) rec records)
                        (puthash key rec records)
                        collect key))
         (completion-styles (append completion-styles '(substring)))
         (default-address (herdrel-switch--default pairs))
         ;; Use the actual candidate, including its hidden searchable
         ;; address, so completion UIs can preselect and highlight it.
         (default (seq-find
                   (lambda (key)
                     (equal (plist-get (gethash key records) :address)
                            default-address))
                   keys))
         (choice (completing-read prompt (herdrel--terminal-table keys records)
                                  nil t nil t default)))
    (or (plist-get (gethash choice records) :address)
        (user-error "No terminal selected"))))

(defun herdrel-agents--format-helper-row (helper by-priority width status-x)
  "Render a nested HELPER `(REC STATUS PREFIX)' sub-row for WIDTH.
BY-PRIORITY controls compact marks.  STATUS-X is their pixel position."
  (pcase-let* ((`(,rec ,status ,tree) helper)
               (addr (plist-get rec :address))
               (label (or (herdrel-terminal-field rec 'name)
                          (herdrel-terminal-field rec 'program)))
               (prefix (concat "    " (propertize tree 'face 'shadow)))
               (mark (herdrel-agents--status-mark status by-priority rec))
               (text (if herdrel-agents--pixel-window label
                       (herdrel-agents--truncate
                        label (max 10 (- width (string-width prefix)
                                         (string-width mark) 2)))))
               (left (concat prefix
                             (propertize text
                                         'face (if (equal status "idle")
                                                   'herdrel-status-idle
                                                 nil)))))
    (propertize (herdrel-agents--align-line left mark width status-x)
                'herdrel-address addr
                'help-echo (format "Sub-agent %s (%s)" label addr))))

(defun herdrel-agents--sort-by-priority (items)
  "Sort ITEMS in place by urgency, then by most recent status change.
Stable sorting keeps Core order when both keys match."
  (sort items
        (lambda (x y)
          (let ((ux (herdrel-agents--urgency (cdr x)))
                (uy (herdrel-agents--urgency (cdr y))))
            (if (/= ux uy)
                (> ux uy)
              (let ((ax (plist-get (car x) :address))
                    (ay (plist-get (car y) :address)))
                (> (or (cdr (gethash ax herdrel-agents--changed)) 0.0)
                   (or (cdr (gethash ay herdrel-agents--changed)) 0.0))))))))

(defun herdrel-agents--priority-sections (items)
  "Group priority-sorted ITEMS into consecutive status sections."
  (let (sections)
    (dolist (item items)
      (let ((status (or (cdr item) "idle")))
        (unless (equal status (plist-get (car sections) :state))
          (push (list :id (concat "status-" status)
                      :label (herdrel-agents--section-label status)
                      :state status :members nil)
                sections))
        (push item (plist-get (car sections) :members))))
    (dolist (section sections)
      (setf (plist-get section :members)
            (nreverse (plist-get section :members))))
    (nreverse sections)))

(defun herdrel-agents--field-sections (items field)
  "Group ITEMS by FIELD (group or machine) in first-seen order."
  (let ((by-machine (eq field 'machine))
        (buckets (make-hash-table :test #'equal))
        order)
    (dolist (item items)
      (let ((name (herdrel-terminal-field (car item) field)))
        (unless (gethash name buckets) (push name order))
        (push item (gethash name buckets))))
    (mapcar (lambda (name)
              (list :id (if name
                            (format "%s-%s" field name)
                          (if by-machine "local" "ungrouped"))
                    :label (or name (if by-machine "Local" "Ungrouped"))
                    :target (or name (and by-machine 'local))
                    :members (nreverse (gethash name buckets))))
            (nreverse order))))

(cl-defun herdrel-agents--build-groups
    (all-records now &key (grouping 'priority) include-all
                 include-finished group-filter)
  "Compute ordered sections for `*herdrel-agents*' from ALL-RECORDS.
NOW is current float time for duration tracking.
GROUPING selects priority, group or machine.
INCLUDE-ALL keeps non-agent terminals.
INCLUDE-FINISHED keeps finished terminals and GROUP-FILTER restricts to a
logical group.  Returns `(:total N :needs N :groups GROUPS :helpers HT)'."
  (let* ((by-priority (eq grouping 'priority))
         (by-machine (eq grouping 'machine))
         (scoped (seq-filter
                  (lambda (r)
                    (and (or (equal (plist-get r :state) "live")
                             (and include-finished
                                  (equal (plist-get r :state) "finished")))
                         (or (null group-filter)
                             (equal (herdrel-terminal-group r) group-filter))))
                  all-records))
         (agents (seq-filter
                  (lambda (r)
                    (herdrel-agents--agent-p r include-all include-finished))
                  scoped))
         (listed (make-hash-table :test #'equal))
         (families (make-hash-table :test #'equal))
         (helpers-ht (make-hash-table :test #'equal))
         (nested (make-hash-table :test #'equal)))
    (herdrel-agents--track-changes agents now)
    (dolist (a agents)
      (puthash (plist-get a :address)
               (herdrel-agents--canonical-status a) listed))
    (dolist (k scoped)
      (when-let* ((p (herdrel-normalize-parent (plist-get k :parent))))
        ;; Keep remote children on their own machine in this view.
        (when (or (not by-machine)
                  (equal (herdrel-address-machine p)
                         (herdrel-terminal-field k 'machine)))
          (push k (gethash p families)))))
    (maphash (lambda (p kids) (puthash p (nreverse kids) families)) families)
    (dolist (a agents)
      (let* ((addr (plist-get a :address))
             (kids (herdrel-agents--build-helpers addr families listed)))
        (puthash addr kids helpers-ht)
        (dolist (h kids) (puthash (plist-get (car h) :address) t nested))))
    (let* ((top
            (mapcar
             (lambda (a)
               (let* ((addr (plist-get a :address))
                      (eff (herdrel-agents--max-urgency
                            (gethash addr helpers-ht)
                            (lambda (h)
                              (if (equal (cadr h) "done") "idle" (cadr h)))
                            (gethash addr listed))))
                 (cons a eff)))
             (seq-filter (lambda (a)
                           (or (herdrel-terminal-pinned-p a)
                               (not (gethash (plist-get a :address) nested))))
                         agents)))
           (ordered (if by-priority (herdrel-agents--sort-by-priority top) top))
           (needs (seq-count (lambda (a)
                               (equal (gethash (plist-get a :address) listed)
                                      "blocked"))
                             agents))
           pinned
           rest)
      (dolist (item ordered)
        (if (herdrel-terminal-pinned-p (car item))
            (push item pinned)
          (push item rest)))
      (setq rest (nreverse rest))
      (let ((groups (if by-priority
                        (herdrel-agents--priority-sections rest)
                      (herdrel-agents--field-sections rest grouping))))
        (when pinned
          (push (list :id "pinned" :label "Pinned" :state nil
                      :members (nreverse pinned))
                groups))
        (list :total (length agents) :needs needs
              :groups groups :helpers helpers-ht)))))

(defun herdrel-agents--find-prop (prop val)
  "Return first buffer position where text property PROP equals VAL, or nil."
  (let ((pos (point-min))
        (found nil))
    (while (and pos (not found) (< pos (point-max)))
      (if (equal (get-text-property pos prop) val)
          (setq found pos)
        (setq pos (next-single-property-change pos prop))))
    found))

(defun herdrel-agents--window (&optional candidate)
  "Keep one layout window, preferring CANDIDATE when replacing it."
  (unless (and (window-live-p herdrel-agents--layout-window)
               (eq (window-buffer herdrel-agents--layout-window)
                   (current-buffer)))
    (setq herdrel-agents--layout-window
          (or candidate (get-buffer-window (current-buffer) t))))
  herdrel-agents--layout-window)

(defun herdrel-agents--width ()
  "Return usable overview width, reserving one column at the edge."
  (if-let* ((win (herdrel-agents--window)))
      (max 1 (1- (window-body-width win)))
    80))

(defun herdrel-ui--key-hints ()
  "Return shortcuts for the current overview and active keymaps."
  (let* ((machines (derived-mode-p 'herdrel-machines-mode))
         (menu (if machines #'herdrel-ui--machines-menu #'herdrel-ui--agents-menu))
         (bindings (if machines
                       '((herdrel-machine-add "add" "a")
                         (herdrel-machine-connect "connect" "c")
                         (herdrel-machine-rm "forget" "x")
                         (herdrel-refresh-machines "refresh" "g" "gr"))
                     `((herdrel-duplicate "dup" "N")
                       (herdrel-rm "remove" "x")
                       (herdrel-ui--agents-toggle-sort "sort" "s")
                       (herdrel-ui--agents-toggle-all
                        ,(if herdrel-agents--show-all "agents" "all") "a")))))
    (string-join
     (cl-loop for (command label . keys) in
              (append `((,menu "menu" "?" "g?" "H")
                        (herdrel-ui--quit-window "quit" "q")
                        (herdrel-run "new" "n"))
                      bindings)
              for key = (seq-find (lambda (k) (eq (key-binding k) command)) keys)
              when key collect (concat key ":" label))
     "  ")))

(defun herdrel-ui--show-key-hints (buf)
  "Show the same shortcuts as the header of overview BUF."
  (with-current-buffer buf
    (message "herdrel: %s" (herdrel-ui--key-hints))))

(defun herdrel-agents--header-line (total needs by-priority)
  "Show TOTAL terminals.  Include NEEDS unless grouped BY-PRIORITY."
  (concat
   " "
   (propertize (if herdrel-agents--show-all "Terminals" "Agents") 'face 'bold)
   (when (> total 0)
     (propertize (format " %d" total) 'face 'shadow))
   (when (and (not by-priority) (> needs 0))
     (propertize (format "  ·  %d need%s you" needs (if (= needs 1) "s" ""))
                 'face 'herdrel-status-blocked))
   (propertize
    (format "   [%s%s%s%s]"
            (pcase herdrel-agents--sort
              ('machine "By Machine")
              ('group "By Group")
              (_ "Priority"))
            (if herdrel-agents--show-all " · all" "")
            (if herdrel-agents--show-finished " · +fin" "")
            (if herdrel-agents--group-filter
                (concat " · g:" herdrel-agents--group-filter)
              ""))
    'face 'shadow)))

(defun herdrel-agents--prepare-section (group helpers columns now by-priority)
  "Measure GROUP and its HELPERS in COLUMNS at NOW for BY-PRIORITY display."
  (let* ((open (not (gethash (plist-get group :id)
                             herdrel-agents--folded-sections
                             herdrel-agents-fold)))
         (rows
          (when open
            (mapcar
             (lambda (item)
               (let* ((rec (car item))
                      (addr (plist-get rec :address))
                      (kids (gethash addr helpers))
                      (forced (seq-some (lambda (h) (equal (nth 1 h) "blocked"))
                                        kids))
                      (folded (and (not forced)
                                   (gethash addr herdrel-agents--helper-folds
                                            herdrel-agents-fold)))
                      (cells (herdrel-agents--cells
                              columns rec (cdr item) kids now
                              by-priority folded)))
                 (list cells rec kids forced folded)))
             (plist-get group :members)))))
    (list group open rows)))

(defcustom herdrel-agents-show-messages t
  "Show one line of reported blocked and error messages in Agents and List."
  :type 'boolean
  :group 'herdrel)

(defun herdrel-agents--preview (rec width &optional tree)
  "Annotate the preceding row for REC within WIDTH, indented under TREE."
  (when-let* ((herdrel-agents-show-messages)
              ((equal (herdrel-agents--canonical-status rec) "blocked"))
              (report (plist-get rec :status))
              ((listp report))
              (msg (herdrel--nonempty (plist-get report :msg)))
              (line (herdrel--nonempty
                     (string-trim (replace-regexp-in-string "[[:cntrl:]]+" " " msg)))))
    ;; Keep one logical line per terminal.  Erasing the row removes its overlay.
    (let* ((indent (+ 4 (string-width (or tree ""))))
           (prefix (if (> width (+ indent 4)) (make-string indent ?\s) ""))
           (text (concat prefix line))
           (end (1- (point)))
           (ov (make-overlay (line-beginning-position 0) end)))
      (overlay-put ov 'evaporate t)
      (overlay-put ov 'herdrel-message msg)
      (overlay-put ov 'after-string
                   (propertize (concat "\n" (herdrel-agents--truncate text width))
                               'face '(shadow herdrel-agents-default))))))

(defun herdrel-agents-show-message ()
  "Display the full reported message for the current overview row."
  (interactive)
  (let ((msg (get-char-property (line-beginning-position) 'herdrel-message))
        (addr (herdrel-terminal-at-point)))
    (unless msg (user-error "No message preview on this row"))
    (with-help-window "*Herdrel Message*"
      (princ addr)
      (princ "\n\n")
      (princ msg))))

(defun herdrel-agents--insert-section (section layout width by-priority status-x)
  "Insert SECTION using LAYOUT and WIDTH, with marks at STATUS-X.
Use compact marks if BY-PRIORITY."
  (pcase-let* ((`(,group ,open ,rows) section)
               (members (plist-get group :members))
               (face (herdrel-agents--section-face (plist-get group :state)))
               (left (concat " " (propertize (if open "▾" "▸") 'face 'shadow)
                             " "
                             (propertize (plist-get group :label) 'face face)
                             (when (or by-priority (not open))
                               (propertize (format " (%d)" (length members))
                                           'face 'shadow))))
               (top (unless (or open by-priority)
                      (herdrel-agents--max-urgency members #'cdr)))
               (heading (if (and top (not (equal top "idle")))
                            (herdrel-agents--align-line
                             left (herdrel-agents--status-mark top t) width status-x)
                          left)))
    (insert (propertize heading
                        'herdrel-agents-section (plist-get group :id)
                        'herdrel-agents-target (plist-get group :target))
            "\n")
    (dolist (row rows)
      (pcase-let* ((`(,cells ,rec ,kids ,forced ,folded) row)
                   (addr (plist-get rec :address))
                   (start (point))
                   (fields (mapcar (lambda (key)
                                     (herdrel-terminal-field rec key))
                                   '(group name cwd address))))
        (if herdrel-agents--pixel-window
            (forward-line 1)
          (herdrel-agents--print-entry layout addr cells))
        (add-text-properties
         start (1- (point))
         (list 'herdrel-address addr
               'herdrel-agents-parent (when (and kids (not forced)) addr)
               'help-echo (string-join (delq nil fields) " · ")))
        (herdrel-agents--preview rec width)
        (unless folded
          (dolist (h kids)
            (insert (herdrel-agents--format-helper-row h by-priority width status-x)
                    "\n")
            (herdrel-agents--preview (car h) width (nth 2 h))))))))

(defun herdrel-agents--require-mode ()
  "Signal a user error outside an Agents or List buffer."
  (unless (derived-mode-p 'herdrel-agents-mode)
    (user-error "This command requires an Agents or List buffer")))

(defun herdrel-agents--pixel-frame (window)
  "Return the frame for a customized graphical overview in WINDOW."
  (when window
    (let ((frame (window-frame window)))
      (and (display-graphic-p frame)
           (face-differs-from-default-p 'herdrel-agents-default frame)
           frame))))

(defun herdrel-agents--cancel-resize ()
  "Discard a pending overview resize."
  (when herdrel-agents--resize-timer
    (cancel-timer herdrel-agents--resize-timer)
    (setq herdrel-agents--resize-timer nil)))

(defun herdrel-agents--render ()
  "Render `*herdrel-agents*' contents in place, preserving cursor target."
  (herdrel-agents--require-mode)
  (herdrel-agents--cancel-resize)
  (let* ((win (herdrel-agents--window))
         (frame (herdrel-agents--pixel-frame win))
         (bol (line-beginning-position))
         (prev-addr (herdrel-terminal-at-point))
         (prev-sec (get-text-property bol 'herdrel-agents-section))
         (prev-line (line-number-at-pos))
         (width (herdrel-agents--width))
         (columns (herdrel-agents--parse-columns))
         (by-priority (eq herdrel-agents--sort 'priority))
         (now (float-time))
         (all (herdrel-terminals :live (not herdrel-agents--show-finished)))
         (model (herdrel-agents--build-groups
                 all now :grouping herdrel-agents--sort
                 :include-all herdrel-agents--show-all
                 :include-finished herdrel-agents--show-finished
                 :group-filter herdrel-agents--group-filter))
         (groups (plist-get model :groups))
         (helpers (plist-get model :helpers))
         (inhibit-read-only t))
    (setq herdrel-agents--dirty nil
          herdrel-agents--last-width width
          herdrel-agents--last-pixel-frame frame
          herdrel-agents--last-frame-width (and frame (frame-width frame))
          header-line-format
          (list (herdrel-agents--header-line (plist-get model :total)
                                            (plist-get model :needs)
                                            by-priority)
                "   " '(:eval (herdrel-ui--key-hints))))
    (setq mode-name
          (format "Herdr[%s%s]"
                  (if (herdrel-connected-p)
                      (if by-priority "prio" (symbol-name herdrel-agents--sort))
                    "off")
                  (if herdrel-agents--group-filter
                      (concat " g:" herdrel-agents--group-filter)
                    "")))
    (erase-buffer)
    (if (null groups)
        (insert "\n  "
                (propertize
                 (cond
                  (herdrel-agents--group-filter
                   (format (concat "No matching terminals in group %s. "
                                   "Press `G' to clear filter.")
                           herdrel-agents--group-filter))
                  (herdrel-agents--show-all
                   "No matching Herdr Core terminals. Press `n' to run one.")
                  (t
                   (concat "Agents show up here once they report their status. "
                           "Press `a' to show all terminals.")))
                 'face 'shadow)
                "\n")
      ;; Measure all open sections before printing any of their rows.
      ;; Select the layout frame once for the whole pass so cross-frame
      ;; refreshes do not switch frames on every cell measurement.
      (let ((buf (current-buffer)))
        (cl-flet ((render-sections ()
                    (let* ((herdrel-agents--pixel-window (and frame win))
                           (sections
                            (mapcar (lambda (group)
                                      (herdrel-agents--prepare-section
                                       group helpers columns now by-priority))
                                    groups))
                           (layout (when (seq-some #'cadr sections)
                                     (herdrel-agents--layout columns width)))
                           (status-x (herdrel-agents--status-x layout)))
                      (when layout
                        (if herdrel-agents--pixel-window
                            (herdrel-agents--insert-table layout sections)
                          (herdrel-agents--print-entry layout))
                        (put-text-property (point-min) (point) 'herdrel-agents-column-header t))
                      (dolist (section sections)
                        (let ((start (point)))
                          (herdrel-agents--insert-section section layout width by-priority status-x)
                          (when (and herdrel-agents-section-spacing (not (eq section (car sections))))
                            ;; Anchor the gap to the heading so erasing it removes the overlay.
                            (let ((gap (make-overlay start (1+ start))))
                              (overlay-put gap 'evaporate t)
                              (overlay-put gap 'before-string "\n"))))))))
          (if (and frame (not (eq frame (selected-frame))))
              (with-selected-frame frame
                (with-current-buffer buf
                  (render-sections)))
            (render-sections)))))
    ;; Vtable has already styled its own rows, including relative heights.
    (let ((pos (point-min)))
      (while (< pos (point-max))
        (let ((end (next-single-property-change pos 'vtable nil (point-max))))
          (unless (get-text-property pos 'vtable)
            (add-face-text-property pos end 'herdrel-agents-default t))
          (setq pos end))))
    ;; Restore point to the same agent or section header when possible.
    (goto-char (point-min))
    (if-let* ((pos (or (and prev-addr
                            (herdrel-agents--find-prop
                             'herdrel-address prev-addr))
                       (and prev-sec
                            (herdrel-agents--find-prop
                             'herdrel-agents-section prev-sec)))))
        (progn
          (goto-char pos)
          (beginning-of-line))
      ;; Keep TAB usable on the first section when opening the overview.
      (forward-line (max 0 (1- prev-line)))
      (when (get-text-property (point) 'herdrel-agents-column-header)
        (forward-line 1)))))

(defun herdrel-agents--revert (&rest _)
  "Redraw the overview from the current Core state."
  (herdrel-agents--render))

(defun herdrel-ui--agents-refresh (&optional force)
  "Refresh the `*herdrel-agents*' buffer.
When called non-interactively without FORCE while `*herdrel-agents*' has no
visible window, marks it dirty and defers rendering until next display."
  (interactive '(t))
  (when-let* ((buf (get-buffer "*herdrel-agents*")))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (derived-mode-p 'herdrel-agents-mode)
          (if (or force (herdrel-agents--window))
              (herdrel-agents--render)
            (setq herdrel-agents--dirty t)))))))

(defun herdrel-agents--resize (buffer previous-width)
  "Redraw BUFFER once its width matches the sampled PREVIOUS-WIDTH."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq herdrel-agents--resize-timer nil)
      (when (herdrel-agents--window)
        (let ((width (herdrel-agents--width)))
          (if (= width previous-width)
              (herdrel-agents--render)
            (herdrel-agents--on-pre-redisplay nil)))))))

(defun herdrel-agents--on-pre-redisplay (window)
  "Refresh the overview when its layout WINDOW becomes visible or resizes."
  (when (and (derived-mode-p 'herdrel-agents-mode)
             (or (null window) (eq window (herdrel-agents--window window))))
    (let ((width (herdrel-agents--width))
          (frame (herdrel-agents--pixel-frame (herdrel-agents--window))))
      (cond
       ((or herdrel-agents--dirty (null herdrel-agents--last-width)
            (not (eq frame herdrel-agents--last-pixel-frame)))
        (herdrel-agents--render))
       ((/= width herdrel-agents--last-width)
        ;; Only defer pixel measurements during a frame resize.  Window
        ;; splits and the normal fixed-width layout reflow immediately.
        (if (and frame (/= (frame-width frame) herdrel-agents--last-frame-width))
            (unless herdrel-agents--resize-timer
              (setq herdrel-agents--resize-timer
                    (run-with-timer 0.1 nil #'herdrel-agents--resize
                                    (current-buffer) width)))
          (herdrel-agents--render)))))))

(defun herdrel-agents--cleanup ()
  "Cancel overview timers when leaving Agents mode or killing the buffer."
  (herdrel-agents--cancel-resize)
  (when herdrel-agents--age-timer
    (cancel-timer herdrel-agents--age-timer)
    (setq herdrel-agents--age-timer nil)))

(defun herdrel-ui--agents-toggle-fold ()
  "Toggle collapse state of the section or parent agent's helpers at point."
  (interactive nil herdrel-agents-mode)
  (herdrel-agents--require-mode)
  (let* ((pos (line-beginning-position))
         (sec (get-text-property pos 'herdrel-agents-section))
         (key (or sec (get-text-property pos 'herdrel-agents-parent)))
         (folds (if sec herdrel-agents--folded-sections herdrel-agents--helper-folds)))
    (when key
      (puthash key (not (gethash key folds herdrel-agents-fold)) folds)
      (herdrel-agents--render))))

(defun herdrel-ui--agents-open ()
  "Open/attach the terminal at point, or toggle fold when on a section header."
  (interactive nil herdrel-agents-mode)
  (herdrel-agents--require-mode)
  (cond
   ((get-text-property (line-beginning-position) 'herdrel-agents-section)
    (herdrel-ui--agents-toggle-fold))
   ((when-let* ((addr (herdrel-terminal-at-point)))
      (herdrel-ui--open-terminal addr)
      t))))

(defun herdrel-ui--agents-toggle-sort ()
  "Cycle the overview through priority, group and machine sections."
  (interactive nil herdrel-agents-mode)
  (herdrel-agents--require-mode)
  (setq herdrel-agents--sort
        (pcase herdrel-agents--sort
          ('priority 'group)
          ('group 'machine)
          (_ 'priority)))
  (herdrel-agents--render))

(defun herdrel-ui--agents-toggle-all ()
  "Toggle showing only agents vs all terminals in `*herdrel-agents*'."
  (interactive nil herdrel-agents-mode)
  (herdrel-agents--require-mode)
  (setq herdrel-agents--show-all (not herdrel-agents--show-all))
  (herdrel-agents--render))

(defun herdrel-ui--agents-toggle-finished ()
  "Toggle visibility of finished terminals in `*herdrel-agents*'."
  (interactive nil herdrel-agents-mode)
  (herdrel-agents--require-mode)
  (setq herdrel-agents--show-finished (not herdrel-agents--show-finished))
  (herdrel-agents--render))

(defun herdrel-ui--agents-filter-group (group)
  "Filter `*herdrel-agents*' by logical GROUP (empty clears filter)."
  (interactive
   (progn
     (herdrel-agents--require-mode)
     (list (herdrel-read-group "Filter group (empty for all): ")))
   herdrel-agents-mode)
  (herdrel-agents--require-mode)
  (setq herdrel-agents--group-filter (herdrel--nonempty group))
  (herdrel-agents--render))

;;; Overview display and launch arguments

(defun herdrel-ui--open-terminal (address &rest options)
  "Dismiss the overview popup and open ADDRESS with OPTIONS in its parent."
  (herdrel--dismiss-popup-frame)
  (apply #'herdrel-open-terminal address options))

(define-obsolete-variable-alias 'herdrel-list-mode-map 'herdrel-agents-mode-map
  "2026-12-14")

(defvar herdrel-agents-mode-map
  (herdrel-ui--bind-keys
   `(("RET"   . ,#'herdrel-ui--agents-open)
     ("TAB"   . ,#'herdrel-ui--agents-toggle-fold)
     ("<tab>" . ,#'herdrel-ui--agents-toggle-fold)
     ("o"     . ,#'herdrel-observe)
     ("M"     . ,#'herdrel-agents-show-message)
     ("s"     . ,#'herdrel-ui--agents-toggle-sort)
     ("a"     . ,#'herdrel-ui--agents-toggle-all)
     ("f"     . ,#'herdrel-ui--agents-toggle-finished)
     ("G"     . ,#'herdrel-ui--agents-filter-group)
     ("m"     . ,#'herdrel-set-group)
     ("n"     . ,#'herdrel-run)
     ("N"     . ,#'herdrel-duplicate)
     ("t"     . ,#'herdrel-run-template)
     ("p"     . ,#'herdrel-toggle-pin)
     ("u"     . ,#'herdrel-mark-unread-command)
     ("r"     . ,#'herdrel-rename)
     ("S"     . ,#'herdrel-send)
     ("d"     . ,#'herdrel-diff)
     ("F"     . ,#'herdrel-find-file)
     ("T"     . ,#'herdrel-chat-open)
     ("i"     . ,#'herdrel-interrupt)
     ("k"     . ,#'herdrel-kill)
     ("x"     . ,#'herdrel-rm)
     ("g"     . ,#'herdrel-ui--agents-refresh)
     ("q"     . ,#'herdrel-ui--quit-window)
     ("?"     . ,#'herdrel-ui--agents-menu)))
  "Keymap for `herdrel-agents-mode'.")

;;;###autoload
(define-derived-mode herdrel-agents-mode special-mode "Herdr"
  "Major mode displaying Herdr Core agents and terminals in a grouped view.
Supports priority, group and machine sections, foldable sub-agents, group and
finished-terminal filtering, and one column header shared by all sections.
Press `?' for a menu (`g?' in Evil).

\\{herdrel-agents-mode-map}"
  (setq-local truncate-lines t
              line-move-visual nil
              bidi-paragraph-direction 'left-to-right
              revert-buffer-function #'herdrel-agents--revert
              herdrel-agents--sort herdrel-agents-default-sort
              herdrel-agents--show-all herdrel-agents-include-non-agents
              herdrel-agents--show-finished nil
              herdrel-agents--group-filter nil
              herdrel-agents--folded-sections (make-hash-table :test #'equal)
              herdrel-agents--helper-folds (make-hash-table :test #'equal))
  (hl-line-mode 1)
  (setq-local herdrel-agents--dirty nil)
  (add-hook 'herdrel-ui-refresh-hook #'herdrel-ui--agents-refresh)
  (add-hook 'pre-redisplay-functions #'herdrel-agents--on-pre-redisplay nil t)
  (add-hook 'change-major-mode-hook #'herdrel-agents--cleanup nil t)
  (add-hook 'kill-buffer-hook #'herdrel-agents--cleanup nil t)
  (unless herdrel-agents--age-timer
    (setq herdrel-agents--age-timer (run-with-timer 30 30 #'herdrel-ui--agents-refresh))))

(cl-defun herdrel-ui--open-overview (&key (all nil all-p) finished group sort)
  "Open the unified `*herdrel-agents*' overview with optional view parameters.
ALL toggles showing non-agent terminals, FINISHED includes finished records,
GROUP filters by group, and SORT overrides `herdrel-agents-default-sort'."
  (herdrel-ensure-connected)
  (let ((buf (get-buffer-create "*herdrel-agents*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'herdrel-agents-mode)
        (herdrel-agents-mode))
      (when all-p
        (setq herdrel-agents--show-all (and all t)))
      (setq herdrel-agents--show-finished (and finished t)
            herdrel-agents--group-filter (herdrel--nonempty group))
      (when sort
        (setq herdrel-agents--sort sort))
      (setq herdrel-agents--dirty t))
    (let ((shown (herdrel-ui--display-buffer buf)))
      ;; Display can trigger redisplay itself.  Render only if still needed.
      (with-current-buffer buf
        (herdrel-agents--on-pre-redisplay nil))
      (when shown
        (herdrel-ui--show-key-hints buf)))))

;;;###autoload
(cl-defun herdrel-agents (&key (all herdrel-agents-include-non-agents) finished group sort)
  "Display the Herdr Core agent overview.
Defaults to showing agents (`ALL' from `herdrel-agents-include-non-agents').
Optional FINISHED, GROUP, and SORT customize the initial view."
  (interactive)
  (herdrel-ui--open-overview :all all :finished finished :group group :sort sort))

;;;###autoload
(cl-defun herdrel-list (&key (all t) finished group sort)
  "Display all Herdr Core terminals and agents in the unified grouped overview.
Opens the same view as `herdrel-agents' with `ALL' enabled by default so
plain shells and CLI sessions appear alongside agents.  Optional FINISHED,
GROUP, and SORT filter or sort the initial view."
  (interactive)
  (herdrel-ui--open-overview :all all :finished finished :group group :sort sort))

;;; `herdrel-machines-mode' (`tabulated-list-mode')

(defvar herdrel-machines-mode-map
  (herdrel-ui--bind-keys
   `(("a" . ,#'herdrel-machine-add) ("c" . ,#'herdrel-machine-connect)
     ("r" . ,#'herdrel-machine-rename) ("x" . ,#'herdrel-machine-rm)
     ("n" . ,#'herdrel-run) ("g" . ,#'herdrel-refresh-machines)
     ("q" . ,#'herdrel-ui--quit-window) ("?" . ,#'herdrel-ui--machines-menu)))
  "Keymap for `herdrel-machines-mode'.")

;;;###autoload
(define-derived-mode herdrel-machines-mode tabulated-list-mode "Herdr-Machines"
  "Major mode listing remote Herdr Core machines.
Press `?' for a menu (`g?' in Evil).

\\{herdrel-machines-mode-map}"
  (setq tabulated-list-format
        [("Name" 14 t) ("State" 12 t) ("Target" 24 t)
         ("Host" 16 t) ("Version" 10 t) ("Why" 0 nil)]
        tabulated-list-padding 1
        tabulated-list-use-header-line nil
        header-line-format '(" Machines  " (:eval (herdrel-ui--key-hints)))
        tabulated-list-entries #'herdrel-machines--entries)
  (tabulated-list-init-header))

(defun herdrel-machines--entries ()
  "Build `tabulated-list-entries' from `herdrel--machines'."
  (mapcar (lambda (m)
            (let ((name (or (plist-get m :name) "")))
              (list name (vconcat (mapcar (lambda (k) (or (plist-get m k) ""))
                                          '(:name :state :target :host :version :why))))))
          herdrel--machines))

(defvar-local herdrel-machines--rendered nil
  "Machine snapshot last displayed in this buffer.")

(defun herdrel-ui--redraw-machines ()
  "Redraw the Machines view when its cached snapshot changes."
  (when-let* ((buf (get-buffer "*herdrel-machines*")))
    (with-current-buffer buf
      (when (and (derived-mode-p 'herdrel-machines-mode)
                 (not (eq herdrel-machines--rendered herdrel--machines)))
        (tabulated-list-revert t)
        ;; Skip the in-buffer column header when no row was restored.
        (when (and herdrel--machines (bobp)) (forward-line 1))
        (setq herdrel-machines--rendered herdrel--machines)))))

(add-hook 'herdrel-ui-refresh-hook #'herdrel-ui--redraw-machines)

;;;###autoload
(defun herdrel-machines ()
  "Display remote machines using `herdrel-ui-popup-child-frame'."
  (interactive)
  (herdrel-ensure-connected)
  (let ((buf (get-buffer-create "*herdrel-machines*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'herdrel-machines-mode)
        (herdrel-machines-mode))
      (herdrel-refresh-machines))
    (when (herdrel-ui--display-buffer buf)
      (herdrel-ui--show-key-hints buf))))

;;; Composable prefix keymap (user opts in; zero global bindings claimed)

(autoload 'herdrel-doctor "herdrel-doctor" nil t)

(defconst herdrel--navigation-bindings
  `(("n" . ,#'herdrel-next)
    ("p" . ,#'herdrel-prev)
    ("a" . ,#'herdrel-next-attention))
  "Navigation keys shared by the prefix and repeat maps.")

(defvar herdrel-navigation-repeat-map
  (herdrel-ui--bind-keys
   `(,@herdrel--navigation-bindings ("RET" . ,#'ignore)))
  "Keys active while repeating terminal navigation.")

;;;###autoload
(define-minor-mode herdrel-navigation-repeat-mode
  "Allow terminal navigation to repeat with Emacs `repeat-mode'.
After switching with n, p or a, press those keys to keep navigating.
Press RET to stop repeating without sending a newline to the terminal.
This option leaves the global `repeat-mode' setting unchanged."
  :global t
  :group 'herdrel
  (dolist (binding herdrel--navigation-bindings)
    (let* ((command (cdr binding))
           (map (get command 'repeat-map)))
      (cond
       ((and herdrel-navigation-repeat-mode (not map))
        (put command 'repeat-map 'herdrel-navigation-repeat-map))
       ((and (not herdrel-navigation-repeat-mode)
             (eq map 'herdrel-navigation-repeat-map))
        (put command 'repeat-map nil))))))

(defvar herdrel-command-map
  (herdrel-ui--bind-keys
   `(("A" . ,#'herdrel-agents) ("l" . ,#'herdrel-list) ("s" . ,#'herdrel-switch)
     ,@herdrel--navigation-bindings
     ("r" . ,#'herdrel-run) ("t" . ,#'herdrel-run-template) ("o" . ,#'herdrel-observe)
     ("S" . ,#'herdrel-send) ("w" . ,#'herdrel-send-region) ("e" . ,#'herdrel-send-context) ("C" . ,#'herdrel-compose)
     ("U" . ,#'herdrel-put-file) ("j" . ,#'herdrel-project-switch)
     ("J" . ,#'herdrel-project-run) ("L" . ,#'herdrel-project-list)
     ("K" . ,#'herdrel-project-run-agent)
     ("i" . ,#'herdrel-interrupt) ("k" . ,#'herdrel-kill) ("x" . ,#'herdrel-rm)
     ("R" . ,#'herdrel-rename) ("P" . ,#'herdrel-toggle-pin)
     ("N" . ,#'herdrel-agent-new) ("O" . ,#'herdrel-agent-resume)
     ("u" . ,#'herdrel-mark-unread-command) ("g" . ,#'herdrel-set-group)
     ("G" . ,#'herdrel-restore-group) ("m" . ,#'herdrel-machines)
     ("d" . ,#'herdrel-diff) ("f" . ,#'herdrel-find-file)
     ("D" . ,#'herdrel-doctor)
     ("T" . ,#'herdrel-chat-open)
     ("c" . ,#'herdrel-connect) ("q" . ,#'herdrel-disconnect) ("?" . ,#'herdrel-menu)))
  "Composable keymap for `herdrel' commands (not bound globally by default).
Bind it to your preferred prefix, e.g.:
  (keymap-global-set \"C-c h\" herdrel-command-map)")

;;; Built-in `transient' interactive keybinding menus (zero external deps)

;;;###autoload (autoload 'herdrel-agents-menu "herdrel-ui" nil t)
(transient-define-prefix herdrel-ui--agents-menu ()
  "Interactive keybinding menu for `herdrel-agents-mode'."
  [["View & Filter"
    ("RET" "Open / toggle section" herdrel-ui--agents-open)
    ("TAB" "Toggle fold (section/helpers)" herdrel-ui--agents-toggle-fold)
    ("o"   "Observe (read-only)" herdrel-observe)
    ("M"   "Full message" herdrel-agents-show-message)
    ("s"   "Cycle Priority / Group / Machine" herdrel-ui--agents-toggle-sort)
    ("a"   "Toggle Agents-only / All" herdrel-ui--agents-toggle-all)
    ("f"   "Toggle finished" herdrel-ui--agents-toggle-finished)
    ("G"   "Filter by group" herdrel-ui--agents-filter-group)]
   ["Actions"
    ("p" "Toggle pin" herdrel-toggle-pin)
    ("u" "Mark unread" herdrel-mark-unread-command)
    ("r" "Rename" herdrel-rename)
    ("m" "Set group" herdrel-set-group)
    ("S" "Send text" herdrel-send)
    ("d" "Git diff" herdrel-diff)
    ("F" "Find file" herdrel-find-file)
    ("T" "Open chat" herdrel-chat-open)]
   ["Lifecycle"
    ("n" "New terminal" herdrel-run)
    ("A" "New agent" herdrel-agent-new)
    ("O" "Resume agent" herdrel-agent-resume)
    ("N" "Duplicate terminal" herdrel-duplicate)
    ("t" "New from template" herdrel-run-template)
    ("i" "Interrupt" herdrel-interrupt)
    ("k" "Kill terminal" herdrel-kill)
    ("x" "Remove terminal" herdrel-rm)
    ("g" "Refresh" herdrel-ui--agents-refresh)
    ("q" "Quit window" herdrel-ui--quit-window)]])

;;;###autoload (autoload 'herdrel-machines-menu "herdrel-ui" nil t)
(transient-define-prefix herdrel-ui--machines-menu ()
  "Interactive keybinding menu for `herdrel-machines-mode'."
  [["Remote Machines"
    ("a" "Add machine (C-u for options)" herdrel-machine-add)
    ("c" "Connect / reconnect" herdrel-machine-connect)
    ("r" "Rename machine" herdrel-machine-rename)
    ("x" "Forget machine" herdrel-machine-rm)
    ("n" "Run terminal on machine" herdrel-run)
    ("g" "Refresh" herdrel-refresh-machines)
    ("q" "Quit window" herdrel-ui--quit-window)]])

;;;###autoload (autoload 'herdrel-menu "herdrel-ui" nil t)
(transient-define-prefix herdrel-menu ()
  "Top-level interactive command menu for `herdrel'."
  [["Navigate"
    ("A" "Agents overview" herdrel-agents)
    ("l" "List all terminals" herdrel-list)
    ("s" "Switch terminal" herdrel-switch)
    ("a" "Next needing attention" herdrel-next-attention)
    ("j" "Project switch" herdrel-project-switch)
    ("J" "Project new terminal" herdrel-project-run)
    ("K" "Project new agent" herdrel-project-run-agent)
    ("L" "Project list" herdrel-project-list)
    ("n" "Next terminal" herdrel-next)
    ("p" "Previous terminal" herdrel-prev)]
   ["Run & Collaborate"
    ("r" "New terminal" herdrel-run)
    ("N" "New agent" herdrel-agent-new)
    ("O" "Resume agent" herdrel-agent-resume)
    ("t" "New from template" herdrel-run-template)
    ("o" "Observe (read-only)" herdrel-observe)
    ("C" "Compose prompt buffer" herdrel-compose)
    ("e" "Send context" herdrel-send-context)
    ("w" "Send region" herdrel-send-region)
    ("S" "Send text" herdrel-send)
    ("U" "Upload file (put)" herdrel-put-file)
    ("d" "Git diff" herdrel-diff)
    ("f" "Find file" herdrel-find-file)
    ("T" "Open chat" herdrel-chat-open)]
   ["Manage"
    ("P" "Toggle pin" herdrel-toggle-pin)
    ("u" "Mark unread" herdrel-mark-unread-command)
    ("R" "Rename" herdrel-rename)
    ("g" "Assign group" herdrel-set-group)
    ("G" "Restore group" herdrel-restore-group)
    ("i" "Interrupt" herdrel-interrupt)
    ("k" "Kill terminal" herdrel-kill)]
   ["Core & Machines"
    ("m" "Remote machines" herdrel-machines)
    ("D" "Doctor" herdrel-doctor)
    ("c" "Connect" herdrel-connect)
    ("q" "Disconnect" herdrel-disconnect)]])

;;; Optional Evil bindings for independently loaded overviews

(defcustom herdrel-evil-setup t
  "When non-nil, configure Evil keybindings when `evil' is loaded."
  :type 'boolean
  :group 'herdrel)

(declare-function evil-define-key* "evil" (state keymap key def &rest bindings))

(defun herdrel--setup-evil ()
  "Configure Evil bindings for Agents, List and Machines."
  (when herdrel-evil-setup
    (dolist (spec
             `((,herdrel-agents-mode-map
                ("RET" . ,#'herdrel-ui--agents-open)
                ("TAB" . ,#'herdrel-ui--agents-toggle-fold)
                ("<tab>" . ,#'herdrel-ui--agents-toggle-fold)
                ("o" . ,#'herdrel-observe)
                ("M" . ,#'herdrel-agents-show-message)
                ("s" . ,#'herdrel-ui--agents-toggle-sort)
                ("a" . ,#'herdrel-ui--agents-toggle-all)
                ("f" . ,#'herdrel-ui--agents-toggle-finished)
                ("gG" . ,#'herdrel-ui--agents-filter-group)
                ("m" . ,#'herdrel-set-group)
                ("n" . ,#'herdrel-run)
                ("N" . ,#'herdrel-duplicate)
                ("t" . ,#'herdrel-run-template)
                ("p" . ,#'herdrel-toggle-pin)
                ("u" . ,#'herdrel-mark-unread-command)
                ("r" . ,#'herdrel-rename)
                ("S" . ,#'herdrel-send)
                ("d" . ,#'herdrel-diff)
                ("F" . ,#'herdrel-find-file)
                ("I" . ,#'herdrel-interrupt)
                ("D" . ,#'herdrel-kill)
                ("x" . ,#'herdrel-rm)
                ("gr" . ,#'herdrel-ui--agents-refresh)
                ("g?" . ,#'herdrel-ui--agents-menu)
                ("H" . ,#'herdrel-ui--agents-menu)
                ("q" . ,#'herdrel-ui--quit-window))
               (,herdrel-machines-mode-map
                ("a" . ,#'herdrel-machine-add)
                ("c" . ,#'herdrel-machine-connect)
                ("r" . ,#'herdrel-machine-rename)
                ("x" . ,#'herdrel-machine-rm)
                ("n" . ,#'herdrel-run)
                ("N" . ,#'herdrel-run) ; Previous Machines binding.
                ("gr" . ,#'herdrel-refresh-machines)
                ("g?" . ,#'herdrel-ui--machines-menu)
                ("H" . ,#'herdrel-ui--machines-menu)
                ("q" . ,#'herdrel-ui--quit-window))))
      (let ((map (car spec)))
        (dolist (pair (cdr spec))
          (evil-define-key* '(normal motion) map (kbd (car pair)) (cdr pair)))))))

(with-eval-after-load 'evil
  (herdrel--setup-evil))

;;; Obsolete names retained for existing configurations

(define-obsolete-function-alias 'herdrel-list-mode #'herdrel-agents-mode "2026-12-14")
(define-obsolete-function-alias 'herdrel-ui-ordered-terminals
  #'herdrel--ordered-terminals "2026-12-14")
(define-obsolete-function-alias 'herdrel-ui--completion-table
  #'herdrel--completion-table "2026-12-14")

;; These old commands accepted different arguments from the shared commands.
(defun herdrel-agents-run (&optional prompt-all)
  "Invoke `herdrel-run' interactively, asking for machine and group if PROMPT-ALL."
  (declare (obsolete herdrel-run "2026-12-14") (completion ignore))
  (interactive "P")
  (let ((current-prefix-arg prompt-all))
    (call-interactively #'herdrel-run)))

(defun herdrel-machines-run-on ()
  "Start a terminal on the machine at point, if any."
  (declare (obsolete herdrel-run "2026-12-14") (completion ignore))
  (interactive)
  (when (and (derived-mode-p 'herdrel-machines-mode) (herdrel-machine-at-point))
    (apply #'herdrel-run (herdrel-read-run-args :prompt-all nil))))

(defun herdrel-agents-observe ()
  "Observe the terminal at point, if any."
  (declare (obsolete herdrel-observe "2026-12-14") (completion ignore))
  (interactive)
  (when-let* ((address (herdrel-terminal-at-point)))
    (herdrel--dismiss-popup-frame)
    (herdrel-observe address)))

(define-obsolete-function-alias 'herdrel-machines-refresh #'herdrel-refresh-machines
  "2026-12-14")
(put 'herdrel-machines-refresh 'completion-predicate #'ignore)

;; Hide both names of view actions from completion where supported.
(dolist (entry
         '((herdrel-list-refresh . herdrel-ui--agents-refresh)
           (herdrel-list-menu . herdrel-ui--agents-menu)
           (herdrel-ui-quit-window . herdrel-ui--quit-window)
           (herdrel-agents-refresh . herdrel-ui--agents-refresh)
           (herdrel-agents-toggle-fold . herdrel-ui--agents-toggle-fold)
           (herdrel-agents-open . herdrel-ui--agents-open)
           (herdrel-agents-toggle-sort . herdrel-ui--agents-toggle-sort)
           (herdrel-agents-toggle-all . herdrel-ui--agents-toggle-all)
           (herdrel-agents-toggle-finished . herdrel-ui--agents-toggle-finished)
           (herdrel-agents-filter-group . herdrel-ui--agents-filter-group)
           (herdrel-agents-menu . herdrel-ui--agents-menu)
           (herdrel-machines-menu . herdrel-ui--machines-menu)))
  (define-obsolete-function-alias (car entry) (cdr entry) "2026-12-14")
  (put (car entry) 'completion-predicate #'ignore)
  (put (cdr entry) 'completion-predicate #'ignore))

(provide 'herdrel-ui)
;;; herdrel-ui.el ends here
