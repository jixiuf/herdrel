;;; herdrel-fx.el --- fx session parsing for Herdrel -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Pure parsing helpers for the fx coding agent's JSON CLI output and its
;; session log.  Nothing here talks to Core or touches buffers; the chat
;; view in `herdrel-chat.el' feeds fx's answers into these functions.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function herdrel-terminal-field "herdrel-state" (record field))

(defun herdrel-fx--parse-json (text)
  "Parse JSON TEXT with plist objects and list arrays, or return nil."
  (when (and (stringp text) (not (string-blank-p text)))
    (ignore-errors
      (json-parse-string (string-trim text)
                         :object-type 'plist
                         :array-type 'list
                         :null-object nil
                         :false-object :json-false))))

(defun herdrel-fx--first-object (out)
  "Return the JSON object printed in OUT, or nil.
Accepts the whole output as one object, or the first line that starts
with a brace after a login shell greeting."
  (when (stringp out)
    (let ((text (string-trim out)))
      (unless (string-empty-p text)
        (let ((obj (herdrel-fx--parse-json text)))
          (if (consp obj)
              obj
            (let ((start (string-search "{" text)))
              (when start
                (let ((parsed (herdrel-fx--parse-json (substring text start))))
                  (and (consp parsed) parsed))))))))))

(defun herdrel-fx--str (obj key)
  "Return string field KEY of plist OBJ, or nil."
  (let ((value (and (listp obj) (plist-get obj key))))
    (and (stringp value) value)))

(defun herdrel-fx--int (obj key)
  "Return integer field KEY of plist OBJ, or nil."
  (let ((value (and (listp obj) (plist-get obj key))))
    (cond
     ((integerp value) value)
     ((and (floatp value) (= value (truncate value))) (truncate value))
     ((and (stringp value) (string-match-p "\\`[0-9]+\\'" value))
      (string-to-number value))
     (t nil))))

(defun herdrel-fx--one-line (text)
  "Return the first nonempty line of TEXT, trimmed."
  (when (and (stringp text) (not (string-blank-p text)))
    (let* ((line (car (split-string (string-trim text) "\n")))
           (clean (string-trim (or line ""))))
      (unless (string-empty-p clean)
        clean))))

(defun herdrel-fx-parse-blocked-message (message)
  "Parse fx blocked MESSAGE into place, prompt and options.
Return a plist (:place (CURRENT COUNT) :prompt STRING :options LIST
:multi BOOL).  Each option is a plist (:number N :label TEXT
:freeform BOOL)."
  (let ((text (if (stringp message)
                  (replace-regexp-in-string "[\r\n]+" " "
                                            (string-trim message) t t)
                ""))
        (place nil))
    (when (string-match "\\`Q\\([0-9]+\\) of \\([0-9]+\\): \\(.*\\)\\'"
                        text)
      (setq place (list (string-to-number (match-string 1 text))
                        (string-to-number (match-string 2 text)))
            text (match-string 3 text)))
    (let ((first (string-match "\\[[0-9]+\\] " text)))
      (if (not first)
          (list :place place :prompt (string-trim text)
                :options nil :multi nil)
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
          (setq options (nreverse options))
          (list :place place
                :prompt prompt
                :options options
                :multi (and (cl-some (lambda (option)
                                       (plist-get option :freeform))
                                     options)
                            t)))))))

(defun herdrel-fx--normalize-dir (path)
  "Return PATH without a trailing slash, or nil when not a string."
  (when (and (stringp path) (not (string-empty-p path)))
    (directory-file-name path)))

(defun herdrel-fx--unescape-json-prefix (text)
  "Decode the JSON string content prefix TEXT without surrounding quotes."
  (let ((i 0)
        (n (length text))
        (out nil))
    (while (< i n)
      (let ((ch (aref text i)))
        (if (not (eq ch ?\\))
            (progn
              (push (char-to-string ch) out)
              (setq i (1+ i)))
          (if (>= (1+ i) n)
              (setq i n)
            (let ((esc (aref text (1+ i))))
              (cond
               ((eq esc ?n) (push "\n" out) (setq i (+ i 2)))
               ((eq esc ?r) (push "\r" out) (setq i (+ i 2)))
               ((eq esc ?t) (push "\t" out) (setq i (+ i 2)))
               ((eq esc ?b) (push "\b" out) (setq i (+ i 2)))
               ((eq esc ?f) (push "\f" out) (setq i (+ i 2)))
               ((eq esc ?u)
                (if (and (<= (+ i 6) n)
                         (string-match-p "\\`[0-9A-Fa-f]\\{4\\}\\'"
                                         (substring text (+ i 2) (+ i 6))))
                    (let ((code (string-to-number
                                 (substring text (+ i 2) (+ i 6)) 16)))
                      (when (and (>= code #xD800) (<= code #xDBFF)
                                 (<= (+ i 12) n)
                                 (string-prefix-p "\\u" (substring text (+ i 6) (+ i 8))))
                        (let ((low (string-to-number
                                    (substring text (+ i 8) (+ i 12)) 16)))
                          (when (and (>= low #xDC00) (<= low #xDFFF))
                            (setq code (+ #x10000
                                          (ash (- code #xD800) 10)
                                          (- low #xDC00))
                                  i (+ i 6)))))
                      (push (string code) out)
                      (setq i (+ i 6)))
                  (setq i n)))
               ((memq esc '(?\" ?\\ ?/))
                (push (char-to-string esc) out)
                (setq i (+ i 2)))
               (t
                (push (char-to-string esc) out)
                (setq i (+ i 2)))))))))
    (apply #'concat (nreverse out))))

(defun herdrel-fx--tool-output-from-object (obj)
  "Return display text from shell-style tool result object OBJ, or nil."
  (when (and (listp obj)
             (or (plist-member obj :output_delta)
                 (plist-member obj :stdout)
                 (plist-member obj :stderr)))
    (let* ((delta (or (herdrel-fx--str obj :output_delta) ""))
           (stdout (or (herdrel-fx--str obj :stdout) ""))
           (stderr (or (herdrel-fx--str obj :stderr) ""))
           (body (if (not (string-empty-p delta))
                     delta
                   (concat stdout
                           (if (and (not (string-empty-p stdout))
                                    (not (string-empty-p stderr))
                                    (not (string-suffix-p "\n" stdout)))
                               "\n"
                             "")
                           stderr)))
           (exit-code (plist-get obj :exit_code))
           (prefix (if (and (integerp exit-code)
                            (not (eql exit-code 0)))
                       (format "exit %d\n" exit-code)
                     ""))
           (marker (if (plist-get obj :output_truncated)
                       "\n... [output truncated]"
                     "")))
      (concat prefix body
              (unless (or (string-empty-p body) (string-suffix-p "\n" body))
                "\n")
              marker))))

(defun herdrel-fx--tool-output-text (raw)
  "Return readable output text from RAW fx tool result output or preview."
  (when (and (stringp raw) (not (string-empty-p raw)))
    (let ((obj (condition-case nil
                   (herdrel-fx--parse-json raw)
                 (error nil))))
      (cond
       ((herdrel-fx--tool-output-from-object obj))
       ((and (listp obj)
             (or (plist-member obj :exit_code)
                 (plist-member obj :state)))
        (herdrel-fx--tool-output-from-object
         (list :output_delta "" :exit_code (plist-get obj :exit_code))))
       ((string-match "\"output_delta\"[ \t\r\n]*:[ \t\r\n]*\"" raw)
        (let ((decoded (herdrel-fx--unescape-json-prefix
                        (substring raw (match-end 0)))))
          (if (string-match-p "\"output_truncated\"[ \t\r\n]*:[ \t\r\n]*true"
                              raw)
              (concat decoded
                      (unless (or (string-empty-p decoded)
                                  (string-suffix-p "\n" decoded))
                        "\n")
                      "... [output truncated]")
            decoded)))
       (t raw)))))

(defun herdrel-fx-tool-command (arguments)
  "Return the full command string from tool ARGUMENTS JSON, or nil."
  (let ((obj (and (stringp arguments) (herdrel-fx--first-object arguments))))
    (when (listp obj)
      (cl-some (lambda (key)
                 (let ((value (plist-get obj (intern (concat ":" key)))))
                   (and (stringp value)
                        (not (string-empty-p (string-trim value)))
                        (string-trim-right value "\n"))))
               '("command" "cmd")))))

(defun herdrel-fx-tool-command-language (command)
  "Return the Org Babel language for shell COMMAND, defaulting to \"sh\"."
  (let* ((line (car (split-string (or command "") "\n")))
         (words (split-string (string-trim line) "[ \t]+"))
         (word (cl-find-if
                (lambda (token)
                  (not (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*=" token)))
                words))
         (prog (and word (downcase (file-name-nondirectory word)))))
    (cond
     ((null prog) "sh")
     ((string-match-p "\\`python\\(?:[0-9.]+\\)?\\'" prog) "python")
     ((member prog '("node" "nodejs" "deno" "bun")) "js")
     ((string-match-p "\\`ruby[0-9.]*\\'" prog) "ruby")
     ((string-match-p "\\`perl[0-9.]*\\'" prog) "perl")
     ((string-match-p "\\`php[0-9.]*\\'" prog) "php")
     ((string-match-p "\\`lua[0-9.]*\\'" prog) "lua")
     ((equal prog "rscript") "R")
     ((equal prog "fish") "fish")
     ((member prog '("sh" "bash" "zsh" "dash" "ksh")) "sh")
     (t "sh"))))

(defun herdrel-fx-tool-summary (arguments name)
  "Return the one-line summary for tool call ARGUMENTS and NAME.
Parse ARGUMENTS as a JSON object and prefer command, path, query,
url, pattern and cmd; fall back to NAME."
  (let ((obj (and (stringp arguments) (herdrel-fx--first-object arguments)))
        found)
    (when (listp obj)
      (dolist (key '("command" "path" "query" "url" "pattern" "cmd"))
        (unless found
          (let ((value (plist-get obj (intern (concat ":" key)))))
            (when (and (stringp value) (not (string-empty-p value)))
              (setq found (herdrel-fx--one-line value)))))))
    (or found
        (and (stringp name) (not (string-empty-p name)) name))))

(defun herdrel-fx--subagent (agent)
  "Convert JSON AGENT plist to a sub-agent plist, or nil."
  (when (listp agent)
    (let ((name (herdrel-fx--str agent :name)))
      (when (and name (not (string-empty-p name)))
        (list :name name
              :address (or (herdrel-fx--str agent :address) "")
              :id (or (herdrel-fx--str agent :id) "")
              :state (or (herdrel-fx--str agent :state) "")
              :agents (herdrel-fx--subagents (plist-get agent :agents)))))))

(defun herdrel-fx--subagents (agents)
  "Return AGENTS as a list of sub-agent plists with nested :agents."
  (when (listp agents)
    (delq nil (mapcar #'herdrel-fx--subagent agents))))

(defun herdrel-fx--live-session (session)
  "Convert JSON SESSION plist to a session plist, or nil."
  (when (listp session)
    (let ((id (herdrel-fx--str session :id)))
      (when (and id (not (string-empty-p id)))
        (let ((model (herdrel-fx--str session :saved_model)))
          (list :id id
                :pid (herdrel-fx--int session :pid)
                :title (or (herdrel-fx--str session :title) "")
                :state (or (herdrel-fx--str session :state) "")
                :model (and model (not (string-empty-p model)) model)
                :workspace-root (herdrel-fx--str session :workspace_root)
                :updated (herdrel-fx--int session :updated_at_ms)
                :agents (herdrel-fx--subagents (plist-get session :agents))))))))

(defun herdrel-fx-parse-live-response (out)
  "Parse `fx sessions --live --json' output OUT into a response plist.
Return a plist with :ok t and the session list in :sessions when OUT
is a live_sessions object (the list may be nil), or nil when OUT is
not recognizable."
  (let* ((obj (herdrel-fx--first-object out))
         (sessions (and (listp obj) (plist-get obj :sessions))))
    (when (and (listp obj)
               (equal (plist-get obj :kind) "live_sessions")
               (listp sessions))
      (list :ok t :sessions (delq nil (mapcar #'herdrel-fx--live-session sessions))))))

(defun herdrel-fx-parse-live (out)
  "Parse `fx sessions --live --json' output OUT into session plists.
Each session plist has :id, :pid, :title, :state, :model,
:workspace-root, :updated and :agents."
  (plist-get (herdrel-fx-parse-live-response out) :sessions))

(defun herdrel-fx--saved-session (session)
  "Convert saved-session JSON plist SESSION to a session plist, or nil."
  (when (listp session)
    (let ((id (herdrel-fx--str session :id)))
      (when (and id (not (string-empty-p id)))
        (let* ((raw-title (herdrel-fx--str session :title))
               (title (if (and raw-title
                               (not (string-empty-p (string-trim raw-title))))
                          raw-title
                        (or (herdrel-fx--str session :preview) ""))))
          (list :id id
                :title title
                :workspace-root (herdrel-fx--str session :workspace_root)
                :updated (herdrel-fx--int session :updated_at_ms)))))))

(defun herdrel-fx-parse-saved-response (out)
  "Parse `fx sessions --json' output OUT into a response plist.
Return a plist with :ok t, saved sessions in :sessions, and pagination
fields :has-more and :next-cursor, or nil when OUT is not a sessions
object."
  (let* ((obj (herdrel-fx--first-object out))
         (kind (and (listp obj) (plist-get obj :kind)))
         (sessions (and (listp obj) (plist-get obj :sessions)))
         (cursor (and (listp obj) (plist-get obj :next_cursor))))
    (when (and (listp obj)
               (member kind '("sessions" "saved_sessions"))
               (listp sessions))
      (list :ok t
            :sessions (delq nil (mapcar #'herdrel-fx--saved-session sessions))
            :has-more (eq (plist-get obj :has_more) t)
            :next-cursor (and (stringp cursor)
                              (not (string-empty-p cursor))
                              cursor)))))

(defun herdrel-fx--dir-related-p (dir other)
  "Return non-nil when normalized DIR and OTHER are equal or nested."
  (let ((a (herdrel-fx--normalize-dir dir))
        (b (herdrel-fx--normalize-dir other)))
    (when (and a b)
      (or (equal a b)
          (string-prefix-p (file-name-as-directory a) b)
          (string-prefix-p (file-name-as-directory b) a)))))

(defun herdrel-fx--latest-session (sessions)
  "Return the most recently updated session in SESSIONS."
  (let ((sorted (copy-sequence sessions)))
    (setq sorted (sort sorted
                       (lambda (a b)
                         (> (or (plist-get a :updated) 0)
                            (or (plist-get b :updated) 0)))))
    (car sorted)))

(defun herdrel-fx-select-session (sessions pid cwd)
  "Select an fx session from SESSIONS for terminal PID and CWD.
Prefer a session whose pid is PID.  When live sessions report pids and
none matches PID, return nil so a terminal with no session of its own
never displays another terminal's transcript.  Without a known pid,
prefer one whose workspace root equals CWD, then one whose workspace
root contains or sits under CWD, then the only session, then the most
recently updated session.  Return nil when SESSIONS is empty."
  (let* ((sessions (delq nil sessions))
         (known-pids (cl-some (lambda (session)
                                (integerp (plist-get session :pid)))
                              sessions))
         (by-pid (and (integerp pid)
                      (cl-find-if (lambda (session)
                                    (eql (plist-get session :pid) pid))
                                  sessions)))
         (by-dir (and cwd
                      (cl-find-if
                       (lambda (session)
                         (equal (herdrel-fx--normalize-dir
                                 (plist-get session :workspace-root))
                                (herdrel-fx--normalize-dir cwd)))
                       sessions)))
         (by-related (and cwd
                          (cl-find-if
                           (lambda (session)
                             (herdrel-fx--dir-related-p
                              cwd (plist-get session :workspace-root)))
                           sessions))))
    (or by-pid
        (and (not (and (integerp pid) known-pids))
             (or by-dir
                 by-related
                 (and (= (length sessions) 1) (car sessions))
                 (herdrel-fx--latest-session sessions))))))

(defun herdrel-fx-terminal-pid (record)
  "Return the foreground or terminal pid stored on terminal RECORD, or nil."
  (let ((pid (or (plist-get (plist-get record :foreground) :pid)
                 (plist-get record :pid))))
    (and (integerp pid) (> pid 0) pid)))

(defun herdrel-fx--argv-program (argv)
  "Return the basename of the first string in ARGV, or nil.
ARGV may be a vector or a list."
  (let ((first (cond
                ((vectorp argv) (and (> (length argv) 0) (aref argv 0)))
                ((consp argv) (car argv)))))
    (and (stringp first) (not (string-empty-p first))
         (file-name-nondirectory first))))

(defun herdrel-fx-terminal-p (record)
  "Return non-nil when terminal RECORD appears to be running fx."
  (when (listp record)
    (let ((names (delq nil
                       (list (herdrel-terminal-field record 'agent)
                             (herdrel-terminal-field record 'program)
                             (herdrel-terminal-field record 'process)
                             (herdrel-fx--argv-program
                              (plist-get (plist-get record :foreground) :argv))
                             (herdrel-fx--argv-program
                              (plist-get record :argv))))))
      (cl-some (lambda (name)
                 (and (stringp name)
                      (equal (downcase name) "fx")))
               names))))

(defun herdrel-fx--files-notice (files)
  "Return a notice text for FILES list of execution file plists, or nil."
  (let* ((paths (delq nil
                      (delete-dups
                       (mapcar (lambda (file)
                                 (and (listp file)
                                      (let ((path (herdrel-fx--str file :path)))
                                        (and path (not (string-blank-p path)) path))))
                               files))))
         (total (length paths)))
    (when (> total 0)
      (let* ((shown (cl-subseq paths 0 (min 4 total)))
             (names (mapconcat (lambda (path) (file-name-nondirectory path))
                               shown ", "))
             (more (- total (length shown))))
        (format "%d file%s: %s%s"
                total
                (if (= total 1) "" "s")
                names
                (if (> more 0) (format " and %d more" more) ""))))))

(defun herdrel-fx--tool-result (result)
  "Convert a JSON tool result RESULT plist to a result plist, or nil."
  (when (listp result)
    (let* ((id (herdrel-fx--str result :tool_call_id))
           (raw (or (herdrel-fx--str result :output)
                    (herdrel-fx--str result :preview))))
      (list :id id
            :output (herdrel-fx--tool-output-text raw)))))

(defun herdrel-fx--step (step)
  "Convert a JSON tool STEP plist to a step plist, or nil."
  (when (listp step)
    (let* ((raw-calls (plist-get step :tool_calls))
           (raw-results (plist-get step :tool_results))
           (by-id (make-hash-table :test #'equal)))
      (when (listp raw-results)
        (dolist (raw raw-results)
          (when-let* ((result (herdrel-fx--tool-result raw))
                      (id (plist-get result :id)))
            (puthash id result by-id))))
      (let ((calls
             (when (listp raw-calls)
               (delq nil
                     (mapcar
                      (lambda (call)
                        (when (listp call)
                          (let* ((name (herdrel-fx--str call :name))
                                 (id (herdrel-fx--str call :id))
                                 (result (and id (gethash id by-id))))
                            (when (and name (not (string-empty-p name)))
                              (list :id id
                                    :name name
                                    :arguments-json
                                    (herdrel-fx--str call :arguments_json)
                                    :output (plist-get result :output))))))
                      raw-calls)))))
        (list :assistant (herdrel-fx--str step :assistant)
              :calls calls)))))

(defun herdrel-fx--steps (entry)
  "Return the tool steps of fx history ENTRY as a list of plists.
Each step has :assistant and :calls; each call has :id, :name and
:arguments-json."
  (let* ((execution (plist-get entry :execution))
         (raw (and (listp execution) (plist-get execution :tool_steps))))
    (when (listp raw)
      (delq nil (mapcar #'herdrel-fx--step raw)))))

(defun herdrel-fx--question-option (option number)
  "Convert raw question option OPTION at NUMBER to a plist, or nil."
  (when (listp option)
    (let ((label (herdrel-fx--str option :label)))
      (when (and label (not (string-blank-p label)))
        (let ((description (herdrel-fx--str option :description)))
          (list :number number
                :label (string-trim label)
                :description (and description
                                  (not (string-blank-p description))
                                  (string-trim description))))))))

(defun herdrel-fx--parse-question-arguments (arguments)
  "Parse ask_user_question ARGUMENTS JSON into question plists.
Each question plist has :prompt and :options; each option has :number,
:label and optional :description."
  (when (and (stringp arguments) (not (string-blank-p arguments)))
    (let* ((obj (herdrel-fx--first-object arguments))
           (questions (and (listp obj) (plist-get obj :questions))))
      (when (listp questions)
        (let ((result nil))
          (dolist (question questions)
            (when (listp question)
              (let* ((prompt (herdrel-fx--str question :question))
                     (raw-options (plist-get question :options))
                     (options nil)
                     (number 0))
                (when (and prompt (not (string-blank-p prompt)))
                  (when (listp raw-options)
                    (dolist (option raw-options)
                      (when (listp option)
                        (setq number (1+ number))
                        (when-let* ((parsed (herdrel-fx--question-option
                                             option number)))
                          (push parsed options)))))
                  (push (list :prompt (string-trim prompt)
                              :options (nreverse options))
                        result)))))
          (nreverse result))))))

(defun herdrel-fx--parse-question-answers (output)
  "Parse ask_user_question tool result OUTPUT into answer plists.
Return a list of plists (:question QUESTION :answer ANSWER), or nil."
  (when (and (stringp output) (not (string-blank-p output)))
    (let* ((text (string-trim output))
           (parsed (and (string-prefix-p "[" text)
                        (herdrel-fx--parse-json text))))
      (when (listp parsed)
        (delq nil
              (mapcar
               (lambda (entry)
                 (when (listp entry)
                   (let ((question (herdrel-fx--str entry :question))
                         (answer (herdrel-fx--str entry :answer)))
                     (when (stringp answer)
                       (list :question question :answer answer)))))
               parsed))))))

(defun herdrel-fx--question-selection (options answer)
  "Split ANSWER lines into selected option numbers and free text for OPTIONS.
Return (SELECTED . TEXT), where SELECTED is a list of matched option
numbers and TEXT is any remaining free-text answer."
  (let ((selected nil)
        (rest nil))
    (when (stringp answer)
      (dolist (line (split-string (replace-regexp-in-string "\r" "" answer)
                                  "\n"))
        (let ((clean (string-trim line)))
          (unless (string-empty-p clean)
            (let ((option (cl-find-if
                           (lambda (candidate)
                             (equal clean
                                    (string-trim
                                     (or (plist-get candidate :label) ""))))
                           options)))
              (if option
                  (unless (memql (plist-get option :number) selected)
                    (push (plist-get option :number) selected))
                (push clean rest)))))))
    (cons (nreverse selected)
          (let ((text (string-join (nreverse rest) "\n")))
            (and (not (string-empty-p text)) text)))))

(defun herdrel-fx--question-items (prefix call)
  "Return question chat items for ask_user_question CALL, or nil.
PREFIX is used to build stable item IDs.  Return nil when CALL is not
an ask_user_question call or its arguments cannot be parsed."
  (when (and (listp call)
             (equal (plist-get call :name) "ask_user_question"))
    (let* ((questions (herdrel-fx--parse-question-arguments
                       (plist-get call :arguments-json)))
           (output (plist-get call :output))
           (answers (herdrel-fx--parse-question-answers output))
           (fallback-answer (and (null answers)
                                 (stringp output)
                                 (not (string-blank-p output))
                                 (string-trim output)))
           (index 0)
           (items nil))
      (dolist (question questions)
        (let* ((prompt (plist-get question :prompt))
               (options (plist-get question :options))
               (answer-entry
                (or (cl-find-if
                     (lambda (entry)
                       (let ((entry-question (plist-get entry :question)))
                         (and (stringp entry-question)
                              (equal (string-trim prompt)
                                     (string-trim entry-question)))))
                     answers)
                    (nth index answers)))
               (answer (cond
                        ((and (listp answer-entry)
                              (stringp (plist-get answer-entry :answer)))
                         (plist-get answer-entry :answer))
                        ((and (null answers) fallback-answer)
                         fallback-answer)
                        (t nil)))
               (selection (herdrel-fx--question-selection options answer)))
          (push (list :id (format "%s-q%d" prefix index)
                      :kind 'question
                      :title "Question"
                      :prompt prompt
                      :options options
                      :selected (car selection)
                      :answer (cdr selection))
                items)
          (setq index (1+ index))))
      (nreverse items))))

(defun herdrel-fx--call-items (id call)
  "Return chat items for one tool CALL with item ID prefix ID.
ask_user_question calls become structured question items; otherwise a
single generic tool item is returned."
  (or (herdrel-fx--question-items id call)
      (let ((item (herdrel-fx--call-item id call)))
        (and item (list item)))))

(defun herdrel-fx--call-item (id call)
  "Return a tool item ID for CALL plist, or nil.
CALL has :name and :arguments-json."
  (let ((name (and (listp call) (plist-get call :name)))
        (arguments (and (listp call) (plist-get call :arguments-json))))
    (when (and (stringp name) (not (string-empty-p name)))
      (let ((command (herdrel-fx-tool-command arguments)))
        (list :id id
              :kind 'tool
              :name name
              :summary (herdrel-fx-tool-summary arguments name)
              :command command
              :command-language (herdrel-fx-tool-command-language command)
              :input arguments
              :output (plist-get call :output)
              :state 'done)))))

(defun herdrel-fx--turn-items (entry index)
  "Return chat items for fx history ENTRY at zero-based INDEX."
  (when (listp entry)
    (let* ((user (plist-get entry :user))
           (user-text (or (herdrel-fx--str user :text) ""))
           (images (let ((raw (and (listp user) (plist-get user :images))))
                     (if (listp raw) (length raw) 0)))
           (assistant-raw (plist-get entry :assistant))
           (assistant (and (stringp assistant-raw)
                           (not (string-blank-p assistant-raw))
                           assistant-raw))
           (steps (herdrel-fx--steps entry))
           (interrupted (equal (herdrel-fx--str entry :kind) "interrupted"))
           (execution (plist-get entry :execution))
           (files (and (listp execution) (plist-get execution :files)))
           (items nil))
      (when (or (not (string-empty-p user-text)) (> images 0))
        (push (list :id (format "fx-%d-user" index)
                    :kind 'user :text user-text :images images)
              items))
      (if steps
          (cl-loop
           for step in steps
           for j from 0
           do (let ((say (plist-get step :assistant)))
                (when (and (stringp say) (not (string-blank-p say)))
                  (push (list :id (format "fx-%d-say-%d" index j)
                              :kind 'agent :text say)
                        items)))
              (cl-loop
               for call in (plist-get step :calls)
               for k from 0
               do (dolist (item (herdrel-fx--call-items
                                 (format "fx-%d-tool-%d-%d" index j k)
                                 call))
                    (push item items))))
        (let ((call (plist-get entry :tool_call)))
          (when (and (listp call) (herdrel-fx--str call :name))
            (dolist (item (herdrel-fx--call-items
                           (format "fx-%d-tool-0" index)
                           (list :name (herdrel-fx--str call :name)
                                 :arguments-json (herdrel-fx--str call :arguments_json))))
              (push item items)))))
      (when interrupted
        (push (list :id (format "fx-%d-stop" index)
                    :kind 'notice :text "interrupted")
              items))
      (when-let* ((notice (herdrel-fx--files-notice files)))
        (push (list :id (format "fx-%d-files" index)
                    :kind 'notice :text notice)
              items))
      (when assistant
        (push (list :id (format "fx-%d-agent" index)
                    :kind 'agent :text assistant)
              items))
      (mapcar (lambda (item)
                (append item (list :turn index)))
              (nreverse items)))))

(defun herdrel-fx--history-items (history)
  "Return chat items for HISTORY entries."
  (cl-loop
   for entry in history
   for index from 0
   when (listp entry)
   append (herdrel-fx--turn-items entry index)))

(defun herdrel-fx-items (out)
  "Return chat items parsed from `fx session <id> --json' output OUT.
Each item is a plist with :id, :kind and kind-specific keys.  Return
nil both for an empty history and for unrecognized output."
  (let* ((obj (herdrel-fx--first-object out))
         (history (and (listp obj) (plist-get obj :history))))
    (when (listp history)
      (herdrel-fx--history-items history))))

(defun herdrel-fx-parse-detail (out)
  "Parse `fx session <id> --json' output OUT into a response plist.
Return `(:ok t :items ITEMS)' when OUT is a session detail object,
including an empty history, or nil when OUT is malformed or truncated."
  (let* ((obj (herdrel-fx--first-object out))
         (history (and (listp obj) (plist-get obj :history))))
    (when (and (listp obj) (listp history))
      (list :ok t :items (herdrel-fx--history-items history)))))

(defun herdrel-fx--log-entry (line)
  "Parse one JSON log LINE into a plist, or nil."
  (when (and (stringp line)
             (string-prefix-p "{" (string-trim-left line)))
    (let ((obj (herdrel-fx--parse-json line)))
      (and (listp obj) obj))))

(defun herdrel-fx--append-item (state item)
  "Append ITEM to the mutable list STATE and return its cons cell."
  (let ((cell (list item)))
    (if (cdr state)
        (setcdr (cdr state) cell)
      (setcar state cell))
    (setcdr state cell)
    cell))

(defun herdrel-fx--replace-cell-with-items (state cell items)
  "Replace live CELL in STATE with ITEMS and return ITEMS' first cell.
Update STATE's tail when CELL was the last cell."
  (when items
    (setcar cell (car items))
    (let ((tail cell))
      (dolist (item (cdr items))
        (let ((new (cons item (cdr tail))))
          (setcdr tail new)
          (setq tail new)))
      (when (eq (cdr state) cell)
        (setcdr state tail))))
  cell)

(defun herdrel-fx--live-entry (entry state tools settled streaming-cell)
  "Apply one live log ENTRY to the mutable live turn state.
STATE holds the item cells, TOOLS maps call ids to their item cells,
SETTLED maps finished call ids to t, and STREAMING-CELL is the current
streaming assistant cell or nil.  Return the updated STREAMING-CELL."
  (let* ((seq (format "%s" (plist-get entry :seq)))
         (data (plist-get entry :data))
         (type (herdrel-fx--str entry :type)))
    (if (not (listp data))
        streaming-cell
      (cond
       ((equal type "user")
        (let* ((text (herdrel-fx--str data :text))
               (raw (plist-get data :images))
               (images (if (listp raw) (length raw) 0)))
          (when (and (stringp text) (not (string-blank-p text)))
            (herdrel-fx--append-item
             state (list :id "fx-live-user" :kind 'user
                         :text text :images images))))
        streaming-cell)
       ((equal type "assistant")
        (let ((text (herdrel-fx--str data :text)))
          (when (and (stringp text) (not (string-blank-p text)))
            (let ((streamed (and streaming-cell
                                 (plist-get (car streaming-cell) :text))))
              (unless (and streamed
                           (equal (string-trim streamed)
                                  (string-trim text)))
                (herdrel-fx--append-item
                 state (list :id (concat "fx-live-" seq)
                             :kind 'agent :text text))))))
        nil)
       ((equal type "assistant_running")
        (let ((text (herdrel-fx--str data :text)))
          (if (or (not (stringp text)) (string-blank-p text))
              streaming-cell
            (if (and streaming-cell
                     (eq (plist-get (car streaming-cell) :kind) 'agent))
                (let ((id (plist-get (car streaming-cell) :id)))
                  (setcar streaming-cell (list :id id :kind 'agent :text text))
                  streaming-cell)
              (herdrel-fx--append-item
               state (list :id (concat "fx-live-" seq)
                           :kind 'agent :text text))))))
       ((member type '("tool_running" "tool_call"))
        (let ((call (herdrel-fx--str data :call_id))
              (name (herdrel-fx--str data :tool_name))
              (arguments (herdrel-fx--str data :arguments_json)))
          (when (and call (not (string-empty-p call))
                     (not (gethash call tools))
                     name (not (string-empty-p name)))
            (let* ((command (herdrel-fx-tool-command arguments))
                   (cell (herdrel-fx--append-item
                          state
                          (list :id (concat "fx-live-tool-" call)
                                :kind 'tool
                                :call-id call
                                :name name
                                :summary (herdrel-fx-tool-summary arguments name)
                                :command command
                                :command-language
                                (herdrel-fx-tool-command-language command)
                                :input arguments
                                :state 'running))))
              (puthash call cell tools)))
          streaming-cell))
       ((equal type "tool_result")
        (let ((call (herdrel-fx--str data :call_id))
              (raw (or (herdrel-fx--str data :preview)
                       (herdrel-fx--str data :output))))
          (when (and call (not (string-empty-p call)))
            (puthash call t settled)
            (when-let* ((cell (gethash call tools))
                        (output (herdrel-fx--tool-output-text raw)))
              (let* ((item (copy-sequence (car cell)))
                     (name (plist-get item :name))
                     (updated (plist-put item :output output))
                     (questions
                      (and (equal name "ask_user_question")
                           (herdrel-fx--question-items
                            (plist-get item :id)
                            (list :name name
                                  :arguments-json (plist-get item :input)
                                  :output output)))))
                (cond
                 (questions
                  (herdrel-fx--replace-cell-with-items state cell questions))
                 ((eq (plist-get item :kind) 'tool)
                  (setcar cell updated)))))))
        streaming-cell)
       (t streaming-cell)))))

(defun herdrel-fx--live-turn-items (in-turn turn)
  "Return the live turn plist for entries IN-TURN and TURN number."
  (let* ((state (cons nil nil))
         (tools (make-hash-table :test #'equal))
         (settled (make-hash-table :test #'equal))
         (streaming-cell nil))
    (dolist (entry in-turn)
      (setq streaming-cell
            (herdrel-fx--live-entry entry state tools settled streaming-cell)))
    (maphash
     (lambda (call cell)
       (when (gethash call settled)
         (let ((item (copy-sequence (car cell))))
           (when (eq (plist-get item :kind) 'tool)
             (setcar cell (plist-put item :state 'done))))))
     tools)
    (let* ((all (herdrel-fx--cells-list (car state)))
           (count (length all)))
      (when all
        (let ((items (if (> count 80)
                         (cl-subseq all (- count 80))
                       all)))
          (list :turn turn
                :items (mapcar (lambda (item)
                                 (append item (list :turn turn)))
                               items)))))))

(defun herdrel-fx-parse-live-turn (log)
  "Parse fx session log text LOG into the turn currently in progress.
Return nil when LOG has no item yet, else a plist with :turn, :items
and :finished for the newest turn.  :finished is non-nil when the log
contains a turn-end or turn-committed record for that turn."
  (let* ((entries (delq nil
                        (mapcar #'herdrel-fx--log-entry
                                (split-string (or log "") "\n"))))
         (items (cl-remove-if-not
                 (lambda (entry)
                   (equal (herdrel-fx--str entry :kind) "item"))
                 entries))
         (last (car (last items)))
         (turn (and last (plist-get last :turn))))
    (when (integerp turn)
      (let ((in-turn (cl-remove-if-not
                      (lambda (entry)
                        (equal (plist-get entry :turn) turn))
                      items))
            (finished
             (cl-some
              (lambda (entry)
                (and (equal (plist-get entry :turn) turn)
                     (or (equal (herdrel-fx--str entry :kind) "turn_committed")
                         (equal (plist-get entry :type) "turn_end"))))
              entries)))
        (when in-turn
          (let ((result (herdrel-fx--live-turn-items in-turn turn)))
            (plist-put result :finished finished)))))))

(defun herdrel-fx--cells-list (head)
  "Return the items of the cons cell list HEAD as a list."
  (let ((items nil)
        (cursor head))
    (while cursor
      (push (car cursor) items)
      (setq cursor (cdr cursor)))
    (nreverse items)))

(provide 'herdrel-fx)
;;; herdrel-fx.el ends here
