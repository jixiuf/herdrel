;;; herdrel-chat-test.el --- Tests for fx chat parsing and Org rendering -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdrel)
(require 'json)

(defconst herdrel-chat-test--dir
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Directory holding the chat test fixtures.")

(defun herdrel-chat-test--fixture (name)
  "Return the contents of fixture NAME from the fixtures directory."
  (with-temp-buffer
    (insert-file-contents (expand-file-name (concat "fixtures/" name)
                                            herdrel-chat-test--dir))
    (buffer-string)))

(defun herdrel-chat-test--reply (code stdout &optional stderr)
  "Build a fake machine.exec plist with CODE, STDOUT and STDERR."
  (list :code code
        :stdout (base64-encode-string
                 (encode-coding-string (or stdout "") 'utf-8) t)
        :stderr (base64-encode-string
                 (encode-coding-string (or stderr "") 'utf-8) t)))

(defun herdrel-chat-test--text (buffer)
  "Return BUFFER contents as a string."
  (with-current-buffer buffer (buffer-string)))

;;; Parsing fx output

(ert-deftest herdrel-fx-parse-live-sessions ()
  "Parse live fx sessions, including nested helpers."
  (let* ((sessions (herdrel-fx-parse-live
                    (herdrel-chat-test--fixture "fx-live.json")))
         (session (car sessions))
         (helper (car (plist-get session :agents)))
         (nested (car (plist-get helper :agents))))
    (should (= (length sessions) 1))
    (should (equal (plist-get session :id) "WW_3BCVrqX5w"))
    (should (eql (plist-get session :pid) 3469))
    (should (equal (plist-get session :state) "working"))
    (should (equal (plist-get session :model) "deepseek-flash"))
    (should (equal (plist-get session :workspace-root) "/work/repo"))
    (should (equal (plist-get helper :name) "claude"))
    (should (equal (plist-get helper :address) "WW_3BCVrqX5w/claude"))
    (should (equal (plist-get helper :state) "idle"))
    (should (equal (plist-get nested :address) "WW_3BCVrqX5w/claude/claude"))
    (should (equal (plist-get nested :state) "working"))))

(ert-deftest herdrel-fx-parse-live-skips-login-noise ()
  "Parse fx JSON behind a login shell greeting."
  (let ((out (concat "Welcome to the machine\n"
                     (herdrel-chat-test--fixture "fx-live.json")
                     "\n")))
    (should (= (length (herdrel-fx-parse-live out)) 1))))

(ert-deftest herdrel-fx-select-session-rules ()
  "Prefer pid, then cwd, then the only session."
  (let ((sessions (herdrel-fx-parse-live
                   (herdrel-chat-test--fixture "fx-live.json"))))
    (should (equal (plist-get (herdrel-fx-select-session sessions 3469 "/other")
                              :id)
                   "WW_3BCVrqX5w"))
    (should (equal (plist-get (herdrel-fx-select-session sessions nil "/work/repo/")
                              :id)
                   "WW_3BCVrqX5w"))
    (should (equal (plist-get (herdrel-fx-select-session sessions nil "other")
                              :id)
                   "WW_3BCVrqX5w"))
    (let ((more (append sessions (list (list :id "second" :pid 99)))))
      (should (equal (plist-get (herdrel-fx-select-session more 99 "/x")
                                :id)
                     "second"))
      ;; Known pids must match: another terminal's session is never reused.
      (should-not (herdrel-fx-select-session more 42 "/work/repo/sub"))
      (should-not (herdrel-fx-select-session more 42 "/nope"))
      ;; Sessions without pids fall back to cwd/newest.
      (let ((pidless (list (list :id "old" :pid nil
                                 :workspace-root "/work/repo"))))
        (should (equal (plist-get (herdrel-fx-select-session
                                   pidless 42 "/work/repo/sub")
                                  :id)
                       "old")))
      (should-not (herdrel-fx-select-session nil 42 "/nope")))))

(ert-deftest herdrel-fx-tool-summary-keeps-long-commands ()
  "Long shell commands are shown in full in tool summaries."
  (let* ((command (concat
                   "cd /Users/jixiuf/repos/fx && sed -n '900,1010p' "
                   "src/core/session/session_adapter.zig; grep -rn "
                   "\"fn listLive\\|lock.*pid\\|pid.*lock\\|Lock\" "
                   "src/core/session --include='*.zig' | head -120"))
         (args (json-encode (list (cons 'command command)))))
    (should (> (length command) 160))
    (should (equal (herdrel-fx-tool-summary args "shell") command))))

(ert-deftest herdrel-fx-parses-answered-questions ()
  "Answered ask_user_question calls become question items with selections."
  (let* ((detail (herdrel-chat-test--fixture "fx-question-detail.json"))
         (items (plist-get (herdrel-fx-parse-detail detail) :items))
         (questions (cl-remove-if-not
                     (lambda (item) (eq (plist-get item :kind) 'question))
                     items)))
    (should (= (length questions) 2))
    (let ((first (nth 0 questions))
          (second (nth 1 questions)))
      (should (equal (plist-get first :prompt) "Which environment?"))
      (should (equal (mapcar (lambda (option) (plist-get option :label))
                             (plist-get first :options))
                     '("staging" "production" "qa")))
      (should (equal (plist-get first :selected) '(1 3)))
      (should-not (plist-get first :answer))
      (should (equal (plist-get second :prompt) "Custom answer?"))
      (should-not (plist-get second :selected))
      (should (equal (plist-get second :answer) "my custom env")))
    ;; The answered calls are not left as raw tool items.
    (should-not (cl-some (lambda (item)
                           (and (eq (plist-get item :kind) 'tool)
                                (equal (plist-get item :name) "ask_user_question")))
                         items))))

(ert-deftest herdrel-fx-live-turn-expands-multiple-questions ()
  "A multi-question ask_user_question result expands into all question items."
  (let* ((question1 (list (cons 'question "First?")
                          (cons 'options (list (list (cons 'label "yes"))
                                               (list (cons 'label "no"))))))
         (question2 (list (cons 'question "Second?")
                          (cons 'options (list (list (cons 'label "red"))
                                               (list (cons 'label "blue"))))))
         (args (json-encode (list (cons 'questions (list question1 question2)))))
         (output (json-encode
                  (list (list (cons 'question "First?") (cons 'answer "yes"))
                        (list (cons 'question "Second?") (cons 'answer "blue")))))
         (preview (json-encode (list (cons 'state "completed")
                                     (cons 'output_delta output))))
         (running (json-encode
                   (list (cons 'kind "item") (cons 'seq 1) (cons 'turn 1)
                         (cons 'type "tool_running")
                         (cons 'data
                               (list (cons 'call_id "q1")
                                     (cons 'tool_name "ask_user_question")
                                     (cons 'arguments_json args))))))
         (result (json-encode
                  (list (cons 'kind "item") (cons 'seq 2) (cons 'turn 1)
                        (cons 'type "tool_result")
                        (cons 'data
                              (list (cons 'call_id "q1")
                                    (cons 'status "success")
                                    (cons 'preview preview))))))
         (log (concat running "\n" result "\n"))
         (turn (herdrel-fx-parse-live-turn log))
         (questions (cl-remove-if-not
                     (lambda (item) (eq (plist-get item :kind) 'question))
                     (plist-get turn :items))))
    (should (= (length questions) 2))
    (should (equal (plist-get (nth 0 questions) :prompt) "First?"))
    (should (equal (plist-get (nth 0 questions) :selected) '(1)))
    (should (equal (plist-get (nth 1 questions) :prompt) "Second?"))
    (should (equal (plist-get (nth 1 questions) :selected) '(2)))))

(ert-deftest herdrel-chat-renders-answered-question ()
  "Render answered questions with checked options and free-text answers."
  (let ((buffer (generate-new-buffer " *herdrel-chat-question*"))
        (items (list (list :id "u1" :kind 'user :text "ask" :turn 1)
                     (list :id "q1" :kind 'question :title "Question"
                           :prompt "Which environment?"
                           :options '((:number 1 :label "staging" :description "Staging server")
                                      (:number 2 :label "production")
                                      (:number 3 :label "qa"))
                           :selected '(1 3)
                           :answer nil :turn 1)
                     (list :id "q2" :kind 'question :title "Question"
                           :prompt "Custom answer?"
                           :options '((:number 1 :label "yes")
                                      (:number 2 :label "no"))
                           :selected nil
                           :answer "my custom env" :turn 1))))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (herdrel-chat--view-init buffer)
          (herdrel-chat--render-items buffer items)
          (let ((text (buffer-string)))
            (should (string-match-p
                     "^\\*\\*\\* Question: Which environment\\?$" text))
            (should (string-match-p "^- \\[X\\] \\[1\\] staging — Staging server$" text))
            (should (string-match-p "^- \\[ \\] \\[2\\] production$" text))
            (should (string-match-p "^- \\[X\\] \\[3\\] qa$" text))
            (should (string-match-p "^Answer: my custom env$" text)))
          ;; Answered choices are display-only, not interactive checkboxes.
          (goto-char (point-min))
          (should (re-search-forward "^- \\[X\\] \\[1\\] staging — Staging server$" nil t))
          (goto-char (match-beginning 0))
          (should-not (herdrel-chat--choice-number-at-point))
          (should (eq (key-binding (kbd "SPC")) #'herdrel-chat-space)))
      (kill-buffer buffer))))

(ert-deftest herdrel-fx-parses-tool-output ()
  "Parse finished tool results, including JSON shell output and live previews."
  (let* ((detail (concat
                  "{\"kind\":\"session_detail\",\"history_len\":1,\"history\":[{"
                  "\"kind\":\"assistant\",\"user\":{\"text\":\"q\"},\"assistant\":\"a\","
                  "\"execution\":{\"tool_steps\":[{\"tool_calls\":[{"
                  "\"id\":\"c1\",\"name\":\"shell\","
                  "\"arguments_json\":\"{\\\"command\\\":\\\"git status\\\"}\"}],"
                  "\"tool_results\":[{\"tool_call_id\":\"c1\",\"tool_name\":\"shell\","
                  "\"status\":\"success\",\"output\":"
                  "\"{\\\"state\\\":\\\"completed\\\",\\\"exit_code\\\":0,"
                  "\\\"output_delta\\\":\\\" M file\\\\n\\\"}\"}]}]}}]}"))
         (tool (car (cl-remove-if-not
                     (lambda (item) (eq (plist-get item :kind) 'tool))
                     (plist-get (herdrel-fx-parse-detail detail) :items)))))
    (should (equal (plist-get tool :summary) "git status"))
    (should (equal (plist-get tool :output) " M file\n")))
  ;; A live preview can cut JSON mid-string; decode the prefix and mark it.
  (should (equal (herdrel-fx--tool-output-text
                  (concat "{\"state\":\"completed\","
                          "\"output_truncated\":true,"
                          "\"output_delta\":\"line1\\nline2"))
                 "line1\nline2\n... [output truncated]"))
  (let* ((log (concat
               "{\"kind\":\"item\",\"seq\":1,\"turn\":2,"
               "\"type\":\"tool_running\",\"data\":{\"call_id\":\"c1\","
               "\"tool_name\":\"shell\","
               "\"arguments_json\":\"{\\\"command\\\":\\\"echo hi\\\"}\"}}\n"
               "{\"kind\":\"item\",\"seq\":2,\"turn\":2,"
               "\"type\":\"tool_result\",\"data\":{\"call_id\":\"c1\","
               "\"status\":\"success\",\"preview\":"
               "\"{\\\"state\\\":\\\"completed\\\",\\\"output_delta\\\":\\\"hi\\\\n\\\"}\"}}\n"))
         (turn (herdrel-fx-parse-live-turn log))
         (tool (car (cl-remove-if-not
                     (lambda (item) (eq (plist-get item :kind) 'tool))
                     (plist-get turn :items)))))
    (should (equal (plist-get tool :output) "hi\n"))))

(ert-deftest herdrel-chat-renders-multiline-tool-command ()
  "Render a multiline tool command as a sh source block."
  (let* ((command "cd /tmp\n* keep\n#+TITLE")
         (args (json-encode (list (cons 'command (concat command "\n")))))
         (buffer (generate-new-buffer " *herdrel-chat-tool-command*"))
         (items (list (list :id "t" :kind 'tool :name "shell"
                            :summary "cd /tmp"
                            :command (herdrel-fx-tool-command args)
                            :state 'done))))
    (should (equal (plist-get (car items) :command) command))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (herdrel-chat--view-init buffer)
          (herdrel-chat--render-items buffer items)
          (let ((text (buffer-string)))
            (should (string-match-p "#\\+begin_src sh" text))
            (should (string-match-p "^cd /tmp$" text))
            (should (string-match-p "^,\\* keep$" text))
            (should (string-match-p "^,#\\+TITLE$" text))
            (should (string-match-p "#\\+end_src" text))
            (should-not (string-match-p "^: cd /tmp" text))))
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-renders-multiline-command-language ()
  "Choose the source block language from the command interpreter."
  (let* ((cmd "python3 - <<'PY'\nprint('ok')\nPY")
         (args (json-encode (list (cons 'command cmd))))
         (item (herdrel-fx--call-item
                "t" (list :name "shell" :arguments-json args)))
         (buffer (generate-new-buffer " *herdrel-chat-cmd-lang*")))
    (should (equal (herdrel-fx-tool-command-language cmd) "python"))
    (should (equal (herdrel-fx-tool-command-language "FOO=1 node app.js") "js"))
    (should (equal (herdrel-fx-tool-command-language
                    "cd /tmp && git status")
                   "sh"))
    (should (equal (plist-get item :command-language) "python"))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (herdrel-chat--view-init buffer)
          (herdrel-chat--render-items buffer (list item))
          (let ((text (buffer-string)))
            (should (string-match-p "#\\+begin_src python" text))
            (should (string-match-p "^print('ok')$" text))))
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-heading-summaries-show-content ()
  "User and assistant headings show the first meaningful content line."
  (let ((buffer (generate-new-buffer " *herdrel-chat-headings*"))
        (items (list (list :id "u1" :kind 'user :turn 1
                           :text "\n  Fix the parser\nand rerun tests")
                     (list :id "a1" :kind 'agent :turn 1
                           :text "\n```sh\nmake test\n```\nDone"))))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (herdrel-chat--view-init buffer)
          (herdrel-chat--render-items buffer items)
          (let ((text (buffer-string)))
            (should (string-match-p "^\\* You: Fix the parser$" text))
            (should (string-match-p "^\\*\\* Assistant: make test$" text))
            (should-not (string-match-p "^\\* You$" text))))
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-tool-heading-and-default-fold ()
  "Tool headings show the command and tool subtrees start folded."
  (let ((buffer (generate-new-buffer " *herdrel-chat-tool-fold*"))
        (items (list (list :id "u1" :kind 'user :text "q" :turn 1)
                     (list :id "t1" :kind 'tool :name "shell"
                           :summary "git status" :command "git status"
                           :output " M file\n" :state 'done :turn 1))))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (herdrel-chat--view-init buffer)
          (let ((herdrel-chat-show-tool-output t))
            (herdrel-chat--render-items buffer items))
          (let ((text (buffer-string)))
            (should (string-match-p "\\*\\*\\* Tool: shell: git status" text))
            (should-not (string-match-p "^: git status$" text)))
          (goto-char (point-min))
          (should (re-search-forward "^\\*\\*\\* Tool: shell" nil t))
          (goto-char (match-end 0))
          (forward-line 1)
          (should (org-fold-folded-p (point)))
          ;; The folded tool body must not swallow the input prompt or
          ;; the newline separating it from the folded heading.
          (goto-char (point-max))
          (search-backward "❯")
          (should-not (org-fold-folded-p (point)))
          (should-not (get-char-property (1- (point)) 'invisible)))
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-interactive-fold-keeps-prompt ()
  "Org folding the last transcript heading must keep the prompt visible."
  (let ((buffer (generate-new-buffer " *herdrel-chat-prompt-fold*"))
        (items (list (list :id "u1" :kind 'user :text "question" :turn 1)
                     (list :id "a1" :kind 'agent :text "answer" :turn 1))))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (herdrel-chat--view-init buffer)
          (herdrel-chat--render-items buffer items)
          (goto-char (point-min))
          (should (re-search-forward "^\\*\\* Assistant" nil t))
          (beginning-of-line)
          (org-fold-hide-subtree)
          (goto-char (point-max))
          (search-backward "❯")
          (should-not (org-fold-folded-p (point)))
          (should-not (get-char-property (line-beginning-position) 'invisible))
          (should-not (get-char-property (1- (line-beginning-position))
                                         'invisible))
          ;; The last heading body is still folded.
          (goto-char (point-min))
          (should (re-search-forward "^answer$" nil t))
          (should (org-fold-folded-p (match-beginning 0))))
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-auto-folds-old-turns ()
  "Fold turns older than the latest two when a new turn starts."
  (let* ((buffer (generate-new-buffer " *herdrel-chat-fold*"))
         (turn (lambda (n)
                 (list (list :id (format "u%d" n) :kind 'user
                             :text (format "turn %d" n) :turn n)
                       (list :id (format "a%d" n) :kind 'agent
                             :text (format "answer %d" n) :turn n))))
         (items (list (funcall turn 1) (funcall turn 2)))
         (folded-states
          (lambda ()
            (let (states)
              (save-excursion
                (goto-char (point-min))
                (while (re-search-forward "^\\* You" nil t)
                  (goto-char (match-end 0))
                  (forward-line 1)
                  (push (if (org-fold-folded-p (point)) t nil)
                        states)))
              (nreverse states)))))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (herdrel-chat--view-init buffer)
          (herdrel-chat--render-items buffer (apply #'append items))
          ;; Initial render keeps everything open.
          (should (equal (funcall folded-states) '(nil nil)))
          ;; New turn: fold the turn before last, keep the previous and new open.
          (let ((three (append items (list (funcall turn 3)))))
            (herdrel-chat--render-items buffer (apply #'append three))
            (should (equal (funcall folded-states) '(t nil nil)))
            ;; Another new turn folds the older turns as well.
            (let ((four (append three (list (funcall turn 4)))))
              (herdrel-chat--render-items buffer (apply #'append four))
              (should (equal (funcall folded-states) '(t t nil nil)))
              ;; Folded ranges must leave the newline before each next
              ;; turn heading visible, or folded headings collapse onto
              ;; the first visual line.
              (let ((markers herdrel-chat--item-markers))
                (dolist (index '(2 4))
                  (should-not
                   (get-char-property
                    (1- (marker-position (nth index markers)))
                    'invisible)))))))
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-renders-tool-output-when-enabled ()
  "Render tool output as an escaped Org example block only when enabled."
  (let ((buffer (generate-new-buffer " *herdrel-chat-tool-output*"))
        (items (list (list :id "t" :kind 'tool :name "shell"
                           :summary "git status"
                           :output " M file\n* keep\n#+TITLE\n"
                           :state 'done))))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (herdrel-chat--view-init buffer)
          (herdrel-chat--render-items buffer items)
          (should-not (string-match-p "#\\+begin_example" (buffer-string)))
          (let ((herdrel-chat-show-tool-output t)
                (herdrel-chat-tool-output-lines nil))
            (herdrel-chat--render-items buffer items))
          (should (string-match-p "#\\+begin_example" (buffer-string)))
          (should (string-match-p "^ M file$" (buffer-string)))
          (should (string-match-p "^,\\* keep$" (buffer-string)))
          (should (string-match-p "^,#\\+TITLE$" (buffer-string)))
          (should (string-match-p "#\\+end_example" (buffer-string)))
          ;; The line limit applies when configured.
          (let* ((long-buffer (generate-new-buffer " *herdrel-chat-tool-limit*"))
                 (long-items (list (list :id "t2" :kind 'tool :name "shell"
                                         :summary "many"
                                         :output (mapconcat
                                                  (lambda (n) (format "line%d" n))
                                                  '(1 2 3 4 5 6)
                                                  "\n")
                                         :state 'done))))
            (unwind-protect
                (with-current-buffer long-buffer
                  (herdrel-chat-mode)
                  (herdrel-chat--view-init long-buffer)
                  (let ((herdrel-chat-show-tool-output t)
                        (herdrel-chat-tool-output-lines 3))
                    (herdrel-chat--render-items long-buffer long-items))
                  (let ((text (buffer-string)))
                    (should (string-match-p "^line3$" text))
                    (should-not (string-match-p "^line4$" text))
                    (should (string-match-p "\\.\\.\\. \\[3 more lines\\]" text))))
              (kill-buffer long-buffer))))
      (kill-buffer buffer))))

(ert-deftest herdrel-fx-parse-detail-items ()
  "Build fx chat items from finished turns and their tools."
  (let* ((items (plist-get
                 (herdrel-fx-parse-detail
                  (herdrel-chat-test--fixture "fx-detail.json"))
                 :items))
         (kinds (mapcar (lambda (item) (plist-get item :kind)) items))
         (tool (car (cl-remove-if-not
                     (lambda (item) (eq (plist-get item :kind) 'tool))
                     items)))
         (notices (cl-remove-if-not
                   (lambda (item) (eq (plist-get item :kind) 'notice))
                   items)))
    (should (equal kinds '(user agent tool notice agent user notice user agent)))
    (should (equal (plist-get tool :name) "shell"))
    (should (equal (plist-get tool :summary) "just test"))
    (should (equal (plist-get tool :id) "fx-0-tool-0-0"))
    (should (equal (plist-get (car notices) :text) "2 files: a.kt, b.kt"))
    (should (equal (plist-get (cadr notices) :text) "interrupted"))
    (should (equal (plist-get (car (last items)) :text) "Also fine."))))

(ert-deftest herdrel-fx-live-turn-parse ()
  "Read the turn in progress from fx's session log."
  (let* ((turn (herdrel-fx-parse-live-turn
                (herdrel-chat-test--fixture "fx-log.jsonl")))
         (items (plist-get turn :items))
         (tools (cl-remove-if-not
                 (lambda (item) (eq (plist-get item :kind) 'tool))
                 items))
         (assistant (car (last items))))
    (should (eql (plist-get turn :turn) 4))
    (should (equal (mapcar (lambda (item) (plist-get item :kind)) items)
                   '(agent tool tool agent)))
    (should (equal (plist-get (car items) :text) "Looking at it."))
    (should (eq (plist-get (car tools) :state) 'done))
    (should (eq (plist-get (cadr tools) :state) 'running))
    (should (equal (plist-get (cadr tools) :summary) "just test"))
    (should (equal (plist-get assistant :text) "Half a sen"))))

(ert-deftest herdrel-fx-live-turn-deduplicates-settled-assistant ()
  "Do not repeat the streamed assistant text once it settles."
  (let* ((log (concat
               "{\"kind\":\"item\",\"seq\":1,\"turn\":4,\"type\":\"assistant_running\",\"data\":{\"text\":\"Hel\"}}\n"
               "{\"kind\":\"item\",\"seq\":2,\"turn\":4,\"type\":\"assistant_running\",\"data\":{\"text\":\"Hello\"}}\n"
               "{\"kind\":\"item\",\"seq\":3,\"turn\":4,\"type\":\"assistant\",\"data\":{\"text\":\"Hello\"}}\n"))
         (turn (herdrel-fx-parse-live-turn log)))
    (should (equal (mapcar (lambda (item) (plist-get item :kind))
                           (plist-get turn :items))
                   '(agent)))
    (should (equal (plist-get (car (plist-get turn :items)) :text) "Hello"))))

(ert-deftest herdrel-fx-terminal-detection ()
  "Detect fx terminals and their process ids."
  (let ((fx (list :address "t1" :state "live"
                  :foreground '(:name "fx" :cwd "/work" :pid 3469)))
        (listed (list :address "t4" :foreground '(:argv ("sh" "-c" "fx"))))
        (reported (list :address "t2" :status '(:app "fx")))
        (shell (list :address "t3" :foreground '(:name "zsh" :cwd "/work"))))
    (should (herdrel-fx-terminal-p fx))
    (should (herdrel-fx-terminal-p reported))
    (should-not (herdrel-fx-terminal-p shell))
    (should-not (herdrel-fx-terminal-p listed))
    (should (herdrel-fx-terminal-p
             '(:address "t5" :foreground (:argv ["fx"] :name "fx" :pid 1))))
    (should (eql (herdrel-fx-terminal-pid fx) 3469))
    (should (eql (herdrel-fx-terminal-pid '(:pid 42)) 42))
    (should-not (herdrel-fx-terminal-pid shell))))

(ert-deftest herdrel-fx-parse-live-response-distinguishes-errors ()
  "Tell an empty but valid fx answer from unrecognized output."
  (should-not (herdrel-fx-parse-live-response "not json"))
  (should (herdrel-fx-parse-live-response
           "{\"kind\":\"live_sessions\",\"count\":0,\"sessions\":[]}"))
  (should-not (plist-get (herdrel-fx-parse-live-response
                          "{\"kind\":\"live_sessions\",\"count\":0,\"sessions\":[]}")
                         :sessions)))

;;; Markdown to Org conversion

(ert-deftest herdrel-org-converts-markdown ()
  "Convert headings, fences, inline markup and links to Org."
  (should (equal (herdrel-org-convert "# Hi" 2) "** Hi"))
  (should (equal (herdrel-org-convert "## Sub" 2) "*** Sub"))
  (should (equal (herdrel-org-convert "**bold** and `code`")
                 "*bold* and ~code~"))
  (should (equal (herdrel-org-convert "[file](/w/a.kt:12)")
                 "[[file:/w/a.kt::12][file]]"))
  (should (equal (herdrel-org-convert "[site](https://example.com)")
                 "[[https://example.com][site]]"))
  (should (equal (herdrel-org-convert "```typescript\nconst x: number = 1;\n```")
                 "#+begin_src typescript\nconst x: number = 1;\n#+end_src"))
  (should (equal (herdrel-org-convert "```typescript\n* bullet\n#+TITLE")
                 "#+begin_src typescript\n,* bullet\n,#+TITLE\n#+end_src"))
  (should (equal (herdrel-org-convert "#+TITLE: x\n* item")
                 ",#+TITLE: x\n,* item")))

(ert-deftest herdrel-org-streams-line-by-line ()
  "Keep converter state across lines and close an open block."
  (let ((converter (herdrel-org-converter-make :level 2)))
    (should (equal (herdrel-org-convert-line converter "```ts")
                   "#+begin_src ts"))
    (should (equal (herdrel-org-convert-line converter "const x = 1")
                   "const x = 1"))
    (should (equal (herdrel-org-convert-line converter "```")
                   "#+end_src"))
    (should (equal (herdrel-org-convert-line converter "```ts")
                   "#+begin_src ts"))
    (should (equal (herdrel-org-converter-close converter) "#+end_src"))))

;;; Chat rendering and refresh flow

(defun herdrel-chat-test--make-session (address &rest args)
  "Create a test chat session for ADDRESS with ARGS."
  (let ((session (apply #'herdrel-chat--make-session
                        :address address
                        :backend "test"
                        :spec (list :fetch (lambda (_ctx cb) (funcall cb (list :ok t))))
                        args)))
    (puthash address session herdrel-chat--session-table)
    session))

(defun herdrel-chat-test--complete-fetch (session result)
  "Simulate a completed fetch of SESSION with RESULT."
  (setf (herdrel-chat--session-generation session)
        (1+ (herdrel-chat--session-generation session))
        (herdrel-chat--session-in-flight session) t)
  (herdrel-chat--handle-fetch
   session (herdrel-chat--session-generation session) result))

(ert-deftest herdrel-chat-renders-items-incrementally ()
  "Render items as Org and only edit changed transcript items."
  (let ((buffer (generate-new-buffer " *herdrel-chat-render*"))
        (items (list (list :id "u" :kind 'user :text "run the tests")
                     (list :id "a" :kind 'agent
                           :text "```typescript\nconst x: number = 1;\n```\n**done**")
                     (list :id "t" :kind 'tool :name "shell"
                           :summary "just test" :state 'running)
                     (list :id "n" :kind 'notice :text "interrupted"))))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (herdrel-chat--view-init buffer)
          (herdrel-chat--render-items buffer items)
          (let ((text (buffer-string)))
            (should (string-match-p "^\\* You: run the tests$" text))
            (should (string-match-p "^run the tests$" text))
            (should (string-match-p "^\\*\\* Assistant: const x: number = 1;$" text))
            (should (string-match-p "^#\\+begin_src typescript$" text))
            (should (string-match-p "^const x: number = 1;$" text))
            (should (string-match-p "^#\\+end_src$" text))
            (should (string-match-p (concat "^" (regexp-quote "*done*") "$") text))
            (should (string-match-p "^\*\*\* Tool: shell: just test (running)$" text))
            (should-not (string-match-p "^: just test$" text))
            (should (string-match-p "^- Note: interrupted$" text)))
          ;; Transcript and prompt are read-only; the input area is editable.
          (should (get-text-property (point-min) 'read-only))
          (should-not buffer-read-only)
          (let ((input-start (marker-position herdrel-chat--input-start)))
            (goto-char input-start)
            (insert "draft")
            (should (equal (herdrel-chat--input-text) "draft")))
          ;; Re-rendering identical items changes neither buffer nor input.
          (let ((tick (buffer-modified-tick)))
            (herdrel-chat--render-items buffer items)
            (should (= tick (buffer-modified-tick)))
            (should (equal (herdrel-chat--input-text) "draft")))
          ;; Appending an item keeps the old prefix and the input text.
          (let ((more (append items (list (list :id "a2" :kind 'agent
                                               :text "All done.")))))
            (herdrel-chat--render-items buffer more)
            (should (string-match-p "All done\\." (buffer-string)))
            (should (equal (herdrel-chat--input-text) "draft"))
            ;; Modifying the last item rewrites only that tail.
            (let ((changed (append items
                                   (list (list :id "a2" :kind 'agent
                                               :text "Final answer.")))))
              (herdrel-chat--render-items buffer changed)
              (should (string-match-p "Final answer\\." (buffer-string)))
              (should-not (string-match-p "All done\\." (buffer-string)))
              (should (equal (herdrel-chat--input-text) "draft"))
              (should (= (length herdrel-chat--item-markers) 5)))))
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-view-update-renders-status ( )
  "View updates render items and status in the header line."
  (let* ((buffer (generate-new-buffer " *herdrel-chat-view*"))
         (session (herdrel-chat-test--make-session
                   "t7"
                   :session-id "s1"
                   :state "working"
                   :model "m1"
                   :items (list (list :id "a1" :kind 'agent :text "hi")))))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (setq-local herdrel-chat--session session)
          (herdrel-chat--view-init buffer)
          (herdrel-chat--view-update buffer session)
          (should (string-match-p "\* Assistant" (buffer-string)))
          (should (string-match-p "hi" (buffer-string)))
          (should (string-match-p "test: t7" header-line-format))
          (should (string-match-p "s1" header-line-format))
          (should (string-match-p "working" header-line-format))
          (should (string-match-p "m1" header-line-format)))
      (remhash "t7" herdrel-chat--session-table)
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-refresh-fetches-fx-sessions ()
  "Follow fx sessions through machine.exec, including remote machines."
  (let* ((buffer-name " *herdrel-chat-refresh*")
         (record '(:address "box/t7" :state "live"
                   :foreground (:name "fx" :cwd "/work/repo" :pid 3469)))
         (calls nil)
         (herdrel--conn 'fake)
         (herdrel-chat-refresh-interval 2.0))
    (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
              ((symbol-function 'herdrel-terminals)
               (lambda (&rest _) (list record)))
              ((symbol-function 'pop-to-buffer) (lambda (b &rest _) b))
              ((symbol-function 'herdrel-rpc-async-request)
               (lambda (_conn method &optional params &rest args)
                 (should (eq method 'machine.exec))
                 (should (equal (plist-get params :on) "box"))
                 (let* ((argv (append (plist-get params :argv) nil))
                        (cmd (car (last argv))))
                   (push cmd calls)
                   (funcall
                    (plist-get args :success-fn)
                    (herdrel-chat-test--reply
                     0
                     (cond
                      ((string-match-p "fx sessions --live" cmd)
                       (herdrel-chat-test--fixture "fx-live.json"))
                      ((string-match-p "fx session " cmd)
                       (herdrel-chat-test--fixture "fx-detail.json"))
                      ((string-match-p "tail -n 400" cmd)
                       (herdrel-chat-test--fixture "fx-log.jsonl"))
                      (t (error "Unexpected fx command: %s" cmd)))))))))
      (let ((buffer (herdrel-chat-open-terminal "box/t7")))
        (unwind-protect
            (with-current-buffer buffer
              (let ((session herdrel-chat--session))
                ;; First snapshot fetches live sessions and detail only.
                (should (equal (mapcar (lambda (cmd)
                                         (cond
                                          ((string-match-p "fx sessions --live --all" cmd) 'live)
                                          ((string-match-p "fx session '" cmd) 'detail)
                                          ((string-match-p "tail -n 400" cmd) 'tail)))
                                       (nreverse calls))
                               '(live detail)))
                (should (cl-every (lambda (cmd)
                                    (string-match-p "cd '/work/repo' && " cmd))
                                  calls))
                (let ((text (buffer-string)))
                  (should (string-match-p "run the tests" text))
                  (should (string-match-p "All green\\." text))
                  (should (string-match-p "\*\* Tool: shell" text))
                  (should (string-match-p "WW_3BCVrqX5w" header-line-format))
                  (should (string-match-p "working" header-line-format))
                  (should (string-match-p "deepseek-flash" header-line-format)))
                ;; Working state schedules a single live poll timer.
                (should (timerp (herdrel-chat--session-poll-timer session)))
                (herdrel-chat--session-stop-live session)
                (herdrel-chat--session-live-tick session)
                (should (string-match-p "Half a sen" (buffer-string)))
                ;; A failing refresh keeps the previous rendering.
                (cl-letf (((symbol-function 'herdrel-rpc-async-request)
                           (lambda (_conn _method &optional _params &rest args)
                             (funcall (plist-get args :success-fn)
                                      (herdrel-chat-test--reply
                                       1 "" "permission denied")))))
                  (herdrel-chat-refresh)
                  (should (string-match-p "All green\\." (buffer-string)))
                  (should (string-match-p "fx sessions failed: permission denied"
                                          header-line-format)))
                (herdrel-chat--session-stop-live session)))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))
    (should-not (gethash "box/t7" herdrel-chat--session-table))))

(ert-deftest herdrel-chat-refresh-errors-clear-busy ()
  "An error in a refresh callback clears in-flight and reports the error."
  (let* ((buffer (generate-new-buffer " *herdrel-chat-error*"))
         (record '(:address "t7" :state "live"
                   :foreground (:name "fx" :cwd "/work/repo" :pid 3469)))
         (herdrel--conn 'fake))
    (unwind-protect
        (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                  ((symbol-function 'herdrel-terminals)
                   (lambda (&rest _) (list record)))
                  ((symbol-function 'pop-to-buffer) (lambda (b &rest _) b))
                  ((symbol-function 'herdrel-fx-parse-live-response)
                   (lambda (_out) (error "boom")))
                  ((symbol-function 'herdrel-rpc-async-request)
                   (lambda (_conn _method &optional _params &rest args)
                     (funcall (plist-get args :success-fn)
                              (herdrel-chat-test--reply 0 "{}")))))
          (let ((chat (herdrel-chat-open-terminal "t7")))
            (unwind-protect
                (with-current-buffer chat
                  (should-not (herdrel-chat--session-in-flight herdrel-chat--session))
                  (should (string-match-p "fx chat error: boom"
                                          header-line-format)))
              (kill-buffer chat))))
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-refresh-falls-back-to-pid-lock ()
  "Use fx's session lock when the live-session list is empty for the cwd."
  (let* ((record '(:address "t7" :state "live"
                   :foreground (:name "fx" :cwd "/Users/jixiuf" :pid 3469)))
         (calls nil)
         (herdrel--conn 'fake))
    (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
              ((symbol-function 'herdrel-terminals)
               (lambda (&rest _) (list record)))
              ((symbol-function 'pop-to-buffer) (lambda (b &rest _) b))
              ((symbol-function 'herdrel-rpc-async-request)
               (lambda (_conn _method &optional params &rest args)
                 (let* ((argv (append (plist-get params :argv) nil))
                        (cmd (car (last argv))))
                   (push cmd calls)
                   (funcall
                    (plist-get args :success-fn)
                    (herdrel-chat-test--reply
                     0
                     (cond
                      ((string-match-p "fx sessions --live" cmd)
                       "{\"kind\":\"live_sessions\",\"count\":0,\"sessions\":[]}")
                      ((string-match-p "/sessions/v2.*/lock" cmd)
                       "WW_3BCVrqX5w\n")
                      ((string-match-p "fx session " cmd)
                       (herdrel-chat-test--fixture "fx-detail.json"))
                      ((string-match-p "tail -n 400" cmd)
                       (herdrel-chat-test--fixture "fx-log.jsonl"))
                      (t (error "Unexpected fx command: %s" cmd)))))))))
      (let ((chat (herdrel-chat-open-terminal "t7")))
        (unwind-protect
            (with-current-buffer chat
              (let ((session herdrel-chat--session))
                (should (string-match-p "All green\\." (buffer-string)))
                (should (equal (herdrel-chat--session-session-id session)
                               "WW_3BCVrqX5w"))
                (should (equal (plist-get (herdrel-chat--session-ref session) :id)
                               "WW_3BCVrqX5w"))
                (should (equal (plist-get (herdrel-chat--session-ref session) :state)
                               "unknown"))
                (should (equal (mapcar (lambda (cmd)
                                         (cond
                                          ((string-match-p "fx sessions --live" cmd) 'live)
                                          ((string-match-p "/sessions/v2.*/lock" cmd) 'lock)
                                          ((string-match-p "fx session " cmd) 'detail)
                                          ((string-match-p "tail -n 400" cmd) 'tail)))
                                       (nreverse calls))
                               '(live live lock detail)))
                (herdrel-chat--session-stop-live session)
                (herdrel-chat--session-live-tick session)
                (should (string-match-p "Half a sen" (buffer-string)))))
          (kill-buffer chat))))))

(ert-deftest herdrel-chat-empty-fx-session-shows-empty-chat ()
  "A fresh fx terminal with no session yet opens an empty, usable chat."
  (let* ((record '(:address "t7" :state "live"
                   :foreground (:name "fx" :cwd "/Users/jixiuf/vmacs"
                                 :pid 3469)))
         (calls 0)
         (herdrel--conn 'fake))
    (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
              ((symbol-function 'herdrel-terminals)
               (lambda (&rest _) (list record)))
              ((symbol-function 'pop-to-buffer) (lambda (b &rest _) b))
              ((symbol-function 'herdrel-rpc-async-request)
               (lambda (_conn _method &optional params &rest args)
                 (let ((cmd (car (last (append (plist-get params :argv) nil)))))
                   (when (string-match-p "fx sessions --live" cmd)
                     (setq calls (1+ calls)))
                   (funcall
                    (plist-get args :success-fn)
                    (herdrel-chat-test--reply
                     0
                     (cond
                      ((string-match-p "fx sessions --live" cmd)
                       "{\"kind\":\"live_sessions\",\"count\":0,\"sessions\":[]}")
                      ((string-match-p "/sessions/v2.*/lock" cmd) "")
                      (t (error "Unexpected fx command: %s" cmd)))))))))
      (let ((chat (herdrel-chat-open-terminal "t7")))
        (unwind-protect
            (with-current-buffer chat
              (let ((session herdrel-chat--session))
                (should (equal calls 2))
                (should (herdrel-chat--session-no-session session))
                (should-not (herdrel-chat--session-last-error session))
                (should-not (string-match-p "Waiting for a live fx session"
                                            (buffer-string)))
                (should (string-match-p "no session yet" header-line-format))
                (should (equal (buffer-string) "* ❯ "))
                (should-not (timerp (herdrel-chat--session-poll-timer
                                     session)))
                (should-not (timerp (herdrel-chat--session-debounce-timer
                                     session)))))
          (herdrel-chat--session-cancel-all-timers
           (with-current-buffer chat herdrel-chat--session))
          (kill-buffer chat))))))

(ert-deftest herdrel-chat-empty-fx-terminal-does-not-reuse-other-session ()
  "A fresh fx terminal in the same directory does not show another pid's chat."
  (let* ((record '(:address "t7" :state "live"
                   :foreground (:name "fx" :cwd "/work/repo" :pid 9999)))
         (live-json (concat
                     "{\"kind\":\"live_sessions\",\"count\":1,\"sessions\":[{"
                     "\"id\":\"other\",\"title\":\"other\","
                     "\"workspace_root\":\"/work/repo\","
                     "\"saved_model\":\"m\",\"state\":\"idle\","
                     "\"pid\":3469,\"created_at_ms\":1,\"updated_at_ms\":2,"
                     "\"agents\":[]}]}"))
         (herdrel--conn 'fake))
    (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
              ((symbol-function 'herdrel-terminals)
               (lambda (&rest _) (list record)))
              ((symbol-function 'pop-to-buffer) (lambda (b &rest _) b))
              ((symbol-function 'herdrel-rpc-async-request)
               (lambda (_conn _method &optional params &rest args)
                 (let ((cmd (car (last (append (plist-get params :argv) nil)))))
                   (funcall
                    (plist-get args :success-fn)
                    (herdrel-chat-test--reply
                     0
                     (cond
                      ((string-match-p "fx sessions --live" cmd) live-json)
                      (t (error "Unexpected fx command: %s" cmd)))))))))
      (let ((chat (herdrel-chat-open-terminal "t7")))
        (unwind-protect
            (with-current-buffer chat
              (let ((session herdrel-chat--session))
                (should (herdrel-chat--session-no-session session))
                (should-not (herdrel-chat--session-session-id session))
                (should-not (string-match-p "other" (buffer-string)))
                (should (string-match-p "no session yet" header-line-format))))
          (herdrel-chat--session-cancel-all-timers
           (with-current-buffer chat herdrel-chat--session))
          (kill-buffer chat))))))

(ert-deftest herdrel-chat-ctrl-c-dispatches-by-context ()
  "C-c C-c toggles on choice lines and sends otherwise."
  (let ((toggled nil)
        (sent nil))
    (cl-letf (((symbol-function 'herdrel-chat-toggle-choice)
               (lambda (number) (setq toggled number)))
              ((symbol-function 'herdrel-chat-send)
               (lambda () (setq sent t))))
      (with-temp-buffer
        (herdrel-chat-mode)
        (insert "- [ ] [1] staging\n")
        (add-text-properties (point-min) (point-max)
                             '(herdrel-chat-choice 1))
        (goto-char (point-min))
        (herdrel-chat-ctrl-c-ctrl-c)
        (should (eql toggled 1))
        (should-not sent))
      (with-temp-buffer
        (herdrel-chat-mode)
        (herdrel-chat--view-init (current-buffer))
        (goto-char (marker-position herdrel-chat--input-start))
        (should (eq (key-binding (kbd "C-c C-c"))
                    #'herdrel-chat-ctrl-c-ctrl-c))
        (herdrel-chat-ctrl-c-ctrl-c)
        (should sent)))))

(ert-deftest herdrel-chat-space-input-fallback ()
  "SPC in the editable input area inserts a space, even on checkbox-like text."
  (let ((buffer (generate-new-buffer " *herdrel-chat-space*")))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (herdrel-chat--view-init buffer)
          (goto-char (marker-position herdrel-chat--input-start))
          (call-interactively (key-binding (kbd "SPC")))
          (should (equal (herdrel-chat--input-text) " "))
          (herdrel-chat-clear-input)
          (goto-char (marker-position herdrel-chat--input-start))
          (insert "hello\n- [ ] [1] test")
          (goto-char (point-max))
          (should-not (herdrel-chat--choice-number-at-point))
          (let ((last-command-event ?\s))
            (herdrel-chat-space))
          (should (equal (herdrel-chat--input-text)
                         "hello\n- [ ] [1] test ")))
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-reset-sessions-clears-table ()
  "Explicit session reset clears cached sessions without relying on load."
  (let ((saved herdrel-chat--session-table))
    (unwind-protect
        (progn
          (setq herdrel-chat--session-table (make-hash-table :test #'equal))
          (puthash "t-reset" (herdrel-chat--make-session :address "t-reset")
                   herdrel-chat--session-table)
          (herdrel-chat-reset-sessions)
          (should-not (gethash "t-reset" herdrel-chat--session-table)))
      (setq herdrel-chat--session-table saved))))

(ert-deftest herdrel-chat-shell-command-quoting ()
  "Quote paths for the login shell wrapper."
  (should (equal (herdrel-agent-backend-shell-quote "/a b/it's")
                 "'/a b/it'\\''s'"))
  (should (equal (herdrel-agent-backend-login-argv "/work" "fx sessions")
                 (list "sh" "-c"
                       "exec \"${SHELL:-/bin/sh}\" -lc \"$1\" </dev/null"
                       "sh" "cd '/work' && fx sessions")))
  (should (equal (car (last (herdrel-agent-backend-login-argv
                             nil "fx sessions")))
                 "fx sessions")))

(ert-deftest herdrel-chat-open-checks-terminal ()
  "Open a chat buffer for supported terminals and reject others."
  (let ((record '(:address "t7" :state "live"
                  :foreground (:name "fx" :cwd "/work" :pid 12)))
        (shell '(:address "t8" :state "live"
                 :foreground (:name "zsh" :cwd "/work"))))
    (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
              ((symbol-function 'herdrel-terminals)
               (lambda (&rest args)
                 (if (equal (plist-get args :address) "t8")
                     (list shell)
                   (list record))))
              ((symbol-function 'pop-to-buffer) (lambda (buffer &rest _) buffer))
              ((symbol-function 'herdrel-chat--session-refresh)
               (lambda (_session &optional _delay) nil))
              ((symbol-function 'herdrel-chat--session-force-refresh)
               (lambda (_session) nil)))
      (let ((buffer (herdrel-chat-open-terminal "t7")))
        (unwind-protect
            (with-current-buffer buffer
              (should (derived-mode-p 'herdrel-chat-mode))
              (should-not buffer-read-only)
              (should (equal herdrel-chat--address "t7"))
              (should (markerp herdrel-chat--input-start))
              (should (markerp herdrel-chat--transcript-end)))
          (kill-buffer buffer)))
      (should-error (herdrel-chat-open-terminal "t8") :type 'user-error))))

(ert-deftest herdrel-chat-open-honors-display-setting ()
  "Chat views honor `herdrel-open-terminal-display' when opened."
  (let ((record '(:address "t7" :state "live"
                  :foreground (:name "fx" :cwd "/work" :pid 12)))
        (actions nil))
    (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
              ((symbol-function 'herdrel-terminals)
               (lambda (&rest _args) (list record)))
              ((symbol-function 'pop-to-buffer)
               (lambda (buffer &optional action)
                 (push action actions)
                 buffer))
              ((symbol-function 'herdrel-chat--session-refresh)
               (lambda (_session &optional _delay) nil))
              ((symbol-function 'herdrel-chat--session-force-refresh)
               (lambda (_session) nil)))
      (let ((herdrel-open-terminal-display 'default))
        (let ((buffer (herdrel-chat-open-terminal "t7")))
          (unwind-protect
              (should (null (car actions)))
            (kill-buffer buffer))))
      (let ((herdrel-open-terminal-display 'same-window))
        (let ((buffer (herdrel-chat-open-terminal "t7")))
          (unwind-protect
              (should (equal (car actions)
                             '((display-buffer-reuse-window
                                display-buffer-same-window
                                display-buffer-use-some-window)
                               (reusable-frames . visible))))
            (kill-buffer buffer)))))))

(ert-deftest herdrel-chat-open-syncs-default-directory ()
  "Chat buffers follow the terminal working directory."
  (let ((dir (file-name-as-directory
              (make-temp-file "herdrel-chat-cwd-" t)))
        (record nil))
    (unwind-protect
        (progn
          (setq record (list :address "t7" :state "live"
                             :foreground (list :name "fx"
                                               :cwd (directory-file-name dir)
                                               :pid 12)))
          (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                    ((symbol-function 'herdrel-terminals)
                     (lambda (&rest _args) (list record)))
                    ((symbol-function 'pop-to-buffer)
                     (lambda (buffer &optional _action) buffer))
                    ((symbol-function 'herdrel-chat--session-refresh)
                     (lambda (_session &optional _delay) nil))
                    ((symbol-function 'herdrel-chat--session-force-refresh)
                     (lambda (_session) nil)))
            (let ((buffer (herdrel-chat-open-terminal "t7")))
              (unwind-protect
                  (with-current-buffer buffer
                    (should (equal default-directory dir)))
                (kill-buffer buffer)))))
      (delete-directory dir t))))

(ert-deftest herdrel-chat-slash-new-starts-sibling-session ()
  "Sending /new starts a sibling session with the same context."
  (let* ((buffer (generate-new-buffer " *herdrel-chat-new*"))
         (session (herdrel-chat-test--make-session
                   "t7" :machine "devbox" :cwd "/srv/app"))
         (calls nil)
         (killed nil))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (setq-local herdrel-chat--session session)
          (setq-local herdrel-chat--address "t7")
          (herdrel-chat--view-init buffer)
          (herdrel-chat--view-register buffer session)
          (goto-char (marker-position herdrel-chat--input-start))
          (insert "/new")
          (cl-letf (((symbol-function 'herdrel-terminals)
                     (lambda (&rest args)
                       (when (equal (plist-get args :address) "t7")
                         (list (list :address "t7" :group "ops")))))
                    ((symbol-function 'herdrel-terminal-field)
                     (lambda (_record field)
                       (when (eq field 'group) "ops")))
                    ((symbol-function 'herdrel-agent-new)
                     (lambda (&rest args)
                       (push args calls)
                       "t8"))
                    ((symbol-function 'herdrel-kill-terminal)
                     (lambda (address) (push address killed))))
            (herdrel-chat-send))
          (should (equal (nreverse calls)
                         '(("test" "devbox" "/srv/app" "ops"))))
          (should-not killed)
          (should (equal (herdrel-chat--input-text) ""))
          (should-not (herdrel-chat--session-sending session)))
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-slash-new-kills-old-buffer ()
  "By default /new kills the previous chat buffer after opening the new one."
  (let* ((original (current-buffer))
         (old (generate-new-buffer " *herdrel-chat-new-old*"))
         (new (generate-new-buffer " *herdrel-chat-new-result*"))
         (session (herdrel-chat-test--make-session "t7")))
    (unwind-protect
        (progn
          (set-buffer old)
          (herdrel-chat-mode)
          (setq-local herdrel-chat--session session)
          (setq-local herdrel-chat--address "t7")
          (herdrel-chat--view-init old)
          (herdrel-chat--view-register old session)
          (goto-char (marker-position herdrel-chat--input-start))
          (insert "/new")
          (cl-letf (((symbol-function 'herdrel-terminals)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'herdrel-agent-new)
                     (lambda (&rest _args)
                       (set-buffer new)
                       "t8")))
            (herdrel-chat-send))
          (should-not (buffer-live-p old))
          (should (eq (current-buffer) new)))
      (set-buffer original)
      (when (buffer-live-p old) (kill-buffer old))
      (when (buffer-live-p new) (kill-buffer new)))))

(ert-deftest herdrel-chat-slash-new-can-keep-old-buffer ()
  "Setting `herdrel-chat-kill-old-buffer' to nil keeps the old chat."
  (let* ((original (current-buffer))
         (old (generate-new-buffer " *herdrel-chat-new-keep*"))
         (new (generate-new-buffer " *herdrel-chat-new-result*"))
         (herdrel-chat-kill-old-buffer nil)
         (session (herdrel-chat-test--make-session "t7")))
    (unwind-protect
        (progn
          (set-buffer old)
          (herdrel-chat-mode)
          (setq-local herdrel-chat--session session)
          (setq-local herdrel-chat--address "t7")
          (herdrel-chat--view-init old)
          (herdrel-chat--view-register old session)
          (goto-char (marker-position herdrel-chat--input-start))
          (insert "/new")
          (cl-letf (((symbol-function 'herdrel-terminals)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'herdrel-agent-new)
                     (lambda (&rest _args)
                       (set-buffer new)
                       "t8")))
            (herdrel-chat-send))
          (should (buffer-live-p old))
          (should (eq (current-buffer) new)))
      (set-buffer original)
      (when (buffer-live-p old) (kill-buffer old))
      (when (buffer-live-p new) (kill-buffer new)))))

(ert-deftest herdrel-chat-slash-new-can-kill-old-terminal ()
  "Setting `herdrel-chat-kill-old-terminal' terminates the old terminal."
  (let* ((buffer (generate-new-buffer " *herdrel-chat-new-kill-term*"))
         (herdrel-chat-kill-old-buffer nil)
         (herdrel-chat-kill-old-terminal t)
         (session (herdrel-chat-test--make-session "t7"))
         (killed nil))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (setq-local herdrel-chat--session session)
          (setq-local herdrel-chat--address "t7")
          (herdrel-chat--view-init buffer)
          (herdrel-chat--view-register buffer session)
          (goto-char (marker-position herdrel-chat--input-start))
          (insert "/new")
          (cl-letf (((symbol-function 'herdrel-terminals)
                     (lambda (&rest args)
                       (when (equal (plist-get args :address) "t7")
                         (list (list :address "t7" :state "live")))))
                    ((symbol-function 'herdrel-agent-new)
                     (lambda (&rest _args) "t8"))
                    ((symbol-function 'herdrel-kill-terminal)
                     (lambda (address) (push address killed))))
            (herdrel-chat-send))
          (should (equal killed '("t7"))))
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-slash-new-restores-input-on-error ()
  "A failed /new restores the input for retry."
  (let* ((buffer (generate-new-buffer " *herdrel-chat-new-error*"))
         (session (herdrel-chat-test--make-session "t7")))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (setq-local herdrel-chat--session session)
          (setq-local herdrel-chat--address "t7")
          (herdrel-chat--view-init buffer)
          (herdrel-chat--view-register buffer session)
          (goto-char (marker-position herdrel-chat--input-start))
          (insert "/new")
          (cl-letf (((symbol-function 'herdrel-terminals)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'herdrel-agent-new)
                     (lambda (&rest _args)
                       (error "boom"))))
            (should-error (herdrel-chat-send) :type 'user-error))
          (should (equal (herdrel-chat--input-text) "/new"))
          (should (string-match-p "New session failed: boom"
                                  (herdrel-chat--session-last-error session))))
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-send-and-input-protection ()
  "Send asynchronously, restore on rejection, and verify ambiguous sends."
  (let* ((buffer (generate-new-buffer " *herdrel-chat-send*"))
         (initial-items (list (list :id "u1" :kind 'user :text "hello")))
         (sent-calls nil)
         (fetch-calls nil)
         (session (herdrel-chat-test--make-session
                   "t7"
                   :session-id "s1"
                   :state "idle"
                   :items initial-items)))
    (setf (herdrel-chat--session-spec session)
          (list :fetch (lambda (_ctx cb)
                         (push cb fetch-calls))
                :send (lambda (_ctx text on-success on-error on-timeout)
                        (push (list text on-success on-error on-timeout)
                              sent-calls))))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (setq-local herdrel-chat--session session)
          (setq-local herdrel-chat--address "t7")
          (herdrel-chat--view-init buffer)
          (herdrel-chat--render-items buffer initial-items)
          (herdrel-chat--view-register buffer session)
          ;; Empty input is rejected.
          (should-error (herdrel-chat-send) :type 'user-error)
          ;; Prompt/transcript protection does not block typing.
          (goto-char (marker-position herdrel-chat--input-start))
          (insert "continue\nwith tests\n")
          (should (equal (herdrel-chat--input-text) "continue\nwith tests\n"))
          (herdrel-chat-send)
          (should (equal (nth 0 (car sent-calls))
                         "continue\nwith tests"))
          ;; The input is cleared immediately while delivery is pending.
          (should (equal (herdrel-chat--input-text) ""))
          (should (herdrel-chat--session-sending session))
          (should (string-match-p "send: pending" header-line-format))
          ;; A second submission is refused while the first is pending.
          (goto-char (marker-position herdrel-chat--input-start))
          (insert "next")
          (should-error (herdrel-chat-send) :type 'user-error)
          (should (equal (herdrel-chat--input-text) "next"))
          (herdrel-chat-clear-input)
          ;; Success clears the pending send even when the callback runs
          ;; outside the chat buffer.
          (with-temp-buffer
            (funcall (nth 1 (car sent-calls)) (list :turn 2)))
          (should-not (herdrel-chat--session-sending session))
          (should-not (string-match-p "send: pending" header-line-format))
          ;; Definite rejection restores the input.
          (goto-char (marker-position herdrel-chat--input-start))
          (insert "retry me")
          (herdrel-chat-send)
          (should (equal (herdrel-chat--input-text) ""))
          (funcall (nth 2 (car sent-calls))
                   (list :code -32600 :message "terminal is blocked"))
          (should (equal (herdrel-chat--input-text) "retry me"))
          (should-not (herdrel-chat--session-sending session))
          (should (string-match-p "Send failed: terminal is blocked"
                                  (herdrel-chat--session-last-error session)))
          ;; Timeout is ambiguous: input stays cleared until a fresh snapshot
          ;; confirms it is absent; then it is restored once.
          (herdrel-chat-clear-input)
          (goto-char (marker-position herdrel-chat--input-start))
          (insert "ambiguous text")
          (herdrel-chat-send)
          (funcall (nth 3 (car sent-calls)))
          (should (eq (plist-get (herdrel-chat--session-sending session) :state)
                      'verifying))
          (should (equal (herdrel-chat--input-text) ""))
          (should (string-match-p "send: verifying" header-line-format))
          (should fetch-calls)
          (funcall (pop fetch-calls)
                   (list :ok t :session-id "s1" :state "idle"
                         :items initial-items))
          (should (equal (herdrel-chat--input-text) "ambiguous text"))
          (should-not (herdrel-chat--session-sending session))
          (should (string-match-p "timed out"
                                  (herdrel-chat--session-last-error session)))
          ;; A timed-out send that appears in the transcript is confirmed,
          ;; not restored.
          (herdrel-chat-clear-input)
          (goto-char (marker-position herdrel-chat--input-start))
          (insert "confirmed text")
          (herdrel-chat-send)
          (funcall (nth 3 (car sent-calls)))
          (should (eq (plist-get (herdrel-chat--session-sending session) :state)
                      'verifying))
          (should fetch-calls)
          (funcall (pop fetch-calls)
                   (list :ok t :session-id "s1" :state "idle"
                         :items (append initial-items
                                        (list (list :id "u2" :kind 'user
                                                    :text "confirmed text")
                                              (list :id "a2" :kind 'agent
                                                    :text "ack")))))
          (should (equal (herdrel-chat--input-text) ""))
          (should-not (herdrel-chat--session-sending session))
          (should-not (herdrel-chat--session-last-error session))
          ;; A fresh transcript also clears a pending send whose RPC
          ;; callback has not arrived.
          (goto-char (marker-position herdrel-chat--input-start))
          (insert "transcript only")
          (herdrel-chat-send)
          (should (string-match-p "send: pending" header-line-format))
          (herdrel-chat-test--complete-fetch
           session
           (list :ok t :session-id "s1" :state "idle"
                 :items (append initial-items
                                (list (list :id "u2" :kind 'user
                                            :text "confirmed text")
                                      (list :id "a2" :kind 'agent
                                            :text "ack")
                                      (list :id "u3" :kind 'user
                                            :text "transcript only")
                                      (list :id "a3" :kind 'agent
                                            :text "done")))))
          (should-not (herdrel-chat--session-sending session))
          (should-not (string-match-p "send: pending" header-line-format))
          ;; A late success callback for the cleared send is ignored.
          (funcall (nth 1 (car sent-calls)) (list :turn 4))
          (should-not (herdrel-chat--session-sending session))
          ;; Keys are inherited normally in the editable input area.
          (should (eq (lookup-key herdrel-chat-mode-map (kbd "C-c C-c"))
                      #'herdrel-chat-ctrl-c-ctrl-c))
          (should (eq (lookup-key herdrel-chat-mode-map
                                  [remap revert-buffer])
                      #'herdrel-chat-refresh))
          (should-not (lookup-key herdrel-chat-mode-map (kbd "g")))
          (should-not (lookup-key herdrel-chat-mode-map (kbd "q"))))
      (herdrel-chat--session-cancel-all-timers session)
      (remhash "t7" herdrel-chat--session-table)
      (kill-buffer buffer))))

(ert-deftest herdrel-agent-backend-open-close-lifecycle ()
  "Backend :open and :close receive the session context around its lifetime."
  (let* ((address "t-lifecycle")
         (record (list :address address :state "live"
                       :foreground (list :name "fake-agent" :cwd "/fake" :pid 42)))
         (events nil)
         (buffer-name (format "*herdrel-chat: %s*" address))
         (old-backends herdrel-agent-backends)
         (herdrel--conn 'fake))
    (let ((spec (list
                 :match (lambda (rec) (equal (plist-get rec :address) address))
                 :fetch (lambda (_ctx cb)
                          (funcall cb (list :ok t :state "idle"
                                            :items nil)))
                 :open (lambda (ctx) (push (list :open (plist-get ctx :address))
                                           events))
                 :close (lambda (ctx) (push (list :close (plist-get ctx :address))
                                            events)))))
      (herdrel-agent-backend-register "lifecycle-agent" spec)
      (unwind-protect
          (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                    ((symbol-function 'herdrel-terminals)
                     (lambda (&rest _) (list record)))
                    ((symbol-function 'pop-to-buffer) (lambda (b &rest _) b)))
            (let ((chat (herdrel-chat-open-terminal address)))
              (should (equal (nreverse events) '( (:open "t-lifecycle") )))
              (kill-buffer chat)
              (should (equal (nreverse events)
                             '((:open "t-lifecycle")
                               (:close "t-lifecycle"))))))
        (setq herdrel-agent-backends old-backends)
        (remhash address herdrel-chat--session-table)
        (when (get-buffer buffer-name)
          (kill-buffer buffer-name))))))

(ert-deftest herdrel-chat-events-and-live-polling ()
  "Core events drive snapshots; short polling only runs while working."
  (let* ((state (list :state "idle"
                      :items (list (list :id "a1" :kind 'agent :text "finished"))))
         (live-calls 0)
         (fetch-calls 0)
         (buffer (generate-new-buffer " *herdrel-chat-events*"))
         (record '(:address "t9" :state "live"
                   :foreground (:name "fake-agent" :cwd "/fake" :pid 42)))
         (herdrel--state 'fake-core-state)
         (old-backends herdrel-agent-backends))
    (let ((spec (list
                 :match (lambda (rec) (equal (plist-get rec :address) "t9"))
                 :fetch (lambda (_ctx cb)
                          (setq fetch-calls (1+ fetch-calls))
                          (funcall cb
                                   (list :ok t
                                         :session-id "fake-1"
                                         :state (plist-get state :state)
                                         :model "fake-model"
                                        
                                         :items (plist-get state :items))))
                 :live (lambda (_ctx cb)
                         (setq live-calls (1+ live-calls))
                         (funcall cb
                                  (list :ok t
                                        :turn 2
                                        :items (list (list :id "live1" :kind 'agent
                                                           :text "streaming"))
                                        :finished nil)))
                 :on-core-event (lambda (_ctx event)
                                  (when (equal (plist-get event :type) "status")
                                    (list :refresh t)))
                 :capabilities '(:live-poll t))))
      (herdrel-agent-backend-register "fake-agent" spec)
      (unwind-protect
          (progn
            (let ((session (herdrel-chat--session-for-terminal "t9" record)))
              (with-current-buffer buffer
                (herdrel-chat-mode)
                (setq-local herdrel-chat--address "t9")
                (setq-local herdrel-chat--session session)
                (herdrel-chat--view-init buffer)
                (herdrel-chat--view-register buffer session)
                (herdrel-chat--session-refresh session))
              (should (= fetch-calls 1))
              (should (string-match-p "finished" (herdrel-chat-test--text buffer)))
              ;; Idle sessions have no poll timer.
              (should-not (herdrel-chat--session-poll-timer session))
              ;; A Core status event refreshes and starts live polling.
              (setf (plist-get state :state) "working")
              (let ((herdrel-chat-refresh-debounce 0))
                (herdrel-chat--on-core-state
                 herdrel--state 'event
                 (list :type "status" :terminal "t9" :_record record)))
              (should (= fetch-calls 2))
              (should (timerp (herdrel-chat--session-poll-timer session)))
              (herdrel-chat--session-stop-live session)
              (herdrel-chat--session-live-tick session)
              (should (= live-calls 1))
              (should (string-match-p "streaming" (herdrel-chat-test--text buffer)))
              (should (timerp (herdrel-chat--session-poll-timer session)))
              ;; Idle event stops polling and refreshes the finished turn.
              (setf (plist-get state :state) "idle"
                    (plist-get state :items)
                    (list (list :id "a1" :kind 'agent :text "finished")
                          (list :id "live1" :kind 'agent :text "streaming")))
              (let ((herdrel-chat-refresh-debounce 0))
                (herdrel-chat--on-core-state
                 herdrel--state 'event
                 (list :type "status" :terminal "t9" :_record record)))
              (should-not (herdrel-chat--session-poll-timer session))
              (should (= fetch-calls 3))
              (should (string-match-p "streaming" (herdrel-chat-test--text buffer)))))
        (setq herdrel-agent-backends old-backends)
        (remhash "t9" herdrel-chat--session-table)
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest herdrel-chat-seen-sync-timing ()
  "Mark a chat terminal seen only when fresh content is visibly shown."
  (let* ((buffer (generate-new-buffer " *herdrel-chat-seen*"))
         (address "t-seen")
         (state (herdrel-state-create))
         (record (list :address address :state "live" :turn 3
                       :status (list :state "done")
                       :labels (list :herdr.seen "2")))
         (visible t)
         (labels-calls nil)
         (session (herdrel-chat-test--make-session
                   address :session-id "s1" :state "idle"
                   :items (list (list :id "a1" :kind 'agent :text "done"))))
         (herdrel--state state)
         (herdrel--conn 'fake)
         (old-hooks herdrel-seen-visible-functions))
    (puthash address record (herdrel-state-terminals state))
    (unwind-protect
        (progn
          (setf (herdrel-chat--session-loaded session) t
                (herdrel-chat--session-stale session) nil)
          (with-current-buffer buffer
            (herdrel-chat-mode)
            (setq-local herdrel-chat--address address)
            (setq-local herdrel-chat--session session)
            (herdrel-chat--view-init buffer)
            (herdrel-chat--view-register buffer session)
            (herdrel-chat--view-update buffer session)
            (should (string-match-p "core: done#3" header-line-format))
            (should (string-match-p "test: idle" header-line-format))
            (let ((pos (string-match "core: done#3" header-line-format)))
              (should (eq (get-text-property pos 'face header-line-format)
                          'herdrel-status-done))))
          (cl-letf (((symbol-function 'herdrel-connected-p) (lambda () t))
                    ((symbol-function 'herdrel--buffer-visible-in-focused-frame-p)
                     (lambda (_buf) visible))
                    ((symbol-function 'herdrel-rpc-async-request)
                     (lambda (_conn method params &rest _args)
                       (should (eq method 'terminal.label))
                       (push (plist-get params :labels) labels-calls))))
            ;; Hidden chat does not mark seen.
            (setq visible nil)
            (herdrel-chat--maybe-mark-seen-for-session session)
            (should-not labels-calls)
            ;; Stale content does not mark seen.
            (setq visible t)
            (setf (herdrel-chat--session-stale session) t)
            (herdrel-chat--maybe-mark-seen-for-session session)
            (should-not labels-calls)
            ;; Fresh visible settled content marks seen.
            (setf (herdrel-chat--session-stale session) nil)
            (herdrel-chat--maybe-mark-seen-for-session session)
            (should (equal (car labels-calls) '(:herdr.seen "3")))
            ;; The same turn is written at most once.
            (herdrel-chat--maybe-mark-seen-for-session session)
            (should (= (length labels-calls) 1))
            ;; The labels event updates the header Core status.
            (let ((updated (copy-sequence record)))
              (setq updated (plist-put updated :labels (list :herdr.seen "3")))
              (puthash address updated (herdrel-state-terminals state))
              (herdrel-chat--session-notify session)
              (with-current-buffer buffer
                (should (string-match-p "core: idle" header-line-format))
                (should-not (string-match-p "test: idle"
                                            header-line-format))))
            ;; Working status does not mark the active turn seen.
            (let ((working (copy-sequence record)))
              (setq working (plist-put working :turn 4))
              (setq working (plist-put working :status (list :state "working")))
              (setq working (plist-put working :labels (list :herdr.seen "3")))
              (puthash address working (herdrel-state-terminals state))
              (herdrel-chat--maybe-mark-seen-for-session session)
              (should (= (length labels-calls) 1)))
            ;; A status event makes rendered content stale until fetch succeeds.
            (let ((done (copy-sequence record))
                  (herdrel-chat-refresh-debounce 10))
              (setq done (plist-put done :turn 4))
              (setq done (plist-put done :status (list :state "done")))
              (setq done (plist-put done :labels (list :herdr.seen "3")))
              (puthash address done (herdrel-state-terminals state))
              (herdrel-chat--on-core-state
               state 'event
               (list :type "status" :terminal address :_record done))
              (should (herdrel-chat--session-stale session))
              (should-not (herdrel-chat--session-fresh-p session))
              (herdrel-chat--maybe-mark-seen-for-session session)
              (should (= (length labels-calls) 1))
              (herdrel-chat--session-cancel-all-timers session))
            ;; A failed fetch keeps the session stale and does not mark seen.
            (setf (herdrel-chat--session-generation session) 7
                  (herdrel-chat--session-in-flight session) t
                  (herdrel-chat--session-stale session) nil)
            (herdrel-chat--handle-fetch session 7 (list :error "boom"))
            (should (herdrel-chat--session-stale session))
            (herdrel-chat--maybe-mark-seen-for-session session)
            (should (= (length labels-calls) 1))
            ;; Focus/window hook marks fresh visible chat views through
            ;; the registered visible-seen source.
            (setf (herdrel-chat--session-last-error session) nil
                  (herdrel-chat--session-stale session) nil)
            (add-hook 'herdrel-seen-visible-functions
                      #'herdrel-chat--check-visible-seen)
            (herdrel--check-visible-seen)
            (should (= (length labels-calls) 2))
            (should (equal (car labels-calls) '(:herdr.seen "4")))))
      (setq herdrel-seen-visible-functions old-hooks)
      (herdrel-chat--session-cancel-all-timers session)
      (remhash address herdrel-chat--session-table)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest herdrel-chat-catches-up-missing-final-turn ()
  "Show live turns while working and retry when detail lags behind."
  (let* ((buffer (generate-new-buffer " *herdrel-chat-catchup*"))
         (address "t-catchup")
         (finished (list (list :id "u1" :kind 'user :text "first Q")
                         (list :id "a1" :kind 'agent :text "first")
                         (list :id "u2" :kind 'user :text "second Q")
                         (list :id "a2" :kind 'agent :text "second")))
         (live (list (list :id "u3" :kind 'user :text "third Q")
                     (list :id "live3" :kind 'agent :text "Half final")))
         (final (append finished
                        (list (list :id "u3" :kind 'user :text "third Q")
                              (list :id "final3" :kind 'agent
                                    :text "Final answer."))))
         (session (herdrel-chat-test--make-session
                   address :session-id "s1" :state "working"
                   :items finished)))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (setq-local herdrel-chat--address address)
          (setq-local herdrel-chat--session session)
          (herdrel-chat--view-init buffer)
          (herdrel-chat--view-register buffer session)
          ;; The live turn number equals the committed turn count in fx;
          ;; live must still be shown while the session is active.
          (herdrel-chat-test--complete-fetch
           session
           (list :ok t :session-id "s1" :state "working"
                 :items finished))
          (setf (herdrel-chat--session-live-turn session) 3
                (herdrel-chat--session-live-items session) live
                (herdrel-chat--session-items session)
                (herdrel-chat--session-combine-items session))
          (herdrel-chat--session-notify session)
          (should (string-match-p "Half final" (buffer-string)))
          ;; Completion detail arrives before turn 3 is committed.
          (herdrel-chat-test--complete-fetch
           session
           (list :ok t :session-id "s1" :state "idle"
                 :items finished))
          (should (string-match-p "Half final" (buffer-string)))
          (should (equal (herdrel-chat--session-finished-turn session) 3))
          (should-not (herdrel-chat--session-fresh-p session))
          (should (timerp (herdrel-chat--session-debounce-timer session)))
          (herdrel-chat--session-cancel-all-timers session)
          ;; Catch-up detail now includes the committed turn.
          (herdrel-chat-test--complete-fetch
           session
           (list :ok t :session-id "s1" :state "idle"
                 :items final))
          (should (string-match-p "Final answer\\." (buffer-string)))
          (should-not (string-match-p "Half final" (buffer-string)))
          (should-not (herdrel-chat--session-finished-turn session))
          (should (herdrel-chat--session-fresh-p session))
          ;; A completion event's verification refresh keeps content stale
          ;; until the verification fetch completes.
          (setf (herdrel-chat--session-verify-needed session) t)
          (herdrel-chat-test--complete-fetch
           session
           (list :ok t :session-id "s1" :state "idle"
                 :items final))
          (should (herdrel-chat--session-stale session))
          (should-not (herdrel-chat--session-verify-needed session))
          (should (timerp (herdrel-chat--session-debounce-timer session)))
          (herdrel-chat--session-cancel-all-timers session)
          (setf (herdrel-chat--session-verify-pending session) nil)
          (herdrel-chat-test--complete-fetch
           session
           (list :ok t :session-id "s1" :state "idle"
                 :items final))
          (should (herdrel-chat--session-fresh-p session)))
      (herdrel-chat--session-cancel-all-timers session)
      (remhash address herdrel-chat--session-table)
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-parses-blocked-question ()
  "Parse fx blocked question and permission status messages."
  (let ((q (herdrel-fx-parse-blocked-message
            "Q1 of 3: Which branch? [1] main [2] dev [3] Other (free text)")))
    (should (equal (plist-get q :place) '(1 3)))
    (should (equal (plist-get q :prompt) "Which branch?"))
    (should (equal (mapcar (lambda (o) (plist-get o :number))
                           (plist-get q :options))
                   '(1 2 3)))
    (should (equal (mapcar (lambda (o) (plist-get o :label))
                           (plist-get q :options))
                   '("main" "dev" "Other (free text)")))
    (should (plist-get (nth 2 (plist-get q :options)) :freeform))
    (should-not (plist-get (car (plist-get q :options)) :freeform))
    (should (plist-get q :multi)))
  (let ((p (herdrel-fx-parse-blocked-message
            "shell.run git push [1] Yes [2] No")))
    (should-not (plist-get p :place))
    (should (equal (plist-get p :prompt) "shell.run git push"))
    (should (equal (mapcar (lambda (o) (plist-get o :label))
                           (plist-get p :options))
                   '("Yes" "No")))
    (should-not (plist-get p :multi))))

(ert-deftest herdrel-chat-blocked-prompt-and-force-send ()
  "Render blocked choices as checkboxes, toggle them, and answer."
  (let* ((address "t-blocked")
         (state (herdrel-state-create))
         (msg "Q1 of 3: Which environment? [1] staging [2] production [3] Other (free text)")
         (record (list :address address :state "live" :turn 5
                       :status (list :state "blocked" :kind "question"
                                     :msg msg)
                       :labels (list :herdr.seen "5")))
         (items (list (list :id "a1" :kind 'agent :text "working")))
         (rpc-calls nil)
         (buffer (generate-new-buffer " *herdrel-chat-blocked*"))
         (session (let ((s (herdrel-chat-test--make-session
                            address :session-id "s1" :state "idle" :items items)))
                    (setf (herdrel-chat--session-spec s)
                          (herdrel-agent-backend-get "fx")
                          (herdrel-chat--session-backend s) "fx")
                    s))
         (herdrel--state state)
         (herdrel--conn 'fake))
    (puthash address record (herdrel-state-terminals state))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (herdrel-chat-mode)
            (setq-local herdrel-chat--address address)
            (setq-local herdrel-chat--session session)
            (herdrel-chat--view-init buffer)
            (herdrel-chat--view-register buffer session)
            (font-lock-mode 1)
            (herdrel-chat--view-update buffer session)
            (font-lock-ensure)
            (should (string-match-p "\\* Blocked: question (Q1 of 3)"
                                    (buffer-string)))
            (should (string-match-p "^Which environment\\?$"
                                    (buffer-string)))
            (should (string-match-p "^- \\[ \\] \\[1\\] staging$"
                                    (buffer-string)))
            (should (string-match-p "^- \\[ \\] \\[3\\] Other (free text)$"
                                    (buffer-string)))
            (should (string-match-p "Toggle any choices" (buffer-string)))
            ;; SPC on a read-only choice line toggles it and keeps point
            ;; on that line for a second toggle.
            (goto-char (point-min))
            (should (re-search-forward "^- \\[ \\] \\[1\\] staging$" nil t))
            (goto-char (match-beginning 0))
            (should (eq (key-binding (kbd "SPC"))
                        #'herdrel-chat-toggle-choice-at-point))
            (should (eq (key-binding (kbd "C-c C-c"))
                        #'herdrel-chat-ctrl-c-ctrl-c))
            (should (eq (lookup-key herdrel-chat-choice-keymap [mouse-1])
                        #'herdrel-chat-toggle-choice-mouse))
            (should (eq (lookup-key herdrel-chat-choice-keymap
                                    [double-mouse-1])
                        #'herdrel-chat-toggle-choice-mouse))
            (should (eq (lookup-key herdrel-chat-choice-keymap
                                    [triple-mouse-1])
                        #'herdrel-chat-toggle-choice-mouse))
            (call-interactively (key-binding (kbd "SPC")))
            (should (string-match-p "^- \\[X\\] \\[1\\] staging$"
                                    (buffer-string)))
            (should (eql (get-text-property (point) 'herdrel-chat-choice) 1))
            (call-interactively (key-binding (kbd "SPC")))
            (should (string-match-p "^- \\[ \\] \\[1\\] staging$"
                                    (buffer-string)))
            (should (eql (get-text-property (point) 'herdrel-chat-choice) 1))
            ;; C-c C-c toggles on a choice line instead of sending.
            (call-interactively (key-binding (kbd "C-c C-c")))
            (should (string-match-p "^- \\[X\\] \\[1\\] staging$"
                                    (buffer-string)))
            (should-not (herdrel-chat--session-sending session))
            (should (eql (get-text-property (point) 'herdrel-chat-choice) 1))
            (call-interactively (key-binding (kbd "C-c C-c")))
            (should (string-match-p "^- \\[ \\] \\[1\\] staging$"
                                    (buffer-string)))
            (should-not (herdrel-chat--session-sending session))
            ;; Font-lock may strip text properties from a choice line.  The
            ;; overlay still carries the choice number and keymap.
            (let ((line-start (line-beginning-position))
                  (line-end (line-end-position))
                  (inhibit-read-only t))
              (remove-text-properties
               line-start line-end
               '(keymap nil mouse-face nil herdrel-chat-choice nil))
              (goto-char line-start)
              (should (eq (key-binding (kbd "SPC"))
                          #'herdrel-chat-toggle-choice-at-point))
              (call-interactively (key-binding (kbd "SPC")))
              (should (string-match-p "^- \\[X\\] \\[1\\] staging$"
                                      (buffer-string)))
              (should (eql (get-char-property (point) 'herdrel-chat-choice) 1))
              ;; Restore unchecked state through the same path.
              (call-interactively (key-binding (kbd "SPC")))
              (should (string-match-p "^- \\[ \\] \\[1\\] staging$"
                                      (buffer-string))))
            ;; Toggle choices: question allows multiple selections.
            (herdrel-chat--blocked-toggle session 1)
            (herdrel-chat--blocked-toggle session 2)
            (should (string-match-p "^- \\[X\\] \\[1\\] staging$"
                                    (buffer-string)))
            (should (string-match-p "^- \\[X\\] \\[2\\] production$"
                                    (buffer-string)))
            ;; Removing a non-head choice must also redraw its checkbox.
            (herdrel-chat--blocked-toggle session 2)
            (should (string-match-p "^- \\[X\\] \\[1\\] staging$"
                                    (buffer-string)))
            (should (string-match-p "^- \\[ \\] \\[2\\] production$"
                                    (buffer-string)))
            (herdrel-chat--blocked-toggle session 2)
            (should (string-match-p "^- \\[X\\] \\[2\\] production$"
                                    (buffer-string)))
            ;; The rendered choice carries its toggle property.
            (goto-char (point-min))
            (should (re-search-forward "^- \\[X\\] \\[1\\]" nil t))
            (should (eql (get-text-property (match-beginning 0)
                                            'herdrel-chat-choice)
                         1))
            (goto-char (match-beginning 0))
            (should (eq (key-binding (kbd "RET"))
                        #'herdrel-chat-toggle-choice-at-point))
            (should (eq (key-binding (kbd "SPC"))
                        #'herdrel-chat-toggle-choice-at-point))
            (should (eq (key-binding [mouse-1])
                        #'herdrel-chat-toggle-choice-mouse)))
          (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                    ((symbol-function 'herdrel-rpc-async-request)
                     (lambda (_conn method params &rest args)
                       (push (list method params) rpc-calls)
                       (when-let* ((success (plist-get args :success-fn)))
                         (funcall success (list :turn 6))))))
            (with-current-buffer buffer
              ;; Multiple checked options are sent through the free-text
              ;; slot selected by key 3.
              (herdrel-chat-send)
              (should (equal (mapcar #'car rpc-calls)
                             '(terminal.send terminal.keys)))
              (let ((keys-call (nth 1 rpc-calls))
                    (send-call (nth 0 rpc-calls)))
                (should (equal (append (plist-get (nth 1 keys-call) :keys)
                                       nil)
                               '("3")))
                (should (equal (plist-get (nth 1 send-call) :text)
                               "staging\nproduction"))
                (should (eq (plist-get (nth 1 send-call) :force) t)))
              (should-not (herdrel-chat--session-sending session))
              ;; Single non-freeform choice sends only its ordinal key.
              (herdrel-chat--blocked-toggle session 1)
              (setq rpc-calls nil)
              (herdrel-chat-send)
              (should (equal (mapcar #'car rpc-calls) '(terminal.keys)))
              (should (equal (append (plist-get (nth 1 (nth 0 rpc-calls)) :keys)
                                     nil)
                             '("1")))
              (should-not (herdrel-chat--session-sending session))
              ;; A typed answer uses the free-text slot and force send.
              (goto-char (marker-position herdrel-chat--input-start))
              (insert "custom env")
              (setq rpc-calls nil)
              (herdrel-chat-send)
              (should (equal (mapcar #'car rpc-calls)
                             '(terminal.send terminal.keys)))
              (should (equal (plist-get (nth 1 (nth 0 rpc-calls)) :text)
                             "custom env"))
              (should (eq (plist-get (nth 1 (nth 0 rpc-calls)) :force) t))
              (should-not (herdrel-chat--session-sending session)))))
      (herdrel-chat--session-cancel-all-timers session)
      (remhash address herdrel-chat--session-table)
      (kill-buffer buffer))))

(provide 'herdrel-chat-test)
;;; herdrel-chat-test.el ends here
