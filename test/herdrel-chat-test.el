;;; herdrel-chat-test.el --- Tests for fx chat parsing and Org rendering -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdrel)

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
      ;; With no exact match, prefer a related directory, else the newest.
      (should (equal (plist-get (herdrel-fx-select-session more 42 "/work/repo/sub")
                                :id)
                     "WW_3BCVrqX5w"))
      (should (equal (plist-get (herdrel-fx-select-session more 42 "/nope")
                                :id)
                     "WW_3BCVrqX5w"))
      (should-not (herdrel-fx-select-session nil 42 "/nope")))))

(ert-deftest herdrel-fx-items-from-history ()
  "Build fx chat items from finished turns and their tools."
  (let* ((items (herdrel-fx-items
                 (herdrel-chat-test--fixture "fx-detail.json")))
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

(ert-deftest herdrel-chat-renders-items-as-org ()
  "Render chat items into a read-only Org buffer."
  (let ((buffer (generate-new-buffer " *herdrel-chat-render*")))
    (unwind-protect
        (with-current-buffer buffer
          (herdrel-chat-mode)
          (herdrel-chat--render
           buffer
           (list (list :id "u" :kind 'user :text "run the tests")
                 (list :id "a" :kind 'agent
                       :text "```typescript\nconst x: number = 1;\n```\n**done**")
                 (list :id "t" :kind 'tool :name "shell"
                       :summary "just test" :state 'running)
                 (list :id "n" :kind 'notice :text "interrupted"))
           "fx: t7 · s1")
          (let ((text (buffer-string)))
            (should (string-match-p "^\\* You$" text))
            (should (string-match-p "^run the tests$" text))
            (should (string-match-p "^\\* Assistant$" text))
            (should (string-match-p "^#\\+begin_src typescript$" text))
            (should (string-match-p "^const x: number = 1;$" text))
            (should (string-match-p "^#\\+end_src$" text))
            (should (string-match-p "^\\*done\\*$" text))
            (should (string-match-p "^\\*\\* Tool: shell (running)$" text))
            (should (string-match-p "^: just test$" text))
            (should (string-match-p "^- Note: interrupted$" text)))
          (should buffer-read-only)
          (should-not (buffer-modified-p))
          (should (equal header-line-format "fx: t7 · s1")))
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-refresh-fetches-fx-sessions ()
  "Follow fx sessions through Core machine.exec, including remote machines."
  (let* ((buffer (generate-new-buffer " *herdrel-chat-refresh*"))
         (record '(:address "box/t7" :state "live"
                   :foreground (:name "fx" :cwd "/work/repo" :pid 3469)))
         (calls nil)
         (herdrel--conn 'fake))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (herdrel-chat-mode)
            (setq-local herdrel-chat--address "box/t7"))
          (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                    ((symbol-function 'herdrel-terminals)
                     (lambda (&rest _) (list record)))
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
            (with-current-buffer buffer
              (herdrel-chat--refresh buffer)
              (let ((text (buffer-string)))
                (should (string-match-p "run the tests" text))
                (should (string-match-p "All green\\." text))
                (should (string-match-p "\\*\\* Tool: shell" text))
                (should (string-match-p "Half a sen" text))
                (should (string-match-p "WW_3BCVrqX5w" header-line-format))
                (should (string-match-p "working" header-line-format))
                (should (string-match-p "deepseek-flash" header-line-format)))
              (should-not herdrel-chat--busy)
              (should (equal (mapcar (lambda (cmd)
                                       (cond
                                        ((string-match-p "fx sessions --live --all" cmd) 'live)
                                        ((string-match-p "fx session '" cmd) 'detail)
                                        ((string-match-p "tail -n 400" cmd) 'tail)))
                                     (nreverse calls))
                             '(live detail tail)))
              (should (cl-every (lambda (cmd)
                                  (string-match-p "cd '/work/repo' && " cmd))
                                calls))
              ;; A failing refresh keeps the previous rendering.
              (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                        ((symbol-function 'herdrel-terminals)
                         (lambda (&rest _) (list record)))
                        ((symbol-function 'herdrel-rpc-async-request)
                         (lambda (_conn _method &optional _params &rest args)
                           (funcall (plist-get args :success-fn)
                                    (herdrel-chat-test--reply
                                     1 "" "permission denied")))))
                (herdrel-chat--refresh buffer)
                (should (string-match-p "All green\\." (buffer-string)))
                (should (string-match-p "fx sessions failed: permission denied"
                                        header-line-format))))))
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-refresh-errors-clear-busy ()
  "An error in a refresh callback clears busy and reports the error."
  (let* ((buffer (generate-new-buffer " *herdrel-chat-error*"))
         (record '(:address "t7" :state "live"
                   :foreground (:name "fx" :cwd "/work/repo" :pid 3469)))
         (herdrel--conn 'fake))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (herdrel-chat-mode)
            (setq-local herdrel-chat--address "t7"))
          (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                    ((symbol-function 'herdrel-terminals)
                     (lambda (&rest _) (list record)))
                    ((symbol-function 'herdrel-fx-parse-live-response)
                     (lambda (_out) (error "boom")))
                    ((symbol-function 'herdrel-rpc-async-request)
                     (lambda (_conn _method &optional _params &rest args)
                       (funcall (plist-get args :success-fn)
                                (herdrel-chat-test--reply 0 "{}")))))
            (with-current-buffer buffer
              (herdrel-chat--refresh buffer)
              (should-not herdrel-chat--busy)
              (should (string-match-p "fx chat error: boom"
                                      header-line-format)))))
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-refresh-falls-back-to-pid-lock ()
  "Use fx's session lock when the live-session list is empty for the cwd."
  (let* ((buffer (generate-new-buffer " *herdrel-chat-pid*"))
         (record '(:address "t7" :state "live"
                   :foreground (:name "fx" :cwd "/Users/jixiuf" :pid 3469)))
         (calls nil)
         (herdrel--conn 'fake))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (herdrel-chat-mode)
            (setq-local herdrel-chat--address "t7"))
          (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                    ((symbol-function 'herdrel-terminals)
                     (lambda (&rest _) (list record)))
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
            (with-current-buffer buffer
              (herdrel-chat--refresh buffer)
              (should (string-match-p "All green\\." (buffer-string)))
              (should (string-match-p "Half a sen" (buffer-string)))
              (should (equal herdrel-chat--session
                             (list :id "WW_3BCVrqX5w" :pid 3469
                                   :state "unknown" :model nil
                                   :workspace-root "/Users/jixiuf"
                                   :updated 0 :agents nil)))
              (should (equal (mapcar (lambda (cmd)
                                       (cond
                                        ((string-match-p "fx sessions --live" cmd) 'live)
                                        ((string-match-p "/sessions/v2.*/lock" cmd) 'lock)
                                        ((string-match-p "fx session " cmd) 'detail)
                                        ((string-match-p "tail -n 400" cmd) 'tail)))
                                     (nreverse calls))
                             '(live lock detail tail))))))
      (kill-buffer buffer))))

(ert-deftest herdrel-chat-shell-command-quoting ()
  "Quote paths for the login shell wrapper."
  (should (equal (herdrel-chat--shell-quote "/a b/it's")
                 "'/a b/it'\\''s'"))
  (should (equal (herdrel-chat--login-argv "/work" "fx sessions")
                 (list "sh" "-c"
                       "exec \"${SHELL:-/bin/sh}\" -lc \"$1\" </dev/null"
                       "sh" "cd '/work' && fx sessions")))
  (should (equal (car (last (herdrel-chat--login-argv nil "fx sessions")))
                 "fx sessions")))

(ert-deftest herdrel-chat-open-checks-terminal ()
  "Open a chat buffer for fx terminals and reject others."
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
              ((symbol-function 'herdrel-chat--refresh) (lambda (_buffer) nil))
              ((symbol-function 'herdrel-chat--schedule) (lambda (_buffer) nil)))
      (let ((buffer (herdrel-chat-open-terminal "t7")))
        (unwind-protect
            (with-current-buffer buffer
              (should (derived-mode-p 'herdrel-chat-mode))
              (should buffer-read-only)
              (should (equal herdrel-chat--address "t7")))
          (kill-buffer buffer)))
      (should-error (herdrel-chat-open-terminal "t8") :type 'user-error))))

(provide 'herdrel-chat-test)
;;; herdrel-chat-test.el ends here
