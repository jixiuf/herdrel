;;; herdrel-agent-test.el --- Tests for agent new/resume commands -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdrel)
(require 'json)

(defun herdrel-agent-test--reply (code stdout &optional stderr)
  "Build a fake machine.exec plist with CODE, STDOUT and STDERR."
  (list :code code
        :stdout (base64-encode-string
                 (encode-coding-string (or stdout "") 'utf-8) t)
        :stderr (base64-encode-string
                 (encode-coding-string (or stderr "") 'utf-8) t)))

(defconst herdrel-agent-test--dir
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Directory holding chat test fixtures.")

(defun herdrel-agent-test--fixture (name)
  "Return fixture NAME from the chat fixtures directory."
  (with-temp-buffer
    (insert-file-contents (expand-file-name (concat "fixtures/" name)
                                            herdrel-agent-test--dir))
    (buffer-string)))

(defvar herdrel-agent-test--last-list-ctx nil
  "Context passed to the fake backend's list-sessions call.")

(defconst herdrel-agent-test--spec
  (list :label "Fake Agent"
        :capabilities '(:new t :resume t :resume-last t :list-sessions t)
        :new-command (lambda (_ctx opts)
                       (list :line "fake-agent --new"
                             :name (or (plist-get opts :name) "fake")))
        :resume-command (lambda (_ctx session)
                          (list :line
                                (format "fake-agent --resume %s"
                                        (plist-get session :id))))
        :resume-last-command (lambda (_ctx)
                               (list :line "fake-agent --resume last"))
        :list-sessions (lambda (ctx callback)
                         (setq herdrel-agent-test--last-list-ctx ctx)
                         (funcall callback
                                  (list :ok t
                                        :sessions
                                        (list (list :id "s1" :title "First"
                                                    :state "saved" :updated 10)
                                              (list :id "s2" :title "Second"
                                                    :state "live" :updated 20))))))
  "Backend specification used by agent command tests.")

(defmacro herdrel-agent-test--with-fake-backend (&rest body)
  "Run BODY with `fake' registered in `herdrel-agent-backends'."
  (declare (indent 0))
  `(let ((herdrel-agent-backends
          (cons (cons "fake" herdrel-agent-test--spec)
                (cl-remove-if (lambda (entry) (equal (car entry) "fake"))
                              herdrel-agent-backends))))
     (ignore-errors (require 'herdrel-agent-backends))
     ,@body))

(ert-deftest herdrel-agent-new-launches-backend-command ()
  "New-agent command delegates command construction and passes launch options."
  (herdrel-agent-test--with-fake-backend
    (let ((herdrel-agent-open-chat nil)
          (calls nil))
      (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                ((symbol-function 'herdrel-create-terminal)
                 (lambda (&rest args)
                   (push args calls)
                   (cons "t-new" nil))))
        (should (equal (herdrel-agent-new "fake" nil "/repo" "grp" "named" "task")
                       "t-new"))
        (let ((args (car calls)))
          (should (equal (plist-get args :on) nil))
          (should (equal (plist-get args :cwd) "/repo"))
          (should (equal (plist-get args :line) "fake-agent --new"))
          (should (equal (plist-get args :group) "grp"))
          (should (equal (plist-get args :name) "named"))
          (should (equal (plist-get args :task) "task"))
          (should (eq (plist-get args :attach) t)))))))

(ert-deftest herdrel-agent-launch-disambiguates-terminal-name ()
  "Launching an agent suffixes a name already used by a live terminal."
  (herdrel-agent-test--with-fake-backend
    (let ((herdrel-agent-open-chat nil)
          (calls nil))
      (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                ((symbol-function 'herdrel-terminals)
                 (lambda (&rest _args)
                   (list (list :name "fx")
                         (list :name "fx-2"))))
                ((symbol-function 'herdrel-create-terminal)
                 (lambda (&rest args)
                   (push args calls)
                   (cons "t-unique" nil))))
        (herdrel-agent-new "fake" nil "/repo" nil "fx")
        (should (equal (plist-get (car calls) :name) "fx-3"))))))

(ert-deftest herdrel-agent-new-expands-local-cwd ()
  "Local launch expands a tilde-prefixed working directory before Core."
  (herdrel-agent-test--with-fake-backend
    (let ((herdrel-agent-open-chat nil)
          (calls nil))
      (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                ((symbol-function 'herdrel-terminals) (lambda (&rest _args) nil))
                ((symbol-function 'herdrel-create-terminal)
                 (lambda (&rest args)
                   (push args calls)
                   (cons "t-expanded" nil))))
        (herdrel-agent-new "fake" nil "~/vmacs/dots/")
        (should (equal (plist-get (car calls) :cwd)
                       (expand-file-name "~/vmacs/dots/")))))))

(ert-deftest herdrel-agent-new-tramp-path-maps-machine-and-cwd ()
  "A TRAMP CWD maps to its Core machine and strips the TRAMP prefix."
  (herdrel-agent-test--with-fake-backend
    (let ((herdrel-agent-open-chat nil)
          (herdrel-machine-tramp-alist '(("dev" . "/ssh:box:")))
          (calls nil))
      (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                ((symbol-function 'herdrel-terminals) (lambda (&rest _args) nil))
                ((symbol-function 'herdrel-create-terminal)
                 (lambda (&rest args)
                   (push args calls)
                   (cons "t-remote" nil))))
        (herdrel-agent-new "fake" nil "/ssh:box:/srv/app/")
        (let ((args (car calls)))
          (should (equal (plist-get args :on) "dev"))
          (should (equal (plist-get args :cwd) "/srv/app/")))))))

(ert-deftest herdrel-agent-tramp-cwd-requires-machine-mapping ()
  "An unmapped TRAMP CWD without a machine is rejected clearly."
  (herdrel-agent-test--with-fake-backend
    (let ((herdrel-agent-open-chat nil)
          (herdrel-machine-tramp-alist nil))
      (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                ((symbol-function 'herdrel-terminals) (lambda (&rest _args) nil)))
        (should-error (herdrel-agent-new "fake" nil "/ssh:box:/srv/app/")
                      :type 'user-error)))))

(ert-deftest herdrel-agent-tramp-cwd-strips-explicit-machine ()
  "An explicit Core machine with a TRAMP CWD strips the prefix."
  (herdrel-agent-test--with-fake-backend
    (let ((herdrel-agent-open-chat nil)
          (herdrel-machine-tramp-alist '(("dev" . "/ssh:box:")))
          (calls nil))
      (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                ((symbol-function 'herdrel-terminals) (lambda (&rest _args) nil))
                ((symbol-function 'herdrel-create-terminal)
                 (lambda (&rest args)
                   (push args calls)
                   (cons "t-remote2" nil))))
        (herdrel-agent-new "fake" "dev" "/ssh:box:/srv/app/")
        (let ((args (car calls)))
          (should (equal (plist-get args :on) "dev"))
          (should (equal (plist-get args :cwd) "/srv/app/")))))))

(ert-deftest herdrel-agent-chat-session-accepts-explicit-backend ()
  "An explicit backend creates a chat session without matching the record."
  (herdrel-agent-test--with-fake-backend
    (let ((record (list :address "t-explicit" :name "sh")))
      (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                ((symbol-function 'herdrel-address-machine) (lambda (_address) nil))
                ((symbol-function 'herdrel-terminal-cwd) (lambda (_record) nil))
                ((symbol-function 'herdrel-chat--terminal-pid) (lambda (_record) nil))
                ((symbol-function 'herdrel-chat--install-hooks) #'ignore))
        (let ((session (herdrel-chat--session-for-terminal
                        "t-explicit" record "fake")))
          (should (equal (herdrel-chat--session-backend session) "fake"))
          (should (eq (herdrel-chat--session-spec session)
                      herdrel-agent-test--spec))
          (remhash "t-explicit" herdrel-chat--session-table))))))

(ert-deftest herdrel-agent-read-new-args-uses-run-defaults ()
  "Agent new uses the same machine/group/cwd defaults as `herdrel-run'."
  (herdrel-agent-test--with-fake-backend
    (let ((default-directory "/ssh:box:/srv/app/")
          (herdrel-machine-tramp-alist '(("dev" . "/ssh:box:")))
          (herdrel-run-inherit-machine t)
          (current-prefix-arg nil))
      (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                ((symbol-function 'herdrel-read-group)
                 (lambda (&rest _args) "ops"))
                ((symbol-function 'herdrel-read-directory)
                 (lambda (&rest _args) (error "Unexpected cwd prompt")))
                ((symbol-function 'herdrel-read-command)
                 (lambda (&rest _args) (error "Unexpected command prompt")))
                ((symbol-function 'herdrel-read-machine)
                 (lambda (&rest _args) (error "Unexpected machine prompt")))
                ((symbol-function 'herdrel-agent-read-backend)
                 (lambda (_capability) "fake")))
        (should (equal (herdrel-agent--read-new-args)
                       '("fake" "dev" nil "ops" nil)))))))

(ert-deftest herdrel-agent-new-opens-chat-when-enabled ()
  "New-agent command opens chat without creating a Ghostel terminal buffer."
  (herdrel-agent-test--with-fake-backend
    (let ((herdrel-agent-open-chat t)
          (opened nil)
          (args nil))
      (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                ((symbol-function 'herdrel-terminals) (lambda (&rest _args) nil))
                ((symbol-function 'herdrel-create-terminal)
                 (lambda (&rest value)
                   (setq args value)
                   (cons "t-chat" nil)))
                ((symbol-function 'herdrel-chat-open-terminal)
                 (lambda (address &optional backend) (push (list address backend) opened))))
        (herdrel-agent-new "fake")
        (should (equal opened '(("t-chat" "fake"))))
        (should-not (plist-get args :attach))))))

(ert-deftest herdrel-agent-new-retries-chat-after-terminal-event ()
  "A chat open race waits for the new terminal record and retries."
  (herdrel-agent-test--with-fake-backend
    (let ((herdrel-agent-open-chat t)
          (opened nil)
          (attempts 0))
      (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                ((symbol-function 'herdrel-terminals)
                 (lambda (&rest args)
                   (when (equal (plist-get args :address) "t-race")
                     (list (list :address "t-race" :state "live")))))
                ((symbol-function 'herdrel-create-terminal)
                 (lambda (&rest _args) (cons "t-race" nil)))
                ((symbol-function 'herdrel-chat-open-terminal)
                 (lambda (address &optional _backend)
                   (setq attempts (1+ attempts))
                   (if (= attempts 1)
                       (user-error "Unknown terminal: %s" address)
                     (push address opened)))))
        (herdrel-agent-new "fake")
        (should (= attempts 2))
        (should (equal opened '("t-race")))))))

(ert-deftest herdrel-agent-new-falls-back-to-terminal-when-chat-fails ()
  "A chat backend failure falls back to opening the terminal view."
  (herdrel-agent-test--with-fake-backend
    (let ((herdrel-agent-open-chat t)
          (opened nil))
      (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                ((symbol-function 'herdrel-terminals) (lambda (&rest _args) nil))
                ((symbol-function 'herdrel-create-terminal)
                 (lambda (&rest _args) (cons "t-fallback" nil)))
                ((symbol-function 'herdrel-chat-open-terminal)
                 (lambda (_address &optional _backend) (error "not ready")))
                ((symbol-function 'herdrel-open-terminal)
                 (lambda (address) (push address opened))))
        (herdrel-agent-new "fake")
        (should (equal opened '("t-fallback")))))))

(ert-deftest herdrel-agent-resume-launches-saved-session ()
  "Resuming a saved session launches the backend resume command."
  (herdrel-agent-test--with-fake-backend
    (let ((herdrel-agent-open-chat nil)
          (calls nil))
      (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                ((symbol-function 'herdrel-create-terminal)
                 (lambda (&rest args)
                   (push args calls)
                   (cons "t-resumed" nil))))
        (should (equal (herdrel-agent-resume-session
                        "fake"
                        (list :id "s1" :machine "box" :cwd "/repo"
                              :state "saved"))
                       "t-resumed"))
        (let ((args (car calls)))
          (should (equal (plist-get args :on) "box"))
          (should (equal (plist-get args :cwd) "/repo"))
          (should (equal (plist-get args :line)
                         "fake-agent --resume s1")))))))

(ert-deftest herdrel-agent-resume-reader-defaults-to-current-workspace ()
  "Resume defaults to the current directory and C-u lists all workspaces."
  (herdrel-agent-test--with-fake-backend
    (with-temp-buffer
      (let ((default-directory "/repo/")
            (herdrel-run-inherit-machine t))
        (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                  ((symbol-function 'herdrel-agent-read-backend)
                   (lambda (_capability) "fake"))
                  ((symbol-function 'herdrel-read-machine)
                   (lambda (&rest _args) (error "Unexpected machine prompt")))
                  ((symbol-function 'herdrel-read-command)
                   (lambda (&rest _args) (error "Unexpected command prompt"))))
          (let ((current-prefix-arg nil))
            (should (equal (herdrel-agent--read-resume-args)
                           '("fake" nil "/repo/" nil))))
          (let ((current-prefix-arg '(4)))
            (should (equal (herdrel-agent--read-resume-args)
                           '("fake" nil nil t)))))))))

(ert-deftest herdrel-agent-resume-from-chat-uses-session-location ()
  "Resume in a chat buffer uses the chat session cwd, not default-directory."
  (herdrel-agent-test--with-fake-backend
    (let* ((old (generate-new-buffer " *agent-resume-ctx*"))
           (session (herdrel-chat--make-session
                     :address "t7" :backend "fake" :machine "devbox"
                     :cwd "/srv/app")))
      (unwind-protect
          (with-current-buffer old
            (herdrel-chat-mode)
            (setq-local default-directory "/unrelated/")
            (setq-local herdrel-chat--address "t7")
            (setq-local herdrel-chat--session session)
            (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                      ((symbol-function 'herdrel-terminals)
                       (lambda (&rest _args) nil))
                      ((symbol-function 'herdrel-agent-read-backend)
                       (lambda (_capability) "fake"))
                      ((symbol-function 'herdrel-read-run-args)
                       (lambda (&rest _args) (error "Unexpected run args"))))
              (should (equal (herdrel-agent--read-resume-args)
                             '("fake" "devbox" "/srv/app" nil)))))
        (kill-buffer old)))))

(ert-deftest herdrel-agent-resume-passes-scope-context ()
  "Resume passes cwd and all-workspaces scope to the backend."
  (herdrel-agent-test--with-fake-backend
    (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
              ((symbol-function 'completing-read) (lambda (&rest _args) nil)))
      (herdrel-agent-resume "fake" "box" "/repo" nil)
      (should (equal (plist-get herdrel-agent-test--last-list-ctx :machine) "box"))
      (should (equal (plist-get herdrel-agent-test--last-list-ctx :cwd) "/repo"))
      (should-not (plist-get herdrel-agent-test--last-list-ctx :all-workspaces))
      (herdrel-agent-resume "fake" "box" "/repo" t)
      (should (equal (plist-get herdrel-agent-test--last-list-ctx :machine) "box"))
      (should-not (plist-get herdrel-agent-test--last-list-ctx :cwd))
      (should (plist-get herdrel-agent-test--last-list-ctx :all-workspaces)))))

(ert-deftest herdrel-agent-resume-command-selects-latest-session ()
  "The resume command lists sessions and launches the selected one."
  (herdrel-agent-test--with-fake-backend
    (let ((herdrel-agent-open-chat nil)
          (calls nil)
          (selected nil))
      (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                ((symbol-function 'completing-read)
                 (lambda (_prompt alist &rest _)
                   (setq selected (car alist))
                   (car selected)))
                ((symbol-function 'herdrel-create-terminal)
                 (lambda (&rest args)
                   (push args calls)
                   (cons "t-picked" nil))))
        (should (equal (herdrel-agent-resume "fake" nil) "t-picked"))
        (should (string-match-p "s2" (car selected)))
        (should (equal (plist-get (car calls) :line)
                       "fake-agent --resume s2"))))))

(ert-deftest herdrel-agent-resume-attaches-live-session ()
  "Resuming a live session opens its existing terminal without launching."
  (herdrel-agent-test--with-fake-backend
    (let ((herdrel-agent-open-chat nil)
          (opened nil))
      (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                ((symbol-function 'herdrel-terminals)
                 (lambda (&rest args)
                   (when (equal (plist-get args :address) "t-live")
                     (list (list :address "t-live" :state "live")))))
                ((symbol-function 'herdrel-open-terminal)
                 (lambda (address) (push address opened)))
                ((symbol-function 'herdrel-create-terminal)
                 (lambda (&rest _args)
                   (error "Should not launch a duplicate resume"))))
        (should (equal (herdrel-agent-resume-session
                        "fake"
                        (list :id "s2" :state "live" :terminal "t-live"))
                       "t-live"))
        (should (equal opened '("t-live")))))))

(ert-deftest herdrel-agent-resume-from-chat-kills-source ()
  "Resuming from chat applies kill-old-buffer and kill-old-terminal."
  (herdrel-agent-test--with-fake-backend
   (let* ((original (current-buffer))
         (old (generate-new-buffer " *agent-resume-old*"))
         (new (generate-new-buffer " *agent-resume-new*"))
         (herdrel-chat-kill-old-buffer t)
         (herdrel-chat-kill-old-terminal t)
         (killed nil))
    (unwind-protect
        (progn
          (set-buffer old)
          (herdrel-chat-mode)
          (setq-local herdrel-chat--address "t-old")
          (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                    ((symbol-function 'herdrel-terminals)
                     (lambda (&rest args)
                       (let ((address (plist-get args :address)))
                         (when (member address '("t-live" "t-old"))
                           (list (list :address address :state "live"))))))
                    ((symbol-function 'herdrel-agent--open-terminal)
                     (lambda (_address &optional _backend)
                       (set-buffer new)
                       nil))
                    ((symbol-function 'herdrel-kill-terminal)
                     (lambda (address) (push address killed))))
            (should (equal (herdrel-agent-resume-session
                            "fake"
                            (list :id "s" :state "live" :terminal "t-live"))
                           "t-live")))
          (should-not (buffer-live-p old))
          (should (equal killed '("t-old")))
          (should (eq (current-buffer) new)))
      (set-buffer original)
      (when (buffer-live-p old) (kill-buffer old))
      (when (buffer-live-p new) (kill-buffer new))))))

(ert-deftest herdrel-agent-new-from-chat-kills-source ()
  "Starting a new agent from chat applies source cleanup options."
  (let* ((original (current-buffer))
         (old (generate-new-buffer " *agent-new-old*"))
         (new (generate-new-buffer " *agent-new-new*"))
         (herdrel-chat-kill-old-buffer t)
         (herdrel-agent-open-chat t)
         (killed nil))
    (herdrel-agent-test--with-fake-backend
      (unwind-protect
          (progn
            (set-buffer old)
            (herdrel-chat-mode)
            (setq-local herdrel-chat--address "t-old")
            (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                      ((symbol-function 'herdrel-create-terminal)
                       (lambda (&rest _args) (cons "t-new" nil)))
                      ((symbol-function 'herdrel-chat-open-terminal)
                       (lambda (_address &optional _backend)
                         (set-buffer new)
                         nil))
                      ((symbol-function 'herdrel-terminals)
                       (lambda (&rest args)
                         (when (equal (plist-get args :address) "t-old")
                           (list (list :address "t-old" :state "live")))))
                      ((symbol-function 'herdrel-kill-terminal)
                       (lambda (address) (push address killed))))
              (should (equal (herdrel-agent-new "fake") "t-new")))
            (should-not (buffer-live-p old))
            (should-not killed)
            (should (eq (current-buffer) new)))
        (set-buffer original)
        (when (buffer-live-p old) (kill-buffer old))
        (when (buffer-live-p new) (kill-buffer new))))))

(ert-deftest herdrel-agent-resume-last-launches-command ()
  "Resume-last uses the backend's resume-last command in the current directory."
  (herdrel-agent-test--with-fake-backend
    (let ((herdrel-agent-open-chat nil)
          (calls nil))
      (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore)
                ((symbol-function 'herdrel-create-terminal)
                 (lambda (&rest args)
                   (push args calls)
                   (cons "t-last" nil))))
        (should (equal (herdrel-agent-resume-last "fake" nil "/repo")
                       "t-last"))
        (let ((args (car calls)))
          (should (equal (plist-get args :line)
                         "fake-agent --resume last"))
          (should (equal (plist-get args :cwd) "/repo")))))))

(ert-deftest herdrel-agent-missing-capability-errors ()
  "Backends without a capability are rejected before launch."
  (let ((herdrel-agent-backends
         (cons (cons "chat-only" (list :capabilities nil))
               herdrel-agent-backends)))
    (cl-letf (((symbol-function 'herdrel-ensure-connected) #'ignore))
      (should-error (herdrel-agent-new "chat-only") :type 'user-error)
      (should-error (herdrel-agent-resume-session
                     "chat-only" (list :id "x"))
                    :type 'user-error))))

(ert-deftest herdrel-fx-saved-session-parser ()
  "Parse saved fx sessions and expose generic metadata."
  (let* ((response (herdrel-fx-parse-saved-response
                    (herdrel-agent-test--fixture "fx-sessions.json")))
         (sessions (plist-get response :sessions)))
    (should (plist-get response :ok))
    (should (= (length sessions) 2))
    (should-not (plist-get response :has-more))
    (should-not (plist-get response :next-cursor))
    (should (equal (plist-get (nth 0 sessions) :id) "WW_3BCVrqX5w"))
    (should (equal (plist-get (nth 0 sessions) :title) "Fix parser"))
    (should (equal (plist-get (nth 0 sessions) :workspace-root) "/work/repo"))
    (should (= (plist-get (nth 0 sessions) :updated) 3000))
    (should-not (plist-member (nth 0 sessions) :history-len))
    ;; Empty titles fall back to the saved preview.
    (should (equal (plist-get (nth 1 sessions) :title) "Older preview"))))

(ert-deftest herdrel-fx-merge-sessions-marks-live ()
  "Merge live and saved fx sessions into generic records."
  (let* ((saved (plist-get
                 (herdrel-fx-parse-saved-response
                  (herdrel-agent-test--fixture "fx-sessions.json"))
                 :sessions))
         (live (herdrel-fx-parse-live
                (herdrel-agent-test--fixture "fx-live.json"))))
    (cl-letf (((symbol-function 'herdrel-agent-fx--terminal-for-pid)
               (lambda (_machine pid)
                 (and (eql pid 3469) "t-fx"))))
      (let ((merged (herdrel-agent-fx--merge-sessions "box" saved live)))
        (should (= (length merged) 2))
        (let ((current (car merged))
              (older (nth 1 merged)))
          (should (equal (plist-get current :id) "WW_3BCVrqX5w"))
          (should (equal (plist-get current :backend) "fx"))
          (should (equal (plist-get current :machine) "box"))
          (should (equal (plist-get current :state) "live"))
          (should (plist-get current :live))
          (should (equal (plist-get current :terminal) "t-fx"))
          (should (equal (plist-get older :id) "oldSession9"))
          (should (equal (plist-get older :state) "saved"))
          (should-not (plist-get older :live)))))))

(ert-deftest herdrel-fx-list-sessions-runs-live-and-saved ()
  "fx session listing honors workspace scope and merges live plus saved."
  (let* ((commands nil)
         (result nil)
         (exec (lambda (_ctx command callback &rest _)
                (push command commands)
                (funcall callback
                         (list
                          :code 0
                          :stdout (if (string-match-p "--live" command)
                                      (herdrel-agent-test--fixture "fx-live.json")
                                    (herdrel-agent-test--fixture "fx-sessions.json"))
                          :stderr "")))))
    (cl-letf (((symbol-function 'herdrel-agent-backend-exec-login) exec))
      (herdrel-agent-fx--list-sessions
       (list :machine "box" :cwd "/repo")
       (lambda (value) (setq result value)))
      (should (plist-get result :ok))
      (should (= (length (plist-get result :sessions)) 2))
      (should (equal (nreverse commands)
                     '("fx sessions --live --json"
                       "fx sessions --json --limit 100")))
      (setq commands nil)
      (herdrel-agent-fx--list-sessions
       (list :machine "box" :all-workspaces t)
       (lambda (value) (setq result value)))
      (should (plist-get result :ok))
      (should (equal (nreverse commands)
                     '("fx sessions --live --all --json"
                       "fx sessions --all --json --limit 100"))))))

(ert-deftest herdrel-fx-fetch-detail-reduces-tail-when-core-truncates ()
  "Large fx session detail retries with a smaller tail after Core truncation."
  (let ((commands nil)
        (result nil)
        (detail (herdrel-agent-test--fixture "fx-detail.json")))
    (cl-letf (((symbol-function 'herdrel-agent-backend-exec-login)
               (lambda (_ctx command callback &rest _)
                 (push command commands)
                 (let ((tail (and (string-match "--tail \\([0-9]+\\)" command)
                                  (string-to-number (match-string 1 command)))))
                   (funcall callback
                            (list :code 0
                                  :truncated (and (> tail 50) t)
                                  :stdout (if (> tail 50) "{\"truncated\"" detail)
                                  :stderr ""))))))
      (herdrel-agent-fx--fetch-detail
       (list :tail 200)
       (list :id "s1" :state "idle" :model "m")
       (lambda (value) (setq result value)))
      (should (plist-get result :ok))
      (should (equal (plist-get result :session-id) "s1"))
      (should (plist-get result :items))
      (should (equal (nreverse commands)
                     '("fx session 's1' --json --tail 200"
                       "fx session 's1' --json --tail 100"
                       "fx session 's1' --json --tail 50"))))))

(ert-deftest herdrel-fx-list-sessions-fetches-all-saved-pages ()
  "Saved fx sessions are collected across cursor pages."
  (let* ((commands nil)
         (result nil)
         (page1 (concat
                 "{\"kind\":\"sessions\",\"count\":1,\"has_more\":true,"
                 "\"next_cursor\":\"v1:2:abc\",\"sessions\":[{\"id\":\"one\","
                 "\"title\":\"One\",\"workspace_root\":\"/repo\","
                 "\"updated_at_ms\":2000,\"history_len\":2}]}"))
         (page2 (concat
                 "{\"kind\":\"sessions\",\"count\":1,"
                 "\"sessions\":[{\"id\":\"two\",\"title\":\"Two\","
                 "\"workspace_root\":\"/repo\","
                 "\"updated_at_ms\":1000,\"history_len\":1}]}")))
    (cl-letf (((symbol-function 'herdrel-agent-backend-exec-login)
               (lambda (_ctx command callback &rest _)
                 (push command commands)
                 (funcall callback
                          (list :code 0
                                :stdout (cond
                                         ((string-match-p "--live" command)
                                          "{\"kind\":\"live_sessions\",\"count\":0,\"sessions\":[]}")
                                         ((string-match-p "--cursor" command) page2)
                                         (t page1))
                                :stderr "")))))
      (herdrel-agent-fx--list-sessions
       (list :machine "box" :cwd "/repo")
       (lambda (value) (setq result value)))
      (should (plist-get result :ok))
      (should (equal (mapcar (lambda (s) (plist-get s :id))
                             (plist-get result :sessions))
                     '("one" "two")))
      (should (equal (nreverse commands)
                     '("fx sessions --live --json"
                       "fx sessions --json --limit 100"
                       "fx sessions --json --limit 100 --cursor 'v1:2:abc'"))))))

(ert-deftest herdrel-fx-launch-commands ()
  "fx backend builds new, resume and resume-last command plists."
  (should (equal (plist-get (herdrel-agent-fx--new-command nil nil) :line)
                 "fx"))
  (should (equal (plist-get (herdrel-agent-fx--resume-command
                             nil (list :id "abc_123-X"))
                            :line)
                 "fx session resume 'abc_123-X'"))
  (should (equal (plist-get (herdrel-agent-fx--resume-last-command nil)
                            :line)
                 "fx session resume last"))
  (should-error (herdrel-agent-fx--resume-command
                 nil (list :id "bad;rm -rf /"))
                :type 'user-error))

(provide 'herdrel-agent-test)
;;; herdrel-agent-test.el ends here
