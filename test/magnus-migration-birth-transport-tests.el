;;; magnus-migration-birth-transport-tests.el --- Private birth transport tests -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'magnus-headless)
(require 'magnus-instances)
(require 'magnus-process)
(require 'magnus-provider-claude)
(require 'magnus-provider-codex)

(defun magnus-test-birth-transport--decoder (event _request)
  "Normalize one fake birth transport EVENT."
  (pcase (alist-get 'type event)
    ("session"
     (list :type "session" :session-id (alist-get 'session_id event)))
    ("result"
     (list :type "result"
           :structured-result (alist-get 'value event)
           :terminal t))
    (_ (list :type "unknown" :raw event))))

(defun magnus-test-birth-transport--spec (request)
  "Build a local fake birth provider specification from REQUEST."
  (list
   :command (list (or (executable-find "sh") shell-file-name)
                  shell-command-switch
                  (plist-get request :fixture-command))
   :decoder #'magnus-test-birth-transport--decoder
   :success-requires '(terminal structured-result session)
   :candidate-session-id (plist-get request :fixture-candidate)))

(defun magnus-test-birth-transport--session-id-p (value)
  "Return non-nil for opaque session IDs owned by the fake provider."
  (and (stringp value) (string-prefix-p "opaque-thread:" value)))

(defvar magnus-test-birth-transport--stage-arguments nil)

(defun magnus-test-birth-transport--stage-resume
    (instance session-id model effort)
  "Create an exact private fake runtime and record its launch arguments."
  (let* ((buffer (generate-new-buffer " *magnus-test-gemini-stage*"))
         (process (make-pipe-process
                   :name "magnus-test-gemini-stage"
                   :buffer buffer :noquery t)))
    (setq magnus-test-birth-transport--stage-arguments
          (list session-id model effort))
    (setf (magnus-instance-buffer instance) buffer
          (magnus-instance-status instance) 'running)
    (process-put process 'magnus-process-stage-state 'staged)
    (process-put process 'magnus-process-stage-launch-ready t)
    (magnus-process--record-transaction-runtime buffer process)
    buffer))

(magnus-provider-register
 'magnus-test-birth-transport
 '((migration-birth-spec . magnus-test-birth-transport--spec)
   (migration-session-id-p . magnus-test-birth-transport--session-id-p)))

(defun magnus-test-birth-transport--emit (&rest lines)
  "Return shell source which emits JSON LINES."
  (mapconcat
   (lambda (line)
     (format "printf '%%s\\n' %s" (shell-quote-argument line)))
   lines
   "; "))

(defun magnus-test-birth-transport--wait (predicate)
  "Wait boundedly until PREDICATE returns non-nil."
  (let ((deadline (+ (float-time) 3.0)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02)
      (sleep-for 0.001))
    (unless (funcall predicate)
      (ert-fail "Timed out waiting for fake migration birth"))))

(defun magnus-test-birth-transport--request (command &optional candidate)
  "Return a migration-birth request running shell COMMAND.
CANDIDATE, when non-nil, models a provider-chosen native session ID."
  (list :purpose 'migration-birth
        :directory default-directory
        :prompt "Read the private lineage and return its receipt"
        :fixture-command command
        :fixture-candidate candidate))

(ert-deftest magnus-headless-migration-birth-must-be-fresh-and-strict ()
  (should-error
   (magnus-headless--validate-request
    'magnus-test-birth-transport
    (list :purpose 'migration-birth
          :directory default-directory
          :prompt "Birth"
          :session-id "127ade9d-3af6-43d8-a814-0e2035e85fb1"))
   :type 'user-error)
  (should-error
   (magnus-headless--validate-spec
    'magnus-test-birth-transport
    (list :command '("true")
          :decoder #'ignore
          :success-requires '(terminal structured-result))
    'migration-birth))
  (should-error
   (magnus-headless--validate-spec
    'magnus-test-birth-transport
    (list :command '("true")
          :decoder #'ignore
          :success-requires '(terminal structured-result session)
          :session-id "opaque-thread:existing")
    'migration-birth)))

(ert-deftest magnus-headless-migration-birth-requires-confirmed-session ()
  (let* ((session-id "opaque-thread:gemini-42")
         (command
          (magnus-test-birth-transport--emit
           (json-encode `((type . "session") (session_id . ,session-id)))
           (json-encode
            '((type . "result") (value . ((receipt . "proof")))))))
         completion process)
    (unwind-protect
        (progn
          (setq process
                (magnus-headless-start
                 'magnus-test-birth-transport
                 (magnus-test-birth-transport--request command session-id)
                 (list :on-complete
                       (lambda (_process result) (setq completion result)))))
          (magnus-test-birth-transport--wait (lambda () completion))
          (should (plist-get completion :success-p))
          (should (equal (plist-get completion :session-id) session-id)))
      (when (and process (process-live-p process))
        (magnus-headless-cancel process t)))))

(ert-deftest magnus-headless-migration-birth-rejects-session-substitution ()
  (let* ((candidate "opaque-thread:candidate")
         (other "opaque-thread:substitute")
         (command
          (magnus-test-birth-transport--emit
           (json-encode `((type . "session") (session_id . ,other)))
           (json-encode
            '((type . "result") (value . ((receipt . "proof")))))))
         completion process)
    (unwind-protect
        (progn
          (setq process
                (magnus-headless-start
                 'magnus-test-birth-transport
                 (magnus-test-birth-transport--request command candidate)
                 (list :on-complete
                       (lambda (_process result) (setq completion result)))))
          (magnus-test-birth-transport--wait (lambda () completion))
          (should-not (plist-get completion :success-p))
          (should (plist-get completion :decode-errors)))
      (when (and process (process-live-p process))
        (magnus-headless-cancel process t)))))

(ert-deftest magnus-headless-migration-birth-uses-provider-session-validator ()
  (let* ((invalid "another-provider-session")
         (command
          (magnus-test-birth-transport--emit
           (json-encode `((type . "session") (session_id . ,invalid)))
           (json-encode
            '((type . "result") (value . ((receipt . "proof")))))))
         completion process)
    (unwind-protect
        (progn
          (setq process
                (magnus-headless-start
                 'magnus-test-birth-transport
                 (magnus-test-birth-transport--request command)
                 (list :on-complete
                       (lambda (_process result) (setq completion result)))))
          (magnus-test-birth-transport--wait (lambda () completion))
          (should-not (plist-get completion :success-p))
          (should (plist-get completion :decode-errors)))
      (when (and process (process-live-p process))
        (magnus-headless-cancel process t)))))

(ert-deftest magnus-process-promotion-supports-opaque-provider-sessions ()
  (let ((magnus-provider--registry
         (copy-hash-table magnus-provider--registry))
        (magnus-instances nil)
        (magnus-test-birth-transport--stage-arguments nil)
        (instance
         (magnus-instance--create
          :id "gemini-child" :name "bright-owl" :directory default-directory
          :provider 'gemini-fixture :kind 'interactive :status 'stopped))
        runtime)
    (magnus-provider-register
     'gemini-fixture
     '((migration-session-id-p
        . magnus-test-birth-transport--session-id-p)
       (migration-stage-resume
        . magnus-test-birth-transport--stage-resume)
       (stop . ignore)))
    (unwind-protect
        (progn
          (setq runtime
                (magnus-process-stage-resume
                 instance "opaque-thread:gemini-42" "gemini-pro" "deep"))
          (should (magnus-process-staged-resume-p instance runtime))
          (should
           (equal magnus-test-birth-transport--stage-arguments
                  '("opaque-thread:gemini-42" "gemini-pro" "deep"))))
      (when runtime
        (magnus-process-discard-staged-resume instance runtime)))))

(ert-deftest magnus-claude-migration-birth-is-restricted-and-persistent ()
  (let* ((evidence (make-temp-file "magnus-birth-view-" t))
         (request
          (list :purpose 'migration-birth
                :directory default-directory
                :evidence-directory evidence
                :prompt "Read inherited-memory.md and return the receipt"
                :schema-json "{\"type\":\"object\"}"
                :name "new-owl"
                :model "claude-test"
                :effort 'high))
         spec command)
    (unwind-protect
        (progn
          (setq spec (magnus-headless--provider-spec 'claude request)
                command (plist-get spec :command))
          (dolist (flag '("--safe-mode" "--restricted" "--strict-mcp-config"
                          "--system-prompt-snapshot" "--session-id"
                          "--json-schema" "--add-dir"))
            (should (member flag command)))
          (should (equal (plist-get spec :success-requires)
                         '(terminal structured-result session)))
          (should (equal (plist-get spec :candidate-session-id)
                         (cadr (member "--session-id" command))))
          (should-not (member "--resume" command))
          (should-not (member "--no-session-persistence" command))
          (should-not (string-match-p "Write\\|Edit\\|Bash\\|WebFetch"
                                      magnus-claude-migration-birth-tools)))
      (delete-directory evidence t))))

(ert-deftest magnus-codex-migration-birth-is-isolated-read-only-and-persistent ()
  (let ((schema (make-temp-file "magnus-birth-schema-"))
        (evidence (make-temp-file "magnus-birth-view-" t)))
    (unwind-protect
        (let* ((spec
                (magnus-headless--provider-spec
                 'codex
                 (list :purpose 'migration-birth
                       :directory default-directory
                       :evidence-directory evidence
                       :prompt "Read inherited-memory.md and return receipt"
                       :schema-file schema
                       :model "gpt-test"
                       :effort 'high
                       :name "new-owl")))
               (command (plist-get spec :command)))
          (dolist (argument '("--sandbox" "read-only" "--ignore-user-config"
                              "--ignore-rules" "apps" "plugins" "hooks"
                              "approval_policy=\"never\"" "mcp_servers={}"
                              "--skip-git-repo-check" "--output-schema"))
            (should (member argument command)))
          (should (equal (cadr (member "--cd" command))
                         (expand-file-name evidence)))
          (should (equal (plist-get spec :success-requires)
                         '(terminal structured-result session)))
          (should-not (member "--add-dir" command))
          (should-not (member "--ephemeral" command))
          (should-not (member "resume" command)))
      (delete-file schema)
      (delete-directory evidence t))))

(ert-deftest magnus-claude-birth-evidence-requires-linked-structured-output ()
  "Claude birth proof is the exact first turn and its linked tool result."
  (let* ((file (make-temp-file "magnus-claude-birth-"))
         (prompt "Exact private birth prompt")
         (receipt (make-string 64 ?a))
         (instance
          (magnus-instance--create
           :id "claude-birth" :name "new-hare" :directory default-directory
           :provider 'claude :kind 'interactive :status 'stopped
           :session-id "claude-birth-session"))
         (prompt-entry
          `((type . "user")
            (message . ((role . "user") (content . ,prompt)))))
         (tool-use
          `((type . "assistant")
            (message
             . ((role . "assistant")
                (content
                 . [((type . "tool_use")
                     (name . "StructuredOutput")
                     (id . "toolu_birth")
                     (input . ((receipt . ,receipt))))])))))
         (tool-result
          '((type . "user")
            (message
             . ((role . "user")
                (content
                 . [((type . "tool_result")
                     (tool_use_id . "toolu_birth")
                     (is_error . :json-false))]))))))
    (unwind-protect
        (cl-letf (((symbol-function 'magnus-claude-history-files)
                   (lambda (_instance) (list file))))
          (with-temp-file file
            (dolist (entry (list prompt-entry tool-use tool-result))
              (insert (json-encode entry) "\n")))
          (should (magnus-claude-birth-evidence-p
                   instance prompt receipt))
          ;; Sidechain protocol traffic cannot prove the resumed main turn.
          (with-temp-file file
            (dolist (entry
                     (list prompt-entry
                           (cons '(isSidechain . t) tool-use)
                           (cons '(isSidechain . t) tool-result)))
              (insert (json-encode entry) "\n")))
          (should-not (magnus-claude-birth-evidence-p
                       instance prompt receipt))
          ;; A visible second user turn closes the private birth candidate.
          (with-temp-file file
            (dolist (entry
                     (list prompt-entry
                           '((type . "user")
                             (message . ((role . "user")
                                         (content . "Another turn"))))
                           tool-use tool-result))
              (insert (json-encode entry) "\n")))
          (should-not (magnus-claude-birth-evidence-p
                       instance prompt receipt))
          ;; A partial final record is not durable evidence.
          (with-temp-file file
            (insert (json-encode prompt-entry) "\n"
                    (json-encode tool-use) "\n"
                    (json-encode tool-result)))
          (should-not (magnus-claude-birth-evidence-p
                       instance prompt receipt)))
      (delete-file file))))

(ert-deftest magnus-codex-birth-evidence-requires-exact-complete-first-turn ()
  "Codex birth proof rejects later turns and partial receipt records."
  (let* ((file (make-temp-file "magnus-codex-birth-"))
         (prompt "Exact private birth prompt")
         (receipt (make-string 64 ?b))
         (instance
          (magnus-instance--create
           :id "codex-birth" :name "new-owl" :directory default-directory
           :provider 'codex :kind 'interactive :status 'stopped
           :session-id "127ade9d-3af6-43d8-a814-0e2035e85fb1"))
         (user-entry
          `((type . "event_msg")
            (payload . ((type . "user_message") (message . ,prompt)))))
         (receipt-entry
          `((type . "event_msg")
            (payload
             . ((type . "agent_message")
                (message . ,(json-encode `((receipt . ,receipt)))))))))
    (unwind-protect
        (cl-letf (((symbol-function 'magnus-codex-birth-history-files)
                   (lambda (_instance) (list file))))
          (with-temp-file file
            (insert (json-encode user-entry) "\n"
                    (json-encode receipt-entry) "\n"))
          (should (magnus-codex-birth-evidence-p instance prompt receipt))
          (with-temp-file file
            (insert
             (json-encode user-entry) "\n"
             (json-encode
              '((type . "event_msg")
                (payload . ((type . "user_message")
                            (message . "Another turn")))))
             "\n"
             (json-encode receipt-entry) "\n"))
          (should-not
           (magnus-codex-birth-evidence-p instance prompt receipt))
          (with-temp-file file
            (insert (json-encode user-entry) "\n"
                    (json-encode receipt-entry)))
          (should-not
           (magnus-codex-birth-evidence-p instance prompt receipt)))
      (delete-file file))))

(ert-deftest magnus-codex-history-keeps-large-valid-session-metadata ()
  (let* ((home (make-temp-file "magnus-codex-history-" t))
         (directory (expand-file-name "sessions/2026/12/01" home))
         (session-id "127ade9d-3af6-43d8-a814-0e2035e85fb1")
         (root-file (expand-file-name "rollout-root.jsonl" directory))
         (continuation (expand-file-name "rollout-continuation.jsonl" directory))
         (process-environment
          (cons (concat "CODEX_HOME=" home)
                (cl-remove-if
                 (lambda (entry) (string-prefix-p "CODEX_HOME=" entry))
                 process-environment)))
         (instance
          (magnus-instance--create
           :id "codex-history-owner"
           :name "history-owl"
           :directory default-directory
           :provider 'codex
           :kind 'interactive
           :status 'stopped
           :session-id session-id)))
    (unwind-protect
        (progn
          (make-directory directory t)
          (dolist (file (list root-file continuation))
            (with-temp-file file
              (insert
               (json-encode
                `((timestamp . "2026-12-01T00:00:00Z")
                  (type . "session_meta")
                  (payload . ((session_id . ,session-id)
                              (padding . ,(make-string 70000 ?x))))))
               "\n"
               (json-encode
                '((timestamp . "2026-12-01T00:00:01Z")
                  (type . "event_msg")
                  (payload . ((type . "agent_message")
                              (message . "kept")))))
               "\n")))
          (should (equal (sort (magnus-codex-history-files instance)
                               #'string<)
                         (sort (list root-file continuation) #'string<))))
      (delete-directory home t))))

(ert-deftest magnus-codex-staged-resume-command-has-no-second-turn ()
  (let* ((session-id "127ade9d-3af6-43d8-a814-0e2035e85fb1")
         (instance
          (magnus-instance--create
           :id "private-child"
           :name "private-owl"
           :directory default-directory
           :provider 'codex
           :kind 'interactive
           :status 'stopped
           :session-id session-id))
         (command
          (magnus-codex--tui-command instance nil "gpt-test" 'high))
         (ordinary (magnus-codex--tui-command instance)))
    (should (string-match-p (regexp-quote session-id) command))
    (should (string-match-p "--model gpt-test" command))
    (should (string-match-p "model_reasoning_effort" command))
    (should (string-suffix-p session-id command))
    (should-not (string-match-p "--model gpt-test" ordinary))
    (should-not (string-match-p "model_reasoning_effort" ordinary))))

(ert-deftest magnus-codex-staged-resume-stays-private-until-adoption ()
  (let* ((magnus-instances nil)
         (session-id "127ade9d-3af6-43d8-a814-0e2035e85fb1")
         (instance
          (magnus-instance--create
           :id "private-staged-child"
           :name "private-staged-owl"
           :directory default-directory
           :provider 'codex
           :kind 'interactive
           :status 'stopped))
         (buffer (generate-new-buffer " *magnus-staged-codex*"))
         (process
          (make-process
           :name "magnus-staged-codex-fixture"
           :buffer buffer
           :command (list (or (executable-find "sh") shell-file-name)
                          shell-command-switch "sleep 5")
           :noquery t))
         (changed 0)
         (ready 0)
         (direct-command nil)
         (magnus-codex-tui-ready-delay 0.0)
         (magnus-instances-changed-hook
          (list (lambda () (setq changed (1+ changed)))))
         (magnus-process-ready-hook
          (list (lambda (_instance) (setq ready (1+ ready))))))
    (unwind-protect
        (cl-letf (((symbol-function 'magnus-terminal-create-command-buffer)
                   (lambda (_name command &optional _environment)
                     (setq direct-command command)
                     buffer))
                  ((symbol-function 'executable-find)
                   (lambda (_program) "/usr/bin/codex"))
                  ((symbol-function 'vterm-send-string)
                   (lambda (&rest _arguments)
                     (ert-fail "staged resume typed into an idle shell")))
                  ((symbol-function 'vterm-send-return)
                   (lambda (&rest _arguments)
                     (ert-fail "staged resume submitted through a timer"))))
          (should
           (eq (magnus-codex-stage-resume
                instance session-id "gpt-test" 'high)
               buffer))
          (should (string-match-p (regexp-quote session-id) direct-command))
          (should-not (magnus-instances-get (magnus-instance-id instance)))
          (should (eq (process-get process 'magnus-process-stage-state)
                      'staged))
          (should
           (process-get process 'magnus-process-stage-launch-ready))
          (should (eq (magnus-instance-buffer instance) buffer))
          (should (eq (magnus-instance-status instance) 'running))
          (should (equal (magnus-instance-session-id instance) session-id))
          (should (= changed 0))
          (process-put process 'magnus-codex-ready t)
          (process-put process 'magnus-codex-ready-hook-pending t)
          (magnus-codex--maybe-run-ready-hook process)
          (should (process-get process 'magnus-process-stage-ready))
          (should (= ready 0)))
      (when (process-live-p process)
        (process-put process 'magnus-process-stage-state 'discarded)
        (delete-process process))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest magnus-codex-staged-resume-rejects-native-launch-failure ()
  (let* ((magnus-instances nil)
         (magnus-codex-tui-ready-delay 0.1)
         (session-id "127ade9d-3af6-43d8-a814-0e2035e85fb1")
         (instance
          (magnus-instance--create
           :id "failed-staged-child"
           :name "failed-staged-owl"
           :directory default-directory
           :provider 'codex
           :kind 'interactive
           :status 'stopped))
         (buffer (generate-new-buffer " *magnus-failed-staged-codex*"))
         (process
          (make-process
           :name "magnus-failed-staged-codex-fixture"
           :buffer buffer
           :command (list (or (executable-find "sh") shell-file-name)
                          shell-command-switch "sleep 0.01; exit 23")
           :noquery t))
         direct-command)
    (cl-letf (((symbol-function 'magnus-terminal-create-command-buffer)
               (lambda (_name command &optional _environment)
                 (setq direct-command command)
                 buffer))
              ((symbol-function 'executable-find)
               (lambda (_program) "/usr/bin/codex")))
      (let ((err
             (should-error
              (magnus-codex-stage-resume
               instance session-id "rejected-model" 'high))))
        (should
         (string-match-p
          "\\(?:exited before\\|Could not start a vterm\\)"
          (error-message-string err)))))
    (should (string-match-p (regexp-quote session-id) direct-command))
    (should-not (process-live-p process))
    (should-not (buffer-live-p buffer))
    (should-not (magnus-instance-buffer instance))
    (should (eq (magnus-instance-status instance) 'stopped))
    (should-not (magnus-instance-session-id instance))))

(ert-deftest magnus-claude-staged-resume-rejects-native-launch-failure ()
  "A live PTY is not sufficient if the native Claude command exits at startup."
  (let* ((magnus-instances nil)
         (magnus-process-staged-launch-delay 0.2)
         (session-id "127ade9d-3af6-43d8-a814-0e2035e85fb1")
         (instance
          (magnus-instance--create
           :id "private-claude-child" :name "private-claude"
           :directory default-directory :provider 'claude :kind 'interactive
           :status 'stopped))
         buffer process)
    (unwind-protect
        (cl-letf
            (((symbol-function 'magnus-terminal-create-command-buffer)
              (lambda (_name _command &optional _environment)
                (setq buffer (generate-new-buffer " *magnus-claude-fail*"))
                (setq process
                      (make-process
                       :name "magnus-claude-failing-resume"
                       :buffer buffer
                       :command
                       (list (or (executable-find "sh") shell-file-name)
                             shell-command-switch "sleep 0.05; exit 23")
                       :noquery t))
                buffer)))
          (should-error
           (magnus-process-stage-resume instance session-id nil nil))
          (should-not (magnus-instances-get (magnus-instance-id instance)))
          (should (eq (magnus-instance-status instance) 'stopped)))
      (when (and process (process-live-p process)) (delete-process process))
      (when (and buffer (buffer-live-p buffer)) (kill-buffer buffer)))))

(ert-deftest magnus-codex-adopted-staged-exit-publishes-normal-lifecycle ()
  (let* ((magnus-instances nil)
         (instance
          (magnus-instance--create
           :id "adopted-staged-child"
           :name "adopted-staged-owl"
           :directory default-directory
           :provider 'codex
           :kind 'interactive
           :status 'running
           :session-id "127ade9d-3af6-43d8-a814-0e2035e85fb1"))
         (buffer (generate-new-buffer " *magnus-adopted-staged-codex*"))
         (process
          (make-process
           :name "magnus-adopted-staged-codex-fixture"
           :buffer buffer
           :command (list (or (executable-find "sh") shell-file-name)
                          shell-command-switch "sleep 5")
           :noquery t))
         (changed 0)
         (magnus-instances-changed-hook
          (list (lambda () (setq changed (1+ changed))))))
    (unwind-protect
        (progn
          (setf (magnus-instance-buffer instance) buffer)
          (process-put process 'magnus-process-stage-state 'staged)
          (process-put process 'magnus-process-stage-launch-ready t)
          (magnus-codex--setup-tui-sentinel instance buffer)
          (magnus-instances-add instance)
          (setq changed 0)
          (magnus-process-activate-staged-resume
           instance (cons buffer process))
          (should-not (process-get process 'magnus-process-stage-state))
          (delete-process process)
          (let ((deadline (+ (float-time) 1.0)))
            (while (and (not (eq (magnus-instance-status instance) 'stopped))
                        (< (float-time) deadline))
              (accept-process-output nil 0.01)))
          (should (eq (magnus-instance-status instance) 'stopped))
          (should (> changed 0)))
      (when (process-live-p process)
        (delete-process process))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(provide 'magnus-migration-birth-transport-tests)
;;; magnus-migration-birth-transport-tests.el ends here
