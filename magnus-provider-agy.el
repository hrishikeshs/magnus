;;; magnus-provider-agy.el --- Antigravity CLI provider for Magnus -*- lexical-binding: t -*-

;; Copyright (C) 2026 Hrishikesh S
;; Author: Hrishikesh S <hrish2006@gmail.com>
;; Version: 0.1.0
;; URL: https://github.com/hrishikeshs/magnus
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Native Antigravity CLI (`agy') provider for Magnus.  Magnus launches `agy'
;; directly inside a vterm buffer, delivers coordination messages through that
;; terminal, discovers new conversation IDs from Antigravity's local transcript
;; logs so archived agents can be resumed, exposes thinking/assistant traces in
;; `magnus-trace', and supports headless `stream-json' reviews and agents.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'magnus-environment)
(require 'magnus-instances)
(require 'magnus-onboarding)
(require 'magnus-provider)
(require 'magnus-terminal)

(declare-function magnus-status-refresh "magnus-status")
(declare-function vterm-send-key "vterm" (key &optional shift meta ctrl))
(declare-function vterm-send-return "vterm" ())
(declare-function vterm-send-string "vterm" (string &optional paste-p))
(defvar magnus-buffer-name)
(defvar magnus-process-ready-hook nil)
(defvar magnus-process--instance-id nil)
(defvar magnus-process--transaction-runtime-buffer nil)

(defcustom magnus-agy-executable "agy"
  "Antigravity CLI executable or command prefix used for sessions.
The value may include established command-line arguments."
  :type 'string
  :group 'magnus)

(defcustom magnus-agy-home nil
  "Optional Antigravity CLI state directory containing `brain/'.
When nil, Magnus checks `ANTIGRAVITY_HOME' and then defaults to
`~/.gemini/antigravity-cli'."
  :type '(choice (const :tag "Default (~/.gemini/antigravity-cli)" nil)
                 directory)
  :group 'magnus)

(defcustom magnus-agy-extra-developer-instructions nil
  "Optional extra instructions for Magnus-managed Antigravity sessions."
  :type '(choice (const :tag "None" nil) string)
  :group 'magnus)

(defcustom magnus-agy-tui-ready-delay 1.0
  "Seconds after launch before queued input may be sent to Antigravity.
This protects the shell command and initial prompt from coordination messages
arriving during startup."
  :type 'number
  :group 'magnus)

(defcustom magnus-agy-session-capture-timeout 30
  "Seconds to wait for a new Antigravity TUI to record its conversation ID."
  :type 'number
  :group 'magnus)

(defconst magnus-agy--session-scan-limit (* 1024 1024)
  "Maximum transcript bytes inspected while identifying a new conversation.")

(defvar-local magnus-agy--instance nil
  "Magnus instance represented by the current Antigravity TUI buffer.")

(defun magnus-agy--command-prefix ()
  "Return configured Antigravity command as a nonempty argv prefix."
  (magnus-environment-command-prefix magnus-agy-executable "Antigravity"))

(defun magnus-agy--brain-root ()
  "Return the root directory containing Antigravity conversation folders."
  (let ((home (or magnus-agy-home
                  (let ((env (getenv "ANTIGRAVITY_HOME")))
                    (and (stringp env) (not (string-empty-p env)) env))
                  (expand-file-name ".gemini/antigravity-cli" "~"))))
    (expand-file-name "brain" home)))

(defun magnus-agy--transcript-path-for-id (conversation-id)
  "Return the compact transcript JSONL path for CONVERSATION-ID."
  (expand-file-name
   (concat (file-name-as-directory conversation-id)
           ".system_generated/logs/transcript.jsonl")
   (magnus-agy--brain-root)))

(defun magnus-agy--conversation-directories ()
  "Return current Antigravity conversation IDs under `brain/'."
  (let ((root (magnus-agy--brain-root)))
    (when (file-directory-p root)
      (condition-case nil
          (cl-remove-if-not
           (lambda (entry)
             (and (not (member entry '("." "..")))
                  (not (string-prefix-p "." entry))
                  (file-directory-p (expand-file-name entry root))))
           (directory-files root nil nil t))
        (file-error nil)))))

(defun magnus-agy--read-json-line ()
  "Read the JSON object on the current line, returning nil when incomplete."
  (condition-case nil
      (let ((json-object-type 'alist)
            (json-array-type 'list)
            (json-key-type 'symbol)
            (json-false nil)
            (json-null nil))
        (json-read-from-string
         (buffer-substring-no-properties
          (line-beginning-position) (line-end-position))))
    (error
     ;; Transcript lines may be observed while Antigravity is still writing.
     nil)))

(defun magnus-agy--transcript-matches-marker-p (file marker)
  "Return non-nil when transcript FILE records MARKER in an early user turn."
  (when (and (stringp marker)
             (not (string-empty-p marker))
             (file-regular-p file))
    (condition-case nil
        (with-temp-buffer
          (insert-file-contents file nil 0 magnus-agy--session-scan-limit)
          (goto-char (point-min))
          (let ((matched nil)
                (checked 0))
            (while (and (not matched) (< checked 20) (not (eobp)))
              (let ((record (magnus-agy--read-json-line)))
                (when (and (listp record)
                           (equal (alist-get 'type record) "USER_INPUT"))
                  (setq checked (1+ checked))
                  (let ((content (alist-get 'content record)))
                    (when (and (stringp content)
                               (string-search marker content))
                      (setq matched t)))))
              (forward-line 1))
            matched))
      (error
       ;; A concurrently written transcript is retried on the next bounded poll.
       nil))))

(defun magnus-agy--find-session-id (marker ids-before)
  "Find the new conversation ID matching MARKER, excluding IDS-BEFORE."
  (let ((candidates
         (cl-set-difference (magnus-agy--conversation-directories) ids-before
                            :test #'string=)))
    (cl-loop for id in candidates
             for file = (magnus-agy--transcript-path-for-id id)
             when (magnus-agy--transcript-matches-marker-p file marker)
             return id)))

(defun magnus-agy--tui-process (instance)
  "Return INSTANCE's live vterm process, or nil."
  (when-let ((buffer (magnus-instance-buffer instance)))
    (and (buffer-live-p buffer)
         (let ((process (get-buffer-process buffer)))
           (and (process-live-p process) process)))))

(defun magnus-agy--current-process-p (process instance)
  "Return non-nil when PROCESS is INSTANCE's current live terminal."
  (eq process (magnus-agy--tui-process instance)))

(defun magnus-agy--cancel-timer (process property)
  "Cancel PROCESS timer stored under PROPERTY, if any."
  (when-let ((timer (process-get process property)))
    (cancel-timer timer)
    (process-put process property nil)))

(defun magnus-agy--finish-session-capture (process)
  "Release session-capture state owned by PROCESS."
  (magnus-agy--cancel-timer process 'magnus-agy-capture-timer)
  (process-put process 'magnus-agy-capture-marker nil)
  (process-put process 'magnus-agy-ids-before nil)
  (process-put process 'magnus-agy-capture-deadline nil))

(defun magnus-agy--poll-session (process)
  "Capture the new Antigravity conversation ID owned by PROCESS."
  (let ((instance (process-get process 'magnus-agy-instance)))
    (cond
     ((not (magnus-agy--current-process-p process instance))
      (magnus-agy--finish-session-capture process))
     ((when-let ((session-id
                  (magnus-agy--find-session-id
                   (process-get process 'magnus-agy-capture-marker)
                   (process-get process 'magnus-agy-ids-before))))
        (magnus-instances-update instance :session-id session-id)
        (message "Magnus: captured Antigravity session %s for %s"
                 session-id (magnus-instance-name instance))
        (magnus-agy--finish-session-capture process)
        t))
     ((> (float-time) (process-get process 'magnus-agy-capture-deadline))
      (magnus-agy--finish-session-capture process)
      (message
       "Magnus: could not capture the Antigravity session for %s; the TUI remains usable"
       (magnus-instance-name instance))))))

(defun magnus-agy--watch-for-session (process instance marker ids-before)
  "Watch PROCESS for INSTANCE's conversation matching MARKER.
IDS-BEFORE contains conversation IDs that predate this launch."
  (process-put process 'magnus-agy-instance instance)
  (process-put process 'magnus-agy-capture-marker marker)
  (process-put process 'magnus-agy-ids-before ids-before)
  (process-put process 'magnus-agy-capture-deadline
               (+ (float-time) magnus-agy-session-capture-timeout))
  (process-put process 'magnus-agy-capture-timer
               (run-at-time 0.5 0.5 #'magnus-agy--poll-session process)))

(defun magnus-agy--instructions (instance)
  "Build Magnus identity and coordination instructions for Antigravity INSTANCE."
  (concat
   (magnus-onboarding-prompt instance)
   (when magnus-agy-extra-developer-instructions
     (concat "\n\nAntigravity-specific developer instructions:\n"
             magnus-agy-extra-developer-instructions))))

(defun magnus-agy--launch-marker (instance)
  "Return a unique session-correlation marker for INSTANCE."
  (concat "magnus-session-marker:"
          (secure-hash
           'sha256
           (format "%s:%s:%s" (magnus-instance-id instance)
                   (float-time) (random)))))

(defun magnus-agy--onboarding-prompt (instance initial-message marker)
  "Return first-turn onboarding for INSTANCE, INITIAL-MESSAGE, and MARKER."
  (concat
   (magnus-agy--instructions instance)
   (if initial-message
       (concat "\n\nInitial task from the user:\n" initial-message)
     (concat "\n\nNo separate task was supplied. Complete your orientation, "
             "report that you are ready, and then wait for the user."))
   "\n\nInternal Magnus session marker: " marker
   ". Leave this marker in the session history; do not repeat it in replies."))

(defun magnus-agy--tui-command (instance &optional initial-message)
  "Return the shell command for INSTANCE and optional INITIAL-MESSAGE."
  (let ((session-id (magnus-instance-session-id instance)))
    (mapconcat
     #'shell-quote-argument
     (append (list "exec")
             (magnus-agy--command-prefix)
             (when session-id (list "--resume" session-id))
             (when (and (stringp initial-message)
                        (not (string-empty-p initial-message)))
               (list (format "--prompt-interactive=%s" initial-message))))
     " ")))

(defun magnus-agy--setup-tui-sentinel (instance buffer)
  "Track INSTANCE's interactive Antigravity process in BUFFER."
  (when-let ((process (get-buffer-process buffer)))
    (process-put process 'magnus-agy-instance instance)
    (set-process-sentinel
     process
     (lambda (terminal _event)
       (unless (process-live-p terminal)
         (dolist (property '(magnus-agy-capture-timer
                             magnus-agy-ready-timer))
           (magnus-agy--cancel-timer terminal property))
         (magnus-terminal-release-process terminal)
         (let ((current (and (buffer-live-p buffer)
                             (get-buffer-process buffer))))
           (when (and (eq buffer (magnus-instance-buffer instance))
                      (or (null current) (eq terminal current)))
             (unless (eq (magnus-instance-status instance) 'purged)
               (magnus-instances-update instance :status 'stopped))
             (when (and (boundp 'magnus-buffer-name)
                        (get-buffer magnus-buffer-name))
               (magnus-status-refresh)))))))))

(defun magnus-agy--rollback-tui-spawn
    (instance buffer process command-timer submit-timer)
  "Roll back one failed Antigravity TUI launch for INSTANCE.
BUFFER and PROCESS are the exact runtime allocated by this launch.
Never detach or kill a replacement process that has since claimed BUFFER."
  (dolist (timer (list command-timer submit-timer))
    (when (timerp timer)
      (cancel-timer timer)))
  (when (processp process)
    (dolist (property '(magnus-agy-capture-timer
                        magnus-agy-ready-timer))
      (ignore-errors (magnus-agy--cancel-timer process property))))
  (when (processp process)
    (magnus-terminal-release-process process))
  (let* ((current (and (buffer-live-p buffer)
                       (get-buffer-process buffer)))
         (owned (and (bufferp buffer)
                     (eq buffer (magnus-instance-buffer instance))
                     (or (null current) (eq process current)))))
    (when owned
      (condition-case err
          (magnus-instances-update instance :buffer nil :status 'stopped)
        (error
         (message "Magnus: Antigravity startup rollback hook failed for %s: %s"
                  (magnus-instance-name instance)
                  (error-message-string err)))))
    (when (processp process)
      (ignore-errors (set-process-query-on-exit-flag process nil))
      (when (process-live-p process)
        (ignore-errors (delete-process process))))
    (when (and (buffer-live-p buffer)
               (let ((attached (get-buffer-process buffer)))
                 (or (null attached) (eq attached process))))
      (ignore-errors (kill-buffer buffer)))))

(defun magnus-agy--spawn-tui (instance prompt &optional marker ids-before)
  "Launch INSTANCE's native Antigravity TUI with PROMPT.
When MARKER is non-nil, capture its new session against IDS-BEFORE."
  (let* ((buffer-name (format "*agy:%s*" (magnus-instance-name instance)))
         (default-directory (magnus-instance-directory instance))
         (command (magnus-agy--tui-command instance prompt))
         buffer
         process
         command-timer
         submit-timer
         started)
    (unwind-protect
        (progn
          (setq buffer (magnus-terminal-create-buffer buffer-name))
          (setq process (get-buffer-process buffer))
          (when (and (consp magnus-process--transaction-runtime-buffer)
                     (null (car magnus-process--transaction-runtime-buffer)))
            (setcar magnus-process--transaction-runtime-buffer
                    (cons buffer process)))
          (unless (process-live-p process)
            (user-error "Could not start a vterm for Antigravity instance `%s'"
                        (magnus-instance-name instance)))
          (with-current-buffer buffer
            (setq-local magnus-agy--instance instance)
            (setq-local magnus-process--instance-id
                        (magnus-instance-id instance)))
          (magnus-instances-update instance :buffer buffer :status 'running)
          (magnus-agy--setup-tui-sentinel instance buffer)
          (when marker
            (magnus-agy--watch-for-session
             process instance marker ids-before))
          (setq command-timer
                (run-with-timer
                 0.1 nil
                 (lambda ()
                   (when (magnus-agy--current-process-p process instance)
                     (with-current-buffer buffer
                       (vterm-send-string command))))))
          (setq submit-timer
                (run-with-timer
                 0.5 nil
                 (lambda ()
                   (when (magnus-agy--current-process-p process instance)
                     (with-current-buffer buffer
                       (vterm-send-return))
                     (process-put
                      process 'magnus-agy-ready-timer
                      (run-with-timer
                       magnus-agy-tui-ready-delay nil
                       (lambda ()
                         (when (magnus-agy--current-process-p
                                process instance)
                           (process-put process 'magnus-agy-ready-timer nil)
                           (process-put process 'magnus-agy-ready t)
                           (process-put
                            process 'magnus-agy-ready-hook-pending t)
                           (magnus-terminal-drain process)
                           (magnus-agy--maybe-run-ready-hook process)))))))))
          (when (and (boundp 'magnus-buffer-name)
                     (get-buffer magnus-buffer-name))
            (magnus-status-refresh))
          (setq started t)
          buffer)
      (unless started
        (magnus-agy--rollback-tui-spawn
         instance buffer process command-timer submit-timer)))))

(defun magnus-agy-start (instance &optional initial-message)
  "Start or resume Antigravity INSTANCE with optional INITIAL-MESSAGE."
  (when (magnus-agy-running-p instance)
    (user-error "Antigravity instance `%s' is already running"
                (magnus-instance-name instance)))
  (let* ((prefix (magnus-agy--command-prefix))
         (program (car prefix)))
    (unless (or (executable-find program)
                (and (file-name-absolute-p program)
                     (file-executable-p program)))
      (user-error "Cannot find Antigravity executable: %s" program)))
  (when-let ((old-buffer (magnus-instance-buffer instance)))
    (when (buffer-live-p old-buffer)
      (magnus-terminal--discard-buffer old-buffer)))
  (unless (and (null (magnus-instance-buffer instance))
               (eq (magnus-instance-status instance) 'stopped))
    (magnus-instances-update instance :buffer nil :status 'stopped))
  (if (magnus-instance-session-id instance)
      (magnus-agy--spawn-tui instance initial-message)
    (let* ((marker (magnus-agy--launch-marker instance))
           (prompt (magnus-agy--onboarding-prompt
                    instance initial-message marker))
           (ids-before (magnus-agy--conversation-directories)))
      (magnus-agy--spawn-tui instance prompt marker ids-before))))

(defun magnus-agy--delivery-ready-p (process)
  "Return non-nil when PROCESS's Antigravity composer accepts automation."
  (process-get process 'magnus-agy-ready))

(defun magnus-agy--maybe-run-ready-hook (process)
  "Run PROCESS's deferred ready hook once earlier input has drained."
  (let ((instance (process-get process 'magnus-agy-instance)))
    (when (and (process-get process 'magnus-agy-ready-hook-pending)
               (process-get process 'magnus-agy-ready)
               (magnus-terminal-delivery-idle-p process)
               (magnus-agy--current-process-p process instance))
      (process-put process 'magnus-agy-ready-hook-pending nil)
      (condition-case err
          (run-hook-with-args 'magnus-process-ready-hook instance)
        (error
         (message "Magnus: process-ready hook failed for %s: %s"
                  (magnus-instance-name instance)
                  (error-message-string err)))))))

(defun magnus-agy-send (instance text &optional accepted scope)
  "Queue TEXT for serialized delivery through INSTANCE's native TUI.
ACCEPTED is invoked after bracketed paste and Return reach vterm.
SCOPE defaults to `agy'."
  (let ((process (magnus-agy--tui-process instance)))
    (unless process
      (user-error "Antigravity instance `%s' is not running"
                  (magnus-instance-name instance)))
    (magnus-terminal-submit
     instance text accepted
     :ready-p #'magnus-agy--delivery-ready-p
     :settle-delay 0.1
     :idle #'magnus-agy--maybe-run-ready-hook
     :scope (or scope 'agy))))

(defun magnus-agy-try-send (instance text &optional accepted)
  "Try to submit ephemeral TEXT to INSTANCE without pre-queuing it.
ACCEPTED is called once input reaches vterm."
  (let ((process (magnus-agy--tui-process instance)))
    (unless process
      (user-error "Antigravity instance `%s' is not running"
                  (magnus-instance-name instance)))
    (magnus-terminal-try-submit
     instance text
     :ready-p #'magnus-agy--delivery-ready-p
     :settle-delay 0.1
     :accepted accepted
     :idle #'magnus-agy--maybe-run-ready-hook)))

(defun magnus-agy-interrupt (instance)
  "Interrupt Antigravity INSTANCE through its native TUI."
  (let ((buffer (magnus-instance-buffer instance)))
    (unless (magnus-agy--tui-process instance)
      (user-error "Antigravity instance `%s' is not running"
                  (magnus-instance-name instance)))
    (with-current-buffer buffer
      (vterm-send-key "C-c"))))

(defun magnus-agy--finish-stop (instance buffer process force)
  "Finish stopping INSTANCE's captured BUFFER and exact PROCESS.
FORCE kills the process immediately; a replacement process is untouched."
  (when (processp process)
    (set-process-query-on-exit-flag process nil)
    (when (process-live-p process)
      (if force (kill-process process) (delete-process process))))
  (when (and (buffer-live-p buffer)
             (let ((attached (get-buffer-process buffer)))
               (or (null attached) (eq attached process))))
    (kill-buffer buffer))
  (when (and (eq buffer (magnus-instance-buffer instance))
             (or (not (buffer-live-p buffer))
                 (let ((attached (get-buffer-process buffer)))
                   (or (null attached) (eq attached process)))))
    (unless (eq (magnus-instance-status instance) 'purged)
      (magnus-instances-update instance :status 'stopped :buffer nil))))

(defun magnus-agy-stop (instance &optional force)
  "Stop Antigravity INSTANCE's native TUI.
FORCE kills the terminal immediately; otherwise interrupt before closing it."
  (let* ((buffer (magnus-instance-buffer instance))
         (process (magnus-agy--tui-process instance)))
    (when (and process
               (not (magnus-instance-session-id instance))
               (process-get process 'magnus-agy-capture-marker))
      (magnus-agy--poll-session process))
    (unless (eq (magnus-instance-status instance) 'purged)
      (magnus-instances-update instance :status 'stopped))
    (if (and (buffer-live-p buffer) (process-live-p process))
        (if force
            (magnus-agy--finish-stop instance buffer process t)
          (with-current-buffer buffer
            (vterm-send-key "C-c"))
          (run-with-timer 0.5 nil
                          #'magnus-agy--finish-stop
                          instance buffer process nil))
      (magnus-agy--finish-stop instance buffer process force))))

(defun magnus-agy-running-p (instance)
  "Return non-nil when Antigravity INSTANCE has a live native TUI."
  (and (magnus-agy--tui-process instance) t))

(defun magnus-agy-switch-to (instance)
  "Switch to Antigravity INSTANCE, resuming its TUI when necessary."
  (unless (magnus-agy-running-p instance)
    (magnus-agy-start instance))
  (pop-to-buffer (magnus-instance-buffer instance)))

;;; Trace support

(defun magnus-agy-trace-file (instance)
  "Return the transcript JSONL file for Antigravity INSTANCE, or nil."
  (when-let ((session-id (magnus-instance-session-id instance)))
    (let ((file (magnus-agy--transcript-path-for-id session-id)))
      (when (file-regular-p file)
        file))))

(defun magnus-agy--unwrap-user-request (text)
  "Extract the inner user prompt from Antigravity XML wrappers in TEXT."
  (if (and (stringp text)
           (string-match
            "<USER_REQUEST>\n?\\(\\(?:.\\|\n\\)*?\\)\n?</USER_REQUEST>"
            text))
      (string-trim (match-string 1 text))
    (and (stringp text) (string-trim text))))

(defun magnus-agy-trace-entry (_instance entry)
  "Normalize one Antigravity transcript JSONL ENTRY for `magnus-trace'."
  (let ((type (alist-get 'type entry))
        (timestamp (alist-get 'created_at entry)))
    (pcase type
      ("USER_INPUT"
       (let ((text (magnus-agy--unwrap-user-request
                    (alist-get 'content entry))))
         (when (and (stringp text) (not (string-empty-p text)))
           `((type . "user")
             (timestamp . ,timestamp)
             (message . ((content . ,text)))))))
      ("PLANNER_RESPONSE"
       (let ((thinking (alist-get 'thinking entry))
             (content (alist-get 'content entry))
             blocks)
         (when (and (stringp thinking)
                    (not (string-empty-p (string-trim thinking))))
           (push `((type . "thinking") (thinking . ,(string-trim thinking)))
                 blocks))
         (when (and (stringp content)
                    (not (string-empty-p (string-trim content))))
           (push `((type . "text") (text . ,content))
                 blocks))
         (when blocks
           `((type . "assistant")
             (timestamp . ,timestamp)
             (message . ((content . ,(vconcat (nreverse blocks))))))))))))

;;; Headless support

(defun magnus-agy--option-string (value)
  "Return optional CLI VALUE as a string."
  (cond
   ((null value) nil)
   ((symbolp value) (symbol-name value))
   ((stringp value) value)
   (t (format "%s" value))))

(defun magnus-agy--headless-environment ()
  "Return an isolated environment for a nested Antigravity headless process."
  (magnus-environment-without
   process-environment
   '("CLAUDECODE" "CODEX_THREAD_ID" "CODEX_CI")
   '("ANTHROPIC_" "CLAUDE_CODE_" "OPENAI_" "CODEX_")))

(defun magnus-agy-headless-review-spec (request)
  "Return an Antigravity headless review launch specification for REQUEST."
  (let* ((resumed-session (plist-get request :session-id))
         (schema-file (plist-get request :schema-file))
         (schema-json (plist-get request :schema-json))
         (schema (or schema-file schema-json))
         (model (magnus-agy--option-string (plist-get request :model)))
         (effort (magnus-agy--option-string (plist-get request :effort)))
         (evidence-directory (plist-get request :evidence-directory))
         (name (magnus-agy--option-string (plist-get request :name)))
         (prompt (plist-get request :prompt)))
    (unless (and (stringp schema) (not (string-empty-p schema)))
      (user-error "Antigravity headless reviews require a JSON schema"))
    (when (and resumed-session
               (not (and (stringp resumed-session)
                         (not (string-empty-p resumed-session)))))
      (user-error "Antigravity review session ID is invalid"))
    (list
     :command
     (append
      (magnus-agy--command-prefix)
      (list "--output-format" "stream-json"
            "--mode" "plan"
            "--disable-slash-commands"
            "--json-schema" schema)
      (when model (list "--model" model))
      (when effort (list "--effort" effort))
      (when evidence-directory
        (list "--add-dir" (expand-file-name evidence-directory)))
      (when resumed-session
        (list "--resume" resumed-session))
      (list (format "--print=%s" prompt)))
     :environment (magnus-agy--headless-environment)
     :decoder #'magnus-agy-headless-decode-event
     :success-requires '(terminal structured-result)
     :session-id resumed-session
     :name (and name (format "magnus-agy-review-%s" name)))))

(defun magnus-agy-headless-agent-spec (request)
  "Return an Antigravity fire-and-forget headless agent spec for REQUEST."
  (let ((model (magnus-agy--option-string (plist-get request :model)))
        (effort (magnus-agy--option-string (plist-get request :effort)))
        (name (magnus-agy--option-string (plist-get request :name)))
        (prompt (plist-get request :prompt)))
    (list
     :command
     (append
      (magnus-agy--command-prefix)
      (list "--output-format" "stream-json"
            "--disable-slash-commands")
      (when model (list "--model" model))
      (when effort (list "--effort" effort))
      (list (format "--print=%s" prompt)))
     :environment (magnus-agy--headless-environment)
     :decoder #'magnus-agy-headless-decode-event
     :success-requires '(terminal)
     :name (and name (format "magnus-agy-agent-%s" name)))))

(defun magnus-agy-headless-spec (request)
  "Return an Antigravity headless launch specification for REQUEST."
  (pcase (plist-get request :purpose)
    ('review (magnus-agy-headless-review-spec request))
    ('agent (magnus-agy-headless-agent-spec request))
    (purpose (user-error "Antigravity does not support headless purpose `%s'"
                         purpose))))

(defun magnus-agy--parse-structured-result (text)
  "Parse Antigravity structured result TEXT into alists and lists."
  (json-parse-string text
                     :object-type 'alist
                     :array-type 'list
                     :null-object nil
                     :false-object nil))

(defun magnus-agy--assistant-text (event)
  "Return concatenated visible assistant text from stream-json EVENT."
  (let* ((message (alist-get 'message event))
         (content (and (listp message) (alist-get 'content message)))
         (blocks (cond
                  ((vectorp content) (append content nil))
                  ((listp content) content))))
    (mapconcat
     #'identity
     (delq nil
           (mapcar
            (lambda (block)
              (when (and (listp block)
                         (equal (alist-get 'type block) "text")
                         (stringp (alist-get 'text block)))
                (alist-get 'text block)))
            blocks))
     "")))

(defun magnus-agy-headless-decode-event (event request)
  "Normalize one Antigravity stream-json EVENT for REQUEST."
  (let* ((type (alist-get 'type event))
         (subtype (alist-get 'subtype event))
         (status (alist-get 'status event))
         (session-entry (or (assq 'session_id event)
                            (assq 'conversation_id event)))
         (structured-entry (assq 'structured_output event))
         (result-text (or (alist-get 'result event)
                          (alist-get 'response event)))
         (assistant-text (and (equal type "assistant")
                              (magnus-agy--assistant-text event)))
         (cost-usd (alist-get 'cost_usd event))
         (canonical (list :type (or type "unknown")
                          :provider 'agy
                          :raw event)))
    (when (and (stringp assistant-text)
               (not (string-empty-p assistant-text)))
      (setq canonical (plist-put canonical :text assistant-text)))
    (when (numberp cost-usd)
      (setq canonical (plist-put canonical :cost-usd cost-usd)))
    (when session-entry
      (setq canonical
            (plist-put canonical :session-id (cdr session-entry))))
    (when structured-entry
      (setq canonical
            (plist-put canonical :structured-result
                       (cdr structured-entry))))
    (when (and (equal type "result")
               (or (plist-get request :schema-json)
                   (plist-get request :schema-file))
               (not structured-entry)
               (stringp result-text))
      (condition-case err
          (setq canonical
                (plist-put canonical :structured-result
                           (magnus-agy--parse-structured-result result-text)))
        (error
         (setq canonical
               (plist-put canonical :decode-error
                          (format "Antigravity result is not schema JSON: %s"
                                  (error-message-string err)))))))
    (when (equal type "result")
      (setq canonical (plist-put canonical :terminal t))
      (when (or (alist-get 'is_error event)
                (and subtype (not (equal subtype "success")))
                (and (stringp status)
                     (not (member (upcase status) '("SUCCESS" "OK")))))
        (setq canonical
              (plist-put
               canonical :error
               (list :subtype (or subtype status)
                     :message (or result-text
                                  (format "Antigravity result ended as %s"
                                          (or subtype status "an error"))))))))
    canonical))

(magnus-provider-register
 'agy
 '((start . magnus-agy-start)
   (resume . magnus-agy-start)
   (send . magnus-agy-send)
   (try-send . magnus-agy-try-send)
   (interrupt . magnus-agy-interrupt)
   (stop . magnus-agy-stop)
   (running-p . magnus-agy-running-p)
   (switch-to . magnus-agy-switch-to)
   (trace-file . magnus-agy-trace-file)
   (trace-entry . magnus-agy-trace-entry)
   (headless-spec . magnus-agy-headless-spec)))

(provide 'magnus-provider-agy)
;;; magnus-provider-agy.el ends here
