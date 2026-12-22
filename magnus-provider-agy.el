;;; magnus-provider-agy.el --- Antigravity CLI provider for Magnus -*- lexical-binding: t -*-

;; Copyright (C) 2026 Hrishikesh S
;; Author: Hrishikesh S <hrish2006@gmail.com>
;; Version: 0.1.0
;; URL: https://github.com/hrishikeshs/magnus
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Native Antigravity CLI (`agy') provider for Magnus.  Uses
;; `magnus-provider-tui' for vterm lifecycle/delivery and `magnus-headless' for
;; stream-json reviews and background agents.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'magnus-environment)
(require 'magnus-headless)
(require 'magnus-instances)
(require 'magnus-provider)
(require 'magnus-provider-tui)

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
  "Seconds after launch before queued input may be sent to Antigravity."
  :type 'number
  :group 'magnus)

(defcustom magnus-agy-session-capture-timeout 30
  "Seconds to wait for a new Antigravity TUI to record its conversation ID."
  :type 'number
  :group 'magnus)

(defcustom magnus-agy-trust-watch-timeout 600
  "Seconds to watch for first-time Antigravity workspace trust approval.
When an Antigravity session starts in a directory not yet listed in
`settings.json' `trustedWorkspaces', Magnus watches read-only for the
user to approve workspace trust and then sends an orientation follow-up
so the agent re-orients inside the attached repository."
  :type 'number
  :group 'magnus)

(defconst magnus-agy--session-scan-limit (* 1024 1024)
  "Maximum transcript bytes inspected while identifying a new conversation.")

(defvar-local magnus-agy--instance nil
  "Magnus instance represented by the current Antigravity TUI buffer.")

(defun magnus-agy--command-prefix ()
  "Return configured Antigravity command as a nonempty argv prefix."
  (magnus-environment-command-prefix magnus-agy-executable "Antigravity"))

(defun magnus-agy--tui-command (instance &optional initial-message)
  "Return the shell command for INSTANCE and optional INITIAL-MESSAGE."
  (let ((session-id (magnus-instance-session-id instance))
        (model (magnus-instance-effective-model instance)))
    (mapconcat
     #'shell-quote-argument
     (append (list "exec")
             (magnus-agy--command-prefix)
             (when model (list "--model" model))
             (when session-id (list "--resume" session-id))
             (when (and (stringp initial-message)
                        (not (string-empty-p initial-message)))
               (list (format "--prompt-interactive=%s" initial-message))))
     " ")))

(defconst magnus-agy--tui-spec
  (list :prefix "agy"
        :label "Antigravity"
        :scope 'agy
        :buffer-instance-var 'magnus-agy--instance
        :command-prefix-fn #'magnus-agy--command-prefix
        :tui-command-fn #'magnus-agy--tui-command
        :ready-delay-fn (lambda () magnus-agy-tui-ready-delay))
  "Shared native-TUI descriptor for Antigravity.")

;;; Conversation discovery

(defun magnus-agy--home-root ()
  "Return the Antigravity CLI state directory."
  (or magnus-agy-home
      (let ((env (getenv "ANTIGRAVITY_HOME")))
        (and (stringp env) (not (string-empty-p env)) env))
      (expand-file-name ".gemini/antigravity-cli" "~")))

(defun magnus-agy--brain-root ()
  "Return the root directory containing Antigravity conversation folders."
  (expand-file-name "brain" (magnus-agy--home-root)))

(defun magnus-agy--settings-file ()
  "Return the Antigravity CLI `settings.json' path."
  (expand-file-name "settings.json" (magnus-agy--home-root)))

(defun magnus-agy--canonical-directory (directory)
  "Return canonical path for DIRECTORY without trailing slash, or nil."
  (when (and (stringp directory) (not (string-empty-p directory)))
    (let ((expanded (expand-file-name directory)))
      (directory-file-name
       (or (ignore-errors (file-truename expanded)) expanded)))))

(defun magnus-agy--workspace-trusted-p (directory)
  "Return non-nil when DIRECTORY is listed in Antigravity `trustedWorkspaces'.
Reads `settings.json' strictly read-only and never modifies Antigravity state."
  (let ((target (magnus-agy--canonical-directory directory))
        (settings (magnus-agy--settings-file)))
    (when (and target (file-regular-p settings))
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents settings)
            (goto-char (point-min))
            (let* ((data (json-parse-buffer
                          :object-type 'alist
                          :array-type 'list
                          :null-object nil
                          :false-object nil))
                   (trusted (alist-get 'trustedWorkspaces data)))
              (and (listp trusted)
                   (cl-some (lambda (entry)
                              (equal target
                                     (magnus-agy--canonical-directory entry)))
                            trusted))))
        (error
         ;; A concurrently written settings.json is retried on the next poll.
         nil)))))

(defun magnus-agy--untrusted-workspace-instructions (directory)
  "Return first-turn guidance for untrusted Antigravity workspace DIRECTORY."
  (format
   (concat
    "Target repository: %s.\n"
    "This directory is not yet in Antigravity's trustedWorkspaces, so "
    "Antigravity may prompt the user for workspace trust while this first "
    "turn starts. If your tools only see an empty scratch directory right "
    "now, do NOT ask the user to manually attach a workspace—briefly reply "
    "that you are waiting for workspace trust approval for %s, and Magnus "
    "will nudge you to orient as soon as trust is approved.")
   directory directory))

(defun magnus-agy--post-trust-nudge (instance)
  "Return the post-trust orientation nudge for Antigravity INSTANCE."
  (let ((directory (magnus-instance-directory instance)))
    (format
     (concat
      "[From Magnus]: Workspace trust for %s is now approved and the "
      "repository is attached. Complete your orientation in %s (read "
      "applicable project guidance, \".magnus-coord.md\", and "
      "\".claude/magnus-instructions.md\" when present) and proceed with "
      "your initial task.")
     directory directory)))

(defun magnus-agy--combine-extra-instructions (primary secondary)
  "Combine optional PRIMARY and SECONDARY instruction blocks."
  (cond
   ((and primary secondary) (concat primary "\n\n" secondary))
   (primary primary)
   (t secondary)))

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
              (let ((record (magnus-provider-tui-read-json-line)))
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

(defun magnus-agy--finish-session-capture (process)
  "Release session-capture state owned by PROCESS."
  (magnus-provider-tui-cancel-timer process 'magnus-agy-capture-timer)
  (process-put process 'magnus-agy-capture-marker nil)
  (process-put process 'magnus-agy-ids-before nil)
  (process-put process 'magnus-agy-capture-deadline nil))

(defun magnus-agy--poll-session (process)
  "Capture the new Antigravity conversation ID owned by PROCESS."
  (let ((instance (process-get process 'magnus-agy-instance)))
    (cond
     ((not (magnus-provider-tui-current-process-p process instance))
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
  "Watch PROCESS for INSTANCE's conversation matching MARKER."
  (process-put process 'magnus-agy-instance instance)
  (process-put process 'magnus-agy-capture-marker marker)
  (process-put process 'magnus-agy-ids-before ids-before)
  (process-put process 'magnus-agy-capture-deadline
               (+ (float-time) magnus-agy-session-capture-timeout))
  (process-put process 'magnus-agy-capture-timer
               (run-at-time 0.5 0.5 #'magnus-agy--poll-session process)))

(defun magnus-agy--finish-trust-watch (process)
  "Release first-time workspace trust watch state owned by PROCESS."
  (magnus-provider-tui-cancel-timer process 'magnus-agy-trust-timer)
  (process-put process 'magnus-agy-trust-instance nil)
  (process-put process 'magnus-agy-trust-deadline nil)
  (process-put process 'magnus-agy-trust-mtime nil))

(defun magnus-agy--poll-workspace-trust (process)
  "Send an orientation follow-up when PROCESS's workspace becomes trusted."
  (let ((instance (process-get process 'magnus-agy-trust-instance)))
    (cond
     ((or (null instance)
          (not (magnus-provider-tui-current-process-p process instance)))
      (magnus-agy--finish-trust-watch process))
     ((> (float-time) (or (process-get process 'magnus-agy-trust-deadline) 0))
      (magnus-agy--finish-trust-watch process))
     (t
      (let* ((settings (magnus-agy--settings-file))
             (attrs (and (file-regular-p settings) (file-attributes settings)))
             (mtime (and attrs (file-attribute-modification-time attrs)))
             (prev-mtime (process-get process 'magnus-agy-trust-mtime)))
        (when (and mtime (not (equal mtime prev-mtime)))
          (process-put process 'magnus-agy-trust-mtime mtime)
          (when (magnus-agy--workspace-trusted-p
                 (magnus-instance-directory instance))
            (magnus-agy--finish-trust-watch process)
            (condition-case err
                (magnus-agy-send instance (magnus-agy--post-trust-nudge instance))
              (error
               (message "Magnus: post-trust nudge failed for %s: %s"
                        (magnus-instance-name instance)
                        (error-message-string err)))))))))))

(defun magnus-agy--watch-for-workspace-trust (process instance)
  "Watch PROCESS read-only until INSTANCE's directory is trusted by Antigravity."
  (let* ((settings (magnus-agy--settings-file))
         (attrs (and (file-regular-p settings) (file-attributes settings)))
         (mtime (and attrs (file-attribute-modification-time attrs))))
    (process-put process 'magnus-agy-trust-instance instance)
    (process-put process 'magnus-agy-trust-mtime mtime)
    (process-put process 'magnus-agy-trust-deadline
                 (+ (float-time) magnus-agy-trust-watch-timeout))
    (process-put process 'magnus-agy-trust-timer
                 (run-at-time 1.0 1.0 #'magnus-agy--poll-workspace-trust process))))

;;; Interactive lifecycle

(defun magnus-agy-start (instance &optional initial-message)
  "Start or resume Antigravity INSTANCE with optional INITIAL-MESSAGE."
  (magnus-provider-tui-start
   magnus-agy--tui-spec instance initial-message
   (lambda (inst msg)
     (let* ((directory (magnus-instance-directory inst))
            (trusted (magnus-agy--workspace-trusted-p directory))
            (extra (magnus-agy--combine-extra-instructions
                    magnus-agy-extra-developer-instructions
                    (unless trusted
                      (magnus-agy--untrusted-workspace-instructions directory))))
            (marker (magnus-provider-tui-launch-marker inst))
            (prompt (magnus-provider-tui-onboarding-prompt
                     inst msg marker "Antigravity" extra))
            (ids-before (magnus-agy--conversation-directories)))
       (magnus-provider-tui-spawn
        magnus-agy--tui-spec inst prompt
        (lambda (proc target)
          (magnus-agy--watch-for-session proc target marker ids-before)
          (unless trusted
            (magnus-agy--watch-for-workspace-trust proc target))))))))

(defun magnus-agy-send (instance text &optional accepted scope)
  "Queue TEXT for serialized delivery through INSTANCE's native TUI."
  (magnus-provider-tui-send magnus-agy--tui-spec instance text accepted scope))

(defun magnus-agy-try-send (instance text &optional accepted)
  "Try to submit ephemeral TEXT to INSTANCE without pre-queuing it."
  (magnus-provider-tui-try-send magnus-agy--tui-spec instance text accepted))

(defun magnus-agy-interrupt (instance)
  "Interrupt Antigravity INSTANCE through its native TUI."
  (magnus-provider-tui-interrupt magnus-agy--tui-spec instance))

(defun magnus-agy-stop (instance &optional force)
  "Stop Antigravity INSTANCE's native TUI."
  (magnus-provider-tui-stop
   instance force
   (lambda (process)
     (magnus-agy--finish-trust-watch process)
     (when (and (not (magnus-instance-session-id instance))
                (process-get process 'magnus-agy-capture-marker))
       (magnus-agy--poll-session process)))))

(defun magnus-agy-running-p (instance)
  "Return non-nil when Antigravity INSTANCE has a live native TUI."
  (magnus-provider-tui-running-p instance))

(defun magnus-agy-switch-to (instance)
  "Switch to Antigravity INSTANCE, resuming its TUI when necessary."
  (magnus-provider-tui-switch-to instance #'magnus-agy-start))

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

(defun magnus-agy--headless-environment ()
  "Return an isolated environment for a nested Antigravity headless process."
  (magnus-environment-without
   process-environment
   '("CLAUDECODE" "CODEX_THREAD_ID" "CODEX_CI")
   '("ANTHROPIC_" "CLAUDE_CODE_" "OPENAI_" "CODEX_")))

(defun magnus-agy-headless-review-spec (request)
  "Return an Antigravity headless review launch specification for REQUEST."
  (let* ((resumed-session (plist-get request :session-id))
         (schema (or (plist-get request :schema-file)
                     (plist-get request :schema-json)))
         (model (magnus-headless-option-string (plist-get request :model)))
         (effort (magnus-headless-option-string (plist-get request :effort)))
         (evidence-directory (plist-get request :evidence-directory))
         (name (magnus-headless-option-string (plist-get request :name)))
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
      (when resumed-session (list "--resume" resumed-session))
      (list (format "--print=%s" prompt)))
     :environment (magnus-agy--headless-environment)
     :decoder #'magnus-agy-headless-decode-event
     :success-requires '(terminal structured-result)
     :session-id resumed-session
     :name (and name (format "magnus-agy-review-%s" name)))))

(defun magnus-agy-headless-agent-spec (request)
  "Return an Antigravity fire-and-forget headless agent spec for REQUEST."
  (let ((model (magnus-headless-option-string (plist-get request :model)))
        (effort (magnus-headless-option-string (plist-get request :effort)))
        (name (magnus-headless-option-string (plist-get request :name)))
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

(defun magnus-agy-headless-decode-event (event request)
  "Normalize one Antigravity stream-json EVENT for REQUEST."
  (magnus-headless-decode-stream-json 'agy "Antigravity" event request))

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
