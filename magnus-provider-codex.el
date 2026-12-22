;;; magnus-provider-codex.el --- Native Codex TUI provider for Magnus -*- lexical-binding: t -*-

;; Copyright (C) 2026 Hrishikesh S
;; Author: Hrishikesh S <hrish2006@gmail.com>
;; Version: 0.1.0
;; URL: https://github.com/hrishikeshs/magnus
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Opt-in Codex support using the native Codex TUI as the single owner of each
;; session.  Delegates shared vterm lifecycle and delivery to
;; `magnus-provider-tui' while owning Codex rollout discovery, trace decoding,
;; and `codex exec' headless reviews.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'magnus-environment)
(require 'magnus-headless)
(require 'magnus-instances)
(require 'magnus-onboarding)
(require 'magnus-provider)
(require 'magnus-provider-tui)

(defcustom magnus-codex-executable "codex"
  "Codex executable or command prefix used for native TUI sessions.
The value may include established command-line arguments."
  :type 'string
  :group 'magnus)

(defcustom magnus-codex-extra-developer-instructions nil
  "Optional extra instructions for Magnus-managed Codex sessions."
  :type '(choice (const :tag "None" nil) string)
  :group 'magnus)

(defcustom magnus-codex-tui-ready-delay 1.0
  "Seconds after launch before queued input may be sent to Codex.
This protects the shell command and initial prompt from coordination messages
arriving during startup."
  :type 'number
  :group 'magnus)

(defcustom magnus-codex-session-capture-timeout 30
  "Seconds to wait for a new Codex TUI to record its session ID."
  :type 'number
  :group 'magnus)

(defconst magnus-codex--session-scan-limit (* 1024 1024)
  "Maximum rollout bytes inspected while identifying a new session.")

(defconst magnus-codex--metadata-scan-limit (* 64 1024)
  "Maximum rollout bytes inspected while reading session metadata.")

(defvar magnus-codex--session-file-cache (make-hash-table :test #'equal)
  "Codex session-root/session-ID keys to captured root rollout paths.")

(defvar magnus-codex--trace-file-cache (make-hash-table :test #'equal)
  "Codex session-root/session-ID keys to active trace rollout state.")

(defvar-local magnus-codex--instance nil
  "Magnus instance represented by the current Codex TUI buffer.")

(defun magnus-codex--command-prefix ()
  "Return configured Codex command as a nonempty argv prefix."
  (magnus-environment-command-prefix magnus-codex-executable "Codex"))

(defun magnus-codex--tui-command (instance &optional initial-message)
  "Return the shell command for INSTANCE and optional INITIAL-MESSAGE."
  (let ((session-id (magnus-instance-session-id instance))
        (model (magnus-instance-effective-model instance)))
    (mapconcat
     #'shell-quote-argument
     (append (list "exec") (magnus-codex--command-prefix)
             (when session-id (list "resume"))
             (when model (list "--model" model))
             (list "-C" (magnus-instance-directory instance))
             (when session-id (list session-id))
             (when initial-message (list initial-message)))
     " ")))

(defvar magnus-codex--tui-spec)

(defun magnus-codex--tui-process (instance)
  "Return INSTANCE's live vterm process, or nil."
  (magnus-provider-tui-process instance))

(defun magnus-codex--delivery-ready-p (process)
  "Return non-nil when PROCESS's Codex composer accepts automation."
  (magnus-provider-tui-delivery-ready-p magnus-codex--tui-spec process))

(defun magnus-codex--setup-tui-sentinel (instance buffer)
  "Track INSTANCE's interactive Codex process in BUFFER."
  (magnus-provider-tui-setup-sentinel magnus-codex--tui-spec instance buffer))

(defun magnus-codex--spawn-tui (instance prompt &optional marker files-before)
  "Launch INSTANCE's native TUI with PROMPT.
When MARKER is non-nil, capture its new session against FILES-BEFORE."
  (magnus-provider-tui-spawn
   magnus-codex--tui-spec instance prompt
   (when marker
     (lambda (process inst)
       (magnus-codex--watch-for-session process inst prompt files-before)))))

(defconst magnus-codex--tui-spec
  (list :prefix "codex"
        :label "Codex"
        :scope 'codex
        :buffer-instance-var 'magnus-codex--instance
        :command-prefix-fn #'magnus-codex--command-prefix
        :tui-command-fn #'magnus-codex--tui-command
        :ready-delay-fn (lambda () magnus-codex-tui-ready-delay)
        :sentinel-fn #'magnus-codex--setup-tui-sentinel
        :spawn-fn (lambda (inst prompt)
                    (magnus-codex--spawn-tui inst prompt))
        :ready-p-fn #'magnus-codex--delivery-ready-p)
  "Shared native-TUI descriptor for Codex.")

;;; Rollout session discovery

(defun magnus-codex--session-root ()
  "Return the root containing Codex rollout records."
  (expand-file-name
   "sessions" (or (getenv "CODEX_HOME") (expand-file-name ".codex" "~"))))

(defun magnus-codex--session-directories ()
  "Return possible recent local and UTC Codex session directories."
  (let ((root (magnus-codex--session-root))
        (now (current-time)))
    (mapcar (lambda (date) (expand-file-name date root))
            (delete-dups
             (cl-loop for time in (list now (time-subtract now 86400))
                      append (list (format-time-string "%Y/%m/%d" time)
                                   (format-time-string "%Y/%m/%d" time t)))))))

(defun magnus-codex--session-files ()
  "Return current Codex rollout files that may belong to a new launch."
  (apply
   #'append
   (mapcar
    (lambda (directory)
      (when (file-directory-p directory)
        (directory-files directory t "\\`rollout-.*\\.jsonl\\'")))
    (magnus-codex--session-directories))))

(defun magnus-codex--same-directory-p (first second)
  "Return non-nil when FIRST and SECOND name the same directory."
  (when (and (stringp first) (stringp second))
    (condition-case nil
        (equal (file-truename first) (file-truename second))
      (file-error
       (equal (directory-file-name (expand-file-name first))
              (directory-file-name (expand-file-name second)))))))

(defun magnus-codex--rollout-session-id (file)
  "Return the stable top-level session ID from FILE's first metadata record.
Subagent rollouts inherit their parent's `session_id'.  They must not compete
with the parent's own rollout when selecting the trace for an instance."
  (condition-case nil
      (with-temp-buffer
        (insert-file-contents file nil 0 magnus-codex--metadata-scan-limit)
        (goto-char (point-min))
        (let* ((metadata (magnus-provider-tui-read-json-line))
               (payload (and (equal (alist-get 'type metadata) "session_meta")
                             (alist-get 'payload metadata)))
               (source (and payload (alist-get 'source payload))))
          (unless (or (alist-get 'parent_thread_id payload)
                      (equal (alist-get 'thread_source payload) "subagent")
                      (and (listp source) (alist-get 'subagent source)))
            (alist-get 'session_id payload))))
    (error
     ;; A newly created continuation may not have a complete first line yet.
     nil)))

(defun magnus-codex--file-modification-time (file)
  "Return FILE's modification time, or the epoch when FILE vanished."
  (condition-case nil
      (or (file-attribute-modification-time (file-attributes file))
          (seconds-to-time 0))
    (file-error (seconds-to-time 0))))

(defun magnus-codex--scan-trace-rollouts (files session-id after)
  "Scan FILES for the newest SESSION-ID rollout modified at or after AFTER.
Return a cons of the matching file and the latest modification time seen."
  (let (matching matching-time (latest-time after))
    (dolist (file files)
      (let ((modified (magnus-codex--file-modification-time file)))
        (when (or (null latest-time) (time-less-p latest-time modified))
          (setq latest-time modified))
        (when (and (or (null after) (not (time-less-p modified after)))
                   (equal (magnus-codex--rollout-session-id file) session-id)
                   (or (null matching-time)
                       (time-less-p matching-time modified)
                       (and (not (time-less-p modified matching-time))
                            (string> file matching))))
          (setq matching file matching-time modified))))
    (cons matching latest-time)))

(defun magnus-codex--session-id-from-file (file directory prompt)
  "Return FILE's top-level Codex session ID for DIRECTORY and PROMPT.
Only the initial metadata and first user message are examined."
  (condition-case nil
      (with-temp-buffer
        (insert-file-contents file nil 0 magnus-codex--session-scan-limit)
        (goto-char (point-min))
        (let* ((metadata (magnus-provider-tui-read-json-line))
               (payload (and (equal (alist-get 'type metadata) "session_meta")
                             (alist-get 'payload metadata)))
               (id (alist-get 'id payload))
               (session-id (alist-get 'session_id payload))
               user-message)
          (when (and id
                     (equal id session-id)
                     (null (alist-get 'parent_thread_id payload))
                     (magnus-codex--same-directory-p
                      directory (alist-get 'cwd payload)))
            (forward-line 1)
            (while (and (not user-message) (not (eobp)))
              (let* ((record (magnus-provider-tui-read-json-line))
                     (event (and (equal (alist-get 'type record) "event_msg")
                                 (alist-get 'payload record))))
                (when (equal (alist-get 'type event) "user_message")
                  (setq user-message (alist-get 'message event))))
              (forward-line 1))
            (when (equal user-message prompt)
              (puthash (cons (magnus-codex--session-root) id) file
                       magnus-codex--session-file-cache)
              id))))
    (error
     ;; A concurrently written rollout is retried on the next bounded poll.
     nil)))

(defun magnus-codex--find-session-id (instance prompt files-before)
  "Find INSTANCE's new session for PROMPT, excluding FILES-BEFORE."
  (let ((candidates
         (cl-set-difference (magnus-codex--session-files) files-before
                            :test #'string=)))
    (cl-loop for file in candidates
             thereis (magnus-codex--session-id-from-file
                      file (magnus-instance-directory instance) prompt))))

(defun magnus-codex--finish-session-capture (process)
  "Release session-capture state owned by PROCESS."
  (magnus-provider-tui-cancel-timer process 'magnus-codex-capture-timer)
  (process-put process 'magnus-codex-capture-prompt nil)
  (process-put process 'magnus-codex-files-before nil)
  (process-put process 'magnus-codex-capture-deadline nil))

(defun magnus-codex--poll-session (process)
  "Capture the new Codex session ID owned by PROCESS."
  (let ((instance (process-get process 'magnus-codex-instance)))
    (cond
     ((not (magnus-provider-tui-current-process-p process instance))
      (magnus-codex--finish-session-capture process))
     ((when-let ((session-id
                  (magnus-codex--find-session-id
                   instance
                   (process-get process 'magnus-codex-capture-prompt)
                   (process-get process 'magnus-codex-files-before))))
        (magnus-instances-update instance :session-id session-id)
        (message "Magnus: captured Codex session %s for %s"
                 session-id (magnus-instance-name instance))
        (magnus-codex--finish-session-capture process)
        t))
     ((> (float-time) (process-get process 'magnus-codex-capture-deadline))
      (magnus-codex--finish-session-capture process)
      (message
       "Magnus: could not capture the Codex session for %s; the TUI remains usable"
       (magnus-instance-name instance))))))

(defun magnus-codex--watch-for-session (process instance prompt files-before)
  "Watch PROCESS for INSTANCE's session matching PROMPT."
  (process-put process 'magnus-codex-instance instance)
  (process-put process 'magnus-codex-capture-prompt prompt)
  (process-put process 'magnus-codex-files-before files-before)
  (process-put process 'magnus-codex-capture-deadline
               (+ (float-time) magnus-codex-session-capture-timeout))
  (process-put process 'magnus-codex-capture-timer
               (run-at-time 0.5 0.5 #'magnus-codex--poll-session process)))

(defun magnus-codex--instructions (instance)
  "Build Magnus identity and coordination instructions for Codex INSTANCE."
  (concat
   (magnus-onboarding-prompt instance)
   (when magnus-codex-extra-developer-instructions
     (concat "\n\nCodex-specific developer instructions:\n"
             magnus-codex-extra-developer-instructions))))

(defun magnus-codex--onboarding-prompt (instance initial-message marker)
  "Return first-turn onboarding for INSTANCE, INITIAL-MESSAGE, and MARKER."
  (magnus-provider-tui-onboarding-prompt
   instance initial-message marker "Codex"
   magnus-codex-extra-developer-instructions))

;;; Interactive lifecycle

(defun magnus-codex-start (instance &optional initial-message)
  "Start or resume Codex INSTANCE with optional INITIAL-MESSAGE."
  (magnus-provider-tui-start
   magnus-codex--tui-spec instance initial-message
   (lambda (inst msg)
     (let* ((marker (magnus-provider-tui-launch-marker inst))
            (prompt (magnus-codex--onboarding-prompt inst msg marker))
            (files-before (magnus-codex--session-files)))
       (magnus-codex--spawn-tui inst prompt marker files-before)))))

(defun magnus-codex-send (instance text &optional accepted scope)
  "Queue TEXT for serialized delivery through INSTANCE's native TUI."
  (magnus-provider-tui-send magnus-codex--tui-spec instance text accepted scope))

(defun magnus-codex-try-send (instance text &optional accepted)
  "Try to submit ephemeral TEXT to INSTANCE without pre-queuing it."
  (magnus-provider-tui-try-send magnus-codex--tui-spec instance text accepted))

(defun magnus-codex-interrupt (instance)
  "Interrupt Codex INSTANCE through its native TUI."
  (magnus-provider-tui-interrupt magnus-codex--tui-spec instance))

(defun magnus-codex-stop (instance &optional force)
  "Stop Codex INSTANCE's native TUI."
  (magnus-provider-tui-stop
   instance force
   (lambda (process)
     (when (and (not (magnus-instance-session-id instance))
                (process-get process 'magnus-codex-capture-prompt))
       (magnus-codex--poll-session process)))))

(defun magnus-codex-running-p (instance)
  "Return non-nil when Codex INSTANCE has a live native TUI."
  (magnus-provider-tui-running-p instance))

(defun magnus-codex-switch-to (instance)
  "Switch to Codex INSTANCE, resuming its TUI when necessary."
  (magnus-provider-tui-switch-to instance #'magnus-codex-start))

;;; Trace support

(defun magnus-codex-trace-file (instance)
  "Return the newest rollout JSONL file for Codex INSTANCE, or nil."
  (when-let ((session-id (magnus-instance-session-id instance)))
    (let* ((root (magnus-codex--session-root))
           (cache-key (cons root session-id))
           (state (gethash cache-key magnus-codex--trace-file-cache))
           (cached (plist-get state :file))
           (scan-time (plist-get state :scan-time)))
      (unless (and cached (file-exists-p cached))
        (setq cached nil scan-time nil)
        (remhash cache-key magnus-codex--trace-file-cache))
      (when (file-directory-p root)
        (let* ((files
                (condition-case nil
                    (if cached
                        (magnus-codex--session-files)
                      (directory-files-recursively
                       root "rollout-.*\\.jsonl\\'"))
                  (file-error nil)))
               (root-pattern
                (concat "-" (regexp-quote session-id) "\\.jsonl\\'"))
               (filename-root
                (and (not cached)
                     (cl-find-if
                      (lambda (file) (string-match-p root-pattern file))
                      files)))
               (fallback (or cached filename-root))
               (threshold
                (or scan-time
                    (and fallback
                         (magnus-codex--file-modification-time fallback))))
               (scan (magnus-codex--scan-trace-rollouts
                      files session-id threshold))
               (matching (car scan))
               (selected (or matching fallback))
               (latest-time (cdr scan)))
          (if selected
              (progn
                (puthash cache-key
                         (list :file selected :scan-time latest-time)
                         magnus-codex--trace-file-cache)
                selected)
            (remhash cache-key magnus-codex--trace-file-cache)
            nil))))))

(defun magnus-codex--canonical-trace-entry (role timestamp text)
  "Build a shared trace entry for ROLE, TIMESTAMP, and TEXT."
  (if (eq role 'user)
      `((type . "user")
        (timestamp . ,timestamp)
        (message . ((content . ,text))))
    `((type . "assistant")
      (timestamp . ,timestamp)
      (message . ((content . [((type . "text") (text . ,text))]))))))

(defun magnus-codex-trace-entry (_instance entry)
  "Normalize one visible Codex rollout ENTRY for the shared trace viewer."
  (when (equal (alist-get 'type entry) "event_msg")
    (let* ((payload (alist-get 'payload entry))
           (event-type (alist-get 'type payload))
           (text (alist-get 'message payload))
           (timestamp (alist-get 'timestamp entry)))
      (when (and (stringp text) (not (string-empty-p text)))
        (pcase event-type
          ("user_message"
           (magnus-codex--canonical-trace-entry 'user timestamp text))
          ("agent_message"
           (magnus-codex--canonical-trace-entry
            'assistant timestamp text)))))))

;;; Headless reviews

(defun magnus-codex--headless-environment ()
  "Return an isolated environment for a nested Codex headless process."
  (magnus-environment-without
   process-environment
   '("CLAUDECODE" "CODEX_THREAD_ID" "CODEX_CI")
   '("ANTHROPIC_" "CLAUDE_CODE_" "CODEX_SANDBOX")))

(defun magnus-codex--make-headless-review-decoder ()
  "Return a stateful decoder for one Codex review process."
  (let ((last-message nil))
    (lambda (event request)
      (let* ((type (alist-get 'type event))
             (item (alist-get 'item event))
             (item-type (and (listp item) (alist-get 'type item)))
             (text (and (equal item-type "agent_message")
                        (alist-get 'text item))))
        (when (and (equal type "item.completed")
                   (equal item-type "agent_message")
                   (stringp text))
          (setq last-message text))
        (magnus-codex-headless-decode-event
         event request
         (and (equal type "turn.completed") last-message))))))

(defun magnus-codex-headless-review-spec (request)
  "Return a Codex headless launch specification for REQUEST."
  (let* ((session-id (plist-get request :session-id))
         (base (plist-get request :base))
         (schema-file (plist-get request :schema-file))
         (directory (plist-get request :directory))
         (prompt (plist-get request :prompt))
         (model (magnus-headless-option-string (plist-get request :model)))
         (effort (magnus-headless-option-string (plist-get request :effort)))
         (name (magnus-headless-option-string (plist-get request :name))))
    (unless (and (stringp schema-file) (file-readable-p schema-file))
      (user-error "Codex headless reviews require a JSON schema file"))
    (if session-id
        (unless (and (stringp session-id) (not (string-empty-p session-id)))
          (user-error "Codex review session ID is invalid"))
      (unless (and (stringp base) (not (string-empty-p base)))
        (user-error "A fresh Codex review requires an exact base revision")))
    (list
     :command
     (append
      (magnus-codex--command-prefix)
      (list "exec"
            "--json"
            "--color" "never"
            "--sandbox" "read-only"
            "--cd" (expand-file-name directory)
            "--output-schema" schema-file)
      (when model (list "--model" model))
      (when effort
        (list "--config"
              (format "model_reasoning_effort=%S" effort)))
      (if session-id
          (list "resume" session-id prompt)
        (list prompt)))
     :environment (magnus-codex--headless-environment)
     :decoder (magnus-codex--make-headless-review-decoder)
     :success-requires '(terminal structured-result)
     :session-id session-id
     :name (and name (format "magnus-codex-review-%s" name)))))

(defun magnus-codex-headless-spec (request)
  "Return a Codex headless launch specification for REQUEST's purpose."
  (pcase (plist-get request :purpose)
    ('review (magnus-codex-headless-review-spec request))
    ('agent (user-error "Codex does not support headless agent work"))
    (purpose (user-error "Codex does not support headless purpose `%s'"
                         purpose))))

(defun magnus-codex-headless-decode-event (event request &optional final-message)
  "Normalize one Codex exec JSONL EVENT for REQUEST."
  (let* ((type (alist-get 'type event))
         (item (alist-get 'item event))
         (item-type (and (listp item) (alist-get 'type item)))
         (text (and (equal item-type "agent_message")
                    (alist-get 'text item)))
         (canonical (list :type (or type "unknown")
                          :provider 'codex
                          :raw event)))
    (when (stringp text)
      (setq canonical (plist-put canonical :text text)))
    (when (equal type "thread.started")
      (setq canonical
            (plist-put canonical :session-id
                       (or (alist-get 'thread_id event)
                           (alist-get 'threadId event)))))
    (when (and (equal type "turn.completed")
               (plist-get request :schema-file))
      (if (not (stringp final-message))
          (setq canonical
                (plist-put canonical :decode-error
                           "Codex completed without a structured final message"))
        (condition-case err
            (setq canonical
                  (plist-put canonical :structured-result
                             (magnus-headless-parse-structured-result
                              final-message)))
          (error
           (setq canonical
                 (plist-put canonical :decode-error
                            (format "Codex result is not schema JSON: %s"
                                    (error-message-string err))))))))
    (when (member type '("turn.completed" "turn.failed" "turn.cancelled"))
      (setq canonical (plist-put canonical :terminal t)))
    (when (member type '("error" "turn.failed" "turn.cancelled"))
      (let* ((detail (alist-get 'error event))
             (message (or (alist-get 'message event)
                          (and (listp detail) (alist-get 'message detail))
                          (and (stringp detail) detail)
                          (format "Codex emitted %s" type))))
        (setq canonical
              (plist-put canonical :error
                         (list :type type :message message :detail detail)))))
    canonical))

(magnus-provider-register
 'codex
 '((start . magnus-codex-start)
   (resume . magnus-codex-start)
   (send . magnus-codex-send)
   (try-send . magnus-codex-try-send)
   (interrupt . magnus-codex-interrupt)
   (stop . magnus-codex-stop)
   (running-p . magnus-codex-running-p)
   (switch-to . magnus-codex-switch-to)
   (trace-file . magnus-codex-trace-file)
   (trace-entry . magnus-codex-trace-entry)
   (headless-spec . magnus-codex-headless-spec)))

(provide 'magnus-provider-codex)
;;; magnus-provider-codex.el ends here
