;;; magnus-provider-claude.el --- Claude headless provider for Magnus -*- lexical-binding: t -*-

;; Copyright (C) 2026 Hrishikesh S
;; Author: Hrishikesh S <hrish2006@gmail.com>
;; Version: 0.1.0
;; URL: https://github.com/hrishikeshs/magnus
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Additive Claude provider capabilities that do not replace Magnus's
;; established Claude vterm implementation.  This adapter builds both strict,
;; schema-constrained reviews and explicitly requested fire-and-forget agents,
;; then normalizes their stream-json events for `magnus-headless'.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'magnus-environment)
(require 'magnus-provider)

(declare-function magnus-process--session-jsonl-path
                  "magnus-process" (directory session-id))
(declare-function magnus-process--spawn-with-session
                  "magnus-process" (instance session-id &rest keys))

(defvar magnus-claude-executable "claude"
  "Claude Code executable or command prefix.")

(defconst magnus-claude-review-tools "Read,Glob,Grep"
  "Claude tools visible to a non-interactive reviewer.")

(defconst magnus-claude-review-allowed-tools
  (mapconcat
   #'identity
   '("Read" "Glob" "Grep")
   ",")
  "Read/search operations preapproved for a Claude reviewer.")

(defconst magnus-claude-migration-birth-tools "Read"
  "Sole Claude tool visible during a private migration birth turn.")

(defvar magnus-claude--uuid-counter 0
  "Local entropy for fresh Claude review session IDs.")

(defun magnus-claude--fresh-session-id ()
  "Return a locally generated UUID v4 string for a fresh review session."
  (let ((hex
         (secure-hash
          'sha256
          (format "%s:%s:%s:%s:%s"
                  (float-time) (emacs-pid) (user-uid)
                  (cl-incf magnus-claude--uuid-counter) (random)))))
    (format "%s-%s-4%s-a%s-%s"
            (substring hex 0 8)
            (substring hex 8 12)
            (substring hex 13 16)
            (substring hex 17 20)
            (substring hex 20 32))))

(defun magnus-claude--option-string (value)
  "Return optional CLI VALUE as a string."
  (cond
   ((null value) nil)
   ((symbolp value) (symbol-name value))
   ((stringp value) value)
   (t (format "%s" value))))

(defun magnus-claude--headless-environment ()
  "Return an environment suitable for a nested Claude headless process."
  (magnus-environment-without
   process-environment
   '("CLAUDECODE")
   ;; A Claude child needs Claude authentication, but should not inherit
   ;; credentials or runner identity from a parent Codex process.
   '("OPENAI_" "CODEX_")))

(defun magnus-claude-headless-review-spec (request)
  "Return a Claude headless launch specification for REQUEST."
  (let* ((resumed-session (plist-get request :session-id))
         (session-id (or resumed-session
                         (magnus-claude--fresh-session-id)))
         (schema (plist-get request :schema-json))
         (model (magnus-claude--option-string (plist-get request :model)))
         (effort (magnus-claude--option-string (plist-get request :effort)))
         (evidence-directory (plist-get request :evidence-directory))
         (name (magnus-claude--option-string (plist-get request :name)))
         (prompt (plist-get request :prompt)))
    (unless (and (stringp schema) (not (string-empty-p schema)))
      (user-error "Claude headless reviews require a JSON schema"))
    (when (and resumed-session
               (not (and (stringp resumed-session)
                         (not (string-empty-p resumed-session)))))
      (user-error "Claude review session ID is invalid"))
    (list
     :command
     (append
      (magnus-environment-command-prefix magnus-claude-executable "Claude")
      (list "--safe-mode"
            "--print"
            "--verbose"
            "--output-format" "stream-json"
            "--permission-mode" "dontAsk"
            "--tools" magnus-claude-review-tools
            "--allowedTools" magnus-claude-review-allowed-tools
            "--json-schema" schema)
      (when model (list "--model" model))
      (when effort (list "--effort" effort))
      (when name (list "--name" name))
      (when evidence-directory
        (list "--add-dir" (expand-file-name evidence-directory)))
      (if resumed-session
          (list "--resume" resumed-session)
        (list "--session-id" session-id))
      (list prompt))
     :environment
     (magnus-claude--headless-environment)
     :decoder #'magnus-claude-headless-decode-event
     :success-requires '(terminal structured-result)
     ;; A fresh UUID is only a candidate until Claude emits it in stream-json.
     ;; Persisting it before that point makes an early CLI/auth failure poison
     ;; every retry with --resume of a session that never existed.
     :session-id resumed-session
     :candidate-session-id (unless resumed-session session-id)
     :name (and name (format "magnus-claude-review-%s" name)))))

(defun magnus-claude-headless-migration-birth-spec (request)
  "Return a restricted fresh-session birth specification for REQUEST.
The one headless turn may read the private lineage view and emit schema JSON,
but it cannot run commands, write files, use network tools, load custom MCP
servers, or inherit user/project customizations.  Session persistence remains
enabled so the exact confirmed session can later be promoted into a TUI."
  (let* ((session-id (magnus-claude--fresh-session-id))
         (schema (plist-get request :schema-json))
         (model (magnus-claude--option-string (plist-get request :model)))
         (effort (magnus-claude--option-string (plist-get request :effort)))
         (evidence-directory (plist-get request :evidence-directory))
         (name (magnus-claude--option-string (plist-get request :name)))
         (prompt (plist-get request :prompt)))
    (when (plist-get request :session-id)
      (user-error "A Claude migration birth cannot resume a session"))
    (unless (and (stringp schema) (not (string-empty-p schema)))
      (user-error "Claude migration birth requires a JSON schema"))
    (unless (and (stringp evidence-directory)
                 (file-directory-p evidence-directory))
      (user-error "Claude migration birth requires a readable lineage directory"))
    (list
     :command
     (append
      (magnus-environment-command-prefix magnus-claude-executable "Claude")
      (list "--safe-mode"
            "--restricted"
            "--print"
            "--verbose"
            "--output-format" "stream-json"
            "--permission-mode" "dontAsk"
            "--tools" magnus-claude-migration-birth-tools
            "--allowedTools" magnus-claude-migration-birth-tools
            "--strict-mcp-config"
            "--system-prompt-snapshot" "off"
            "--json-schema" schema)
      (when model (list "--model" model))
      (when effort (list "--effort" effort))
      (when name (list "--name" name))
      ;; Claude's restricted file tools are confined to its working roots.
      ;; This grants read access to the private lineage without widening the
      ;; available tool set beyond Read.
      (list "--add-dir" (expand-file-name evidence-directory)
            "--session-id" session-id
            prompt))
     :environment (magnus-claude--headless-environment)
     :decoder #'magnus-claude-headless-decode-event
     :success-requires '(terminal structured-result session)
     ;; The launch UUID is diagnostic until Claude repeats it in stream-json.
     :candidate-session-id session-id
     :name (and name (format "magnus-claude-migration-birth-%s" name)))))

(defun magnus-claude-headless-agent-spec (request)
  "Return a Claude fire-and-forget agent specification for REQUEST."
  (let ((allowed-tools (plist-get request :allowed-tools))
        (model (magnus-claude--option-string (plist-get request :model)))
        (name (magnus-claude--option-string (plist-get request :name)))
        (prompt (plist-get request :prompt)))
    (unless (and (plist-member request :allowed-tools)
                 (stringp allowed-tools))
      (user-error "Claude headless agents require configured allowed tools"))
    (list
     :command
     (append
      (magnus-environment-command-prefix magnus-claude-executable "Claude")
      (list "--print" prompt
            "--verbose"
            "--output-format" "stream-json")
      (when model (list "--model" model))
      ;; An explicitly empty tool set is the narrow capability needed by
      ;; background summarizers.  Omitting the field remains an error, so a
      ;; caller can never gain the CLI's default tools by accident.
      (if (string-empty-p allowed-tools)
          (list "--tools" "")
        (list "--allowedTools" allowed-tools)))
     :environment (magnus-claude--headless-environment)
     :decoder #'magnus-claude-headless-decode-event
     :success-requires '(terminal)
     :name (and name (format "magnus-claude-agent-%s" name)))))

(defun magnus-claude-headless-spec (request)
  "Return a Claude headless launch specification for REQUEST's purpose."
  (pcase (plist-get request :purpose)
    ('review (magnus-claude-headless-review-spec request))
    ('agent (magnus-claude-headless-agent-spec request))
    (purpose (user-error "Claude does not support headless purpose `%s'"
                         purpose))))

(defun magnus-claude--parse-structured-result (text)
  "Parse Claude structured result TEXT into alists and lists."
  (json-parse-string text
                     :object-type 'alist
                     :array-type 'list
                     :null-object nil
                     :false-object nil))

(defun magnus-claude--assistant-text (event)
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

(defun magnus-claude-headless-decode-event (event request)
  "Normalize one Claude stream-json EVENT for REQUEST."
  (let* ((type (alist-get 'type event))
         (subtype (alist-get 'subtype event))
         (session-entry (assq 'session_id event))
         (structured-entry (assq 'structured_output event))
         (result-text (alist-get 'result event))
         (assistant-text (and (equal type "assistant")
                              (magnus-claude--assistant-text event)))
         (cost-usd (alist-get 'cost_usd event))
         (canonical (list :type (or type "unknown")
                          :provider 'claude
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
    ;; Current Claude builds expose schema output as `structured_output'.  The
    ;; fallback keeps older compatible builds useful while treating malformed
    ;; schema output as an explicit decode failure.
    (when (and (equal type "result")
               (plist-get request :schema-json)
               (not structured-entry)
               (stringp result-text))
      (condition-case err
          (setq canonical
                (plist-put canonical :structured-result
                           (magnus-claude--parse-structured-result result-text)))
        (error
         (setq canonical
               (plist-put canonical :decode-error
                          (format "Claude result is not schema JSON: %s"
                                  (error-message-string err)))))))
    (when (equal type "result")
      (setq canonical (plist-put canonical :terminal t))
      (when (or (alist-get 'is_error event)
                (and subtype (not (equal subtype "success"))))
        (setq canonical
              (plist-put
               canonical :error
               (list :subtype subtype
                     :message (or result-text
                                  (format "Claude result ended as %s"
                                          (or subtype "an error"))))))))
    canonical))

;;; Portable conversation history

(defun magnus-claude--safe-session-id-p (session-id)
  "Return non-nil when SESSION-ID is one safe transcript filename component."
  (and (stringp session-id)
       (<= 1 (string-bytes session-id) 256)
       (not (member session-id '("." "..")))
       (string-match-p "\\`[A-Za-z0-9_.-]+\\'" session-id)))

(defun magnus-claude-history-files (instance)
  "Return INSTANCE's exact captured Claude transcript as a singleton list.
The durable session ID and project directory are both required.  Never fall
back to the newest project transcript: that could attach one agent's memories
to another concurrent identity."
  (let ((session-id (magnus-instance-session-id instance)))
    (unless (and (stringp session-id) (not (string-empty-p session-id)))
      (user-error "Claude instance `%s' has no captured session history"
                  (magnus-instance-name instance)))
    (unless (magnus-claude--safe-session-id-p session-id)
      (user-error "Claude instance `%s' has an unsafe session ID: %S"
                  (magnus-instance-name instance) session-id))
    (let ((file (magnus-process--session-jsonl-path
                 (magnus-instance-directory instance) session-id)))
      (unless (and file (file-readable-p file))
        (user-error "Claude history for `%s' is unavailable"
                    (magnus-instance-name instance)))
      (list (expand-file-name file)))))

(defun magnus-claude--history-content-text (content)
  "Return portable visible text from Claude message CONTENT, or nil.
String content is already user-visible.  Array content contributes only text
blocks.  Refuse visible attachments instead of silently losing them; native
thinking, tool use, and tool results remain provider protocol rather than
portable dialogue."
  (cond
   ((stringp content)
    (unless (string-empty-p content) content))
   ((or (vectorp content) (listp content))
    (let (texts)
      (seq-doseq (block content)
        (when (listp block)
          (let ((type (alist-get 'type block)))
            (when (member type '("image" "document" "file"))
              (user-error
               "Claude conversation contains an unsupported %s attachment"
               type))
            (when (and (equal type "text")
                       (stringp (alist-get 'text block))
                       (not (string-empty-p (alist-get 'text block))))
              (push (alist-get 'text block) texts)))))
      (when texts
        (mapconcat #'identity (nreverse texts) "\n\n"))))))

(defun magnus-claude-history-entry (_instance entry)
  "Normalize one top-level visible Claude history ENTRY.
Return nil for sidechains, metadata, thinking, tools, summaries, progress, and
other provider-internal records."
  (let* ((type (alist-get 'type entry))
         (message (alist-get 'message entry))
         (role (and (listp message) (alist-get 'role message)))
         (canonical-role
          (cond
           ((and (equal type "user")
                 (or (null role) (equal role "user")))
            'user)
           ((and (equal type "assistant")
                 (or (null role) (equal role "assistant")))
            'assistant)))
         (text (and canonical-role
                    (not (eq (alist-get 'isSidechain entry) t))
                    (not (eq (alist-get 'isMeta entry) t))
                    (magnus-claude--history-content-text
                     (alist-get 'content message)))))
    (when text
      (list :role canonical-role
            :text text
            :timestamp (let ((timestamp (alist-get 'timestamp entry)))
                         (and (stringp timestamp) timestamp))))))

(defun magnus-claude--structured-receipt-use (entry receipt)
  "Return StructuredOutput tool-use ID when ENTRY contains exact RECEIPT."
  (let* ((message (and (equal (alist-get 'type entry) "assistant")
                       (not (eq (alist-get 'isSidechain entry) t))
                       (not (eq (alist-get 'isMeta entry) t))
                       (alist-get 'message entry)))
         (content (and (listp message) (alist-get 'content message))))
    (when (and (equal (alist-get 'role message) "assistant")
               (or (vectorp content) (listp content)))
      (seq-some
       (lambda (block)
         (let ((input (and (listp block) (alist-get 'input block))))
           (when (and (equal (alist-get 'type block) "tool_use")
                      (equal (alist-get 'name block) "StructuredOutput")
                      (listp input)
                      (= (length input) 1)
                      (equal (alist-get 'receipt input) receipt))
             (alist-get 'id block))))
       content))))

(defun magnus-claude--tool-result-p (entry tool-use-id)
  "Return non-nil when ENTRY durably acknowledges TOOL-USE-ID."
  (let* ((message (and (equal (alist-get 'type entry) "user")
                       (not (eq (alist-get 'isSidechain entry) t))
                       (not (eq (alist-get 'isMeta entry) t))
                       (alist-get 'message entry)))
         (content (and (listp message) (alist-get 'content message))))
    (and tool-use-id
         (equal (alist-get 'role message) "user")
         (or (vectorp content) (listp content))
         (seq-some
          (lambda (block)
            (and (listp block)
                 (equal (alist-get 'type block) "tool_result")
                 (equal (alist-get 'tool_use_id block) tool-use-id)
                 (not (eq (alist-get 'is_error block) t))))
          content))))

(defun magnus-claude-birth-evidence-p (instance prompt receipt)
  "Return non-nil when INSTANCE records exact PROMPT and schema RECEIPT turn.
Claude persists JSON-schema output as a `StructuredOutput' tool use followed by
its tool result, rather than necessarily duplicating it as visible prose.  Only
newline-terminated records count as durable evidence."
  (let ((file (car (magnus-claude-history-files instance)))
        first-user-seen turn-open invalid structured-use receipt-seen)
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8-unix))
        (insert-file-contents file))
      (goto-char (point-min))
      (while (and (not (eobp)) (not invalid) (not receipt-seen))
        (let ((line-end (line-end-position)))
          (if (= line-end (point-max))
              (goto-char (point-max))
            (let* ((line (buffer-substring-no-properties (point) line-end))
                   (entry
                    (condition-case err
                        (json-parse-string line :object-type 'alist
                                           :array-type 'list
                                           :null-object nil :false-object nil)
                      (error
                       (user-error "Malformed Claude birth history %s: %s"
                                   file (error-message-string err)))))
                   (visible (magnus-claude-history-entry instance entry)))
              (when (eq (plist-get visible :role) 'user)
                (if first-user-seen
                    (setq invalid t turn-open nil)
                  (setq first-user-seen t
                        turn-open (equal (plist-get visible :text) prompt)
                        invalid (not turn-open))))
              (when turn-open
                (when-let ((tool-use
                            (magnus-claude--structured-receipt-use
                             entry receipt)))
                  (setq structured-use tool-use))
                (when (magnus-claude--tool-result-p entry structured-use)
                  (setq receipt-seen t)))
              (forward-line 1))))))
    (and turn-open receipt-seen)))

(defun magnus-claude-migration-stage-resume
    (instance session-id model effort)
  "Privately resume Claude INSTANCE at exact migration SESSION-ID.
MODEL and EFFORT are explicit one-shot launch overrides."
  (unless (magnus-provider-canonical-uuid-p session-id)
    (user-error "A staged Claude resume requires an exact session UUID"))
  (magnus-process--spawn-with-session
   instance session-id :model model :effort effort :staged t))

(magnus-provider-register
 'claude
 '((migration-version . magnus-provider-migration-version-1)
   (migration-export . magnus-provider-jsonl-migration-export)
   (migration-birth-spec . magnus-claude-headless-migration-birth-spec)
   (migration-birth-evidence-p . magnus-claude-birth-evidence-p)
   (migration-session-id-p . magnus-provider-canonical-uuid-p)
   (migration-stage-resume . magnus-claude-migration-stage-resume)
   (headless-spec . magnus-claude-headless-spec)
   (history-files . magnus-claude-history-files)
   (history-entry . magnus-claude-history-entry)))

(provide 'magnus-provider-claude)
;;; magnus-provider-claude.el ends here
