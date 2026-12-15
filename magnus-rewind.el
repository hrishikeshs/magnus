;;; magnus-rewind.el --- Non-destructive conversation rewind for Magnus -*- lexical-binding: t -*-

;; Copyright (C) 2026 Hrishikesh S
;; Author: Hrishikesh S <hrish2006@gmail.com>
;; Version: 0.1.0
;; URL: https://github.com/hrishikeshs/magnus
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Rewind a Magnus-managed interactive agent back to its last known-good turn
;; when a conversation becomes wedged (for example by a sticky provider
;; classifier or API error) and continue with an optional reworded prompt while
;; preserving the agent's durable identity, memory, directory, and Bridge route.
;;
;; Three provider tiers are supported cleanly:
;;
;; 1. Codex (`codex-fork'): uses Codex's own `codex app-server --stdio'
;;    `thread/fork' RPC with `lastTurnId' so Codex atomically forks a fresh
;;    thread ID truncated through turn K while updating both its rollout and
;;    SQLite stores, leaving the original thread untouched.
;; 2. Claude Code (`claude-fork'): atomically clones the local project JSONL
;;    byte prefix through turn K's `:end-offset' with mode #o600, rewrites
;;    per-line `sessionId' to a fresh UUID v4, aligns trailing `last-prompt'
;;    (`leafUuid'), and leaves the original JSONL intact.
;; 3. Universal fallback (`clean-slate', used for Antigravity or when a Tier-1
;;    fork is unavailable): writes a #o600 sanitized excerpt strictly <= turn K
;;    into `.claude/agents/<name>/rewind-context.md' and starts a fresh session
;;    in-place under the same Magnus identity without exposing raw poisoned
;;    traces.
;;
;; Tier-1 rewinds always resume transparently (no prompt on CLI argv) and
;; deliver any edited prompt through Magnus's normal terminal FIFO so external
;; transports (such as Bridge) do not swallow the replacement turn as backlog.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'magnus-environment)
(require 'magnus-instances)
(require 'magnus-onboarding)
(require 'magnus-process)
(require 'magnus-provider)
(require 'magnus-terminal)
(require 'magnus-trace)

(declare-function magnus-claude--fresh-session-id "magnus-provider-claude")
(declare-function magnus-status--get-instance-at-point "magnus-status")
(declare-function magnus-status-refresh "magnus-status")
(declare-function magnus-trace-scan-turns "magnus-trace" (instance &optional file))
(declare-function magnus-trace-last-healthy-turn "magnus-trace" (turns))
(declare-function magnus-trace-sticky-error-p "magnus-trace" (turns))
(declare-function magnus-trace-write-sanitized-excerpt "magnus-trace"
                  (instance target-file &key max-turn-index max-bytes))

(defvar magnus-buffer-name)
(defvar magnus-codex-executable)

;;; Customization

(defcustom magnus-rewind-codex-rpc-timeout 15.0
  "Seconds to wait for `codex app-server --stdio' RPC replies during rewind."
  :type 'number
  :group 'magnus)

(defcustom magnus-rewind-claude-ready-delay 3.0
  "Seconds after Claude transparent resume before submitting a reworded prompt."
  :type 'number
  :group 'magnus)

(defcustom magnus-rewind-excerpt-max-bytes 24576
  "Maximum byte size for sanitized clean-slate rewind context excerpts."
  :type 'integer
  :group 'magnus)

(defcustom magnus-rewind-prompt-preview-chars 72
  "Maximum prompt characters shown per turn in the rewind turn picker."
  :type 'integer
  :group 'magnus)

(defvar magnus-rewind--codex-fork-function #'magnus-rewind--codex-app-server-fork
  "Function `(SESSION-ID TURN-ID DIRECTORY)' used to fork a Codex thread.
Override in tests to stub `codex app-server --stdio'.")

(defvar magnus-rewind--claude-uuid-function nil
  "Optional zero-argument UUID generator override for Claude rewind tests.")

;;; Validation & turn helpers

(defun magnus-rewind--validate-instance (instance)
  "Validate interactive INSTANCE for rewind and return it."
  (unless (magnus-instance-p instance)
    (signal 'wrong-type-argument (list 'magnus-instance-p instance)))
  (unless (eq (magnus-instances-get (magnus-instance-id instance)) instance)
    (user-error "Agent %s changed; refresh Magnus and retry"
                (magnus-instance-name instance)))
  (unless (magnus-instance-interactive-p instance)
    (user-error "Headless task `%s' cannot be rewound"
                (magnus-instance-name instance)))
  (pcase (magnus-instance-status instance)
    ('purged
     (user-error "Agent `%s' is archived; resurrect it with R before rewinding"
                 (magnus-instance-name instance)))
    ((or 'finished 'errored)
     (user-error "Completed headless task `%s' cannot be rewound"
                 (magnus-instance-name instance)))
    ('suspended
     (user-error "Agent `%s' is suspended; resume it before rewinding"
                 (magnus-instance-name instance))))
  instance)

(defun magnus-rewind--scan-turns (instance)
  "Scan conversation turns for INSTANCE via `magnus-trace-scan-turns'."
  (unless (fboundp 'magnus-trace-scan-turns)
    (user-error "Turn scanning (`magnus-trace-scan-turns') is unavailable"))
  (magnus-trace-scan-turns instance))

(defun magnus-rewind--find-turn (turns turn-index)
  "Return the turn plist in TURNS whose `:index' equals TURN-INDEX, or nil."
  (cl-find turn-index turns :key (lambda (turn) (plist-get turn :index))))

(defun magnus-rewind--default-target-turn (turns)
  "Return the default healthy target turn plist from TURNS, or nil."
  (if (fboundp 'magnus-trace-last-healthy-turn)
      (magnus-trace-last-healthy-turn turns)
    (cl-find 'ok (reverse turns) :key (lambda (turn) (plist-get turn :status)))))

(defun magnus-rewind--next-turn-prompt (turns turn-index)
  "Return the user prompt text of the turn immediately after TURN-INDEX, or nil."
  (when-let* ((next (and (integerp turn-index)
                         (magnus-rewind--find-turn turns (1+ turn-index)))))
    (let ((text (plist-get next :user-text)))
      (and (stringp text) (not (string-empty-p (string-trim text))) text))))

(defun magnus-rewind--fresh-claude-uuid ()
  "Return a fresh UUID v4 string for a cloned Claude Code session."
  (if (functionp magnus-rewind--claude-uuid-function)
      (funcall magnus-rewind--claude-uuid-function)
    (require 'magnus-provider-claude)
    (magnus-claude--fresh-session-id)))

(defun magnus-rewind--single-line-preview (text max-chars)
  "Collapse TEXT to one trimmed line bounded to MAX-CHARS."
  (let* ((flat (string-trim
                (replace-regexp-in-string "[\r\n\t ]+" " " (or text ""))))
         (limit (max 16 (or max-chars 72))))
    (cond
     ((string-empty-p flat) "(empty prompt)")
     ((<= (length flat) limit) flat)
     (t (concat (substring flat 0 (1- limit)) "…")))))

;;; Tier-1A: Codex native app-server thread/fork

(defun magnus-rewind--codex-command-prefix ()
  "Return the configured Codex argv prefix."
  (require 'magnus-provider-codex)
  (magnus-environment-command-prefix
   (if (boundp 'magnus-codex-executable) magnus-codex-executable "codex")
   "Codex"))

(defun magnus-rewind--codex-rpc-wait (process state target-id deadline)
  "Wait for JSON-RPC response TARGET-ID from PROCESS using STATE until DEADLINE."
  (let (result)
    (while (and (null result)
                (< (float-time) deadline))
      (let ((pending (plist-get state :responses)))
        (if-let* ((found (assoc target-id pending)))
            (setq result (cdr found))
          (unless (process-live-p process)
            (error "Codex app-server exited before responding to request %s: %s"
                   target-id
                   (string-trim (or (plist-get state :stderr) ""))))
          (accept-process-output process 0.05))))
    (unless result
      (error "Timed out waiting for Codex app-server response %s" target-id))
    result))

(defun magnus-rewind--codex-rpc-send (process payload)
  "Write JSON-encoded PAYLOAD followed by a newline to PROCESS."
  (let ((line (concat (json-serialize payload) "\n")))
    (process-send-string process (encode-coding-string line 'utf-8))))

(defun magnus-rewind--codex-parse-response-line (line state)
  "Parse one stdout LINE from `codex app-server' and record matching replies in STATE."
  (let ((trimmed (string-trim line)))
    (unless (string-empty-p trimmed)
      (condition-case nil
          (let ((msg (json-parse-string
                      trimmed :object-type 'alist :array-type 'list
                      :null-object nil :false-object :false)))
            (when-let* ((id (alist-get 'id msg)))
              (plist-put state :responses
                         (cons (cons id msg) (plist-get state :responses)))))
        (error
         (plist-put state :stderr
                    (concat (or (plist-get state :stderr) "") "\n" trimmed)))))))

(defun magnus-rewind--codex-app-server-fork (session-id turn-id directory)
  "Fork Codex SESSION-ID through inclusive TURN-ID via `codex app-server --stdio'.
DIRECTORY is used as `default-directory' for the subprocess.  Return the new
forked thread ID string."
  (unless (and (stringp session-id) (not (string-empty-p session-id)))
    (error "Codex rewind requires a non-empty session ID"))
  (unless (and (stringp turn-id) (not (string-empty-p turn-id)))
    (error "Codex rewind requires a non-empty target turn ID"))
  (let* ((default-directory (file-name-as-directory (expand-file-name directory)))
         (command (append (magnus-rewind--codex-command-prefix)
                          (list "app-server" "--stdio")))
         (state (list :partial "" :responses nil :stderr ""))
         (stderr-buf (generate-new-buffer " *magnus-rewind-codex-stderr*"))
         process
         (deadline (+ (float-time) magnus-rewind-codex-rpc-timeout)))
    (unwind-protect
        (progn
          (setq process
                (make-process
                 :name "magnus-rewind-codex-rpc"
                 :buffer nil
                 :stderr stderr-buf
                 :command command
                 :connection-type 'pipe
                 :coding 'utf-8-unix
                 :noquery t
                 :filter
                 (lambda (_proc chunk)
                   (let* ((combined (concat (plist-get state :partial) chunk))
                          (parts (split-string combined "\n"))
                          (tail (car (last parts)))
                          (lines (butlast parts)))
                     (plist-put state :partial tail)
                     (dolist (line lines)
                       (magnus-rewind--codex-parse-response-line line state))))))
          (magnus-rewind--codex-rpc-send
           process
           `((jsonrpc . "2.0")
             (id . 1)
             (method . "initialize")
             (params . ((clientInfo . ((name . "magnus-rewind")
                                       (version . "0.1.0")))
                        (capabilities . ((experimentalApi . t)))))))
          (let ((init-resp (magnus-rewind--codex-rpc-wait process state 1 deadline)))
            (when-let* ((err (alist-get 'error init-resp)))
              (error "Codex app-server initialize failed: %s"
                     (or (alist-get 'message err) err))))
          (magnus-rewind--codex-rpc-send
           process
           `((jsonrpc . "2.0")
             (id . 2)
             (method . "thread/fork")
             (params . ((threadId . ,session-id)
                        (lastTurnId . ,turn-id)
                        (ephemeral . :false)
                        (excludeTurns . t)))))
          (let* ((fork-resp (magnus-rewind--codex-rpc-wait process state 2 deadline))
                 (err (alist-get 'error fork-resp)))
            (when err
              (error "Codex thread/fork failed: %s"
                     (or (alist-get 'message err) err)))
            (let* ((result (alist-get 'result fork-resp))
                   (thread (alist-get 'thread result))
                   (new-id (alist-get 'id thread)))
              (unless (and (stringp new-id)
                           (not (string-empty-p new-id))
                           (not (string= new-id session-id)))
                (error "Codex thread/fork returned invalid thread ID: %S" new-id))
              new-id)))
      (when (buffer-live-p stderr-buf)
        (with-current-buffer stderr-buf
          (plist-put state :stderr (buffer-string))))
      (when (processp process)
        (ignore-errors (set-process-query-on-exit-flag process nil))
        (when (process-live-p process)
          (ignore-errors (delete-process process))))
      (when (buffer-live-p stderr-buf)
        (ignore-errors (kill-buffer stderr-buf))))))

(defun magnus-rewind--fork-codex (instance target-turn)
  "Prepare a Tier-1 Codex fork for INSTANCE through TARGET-TURN."
  (let* ((old-id (magnus-instance-session-id instance))
         (turn-id (plist-get target-turn :turn-id))
         (turn-index (plist-get target-turn :index)))
    (unless (and (stringp old-id) (not (string-empty-p old-id)))
      (error "Codex agent `%s' has no captured session ID"
             (magnus-instance-name instance)))
    (unless (and (stringp turn-id) (not (string-empty-p turn-id)))
      (error "Target turn #%s has no Codex turn ID" turn-index))
    (let ((new-id (funcall magnus-rewind--codex-fork-function
                           old-id turn-id (magnus-instance-directory instance))))
      (list :mode 'codex-fork
            :session-id new-id
            :old-session-id old-id
            :turn-index turn-index
            :turn-id turn-id))))

;;; Tier-1B: Claude local JSONL atomic clone & truncate

(defun magnus-rewind--rewrite-claude-jsonl-prefix
    (raw-prefix new-session-id target-turn)
  "Rewrite RAW-PREFIX JSONL lines for NEW-SESSION-ID through TARGET-TURN.
Preserves JSON null/false types faithfully, updates `sessionId' on every object
that carries it, drops stale `last-prompt' records, and appends one aligned
`last-prompt' record pointing `leafUuid' at TARGET-TURN's `:turn-id'."
  (let ((output-lines nil)
        (leaf-uuid (plist-get target-turn :turn-id))
        (user-text (plist-get target-turn :user-text)))
    (dolist (line (split-string raw-prefix "\n" t))
      (let ((trimmed (string-trim line)))
        (unless (string-empty-p trimmed)
          (let ((obj (json-parse-string
                      trimmed :object-type 'hash-table :array-type 'array
                      :null-object :null :false-object :false)))
            (unless (hash-table-p obj)
              (error "Unexpected non-object JSONL record while cloning Claude session"))
            (unless (equal (gethash "type" obj) "last-prompt")
              (when (gethash "sessionId" obj)
                (puthash "sessionId" new-session-id obj))
              (push (json-serialize obj) output-lines))))))
    (unless output-lines
      (error "Claude session prefix contained no valid JSONL records"))
    (when (and (stringp leaf-uuid) (not (string-empty-p leaf-uuid)))
      (let ((lp (make-hash-table :test #'equal)))
        (puthash "type" "last-prompt" lp)
        (puthash "sessionId" new-session-id lp)
        (puthash "leafUuid" leaf-uuid lp)
        (when (and (stringp user-text) (not (string-empty-p user-text)))
          (puthash "lastPrompt" user-text lp))
        (push (json-serialize lp) output-lines)))
    (concat (mapconcat #'identity (nreverse output-lines) "\n") "\n")))

(defun magnus-rewind--write-private-file-atomic (dest content)
  "Atomically write UTF-8 CONTENT to DEST with mode #o600 without overwriting."
  (let* ((dir (file-name-directory dest))
         (tmp (expand-file-name
               (format ".magnus-rewind-%d-%d.tmp" (emacs-pid) (random 1000000))
               dir))
         (written nil))
    (unless (file-directory-p dir)
      (make-directory dir t))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (with-temp-file tmp
              (insert content)))
          (set-file-modes tmp #o600)
          (rename-file tmp dest nil)
          (setq written t)
          dest)
      (unless written
        (ignore-errors (delete-file tmp))))))

(defun magnus-rewind--fork-claude (instance target-turn)
  "Prepare a Tier-1 Claude JSONL clone for INSTANCE through TARGET-TURN."
  (let* ((old-id (magnus-instance-session-id instance))
         (directory (magnus-instance-directory instance))
         (end-offset (plist-get target-turn :end-offset))
         (turn-index (plist-get target-turn :index))
         (turn-id (plist-get target-turn :turn-id))
         (source-file (and old-id
                           (magnus-process--session-jsonl-path directory old-id))))
    (unless (and source-file (file-regular-p source-file)
                 (not (file-symlink-p source-file))
                 (file-readable-p source-file))
      (error "Claude session JSONL not found for `%s'"
             (magnus-instance-name instance)))
    (let ((file-size (file-attribute-size (file-attributes source-file))))
      (unless (and (integerp end-offset) (> end-offset 0)
                   (integerp file-size) (<= end-offset file-size))
        (error "Invalid Claude turn boundary offset %S (size %S)"
               end-offset file-size)))
    (let* ((new-id (magnus-rewind--fresh-claude-uuid))
           (dest-file (magnus-process--session-candidate-path directory new-id))
           (raw-prefix
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally source-file nil 0 end-offset)
              (decode-coding-string (buffer-string) 'utf-8)))
           (rewritten (magnus-rewind--rewrite-claude-jsonl-prefix
                       raw-prefix new-id target-turn)))
      (magnus-rewind--write-private-file-atomic dest-file rewritten)
      (list :mode 'claude-fork
            :session-id new-id
            :old-session-id old-id
            :source-file source-file
            :dest-file dest-file
            :turn-index turn-index
            :turn-id turn-id))))

;;; Tier-2: Universal sanitized clean-slate respawn

(defun magnus-rewind--agent-home (instance)
  "Return the absolute home directory `.claude/agents/<name>/' for INSTANCE."
  (file-name-directory (magnus-onboarding-memory-path instance)))

(defun magnus-rewind--excerpt-path (instance)
  "Return the sanitized rewind context excerpt path for INSTANCE."
  (expand-file-name "rewind-context.md" (magnus-rewind--agent-home instance)))

(defun magnus-rewind--clean-slate-prompt (instance excerpt-path turn-index prompt)
  "Build continuation instructions for INSTANCE's clean-slate respawn.
EXCERPT-PATH is the optional sanitized context file through TURN-INDEX.
PROMPT is the user's optional edited follow-up prompt."
  (let* ((name (magnus-instance-name instance))
         (rel-excerpt (and excerpt-path
                           (format ".claude/agents/%s/%s"
                                   name (file-name-nondirectory excerpt-path)))))
    (concat
     (format "Your previous provider session was rewound cleanly%s to recover from a bad conversation state."
             (if (integerp turn-index) (format " to turn #%d" turn-index) ""))
     (if rel-excerpt
         (format " Read %s alongside your memory.md for sanitized context through that turn (failed or later turns were intentionally excluded)."
                 rel-excerpt)
       " Read your memory.md to restore prior context (the previous raw trace was intentionally excluded).")
     (if (and (stringp prompt) (not (string-empty-p (string-trim prompt))))
         (format "\n\nContinue with this request:\n%s" (string-trim prompt))
       "\n\nConfirm that you have re-oriented and wait for the user's next instruction."))))

(defun magnus-rewind--prepare-clean-slate (instance target-turn)
  "Write a #o600 sanitized excerpt <= TARGET-TURN for INSTANCE and return a plan."
  (let* ((home (magnus-rewind--agent-home instance))
         (excerpt-file (magnus-rewind--excerpt-path instance))
         (turn-index (and target-turn (plist-get target-turn :index)))
         (turn-id (and target-turn (plist-get target-turn :turn-id)))
         (written-excerpt nil))
    (unless (file-directory-p home)
      (make-directory home t)
      (set-file-modes home #o700))
    (when (and turn-index (fboundp 'magnus-trace-write-sanitized-excerpt))
      (setq written-excerpt
            (magnus-trace-write-sanitized-excerpt
             instance excerpt-file
             :max-turn-index turn-index
             :max-bytes magnus-rewind-excerpt-max-bytes)))
    (list :mode 'clean-slate
          :session-id nil
          :old-session-id (magnus-instance-session-id instance)
          :excerpt-path written-excerpt
          :turn-index turn-index
          :turn-id turn-id)))

;;; Lifecycle swap, transparent resume, and prompt delivery

(defun magnus-rewind--stop-instance (instance)
  "Synchronously stop INSTANCE's live terminal if running."
  (if (magnus-provider-external-p instance)
      (when (magnus-provider-call instance 'running-p)
        (magnus-provider-call instance 'stop t))
    (when (or (magnus-process-running-p instance)
              (magnus-instance-buffer instance))
      (magnus-process--stop-local-for-chdir instance))))

(defun magnus-rewind--deliver-prompt (instance prompt)
  "Deliver edited PROMPT to transparently resumed INSTANCE.
External native-TUI providers queue through their `send' ready-gated FIFO.
Claude Code schedules delivery after `magnus-rewind-claude-ready-delay' while
verifying exact process ownership."
  (when (and (stringp prompt) (not (string-empty-p (string-trim prompt))))
    (let ((clean (string-trim prompt)))
      (if (magnus-provider-external-p instance)
          (progn
            (magnus-provider-call instance 'send clean)
            t)
        (let* ((buffer (magnus-instance-buffer instance))
               (owner-process (and (buffer-live-p buffer)
                                   (get-buffer-process buffer))))
          (when (and owner-process (process-live-p owner-process))
            (if (<= magnus-rewind-claude-ready-delay 0)
                (magnus-terminal-submit instance clean nil :scope 'rewind)
              (run-with-timer
               magnus-rewind-claude-ready-delay nil
               (lambda ()
                 (let ((cur-buf (magnus-instance-buffer instance)))
                   (when (and (eq cur-buf buffer)
                              (buffer-live-p cur-buf)
                              (eq (get-buffer-process cur-buf) owner-process)
                              (process-live-p owner-process))
                     (magnus-terminal-submit
                      instance clean nil :scope 'rewind))))))
            t))))))

(defun magnus-rewind--prepare-plan (instance target-turn strategy fallback)
  "Build a non-destructive rewind plan for INSTANCE at TARGET-TURN.
STRATEGY may be `auto', `native', or `clean-slate'.  When FALLBACK is non-nil
and a native Tier-1 fork cannot run, fall back to `clean-slate'."
  (let ((provider (or (magnus-instance-provider instance) 'claude))
        (effective (or strategy 'auto)))
    (cond
     ((eq effective 'clean-slate)
      (magnus-rewind--prepare-clean-slate instance target-turn))
     ((eq provider 'codex)
      (condition-case err
          (magnus-rewind--fork-codex instance target-turn)
        (error
         (if (and fallback (not (eq effective 'native)))
             (append (magnus-rewind--prepare-clean-slate instance target-turn)
                     (list :fallback-reason (error-message-string err)))
           (signal (car err) (cdr err))))))
     ((eq provider 'claude)
      (condition-case err
          (magnus-rewind--fork-claude instance target-turn)
        (error
         (if (and fallback (not (eq effective 'native)))
             (append (magnus-rewind--prepare-clean-slate instance target-turn)
                     (list :fallback-reason (error-message-string err)))
           (signal (car err) (cdr err))))))
     (t
      (when (eq effective 'native)
        (user-error "Provider `%s' does not support native session fork; use clean-slate rewind"
                    provider))
      (magnus-rewind--prepare-clean-slate instance target-turn)))))

;;;###autoload
(cl-defun magnus-rewind-instance
    (instance &key turn-index prompt (strategy 'auto) (fallback t))
  "Rewind interactive INSTANCE in-place to TURN-INDEX and optionally send PROMPT.
TURN-INDEX defaults to the last healthy turn returned by
`magnus-trace-last-healthy-turn'.  STRATEGY may be `auto' (default), `native',
or `clean-slate'.  When FALLBACK is non-nil (default), `auto' falls back to
sanitized `clean-slate' respawn if native fork is unavailable.

Preserves INSTANCE's durable ID, name, directory, memory, and Bridge route.
Return a result plist describing the executed rewind."
  (magnus-rewind--validate-instance instance)
  (let* ((turns (unless (and (eq strategy 'clean-slate) (null turn-index))
                  (magnus-rewind--scan-turns instance)))
         (target-turn
          (cond
           ((integerp turn-index)
            (or (magnus-rewind--find-turn turns turn-index)
                (user-error "Turn #%d not found in %s's trace"
                            turn-index (magnus-instance-name instance))))
           ((eq strategy 'clean-slate)
            (when (fboundp 'magnus-trace-scan-turns)
              (magnus-rewind--default-target-turn
               (ignore-errors (magnus-rewind--scan-turns instance)))))
           (t
            (or (magnus-rewind--default-target-turn turns)
                (if fallback
                    nil
                  (user-error "No healthy completed turn found for `%s'"
                              (magnus-instance-name instance))))))))
    (when (and target-turn (not (eq (plist-get target-turn :status) 'ok)))
      (user-error "Refusing to rewind onto non-healthy turn #%s (status: %s)"
                  (plist-get target-turn :index)
                  (plist-get target-turn :status)))
    (let* ((effective-strategy (if (null target-turn) 'clean-slate strategy))
           (old-session-id (magnus-instance-session-id instance))
           (old-prev-session-id (magnus-instance-previous-session-id instance))
           ;; Prepare BEFORE touching the running terminal so preparation errors
           ;; leave the live agent completely untouched.
           (plan (magnus-rewind--prepare-plan
                  instance target-turn effective-strategy fallback))
           (mode (plist-get plan :mode))
           (new-session-id (plist-get plan :session-id))
           (dest-file (plist-get plan :dest-file))
           (excerpt-path (plist-get plan :excerpt-path))
           (external (magnus-provider-external-p instance))
           (committed nil)
           (prompt-delivered nil))
      (magnus-rewind--stop-instance instance)
      (unwind-protect
          (progn
            ;; Always clear :previous-session-id so onboarding never re-ingests
            ;; a raw poisoned trace path.
            (magnus-instances-update
             instance
             :session-id new-session-id
             :previous-session-id nil
             :status 'stopped
             :buffer nil)
            (if (eq mode 'clean-slate)
                (let ((cont (magnus-rewind--clean-slate-prompt
                             instance excerpt-path
                             (plist-get plan :turn-index) prompt)))
                  (if external
                      (magnus-provider-call instance 'start cont)
                    (magnus-process--spawn instance cont))
                  (setq prompt-delivered t))
              ;; Tier-1 native fork: resume transparently (NO CLI prompt argv)
              ;; and submit edited PROMPT via Magnus's normal FIFO delivery.
              (if external
                  (magnus-provider-call instance 'start)
                (magnus-process--spawn-with-session instance new-session-id))
              (setq prompt-delivered
                    (magnus-rewind--deliver-prompt instance prompt)))
            (setq committed t))
        (unless committed
          (when (and dest-file (file-exists-p dest-file))
            (ignore-errors (delete-file dest-file)))
          (condition-case err
              (magnus-instances-update
               instance
               :session-id old-session-id
               :previous-session-id old-prev-session-id
               :status 'stopped
               :buffer nil)
            (error
             (setf (magnus-instance-session-id instance) old-session-id
                   (magnus-instance-previous-session-id instance) old-prev-session-id
                   (magnus-instance-status instance) 'stopped
                   (magnus-instance-buffer instance) nil)
             (message "Magnus: rewind rollback hook failed for %s: %s"
                      (magnus-instance-name instance)
                      (error-message-string err))))))
      (when (and (boundp 'magnus-buffer-name)
                 (get-buffer magnus-buffer-name)
                 (fboundp 'magnus-status-refresh))
        (ignore-errors (magnus-status-refresh)))
      (list :mode mode
            :instance instance
            :old-session-id old-session-id
            :new-session-id (magnus-instance-session-id instance)
            :turn-index (plist-get plan :turn-index)
            :turn-id (plist-get plan :turn-id)
            :excerpt-path excerpt-path
            :fallback-reason (plist-get plan :fallback-reason)
            :prompt-delivered prompt-delivered))))

;;; Interactive turn picker & editable prompt buffer

(defvar-local magnus-rewind--prompt-state nil
  "Buffer-local plist for an active `magnus-rewind-prompt-mode' buffer.")

(defvar magnus-rewind-prompt-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'magnus-rewind-prompt-confirm)
    (define-key map (kbd "C-c C-k") #'magnus-rewind-prompt-cancel)
    map)
  "Keymap for `magnus-rewind-prompt-mode'.")

(define-derived-mode magnus-rewind-prompt-mode text-mode "Magnus-Rewind"
  "Major mode for editing the replacement prompt before rewinding an agent.
\\{magnus-rewind-prompt-mode-map}"
  :group 'magnus)

(defun magnus-rewind-prompt-confirm ()
  "Execute the pending rewind with the edited prompt in the current buffer."
  (interactive)
  (unless magnus-rewind--prompt-state
    (user-error "No active rewind session in this buffer"))
  (let* ((state magnus-rewind--prompt-state)
         (instance (plist-get state :instance))
         (turn-index (plist-get state :turn-index))
         (strategy (plist-get state :strategy))
         (prompt (string-trim (buffer-string)))
         (prompt-buf (current-buffer))
         (result (magnus-rewind-instance
                  instance
                  :turn-index turn-index
                  :prompt (unless (string-empty-p prompt) prompt)
                  :strategy strategy)))
    (when (buffer-live-p prompt-buf)
      (kill-buffer prompt-buf))
    (when-let* ((buf (magnus-instance-buffer instance)))
      (when (buffer-live-p buf)
        (pop-to-buffer buf)))
    (message "Magnus: rewound %s (%s) to turn #%s%s"
             (magnus-instance-name instance)
             (plist-get result :mode)
             (or (plist-get result :turn-index) "clean-slate")
             (if (plist-get result :prompt-delivered)
                 " and queued edited prompt"
               ""))))

(defun magnus-rewind-prompt-cancel ()
  "Cancel the pending rewind and close the prompt buffer."
  (interactive)
  (kill-buffer (current-buffer))
  (message "Magnus: rewind cancelled"))

(defun magnus-rewind--open-prompt-buffer
    (instance turn-index initial-prompt &optional strategy)
  "Open an editable prompt buffer to rewind INSTANCE to TURN-INDEX.
INITIAL-PROMPT pre-fills the buffer (typically the failed next turn's prompt)."
  (let* ((name (magnus-instance-name instance))
         (buf (get-buffer-create (format "*magnus-rewind:%s*" name))))
    (with-current-buffer buf
      (magnus-rewind-prompt-mode)
      (erase-buffer)
      (when (and (stringp initial-prompt) (not (string-empty-p initial-prompt)))
        (insert initial-prompt))
      (setq magnus-rewind--prompt-state
            (list :instance instance
                  :turn-index turn-index
                  :strategy (or strategy 'auto)))
      (setq header-line-format
            (format
             "Rewind %s to turn #%s · C-c C-c rewind & send · C-c C-k cancel (empty = rewind only)"
             name (or turn-index "clean-slate"))))
    (pop-to-buffer buf)
    buf))

(defun magnus-rewind--read-instance ()
  "Return the interactive agent selected for rewind."
  (or (and (fboundp 'magnus-status--get-instance-at-point)
           (ignore-errors (magnus-status--get-instance-at-point)))
      (let* ((instances (cl-remove-if-not
                         (lambda (inst)
                           (and (magnus-instance-interactive-p inst)
                                (memq (magnus-instance-status inst)
                                      '(running stopped))))
                         (magnus-instances-list)))
             (name (completing-read
                    "Rewind agent: "
                    (mapcar #'magnus-instance-name instances) nil t)))
        (or (cl-find name instances
                     :key #'magnus-instance-name :test #'string=)
            (user-error "No Magnus agent selected")))))

(defun magnus-rewind--format-turn-choice (turn)
  "Format TURN plist for interactive selection in `completing-read'."
  (let* ((idx (plist-get turn :index))
         (status (plist-get turn :status))
         (code (plist-get turn :error-code))
         (tag (pcase status
                ('ok "[OK]")
                ('failed (if code (format "[FAILED: %s]" code) "[FAILED]"))
                (_ "[IN-PROGRESS]")))
         (preview (magnus-rewind--single-line-preview
                   (plist-get turn :user-text)
                   magnus-rewind-prompt-preview-chars)))
    (format "#%d %s %s" idx tag preview)))

(defun magnus-rewind--pick-turn (instance turns)
  "Prompt the user to pick a healthy turn from TURNS for INSTANCE."
  (let* ((default-turn (magnus-rewind--default-target-turn turns))
         (choices (mapcar (lambda (turn)
                            (cons (magnus-rewind--format-turn-choice turn) turn))
                          (reverse turns)))
         (default-label (and default-turn
                             (car (cl-find default-turn choices :key #'cdr))))
         (picked-label (completing-read
                        (format "Rewind %s through healthy turn: "
                                (magnus-instance-name instance))
                        choices nil t nil nil default-label))
         (picked (cdr (assoc picked-label choices))))
    (unless picked
      (user-error "No turn selected"))
    (unless (eq (plist-get picked :status) 'ok)
      (user-error "Turn #%d is not healthy (%s); choose an [OK] turn"
                  (plist-get picked :index)
                  (plist-get picked :status)))
    picked))

;;;###autoload
(defun magnus-rewind (&optional instance)
  "Interactively rewind INSTANCE to a prior healthy turn and reword the prompt.
Prompts for a healthy turn (defaulting to the last completed healthy turn) and
opens an editable prompt buffer pre-filled with the following turn's prompt so
you can reword and submit with `C-c C-c', or clear it to rewind without sending."
  (interactive)
  (let* ((target (magnus-rewind--validate-instance
                  (or instance (magnus-rewind--read-instance))))
         (turns (magnus-rewind--scan-turns target)))
    (if (null turns)
        (if (yes-or-no-p
             (format "No turns found in %s's trace; respawn clean-slate in-place? "
                     (magnus-instance-name target)))
            (magnus-rewind--open-prompt-buffer target nil nil 'clean-slate)
          (user-error "Rewind cancelled"))
      (let* ((healthy (magnus-rewind--pick-turn target turns))
             (idx (plist-get healthy :index))
             (prefill (magnus-rewind--next-turn-prompt turns idx)))
        (magnus-rewind--open-prompt-buffer target idx prefill 'auto)))))

(provide 'magnus-rewind)
;;; magnus-rewind.el ends here
