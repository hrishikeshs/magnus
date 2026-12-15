;;; magnus-migrate.el --- Memory-first agent migration for Magnus -*- lexical-binding: t -*-

;; Copyright (C) 2026 Hrishikesh S
;; Author: Hrishikesh S <hrish2006@gmail.com>
;; Version: 0.1.0
;; URL: https://github.com/hrishikeshs/magnus
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Continue one Magnus agent's work under a fresh identity on another provider.
;; Migration copies the predecessor's first-person `memory.md' into the
;; successor's managed home as `predecessor-memory.md', writes a concrete
;; `handoff.md' (including an optional local trace path when available), starts
;; the successor through its ordinary `start' path, and retires the predecessor
;; into Magnus's forgotten-agent graveyard only after the successor starts.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'magnus)
(require 'magnus-forget)
(require 'magnus-instances)
(require 'magnus-onboarding)
(require 'magnus-process)
(require 'magnus-provider)
(require 'magnus-review)
(require 'magnus-trace)

(declare-function magnus--generate-random-name "magnus" (existing-names))
(declare-function magnus-status--get-instance-at-point "magnus-status")
(declare-function magnus-status-refresh "magnus-status")
(declare-function magnus-trace-scan-turns "magnus-trace" (instance &optional file))
(declare-function magnus-trace-last-healthy-turn "magnus-trace" (turns))
(declare-function magnus-trace-sticky-error-p "magnus-trace" (turns))
(declare-function magnus-trace-write-sanitized-excerpt "magnus-trace"
                  (instance target-file &key max-turn-index max-bytes))

(defcustom magnus-migrate-default-provider nil
  "Optional preferred destination provider for `magnus-migrate'.
When non-nil and available, Magnus preselects it unless it matches the source
agent's provider.  When nil, Magnus prefers Antigravity (`agy'), then Codex,
then any other available interactive provider."
  :type '(choice (const :tag "Automatic" nil)
                 (const :tag "Antigravity" agy)
                 (const :tag "Codex" codex)
                 (const :tag "Claude Code" claude)
                 (symbol :tag "Other provider symbol"))
  :group 'magnus)

(defcustom magnus-migrate-stop-timeout 5
  "Seconds migration waits for a live predecessor terminal to exit."
  :type 'number
  :group 'magnus)

(defconst magnus-migrate--interactive-operations
  '(start running-p send stop resume switch-to)
  "Ordinary lifecycle operations required from a destination provider.")

(defun magnus-migrate--interactive-provider-p (provider)
  "Return non-nil when PROVIDER supports ordinary interactive agents."
  (and (symbolp provider)
       (or (eq provider 'claude)
           (cl-every
            (lambda (op)
              (magnus-provider-symbol-operation-p provider op))
            magnus-migrate--interactive-operations))))

(defun magnus-migrate-destination-providers ()
  "Return loaded ordinary interactive providers in deterministic order."
  (require 'magnus-provider-codex nil t)
  (require 'magnus-provider-agy nil t)
  (delete-dups
   (cl-remove-if-not
    #'magnus-migrate--interactive-provider-p
    (cons 'claude (magnus-provider-registered-providers)))))

(defun magnus-migrate--provider-label (provider)
  "Return a human-readable label for PROVIDER."
  (pcase provider
    ('claude "Claude Code")
    ('codex "Codex")
    ('agy "Antigravity")
    (_ (capitalize
        (replace-regexp-in-string "[-_]" " " (symbol-name provider))))))

(defun magnus-migrate--default-provider (source)
  "Choose a sensible default destination provider for SOURCE."
  (let* ((source-provider (or (magnus-instance-provider source) 'claude))
         (providers (magnus-migrate-destination-providers))
         (others (remq source-provider providers)))
    (cond
     ((and magnus-migrate-default-provider
           (not (eq magnus-migrate-default-provider source-provider))
           (memq magnus-migrate-default-provider providers))
      magnus-migrate-default-provider)
     ((memq 'agy others) 'agy)
     ((memq 'codex others) 'codex)
     (others (car others))
     (t source-provider))))

(defun magnus-migrate--source-memory (source)
  "Return SOURCE's readable, non-empty `memory.md' path, or signal."
  (let ((file (magnus-onboarding-memory-path source)))
    (unless (and (file-name-absolute-p file)
                 (not (file-remote-p file))
                 (file-regular-p file)
                 (not (file-symlink-p file))
                 (file-readable-p file))
      (user-error
       "Agent %s has no durable memory; ask it to update memory.md first"
       (magnus-instance-name source)))
    (with-temp-buffer
      (insert-file-contents file)
      (when (string-empty-p (string-trim (buffer-string)))
        (user-error
         "Agent %s has an empty memory; ask it to update memory.md first"
         (magnus-instance-name source))))
    file))

(defun magnus-migrate--validate-source (source)
  "Validate SOURCE before migrating and return it."
  (unless (magnus-instance-p source)
    (signal 'wrong-type-argument (list 'magnus-instance-p source)))
  (unless (eq (magnus-instances-get (magnus-instance-id source)) source)
    (user-error "Agent %s changed; refresh Magnus and retry"
                (magnus-instance-name source)))
  (unless (magnus-instance-interactive-p source)
    (user-error "Headless task %s cannot be migrated"
                (magnus-instance-name source)))
  (unless (memq (magnus-instance-status source) '(running stopped purged))
    (user-error "Agent %s must be running, stopped, or archived"
                (magnus-instance-name source)))
  (when (magnus-review-open-for-author
         (magnus-instance-directory source) (magnus-instance-id source))
    (user-error "Agent %s owns an open review; archive it first"
                (magnus-instance-name source)))
  (magnus-migrate--source-memory source)
  source)

(defun magnus-migrate--safe-trace (source)
  "Return SOURCE's local trace path when safely readable, or nil."
  (condition-case err
      (when-let ((file (magnus-trace-resolve-file source)))
        (when (and (stringp file)
                   (file-name-absolute-p file)
                   (not (file-remote-p file))
                   (file-regular-p file)
                   (not (file-symlink-p file))
                   (file-readable-p file))
          file))
    (error
     (message "Magnus: optional trace unavailable for %s: %s"
              (magnus-instance-name source) (error-message-string err))
     nil)))

(defun magnus-migrate--stop-source (source)
  "Archive SOURCE and wait briefly for its terminal process to exit."
  (let* ((buffer (magnus-instance-buffer source))
         (process (and (buffer-live-p buffer) (get-buffer-process buffer))))
    (unless (eq (magnus-instance-status source) 'purged)
      (magnus-process-archive source t))
    (when (and process (process-live-p process))
      (let ((deadline (+ (float-time) magnus-migrate-stop-timeout)))
        (while (and (< (float-time) deadline) (process-live-p process))
          (accept-process-output process 0.05))
        (when (process-live-p process)
          (ignore-errors (set-process-query-on-exit-flag process nil))
          (ignore-errors (delete-process process)))))))

(defun magnus-migrate--fresh-name (directory)
  "Generate a fresh successor name unused in DIRECTORY."
  (let* ((agents-dir (expand-file-name ".claude/agents" directory))
         (dormant (when (file-directory-p agents-dir)
                    (directory-files agents-dir nil "\\`[^.]" t)))
         (existing (delete-dups
                    (append (mapcar #'magnus-instance-name
                                    (magnus-instances-list))
                            dormant)))
         (name (magnus--generate-random-name existing)))
    (unless (and (magnus-instances-valid-name-p name)
                 (not (member name existing)))
      (user-error "Magnus could not generate a fresh successor name"))
    name))

(defun magnus-migrate--handoff-text (source memory-path trace-path)
  "Build concise first-turn continuity text for SOURCE."
  (let ((name (magnus-instance-name source))
        (provider (magnus-migrate--provider-label
                   (or (magnus-instance-provider source) 'claude))))
    (concat
     (format
      (concat "Hey, heads up: you're continuing the work that %s was doing "
              "on this project. %s was a %s agent, and their first-person "
              "memories are preserved at %S. Read them to understand what "
              "they were working on, decisions they made, and anything left "
              "unfinished.")
      name name provider memory-path)
     (when trace-path
       (format
        (concat "\n\nIf you want extra conversational texture, you can skim "
                "or search the raw session trace at %S (optional; the memory "
                "file is the primary handoff).")
        trace-path))
     "\n\nYou're a new agent, so use your own judgment about how to continue.")))

(defun magnus-migrate--sanitize-trace-for-handoff (source trace-path home)
  "Return a safe trace path for SOURCE's handoff in successor HOME.
When TRACE-PATH exhibits a sticky provider error or failed tail turns, write a
#o600 sanitized excerpt strictly through the last healthy turn into HOME and
return that path (or nil if no healthy turn exists).  Clean traces pass through."
  (if (not (and trace-path
                (fboundp 'magnus-trace-scan-turns)
                (fboundp 'magnus-trace-sticky-error-p)))
      trace-path
    (condition-case err
        (let* ((turns (magnus-trace-scan-turns source trace-path))
               (sticky (magnus-trace-sticky-error-p turns))
               (last-turn (car (last turns)))
               (failed-tail (and last-turn
                                 (eq (plist-get last-turn :status) 'failed))))
          (if (not (or sticky failed-tail))
              trace-path
            (let* ((healthy (and (fboundp 'magnus-trace-last-healthy-turn)
                                 (magnus-trace-last-healthy-turn turns)))
                   (max-idx (and healthy (plist-get healthy :index))))
              (when (and (integerp max-idx)
                         (fboundp 'magnus-trace-write-sanitized-excerpt))
                (magnus-trace-write-sanitized-excerpt
                 source
                 (expand-file-name "predecessor-trace-excerpt.md" home)
                 :max-turn-index max-idx)))))
      (error
       (message "Magnus: omitting trace for %s after scan error: %s"
                (magnus-instance-name source) (error-message-string err))
       nil))))

(defun magnus-migrate--stage-handoff (source child-name source-memory trace-path)
  "Create CHILD-NAME's home with `predecessor-memory.md' and `handoff.md'.
Return (HOME . HANDOFF-TEXT)."
  (let* ((directory (magnus-instance-directory source))
         (home (expand-file-name
                (format ".claude/agents/%s" child-name) directory))
         (memory-dest (expand-file-name "predecessor-memory.md" home))
         (handoff-file (expand-file-name "handoff.md" home)))
    (when (or (file-exists-p home) (file-symlink-p home))
      (user-error "Successor home already exists: %s" home))
    (make-directory home t)
    (set-file-modes home #o700)
    (condition-case err
        (let* ((safe-trace (magnus-migrate--sanitize-trace-for-handoff
                            source trace-path home))
               (handoff-text (magnus-migrate--handoff-text
                              source memory-dest safe-trace)))
          (copy-file source-memory memory-dest nil nil nil t)
          (set-file-modes memory-dest #o600)
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region handoff-text nil handoff-file nil 'silent))
          (set-file-modes handoff-file #o600)
          (cons home handoff-text))
      ((error quit)
       (ignore-errors (delete-directory home t))
       (signal (car err) (cdr err))))))

(defun magnus-migrate--read-source ()
  "Return the interactive agent selected for migration."
  (or (and (fboundp 'magnus-status--get-instance-at-point)
           (ignore-errors (magnus-status--get-instance-at-point)))
      (let* ((instances (cl-remove-if-not #'magnus-instance-interactive-p
                                          (magnus-instances-list)))
             (name (completing-read
                    "Migrate agent: "
                    (mapcar #'magnus-instance-name instances) nil t)))
        (or (cl-find name instances
                     :key #'magnus-instance-name :test #'string=)
            (user-error "No Magnus agent selected")))))

;;;###autoload
(cl-defun magnus-migrate (source &key provider)
  "Migrate SOURCE's work to a fresh agent on PROVIDER using `memory.md'.
PROVIDER defaults via `magnus-migrate--default-provider'.  SOURCE is archived
before reading its final memory and optional trace, then permanently forgotten
into `~/.magnus/forgotten-agents/' only after the successor starts cleanly."
  (interactive (list (magnus-migrate--read-source)))
  (setq source (magnus-migrate--validate-source source)
        provider (or provider (magnus-migrate--default-provider source)))
  (unless (memq provider (magnus-migrate-destination-providers))
    (user-error "Provider `%s' does not support interactive migration"
                provider))
  (when (and (called-interactively-p 'interactive)
             (not (yes-or-no-p
                   (format
                    (concat "Continue %s's work with a fresh %s agent? "
                            "%s will be permanently retired. ")
                    (magnus-instance-name source)
                    (magnus-migrate--provider-label provider)
                    (magnus-instance-name source)))))
    (user-error "Migration cancelled"))
  (let* ((directory (magnus-instance-directory source))
         (source-name (magnus-instance-name source))
         (child-name (magnus-migrate--fresh-name directory))
         staged child)
    (magnus-migrate--stop-source source)
    ;; Re-read memory and trace after shutdown so final updates are included.
    (let ((memory (magnus-migrate--source-memory source))
          (trace (magnus-migrate--safe-trace source)))
      (setq staged (magnus-migrate--stage-handoff
                    source child-name memory trace)))
    (condition-case err
        (setq child (magnus-process-create
                     directory child-name provider (cdr staged)))
      ((error quit)
       (ignore-errors (delete-directory (car staged) t))
       (signal (car err) (cdr err))))
    (magnus-instances-update child :predecessor-id (magnus-instance-id source))
    ;; Successor is live; now retire the archived predecessor.
    (condition-case err
        (magnus-forget-archived-instances (list source))
      (error
       (message
        "Magnus: %s started, but retiring %s failed (%s); use K to forget it"
        child-name source-name (error-message-string err))))
    (when (fboundp 'magnus-status-refresh)
      (ignore-errors (magnus-status-refresh)))
    (message "Magnus: %s (%s) is continuing %s's work"
             child-name (magnus-migrate--provider-label provider) source-name)
    child))

(provide 'magnus-migrate)
;;; magnus-migrate.el ends here
