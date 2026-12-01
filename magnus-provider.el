;;; magnus-provider.el --- Agent provider dispatch for Magnus -*- lexical-binding: t -*-

;; Copyright (C) 2026 Hrishikesh S
;; Author: Hrishikesh S <hrish2006@gmail.com>
;; Version: 0.1.0
;; URL: https://github.com/hrishikeshs/magnus
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Small, additive dispatch layer for agent providers.  Interactive Claude Code
;; intentionally remains outside this registry: its established vterm
;; implementation in `magnus-process.el' is still the default path.  Provider
;; symbols may additionally expose non-instance capabilities such as headless
;; reviews without changing that legacy dispatch.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'magnus-instances)

(defvar magnus-provider--registry (make-hash-table :test #'eq)
  "Provider symbol to operation alist registry.")

(defconst magnus-provider-migration-contract-version 1
  "Migration adapter contract version understood by this Magnus release.")

(defconst magnus-provider--migration-source-operations
  '(migration-export)
  "Provider operations required by migration sources.")

(defconst magnus-provider--migration-destination-operations
  '(migration-birth-spec migration-birth-evidence-p
    migration-session-id-p migration-stage-resume)
  "Provider operations required by migration destinations.")

(defun magnus-provider-register (provider operations)
  "Register PROVIDER with operation alist OPERATIONS.
Each entry has the form (OPERATION . FUNCTION)."
  (puthash provider operations magnus-provider--registry))

(defun magnus-provider-registered-providers ()
  "Return loaded provider symbols in deterministic order.
Third-party adapters become discoverable after their provider library calls
`magnus-provider-register'.  Magnus deliberately does not scan `load-path' for
arbitrary adapter files."
  (let (providers)
    (maphash (lambda (provider _operations)
               (when (symbolp provider)
                 (push provider providers)))
             magnus-provider--registry)
    (sort providers
          (lambda (left right)
            (string< (symbol-name left) (symbol-name right))))))

(defun magnus-provider--load (provider)
  "Load PROVIDER's optional implementation when available."
  (unless (or (eq provider 'claude)
              (gethash provider magnus-provider--registry))
    (require (intern (format "magnus-provider-%s" provider)) nil t)))

(defun magnus-provider--load-symbol (provider)
  "Load PROVIDER's implementation for symbol-based dispatch.
Unlike instance dispatch, this also loads the additive Claude provider.  The
legacy Claude vterm path remains outside the provider registry."
  (unless (gethash provider magnus-provider--registry)
    (require (intern (format "magnus-provider-%s" provider)) nil t)))

(defun magnus-provider-external-p (instance)
  "Return non-nil when INSTANCE names a non-Claude provider.
Unknown providers remain external so they fail clearly instead of silently
falling back to the legacy Claude process path."
  (let ((provider (or (magnus-instance-provider instance) 'claude)))
    (magnus-provider--load provider)
    (not (eq provider 'claude))))

(defun magnus-provider-call (instance operation &rest arguments)
  "Call INSTANCE provider's OPERATION with ARGUMENTS.
INSTANCE is prepended to ARGUMENTS.  Signal `user-error' when the provider
does not implement OPERATION."
  (let* ((provider (or (magnus-instance-provider instance) 'claude))
         (_loaded (magnus-provider--load provider))
         (operations (gethash provider magnus-provider--registry))
         (function (alist-get operation operations)))
    (unless (functionp function)
      (user-error "Provider `%s' does not support `%s'" provider operation))
    (apply function instance arguments)))

(defun magnus-provider-operation-p (instance operation)
  "Return non-nil when INSTANCE's provider implements OPERATION."
  (let* ((provider (or (magnus-instance-provider instance) 'claude))
         (_loaded (magnus-provider--load provider)))
    (and (functionp
          (alist-get operation
                     (gethash provider magnus-provider--registry)))
         t)))

(defun magnus-provider-call-symbol (provider operation &rest arguments)
  "Call PROVIDER's OPERATION with ARGUMENTS.
PROVIDER is a symbol rather than a `magnus-instance'.  This additive dispatch
is intended for provider capabilities, such as non-interactive reviews, which
do not belong to an interactive Magnus instance.  Signal `user-error' when the
provider does not implement OPERATION."
  (unless (symbolp provider)
    (signal 'wrong-type-argument (list 'symbolp provider)))
  (magnus-provider--load-symbol provider)
  (let ((function (alist-get operation
                             (gethash provider magnus-provider--registry))))
    (unless (functionp function)
      (user-error "Provider `%s' does not support `%s'" provider operation))
    (apply function arguments)))

(defun magnus-provider-symbol-operation-p (provider operation)
  "Return non-nil when PROVIDER symbol implements OPERATION."
  (when (symbolp provider)
    (magnus-provider--load-symbol provider)
    (and (functionp
          (alist-get operation
                     (gethash provider magnus-provider--registry)))
         t)))

;;; Migration capabilities

(defun magnus-provider-migration-version-1 ()
  "Return the migration contract version implemented by this adapter.
Providers register this function under the `migration-version' operation when
they implement one or both migration roles."
  magnus-provider-migration-contract-version)

(defun magnus-provider--migration-role-operations (provider role)
  "Return operations required from PROVIDER for migration ROLE."
  (append
   (pcase role
     ('source magnus-provider--migration-source-operations)
     ('destination magnus-provider--migration-destination-operations)
     (_ (error "Unknown migration provider role: %S" role)))
   ;; Claude's interactive lifecycle predates provider dispatch and remains in
   ;; `magnus-process'.  Every external source must support transactional stop
   ;; and rollback; every external destination must remain resumable after its
   ;; staged terminal becomes public.
   (unless (eq provider 'claude)
     (pcase role
       ('source '(running-p stop resume))
       ('destination '(start running-p send stop resume switch-to))))))

(defun magnus-provider--migration-version (provider)
  "Return PROVIDER's declared migration contract version, or nil."
  (when (magnus-provider-symbol-operation-p provider 'migration-version)
    (magnus-provider-call-symbol provider 'migration-version)))

(defun magnus-provider-migration-missing-operations (provider role)
  "Return migration operations missing from PROVIDER for ROLE."
  (let (missing)
    (dolist (operation
             (magnus-provider--migration-role-operations provider role))
      (unless (magnus-provider-symbol-operation-p provider operation)
        (push operation missing)))
    (nreverse missing)))

(defun magnus-provider-migration-role-p (provider role)
  "Return non-nil when PROVIDER implements migration ROLE.
Support is explicit: the adapter must declare the current migration contract
version and implement every concrete operation for ROLE.  Errors from a broken
unrelated adapter do not make the provider selection menu unusable."
  (condition-case err
      (and (eq (magnus-provider--migration-version provider)
               magnus-provider-migration-contract-version)
           (null (magnus-provider-migration-missing-operations provider role)))
    (error
     (message "Magnus: provider `%s' migration capability failed: %s"
              provider (error-message-string err))
     nil)))

(defun magnus-provider-require-migration-role (provider role)
  "Return PROVIDER after proving it implements migration ROLE.
Signal `user-error' with a concrete adapter diagnostic otherwise."
  (unless (symbolp provider)
    (user-error "Migration provider must be a symbol: %S" provider))
  (let ((version (condition-case err
                     (magnus-provider--migration-version provider)
                   (error
                    (user-error
                     "Provider `%s' migration declaration failed: %s"
                     provider (error-message-string err))))))
    (unless version
      (user-error
       "Provider `%s' does not advertise migration %s support"
       provider role))
    (unless (eq version magnus-provider-migration-contract-version)
      (user-error
       "Provider `%s' uses migration contract %S; Magnus requires version %d"
       provider version magnus-provider-migration-contract-version)))
  (when-let ((missing
              (magnus-provider-migration-missing-operations provider role)))
    (user-error
     "Provider `%s' is missing migration %s operations: %s"
     provider role
     (mapconcat #'symbol-name missing ", ")))
  provider)

(defun magnus-provider-migration-providers (role)
  "Return registered providers implementing migration ROLE."
  (cl-remove-if-not
   (lambda (provider)
     (magnus-provider-migration-role-p provider role))
   (magnus-provider-registered-providers)))

(defun magnus-provider-migration-default-destination (source-provider)
  "Return a deterministic destination for SOURCE-PROVIDER.
Preserve the Claude-to-Codex and Codex-to-Claude defaults when available, then
prefer the first capable provider different from the source.  Fall back to the
same provider only when it is the sole destination, preserving migrations that
change model while keeping the harness."
  (let* ((providers (magnus-provider-migration-providers 'destination))
         (builtin-preference
          (pcase source-provider
            ('claude 'codex)
            ('codex 'claude)))
         (other (cl-find-if (lambda (provider)
                              (not (eq provider source-provider)))
                            providers)))
    (or (and (memq builtin-preference providers) builtin-preference)
        other
        (and (memq source-provider providers) source-provider)
        (user-error
         "No registered provider supports migration destinations"))))

(defun magnus-provider-migration-export (instance)
  "Return canonical portable visible events exported from INSTANCE.
The provider owns exact-session lookup, native parsing, continuation
deduplication, and fail-closed attachment handling.  Magnus validates the
provider-neutral result before it can become durable lineage memory.  Magnus
calls this after stopping the source terminal, so native history must remain
available without a live provider process."
  (let* ((provider (or (magnus-instance-provider instance) 'claude))
         (_eligible
          (magnus-provider-require-migration-role provider 'source))
         (events
          (magnus-provider-call-symbol provider 'migration-export instance)))
    (unless (proper-list-p events)
      (user-error "Provider `%s' returned invalid migration history" provider))
    (dolist (event events)
      (unless (and (proper-list-p event)
                   (memq (plist-get event :role) '(user assistant))
                   (stringp (plist-get event :text))
                   (not (string-empty-p (plist-get event :text)))
                   (or (null (plist-get event :timestamp))
                       (stringp (plist-get event :timestamp))))
        (user-error "Provider `%s' returned an invalid migration event"
                    provider)))
    events))

(defun magnus-provider-migration-birth-evidence-p (instance prompt receipt)
  "Return non-nil when INSTANCE durably records exact PROMPT and RECEIPT."
  (let ((provider (or (magnus-instance-provider instance) 'claude)))
    (magnus-provider-call-symbol
     provider 'migration-birth-evidence-p instance prompt receipt)))

(defun magnus-provider-migration-session-id-p (provider session-id)
  "Return non-nil when SESSION-ID is a valid migration ID for PROVIDER.
Session IDs are opaque to Magnus.  A small provider-neutral bound prevents
unbounded or line-breaking diagnostics; the adapter owns every semantic and
syntax constraint beyond that."
  (and (symbolp provider)
       (stringp session-id)
       (<= 1 (string-bytes session-id) 1024)
       (not (string-match-p "[\0\n\r]" session-id))
       (magnus-provider-symbol-operation-p provider 'migration-session-id-p)
       (condition-case err
           (and (magnus-provider-call-symbol
                 provider 'migration-session-id-p session-id)
                t)
         (error
          (message "Magnus: provider `%s' session validation failed: %s"
                   provider (error-message-string err))
          nil))))

(defun magnus-provider-canonical-uuid-p (value)
  "Return non-nil when VALUE is a canonical UUID string."
  (and (stringp value)
       (string-match-p
        (concat "\\`[[:xdigit:]]\\{8\\}-[[:xdigit:]]\\{4\\}-"
                "[[:xdigit:]]\\{4\\}-[[:xdigit:]]\\{4\\}-"
                "[[:xdigit:]]\\{12\\}\\'")
        value)))

;;; Portable conversation history

(defun magnus-provider--safe-history-files (instance)
  "Return INSTANCE's validated local provider-history files."
  (let ((files (magnus-provider-history-files instance)))
    (unless (and (proper-list-p files) files)
      (user-error "Provider `%s' exposed no history for %s"
                  (magnus-instance-provider instance)
                  (magnus-instance-name instance)))
    (dolist (file files)
      (unless (and (stringp file) (file-name-absolute-p file)
                   (not (file-remote-p file)) (file-regular-p file)
                   (not (file-symlink-p file)))
        (user-error "Unsafe or missing provider history file: %S" file)))
    files))

(defun magnus-provider--decode-jsonl-history-file (instance file seen)
  "Decode INSTANCE history FILE, deduplicating continuations through SEEN."
  (let (events)
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (let ((line-number 0))
        (while (not (eobp))
          (cl-incf line-number)
          (let ((line (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position))))
            (unless (string-empty-p line)
              (let* ((digest (secure-hash 'sha256 line))
                     (first-file (gethash digest seen)))
                ;; Resumed rollouts can replay exact prior records.  Preserve
                ;; deliberate repeats within one file, not copied continuations.
                (unless (and first-file (not (equal first-file file)))
                  (unless first-file (puthash digest file seen))
                  (condition-case err
                      (when-let ((event
                                  (magnus-provider-history-entry
                                   instance
                                   (json-parse-string
                                    line :object-type 'alist :array-type 'list
                                    :null-object nil :false-object nil))))
                        (push event events))
                    (error
                     (user-error "Malformed provider history %s:%d: %s"
                                 file line-number
                                 (error-message-string err))))))))
          (forward-line 1))))
    (nreverse events)))

(defun magnus-provider-jsonl-migration-export (instance)
  "Export canonical events from INSTANCE's local JSONL history.
This is a convenience implementation for adapters whose native exact-session
history already fits Magnus's established file/record operations.  Providers
using SQLite, JSON arrays, APIs, or another format should implement
`migration-export' directly instead."
  (let ((seen (make-hash-table :test #'equal))
        events)
    (dolist (file (magnus-provider--safe-history-files instance))
      (setq events
            (nconc events
                   (magnus-provider--decode-jsonl-history-file
                    instance file seen))))
    events))

(defun magnus-provider-history-files (instance)
  "Return INSTANCE's exact provider history files in chronological order.
Each returned file belongs to INSTANCE's captured provider session; providers
must never guess from another session in the same project.  Claude Code's
interactive transport predates instance dispatch, so its additive adapter is
loaded through symbol dispatch.  Other providers use their ordinary instance
operation registry."
  (let ((provider (or (magnus-instance-provider instance) 'claude)))
    (if (eq provider 'claude)
        (magnus-provider-call-symbol provider 'history-files instance)
      (magnus-provider-call instance 'history-files))))

(defun magnus-provider-history-entry (instance entry)
  "Normalize one raw provider history ENTRY for INSTANCE.
Return a canonical plist with :role, :text, and :timestamp, or nil
when ENTRY is not top-level visible dialogue.  Native hidden reasoning, tool
protocol records, sidechains, accounting, and transport metadata are excluded.
Ordinary text remains byte-for-byte unchanged, including visible marker
journals such as [thinking] and [response]."
  (let ((provider (or (magnus-instance-provider instance) 'claude)))
    (if (eq provider 'claude)
        (magnus-provider-call-symbol provider 'history-entry instance entry)
      (magnus-provider-call instance 'history-entry entry))))

(provide 'magnus-provider)
;;; magnus-provider.el ends here
