;;; magnus-migrate.el --- Continue one agent's work with another -*- lexical-binding: t -*-

;; Copyright (C) 2026 Hrishikesh S
;; Author: Hrishikesh S <hrish2006@gmail.com>
;; Version: 0.1.0
;; URL: https://github.com/hrishikeshs/magnus
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Migration retires one Magnus identity and starts a fresh identity with the
;; predecessor's own first-person memory as its handoff.  Native provider
;; transcripts are neither translated nor replayed.  When an exact local trace
;; is available, Magnus includes its path as optional texture.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'magnus)
(require 'magnus-coord)
(require 'magnus-forget)
(require 'magnus-instances)
(require 'magnus-onboarding)
(require 'magnus-persistence)
(require 'magnus-process)
(require 'magnus-provider)
(require 'magnus-review)
(require 'magnus-trace)

(declare-function magnus--generate-random-name "magnus" (existing-names))
(declare-function magnus-status--get-instance-at-point "magnus-status")
(declare-function magnus-status-refresh "magnus-status")

(defcustom magnus-migrate-stop-timeout 8
  "Seconds migration waits for a predecessor terminal to stop."
  :type 'number
  :group 'magnus)

(defcustom magnus-migrate-default-provider nil
  "Optional preferred destination provider for `magnus-migrate'.
When non-nil and available as an ordinary interactive provider, Magnus
preselects it unless it matches the source agent's provider."
  :type '(choice (const :tag "Automatic" nil)
                 (symbol :tag "Provider symbol (e.g. codex, agy)"))
  :group 'magnus)

(defconst magnus-migrate--interactive-operations
  '(start running-p send stop resume switch-to)
  "Ordinary lifecycle operations required from an external destination.")

(defvar magnus-migrate--active (make-hash-table :test #'equal)
  "Predecessor UUIDs owned by an in-process migration.")

(defun magnus-migrate-active-p (instance)
  "Return non-nil when exact INSTANCE is reserved by a live migration."
  (and (magnus-instance-p instance)
       (gethash (magnus-instance-id instance) magnus-migrate--active)
       t))

(defun magnus-migrate--claim-replacement (predecessor successor token)
  "Claim TOKEN once for exact PREDECESSOR to SUCCESSOR replacement."
  (let* ((source-id (and (magnus-instance-p predecessor)
                         (magnus-instance-id predecessor)))
         (reservation (and source-id
                           (gethash source-id magnus-migrate--active))))
    (when (and (magnus-instance-p successor)
               (consp token)
               (eq token reservation)
               (eq (car token) successor)
               (eq (magnus-instances-get source-id) predecessor))
      ;; Consuming the exact successor object makes the capability one-use.
      (setcar token nil)
      t)))

(defun magnus-migrate--read-source ()
  "Return the interactive agent selected for migration."
  (or (and (fboundp 'magnus-status--get-instance-at-point)
           (ignore-errors (magnus-status--get-instance-at-point)))
      (let* ((instances
              (cl-remove-if-not #'magnus-instance-interactive-p
                                (magnus-instances-list)))
             (name
              (completing-read
               "Continue another agent's work: "
               (mapcar #'magnus-instance-name instances) nil t)))
        (or (cl-find name instances :key #'magnus-instance-name :test #'string=)
            (user-error "No Magnus agent selected")))))

(defun magnus-migrate--interactive-provider-p (provider)
  "Return non-nil when PROVIDER supports ordinary interactive agents."
  (and (symbolp provider)
       (or (eq provider 'claude)
           (cl-every
            (lambda (operation)
              (magnus-provider-symbol-operation-p provider operation))
            magnus-migrate--interactive-operations))))

(defun magnus-migrate-destination-providers ()
  "Return loaded ordinary interactive providers in deterministic order."
  ;; Codex is shipped with Magnus and should be offered even before the user
  ;; has created the first Codex instance.  Third-party adapters participate
  ;; once their normal provider library has registered itself.
  (require 'magnus-provider-codex nil t)
  (require 'magnus-provider-agy nil t)
  (let ((providers
         (cl-remove-if-not
          #'magnus-migrate--interactive-provider-p
          (cons 'claude (magnus-provider-registered-providers)))))
    (delete-dups providers)))

(defun magnus-migrate--require-destination (provider)
  "Return PROVIDER after proving ordinary interactive support."
  (unless (symbolp provider)
    (user-error "Destination provider must be a symbol: %S" provider))
  (unless (memq provider (magnus-migrate-destination-providers))
    (user-error
     "Provider `%s' does not implement Magnus's ordinary interactive lifecycle"
     provider))
  provider)

(defun magnus-migrate--default-provider (source)
  "Return a deterministic ordinary destination provider for SOURCE."
  (let* ((source-provider (or (magnus-instance-provider source) 'claude))
         (providers (magnus-migrate-destination-providers)))
    (cond
     ((and magnus-migrate-default-provider
           (not (eq magnus-migrate-default-provider source-provider))
           (memq magnus-migrate-default-provider providers))
      magnus-migrate-default-provider)
     ((eq source-provider 'claude)
      (or (and (memq 'codex providers) 'codex)
          (cl-find-if (lambda (provider) (not (eq provider 'claude)))
                      providers)
          'claude))
     (t
      ;; Claude is Magnus's built-in ordinary provider and always available.
      'claude))))

(defun magnus-migrate--source-memory (source)
  "Return SOURCE's safe, nonempty first-person memory path."
  (let ((file (magnus-onboarding-memory-path source)))
    (magnus-onboarding-validate-agent-home source)
    (unless (and (file-name-absolute-p file)
                 (not (file-remote-p file))
                 (file-regular-p file)
                 (not (file-symlink-p file))
                 (file-readable-p file)
                 (> (or (file-attribute-size (file-attributes file)) 0) 0))
      (user-error
       "Agent %s has no safe durable memory; ask it to update memory.md first"
       (magnus-instance-name source)))
    (with-temp-buffer
      (insert-file-contents file)
      (when (string-empty-p (string-trim (buffer-string)))
        (user-error
         "Agent %s has an empty memory; ask it to update memory.md first"
         (magnus-instance-name source))))
    file))

(defun magnus-migrate--validate-source (source)
  "Return exact registered SOURCE after migration preflight."
  (unless (magnus-instance-p source)
    (signal 'wrong-type-argument (list 'magnus-instance-p source)))
  (unless (eq (magnus-instances-get (magnus-instance-id source)) source)
    (user-error "Agent %s changed; refresh Magnus and retry"
                (magnus-instance-name source)))
  (unless (magnus-instance-interactive-p source)
    (user-error "Headless task %s cannot be continued by another agent"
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
  "Return SOURCE's exact local trace path when safely available.
Trace discovery is optional and may never prevent migration."
  (condition-case err
      (when-let ((file (magnus-trace-resolve-file source)))
        (if (and (stringp file)
                 (file-name-absolute-p file)
                 (not (file-remote-p file))
                 (not (string-match-p "[\0\n\r]" file))
                 (file-regular-p file)
                 (not (file-symlink-p file))
                 (file-readable-p file))
            file
          (message "Magnus: omitted unsafe optional trace path for %s"
                   (magnus-instance-name source))
          nil))
    (error
     (message "Magnus: optional trace unavailable for %s: %s"
              (magnus-instance-name source) (error-message-string err))
     nil)))

;;; Exact terminal lifecycle

(defun magnus-migrate--live-runtimes (instance)
  "Return every exact live (BUFFER . PROCESS) owned by INSTANCE."
  (let ((id (magnus-instance-id instance))
        (direct (magnus-instance-buffer instance))
        seen runtimes)
    (dolist (buffer (buffer-list))
      (when (and (buffer-live-p buffer)
                 (or (eq buffer direct)
                     (with-current-buffer buffer
                       (and (boundp 'magnus-process--instance-id)
                            (equal magnus-process--instance-id id)))))
        (when-let ((process (get-buffer-process buffer)))
          (when (and (process-live-p process) (not (memq process seen)))
            (push process seen)
            (push (cons buffer process) runtimes)))))
    (nreverse runtimes)))

(defun magnus-migrate--runtime-snapshot (instance)
  "Return INSTANCE's exact live (BUFFER . PROCESS), or nil."
  (let ((runtimes (magnus-migrate--live-runtimes instance)))
    (cond
     ((cdr runtimes)
      (user-error "Multiple live terminals claim %s; stop them before migration"
                  (magnus-instance-name instance)))
     (runtimes (car runtimes))
     ((eq (magnus-instance-status instance) 'running)
      (user-error "Running agent %s has no exact terminal to stop"
                  (magnus-instance-name instance)))
     (t nil))))

(defun magnus-migrate--wait-stopped (source runtime)
  "Wait boundedly for SOURCE's exact RUNTIME to die."
  (when runtime
    (let ((deadline (+ (float-time) magnus-migrate-stop-timeout))
          (process (cdr runtime)))
      (while (and (< (float-time) deadline) (process-live-p process))
        (accept-process-output process 0.05))
      (when (process-live-p process)
        (ignore-errors (set-process-query-on-exit-flag process nil))
        (ignore-errors (delete-process process))
        (when (process-live-p process) (ignore-errors (kill-process process)))
        (accept-process-output process 0.05)
        (when (process-live-p process)
          (error "Could not stop exact terminal for %s"
                 (magnus-instance-name source)))
        (user-error "Timed out stopping %s; migration was cancelled"
                    (magnus-instance-name source))))))

(defun magnus-migrate--freeze-source (source runtime)
  "Archive SOURCE and prove exact RUNTIME stopped."
  (let (archive-failure replacement-runtimes)
    (condition-case err
        (pcase (magnus-instance-status source)
          ('purged nil)
          ((guard runtime)
           (magnus-process-archive source t))
          ('stopped
           ;; A stopped predecessor has no provider runtime to consult.  This
           ;; keeps old or temporarily unavailable providers from becoming a
           ;; source-side migration requirement.
           (magnus-process--publish-archived source))
          (_
           (user-error "Agent %s cannot be frozen from state %s"
                       (magnus-instance-name source)
                       (magnus-instance-status source))))
      ((error quit) (setq archive-failure err)))
    (let ((inhibit-quit t))
      (magnus-migrate--wait-stopped source runtime)
      (setq replacement-runtimes (magnus-migrate--live-runtimes source)))
    (when archive-failure
      (signal (car archive-failure) (cdr archive-failure)))
    (when replacement-runtimes
      (error "A replacement terminal appeared while freezing %s"
             (magnus-instance-name source)))))

(defun magnus-migrate--restore-source (source original-status)
  "Best-effort restore SOURCE to ORIGINAL-STATUS."
  (condition-case err
      (progn
        (unless (eq (magnus-instances-get (magnus-instance-id source)) source)
          (error "Predecessor registry identity changed during rollback"))
        (let ((runtimes (magnus-migrate--live-runtimes source)))
          (cond
           ((cdr runtimes)
            (error "Multiple replacement terminals claim %s during rollback"
                   (magnus-instance-name source)))
           (runtimes
            (magnus-instances-update
             source :status 'running :buffer (caar runtimes) :purged-at nil)
            (magnus-coord-register-agent
             (magnus-instance-directory source) source))
           (t
            (pcase original-status
              ('purged
               (setf (magnus-instance-buffer source) nil))
              ('running
               (magnus-process--resurrect-purged source t))
              ('stopped
               (magnus-instances-update source :status 'stopped :purged-at nil)
               (magnus-coord-register-agent
                (magnus-instance-directory source) source))))))
        t)
    (error
     (message "Magnus: could not restore %s after failed migration: %s"
              (magnus-instance-name source) (error-message-string err))
     nil)))

;;; Handoff

(defun magnus-migrate--provider-label (provider)
  "Return a human-readable label for PROVIDER."
  (pcase provider
    ('claude "Claude Code")
    ('codex "Codex")
    ('agy "Antigravity")
    (_ (capitalize
        (replace-regexp-in-string "[-_]" " " (symbol-name provider))))))

(defun magnus-migrate--handoff-text (source memory-path trace-path)
  "Return natural continuity text for SOURCE and concrete handoff paths."
  (let ((name (magnus-instance-name source))
        (provider
         (magnus-migrate--provider-label
          (or (magnus-instance-provider source) 'claude))))
    (concat
     (format
      (concat "Hey, heads up: you're expected to continue the work that %s "
              "was doing on this project. %s was a %s agent, and their "
              "first-person memories are preserved at %S. Read them to "
              "understand what they were working on, decisions they made, "
              "and anything they left unfinished.")
      name name provider memory-path)
     (when trace-path
       (format
        (concat "\n\nIf you want to dig a little deeper or recover some of "
                "the texture of the earlier conversation, you can skim or "
                "search the raw session trace at %S. You don't need to read "
                "it all; the memory file is the primary handoff.")
        trace-path))
     "\n\nYou're a new agent, so use your own judgment about how to continue.")))

(defun magnus-migrate--write-private-file (file contents)
  "Write CONTENTS exclusively to new private FILE."
  (write-region contents nil file nil 'silent nil 'excl)
  (set-file-modes file #o600)
  file)

(defun magnus-migrate--file-digest (file)
  "Return a SHA-256 digest of FILE's literal bytes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun magnus-migrate--file-identity (file)
  "Return FILE's Emacs-28-compatible (DEVICE . INODE) identity, or nil."
  (when-let ((attributes (file-attributes file)))
    (let ((device (file-attribute-device-number attributes))
          (inode (file-attribute-inode-number attributes)))
      (and device inode (cons device inode)))))

(defun magnus-migrate--directory-owner-p (directory identity)
  "Return non-nil while DIRECTORY retains exact IDENTITY."
  (and (stringp directory) identity
       (file-directory-p directory)
       (not (file-symlink-p directory))
       (equal identity (magnus-migrate--file-identity directory))))

(defun magnus-migrate--handoff-owner-p (child owner)
  "Return non-nil while exact OWNER still owns CHILD's handoff home."
  (let ((home (car-safe owner)) (identity (cdr-safe owner)))
    (and (equal home (magnus-onboarding-agent-home child))
         (magnus-migrate--directory-owner-p home identity))))

(defun magnus-migrate--validate-handoff (child owner)
  "Return OWNER after validating CHILD's exact published handoff."
  (unless (magnus-migrate--handoff-owner-p child owner)
    (error "Successor handoff ownership changed for %s"
           (magnus-instance-name child)))
  (dolist (file (list (magnus-onboarding-predecessor-memory-path child)
                      (magnus-onboarding-handoff-path child)))
    (unless (and (file-regular-p file)
                 (not (file-symlink-p file))
                 (file-readable-p file)
                 (> (or (file-attribute-size (file-attributes file)) 0) 0))
      (error "Successor handoff artifact is unavailable: %s" file)))
  owner)

(defun magnus-migrate--prepare-handoff
    (source child source-memory trace-path)
  "Create CHILD's stable handoff from SOURCE-MEMORY and TRACE-PATH.
Return an exact ownership token for CHILD's newly-created home."
  (let* ((home (magnus-onboarding-validate-agent-home child t))
         (parent (file-name-directory home))
         (memory (magnus-onboarding-predecessor-memory-path child))
         staging staging-identity staged-memory staged-handoff owner)
    (when (or (file-exists-p home) (file-symlink-p home))
      (user-error "Successor home already exists: %s" home))
    (condition-case err
        (progn
          (setq staging
                (make-temp-file
                 (expand-file-name ".magnus-handoff-" parent) t)
                staging-identity (magnus-migrate--file-identity staging)
                staged-memory
                (expand-file-name "predecessor-memory.md" staging)
                staged-handoff (expand-file-name "handoff.md" staging))
          (unless staging-identity
            (error "Could not identify successor handoff staging directory"))
          ;; Build privately, then publish with one no-overwrite rename.  This
          ;; never writes predecessor data into a concurrently-created home.
          (set-file-modes staging #o700)
          (unless (magnus-migrate--directory-owner-p
                   staging staging-identity)
            (error "Successor handoff staging ownership changed"))
          (copy-file source-memory staged-memory nil nil nil t)
          (set-file-modes staged-memory #o600)
          (unless (equal (magnus-migrate--file-digest source-memory)
                         (magnus-migrate--file-digest staged-memory))
            (error "Predecessor memory changed while it was copied"))
          (unless (magnus-migrate--directory-owner-p
                   staging staging-identity)
            (error "Successor handoff staging ownership changed"))
          (magnus-migrate--write-private-file
           staged-handoff
           (magnus-migrate--handoff-text source memory trace-path))
          (unless (magnus-migrate--directory-owner-p
                   staging staging-identity)
            (error "Successor handoff staging ownership changed"))
          ;; Install the canonical ownership token before publication.  If a
          ;; file handler renames and then signals (or C-g lands), cleanup can
          ;; recognize the directory on either side of the rename.
          (setq owner (cons home staging-identity))
          (let ((inhibit-quit t))
            (rename-file staging home nil)
            (setq staging nil))
          (magnus-migrate--validate-handoff child owner))
      ((error quit)
       (when (magnus-migrate--handoff-owner-p child owner)
         (ignore-errors (delete-directory home t)))
       (when (magnus-migrate--directory-owner-p staging staging-identity)
         (ignore-errors (delete-directory staging t)))
       (signal (car err) (cdr err))))))

(defun magnus-migrate--discard-handoff (child owner)
  "Remove CHILD's uncommitted handoff while exact OWNER remains."
  (when (magnus-migrate--handoff-owner-p child owner)
    (delete-directory (car owner) t)))

;;; Identity and transaction

(defun magnus-migrate--dormant-names (directory)
  "Return provider-home names already present in DIRECTORY."
  (let ((agents (expand-file-name ".claude/agents" directory)))
    (when (file-directory-p agents)
      (directory-files agents nil "\\`[^.]" t))))

(defun magnus-migrate--fresh-name (source)
  "Generate a fresh successor name for SOURCE."
  (let* ((directory (magnus-instance-directory source))
         (existing
          (delete-dups
           (append (mapcar #'magnus-instance-name (magnus-instances-list))
                   (magnus-instances-reserved-names directory)
                   (magnus-migrate--dormant-names directory)
                   (magnus-forget-record-names directory))))
         (name (magnus--generate-random-name existing)))
    (unless (and (magnus-instances-valid-name-p name)
                 (not (member name existing)))
      (user-error "Magnus could not generate a fresh successor name"))
    name))

(defun magnus-migrate--postcommit (source child)
  "Start committed CHILD normally with its durable handoff from SOURCE.
The durable identity transition is already complete.  A provider startup
failure therefore leaves CHILD stopped and retryable; it never resurrects the
permanently retired SOURCE."
  (condition-case err
      (magnus-coord-register-agent (magnus-instance-directory child) child)
    (error
     (message "Magnus: successor coordination registration failed: %s"
              (error-message-string err))))
  (let (started)
    (condition-case err
        (progn
          (message "Magnus: starting %s as a fresh %s agent..."
                   (magnus-instance-name child)
                   (magnus-migrate--provider-label
                    (magnus-instance-provider child)))
          (magnus-process-start-fresh child)
          (setq started t))
      ((error quit)
       (if (magnus-process--instance-runtime-live-p child)
           (progn
             (setq started t)
             (message
              "Magnus: adopted %s's live terminal after a startup race: %s"
              (magnus-instance-name child) (error-message-string err)))
         (condition-case save-error
             (magnus-persistence-save)
           (error
            (message "Magnus: could not persist stopped successor state: %s"
                     (error-message-string save-error))))
         (message
          (concat "Magnus: succession committed, but %s did not start: %s. "
                  "Visit it from *magnus* to retry")
          (magnus-instance-name child) (error-message-string err)))))
    (when (fboundp 'magnus-status-refresh)
      (condition-case err
          (magnus-status-refresh)
	(error
	 (message "Magnus: status refresh failed: %s"
                  (error-message-string err)))))
    (when started
      (message "Magnus: %s is continuing %s's work"
               (magnus-instance-name child)
               (magnus-instance-name source))))
  child)

(defun magnus-migrate--run
    (source child trace-path &optional reservation-token)
  "Execute one locked SOURCE to CHILD succession."
  (let* ((original-status (magnus-instance-status source))
         (source-runtime (magnus-migrate--runtime-snapshot source))
         handoff-owner commit-warning)
    (condition-case err
        (progn
          (message "Magnus: preserving %s's memory..."
                   (magnus-instance-name source))
          (magnus-migrate--freeze-source source source-runtime)
          ;; The agent could have updated memory or finished capturing its
          ;; session trace while shutting down.  Resolve both after shutdown.
          (setq trace-path (or (magnus-migrate--safe-trace source) trace-path)
                handoff-owner
                (magnus-migrate--prepare-handoff
                 source child (magnus-migrate--source-memory source) trace-path))
          (condition-case warning
              (magnus-forget-replace-archived-instance
               source child
               :migration-token reservation-token
               :commit-validator
               (lambda ()
                 (magnus-migrate--validate-handoff child handoff-owner)))
            (magnus-forget-committed
             (setq commit-warning warning))))
      ((error quit)
       (let ((inhibit-quit t))
         (condition-case cleanup
             (magnus-migrate--discard-handoff child handoff-owner)
           (error
            (message "Magnus: handoff cleanup failed: %s"
                     (error-message-string cleanup))))
         (if (eq (car err) 'magnus-forget-rollback-incomplete)
             (message
              "Magnus: predecessor remains archived; recovery requires attention")
           (magnus-migrate--restore-source source original-status))
         (signal (car err) (cdr err)))))
    ;; The durable swap has completed.  Startup failures can only leave the
    ;; child stopped and retryable; they must never resurrect the predecessor.
    (condition-case err
        (progn
          (when commit-warning
            (message
             "Magnus: replacement committed with a recovery warning: %s"
             (error-message-string commit-warning)))
          (magnus-migrate--postcommit source child))
      ((error quit)
       (message "Magnus: migration committed with a late warning: %s"
                (error-message-string err))
       child))))

;;;###autoload
(cl-defun magnus-migrate (source &key provider)
  "Retire SOURCE and start a fresh agent that continues its work.
PROVIDER defaults to an ordinary interactive provider different from SOURCE's
provider when one is available.  The predecessor's first-person memory is the
required handoff; an exact native trace path is included only when available."
  (interactive (list (magnus-migrate--read-source)))
  (setq source (magnus-migrate--validate-source source)
        provider (magnus-migrate--require-destination
                  (or provider (magnus-migrate--default-provider source))))
  (let ((trace-path (magnus-migrate--safe-trace source)))
    (when (and (called-interactively-p 'interactive)
               (not (yes-or-no-p
                     (format
                      (concat "Continue %s's work with a fresh %s agent? "
                              "%s will be permanently retired. ")
                      (magnus-instance-name source)
                      (magnus-migrate--provider-label provider)
                      (magnus-instance-name source)))))
      (user-error "Migration cancelled"))
    (let* ((source-id (magnus-instance-id source))
           (reservation (list nil)))
      (when (gethash source-id magnus-migrate--active)
        (user-error "Agent %s is already migrating"
                    (magnus-instance-name source)))
      (puthash source-id reservation magnus-migrate--active)
      (unwind-protect
          (let ((child
                 (magnus-instances-create-successor
                  (magnus-instance-directory source)
                  (magnus-migrate--fresh-name source)
                  provider source-id)))
            (setcar reservation child)
            (magnus-migrate--validate-source source)
            (magnus-migrate--run
             source child trace-path reservation))
        (remhash source-id magnus-migrate--active)))))

(provide 'magnus-migrate)
;;; magnus-migrate.el ends here
