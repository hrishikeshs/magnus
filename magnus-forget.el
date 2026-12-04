;;; magnus-forget.el --- Permanent archived-agent cleanup for Magnus -*- lexical-binding: t -*-

;; Copyright (C) 2026 Hrishikesh S
;; Author: Hrishikesh S <hrish2006@gmail.com>
;; Version: 0.1.0
;; URL: https://github.com/hrishikeshs/magnus
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Forgetting is deliberately narrower than deleting history.  It removes an
;; archived agent from Magnus and its project identity home, while preserving a
;; private graveyard copy and leaving provider transcripts, reviews, Git, and
;; shared coordination history untouched.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'magnus)
(require 'magnus-attention)
(require 'magnus-background)
(require 'magnus-coord)
(require 'magnus-health)
(require 'magnus-onboarding)
(require 'magnus-persistence)
(require 'magnus-review)
(require 'magnus-terminal)

(defvar magnus-process--headless-instance nil)
(defvar magnus-process--instance-id nil)
(defvar magnus-trace--instance nil)
(defvar read-eval)

(declare-function magnus--agents-index-remove "magnus" (directory name))
(declare-function magnus-attention-forget-instance
                  "magnus-attention" (instance))
(declare-function magnus-background-cancel "magnus-background" (key))
(declare-function magnus-coord-forget-instance-state
                  "magnus-coord" (instance))
(declare-function magnus-health-forget-instance "magnus-health" (instance))
(declare-function magnus-migrate-active-p "magnus-migrate" (instance))
(declare-function magnus-migrate--claim-replacement
                  "magnus-migrate" (predecessor successor token))
(declare-function magnus-terminal--discard-buffer "magnus-terminal" (buffer))
(declare-function magnus-terminal-release-process
                  "magnus-terminal" (process))

(defcustom magnus-forgotten-agents-directory
  (expand-file-name ".magnus/forgotten-agents" (or (getenv "HOME") "~"))
  "Private root containing permanently forgotten Magnus agent records."
  :type 'directory
  :group 'magnus)

(defconst magnus-forget--record-schema-version 1
  "Current schema version for a forgotten-agent `record.el'.")

(define-error
  'magnus-forget-committed
  "Magnus forget committed while recovering from an earlier error"
  'error)

(define-error
  'magnus-forget-rollback-incomplete
  "Magnus forget kept the predecessor authoritative but rollback cleanup is incomplete"
  'error)

(cl-defstruct (magnus-forget--plan
               (:constructor magnus-forget--make-plan))
  "One fully preflighted archived-agent forgetting plan."
  instance source-home staged-home record-directory project-directory
  home-present-p record-created-p home-moved-p)

(defun magnus-forget--project-record-directory (directory)
  "Return DIRECTORY's forgotten-agent project directory."
  (unless (and (stringp directory) (file-name-absolute-p directory)
               (not (file-remote-p directory)))
    (user-error "Invalid project directory for graveyard path: %S" directory))
  (expand-file-name
   (magnus-review-compute-project-hash directory)
   (directory-file-name
    (expand-file-name magnus-forgotten-agents-directory))))

(defun magnus-forget-record-directory-for (directory instance-id)
  "Return INSTANCE-ID's graveyard directory for project DIRECTORY."
  (unless (magnus-instances-valid-id-p instance-id)
    (user-error "Invalid Magnus instance ID for graveyard path: %S"
                instance-id))
  (expand-file-name
   instance-id
   (magnus-forget--project-record-directory directory)))

(defun magnus-forget-record-directory (instance)
  "Return INSTANCE's permanent graveyard directory without creating it."
  (unless (magnus-instance-p instance)
    (signal 'wrong-type-argument (list 'magnus-instance-p instance)))
  (magnus-forget-record-directory-for
   (magnus-instance-directory instance) (magnus-instance-id instance)))

(defun magnus-forget--read-record-at (root project-directory instance-id)
  "Read and validate INSTANCE-ID's forgotten record under PROJECT-DIRECTORY.
ROOT is the validated `magnus-forgotten-agents-directory'."
  (let* ((record-directory (expand-file-name instance-id project-directory))
         (record-file (expand-file-name "record.el" record-directory))
         record)
    (when (or (file-symlink-p root)
              (file-symlink-p project-directory)
              (file-symlink-p record-directory)
              (file-symlink-p record-file))
      (error "Forgotten-agent record uses a symlink: %s" record-file))
    (unless (and (file-directory-p record-directory)
                 (file-regular-p record-file))
      (error "Forgotten-agent record is unavailable for %s" instance-id))
    (with-temp-buffer
      (insert-file-contents record-file)
      (goto-char (point-min))
      (let ((read-eval nil))
        (setq record (read (current-buffer)))
        (condition-case err
            (progn
              (read (current-buffer))
              (error "Forgotten-agent record contains more than one form"))
          (end-of-file nil)
          (error (signal (car err) (cdr err))))))
    (unless (and (proper-list-p record)
                 (eq (plist-get record :schema-version)
                     magnus-forget--record-schema-version)
                 (equal (plist-get record :project-hash)
                        (file-name-nondirectory project-directory)))
      (error "Forgotten-agent record has invalid metadata"))
    (let* ((serialized (plist-get record :instance))
           (instance (magnus-persistence--deserialize-record serialized 1)))
      (unless (equal (magnus-instance-id instance) instance-id)
        (error "Forgotten-agent record identity mismatch for %s" instance-id))
      (plist-put (copy-sequence record) :instance instance))))

(defun magnus-forget-read-record (directory instance-id)
  "Read and validate INSTANCE-ID's forgotten record for DIRECTORY.
Signal when the record is missing, unsafe, corrupt, or belongs to another
identity.  This is a read-only history boundary; callers rendering optional
context should catch errors and degrade gracefully."
  (let ((root (directory-file-name
               (expand-file-name magnus-forgotten-agents-directory)))
        (project-directory
         (magnus-forget--project-record-directory directory)))
    (unless (magnus-instances-valid-id-p instance-id)
      (user-error "Invalid Magnus instance ID for graveyard path: %S"
                  instance-id))
    (magnus-forget--read-record-at root project-directory instance-id)))

(defun magnus-forget--read-predecessor-record (directory instance-id)
  "Read forgotten predecessor INSTANCE-ID, preferring DIRECTORY's bucket.
If the successor moved to another project via `magnus-process-chdir', locate
INSTANCE-ID in its original project bucket under
`magnus-forgotten-agents-directory'."
  (unless (magnus-instances-valid-id-p instance-id)
    (user-error "Invalid Magnus instance ID for graveyard path: %S"
                instance-id))
  (let* ((root (directory-file-name
                (expand-file-name magnus-forgotten-agents-directory)))
         (preferred (magnus-forget--project-record-directory directory))
         (preferred-record (expand-file-name instance-id preferred)))
    (cond
     ((or (file-symlink-p root)
          (file-symlink-p preferred)
          (magnus-forget--path-exists-p preferred-record))
      (magnus-forget--read-record-at root preferred instance-id))
     ((file-directory-p root)
      (let (found)
        (dolist (entry (directory-files root nil "\\`[^.]" t))
          (unless found
            (let* ((candidate-project (expand-file-name entry root))
                   (candidate-record
                    (expand-file-name instance-id candidate-project)))
              (when (and (not (file-symlink-p candidate-project))
                         (file-directory-p candidate-project)
                         (magnus-forget--path-exists-p candidate-record))
                (setq found
                      (magnus-forget--read-record-at
                       root candidate-project instance-id))))))
        (or found
            (error "Forgotten-agent record is unavailable for %s"
                   instance-id))))
     (t
      (error "Forgotten-agent record is unavailable for %s" instance-id)))))

(defun magnus-forget-predecessor-summary (instance)
  "Return INSTANCE's immediate forgotten predecessor summary, or nil."
  (unless (magnus-instance-p instance)
    (signal 'wrong-type-argument (list 'magnus-instance-p instance)))
  (when-let ((predecessor-id
              (magnus-instance-effective-predecessor-id instance)))
    (let* ((record
            (magnus-forget--read-predecessor-record
             (magnus-instance-directory instance) predecessor-id))
           (predecessor (plist-get record :instance)))
      (list :id predecessor-id
            :name (magnus-instance-name predecessor)
            :provider (or (magnus-instance-provider predecessor) 'claude)
            :forgotten-at (plist-get record :forgotten-at)))))

(defun magnus-forget-record-names (directory)
  "Return safely decoded historical agent names for project DIRECTORY.
Missing storage is an empty history.  Corrupt individual records are omitted
with a diagnostic so an old damaged archive cannot prevent a fresh launch."
  (let ((project-directory
         (magnus-forget--project-record-directory directory))
        names)
    (when (file-symlink-p project-directory)
      (error "Forgotten-agent project directory uses a symlink: %s"
             project-directory))
    (when (file-directory-p project-directory)
      (dolist (entry (directory-files project-directory nil "\\`[^.]" t))
        (when (magnus-instances-valid-id-p entry)
          (condition-case err
              (let* ((record (magnus-forget-read-record directory entry))
                     (instance (plist-get record :instance)))
                (when (magnus-instances-valid-name-p
                       (magnus-instance-name instance))
                  (push (magnus-instance-name instance) names)))
            (error
             (message "Magnus: skipped unreadable forgotten-agent record %s: %s"
                      entry (error-message-string err)))))))
    (delete-dups (nreverse names))))

(defun magnus-forget-predecessor-lineage (instance)
  "Return INSTANCE's forgotten predecessor chain, newest first.
Each element is the validated historical `magnus-instance' recorded by the
ordinary permanent-forget transaction.  Signal on a missing record or cycle."
  (unless (magnus-instance-p instance)
    (signal 'wrong-type-argument (list 'magnus-instance-p instance)))
  (let ((directory (magnus-instance-directory instance))
        (current (magnus-instance-effective-predecessor-id instance))
        (seen (make-hash-table :test #'equal))
        lineage)
    (while current
      (when (gethash current seen)
        (error "Forgotten-agent predecessor cycle at %s" current))
      (puthash current t seen)
      (let* ((record
              (magnus-forget--read-predecessor-record directory current))
             (predecessor (plist-get record :instance)))
        (push predecessor lineage)
        (setq directory (magnus-instance-directory predecessor)
              current
              (magnus-instance-effective-predecessor-id predecessor))))
    (nreverse lineage)))

(defun magnus-forget--path-exists-p (path)
  "Return non-nil when PATH exists or is a dangling symbolic link."
  (or (file-exists-p path) (file-symlink-p path)))

(defun magnus-forget--require-real-directory (path description)
  "Require existing PATH to be a local, non-symlink directory.
Missing paths are accepted for later creation.  DESCRIPTION names PATH in
diagnostics."
  (when (file-remote-p path)
    (user-error "%s may not be remote: %s" description path))
  (when (file-symlink-p path)
    (user-error "Refusing symlinked %s: %s" description path))
  (when (and (file-exists-p path) (not (file-directory-p path)))
    (user-error "%s is not a directory: %s" description path)))

(defun magnus-forget--open-review (instance)
  "Return a loaded open review whose author is INSTANCE, if any."
  (let ((id (magnus-instance-id instance)))
    (cl-find-if
     (lambda (review)
       (and (eq (magnus-review-lifecycle review) 'open)
            (equal (magnus-review-author-instance-id review) id)))
     (magnus-review-list))))

(defun magnus-forget--preflight-instance (instance seen-ids authorized)
  "Return a forgetting plan for exact current INSTANCE.
SEEN-IDS rejects duplicate batch members before any mutation."
  (unless (magnus-instance-p instance)
    (signal 'wrong-type-argument (list 'magnus-instance-p instance)))
  (let* ((id (magnus-instance-id instance))
         (name (magnus-instance-name instance))
         (directory (magnus-instance-directory instance)))
    (when (and (not (eq instance authorized))
               (fboundp 'magnus-migrate-active-p)
               (magnus-migrate-active-p instance))
      (user-error "Agent %s is reserved by an active migration" name))
    (unless (and (magnus-instances-valid-id-p id)
                 (magnus-instances-valid-name-p name))
      (user-error "Archived agent has an unsafe identity: %S / %S" id name))
    (when (gethash id seen-ids)
      (user-error "Archived agent %s appears more than once" name))
    (puthash id t seen-ids)
    (unless (eq (magnus-instances-get id) instance)
      (user-error "Archived agent %s is stale; refresh Magnus and retry" name))
    (unless (eq (magnus-instance-status instance) 'purged)
      (user-error "Archive %s before forgetting it" name))
    (when-let ((review (magnus-forget--open-review instance)))
      (user-error "Archive review by %s before forgetting %s"
                  (or (magnus-review-reviewer-name review) "its reviewer")
                  name))
    (unless (and (stringp directory) (file-name-absolute-p directory))
      (user-error "Agent %s has an invalid project directory: %S"
                  name directory))
    (when (file-remote-p directory)
      (user-error "Cannot forget an agent in a remote project: %s" directory))
    (let* ((source-home
            (magnus-onboarding-validate-agent-home instance t))
           (agents-directory
            (directory-file-name (file-name-directory source-home)))
           (staged-home
            (expand-file-name (format ".magnus-forget-%s" id)
                              agents-directory))
           (record-directory (magnus-forget-record-directory instance))
           (project-directory
            (directory-file-name (file-name-directory record-directory)))
           (graveyard-root
            (directory-file-name
             (expand-file-name magnus-forgotten-agents-directory))))
      (when (and (file-directory-p agents-directory)
                 (not (file-in-directory-p
                       (file-truename agents-directory)
                       (file-name-as-directory (file-truename directory)))))
        (user-error "Managed agent directory escapes its project: %s"
                    agents-directory))
      (when (magnus-forget--path-exists-p staged-home)
        (user-error "Agent-home staging path already exists: %s" staged-home))
      (magnus-forget--require-real-directory
       graveyard-root "forgotten-agent graveyard")
      (magnus-forget--require-real-directory
       project-directory "forgotten-agent project directory")
      (when (magnus-forget--path-exists-p record-directory)
        (user-error "Forgotten-agent record already exists: %s"
                    record-directory))
      (when (and (file-directory-p source-home)
                 (file-in-directory-p graveyard-root source-home))
        (user-error "Forgotten-agent graveyard may not be inside agent home: %s"
                    graveyard-root))
      (magnus-forget--make-plan
       :instance instance
       :source-home source-home
       :staged-home staged-home
       :record-directory record-directory
       :project-directory project-directory
       :home-present-p (file-directory-p source-home)))))

(defun magnus-forget--preflight (instances &optional authorized)
  "Preflight every member of INSTANCES and return transaction plans."
  (unless (proper-list-p instances)
    (signal 'wrong-type-argument (list 'proper-list-p instances)))
  (let ((seen-ids (make-hash-table :test #'equal)) plans)
    (dolist (instance instances (nreverse plans))
      (push (magnus-forget--preflight-instance instance seen-ids authorized) plans))))

(defun magnus-forget--validate-current (plans authorized)
  "Revalidate exact registry and review ownership for PLANS."
  (dolist (plan plans)
    (let* ((instance (magnus-forget--plan-instance plan))
           (id (magnus-instance-id instance)))
      (when (and (not (eq instance authorized))
                 (fboundp 'magnus-migrate-active-p)
                 (magnus-migrate-active-p instance))
        (user-error "Agent %s is reserved by an active migration"
                    (magnus-instance-name instance)))
      (unless (and (eq (magnus-instances-get id) instance)
                   (eq (magnus-instance-status instance) 'purged))
        (user-error "Archived agent %s changed during forgetting"
                    (magnus-instance-name instance)))
      (when-let ((review (magnus-forget--open-review instance)))
        (user-error "Archive review by %s before forgetting %s"
                    (or (magnus-review-reviewer-name review) "its reviewer")
                    (magnus-instance-name instance))))))

(defun magnus-forget--ensure-private-directory (directory)
  "Create real local DIRECTORY if needed and make it private."
  (magnus-forget--require-real-directory directory "graveyard directory")
  (unless (file-directory-p directory)
    (make-directory directory t))
  (set-file-modes directory #o700)
  directory)

(defun magnus-forget--write-record (plan file forgotten-at)
  "Write PLAN's readable recovery record to FILE at FORGOTTEN-AT."
  (let ((instance (magnus-forget--plan-instance plan)))
    (with-temp-file file
      (insert ";; Magnus forgotten-agent record - do not edit manually\n")
      (pp (list :schema-version magnus-forget--record-schema-version
                :forgotten-at forgotten-at
                :project-hash
                (file-name-nondirectory
                 (magnus-forget--plan-project-directory plan))
                :source-home (magnus-forget--plan-source-home plan)
                :home-present
                (and (magnus-forget--plan-home-present-p plan) t)
                :instance (magnus-instances-serialize instance))
          (current-buffer)))
    (set-file-modes file #o600)))

(defun magnus-forget--prepare-record (plan forgotten-at)
  "Copy PLAN's home and atomically publish its graveyard record."
  (let* ((project (magnus-forget--plan-project-directory plan))
         (root (directory-file-name (file-name-directory project)))
         (record (magnus-forget--plan-record-directory plan))
         temporary)
    (magnus-forget--ensure-private-directory root)
    (magnus-forget--ensure-private-directory project)
    (setq temporary
          (make-temp-file
           (expand-file-name
            (format ".%s-" (magnus-instance-id
                              (magnus-forget--plan-instance plan)))
            project)
           t))
    (set-file-modes temporary #o700)
    (unwind-protect
        (progn
          (if (magnus-forget--plan-home-present-p plan)
              (let ((source (magnus-forget--plan-source-home plan)))
                (when (file-symlink-p source)
                  (user-error "Agent home became a symlink: %s" source))
                (unless (file-directory-p source)
                  (user-error "Agent home disappeared while forgetting: %s"
                              source))
                (let ((copy-directory-create-symlink t))
                  (copy-directory
                   source (expand-file-name "home" temporary) t t t)))
            (when (magnus-forget--path-exists-p
                   (magnus-forget--plan-source-home plan))
              (user-error "Agent home appeared while forgetting: %s"
                          (magnus-forget--plan-source-home plan))))
          (magnus-forget--write-record
           plan (expand-file-name "record.el" temporary) forgotten-at)
          ;; TEMPORARY and RECORD share a parent, so this publication is an
          ;; atomic same-filesystem rename even when the project lives elsewhere.
          (let ((inhibit-quit t))
            (rename-file temporary record nil)
            (setq temporary nil)
            (setf (magnus-forget--plan-record-created-p plan) t)))
      (when (and temporary (file-exists-p temporary))
        (delete-directory temporary t)))))

(defun magnus-forget--move-home (plan)
  "Atomically hide PLAN's copied source home beside its original path."
  (let ((source (magnus-forget--plan-source-home plan))
        (staged (magnus-forget--plan-staged-home plan)))
    (when (magnus-forget--path-exists-p staged)
      (user-error "Agent-home staging path appeared during forgetting: %s"
                  staged))
    (if (magnus-forget--plan-home-present-p plan)
        (progn
          (when (file-symlink-p source)
            (user-error "Agent home became a symlink: %s" source))
          (unless (file-directory-p source)
            (user-error "Agent home disappeared while forgetting: %s" source))
          ;; SOURCE and STAGED are siblings, so this is atomic and cannot cross
          ;; a filesystem boundary.
          (let ((inhibit-quit t))
            (rename-file source staged nil)
            (setf (magnus-forget--plan-home-moved-p plan) t)))
      (when (magnus-forget--path-exists-p source)
        (user-error "Agent home appeared during forgetting: %s" source)))))

(defun magnus-forget--restore-homes (plans)
  "Restore moved homes in PLANS, returning non-nil on complete success."
  (let ((complete t))
    (dolist (plan (reverse plans))
      (when (magnus-forget--plan-home-moved-p plan)
        (let ((source (magnus-forget--plan-source-home plan))
              (staged (magnus-forget--plan-staged-home plan)))
          (condition-case err
              (progn
                (when (magnus-forget--path-exists-p source)
                  (error "Original home path was recreated: %s" source))
                (rename-file staged source nil)
                (setf (magnus-forget--plan-home-moved-p plan) nil))
            (error
             (setq complete nil)
             (message "Magnus: could not restore agent home %s: %s"
                      source (error-message-string err)))))))
    complete))

(defun magnus-forget--requarantine-homes (plans)
  "Re-hide every restored home in PLANS after an incomplete rollback.
Return non-nil only when every original home is back in its same-parent staging
path and every canonical project-home path is absent."
  (let ((complete t))
    (dolist (plan plans)
      (let ((source (magnus-forget--plan-source-home plan))
            (staged (magnus-forget--plan-staged-home plan)))
        (if (magnus-forget--plan-home-present-p plan)
            (cond
             ((magnus-forget--plan-home-moved-p plan)
              (unless (and (file-directory-p staged)
                           (not (magnus-forget--path-exists-p source)))
                (setq complete nil)))
             ((and (file-directory-p source)
                   (not (magnus-forget--path-exists-p staged)))
              (condition-case err
                  (progn
                    (rename-file source staged nil)
                    (setf (magnus-forget--plan-home-moved-p plan) t))
                (error
                 (setq complete nil)
                 (message "Magnus: could not re-hide agent home %s: %s"
                          source (error-message-string err)))))
             (t
              (setq complete nil)))
          (when (magnus-forget--path-exists-p source)
            (setq complete nil)))))
    complete))

(defun magnus-forget--remove-records (plans)
  "Remove graveyard records created for rolled-back PLANS.
Return non-nil only when every created record is absent afterwards."
  (let ((complete t))
    (dolist (plan plans)
      (when (magnus-forget--plan-record-created-p plan)
        (let ((record (magnus-forget--plan-record-directory plan)))
          (condition-case err
              (progn
                (cond
                 ((file-symlink-p record)
                  (delete-file record))
                 ((file-directory-p record)
                  (delete-directory record t))
                 ((file-exists-p record)
                  (error "Rolled-back record is not a directory: %s" record)))
                (setf (magnus-forget--plan-record-created-p plan) nil))
            (error
             (setq complete nil)
             (message "Magnus: could not remove rolled-back record %s: %s"
                      record (error-message-string err)))))))
    complete))

(defun magnus-forget--buffer-instance-id (variable)
  "Return durable instance ID held by buffer-local VARIABLE."
  (when (and (boundp variable) (local-variable-p variable))
    (let ((value (symbol-value variable)))
      (cond
       ((stringp value) value)
       ((magnus-instance-p value) (magnus-instance-id value))))))

(defun magnus-forget--close-instance-buffers (instance)
  "Close terminal and trace buffers owned by exact INSTANCE identity."
  (let ((id (magnus-instance-id instance)))
    (dolist (buffer (buffer-list))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (let ((terminal-owned
                 (or (equal id
                            (magnus-forget--buffer-instance-id
                             'magnus-process--instance-id))
                     (equal id
                            (magnus-forget--buffer-instance-id
                             'magnus-process--headless-instance))))
                (trace-owned
                 (equal id
                        (magnus-forget--buffer-instance-id
                         'magnus-trace--instance))))
            (cond
             (terminal-owned
              (when-let ((process (get-buffer-process buffer)))
                (magnus-terminal-release-process process))
              (magnus-terminal--discard-buffer buffer))
             (trace-owned
              (kill-buffer buffer)))))))))

(defun magnus-forget--post-commit (plans)
  "Release live resources and stale metadata for committed PLANS."
  (dolist (plan plans)
    (let* ((instance (magnus-forget--plan-instance plan))
           (id (magnus-instance-id instance))
           (name (magnus-instance-name instance))
           (directory (magnus-instance-directory instance)))
      (dolist
          (cleanup
           `(("staged project home"
              . ,(lambda ()
                   (let ((staged (magnus-forget--plan-staged-home plan)))
                     (when (file-symlink-p staged)
                       (error "Staged agent home became a symlink: %s" staged))
                     (when (file-directory-p staged)
                       (delete-directory staged t)))))
             ("background expertise job"
              . ,(lambda ()
                   (magnus-background-cancel (list 'expertise id))))
             ("attention state"
              . ,(lambda () (magnus-attention-forget-instance instance)))
             ("health state"
              . ,(lambda () (magnus-health-forget-instance instance)))
             ("coordination cache"
              . ,(lambda () (magnus-coord-forget-instance-state instance)))
             ("expertise index"
              . ,(lambda () (magnus--agents-index-remove directory name)))
             ("terminal and trace buffers"
              . ,(lambda () (magnus-forget--close-instance-buffers instance)))))
        (condition-case err
            (funcall (cdr cleanup))
          (error
           (message "Magnus: forgot %s but could not clean %s: %s"
                    name (car cleanup) (error-message-string err)))))))
  (dolist (directory
           (delete-dups
            (mapcar (lambda (plan)
                      (magnus-instance-directory
                       (magnus-forget--plan-instance plan)))
                    plans)))
    (condition-case err
        (magnus-coord-reconcile directory)
      (error
       (message "Magnus: could not reconcile coordination in %s: %s"
                directory (error-message-string err))))))

(defun magnus-forget--run-changed-hook ()
  "Notify instance observers without letting one observer abort cleanup."
  (run-hook-wrapped
   'magnus-instances-changed-hook
   (lambda (function)
     (condition-case err
         (funcall function)
       (error
        (message "Magnus: instance observer %s failed after forgetting: %s"
                 function (error-message-string err))))
     nil)))

(defun magnus-forget--registry-without (plans)
  "Return the current instance registry without identities in PLANS."
  (let ((forgotten-ids (make-hash-table :test #'equal)))
    (dolist (plan plans)
      (puthash (magnus-instance-id (magnus-forget--plan-instance plan))
               t forgotten-ids))
    (cl-remove-if
     (lambda (instance)
       (gethash (magnus-instance-id instance) forgotten-ids))
     magnus-instances)))

(defun magnus-forget--save-required ()
  "Persist the registry for a permanent-forget commit."
  (magnus-persistence-save)
  t)

(defun magnus-forget--validate-successor (predecessor successor)
  "Validate dormant SUCCESSOR metadata for exact PREDECESSOR."
  (unless (magnus-instance-p successor)
    (signal 'wrong-type-argument (list 'magnus-instance-p successor)))
  (let ((predecessor-id (magnus-instance-id predecessor))
        (successor-id (magnus-instance-id successor))
        (successor-name (magnus-instance-name successor)))
    (unless (and (magnus-instances-valid-id-p successor-id)
                 (magnus-instances-valid-name-p successor-name))
      (user-error "Successor has an unsafe identity: %S / %S"
                  successor-id successor-name))
    (when (or (equal successor-id predecessor-id)
              (equal successor-name (magnus-instance-name predecessor)))
      (user-error "Successor must have a fresh identity and name"))
    (unless (equal (magnus-instance-effective-predecessor-id successor)
                   predecessor-id)
      (user-error "Successor %s does not continue predecessor %s"
                  successor-name (magnus-instance-name predecessor)))
    (unless (and (symbolp (magnus-instance-provider successor))
                 (not (null (magnus-instance-provider successor))))
      (user-error "Successor %s has no confirmed provider"
                  successor-name))
    (unless (and (eq (magnus-instance-status successor) 'stopped)
                 (null (magnus-instance-buffer successor))
                 (null (magnus-instance-session-id successor)))
      (user-error "Successor %s must be a fresh stopped identity"
                  successor-name))
    (unless (magnus-instance-interactive-p successor)
      (user-error "Successor %s is not interactive" successor-name))
    (unless (and (stringp (magnus-instance-directory successor))
                 (file-name-absolute-p
                  (magnus-instance-directory successor))
                 (string=
                  (file-truename (magnus-instance-directory successor))
                  (file-truename (magnus-instance-directory predecessor))))
      (user-error "Successor %s does not belong to predecessor project"
                  successor-name)))
  successor)

(defun magnus-forget--validate-replacement-current
    (predecessor successor)
  "Validate exact replacement ownership at the commit boundary.
PREDECESSOR must remain current and SUCCESSOR must remain dormant outside the
live registry."
  (magnus-forget--validate-successor predecessor successor)
  (when (memq successor magnus-instances)
    (user-error "Successor %s is already in the live registry"
                (magnus-instance-name successor)))
  (dolist (current magnus-instances)
    (unless (eq current predecessor)
      (when (equal (magnus-instance-id current)
                   (magnus-instance-id successor))
        (user-error "Successor ID %s is already owned by another instance"
                    (magnus-instance-id successor)))
      (when (equal (magnus-instance-name current)
                   (magnus-instance-name successor))
        (user-error "Successor name %s is already owned by another instance"
                    (magnus-instance-name successor)))
      (when (equal (magnus-instance-effective-predecessor-id current)
                   (magnus-instance-id predecessor))
        (user-error "Predecessor %s already has a live successor"
                    (magnus-instance-name predecessor)))))
  successor)

(defun magnus-forget--rollback-batch (plans old-registry remaining-registry registry-mutated err)
  "Recover a failed batch removal and propagate ERR."
  (let ((homes-restored (magnus-forget--restore-homes plans))
        (registry-restored (not registry-mutated))
        fallback-committed)
    (if homes-restored
	(when registry-mutated
          (setq magnus-instances old-registry)
          (condition-case restore-error
              (progn
		(magnus-forget--save-required)
		(setq registry-restored t))
            (error
             (message "Magnus: could not persist registry rollback: %s"
                      (error-message-string restore-error)))))
      ;; Rollback can fail after restoring an earlier batch member.
      ;; Re-hide those successful restores before publishing the
      ;; terminal forget, or their homes would become dormant agents.
      (unless remaining-registry
	(setq remaining-registry
              (magnus-forget--registry-without plans)))
      (setq magnus-instances remaining-registry)
      (if (magnus-forget--requarantine-homes plans)
          (condition-case fallback-error
              (progn
		(magnus-forget--save-required)
		(magnus-forget--post-commit plans)
		(magnus-forget--run-changed-hook)
		(setq fallback-committed t))
            (error
             (message "Magnus: could not persist recovery state: %s"
                      (error-message-string fallback-error))))
	(message
         "Magnus: incomplete home rollback needs manual recovery; graveyard records retained")))
    (when (and homes-restored registry-restored)
      (magnus-forget--remove-records plans))
    (if fallback-committed
	;; Preserve the public error behavior while making the durable
	;; terminal outcome explicit to transactional callers.  ERR is
	;; retained verbatim as the second data item for diagnostics.
	(signal 'magnus-forget-committed
		(list (error-message-string err) err))
      (signal (car err) (cdr err)))))

(defun magnus-forget--transaction
    (instances &optional successor authorized commit-validator)
  "Forget INSTANCES, optionally replacing a single predecessor with SUCCESSOR.
Only exact AUTHORIZED may bypass an active migration reservation.
COMMIT-VALIDATOR is migration's optional final handoff proof."
  (let* ((plans (magnus-forget--preflight instances authorized))
         (forgotten-at (float-time))
         old-registry remaining-registry registry-mutated committed failure)
    (when plans
      (cl-flet ((validate ()
                  (magnus-forget--validate-current plans authorized)
                  (when successor
                    (magnus-forget--validate-replacement-current
                     (car instances) successor)
                    (when commit-validator (funcall commit-validator)))))
        (condition-case err
            (progn
              (dolist (plan plans)
                (magnus-forget--close-instance-buffers
                 (magnus-forget--plan-instance plan)))
              (validate)
              (dolist (plan plans)
                (magnus-forget--prepare-record plan forgotten-at))
              ;; Record writes may run file handlers; retain the batch's
              ;; ownership check before moving any canonical home.
              (validate)
              (dolist (plan plans)
                (magnus-forget--move-home plan))
              (validate)
              ;; Buffer callbacks can change unrelated entries.  Snapshot late.
              (setq old-registry magnus-instances
                    remaining-registry (magnus-forget--registry-without plans)
                    magnus-instances (if successor (cons successor remaining-registry)
                                       remaining-registry)
                    registry-mutated t)
              (let ((inhibit-quit t))
                (magnus-forget--save-required)
                (setq committed t)))
          ((error quit)
           (let ((inhibit-quit t))
             (cond
              (committed (setq failure err))
              (successor
               ;; Restore registry authority before fallible filesystem work.
               ;; Never publish the child as a fallback for a failed replacement.
               (when registry-mutated (setq magnus-instances old-registry))
               (if (and (magnus-forget--restore-homes plans)
                        (magnus-forget--remove-records plans))
                   (signal (car err) (cdr err))
                 (signal 'magnus-forget-rollback-incomplete
                         (list (error-message-string err) err))))
              (t (magnus-forget--rollback-batch
                  plans old-registry remaining-registry registry-mutated err)))))))
      (condition-case err
          (let ((inhibit-quit t))
            (magnus-forget--post-commit plans)
            (magnus-forget--run-changed-hook))
        ((error quit)
         (when failure (message "Magnus: committed cleanup also failed: %s"
                                (error-message-string err)))
         (unless failure (setq failure err))))
      (when failure
        (signal 'magnus-forget-committed
                (list (error-message-string failure) failure))))
    (if successor successor (length plans))))

(cl-defun magnus-forget-replace-archived-instance
    (predecessor successor &key migration-token commit-validator)
  "Atomically replace archived PREDECESSOR with dormant SUCCESSOR.

SUCCESSOR must not yet appear in `magnus-instances'.  It must have a fresh
identity, exactly PREDECESSOR as its immutable predecessor, and no provider
session or runtime.  Provider startup happens only after this durable swap.

MIGRATION-TOKEN is an internal one-use capability bound to this exact
predecessor and successor.  Ordinary callers must leave it nil.
COMMIT-VALIDATOR is an internal migration-only handoff proof run at each
transaction ownership boundary.  Ordinary callers must leave it nil.

The predecessor home and graveyard record use the ordinary permanent-forget
transaction.  A failed save keeps the predecessor authoritative and attempts
to restore its home.  An incomplete home restore signals
`magnus-forget-rollback-incomplete' and retains recovery evidence.  Post-commit
cleanup failures signal `magnus-forget-committed'; they never resurrect the
predecessor.  Return SUCCESSOR after a clean commit."
  (unless (magnus-instance-p predecessor)
    (signal 'wrong-type-argument (list 'magnus-instance-p predecessor)))
  (magnus-forget--validate-successor predecessor successor)
  (let* ((migration-active
          (and (fboundp 'magnus-migrate-active-p)
               (magnus-migrate-active-p predecessor)))
         (migration-authorized
          (and migration-active
               migration-token
               (fboundp 'magnus-migrate--claim-replacement)
               (magnus-migrate--claim-replacement
                predecessor successor migration-token))))
    (when (and migration-active (not migration-authorized))
      (user-error
       "Agent %s is reserved for a different migration successor"
       (magnus-instance-name predecessor)))
    (when (and migration-token (not migration-active))
      (user-error "Migration replacement authorization is no longer active"))
    (when (and commit-validator (not migration-authorized))
      (user-error "A replacement commit validator requires migration authority"))
    (magnus-forget--transaction
     (list predecessor) successor (and migration-authorized predecessor)
     commit-validator)))

(defun magnus-forget-archived-instances (instances)
  "Permanently forget exact current archived INSTANCES and return their count.
Every candidate is preflighted before any mutation.  Each project identity
home is copied to `magnus-forgotten-agents-directory' before its original is
hidden with an atomic same-parent rename.  The registry is replaced and saved
once for the whole batch; a failed save restores both registry and homes."
  ;; Preserve reservation error precedence even for a mixed invalid batch.
  (unless (proper-list-p instances)
    (signal 'wrong-type-argument (list 'proper-list-p instances)))
  (dolist (instance instances)
    (when (and (magnus-instance-p instance)
               (fboundp 'magnus-migrate-active-p)
               (magnus-migrate-active-p instance))
      (user-error "Agent %s is reserved by an active migration"
                  (magnus-instance-name instance))))
  (magnus-forget--transaction instances))

(provide 'magnus-forget)
;;; magnus-forget.el ends here
