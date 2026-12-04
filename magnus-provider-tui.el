;;; magnus-provider-tui.el --- Shared native-TUI substrate for Magnus providers -*- lexical-binding: t -*-

;; Copyright (C) 2026 Hrishikesh S
;; Author: Hrishikesh S <hrish2006@gmail.com>
;; Version: 0.1.0
;; URL: https://github.com/hrishikeshs/magnus
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Shared interactive vterm lifecycle, rollback, delivery serialization, and
;; onboarding helpers for external native-TUI providers (such as Codex and
;; Antigravity).  Each provider supplies a small SPEC plist describing its
;; label, executable prefix, command builder, and optional session capture.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'magnus-instances)
(require 'magnus-onboarding)
(require 'magnus-terminal)

(declare-function magnus-status-refresh "magnus-status")
(declare-function vterm-send-key "vterm" (key &optional shift meta ctrl))
(declare-function vterm-send-return "vterm" ())
(declare-function vterm-send-string "vterm" (string &optional paste-p))
(defvar magnus-buffer-name)
(defvar magnus-process-ready-hook nil)
(defvar magnus-process--instance-id nil)
(defvar magnus-process--transaction-runtime-buffer nil)

(defun magnus-provider-tui--prop (spec suffix)
  "Return the process-property symbol for SPEC and SUFFIX."
  (intern (format "magnus-%s-%s" (plist-get spec :prefix) suffix)))

(defun magnus-provider-tui-process (instance)
  "Return INSTANCE's live vterm process, or nil."
  (when-let ((buffer (magnus-instance-buffer instance)))
    (and (buffer-live-p buffer)
         (let ((process (get-buffer-process buffer)))
           (and (process-live-p process) process)))))

(defun magnus-provider-tui-current-process-p (process instance)
  "Return non-nil when PROCESS is INSTANCE's current live terminal."
  (eq process (magnus-provider-tui-process instance)))

(defun magnus-provider-tui-cancel-timer (process property)
  "Cancel PROCESS timer stored under PROPERTY, if any."
  (when-let ((timer (process-get process property)))
    (cancel-timer timer)
    (process-put process property nil)))

(defun magnus-provider-tui-read-json-line ()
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
     ;; JSONL records may be observed before the provider finishes flushing.
     nil)))

(defun magnus-provider-tui-launch-marker (instance)
  "Return a unique session-correlation marker for INSTANCE."
  (concat "magnus-session-marker:"
          (secure-hash
           'sha256
           (format "%s:%s:%s" (magnus-instance-id instance)
                   (float-time) (random)))))

(defun magnus-provider-tui-onboarding-prompt
    (instance initial-message marker &optional extra-label extra-instructions)
  "Build first-turn onboarding for INSTANCE, INITIAL-MESSAGE, and MARKER.
When EXTRA-INSTRUCTIONS is non-nil, append it under EXTRA-LABEL."
  (concat
   (magnus-onboarding-prompt instance)
   (when extra-instructions
     (concat (format "\n\n%s-specific developer instructions:\n"
                     (or extra-label "Provider"))
             extra-instructions))
   (if initial-message
       (concat "\n\nInitial task from the user:\n" initial-message)
     (concat "\n\nNo separate task was supplied. Complete your orientation, "
             "report that you are ready, and then wait for the user."))
   "\n\nInternal Magnus session marker: " marker
   ". Leave this marker in the session history; do not repeat it in replies."))

(defun magnus-provider-tui-setup-sentinel (spec instance buffer)
  "Track INSTANCE's interactive process for SPEC in BUFFER."
  (let ((inst-prop (magnus-provider-tui--prop spec "instance"))
        (cap-prop (magnus-provider-tui--prop spec "capture-timer"))
        (ready-prop (magnus-provider-tui--prop spec "ready-timer")))
    (when-let ((process (get-buffer-process buffer)))
      (process-put process inst-prop instance)
      (set-process-sentinel
       process
       (lambda (terminal _event)
         (unless (process-live-p terminal)
           (dolist (property (list cap-prop ready-prop))
             (magnus-provider-tui-cancel-timer terminal property))
           (magnus-terminal-release-process terminal)
           (let ((current (and (buffer-live-p buffer)
                               (get-buffer-process buffer))))
             (when (and (eq buffer (magnus-instance-buffer instance))
                        (or (null current) (eq terminal current)))
               (unless (eq (magnus-instance-status instance) 'purged)
                 (magnus-instances-update instance :status 'stopped))
               (when (and (boundp 'magnus-buffer-name)
                          (get-buffer magnus-buffer-name))
                 (magnus-status-refresh))))))))))

(defun magnus-provider-tui-rollback-spawn
    (spec instance buffer process command-timer submit-timer)
  "Roll back one failed TUI launch for SPEC and INSTANCE.
BUFFER and PROCESS are the exact runtime allocated by this launch.
Never detach or kill a replacement process that has since claimed BUFFER."
  (let ((label (plist-get spec :label))
        (cap-prop (magnus-provider-tui--prop spec "capture-timer"))
        (ready-prop (magnus-provider-tui--prop spec "ready-timer")))
    (dolist (timer (list command-timer submit-timer))
      (when (timerp timer)
        (cancel-timer timer)))
    (when (processp process)
      (dolist (property (list cap-prop ready-prop))
        (ignore-errors (magnus-provider-tui-cancel-timer process property)))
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
           (message "Magnus: %s startup rollback hook failed for %s: %s"
                    label (magnus-instance-name instance)
                    (error-message-string err)))))
      (when (processp process)
        (ignore-errors (set-process-query-on-exit-flag process nil))
        (when (process-live-p process)
          (ignore-errors (delete-process process))))
      (when (and (buffer-live-p buffer)
                 (let ((attached (get-buffer-process buffer)))
                   (or (null attached) (eq attached process))))
        (ignore-errors (kill-buffer buffer))))))

(defun magnus-provider-tui-delivery-ready-p (spec process)
  "Return non-nil when PROCESS for SPEC accepts automated composer input."
  (process-get process (magnus-provider-tui--prop spec "ready")))

(defun magnus-provider-tui-maybe-run-ready-hook (spec process)
  "Run PROCESS's deferred ready hook for SPEC once earlier input has drained."
  (let* ((inst-prop (magnus-provider-tui--prop spec "instance"))
         (ready-prop (magnus-provider-tui--prop spec "ready"))
         (pending-prop (magnus-provider-tui--prop spec "ready-hook-pending"))
         (instance (process-get process inst-prop)))
    (when (and (process-get process pending-prop)
               (process-get process ready-prop)
               (magnus-terminal-delivery-idle-p process)
               (magnus-provider-tui-current-process-p process instance))
      (process-put process pending-prop nil)
      (condition-case err
          (run-hook-with-args 'magnus-process-ready-hook instance)
        (error
         (message "Magnus: process-ready hook failed for %s: %s"
                  (magnus-instance-name instance)
                  (error-message-string err)))))))

(defun magnus-provider-tui-spawn (spec instance prompt &optional watch-fn)
  "Launch INSTANCE's native TUI for SPEC with optional PROMPT.
When WATCH-FN is non-nil, call `(funcall WATCH-FN PROCESS INSTANCE)' after
setting up the sentinel."
  (let* ((prefix (plist-get spec :prefix))
         (label (plist-get spec :label))
         (buffer-name (format "*%s:%s*" prefix (magnus-instance-name instance)))
         (default-directory (magnus-instance-directory instance))
         (command (funcall (plist-get spec :tui-command-fn) instance prompt))
         (ready-timer-prop (magnus-provider-tui--prop spec "ready-timer"))
         (ready-prop (magnus-provider-tui--prop spec "ready"))
         (pending-prop (magnus-provider-tui--prop spec "ready-hook-pending"))
         (local-var (plist-get spec :buffer-instance-var))
         (sentinel-fn (or (plist-get spec :sentinel-fn)
                          (lambda (inst buf)
                            (magnus-provider-tui-setup-sentinel spec inst buf))))
         buffer process command-timer submit-timer started)
    (unwind-protect
        (progn
          (setq buffer (magnus-terminal-create-buffer buffer-name))
          (setq process (get-buffer-process buffer))
          (when (and (consp magnus-process--transaction-runtime-buffer)
                     (null (car magnus-process--transaction-runtime-buffer)))
            (setcar magnus-process--transaction-runtime-buffer
                    (cons buffer process)))
          (unless (process-live-p process)
            (user-error "Could not start a vterm for %s instance `%s'"
                        label (magnus-instance-name instance)))
          (with-current-buffer buffer
            (when local-var
              (set (make-local-variable local-var) instance))
            (setq-local magnus-process--instance-id
                        (magnus-instance-id instance)))
          (magnus-instances-update instance :buffer buffer :status 'running)
          (funcall sentinel-fn instance buffer)
          (when watch-fn
            (funcall watch-fn process instance))
          (setq command-timer
                (run-with-timer
                 0.1 nil
                 (lambda ()
                   (when (magnus-provider-tui-current-process-p process instance)
                     (with-current-buffer buffer
                       (vterm-send-string command))))))
          (setq submit-timer
                (run-with-timer
                 0.5 nil
                 (lambda ()
                   (when (magnus-provider-tui-current-process-p process instance)
                     (with-current-buffer buffer
                       (vterm-send-return))
                     (process-put
                      process ready-timer-prop
                      (run-with-timer
                       (funcall (plist-get spec :ready-delay-fn)) nil
                       (lambda ()
                         (when (magnus-provider-tui-current-process-p
                                process instance)
                           (process-put process ready-timer-prop nil)
                           (process-put process ready-prop t)
                           (process-put process pending-prop t)
                           (magnus-terminal-drain process)
                           (magnus-provider-tui-maybe-run-ready-hook
                            spec process)))))))))
          (when (and (boundp 'magnus-buffer-name)
                     (get-buffer magnus-buffer-name))
            (magnus-status-refresh))
          (setq started t)
          buffer)
      (unless started
        (magnus-provider-tui-rollback-spawn
         spec instance buffer process command-timer submit-timer)))))

(defun magnus-provider-tui-start
    (spec instance &optional initial-message fresh-launch-fn)
  "Start or resume native-TUI INSTANCE for SPEC with optional INITIAL-MESSAGE.
FRESH-LAUNCH-FN is called with INSTANCE and INITIAL-MESSAGE when
INSTANCE has no captured `:session-id'."
  (let ((label (plist-get spec :label))
        (spawn-fn (or (plist-get spec :spawn-fn)
                      (lambda (inst prompt)
                        (magnus-provider-tui-spawn spec inst prompt)))))
    (when (magnus-provider-tui-running-p instance)
      (user-error "%s instance `%s' is already running"
                  label (magnus-instance-name instance)))
    (let* ((prefix (funcall (plist-get spec :command-prefix-fn)))
           (program (car prefix)))
      (unless (or (executable-find program)
                  (and (file-name-absolute-p program)
                       (file-executable-p program)))
        (user-error "Cannot find %s executable: %s" label program)))
    (when-let ((old-buffer (magnus-instance-buffer instance)))
      (when (buffer-live-p old-buffer)
        (magnus-terminal--discard-buffer old-buffer)))
    (unless (and (null (magnus-instance-buffer instance))
                 (eq (magnus-instance-status instance) 'stopped))
      (magnus-instances-update instance :buffer nil :status 'stopped))
    (if (magnus-instance-session-id instance)
        (funcall spawn-fn instance initial-message)
      (funcall fresh-launch-fn instance initial-message))))

(defun magnus-provider-tui-send (spec instance text &optional accepted scope)
  "Queue TEXT for serialized delivery through INSTANCE's native TUI for SPEC.
ACCEPTED is called once paste and Return reach vterm.  SCOPE defaults to SPEC's
`:scope'."
  (let ((process (magnus-provider-tui-process instance))
        (ready-fn (or (plist-get spec :ready-p-fn)
                      (lambda (proc)
                        (magnus-provider-tui-delivery-ready-p spec proc)))))
    (unless process
      (user-error "%s instance `%s' is not running"
                  (plist-get spec :label) (magnus-instance-name instance)))
    (magnus-terminal-submit
     instance text accepted
     :ready-p ready-fn
     :settle-delay 0.1
     :idle (lambda (proc)
             (magnus-provider-tui-maybe-run-ready-hook spec proc))
     :scope (or scope (plist-get spec :scope)))))

(defun magnus-provider-tui-try-send (spec instance text &optional accepted)
  "Try to submit ephemeral TEXT to INSTANCE for SPEC without pre-queuing it.
ACCEPTED is called once input reaches vterm."
  (let ((process (magnus-provider-tui-process instance))
        (ready-fn (or (plist-get spec :ready-p-fn)
                      (lambda (proc)
                        (magnus-provider-tui-delivery-ready-p spec proc)))))
    (unless process
      (user-error "%s instance `%s' is not running"
                  (plist-get spec :label) (magnus-instance-name instance)))
    (magnus-terminal-try-submit
     instance text
     :ready-p ready-fn
     :settle-delay 0.1
     :accepted accepted
     :idle (lambda (proc)
             (magnus-provider-tui-maybe-run-ready-hook spec proc)))))

(defun magnus-provider-tui-interrupt (spec instance)
  "Interrupt native-TUI INSTANCE for SPEC via `C-c'."
  (let ((buffer (magnus-instance-buffer instance)))
    (unless (magnus-provider-tui-process instance)
      (user-error "%s instance `%s' is not running"
                  (plist-get spec :label) (magnus-instance-name instance)))
    (with-current-buffer buffer
      (vterm-send-key "C-c"))))

(defun magnus-provider-tui-finish-stop (instance buffer process force)
  "Finish stopping INSTANCE's captured BUFFER and exact PROCESS.
FORCE kills immediately; a replacement process claiming BUFFER is untouched."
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

(defun magnus-provider-tui-stop (instance &optional force pre-stop-fn)
  "Stop native-TUI INSTANCE.
When PRE-STOP-FN is non-nil, call `(funcall PRE-STOP-FN PROCESS)' first while
INSTANCE still has a live process.  FORCE kills immediately."
  (let* ((buffer (magnus-instance-buffer instance))
         (process (magnus-provider-tui-process instance)))
    (when (and process pre-stop-fn)
      (funcall pre-stop-fn process))
    (unless (eq (magnus-instance-status instance) 'purged)
      (magnus-instances-update instance :status 'stopped))
    (if (and (buffer-live-p buffer) (process-live-p process))
        (if force
            (magnus-provider-tui-finish-stop instance buffer process t)
          (with-current-buffer buffer
            (vterm-send-key "C-c"))
          (run-with-timer 0.5 nil
                          #'magnus-provider-tui-finish-stop
                          instance buffer process nil))
      (magnus-provider-tui-finish-stop instance buffer process force))))

(defun magnus-provider-tui-running-p (instance)
  "Return non-nil when native-TUI INSTANCE has a live terminal process."
  (and (magnus-provider-tui-process instance) t))

(defun magnus-provider-tui-switch-to (instance start-fn)
  "Switch to native-TUI INSTANCE, calling START-FN if it is not running."
  (unless (magnus-provider-tui-running-p instance)
    (funcall start-fn instance))
  (pop-to-buffer (magnus-instance-buffer instance)))

(provide 'magnus-provider-tui)
;;; magnus-provider-tui.el ends here
