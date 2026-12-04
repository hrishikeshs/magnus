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
;; then normalizes their stream-json events via `magnus-headless'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'magnus-environment)
(require 'magnus-headless)
(require 'magnus-provider)

(defvar magnus-claude-executable "claude"
  "Claude Code executable or command prefix.")

(defconst magnus-claude-review-tools "Read,Glob,Grep"
  "Claude tools visible to a non-interactive reviewer.")

(defconst magnus-claude-review-allowed-tools
  (mapconcat #'identity '("Read" "Glob" "Grep") ",")
  "Read/search operations preapproved for a Claude reviewer.")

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
         (model (magnus-headless-option-string (plist-get request :model)))
         (effort (magnus-headless-option-string (plist-get request :effort)))
         (evidence-directory (plist-get request :evidence-directory))
         (name (magnus-headless-option-string (plist-get request :name)))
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
     :environment (magnus-claude--headless-environment)
     :decoder #'magnus-claude-headless-decode-event
     :success-requires '(terminal structured-result)
     :session-id resumed-session
     :candidate-session-id (unless resumed-session session-id)
     :name (and name (format "magnus-claude-review-%s" name)))))

(defun magnus-claude-headless-agent-spec (request)
  "Return a Claude fire-and-forget agent specification for REQUEST."
  (let ((allowed-tools (plist-get request :allowed-tools))
        (model (magnus-headless-option-string (plist-get request :model)))
        (name (magnus-headless-option-string (plist-get request :name)))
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

(defun magnus-claude-headless-decode-event (event request)
  "Normalize one Claude stream-json EVENT for REQUEST."
  (magnus-headless-decode-stream-json 'claude "Claude" event request))

(magnus-provider-register
 'claude
 '((headless-spec . magnus-claude-headless-spec)))

(provide 'magnus-provider-claude)
;;; magnus-provider-claude.el ends here
