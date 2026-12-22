;;; magnus-provider-agy-tests.el --- Antigravity provider tests -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'magnus)
(require 'magnus-instances)
(require 'magnus-provider)
(require 'magnus-provider-agy)
(require 'magnus-trace)

(defun magnus-test--write-agy-transcript (home conv-id records)
  "Write an Antigravity transcript under HOME for CONV-ID containing RECORDS."
  (let* ((dir (expand-file-name
               (concat "brain/" conv-id "/.system_generated/logs")
               home))
         (file (expand-file-name "transcript.jsonl" dir)))
    (make-directory dir t)
    (with-temp-file file
      (dolist (rec records)
        (insert (json-encode rec) "\n")))
    file))

(ert-deftest magnus-agy-registers-full-provider-contract ()
  (dolist (op '(start resume send try-send interrupt stop running-p
                      switch-to trace-file trace-entry headless-spec))
    (should (magnus-provider-symbol-operation-p 'agy op))))

(ert-deftest magnus-agy-round-trips-instance-state ()
  (let* ((instance (magnus-instances-create "/tmp" "neon-owl" 'agy))
         (restored (magnus-instances-deserialize
                    (magnus-instances-serialize instance))))
    (should (eq (magnus-instance-provider restored) 'agy))
    (should (magnus-provider-external-p restored))))

(ert-deftest magnus-agy-builds-tui-commands-for-fresh-and-resumed-sessions ()
  (let ((magnus-agy-executable "agy --model gemini-4-neon")
        (fresh (magnus-instances-create "/tmp/project" "neon-owl" 'agy))
        (resumed (magnus-instances-create "/tmp/project" "neon-owl" 'agy)))
    (setf (magnus-instance-session-id resumed) "conv-123")
    (let ((fresh-cmd (magnus-agy--tui-command fresh "--leading-dash prompt"))
          (resumed-cmd (magnus-agy--tui-command resumed nil)))
      (should (string-match-p "^exec agy --model gemini-4-neon " fresh-cmd))
      (should (string-search
               (shell-quote-argument "--prompt-interactive=--leading-dash prompt")
               fresh-cmd))
      (should-not (string-search "--resume" fresh-cmd))
      (should (string-search "--resume conv-123" resumed-cmd))
      (should-not (string-search "--prompt-interactive" resumed-cmd)))))

(ert-deftest magnus-agy-discovers-new-conversation-by-marker ()
  (let* ((home (make-temp-file "magnus-agy-home-" t))
         (magnus-agy-home home))
    (unwind-protect
        (progn
          (magnus-test--write-agy-transcript
           home "existing-conv"
           '(((type . "USER_INPUT")
              (content . "<USER_REQUEST>\nold task\n</USER_REQUEST>"))))
          (let ((ids-before (magnus-agy--conversation-directories)))
            (magnus-test--write-agy-transcript
             home "new-conv-uuid"
             '(((type . "USER_INPUT")
                (created_at . "2026-12-04T06:00:00Z")
                (content . "<USER_REQUEST>\nHello\nInternal Magnus session marker: magnus-session-marker:abc123\n</USER_REQUEST>"))))
            (should (equal (magnus-agy--find-session-id
                            "magnus-session-marker:abc123" ids-before)
                           "new-conv-uuid"))
            (should-not (magnus-agy--find-session-id
                         "magnus-session-marker:other" ids-before))))
      (delete-directory home t))))

(ert-deftest magnus-agy-normalizes-trace-entries-with-thinking-and-text ()
  (let* ((home (make-temp-file "magnus-agy-trace-" t))
         (magnus-agy-home home)
         (instance (magnus-instances-create "/tmp" "neon-owl" 'agy)))
    (unwind-protect
        (progn
          (setf (magnus-instance-session-id instance) "trace-conv")
          (let ((file (magnus-test--write-agy-transcript
                       home "trace-conv"
                       '(((type . "USER_INPUT")
                          (created_at . "2026-12-04T06:00:00Z")
                          (content . "<USER_REQUEST>\nFix bug\n</USER_REQUEST>\n<ADDITIONAL_METADATA>\ntime\n</ADDITIONAL_METADATA>"))))))
            (should (equal (magnus-agy-trace-file instance) file)))
          (let ((user-entry
                 (magnus-agy-trace-entry
                  instance
                  '((type . "USER_INPUT")
                    (created_at . "2026-12-04T06:00:00Z")
                    (content . "<USER_REQUEST>\nFix bug\n</USER_REQUEST>\n<ADDITIONAL_METADATA>\ntime\n</ADDITIONAL_METADATA>"))))
                (assistant-entry
                 (magnus-agy-trace-entry
                  instance
                  '((type . "PLANNER_RESPONSE")
                    (created_at . "2026-12-04T06:00:02Z")
                    (thinking . "Inspecting parser first.")
                    (content . "Found the issue in parser.el."))))
                (tool-entry
                 (magnus-agy-trace-entry
                  instance
                  '((type . "GENERIC")
                    (content . "raw tool stdout")))))
            (should (equal (alist-get 'type user-entry) "user"))
            (should (equal (alist-get 'content (alist-get 'message user-entry))
                           "Fix bug"))
            (should (equal (alist-get 'type assistant-entry) "assistant"))
            (let ((blocks (alist-get 'content
                                     (alist-get 'message assistant-entry))))
              (should (vectorp blocks))
              (should (= (length blocks) 2))
              (should (equal (alist-get 'type (aref blocks 0)) "thinking"))
              (should (equal (alist-get 'thinking (aref blocks 0))
                             "Inspecting parser first."))
              (should (equal (alist-get 'type (aref blocks 1)) "text"))
              (should (equal (alist-get 'text (aref blocks 1))
                             "Found the issue in parser.el.")))
            (should-not tool-entry)))
      (delete-directory home t))))

(ert-deftest magnus-agy-builds-headless-review-spec-and-decodes-stream-json ()
  (let* ((magnus-agy-executable "agy")
         (process-environment
          (append '("GOOGLE_CLOUD_PROJECT=my-proj"
                    "ANTHROPIC_API_KEY=secret"
                    "OPENAI_API_KEY=secret2"
                    "CLAUDECODE=1")
                  process-environment))
         (request '(:purpose review
                    :schema-file "/tmp/review-schema.json"
                    :model "gemini-4-neon"
                    :effort high
                    :evidence-directory "/tmp/evidence"
                    :session-id "conv-prev"
                    :prompt "Review HEAD~1..HEAD"))
         (spec (magnus-agy-headless-spec request))
         (cmd (plist-get spec :command))
         (env (plist-get spec :environment)))
    (should (equal (car cmd) "agy"))
    (should (member "--output-format" cmd))
    (should (member "stream-json" cmd))
    (should (member "--mode" cmd))
    (should (member "plan" cmd))
    (should (member "--json-schema" cmd))
    (should (member "/tmp/review-schema.json" cmd))
    (should (member "--resume" cmd))
    (should (member "conv-prev" cmd))
    (should (member "--print=Review HEAD~1..HEAD" cmd))
    (should (cl-find-if (lambda (e) (string-prefix-p "GOOGLE_CLOUD_PROJECT=" e)) env))
    (should-not (cl-find-if (lambda (e) (string-prefix-p "ANTHROPIC_" e)) env))
    (should-not (cl-find-if (lambda (e) (string-prefix-p "OPENAI_" e)) env))
    (should-not (cl-find-if (lambda (e) (string-prefix-p "CLAUDECODE=" e)) env))
    ;; Decode init, assistant, and terminal structured result events
    (let ((init (magnus-agy-headless-decode-event
                 '((type . "system") (subtype . "init") (session_id . "conv-new"))
                 request))
          (asst (magnus-agy-headless-decode-event
                 '((type . "assistant")
                   (message . ((content . [((type . "text") (text . "Checking diff"))]))))
                 request))
          (done (magnus-agy-headless-decode-event
                 '((type . "result")
                   (subtype . "success")
                   (session_id . "conv-new")
                   (cost_usd . 0.02)
                   (response . "{\"verdict\":\"approve\",\"findings\":[]}"))
                 request)))
      (should (equal (plist-get init :session-id) "conv-new"))
      (should (equal (plist-get asst :text) "Checking diff"))
      (should (plist-get done :terminal))
      (should (= (plist-get done :cost-usd) 0.02))
      (should (equal (alist-get 'verdict (plist-get done :structured-result))
                     "approve"))
      (should-not (plist-get done :error)))))

(ert-deftest magnus-agy-detects-trusted-workspaces-and-nudges-after-approval ()
  (let* ((home (make-temp-file "magnus-agy-trust-" t))
         (repo (make-temp-file "magnus-agy-repo-" t))
         (other (make-temp-file "magnus-agy-other-" t))
         (settings (expand-file-name "settings.json" home))
         (magnus-agy-home home)
         (instance (magnus-instances-create repo "bright-lynx" 'agy))
         (sent nil)
         (fake-proc (start-process "magnus-agy-fake" nil "sleep" "5")))
    (unwind-protect
        (progn
          ;; Missing settings.json -> untrusted, read-only (does not create file).
          (should-not (magnus-agy--workspace-trusted-p repo))
          (should-not (file-exists-p settings))

          ;; Other directory trusted, target repo still untrusted.
          (with-temp-file settings
            (insert (json-encode `((trustedWorkspaces . [,other])))))
          (should (magnus-agy--workspace-trusted-p other))
          (should-not (magnus-agy--workspace-trusted-p repo))

          ;; Start watching read-only; polling before approval sends nothing.
          (cl-letf (((symbol-function 'magnus-provider-tui-current-process-p)
                     (lambda (proc inst)
                       (and (eq proc fake-proc) (eq inst instance))))
                    ((symbol-function 'magnus-agy-send)
                     (lambda (inst text &rest _rest)
                       (push (cons inst text) sent))))
            (magnus-agy--watch-for-workspace-trust fake-proc instance)
            (should (timerp (process-get fake-proc 'magnus-agy-trust-timer)))
            (magnus-agy--poll-workspace-trust fake-proc)
            (should (null sent))

            ;; Simulate user approving workspace trust in Antigravity (updating settings.json
            ;; with a bumped mtime so the mtime cache invalidates deterministically).
            (with-temp-file settings
              (insert (json-encode `((trustedWorkspaces . [,other ,repo])))))
            (set-file-times settings (time-add (current-time) 5))
            (should (magnus-agy--workspace-trusted-p repo))

            ;; Poll detects approval, sends one post-trust nudge, and cancels watcher.
            (magnus-agy--poll-workspace-trust fake-proc)
            (should (= (length sent) 1))
            (should (eq (caar sent) instance))
            (should (string-search repo (cdar sent)))
            (should (string-search "Workspace trust" (cdar sent)))
            (should-not (process-get fake-proc 'magnus-agy-trust-timer))

            ;; Subsequent poll after cleanup is a no-op (never double-nudges).
            (magnus-agy--poll-workspace-trust fake-proc)
            (should (= (length sent) 1))))
      (ignore-errors (magnus-agy--finish-trust-watch fake-proc))
      (ignore-errors (delete-process fake-proc))
      (delete-directory home t)
      (delete-directory repo t)
      (delete-directory other t))))

(ert-deftest magnus-agy-start-adds-trust-guidance-only-when-untrusted ()
  (let* ((home (make-temp-file "magnus-agy-start-" t))
         (repo (make-temp-file "magnus-agy-start-repo-" t))
         (settings (expand-file-name "settings.json" home))
         (magnus-agy-home home)
         (magnus-agy-executable "agy")
         (prompts nil)
         (watch-calls 0))
    (unwind-protect
        (cl-letf (((symbol-function 'executable-find) (lambda (_) "/usr/bin/agy"))
                  ((symbol-function 'magnus-provider-tui-running-p) (lambda (_) nil))
                  ((symbol-function 'magnus-instances-update) (lambda (&rest _) nil))
                  ((symbol-function 'magnus-agy--watch-for-session) (lambda (&rest _) nil))
                  ((symbol-function 'magnus-agy--watch-for-workspace-trust)
                   (lambda (&rest _) (setq watch-calls (1+ watch-calls))))
                  ((symbol-function 'magnus-provider-tui-spawn)
                   (lambda (_spec inst prompt &optional watch-fn)
                     (push prompt prompts)
                     (when watch-fn (funcall watch-fn 'fake-proc inst)))))
          ;; Untrusted repo: includes trust guidance + starts watcher.
          (let ((inst1 (magnus-instances-create repo "bright-lynx" 'agy)))
            (magnus-agy-start inst1 "Ideas"))
          (should (= watch-calls 1))
          (should (string-search "trustedWorkspaces" (car prompts)))

          ;; Trusted repo: omits trust guidance + skips watcher.
          (with-temp-file settings
            (insert (json-encode `((trustedWorkspaces . [,repo])))))
          (let ((inst2 (magnus-instances-create repo "quick-lynx" 'agy)))
            (magnus-agy-start inst2 "Ideas"))
          (should (= watch-calls 1))
          (should-not (string-search "trustedWorkspaces" (car prompts))))
      (delete-directory home t)
      (delete-directory repo t))))

(ert-deftest magnus-instance-model-persists-and-wires-provider-cli-flags ()
  (require 'magnus-process)
  (require 'magnus-provider-codex)
  (let* ((agy-inst (magnus-instances-create "/tmp/p" "agy-m" 'agy nil "gemini-4-neon-high"))
         (codex-inst (magnus-instances-create "/tmp/p" "codex-m" 'codex nil "gpt-6.3-astra"))
         (claude-inst (magnus-instances-create "/tmp/p" "claude-m" 'claude nil "opus"))
         (restored (magnus-instances-deserialize (magnus-instances-serialize agy-inst))))
    (should (equal (magnus-instance-effective-model agy-inst) "gemini-4-neon-high"))
    (should (equal (magnus-instance-effective-model restored) "gemini-4-neon-high"))
    (let ((magnus-agy-executable "agy")
          (magnus-codex-executable "codex"))
      (should (string-search "--model gemini-4-neon-high"
                             (magnus-agy--tui-command agy-inst "hi")))
      (should (string-search "--model gpt-6.3-astra"
                             (magnus-codex--tui-command codex-inst "hi")))
      (setf (magnus-instance-session-id codex-inst) "sess-1")
      (should (string-search "resume --model gpt-6.3-astra"
                             (magnus-codex--tui-command codex-inst nil)))
      (should (equal (magnus-process--claude-model-args claude-inst)
                     '("--model" "opus"))))))

(provide 'magnus-provider-agy-tests)
;;; magnus-provider-agy-tests.el ends here
