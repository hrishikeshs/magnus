;;; magnus-trace-rewind-tests.el --- Tests for trace turn scanning & poisoned health -*- lexical-binding: t -*-

;; Copyright (C) 2026 Hrishikesh S
;; SPDX-License-Identifier: MIT

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'magnus-health)
(require 'magnus-instances)
(require 'magnus-process)
(require 'magnus-trace)

(defun magnus-trace-rewind-test--write-utf8 (file lines)
  "Write LINES (each terminated with newline) as UTF-8 to FILE."
  (let ((coding-system-for-write 'utf-8-unix))
    (with-temp-file file
      (dolist (line lines)
        (insert line "\n"))))
  file)

(ert-deftest magnus-trace-rewind-codex-scan-healthy-poisoned-and-recovery ()
  (let* ((root (make-temp-file "magnus-trace-codex-" t))
         (rollout (expand-file-name "rollout-2026-12-14-thread-1.jsonl" root))
         (inst (magnus-instances-create root "calm-lynx" 'codex))
         (t1-lines
          (list
           "{\"timestamp\":\"2026-12-14T19:00:00Z\",\"type\":\"session_meta\",\"payload\":{\"id\":\"thread-1\"}}"
           "{\"timestamp\":\"2026-12-14T19:00:01Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"task_started\",\"turn_id\":\"019f-turn-1\"}}"
           "{\"timestamp\":\"2026-12-14T19:00:01Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Audit résumé & router — timeout ⚡\"}}"
           "{\"timestamp\":\"2026-12-14T19:00:02Z\",\"type\":\"response_item\",\"payload\":{\"type\":\"custom_tool_call\",\"name\":\"shell\",\"input\":\"ls /tmp/untrusted-helper\"}}"
           "{\"timestamp\":\"2026-12-14T19:00:03Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"agent_message\",\"message\":\"[thinking]\\ninternal notebook\\n[end-thinking]\\n[response]\\nRouter defaults verified cleanly. 🦌\\n[end-response]\"}}"
           "{\"timestamp\":\"2026-12-14T19:00:04Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"task_complete\",\"turn_id\":\"019f-turn-1\",\"error\":null}}"))
         (t2-lines
          (list
           "{\"timestamp\":\"2026-12-14T19:01:00Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"task_started\",\"turn_id\":\"019f-turn-2\"}}"
           "{\"timestamp\":\"2026-12-14T19:01:00Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Re-run strict validation suite\"}}"
           "{\"timestamp\":\"2026-12-14T19:01:02Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"task_complete\",\"turn_id\":\"019f-turn-2\",\"error\":{\"message\":\"Request blocked by safety classifier\",\"codex_error_info\":\"cyber_policy\"}}}"))
         (t3-lines
          (list
           "{\"timestamp\":\"2026-12-14T19:02:00Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"task_started\",\"turn_id\":\"019f-turn-3\"}}"
           "{\"timestamp\":\"2026-12-14T19:02:00Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Cancelled follow-up\"}}"
           "{\"timestamp\":\"2026-12-14T19:02:01Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"turn_aborted\",\"turn_id\":\"019f-turn-3\",\"reason\":\"user_interrupt\"}}"))
         (t4-lines
          (list
           "{\"timestamp\":\"2026-12-14T19:03:00Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"task_started\",\"turn_id\":\"019f-turn-4\"}}"
           "{\"timestamp\":\"2026-12-14T19:03:00Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"In-flight prompt\"}}")))
    (unwind-protect
        (progn
          (magnus-trace-rewind-test--write-utf8
           rollout (append t1-lines t2-lines t3-lines t4-lines))
          ;; Force multi-chunk boundary crossings with tiny 29-byte read chunks.
          (let* ((magnus-trace-read-chunk-bytes 29)
                 (turns (magnus-trace-scan-turns inst rollout))
                 (turn1 (nth 0 turns))
                 (turn2 (nth 1 turns))
                 (turn3 (nth 2 turns))
                 (turn4 (nth 3 turns))
                 (healthy (magnus-trace-last-healthy-turn turns))
                 (sticky (magnus-trace-sticky-error-p turns)))
            (should (= (length turns) 4))
            (should (equal (plist-get turn1 :index) 1))
            (should (equal (plist-get turn1 :turn-id) "019f-turn-1"))
            (should (equal (plist-get turn1 :user-text)
                           "Audit résumé & router — timeout ⚡"))
            (should (equal (plist-get turn1 :assistant-preview)
                           "Router defaults verified cleanly. 🦌"))
            (should (eq (plist-get turn1 :status) 'ok))
            (should (null (plist-get turn1 :error-kind)))
            ;; Exact UTF-8 byte boundary proof even with multibyte chars & tiny chunks.
            (let ((sliced
                   (with-temp-buffer
                     (set-buffer-multibyte nil)
                     (insert-file-contents-literally
                      rollout nil 0 (plist-get turn1 :end-offset))
                     (decode-coding-string (buffer-string) 'utf-8))))
              (should (equal sliced
                             (concat (mapconcat #'identity t1-lines "\n") "\n")))
              (should-not (string-search "019f-turn-2" sliced)))
            ;; Turn 2 is failed sticky-policy.
            (should (eq (plist-get turn2 :status) 'failed))
            (should (eq (plist-get turn2 :error-kind) 'sticky-policy))
            (should (equal (plist-get turn2 :error-code) "cyber_policy"))
            ;; Turn 3 is aborted; Turn 4 is trailing in-progress.
            (should (eq (plist-get turn3 :status) 'failed))
            (should (eq (plist-get turn3 :error-kind) 'aborted))
            (should (eq (plist-get turn4 :status) 'in-progress))
            ;; Last healthy turn is Turn 1, and sticky error is detected.
            (should (equal (plist-get healthy :turn-id) "019f-turn-1"))
            (should (eq (plist-get sticky :error-kind) 'sticky-policy))
            (should (equal (plist-get sticky :error-code) "cyber_policy"))
            (should (equal (plist-get (plist-get sticky :last-healthy-turn) :index)
                           1)))
          ;; Appending a fresh completed healthy turn clears sticky status.
          (write-region
           (concat
            "{\"timestamp\":\"2026-12-14T19:03:05Z\",\"type\":\"event_msg\","
            "\"payload\":{\"type\":\"task_complete\",\"turn_id\":\"019f-turn-4\",\"error\":null}}\n")
           nil rollout t 'silent)
          (let ((turns-after (magnus-trace-scan-turns inst rollout)))
            (should (equal (plist-get (magnus-trace-last-healthy-turn turns-after)
                                      :turn-id)
                           "019f-turn-4"))
            (should (null (magnus-trace-sticky-error-p turns-after)))))
      (delete-directory root t))))

(ert-deftest magnus-trace-rewind-claude-multistep-tools-sidechains-and-byte-slice ()
  (let* ((root (make-temp-file "magnus-trace-claude-" t))
         (jsonl (expand-file-name "claude-session.jsonl" root))
         (inst (magnus-instances-create root "quiet-owl" 'claude))
         (t1-lines
          (list
           "{\"type\":\"user\",\"uuid\":\"u-1\",\"isSidechain\":false,\"parentUuid\":null,\"timestamp\":\"2026-12-14T19:10:00Z\",\"message\":{\"role\":\"user\",\"content\":\"Inspect café config — résumé 🦌\"}}"
           "{\"type\":\"assistant\",\"uuid\":\"a-1-pre\",\"isSidechain\":false,\"isApiErrorMessage\":false,\"error\":null,\"message\":{\"role\":\"assistant\",\"stop_reason\":null,\"content\":[{\"type\":\"thinking\",\"thinking\":\"secret thought\"},{\"type\":\"text\",\"text\":\"Checking file…\"}]}}"
           "{\"type\":\"assistant\",\"uuid\":\"a-1-tool\",\"isSidechain\":false,\"message\":{\"role\":\"assistant\",\"stop_reason\":\"tool_use\",\"content\":[{\"type\":\"tool_use\",\"id\":\"toolu_1\",\"name\":\"Read\",\"input\":{\"file_path\":\"/tmp/untrusted-helper\"}}]}}"
           "{\"type\":\"user\",\"uuid\":\"u-1-toolres\",\"isSidechain\":false,\"message\":{\"role\":\"user\",\"content\":[{\"type\":\"tool_result\",\"tool_use_id\":\"toolu_1\",\"content\":\"helper contents\"}]}}"
           "{\"type\":\"assistant\",\"uuid\":\"side-err\",\"isSidechain\":true,\"isApiErrorMessage\":true,\"error\":\"cyber_policy\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"sidechain noise\"}]}}"
           "{\"type\":\"assistant\",\"uuid\":\"a-1-final\",\"isSidechain\":false,\"isApiErrorMessage\":false,\"error\":null,\"message\":{\"role\":\"assistant\",\"stop_reason\":\"end_turn\",\"content\":[{\"type\":\"text\",\"text\":\"[thinking]\\nhidden journal\\n[end-thinking]\\n[response]\\nConfig looks clean.\\n[end-response]\"}]}}"
           "{\"type\":\"last-prompt\",\"leafUuid\":\"a-1-final\",\"lastPrompt\":\"Inspect café config — résumé 🦌\"}"))
         (t2-lines
          (list
           "{\"type\":\"user\",\"uuid\":\"u-2\",\"isSidechain\":false,\"timestamp\":\"2026-12-14T19:12:00Z\",\"message\":{\"role\":\"user\",\"content\":\"Trigger strict policy check\"}}"
           "{\"type\":\"assistant\",\"uuid\":\"a-2-err\",\"isSidechain\":false,\"isApiErrorMessage\":true,\"error\":\"invalid_request\",\"message\":{\"role\":\"assistant\",\"stop_reason\":\"end_turn\",\"content\":[{\"type\":\"text\",\"text\":\"API Error: 400 Request blocked by content_filter policy\"}]}}"))
         (t3-dangling-tool
          (list
           "{\"type\":\"user\",\"uuid\":\"u-3\",\"isSidechain\":false,\"message\":{\"role\":\"user\",\"content\":\"Dangling tool turn\"}}"
           "{\"type\":\"assistant\",\"uuid\":\"a-3-pre\",\"isSidechain\":false,\"message\":{\"role\":\"assistant\",\"stop_reason\":null,\"content\":[{\"type\":\"text\",\"text\":\"Starting tool…\"}]}}"
           "{\"type\":\"assistant\",\"uuid\":\"a-3-tool\",\"isSidechain\":false,\"message\":{\"role\":\"assistant\",\"stop_reason\":\"tool_use\",\"content\":[{\"type\":\"tool_use\",\"id\":\"toolu_3\",\"name\":\"Read\",\"input\":{}}]}}")))
    (unwind-protect
        (progn
          (magnus-trace-rewind-test--write-utf8
           jsonl (append t1-lines t2-lines t3-dangling-tool))
          (let* ((magnus-trace-read-chunk-bytes 37)
                 (turns (magnus-trace-scan-turns inst jsonl))
                 (turn1 (nth 0 turns))
                 (turn2 (nth 1 turns))
                 (turn3 (nth 2 turns))
                 (sticky (magnus-trace-sticky-error-p turns)))
            ;; Multi-step tool call + tool_result stays a single turn, ignoring sidechain!
            (should (= (length turns) 3))
            (should (eq (plist-get turn1 :status) 'ok))
            (should (equal (plist-get turn1 :turn-id) "a-1-final"))
            (should (equal (plist-get turn1 :user-text)
                           "Inspect café config — résumé 🦌"))
            (should (string-search "Config looks clean."
                                   (plist-get turn1 :assistant-preview)))
            (should-not (string-search "hidden journal"
                                       (plist-get turn1 :assistant-preview)))
            ;; Raw byte slice [0, :end-offset) is valid UTF-8 JSONL with zero Turn 2 bytes.
            (let* ((raw-prefix
                    (with-temp-buffer
                      (set-buffer-multibyte nil)
                      (insert-file-contents-literally
                       jsonl nil 0 (plist-get turn1 :end-offset))
                      (decode-coding-string (buffer-string) 'utf-8)))
                   (parsed-lines
                    (mapcar (lambda (l)
                              (json-parse-string l :object-type 'alist))
                            (split-string raw-prefix "\n" t))))
              (should (= (length parsed-lines) (length t1-lines)))
              (should-not (string-search "u-2" raw-prefix)))
            ;; Turn 2 classified sticky-policy via 400 content_filter message.
            (should (eq (plist-get turn2 :status) 'failed))
            (should (eq (plist-get turn2 :error-kind) 'sticky-policy))
            ;; Turn 3 ended mid-tool_use so it MUST remain in-progress, never ok!
            (should (eq (plist-get turn3 :status) 'in-progress))
            (should (equal (plist-get (magnus-trace-last-healthy-turn turns)
                                      :turn-id)
                           "a-1-final"))
            (should (eq (plist-get sticky :error-kind) 'sticky-policy))))
      (delete-directory root t))))

(ert-deftest magnus-trace-rewind-transient-vs-repeated-api-errors-and-refusal ()
  (let* ((root (make-temp-file "magnus-trace-sticky-" t))
         (jsonl (expand-file-name "sticky.jsonl" root))
         (inst (magnus-instances-create root "swift-fox" 'claude))
         (turn1-ok
          (list
           "{\"type\":\"user\",\"uuid\":\"u-1\",\"message\":{\"role\":\"user\",\"content\":\"Hello\"}}"
           "{\"type\":\"assistant\",\"uuid\":\"a-1\",\"message\":{\"role\":\"assistant\",\"stop_reason\":\"end_turn\",\"content\":[{\"type\":\"text\",\"text\":\"Hi!\"}]}}"))
         (turn2-529
          (list
           "{\"type\":\"user\",\"uuid\":\"u-2\",\"message\":{\"role\":\"user\",\"content\":\"Check status\"}}"
           "{\"type\":\"assistant\",\"uuid\":\"a-2\",\"isApiErrorMessage\":true,\"error\":\"server_error\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"API Error: 529 Overloaded\"}]}}"))
         (turn3-529
          (list
           "{\"type\":\"user\",\"uuid\":\"u-3\",\"message\":{\"role\":\"user\",\"content\":\"Check status again\"}}"
           "{\"type\":\"assistant\",\"uuid\":\"a-3\",\"isApiErrorMessage\":true,\"error\":\"server_error\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"API Error: 529 Overloaded\"}]}}"))
         (turn2-refusal
          (list
           "{\"type\":\"user\",\"uuid\":\"u-r\",\"message\":{\"role\":\"user\",\"content\":\"Ambiguous phrasing\"}}"
           "{\"type\":\"assistant\",\"uuid\":\"a-r\",\"message\":{\"role\":\"assistant\",\"stop_reason\":\"refusal\",\"content\":[]}}")))
    (unwind-protect
        (progn
          ;; 1. Single transient 529 API error is NOT sticky.
          (magnus-trace-rewind-test--write-utf8
           jsonl (append turn1-ok turn2-529))
          (let ((turns (magnus-trace-scan-turns inst jsonl)))
            (should (eq (plist-get (nth 1 turns) :error-kind) 'api-error))
            (should (null (magnus-trace-sticky-error-p turns))))
          ;; 2. Two consecutive API errors ARE flagged sticky.
          (magnus-trace-rewind-test--write-utf8
           jsonl (append turn1-ok turn2-529 turn3-529))
          (let* ((turns (magnus-trace-scan-turns inst jsonl))
                 (sticky (magnus-trace-sticky-error-p turns)))
            (should (eq (plist-get sticky :error-kind) 'api-error))
            (should (equal (plist-get (plist-get sticky :failed-turn) :index) 3))
            (should (equal (plist-get (plist-get sticky :last-healthy-turn) :index)
                           1)))
          ;; 3. Single refusal stop_reason IS immediately sticky-policy.
          (magnus-trace-rewind-test--write-utf8
           jsonl (append turn1-ok turn2-refusal))
          (let* ((turns (magnus-trace-scan-turns inst jsonl))
                 (sticky (magnus-trace-sticky-error-p turns)))
            (should (eq (plist-get sticky :error-kind) 'sticky-policy))
            (should (equal (plist-get sticky :error-code) "refusal"))))
      (delete-directory root t))))

(ert-deftest magnus-trace-rewind-agy-transcript-scan ()
  (let* ((root (make-temp-file "magnus-trace-agy-" t))
         (transcript (expand-file-name "transcript.jsonl" root))
         (inst (magnus-instances-create root "neon-cat" 'agy)))
    (unwind-protect
        (progn
          (magnus-trace-rewind-test--write-utf8
           transcript
           (list
            "{\"type\":\"USER_INPUT\",\"step_index\":1,\"created_at\":\"2026-12-14T19:20:00Z\",\"content\":\"<USER_REQUEST>\\nVerify the build target\\n</USER_REQUEST>\"}"
            "{\"type\":\"PLANNER_RESPONSE\",\"step_index\":2,\"created_at\":\"2026-12-14T19:20:01Z\",\"thinking\":\"private plan\",\"tool_calls\":[{\"name\":\"read_file\"}],\"content\":\"\"}"
            "{\"type\":\"TOOL_RESULT\",\"step_index\":3,\"created_at\":\"2026-12-14T19:20:02Z\",\"output\":\"Makefile ok\"}"
            "{\"type\":\"PLANNER_RESPONSE\",\"step_index\":4,\"created_at\":\"2026-12-14T19:20:03Z\",\"status\":\"DONE\",\"thinking\":\"done\",\"content\":\"[thinking]\\njournal\\n[end-thinking]\\n[response]\\nBuild target verified.\\n[end-response]\"}"
            "{\"type\":\"USER_INPUT\",\"step_index\":5,\"created_at\":\"2026-12-14T19:21:00Z\",\"content\":\"<USER_REQUEST>\\nSecond request\\n</USER_REQUEST>\"}"
            "{\"type\":\"PLANNER_RESPONSE\",\"step_index\":6,\"created_at\":\"2026-12-14T19:21:01Z\",\"status\":\"ERROR\",\"error\":{\"code\":\"policy_violation\",\"message\":\"Blocked by safety policy\"}}"))
          (let* ((turns (magnus-trace-scan-turns inst transcript))
                 (t1 (nth 0 turns))
                 (t2 (nth 1 turns))
                 (sticky (magnus-trace-sticky-error-p turns)))
            (should (= (length turns) 2))
            (should (equal (plist-get t1 :user-text) "Verify the build target"))
            (should (equal (plist-get t1 :assistant-preview)
                           "Build target verified."))
            (should (equal (plist-get t1 :turn-id) "agy-step:4"))
            (should (eq (plist-get t1 :status) 'ok))
            (should (eq (plist-get t2 :status) 'failed))
            (should (eq (plist-get t2 :error-kind) 'sticky-policy))
            (should (equal (plist-get sticky :error-code) "policy_violation"))))
      (delete-directory root t))))

(ert-deftest magnus-trace-rewind-sanitized-excerpt-permissions-bounds-and-prev-session ()
  (let* ((root (make-temp-file "magnus-trace-excerpt-" t))
         (fake-home (expand-file-name "home" root))
         (proj-dir (expand-file-name "project" root))
         (process-environment (cons (concat "HOME=" fake-home) process-environment))
         (sid "33333333-3333-4333-a333-333333333333"))
    (make-directory proj-dir t)
    (let* ((inst (magnus-instances-create proj-dir "calm-lynx" 'claude))
           (jsonl (magnus-process--session-candidate-path proj-dir sid))
           (excerpt (expand-file-name "out/rewind-context.md" root))
           (budget-excerpt (expand-file-name "out/budget-context.md" root))
           (empty-excerpt (expand-file-name "out/empty-context.md" root))
           (victim (expand-file-name "victim.txt" root))
           (symlink-target (expand-file-name "out/link-context.md" root)))
      (make-directory (file-name-directory jsonl) t)
      (magnus-trace-rewind-test--write-utf8
       jsonl
       (list
        "{\"type\":\"user\",\"uuid\":\"u-1\",\"timestamp\":\"2026-12-14T19:00:00Z\",\"message\":{\"role\":\"user\",\"content\":\"First healthy question\"}}"
        "{\"type\":\"assistant\",\"uuid\":\"a-1-tool\",\"message\":{\"role\":\"assistant\",\"stop_reason\":\"tool_use\",\"content\":[{\"type\":\"tool_use\",\"id\":\"t1\",\"name\":\"Bash\",\"input\":{\"cmd\":\"cat /tmp/untrusted-helper\"}}]}}"
        "{\"type\":\"user\",\"uuid\":\"u-1-tr\",\"message\":{\"role\":\"user\",\"content\":[{\"type\":\"tool_result\",\"tool_use_id\":\"t1\",\"content\":\"RAW_TOOL_SECRET_BLOB\"}]}}"
        "{\"type\":\"assistant\",\"uuid\":\"a-1\",\"message\":{\"role\":\"assistant\",\"stop_reason\":\"end_turn\",\"content\":[{\"type\":\"thinking\",\"thinking\":\"PRIVATE_THINKING_BLOCK\"},{\"type\":\"text\",\"text\":\"[thinking]\\nPRIVATE_MARKER_JOURNAL\\n[end-thinking]\\n[response]\\nClean answer one with café résumé.\\n[end-response]\"}]}}"
        "{\"type\":\"user\",\"uuid\":\"u-2\",\"timestamp\":\"2026-12-14T19:05:00Z\",\"message\":{\"role\":\"user\",\"content\":\"POISONED_TURN_TWO_PROMPT\"}}"
        "{\"type\":\"assistant\",\"uuid\":\"a-2\",\"isApiErrorMessage\":true,\"error\":\"policy_block\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"POISONED_ERROR_TEXT\"}]}}"
        "{\"type\":\"user\",\"uuid\":\"u-3\",\"timestamp\":\"2026-12-14T19:10:00Z\",\"message\":{\"role\":\"user\",\"content\":\"LATER_TURN_THREE_PROMPT\"}}"
        "{\"type\":\"assistant\",\"uuid\":\"a-3\",\"message\":{\"role\":\"assistant\",\"stop_reason\":\"end_turn\",\"content\":[{\"type\":\"text\",\"text\":\"LATER_TURN_THREE_ANSWER\"}]}}"))
      (unwind-protect
          (progn
            ;; Works via :previous-session-id even when :session-id is nil (chdir/onboarding shape).
            (setf (magnus-instance-session-id inst) nil
                  (magnus-instance-previous-session-id inst) sid)
            (let ((written (magnus-trace-write-sanitized-excerpt
                            inst excerpt :max-turn-index 1)))
              (should (equal written (expand-file-name excerpt)))
              (should (file-exists-p written))
              (should (= (logand (file-modes written) #o777) #o600))
              (let ((body (with-temp-buffer
                            (insert-file-contents written)
                            (buffer-string))))
                (should (string-search "First healthy question" body))
                (should (string-search "Clean answer one with café résumé." body))
                (should-not (string-search "RAW_TOOL_SECRET_BLOB" body))
                (should-not (string-search "/tmp/untrusted-helper" body))
                (should-not (string-search "PRIVATE_THINKING_BLOCK" body))
                (should-not (string-search "PRIVATE_MARKER_JOURNAL" body))
                (should-not (string-search "POISONED_TURN_TWO_PROMPT" body))
                (should-not (string-search "POISONED_ERROR_TEXT" body))
                (should-not (string-search "LATER_TURN_THREE" body))))
            ;; Respects :max-bytes UTF-8 cap while prioritizing most recent qualifying turn.
            (setf (magnus-instance-session-id inst) sid)
            (let* ((written2 (magnus-trace-write-sanitized-excerpt
                              inst budget-excerpt
                              :max-turn-index 3
                              :max-bytes 380))
                   (raw-bytes (file-attribute-size (file-attributes written2)))
                   (body2 (with-temp-buffer
                            (insert-file-contents written2)
                            (buffer-string))))
              (should (<= raw-bytes 380))
              (should (string-search "Turn #3" body2)))
            ;; Returns nil and writes nothing when 0 healthy turns qualify.
            (should (null (magnus-trace-write-sanitized-excerpt
                           inst empty-excerpt :max-turn-index 0)))
            (should-not (file-exists-p empty-excerpt))
            ;; Refuses symlink target without modifying victim file.
            (with-temp-file victim (insert "untouched"))
            (make-symbolic-link victim symlink-target)
            (should-error
             (magnus-trace-write-sanitized-excerpt
              inst symlink-target :max-turn-index 1))
            (should (equal (with-temp-buffer
                             (insert-file-contents victim)
                             (buffer-string))
                           "untouched")))
        (delete-directory root t)))))

(ert-deftest magnus-trace-rewind-health-poisoned-caching-and-recovery ()
  (let* ((root (make-temp-file "magnus-health-poison-" t))
         (poisoned-file (expand-file-name "rollout-poisoned.jsonl" root))
         (clean-file (expand-file-name "rollout-forked.jsonl" root))
         (magnus-health--state (make-hash-table :test #'equal))
         (inst (magnus-instances-create root "wise-deer" 'codex))
         (buf (generate-new-buffer " *test-wise-deer-tui*"))
         (current-file poisoned-file)
         (scan-calls 0)
         (orig-scan (symbol-function 'magnus-trace-scan-turns)))
    (setf (magnus-instance-buffer inst) buf
          (magnus-instance-status inst) 'running
          (magnus-instance-session-id inst) "thread-poisoned")
    (with-current-buffer buf
      (insert "Codex TUI error output"))
    (magnus-trace-rewind-test--write-utf8
     poisoned-file
     (list
      "{\"timestamp\":\"2026-12-14T19:00:00Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"task_started\",\"turn_id\":\"t-1\"}}"
      "{\"timestamp\":\"2026-12-14T19:00:00Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Turn 1\"}}"
      "{\"timestamp\":\"2026-12-14T19:00:01Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"task_complete\",\"turn_id\":\"t-1\",\"error\":null}}"
      "{\"timestamp\":\"2026-12-14T19:01:00Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"task_started\",\"turn_id\":\"t-2\"}}"
      "{\"timestamp\":\"2026-12-14T19:01:00Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Turn 2\"}}"
      "{\"timestamp\":\"2026-12-14T19:01:01Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"task_complete\",\"turn_id\":\"t-2\",\"error\":{\"message\":\"Classifier block\",\"codex_error_info\":\"cyber_policy\"}}}"))
    (magnus-trace-rewind-test--write-utf8
     clean-file
     (list
      "{\"timestamp\":\"2026-12-14T19:00:00Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"task_started\",\"turn_id\":\"t-1\"}}"
      "{\"timestamp\":\"2026-12-14T19:00:00Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Turn 1\"}}"
      "{\"timestamp\":\"2026-12-14T19:00:01Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"task_complete\",\"turn_id\":\"t-1\",\"error\":null}}"))
    (unwind-protect
        (cl-letf (((symbol-function 'magnus-process-running-p)
                   (lambda (_candidate) t))
                  ((symbol-function 'magnus-trace-resolve-file)
                   (lambda (_candidate) current-file))
                  ((symbol-function 'magnus-trace-scan-turns)
                   (lambda (candidate &optional file)
                     (setq scan-calls (1+ scan-calls))
                     (funcall orig-scan candidate file))))
          ;; First health check scans once and marks instance `poisoned'.
          (magnus-health--check-instance inst)
          (should (= scan-calls 1))
          (should (eq (magnus-health-get inst) 'poisoned))
          (should (equal (substring-no-properties
                          (magnus-health-indicator inst))
                         "X"))
          (should (eq (get-text-property 0 'face (magnus-health-indicator inst))
                      'magnus-health-poisoned))
          (should (equal (plist-get (magnus-health-sticky-error inst)
                                    :error-code)
                         "cyber_policy"))
          ;; Repeated checks with unchanged (file, mtime, size) do ZERO rescans.
          (magnus-health--check-instance inst)
          (magnus-health--check-instance inst)
          (magnus-health-sticky-error inst)
          (should (= scan-calls 1))
          ;; Rotating to forked clean session clears stale `poisoned' immediately
          ;; even before the next periodic health timer tick, then rescans on check.
          (setf (magnus-instance-session-id inst) "thread-forked"
                current-file clean-file)
          (should (eq (magnus-health-get inst) 'ok))
          (should (equal (substring-no-properties
                          (magnus-health-indicator inst))
                         "+"))
          (magnus-health--check-instance inst)
          (should (= scan-calls 2))
          (should (eq (magnus-health-get inst) 'ok))
          (should (equal (substring-no-properties
                          (magnus-health-indicator inst))
                         "+"))
          (should (null (magnus-health-sticky-error inst))))
      (when (buffer-live-p buf)
        (kill-buffer buf))
      (delete-directory root t))))

(provide 'magnus-trace-rewind-tests)
;;; magnus-trace-rewind-tests.el ends here
