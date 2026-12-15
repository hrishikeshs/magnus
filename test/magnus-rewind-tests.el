;;; magnus-rewind-tests.el --- Tests for non-destructive conversation rewind -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'magnus-migrate)
(require 'magnus-process)
(require 'magnus-rewind)
(require 'magnus-status)
(require 'magnus-transient)

(defun magnus-test-rewind--sample-turns ()
  "Return a benign two-turn fixture where turn 1 is healthy and turn 2 failed."
  (list
   (list :index 1
         :turn-id "turn-ok-001"
         :user-text "Audit the router timeout settings."
         :assistant-preview "Checked router timeout defaults."
         :timestamp "2026-12-14T19:00:00Z"
         :start-offset 0
         :end-offset 120
         :status 'ok
         :error-kind nil
         :error-code nil
         :error-message nil)
   (list :index 2
         :turn-id "turn-err-002"
         :user-text "Run the strict validation probe with legacy phrasing."
         :assistant-preview nil
         :timestamp "2026-12-14T19:05:00Z"
         :start-offset 120
         :end-offset 260
         :status 'failed
         :error-kind 'sticky-policy
         :error-code "policy_block"
         :error-message "Request rejected by provider classifier")))

(ert-deftest magnus-rewind-validates-lifecycle-and-refuses-failed-turn ()
  (let* ((root (make-temp-file "magnus-rewind-val-" t))
         (inst (magnus-instances-create root "calm-lynx" 'codex))
         (magnus-instances (list inst))
         (turns (magnus-test-rewind--sample-turns)))
    (unwind-protect
        (cl-letf (((symbol-function 'magnus-trace-scan-turns)
                   (lambda (_i &optional _f) turns))
                  ((symbol-function 'magnus-trace-last-healthy-turn)
                   (lambda (ts) (car ts))))
          ;; Refuses rewinding directly onto a failed turn.
          (should-error (magnus-rewind-instance inst :turn-index 2)
                        :type 'user-error)
          ;; Refuses archived instance.
          (setf (magnus-instance-status inst) 'purged)
          (should-error (magnus-rewind-instance inst :turn-index 1)
                        :type 'user-error)
          ;; Refuses suspended instance.
          (setf (magnus-instance-status inst) 'suspended)
          (should-error (magnus-rewind-instance inst :turn-index 1)
                        :type 'user-error)
          ;; Refuses headless task.
          (setf (magnus-instance-status inst) 'running
                (magnus-instance-kind inst) 'headless)
          (should-error (magnus-rewind-instance inst :turn-index 1)
                        :type 'user-error))
      (delete-directory root t))))

(ert-deftest magnus-rewind-codex-app-server-rpc-real-pipe ()
  (let* ((root (make-temp-file "magnus-rewind-rpc-" t))
         (fake-bin (expand-file-name "fake-codex" root))
         (captured (expand-file-name "captured.jsonl" root))
         (magnus-codex-executable fake-bin)
         (magnus-rewind-codex-rpc-timeout 5.0))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (with-temp-file fake-bin
              (insert
               "#!/usr/bin/env python3\n"
               "import json, sys\n"
               (format "log = open(%S, 'w')\n" captured)
               "for line in sys.stdin:\n"
               "    req = json.loads(line)\n"
               "    log.write(json.dumps(req) + '\\n')\n"
               "    log.flush()\n"
               "    m = req.get('method')\n"
               "    if m == 'initialize':\n"
               "        sys.stdout.write(json.dumps({'jsonrpc': '2.0', 'method': 'notice', 'params': {}}) + '\\n')\n"
               "        sys.stdout.write(json.dumps({'jsonrpc': '2.0', 'id': req['id'], 'result': {'ok': True}}) + '\\n')\n"
               "    elif m == 'thread/fork':\n"
               "        sys.stdout.write(json.dumps({'jsonrpc': '2.0', 'id': req['id'], 'result': {'thread': {'id': 'forked-thread-999'}}}) + '\\n')\n"
               "    sys.stdout.flush()\n")))
          (set-file-modes fake-bin #o755)
          (let ((new-id (magnus-rewind--codex-app-server-fork
                         "old-thread-111" "turn-ok-001" root)))
            (should (equal new-id "forked-thread-999")))
          (let* ((lines (with-temp-buffer
                          (insert-file-contents captured)
                          (split-string (buffer-string) "\n" t)))
                 (reqs (mapcar (lambda (l)
                                 (json-parse-string l :object-type 'alist
                                                    :null-object nil
                                                    :false-object :false))
                               lines))
                 (fork-req (nth 1 reqs))
                 (params (alist-get 'params fork-req)))
            (should (= (length reqs) 2))
            (should (equal (alist-get 'method (nth 0 reqs)) "initialize"))
            (should (equal (alist-get 'method fork-req) "thread/fork"))
            (should (equal (alist-get 'threadId params) "old-thread-111"))
            (should (equal (alist-get 'lastTurnId params) "turn-ok-001"))
            (should (eq (alist-get 'ephemeral params) :false))
            (should (eq (alist-get 'excludeTurns params) t))))
      (delete-directory root t))))

(ert-deftest magnus-rewind-codex-in-place-transparent-resume-and-send ()
  (let* ((root (make-temp-file "magnus-rewind-codex-" t))
         (inst (magnus-instances-create root "calm-lynx" 'codex))
         (magnus-instances (list inst))
         (turns (magnus-test-rewind--sample-turns))
         (events nil))
    (setf (magnus-instance-session-id inst) "codex-old-111"
          (magnus-instance-previous-session-id inst) "codex-older-000"
          (magnus-instance-status inst) 'running)
    (unwind-protect
        (cl-letf (((symbol-function 'magnus-trace-scan-turns)
                   (lambda (_i &optional _f) turns))
                  ((symbol-function 'magnus-trace-last-healthy-turn)
                   (lambda (ts) (car ts)))
                  (magnus-rewind--codex-fork-function
                   (lambda (sid tid _dir)
                     (push (list :fork sid tid) events)
                     "codex-fork-222"))
                  ((symbol-function 'magnus-provider-call)
                   (lambda (i op &rest args)
                     (push (cons op args) events)
                     (pcase op
                       ('running-p t)
                       ('stop (setf (magnus-instance-status i) 'stopped
                                    (magnus-instance-buffer i) nil))
                       ('start (setf (magnus-instance-status i) 'running))
                       ('send 'queued))))
                  ((symbol-function 'magnus-status-refresh) #'ignore))
          (let ((res (magnus-rewind-instance
                      inst :prompt "Reworded benign validation prompt.")))
            (setq events (nreverse events))
            (should (eq (plist-get res :mode) 'codex-fork))
            (should (equal (plist-get res :old-session-id) "codex-old-111"))
            (should (equal (plist-get res :new-session-id) "codex-fork-222"))
            (should (equal (magnus-instance-session-id inst) "codex-fork-222"))
            ;; Previous session ID cleared so raw poisoned trace is never leaked.
            (should (null (magnus-instance-previous-session-id inst)))
            ;; Fork happens BEFORE stop; start has NO CLI prompt argv; edited prompt goes via send.
            (should (equal (nth 0 events) '(:fork "codex-old-111" "turn-ok-001")))
            (should (equal (nth 1 events) '(running-p)))
            (should (equal (nth 2 events) '(stop t)))
            (should (equal (nth 3 events) '(start)))
            (should (equal (nth 4 events) '(send "Reworded benign validation prompt.")))))
      (delete-directory root t))))

(ert-deftest magnus-rewind-claude-jsonl-clone-rewrites-session-id-and-leaf-uuid ()
  (let* ((root (make-temp-file "magnus-rewind-claude-" t))
         (fake-home (expand-file-name "home" root))
         (proj-dir (expand-file-name "proj" root))
         (old-id "11111111-1111-4111-a111-111111111111")
         (new-id "22222222-2222-4222-a222-222222222222")
         (process-environment (cons (concat "HOME=" fake-home) process-environment)))
    (make-directory proj-dir t)
    (let* ((inst (magnus-instances-create proj-dir "quiet-owl" 'claude))
           (magnus-instances (list inst))
           (src-file (magnus-process--session-candidate-path proj-dir old-id))
           (dst-file (magnus-process--session-candidate-path proj-dir new-id))
           (line1 (concat "{\"type\":\"user\",\"uuid\":\"u-1\",\"sessionId\":\"" old-id
                          "\",\"isSidechain\":false,\"parentUuid\":null,"
                          "\"message\":{\"role\":\"user\",\"content\":\"Check résumé & timeout\"}}\n"))
           (line2 (concat "{\"type\":\"assistant\",\"uuid\":\"a-1\",\"sessionId\":\"" old-id
                          "\",\"isSidechain\":false,\"parentUuid\":\"u-1\",\"error\":null,"
                          "\"message\":{\"role\":\"assistant\",\"stop_reason\":\"end_turn\",\"content\":[{\"type\":\"text\",\"text\":\"Looks good.\"}]}}\n"))
           (line3 (concat "{\"type\":\"last-prompt\",\"sessionId\":\"" old-id
                          "\",\"leafUuid\":\"a-1\",\"lastPrompt\":\"stale\"}\n"))
           (line4 (concat "{\"type\":\"user\",\"uuid\":\"u-2\",\"sessionId\":\"" old-id
                          "\",\"message\":{\"role\":\"user\",\"content\":\"Problematic second turn\"}}\n"))
           (line5 (concat "{\"type\":\"assistant\",\"uuid\":\"a-2\",\"sessionId\":\"" old-id
                          "\",\"isApiErrorMessage\":true,\"error\":\"policy_block\"}\n"))
           (cut-offset (length (encode-coding-string (concat line1 line2 line3) 'utf-8)))
           (turns (list
                   (list :index 1 :turn-id "a-1"
                         :user-text "Check résumé & timeout"
                         :start-offset 0 :end-offset cut-offset :status 'ok)
                   (list :index 2 :turn-id "a-2"
                         :user-text "Problematic second turn"
                         :start-offset cut-offset :end-offset 999 :status 'failed)))
           (spawned-sid nil)
           (submitted nil))
      (setf (magnus-instance-session-id inst) old-id
            (magnus-instance-status inst) 'stopped)
      (make-directory (file-name-directory src-file) t)
      (let ((coding-system-for-write 'utf-8-unix))
        (with-temp-file src-file
          (insert line1 line2 line3 line4 line5)))
      (unwind-protect
          (let ((magnus-rewind--claude-uuid-function (lambda () new-id))
                (magnus-rewind-claude-ready-delay 0))
            (cl-letf (((symbol-function 'magnus-trace-scan-turns)
                       (lambda (_i &optional _f) turns))
                      ((symbol-function 'magnus-trace-last-healthy-turn)
                       (lambda (ts) (car ts)))
                      ((symbol-function 'magnus-process--spawn-with-session)
                       (lambda (i sid)
                         (setq spawned-sid sid)
                         (setf (magnus-instance-status i) 'running)))
                      ((symbol-function 'magnus-rewind--deliver-prompt)
                       (lambda (_i text) (setq submitted text) t))
                      ((symbol-function 'magnus-status-refresh) #'ignore))
              (let ((res (magnus-rewind-instance inst :prompt "Clean retry prompt.")))
                (should (eq (plist-get res :mode) 'claude-fork))
                (should (equal spawned-sid new-id))
                (should (equal (magnus-instance-session-id inst) new-id))
                (should (equal submitted "Clean retry prompt."))
                ;; Original JSONL untouched.
                (should (string-search "Problematic second turn"
                                       (with-temp-buffer
                                         (insert-file-contents src-file)
                                         (buffer-string))))
                ;; Cloned file is private #o600 and omits turn 2 completely.
                (should (file-exists-p dst-file))
                (should (= (logand (file-modes dst-file) #o777) #o600))
                (let* ((cloned-text (with-temp-buffer
                                      (insert-file-contents dst-file)
                                      (buffer-string)))
                       (cloned-lines (split-string cloned-text "\n" t))
                       (parsed (mapcar (lambda (l)
                                         (json-parse-string l :object-type 'alist
                                                            :null-object :null
                                                            :false-object :false))
                                       cloned-lines))
                       (last-rec (car (last parsed))))
                  (should-not (string-search "Problematic second turn" cloned-text))
                  (should-not (string-search old-id cloned-text))
                  ;; Verify null/false round-tripped faithfully without {} corruption.
                  (should (eq (alist-get 'isSidechain (nth 0 parsed)) :false))
                  (should (eq (alist-get 'parentUuid (nth 0 parsed)) :null))
                  (should (eq (alist-get 'error (nth 1 parsed)) :null))
                  ;; Exactly one trailing aligned last-prompt record.
                  (should (= (length parsed) 3))
                  (should (equal (alist-get 'type last-rec) "last-prompt"))
                  (should (equal (alist-get 'sessionId last-rec) new-id))
                  (should (equal (alist-get 'leafUuid last-rec) "a-1"))))))
        (delete-directory root t)))))

(ert-deftest magnus-rewind-agy-clean-slate-in-place-and-preserves-identity ()
  (let* ((root (make-temp-file "magnus-rewind-agy-" t))
         (inst (magnus-instances-create root "neon-fox" 'agy))
         (orig-id (magnus-instance-id inst))
         (magnus-instances (list inst))
         (turns (magnus-test-rewind--sample-turns))
         (excerpt-called nil)
         (started-prompt nil))
    (setf (magnus-instance-session-id inst) "agy-conv-old"
          (magnus-instance-status inst) 'running)
    (unwind-protect
        (cl-letf (((symbol-function 'magnus-trace-scan-turns)
                   (lambda (_i &optional _f) turns))
                  ((symbol-function 'magnus-trace-last-healthy-turn)
                   (lambda (ts) (car ts)))
                  ((symbol-function 'magnus-trace-write-sanitized-excerpt)
                   (lambda (_i target &rest args)
                     (setq excerpt-called (cons target args))
                     (with-temp-file target (insert "# Sanitized through turn 1\n"))
                     (set-file-modes target #o600)
                     target))
                  ((symbol-function 'magnus-provider-call)
                   (lambda (i op &rest args)
                     (pcase op
                       ('running-p t)
                       ('stop (setf (magnus-instance-status i) 'stopped
                                    (magnus-instance-buffer i) nil))
                       ('start (setq started-prompt (car args))
                               (setf (magnus-instance-status i) 'running)))))
                  ((symbol-function 'magnus-status-refresh) #'ignore))
          (let ((res (magnus-rewind-instance inst :prompt "Continue safely.")))
            (should (eq (plist-get res :mode) 'clean-slate))
            (should (equal (magnus-instance-id inst) orig-id))
            (should (equal (magnus-instance-name inst) "neon-fox"))
            (should (null (magnus-instance-session-id inst)))
            (should (null (magnus-instance-previous-session-id inst)))
            (should (= (plist-get (cdr excerpt-called) :max-turn-index) 1))
            (should (string-search ".claude/agents/neon-fox/rewind-context.md"
                                   started-prompt))
            (should (string-search "Continue safely." started-prompt))))
      (delete-directory root t))))

(ert-deftest magnus-rewind-rollback-on-start-failure ()
  (let* ((root (make-temp-file "magnus-rewind-rb-" t))
         (inst (magnus-instances-create root "calm-lynx" 'codex))
         (magnus-instances (list inst))
         (turns (magnus-test-rewind--sample-turns)))
    (setf (magnus-instance-session-id inst) "codex-orig-1"
          (magnus-instance-previous-session-id inst) "codex-prev-0"
          (magnus-instance-status inst) 'running)
    (unwind-protect
        (cl-letf (((symbol-function 'magnus-trace-scan-turns)
                   (lambda (_i &optional _f) turns))
                  ((symbol-function 'magnus-trace-last-healthy-turn)
                   (lambda (ts) (car ts)))
                  (magnus-rewind--codex-fork-function
                   (lambda (_sid _tid _dir) "codex-fork-bad"))
                  ((symbol-function 'magnus-provider-call)
                   (lambda (i op &rest _args)
                     (pcase op
                       ('running-p t)
                       ('stop (setf (magnus-instance-status i) 'stopped
                                    (magnus-instance-buffer i) nil))
                       ('start (error "Simulated spawn failure"))))))
          (should-error (magnus-rewind-instance inst :turn-index 1))
          ;; Original session IDs restored cleanly after failed start.
          (should (equal (magnus-instance-session-id inst) "codex-orig-1"))
          (should (equal (magnus-instance-previous-session-id inst) "codex-prev-0")))
      (delete-directory root t))))

(ert-deftest magnus-rewind-interactive-prompt-buffer-confirm-and-cancel ()
  (let* ((root (make-temp-file "magnus-rewind-ui-" t))
         (inst (magnus-instances-create root "calm-lynx" 'codex))
         (magnus-instances (list inst))
         (invoked nil))
    (unwind-protect
        (cl-letf (((symbol-function 'pop-to-buffer) #'set-buffer)
                  ((symbol-function 'magnus-rewind-instance)
                   (lambda (i &rest args)
                     (setq invoked (cons i args))
                     (list :mode 'codex-fork :turn-index 1 :prompt-delivered t))))
          ;; Confirm flow: pre-filled prompt can be edited and confirmed with C-c C-c.
          (let ((buf (magnus-rewind--open-prompt-buffer
                      inst 1 "Original failed prompt" 'auto)))
            (with-current-buffer buf
              (should (equal (buffer-string) "Original failed prompt"))
              (erase-buffer)
              (insert "Reworded clean prompt")
              (magnus-rewind-prompt-confirm))
            (should-not (buffer-live-p buf))
            (should (eq (car invoked) inst))
            (should (equal (plist-get (cdr invoked) :turn-index) 1))
            (should (equal (plist-get (cdr invoked) :prompt) "Reworded clean prompt")))
          ;; Cancel flow: kills prompt buffer without calling magnus-rewind-instance.
          (setq invoked nil)
          (let ((buf2 (magnus-rewind--open-prompt-buffer
                       inst 1 "Draft prompt" 'auto)))
            (with-current-buffer buf2
              (magnus-rewind-prompt-cancel))
            (should-not (buffer-live-p buf2))
            (should (null invoked))))
      (delete-directory root t))))

(ert-deftest magnus-rewind-migrate-and-onboarding-sanitize-poisoned-traces ()
  (let* ((root (make-temp-file "magnus-rewind-leak-" t))
         (source (magnus-instances-create root "wise-deer" 'codex))
         (raw-trace (expand-file-name "poisoned-raw.jsonl" root))
         (memory (magnus-onboarding-memory-path source))
         (turns (magnus-test-rewind--sample-turns)))
    (make-directory (file-name-directory memory) t)
    (with-temp-file memory (insert "First-person memory.\n"))
    (with-temp-file raw-trace (insert "{}\n"))
    (unwind-protect
        (cl-letf (((symbol-function 'magnus-trace-scan-turns)
                   (lambda (_i &optional _f) turns))
                  ((symbol-function 'magnus-trace-sticky-error-p)
                   (lambda (_ts) (list :error-kind 'sticky-policy :error-code "policy_block")))
                  ((symbol-function 'magnus-trace-last-healthy-turn)
                   (lambda (ts) (car ts)))
                  ((symbol-function 'magnus-trace-write-sanitized-excerpt)
                   (lambda (_i target &rest _args)
                     (with-temp-file target (insert "# Clean excerpt <= turn 1\n"))
                     (set-file-modes target #o600)
                     target)))
          ;; 1. magnus-migrate--stage-handoff substitutes sanitized excerpt instead of raw path.
          (let* ((staged (magnus-migrate--stage-handoff
                          source "calm-lynx" memory raw-trace))
                 (handoff (cdr staged)))
            (should-not (string-search raw-trace handoff))
            (should (string-search "predecessor-trace-excerpt.md" handoff)))
          ;; 2. magnus-process--onboarding-message substitutes sanitized excerpt instead of raw path.
          (let ((claude-inst (magnus-instances-create root "calm-owl" 'claude)))
            (setf (magnus-instance-previous-session-id claude-inst) "prev-poisoned-id")
            (cl-letf (((symbol-function 'magnus-process--session-jsonl-path)
                       (lambda (_d _s) raw-trace)))
              (let ((msg (magnus-process--onboarding-message claude-inst)))
                (should-not (string-search raw-trace msg))
                (should (string-search "previous-trace-excerpt.md" msg))))))
      (delete-directory root t))))

(ert-deftest magnus-rewind-status-and-transient-keybindings ()
  (should (eq (lookup-key magnus-status-mode-map (kbd "W"))
              #'magnus-status-rewind)))

(provide 'magnus-rewind-tests)
;;; magnus-rewind-tests.el ends here
