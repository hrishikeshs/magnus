;;; magnus-migration-adversarial-tests.el --- Succession regressions -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'magnus-migrate-tests)
(require 'magnus-provider-codex)

(defun magnus-test-succession--codex-event (type text)
  "Return a Codex visible event of TYPE containing TEXT."
  `((timestamp . "2026-12-01T10:00:00Z")
    (type . "event_msg")
    (payload . ((type . ,type) (message . ,text)))))

(defun magnus-test-succession--rollout
    (directory name session timestamp events &optional large-instructions)
  "Write a Codex rollout in DIRECTORY with NAME, SESSION and EVENTS."
  (let ((file (expand-file-name (format "rollout-%s.jsonl" name) directory)))
    (make-directory directory t)
    (with-temp-file file
      (insert
       (json-encode
        `((timestamp . ,timestamp)
          (type . "session_meta")
          (payload . ((id . ,name) (session_id . ,session)
                      (cwd . ,default-directory)
                      (instructions . ,(or large-instructions ""))))))
       "\n")
      (dolist (event events) (insert (json-encode event) "\n")))
    file))

(ert-deftest magnus-succession-large-codex-header-preserves-continuation ()
  "A valid first metadata record over the old 64 KiB limit is not dropped."
  (let* ((root (make-temp-file "magnus-succession-large-header-" t))
         (process-environment (copy-sequence process-environment))
         (default-directory (file-name-as-directory root))
         (sessions (expand-file-name "sessions/2026/12/01" root))
         (source (magnus-test-migrate--source root nil nil 'codex)))
    (unwind-protect
        (progn
          (setenv "CODEX_HOME" root)
          (magnus-test-succession--rollout
           sessions "root" (magnus-instance-session-id source)
           "2026-12-01T09:00:00Z"
           (list (magnus-test-succession--codex-event
                  "user_message" "Original task.")))
          (magnus-test-succession--rollout
           sessions "continuation" (magnus-instance-session-id source)
           "2026-12-01T10:00:00Z"
           (list (magnus-test-succession--codex-event
                  "agent_message" "Unique continuation content."))
           (make-string (* 70 1024) ?x))
          (let ((texts
                 (mapcar (lambda (event) (plist-get event :text))
                         (magnus-migrate--portable-events source))))
            (should (member "Original task." texts))
            (should (member "Unique continuation content." texts))))
      (delete-directory root t))))

(ert-deftest magnus-succession-oversized-codex-header-fails-closed ()
  "A continuation beyond the allocation bound blocks rather than disappearing."
  (let* ((root (make-temp-file "magnus-succession-header-bound-" t))
         (process-environment (copy-sequence process-environment))
         (default-directory (file-name-as-directory root))
         (sessions (expand-file-name "sessions/2026/12/01" root))
         (source (magnus-test-migrate--source root nil nil 'codex))
         (magnus-codex--metadata-scan-limit 1024))
    (unwind-protect
        (progn
          (setenv "CODEX_HOME" root)
          (magnus-test-succession--rollout
           sessions "root" (magnus-instance-session-id source)
           "2026-12-01T09:00:00Z" nil)
          (magnus-test-succession--rollout
           sessions "continuation" (magnus-instance-session-id source)
           "2026-12-01T10:00:00Z" nil (make-string 1200 ?x))
          (should-error (magnus-provider-history-files source)
                        :type 'user-error))
      (delete-directory root t))))

(ert-deftest magnus-succession-codex-header-without-session-fails-closed ()
  "A syntactically valid non-session header cannot hide a continuation."
  (let* ((root (make-temp-file "magnus-succession-wrong-header-" t))
         (process-environment (copy-sequence process-environment))
         (default-directory (file-name-as-directory root))
         (sessions (expand-file-name "sessions/2026/12/01" root))
         (source (magnus-test-migrate--source root nil nil 'codex))
         (file (expand-file-name "rollout-wrong.jsonl" sessions)))
    (unwind-protect
        (progn
          (setenv "CODEX_HOME" root)
          (make-directory sessions t)
          (with-temp-file file
            (insert
             (json-encode
              '((timestamp . "2026-12-01T10:00:00Z")
                (type . "session_meta")
                (payload . ((id . "not-a-session")))))
             "\n"))
          (should-error (magnus-provider-history-files source)
                        :type 'user-error))
      (delete-directory root t))))

(ert-deftest magnus-succession-runtime-loss-at-commit-preserves-parent ()
  "Killing the private child at the atomic boundary cannot retire its parent."
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-succession-runtime-loss-" t))
           (magnus-memory-directory (expand-file-name "memory" root))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child
                   source "child-agent" "calm-hare"))
           readiness-rejected)
      (setq magnus-instances (list source))
      (unwind-protect
          (magnus-test-migrate--with-controller-stubs
            (cl-letf
                (((symbol-function 'magnus-forget-replace-archived-instance)
                  (lambda (predecessor successor &rest options)
                    (let* ((buffer (magnus-instance-buffer successor))
                           (process (get-buffer-process buffer)))
                      (delete-process process)
                      (setq readiness-rejected
                            (not (funcall (plist-get options :readiness-p)
                                          predecessor successor)))
                      (user-error "successor no longer ready")))))
              (should-error (magnus-migrate--run source child nil nil)
                            :type 'user-error)
              (should readiness-rejected)
              (should (equal magnus-instances (list source)))
              (should (eq (magnus-instance-status source) 'stopped))
              (should-not (magnus-memory-read-node "source-agent"))))
        (delete-directory root t)))))

(ert-deftest magnus-succession-private-child-cannot-trigger-public-hook ()
  "Birth and staging stay outside the registry until the exact swap."
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-succession-private-" t))
           (magnus-memory-directory (expand-file-name "memory" root))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child
                   source "child-agent" "calm-hare"))
           (public-observations 0))
      (setq magnus-instances (list source)
            magnus-instances-changed-hook
            (list (lambda ()
                    (when (memq child magnus-instances)
                      (cl-incf public-observations)))))
      (unwind-protect
          (magnus-test-migrate--with-controller-stubs
            (cl-letf
                (((symbol-function 'magnus-forget-replace-archived-instance)
                  (lambda (predecessor successor &rest options)
                    (should (= public-observations 0))
                    (should-not (memq child magnus-instances))
                    (should (funcall (plist-get options :readiness-p)
                                     predecessor successor))
                    (setq magnus-instances (list successor))
                    (run-hooks 'magnus-instances-changed-hook)
                    successor)))
              (magnus-migrate--run source child "birth-model" "high")
              (should (= public-observations 1))))
        (delete-directory root t)))))

(ert-deftest magnus-succession-rollback-never-publishes-source-and-child-together ()
  "A failed replacement never serializes both identities as live authority."
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-succession-no-dual-" t))
           (magnus-memory-directory (expand-file-name "memory" root))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child
                   source "child-agent" "calm-hare"))
           snapshots)
      (setq magnus-instances (list source)
            magnus-instances-changed-hook
            (list (lambda ()
                    (push (mapcar #'magnus-instance-id magnus-instances)
                          snapshots))))
      (unwind-protect
          (magnus-test-migrate--with-controller-stubs
            (cl-letf
                (((symbol-function 'magnus-forget-replace-archived-instance)
                  (lambda (&rest _)
                    (run-hooks 'magnus-instances-changed-hook)
                    (error "injected replacement failure"))))
              (should-error (magnus-migrate--run source child nil nil))
              (dolist (ids snapshots)
                (should-not (and (member "source-agent" ids)
                                 (member "child-agent" ids))))))
        (delete-directory root t)))))

(provide 'magnus-migration-adversarial-tests)
;;; magnus-migration-adversarial-tests.el ends here
