;;; magnus-migrate-tests.el --- Memory-first migration tests -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'magnus-migrate)
(require 'magnus-transient)

(defun magnus-test-migrate--write-memory (instance text)
  "Write TEXT to INSTANCE's `memory.md' file."
  (let ((file (magnus-onboarding-memory-path instance)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file (insert text))
    file))

(ert-deftest magnus-migrate-discovers-shipped-and-custom-providers ()
  (let ((magnus-provider--registry (copy-hash-table magnus-provider--registry))
        (magnus-migrate-default-provider nil)
        (claude-agent (magnus-instances-create "/tmp" "calm-hare" 'claude))
        (agy-agent (magnus-instances-create "/tmp" "neon-owl" 'agy)))
    (let ((providers (magnus-migrate-destination-providers)))
      (should (memq 'claude providers))
      (should (memq 'codex providers))
      (should (memq 'agy providers)))
    ;; Default prefers Antigravity when migrating from Claude, and Codex from agy.
    (should (eq (magnus-migrate--default-provider claude-agent) 'agy))
    (should (eq (magnus-migrate--default-provider agy-agent) 'codex))
    ;; User customization overrides default unless identical to source.
    (let ((magnus-migrate-default-provider 'codex))
      (should (eq (magnus-migrate--default-provider claude-agent) 'codex)))))

(ert-deftest magnus-migrate-validates-source-memory-and-state ()
  (let* ((root (make-temp-file "magnus-migrate-validate-" t))
         (source (magnus-instances-create root "swift-wolf" 'claude))
         (magnus-instances (list source))
         (magnus-reviews nil))
    (unwind-protect
        (progn
          ;; Missing memory.md fails cleanly.
          (should-error (magnus-migrate--validate-source source)
                        :type 'user-error)
          ;; Empty memory.md fails cleanly.
          (magnus-test-migrate--write-memory source "   \n")
          (should-error (magnus-migrate--validate-source source)
                        :type 'user-error)
          ;; Valid non-empty memory.md passes.
          (magnus-test-migrate--write-memory source "I refactored the parser.\n")
          (should (eq (magnus-migrate--validate-source source) source))
          ;; Headless task is rejected.
          (setf (magnus-instance-kind source) 'headless)
          (should-error (magnus-migrate--validate-source source)
                        :type 'user-error))
      (delete-directory root t))))

(ert-deftest magnus-migrate-stages-handoff-launches-successor-and-retires-source ()
  (let* ((root (make-temp-file "magnus-migrate-ok-" t))
         (source (magnus-instances-create root "swift-wolf" 'claude))
         (trace (expand-file-name "trace.jsonl" root))
         (magnus-instances (list source))
         (magnus-reviews nil)
         (archived nil)
         (created-args nil)
         (forgotten nil))
    (unwind-protect
        (progn
          (magnus-test-migrate--write-memory source "First-person notes.\n")
          (with-temp-file trace (insert "{}\n"))
          (cl-letf (((symbol-function 'magnus--generate-random-name)
                     (lambda (_existing) "neon-owl"))
                    ((symbol-function 'magnus-process-archive)
                     (lambda (inst &optional _skip)
                       (setq archived inst)
                       (setf (magnus-instance-status inst) 'purged)))
                    ((symbol-function 'magnus-migrate--safe-trace)
                     (lambda (_inst) (and archived trace)))
                    ((symbol-function 'magnus-process-create)
                     (lambda (dir name provider initial-message)
                       (setq created-args (list dir name provider initial-message))
                       (magnus-instances-create dir name provider)))
                    ((symbol-function 'magnus-forget-archived-instances)
                     (lambda (list) (setq forgotten list)))
                    ((symbol-function 'magnus-status-refresh) #'ignore))
            (let ((child (magnus-migrate source :provider 'agy)))
              (should (eq archived source))
              (should (equal (magnus-instance-name child) "neon-owl"))
              (should (equal (magnus-instance-effective-predecessor-id child)
                             (magnus-instance-id source)))
              (let ((round-tripped (magnus-instances-deserialize
                                    (magnus-instances-serialize child))))
                (should (equal (magnus-instance-effective-predecessor-id round-tripped)
                               (magnus-instance-id source))))
              (should (eq (nth 2 created-args) 'agy))
              (should (string-search "predecessor-memory.md" (nth 3 created-args)))
              (should (string-search trace (nth 3 created-args)))
              (should (equal forgotten (list source)))
              (let ((copied (expand-file-name
                             ".claude/agents/neon-owl/predecessor-memory.md" root))
                    (handoff (expand-file-name
                              ".claude/agents/neon-owl/handoff.md" root)))
                (should (file-regular-p copied))
                (should (file-regular-p handoff))
                (with-temp-buffer
                  (insert-file-contents copied)
                  (should (equal (buffer-string) "First-person notes.\n")))))))
      (delete-directory root t))))

(ert-deftest magnus-migrate-keeps-predecessor-when-successor-launch-fails ()
  (let* ((root (make-temp-file "magnus-migrate-fail-" t))
         (source (magnus-instances-create root "swift-wolf" 'claude))
         (magnus-instances (list source))
         (magnus-reviews nil)
         (forgotten nil))
    (unwind-protect
        (progn
          (magnus-test-migrate--write-memory source "Important notes.\n")
          (cl-letf (((symbol-function 'magnus--generate-random-name)
                     (lambda (_existing) "broken-owl"))
                    ((symbol-function 'magnus-process-archive)
                     (lambda (inst &optional _skip)
                       (setf (magnus-instance-status inst) 'purged)))
                    ((symbol-function 'magnus-migrate--safe-trace)
                     (lambda (_inst) nil))
                    ((symbol-function 'magnus-process-create)
                     (lambda (&rest _args)
                       (user-error "Cannot find Antigravity executable")))
                    ((symbol-function 'magnus-forget-archived-instances)
                     (lambda (list) (setq forgotten list))))
            (should-error (magnus-migrate source :provider 'agy)
                          :type 'user-error)
            ;; Staged child home is cleaned up and predecessor is NOT forgotten.
            (should-not (file-exists-p
                         (expand-file-name ".claude/agents/broken-owl" root)))
            (should-not forgotten)
            (should (eq (magnus-instance-status source) 'purged))))
      (delete-directory root t))))

(ert-deftest magnus-migrate-claude-spawn-includes-initial-message ()
  (let* ((root (make-temp-file "magnus-migrate-claude-msg-" t))
         (inst (magnus-instances-create root "calm-hare" 'claude))
         (magnus-claude-executable "claude"))
    (unwind-protect
        (let ((cmd (magnus-process--claude-command-with-onboarding
                    inst nil nil "Continue predecessor work")))
          (should (string-search "Continue" cmd))
          (should (string-search "predecessor" cmd)))
      (delete-directory root t))))

(provide 'magnus-migrate-tests)
;;; magnus-migrate-tests.el ends here
