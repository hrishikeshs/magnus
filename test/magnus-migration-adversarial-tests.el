;;; magnus-migration-adversarial-tests.el --- Succession regressions -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'magnus-migrate-tests)

(ert-deftest magnus-succession-precommit-failure-restores-source-and-handoff ()
  "A failed durable swap restores the predecessor and removes child files."
  (magnus-test-migrate--fixture
      (root source child memory "Do not lose me.\n")
    (let (restored started snapshots)
      (setq magnus-instances-changed-hook
            (list (lambda ()
                    (push (mapcar #'magnus-instance-id magnus-instances)
                          snapshots))))
      (magnus-test-migrate--with-precommit-stubs
        (cl-letf
            (((symbol-function 'magnus-forget-replace-archived-instance)
              (lambda (&rest _)
                (run-hooks 'magnus-instances-changed-hook)
                (error "injected durable failure")))
             ((symbol-function 'magnus-process-start-fresh)
              (lambda (&rest _) (setq started t)))
             ((symbol-function 'magnus-migrate--restore-source)
              (lambda (predecessor status)
                (should (eq predecessor source))
                (setq restored t)
                (setf (magnus-instance-status predecessor) status)
                t)))
          (should-error (magnus-migrate--run source child nil nil))
          (should restored)
          (should-not started)
          (should (equal magnus-instances (list source)))
          (should snapshots)
          (dolist (ids snapshots) (should (equal ids '("source-agent"))))
          (should-not
           (file-exists-p (magnus-onboarding-agent-home child))))))))

(ert-deftest magnus-succession-commit-warning-still-starts-successor ()
  "A post-commit archive warning cannot resurrect the retired source."
  (magnus-test-migrate--fixture (root source child memory "Continue.\n")
    (let (started restored)
      (magnus-test-migrate--with-precommit-stubs
        (cl-letf
            (((symbol-function 'magnus-forget-replace-archived-instance)
              (lambda (_predecessor successor &rest _options)
                (setq magnus-instances (list successor))
                (signal 'magnus-forget-committed '("cleanup warning"))))
             ((symbol-function 'magnus-process-start-fresh)
              (lambda (successor &optional _initial-message)
                (setq started successor)
                (setf (magnus-instance-status successor) 'running)
                successor))
             ((symbol-function 'magnus-migrate--restore-source)
              (lambda (&rest _) (setq restored t))))
          (should (eq (magnus-migrate--run source child nil nil) child))
          (should (equal magnus-instances (list child)))
          (should (eq started child))
          (should (string-match-p
                   "swift-wolf" (magnus-process--handoff-message child)))
          (should-not restored))))))

(ert-deftest magnus-succession-late-postcommit-error-keeps-child-authoritative ()
  "Unexpected launch-side failures after the swap return the committed child."
  (magnus-test-migrate--fixture (root source child memory "Continue.\n")
    (let (restored)
      (magnus-test-migrate--with-precommit-stubs
        (cl-letf
            (((symbol-function 'magnus-forget-replace-archived-instance)
              (lambda (_predecessor successor &rest _options)
                (setq magnus-instances (list successor))
                successor))
             ((symbol-function 'magnus-migrate--postcommit)
              (lambda (&rest _) (error "late UI observer failure")))
             ((symbol-function 'magnus-migrate--restore-source)
              (lambda (&rest _) (setq restored t))))
          (should (eq (magnus-migrate--run source child nil nil) child))
          (should (equal magnus-instances (list child)))
          (should-not restored))))))

(ert-deftest magnus-succession-postcommit-adopts-reentrant-live-successor ()
  "A changed hook which starts the committed child wins the startup race."
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-postcommit-race-" t))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source))
           (buffer (generate-new-buffer " *magnus-postcommit-child*"))
           (process (make-pipe-process
                     :name (generate-new-buffer-name
                            "magnus-postcommit-child")
                     :buffer buffer :noquery t)))
      (unwind-protect
          (progn
            (setq magnus-instances (list child))
            (setf (magnus-instance-buffer child) buffer
                  (magnus-instance-status child) 'running)
            (cl-letf (((symbol-function 'magnus-coord-register-agent) #'ignore)
                      ((symbol-function 'magnus-status-refresh) #'ignore))
              (should (eq (magnus-migrate--postcommit source child) child)))
            (should (process-live-p process))
            (should (eq (magnus-instance-buffer child) buffer))
            (should (eq (magnus-instance-status child) 'running)))
        (when (process-live-p process)
          (delete-process process))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))
        (delete-directory root t)))))

(ert-deftest magnus-succession-revalidates-memory-after-source-freeze ()
  "A final memory deletion during shutdown blocks the durable swap."
  (magnus-test-migrate--fixture
      (root source child memory "Final words.\n")
    (let (swapped restored)
      (cl-letf (((symbol-function 'magnus-migrate--runtime-snapshot)
                 (lambda (_instance) nil))
                ((symbol-function 'magnus-migrate--freeze-source)
                 (lambda (predecessor _runtime)
                   (setf (magnus-instance-status predecessor) 'purged)
                   (delete-file memory)))
                ((symbol-function 'magnus-forget-replace-archived-instance)
                 (lambda (&rest _) (setq swapped t)))
                ((symbol-function 'magnus-migrate--restore-source)
                 (lambda (predecessor status)
                   (setq restored t)
                   (setf (magnus-instance-status predecessor) status)
                   t)))
        (should-error (magnus-migrate--run source child nil nil)
                      :type 'user-error)
        (should-not swapped)
        (should restored)
        (should-not
         (file-exists-p (magnus-onboarding-agent-home child)))))))

(ert-deftest magnus-succession-refuses-a-preexisting-successor-home ()
  "A dormant or attacker-created child home is never overwritten."
  (magnus-test-migrate--fixture
      (root source child memory "Source memory.\n")
    (let* ((home (magnus-onboarding-agent-home child))
           (sentinel (expand-file-name "keep.txt" home)))
      (make-directory home t)
      (with-temp-file sentinel (insert "do not replace"))
      (should-error (magnus-migrate--prepare-handoff source child memory nil)
                    :type 'user-error)
      (should (equal (with-temp-buffer
                       (insert-file-contents sentinel)
                       (buffer-string))
                     "do not replace")))))

(ert-deftest magnus-succession-preserves-racing-successor-home ()
  "A directory created by another actor during acquisition remains theirs."
  (magnus-test-migrate--fixture (root source child memory "Original.\n")
    (let* ((home (magnus-onboarding-agent-home child))
           (target (magnus-onboarding-predecessor-memory-path child))
           (rename (symbol-function 'rename-file))
           raced)
      (cl-letf (((symbol-function 'rename-file)
                 (lambda (old new &optional ok)
                   (when (and (not raced)
                              (equal (directory-file-name new)
                                     (directory-file-name home)))
                     (setq raced t)
                     (make-directory home t)
                     (with-temp-file target (insert "Other owner.")))
                   (funcall rename old new ok))))
        (should-error
         (magnus-migrate--prepare-handoff source child memory nil)))
      (should raced)
      (should (file-exists-p target))
      (should (equal (with-temp-buffer
                       (insert-file-contents target)
                       (buffer-string))
                     "Other owner."))
      ;; Replace the leaf after publication; rollback must preserve the new owner.
      (delete-directory home t)
      (let ((rename (symbol-function 'rename-file))
            (displaced (concat home "-displaced"))
            replaced)
        (cl-letf (((symbol-function 'rename-file)
                   (lambda (old new &optional ok)
                     (when (and (not replaced)
                                (equal (directory-file-name new)
                                       (directory-file-name home)))
                       (funcall rename old new ok)
                       (setq replaced t
                             old nil)
                       (funcall rename home displaced nil)
                       (make-directory home)
                       (with-temp-file target (insert "New owner.")))
                     (when old (funcall rename old new ok)))))
          (should-error
           (magnus-migrate--prepare-handoff source child memory nil)))
        (should replaced)
        (should (equal (with-temp-buffer
                         (insert-file-contents target)
                         (buffer-string))
                       "New owner.")))
      ;; A quit delivered after the atomic rename must remove our published
      ;; home rather than leaking an uncommitted successor identity.
      (delete-directory home t)
      (let ((rename (symbol-function 'rename-file)))
        (cl-letf (((symbol-function 'rename-file)
                   (lambda (old new &optional ok)
                     (prog1 (funcall rename old new ok)
                       (when (equal (directory-file-name new)
                                    (directory-file-name home))
                         (signal 'quit nil))))))
          (should (eq 'quit
                      (condition-case nil
                          (magnus-migrate--prepare-handoff
                           source child memory nil)
                        (quit 'quit)))))
        (should-not (file-exists-p home))))))

(provide 'magnus-migration-adversarial-tests)
;;; magnus-migration-adversarial-tests.el ends here
