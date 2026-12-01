;;; magnus-migration-adversarial-tests.el --- Succession regressions -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'magnus-migrate-tests)

(ert-deftest magnus-succession-precommit-failure-restores-source-and-handoff ()
  "A failed durable swap restores the predecessor and removes child files."
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-precommit-failure-" t))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source))
           (memory
            (magnus-test-migrate--write-memory source "Do not lose me.\n"))
           restored started)
      (setq magnus-instances (list source))
      (unwind-protect
          (magnus-test-migrate--with-precommit-stubs
            (cl-letf
                (((symbol-function
                   'magnus-forget-replace-archived-instance)
                  (lambda (&rest _) (error "injected durable failure")))
                 ((symbol-function 'magnus-process-start-fresh)
                  (lambda (&rest _) (setq started t)))
                 ((symbol-function 'magnus-migrate--restore-source)
                  (lambda (predecessor status)
                    (should (eq predecessor source))
                    (setq restored t)
                    (setf (magnus-instance-status predecessor) status)
                    t)))
              (should-error
               (magnus-migrate--run source child memory nil nil))
              (should restored)
              (should-not started)
              (should (equal magnus-instances (list source)))
              (should-not (file-exists-p
                           (magnus-migrate--child-home child)))))
        (delete-directory root t)))))

(ert-deftest magnus-succession-commit-warning-still-starts-successor ()
  "A post-commit archive warning cannot resurrect the retired source."
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-commit-warning-" t))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source))
           (memory (magnus-test-migrate--write-memory source "Continue.\n"))
           started restored)
      (setq magnus-instances (list source))
      (unwind-protect
          (magnus-test-migrate--with-precommit-stubs
            (cl-letf
                (((symbol-function
                   'magnus-forget-replace-archived-instance)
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
              (should (eq (magnus-migrate--run
                           source child memory nil nil)
                          child))
              (should (equal magnus-instances (list child)))
              (should (eq started child))
              (should (string-match-p
                       "swift-wolf"
                       (magnus-process--handoff-message child)))
              (should-not restored)))
        (delete-directory root t)))))

(ert-deftest magnus-succession-late-postcommit-error-keeps-child-authoritative ()
  "Unexpected launch-side failures after the swap return the committed child."
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-late-failure-" t))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source))
           (memory (magnus-test-migrate--write-memory source "Continue.\n"))
           restored)
      (setq magnus-instances (list source))
      (unwind-protect
          (magnus-test-migrate--with-precommit-stubs
            (cl-letf
                (((symbol-function
                   'magnus-forget-replace-archived-instance)
                  (lambda (_predecessor successor &rest _options)
                    (setq magnus-instances (list successor))
                    successor))
                 ((symbol-function 'magnus-migrate--postcommit)
                  (lambda (&rest _) (error "late UI observer failure")))
                 ((symbol-function 'magnus-migrate--restore-source)
                  (lambda (&rest _) (setq restored t))))
              (should (eq (magnus-migrate--run
                           source child memory nil nil)
                          child))
              (should (equal magnus-instances (list child)))
              (should-not restored)))
        (delete-directory root t)))))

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
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-final-memory-check-" t))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source))
           (memory (magnus-test-migrate--write-memory source "Final words.\n"))
           swapped restored)
      (setq magnus-instances (list source))
      (unwind-protect
          (cl-letf (((symbol-function 'magnus-migrate--runtime-snapshot)
                     (lambda (_instance) nil))
                    ((symbol-function 'magnus-migrate--freeze-source)
                     (lambda (predecessor _runtime)
                       (setf (magnus-instance-status predecessor) 'purged)
                       (delete-file memory)))
                    ((symbol-function
                      'magnus-forget-replace-archived-instance)
                     (lambda (&rest _) (setq swapped t)))
                    ((symbol-function 'magnus-migrate--restore-source)
                     (lambda (predecessor status)
                       (setq restored t)
                       (setf (magnus-instance-status predecessor) status)
                       t)))
            (should-error
             (magnus-migrate--run source child memory nil nil)
             :type 'user-error)
            (should-not swapped)
            (should restored)
            (should-not (file-exists-p
                         (magnus-migrate--child-home child))))
        (delete-directory root t)))))

(ert-deftest magnus-succession-refuses-a-preexisting-successor-home ()
  "A dormant or attacker-created child home is never overwritten."
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-preexisting-home-" t))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source))
           (memory
            (magnus-test-migrate--write-memory source "Source memory.\n"))
           (home (magnus-migrate--child-home child))
           (sentinel (expand-file-name "keep.txt" home)))
      (unwind-protect
          (progn
            (make-directory home t)
            (with-temp-file sentinel (insert "do not replace"))
            (should-error
             (magnus-migrate--prepare-handoff source child memory nil)
             :type 'user-error)
            (should (equal
                     (with-temp-buffer
                       (insert-file-contents sentinel)
                       (buffer-string))
                     "do not replace")))
        (delete-directory root t)))))

(ert-deftest magnus-succession-never-publishes-two-live-authorities ()
  "A replacement error leaves the original registry unchanged."
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-no-dual-authority-" t))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source))
           (memory (magnus-test-migrate--write-memory source "One owner.\n"))
           snapshots)
      (setq magnus-instances (list source)
            magnus-instances-changed-hook
            (list (lambda ()
                    (push (mapcar #'magnus-instance-id magnus-instances)
                          snapshots))))
      (unwind-protect
          (magnus-test-migrate--with-precommit-stubs
            (cl-letf
                (((symbol-function
                   'magnus-forget-replace-archived-instance)
                  (lambda (&rest _)
                    (run-hooks 'magnus-instances-changed-hook)
                    (error "injected replacement failure")))
                 ((symbol-function 'magnus-migrate--restore-source)
                  (lambda (predecessor status)
                    (setf (magnus-instance-status predecessor) status)
                    t)))
              (should-error
               (magnus-migrate--run source child memory nil nil))
              (dolist (ids snapshots)
                (should-not
                 (and (member "source-agent" ids)
                      (member "child-agent" ids))))))
        (delete-directory root t)))))

(provide 'magnus-migration-adversarial-tests)
;;; magnus-migration-adversarial-tests.el ends here
