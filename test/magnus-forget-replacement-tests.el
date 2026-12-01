;;; magnus-forget-replacement-tests.el --- Atomic successor commit tests -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'magnus-forget)

(defmacro magnus-test-forget-replacement--isolated (&rest body)
  "Run BODY with isolated registries and forget-owned persistent caches."
  (declare (indent 0) (debug t))
  `(let ((magnus-instances nil)
         (magnus-instances-changed-hook nil)
         (magnus-reviews nil)
         (magnus--agents-index nil)
         (magnus-attention-queue nil)
         (magnus-attention-current nil)
         (magnus-attention--focus-timer nil)
         (magnus-health--state (make-hash-table :test #'equal))
         (magnus-coord--buffer-ticks (make-hash-table :test #'equal))
         (magnus-coord--last-nudge (make-hash-table :test #'equal))
         (magnus-coord--presence-states (make-hash-table :test #'equal))
         (magnus-coord--context-warned (make-hash-table :test #'equal))
         (magnus-coord--attention-data (make-hash-table :test #'equal))
         (magnus-coord--attention-save-timer nil)
         (magnus-coord--presence-retry-timer nil)
         (magnus-background--queue nil)
         (magnus-background--active nil)
         (magnus-background--dispatching nil))
     ,@body))

(defun magnus-test-forget-replacement--source (directory)
  "Return an archived predecessor fixture in DIRECTORY."
  (magnus-instance--create
   :id "predecessor-id" :name "calm-owl" :directory directory
   :provider 'claude :kind 'interactive :status 'purged
   :session-id "predecessor-session" :created-at 10.0 :purged-at 20.0))

(defun magnus-test-forget-replacement--successor (directory &optional id name)
  "Return a staged, ready successor fixture in DIRECTORY.
Optional ID and NAME make collision fixtures concise."
  (magnus-instance--create
   :id (or id "successor-id") :name (or name "swift-hare")
   :directory directory :provider 'codex :kind 'interactive :status 'running
   :session-id "successor-session" :created-at 30.0
   :memory-parent-id "predecessor-id"))

(defun magnus-test-forget-replacement--unrelated
    (directory id name &optional parent)
  "Return an unrelated stopped fixture in DIRECTORY with ID and NAME.
PARENT, when non-nil, is its memory parent."
  (magnus-instance--create
   :id id :name name :directory directory :provider 'codex
   :kind 'interactive :status 'stopped :session-id (concat id "-session")
   :created-at 5.0 :memory-parent-id parent))

(defun magnus-test-forget-replacement--home (instance)
  "Return INSTANCE's managed project home."
  (directory-file-name
   (file-name-directory (magnus-onboarding-memory-path instance))))

(defun magnus-test-forget-replacement--disk-ids ()
  "Return durable instance IDs from the validated state file."
  (mapcar #'magnus-instance-id (magnus-persistence--read-state)))

(cl-defmacro magnus-test-forget-replacement--fixture
    ((root project source successor) &rest body)
  "Run BODY with a real SOURCE home and staged SUCCESSOR in PROJECT."
  (declare (indent 1) (debug ((symbolp symbolp symbolp symbolp) body)))
  `(magnus-test-forget-replacement--isolated
     (let* ((,root (make-temp-file "magnus-forget-replacement-" t))
            (,project (expand-file-name "project" ,root))
            (magnus-forgotten-agents-directory
             (expand-file-name "graveyard" ,root))
            (magnus-state-file (expand-file-name "state.el" ,root))
            (magnus-agents-index-file (expand-file-name "index.el" ,root))
            (magnus-attention-data-file
             (expand-file-name "attention.el" ,root))
            (,source (magnus-test-forget-replacement--source ,project))
            (,successor
             (magnus-test-forget-replacement--successor ,project)))
       (unwind-protect
           (progn
             (make-directory
              (magnus-test-forget-replacement--home ,source) t)
             (with-temp-file
                 (expand-file-name
                  "memory.md"
                  (magnus-test-forget-replacement--home ,source))
               (insert "Predecessor memory.\n"))
             ,@body)
         (delete-directory ,root t)))))

(defun magnus-test-forget-replacement--ready-p
    (expected-source expected-successor source successor)
  "Confirm exact SOURCE and SUCCESSOR against EXPECTED-SOURCE pair."
  (and (eq source expected-source) (eq successor expected-successor)))

(ert-deftest magnus-forget-replacement-commits-one-authoritative-registry ()
  (magnus-test-forget-replacement--fixture (root project source successor)
    (let* ((unrelated
            (magnus-test-forget-replacement--unrelated
             project "other-id" "keen-owl"))
           (real-save (symbol-function 'magnus-persistence-save))
           snapshots
           (readiness-checks 0)
           (changed 0)
           deleted-materializations)
      (setq magnus-instances (list source unrelated)
            magnus-instances-changed-hook
            (list (lambda () (cl-incf changed))))
      (cl-letf (((symbol-function 'magnus-persistence-save)
                 (lambda ()
                   (push (mapcar #'magnus-instance-id magnus-instances)
                         snapshots)
                   (funcall real-save)))
                ((symbol-function 'magnus-memory-delete-materialization)
                 (lambda (instance-id)
                   (push instance-id deleted-materializations)))
                ((symbol-function 'magnus-coord-reconcile) #'ignore))
        (should
         (eq (magnus-forget-replace-archived-instance
              source successor
              :readiness-p
              (lambda (given-source given-successor)
                (cl-incf readiness-checks)
                (magnus-test-forget-replacement--ready-p
                 source successor given-source given-successor)))
             successor)))
      (should (equal magnus-instances (list successor unrelated)))
      (should (equal (magnus-test-forget-replacement--disk-ids)
                     '("successor-id" "other-id")))
      (should (= changed 1))
      (should (= readiness-checks 1))
      (should (equal deleted-materializations '("predecessor-id")))
      (should (file-directory-p (magnus-forget-record-directory source)))
      (should-not
       (file-exists-p (magnus-test-forget-replacement--home source)))
      (should-not
       (file-exists-p
        (expand-file-name ".magnus-forget-predecessor-id"
                          (file-name-directory
                           (magnus-test-forget-replacement--home source)))))
      (dolist (ids snapshots)
        (should-not (and (member "predecessor-id" ids)
                         (member "successor-id" ids)))))))

(ert-deftest magnus-forget-replacement-save-failure-rolls-back-for-retry ()
  (magnus-test-forget-replacement--fixture (root project source successor)
    (let ((real-write (symbol-function 'magnus-persistence--atomic-write))
          failed
          forbidden-write)
      (setq magnus-instances (list source))
      (magnus-persistence-save)
      (cl-letf
          (((symbol-function 'magnus-persistence--atomic-write)
            (lambda (file contents)
              (let* ((records (car (read-from-string contents)))
                     (old (cl-find "predecessor-id" records :test #'equal
                                   :key (lambda (record)
                                          (plist-get record :id))))
                     (new (cl-find "successor-id" records :test #'equal
                                   :key (lambda (record)
                                          (plist-get record :id)))))
                (when (and old new)
                  (setq forbidden-write t))
                (when (and new (not failed))
                  (setq failed t)
                  (signal 'file-error '("injected replacement failure"))))
              (funcall real-write file contents)))
           ((symbol-function 'magnus-coord-reconcile) #'ignore))
        (should-error
         (magnus-forget-replace-archived-instance
          source successor :readiness-p (lambda (_source _successor) t))
         :type 'file-error)
        (should failed)
        (should-not forbidden-write)
        (should (equal magnus-instances (list source)))
        (should (equal (magnus-test-forget-replacement--disk-ids)
                       '("predecessor-id")))
        (should (file-directory-p
                 (magnus-test-forget-replacement--home source)))
        (should-not
         (file-exists-p (magnus-forget-record-directory source)))
        (should
         (eq (magnus-forget-replace-archived-instance
              source successor :readiness-p (lambda (_source _successor) t))
             successor))
        (should (equal (magnus-test-forget-replacement--disk-ids)
                       '("successor-id")))
        (should (file-directory-p
                 (magnus-forget-record-directory source)))))))

(ert-deftest magnus-forget-replacement-incomplete-home-rollback-keeps-source-authoritative ()
  "Failed commit and home restore never publish the uncommitted successor."
  (magnus-test-forget-replacement--fixture (root project source successor)
    (let ((real-write (symbol-function 'magnus-persistence--atomic-write)))
      (setq magnus-instances (list source))
      (magnus-persistence-save)
      (cl-letf
          (((symbol-function 'magnus-persistence--atomic-write)
            (lambda (file contents)
              (let ((records (car (read-from-string contents))))
                (when (cl-find "successor-id" records :test #'equal
                               :key (lambda (record) (plist-get record :id)))
                  (signal 'file-error '("injected replacement failure"))))
              (funcall real-write file contents)))
           ((symbol-function 'magnus-forget--restore-homes)
            (lambda (_plans) nil))
           ((symbol-function 'magnus-coord-reconcile) #'ignore))
        (should-error
         (magnus-forget-replace-archived-instance
          source successor :readiness-p (lambda (_source _successor) t))
         :type 'magnus-forget-rollback-incomplete)
        (should (equal magnus-instances (list source)))
        (should (equal (magnus-test-forget-replacement--disk-ids)
                       '("predecessor-id")))
        (should-not (file-exists-p
                     (magnus-test-forget-replacement--home source)))
        (should (file-directory-p
                 (magnus-forget-record-directory source)))))))

(ert-deftest magnus-forget-replacement-preserves-late-unrelated-change ()
  (magnus-test-forget-replacement--fixture (root project source successor)
    (let ((existing
           (magnus-test-forget-replacement--unrelated
            project "existing-id" "bright-crow"))
          (newcomer
           (magnus-test-forget-replacement--unrelated
            project "newcomer-id" "bold-hare"))
          mutated)
      (setq magnus-instances (list source existing))
      (cl-letf (((symbol-function 'magnus-forget--close-instance-buffers)
                 (lambda (_instance)
                   (unless mutated
                     (setq mutated t
                           magnus-instances
                           (append magnus-instances (list newcomer))))))
                ((symbol-function 'magnus-coord-reconcile) #'ignore))
        (magnus-forget-replace-archived-instance
         source successor :readiness-p (lambda (_source _successor) t)))
      (should (equal magnus-instances (list successor existing newcomer)))
      (should (equal (magnus-test-forget-replacement--disk-ids)
                     '("successor-id" "existing-id" "newcomer-id"))))))

(ert-deftest magnus-forget-replacement-rejects-stale-source-before-mutation ()
  (magnus-test-forget-replacement--fixture (root project source successor)
    (let ((replacement
           (magnus-instance--create
            :id "predecessor-id" :name "replacement" :directory project
            :provider 'claude :kind 'interactive :status 'purged
            :session-id "replacement-session" :created-at 11.0
            :purged-at 21.0)))
      (setq magnus-instances (list replacement))
      (should-error
       (magnus-forget-replace-archived-instance
        source successor :readiness-p (lambda (_source _successor) t))
       :type 'user-error)
      (should (equal magnus-instances (list replacement)))
      (should (file-directory-p
               (magnus-test-forget-replacement--home source)))
      (should-not (file-exists-p (magnus-forget-record-directory source))))))

(ert-deftest magnus-forget-replacement-rejects-unconfirmed-successor-metadata ()
  (magnus-test-forget-replacement--fixture (root project source successor)
    (let ((wrong-parent
           (magnus-test-forget-replacement--successor
            project "wrong-parent-id" "wrong-parent"))
          (missing-provider
           (magnus-test-forget-replacement--successor
            project "missing-provider-id" "missing-provider"))
          (missing-session
           (magnus-test-forget-replacement--successor
            project "missing-session-id" "missing-session")))
      (setf (magnus-instance-memory-parent-id wrong-parent) "someone-else"
            (magnus-instance-provider missing-provider) nil
            (magnus-instance-session-id missing-session) nil)
      (setq magnus-instances (list source))
      (dolist (candidate (list wrong-parent missing-provider missing-session))
        (should-error
         (magnus-forget-replace-archived-instance
          source candidate :readiness-p (lambda (_source _successor) t))
         :type 'user-error))
      (should-error
       (magnus-forget-replace-archived-instance source successor)
       :type 'user-error)
      (should (equal magnus-instances (list source)))
      (should (file-directory-p
               (magnus-test-forget-replacement--home source)))
      (should-not (file-exists-p (magnus-forget-record-directory source))))))

(ert-deftest magnus-forget-replacement-rejects-replaced-successor-at-boundary ()
  (magnus-test-forget-replacement--fixture (root project source successor)
    (let ((impostor
           (magnus-test-forget-replacement--successor
            project "successor-id" "impostor")))
      (setq magnus-instances (list source))
      (should-error
       (magnus-forget-replace-archived-instance
        source successor
        :readiness-p
        (lambda (_source _successor)
          (push impostor magnus-instances)
          t))
       :type 'user-error)
      (should (memq source magnus-instances))
      (should (memq impostor magnus-instances))
      (should-not (memq successor magnus-instances))
      (should (file-directory-p
               (magnus-test-forget-replacement--home source)))
      (should-not (file-exists-p (magnus-forget-record-directory source))))))

(ert-deftest magnus-forget-replacement-rejects-boundary-parent-claim ()
  (magnus-test-forget-replacement--fixture (root project source successor)
    (let ((intruder
           (magnus-test-forget-replacement--unrelated
            project "intruder-id" "wise-wren" "predecessor-id")))
      (setq magnus-instances (list source))
      (should-error
       (magnus-forget-replace-archived-instance
        source successor
        :readiness-p
        (lambda (_source _successor)
          (push intruder magnus-instances)
          t))
       :type 'user-error)
      (should (memq source magnus-instances))
      (should (memq intruder magnus-instances))
      (should (file-directory-p
               (magnus-test-forget-replacement--home source)))
      (should-not (file-exists-p (magnus-forget-record-directory source))))))

(ert-deftest magnus-forget-replacement-postcommit-error-is-explicitly-committed ()
  (magnus-test-forget-replacement--fixture (root project source successor)
    (setq magnus-instances (list source))
    (let ((error
           (cl-letf (((symbol-function 'magnus-forget--post-commit)
                      (lambda (_plans) (error "cleanup exploded"))))
             (should-error
              (magnus-forget-replace-archived-instance
               source successor
               :readiness-p (lambda (_source _successor) t))
              :type 'magnus-forget-committed))))
      (should (string-match-p "cleanup exploded" (error-message-string error))))
    (should (equal magnus-instances (list successor)))
    (should (equal (magnus-test-forget-replacement--disk-ids)
                   '("successor-id")))
    (should-not (file-exists-p
                 (magnus-test-forget-replacement--home source)))
    (should (file-directory-p (magnus-forget-record-directory source)))))

(ert-deftest magnus-forget-replacement-rejects-reused-provider-session ()
  "A successor cannot claim the predecessor's provider session as new."
  (magnus-test-forget-replacement--fixture (root project source successor)
    (setf (magnus-instance-provider successor) 'claude
          (magnus-instance-session-id successor)
          (magnus-instance-session-id source))
    (setq magnus-instances (list source))
    (should-error
     (magnus-forget-replace-archived-instance
      source successor :readiness-p (lambda (_source _successor) t))
     :type 'user-error)
    (should (equal magnus-instances (list source)))
    (should (file-directory-p
             (magnus-test-forget-replacement--home source)))))

(ert-deftest magnus-forget-reservation-blocks-public-forget-not-replacement ()
  "Only migration's atomic replacement may consume its reserved parent."
  (magnus-test-forget-replacement--fixture (root project source successor)
    (let ((token (make-symbol "migration-token"))
          claimed)
      (setq magnus-instances (list source))
      (cl-letf (((symbol-function 'magnus-migrate-active-p)
                 (lambda (instance) (eq instance source)))
                ((symbol-function 'magnus-migrate--claim-replacement)
                 (lambda (given-source given-successor given-token)
                   (when (and (eq given-source source)
                              (eq given-successor successor)
                              (eq given-token token)
                              (not claimed))
                     (setq claimed t)))))
      (should-error (magnus-forget-archived-instances (list source))
                    :type 'user-error)
      (should (equal magnus-instances (list source)))
      (should-error
       (magnus-forget-replace-archived-instance
        source successor :readiness-p (lambda (_source _successor) t))
       :type 'user-error)
      (should
       (eq (magnus-forget-replace-archived-instance
            source successor
            :migration-token token
            :readiness-p (lambda (_source _successor) t))
           successor)))
      (should claimed)
      (should (equal magnus-instances (list successor))))))

(ert-deftest magnus-forget-reservation-exemption-cannot-leak-reentrantly ()
  "A real trace teardown hook cannot forget the reserved predecessor."
  (magnus-test-forget-replacement--fixture (root project source successor)
    (setq magnus-instances (list source))
    (magnus-persistence-save)
    (let ((trace (generate-new-buffer " *magnus-reserved-trace*"))
          (token (make-symbol "migration-token"))
          claimed
          nested-attempted)
      (unwind-protect
          (progn
            (with-current-buffer trace
              (setq-local magnus-trace--instance source)
              (add-hook
               'kill-buffer-hook
               (lambda ()
                 (setq nested-attempted t)
                 (magnus-forget-archived-instances (list source)))
               nil t))
            (cl-letf (((symbol-function 'magnus-migrate-active-p)
                       (lambda (instance) (eq instance source)))
                      ((symbol-function 'magnus-migrate--claim-replacement)
                       (lambda (given-source given-successor given-token)
                         (when (and (eq given-source source)
                                    (eq given-successor successor)
                                    (eq given-token token)
                                    (not claimed))
                           (setq claimed t)))))
              (should-error
               (magnus-forget-replace-archived-instance
                source successor
                :migration-token token
                :readiness-p (lambda (_source _successor) t))
               :type 'user-error))
            (should nested-attempted)
            (should (equal magnus-instances (list source)))
            (should (equal (magnus-test-forget-replacement--disk-ids)
                           '("predecessor-id")))
            (should (file-directory-p
                     (magnus-test-forget-replacement--home source)))
            (should-not (file-exists-p
                         (magnus-forget-record-directory source))))
        (when (buffer-live-p trace)
          (with-current-buffer trace
            (setq-local kill-buffer-hook nil))
          (kill-buffer trace))))))

(ert-deftest magnus-forget-reservation-rejects-reentrant-replacement ()
  "A trace hook cannot replace a reserved parent with another successor."
  (magnus-test-forget-replacement--fixture (root project source successor)
    (let* ((intruder
            (magnus-test-forget-replacement--successor
             project "other-child" "other-hare"))
           (trace (generate-new-buffer " *magnus-replacement-trace*"))
           (token (make-symbol "migration-token"))
           claimed nested-error)
      (setq magnus-instances (list source))
      (magnus-persistence-save)
      (unwind-protect
          (progn
            (with-current-buffer trace
              (setq-local magnus-trace--instance source)
              (add-hook
               'kill-buffer-hook
               (lambda ()
                 (setq nested-error
                       (should-error
                        (magnus-forget-replace-archived-instance
                         source intruder
                         :readiness-p (lambda (_source _successor) t))
                        :type 'user-error)))
               nil t))
            (cl-letf (((symbol-function 'magnus-migrate-active-p)
                       (lambda (instance) (eq instance source)))
                      ((symbol-function 'magnus-migrate--claim-replacement)
                       (lambda (given-source given-successor given-token)
                         (when (and (eq given-source source)
                                    (eq given-successor successor)
                                    (eq given-token token)
                                    (not claimed))
                           (setq claimed t)))))
              (should
               (eq (magnus-forget-replace-archived-instance
                    source successor
                    :migration-token token
                    :readiness-p (lambda (_source _successor) t))
                   successor)))
            (should claimed)
            (should nested-error)
            (should (equal magnus-instances (list successor)))
            (should (equal (magnus-test-forget-replacement--disk-ids)
                           '("successor-id"))))
        (when (buffer-live-p trace)
          (with-current-buffer trace
            (setq-local kill-buffer-hook nil))
          (kill-buffer trace))))))

(provide 'magnus-forget-replacement-tests)
;;; magnus-forget-replacement-tests.el ends here
