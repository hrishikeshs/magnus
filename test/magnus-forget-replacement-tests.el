;;; magnus-forget-replacement-tests.el --- Atomic successor commit tests -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'magnus-forget)
(require 'magnus-migrate)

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
  "Return a fresh dormant successor fixture in DIRECTORY.
Optional ID and NAME make collision fixtures concise."
  (magnus-instance--create
   :id (or id "successor-id") :name (or name "swift-hare")
   :directory directory :provider 'codex :kind 'interactive :status 'stopped
   :session-id nil :buffer nil :created-at 30.0
   :predecessor-id "predecessor-id"))

(defun magnus-test-forget-replacement--unrelated
    (directory id name &optional parent)
  "Return an unrelated stopped fixture in DIRECTORY with ID and NAME.
PARENT, when non-nil, is its predecessor."
  (magnus-instance--create
   :id id :name name :directory directory :provider 'codex
   :kind 'interactive :status 'stopped :session-id (concat id "-session")
   :created-at 5.0 :predecessor-id parent))

(defun magnus-test-forget-replacement--home (instance)
  "Return INSTANCE's managed project home."
  (directory-file-name
   (file-name-directory (magnus-onboarding-memory-path instance))))

(defun magnus-test-forget-replacement--disk-ids ()
  "Return durable instance IDs from the validated state file."
  (mapcar #'magnus-instance-id (magnus-persistence--read-state)))

(cl-defmacro magnus-test-forget-replacement--fixture
    ((root project source successor) &rest body)
  "Run BODY with a real SOURCE home and dormant SUCCESSOR in PROJECT."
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

(ert-deftest magnus-forget-replacement-commits-one-authoritative-registry ()
  (magnus-test-forget-replacement--fixture (root project source successor)
    (let* ((unrelated
            (magnus-test-forget-replacement--unrelated
             project "other-id" "keen-owl"))
           (real-save (symbol-function 'magnus-persistence-save))
           snapshots
           (changed 0))
      (setq magnus-instances (list source unrelated)
            magnus-instances-changed-hook
            (list (lambda () (cl-incf changed))))
      (cl-letf (((symbol-function 'magnus-persistence-save)
                 (lambda ()
                   (push (mapcar #'magnus-instance-id magnus-instances)
                         snapshots)
                   (funcall real-save)))
                ((symbol-function 'magnus-coord-reconcile) #'ignore))
        (should
         (eq (magnus-forget-replace-archived-instance
              source successor)
             successor)))
      (should (equal magnus-instances (list successor unrelated)))
      (should (equal (magnus-test-forget-replacement--disk-ids)
                     '("successor-id" "other-id")))
      (should (= changed 1))
      (should (eq (magnus-instance-status successor) 'stopped))
      (should-not (magnus-instance-buffer successor))
      (should-not (magnus-instance-session-id successor))
      (should (file-directory-p (magnus-forget-record-directory source)))
      (should (equal (magnus-forget-record-names project) '("calm-owl")))
      (let ((summary (magnus-forget-predecessor-summary successor)))
        (should (equal (plist-get summary :id) "predecessor-id"))
        (should (equal (plist-get summary :name) "calm-owl"))
        (should (eq (plist-get summary :provider) 'claude))
        (should (numberp (plist-get summary :forgotten-at))))
      (should
       (equal (mapcar #'magnus-instance-id
                      (magnus-forget-predecessor-lineage successor))
              '("predecessor-id")))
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
          source successor)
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
              source successor)
             successor))
        (should (equal (magnus-test-forget-replacement--disk-ids)
                       '("successor-id")))
        (should (file-directory-p
                 (magnus-forget-record-directory source)))))))

(ert-deftest magnus-forget-replacement-record-cleanup-failure-is-incomplete ()
  "A retained rollback record is recovery evidence, not a clean rollback."
  (magnus-test-forget-replacement--fixture (root project source successor)
    (let ((real-write (symbol-function 'magnus-persistence--atomic-write))
          (real-delete-directory (symbol-function 'delete-directory))
          (record-directory (magnus-forget-record-directory source)))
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
           ((symbol-function 'delete-directory)
            (lambda (directory &optional recursive trash)
              (if (string= (directory-file-name (expand-file-name directory))
                           (directory-file-name
                            (expand-file-name record-directory)))
                  (signal 'file-error '("injected record cleanup failure"))
                (funcall real-delete-directory directory recursive trash))))
           ((symbol-function 'magnus-coord-reconcile) #'ignore))
        (should-error
         (magnus-forget-replace-archived-instance
          source successor)
         :type 'magnus-forget-rollback-incomplete)
        (should (equal magnus-instances (list source)))
        (should (equal (magnus-test-forget-replacement--disk-ids)
                       '("predecessor-id")))
        (should (file-directory-p
                 (magnus-test-forget-replacement--home source)))
        (should (file-directory-p record-directory))
        (should (file-regular-p
                 (expand-file-name "home/memory.md" record-directory)))))))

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
          source successor)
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
         source successor))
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
        source successor)
       :type 'user-error)
      (should (equal magnus-instances (list replacement)))
      (should (file-directory-p
               (magnus-test-forget-replacement--home source)))
      (should-not (file-exists-p (magnus-forget-record-directory source))))))

(ert-deftest magnus-forget-replacement-rejects-invalid-successor-metadata ()
  (magnus-test-forget-replacement--fixture (root project source successor)
    (let ((buffer (generate-new-buffer " *magnus-nonfresh-successor*")))
      (unwind-protect
          (progn
            (setq magnus-instances (list source))
            (dolist (mutate
                     (list
                      (lambda (candidate)
                        (setf (magnus-instance-predecessor-id candidate)
                              "someone-else"))
                      (lambda (candidate)
                        (setf (magnus-instance-provider candidate) nil))
                      (lambda (candidate)
                        (setf (magnus-instance-status candidate) 'running))
                      (lambda (candidate)
                        (setf (magnus-instance-session-id candidate)
                              "provider-session"))
                      (lambda (candidate)
                        (setf (magnus-instance-buffer candidate) buffer))))
              (let ((candidate (copy-sequence successor)))
                (funcall mutate candidate)
                (should-error
                 (magnus-forget-replace-archived-instance source candidate)
                 :type 'user-error)))
            (should (equal magnus-instances (list source)))
            (should (file-directory-p
                     (magnus-test-forget-replacement--home source)))
            (should-not
             (file-exists-p (magnus-forget-record-directory source))))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest magnus-forget-records-preserve-a-linear-successor-chain ()
  (magnus-test-forget-replacement--fixture (root project source successor)
    (setq magnus-instances (list source))
    (cl-letf (((symbol-function 'magnus-coord-reconcile) #'ignore))
      (magnus-forget-replace-archived-instance
       source successor)
      (setf (magnus-instance-status successor) 'purged
            (magnus-instance-purged-at successor) 40.0)
      (make-directory (magnus-test-forget-replacement--home successor) t)
      (with-temp-file
          (expand-file-name
           "memory.md" (magnus-test-forget-replacement--home successor))
        (insert "Successor memory.\n"))
      (let ((grandchild
             (magnus-instance--create
              :id "grandchild-id" :name "bright-fox" :directory project
              :provider 'claude :kind 'interactive :status 'stopped
              :created-at 50.0 :predecessor-id "successor-id")))
        (magnus-forget-replace-archived-instance
         successor grandchild)
        (should
         (equal (mapcar #'magnus-instance-id
                        (magnus-forget-predecessor-lineage grandchild))
                '("successor-id" "predecessor-id")))
        (should
         (equal (sort (magnus-forget-record-names project) #'string<)
                '("calm-owl" "swift-hare")))))))

(ert-deftest magnus-forget-replacement-rejects-boundary-identity-collisions ()
  (magnus-test-forget-replacement--fixture (root project source successor)
    (dolist (intruder
             (list
              (magnus-test-forget-replacement--successor
               project "successor-id" "impostor")
              (magnus-test-forget-replacement--unrelated
               project "intruder-id" "wise-wren" "predecessor-id")))
      (let ((real-move (symbol-function 'magnus-forget--move-home)) mutated)
        (setq magnus-instances (list source))
        (cl-letf (((symbol-function 'magnus-forget--move-home)
                   (lambda (plan)
                     (funcall real-move plan)
                     (unless mutated
                       (setq mutated t)
                       (push intruder magnus-instances)))))
          (should-error
           (magnus-forget-replace-archived-instance source successor)
           :type 'user-error)))
      (should (equal magnus-instances (list intruder source)))
      (should-not (memq successor magnus-instances))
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
               source successor)
              :type 'magnus-forget-committed))))
      (should (string-match-p "cleanup exploded" (error-message-string error))))
    (should (equal magnus-instances (list successor)))
    (should (equal (magnus-test-forget-replacement--disk-ids)
                   '("successor-id")))
    (should-not (file-exists-p
                 (magnus-test-forget-replacement--home source)))
    (should (file-directory-p (magnus-forget-record-directory source)))))

(ert-deftest magnus-forget-reservation-blocks-public-forget-not-replacement ()
  "Only migration's atomic replacement may consume its reserved parent."
  (magnus-test-forget-replacement--fixture (root project source successor)
    (let ((token (list successor))
          (magnus-migrate--active (make-hash-table :test #'equal)))
      (setq magnus-instances (list source))
      (puthash (magnus-instance-id source) token magnus-migrate--active)
      (should-error (magnus-forget-archived-instances (list source))
                    :type 'user-error)
      (should (equal magnus-instances (list source)))
      (should-error
       (magnus-forget-replace-archived-instance
        source successor)
       :type 'user-error)
      (should
       (eq (magnus-forget-replace-archived-instance
            source successor
            :migration-token token)
           successor))
      (should-not (car token))
      (should (equal magnus-instances (list successor))))))

(ert-deftest magnus-forget-replacement-revalidates-handoff-at-commit-boundary ()
  "A handoff lost during archive I/O prevents the durable successor swap."
  (magnus-test-forget-replacement--fixture (root project source successor)
    (let* ((home (magnus-onboarding-agent-home successor))
           (memory (magnus-onboarding-predecessor-memory-path successor))
           (handoff (magnus-onboarding-handoff-path successor))
           (token (list successor))
           (magnus-migrate--active (make-hash-table :test #'equal))
           (prepare (symbol-function 'magnus-forget--prepare-record))
           owner)
      (make-directory home t)
      (with-temp-file memory (insert "Predecessor snapshot.\n"))
      (with-temp-file handoff (insert "Continue predecessor work.\n"))
      (setq owner (cons home (magnus-migrate--file-identity home))
            magnus-instances (list source))
      (puthash (magnus-instance-id source) token magnus-migrate--active)
      (magnus-persistence-save)
      (cl-letf (((symbol-function 'magnus-forget--prepare-record)
                 (lambda (&rest arguments)
                   (prog1 (apply prepare arguments)
                     (delete-file memory)))))
        (should-error
         (magnus-forget-replace-archived-instance
          source successor
          :migration-token token
          :commit-validator
          (lambda ()
            (magnus-migrate--validate-handoff successor owner)))))
      (should (equal magnus-instances (list source)))
      (should (equal (magnus-test-forget-replacement--disk-ids)
                     '("predecessor-id")))
      (should (file-directory-p
               (magnus-test-forget-replacement--home source)))
      (should-not (file-exists-p (magnus-forget-record-directory source))))))

(ert-deftest magnus-forget-replacement-save-quit-restores-authority-first ()
  (magnus-test-forget-replacement--fixture (root project source successor)
    (setq magnus-instances (list source))
    (magnus-persistence-save)
    (let ((restore (symbol-function 'magnus-forget--restore-homes))
          observed)
      (cl-letf (((symbol-function 'magnus-forget--save-required)
                 (lambda () (signal 'quit nil)))
                ((symbol-function 'magnus-forget--restore-homes)
                 (lambda (plans)
                   (setq observed (copy-sequence magnus-instances))
                   (funcall restore plans))))
        (should (eq 'quit
                    (condition-case nil
                        (magnus-forget-replace-archived-instance source successor)
                      (quit 'quit)))))
      (should (equal observed (list source)))
      (should (equal (magnus-test-forget-replacement--disk-ids)
                     '("predecessor-id")))
      (should-not (file-exists-p (magnus-forget-record-directory source))))))

(ert-deftest magnus-forget-reservation-exemption-cannot-leak-reentrantly ()
  "A real trace teardown hook cannot forget the reserved predecessor."
  (magnus-test-forget-replacement--fixture (root project source successor)
    (setq magnus-instances (list source))
    (magnus-persistence-save)
    (let ((trace (generate-new-buffer " *magnus-reserved-trace*"))
          (token (list successor))
          (magnus-migrate--active (make-hash-table :test #'equal))
          nested-attempted)
      (unwind-protect
          (progn
            (puthash (magnus-instance-id source) token magnus-migrate--active)
            (with-current-buffer trace
              (setq-local magnus-trace--instance source)
              (add-hook
               'kill-buffer-hook
               (lambda ()
                 (setq nested-attempted t)
                 (magnus-forget-archived-instances (list source)))
               nil t))
            (should-error
             (magnus-forget-replace-archived-instance
              source successor :migration-token token)
             :type 'user-error)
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
           (token (list successor))
           (magnus-migrate--active (make-hash-table :test #'equal))
           nested-error)
      (setq magnus-instances (list source))
      (puthash (magnus-instance-id source) token magnus-migrate--active)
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
                         source intruder)
                        :type 'user-error)))
               nil t))
            (should
             (eq (magnus-forget-replace-archived-instance
                  source successor :migration-token token)
                 successor))
            (should-not (car token))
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
