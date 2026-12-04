;;; magnus-migrate-tests.el --- Agent succession controller tests -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'magnus-migrate)

(defvar magnus-test-migrate--buffers nil)

(defmacro magnus-test-migrate--isolated (&rest body)
  "Run BODY with isolated migration state and owned test runtimes."
  (declare (indent 0) (debug t))
  `(let ((magnus-instances nil)
         (magnus-instances-changed-hook nil)
         (magnus-process-ready-hook nil)
         (magnus-migrate--active (make-hash-table :test #'equal))
         (magnus-provider--registry
          (copy-hash-table magnus-provider--registry))
         (magnus-reviews nil)
         (magnus-test-migrate--buffers nil))
     (unwind-protect
         (progn ,@body)
       (dolist (buffer magnus-test-migrate--buffers)
         (when (buffer-live-p buffer)
           (when-let ((process (get-buffer-process buffer)))
             (when (process-live-p process)
               (delete-process process)))
           (kill-buffer buffer))))))

(defun magnus-test-migrate--source
    (directory &optional id provider predecessor status)
  "Return a source in DIRECTORY with optional identity metadata."
  (magnus-instance--create
   :id (or id "source-agent")
   :name (if id "keen-owl" "swift-wolf")
   :directory (directory-file-name directory)
   :created-at 10.0
   :provider (or provider 'codex)
   :kind 'interactive
   :status (or status 'stopped)
   :session-id nil
   :predecessor-id predecessor))

(defun magnus-test-migrate--child (source &optional id name provider)
  "Return an unregistered dormant successor of SOURCE."
  (magnus-instance--create
   :id (or id "child-agent")
   :name (or name "calm-hare")
   :directory (magnus-instance-directory source)
   :created-at 20.0
   :provider (or provider 'codex)
   :kind 'interactive
   :status 'stopped
   :session-id nil
   :predecessor-id (magnus-instance-id source)))

(defun magnus-test-migrate--write-memory (instance contents)
  "Write INSTANCE's first-person memory with CONTENTS and return its path."
  (let ((file (magnus-onboarding-memory-path instance)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (insert contents))
    file))

(defun magnus-test-migrate--ordinary-operations (&optional start running-p)
  "Return an ordinary interactive provider table using START and RUNNING-P."
  `((start . ,(or start #'ignore))
    (running-p . ,(or running-p #'ignore))
    (send . ignore)
    (stop . ignore)
    (resume . ignore)
    (switch-to . ignore)))

(defun magnus-test-migrate--live-buffer (instance)
  "Give INSTANCE a live ordinary provider runtime and return its buffer."
  (let* ((buffer (generate-new-buffer " *magnus-test-successor*"))
         (_process
          (make-pipe-process
           :name "magnus-test-successor" :buffer buffer :noquery t)))
    (push buffer magnus-test-migrate--buffers)
    (setf (magnus-instance-buffer instance) buffer
          (magnus-instance-status instance) 'running)
    buffer))

(defmacro magnus-test-migrate--with-precommit-stubs (&rest body)
  "Run BODY with source freeze and UI side effects locally stubbed."
  (declare (indent 0) (debug t))
  `(cl-letf (((symbol-function 'magnus-migrate--runtime-snapshot)
              (lambda (_instance) nil))
             ((symbol-function 'magnus-migrate--freeze-source)
              (lambda (instance _runtime)
                (setf (magnus-instance-status instance) 'purged
                      (magnus-instance-purged-at instance) 20.0)))
             ((symbol-function 'magnus-coord-register-agent) #'ignore)
             ((symbol-function 'magnus-status-refresh) #'ignore))
     ,@body))

(cl-defmacro magnus-test-migrate--fixture
    ((root source child memory contents) &rest body)
  "Run BODY with a registered SOURCE, dormant CHILD, and memory CONTENTS."
  (declare (indent 1) (debug ((symbolp symbolp symbolp symbolp form) body)))
  `(magnus-test-migrate--isolated
     (let* ((,root (make-temp-file "magnus-migration-" t))
            (,source (magnus-test-migrate--source ,root))
            (,child (magnus-test-migrate--child ,source))
            (,memory (magnus-test-migrate--write-memory ,source ,contents)))
       (setq magnus-instances (list ,source))
       (unwind-protect
           (progn ,@body)
         (delete-directory ,root t)))))

(ert-deftest magnus-migrate-requires-a-safe-nonempty-first-person-memory ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-memory-required-" t))
           (source (magnus-test-migrate--source root))
           (file (magnus-onboarding-memory-path source))
           (target (expand-file-name "actual-memory.md" root)))
      (unwind-protect
          (progn
            (should-error (magnus-migrate--source-memory source)
                          :type 'user-error)
            (magnus-test-migrate--write-memory source "  \n\t")
            (should-error (magnus-migrate--source-memory source)
                          :type 'user-error)
            (delete-file file)
            (with-temp-file target (insert "I remember the work."))
            (make-symbolic-link target file)
            (should-error (magnus-migrate--source-memory source)
                          :type 'user-error)
            (delete-file file)
            (with-temp-file file (insert "I remember the work."))
            (should (equal (magnus-migrate--source-memory source) file)))
        (delete-directory root t)))))

(ert-deftest magnus-migrate-handoff-snapshot-is-byte-exact-and-private ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-memory-handoff-" t))
           (source (magnus-test-migrate--source root nil 'codex))
           (child (magnus-test-migrate--child source))
           (source-memory
            (magnus-test-migrate--write-memory
             source "I chose SQLite.\n\nUnfinished: add recovery tests.\n"))
           home)
      (unwind-protect
          (progn
            (setq home
                  (car (magnus-migrate--prepare-handoff
                        source child source-memory nil)))
            (let ((copy (magnus-onboarding-predecessor-memory-path child))
                  (handoff (magnus-onboarding-handoff-path child)))
              (should (equal (magnus-migrate--file-digest source-memory)
                             (magnus-migrate--file-digest copy)))
              (should (= (logand (file-modes home) #o777) #o700))
              (should (= (logand (file-modes copy) #o777) #o600))
              (should (= (logand (file-modes handoff) #o777) #o600))
              (should (string-match-p
                       (regexp-quote copy)
                       (magnus-process--handoff-message child)))
              (should-not
               (file-exists-p (expand-file-name "continuation.md" home)))))
        (delete-directory root t)))))

(ert-deftest magnus-migrate-handoff-message-is-concrete-and-natural ()
  (let* ((source (magnus-test-migrate--source
                  temporary-file-directory nil 'codex))
         (memory "/tmp/calm-hare/predecessor-memory.md")
         (trace "/tmp/source-session.jsonl")
         (message (magnus-migrate--handoff-text source memory trace)))
    (should (string-match-p "swift-wolf" message))
    (should (string-match-p "Codex agent" message))
    (should (string-match-p (regexp-quote memory) message))
    (should (string-match-p (regexp-quote trace) message))
    (should (string-match-p "memory file is the primary handoff" message))
    (should (string-match-p "use your own judgment" message))
    (should-not (string-match-p "memory parent" message))
    (should-not (string-match-p "inherited-memory" message))
    (should-not (string-match-p "\\_<PATH\\_>" message))))

(ert-deftest magnus-migrate-handoff-omits-unavailable-trace-text ()
  (let* ((source (magnus-test-migrate--source temporary-file-directory))
         (message
          (magnus-migrate--handoff-text
           source "/tmp/predecessor-memory.md" nil)))
    (should-not (string-match-p "raw session trace" message))))

(ert-deftest magnus-migrate-trace-discovery-is-strictly-best-effort ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-optional-trace-" t))
           (source (magnus-test-migrate--source root))
           (safe (expand-file-name "trace.jsonl" root))
           (directory (expand-file-name "not-a-file" root)))
      (unwind-protect
          (progn
            (with-temp-file safe (insert "{}\n"))
            (make-directory directory)
            (cl-letf (((symbol-function 'magnus-trace-resolve-file)
                       (lambda (_source) safe)))
              (should (equal (magnus-migrate--safe-trace source) safe)))
            (cl-letf (((symbol-function 'magnus-trace-resolve-file)
                       (lambda (_source) directory)))
              (should-not (magnus-migrate--safe-trace source)))
            (cl-letf (((symbol-function 'magnus-trace-resolve-file)
                       (lambda (_source) (error "provider trace failed"))))
              (should-not (magnus-migrate--safe-trace source))))
        (delete-directory root t)))))

(ert-deftest magnus-migrate-discovers-an-ordinary-gemini-adapter ()
  (magnus-test-migrate--isolated
    (magnus-provider-register
     'gemini (magnus-test-migrate--ordinary-operations))
    (magnus-provider-register
     'partial-provider
     '((start . ignore) (running-p . ignore) (stop . ignore)))
    (let ((providers (magnus-migrate-destination-providers)))
      (should (memq 'gemini providers))
      (should-not (memq 'partial-provider providers))
      (should (eq (magnus-migrate--require-destination 'gemini) 'gemini))
      (should-error (magnus-migrate--require-destination 'partial-provider)
                    :type 'user-error))))

(ert-deftest magnus-migrate-gemini-receives-handoff-through-ordinary-start ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-gemini-handoff-" t))
           (source (magnus-test-migrate--source root nil 'codex))
           (child (magnus-test-migrate--child
                   source "child-agent" "calm-hare" 'gemini))
           (memory
            (magnus-test-migrate--write-memory source "I own the parser.\n"))
           (trace (expand-file-name "source.jsonl" root))
           received)
      (setq magnus-instances (list source))
      (unwind-protect
          (progn
            (with-temp-file trace (insert "{}\n"))
            (magnus-provider-register
             'gemini
             (magnus-test-migrate--ordinary-operations
              (lambda (instance &optional initial-message)
                (setq received initial-message)
                (magnus-test-migrate--live-buffer instance))
              (lambda (instance)
                (and (buffer-live-p (magnus-instance-buffer instance)) t))))
            (magnus-test-migrate--with-precommit-stubs
              (cl-letf
                  (((symbol-function
                     'magnus-forget-replace-archived-instance)
                    (lambda (predecessor successor &rest options)
                      (should (eq predecessor source))
                      (should-not (plist-get options :migration-token))
                      (should (functionp
                               (plist-get options :commit-validator)))
                      (funcall (plist-get options :commit-validator))
                      (should-not (memq successor magnus-instances))
                      (should (eq (magnus-instance-status successor) 'stopped))
                      (should-not (magnus-instance-session-id successor))
                      (setq magnus-instances (list successor))
                      successor)))
                (should (eq (magnus-migrate--run
                             source child trace nil)
                            child))))
            (should (eq (magnus-instance-status child) 'running))
            (should (string-match-p "swift-wolf" received))
            (should (string-match-p "Codex agent" received))
            (should
             (string-match-p
              (regexp-quote (magnus-onboarding-predecessor-memory-path child))
              received))
            (should (string-match-p (regexp-quote trace) received)))
        (delete-directory root t)))))

(ert-deftest magnus-migrate-provider-launch-failure-keeps-stopped-successor ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-launch-failure-" t))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source))
           (memory (magnus-test-migrate--write-memory source "Carry on.\n"))
           restored saved)
      (setq magnus-instances (list source))
      (unwind-protect
          (magnus-test-migrate--with-precommit-stubs
            (cl-letf
                (((symbol-function
                   'magnus-forget-replace-archived-instance)
                  (lambda (_predecessor successor &rest _options)
                    (setq magnus-instances (list successor))
                    successor))
                 ((symbol-function 'magnus-process-start-fresh)
                  (lambda (_instance &optional _message)
                    (error "Gemini executable unavailable")))
                 ((symbol-function 'magnus-persistence-save)
                  (lambda () (setq saved t)))
                 ((symbol-function 'magnus-migrate--restore-source)
                  (lambda (&rest _) (setq restored t))))
              (should (eq (magnus-migrate--run
                           source child nil nil)
                          child))
              (should (equal magnus-instances (list child)))
              (should (eq (magnus-instance-status child) 'stopped))
              (should-not (magnus-instance-buffer child))
              (should saved)
              (should-not restored)
              (should (file-regular-p
                       (magnus-onboarding-predecessor-memory-path child)))))
        (delete-directory root t)))))

(ert-deftest magnus-migrate-archived-source-needs-neither-session-nor-provider ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-retired-provider-" t))
           (source
            (magnus-test-migrate--source
             root nil 'retired-harness nil 'purged))
           observed)
      (setq magnus-instances (list source))
      (unwind-protect
          (progn
            (should-not (magnus-instance-session-id source))
            (magnus-test-migrate--write-memory source "Old harness memory.\n")
            (magnus-provider-register
             'gemini (magnus-test-migrate--ordinary-operations))
            ;; The absent source adapter makes trace texture unavailable, but
            ;; source validation and succession remain provider-independent.
            (should-not (magnus-migrate--safe-trace source))
            (cl-letf (((symbol-function 'magnus-forget-record-names)
                       (lambda (_directory) nil))
                      ((symbol-function 'magnus--generate-random-name)
                       (lambda (_existing) "calm-hare"))
                      ((symbol-function 'magnus-migrate--run)
                       (lambda (actual-source child trace token)
                         (setq observed
                               (list actual-source child trace token))
                         child)))
              (let ((child (magnus-migrate source :provider 'gemini)))
                (should (eq (car observed) source))
                (should (eq (magnus-instance-provider child) 'gemini))
                (should (equal
                         (magnus-instance-effective-predecessor-id child)
                         (magnus-instance-id source))))))
        (delete-directory root t)))))

(ert-deftest magnus-migrate-fresh-name-reserves-dormant-and-archived-names ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-fresh-successor-name-" t))
           (source (magnus-test-migrate--source root))
           (dormant (expand-file-name ".claude/agents/old-hare" root))
           seen)
      (unwind-protect
          (progn
            (make-directory dormant t)
            (setq magnus-instances (list source))
            (cl-letf (((symbol-function 'magnus-forget-record-names)
                       (lambda (_directory) '("grave-owl")))
                      ((symbol-function 'magnus--generate-random-name)
                       (lambda (existing)
                         (setq seen existing)
                         "new-fox")))
              (should (equal (magnus-migrate--fresh-name source) "new-fox"))
              (should (member "swift-wolf" seen))
              (should (member "old-hare" seen))
              (should (member "grave-owl" seen))))
        (delete-directory root t)))))

(ert-deftest magnus-migrate-replacement-reservation-is-exact-and-one-use ()
  (magnus-test-migrate--isolated
    (let* ((source (magnus-test-migrate--source temporary-file-directory))
           (child (magnus-test-migrate--child source))
           (other (magnus-test-migrate--child
                   source "other-agent" "wise-fox"))
           (token (list child)))
      (setq magnus-instances (list source))
      (puthash (magnus-instance-id source) token magnus-migrate--active)
      (should-not (magnus-migrate--claim-replacement source other token))
      (should-not (magnus-migrate--claim-replacement source child (list child)))
      (should (magnus-migrate--claim-replacement source child token))
      (should-not (magnus-migrate--claim-replacement source child token)))))

(ert-deftest magnus-migrate-resolves-trace-captured-during-freeze ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-migrate-late-trace-" t))
           (graveyard (make-temp-file "magnus-migrate-late-grave-" t))
           (magnus-forgotten-agents-directory graveyard)
           (source (magnus-test-migrate--source root nil 'codex nil 'stopped))
           (child (magnus-test-migrate--child source))
           (token (list child))
           (trace (expand-file-name "late-trace.jsonl" root))
           (trace-ready nil))
      (setq magnus-instances (list source))
      (puthash (magnus-instance-id source) token magnus-migrate--active)
      (unwind-protect
          (progn
            (magnus-test-migrate--write-memory source "Memory before freeze.\n")
            (with-temp-file trace (insert "{}\n"))
            (cl-letf (((symbol-function 'magnus-migrate--runtime-snapshot)
                       (lambda (_instance) nil))
                      ((symbol-function 'magnus-migrate--freeze-source)
                       (lambda (inst _runtime)
                         (magnus-process--publish-archived inst)
                         (setq trace-ready t)))
                      ((symbol-function 'magnus-migrate--safe-trace)
                       (lambda (_inst) (and trace-ready trace)))
                      ((symbol-function 'magnus-persistence-save) #'ignore)
                      ((symbol-function 'magnus-coord-register-agent) #'ignore)
                      ((symbol-function 'magnus-coord-unregister-agent) #'ignore)
                      ((symbol-function 'magnus-coord-reconcile) #'ignore)
                      ((symbol-function 'magnus-process-start-fresh) #'ignore))
              (should (eq (magnus-migrate--run source child nil token) child))
              (with-temp-buffer
                (insert-file-contents (magnus-onboarding-handoff-path child))
                (should (string-search trace (buffer-string))))))
        (delete-directory root t)
        (delete-directory graveyard t)))))

(ert-deftest magnus-migrate-handoff-retires-after-successor-writes-memory ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-migrate-own-mem-" t))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source)))
      (unwind-protect
          (progn
            (make-directory (magnus-onboarding-agent-home child) t)
            ;; Before writing own memory, missing handoff artifacts must fail.
            (should-error (magnus-process--handoff-message child))
            ;; Once successor establishes its own non-empty memory.md, handoff
            ;; is no longer required for sessionless restarts.
            (magnus-test-migrate--write-memory child "My own successor memory.\n")
            (should-not (magnus-process--handoff-message child)))
        (delete-directory root t)))))

(ert-deftest magnus-migrate-chdir-guards-unstarted-handoff-and-keeps-lineage ()
  (magnus-test-migrate--isolated
    (let* ((root-a (make-temp-file "magnus-migrate-chdir-a-" t))
           (root-b (make-temp-file "magnus-migrate-chdir-b-" t))
           (graveyard (make-temp-file "magnus-migrate-chdir-grave-" t))
           (magnus-forgotten-agents-directory graveyard)
           (source (magnus-test-migrate--source root-a nil 'claude nil 'purged))
           (child (magnus-test-migrate--child source))
           (token (list child)))
      (setq magnus-instances (list source))
      (puthash (magnus-instance-id source) token magnus-migrate--active)
      (unwind-protect
          (progn
            (magnus-test-migrate--write-memory source "Original project memory.\n")
            (cl-letf (((symbol-function 'magnus-persistence-save) #'ignore)
                      ((symbol-function 'magnus-coord-register-agent) #'ignore)
                      ((symbol-function 'magnus-coord-unregister-agent) #'ignore)
                      ((symbol-function 'magnus-coord-reconcile) #'ignore)
                      ((symbol-function 'magnus-process-start-fresh) #'ignore))
              (magnus-migrate--run source child nil token))
            ;; Unstarted successor without session or own memory cannot chdir yet.
            (should-error (magnus-process-chdir child root-b) :type 'user-error)
            ;; After moving to root-b later, predecessor lineage remains resolvable.
            (setf (magnus-instance-directory child) root-b)
            (let ((lineage (magnus-forget-predecessor-lineage child))
                  (summary (magnus-forget-predecessor-summary child)))
              (should (= (length lineage) 1))
              (should (equal (magnus-instance-id (car lineage))
                             (magnus-instance-id source)))
              (should (equal (plist-get summary :id)
                             (magnus-instance-id source)))))
        (delete-directory root-a t)
        (delete-directory root-b t)
        (delete-directory graveyard t)))))

(ert-deftest magnus-migrate-default-provider-honors-customization ()
  (magnus-test-migrate--isolated
    (let* ((source (magnus-test-migrate--source
                    temporary-file-directory nil 'codex))
           (magnus-migrate-default-provider 'agy))
      (magnus-provider-register
       'agy (magnus-test-migrate--ordinary-operations))
      (should (eq (magnus-migrate--default-provider source) 'agy)))))

(provide 'magnus-migrate-tests)
;;; magnus-migrate-tests.el ends here
