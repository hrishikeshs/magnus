;;; magnus-migrate-tests.el --- Private succession controller tests -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'magnus-migrate)

(defvar magnus-test-migrate--buffers nil)

(defmacro magnus-test-migrate--isolated (&rest body)
  "Run BODY with isolated migration registries and owned buffers."
  (declare (indent 0) (debug t))
  `(let ((magnus-instances nil)
         (magnus-instances-changed-hook nil)
         (magnus-migrate--active (make-hash-table :test #'equal))
         (magnus-reviews nil)
         (magnus-test-migrate--buffers nil))
     (unwind-protect (progn ,@body)
       (dolist (buffer magnus-test-migrate--buffers)
         (when (buffer-live-p buffer)
           (when-let ((process (get-buffer-process buffer)))
             (when (process-live-p process) (delete-process process)))
           (kill-buffer buffer))))))

(defun magnus-test-migrate--source (directory &optional id parent provider)
  "Return a stopped source in DIRECTORY with optional ID, PARENT, PROVIDER."
  (magnus-instance--create
   :id (or id "source-agent") :name (if id "keen-owl" "swift-wolf")
   :directory directory :created-at 10.0
   :provider (or provider 'codex) :kind 'interactive :status 'stopped
   :session-id (concat (or id "source-agent") "-session")
   :memory-parent-id parent))

(defun magnus-test-migrate--child (source id name)
  "Return an unregistered child of SOURCE with ID and NAME."
  (magnus-instance--create
   :id id :name name :directory (magnus-instance-directory source)
   :created-at 20.0 :provider 'codex :kind 'interactive :status 'stopped
   :memory-parent-id (magnus-instance-id source)))

(defun magnus-test-migrate--event-line (role text)
  "Return a provider-neutral fixture JSON line for ROLE and TEXT."
  (json-encode
   `((type . ,(symbol-name role))
     (timestamp . "2026-12-01T10:00:00Z")
     (text . ,text))))

(defun magnus-test-migrate--decode-event (_instance entry)
  "Normalize one provider-neutral test ENTRY."
  (let ((type (alist-get 'type entry)))
    (when (member type '("user" "assistant"))
      (list :role (intern type) :text (alist-get 'text entry)
            :timestamp (alist-get 'timestamp entry)))))

(defun magnus-test-migrate--write-history (file lines)
  "Write JSON LINES to history FILE."
  (with-temp-file file
    (dolist (line lines) (insert line "\n"))))

(defun magnus-test-migrate--runtime (instance &optional ready)
  "Attach a private live pipe runtime to INSTANCE and return it."
  (let* ((buffer (generate-new-buffer " *magnus-test-staged*"))
         (process (make-pipe-process :name "magnus-test-staged"
                                     :buffer buffer :noquery t)))
    (push buffer magnus-test-migrate--buffers)
    (setf (magnus-instance-buffer instance) buffer
          (magnus-instance-status instance) 'running)
    (process-put process 'magnus-process-stage-state 'staged)
    (process-put process 'magnus-process-stage-launch-ready t)
    (when ready (process-put process 'magnus-process-stage-ready t))
    (cons buffer process)))

(defun magnus-test-migrate--discard (instance runtime)
  "Synchronously discard INSTANCE RUNTIME for controller tests."
  (when (and (consp runtime) (processp (cdr runtime)))
    (process-put (cdr runtime) 'magnus-process-stage-state 'discarded)
    (when (process-live-p (cdr runtime)) (delete-process (cdr runtime))))
  (when (buffer-live-p (car runtime)) (kill-buffer (car runtime)))
  (setf (magnus-instance-buffer instance) nil
        (magnus-instance-status instance) 'stopped)
  instance)

(ert-deftest magnus-migrate-exports-visible-history-and-deduplicates-rollouts ()
  (let* ((root (make-temp-file "magnus-migrate-history-" t))
         (first (expand-file-name "first.jsonl" root))
         (second (expand-file-name "second.jsonl" root))
         (source (magnus-test-migrate--source root))
         (bootstrap
          (concat "You are swift-wolf, a Magnus-managed agent. "
                  "Your durable Magnus instance UUID is source-agent.\n\n"
                  "No separate task was supplied.\n\n"
                  "Internal Magnus session marker: marker."))
         (question (magnus-test-migrate--event-line 'user "Question")))
    (unwind-protect
        (progn
          (magnus-test-migrate--write-history
           first (list (magnus-test-migrate--event-line 'user bootstrap)
                       (magnus-test-migrate--event-line 'assistant "Ready")
                       question))
          (magnus-test-migrate--write-history
           second (list question
                        (magnus-test-migrate--event-line 'assistant "Answer")))
          (cl-letf (((symbol-function 'magnus-provider-history-files)
                     (lambda (_instance) (list first second)))
                    ((symbol-function 'magnus-provider-history-entry)
                     #'magnus-test-migrate--decode-event))
            (should
             (equal (mapcar (lambda (event) (plist-get event :text))
                            (magnus-migrate--portable-events source))
                    '("Ready" "Question" "Answer")))))
      (delete-directory root t))))

(ert-deftest magnus-migrate-preserves-task-embedded-in-bootstrap ()
  (let ((source (magnus-test-migrate--source "/tmp"))
        (text
         (concat "You are swift-wolf, a Magnus-managed agent. "
                 "Your durable Magnus instance UUID is source-agent.\n\n"
                 "Initial task from the user:\nFix the parser\n\n"
                 "Internal Magnus session marker: marker.")))
    (should (magnus-migrate--bootstrap-p source text))
    (should (equal (magnus-migrate--bootstrap-task text) "Fix the parser"))))

(ert-deftest magnus-migrate-newborn-may-export-empty-own-segment ()
  "A child can migrate again before receiving any ordinary user dialogue."
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-migrate-newborn-" t))
           (magnus-memory-directory (expand-file-name "memory" root))
           (history (expand-file-name "birth.jsonl" root))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child
                   source "child-agent" "calm-hare"))
           (receipt (make-string 64 ?a))
           (prompt (magnus-migrate--birth-prompt
                    child (expand-file-name "inherited-memory.md" root))))
      (unwind-protect
          (progn
            (magnus-memory-write-segment
             source (list (list :role 'user :text "inherited"
                                :timestamp nil)) 10.0)
            (magnus-test-migrate--write-history
             history
             (list (magnus-test-migrate--event-line 'user prompt)
                   (magnus-test-migrate--event-line
                    'assistant "I am reading the inherited history now.")
                   (magnus-test-migrate--event-line
                    'assistant (json-encode `((receipt . ,receipt))))))
            (cl-letf (((symbol-function 'magnus-provider-history-files)
                       (lambda (_instance) (list history)))
                      ((symbol-function 'magnus-provider-history-entry)
                       #'magnus-test-migrate--decode-event))
              (should-not (magnus-migrate--portable-events child))
              (magnus-memory-write-segment
               child (magnus-migrate--portable-events child) 20.0)
              (should (equal
                       (mapcar (lambda (node) (plist-get node :id))
                               (magnus-memory-lineage "child-agent"))
                       '("source-agent" "child-agent")))))
        (delete-directory root t)))))

(ert-deftest magnus-migrate-parented-ordinary-onboarding-reply-is-portable ()
  "A fresh session on an existing identity is not a synthetic birth turn."
  (let* ((root (make-temp-file "magnus-migrate-parented-session-" t))
         (history (expand-file-name "ordinary.jsonl" root))
         (source (magnus-test-migrate--source root))
         (child (magnus-test-migrate--child source "child-agent" "calm-hare"))
         (prompt (magnus-onboarding-prompt child)))
    (unwind-protect
        (progn
          (magnus-test-migrate--write-history
           history
           (list (magnus-test-migrate--event-line 'user prompt)
                 (magnus-test-migrate--event-line
                  'assistant "Ordinary onboarding reply")))
          (cl-letf (((symbol-function 'magnus-provider-history-files)
                     (lambda (_instance) (list history)))
                    ((symbol-function 'magnus-provider-history-entry)
                     #'magnus-test-migrate--decode-event))
            (should
             (equal (mapcar (lambda (event) (plist-get event :text))
                            (magnus-migrate--portable-events child))
                    '("Ordinary onboarding reply")))))
      (delete-directory root t))))

(ert-deftest magnus-migrate-birth-prompt-uses-standard-onboarding-not-receipt ()
  (let* ((source (magnus-test-migrate--source temporary-file-directory))
         (child (magnus-test-migrate--child source "child-agent" "calm-hare"))
         (path "/private/tmp/magnus lineage/inherited-memory.md")
         (receipt (make-string 64 ?a))
         (prompt (magnus-migrate--birth-prompt child path)))
    (should (string-match-p "You are calm-hare, a Magnus-managed agent" prompt))
    (should (string-match-p (regexp-quote path) prompt))
    (should (string-match-p "new identity" prompt))
    (should-not (string-match-p receipt prompt))))

(ert-deftest magnus-migrate-replacement-reservation-is-exact-and-one-use ()
  (magnus-test-migrate--isolated
    (let* ((source (magnus-test-migrate--source temporary-file-directory))
           (child (magnus-test-migrate--child
                   source "child-agent" "calm-hare"))
           (other (magnus-test-migrate--child
                   source "other-agent" "wise-fox"))
           (token (make-symbol "migration-token"))
           (reservation
            (vector (magnus-instance-id source)
                    (magnus-instance-id child) token nil)))
      (setq magnus-instances (list source))
      (puthash (magnus-instance-id source)
               reservation magnus-migrate--active)
      (should-not (magnus-migrate--claim-replacement source other token))
      (should-not (magnus-migrate--claim-replacement source child 'wrong))
      (should (magnus-migrate--claim-replacement source child token))
      (should-not (magnus-migrate--claim-replacement source child token)))))

(ert-deftest magnus-migrate-rejects-one-way-provider-before-source-freeze ()
  (magnus-test-migrate--isolated
    (let ((magnus-provider--registry
           (copy-hash-table magnus-provider--registry))
          (source (magnus-test-migrate--source temporary-file-directory))
          frozen child-created)
      (setq magnus-instances (list source))
      ;; This adapter could accept a lineage under the old split-capability
      ;; design, but cannot export it for the next migration.
      (magnus-provider-register
       'one-way-fixture
       '((migration-version . magnus-provider-migration-version-1)
         (migration-birth-spec . ignore)
         (migration-birth-evidence-p . ignore)
         (migration-session-id-p . stringp)
         (migration-stage-resume . ignore)
         (start . ignore)
         (running-p . ignore)
         (send . ignore)
         (stop . ignore)
         (resume . ignore)
         (switch-to . ignore)))
      (cl-letf (((symbol-function 'magnus-migrate--freeze-source)
                 (lambda (&rest _) (setq frozen t)))
                ((symbol-function 'magnus-instances-create-child)
                 (lambda (&rest _) (setq child-created t))))
        (should-error
         (magnus-migrate source :provider 'one-way-fixture)
         :type 'user-error)
        (should-not frozen)
        (should-not child-created)
        (should (eq (magnus-instances-get (magnus-instance-id source))
                    source))))))

(ert-deftest magnus-migrate-private-birth-requires-exact-receipt-and-native-history ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-birth-controller-" t))
           (view (expand-file-name "inherited-memory.md" root))
           (history (expand-file-name "native.jsonl" root))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source "child-agent" "calm-hare"))
           (receipt (make-string 64 ?b))
           (session "019f4fa3-aaaa-4bbb-8ccc-123456789abc")
           process prompt)
      (unwind-protect
          (progn
            (with-temp-file view (insert receipt))
            (cl-letf
                (((symbol-function 'magnus-headless-start)
                  (lambda (provider request callbacks)
                    (should (eq provider 'codex))
                    (should (eq (plist-get request :purpose) 'migration-birth))
                    (should-not
                     (string-match-p receipt (plist-get request :prompt)))
                    (setq prompt (plist-get request :prompt))
                    (magnus-test-migrate--write-history
                     history
                     (list (magnus-test-migrate--event-line 'user prompt)
                           (magnus-test-migrate--event-line
                            'assistant
                            (json-encode `((receipt . ,receipt))))))
                    (setq process
                          (make-pipe-process :name "magnus-test-birth-headless"
                                             :noquery t))
                    (funcall
                     (plist-get callbacks :on-complete) process
                     (list :success-p t :provider 'codex :session-id session
                           :structured-result `((receipt . ,receipt))))
                    process))
                 ((symbol-function
                   'magnus-provider-migration-birth-evidence-p)
                  (lambda (instance actual-prompt actual-receipt)
                    (should
                     (equal (magnus-instance-session-id instance) session))
                    (should (equal actual-prompt prompt))
                    (should (equal actual-receipt receipt))
                    t)))
              (let ((magnus-migrate-birth-timeout 0.2))
                (should (equal (magnus-migrate--birth
                                child view receipt "gpt-test" "high")
                               session))
                (should (equal (magnus-instance-session-id child) session))))
            (setf (magnus-instance-session-id child) nil)
            (cl-letf
                (((symbol-function 'magnus-headless-start)
                  (lambda (_provider _request callbacks)
                    (setq process
                          (make-pipe-process :name "magnus-test-wrong-receipt"
                                             :noquery t))
                    (funcall
                     (plist-get callbacks :on-complete) process
                     (list :success-p t :provider 'codex :session-id session
                           :structured-result
                           `((receipt . ,(make-string 64 ?c)))))
                    process))
                 ((symbol-function 'magnus-headless-cancel)
                  (lambda (candidate &optional _force)
                    (when (process-live-p candidate)
                      (delete-process candidate)))))
              (should-error
               (magnus-migrate--birth child view receipt nil nil)
               :type 'user-error)
              (should-not (magnus-instance-session-id child))))
        (when (and process (process-live-p process)) (delete-process process))
        (delete-directory root t)))))

(ert-deftest magnus-migrate-private-birth-rejects-metadata-only-native-session ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-birth-evidence-" t))
           (view (expand-file-name "inherited-memory.md" root))
           (history (expand-file-name "native.jsonl" root))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source "child-agent" "calm-hare"))
           (receipt (make-string 64 ?e))
           (session "019f4fa3-aaaa-4bbb-8ccc-123456789abc")
           process)
      (unwind-protect
          (progn
            (with-temp-file view (insert receipt))
            (cl-letf
                (((symbol-function 'magnus-headless-start)
                  (lambda (_provider request callbacks)
                    ;; A native file and correct stdout receipt are insufficient:
                    ;; persist the prompt but deliberately omit the reply.
                    (magnus-test-migrate--write-history
                     history
                     (list (magnus-test-migrate--event-line
                            'user (plist-get request :prompt))))
                    (setq process
                          (make-pipe-process :name "magnus-test-metadata-only"
                                             :noquery t))
                    (funcall
                     (plist-get callbacks :on-complete) process
                     (list :success-p t :provider 'codex :session-id session
                           :structured-result `((receipt . ,receipt))))
                    process))
                 ((symbol-function 'magnus-provider-history-entry)
                  #'magnus-test-migrate--decode-event)
                 ((symbol-function 'magnus-headless-cancel)
                  (lambda (candidate &optional _force)
                    (when (process-live-p candidate)
                      (delete-process candidate))))
                 ((symbol-function 'accept-process-output)
                  (lambda (&rest _arguments) nil)))
              (let ((magnus-migrate-birth-timeout 0.01))
                (should-error
                 (magnus-migrate--birth child view receipt nil nil)
                 :type 'user-error)
                (should-not (magnus-instance-session-id child)))))
        (when (and process (process-live-p process)) (delete-process process))
        (delete-directory root t)))))

(defmacro magnus-test-migrate--with-controller-stubs (&rest body)
  "Run BODY with provider transport and UI effects locally stubbed."
  (declare (indent 0) (debug t))
  `(cl-letf (((symbol-function 'magnus-migrate--runtime-snapshot)
              (lambda (_instance) nil))
             ((symbol-function 'magnus-migrate--freeze-source)
              (lambda (instance _runtime)
                (setf (magnus-instance-status instance) 'purged
                      (magnus-instance-purged-at instance) 20.0)))
             ((symbol-function 'magnus-migrate--portable-events)
              (lambda (_source)
                (list (list :role 'user :text "Inherited question"
                            :timestamp nil)
                      (list :role 'assistant :text "Inherited answer"
                            :timestamp nil))))
             ((symbol-function 'magnus-migrate--receipt)
              (lambda () (make-string 64 ?d)))
             ((symbol-function 'magnus-migrate--birth)
              (lambda (child _path _receipt _model _effort)
                (let ((session "019f4fa3-aaaa-4bbb-8ccc-123456789abc"))
                  (setf (magnus-instance-session-id child) session)
                  session)))
             ((symbol-function 'magnus-process-stage-resume)
              (lambda (child _session _model _effort)
                (magnus-test-migrate--runtime child t)))
             ((symbol-function 'magnus-process-discard-staged-resume)
              #'magnus-test-migrate--discard)
             ((symbol-function 'magnus-coord-register-agent) #'ignore)
             ((symbol-function 'magnus-status-refresh) #'ignore))
     ,@body))

(ert-deftest magnus-migrate-controller-keeps-child-private-until-atomic-swap ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-controller-success-" t))
           (magnus-memory-directory (expand-file-name "memory" root))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source "child-agent" "calm-hare"))
           (ready-count 0)
           (magnus-process-ready-hook
            (list (lambda (instance)
                    (should (eq instance child))
                    (cl-incf ready-count)))))
      (setq magnus-instances (list source))
      (unwind-protect
          (magnus-test-migrate--with-controller-stubs
            (cl-letf
                (((symbol-function 'magnus-forget-replace-archived-instance)
                  (lambda (predecessor successor &rest options)
                    (should (eq predecessor source))
                    (should (eq successor child))
                    (should-not (memq child magnus-instances))
                    (should (funcall (plist-get options :readiness-p)
                                     predecessor successor))
                    (setq magnus-instances (list successor))
                    successor)))
              (should (eq (magnus-migrate--run source child "gpt-test" "high")
                          child))
              (should (equal magnus-instances (list child)))
              (should (= ready-count 1))
              ;; Adoption removes the private-stage marker completely so
              ;; normal provider stop/sentinel paths publish lifecycle state.
              (should-not
               (process-get
                (get-buffer-process (magnus-instance-buffer child))
                'magnus-process-stage-state))
              (should (magnus-memory-read-node "source-agent"))
              (should (file-regular-p
                       (magnus-memory-materialization-path "child-agent")))))
        (delete-directory root t)))))

(ert-deftest magnus-migrate-controller-rolls-back-segment-view-and-source ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-controller-rollback-" t))
           (magnus-memory-directory (expand-file-name "memory" root))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source "child-agent" "calm-hare")))
      (setq magnus-instances (list source))
      (unwind-protect
          (magnus-test-migrate--with-controller-stubs
            (cl-letf
                (((symbol-function 'magnus-forget-replace-archived-instance)
                  (lambda (&rest _) (error "injected commit failure"))))
              (should-error (magnus-migrate--run source child nil nil))
              (should (equal magnus-instances (list source)))
              (should (eq (magnus-instance-status source) 'stopped))
              (should-not (magnus-memory-read-node "source-agent"))
              (should-not
               (file-exists-p
                (magnus-memory-materialization-path "child-agent")))))
        (delete-directory root t)))))

(ert-deftest magnus-migrate-incomplete-forget-rollback-retains-recovery-evidence ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-controller-indeterminate-" t))
           (magnus-memory-directory (expand-file-name "memory" root))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source "child-agent" "calm-hare"))
           restored)
      (setq magnus-instances (list source))
      (unwind-protect
          (magnus-test-migrate--with-controller-stubs
            (cl-letf
                (((symbol-function 'magnus-forget-replace-archived-instance)
                  (lambda (&rest _)
                    (signal 'magnus-forget-rollback-incomplete
                            '("home restore failed"))))
                 ((symbol-function 'magnus-migrate--restore-source)
                  (lambda (&rest _) (setq restored t))))
              (should-error (magnus-migrate--run source child nil nil)
                            :type 'magnus-forget-rollback-incomplete)
              (should-not restored)
              (should (magnus-memory-read-node "source-agent"))
              (should-not
               (file-exists-p
                (magnus-memory-materialization-path "child-agent")))))
        (delete-directory root t)))))

(ert-deftest magnus-migrate-rollback-preserves-newer-child-runtime-and-memory ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-controller-child-reentry-" t))
           (magnus-memory-directory (expand-file-name "memory" root))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source "child-agent" "calm-hare"))
           (real-discard
            (symbol-function 'magnus-process-discard-staged-resume))
           replacement restored)
      ;; Exercise the local provider-neutral cleanup path directly.
      (setf (magnus-instance-provider child) 'claude)
      (setq magnus-instances (list source))
      (unwind-protect
          (magnus-test-migrate--with-controller-stubs
            (cl-letf
                (((symbol-function 'magnus-process-discard-staged-resume)
                  real-discard)
                 ((symbol-function 'magnus-forget-replace-archived-instance)
                  (lambda (&rest _)
                    (setq replacement (magnus-test-migrate--runtime child t))
                    (error "replacement won during commit")))
                 ((symbol-function 'magnus-migrate--restore-source)
                  (lambda (&rest _) (setq restored t))))
              (should-error (magnus-migrate--run source child nil nil))
              (should-not restored)
              (should (process-live-p (cdr replacement)))
              (should (magnus-memory-read-node "source-agent"))
              (should
               (file-exists-p
                (magnus-memory-materialization-path "child-agent")))))
        (delete-directory root t)))))

(ert-deftest magnus-migrate-rollback-adopts-surviving-exact-source-runtime ()
  (magnus-test-migrate--isolated
    (let* ((source (magnus-test-migrate--source temporary-file-directory))
           (runtime (magnus-test-migrate--runtime source))
           resurrected)
      (setq magnus-instances (list source))
      (setf (magnus-instance-status source) 'purged)
      (cl-letf (((symbol-function 'magnus-process-resurrect-purged)
                 (lambda (_instance) (setq resurrected t)))
                ((symbol-function 'magnus-coord-register-agent) #'ignore))
        (should (magnus-migrate--restore-source source 'running))
        (should-not resurrected)
        (should (eq (magnus-instance-status source) 'running))
        (should (eq (magnus-instance-buffer source) (car runtime)))))))

(ert-deftest magnus-migrate-freeze-drains-runtime-even-when-archive-signals ()
  (magnus-test-migrate--isolated
    (let* ((source (magnus-test-migrate--source temporary-file-directory))
           (runtime (magnus-test-migrate--runtime source))
           (magnus-migrate-stop-timeout 0))
      (cl-letf (((symbol-function 'magnus-process-archive)
                 (lambda (&rest _) (error "observer failed"))))
        (should-error (magnus-migrate--freeze-source source runtime))
        (should-not (process-live-p (cdr runtime)))))))

(ert-deftest magnus-migrate-freeze-preserves-reentrant-replacement-runtime ()
  (magnus-test-migrate--isolated
    (let* ((source (magnus-test-migrate--source temporary-file-directory))
           (captured (magnus-test-migrate--runtime source))
           (magnus-migrate-stop-timeout 0)
           replacement)
      (cl-letf (((symbol-function 'magnus-process-archive)
                 (lambda (&rest _)
                   (setq replacement (magnus-test-migrate--runtime source))
                   (error "observer installed replacement"))))
        (should-error (magnus-migrate--freeze-source source captured))
        (should-not (process-live-p (cdr captured)))
        (should (process-live-p (cdr replacement)))
        (setq magnus-instances (list source))
        (cl-letf (((symbol-function 'magnus-coord-register-agent) #'ignore))
          (should (magnus-migrate--restore-source source 'running))
          (should (eq (magnus-instance-buffer source) (car replacement))))))))

(ert-deftest magnus-migrate-committed-condition-never-resurrects-predecessor ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-controller-committed-" t))
           (magnus-memory-directory (expand-file-name "memory" root))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source "child-agent" "calm-hare")))
      (setq magnus-instances (list source))
      (unwind-protect
          (magnus-test-migrate--with-controller-stubs
            (cl-letf
                (((symbol-function 'magnus-forget-replace-archived-instance)
                  (lambda (_source successor &rest _)
                    (setq magnus-instances (list successor))
                    (signal 'magnus-forget-committed '("late cleanup")))))
              (should (eq (magnus-migrate--run source child nil nil) child))
              (should (equal magnus-instances (list child)))
              (should (magnus-memory-read-node "source-agent"))
              (should (file-regular-p
                       (magnus-memory-materialization-path "child-agent")))))
        (delete-directory root t)))))

(ert-deftest magnus-migrate-two-successions-form-one-parent-chain ()
  (magnus-test-migrate--isolated
    (let* ((root (make-temp-file "magnus-controller-two-hop-" t))
           (magnus-memory-directory (expand-file-name "memory" root))
           (source (magnus-test-migrate--source root))
           (child (magnus-test-migrate--child source "child-agent" "calm-hare"))
           (grandchild
            (magnus-instance--create
             :id "grandchild-agent" :name "wise-fox" :directory root
             :created-at 30.0 :provider 'codex :kind 'interactive
             :status 'stopped :memory-parent-id "child-agent")))
      (setq magnus-instances (list source))
      (unwind-protect
          (magnus-test-migrate--with-controller-stubs
            (cl-letf
                (((symbol-function 'magnus-forget-replace-archived-instance)
                  (lambda (_source successor &rest options)
                    (should (funcall (plist-get options :readiness-p)
                                     (car magnus-instances) successor))
                    (setq magnus-instances (list successor))
                    successor)))
              (magnus-migrate--run source child nil nil)
              ;; Discard the first promoted test pipe before staging the next;
              ;; the controller's source-runtime freeze is stubbed above.
              (when-let ((process (get-buffer-process
                                   (magnus-instance-buffer child))))
                (delete-process process))
              (setf (magnus-instance-buffer child) nil
                    (magnus-instance-status child) 'stopped)
              (magnus-migrate--run child grandchild nil nil)
              (should
               (equal (mapcar (lambda (node) (plist-get node :id))
                              (magnus-memory-lineage "child-agent"))
                      '("source-agent" "child-agent")))
              (should (equal magnus-instances (list grandchild)))))
        (delete-directory root t)))))

(ert-deftest magnus-migrate-has-no-dynamic-launch-context-to-leak ()
  (dolist (symbol '(magnus-process--birth-context
                    magnus-process--launch-model
                    magnus-process--launch-effort
                    magnus-process--launch-read-directory
                    magnus-process--defer-coordination))
    (should-not (boundp symbol))))

(provide 'magnus-migrate-tests)
;;; magnus-migrate-tests.el ends here
