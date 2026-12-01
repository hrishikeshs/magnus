;;; magnus-memory-tests.el --- Immutable migration memory tests -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'magnus-memory)

(defmacro magnus-test-memory--isolated (&rest body)
  "Run BODY with a private memory store and instance registry."
  (declare (indent 0) (debug t))
  `(let* ((root (make-temp-file "magnus-memory-test-" t))
          (magnus-memory-directory (expand-file-name "memory" root))
          (magnus-instances nil)
          (magnus-instances-changed-hook nil))
     (unwind-protect
         (progn ,@body)
       (delete-directory root t))))

(defun magnus-test-memory--event (role text &optional timestamp)
  "Return one portable ROLE and TEXT event with optional TIMESTAMP."
  (list :role role :text text
        :timestamp (or timestamp "2026-12-01T12:00:00Z")))

(defun magnus-test-memory--instance (id name &optional parent provider)
  "Return stable instance ID and NAME with optional PARENT and PROVIDER."
  (magnus-instance--create
   :id id :name name :directory "/tmp/project"
   :created-at '(27000 100 0 0) :provider (or provider 'codex)
   :kind 'interactive :status 'stopped :session-id (concat "session-" id)
   :memory-parent-id parent))

(ert-deftest magnus-memory-segment-round-trips-and-verifies-checksum ()
  (magnus-test-memory--isolated
    (let* ((events (list (magnus-test-memory--event 'user "Question")
                         (magnus-test-memory--event 'assistant "Answer")))
           (instance (magnus-test-memory--instance "agent-a" "swift-wolf"))
           (written (magnus-memory-write-segment instance events 10.0))
           (file (magnus-memory-node-path "agent-a"))
           (read (magnus-memory-read-node "agent-a")))
      (should (equal written read))
      (should (equal (plist-get read :events) events))
      (should (string-match-p magnus-memory--checksum-regexp
                              (plist-get read :checksum)))
      (should (= (logand (file-modes magnus-memory-directory) #o777) #o700))
      (should (= (logand (file-modes file) #o777) #o600))
      ;; Integrity covers metadata and dialogue, not only the filename.
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (search-forward "Question")
        (replace-match "Tampered")
        (write-region (point-min) (point-max) file nil 'quiet))
      (should-error (magnus-memory-read-node "agent-a")))))

(ert-deftest magnus-memory-segment-preserves-repeated-events ()
  (magnus-test-memory--isolated
    (let* ((event (magnus-test-memory--event 'user "again"))
           (instance (magnus-test-memory--instance "agent-a" "swift-wolf")))
      (magnus-memory-write-segment instance (list event event) 10.0)
      (should (equal (plist-get (magnus-memory-read-node "agent-a") :events)
                     (list event event))))))

(ert-deftest magnus-memory-checksum-ignores-json-pretty-print-preference ()
  (magnus-test-memory--isolated
    (let ((instance (magnus-test-memory--instance "agent-a" "swift-wolf"))
          (json-encoding-pretty-print t)
          (json-encoding-separator ", ")
          (json-encoding-object-sort-predicate #'string<)
          (json-null :ambient-null)
          (json-false nil))
      (magnus-memory-write-segment
       instance (list (magnus-test-memory--event 'user "stable")) 10.0)
      (let ((json-encoding-pretty-print nil))
        (should (equal (plist-get (magnus-memory-read-node "agent-a") :id)
                       "agent-a"))))))

(ert-deftest magnus-memory-segment-is-create-only ()
  (magnus-test-memory--isolated
    (let ((instance (magnus-test-memory--instance "agent-a" "swift-wolf")))
      (magnus-memory-write-segment
       instance (list (magnus-test-memory--event 'user "first")) 10.0)
      (should-error
       (magnus-memory-write-segment
        instance (list (magnus-test-memory--event 'user "first")) 10.0))
      (should (equal (plist-get (magnus-memory-read-node "agent-a") :frozen-at)
                     10.0)))))

(ert-deftest magnus-memory-reader-requires-filename-identity ()
  (magnus-test-memory--isolated
    (let* ((instance (magnus-test-memory--instance "agent-a" "swift-wolf"))
           (source (progn
                     (magnus-memory-write-segment instance nil 10.0)
                     (magnus-memory-node-path "agent-a")))
           (wrong-path (magnus-memory-node-path "agent-b" t)))
      ;; The bytes and checksum are internally valid for agent-a, but a file
      ;; named for agent-b must never be accepted as agent-b's ancestry.
      (copy-file source wrong-path)
      (should-error (magnus-memory-read-node "agent-b")))))

(ert-deftest magnus-memory-delete-segment-requires-exact-checksum ()
  (magnus-test-memory--isolated
    (let* ((instance (magnus-test-memory--instance "agent-a" "swift-wolf"))
           (node (magnus-memory-write-segment
                  instance (list (magnus-test-memory--event 'user "owned"))
                  10.0))
           (checksum (plist-get node :checksum)))
      (should-not
       (magnus-memory-delete-segment
        "agent-a" (make-string (length checksum) ?0)))
      (should (magnus-memory-read-node "agent-a"))
      (should (magnus-memory-delete-segment "agent-a" checksum))
      (should-not (magnus-memory-read-node "agent-a")))))

(ert-deftest magnus-memory-lineage-is-linear-oldest-first ()
  (magnus-test-memory--isolated
    (let ((a (magnus-test-memory--instance
              "agent-a" "swift-wolf" nil 'claude))
          (b (magnus-test-memory--instance
              "agent-b" "keen-owl" "agent-a" 'codex)))
      (magnus-memory-write-segment
       a (list (magnus-test-memory--event 'user "from-a")) 10.0)
      (magnus-memory-write-segment
       b (list (magnus-test-memory--event 'assistant "from-b")) 20.0)
      (should (equal (mapcar (lambda (node) (plist-get node :id))
                             (magnus-memory-lineage "agent-b"))
                     '("agent-a" "agent-b")))
      (let ((parent (magnus-memory-parent-record b)))
        (should (equal (plist-get parent :id) "agent-a"))
        (should (equal (plist-get parent :name) "swift-wolf"))
        (should (eq (plist-get parent :provider) 'claude))))))

(ert-deftest magnus-memory-lineage-rejects-missing-parent-and-cycle ()
  (magnus-test-memory--isolated
    (let ((a (magnus-test-memory--instance
              "agent-a" "swift-wolf" "agent-b"))
          (b (magnus-test-memory--instance
              "agent-b" "keen-owl" "agent-a")))
      (magnus-memory-write-segment
       a (list (magnus-test-memory--event 'user "from-a")) 10.0)
      (should-error (magnus-memory-lineage "agent-a"))
      (magnus-memory-write-segment
       b (list (magnus-test-memory--event 'assistant "from-b")) 20.0)
      (should-error (magnus-memory-lineage "agent-a")))))

(ert-deftest magnus-memory-parent-record-retains-unresolved-id ()
  (magnus-test-memory--isolated
    (let* ((child (magnus-test-memory--instance
                   "agent-b" "keen-owl" "missing-parent"))
           (parent (magnus-memory-parent-record child)))
      (should (equal (plist-get parent :id) "missing-parent"))
      (should (plist-get parent :missing)))))

(ert-deftest magnus-memory-materialization-is-private-receipted-and-deletable ()
  (magnus-test-memory--isolated
    (let* ((a (magnus-test-memory--instance "agent-a" "swift-wolf"))
           (b (magnus-test-memory--instance
               "agent-b" "keen-owl" "agent-a"))
           (destination (magnus-memory-materialization-path "child-one"))
           (receipt (make-string 64 ?a)))
      (magnus-memory-write-segment
       a (list (magnus-test-memory--event 'user "unique-from-a")) 10.0)
      (magnus-memory-write-segment
       b (list (magnus-test-memory--event 'assistant "unique-from-b")) 20.0)
      (should (equal (magnus-memory-materialize
                      "agent-b" destination receipt)
                     destination))
      (let ((contents
             (magnus-memory--read-file destination "test materialization")))
        (should (= (1- (length (split-string contents "unique-from-a"))) 1))
        (should (= (1- (length (split-string contents "unique-from-b"))) 1))
        (should (= (1- (length (split-string contents receipt))) 1))
        (should (< (string-match "swift-wolf" contents)
                   (string-match "keen-owl" contents))))
      (should (= (logand (file-modes destination) #o777) #o600))
      (should (= (logand (file-modes (file-name-directory destination)) #o777)
                 #o700))
      (should (magnus-memory-delete-materialization "child-one"))
      (should-not (file-exists-p destination))
      (should-not (file-exists-p (file-name-directory destination))))))

(ert-deftest magnus-memory-refuses-symlinked-storage-root ()
  (let* ((root (make-temp-file "magnus-memory-link-test-" t))
         (real (expand-file-name "real" root))
         (magnus-memory-directory (expand-file-name "linked" root))
         (instance (magnus-test-memory--instance "agent-a" "swift-wolf")))
    (unwind-protect
        (progn
          (make-directory real)
          (make-symbolic-link real magnus-memory-directory)
          (should-error
           (magnus-memory-write-segment
            instance (list (magnus-test-memory--event 'user "unsafe")))))
      (delete-directory root t))))

(provide 'magnus-memory-tests)
;;; magnus-memory-tests.el ends here
