;;; magnus-attention-tests.el --- Attention delivery boundary tests -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'magnus-attention)

(ert-deftest magnus-attention-delivery-state-fails-closed-when-inactive ()
  (let ((magnus-attention--monitoring-active nil)
        (magnus-attention-queue nil))
    (should (eq (magnus-attention-delivery-state "agent") 'inactive)))
  (let ((magnus-attention--monitoring-active t)
        (magnus-attention-queue '("flagged")))
    (should (eq (magnus-attention-delivery-state "flagged") 'flagged))
    (should (eq (magnus-attention-delivery-state "clear") 'clear))))

(ert-deftest magnus-attention-auto-approval-does-not-queue-stale-input ()
  (let* ((buffer (generate-new-buffer " *magnus-attention-auto*"))
         (instance
          (magnus-instance--create
           :id "auto" :name "auto" :buffer buffer :status 'running))
         (magnus-attention-auto-approve-patterns '("Read"))
         call)
    (unwind-protect
        (cl-letf (((symbol-function 'magnus-attention--tail-text)
                   (lambda () "Allow Read? [y/n]"))
                  ((symbol-function 'magnus-terminal-try-submit)
                   (lambda (given text &rest arguments)
                     (setq call (list given text arguments))
                     nil)))
          (should-not (magnus-attention--try-auto-approve instance))
          (should (eq (car call) instance))
          (should (equal (cadr call) "y")))
      (kill-buffer buffer))))

(ert-deftest magnus-attention-auto-approval-accepts-owned-pending-return ()
  (let* ((buffer (generate-new-buffer " *magnus-attention-pending*"))
         (instance
          (magnus-instance--create
           :id "pending" :name "pending" :buffer buffer :status 'running))
         (magnus-attention-auto-approve-patterns '("Read"))
         accepted)
    (unwind-protect
        (cl-letf (((symbol-function 'magnus-attention--tail-text)
                   (lambda () "Allow Read? [y/n]"))
                  ((symbol-function 'magnus-terminal-try-submit)
                   (lambda (_instance _text &rest arguments)
                     (setq accepted (plist-get arguments :accepted))
                     'queued)))
          (should (magnus-attention--try-auto-approve instance))
          (should (functionp accepted)))
      (kill-buffer buffer))))

(ert-deftest magnus-attention-start-failure-remains-inactive ()
  (let ((magnus-attention--monitoring-active t)
        (magnus-attention--timer nil)
        (magnus-attention--focus-timer nil))
    (cl-letf (((symbol-function 'run-with-timer)
               (lambda (&rest _arguments) (error "timer unavailable")))
              ((symbol-function 'message) #'ignore))
      (should-error (magnus-attention-start))
      (should-not magnus-attention--monitoring-active)
      (should-not magnus-attention--timer))))

(ert-deftest magnus-attention-non-claude-skips-auto-approve-and-cc-footer ()
  "Antigravity and Codex never receive CC `y' auto-approvals or Esc-footer hits."
  (dolist (provider '(agy codex))
    (let* ((buffer (generate-new-buffer (format " *magnus-attn-%s*" provider)))
           (instance
            (magnus-instance--create
             :id (format "id-%s" provider)
             :name (format "agent-%s" provider)
             :provider provider
             :buffer buffer
             :status 'running))
           submitted)
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "Working on accept-edits...\nEsc to cancel\n"))
            (cl-letf (((symbol-function 'magnus-terminal-try-submit)
                       (lambda (&rest args) (setq submitted args) 'submitted)))
              (should-not (magnus-attention--needs-input-p instance))
              (should-not (magnus-attention--try-auto-approve instance))
              ;; Even with an explicit [y/n] prompt, non-Claude never auto-sends "y".
              (with-current-buffer buffer
                (erase-buffer)
                (insert "Allow Read? [y/n]\n"))
              (should (magnus-attention--needs-input-p instance))
              (should-not (magnus-attention--try-auto-approve instance))
              (should-not submitted)))
        (kill-buffer buffer)))))

(ert-deftest magnus-attention-auto-approve-matches-case-and-word-boundaries ()
  "Auto-approve patterns match tool tokens, not substrings of prose."
  (let ((magnus-attention-auto-approve-patterns
         '("Read" "Edit" "Bash(git " "Bash(make")))
    (should (magnus-attention--matches-auto-approve-p "Allow Read(foo.el)?"))
    (should (magnus-attention--matches-auto-approve-p "Allow Edit? [y/n]"))
    (should (magnus-attention--matches-auto-approve-p "Bash(git status)"))
    (should (magnus-attention--matches-auto-approve-p "Bash(make test)"))
    (should-not (magnus-attention--matches-auto-approve-p "accept-edits"))
    (should-not (magnus-attention--matches-auto-approve-p "already reading"))
    (should-not (magnus-attention--matches-auto-approve-p "ReadFile"))
    (should-not (magnus-attention--matches-auto-approve-p "credit"))))

(provide 'magnus-attention-tests)
;;; magnus-attention-tests.el ends here
