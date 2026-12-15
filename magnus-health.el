;;; magnus-health.el --- Health monitoring for magnus -*- lexical-binding: t -*-

;; Copyright (C) 2026 Hrishikesh S
;; Author: Hrishikesh S <hrish2006@gmail.com>
;; Version: 0.1.0

;; URL: https://github.com/hrishikeshs/magnus
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; This module monitors the health of provider-backed instances by hashing
;; their display buffer and detecting stale, stuck, or dead agents.  Health
;; status is displayed in the magnus status buffer.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'magnus-instances)
(require 'magnus-background)
(require 'magnus-trace)

(declare-function magnus-process-running-p "magnus-process")

(defvar magnus-headless-model)
(declare-function magnus--strip-thinking-markers "magnus")

;;; Customization

(defcustom magnus-health-check-interval 30
  "Seconds between health checks."
  :type 'number
  :group 'magnus)

(defcustom magnus-health-stale-threshold 120
  "Seconds with no buffer output change before marking agent as stale."
  :type 'number
  :group 'magnus)

(defcustom magnus-health-stuck-threshold 3
  "Number of consecutive stale checks before marking agent as stuck."
  :type 'integer
  :group 'magnus)

(defcustom magnus-health-hash-chars 1000
  "Number of characters from end of buffer to hash for change detection."
  :type 'integer
  :group 'magnus)

(defcustom magnus-health-dashboard-ai-messages nil
  "When non-nil, generate optional AI messages for the health dashboard.
The bundled static message rotation remains available when this is nil.  AI
generation uses Magnus's single bounded background queue."
  :type 'boolean
  :group 'magnus)

(defcustom magnus-health-dashboard-ai-provider 'agy
  "Headless provider used to generate optional dashboard fortune messages.
Defaults to `agy' (Antigravity / Gemini) to keep fortune generation light."
  :type 'symbol
  :group 'magnus)

(defcustom magnus-health-dashboard-ai-model "gemini-2.5-flash"
  "Model used for optional dashboard fortune generation.
When nil, falls back to `magnus-headless-model' or the provider default."
  :type '(choice (const :tag "Default (magnus-headless-model)" nil)
                 (string :tag "Model name"))
  :group 'magnus)

;;; Faces

(defface magnus-health-ok
  '((t :inherit success))
  "Face for healthy agents."
  :group 'magnus)

(defface magnus-health-stale
  '((t :inherit warning))
  "Face for stale agents (no output change)."
  :group 'magnus)

(defface magnus-health-stuck
  '((t :inherit error :weight bold))
  "Face for stuck agents (repeated stale checks)."
  :group 'magnus)

(defface magnus-health-poisoned
  '((t :inherit error :weight bold))
  "Face for agents wedged by a sticky provider error (use `magnus-rewind')."
  :group 'magnus)

(defface magnus-health-dead
  '((t :inherit shadow :strike-through t))
  "Face for dead agents (process exited)."
  :group 'magnus)

;;; State

(defvar magnus-health--state (make-hash-table :test 'equal)
  "Health state per instance-id.
Values are plists: (:hash STRING :last-change-time FLOAT
                    :stuck-count INTEGER :health SYMBOL)")

(defvar magnus-health--timer nil
  "Timer for periodic health checks.")

;;; Core logic

(defun magnus-health-check-all ()
  "Check health of all running instances."
  (dolist (instance (magnus-instances-list))
    (when (eq (magnus-instance-status instance) 'running)
      (magnus-health--check-instance instance)))
  ;; Clean up state for removed instances
  (let ((live-ids (mapcar #'magnus-instance-id (magnus-instances-list))))
    (maphash (lambda (id _state)
               (unless (member id live-ids)
                 (remhash id magnus-health--state)))
             magnus-health--state)))

(defun magnus-health--probe-sticky-error (instance &optional prev-state)
  "Return cached or freshly scanned trace sticky-error plist for INSTANCE.
Reuses PREV-STATE when the resolved trace file path, modification time, and
byte size are unchanged so periodic health checks perform zero redundant JSONL
scans."
  (let* ((raw-file
          (condition-case err
              (magnus-trace-resolve-file instance)
            (error
             (message "Magnus: health trace lookup failed for %s: %s"
                      (magnus-instance-name instance)
                      (error-message-string err))
             nil)))
         (file (and (stringp raw-file)
                    (not (string-empty-p raw-file))
                    (not (file-remote-p raw-file))
                    (let ((expanded (expand-file-name raw-file)))
                      (and (not (file-symlink-p expanded))
                           (file-regular-p expanded)
                           (file-readable-p expanded)
                           expanded)))))
    (if (null file)
        (list :trace-file nil
              :trace-mtime nil
              :trace-size nil
              :sticky-error nil)
      (let* ((attrs (file-attributes file))
             (mtime (file-attribute-modification-time attrs))
             (size (file-attribute-size attrs)))
        (if (and prev-state
                 (plist-member prev-state :trace-file)
                 (equal file (plist-get prev-state :trace-file))
                 (equal mtime (plist-get prev-state :trace-mtime))
                 (equal size (plist-get prev-state :trace-size)))
            (list :trace-file file
                  :trace-mtime mtime
                  :trace-size size
                  :sticky-error (plist-get prev-state :sticky-error))
          (let* ((turns (magnus-trace-scan-turns instance file))
                 (sticky (magnus-trace-sticky-error-p turns)))
            (list :trace-file file
                  :trace-mtime mtime
                  :trace-size size
                  :sticky-error sticky)))))))

(defun magnus-health--check-instance (instance)
  "Check and update health for INSTANCE."
  (let* ((id (magnus-instance-id instance))
         (buffer (magnus-instance-buffer instance))
         (prev (gethash id magnus-health--state))
         (prev-hash (plist-get prev :hash))
         (prev-time (or (plist-get prev :last-change-time) (float-time)))
         (prev-stuck (or (plist-get prev :stuck-count) 0))
         (prev-health (plist-get prev :health))
         (now (float-time))
         (probe (magnus-health--probe-sticky-error instance prev))
         (sticky (plist-get probe :sticky-error)))
    (cond
     ;; No buffer or dead buffer
     ((or (null buffer) (not (buffer-live-p buffer)))
      (puthash id (append (list :hash nil :last-change-time now
                                :stuck-count 0 :health 'dead
                                :session-id (magnus-instance-session-id instance))
                          probe)
               magnus-health--state)
      (when (eq (magnus-instance-status instance) 'running)
        (magnus-instances-update instance :status 'stopped)))
     ;; Process not live
     ((not (magnus-process-running-p instance))
      (puthash id (append (list :hash nil :last-change-time now
                                :stuck-count 0 :health 'dead
                                :session-id (magnus-instance-session-id instance))
                          probe)
               magnus-health--state))
     ;; Process is live — check buffer content and trace sticky-error state
     (t
      (let* ((new-hash (magnus-health--compute-hash buffer))
             (unchanged (and prev-hash (string= new-hash prev-hash)))
             (change-time (if unchanged prev-time now))
             (stale-secs (- now change-time))
             (is-stale (and unchanged
                            (>= stale-secs magnus-health-stale-threshold)))
             (new-stuck (if unchanged
                            (if is-stale (1+ prev-stuck) prev-stuck)
                          0))
             (health (cond
                      (sticky 'poisoned)
                      ((>= new-stuck magnus-health-stuck-threshold) 'stuck)
                      (is-stale 'stale)
                      (t 'ok))))
        (puthash id (append (list :hash new-hash
                                  :last-change-time change-time
                                  :stuck-count new-stuck
                                  :health health
                                  :session-id (magnus-instance-session-id instance))
                            probe)
                 magnus-health--state)
        (cond
         ((and (eq health 'poisoned)
               (not (eq prev-health 'poisoned)))
          (message
           "Magnus: agent '%s' hit sticky provider error (%s) — use W or M-x magnus-rewind"
           (magnus-instance-name instance)
           (or (plist-get sticky :error-code)
               (symbol-name (or (plist-get sticky :error-kind) 'error)))))
         ((and (not (eq prev-health health))
               (memq health '(stale stuck)))
          (message "Magnus: agent '%s' is %s"
                   (magnus-instance-name instance) health))))))))

(defun magnus-health--compute-hash (buffer)
  "Compute MD5 hash of last N chars of BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((end (point-max))
             (start (max (point-min) (- end magnus-health-hash-chars)))
             (text (buffer-substring-no-properties start end)))
        (secure-hash 'md5 text)))))

;;; Accessors

(defun magnus-health-get (instance)
  "Get the health status symbol for INSTANCE.
Returns one of: ok, stale, stuck, poisoned, dead, or nil if unknown."
  (let* ((state (gethash (magnus-instance-id instance) magnus-health--state))
         (health (plist-get state :health)))
    (if (and (eq health 'poisoned)
             (plist-member state :session-id)
             (not (equal (plist-get state :session-id)
                         (magnus-instance-session-id instance))))
        (if (eq (magnus-instance-status instance) 'running) 'ok nil)
      health)))

(defun magnus-health-sticky-error (instance)
  "Return the sticky provider error plist for INSTANCE, or nil when healthy.
Reuses `magnus-health--state' trace metadata when INSTANCE's trace file
modification time and byte size have not changed."
  (let* ((id (magnus-instance-id instance))
         (prev (gethash id magnus-health--state))
         (probe (magnus-health--probe-sticky-error instance prev))
         (sticky (plist-get probe :sticky-error))
         (prev-health (plist-get prev :health))
         (next-health
          (cond
           ((memq prev-health '(ok stale stuck poisoned))
            (if sticky
                'poisoned
              (if (eq prev-health 'poisoned) 'ok prev-health)))
           (t prev-health))))
    (puthash id
             (append (list :hash (plist-get prev :hash)
                           :last-change-time (plist-get prev :last-change-time)
                           :stuck-count (or (plist-get prev :stuck-count) 0)
                           :health next-health
                           :session-id (magnus-instance-session-id instance))
                     probe)
             magnus-health--state)
    sticky))

(defun magnus-health-forget-instance (instance)
  "Forget transient health state owned by INSTANCE."
  (remhash (magnus-instance-id instance) magnus-health--state))

(defun magnus-health-indicator (instance)
  "Return a propertized health indicator string for INSTANCE."
  (let ((health (magnus-health-get instance)))
    (pcase health
      ('ok (propertize "+" 'face 'magnus-health-ok))
      ('stale (propertize "~" 'face 'magnus-health-stale))
      ('stuck (propertize "!" 'face 'magnus-health-stuck))
      ('poisoned
       (let* ((state (gethash (magnus-instance-id instance)
                              magnus-health--state))
              (sticky (plist-get state :sticky-error))
              (detail (or (plist-get sticky :error-code)
                          (plist-get sticky :error-message)
                          "sticky provider error")))
         (propertize "X"
                     'face 'magnus-health-poisoned
                     'help-echo
                     (format
                      "Sticky provider error (%s) — press W or M-x magnus-rewind"
                      detail))))
      ('dead (propertize "x" 'face 'magnus-health-dead))
      (_ " "))))

;;; Timer management

(defun magnus-health-start ()
  "Start health monitoring."
  (interactive)
  (magnus-health-stop)
  (setq magnus-health--timer
        (run-with-timer magnus-health-check-interval
                        magnus-health-check-interval
                        #'magnus-health-check-all))
  (message "Magnus health monitoring started"))

(defun magnus-health-stop ()
  "Stop health monitoring."
  (interactive)
  (when magnus-health--timer
    (cancel-timer magnus-health--timer)
    (setq magnus-health--timer nil))
  (message "Magnus health monitoring stopped"))

(defun magnus-health-toggle ()
  "Toggle health monitoring."
  (interactive)
  (if magnus-health--timer
      (magnus-health-stop)
    (magnus-health-start)))

;;; Dashboard display

(defface magnus-health-dashboard-green
  '((t :foreground "#00ff41" :background "#0a0a0a" :weight bold))
  "Face for positive dashboard indicators."
  :group 'magnus)

(defface magnus-health-dashboard-red
  '((t :foreground "#ff3333" :background "#0a0a0a" :weight bold))
  "Face for negative dashboard indicators."
  :group 'magnus)

(defface magnus-health-dashboard-yellow
  '((t :foreground "#ffcc00" :background "#0a0a0a"))
  "Face for highlighted dashboard labels."
  :group 'magnus)

(defface magnus-health-dashboard-dim
  '((t :foreground "#555555" :background "#0a0a0a"))
  "Face for dim dashboard separators."
  :group 'magnus)

(defface magnus-health-dashboard-info
  '((t :foreground "#00aaff" :background "#0a0a0a" :slant italic))
  "Face for dashboard informational text."
  :group 'magnus)

(defface magnus-health-dashboard-bg
  '((t :background "#0a0a0a" :extend t))
  "Face for dashboard background."
  :group 'magnus)

(defvar magnus-health-dashboard--tickers
  '(;; Index & blue chips
    ("SPY"  . 487.23) ("QQQ"  . 432.10) ("DIA"  . 389.45)
    ("AAPL" . 198.45) ("MSFT" . 415.67) ("GOOG" . 176.89)
    ("AMZN" . 185.34) ("META" . 523.78) ("NVDA" . 876.12)
    ("BRK.B" . 412.33) ("JPM" . 198.12) ("V"   . 278.90)
    ("COST" . 734.56) ("DIS"  . 112.45) ("NFLX" . 628.45)
    ;; Semiconductors
    ("AMD"  . 178.56) ("INTC" . 31.20) ("AVGO" . 168.90)
    ("ARM"  . 152.34) ("SMCI" . 89.67) ("MU"   . 92.45)
    ("QCOM" . 167.80) ("TSM"  . 142.56)
    ;; Cloud & SaaS
    ("CRM"  . 278.90) ("SNOW" . 167.23) ("NET"  . 89.45)
    ("CRWD" . 312.67) ("PLTR" . 0.04) ("DDOG" . 124.56)
    ;; Consumer & meme adjacent
    ("TSLA" . 248.90) ("COIN" . 178.34) ("SHOP" . 68.90)
    ("UBER" . 72.34) ("ABNB" . 148.90) ("RIVN" . 12.34)
    ("RBLX" . 42.56) ("SNAP" . 11.23) ("ZM"   . 67.89)
    ;; Languages & tools — the real index
    ("EMCS" . 29.10)    ; Emacs version, rock solid
    ("LISP" . 1958.00)  ; Birth year, timeless
    ("VIM"  . 0.01)     ; Penny stock energy
    ("NVIM" . 0.02)     ; Slightly better fork
    ("VSCD" . 14.50)    ; Mass market, thin margins
    ("CRSR" . 8.75)     ; AI wrapper, no moat
    ("RUST" . 445.00)   ; Memory safe, mass adoption
    ("PTHN" . 312.50)   ; Runs everything, slowly
    ("JAVA" . 23.40)    ; Enterprise legacy, declining
    ("COBL" . 0.50)     ; Undead, runs your bank
    ("PERL" . 0.03)     ; In hospice
    ("PHP"  . 4.20)     ; Still powers Facebook somehow
    ("HTMX" . 67.89)    ; Hypermedia darling
    ("VTRM" . 42.00)    ; Answer to everything
    ("MACS" . 1984.01)  ; Think different
    ("GNU"  . 1983.09)  ; Free as in freedom
    ("MAGN" . 888.88)   ; This project, to the moon
    ("NTPD" . 0.001))   ; Notepad, technically still trading
  "Dashboard data points with base values.")

(defvar magnus-health-dashboard--messages
  '("Any sufficiently advanced Emacs config is indistinguishable from an operating system."
    "There are two kinds of people: those who use Emacs, and those who don't know they need it yet."
    "It's not a bug, it's an undocumented feature of the attention system."
    "In a world of VS Code, be an Emacs."
    "The best code is the code you convinced an agent to write for you."
    "Nine agents coding, one human vibing."
    "Premature optimization is the root of all evil. But have you tried M-x butterfly?"
    "Ask not what your editor can do for you, ask what Lisp you can write for your editor."
    "The real treasure was the parentheses we balanced along the way."
    "First they ignore your Emacs config, then they laugh at it, then they ask for a copy."
    "I don't always test my code, but when I do, I do it in production with headless agents."
    "Life is too short for modal editing. Unless you're in evil-mode."
    "The cloud is just someone else's Emacs running on a server somewhere."
    "Behind every successful project is a coordination file somebody almost read."
    "Talk is cheap. Show me the defun."
    "sudo make me a sandwich. M-x make-me-a-sandwich."
    "There is no place like 127.0.0.1 and no editor like GNU Emacs."
    "To mass-assign or not to mass-assign, that is the let-binding."
    "Weeks of coding can save you hours of reading the documentation."
    "A monad is just a monoid in the category of endofunctors. What's the problem?"
    "rm -rf / -- just kidding. Always (setq delete-by-moving-to-trash t)."
    "The universe is written in Lisp. We just haven't found the REPL yet."
    "If debugging is removing bugs, then programming must be putting them in."
    "99 little bugs in the code, 99 little bugs. Take one down, patch it around, 127 little bugs in the code."
    "I have not failed. I've just found 10,000 ways that don't byte-compile."
    "Keep calm and M-x doctor.")
  "Rotating dashboard status messages.")

;;; AI-powered fortune generation

(defvar magnus-health-dashboard--gen-prompt
  "You are the fortune cookie writer for a Bloomberg-style terminal ticker \
running inside Emacs. Generate 20 fresh, witty one-liner messages. Mix these \
vibes: sardonic programming wisdom, Emacs culture, AI agent humor, riffs on \
famous quotes, editor wars, debugging gallows humor, open source philosophy. \
Think: fortune cookies written by a sarcastic Lisp hacker who manages AI \
coding agents. One message per line. No numbering. No quotes. No bullet \
points. Under 100 characters each. Be fresh and topical."
  "Prompt sent to the dashboard AI provider to generate fresh messages.")

(defvar magnus-health-dashboard--msg-queue nil
  "Queue of AI-generated messages waiting to be displayed.")

(defvar magnus-health-dashboard--generating nil
  "Non-nil while a generation process is running.")

(defvar magnus-health-dashboard--gen-output ""
  "Accumulated stdout from the generator process.")

(defconst magnus-health-dashboard--job-key 'health-dashboard-messages
  "Background queue key for optional dashboard message generation.")

(defun magnus-health-dashboard--generate-messages ()
  "Queue a lightweight text-only job to generate fresh dashboard messages.
Uses `magnus-health-dashboard-ai-provider' and
`magnus-health-dashboard-ai-model'.  The static list remains active while
the optional job waits or fails."
  (when (and magnus-health-dashboard-ai-messages
             (not magnus-health-dashboard--generating)
             magnus-health-dashboard-ai-provider)
    (setq magnus-health-dashboard--generating t
          magnus-health-dashboard--gen-output "")
    (unless
        (magnus-background-submit
         magnus-health-dashboard--job-key magnus-health-dashboard-ai-provider
         (list :purpose 'agent
               :directory (expand-file-name "~")
               :prompt magnus-health-dashboard--gen-prompt
               :allowed-tools ""
               :model (or magnus-health-dashboard-ai-model
                          (and (boundp 'magnus-headless-model)
                               magnus-headless-model))
               :effort "low"
               :name "dashboard-fortunes")
         (list
          :on-complete
          (lambda (result)
            (setq magnus-health-dashboard--generating nil)
            (when (plist-get result :success-p)
              (setq magnus-health-dashboard--gen-output
                    (plist-get result :output))
              (magnus-health-dashboard--parse-gen-output)))))
      (setq magnus-health-dashboard--generating nil))))

(defun magnus-health-dashboard--parse-gen-output ()
  "Parse generator output into individual messages and add to queue."
  (let* ((clean (magnus--strip-thinking-markers
                 magnus-health-dashboard--gen-output))
         (lines (split-string clean "\n" t))
         (msgs (cl-remove-if
                (lambda (line)
                  (let ((trimmed (string-trim line)))
                    (or (string-empty-p trimmed)
                        (< (length trimmed) 15)
                        (> (length trimmed) 120)
                        (string-match-p "\\`[0-9]+[.):]" trimmed))))
                lines)))
    (setq msgs (mapcar #'string-trim msgs))
    ;; Strip leading "- " or "* " from markdown lists
    (setq msgs (mapcar (lambda (m)
                         (if (string-match "\\`[-*] " m)
                             (substring m 2)
                           m))
                       msgs))
    (when msgs
      (setq magnus-health-dashboard--msg-queue
            (append magnus-health-dashboard--msg-queue msgs)))))

(defun magnus-health-dashboard--next-msg ()
  "Return the next message, preferring AI-generated over static."
  (if magnus-health-dashboard--msg-queue
      (pop magnus-health-dashboard--msg-queue)
    (nth (random (length magnus-health-dashboard--messages))
         magnus-health-dashboard--messages)))

(defvar magnus-health-dashboard--timer nil "Dashboard refresh timer.")
(defvar magnus-health-dashboard--scroll 0 "Dashboard scroll position.")
(defvar magnus-health-dashboard--prices nil "Current data points.")
(defvar magnus-health-dashboard--changes nil "Current deltas.")
(defvar magnus-health-dashboard--msg-countdown 0 "Message rotation counter.")
(defvar magnus-health-dashboard--current-msg nil "Current status message.")
(defvar magnus-health-dashboard--buffer " *magnus-dashboard*" "Buffer name.")

(defun magnus-health-dashboard--init ()
  "Initialize dashboard data from base values."
  (setq magnus-health-dashboard--prices
        (mapcar (lambda (pair) (cons (car pair) (cdr pair)))
                magnus-health-dashboard--tickers))
  (setq magnus-health-dashboard--changes
        (mapcar (lambda (pair) (cons (car pair) 0.0))
                magnus-health-dashboard--tickers)))

(defun magnus-health-dashboard--tick ()
  "Advance data simulation."
  (dolist (entry magnus-health-dashboard--prices)
    (let* ((sym (car entry))
           (price (cdr entry))
           (pct-change (/ (- (random 200) 100) 5000.0))
           (new-price (* price (+ 1.0 pct-change))))
      (setcdr entry new-price)
      (setcdr (assoc sym magnus-health-dashboard--changes) (* pct-change 100.0)))))

(defun magnus-health-dashboard--agent-metrics ()
  "Collect agent metrics for display."
  (let (stats)
    (dolist (inst (magnus-instances-list))
      (when (eq (magnus-instance-status inst) 'running)
        (push (list :name (upcase (magnus-instance-name inst))
                    :tokens (+ 10.0 (/ (random 900) 10.0))
                    :tools (+ 5 (random 95))
                    :cost (/ (random 500) 10000.0))
              stats)))
    (nreverse stats)))

(defun magnus-health-dashboard--render-ticker ()
  "Render scrolling data line."
  (let ((parts nil)
        (sep (propertize "  |  " 'face 'magnus-health-dashboard-dim)))
    (dolist (entry magnus-health-dashboard--prices)
      (let* ((sym (car entry))
             (price (cdr entry))
             (change (cdr (assoc sym magnus-health-dashboard--changes)))
             (up (>= change 0))
             (arrow (if up "\u25b2" "\u25bc"))
             (face (if up 'magnus-health-dashboard-green 'magnus-health-dashboard-red)))
        (push (concat (propertize sym 'face 'magnus-health-dashboard-yellow)
                      " "
                      (propertize (format "%.2f" price) 'face face)
                      " "
                      (propertize (format "%s%.1f%%" arrow (abs change)) 'face face))
              parts)))
    (dolist (stat (magnus-health-dashboard--agent-metrics))
      (push (concat (propertize (plist-get stat :name) 'face 'magnus-health-dashboard-yellow)
                    " "
                    (propertize (format "%.1fk tok" (plist-get stat :tokens))
                                'face 'magnus-health-dashboard-green)
                    " "
                    (propertize (format "%d tools" (plist-get stat :tools))
                                'face 'magnus-health-dashboard-dim)
                    " "
                    (propertize (format "$%.2f" (plist-get stat :cost))
                                'face 'magnus-health-dashboard-green))
            parts))
    (setq parts (nreverse parts))
    (let* ((full (mapconcat #'identity parts sep))
           (doubled (concat full sep full))
           (len (length doubled))
           (width (max 80 (- (frame-width) 2)))
           (offset (mod magnus-health-dashboard--scroll (/ len 2))))
      (substring doubled offset (min (+ offset width) len)))))

(defun magnus-health-dashboard--render-msg ()
  "Render status message line."
  (if magnus-health-dashboard--current-msg
      (concat (propertize "  >> " 'face 'magnus-health-dashboard-dim)
              (propertize magnus-health-dashboard--current-msg
                          'face 'magnus-health-dashboard-info))
    (propertize "  >> MAGNUS TERMINAL v1.0 -- Live Market Data & Agent Metrics"
                'face 'magnus-health-dashboard-dim)))

(defun magnus-health-dashboard--render-header ()
  "Render dashboard header bar."
  (let* ((time (propertize (format-time-string " %H:%M:%S ")
                            'face 'magnus-health-dashboard-yellow))
         (label (propertize " MAGNUS TERMINAL " 'face
                            '(:foreground "#0a0a0a" :background "#00ff41" :weight bold)))
         (agents (length (cl-remove-if-not
                          (lambda (i) (eq (magnus-instance-status i) 'running))
                          (magnus-instances-list))))
         (status (propertize (format " %d AGENTS LIVE " agents)
                             'face '(:foreground "#0a0a0a" :background "#ffcc00" :weight bold)))
         (pad (propertize " " 'face 'magnus-health-dashboard-bg)))
    (concat label pad time pad status)))

(defun magnus-health-dashboard--render ()
  "Render the full dashboard display.
Suppresses redisplay during the erase+insert cycle to prevent
the side window from flickering or resizing."
  (when-let ((buf (get-buffer magnus-health-dashboard--buffer)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (let ((inhibit-read-only t)
              (inhibit-redisplay t)
              (win (get-buffer-window buf)))
          (erase-buffer)
          (insert (magnus-health-dashboard--render-header))
          (insert (propertize "\n" 'face 'magnus-health-dashboard-bg))
          (insert (propertize " " 'face 'magnus-health-dashboard-bg))
          (insert (magnus-health-dashboard--render-ticker))
          (insert (propertize "\n" 'face 'magnus-health-dashboard-bg))
          (insert (magnus-health-dashboard--render-msg))
          (insert (propertize "\n" 'face 'magnus-health-dashboard-bg))
          (when win
            (set-window-point win (point-min))))))))

(defun magnus-health-dashboard--update ()
  "Timer callback to advance dashboard state."
  (magnus-health-dashboard--tick)
  (setq magnus-health-dashboard--scroll
        (+ magnus-health-dashboard--scroll 3))
  (setq magnus-health-dashboard--msg-countdown
        (1+ magnus-health-dashboard--msg-countdown))
  (when (>= magnus-health-dashboard--msg-countdown 60)
    (setq magnus-health-dashboard--msg-countdown 0)
    (setq magnus-health-dashboard--current-msg
          (magnus-health-dashboard--next-msg))
    ;; Refill when queue runs low
    (when (< (length magnus-health-dashboard--msg-queue) 5)
      (magnus-health-dashboard--generate-messages)))
  (magnus-health-dashboard--render))

;;;###autoload
(defun magnus-health-bloomberg ()
  "Toggle the real-time dashboard."
  (interactive)
  (if magnus-health-dashboard--timer
      (magnus-health-dashboard--stop)
    (magnus-health-dashboard--start)))

(defun magnus-health-dashboard--start ()
  "Start the dashboard."
  (magnus-health-dashboard--init)
  (setq magnus-health-dashboard--scroll 0)
  (setq magnus-health-dashboard--msg-countdown 55)
  (setq magnus-health-dashboard--current-msg nil)
  (let ((buf (get-buffer-create magnus-health-dashboard--buffer)))
    (with-current-buffer buf
      (special-mode)
      (setq-local mode-line-format nil)
      (setq-local header-line-format nil)
      (setq-local cursor-type nil)
      (buffer-face-set 'magnus-health-dashboard-bg))
    (display-buffer buf
                    '(display-buffer-in-side-window
                      (side . bottom)
                      (slot . 0)
                      (window-height . 4)
                      (dedicated . t)
                      (preserve-size . (nil . t))))
    (when-let ((win (get-buffer-window buf)))
      (set-window-dedicated-p win t)
      (set-window-parameter win 'no-other-window t)
      (window-preserve-size win nil t)))
  (setq magnus-health-dashboard--timer
        (run-with-timer 0 0.5 #'magnus-health-dashboard--update))
  ;; Opt-in generation shares Magnus's serialized background runner.
  (magnus-health-dashboard--generate-messages)
  (message "MAGNUS TERMINAL ONLINE"))

(defun magnus-health-dashboard--stop ()
  "Stop the dashboard."
  (when magnus-health-dashboard--timer
    (cancel-timer magnus-health-dashboard--timer)
    (setq magnus-health-dashboard--timer nil))
  ;; Remove only this dashboard's work.  Indexing and retros keep their place.
  (magnus-background-cancel magnus-health-dashboard--job-key)
  (setq magnus-health-dashboard--generating nil
        magnus-health-dashboard--msg-queue nil)
  (when-let ((buf (get-buffer magnus-health-dashboard--buffer)))
    (when-let ((win (get-buffer-window buf)))
      (delete-window win))
    (kill-buffer buf))
  (message "MAGNUS TERMINAL OFFLINE"))

(defun magnus-health-shutdown ()
  "Stop health monitoring and every optional dashboard resource."
  (magnus-health-stop)
  (when (or magnus-health-dashboard--timer
            magnus-health-dashboard--generating
            (get-buffer magnus-health-dashboard--buffer))
    (magnus-health-dashboard--stop)))

(provide 'magnus-health)
;;; magnus-health.el ends here
