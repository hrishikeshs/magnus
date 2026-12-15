;;; magnus-trace.el --- Thinking trace viewer for magnus -*- lexical-binding: t -*-

;; Copyright (C) 2026 Hrishikesh S
;; Author: Hrishikesh S <hrish2006@gmail.com>
;; Version: 0.1.0

;; URL: https://github.com/hrishikeshs/magnus
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; This module provides a provider-aware JSONL session viewer.  Providers
;; locate and normalize their records; this shared UI renders user messages,
;; thinking blocks, and assistant responses with pagination and auto-refresh.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'magnus-environment)
(require 'magnus-instances)
(require 'magnus-provider)

(declare-function magnus-process--session-jsonl-path "magnus-process")

;;; Faces

(defface magnus-trace-user
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for user messages in trace buffer."
  :group 'magnus)

(defface magnus-trace-thinking
  '((t :inherit font-lock-comment-face :slant italic))
  "Face for thinking blocks in trace buffer."
  :group 'magnus)

(defface magnus-trace-assistant
  '((t :inherit default))
  "Face for assistant responses in trace buffer."
  :group 'magnus)

(defface magnus-trace-separator
  '((t :inherit font-lock-comment-face))
  "Face for separators in trace buffer."
  :group 'magnus)

;;; Variables

(defcustom magnus-trace-max-initial-entries 200
  "Maximum entries to render on initial trace open.
When a JSONL file has more entries than this, only the last N are
rendered.  Set to nil to render everything (may freeze on large files)."
  :type '(choice (integer :tag "Max entries")
                 (const :tag "No limit" nil))
  :group 'magnus)

(defcustom magnus-trace-max-buffer-lines 4000
  "Maximum buffer lines before refusing to load earlier entries.
Beyond this limit, users should use grep or less on the raw JSONL file."
  :type 'integer
  :group 'magnus)

(defcustom magnus-trace-read-chunk-bytes (* 64 1024)
  "Maximum number of JSONL bytes read from disk at once.
Initial tailing, earlier-page reads, and trimming all honor this bound."
  :type '(integer :tag "Bytes")
  :group 'magnus)

(defcustom magnus-trace-max-record-bytes (* 1024 1024)
  "Maximum bytes retained for one unfinished JSONL record.
When a writer exceeds this limit before writing a newline, Magnus discards
that record through its terminating newline rather than growing the trace
buffer's retained fragment without bound."
  :type '(integer :tag "Bytes")
  :group 'magnus)

(defvar-local magnus-trace--instance nil
  "The instance this trace buffer is following.")

(defvar-local magnus-trace--last-line-count 0
  "Number of JSONL lines already processed.")

(defvar-local magnus-trace--rendered-count 0
  "Number of entries currently rendered in the buffer.")

(defvar-local magnus-trace--file-offset 0
  "Byte offset into the JSONL file up to which we have read.")

(defvar-local magnus-trace--skip-count 0
  "Number of JSONL entries currently skipped (not rendered) at the top.")

(defvar-local magnus-trace--jsonl-file nil
  "Path to the JSONL file for this trace buffer.")

(defvar-local magnus-trace--session-id nil
  "Provider session ID associated with `magnus-trace--jsonl-file'.")

(defvar-local magnus-trace--pending-text ""
  "Incomplete trailing JSONL text retained for the next refresh.")

(defvar-local magnus-trace--discarding-incomplete-record-p nil
  "Non-nil while skipping an oversized unfinished JSONL record.")

(defvar-local magnus-trace--page-start-offset 0
  "Byte offset of the earliest JSONL record rendered in this buffer.")

(defvar magnus-trace--timer nil
  "Timer for auto-refreshing trace buffers.")

(define-error 'magnus-trace-cursor-error "Magnus trace cursor error")
(define-error 'magnus-trace-cursor-stale "Magnus trace cursor is stale"
  'magnus-trace-cursor-error)

(cl-defstruct (magnus-trace-cursor
               (:constructor magnus-trace-cursor--create))
  "An in-memory reader pinned to one exact instance trace.
The cursor deliberately carries no restart or replay semantics."
  instance
  instance-id
  provider
  session-id
  file
  file-identity
  offset
  pending
  discarding)

;;; Major mode

(define-derived-mode magnus-trace-mode special-mode "Trace"
  "Major mode for viewing an agent's thinking trace.
\\{magnus-trace-mode-map}"
  :group 'magnus
  (setq-local truncate-lines nil)
  (setq-local word-wrap t))

(let ((map magnus-trace-mode-map))
  (define-key map (kbd "g") #'magnus-trace-refresh)
  (define-key map (kbd "G") #'magnus-trace-tail)
  (define-key map (kbd "TAB") #'magnus-trace-toggle-thinking)
  (define-key map (kbd "t") #'magnus-trace-toggle-all-thinking)
  (define-key map (kbd "n") #'magnus-trace-next-response)
  (define-key map (kbd "p") #'magnus-trace-prev-response)
  (define-key map (kbd "[") #'magnus-trace-load-earlier)
  (define-key map (kbd "q") #'quit-window))

;;; Core functions

(defun magnus-trace-resolve-file (instance)
  "Return the exact current trace file for INSTANCE, or nil.
Claude traces are resolved from the captured session ID and project path.
External providers resolve their own exact trace through `trace-file'.  This
function never guesses from other sessions in the project."
  (when (magnus-instance-session-id instance)
    (let ((file
           (if (magnus-provider-external-p instance)
               (magnus-provider-call instance 'trace-file)
             (magnus-process--session-jsonl-path
              (magnus-instance-directory instance)
              (magnus-instance-session-id instance)))))
      (and file (expand-file-name file)))))

(defun magnus-trace--reset-read-state (&optional clear-buffer)
  "Reset JSONL reader state.
When CLEAR-BUFFER is non-nil, also erase rendered content and overlays."
  (setq magnus-trace--last-line-count 0
        magnus-trace--rendered-count 0
        magnus-trace--file-offset 0
        magnus-trace--skip-count 0
        magnus-trace--jsonl-file nil
        magnus-trace--session-id nil
        magnus-trace--pending-text ""
        magnus-trace--discarding-incomplete-record-p nil
        magnus-trace--page-start-offset 0)
  (when clear-buffer
    (let ((inhibit-read-only t))
      (erase-buffer)
      (remove-overlays))))

(defun magnus-trace-open (instance)
  "Open the trace buffer for INSTANCE showing thinking and messages."
  (let* ((name (magnus-instance-name instance))
         (trace-name (format "*trace:%s*" name))
         (trace-buf (get-buffer-create trace-name)))
    (with-current-buffer trace-buf
      (unless (derived-mode-p 'magnus-trace-mode)
        (magnus-trace-mode))
      (setq magnus-trace--instance instance)
      (magnus-trace--reset-read-state t)
      (magnus-trace-refresh))
    (magnus-trace--ensure-timer)
    ;; Close any existing trace window before displaying the new one,
    ;; so the side window is freshly created with the correct buffer.
    (dolist (win (window-list))
      (when (and (window-live-p win)
                 (string-prefix-p "*trace:" (buffer-name (window-buffer win)))
                 (not (eq (window-buffer win) trace-buf)))
        (delete-window win)))
    (display-buffer trace-buf '(display-buffer-in-side-window
                                (side . bottom)
                                (slot . 1)
                                (window-height . 0.35)))
    trace-buf))

(defun magnus-trace-refresh ()
  "Refresh the trace buffer with new JSONL content."
  (interactive)
  (when magnus-trace--instance
    (let* ((instance magnus-trace--instance)
           (session-id (magnus-instance-session-id instance)))
      ;; Session capture is owned by the exact provider launch.  Guessing from
      ;; a project-wide newest JSONL file can attach two concurrent agents to
      ;; the same conversation, so an unresolved trace simply keeps waiting.
      (let ((jsonl-file (magnus-trace-resolve-file instance)))
        (if (and jsonl-file (file-exists-p jsonl-file))
            (progn
              (unless (and (equal jsonl-file magnus-trace--jsonl-file)
                           (equal session-id magnus-trace--session-id))
                (magnus-trace--reset-read-state t))
              (setq magnus-trace--session-id session-id)
              (magnus-trace--append-new-entries jsonl-file))
          (let ((inhibit-read-only t))
            (goto-char (point-max))
            (unless (> (buffer-size) 0)
              (insert (propertize "Waiting for session to start...\n"
                                 'face 'magnus-trace-separator)))))))))

(defun magnus-trace-tail ()
  "Refresh and jump to the end of the trace buffer."
  (interactive)
  (magnus-trace-refresh)
  (goto-char (point-max))
  (recenter -3))

;;; Backward pagination

(defun magnus-trace-load-earlier ()
  "Load the previous batch of earlier entries into the trace buffer.
Each press loads up to `magnus-trace-max-initial-entries' more entries
at the top.  Stops when all entries are loaded or the buffer exceeds
`magnus-trace-max-buffer-lines' lines."
  (interactive)
  (unless magnus-trace--jsonl-file
    (user-error "No JSONL file associated with this trace buffer"))
  (cond
   ((zerop magnus-trace--skip-count)
    (message "All entries already loaded"))
   ((and magnus-trace-max-buffer-lines
         (>= (count-lines (point-min) (point-max))
              magnus-trace-max-buffer-lines))
    (message "Buffer at %d lines — use grep/less on %s"
             magnus-trace-max-buffer-lines
             (abbreviate-file-name magnus-trace--jsonl-file)))
   (t
    (let* ((batch-size (or magnus-trace-max-initial-entries 200))
           (snapshot
            (magnus-trace--read-previous-records
             magnus-trace--jsonl-file
             magnus-trace--page-start-offset
             (min magnus-trace--skip-count batch-size)))
           (batch (plist-get snapshot :lines))
           (loaded (plist-get snapshot :count))
           (new-skip (- magnus-trace--skip-count loaded))
           (inhibit-read-only t)
           (parsed-count 0))
      (save-excursion
        (goto-char (point-min))
        ;; Remove old header
        (when (get-text-property (point) 'magnus-trace-header)
          (delete-region (point)
                         (or (next-single-property-change
                              (point) 'magnus-trace-header)
                             (point))))
        ;; Insert new header if still skipping
        (when (> new-skip 0)
          (insert (propertize
                   (format "── %d earlier entries (press [ to load more) ──\n\n"
                           new-skip)
                   'face 'magnus-trace-separator
                   'magnus-trace-header t)))
        ;; Render batch entries at point (before existing content)
        (dolist (line batch)
          (when (and line (magnus-trace--render-json-line line))
            (setq parsed-count (1+ parsed-count)))))
      (setq magnus-trace--skip-count new-skip
            magnus-trace--page-start-offset
            (plist-get snapshot :start)
            magnus-trace--rendered-count
            (+ magnus-trace--rendered-count parsed-count))
      (goto-char (point-min))
      (message "Loaded %d entries (%s)"
               parsed-count
               (if (zerop new-skip)
                   "all entries now visible"
                 (format "%d earlier remaining" new-skip)))))))

;;; Thinking block collapse/expand

(defun magnus-trace-toggle-thinking ()
  "Toggle visibility of the thinking block at point."
  (interactive)
  (let ((found nil))
    (dolist (ov (overlays-at (point)))
      (when (and (not found) (overlay-get ov 'magnus-thinking))
        (overlay-put ov 'invisible
                     (not (overlay-get ov 'invisible)))
        (setq found t)))
    ;; If not on an overlay, try finding one nearby
    (unless found
      (let ((ov (magnus-trace--find-nearest-thinking)))
        (when ov
          (overlay-put ov 'invisible
                       (not (overlay-get ov 'invisible))))))))

(defun magnus-trace-toggle-all-thinking ()
  "Toggle visibility of all thinking blocks in the buffer."
  (interactive)
  (let ((ovs (overlays-in (point-min) (point-max)))
        (target-state nil)
        (first t))
    (dolist (ov ovs)
      (when (overlay-get ov 'magnus-thinking)
        ;; Determine target state from first overlay
        (when first
          (setq target-state (not (overlay-get ov 'invisible)))
          (setq first nil))
        (overlay-put ov 'invisible target-state)))))

(defun magnus-trace-next-response ()
  "Move point to the next assistant response block."
  (interactive)
  (let ((pos (next-single-property-change (point) 'face)))
    (while (and pos (< pos (point-max))
                (not (eq (get-text-property pos 'face) 'magnus-trace-assistant)))
      (setq pos (next-single-property-change pos 'face)))
    (when (and pos (< pos (point-max)))
      (goto-char pos))))

(defun magnus-trace-prev-response ()
  "Move point to the previous assistant response block."
  (interactive)
  (let ((pos (previous-single-property-change (point) 'face)))
    (while (and pos (> pos (point-min))
                (not (eq (get-text-property pos 'face) 'magnus-trace-assistant)))
      (setq pos (previous-single-property-change pos 'face)))
    (when (and pos (> pos (point-min)))
      (goto-char pos))))

(defun magnus-trace--find-nearest-thinking ()
  "Find the nearest thinking overlay to point."
  (let ((best nil)
        (best-dist most-positive-fixnum))
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when (overlay-get ov 'magnus-thinking)
        (let ((dist (min (abs (- (point) (overlay-start ov)))
                         (abs (- (point) (overlay-end ov))))))
          (when (< dist best-dist)
            (setq best ov best-dist dist)))))
    best))

;;; Content parsing

(defun magnus-trace--marker-match (regexp text start)
  "Return REGEXP's (START . END) match in TEXT at or after START."
  (save-match-data
    (when (string-match regexp text start)
      (cons (match-beginning 0) (match-end 0)))))

(defun magnus-trace-parse-content (text)
  "Parse TEXT for thinking/response markers.
Finds [thinking]...[end-thinking] and [response]...[end-response]
pairs.  Returns a list of plists (:type TYPE :text TEXT) where TYPE
is `thinking' or `response'.  Unmarked text is treated as response."
  (let ((segments nil)
        (pos 0)
        (len (length text)))
    (while (< pos len)
      (let* ((think-match
              (magnus-trace--marker-match "\\[thinking\\]\n?" text pos))
             (response-match
              (magnus-trace--marker-match "\\[response\\]\n?" text pos))
             (think-start (car-safe think-match))
             (response-start (car-safe response-match)))
        (cond
         ;; Thinking block comes first (or is only one)
         ((and think-start
               (or (null response-start) (<= think-start response-start)))
          ;; Capture any text before the marker as response
          (when (> think-start pos)
            (let ((pre (string-trim (substring text pos think-start))))
              (when (not (string-empty-p pre))
                (push (list :type 'response :text pre) segments))))
          (let* ((content-start (cdr think-match))
                 (end-match
                  (magnus-trace--marker-match
                   "\\[end-thinking\\]\n?" text content-start)))
            (if end-match
                (progn
                  (let ((content
                         (string-trim
                          (substring text content-start (car end-match)))))
                    (when (not (string-empty-p content))
                      (push (list :type 'thinking :text content) segments)))
                  (setq pos (cdr end-match)))
              ;; No end marker — rest is thinking
              (let ((content (string-trim (substring text content-start))))
                (when (not (string-empty-p content))
                  (push (list :type 'thinking :text content) segments)))
              (setq pos len))))
         ;; Response block comes first (or is only one)
         ((and response-start
               (or (null think-start) (< response-start think-start)))
          ;; Capture any text before the marker as response
          (when (> response-start pos)
            (let ((pre (string-trim (substring text pos response-start))))
              (when (not (string-empty-p pre))
                (push (list :type 'response :text pre) segments))))
          (let* ((content-start (cdr response-match))
                 (end-match
                  (magnus-trace--marker-match
                   "\\[end-response\\]\n?" text content-start)))
            (if end-match
                (progn
                  (let ((content
                         (string-trim
                          (substring text content-start (car end-match)))))
                    (when (not (string-empty-p content))
                      (push (list :type 'response :text content) segments)))
                  (setq pos (cdr end-match)))
              ;; No end marker — rest is response
              (let ((content (string-trim (substring text content-start))))
                (when (not (string-empty-p content))
                  (push (list :type 'response :text content) segments)))
              (setq pos len))))
         ;; No markers found — rest is response
         (t
          (let ((rest (string-trim (substring text pos))))
            (when (not (string-empty-p rest))
              (push (list :type 'response :text rest) segments)))
          (setq pos len)))))
    (nreverse segments)))

(defun magnus-trace--text-has-markers-p (text)
  "Return non-nil if TEXT contains thinking/response markers."
  (string-match-p "\\[thinking\\]\\|\\[response\\]" text))

;;; Internal helpers

(defun magnus-trace--complete-json-p (text)
  "Return non-nil when TEXT is one complete JSON value."
  (condition-case nil
      (progn
        (ignore (json-parse-string text :object-type 'alist))
        t)
    (error
     ;; A writer may not have finished the final JSONL record yet.
     nil)))

(defun magnus-trace--read-range (file start end)
  "Read FILE bytes from START through measured END."
  (let ((coding-system-for-read 'binary))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents file nil start end)
      (buffer-string))))

(defun magnus-trace--scan-forward
    (file start end pending discarding record-function)
  "Scan FILE from START to END in bounded chunks.
PENDING and DISCARDING describe an unfinished record before START.
Call RECORD-FUNCTION with the byte start and contents of each record.  An
oversized record is represented by nil contents.  Return reader state as a
plist containing `:pending' and `:discarding'."
  (let* ((chunk-size (max 1 magnus-trace-read-chunk-bytes))
         (record-limit (max 1 magnus-trace-max-record-bytes))
         (position start)
         (fragment (or pending ""))
         (discarding-p discarding)
         (record-start (max 0 (- start (string-bytes fragment)))))
    (when (> (string-bytes fragment) record-limit)
      (setq fragment ""
            discarding-p t)
      (message "Magnus: discarding a trace record larger than %d bytes"
               record-limit))
    (cl-labels
        ((append-piece
          (piece)
          (unless discarding-p
            (if (> (+ (string-bytes fragment) (string-bytes piece))
                   record-limit)
                (progn
                  (setq fragment ""
                        discarding-p t)
                  (message
                   "Magnus: discarding a trace record larger than %d bytes"
                   record-limit))
              (setq fragment (concat fragment piece)))))
         (finish-record
          ()
          (unless (and (not discarding-p) (string-empty-p fragment))
            (funcall record-function
                     record-start
                     (unless discarding-p fragment)))
          (setq fragment ""
                discarding-p nil)))
      (while (< position end)
        (let* ((chunk-end (min end (+ position chunk-size)))
               (text (magnus-trace--read-range file position chunk-end))
               (cursor 0))
          (while (string-match "\n" text cursor)
            ;; Rendering may change global match data, so capture both bounds
            ;; before invoking the callback.
            (let ((line-end (match-beginning 0))
                  (next-line (match-end 0)))
              (append-piece (substring text cursor line-end))
              (finish-record)
              (setq cursor next-line
                    record-start (+ position cursor))))
          (append-piece (substring text cursor))
          (setq position chunk-end)))
      ;; A final JSON value is usable before its newline is flushed.  Malformed
      ;; trailing text stays bounded and is retried when the writer appends.
      (when (and (not discarding-p)
                 (not (string-empty-p fragment))
                 (magnus-trace--complete-json-p fragment))
        (funcall record-function record-start fragment)
        (setq fragment ""))
      (list :pending fragment :discarding discarding-p))))

(defun magnus-trace--tail-snapshot (file keep)
  "Return a bounded tail snapshot of FILE containing at most KEEP records.
Every disk read is capped by `magnus-trace-read-chunk-bytes'.  The entire
prefix is counted so pagination retains its exact earlier-entry count, but
only the tail ring and one bounded unfinished record are held in memory."
  (let* ((size (file-attribute-size (file-attributes file)))
         (capacity (max 0 keep))
         (ring (make-vector capacity nil))
         (next 0)
         (retained 0)
         (total 0)
         state
         pairs)
    (setq state
          (magnus-trace--scan-forward
           file 0 size "" nil
           (lambda (start line)
             (setq total (1+ total))
             (when (> capacity 0)
               (aset ring next (cons start line))
               (setq next (mod (1+ next) capacity)
                     retained (min capacity (1+ retained)))))))
    (when (> retained 0)
      (let ((oldest (if (= retained capacity) next 0)))
        (dotimes (index retained)
          (push (aref ring (mod (+ oldest index) capacity)) pairs))))
    (setq pairs (nreverse pairs))
    (list :lines (mapcar #'cdr pairs)
          :start (if pairs (caar pairs) size)
          :total total
          :skip (- total retained)
          :pending (plist-get state :pending)
          :discarding (plist-get state :discarding)
          :size size)))

(defun magnus-trace--read-previous-records (file end count)
  "Read up to COUNT nonempty JSONL records preceding byte END in FILE.
Return `:lines', `:start', and `:count'.  Reads and retained fragments are
bounded even when a preceding record has no nearby newline."
  (let ((chunk-size (max 1 magnus-trace-read-chunk-bytes))
        (record-limit (max 1 magnus-trace-max-record-bytes))
        (cursor end)
        (fragment "")
        (oversized-p nil)
        (found 0)
        pairs)
    (cl-labels
        ((prepend-piece
          (piece)
          (unless oversized-p
            (if (> (+ (string-bytes piece) (string-bytes fragment))
                   record-limit)
                (progn
                  (setq fragment ""
                        oversized-p t)
                  (message
                   "Magnus: discarding a trace record larger than %d bytes"
                   record-limit))
              (setq fragment (concat piece fragment)))))
         (finish-record
          (start)
          (unless (and (not oversized-p) (string-empty-p fragment))
            (push (cons start (unless oversized-p fragment)) pairs)
            (setq found (1+ found)))
          (setq fragment ""
                oversized-p nil)))
      (while (and (> cursor 0) (< found count))
        (let* ((chunk-start (max 0 (- cursor chunk-size)))
               (text (magnus-trace--read-range file chunk-start cursor))
               (search-end (length text))
               newline)
          (while (and (< found count)
                      (setq newline
                            (cl-position ?\n text :from-end t
                                         :end search-end)))
            (prepend-piece (substring text (1+ newline) search-end))
            (finish-record (+ chunk-start newline 1))
            (setq search-end newline))
          (when (< found count)
            (prepend-piece (substring text 0 search-end))
            (setq cursor chunk-start))))
      (when (and (zerop cursor) (< found count))
        (finish-record 0))
      (list :lines (mapcar #'cdr pairs)
            :start (if pairs (caar pairs) end)
            :count found))))

(defun magnus-trace-normalize-entry (instance entry)
  "Normalize provider JSONL ENTRY for INSTANCE, or return nil.
The returned value uses Magnus's canonical Claude-style trace shape."
  (if (and instance
           (magnus-provider-external-p instance)
           (magnus-provider-operation-p instance 'trace-entry))
      (magnus-provider-call instance 'trace-entry entry)
    entry))

(defun magnus-trace--decode-line (instance line)
  "Decode and normalize one trace LINE for INSTANCE.
Return (t . ENTRY) after successful JSON parsing.  ENTRY may be nil when the
provider intentionally ignores the record.  Return nil for malformed JSON."
  (condition-case err
      (cons t
            (magnus-trace-normalize-entry
             instance
             (json-parse-string line :object-type 'alist)))
    (error
     (message "Magnus: skipped malformed trace record: %s"
              (error-message-string err))
     nil)))

(defun magnus-trace--response-texts (text)
  "Return assistant-visible response segments from TEXT.
Thinking marker segments are deliberately omitted."
  (when (and (stringp text) (not (string-empty-p text)))
    (if (magnus-trace--text-has-markers-p text)
        (let (responses)
          (dolist (segment (magnus-trace-parse-content text))
            (when (eq (plist-get segment :type) 'response)
              (push (plist-get segment :text) responses)))
          (nreverse responses))
      (list text))))

(defun magnus-trace-entry-assistant-texts (entry)
  "Return assistant-visible text strings from canonical trace ENTRY.
User, tool, and thinking-only entries return nil.  Both vector and list
content are accepted, and visible response markers are unwrapped."
  (when (and (listp entry)
             (equal (alist-get 'type entry) "assistant"))
    (let* ((message (alist-get 'message entry))
           (content (and (listp message) (alist-get 'content message)))
           texts)
      (cond
       ((stringp content)
        (setq texts (magnus-trace--response-texts content)))
       ((or (vectorp content) (listp content))
        (seq-doseq (block content)
          (when (and (listp block)
                     (equal (alist-get 'type block) "text"))
            (dolist (text
                     (magnus-trace--response-texts
                      (alist-get 'text block)))
              (push text texts))))
        (setq texts (nreverse texts))))
      texts)))

(defun magnus-trace--cursor-signal-stale (format-string &rest arguments)
  "Signal a stale trace cursor with FORMAT-STRING and ARGUMENTS."
  (signal 'magnus-trace-cursor-stale
          (list (apply #'format format-string arguments))))

(defun magnus-trace--file-identity (attributes)
  "Return an Emacs-28-compatible file identity from ATTRIBUTES."
  (cons (file-attribute-device-number attributes)
        (file-attribute-inode-number attributes)))

(defun magnus-trace-cursor-create (instance)
  "Create an in-memory cursor at the current end of INSTANCE's trace.
Signal `magnus-trace-cursor-error' until the instance has an exact captured
session and an existing trace file.  Existing records are intentionally not
replayed."
  (let* ((session-id (magnus-instance-session-id instance))
         (file (and session-id (magnus-trace-resolve-file instance))))
    (unless session-id
      (signal 'magnus-trace-cursor-error
              '("Instance does not have a captured provider session")))
    (unless (and file (file-regular-p file))
      (signal 'magnus-trace-cursor-error
              '("Instance trace file is not available yet")))
    (let* ((canonical-file (file-truename file))
           (attributes (file-attributes canonical-file))
           (identity (magnus-trace--file-identity attributes)))
      (magnus-trace-cursor--create
       :instance instance
       :instance-id (magnus-instance-id instance)
       :provider (or (magnus-instance-provider instance) 'claude)
       :session-id session-id
       :file canonical-file
       :file-identity identity
       :offset (file-attribute-size attributes)
       :pending ""
       :discarding nil))))

(defun magnus-trace--cursor-validate (cursor)
  "Return the current file size for CURSOR, or signal that it is stale."
  (unless (magnus-trace-cursor-p cursor)
    (signal 'wrong-type-argument (list 'magnus-trace-cursor-p cursor)))
  (let* ((instance (magnus-trace-cursor-instance cursor))
         (session-id (magnus-instance-session-id instance))
         (provider (or (magnus-instance-provider instance) 'claude)))
    (unless (and (equal (magnus-instance-id instance)
                        (magnus-trace-cursor-instance-id cursor))
                 (eq provider (magnus-trace-cursor-provider cursor)))
      (magnus-trace--cursor-signal-stale
       "The Magnus instance identity or provider changed"))
    (unless (equal session-id (magnus-trace-cursor-session-id cursor))
      (magnus-trace--cursor-signal-stale
       "The provider session changed from %s to %s"
       (magnus-trace-cursor-session-id cursor) session-id))
    (let ((file (magnus-trace-resolve-file instance)))
      (unless (and file (file-regular-p file))
        (magnus-trace--cursor-signal-stale
         "The trace file disappeared or is no longer resolvable"))
      (let* ((canonical-file (file-truename file))
             (attributes (file-attributes canonical-file))
             (identity (magnus-trace--file-identity attributes))
             (size (file-attribute-size attributes)))
        (unless (and (equal canonical-file (magnus-trace-cursor-file cursor))
                     (equal identity
                            (magnus-trace-cursor-file-identity cursor)))
          (magnus-trace--cursor-signal-stale
           "The provider replaced the trace file"))
        (when (< size (magnus-trace-cursor-offset cursor))
          (magnus-trace--cursor-signal-stale
           "The trace file was truncated"))
        size))))

(defun magnus-trace-cursor-read (cursor)
  "Read newly completed assistant response strings from CURSOR.
Advance CURSOR in place.  Partial and oversized records reuse the trace
viewer's bounded scanner.  Signal `magnus-trace-cursor-stale' rather than
silently following a replacement session, file, or truncated history."
  (let* ((size (magnus-trace--cursor-validate cursor))
         (start (magnus-trace-cursor-offset cursor))
         (file (magnus-trace-cursor-file cursor))
         texts)
    (when (> size start)
      (let ((state
             (magnus-trace--scan-forward
              file start size
              (magnus-trace-cursor-pending cursor)
              (magnus-trace-cursor-discarding cursor)
              (lambda (_record-start line)
                (when line
                  (when-let ((decoded
                              (magnus-trace--decode-line
                               (magnus-trace-cursor-instance cursor) line)))
                    (dolist (text
                             (magnus-trace-entry-assistant-texts
                              (cdr decoded)))
                      (push text texts))))))))
        (setf (magnus-trace-cursor-offset cursor) size
              (magnus-trace-cursor-pending cursor)
              (plist-get state :pending)
              (magnus-trace-cursor-discarding cursor)
              (plist-get state :discarding))))
    (nreverse texts)))

(defun magnus-trace--render-json-line (line)
  "Parse and render one provider JSONL LINE.
Return non-nil when LINE parsed, even when the provider ignores its record."
  (when-let ((decoded
              (magnus-trace--decode-line magnus-trace--instance line)))
    (when (cdr decoded)
      (magnus-trace--render-entry (cdr decoded)))
    t))

(defun magnus-trace--append-new-entries (jsonl-file)
  "Append new entries from JSONL-FILE to the current trace buffer.
On initial load, scans bounded byte chunks and retains only the last
`magnus-trace-max-initial-entries' entries.  Subsequent refreshes likewise
read new bytes in bounded chunks from the file offset."
  (let* ((file-size (file-attribute-size (file-attributes jsonl-file)))
         (at-end (eobp)))
    (when (and magnus-trace--jsonl-file
               (or (not (equal jsonl-file magnus-trace--jsonl-file))
                   (< file-size magnus-trace--file-offset)))
      (let ((session-id magnus-trace--session-id))
        (magnus-trace--reset-read-state t)
        (setq magnus-trace--session-id session-id)))
    (setq magnus-trace--jsonl-file jsonl-file)
    (cond
     ;; Initial load: scan a stable EOF and retain only the last N records.
     ((zerop magnus-trace--file-offset)
      (if magnus-trace-max-initial-entries
          (let* ((snapshot
                  (magnus-trace--tail-snapshot
                   jsonl-file magnus-trace-max-initial-entries))
                 (lines (plist-get snapshot :lines))
                 (skip (plist-get snapshot :skip)))
            (when lines
              (magnus-trace--render-lines lines skip))
            (setq magnus-trace--file-offset (plist-get snapshot :size)
                  magnus-trace--pending-text
                  (plist-get snapshot :pending)
                  magnus-trace--discarding-incomplete-record-p
                  (plist-get snapshot :discarding)
                  magnus-trace--last-line-count
                  (plist-get snapshot :total)
                  magnus-trace--skip-count skip
                  magnus-trace--page-start-offset
                  (plist-get snapshot :start)))
        ;; An explicit nil limit still renders every entry, but streams them
        ;; instead of materializing the whole JSONL file as one Lisp string.
        (let ((total 0)
              state)
          (setq state
                (magnus-trace--scan-forward
                 jsonl-file 0 file-size "" nil
                 (lambda (_start line)
                   (setq total (1+ total))
                   (when line
                     (magnus-trace--render-lines (list line) 0)))))
          (setq magnus-trace--file-offset file-size
                magnus-trace--pending-text (plist-get state :pending)
                magnus-trace--discarding-incomplete-record-p
                (plist-get state :discarding)
                magnus-trace--last-line-count total
                magnus-trace--skip-count 0
                magnus-trace--page-start-offset 0))))
     ;; Incremental: read only new bytes
     ((> file-size magnus-trace--file-offset)
      (let ((new-count 0)
            state)
        (setq state
              (magnus-trace--scan-forward
               jsonl-file magnus-trace--file-offset file-size
               magnus-trace--pending-text
               magnus-trace--discarding-incomplete-record-p
               (lambda (_start line)
                 (setq new-count (1+ new-count))
                 (when line
                   (magnus-trace--render-lines (list line) 0)))))
        (setq magnus-trace--file-offset file-size
              magnus-trace--pending-text (plist-get state :pending)
              magnus-trace--discarding-incomplete-record-p
              (plist-get state :discarding)
              magnus-trace--last-line-count
              (+ magnus-trace--last-line-count new-count)))))
    ;; Trim buffer if it has grown too large (2x cap)
    (when (and magnus-trace-max-initial-entries
               (> magnus-trace--rendered-count
                  (* 2 magnus-trace-max-initial-entries)))
      (magnus-trace--trim jsonl-file))
    ;; Follow tail if user was at end
    (when at-end
      (goto-char (point-max))
      (let ((win (get-buffer-window (current-buffer))))
        (when win
          (set-window-point win (point-max)))))))

(defun magnus-trace--render-lines (lines skip)
  "Render LINES into the current trace buffer.
SKIP is the number of earlier entries omitted (for the header)."
  (let ((inhibit-read-only t)
        (parsed-count 0))
    (save-excursion
      (goto-char (point-max))
      (when (> skip 0)
        (insert (propertize
                 (format "── %d earlier entries (press [ to load more) ──\n\n"
                         skip)
                 'face 'magnus-trace-separator
                 'magnus-trace-header t)))
      (dolist (line lines)
        (when (and line (magnus-trace--render-json-line line))
          (setq parsed-count (1+ parsed-count)))))
    (setq magnus-trace--rendered-count
          (+ magnus-trace--rendered-count parsed-count))))

(defun magnus-trace--trim (jsonl-file)
  "Trim the current trace buffer to last N entries from JSONL-FILE."
  (let* ((snapshot
          (magnus-trace--tail-snapshot
           jsonl-file magnus-trace-max-initial-entries))
         (lines-to-render (plist-get snapshot :lines))
         (skip (plist-get snapshot :skip))
         (inhibit-read-only t))
    (erase-buffer)
    (remove-overlays)
    (setq magnus-trace--rendered-count 0)
    (when lines-to-render
      (magnus-trace--render-lines lines-to-render skip))
    (setq magnus-trace--last-line-count (plist-get snapshot :total)
          magnus-trace--skip-count skip
          magnus-trace--page-start-offset (plist-get snapshot :start)
          magnus-trace--file-offset (plist-get snapshot :size)
          magnus-trace--pending-text (plist-get snapshot :pending)
          magnus-trace--discarding-incomplete-record-p
          (plist-get snapshot :discarding))))

(defun magnus-trace--render-entry (entry)
  "Render a JSONL ENTRY into the trace buffer."
  (let ((type (alist-get 'type entry))
        (message (alist-get 'message entry))
        (timestamp (alist-get 'timestamp entry)))
    (cond
     ((string= type "user")
      (let ((content (alist-get 'content message)))
        (when (and content (stringp content) (not (string-empty-p content)))
          (insert (propertize (format "── User [%s] ──\n"
                                     (magnus-trace--format-time timestamp))
                             'face 'magnus-trace-separator))
          (insert (propertize (concat content "\n\n")
                             'face 'magnus-trace-user)))))
     ((string= type "assistant")
      (let ((content (alist-get 'content message)))
        (when (vectorp content)
          (let ((has-output nil))
            (seq-doseq (block content)
              (let ((block-type (alist-get 'type block)))
                (cond
                 ((string= block-type "thinking")
                  (let ((thinking (alist-get 'thinking block)))
                    (when (and thinking (not (string-empty-p thinking)))
                      (unless has-output
                        (insert (propertize (format "── Thinking [%s] ──\n"
                                                   (magnus-trace--format-time timestamp))
                                           'face 'magnus-trace-separator))
                        (setq has-output t))
                      (let ((start (point)))
                        (insert (propertize (concat thinking "\n\n")
                                           'face 'magnus-trace-thinking))
                        (let ((ov (make-overlay start (point))))
                          (overlay-put ov 'magnus-thinking t)
                          (overlay-put ov 'evaporate t))))))
                 ((string= block-type "text")
                  (let ((text (alist-get 'text block)))
                    (when (and text (not (string-empty-p text)))
                      (if (magnus-trace--text-has-markers-p text)
                          ;; Parse [thinking]/[response] markers
                          (let ((segments (magnus-trace-parse-content text)))
                            (dolist (seg segments)
                              (let ((seg-type (plist-get seg :type))
                                    (seg-text (plist-get seg :text)))
                                (cond
                                 ((eq seg-type 'thinking)
                                  (unless has-output
                                    (insert (propertize
                                            (format "── Thinking [%s] ──\n"
                                                    (magnus-trace--format-time timestamp))
                                            'face 'magnus-trace-separator))
                                    (setq has-output t))
                                  (let ((start (point)))
                                    (insert (propertize (concat seg-text "\n\n")
                                                       'face 'magnus-trace-thinking))
                                    (let ((ov (make-overlay start (point))))
                                      (overlay-put ov 'magnus-thinking t)
                                      (overlay-put ov 'evaporate t))))
                                 ((eq seg-type 'response)
                                  (unless has-output
                                    (insert (propertize
                                            (format "── Assistant [%s] ──\n"
                                                    (magnus-trace--format-time timestamp))
                                            'face 'magnus-trace-separator))
                                    (setq has-output t))
                                  (insert (propertize (concat seg-text "\n\n")
                                                     'face 'magnus-trace-assistant)))))))
                        ;; No markers — render as plain assistant text
                        (unless has-output
                          (insert (propertize (format "── Assistant [%s] ──\n"
                                                     (magnus-trace--format-time timestamp))
                                             'face 'magnus-trace-separator))
                          (setq has-output t))
                        (insert (propertize (concat text "\n\n")
                                           'face 'magnus-trace-assistant))))))))))))))))

(defun magnus-trace--format-time (timestamp)
  "Format ISO TIMESTAMP to HH:MM:SS."
  (if (and timestamp (stringp timestamp))
      (if (string-match "T\\([0-9]+:[0-9]+:[0-9]+\\)" timestamp)
          (match-string 1 timestamp)
        "")
    ""))

;;; Timer management

(defun magnus-trace--ensure-timer ()
  "Ensure the trace auto-refresh timer is running."
  (unless magnus-trace--timer
    (setq magnus-trace--timer
          (run-with-timer 2 5 #'magnus-trace--sync-all))))

(defun magnus-trace--sync-all ()
  "Auto-refresh all open trace buffers.
The timer is kept alive even when no trace buffers exist, to avoid
a race where a buffer is opened between the check and the cancel.
The timer is cheap (no-op when nothing is open) and is only stopped
when magnus shuts down."
  (dolist (instance (magnus-instances-list))
    (let ((trace-buf (get-buffer (format "*trace:%s*" (magnus-instance-name instance)))))
      (when (and trace-buf (buffer-live-p trace-buf))
        (with-current-buffer trace-buf
          (condition-case err
              (magnus-trace-refresh)
            (error
             (message "Magnus: trace refresh error for %s: %s"
                      (magnus-instance-name instance)
                      (error-message-string err)))))))))

(defun magnus-trace-stop-timer ()
  "Stop the trace auto-refresh timer."
  (when magnus-trace--timer
    (cancel-timer magnus-trace--timer)
    (setq magnus-trace--timer nil)))

;;; Turn boundary scanning, sticky error classification, and sanitized excerpts

(defconst magnus-trace-excerpt-default-max-bytes 24576
  "Default UTF-8 byte budget for `magnus-trace-write-sanitized-excerpt'.")

(defconst magnus-trace--assistant-preview-max-chars 280
  "Maximum character length of `:assistant-preview' on scanned turn plists.")

(defconst magnus-trace--sticky-error-regexp
  (concat
   "\\(?:"
   "cyber_policy\\|usage_policy\\|content_policy\\|policy_violation"
   "\\|policy_block\\|content_filter\\|content_management_policy"
   "\\|moderation\\|safety_system\\|safety_policy\\|classifier"
   "\\|\\brefusal\\b\\|\\brefused\\b"
   "\\|violat\\(?:e\\|es\\|ed\\|ing\\)[^.\n]*policy"
   "\\|blocked by[^.\n]*policy\\|flagged[^.\n]*policy"
   "\\|reasoning_extraction\\|invalid_prompt"
   "\\|context_length_exceeded\\|model_context_window_exceeded"
   "\\|prompt is too long"
   "\\|tool_use[^.\n]*without[^.\n]*tool_result"
   "\\|tool_result[^.\n]*without[^.\n]*tool_use"
   "\\|unexpected[^.\n]*tool_use_id"
   "\\)")
  "Case-insensitive pattern identifying sticky provider or history errors.")

(defconst magnus-trace--aborted-error-regexp
  "\\b\\(?:turn_aborted\\|abort\\(?:ed\\)?\\|cancel\\(?:l?ed\\)?\\|interrupt\\(?:ed\\)?\\)\\b"
  "Case-insensitive pattern identifying user-aborted or cancelled turns.")

(defun magnus-trace--scan-records-with-bounds (file start end record-function)
  "Scan FILE bytes from START to END in bounded chunks with exact byte bounds.
Call RECORD-FUNCTION with `(RECORD-START RECORD-END DECODED-LINE)' for each
complete UTF-8 JSONL record, where RECORD-START and RECORD-END are exact file
byte offsets (RECORD-END includes the terminating newline when present)."
  (let* ((chunk-size (max 1 magnus-trace-read-chunk-bytes))
         (record-limit (max 1 magnus-trace-max-record-bytes))
         (position start)
         (fragment "")
         (discarding-p nil)
         (record-start start))
    (cl-labels
        ((append-piece
          (piece)
          (unless discarding-p
            (if (> (+ (string-bytes fragment) (string-bytes piece))
                   record-limit)
                (progn
                  (setq fragment ""
                        discarding-p t)
                  (message
                   "Magnus: discarding a trace record larger than %d bytes"
                   record-limit))
              (setq fragment (concat fragment piece)))))
         (emit-record
          (record-end)
          (unless (and (not discarding-p) (string-empty-p fragment))
            (funcall record-function
                     record-start
                     record-end
                     (unless discarding-p
                       (decode-coding-string fragment 'utf-8))))
          (setq fragment ""
                discarding-p nil)))
      (while (< position end)
        (let* ((chunk-end (min end (+ position chunk-size)))
               (text (magnus-trace--read-range file position chunk-end))
               (cursor 0))
          (while (string-match "\n" text cursor)
            (let ((line-end (match-beginning 0))
                  (next-line (match-end 0)))
              (append-piece (substring text cursor line-end))
              (emit-record (+ position next-line))
              (setq cursor next-line
                    record-start (+ position cursor))))
          (append-piece (substring text cursor))
          (setq position chunk-end)))
      (when (and (not discarding-p)
                 (not (string-empty-p fragment)))
        (let ((decoded (decode-coding-string fragment 'utf-8)))
          (when (magnus-trace--complete-json-p decoded)
            (funcall record-function record-start end decoded)))))))

(defun magnus-trace--parse-turn-json (line)
  "Parse decoded JSONL LINE into an alist mapping JSON null and false to nil."
  (when (and (stringp line) (not (string-empty-p (string-trim line))))
    (condition-case err
        (let ((parsed (json-parse-string line
                                         :object-type 'alist
                                         :array-type 'list
                                         :null-object nil
                                         :false-object nil)))
          (and (listp parsed) parsed))
      (error
       (message "Magnus: skipped malformed trace record during turn scan: %s"
                (error-message-string err))
       nil))))

(defun magnus-trace--classify-error (code message-text &optional default-kind)
  "Classify provider error CODE and MESSAGE-TEXT into a turn `:error-kind'.
Returns one of `sticky-policy', `aborted', or `api-error'."
  (let* ((case-fold-search t)
         (combined (string-trim
                    (concat (if (stringp code) code "")
                            " "
                            (if (stringp message-text) message-text "")))))
    (cond
     ((and (not (string-empty-p combined))
           (string-match-p magnus-trace--sticky-error-regexp combined))
      'sticky-policy)
     ((or (eq default-kind 'aborted)
          (and (not (string-empty-p combined))
               (string-match-p magnus-trace--aborted-error-regexp combined)))
      'aborted)
     (t (or default-kind 'api-error)))))

(defun magnus-trace--extract-error-details (err-obj &optional fallback-code fallback-msg)
  "Extract `(CODE . MESSAGE)' strings from provider ERR-OBJ."
  (let (code msg)
    (cond
     ((stringp err-obj)
      (setq code (or fallback-code err-obj)
            msg (or fallback-msg err-obj)))
     ((listp err-obj)
      (let ((nested (alist-get 'error err-obj))
            (info (or (alist-get 'codex_error_info err-obj)
                      (alist-get 'codexErrorInfo err-obj))))
        (setq code
              (or (and (stringp info) info)
                  (and (listp info)
                       (or (alist-get 'type info)
                           (alist-get 'code info)))
                  (and (stringp (alist-get 'code err-obj))
                       (alist-get 'code err-obj))
                  (and (stringp (alist-get 'type err-obj))
                       (alist-get 'type err-obj))
                  (and (listp nested)
                       (or (alist-get 'code nested)
                           (alist-get 'type nested)))
                  fallback-code))
        (setq msg
              (or (and (stringp (alist-get 'message err-obj))
                       (alist-get 'message err-obj))
                  (and (listp nested)
                       (stringp (alist-get 'message nested))
                       (alist-get 'message nested))
                  (and (stringp nested) nested)
                  fallback-msg
                  (and (stringp code) code))))))
    (cons (and (stringp code) (not (string-empty-p (string-trim code)))
               (string-trim code))
          (and (stringp msg) (not (string-empty-p (string-trim msg)))
               (string-trim msg)))))

(defun magnus-trace--format-preview (texts)
  "Collapse visible response TEXTS into a bounded single-line preview, or nil."
  (when texts
    (let* ((joined (string-trim (mapconcat #'string-trim texts "\n\n")))
           (flat (string-trim
                  (replace-regexp-in-string "[[:space:]\r\n]+" " " joined))))
      (unless (string-empty-p flat)
        (if (<= (length flat) magnus-trace--assistant-preview-max-chars)
            flat
          (concat (substring flat 0
                             (1- magnus-trace--assistant-preview-max-chars))
                  "…"))))))

(defun magnus-trace--join-response-texts (texts)
  "Join visible response TEXTS cleanly for sanitized excerpts, or return nil."
  (when texts
    (let ((joined (string-trim
                   (mapconcat #'string-trim
                              (cl-remove-if
                               (lambda (s)
                                 (or (not (stringp s))
                                     (string-empty-p (string-trim s))))
                               texts)
                              "\n\n"))))
      (unless (string-empty-p joined)
        joined))))

(defun magnus-trace--make-turn-builder
    (index start-offset end-offset &optional turn-id user-text timestamp)
  "Create a mutable turn builder plist for turn INDEX."
  (list :index index
        :turn-id turn-id
        :user-text (or user-text "")
        :responses nil
        :timestamp timestamp
        :start-offset start-offset
        :end-offset end-offset
        :status 'in-progress
        :error-kind nil
        :error-code nil
        :error-message nil))

(defun magnus-trace--finalize-turn-plist (builder &optional include-full-text)
  "Convert mutable turn BUILDER into the public turn contract plist.
When INCLUDE-FULL-TEXT is non-nil, include `:assistant-text' for internal
excerpt generation."
  (let* ((responses (nreverse (plist-get builder :responses)))
         (base (list :index (plist-get builder :index)
                     :turn-id (plist-get builder :turn-id)
                     :user-text (or (plist-get builder :user-text) "")
                     :assistant-preview (magnus-trace--format-preview responses)
                     :timestamp (plist-get builder :timestamp)
                     :start-offset (plist-get builder :start-offset)
                     :end-offset (plist-get builder :end-offset)
                     :status (plist-get builder :status)
                     :error-kind (plist-get builder :error-kind)
                     :error-code (plist-get builder :error-code)
                     :error-message (plist-get builder :error-message))))
    (if include-full-text
        (append base
                (list :assistant-text
                      (magnus-trace--join-response-texts responses)))
      base)))

(defun magnus-trace--abandon-unfinished-turn (builder)
  "Mark an unfinished non-trailing turn BUILDER as aborted before a new turn."
  (when (and builder (eq (plist-get builder :status) 'in-progress))
    (plist-put builder :status 'failed)
    (unless (plist-get builder :error-kind)
      (plist-put builder :error-kind 'aborted)
      (plist-put builder :error-code "incomplete")
      (plist-put builder :error-message "Turn did not complete")))
  builder)

;;; Codex rollout turn scanner

(defun magnus-trace--scan-codex-turns (file &optional include-full-text)
  "Scan Codex rollout FILE and return chronological turn plists.
When INCLUDE-FULL-TEXT is non-nil, attach `:assistant-text'."
  (let* ((size (file-attribute-size (file-attributes file)))
         (turns nil)
         (next-index 1)
         (current nil)
         (current-settled nil))
    (cl-labels
        ((push-current
          (abandon-if-open)
          (when current
            (when abandon-if-open
              (magnus-trace--abandon-unfinished-turn current))
            (push (magnus-trace--finalize-turn-plist current include-full-text)
                  turns)
            (setq current nil
                  current-settled nil)))
         (open-turn
          (start end &optional turn-id user-text timestamp)
          (push-current t)
          (setq current (magnus-trace--make-turn-builder
                         next-index start end turn-id user-text timestamp)
                next-index (1+ next-index)
                current-settled nil)))
      (magnus-trace--scan-records-with-bounds
       file 0 size
       (lambda (rec-start rec-end line)
         (when-let* ((entry (magnus-trace--parse-turn-json line)))
           (let ((top-type (alist-get 'type entry))
                 (timestamp (alist-get 'timestamp entry))
                 (payload (alist-get 'payload entry)))
             (cond
              ((and (equal top-type "event_msg") (listp payload))
               (let ((ev-type (alist-get 'type payload)))
                 (pcase ev-type
                   ("task_started"
                    (open-turn rec-start rec-end
                               (alist-get 'turn_id payload)
                               ""
                               timestamp))
                   ("user_message"
                    (let ((msg (string-trim
                                (or (alist-get 'message payload) ""))))
                      (if (or (null current)
                              current-settled
                              (not (string-empty-p
                                    (plist-get current :user-text))))
                          (open-turn rec-start rec-end
                                     (alist-get 'turn_id payload)
                                     msg
                                     timestamp)
                        (plist-put current :user-text msg)
                        (unless (plist-get current :timestamp)
                          (plist-put current :timestamp timestamp))
                        (when-let* ((tid (alist-get 'turn_id payload)))
                          (unless (plist-get current :turn-id)
                            (plist-put current :turn-id tid)))
                        (plist-put current :end-offset rec-end))))
                   ("agent_message"
                    (when current
                      (dolist (resp (magnus-trace--response-texts
                                     (alist-get 'message payload)))
                        (plist-put current :responses
                                   (cons resp (plist-get current :responses))))
                      (unless current-settled
                        (plist-put current :end-offset rec-end))))
                   ((or "error" "stream_error")
                    (when (and current (not current-settled))
                      (let* ((details (magnus-trace--extract-error-details
                                       payload ev-type
                                       (alist-get 'message payload)))
                             (code (car details))
                             (msg (cdr details)))
                        (plist-put current :error-code code)
                        (plist-put current :error-message msg)
                        (plist-put current :error-kind
                                   (magnus-trace--classify-error code msg))
                        (plist-put current :end-offset rec-end))))
                   ("turn_aborted"
                    (unless current
                      (open-turn rec-start rec-end
                                 (alist-get 'turn_id payload) "" timestamp))
                    (when-let* ((tid (alist-get 'turn_id payload)))
                      (plist-put current :turn-id tid))
                    (let* ((reason (or (alist-get 'reason payload)
                                       "turn_aborted"))
                           (msg (or (alist-get 'message payload)
                                    (alist-get 'reason payload)
                                    "Turn aborted"))
                           (kind (magnus-trace--classify-error
                                  reason msg 'aborted)))
                      (plist-put current :status 'failed)
                      (plist-put current :error-kind kind)
                      (plist-put current :error-code reason)
                      (plist-put current :error-message msg)
                      (plist-put current :end-offset rec-end)
                      (setq current-settled t)))
                   ("task_complete"
                    (unless current
                      (open-turn rec-start rec-end
                                 (alist-get 'turn_id payload) "" timestamp))
                    (when-let* ((tid (alist-get 'turn_id payload)))
                      (plist-put current :turn-id tid))
                    (when (and (null (plist-get current :responses))
                               (stringp (alist-get 'last_agent_message payload)))
                      (dolist (resp (magnus-trace--response-texts
                                     (alist-get 'last_agent_message payload)))
                        (plist-put current :responses
                                   (cons resp (plist-get current :responses)))))
                    (let ((err-obj (alist-get 'error payload)))
                      (if (null err-obj)
                          (progn
                            (plist-put current :status 'ok)
                            (plist-put current :error-kind nil)
                            (plist-put current :error-code nil)
                            (plist-put current :error-message nil))
                        (let* ((details (magnus-trace--extract-error-details
                                         err-obj
                                         (plist-get current :error-code)
                                         (plist-get current :error-message)))
                               (code (car details))
                               (msg (or (cdr details) "Codex turn failed")))
                          (plist-put current :status 'failed)
                          (plist-put current :error-code code)
                          (plist-put current :error-message msg)
                          (plist-put current :error-kind
                                     (magnus-trace--classify-error code msg)))))
                    (plist-put current :end-offset rec-end)
                    (setq current-settled t))
                   (_
                    (when (and current (not current-settled))
                      (plist-put current :end-offset rec-end))))))
              (t
               (when (and current (not current-settled))
                 (plist-put current :end-offset rec-end))))))))
      (push-current nil))
    (nreverse turns)))

;;; Claude Code JSONL turn scanner

(defun magnus-trace--claude-interrupt-text-p (text)
  "Return non-nil when user TEXT is Claude Code's built-in interrupt marker."
  (and (stringp text)
       (string-match-p
        "\\`\\[Request interrupted by user\\(?: for tool use\\)?\\]\\'"
        (string-trim text))))

(defun magnus-trace--claude-user-prompt-text (entry)
  "Extract human prompt text from Claude `user' ENTRY, or return nil.
Returns nil for sidechain records, meta records, and internal `tool_result'
continuations."
  (when (and (equal (alist-get 'type entry) "user")
             (null (alist-get 'isSidechain entry))
             (null (alist-get 'isMeta entry))
             (null (alist-get 'toolUseResult entry)))
    (let* ((message (alist-get 'message entry))
           (content (and (listp message) (alist-get 'content message))))
      (cond
       ((stringp content)
        (let ((trimmed (string-trim content)))
          (when (and (not (string-empty-p trimmed))
                     (not (string-prefix-p "<local-command-" trimmed)))
            trimmed)))
       ((listp content)
        (unless (cl-some (lambda (block)
                           (and (listp block)
                                (equal (alist-get 'type block) "tool_result")))
                         content)
          (let ((texts nil)
                (has-media nil))
            (dolist (block content)
              (when (listp block)
                (let ((btype (alist-get 'type block)))
                  (cond
                   ((and (equal btype "text")
                         (stringp (alist-get 'text block)))
                    (let ((t-str (string-trim (alist-get 'text block))))
                      (when (and (not (string-empty-p t-str))
                                 (not (string-prefix-p "<local-command-" t-str)))
                        (push t-str texts))))
                   ((member btype '("image" "document"))
                    (setq has-media t))))))
            (setq texts (nreverse texts))
            (cond
             (texts (mapconcat #'identity texts "\n"))
             (has-media "[attachment]")))))))))

(defun magnus-trace--claude-assistant-raw-texts (entry)
  "Extract raw text block strings from Claude `assistant' ENTRY."
  (let* ((message (alist-get 'message entry))
         (content (and (listp message) (alist-get 'content message)))
         (texts nil))
    (cond
     ((stringp content)
      (unless (string-empty-p (string-trim content))
        (push (string-trim content) texts)))
     ((listp content)
      (dolist (block content)
        (when (and (listp block)
                   (equal (alist-get 'type block) "text")
                   (stringp (alist-get 'text block))
                   (not (string-empty-p (string-trim (alist-get 'text block)))))
          (push (string-trim (alist-get 'text block)) texts)))))
    (nreverse texts)))

(defun magnus-trace--claude-assistant-has-tool-use-p (entry)
  "Return non-nil when Claude `assistant' ENTRY requests a `tool_use'."
  (let* ((message (alist-get 'message entry))
         (stop-reason (and (listp message) (alist-get 'stop_reason message)))
         (content (and (listp message) (alist-get 'content message))))
    (or (equal stop-reason "tool_use")
        (and (listp content)
             (cl-some (lambda (block)
                        (and (listp block)
                             (equal (alist-get 'type block) "tool_use")))
                      content)))))

(defun magnus-trace--scan-claude-turns (file &optional include-full-text)
  "Scan Claude Code session JSONL FILE and return chronological turn plists.
`:turn-id' on healthy turns is the final `assistant' record's `uuid' (matching
Claude's `last-prompt.leafUuid'), and `:end-offset' is the exact UTF-8 byte
offset after that turn."
  (let* ((size (file-attribute-size (file-attributes file)))
         (turns nil)
         (next-index 1)
         (current nil))
    (cl-labels
        ((push-current
          (abandon-if-open)
          (when current
            (when abandon-if-open
              (magnus-trace--abandon-unfinished-turn current))
            (push (magnus-trace--finalize-turn-plist current include-full-text)
                  turns)
            (setq current nil))))
      (magnus-trace--scan-records-with-bounds
       file 0 size
       (lambda (rec-start rec-end line)
         (when-let* ((entry (magnus-trace--parse-turn-json line)))
           (unless (alist-get 'isSidechain entry)
             (let ((type (alist-get 'type entry))
                   (uuid (alist-get 'uuid entry))
                   (timestamp (alist-get 'timestamp entry)))
               (cond
                ;; Human user prompt (or user interrupt marker)
                ((equal type "user")
                 (if-let* ((prompt-text
                            (magnus-trace--claude-user-prompt-text entry)))
                     (if (and current
                              (magnus-trace--claude-interrupt-text-p prompt-text))
                         (progn
                           (plist-put current :status 'failed)
                           (plist-put current :error-kind 'aborted)
                           (plist-put current :error-code "interrupted")
                           (plist-put current :error-message prompt-text)
                           (plist-put current :end-offset rec-end))
                       (push-current t)
                       (setq current (magnus-trace--make-turn-builder
                                      next-index rec-start rec-end
                                      uuid prompt-text timestamp)
                             next-index (1+ next-index)))
                   ;; Internal tool_result user entry keeps current turn in-progress.
                   (when current
                     (plist-put current :status 'in-progress)
                     (plist-put current :end-offset rec-end))))
                ;; Assistant response, tool call, or API/policy error
                ((equal type "assistant")
                 (unless current
                   (setq current (magnus-trace--make-turn-builder
                                  next-index rec-start rec-end
                                  uuid "" timestamp)
                         next-index (1+ next-index)))
                 (when (and (stringp uuid) (not (string-empty-p uuid)))
                   (plist-put current :turn-id uuid))
                 (let* ((message (alist-get 'message entry))
                        (stop-reason (and (listp message)
                                          (alist-get 'stop_reason message)))
                        (api-error-p (alist-get 'isApiErrorMessage entry))
                        (err-field (alist-get 'error entry))
                        (raw-texts (magnus-trace--claude-assistant-raw-texts entry))
                        (tool-use-p (magnus-trace--claude-assistant-has-tool-use-p
                                     entry)))
                   (cond
                    ((or api-error-p
                         err-field
                         (member stop-reason
                                 '("refusal" "model_context_window_exceeded")))
                     (let* ((joined-raw (and raw-texts
                                             (mapconcat #'identity raw-texts "\n")))
                            (details (magnus-trace--extract-error-details
                                      err-field stop-reason joined-raw))
                            (code (or (car details) stop-reason "api_error"))
                            (msg (or joined-raw (cdr details)
                                     "Claude assistant turn failed")))
                       (plist-put current :status 'failed)
                       (plist-put current :error-code code)
                       (plist-put current :error-message msg)
                       (plist-put current :error-kind
                                  (magnus-trace--classify-error code msg))
                       (plist-put current :end-offset rec-end)))
                    (tool-use-p
                     (dolist (raw raw-texts)
                       (dolist (vis (magnus-trace--response-texts raw))
                         (plist-put current :responses
                                    (cons vis (plist-get current :responses)))))
                     (plist-put current :status 'in-progress)
                     (plist-put current :end-offset rec-end))
                    (t
                     (dolist (raw raw-texts)
                       (dolist (vis (magnus-trace--response-texts raw))
                         (plist-put current :responses
                                    (cons vis (plist-get current :responses)))))
                     (when (or (member stop-reason
                                       '("end_turn" "stop_sequence" "max_tokens"))
                               raw-texts)
                       (plist-put current :status 'ok)
                       (plist-put current :error-kind nil)
                       (plist-put current :error-code nil)
                       (plist-put current :error-message nil))
                     (plist-put current :end-offset rec-end)))))
                ;; Trailing turn bookkeeping safe to include in turn slice
                ((member type '("cost-state" "last-prompt"))
                 (when current
                   (let ((leaf (alist-get 'leafUuid entry)))
                     (when (or (equal type "cost-state")
                               (null leaf)
                               (equal leaf (plist-get current :turn-id)))
                       (plist-put current :end-offset rec-end)))))
                ;; System api_error record while a turn is still open
                ((and (equal type "system")
                      current
                      (eq (plist-get current :status) 'in-progress)
                      (or (equal (alist-get 'subtype entry) "api_error")
                          (alist-get 'error entry)))
                 (let* ((details (magnus-trace--extract-error-details
                                  (or (alist-get 'error entry) entry)
                                  (alist-get 'subtype entry)
                                  (alist-get 'content entry)))
                        (code (car details))
                        (msg (cdr details)))
                   (plist-put current :error-code code)
                   (plist-put current :error-message msg)
                   (plist-put current :error-kind
                              (magnus-trace--classify-error code msg))
                   (plist-put current :end-offset rec-end)))
                (t
                 (when (and current
                            (eq (plist-get current :status) 'in-progress))
                   (plist-put current :end-offset rec-end)))))))))
      (push-current nil))
    (nreverse turns)))

;;; Antigravity (`agy') transcript turn scanner

(defun magnus-trace--unwrap-agy-user-request (text)
  "Extract inner user prompt from Antigravity `<USER_REQUEST>' wrapper in TEXT."
  (if (and (stringp text)
           (string-match
            "<USER_REQUEST>\n?\\(\\(?:.\\|\n\\)*?\\)\n?</USER_REQUEST>"
            text))
      (string-trim (match-string 1 text))
    (and (stringp text) (string-trim text))))

(defun magnus-trace--agy-step-id (entry &optional fallback)
  "Return a stable turn identifier for Antigravity ENTRY, or FALLBACK."
  (let ((step (alist-get 'step_index entry))
        (id (or (alist-get 'turn_id entry) (alist-get 'id entry))))
    (cond
     ((and (stringp id) (not (string-empty-p id))) id)
     ((integerp step) (format "agy-step:%d" step))
     ((and (stringp step) (not (string-empty-p step)))
      (format "agy-step:%s" step))
     (t fallback))))

(defun magnus-trace--scan-agy-turns (file &optional include-full-text)
  "Scan Antigravity `transcript.jsonl' FILE and return chronological turn plists."
  (let* ((size (file-attribute-size (file-attributes file)))
         (turns nil)
         (next-index 1)
         (current nil))
    (cl-labels
        ((push-current
          (abandon-if-open)
          (when current
            (when abandon-if-open
              (magnus-trace--abandon-unfinished-turn current))
            (push (magnus-trace--finalize-turn-plist current include-full-text)
                  turns)
            (setq current nil))))
      (magnus-trace--scan-records-with-bounds
       file 0 size
       (lambda (rec-start rec-end line)
         (when-let* ((entry (magnus-trace--parse-turn-json line)))
           (let ((type (alist-get 'type entry))
                 (timestamp (or (alist-get 'created_at entry)
                                (alist-get 'timestamp entry))))
             (pcase type
               ("USER_INPUT"
                (push-current t)
                (let ((prompt (or (magnus-trace--unwrap-agy-user-request
                                   (alist-get 'content entry))
                                  ""))
                      (tid (magnus-trace--agy-step-id
                            entry
                            (and timestamp (format "agy:%s" timestamp)))))
                  (setq current (magnus-trace--make-turn-builder
                                 next-index rec-start rec-end
                                 tid prompt timestamp)
                        next-index (1+ next-index))))
               ("PLANNER_RESPONSE"
                (unless current
                  (setq current (magnus-trace--make-turn-builder
                                 next-index rec-start rec-end
                                 (magnus-trace--agy-step-id entry)
                                 "" timestamp)
                        next-index (1+ next-index)))
                (plist-put current :turn-id
                           (magnus-trace--agy-step-id
                            entry (plist-get current :turn-id)))
                (let* ((err-obj (alist-get 'error entry))
                       (status (alist-get 'status entry))
                       (status-up (and (stringp status) (upcase status)))
                       (tool-calls (alist-get 'tool_calls entry))
                       (content (alist-get 'content entry)))
                  (cond
                   ((or err-obj
                        (member status-up
                                '("ERROR" "FAILED" "ABORTED" "CANCELLED")))
                    (let* ((default-kind
                            (and (member status-up '("ABORTED" "CANCELLED"))
                                 'aborted))
                           (details (magnus-trace--extract-error-details
                                     err-obj status-up
                                     (and (stringp content) content)))
                           (code (or (car details) status-up "planner_error"))
                           (msg (or (cdr details)
                                    (and (stringp content)
                                         (not (string-empty-p
                                               (string-trim content)))
                                         (string-trim content))
                                    "Antigravity turn failed")))
                      (plist-put current :status 'failed)
                      (plist-put current :error-code code)
                      (plist-put current :error-message msg)
                      (plist-put current :error-kind
                                 (magnus-trace--classify-error
                                  code msg default-kind))))
                   (tool-calls
                    (when (and (stringp content)
                               (not (string-empty-p (string-trim content))))
                      (dolist (vis (magnus-trace--response-texts content))
                        (plist-put current :responses
                                   (cons vis (plist-get current :responses)))))
                    (plist-put current :status 'in-progress))
                   ((and (stringp content)
                         (not (string-empty-p (string-trim content)))
                         (or (null status-up)
                             (member status-up '("DONE" "COMPLETED" "OK"))))
                    (dolist (vis (magnus-trace--response-texts content))
                      (plist-put current :responses
                                 (cons vis (plist-get current :responses))))
                    (plist-put current :status 'ok)
                    (plist-put current :error-kind nil)
                    (plist-put current :error-code nil)
                    (plist-put current :error-message nil)))
                  (plist-put current :end-offset rec-end)))
               ((or "ERROR" "TURN_ERROR" "SYSTEM_ERROR")
                (when current
                  (let* ((details (magnus-trace--extract-error-details
                                   (or (alist-get 'error entry) entry)
                                   type
                                   (or (alist-get 'message entry)
                                       (alist-get 'content entry))))
                         (code (or (car details) type))
                         (msg (or (cdr details) "Antigravity error")))
                    (plist-put current :status 'failed)
                    (plist-put current :error-code code)
                    (plist-put current :error-message msg)
                    (plist-put current :error-kind
                               (magnus-trace--classify-error code msg))
                    (plist-put current :end-offset rec-end))))
               (_
                (when current
                  (plist-put current :end-offset rec-end))))))))
      (push-current nil))
    (nreverse turns)))

;;; Public rewind & health trace contract

(defun magnus-trace--readable-regular-file-p (file)
  "Return expanded FILE when it is a local, non-symlink, readable regular file."
  (when (and (stringp file)
             (not (string-empty-p file))
             (not (file-remote-p file)))
    (let ((expanded (expand-file-name file)))
      (when (and (not (file-symlink-p expanded))
                 (file-regular-p expanded)
                 (file-readable-p expanded))
        expanded))))

(defun magnus-trace--resolve-excerpt-file (instance)
  "Resolve INSTANCE's current or previous session trace file for excerpting."
  (or (and (magnus-instance-p instance)
           (magnus-trace--readable-regular-file-p
            (magnus-trace-resolve-file instance)))
      (when (and (magnus-instance-p instance)
                 (null (magnus-instance-session-id instance))
                 (stringp (magnus-instance-previous-session-id instance))
                 (not (string-empty-p
                       (magnus-instance-previous-session-id instance))))
        (let ((probe (magnus-instance--create
                      :id (magnus-instance-id instance)
                      :name (magnus-instance-name instance)
                      :directory (magnus-instance-directory instance)
                      :provider (magnus-instance-provider instance)
                      :session-id
                      (magnus-instance-previous-session-id instance))))
          (magnus-trace--readable-regular-file-p
           (magnus-trace-resolve-file probe))))))

(defun magnus-trace--scan-turns-1 (instance file &optional include-full-text)
  "Internal implementation of `magnus-trace-scan-turns'.
When INCLUDE-FULL-TEXT is non-nil, include `:assistant-text' on each plist."
  (when-let* ((resolved
               (magnus-trace--readable-regular-file-p
                (or file
                    (and (magnus-instance-p instance)
                         (magnus-trace-resolve-file instance))))))
    (let ((provider (or (and (magnus-instance-p instance)
                             (magnus-instance-provider instance))
                        'claude)))
      (pcase provider
        ('codex (magnus-trace--scan-codex-turns resolved include-full-text))
        ('agy (magnus-trace--scan-agy-turns resolved include-full-text))
        (_ (magnus-trace--scan-claude-turns resolved include-full-text))))))

(defun magnus-trace-scan-turns (instance &optional file)
  "Scan conversation turns for INSTANCE (or explicit trace FILE).
Return a chronological list of 1-based turn plists:
  (:index N
   :turn-id STR-OR-NIL
   :user-text STR
   :assistant-preview STR-OR-NIL
   :timestamp STR-OR-NIL
   :start-offset INT
   :end-offset INT
   :status ok|failed|in-progress
   :error-kind nil|sticky-policy|api-error|aborted
   :error-code STR-OR-NIL
   :error-message STR-OR-NIL)
Return nil when no readable trace file exists."
  (magnus-trace--scan-turns-1 instance file nil))

(defun magnus-trace-last-healthy-turn (turns)
  "Return the last chronological turn plist in TURNS with `:status' `ok', or nil.
TURNS may also be a `magnus-instance', in which case turns are scanned first."
  (let ((list (if (magnus-instance-p turns)
                  (magnus-trace-scan-turns turns)
                turns))
        (best nil))
    (dolist (turn list best)
      (when (eq (plist-get turn :status) 'ok)
        (setq best turn)))))

(defun magnus-trace-sticky-error-p (turns)
  "Return sticky provider error info from TURNS, or nil when healthy.
TURNS is a chronological list of turn plists from `magnus-trace-scan-turns'
\(or a `magnus-instance').

A session is considered wedged by a sticky error when:
1. Any failed turn after the last healthy turn has `:error-kind'
   `sticky-policy', or
2. Two or more consecutive failed turns after the last healthy turn have
   `:error-kind' `api-error'.

When sticky, return:
  (:error-kind KIND
   :error-code CODE
   :error-message MESSAGE
   :failed-turn TURN-PLIST
   :last-healthy-turn TURN-PLIST-OR-NIL)."
  (let* ((list (if (magnus-instance-p turns)
                   (magnus-trace-scan-turns turns)
                 turns))
         (last-healthy (magnus-trace-last-healthy-turn list))
         (healthy-idx (and last-healthy (plist-get last-healthy :index)))
         (tail (if healthy-idx
                   (cl-remove-if
                    (lambda (turn)
                      (<= (or (plist-get turn :index) 0) healthy-idx))
                    list)
                 list))
         (failed-tail
          (cl-remove-if-not
           (lambda (turn) (eq (plist-get turn :status) 'failed))
           tail)))
    (when failed-tail
      (let ((sticky-turn nil)
            (consec-api 0)
            (max-consec-api 0)
            (latest-api-turn nil))
        (dolist (turn tail)
          (let ((status (plist-get turn :status))
                (kind (plist-get turn :error-kind)))
            (cond
             ((and (eq status 'failed) (eq kind 'sticky-policy))
              (setq sticky-turn turn
                    consec-api 0))
             ((and (eq status 'failed) (eq kind 'api-error))
              (setq consec-api (1+ consec-api)
                    latest-api-turn turn)
              (when (> consec-api max-consec-api)
                (setq max-consec-api consec-api)))
             ((eq status 'failed)
              (setq consec-api 0)))))
        (let ((trigger (or sticky-turn
                           (and (>= max-consec-api 2) latest-api-turn))))
          (when trigger
            (list :error-kind (plist-get trigger :error-kind)
                  :error-code (plist-get trigger :error-code)
                  :error-message (plist-get trigger :error-message)
                  :failed-turn trigger
                  :last-healthy-turn last-healthy)))))))

(defun magnus-trace--utf8-bytes (string)
  "Return the exact UTF-8 byte length of STRING."
  (string-bytes (encode-coding-string string 'utf-8-unix)))

(defun magnus-trace--truncate-utf8 (string max-bytes)
  "Truncate STRING on a character boundary so its UTF-8 encoding <= MAX-BYTES."
  (if (<= (magnus-trace--utf8-bytes string) max-bytes)
      string
    (let* ((suffix "\n…[truncated]")
           (suffix-bytes (magnus-trace--utf8-bytes suffix))
           (target (max 0 (- max-bytes suffix-bytes))))
      (if (zerop target)
          ""
        (let ((low 0)
              (high (length string)))
          (while (< low high)
            (let* ((mid (/ (+ low high 1) 2))
                   (candidate (substring string 0 mid)))
              (if (<= (magnus-trace--utf8-bytes candidate) target)
                  (setq low mid)
                (setq high (1- mid)))))
          (concat (string-trim-right (substring string 0 low)) suffix))))))

(defun magnus-trace--format-excerpt-turn (turn)
  "Format one healthy TURN plist into a sanitized Markdown section."
  (let* ((idx (plist-get turn :index))
         (ts (magnus-trace--format-time (plist-get turn :timestamp)))
         (heading (if (and ts (not (string-empty-p ts)))
                      (format "## Turn #%d [%s]\n\n" idx ts)
                    (format "## Turn #%d\n\n" idx)))
         (user-text (string-trim (or (plist-get turn :user-text) "")))
         (assistant-text
          (string-trim (or (plist-get turn :assistant-text)
                           (plist-get turn :assistant-preview)
                           ""))))
    (concat heading
            "### User\n"
            (if (string-empty-p user-text) "(empty prompt)" user-text)
            "\n\n### Assistant\n"
            (if (string-empty-p assistant-text)
                "(no visible text response)"
              assistant-text)
            "\n\n")))

(cl-defun magnus-trace-write-sanitized-excerpt
    (instance target-file &key max-turn-index max-bytes)
  "Write a `#o600' UTF-8 sanitized excerpt for INSTANCE to TARGET-FILE.
Includes only healthy (`:status' `ok') turns whose `:index' is at most
MAX-TURN-INDEX (or all healthy turns when MAX-TURN-INDEX is nil).  Thinking
blocks, raw tool payloads, and failed or later turns are strictly excluded.
Bounds output to MAX-BYTES (default `magnus-trace-excerpt-default-max-bytes'),
keeping the most recent qualifying turns.  Return expanded TARGET-FILE, or nil
when no healthy turn qualifies."
  (unless (and (stringp target-file)
               (not (string-empty-p target-file))
               (not (file-remote-p target-file)))
    (error "Invalid sanitized excerpt target path: %S" target-file))
  (let ((expanded-target (expand-file-name target-file)))
    (when (file-symlink-p expanded-target)
      (error "Refusing to write sanitized trace excerpt through symlink: %s"
             expanded-target))
    (let* ((source-file (magnus-trace--resolve-excerpt-file instance))
           (turns (and source-file
                       (magnus-trace--scan-turns-1 instance source-file t)))
           (healthy
            (cl-remove-if-not
             (lambda (turn)
               (and (eq (plist-get turn :status) 'ok)
                    (or (null max-turn-index)
                        (<= (plist-get turn :index) max-turn-index))))
             turns)))
      (when healthy
        (let* ((last-idx (plist-get (car (last healthy)) :index))
               (budget (max 256 (or max-bytes
                                    magnus-trace-excerpt-default-max-bytes)))
               (header
                (format
                 (concat "# Sanitized Session Excerpt\n\n"
                         "Healthy conversation turns through turn #%d "
                         "(thinking blocks, tool payloads, and failed or "
                         "subsequent turns excluded).\n\n")
                 last-idx))
               (omitted-note
                "_Earlier healthy turns omitted to fit byte budget._\n\n")
               (header-bytes (magnus-trace--utf8-bytes header))
               (note-bytes (magnus-trace--utf8-bytes omitted-note))
               (selected nil)
               (used-bytes header-bytes)
               (omitted nil))
          (dolist (turn (reverse healthy))
            (let* ((section (magnus-trace--format-excerpt-turn turn))
                   (sec-bytes (magnus-trace--utf8-bytes section)))
              (cond
               ((null selected)
                (let ((avail (max 64 (- budget header-bytes))))
                  (push (if (<= sec-bytes avail)
                            section
                          (concat (magnus-trace--truncate-utf8 section avail)
                                  "\n"))
                        selected)
                  (setq used-bytes
                        (+ header-bytes
                           (magnus-trace--utf8-bytes (car selected))))))
               ((and (not omitted)
                     (<= (+ used-bytes sec-bytes note-bytes) budget))
                (push section selected)
                (setq used-bytes (+ used-bytes sec-bytes)))
               (t
                (setq omitted t)))))
          (when (and omitted
                     (> (+ used-bytes note-bytes) budget)
                     (= (length selected) 1))
            (let ((avail (max 64 (- budget header-bytes note-bytes))))
              (setq selected
                    (list (concat (magnus-trace--truncate-utf8
                                   (car selected) avail)
                                  "\n")))))
          (let* ((dir (file-name-directory expanded-target))
                 (content (concat header
                                  (if omitted omitted-note "")
                                  (apply #'concat selected))))
            (unless (file-directory-p dir)
              (make-directory dir t)
              (set-file-modes dir #o700))
            (magnus-environment-atomic-write
             expanded-target content ".magnus-excerpt-" 'utf-8-unix #o600)
            expanded-target))))))

(provide 'magnus-trace)
;;; magnus-trace.el ends here
