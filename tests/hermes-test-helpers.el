;;; hermes-test-helpers.el --- Shared test helpers for hermes-el  -*- lexical-binding: t; -*-

;;; Commentary:
;; Shared setup and helper utilities for the hermes-el test suite.

;;; Code:

(require 'ert)

(require 'button)

(require 'cl-lib)

(require 'ewoc)

(require 'subr-x)

(require 'timer)

(require 'auth-source)

(let ((root (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))))
  (add-to-list 'load-path (expand-file-name "lisp" root)))

(eval-and-compile
  (unless (fboundp 'keymap-set)
    (defun keymap-set (keymap key definition)
      (define-key keymap (kbd key) definition)))
  (unless (fboundp 'keymap-lookup)
    (defun keymap-lookup (keymap key &optional accept-default)
      (lookup-key keymap (kbd key) accept-default)))
  (unless (fboundp 'defvar-keymap)
    (defmacro defvar-keymap (name &rest args)
      (declare (indent 1))
      (let (doc parent bindings)
        (while (keywordp (car args))
          (pcase (pop args)
            (:doc (setq doc (pop args)))
            (:parent (setq parent (pop args)))
            (_ (pop args))))
        (while args
          (let ((key (pop args))
                (definition (pop args)))
            (push `(define-key map (kbd ,key) ,definition) bindings)))
        `(defvar ,name
           (let ((map (make-sparse-keymap)))
             ,@(when parent `((set-keymap-parent map ,parent)))
             ,@(nreverse bindings)
             map)
           ,doc)))))

(require 'keymap-popup)

(require 'hermes)

(require 'hermes-chat)

(require 'hermes-transport)
(require 'hermes-transport-cli)

(require 'hermes-dashboard-transport)

(require 'hermes-mcp)

(defun hermes-test--chat-buffer-name ()
  "Return a fresh chat buffer name for tests."
  (generate-new-buffer-name "*Hermes Chat Test*"))

(defun hermes-test--dashboard-buffer-name ()
  "Return a fresh dashboard buffer name for tests."
  (generate-new-buffer-name "*Hermes Dashboard Test*"))

(defvar hermes-test-notifications nil
  "Native notification argument lists captured by integration fixtures.")

(defun hermes-test--notifications-notify (&rest arguments)
  "Capture native notification ARGUMENTS without contacting a desktop service."
  (push arguments hermes-test-notifications)
  (length hermes-test-notifications))

;; Integration suites keep Hermes policy and callbacks real, but must not
;; contact a desktop service (or depend on ERT's version-specific debugger
;; treatment of notifications.el's `with-demoted-errors').  Notification
;; boundary tests deliberately do not require this integration fixture.
(require 'notifications)
(defalias 'notifications-notify #'hermes-test--notifications-notify)

(defmacro hermes-test-with-chat-buffer (&rest body)
  "Create a fresh Hermes chat buffer and run BODY in it.
Capture desktop delivery in `hermes-test-notifications', retaining the real
notification policy and action callbacks without needing a session D-Bus.
The buffer is captured by object so teardown still kills it after a rename."
  (declare (indent 0) (debug t))
  `(let* ((hermes-dashboard-transport--model-options-cache nil)
          (hermes-dashboard-transport--model-options-requests nil)
          (hermes-dashboard-transport--clients (make-hash-table :test #'equal))
          (hermes-chat-buffer-name (hermes-test--chat-buffer-name))
          (hermes-test-notifications nil)
          (buffer (hermes-chat)))
     (unwind-protect
         (with-current-buffer buffer ,@body)
       (when (buffer-live-p buffer)
         (kill-buffer buffer)))))

(defmacro hermes-test-with-dashboard-buffer (&rest body)
  "Create a fresh Hermes dashboard buffer and run BODY in it."
  (declare (indent 0) (debug t))
  `(let ((hermes-dashboard-buffer-name (hermes-test--dashboard-buffer-name)))
     (unwind-protect
         (with-current-buffer (get-buffer-create hermes-dashboard-buffer-name)
           (hermes-dashboard-mode)
           (hermes-dashboard--render)
           ,@body)
       (when-let* ((buffer (get-buffer hermes-dashboard-buffer-name)))
         (kill-buffer buffer)))))

(defun hermes-test--dashboard-node-data (id)
  "Return dashboard node data for ID in the current dashboard buffer."
  (when-let* ((node (gethash id hermes-dashboard--nodes)))
    (ewoc-data node)))

(defun hermes-test--dashboard-stale-refresh-timers (&optional buffer)
  "Return dashboard stale-refresh timers, optionally for BUFFER."
  (let (timers)
    (dolist (timer timer-list (nreverse timers))
      (when (and (timerp timer)
                 (eq (timer--function timer)
                     #'hermes-dashboard--stale-refresh)
                 (or (null buffer)
                     (equal (timer--args timer) (list buffer))))
        (push timer timers)))))

(defun hermes-test--face-includes-p (value face)
  "Return non-nil if text face VALUE includes FACE."
  (or (eq value face)
      (and (listp value) (memq face value))))

(defun hermes-test--face-at-end-of (needle)
  "Return the face on the final character of NEEDLE in the current buffer."
  (goto-char (point-min))
  (search-forward needle)
  (get-text-property (1- (point)) 'face))

(defun hermes-test--should-have-face (needle face)
  "Assert that NEEDLE has FACE on its final character."
  (should (hermes-test--face-includes-p
           (hermes-test--face-at-end-of needle) face)))

(defun hermes-test--push-button-labeled (label)
  "Activate the text button ending at LABEL in the current buffer."
  (goto-char (point-min))
  (search-forward label)
  (let ((button (button-at (1- (point)))))
    (should button)
    (button-activate button)))

(defun hermes-test--header-line-string ()
  "Return the current chat header line as plain text."
  (substring-no-properties (hermes-chat--header-line)))

(defun hermes-test--mode-line-literal (string)
  "Return STRING as a mode line displays it, or nil if it has %-constructs.
`format-mode-line' renders nothing in batch Emacs, so tests unescape
\"%%\" themselves and treat any other construct as a failure."
  (let ((pos 0) (out ""))
    (catch 'construct
      (while (string-match "%\\(.\\)?" string pos)
        (unless (equal (match-string 1 string) "%") (throw 'construct nil))
        (setq out (concat out (substring string pos (match-beginning 0)) "%")
              pos (match-end 0)))
      (concat out (substring string pos)))))

(defun hermes-test--count-buttons-labeled (label)
  "Return the number of buttons whose text is LABEL in the current buffer."
  (let ((count 0)
        (search (concat "[" label "]")))
    (save-excursion
      (goto-char (point-min))
      (while (search-forward search nil t)
        (when (button-at (1- (point)))
          (setq count (1+ count)))))
    count))

(defun hermes-test--view-diff-content ()
  "Push the first View Diff link and return the diff buffer text."
  (hermes-test--push-button-labeled "View Diff")
  (with-current-buffer "*Hermes Diff*"
    (buffer-substring-no-properties (point-min) (point-max))))

(defun hermes-test--assistant-entry ()
  "Return the chat entry whose role is `assistant' (the agent reply)."
  (cl-find-if (lambda (entry) (eq (plist-get entry :role) 'assistant))
              (hermes-chat--entries)))

(defun hermes-test--last-assistant-entry ()
  "Return the last chat entry whose role is `assistant'."
  (car (last (cl-remove-if-not
              (lambda (entry) (eq (plist-get entry :role) 'assistant))
              (hermes-chat--entries)))))

(defun hermes-test--queued-contents ()
  "Return queued chat message contents in send order."
  (mapcar (lambda (entry) (plist-get entry :content))
          hermes-chat--queued-messages))

(defun hermes-test--dashboard-client ()
  "Return a fake dashboard transport client for chat integration tests."
  (make-hermes-dashboard-transport-client
   :websocket 'fake-websocket
   :pending (make-hash-table :test #'equal)
   :callback #'ignore))

(defun hermes-test--released-create-args (args)
  "Return fixture ARGS with a released create-time cwd readback.
Only complete an omitted cwd when this fixture accepted a deliberate request;
retain explicitly supplied readback, including a differing workspace."
  (let ((resolve (plist-get args :resolve))
        (cwd (plist-get args :cwd)))
    (if (not (and resolve cwd)) args
      (plist-put
       (copy-sequence args) :resolve
       (lambda (result)
         (funcall resolve
                  (if (hermes-chat--dashboard-result-cwd result) result
                    (cons (cons 'info (cons (cons 'cwd cwd)
                                           (hermes-transport--get result 'info)))
                          (assq-delete-all 'info (copy-tree result))))))))))

(defun hermes-test--control-content-preserved-p (&rest candidates)
  "Return non-nil when a busy-control CANDIDATE is still recoverable."
  (or (cl-some (lambda (content) (member content candidates))
               (hermes-test--queued-contents))
      (member (hermes-chat-input-string) candidates)))

(defconst hermes-test-display-history
  '(((role . "user") (content . "Hidden scaffolding") (display_kind . "hidden"))
    ((role . "user") (content . "Raw steer") (display_content . "Visible request"))
    ((role . "assistant") (content . "Raw answer") (display_content . "Visible answer")
     (codex_message_items . "[]") (display_commentary . ["Visible commentary"])
     (reasoning . "Raw reasoning") (display_reasoning . "Visible reasoning"))
    ((role . "assistant") (content . "Suppressed answer") (display_content . "")
     (display_commentary . []) (reasoning . "Suppressed reasoning")
     (display_reasoning . ""))
    ((role . "assistant") (text . "Legacy answer") (reasoning . "Legacy reasoning")))
  "Released history rows carrying display projections, and a legacy row.")

(defun hermes-test-assert-display-history (text &optional reasoning)
  "Assert TEXT shows only projected history; with REASONING, also reasoning."
  (dolist (visible (append '("Visible request" "Visible answer"
                             "Visible commentary" "Legacy answer")
                           (and reasoning '("Visible reasoning" "Legacy reasoning"))))
    (should (string-match-p (regexp-quote visible) text)))
  (dolist (hidden '("Hidden scaffolding" "Raw steer" "Raw answer" "Raw reasoning"
                    "Suppressed"))
    (should-not (string-match-p (regexp-quote hidden) text))))

(defmacro hermes-test-with-dashboard-prompt-session (spec &rest body)
  "Create a chat using fake dashboard SPEC's client, then run BODY."
  (declare (indent 1) (debug t))
  (let ((client (car spec)))
    `(let ((,client (hermes-test--dashboard-client)))
     (cl-letf (((symbol-function 'hermes-transport-send)
                (lambda (&rest _args) (error "CLI fallback should not run")))
               ((symbol-function 'hermes-dashboard-transport-start)
                (lambda (&rest args)
                  (setf (hermes-dashboard-transport-client-callback ,client)
                        (plist-get args :callback))
                  ,client))
               ((symbol-function 'hermes-dashboard-transport-session-create)
                (lambda (_client &rest args)
                  (setq args (hermes-test--released-create-args args))
                  (funcall (plist-get args :resolve)
                           '((session_id . "sid-prompt")
                             (stored_session_id . "sid-stored")))))
               ((symbol-function 'hermes-dashboard-transport-session-control-read)
                (lambda (_client &rest args)
                  (funcall (plist-get args :resolve)
                           '((control . ((goal) (loop) (heartbeat)
                                         (revision . "") (updated_at . 0)))))))
               ((symbol-function 'hermes-dashboard-transport-prompt-submit)
                (lambda (&rest _args) 'prompt-submitted)))
       (let ((hermes-transport-send-function #'hermes-transport-send))
         (hermes-test-with-chat-buffer
          (insert "trigger prompt")
          (hermes-chat-send)
          ,@body))))))

(defun hermes-test--emit-dashboard-prompt (client type payload)
  "Emit dashboard prompt event TYPE with PAYLOAD through CLIENT."
  (hermes-dashboard-transport--handle-frame
   client
   (hermes-dashboard-transport--encode-frame
    `((jsonrpc . "2.0")
      (method . "event")
      (params . ((type . ,type)
                 (session_id . "sid-prompt")
                 (payload . ,payload)))))))

(defun hermes-test--emit-dashboard-event
    (client type payload &optional execution-generation)
  "Emit dashboard event TYPE with PAYLOAD through CLIENT.
EXECUTION-GENERATION, when non-nil, rides the frame's top-level params."
  (hermes-dashboard-transport--handle-frame
   client
   (hermes-dashboard-transport--encode-frame
    `((jsonrpc . "2.0")
      (method . "event")
      (params . ((type . ,type)
                 (session_id . "sid-active")
                 ,@(when execution-generation
                     `((execution_generation . ,execution-generation)))
                 (payload . ,payload)))))))

(defun hermes-test--emit-dashboard-idle (client &optional session-id)
  "Emit authoritative idle state for CLIENT and optional SESSION-ID."
  (hermes-dashboard-transport--dispatch-event
   client
   (list :type 'status
         :event "session.info"
         :status "ready"
         :running nil
         :session-id (or session-id "sid-active"))))

(defun hermes-test--dashboard-events (&rest frames)
  "Return events emitted by handling each event FRAMES alist on a fresh client.
Each entry of FRAMES is a (TYPE . PAYLOAD-ALIST) cons turned into a JSON-RPC
event frame."
  (let (events)
    (let ((client (make-hermes-dashboard-transport-client
                   :callback (lambda (event) (push event events)))))
      (dolist (frame frames)
        (hermes-dashboard-transport--handle-frame
         client (hermes-dashboard-transport--encode-frame
                 `((jsonrpc . "2.0")
                   (method . "event")
                   (params . ((type . ,(car frame))
                              (session_id . "sid")
                              (payload . ,(cdr frame)))))))))
    (nreverse events)))

(defmacro hermes-test-with-cron-buffer (entries &rest body)
  "Create a cron buffer with ENTRIES and run BODY on its first row."
  (declare (indent 1) (debug t))
  `(unwind-protect
       (with-current-buffer (get-buffer-create "*Hermes Cron*")
         (hermes-cron-mode)
         (setq tabulated-list-entries ,entries)
         (tabulated-list-print t)
         (goto-char (point-min))
         (search-forward "nightly" nil t)
         (beginning-of-line)
         ,@body)
     (when (get-buffer "*Hermes Cron*")
       (kill-buffer "*Hermes Cron*"))))

(defun hermes-test--cron-entry (&optional state)
  "Return one rich cron tabulated-list entry with optional STATE."
  (list "j1" (vector "nightly" "0 0 * * *" (or state "scheduled")
                     "work" "telegram" "2026-01-01" "2026-01-02"
                     "do it")))

(defun hermes-test--tabulated-list-format-total-width (format)
  "Return FORMAT's display width including inter-column padding."
  (let ((total (max 0 (1- (length format)))))
    (dotimes (i (length format) total)
      (setq total (+ total (cadr (aref format i)))))))

(defun hermes-test--draft-undo-command (command)
  "Run undo COMMAND with the relevant command-loop bookkeeping."
  (let ((this-command command))
    (funcall command 1)
    (setq last-command this-command))
  (undo-boundary))

(defun hermes-test--wait-until (predicate &optional timeout description)
  "Wait until observational PREDICATE succeeds, for at most TIMEOUT seconds.
TIMEOUT defaults to three seconds.  DESCRIPTION identifies a failed wait.
Yield to real timers and process filters; return the predicate's true value."
  (let ((deadline (+ (float-time) (or timeout 3)))
        value)
    (while (and (not (setq value (funcall predicate)))
                (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (unless value
      (ert-fail (format "Timed out waiting for %s" (or description predicate))))
    value))

(defun hermes-test--event-loop-barrier ()
  "Deliver a timer queued after known zero-delay notifications.
This is not a guarantee that arbitrary future callbacks cannot arrive."
  (let* (delivered
         (timer (run-at-time 0 nil (lambda () (setq delivered t)))))
    (unwind-protect
        (hermes-test--wait-until (lambda () delivered) nil "event-loop barrier")
      (cancel-timer timer))))

(defun hermes-test--http-wait (predicate)
  "Wait for HTTP PREDICATE using the shared bounded event-loop waiter."
  (hermes-test--wait-until predicate nil "HTTP response"))

(defun hermes-test--with-http-server (handler test)
  "Run TEST with a loopback URL whose requests are passed to HANDLER.
HANDLER receives the accepted process and complete request text."
  (let (peers)
    (let ((server
           (make-network-process
            :name "hermes-test-http" :server t :host "127.0.0.1" :service t
            :family 'ipv4 :noquery t :coding 'binary
            :log (lambda (_server peer _message) (push peer peers))
            :filter
            (lambda (peer text)
              (let ((request (concat (process-get peer 'request) text)))
                (process-put peer 'request request)
                (when (and (not (process-get peer 'handled))
                           (string-match "\r\n\r\n" request))
                  (let* ((end (match-end 0))
                         (case-fold-search t)
                         (length (if (string-match
                                      "Content-Length: *\\([0-9]+\\)" request)
                                     (string-to-number (match-string 1 request))
                                   0)))
                    (when (>= (- (length request) end) length)
                      (process-put peer 'handled t)
                      (funcall handler peer request)))))))))
      (unwind-protect
          (funcall test (format "http://127.0.0.1:%d"
                                (process-contact server :service)))
        (mapc #'delete-process peers)
        (delete-process server)))))

(defun hermes-test--http-reply (peer status body &optional headers)
  "Send PEER an HTTP response with STATUS, JSON BODY and optional HEADERS."
  (process-send-string
   peer (format "HTTP/1.1 %d Test\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n%s\r\n%s"
                status (string-bytes body) (or headers "") body)))

(defun hermes-test--transcript-roles (entries)
  "Return role order from the observed transcript ENTRIES."
  (mapcar (lambda (entry) (plist-get entry :role)) entries))

(provide 'hermes-test-helpers)
;;; hermes-test-helpers.el ends here
