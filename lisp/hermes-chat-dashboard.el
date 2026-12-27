;;; hermes-chat-dashboard.el --- Dashboard lifecycle for Hermes chat  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Thanos Apollo

;; Author: Thanos Apollo <public@thanosapollo.org>
;; Maintainer: Yurii Tovarnov <jurystepanovich@gmail.com>
;; Assisted-by: Hermes:MoA
;; Keywords: tools, convenience

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Dashboard transport, session, and event lifecycle helpers for
;; `hermes-chat', plus the session-scoped features that ride the lifecycle:
;; server session titles and `/btw' background tasks.  Events route upward
;; only through `hermes-chat--turn-event-function'; per-buffer teardown runs
;; `hermes-chat-cleanup-functions'.  This module preserves the existing
;; `hermes-chat--*' symbols while isolating dashboard-specific state.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'hermes-transport)
(require 'hermes-transport-cli)
(require 'hermes-dashboard-transport)
(require 'hermes-dashboard-rpc)
(require 'hermes-chat-format)
(require 'hermes-chat-buffer)
(require 'hermes-chat-todos)
(require 'hermes-session-control)
(require 'hermes-chat-images)
(require 'hermes-chat-prompts)
(require 'hermes-connectors)
(require 'hermes-notifications)
(require 'hermes-session-title)


(defvar hermes-chat-dashboard-session-title)
(defvar hermes-chat-use-dashboard-transport)

(defvar hermes-chat--active-tools)
(defvar hermes-chat--pending-assistant-id)
(defvar hermes-chat--process)
(defvar hermes-chat--profile)
(defvar hermes-chat--session-id)
(defvar hermes-chat--status-state)
(defvar hermes-chat-buffer-name-function)
(defvar hermes-chat--launch-project-root)
(defvar hermes-chat--working-directory)
(defvar hermes-chat--resolved-start-mode)
(defvar hermes-chat--transport-generation)
(defvar hermes-chat--lifecycle-generation)

(defvar-local hermes-chat--title nil
  "Human title for this chat session.
Set by `hermes-chat-rename' and reported to the dashboard.  Buffer identity is
derived separately from the owning instance, profile, and project.")

(defvar-local hermes-chat--title-manual-p nil
  "Non-nil when the user set this chat's title via `hermes-chat-rename'.
A manual title is preserved against the automatic session-title refresh.")

(defvar-local hermes-chat--background-counter 0
  "Number of background (`/btw') tasks launched from this chat buffer.")

(defvar-local hermes-chat--background-tasks nil
  "Alist mapping a background task id to its (:number :preview) plist.
Populated when `prompt.background' accepts a task and consumed when the matching
`background.complete' event arrives, so the result entry can show the task's
number and the prompt that launched it.")


;; Connection state owned by `hermes-chat-buffer'; declared here for the
;; byte-compiler.
(defvar hermes-chat--dashboard-active-session-id)
(defvar hermes-chat--dashboard-client)
(defvar hermes-chat--dashboard-token)
(defvar hermes-chat--dashboard-detached-assistant-id)
(defvar hermes-chat--dashboard-running-p)
(defvar hermes-chat--dashboard-execution-generation)
(defvar hermes-chat--dashboard-session-ready-p)
(defvar hermes-chat--dashboard-stream-assistant-id)
(defvar hermes-chat--dashboard-suppress-stream-p)
(defvar hermes-chat--interrupted-assistant-id)
(defvar hermes-chat--interrupted-events)
(defvar hermes-chat--interrupt-request-pending-p)
(defvar hermes-chat--server-queued-assistant-id)
(defvar hermes-chat--server-queued-user-id)
(defvar hermes-chat--server-queued-after-idle-count)
(defvar hermes-chat--server-queued-prior-terminal-p)
(defvar hermes-chat--busy-submit-context)
(defvar hermes-chat--dashboard-idle-count)
(defvar hermes-chat--dashboard-last-start-idle-count)
(defvar hermes-chat--unsettled-submit-context)
(defvar hermes-chat--prepared-submit-assistant-id)
(defvar hermes-chat--create-override-owner)
(defvar hermes-chat--create-overrides-retry-session-id)
(defvar hermes-chat--session-bootstrap)
(defvar hermes-dashboard-transport-request-owner)

(defconst hermes-chat--terminal-clear-fields
  '(hermes-chat--dashboard-client
    hermes-chat--dashboard-token
    hermes-chat--process
    hermes-chat--dashboard-active-session-id
    hermes-chat--dashboard-session-ready-p
    hermes-chat--dashboard-running-p
    hermes-chat--pending-assistant-id
    hermes-chat--dashboard-stream-assistant-id
    hermes-chat--dashboard-interim-assistant-id
    hermes-chat--dashboard-detached-assistant-id
    hermes-chat--dashboard-suppress-stream-p
    hermes-chat--dashboard-last-start-idle-count
    hermes-chat--server-queued-assistant-id
    hermes-chat--server-queued-user-id
    hermes-chat--server-queued-after-idle-count
    hermes-chat--server-queued-prior-terminal-p
    hermes-chat--busy-submit-context
    hermes-chat--unsettled-submit-context
    hermes-chat--prepared-submit-assistant-id
    hermes-chat--queued-submit-id
    hermes-chat--interrupted-assistant-id
    hermes-chat--interrupted-events
    hermes-chat--interrupt-request-pending-p
    hermes-dashboard-transport-request-owner
    hermes-chat--active-tools)
  "Ephemeral fields cleared by a terminal state commit.")

(defun hermes-chat--terminal-fingerprint (value)
  "Return VALUE's deterministic private SHA-256 fingerprint."
  (let ((print-length nil)
        (print-level nil)
        (print-circle t)
        (print-gensym t)
        (print-quoted t)
        (print-continuous-numbering nil)
        (print-number-table nil)
        (print-escape-newlines t)
        (print-escape-control-characters t)
        (print-escape-nonascii t)
        (print-escape-multibyte t)
        (print-charset-text-property t)
        (print-unreadable-function nil)
        (print-integers-as-characters nil)
        (print-symbols-bare nil)
        (float-output-format nil))
    (secure-hash 'sha256 (prin1-to-string value))))

(defun hermes-chat--terminal-field-record (field value)
  "Return exact terminal FIELD record for VALUE."
  (list field value (hermes-chat--terminal-fingerprint value)))

(defun hermes-chat--terminal-field-record-schema-p (record field)
  "Return non-nil when RECORD has the exact schema for FIELD."
  (and (proper-list-p record)
       (= (length record) 3)
       (eq (car record) field)
       (stringp (nth 2 record))
       (string-match-p "\\`[0-9a-fA-F]\\{64\\}\\'" (nth 2 record))))

(defun hermes-chat--terminal-fields-schema-p (records)
  "Return non-nil when RECORDS exactly match the terminal field catalog."
  (and (proper-list-p records)
       (= (length records) (length hermes-chat--terminal-clear-fields))
       (cl-every #'hermes-chat--terminal-field-record-schema-p
                 records hermes-chat--terminal-clear-fields)))

(defvar hermes-chat--turn-event-function #'ignore
  "Function reducing one transport event, set by `hermes-chat'.
Takes (ASSISTANT-ID EVENT); a nil ASSISTANT-ID reduces for the header only.
Routing through a registry keeps this file free of upward references into
the reducer defined in `hermes-chat'.")

(defvar hermes-chat--busy-submit-event-function #'ignore
  "Function holding an event while busy-submit policy is unresolved.")

(defvar hermes-chat--busy-submit-abandon-function #'ignore
  "Function abandoning an unresolved busy submission after session loss.")

(defvar hermes-chat-cleanup-functions nil
  "Abnormal-free hook run when a chat buffer releases its resources.
Modules add their per-buffer teardown here (e.g. `hermes-chat-handoff'
stops its poll) instead of being called by name from this file.")

(defvar hermes-chat--terminal-owner-functions nil
  "Ordered (CAPTURE . TAKE) functions for chat terminal authority.")

(defun hermes-chat--capture-terminal-owners ()
  "Capture each registered terminal owner as plain data in registry order."
  (mapcar (lambda (functions)
            (cons (cdr functions) (funcall (car functions))))
          hermes-chat--terminal-owner-functions))

(defconst hermes-chat--terminal-owner-registry-schema
  '((hermes-chat--capture-terminal-prompts
     . hermes-chat--take-terminal-prompts)
    (hermes-chat--capture-command-terminal-owner
     . hermes-chat--take-command-terminal-owner)
    (hermes-chat--capture-handoff-terminal-owner
     . hermes-chat--take-handoff-terminal-owner))
  "Exact registered terminal owner schemas in capture order.")

(defun hermes-chat--terminal-exact-plist-p (value keys)
  "Return non-nil when VALUE is a plist with exactly ordered KEYS."
  (and (proper-list-p value)
       (= (length value) (* 2 (length keys)))
       (equal (cl-loop for tail on value by #'cddr collect (car tail)) keys)))

(defun hermes-chat--terminal-owner-registry-schema-p (registry)
  "Return non-nil when REGISTRY has the exact known owner functions."
  (and (proper-list-p registry)
       (equal registry hermes-chat--terminal-owner-registry-schema)))

(defun hermes-chat--terminal-prompt-entry-schema-p (entry)
  "Return non-nil when ENTRY has the exact terminal prompt entry schema."
  (hermes-chat--terminal-exact-plist-p
   entry '(:key :prompt :response-token :approval-p
           :approval-members :session-id)))

(defun hermes-chat--terminal-auto-claim-schema-p (claim)
  "Return non-nil when CLAIM has the exact A3a record schema."
  (hermes-chat--terminal-exact-plist-p claim '(:key :claim :prompt)))

(defun hermes-chat--terminal-prompt-snapshot-schema-p (snapshot)
  "Return non-nil when SNAPSHOT has the exact prompt authority schema."
  (and (hermes-chat--terminal-exact-plist-p
        snapshot '(:buffer :generation :prompt-table :auto-table :auto-claims
                   :retained-owners :entries))
       (proper-list-p (plist-get snapshot :retained-owners))
       (proper-list-p (plist-get snapshot :entries))
       (cl-every #'hermes-chat--terminal-prompt-entry-schema-p
                 (plist-get snapshot :entries))
       (let ((claims (plist-get snapshot :auto-claims)))
         (and (not (eq claims hermes-chat--invalid-terminal-auto-claims))
              (proper-list-p claims)
              (cl-every #'hermes-chat--terminal-auto-claim-schema-p claims)))))

(defun hermes-chat--terminal-owner-records-schema-p (owners)
  "Return non-nil when OWNERS contain only exact known ordered schemas."
  (and (proper-list-p owners)
       (= (length owners) 3)
       (equal (mapcar #'car owners)
              (mapcar #'cdr hermes-chat--terminal-owner-registry-schema))
       (hermes-chat--terminal-prompt-snapshot-schema-p (cdr (nth 0 owners)))
       (hermes-chat--terminal-exact-plist-p (cdr (nth 1 owners)) '(:owner))
       (hermes-chat--terminal-exact-plist-p
        (cdr (nth 2 owners)) '(:owner :poll :timer))))

(defun hermes-chat--terminal-exact-occurrences-p (saved current)
  "Return non-nil when SAVED and CURRENT contain the same occurrences."
  (and (proper-list-p saved) (proper-list-p current)
       (= (length saved) (length current))
       (cl-every #'eq saved current)))

(defun hermes-chat--terminal-prompt-entry-current-p (saved current)
  "Return non-nil when CURRENT retains SAVED prompt entry authority."
  (and (equal (plist-get saved :key) (plist-get current :key))
       (eq (plist-get saved :prompt) (plist-get current :prompt))
       (eq (plist-get saved :response-token) (plist-get current :response-token))
       (eq (plist-get saved :approval-p) (plist-get current :approval-p))
       (equal (plist-get saved :session-id) (plist-get current :session-id))
       (hermes-chat--terminal-exact-occurrences-p
        (plist-get saved :approval-members)
        (plist-get current :approval-members))))

(defun hermes-chat--terminal-auto-claim-current-p (saved current)
  "Return non-nil when CURRENT retains SAVED exact auto-claim authority."
  (and (equal (plist-get saved :key) (plist-get current :key))
       (eq (plist-get saved :claim) (plist-get current :claim))
       (eq (plist-get saved :prompt) (plist-get current :prompt))))

(defun hermes-chat--terminal-prompt-snapshot-current-p (saved current)
  "Return non-nil when CURRENT retains all SAVED prompt authority."
  (and (eq (plist-get saved :buffer) (plist-get current :buffer))
       (eql (plist-get saved :generation) (plist-get current :generation))
       (eq (plist-get saved :prompt-table) (plist-get current :prompt-table))
       (eq (plist-get saved :auto-table) (plist-get current :auto-table))
       (hermes-chat--terminal-exact-occurrences-p
        (plist-get saved :retained-owners) (plist-get current :retained-owners))
       (cl-every #'hermes-chat--terminal-prompt-entry-current-p
                 (plist-get saved :entries) (plist-get current :entries))
       (cl-every #'hermes-chat--terminal-auto-claim-current-p
                 (plist-get saved :auto-claims)
                 (plist-get current :auto-claims))))

(defun hermes-chat--terminal-owner-records-current-p (saved current)
  "Return non-nil when CURRENT retains all SAVED registered owner authority."
  (and (hermes-chat--terminal-owner-records-schema-p saved)
       (hermes-chat--terminal-owner-records-schema-p current)
       (hermes-chat--terminal-prompt-snapshot-current-p
        (cdr (nth 0 saved)) (cdr (nth 0 current)))
       (eq (plist-get (cdr (nth 1 saved)) :owner)
           (plist-get (cdr (nth 1 current)) :owner))
       (cl-every #'eq
                 (mapcar (lambda (key) (plist-get (cdr (nth 2 saved)) key))
                         '(:owner :poll :timer))
                 (mapcar (lambda (key) (plist-get (cdr (nth 2 current)) key))
                         '(:owner :poll :timer)))))

(defun hermes-chat--capture-terminal-owner-records ()
  "Return exact current owner records; return nil after a registry change."
  (let ((registry hermes-chat--terminal-owner-functions))
    (when (hermes-chat--terminal-owner-registry-schema-p registry)
      (let ((owners (hermes-chat--capture-terminal-owners)))
        (and (eq registry hermes-chat--terminal-owner-functions)
             (hermes-chat--terminal-owner-registry-schema-p registry)
             owners)))))

(defun hermes-chat--capture-terminal-owner-authority ()
  "Capture inert digest-backed authority for all registered terminal owners."
  (condition-case nil
      (when-let* ((registry hermes-chat--terminal-owner-functions)
                  (owners (hermes-chat--capture-terminal-owner-records)))
        (list :registry registry :owners owners
              :digest (hermes-chat--terminal-fingerprint owners)))
    (error nil)
    (quit nil)))

(defun hermes-chat--terminal-owner-authority-current-p (authority)
  "Return non-nil when AUTHORITY retains every registered terminal owner."
  (condition-case nil
      (and (hermes-chat--terminal-exact-plist-p
            authority '(:registry :owners :digest))
           (eq (plist-get authority :registry)
               hermes-chat--terminal-owner-functions)
           (hermes-chat--terminal-owner-registry-schema-p
            hermes-chat--terminal-owner-functions)
           (hermes-chat--terminal-owner-records-schema-p
            (plist-get authority :owners))
           (string-match-p "\\`[0-9a-f]\\{64\\}\\'"
                           (plist-get authority :digest))
           (equal (plist-get authority :digest)
                  (hermes-chat--terminal-fingerprint
                   (plist-get authority :owners)))
           (let ((buffer (plist-get (cdr (car (plist-get authority :owners)))
                                    :buffer)))
             (and (buffer-live-p buffer)
                  (with-current-buffer buffer
                    (and (derived-mode-p 'hermes-chat-mode)
                         (eq (plist-get authority :registry)
                             hermes-chat--terminal-owner-functions)
                         (when-let* ((current
                                     (hermes-chat--capture-terminal-owner-records)))
                           (and (equal (plist-get authority :digest)
                                       (hermes-chat--terminal-fingerprint current))
                                (hermes-chat--terminal-owner-records-current-p
                                 (plist-get authority :owners) current))))))))
    (error nil)
    (quit nil)))

(defun hermes-chat--take-terminal-owners (snapshot)
  "Take current owners in SNAPSHOT and return ordered dormant effects."
  (mapcan (lambda (entry)
            (funcall (car entry) (cdr entry)))
          snapshot))

(defun hermes-chat-register-cleanup-function (function)
  "Register FUNCTION to release per-buffer chat resources."
  (add-hook 'hermes-chat-cleanup-functions function))

(defun hermes-chat--closed-status-event-p (event)
  "Return non-nil when EVENT reports a closed live transport."
  (and (eq (plist-get event :type) 'status)
       (equal (hermes-chat--status-name (plist-get event :status))
              "closed")))

(defun hermes-chat--reconnecting-status-event-p (event)
  "Return non-nil when EVENT reports the shared transport is reconnecting."
  (and (eq (plist-get event :type) 'status)
       (equal (hermes-chat--status-name (plist-get event :status))
              "reconnecting")))

(defun hermes-chat--reconnected-status-event-p (event)
  "Return non-nil when EVENT reports the shared transport reconnected."
  (and (eq (plist-get event :type) 'status)
       (equal (hermes-chat--status-name (plist-get event :status))
              "reconnected")))

(defun hermes-chat--closed-status-error-event (event)
  "Return an error event corresponding to transport close EVENT."
  (list :type 'error
        :event (or (plist-get event :event) "dashboard.closed")
        :content (or (hermes-chat--transport-entry-content event)
                     "Hermes dashboard WebSocket closed")))

(defun hermes-chat--event-session-id (event)
  "Return EVENT's dashboard session id, or nil."
  (hermes-chat--event-string event '(:session-id :session_id)))

(defun hermes-chat--clear-terminal-prompts (event)
  "Remove pending prompt requests associated with terminal EVENT."
  (hermes-chat--clear-pending-prompts
   (hermes-chat--event-session-id event)))

(defun hermes-chat--dashboard-connection-label ()
  "Return a compact dashboard connection label for the current chat."
  (cond
   ((hermes-chat--dashboard-client-live-p hermes-chat--dashboard-client)
    "connected")
   ((and hermes-chat--dashboard-client (hermes-chat--active-turn-p))
    "connecting")
   (hermes-chat--dashboard-client "disconnected")
   (hermes-chat--process "transport active")
   (t nil)))

(defun hermes-chat--dashboard-snapshot ()
  "Return display-safe dashboard state for the current chat buffer."
  (list :buffer (current-buffer)
        :title (or (and hermes-chat--title
                        (hermes-session-title-chat-display hermes-chat--title))
                   (buffer-name))
        :instance (and (hermes-instance--valid-p hermes-instance)
                       (hermes-instance-name hermes-instance))
        :instance-id (and (hermes-instance--valid-p hermes-instance)
                          (hermes-instance-id hermes-instance))
        :session-id hermes-chat--session-id
        :connection (hermes-chat--dashboard-connection-label)
        :status (or (plist-get hermes-chat--status-state :status) 'ready)
        :activity (plist-get hermes-chat--status-state :activity)
        :active-tools (hermes-chat--active-tool-summaries)
        :pending-prompts (hermes-chat--pending-prompt-count)
        :pending-assistant-p (and hermes-chat--pending-assistant-id t)
        :updated (plist-get hermes-chat--status-state :updated)))

;;; Session-owned observations

(defvar-local hermes-chat--work-generation 0
  "Attachment generation, independent of ordinary chat turns.")

(defun hermes-chat--work-current-p (owner)
  "Return non-nil if OWNER still identifies this exact attached chat."
  (when (buffer-live-p (plist-get owner :buffer))
    (with-current-buffer (plist-get owner :buffer)
      (and (derived-mode-p 'hermes-chat-mode)
           (eq owner hermes-chat--work-owner)
           (eql (plist-get owner :generation) hermes-chat--work-generation)
           (eql (plist-get owner :lifetime) hermes-chat--lifecycle-generation)
           (equal (plist-get owner :instance) hermes-instance)
           (equal (plist-get owner :profile) hermes-chat--profile)
           (eq (plist-get owner :client) hermes-chat--dashboard-client)
           (eql (plist-get owner :connection)
                (hermes-dashboard-transport-client-generation
                 hermes-chat--dashboard-client))
           (equal (plist-get owner :runtime) hermes-chat--dashboard-active-session-id)))))

(defun hermes-chat--work-visible-p (owner &optional departing)
  "Return non-nil if OWNER's chat or list is visible, excluding DEPARTING frame."
  (cl-some
   (lambda (buffer)
     (and (buffer-live-p buffer)
          (cl-some (lambda (window)
                     (let ((frame (window-frame window)))
                       (and (not (eq frame departing))
                            (eq (frame-visible-p frame) t))))
                   (get-buffer-window-list buffer nil t))))
   (list (plist-get owner :buffer)
         (when-let* ((valid (plist-get owner :view-valid-p)))
           (and (funcall valid owner) (plist-get owner :view))))))

(defconst hermes-chat--work-cadence 5
  "Seconds between roster reads while a chat or its work view is visible.")

(defcustom hermes-chat-work-hidden-cadence 30
  "Seconds between roster reads of chats no window displays.
Hidden chats are read only while `hermes-chat-work-indicator' shows their
work in the mode line; visible chats are read every few seconds."
  :type 'natnum
  :group 'hermes)

(defvar hermes-chat-work-indicator)

(defun hermes-chat--work-hidden-polling-p ()
  "Return non-nil when hidden chats' rosters are read on a slow cadence."
  (bound-and-true-p hermes-chat-work-indicator))

(defvar hermes-chat--work-kinds '(:delegates :processes)
  "Roster kinds each chat reads: workers and background processes.")

(defun hermes-chat--work-cancel-timer (owner)
  "Cancel OWNER's poll timer, if any."
  (let ((timer (plist-get owner :timer)))
    (setf (plist-get owner :timer) nil)
    (when (timerp timer) (cancel-timer timer))))

(defun hermes-chat--work-stop ()
  "Release observation resources and return the detached owner.
Report uncertainty for dispatched worker controls whose receipts are lost."
  (let ((owner hermes-chat--work-owner))
    (cl-incf hermes-chat--work-generation)
    (setq hermes-chat--work-owner nil)
    (when owner
      (hermes-chat--work-cancel-timer owner)
      (dolist (entry (plist-get owner :inflight))
        (hermes-dashboard-transport-cancel-owner-requests
         (plist-get owner :client) (cdr entry)))
      (setf (plist-get owner :inflight) nil)
      (when-let* ((settle (plist-get owner :settle)))
        (funcall settle owner)))
    owner))

(defun hermes-chat--work-publish-detached (owner)
  "Schedule OWNER's exact detached view after the caller finishes teardown."
  (when-let* ((render (plist-get owner :render)))
    ;; Never run buffer modification hooks on a resource-release stack.  The
    ;; renderer checks the exact view cross-link, even after buffer reuse.
    (run-at-time 0 nil render owner)))

(defvar hermes-chat-work-changed-hook nil
  "Normal hook run in a chat buffer after its observed work changed.")

(defun hermes-chat--work-changed (owner)
  "Announce a roster change to OWNER's chat header and work view."
  (setf (plist-get owner :published) (float-time))
  (with-current-buffer (plist-get owner :buffer)
    (when-let* ((settle (plist-get owner :settle)))
      (funcall settle owner))
    (run-hooks 'hermes-chat-work-changed-hook)
    (force-mode-line-update)
    (hermes-chat--notify-state-change)))

(defun hermes-chat--work-release (owner kind context)
  "Release OWNER's KIND read CONTEXT and its pending transport request."
  (setf (alist-get kind (plist-get owner :inflight) nil 'remove) nil)
  (hermes-dashboard-transport-cancel-owner-requests (plist-get owner :client) context))

(defun hermes-chat--work-received (owner kind context result)
  "Replace OWNER's KIND snapshot with RESULT of read CONTEXT.
An invalid RESULT is a failed read and leaves the snapshot unchanged.
CONTEXT is (KIND SENT), SENT being when the read was sent."
  (hermes-chat--work-release owner kind context)
  (pcase (condition-case nil
             (list (if (eq kind :delegates)
                       (hermes-transport-work-subagents result)
                     (hermes-transport-work-processes result)))
           (error nil))
    (`(,all)
     (let ((previous (plist-get (plist-get owner kind) :rows))
           ;; Persisted failures are history, never live control targets.
           (rows (seq-remove (lambda (row) (plist-get row :persisted)) all))
           (now (float-time)))
       ;; Unchanged rows keep identity, so pending tails and controls survive.
       (setf (plist-get owner kind)
             (list :sid (plist-get owner :runtime)
                   :rows (mapcar (lambda (row) (or (car (member row previous)) row)) rows)
                   :failures (seq-filter (lambda (row) (plist-get row :persisted)) all)
                   :observed now))
       (when (eq kind :delegates)
         (setf (plist-get owner :events)
               (hermes-chat--work-retire (plist-get owner :events) previous rows
                                         (cadr context) now))))
     (hermes-chat--work-changed owner))))

(defun hermes-chat--work-failed (owner kind context message)
  "Release OWNER's KIND read CONTEXT after rejection MESSAGE.
The snapshot stays as it was.  Stop reading KIND when the backend lacks it."
  (hermes-chat--work-release owner kind context)
  (when (and (stringp message) (> (length message) 0)
             (eql (get-text-property 0 'hermes-rpc-code message) -32601))
    (push kind (plist-get owner :unsupported))))

(defun hermes-chat--work-request (owner kind)
  "Send one bounded KIND roster read for OWNER."
  (let* ((context (list kind (float-time)))
         (current (lambda ()
                    (and (hermes-chat--work-current-p owner)
                         (eq context (alist-get kind (plist-get owner :inflight))))))
         (hermes-dashboard-transport-dispatch-guard current)
         (hermes-dashboard-transport-request-owner context)
         (hermes-dashboard-transport-request-timeout 10)
         (hermes-dashboard-transport-request-lossless-result t))
    (setf (alist-get kind (plist-get owner :inflight)) context)
    (condition-case nil
        (funcall (if (eq kind :delegates)
                     #'hermes-dashboard-transport-subagent-list
                   #'hermes-dashboard-transport-process-list)
                 (plist-get owner :client)
                 :resolve (lambda (result)
                            (when (funcall current)
                              (hermes-chat--work-received owner kind context result)))
                 :reject (lambda (message)
                           (when (funcall current)
                             (hermes-chat--work-failed owner kind context message)))
                 :session-id (plist-get owner :runtime))
      (error (when (funcall current)
               (hermes-chat--work-failed owner kind context nil))))))

(defun hermes-chat--work-poll (owner)
  "Read each supported roster kind of OWNER that has no read in flight.
Callers choose the cadence; visibility does not gate a read."
  (when (and (hermes-chat--work-current-p owner)
             (stringp (plist-get owner :runtime))
             (not (string-empty-p (plist-get owner :runtime)))
             (hermes-dashboard-transport-client-ready-p (plist-get owner :client)))
    (dolist (kind hermes-chat--work-kinds)
      (unless (or (memq kind (plist-get owner :unsupported))
                  (alist-get kind (plist-get owner :inflight)))
        (hermes-chat--work-request owner kind)))))

(defun hermes-chat--work-arm (owner delay &optional hidden)
  "Run OWNER's next roster read after DELAY seconds.
HIDDEN non-nil marks the timer as the slow cadence of a hidden chat;
`initial' marks the one read a chat gets on bind whatever its visibility."
  (setf (plist-get owner :hidden) hidden
        (plist-get owner :timer)
        (run-at-time delay nil #'hermes-chat--work-tick owner)))

(defun hermes-chat--work-expire (owner now)
  "Drop OWNER's expired events and republish if its roster changed by NOW.
Retention is time-based, so the roster can change without any read: compare
it with the roster at the last publication."
  (let ((before (hermes-chat--work-roster owner (or (plist-get owner :published) now))))
    (setf (plist-get owner :events)
          (hermes-chat--work-prune
           (plist-get owner :events)
           (hermes-chat--work-snapshot-rows (plist-get owner :delegates)
                                            (plist-get owner :runtime))
           now))
    (unless (equal before (hermes-chat--work-roster owner now))
      (hermes-chat--work-changed owner))))

(defun hermes-chat--work-tick (owner)
  "Read OWNER's rosters, then rearm while it stays attached.
A visible chat rearms at `hermes-chat--work-cadence'.  A hidden one reads
and rearms at `hermes-chat-work-hidden-cadence' while the mode-line
indicator wants its counts, and otherwise reads only on bind.  Publish
retention expiry even when reads fail or are unsupported.  A superseded
timer that fires while a newer one is pending does nothing."
  (unless (memq (plist-get owner :timer) timer-list)
    (setf (plist-get owner :timer) nil)
    (let ((visible (hermes-chat--work-visible-p owner))
          (polling (hermes-chat--work-hidden-polling-p)))
      (when (and (hermes-chat--work-current-p owner)
                 (or visible polling (eq (plist-get owner :hidden) 'initial)))
        (hermes-chat--work-expire owner (float-time))
        (hermes-chat--work-poll owner)
        (cond (visible (hermes-chat--work-arm owner hermes-chat--work-cadence))
              (polling (hermes-chat--work-arm owner hermes-chat-work-hidden-cadence t))
              (t (setf (plist-get owner :hidden) nil)))))))

(defun hermes-chat--work-visibility (&optional departing)
  "Run each chat's poll timer at the cadence its visibility needs.
A visible chat or work view reads fast; a hidden chat reads slowly while
`hermes-chat-work-indicator' is on, and not at all otherwise.  Ignore
windows on DEPARTING frame.  Visibility never touches snapshots, and window
hooks only arm timers; reads run from the timer."
  (dolist (buffer (buffer-list))
    (when-let* ((owner (buffer-local-value 'hermes-chat--work-owner buffer)))
      (let ((timer (plist-get owner :timer)))
        (cond
         ((not (hermes-chat--work-current-p owner))
          (hermes-chat--work-cancel-timer owner))
         ((hermes-chat--work-visible-p owner departing)
          (when (or (not timer) (plist-get owner :hidden))
            (hermes-chat--work-cancel-timer owner)
            (hermes-chat--work-arm owner 0)))
         ;; Keep the read a hidden chat gets on bind.
         ((and timer (eq (plist-get owner :hidden) 'initial)))
         ((not (hermes-chat--work-hidden-polling-p))
          (hermes-chat--work-cancel-timer owner))
         ((not (and timer (plist-get owner :hidden)))
          (hermes-chat--work-cancel-timer owner)
          (hermes-chat--work-arm owner hermes-chat-work-hidden-cadence t)))))))

(defun hermes-chat--work-window-change (_window)
  "Reconcile visibility before redisplaying _WINDOW."
  (hermes-chat--work-visibility))

(defun hermes-chat--work-bind (client runtime)
  "Attach observations to CLIENT and live session RUNTIME, starting empty."
  (let ((detached (hermes-chat--work-stop)))
    (setq hermes-chat--work-owner
          (list :buffer (current-buffer) :generation hermes-chat--work-generation
                :lifetime hermes-chat--lifecycle-generation
                :instance (copy-tree hermes-instance) :profile hermes-chat--profile
                :client client :connection (hermes-dashboard-transport-client-generation client)
                :runtime runtime :delegates nil :processes nil :events nil :published nil
                :inflight nil :unsupported nil :timer nil :hidden nil
                :controls nil
                :view nil :view-valid-p nil :render nil :refresh nil :settle nil
                :current-p #'hermes-chat--work-current-p))
    (let ((owner hermes-chat--work-owner))
      (setf (plist-get owner :refresh)
            (lambda ()
              ;; Details alone never authorize a read of a hidden chat.
              (when (and (hermes-chat--work-current-p owner)
                         (hermes-chat--work-visible-p owner))
                (with-current-buffer (plist-get owner :buffer)
                  (hermes-chat-work-refresh))))))
    ;; Iconification need not change window state.  Focus notifications cover
    ;; hiding the last frame; redisplay also covers unfocused frame changes.
    (add-function :after after-focus-change-function #'hermes-chat--work-visibility)
    (add-hook 'pre-redisplay-functions #'hermes-chat--work-window-change)
    (add-hook 'delete-frame-functions #'hermes-chat--work-visibility)
    (hermes-chat--work-visibility)
    ;; One read per kind soon, visible or not: hidden chats need counts too.
    (unless (hermes-chat--work-visible-p hermes-chat--work-owner)
      (hermes-chat--work-cancel-timer hermes-chat--work-owner)
      (hermes-chat--work-arm hermes-chat--work-owner 0 'initial))
    (hermes-chat--work-publish-detached detached)))

(defun hermes-chat--work-legacy-p (owner)
  "Return non-nil when OWNER was built by an older, incompatible release.
Such owners keep sources without session snapshots and token-wrapped timers
whose closures call functions with older signatures."
  (not (and (plist-member owner :inflight) (plist-member owner :events))))

(defun hermes-chat--work-retire-legacy ()
  "Release this chat's legacy work owner without calling its old closures.
Cancel its timer and every request it may own; never run its settle or render
functions, which belong to the older release."
  (let ((owner hermes-chat--work-owner)
        (client (plist-get hermes-chat--work-owner :client)))
    (cl-incf hermes-chat--work-generation)
    (setq hermes-chat--work-owner nil)
    (pcase (plist-get owner :timer)
      ((and timer (pred timerp)) (cancel-timer timer))
      (`(,_ . ,(and timer (pred timerp))) (cancel-timer timer)))
    (dolist (token (list (plist-get owner :request) (plist-get owner :adoption) owner))
      (when token
        (hermes-dashboard-transport-cancel-owner-requests client token)))))

(defun hermes-chat--work-activate ()
  "Activate observations for an already attached chat after ordered reload.
Preserve a compatible owner, and replace one left by an older release with
a fresh owner for the same attachment.  Never restart, resume, or change the
chat's input."
  (when (and (derived-mode-p 'hermes-chat-mode)
             hermes-chat--work-owner
             (hermes-chat--work-legacy-p hermes-chat--work-owner))
    (hermes-chat--work-retire-legacy))
  (when (and (derived-mode-p 'hermes-chat-mode)
             (not hermes-chat--work-owner)
             hermes-chat--dashboard-session-ready-p
             (hermes-dashboard-transport-client-p hermes-chat--dashboard-client)
             (hermes-dashboard-transport-client-ready-p hermes-chat--dashboard-client)
             (stringp hermes-chat--dashboard-active-session-id)
             (not (string-empty-p hermes-chat--dashboard-active-session-id)))
    (hermes-chat--work-bind
     hermes-chat--dashboard-client hermes-chat--dashboard-active-session-id)))

(defun hermes-chat--work-process-notice-p (event)
  "Return non-nil when EVENT is a background process notice."
  (and (equal (plist-get event :event) "status.update")
       (equal (plist-get event :status) "process")))

(defun hermes-chat--work-event-p (event)
  "Return non-nil when EVENT reports a worker's lifecycle or activity."
  (and (stringp (plist-get event :subagent-id))
       (string-prefix-p "subagent." (or (plist-get event :event) ""))))

(defun hermes-chat--work-note-event (event)
  "Merge subagent EVENT into this chat's roster.
A background process notice reads the rosters at once."
  (when-let* ((owner hermes-chat--work-owner)
              ((hermes-chat--work-current-p owner)))
    (if (hermes-chat--work-process-notice-p event)
        (hermes-chat--work-poll owner)
      (let* ((events (plist-get owner :events))
             (next (hermes-chat--work-apply-event events event (float-time))))
        (setf (plist-get owner :events) next)
        ;; Every event advances its worker's :seen; only other changes show.
        (unless (hermes-chat--work-same-events-p next events)
          (hermes-chat--work-changed owner))))))

(defun hermes-chat-work-refresh ()
  "Read this chat's workers and processes now.
This also retries kinds the backend earlier reported as unsupported."
  (interactive nil hermes-chat-mode)
  (when-let* ((owner hermes-chat--work-owner)
              ((hermes-chat--work-current-p owner)))
    (setf (plist-get owner :unsupported) nil)
    (hermes-chat--work-poll owner)))

(defun hermes-chat--forget-live-dashboard-session ()
  "Forget the live dashboard session while preserving the durable session key."
  (hermes-chat-todos--disconnect)
  (let ((detached (hermes-chat--work-stop)))
    (setq hermes-chat--dashboard-session-ready-p nil
          hermes-chat--dashboard-running-p nil
          hermes-chat--dashboard-execution-generation nil
          hermes-chat--dashboard-active-session-id nil)
    ;; After detaching, so an open controls view shows it disconnected.
    (hermes-session-control-forget)
    (hermes-chat--cancel-automation-resume)
    (hermes-chat--work-publish-detached detached)))

(defun hermes-chat--stop-dashboard-client ()
  "Drop this buffer's reference to the shared dashboard client.
The buffer's subscriber is removed and its reference released; the shared client
is torn down only when the last buffer detaches.  The buffer-local client,
token, and live-session state are always cleared, even after a partial teardown,
so a new session can be started afterwards."
  (let ((detached (hermes-chat--work-stop)))
    (hermes-chat--adopt-client-start-mode)
    (setq hermes-chat--session-bootstrap nil
          hermes-chat--create-override-owner nil)
    (when-let* ((client hermes-chat--dashboard-client))
      (hermes-dashboard-transport-cancel-owner-requests
       client (current-buffer))
      (when hermes-chat--dashboard-token
        (hermes-dashboard-transport-unsubscribe client hermes-chat--dashboard-token))
      (hermes-dashboard-transport-release client)
      (when (eq hermes-chat--process client)
        (setq hermes-chat--process nil))
      (setq hermes-chat--dashboard-client nil
            hermes-chat--dashboard-token nil))
    (hermes-chat--forget-live-dashboard-session)
    (hermes-chat--work-publish-detached detached)))

(defun hermes-chat--cleanup-buffer ()
  "Release this chat lifetime's resources before mode exit or buffer kill."
  (unless hermes-chat--cleanup-done-p
    (setq hermes-chat--cleanup-done-p t)
    (hermes-chat--invalidate-transport-state)
    (run-hooks 'hermes-chat-cleanup-functions)
    (hermes-chat--stop-dashboard-client)
    (hermes-chat--notify-state-change)))

(defun hermes-chat--next-transport-generation ()
  "Advance and return this buffer's transport callback generation."
  (cl-incf hermes-chat--transport-generation))

(defun hermes-chat--current-transport-generation-p (generation)
  "Return non-nil when GENERATION is the current transport generation."
  (= generation hermes-chat--transport-generation))

(defun hermes-chat--dashboard-terminal-event-p (event)
  "Return non-nil when EVENT should settle a suppressed dashboard stream."
  (or (memq (plist-get event :type) '(done error))
      (hermes-chat--closed-status-event-p event)))

(defun hermes-chat--interrupted-assistant-event-p (assistant-id event)
  "Return non-nil when EVENT must wait for ASSISTANT-ID's interrupt result."
  (and (equal assistant-id hermes-chat--interrupted-assistant-id)
       hermes-chat--interrupt-request-pending-p
       (not (hermes-chat--session-info-event-p event))
       (memq (plist-get event :type)
             '(delta interim done error thinking commentary progress tool diff
                     status unknown))))

(defun hermes-chat--interrupted-trailing-event-p (assistant-id event)
  "Return non-nil when accepted interrupt EVENT for ASSISTANT-ID is trailing."
  (and (equal assistant-id hermes-chat--interrupted-assistant-id)
       (not hermes-chat--interrupt-request-pending-p)
       (not (hermes-chat--session-info-event-p event))
       (not (memq (plist-get event :type) '(done error)))))

(defun hermes-chat--interrupted-terminal-event (assistant-id event)
  "Return status-only interruption EVENT for interrupted ASSISTANT-ID."
  (if (and (equal assistant-id hermes-chat--interrupted-assistant-id)
           (memq (plist-get event :type) '(done error)))
      (let ((result (copy-sequence event)))
        (setq result (plist-put result :type 'error))
        (setq result (plist-put result :status "interrupted"))
        (plist-put result :content nil))
    event))

(defun hermes-chat--hold-interrupted-event (event)
  "Hold EVENT until the pending interrupt request settles."
  (push (copy-sequence event) hermes-chat--interrupted-events))

(defun hermes-chat--server-queued-start-ready-p (idle-count)
  "Return non-nil when IDLE-COUNT or a terminal event permits queue handoff."
  (or hermes-chat--server-queued-prior-terminal-p
      (> idle-count (or hermes-chat--server-queued-after-idle-count 0))))

(defun hermes-chat--dashboard-activate-server-queued-turn (assistant-id)
  "Start rendering the backend-owned queued turn for ASSISTANT-ID."
  (when (and (equal assistant-id hermes-chat--server-queued-assistant-id)
             (numberp hermes-chat--server-queued-after-idle-count)
             (hermes-chat--server-queued-start-ready-p
              hermes-chat--dashboard-last-start-idle-count))
    (hermes-chat--dashboard-note-application-boundary assistant-id)
    (setq hermes-chat--server-queued-assistant-id nil
          hermes-chat--server-queued-user-id nil
          hermes-chat--server-queued-after-idle-count nil
          hermes-chat--server-queued-prior-terminal-p nil
          hermes-chat--dashboard-running-p t
          hermes-chat--pending-assistant-id assistant-id
          hermes-chat--process hermes-chat--dashboard-client
          hermes-chat--dashboard-stream-assistant-id assistant-id
          hermes-chat--dashboard-suppress-stream-p nil)
    (hermes-chat--mark-assistant assistant-id 'streaming)
    (hermes-chat--set-header-state
     :status 'streaming :activity "Hermes is responding"
     :assistant-id assistant-id)))

(defun hermes-chat--dashboard-clear-server-queued-turn (message)
  "Settle the backend-queued placeholder after session loss with MESSAGE."
  (when-let* ((assistant-id hermes-chat--server-queued-assistant-id))
    (hermes-chat--mark-assistant assistant-id 'error message t)
    (hermes-chat--settle-transport-entries assistant-id 'error)
    (when (equal assistant-id hermes-chat--pending-assistant-id)
      (setq hermes-chat--pending-assistant-id nil
            hermes-chat--process nil)
      (hermes-chat--dashboard-finish-assistant assistant-id)))
  (setq hermes-chat--server-queued-assistant-id nil
        hermes-chat--server-queued-user-id nil
        hermes-chat--server-queued-after-idle-count nil
        hermes-chat--server-queued-prior-terminal-p nil))

(defun hermes-chat--dashboard-note-application-boundary (assistant-id)
  "Record the native queued handoff for ASSISTANT-ID's application observer."
  (when-let* ((context hermes-chat--application-context)
              ((hermes-chat--application-current-p context))
              ((equal assistant-id (plist-get context :assistant-id))))
    (setf (plist-get context :application-boundary) t
          (plist-get context :application-terminal) nil)))

(defun hermes-chat--dashboard-handle-message-start (assistant-id)
  "Record a message boundary and activate ASSISTANT-ID when server-queued."
  (setq hermes-chat--dashboard-last-start-idle-count
        hermes-chat--dashboard-idle-count)
  (when-let* ((context hermes-chat--unsettled-submit-context)
              ((equal assistant-id (plist-get context :assistant-id)))
              ((or (plist-get context :prior-terminal-p)
                   (> hermes-chat--dashboard-idle-count
                      (or (plist-get context :idle-count) 0)))))
    (hermes-chat--dashboard-note-application-boundary assistant-id)
    (hermes-chat--reset-submit-assistant assistant-id)
    (setq hermes-chat--prepared-submit-assistant-id assistant-id))
  (hermes-chat--dashboard-activate-server-queued-turn assistant-id)
  (when assistant-id (hermes-chat-todos--begin assistant-id)))

(defun hermes-chat--dashboard-note-session-info (event)
  "Record working-directory and idle state from session-info EVENT."
  (when-let* (((hermes-chat--session-info-event-p event))
              (cwd (plist-get event :cwd)))
    (hermes-chat--record-working-directory cwd))
  (when (and (hermes-chat--session-info-event-p event)
             (plist-member event :running)
             (not (plist-get event :running)))
    (cl-incf hermes-chat--dashboard-idle-count)))

(defun hermes-chat--dashboard-note-unsettled-terminal (assistant-id event)
  "Record terminal EVENT after an early submit boundary for ASSISTANT-ID."
  (when-let* ((context hermes-chat--unsettled-submit-context)
              ((equal assistant-id (plist-get context :assistant-id)))
              ((memq (plist-get event :type) '(done error))))
    ;; Retain the prior terminal even before admission.  A later message.start
    ;; can qualify the native queued handoff without a session.info idle event.
    (setf (plist-get context :prior-terminal-p) t)
    ;; Only the request response may release FIFO ownership; a late queued
    ;; receipt must not revive a turn that finished after its qualified start.
    (when (equal assistant-id hermes-chat--prepared-submit-assistant-id)
      (setf (plist-get context :post-start-terminal-p) t))))

(defun hermes-chat--server-queued-prior-event-p (assistant-id event)
  "Return non-nil when EVENT predates ASSISTANT-ID's server-queued turn."
  (and (equal assistant-id hermes-chat--server-queued-assistant-id)
       (not (hermes-chat--session-info-event-p event))))

(defun hermes-chat--dashboard-note-server-queued-terminal (event)
  "Record terminal EVENT as the boundary before a server-queued turn."
  (when (and hermes-chat--server-queued-assistant-id
             (hermes-chat--dashboard-terminal-event-p event))
    (setq hermes-chat--server-queued-prior-terminal-p t)))

(defun hermes-chat--dashboard-suppressed-content-event-p (event)
  "Return non-nil when suppressed EVENT must not update reply text."
  (and hermes-chat--dashboard-suppress-stream-p
       (memq (plist-get event :type) '(done error))))

(defun hermes-chat--dashboard-suppressed-terminal-status (event)
  "Return assistant status for suppressed dashboard terminal EVENT."
  (if (eq (plist-get event :type) 'error)
      (hermes-chat--error-status event)
    'done))

(defun hermes-chat--dashboard-suppressed-header-event (event)
  "Return a safe header event for suppressed dashboard terminal EVENT."
  (if (eq (plist-get event :type) 'error)
      '(:type error
              :content "Hermes session ended; prompt was not submitted")
    '(:type done)))

(defun hermes-chat--dashboard-control-error-event-p (event)
  "Return non-nil when EVENT is an error from a control RPC."
  (and (eq (plist-get event :type) 'error)
       (and-let* ((method (hermes-chat--event-string event '(:method))))
         (not (member method '("prompt.submit" "session.create"
                               "session.resume"))))))

(defun hermes-chat--dashboard-event-assistant-id (fallback-id event)
  "Return assistant id that should receive dashboard EVENT.
FALLBACK-ID is the assistant id captured by the transport callback."
  (cond
   ((and hermes-chat--server-queued-assistant-id
         (hermes-chat--message-start-status-event-p event)
         (hermes-chat--server-queued-start-ready-p
          hermes-chat--dashboard-idle-count))
    hermes-chat--server-queued-assistant-id)
   (hermes-chat--dashboard-stream-assistant-id)
   (hermes-chat--dashboard-suppress-stream-p
    ;; Task snapshots describe the runtime even when its transcript is withheld.
    (and (or (eq (plist-get event :type) 'todo)
             (hermes-chat--dashboard-terminal-event-p event))
         fallback-id))
   (t fallback-id)))

(defun hermes-chat--dashboard-finish-assistant (assistant-id)
  "Clear dashboard stream bookkeeping for ASSISTANT-ID when applicable."
  (when (equal hermes-chat--dashboard-stream-assistant-id assistant-id)
    (setq hermes-chat--dashboard-stream-assistant-id nil))
  (when (and hermes-chat--dashboard-suppress-stream-p
             (equal hermes-chat--pending-assistant-id assistant-id))
    (setq hermes-chat--dashboard-suppress-stream-p nil))
  (when (equal hermes-chat--dashboard-detached-assistant-id assistant-id)
    (setq hermes-chat--dashboard-detached-assistant-id nil)))

(defun hermes-chat--handle-suppressed-dashboard-terminal-event
    (assistant-id event)
  "Settle suppressed dashboard terminal EVENT for ASSISTANT-ID.
The event belongs to a resumed in-flight turn without a local assistant entry,
so its final content must not reach the unsubmitted retry placeholder.  The
turn lifecycle itself runs through the reducer's `suppressed-terminal' case so
settlement order lives in one place."
  (funcall hermes-chat--turn-event-function
   assistant-id
   (list :type 'suppressed-terminal
         :settle-status (hermes-chat--dashboard-suppressed-terminal-status event)
         :header (hermes-chat--dashboard-suppressed-header-event event)
         :original event)))

(defun hermes-chat--stale-assistant-event-p (assistant-id event)
  "Return non-nil when EVENT belongs to an inactive ASSISTANT-ID."
  (and (not (hermes-chat--session-info-event-p event))
       (or (and hermes-chat--pending-assistant-id
                (not (equal hermes-chat--pending-assistant-id assistant-id)))
           (when-let* ((node (and hermes-chat--nodes
                                  (gethash assistant-id hermes-chat--nodes)))
                       (entry (ignore-errors (ewoc-data node))))
             (and (not (equal assistant-id
                              hermes-chat--interrupted-assistant-id))
                  (hermes-chat--finished-status-p
                   (plist-get entry :status)))))))

(defun hermes-chat--handle-closed-status (assistant-id event)
  "Handle a transport closed status EVENT for ASSISTANT-ID."
  (let ((context (and hermes-chat--unsettled-submit-context
                      (equal assistant-id
                             (plist-get hermes-chat--unsettled-submit-context
                                        :assistant-id))
                      hermes-chat--unsettled-submit-context)))
    (funcall hermes-chat--busy-submit-abandon-function)
    (hermes-chat--dashboard-clear-server-queued-turn
     "Hermes connection closed before queued turn started")
    (hermes-chat--forget-live-dashboard-session)
    (hermes-chat--clear-terminal-prompts event)
    (if (equal hermes-chat--pending-assistant-id assistant-id)
        (progn
          (hermes-chat--handle-transport-event
           assistant-id (hermes-chat--closed-status-error-event event))
          (setq hermes-chat--dashboard-detached-assistant-id assistant-id
                hermes-chat--dashboard-stream-assistant-id nil
                hermes-chat--dashboard-suppress-stream-p nil))
      (funcall hermes-chat--turn-event-function assistant-id event))
    (when context
      (hermes-chat--clear-submit-context context))
    (hermes-chat--insert-offline-notice "Offline — input kept")))

(defun hermes-chat--handle-reconnecting-status (event)
  "Handle a manual dashboard socket reconnect status EVENT."
  (funcall hermes-chat--busy-submit-abandon-function)
  (hermes-chat--dashboard-clear-server-queued-turn
   "Hermes connection changed before queued turn started")
  (hermes-chat--forget-live-dashboard-session)
  (hermes-chat--clear-terminal-prompts event)
  (hermes-chat--insert-local-status
   (or (hermes-chat--transport-entry-content event)
       "Hermes dashboard socket reconnecting")
   'reconnecting)
  (hermes-chat--set-header-state
   :status 'reconnecting :activity "Reconnecting dashboard socket"))

(defun hermes-chat--dashboard-settle-terminal (assistant-id interrupted-p)
  "Settle dashboard bookkeeping for ASSISTANT-ID's terminal event.
When INTERRUPTED-P is non-nil, also clear the interrupt request state."
  (when interrupted-p
    (setq hermes-chat--interrupted-assistant-id nil
          hermes-chat--interrupted-events nil
          hermes-chat--interrupt-request-pending-p nil))
  (unless (and hermes-chat--pending-assistant-id
               (not (equal hermes-chat--pending-assistant-id assistant-id)))
    (hermes-chat--dashboard-schedule-idle-reconciliation
     #'hermes-chat--drain-queued-message)))

(defun hermes-chat--interrupted-error-event-p (event)
  "Return whether error EVENT represents an intentional interruption."
  (member (hermes-chat--status-name (hermes-chat--error-status event))
          '("interrupted" "cancelled" "canceled")))

(defun hermes-chat--notify-terminal-event (assistant-id event)
  "Notify for terminal EVENT belonging to ASSISTANT-ID."
  (pcase (plist-get event :type)
    ('done
     (let* ((preview (hermes-notifications-preview
                      (hermes-chat--entry-content-by-id assistant-id)))
            (message (if (string-empty-p preview) "Reply completed" preview)))
       (hermes-notifications-notify
        'chat-reply (format "%s: %s" (buffer-name) message) message
        :buffer (current-buffer) :category "hermes.chat" :urgency 'normal)))
    ('error
     (unless (hermes-chat--interrupted-error-event-p event)
       (hermes-notifications-notify
        'chat-error "Hermes chat error"
        (let ((preview (hermes-notifications-preview
                        (plist-get event :content))))
          (if (string-empty-p preview) "The Hermes turn failed" preview))
        :buffer (current-buffer) :category "hermes.chat.error"
        :urgency 'critical)))))

(defun hermes-chat--notify-prompt-request (prompt)
  "Notify that PROMPT needs input without exposing its contents."
  (hermes-notifications-notify
   'prompt "Hermes input required"
   (format "%s requested in %s"
           (hermes-chat--prompt-display-name prompt) (buffer-name))
   :buffer (current-buffer) :category "hermes.chat.prompt"
   :urgency 'critical))

(defun hermes-chat--render-dashboard-turn-event (assistant-id event)
  "Render ordinary dashboard EVENT for ASSISTANT-ID and settle its lifecycle."
  (hermes-chat--dashboard-note-unsettled-terminal assistant-id event)
  (when (memq (plist-get event :type) '(done error))
    (hermes-chat--application-notify hermes-chat--application-context 'terminal event))
  (let ((interrupted-p
         (equal assistant-id hermes-chat--interrupted-assistant-id)))
    (setq event (hermes-chat--interrupted-terminal-event assistant-id event))
    (when (hermes-chat--prompt-request-event-p event)
      (setq event (hermes-chat--record-prompt-request event assistant-id))
      (hermes-chat--notify-prompt-request event)
      (hermes-chat--schedule-auto-prompt event))
    (funcall hermes-chat--turn-event-function assistant-id event)
    (when (hermes-chat--prompt-expire-event-p event)
      (hermes-chat--expire-pending-prompt event)
      (hermes-chat--show-pending-prompt-state))
    (unless (memq (plist-get event :type) '(done error))
      (hermes-chat--retain-pending-prompt-header))
    (when (memq (plist-get event :type) '(done error))
      (hermes-chat--notify-terminal-event assistant-id event))
    (when (memq (plist-get event :type) '(done error))
      (hermes-chat--dashboard-settle-terminal assistant-id interrupted-p))
    (when (eq (plist-get event :type) 'done)
      (hermes-chat--maybe-refresh-session-title))
    (unless (memq (plist-get event :type)
                  '(delta interim done error thinking status progress tool
                          commentary diff unknown todo))
      (message "Unknown Hermes transport event: %S" event))))

(defun hermes-chat--handle-transport-event (assistant-id event)
  "Apply transport EVENT to ASSISTANT-ID in the current chat buffer."
  (hermes-chat--dashboard-note-execution-generation
   (plist-get event :execution-generation))
  (hermes-chat--dashboard-note-session-info event)
  (hermes-chat--dashboard-note-server-queued-terminal event)
  (cond
   ((eq (plist-get event :type) 'session-control)
    (hermes-session-control-accept event))
   ;; A background (`/btw') result is owned by its own session and arrives out
   ;; of band, so handle it before the stale-turn guard would drop it and apart
   ;; from the active turn's assistant entry.
   ((eq (plist-get event :type) 'background)
    (unless (seq-some
             (lambda (entry)
               (let ((metadata (plist-get entry :metadata)))
                 (and (eq (plist-get entry :role) 'background)
                      (plist-get event :task-id)
                      (equal (plist-get event :task-id) (plist-get metadata :task-id))
                      (eql hermes-chat--lifecycle-generation
                           (plist-get metadata :lifetime)))))
             (hermes-chat--entries))
      (hermes-chat--handle-background-complete event)))
   ;; A reconnect signal is a transport-wide broadcast, not a turn event, so
   ;; handle it before the stale-turn guard would drop it.
   ((hermes-chat--reconnecting-status-event-p event)
    (hermes-chat--reasoning-row hermes-chat--pending-assistant-id nil t)
    (hermes-chat--handle-reconnecting-status event))
   ((hermes-chat--reconnected-status-event-p event)
    (hermes-chat--dashboard-handle-reconnected event))
   ((hermes-chat--message-start-status-event-p event)
    (hermes-chat--dashboard-handle-message-start assistant-id))
   ((hermes-chat--closed-status-event-p event)
    (hermes-chat--handle-closed-status assistant-id event))
   ((and (eq (plist-get event :type) 'todo)
         (not (equal (plist-get event :session-id)
                     hermes-chat--dashboard-active-session-id))) nil)
   ((hermes-chat--stale-assistant-event-p assistant-id event) nil)
   ((hermes-chat--server-queued-prior-event-p assistant-id event) nil)
   ((hermes-chat--interrupted-assistant-event-p assistant-id event)
    (hermes-chat--hold-interrupted-event event))
   ((hermes-chat--interrupted-trailing-event-p assistant-id event) nil)
   (t (hermes-chat--render-dashboard-turn-event assistant-id event))))

(defun hermes-chat--dashboard-default-transport-p ()
  "Return non-nil when chat should use the dashboard transport."
  (and hermes-chat-use-dashboard-transport
       (eq hermes-transport-send-function #'hermes-transport-send)))

(defun hermes-chat--dashboard-client-live-p (client)
  "Return non-nil when CLIENT has an open dashboard WebSocket."
  (and (hermes-dashboard-transport-client-p client)
       (hermes-dashboard-transport-client-websocket client)))

(defun hermes-chat--instance-start-mode (instance)
  "Return INSTANCE's resolved dashboard start mode.
Use the global user option so another chat's legacy local pin cannot leak."
  (let ((hermes-dashboard-transport-url (hermes-instance-url instance))
        (hermes-dashboard-transport-start-mode
         (default-value 'hermes-dashboard-transport-start-mode)))
    (plist-get (hermes-dashboard-transport--resolve-target) :mode)))

(defun hermes-chat--legacy-pinned-start-mode ()
  "Return this legacy buffer's concrete pinned start mode, or nil."
  (when (and (local-variable-p 'hermes-dashboard-transport-start-mode)
             (memq hermes-dashboard-transport-start-mode '(spawn remote)))
    hermes-dashboard-transport-start-mode))

(defun hermes-chat--adopt-client-start-mode ()
  "Return a concrete mode after adopting this buffer's owned client when needed."
  (or (and (memq hermes-chat--resolved-start-mode '(spawn remote))
           hermes-chat--resolved-start-mode)
      (when-let* ((mode (hermes-dashboard-transport--client-start-mode
                         hermes-chat--dashboard-client)))
        (setq hermes-chat--resolved-start-mode mode))))

(defun hermes-chat--ensure-resolved-start-mode (&optional instance)
  "Return this chat's concrete mode, using INSTANCE for final resolution."
  (or (hermes-chat--adopt-client-start-mode)
      (when-let* ((mode (hermes-chat--legacy-pinned-start-mode)))
        (setq hermes-chat--resolved-start-mode mode))
      (let ((instance (or instance (hermes-instance-resolve))))
        (setq hermes-instance instance
              hermes-chat--resolved-start-mode
              (hermes-chat--instance-start-mode instance)))))

(defun hermes-chat--dashboard-cols ()
  "Return the current chat width for dashboard session requests."
  (max 20 (window-total-width)))

(defun hermes-chat--dashboard-result-string (result keys)
  "Return RESULT's first scalar string value among KEYS."
  (hermes-transport--scalar-string
   (hermes-transport--get-any result keys)))

(defun hermes-chat--dashboard-result-cwd (result)
  "Return the gateway working directory carried by RPC RESULT, or nil."
  (hermes-transport--non-empty-string
   (hermes-transport--scalar-string
    (or (hermes-transport--get result 'cwd)
        (and-let* ((info (hermes-transport--get result 'info)))
          (hermes-transport--get info 'cwd))))))

(defun hermes-chat--record-working-directory (directory)
  "Record gateway-native DIRECTORY without changing Emacs's local directory.
The first recorded directory names a chat without a launch project; later
directories update only the header, never the buffer name."
  (when directory
    (let ((first (null hermes-chat--initial-working-directory)))
      (when first
        (setq hermes-chat--initial-working-directory directory))
      (hermes-chat--note-working-directory directory)
      (unless (equal directory hermes-chat--working-directory)
        (setq hermes-chat--working-directory directory)
        (force-mode-line-update))
      (when first
        (hermes-chat--refresh-buffer-name)))))

(defun hermes-chat--dashboard-active-id-from-result (_client result)
  "Return the live dashboard session id from RPC RESULT.
The shared CLIENT is transport-only; session identity is read from the
result alone so one buffer's session never leaks onto another."
  (hermes-chat--dashboard-result-string result '(session_id id)))

(defun hermes-chat--dashboard-stored-id-from-result (_client result active-id)
  "Return durable session key from RPC RESULT, falling back to ACTIVE-ID.
The shared CLIENT contributes no session identity on a shared socket."
  (or (hermes-chat--dashboard-result-string
       result '(stored_session_id resumed session_key))
      active-id))

(defun hermes-chat--dashboard-note-execution-generation (value)
  "Record execution generation VALUE for the current dashboard session.
VALUE must be an integer; an older generation never replaces a newer one, so
a replay of prior frames cannot move the fence backwards."
  (when (and (integerp value)
             (or (null hermes-chat--dashboard-execution-generation)
                 (> value hermes-chat--dashboard-execution-generation)))
    (setq hermes-chat--dashboard-execution-generation value)))

(defun hermes-chat--dashboard-record-session (client result)
  "Record live and durable session identifiers from RPC RESULT in this buffer.
CLIENT is the shared transport client; it is used only to bind the
subscriber token for event routing.  No session state is written onto the
shared client."
  (when-let* ((active-id
               (hermes-chat--dashboard-active-id-from-result client result)))
    (let ((stored-id
           (hermes-chat--dashboard-stored-id-from-result client result active-id)))
      (unless (equal active-id hermes-chat--dashboard-active-session-id)
        (setq hermes-chat--dashboard-execution-generation nil))
      (hermes-chat--dashboard-note-execution-generation
       (hermes-transport--get result 'execution_generation))
      (setq hermes-chat--dashboard-active-session-id active-id
            hermes-chat--session-id stored-id
            hermes-chat--dashboard-session-ready-p t)
      (hermes-chat-todos--attach
       active-id (hermes-transport--get result 'todo_state)
       (eq (hermes-transport--get result 'running) t))
      (when (hermes-transport--field-present-p result 'running)
        (setq hermes-chat--dashboard-running-p
              (eq (hermes-transport--get result 'running) t)))
      (when-let* ((cwd (hermes-chat--dashboard-result-cwd result)))
        (hermes-chat--record-working-directory cwd)
        (when (equal cwd hermes-chat--dashboard-create-cwd)
          (setq hermes-chat--dashboard-create-cwd nil)))
      (when (hermes-dashboard-transport-client-p client)
        ;; Same attachment keeps its roster; a new session starts empty.
        (unless (hermes-chat--work-current-p hermes-chat--work-owner)
          (hermes-chat--work-bind client active-id))
        (hermes-chat--ensure-idle-listener client (current-buffer))
        (hermes-dashboard-transport-subscribe-session
         client hermes-chat--dashboard-token active-id))
      (hermes-chat--dashboard-refresh-goal))))

(defun hermes-chat--dashboard-pending-clarify-event (result)
  "Return normalized pending clarification event from session RESULT."
  (when-let* ((payload (hermes-transport--get result 'pending_clarify))
              (session-id hermes-chat--dashboard-active-session-id))
    (hermes-dashboard-transport--prompt-request-event
     "clarify.request" `((session_id . ,session-id)) payload)))

(defun hermes-chat--dashboard-restore-pending-clarify (result)
  "Restore RESULT's pending connection and clarification requests."
  (hermes-connectors--restore result)
  (when-let* ((event (hermes-chat--dashboard-pending-clarify-event result))
              (key (hermes-chat--prompt-event-key event)))
    (let* ((existing (gethash key hermes-chat--pending-prompts))
           (assistant-id
            (or (plist-get existing :assistant-id)
                hermes-chat--pending-assistant-id
                (format "clarify-%s" key))))
      (hermes-chat--render-dashboard-turn-event assistant-id event))))

(defun hermes-chat--dashboard-result-live-turn-p (result)
  "Return non-nil when RESULT reports the resumed session is still busy.
An in-flight snapshot of a turn that already failed is not a live turn."
  (or (hermes-transport--get result 'running)
      (when-let* ((inflight (hermes-transport--get result 'inflight)))
        (not (hermes-transport-retained-turn-failure inflight)))))

(defun hermes-chat--dashboard-context-current-p
    (client generation &optional session-id)
  "Return non-nil when CLIENT, GENERATION, and SESSION-ID still own this chat."
  (and (hermes-chat--current-lifetime-p generation)
       (eq client hermes-chat--dashboard-client)
       (or (null session-id)
           (equal session-id hermes-chat--dashboard-active-session-id))))

(defun hermes-chat--dashboard-bootstrap-connection-p (owner)
  "Return non-nil when OWNER's client still has the connection OWNER began on."
  (= (plist-get owner :queue-connection)
     (hermes-dashboard-transport-client-generation (plist-get owner :client))))

(defun hermes-chat--dashboard-bootstrap-current-p (owner)
  "Return non-nil when OWNER still owns this buffer's fresh session setup."
  (and (eq owner hermes-chat--session-bootstrap)
       (pcase (plist-get owner :kind)
         ('queued
          (and (eq (plist-get owner :queue-context)
                   hermes-chat--unsettled-submit-context)
               (hermes-chat--dashboard-bootstrap-connection-p owner)))
         ;; A resume receipt is meaningful only on the socket that sent it.
         ('resume (hermes-chat--dashboard-bootstrap-connection-p owner))
         (_ t))
       (hermes-chat--dashboard-context-current-p (plist-get owner :client)
                                                  (plist-get owner :generation)
                                                  (plist-get owner :session-id))))

(defun hermes-chat--dashboard-reject-active-bootstrap (reject)
  "Reject REJECT when a current fresh-session setup already owns this buffer."
  (when hermes-chat--session-bootstrap
    (if (hermes-chat--dashboard-bootstrap-current-p hermes-chat--session-bootstrap)
        (progn
          (funcall (or reject #'hermes-chat--command-error)
                   "Session setup is in progress")
          t)
      (setq hermes-chat--session-bootstrap nil))))

(defun hermes-chat--dashboard-begin-bootstrap (client kind reject)
  "Reserve CLIENT's fresh-session setup for KIND with failure callback REJECT."
  (setq hermes-chat--session-bootstrap
        (list :client client :generation hermes-chat--lifecycle-generation :kind kind
              ;; Native readiness can outlive the FIFO or a socket replacement.
              :queue-context hermes-chat--unsettled-submit-context
              :queue-connection (hermes-dashboard-transport-client-generation client)
              :reject (or reject #'hermes-chat--command-error)
              :phase 'preflight :session-id nil)))

(defun hermes-chat--dashboard-abort-bootstrap (owner message)
  "Abort exact bootstrap OWNER and report MESSAGE once."
  (when (hermes-chat--dashboard-bootstrap-current-p owner)
    (setq hermes-chat--session-bootstrap nil)
    (funcall (plist-get owner :reject) message)))

(defun hermes-chat--dashboard-finish-bootstrap (owner continuation)
  "Finish exact bootstrap OWNER, then call CONTINUATION once."
  (when (hermes-chat--dashboard-bootstrap-current-p owner)
    (setq hermes-chat--session-bootstrap nil)
    (condition-case err
        (funcall continuation)
      ((error quit) (funcall (plist-get owner :reject) (error-message-string err))))))

(defun hermes-chat--dashboard-resume-bootstrap (owner buffer resolver)
  "Resume BUFFER's stored session for OWNER through RESOLVER.
OWNER keeps the reservation until the receipt, so no other resume starts
meanwhile and only this resume's receipt reaches RESOLVER."
  (setf (plist-get owner :phase) 'resume)
  (condition-case err
      (hermes-dashboard-transport-session-resume
       (plist-get owner :client) hermes-chat--session-id
       :cols (hermes-chat--dashboard-cols)
       :profile hermes-chat--profile
       :resolve resolver
       :reject (lambda (message)
                 (hermes-chat--in-buffer buffer
                   (hermes-chat--dashboard-abort-bootstrap owner message))))
    ((error quit)
     (hermes-chat--dashboard-abort-bootstrap owner (error-message-string err)))))

(defun hermes-chat--dashboard-start-bootstrap (owner buffer resolver)
  "Create OWNER's session in BUFFER through RESOLVER.
Omit an unselected remote cwd: only the backend knows the selected
profile's workspace.  Keep the reservation through create and overrides."
  (hermes-chat--in-buffer buffer
    (when (hermes-chat--dashboard-bootstrap-current-p owner)
      (setq hermes-chat--dashboard-create-cwd
            (and hermes-chat--cwd-explicit-p
                 (hermes-chat--current-working-directory)))
      (setf (plist-get owner :phase) 'create)
      (condition-case err
          (let* ((previous-guard hermes-dashboard-transport-dispatch-guard)
                 (hermes-dashboard-transport-dispatch-guard
                  (lambda ()
                    (and (buffer-live-p buffer)
                         (with-current-buffer buffer
                           (and (hermes-chat--dashboard-bootstrap-current-p owner)
                                (= (plist-get owner :queue-connection)
                                   (hermes-dashboard-transport-client-generation
                                    (plist-get owner :client)))))
                         (or (null previous-guard) (funcall previous-guard))))))
            (apply #'hermes-dashboard-transport-session-create
                   (plist-get owner :client)
                   (append (hermes-chat--dashboard-create-params)
                           (list :resolve resolver :reject
                                 (lambda (message)
                                   (hermes-chat--in-buffer buffer
                                     (hermes-chat--dashboard-abort-bootstrap
                                      owner message)))))))
        ((error quit)
         (hermes-chat--dashboard-abort-bootstrap
          owner (error-message-string err)))))))

(defun hermes-chat--dashboard-refresh-goal ()
  "Read the attached session's structured automation snapshot."
  (hermes-session-control--read))

(defun hermes-chat--dashboard-idle-context (on-idle)
  "Return an idle-reconciliation context calling ON-IDLE when settled."
  (list :buffer (current-buffer)
        :client hermes-chat--dashboard-client
        :active-id hermes-chat--dashboard-active-session-id
        :stored-id (or hermes-chat--session-id
                       hermes-chat--dashboard-active-session-id)
        :generation hermes-chat--transport-generation
        :assistant-id hermes-chat--pending-assistant-id
        :delay 0.1
        :terminal-p nil
        :on-idle on-idle))

(defun hermes-chat--dashboard-idle-context-valid-p (context)
  "Return non-nil when idle reconciliation CONTEXT still owns this chat."
  (and (not (plist-get context :terminal-p))
       (equal (plist-get context :assistant-id) hermes-chat--pending-assistant-id)
       (eq (plist-get context :client) hermes-chat--dashboard-client)
       (equal (plist-get context :active-id)
              hermes-chat--dashboard-active-session-id)
       (hermes-chat--current-transport-generation-p
        (plist-get context :generation))))

(defun hermes-chat--dashboard-next-idle-context (context)
  "Return CONTEXT with its polling delay increased up to one second."
  (plist-put (copy-sequence context) :delay
             (min 1.0 (* 2 (plist-get context :delay)))))

(defun hermes-chat--dashboard-reconcile-idle-later (context)
  "Schedule the next idle reconciliation described by CONTEXT."
  (run-at-time (plist-get context :delay) nil
               #'hermes-chat--dashboard-reconcile-idle context))

(defun hermes-chat--dashboard-finish-idle-context (context)
  "Finish CONTEXT exactly once before running its idle effect."
  (setf (plist-get context :terminal-p) t)
  (setq hermes-chat--dashboard-running-p nil)
  (funcall (plist-get context :on-idle)))

(defun hermes-chat--dashboard-handle-idle-result (context result)
  "Handle session resume RESULT for idle reconciliation CONTEXT."
  (when (hermes-chat--dashboard-idle-context-valid-p context)
    (if (hermes-chat--dashboard-result-live-turn-p result)
        (hermes-chat--dashboard-reconcile-idle-later
         (hermes-chat--dashboard-next-idle-context context))
      (hermes-chat--dashboard-finish-idle-context context))))

(defun hermes-chat--dashboard-idle-reject (context message)
  "Handle idle reconciliation rejection MESSAGE for CONTEXT."
  (when (hermes-chat--dashboard-idle-context-valid-p context)
    (if (and (stringp message)
             (string-match-p "session not found" (downcase message)))
        (hermes-chat--dashboard-finish-idle-context context)
      (hermes-chat--dashboard-reconcile-idle-later
       (hermes-chat--dashboard-next-idle-context context)))))

(defun hermes-chat--dashboard-reconcile-idle (context)
  "Poll the session described by CONTEXT until the backend reports idle."
  (hermes-chat--in-buffer (plist-get context :buffer)
    (when (hermes-chat--dashboard-idle-context-valid-p context)
      ;; A session.info notification may prove idle before this timer fires.
      ;; It changes backend state, not ownership of the unsettled interrupt.
      (if (not hermes-chat--dashboard-running-p)
          (hermes-chat--dashboard-finish-idle-context context)
        (condition-case nil
            (hermes-dashboard-transport-session-resume
             (plist-get context :client) (plist-get context :stored-id)
             :cols (hermes-chat--dashboard-cols)
             :profile hermes-chat--profile
             :resolve (lambda (result)
                        (hermes-chat--in-buffer (plist-get context :buffer)
                          (hermes-chat--dashboard-handle-idle-result
                           context result)))
             :reject (lambda (message)
                       (hermes-chat--in-buffer (plist-get context :buffer)
                         (hermes-chat--dashboard-idle-reject context message))))
          (error
           (when (hermes-chat--dashboard-idle-context-valid-p context)
             (hermes-chat--dashboard-reconcile-idle-later
              (hermes-chat--dashboard-next-idle-context context)))))))))

(defun hermes-chat--dashboard-schedule-idle-reconciliation (on-idle)
  "Schedule ON-IDLE after this session is authoritatively no longer running."
  (if (not hermes-chat--dashboard-running-p)
      (funcall on-idle)
    (when (and hermes-chat--dashboard-client
               hermes-chat--dashboard-active-session-id)
      (hermes-chat--dashboard-reconcile-idle-later
       (hermes-chat--dashboard-idle-context on-idle)))))

(defun hermes-chat--dashboard-mark-unsubmitted-retry (assistant-id)
  "Mark ASSISTANT-ID as an unsubmitted retry placeholder."
  (hermes-chat--mark-assistant
   assistant-id 'error
   "Hermes session is still running; prompt was not submitted." t)
  (hermes-chat--settle-transport-entries assistant-id 'error))

(defun hermes-chat--dashboard-insert-inflight-assistant (&optional turn-start)
  "Insert and return an assistant entry for a resumed in-flight turn.
With TURN-START the entry opens a backend-owned turn that has no visible
user entry, so it bounds its turn the way a user entry does."
  (let* ((entry (hermes-chat--make-entry 'assistant "" 'streaming))
         (assistant-id (plist-get entry :id)))
    (hermes-chat--insert-entry
     (if turn-start (plist-put entry :turn-start t) entry))
    assistant-id))

(defun hermes-chat--dispatch-accepted-transport-event
    (assistant-id dashboard-p event)
  "Route admitted EVENT for ASSISTANT-ID, using dashboard policy if DASHBOARD-P."
  (hermes-chat--status-rule-note-event)
  (when dashboard-p
    (hermes-chat--work-note-event event)
    (hermes-session-control-observe event))
  ;; Worker lifecycle feeds the roster and the spawning row's live card, not
  ;; per-child transcript rows.
  (unless (or (and dashboard-p
                   (hermes-connectors--handle-event event))
              (and dashboard-p hermes-chat--work-owner
                   (hermes-chat--work-event-p event))
              (and dashboard-p
                   (funcall hermes-chat--busy-submit-event-function event)))
    (if (and dashboard-p (hermes-chat--assistant-independent-event-p event))
        (hermes-chat--handle-transport-event nil event)
      (when dashboard-p
        (hermes-chat--dashboard-start-server-turn
         hermes-chat--dashboard-client event))
      (let ((target-id
             (if dashboard-p
                 (hermes-chat--dashboard-event-assistant-id assistant-id event)
               assistant-id)))
        ;; Socket loss also retires an idle attachment with no turn.
        (when (or target-id
                  (and dashboard-p (hermes-chat--closed-status-event-p event)))
          (if (and dashboard-p
                   (hermes-chat--dashboard-suppressed-content-event-p event))
              (hermes-chat--handle-suppressed-dashboard-terminal-event
               target-id event)
            (hermes-chat--handle-transport-event target-id event)))))))

(defun hermes-chat--transport-callback
    (buffer assistant-id dashboard-p generation)
  "Return transport callback for BUFFER, ASSISTANT-ID, DASHBOARD-P, and GENERATION."
  (let ((lifetime (buffer-local-value 'hermes-chat--lifecycle-generation buffer)))
    (lambda (event)
      (hermes-chat--in-lifetime buffer lifetime
        (when (and (hermes-chat--current-transport-generation-p generation)
                   (or (not dashboard-p)
                       (and (not (hermes-chat--dashboard-control-error-event-p
                                  event))
                            (hermes-chat--dashboard-event-for-session-p event))))
          ;; Terminal teardown reports an error after detaching the client.
          ;; Project it as connection loss even when no assistant owns a turn.
          (when (and dashboard-p
                     (eq (plist-get event :type) 'error)
                     (hermes-dashboard-transport-client-stopping-p
                      hermes-chat--dashboard-client))
            (setq event (list :type 'status :status "closed"
                              :content (plist-get event :content))))
          (hermes-chat--dispatch-accepted-transport-event
           assistant-id dashboard-p event)
          (when dashboard-p (hermes-connectors--observe event)))))))

(defun hermes-chat--assistant-independent-event-p (event)
  "Return non-nil when dashboard EVENT does not belong to an assistant turn."
  (or (hermes-chat--session-info-event-p event)
      (memq (plist-get event :type) '(background session-control))
      (hermes-chat--reconnecting-status-event-p event)
      (hermes-chat--reconnected-status-event-p event)))

(defun hermes-chat--dashboard-bind-stream-callback (client assistant-id)
  "Bind CLIENT events to ASSISTANT-ID in the current buffer."
  (when (and (hermes-dashboard-transport-client-p client) assistant-id)
    (hermes-chat--dashboard-set-subscriber
     client
     (hermes-chat--transport-callback
      (current-buffer) assistant-id t
      (hermes-chat--next-transport-generation)))))

(defun hermes-chat--dashboard-start-server-turn (client event)
  "Create local turn state for a backend-owned CLIENT turn announced by EVENT."
  (when (and (hermes-chat--message-start-status-event-p event)
             (null hermes-chat--pending-assistant-id)
             (null hermes-chat--dashboard-stream-assistant-id)
             (null hermes-chat--server-queued-assistant-id))
    (let* ((context hermes-chat--unsettled-submit-context)
           (assistant-id
            (if (and (plist-get context :prior-terminal-p)
                     (eq client (plist-get context :client))
                     (hermes-chat--current-lifetime-p (plist-get context :lifetime))
                     (hermes-chat--current-transport-generation-p
                      (plist-get context :generation))
                     (equal hermes-chat--dashboard-active-session-id
                            (plist-get context :session-id)))
                (plist-get context :assistant-id)
              (hermes-chat--dashboard-insert-inflight-assistant t))))
      (hermes-chat--clear-active-tools)
      (setq hermes-chat--dashboard-running-p t
            hermes-chat--pending-assistant-id assistant-id
            hermes-chat--process client
            hermes-chat--dashboard-stream-assistant-id assistant-id
            hermes-chat--dashboard-suppress-stream-p nil)
      (hermes-chat--set-header-state
       :status 'streaming :activity "Hermes is responding"
       :assistant-id assistant-id)
      assistant-id)))

(defun hermes-chat--ensure-idle-listener (client buffer)
  "Subscribe BUFFER to CLIENT events when it has no turn callback yet.
The ordinary transport callback also creates a local assistant when an idle
session later announces a backend-owned turn, such as a `/loop' wakeup."
  (when (and (hermes-dashboard-transport-client-p client)
             (not hermes-chat--dashboard-token))
    (setq hermes-chat--dashboard-token
          (hermes-dashboard-transport-subscribe
           client (hermes-chat--transport-callback
                   buffer nil t (hermes-chat--next-transport-generation))))))

(defun hermes-chat--dashboard-reattach-status-event ()
  "Return a fresh status event announcing a reattached running session.
Built with `list' so each call yields its own plist; the result is handed to
`hermes-chat--handle-transport-event', which may destructively extend it."
  (list :type 'status
        :status-key "session.resume"
        :status "running"
        :content "Hermes session is still running; reattached"))

(defun hermes-chat--dashboard-restore-inflight-turn (client)
  "Restore local busy state for CLIENT's resumed in-flight turn."
  (setq hermes-chat--dashboard-running-p t)
  (let* ((retry-id hermes-chat--pending-assistant-id)
         (stream-id (or hermes-chat--dashboard-detached-assistant-id
                        (and hermes-chat--dashboard-stream-assistant-id
                             (not (equal hermes-chat--dashboard-stream-assistant-id
                                         retry-id))
                             hermes-chat--dashboard-stream-assistant-id))))
    (cond
     (stream-id
      (when (and retry-id (not (equal retry-id stream-id)))
        (hermes-chat--dashboard-mark-unsubmitted-retry retry-id))
      (hermes-chat--clear-active-tools)
      (hermes-chat--mark-assistant stream-id 'streaming "" t)
      (setq hermes-chat--pending-assistant-id stream-id
            hermes-chat--process client
            hermes-chat--dashboard-stream-assistant-id stream-id
            hermes-chat--dashboard-suppress-stream-p nil)
      (hermes-chat--handle-transport-event
       stream-id
       (hermes-chat--dashboard-reattach-status-event)))
     (retry-id
      (hermes-chat--clear-active-tools)
      (hermes-chat--mark-assistant
       retry-id 'streaming
       "Hermes session is still running; prompt was not submitted." t)
      (setq hermes-chat--pending-assistant-id retry-id
            hermes-chat--process client
            hermes-chat--dashboard-stream-assistant-id nil
            hermes-chat--dashboard-suppress-stream-p t)
      (hermes-chat--set-header-state
       :status 'running
       :activity "Hermes session is still running"
       :assistant-id retry-id))
     (t
      (let ((assistant-id (hermes-chat--dashboard-insert-inflight-assistant)))
        (hermes-chat--clear-active-tools)
        (setq hermes-chat--pending-assistant-id assistant-id
              hermes-chat--process client
              hermes-chat--dashboard-stream-assistant-id assistant-id
              hermes-chat--dashboard-suppress-stream-p nil)
        (hermes-chat--handle-transport-event
         assistant-id
         (hermes-chat--dashboard-reattach-status-event))))))
  (hermes-chat-todos--reattach))

(defun hermes-chat--dashboard-check-pinned-client (&optional client)
  "Refuse CLIENT when it violates this buffer's explicit backend pin.
With no CLIENT, check and release this buffer's owned client.  A not-yet
adopted candidate remains the acquisition caller's exact lease to release."
  (let ((client (or client hermes-chat--dashboard-client)))
    (when (and hermes-chat--pinned-url client
               (not (equal
                     (hermes-dashboard-transport--normalize-base-url
                      hermes-chat--pinned-url)
                     (hermes-dashboard-transport--api-client-base-url client))))
      (when (eq client hermes-chat--dashboard-client)
        (hermes-chat--stop-dashboard-client))
      (user-error "Chat backend changed; reconnect to its original backend"))))

(defun hermes-chat--dashboard-ensure-client (&optional callback)
  "Return this buffer's shared dashboard client, acquiring one when needed.
A live attached client is reused; otherwise this buffer's stale reference is
released and a shared client for the configured endpoint is acquired and warmed.
An explicit `hermes-chat--pinned-url' retains backend authority through cold
acquisition and retry; ordinary chats keep their normal instance resolution.
CALLBACK seeds a freshly created client's fallback callback; per-buffer events
still route through this buffer's subscriber, so the fallback only matters once
no buffer is attached."
  (setq-local hermes-dashboard-transport-request-owner (current-buffer))
  (if (hermes-chat--dashboard-client-live-p hermes-chat--dashboard-client)
      (progn
        (hermes-chat--dashboard-check-pinned-client)
        (hermes-chat--ensure-resolved-start-mode)
        hermes-chat--dashboard-client)
    (let* ((instance (if hermes-chat--pinned-url hermes-instance
                       (hermes-instance-resolve)))
           (start-mode (hermes-chat--ensure-resolved-start-mode instance))
           (hermes-dashboard-transport-url
            (or hermes-chat--pinned-url (hermes-instance-url instance))))
      (hermes-chat--stop-dashboard-client)
      (hermes-chat--dashboard-acquire-client start-mode callback))))

(defun hermes-chat--dashboard-acquire-client (start-mode callback)
  "Acquire and adopt a client for START-MODE with fallback CALLBACK.
Credential input may attach a successor in this buffer.  Release only this
acquisition's lease if the buffer already owns a client or retires meanwhile."
  (let ((buffer (current-buffer))
        (lifetime hermes-chat--lifecycle-generation)
        (generation hermes-chat--transport-generation)
        client adopted)
    (unwind-protect
        (progn
          (setq client (hermes-dashboard-transport-acquire
                        :callback (or callback #'ignore)
                        :start-mode start-mode))
          (hermes-chat--in-lifetime buffer lifetime
            (when (= generation hermes-chat--transport-generation)
              (unless hermes-chat--dashboard-client
                (hermes-chat--dashboard-check-pinned-client client)
                (setq hermes-chat--dashboard-client client
                      adopted t
                      hermes-chat--dashboard-session-ready-p nil
                      hermes-chat--dashboard-active-session-id nil)
                (hermes-chat--warm-model-options client))
              hermes-chat--dashboard-client)))
      (when (and client (not adopted))
        (hermes-dashboard-transport-release client)))))

(defun hermes-chat--dashboard-set-subscriber (client callback)
  "Bind CALLBACK as this buffer's subscriber function on shared CLIENT.
Reuse this buffer's existing subscriber token when it is still valid; otherwise
register a fresh one."
  (unless (and hermes-chat--dashboard-token
               (hermes-dashboard-transport-set-subscriber-fn
                client hermes-chat--dashboard-token callback))
    (setq hermes-chat--dashboard-token
          (hermes-dashboard-transport-subscribe client callback))))

(defun hermes-chat--dashboard-start (callback)
  "Return this buffer's shared dashboard client, streaming events to CALLBACK."
  (let ((client (hermes-chat--dashboard-ensure-client callback)))
    (hermes-chat--dashboard-set-subscriber client callback)
    client))

(defun hermes-chat--warm-model-options (client)
  "Warm the shared model-options cache once CLIENT's connection is ready.
The catalog is dashboard-global, so the first chat to connect populates it for
model completion; later chats reuse the cache without a round-trip.  The fetch
waits on CLIENT's readiness promise rather than running on the synchronous send
path; a client with no readiness promise (such as a test stub) is left alone."
  (when-let* (((not (hermes-dashboard-transport-cached-model-options client)))
              (ready (hermes-dashboard-transport-client-ready-promise client))
              ((hermes--promise-p ready)))
    (hermes--promise-then
     ready
     (lambda (_value)
       (hermes-dashboard-transport-model-options-cached
        client :resolve #'ignore :reject #'ignore))
     #'ignore)))

(defun hermes-chat--dashboard-claim-submit-context (client)
  "Bind the current unsettled submission to CLIENT and its live session."
  (when-let* ((context hermes-chat--unsettled-submit-context))
    (setf (plist-get context :client) client
          (plist-get context :session-id)
          hermes-chat--dashboard-active-session-id)))

(defun hermes-chat--dashboard-submit-prompt
    (client prompt &optional resolve reject)
  "Submit PROMPT to CLIENT's active dashboard session.
RESOLVE and REJECT receive the asynchronous request result."
  (unless hermes-chat--dashboard-active-session-id
    (user-error "Hermes dashboard did not return a live session id"))
  (hermes-chat--ensure-submit-allowed)
  (hermes-chat--dashboard-claim-submit-context client)
  (setq hermes-chat--dashboard-running-p t)
  (let* ((context hermes-chat--unsettled-submit-context)
         (record (plist-get (plist-get context :queue-entry) :image-record))
         (session hermes-chat--dashboard-active-session-id)
         (hermes-dashboard-transport-dispatch-guard
          (or (plist-get context :application-guard)
              hermes-dashboard-transport-dispatch-guard))
         (truncation (plist-get context :truncation))
         (send (lambda ()
                 (hermes-dashboard-transport-prompt-submit
                  client prompt :session-id session
                  :queued (and (plist-get context :application-guard) t)
                  :truncate-before-row-id (plist-get truncation :row-id)
                  :confirm-truncate (and truncation t)
                  :confirm-deep-truncate (plist-get truncation :deep)
                  :confirm-empty-truncate (plist-get truncation :empty)
                  :resolve resolve
                  :reject (if record
                              (lambda (_)
                                (funcall reject "Image send uncertain; use image recovery"))
                            reject)))))
    (if record
        (progn
          (setf (plist-get record :content) prompt)
          (hermes-chat--images-prepare client record context send reject))
      (setf (plist-get context :admission)
            (hermes-chat--image-admission-start (plist-get context :assistant-id)))
      (funcall send))))

(defun hermes-chat--dashboard-apply-bootstrap-overrides (bootstrap client continue generation reject)
  "Apply CLIENT overrides, settling optional BOOTSTRAP around CONTINUE."
  (if (null bootstrap)
      (hermes-chat--dashboard-apply-create-overrides
       client continue generation reject)
    (when (hermes-chat--dashboard-bootstrap-current-p bootstrap)
      (setf (plist-get bootstrap :phase) 'override
            (plist-get bootstrap :session-id)
            hermes-chat--dashboard-active-session-id)
      (hermes-chat--dashboard-apply-create-overrides
       client
       (lambda () (hermes-chat--dashboard-finish-bootstrap bootstrap continue))
       generation
       (lambda (message) (hermes-chat--dashboard-abort-bootstrap bootstrap message))))))

(defun hermes-chat--dashboard-after-session
    (client prompt result &optional resume-p resolve reject queued-p generation bootstrap)
  "Record CLIENT session RESULT and submit PROMPT.
When RESUME-P is non-nil and RESULT reports a live turn, keep local busy
state instead of submitting another prompt into that durable session.  On a
fresh session, pending workspace and runtime overrides are applied before
submission.  RESOLVE and REJECT receive the prompt request result.
QUEUED-P means a local FIFO entry owns the request.
GENERATION scopes asynchronous create-time overrides."
  (hermes-chat--dashboard-record-session client result)
  (hermes-chat--dashboard-claim-submit-context client)
  (cond
   ((and resume-p (hermes-chat--dashboard-result-live-turn-p result))
    (when (and queued-p reject)
      (funcall reject "session is still running"))
    (hermes-chat--dashboard-restore-inflight-turn client)
    (hermes-chat--dashboard-restore-pending-clarify result))
   (resume-p
    (setq hermes-chat--dashboard-detached-assistant-id nil)
    (hermes-chat--dashboard-apply-retry-overrides
     client
     (lambda ()
       (hermes-chat--dashboard-submit-prompt client prompt resolve reject))
     generation reject))
   (t
    (setq hermes-chat--dashboard-detached-assistant-id nil)
    (hermes-chat--dashboard-apply-bootstrap-overrides
     bootstrap client
     (lambda () (hermes-chat--dashboard-submit-prompt client prompt resolve reject))
     generation reject))))

(defun hermes-chat--dashboard-session-resolver
    (buffer client prompt &optional resume-p resolve reject queued-p bootstrap)
  "Return a callback that records CLIENT's session in BUFFER and sends PROMPT.
RESUME-P means the callback handles a `session.resume' response.  RESOLVE and
REJECT receive the following prompt request result.  QUEUED-P identifies a
local FIFO submission."
  (let ((generation hermes-chat--lifecycle-generation))
    (lambda (result)
      (hermes-chat--in-buffer buffer
        (when (if bootstrap
                  (hermes-chat--dashboard-bootstrap-current-p bootstrap)
                (hermes-chat--dashboard-context-current-p client generation))
          (hermes-chat--dashboard-after-session
           client prompt result resume-p resolve reject queued-p generation
           bootstrap))))))

(defun hermes-chat--dashboard-session-attached-p ()
  "Return non-nil when the current buffer has a live dashboard session."
  (and hermes-chat--dashboard-session-ready-p
       hermes-chat--dashboard-active-session-id))

(defun hermes-chat--dashboard-queue-drain-ready-p ()
  "Return non-nil when the current chat queue may submit."
  (and (not (eq (plist-get hermes-chat--session-bootstrap :kind) 'history))
       (or (not (hermes-chat--dashboard-default-transport-p))
           ;; A fresh FIFO head must enter the ordinary lazy session bootstrap.
           ;; Detached durable sessions still wait for explicit reattachment.
           (and (null hermes-chat--session-id)
                (null hermes-chat--dashboard-active-session-id)
                (null hermes-chat--session-bootstrap)
                (or (null hermes-chat--dashboard-client)
                    (hermes-chat--dashboard-client-live-p hermes-chat--dashboard-client)))
           (and (hermes-chat--dashboard-session-attached-p)
                (hermes-chat--dashboard-client-live-p
                 hermes-chat--dashboard-client)))))

(defun hermes-chat--dashboard-create-config-cells ()
  "Return pending workspace and runtime (KEY . VALUE) cells for this buffer.
The cells carry the `hermes-chat--dashboard-create-*' overrides
picked before the session existed.  They gate the first prompt through the
session-scoped mutation path after also seeding the fresh build at creation;
`session.resume' owns its stored runtime and must not receive new overrides.
Use `session.cwd.set' for workspace cells and `config.set' for runtime cells."
  (append
   (and hermes-chat--dashboard-create-cwd
        (list (cons "cwd" hermes-chat--dashboard-create-cwd)))
   (and hermes-chat--dashboard-create-model
        (list (cons "model"
                    (hermes-chat--model-config-value
                     (list :model hermes-chat--dashboard-create-model
                           :provider hermes-chat--dashboard-create-provider)))))
   (and hermes-chat--dashboard-create-reasoning-effort
        (list (cons "reasoning" hermes-chat--dashboard-create-reasoning-effort)))
   (and hermes-chat--dashboard-create-fast-p
        (list (cons "fast" "fast")))))

(defun hermes-chat--dashboard-create-params ()
  "Return fresh-session parameters from this buffer's metadata and runtime.
Only a deliberate workspace overrides the backend profile default."
  (append
   (list :cols (hermes-chat--dashboard-cols)
         :title (hermes-chat--dashboard-create-title)
         :profile hermes-chat--profile
         :cwd (and hermes-chat--cwd-explicit-p
                   (hermes-chat--current-working-directory)))
   (and hermes-chat--dashboard-create-model
        (list :model hermes-chat--dashboard-create-model
              :provider hermes-chat--dashboard-create-provider))
   (and hermes-chat--dashboard-create-reasoning-effort
        (list :reasoning-effort
              hermes-chat--dashboard-create-reasoning-effort))
   (and hermes-chat--dashboard-create-fast-p (list :fast t))))

(defun hermes-chat--dashboard-clear-create-overrides ()
  "Reset this buffer's create-time runtime override variables."
  (setq hermes-chat--dashboard-create-model nil
        hermes-chat--dashboard-create-cwd nil
        hermes-chat--dashboard-create-provider nil
        hermes-chat--dashboard-create-reasoning-effort nil
        hermes-chat--dashboard-create-fast-p nil
        hermes-chat--create-overrides-retry-session-id nil))

(defun hermes-chat--dashboard-create-owner-current-p
    (owner client generation session-id)
  "Return non-nil when OWNER controls CLIENT's SESSION-ID batch at GENERATION."
  (and (eq owner hermes-chat--create-override-owner)
       (eq client (plist-get owner :client))
       (equal generation (plist-get owner :generation))
       (equal session-id (plist-get owner :session-id))
       (hermes-chat--dashboard-context-current-p
        client generation session-id)))

(defun hermes-chat--create-override-submit-inhibit-reason ()
  "Return the submission guard while create-time overrides are being applied."
  (and hermes-chat--create-override-owner
       ;; Workspace reconciliation extends the first prompt's reservation.
       ;; Admit subsequent input to its FIFO, never a second submission.
       (not (and hermes-chat--dashboard-create-cwd
                 (memq (plist-get hermes-chat--session-bootstrap :kind)
                       '(prompt queued))))
       "Pre-session runtime configuration is in progress"))

(defun hermes-chat--clear-create-override-owner ()
  "Release any create-time override operation owned by this buffer."
  (setq hermes-chat--create-override-owner nil))

(defun hermes-chat--dashboard-handle-create-model-result
    (promise owner buffer client value session-id generation confirmed result)
  "Settle OWNER's create-model PROMISE from RESULT under exact identity."
  (hermes-chat--in-buffer buffer
    (cond
     ((not (hermes-chat--dashboard-create-owner-current-p
            owner client generation session-id))
      (hermes--promise-reject promise "Model switch was superseded"))
     ((hermes-transport--get result 'confirm_required)
      (if confirmed
          (hermes--promise-reject promise "Model switch still requires confirmation")
        (condition-case nil
            (if (yes-or-no-p
                 (or (hermes-transport--scalar-string
                      (hermes-transport--get result 'confirm_message))
                     "Confirm switching to this model? "))
                (hermes-chat--dashboard-request-create-model
                 promise owner buffer client value session-id generation t)
              (hermes--promise-reject promise "Model switch cancelled"))
          (quit (hermes--promise-reject promise "Model switch cancelled")))))
     (t (hermes--promise-resolve promise result)))))

(defun hermes-chat--dashboard-request-create-model
    (promise owner buffer client value session-id generation &optional confirmed)
  "Set model VALUE through CLIENT and settle OWNER's PROMISE."
  (condition-case err
      (if (not (hermes-chat--dashboard-create-owner-current-p
                owner client generation session-id))
          (hermes--promise-reject promise "Model switch was superseded")
        (hermes-dashboard-transport-config-set
         client "model" value :session-id session-id
         :confirm-expensive-model confirmed
         :resolve
         (lambda (result)
           (hermes-chat--dashboard-handle-create-model-result
            promise owner buffer client value session-id generation confirmed result))
         :reject (lambda (message) (hermes--promise-reject promise message))))
    ((error quit)
     (hermes--promise-reject promise (error-message-string err)))))

(defun hermes-chat--dashboard-create-cwd-promise
    (owner client cwd session-id generation)
  "Return OWNER's promise accepting CWD for CLIENT's exact SESSION-ID.
Use the released setter instead of guessing support for `cwd_explicit'.
Keep the same connection, request owner and dispatch guard through readiness."
  (let* ((buffer (current-buffer))
         (connection (hermes-dashboard-transport-client-generation client))
         (previous-guard hermes-dashboard-transport-dispatch-guard)
         (current-p
          (lambda ()
            (and (buffer-live-p buffer)
                 (= connection (hermes-dashboard-transport-client-generation client))
                 (with-current-buffer buffer
                   (hermes-chat--dashboard-create-owner-current-p
                    owner client generation session-id))
                 (or (null previous-guard) (funcall previous-guard)))))
         (hermes-dashboard-transport-dispatch-guard current-p))
    (hermes--promise-then
     (hermes-dashboard-transport-call-fn
      #'hermes-dashboard-transport-session-cwd-set client cwd :session-id session-id)
     (lambda (result)
       (unless (funcall current-p)
         (error "Workspace choice was superseded"))
       (let ((accepted (hermes-chat--dashboard-result-cwd result)))
         (unless accepted (error "Workspace response omitted its directory"))
         (with-current-buffer buffer
           (hermes-chat--record-working-directory accepted)))
       result))))

(defun hermes-chat--dashboard-create-config-promise
    (owner client cell session-id generation)
  "Return OWNER's promise applying CELL to CLIENT's SESSION-ID at GENERATION."
  (cond
   ((equal (car cell) "cwd")
    (hermes-chat--dashboard-create-cwd-promise
     owner client (cdr cell) session-id generation))
   ((equal (car cell) "model")
    (let ((promise (hermes--promise-make)))
      (hermes-chat--dashboard-request-create-model
       promise owner (current-buffer) client (cdr cell) session-id generation)
      promise))
   (t
    (hermes-dashboard-transport-call-fn
     #'hermes-dashboard-transport-config-set
     client (car cell) (cdr cell) :session-id session-id))))

(defun hermes-chat--dashboard-fail-create-overrides
    (owner session-id message abort)
  "Release OWNER, preserve SESSION-ID overrides, and report MESSAGE via ABORT."
  (when (eq owner hermes-chat--create-override-owner)
    (setq hermes-chat--create-override-owner nil
          hermes-chat--create-overrides-retry-session-id session-id)
    (let ((message (format "Pre-session override failed: %s" message)))
      (if abort (funcall abort message)
        (hermes-chat--command-error message)))))

(defun hermes-chat--dashboard-step-create-overrides
    (owner buffer client cells session-id generation continue abort)
  "Apply CELLS to CLIENT's SESSION-ID for BUFFER at GENERATION under OWNER.
Call CONTINUE on success or ABORT on failure."
  (hermes-chat--in-buffer buffer
    (cond
     ((not (eq owner hermes-chat--create-override-owner)) nil)
     ((not (hermes-chat--dashboard-context-current-p
            client generation session-id))
      (hermes-chat--dashboard-fail-create-overrides
       owner session-id "session changed before it settled" abort))
     ((null cells)
      (hermes-chat--dashboard-clear-create-overrides)
      (setq hermes-chat--create-override-owner nil)
      (funcall continue))
     (t
      (condition-case err
          (hermes--promise-then
           (hermes-chat--dashboard-create-config-promise
            owner client (car cells) session-id generation)
           (lambda (_result)
             (hermes-chat--dashboard-step-create-overrides
              owner buffer client (cdr cells) session-id generation continue abort))
           (lambda (message)
             (hermes-chat--in-buffer buffer
               (hermes-chat--dashboard-fail-create-overrides
                owner session-id message abort))))
        ((error quit)
         (hermes-chat--dashboard-fail-create-overrides
          owner session-id (error-message-string err) abort)))))))

(defun hermes-chat--dashboard-apply-create-overrides
    (client continue &optional generation abort)
  "Apply pending create-time overrides to CLIENT in order, then CONTINUE.
GENERATION and an exact local owner reject stale results.  ABORT receives a
failure; overrides remain pending until the whole batch succeeds."
  (let ((cells (hermes-chat--dashboard-create-config-cells)))
    (cond
     (hermes-chat--create-override-owner
      (let ((message "Pre-session runtime configuration is in progress"))
        (if abort (funcall abort message)
          (hermes-chat--command-error message))))
     ((null cells) (funcall continue))
     (t
      (let* ((session-id hermes-chat--dashboard-active-session-id)
             (owner (list :client client :generation generation
                          :session-id session-id)))
        (setq hermes-chat--create-override-owner owner)
        (hermes-chat--dashboard-step-create-overrides
         owner (current-buffer) client cells session-id generation
         continue abort))))))

(defun hermes-chat--dashboard-apply-retry-overrides
    (client continue generation abort)
  "Apply CLIENT overrides at GENERATION to their retry session, else CONTINUE.
ABORT receives a failure."
  (cond
   (hermes-chat--create-override-owner
    (hermes-chat--dashboard-apply-create-overrides
     client continue generation abort))
   ((equal hermes-chat--create-overrides-retry-session-id
           hermes-chat--dashboard-active-session-id)
    (hermes-chat--dashboard-apply-create-overrides
     client continue generation abort))
   (t
    (hermes-chat--dashboard-clear-create-overrides)
    (funcall continue))))

(defun hermes-chat--dashboard-ensure-session
    (client prompt buffer &optional resolve reject queued-p)
  "Create or resume CLIENT's dashboard session before submitting PROMPT.
Record asynchronous session results in BUFFER.  RESOLVE and REJECT receive the
prompt request result or a session bootstrap error.  QUEUED-P identifies a
local FIFO submission."
  (cond
   ((hermes-chat--dashboard-reject-active-bootstrap reject) nil)
   ((hermes-chat--dashboard-session-attached-p)
    (hermes-chat--dashboard-apply-retry-overrides
     client
     (lambda ()
       (hermes-chat--dashboard-submit-prompt client prompt resolve reject))
     hermes-chat--lifecycle-generation reject))
   (hermes-chat--session-id
    (hermes-dashboard-transport-session-resume
     client hermes-chat--session-id
     :cols (hermes-chat--dashboard-cols)
     :profile hermes-chat--profile
     :resolve (hermes-chat--dashboard-session-resolver
               buffer client prompt t resolve reject queued-p)
     :reject reject))
   (t
    (let* ((owner (hermes-chat--dashboard-begin-bootstrap
                   client (if queued-p 'queued 'prompt) reject))
           (resolver (hermes-chat--dashboard-session-resolver
                      buffer client prompt nil resolve reject queued-p owner)))
      (hermes-chat--dashboard-start-bootstrap owner buffer resolver)))))

(defun hermes-chat--dashboard-event-for-session-p (event)
  "Return non-nil when EVENT belongs to this buffer's live dashboard session."
  (let ((session-id (plist-get event :session-id)))
    (or (null session-id)
        (and hermes-chat--dashboard-active-session-id
             (equal session-id hermes-chat--dashboard-active-session-id)))))

(defun hermes-chat--dashboard-send
    (prompt callback &optional resolve reject queued-p)
  "Send PROMPT through the dashboard transport and stream to CALLBACK.
RESOLVE and REJECT receive the prompt request result.  QUEUED-P identifies a
local FIFO submission."
  (let ((buffer (current-buffer))
        (client (hermes-chat--dashboard-start callback)))
    (hermes-chat--dashboard-claim-submit-context client)
    (hermes-chat--dashboard-ensure-session
     client prompt buffer resolve reject queued-p)
    client))

(defun hermes-chat--send-prompt
    (prompt callback &optional resolve reject queued-p)
  "Send PROMPT to Hermes and stream transport events to CALLBACK.
RESOLVE and REJECT apply to dashboard request acceptance.  QUEUED-P identifies
a local FIFO submission."
  (if (hermes-chat--dashboard-default-transport-p)
      (hermes-chat--dashboard-send prompt callback resolve reject queued-p)
    (funcall hermes-transport-send-function prompt callback)))

(defun hermes-chat--dashboard-bootstrap-error (message &optional content)
  "Render dashboard session bootstrap MESSAGE and preserve CONTENT."
  (hermes-chat--command-error (format "Dashboard session failed: %s" message))
  (hermes-chat--preserve-control-content content))

(defun hermes-chat--call-with-dashboard-bootstrap-error (content thunk)
  "Call THUNK, preserving CONTENT if dashboard bootstrap signals."
  (condition-case err
      (funcall thunk)
    (error
     (hermes-chat--dashboard-bootstrap-error (error-message-string err)
                                             content))))

(defun hermes-chat--dashboard-control-client ()
  "Return a shared dashboard client for control RPCs without seizing callbacks."
  (setq-local hermes-dashboard-transport-request-owner (current-buffer))
  (cond
   ((hermes-chat--dashboard-client-live-p hermes-chat--dashboard-client)
    hermes-chat--dashboard-client)
   ((hermes-chat--dashboard-default-transport-p)
    (hermes-chat--dashboard-ensure-client))
   (t
    (user-error "Hermes dashboard transport controls are unavailable"))))

(setq hermes-chat--prompt-control-client-function
      #'hermes-chat--dashboard-control-client)

(defun hermes-chat--apply-directory (directory)
  "Apply gateway-native DIRECTORY, adopting it locally only when usable."
  (when (hermes-chat--local-directory-p directory)
    (setq-local default-directory (file-name-as-directory directory)))
  (setq hermes-chat--cwd-explicit-p t)
  (hermes-chat--record-working-directory directory)
  (hermes-chat--insert-local-status
   (format "Working directory: %s" directory)
   'ready))

(defun hermes-chat--set-live-directory
    (client directory &optional generation session-id)
  "Set CLIENT's live session working directory to DIRECTORY.
GENERATION and SESSION-ID, when non-nil, retain an interactive request's owner."
  (let ((buffer (current-buffer))
        (generation (or generation hermes-chat--lifecycle-generation))
        (session-id (or session-id hermes-chat--dashboard-active-session-id)))
    (when (hermes-chat--dashboard-context-current-p client generation session-id)
      (hermes-dashboard-transport-session-cwd-set
       client directory
       :session-id session-id
       :resolve
       (lambda (result)
         (hermes-chat--in-buffer buffer
           (when (hermes-chat--dashboard-context-current-p
                  client generation session-id)
             (hermes-chat--apply-directory
              (or (hermes-chat--dashboard-result-cwd result) directory)))))
       :reject (hermes-chat--dashboard-action-rejecter
                buffer client generation nil session-id)))))

(defun hermes-chat--directory-parent (directory)
  "Return the lexical parent of gateway-native DIRECTORY."
  (cond
   ((string-match-p "\\`[/\\\\]+\\'" directory) directory)
   ((string-match-p "\\`[[:alpha:]]:[/\\\\]*\\'" directory) directory)
   (t
    (let* ((trimmed (replace-regexp-in-string "[/\\\\]+\\'" "" directory))
           (separator (string-match "[/\\\\][^/\\\\]*\\'" trimmed)))
      (cond
       ((null separator) directory)
       ((zerop separator) (substring trimmed 0 1))
       ((and (= separator 2)
             (string-match-p "\\`[[:alpha:]]:" trimmed))
        (substring trimmed 0 3))
       (t (substring trimmed 0 separator)))))))

(defun hermes-chat--directory-entry-candidate (entry)
  "Return a browse completion candidate for directory ENTRY, or nil."
  (when (eq (hermes-transport--get entry 'isDirectory) t)
    (when-let* ((name (hermes-transport--field entry 'name))
                (path (hermes-transport--field entry 'path)))
      (cons (format "%s/" name) (list :action 'browse :path path)))))

(defun hermes-chat--directory-candidates (directory result)
  "Return completion candidates for gateway DIRECTORY from API RESULT."
  (let* ((parent (hermes-chat--directory-parent directory))
         (entries (hermes-transport--get result 'entries))
         (children (delq nil
                         (mapcar #'hermes-chat--directory-entry-candidate
                                 (append entries nil)))))
    (append
     (list (cons (format "[Use current] %s" directory)
                 (list :action 'select :path directory)))
     (unless (equal parent directory)
       (list (cons (format "../  %s" parent)
                   (list :action 'browse :path parent))))
     children
     (list (cons "[Enter path manually]" (list :action 'manual))))))

(defun hermes-chat--read-instance-directory
    (client generation session-id &optional reason)
  "Read a gateway path manually and set it through CLIENT.
GENERATION and SESSION-ID identify the owning interaction.
REASON, when non-nil, explains why remote completion was unavailable."
  (when reason
    (message "%s" reason))
  (let ((directory
         (read-string "Hermes instance directory: "
                      (or (hermes-chat--current-working-directory) ""))))
    (when (and (not (string-empty-p directory))
               (hermes-chat--dashboard-context-current-p
                client generation session-id))
      (hermes-chat--set-live-directory
       client directory generation session-id))))

(defun hermes-chat--choose-directory-candidate
    (client generation session-id directory result)
  "Choose CLIENT's next action at DIRECTORY using API RESULT.
GENERATION and SESSION-ID identify the owning interaction."
  (let* ((candidates (hermes-chat--directory-candidates directory result))
         (label (completing-read (format "Hermes instance directory (current: %s): "
                                         (hermes-chat--setting-value
                                          (hermes-chat--current-working-directory)))
                                 candidates nil t nil nil (caar candidates)))
         (choice (cdr (assoc label candidates))))
    (when (hermes-chat--dashboard-context-current-p
           client generation session-id)
      (pcase (plist-get choice :action)
        ('select (hermes-chat--set-live-directory
                  client (plist-get choice :path) generation session-id))
        ('browse (hermes-chat--browse-instance-directory
                  client (plist-get choice :path) generation session-id))
        ('manual (hermes-chat--read-instance-directory
                  client generation session-id))))))

(defun hermes-chat--browse-instance-directory
    (client directory &optional generation session-id)
  "Asynchronously browse gateway DIRECTORY through CLIENT.
GENERATION and SESSION-ID, when non-nil, retain an interactive request's owner."
  (let ((buffer (current-buffer))
        (generation (or generation hermes-chat--lifecycle-generation))
        (session-id (or session-id hermes-chat--dashboard-active-session-id)))
    (when (hermes-chat--dashboard-context-current-p client generation session-id)
      (hermes--promise-then
       (hermes-dashboard-transport-api-request-async
        "GET" "/api/fs/list"
        :query (append (list (cons 'path directory))
                       (when hermes-chat--profile
                         (list (cons 'profile hermes-chat--profile))))
        :client client)
       (lambda (result)
         (hermes-chat--in-buffer buffer
           (when (hermes-chat--dashboard-context-current-p
                  client generation session-id)
             (condition-case nil
                 (if-let* ((error-message (hermes-transport--field result 'error)))
                     (hermes-chat--read-instance-directory
                      client generation session-id error-message)
                   (hermes-chat--choose-directory-candidate
                    client generation session-id directory result))
               (quit nil)))))
       (lambda (error-message)
         (hermes-chat--in-buffer buffer
           (when (hermes-chat--dashboard-context-current-p
                  client generation session-id)
             (condition-case nil
                 (hermes-chat--read-instance-directory
                  client generation session-id
                  (format "Remote directory listing failed: %s" error-message))
               (quit nil)))))))))

;;;###autoload
(defun hermes-chat-set-directory (&optional directory)
  "Select or set this Hermes chat's gateway working DIRECTORY.
Interactively, browse directories reported by the owning Hermes instance.
With explicit DIRECTORY, pass its gateway-native spelling to the backend.
Update `default-directory' only for an existing absolute local directory
without file-name handlers or home-directory abbreviation."
  (interactive nil hermes-chat-mode)
  (unless (derived-mode-p 'hermes-chat-mode)
    (user-error "Not in a Hermes chat buffer"))
  (when (hermes-chat--active-turn-p)
    (user-error "Interrupt the active turn before changing directory"))
  (when (and directory
             (or (not (stringp directory)) (string-empty-p directory)))
    (user-error "Working directory must be a non-empty path"))
  (hermes-chat--with-dashboard-session
   nil (current-buffer)
   (lambda (client)
     (if directory
         (hermes-chat--set-live-directory client directory)
       (if-let* ((current (hermes-chat--current-working-directory)))
           (hermes-chat--browse-instance-directory client current)
         (hermes-chat--read-instance-directory
          client hermes-chat--lifecycle-generation
          hermes-chat--dashboard-active-session-id))))))

(defun hermes-chat--dashboard-action-resolver
    (buffer client action generation &optional create-p reject resume-p bootstrap)
  "Return a resolver to record CLIENT's session in BUFFER, then call ACTION.
With CREATE-P non-nil the resolver handles a fresh `session.create' result,
so pending create-time runtime overrides are applied before ACTION.  RESUME-P
applies only retry-owned overrides and otherwise discards them.  REJECT receives
an override failure.  BOOTSTRAP is the exact setup or resume owner; a resume
owner is released once its receipt arrives."
  (lambda (result)
    (hermes-chat--in-buffer buffer
      (when (if bootstrap
                (hermes-chat--dashboard-bootstrap-current-p bootstrap)
              (hermes-chat--dashboard-context-current-p client generation))
        (let ((attach
               (lambda ()
                 (hermes-chat--dashboard-record-session client result)
                 (when (hermes-chat--dashboard-result-live-turn-p result)
                   (hermes-chat--dashboard-restore-inflight-turn client)
                   (hermes-chat--dashboard-bind-stream-callback
                    client hermes-chat--pending-assistant-id)
                   (hermes-chat--dashboard-restore-pending-clarify result))
                 (cond
                  (create-p
                   (hermes-chat--dashboard-apply-bootstrap-overrides
                    bootstrap client (lambda () (funcall action client))
                    generation reject))
                  (resume-p
                   (hermes-chat--dashboard-apply-retry-overrides
                    client (lambda () (funcall action client)) generation reject))
                  (t
                   (funcall action client))))))
          (if (and bootstrap resume-p)
              (hermes-chat--dashboard-finish-bootstrap bootstrap attach)
            (funcall attach)))))))

(defun hermes-chat--dashboard-create-title ()
  "Return the canonical title for a fresh dashboard session."
  (or hermes-chat--title
      (hermes-session-title-canonicalize
       (hermes-session-title-project-label
        hermes-chat-dashboard-session-title))))

(defun hermes-chat--dashboard-action-rejecter
    (buffer client generation reject &optional session-id)
  "Return BUFFER callback for REJECT scoped to CLIENT and GENERATION.
When SESSION-ID is non-nil, reject only while it still owns the buffer."
  (lambda (message)
    (hermes-chat--in-buffer buffer
      (when (hermes-chat--dashboard-context-current-p
             client generation session-id)
        (if reject
            (funcall reject message)
          (hermes-chat--command-error message))))))

(defun hermes-chat--dashboard-ensure-session-action
    (client buffer action &optional reject)
  "Ensure CLIENT has a session in BUFFER, then call ACTION with CLIENT.
When dashboard session bootstrap fails, call REJECT with the error message."
  (let ((generation hermes-chat--lifecycle-generation))
    (cond
     ((hermes-chat--dashboard-reject-active-bootstrap
       (hermes-chat--dashboard-action-rejecter
        buffer client generation reject)) nil)
     ((hermes-chat--dashboard-session-attached-p)
      (hermes-chat--dashboard-apply-retry-overrides
       client (lambda () (funcall action client)) generation reject))
     (hermes-chat--session-id
      ;; This resume, explicit or automatic, supersedes a pending retry.
      (hermes-chat--cancel-automation-resume)
      (let* ((scoped-reject (hermes-chat--dashboard-action-rejecter
                             buffer client generation reject))
             (owner (hermes-chat--dashboard-begin-bootstrap
                     client 'resume scoped-reject)))
        (hermes-chat--dashboard-resume-bootstrap
         owner buffer
         (hermes-chat--dashboard-action-resolver
          buffer client action generation nil scoped-reject t owner))))
     (t
      (let* ((scoped-reject (hermes-chat--dashboard-action-rejecter
                             buffer client generation reject))
             (owner (hermes-chat--dashboard-begin-bootstrap
                     client 'control scoped-reject))
             (resolver (hermes-chat--dashboard-action-resolver
                        buffer client action generation t scoped-reject nil owner)))
        (hermes-chat--dashboard-start-bootstrap owner buffer resolver))))))

(defun hermes-chat--with-dashboard-session (content buffer action &optional reject)
  "Ensure a live dashboard session for BUFFER, then call ACTION with the client.
CONTENT is restored to the input tail when session bootstrap fails.  REJECT
overrides the default failure handler, which renders the error and preserves
CONTENT.  This is the one spelling of the control-RPC bootstrap stack; call it
instead of nesting `hermes-chat--call-with-dashboard-bootstrap-error',
`hermes-chat--dashboard-control-client', and
`hermes-chat--dashboard-ensure-session-action' by hand."
  (hermes-chat--call-with-dashboard-bootstrap-error
   content
   (lambda ()
     (hermes-chat--dashboard-ensure-session-action
      (hermes-chat--dashboard-control-client) buffer action
      (or reject
          (lambda (message)
            (hermes-chat--dashboard-bootstrap-error message content)))))))

(defun hermes-chat--dashboard-stored-session-needs-resume-p ()
  "Return non-nil when a durable dashboard session may be active remotely."
  (and (hermes-chat--dashboard-default-transport-p)
       hermes-chat--session-id
       (not (hermes-chat--dashboard-session-attached-p))
       (not (eq (plist-get hermes-chat--session-bootstrap :kind) 'history))
       (not (hermes-chat--active-turn-p))))

(defun hermes-chat--dashboard-queue-or-submit (content buffer &optional display)
  "Resume stored dashboard session in BUFFER before queuing or submitting CONTENT.
DISPLAY is the compact user-turn text shown instead of CONTENT."
  (if (hermes-chat--dashboard-stored-session-needs-resume-p)
      (hermes-chat--with-dashboard-session
       content buffer
       (lambda (_live-client)
         (hermes-chat--queue-or-submit-content content display)))
    (hermes-chat--queue-or-submit-content content display)))

(defun hermes-chat--dashboard-handle-reconnected (_event)
  "Render a ready socket while leaving the durable session lazy.
A session that was running a goal, loop or heartbeat resumes at once:
the backend reaps detached sessions, which would silently stop it."
  (hermes-chat--insert-local-status "Dashboard socket reconnected" 'ready)
  (if (and hermes-chat--session-id hermes-session-control--resume-p)
      (progn
        (hermes-chat--set-header-state :status 'ready :activity "Socket ready")
        (hermes-chat--dashboard-resume-automation))
    (hermes-chat--set-header-state
     :status 'ready :activity "Socket ready; session resumes on next action")))

(defconst hermes-chat--automation-resume-delays '(1 2 4)
  "Seconds before each retry of a refused automation resume.")

(defvar-local hermes-chat--automation-resume-timer nil
  "The pending retry of this chat's automation resume, or nil.")

(defun hermes-chat--cancel-automation-resume ()
  "Cancel this chat's pending automation resume retry."
  (when hermes-chat--automation-resume-timer
    (cancel-timer hermes-chat--automation-resume-timer)
    (setq hermes-chat--automation-resume-timer nil)))

(defun hermes-chat--dashboard-resume-automation (&optional attempt)
  "Resume this chat's stored session, which was running automation.
The backend briefly refuses a session whose old connection is still
settling (4007, 4009).  Retry those after each of
`hermes-chat--automation-resume-delays' from index ATTEMPT, while this
chat stays on the same connection."
  (let ((buffer (current-buffer))
        (attempt (or attempt 0)))
    (hermes-chat--with-dashboard-session
     nil buffer #'ignore
     (lambda (message)
       (let ((delay (nth attempt hermes-chat--automation-resume-delays))
             (client hermes-chat--dashboard-client)
             (generation hermes-chat--lifecycle-generation))
         (if (not (and delay (stringp message)
                       (memq (get-text-property 0 'hermes-rpc-code message)
                             '(4007 4009))))
             (hermes-chat--dashboard-bootstrap-error message)
           (hermes-chat--cancel-automation-resume)
           (let ((timer (timer-create)))
             (timer-set-time timer (time-add nil delay))
             (timer-set-function
              timer
              (lambda ()
                (hermes-chat--in-buffer buffer
                  (when (and (eq timer hermes-chat--automation-resume-timer)
                             (hermes-chat--dashboard-context-current-p client generation)
                             (not (hermes-chat--dashboard-session-attached-p))
                             ;; Another setup will attach; never queue behind it.
                             (not (hermes-chat--dashboard-bootstrap-current-p
                                   hermes-chat--session-bootstrap)))
                    (setq hermes-chat--automation-resume-timer nil)
                    (hermes-chat--dashboard-resume-automation (1+ attempt))))))
             (timer-activate timer)
             (setq hermes-chat--automation-resume-timer timer))))))))

;;; Session title and background tasks

;; Dashboard-session behavior: server titles and /btw background
;; tasks live with the session lifecycle that drives them.

(defun hermes-chat-default-buffer-name (profile instance directory)
  "Return the default chat name for PROFILE, INSTANCE, and DIRECTORY.
Name DIRECTORY's project with `project-name' when DIRECTORY exists locally,
otherwise with its basename."
  (let ((owner (if (and hermes-instances
                        (hermes-instance--valid-p instance))
                   (hermes-instance-name instance)
                 "Hermes"))
        (project (cdr (hermes-chat--project-identity directory))))
    (format "*%s@%s: [%s]*" owner profile project)))

(defun hermes-chat--buffer-name (profile &optional instance directory)
  "Return the customized chat name for PROFILE, INSTANCE, and DIRECTORY.
DIRECTORY defaults to the chat's naming directory, which does not follow
later gateway working-directory changes."
  (let* ((profile (or profile "default"))
         (instance (or instance (hermes-instance-context)))
         (directory (or directory
                        (let ((naming (hermes-chat--naming-directory)))
                          ;; Resolve once here so the header can compare
                          ;; the cwd with the root even under custom names.
                          (hermes-chat--project-identity naming)
                          (when-let* ((cwd (hermes-chat--current-working-directory)))
                            (hermes-chat--note-working-directory cwd))
                          naming)))
         (name (funcall hermes-chat-buffer-name-function
                        profile instance directory)))
    (unless (and (stringp name) (not (string-empty-p name)))
      (user-error "Chat buffer naming function returned an empty name"))
    name))

(defun hermes-chat--name-collision-variant-p (name current)
  "Return non-nil if CURRENT is NAME or NAME with a `<N>' collision suffix."
  (or (equal name current)
      (string-match-p (concat "\\`" (regexp-quote name) "<[0-9]+>\\'")
                      current)))

(defun hermes-chat--refresh-buffer-name ()
  "Rename the current chat buffer from its live naming context.
Keep a collision suffix such as `<2>' while the computed name is unchanged,
even after the unsuffixed sibling is gone."
  (let ((name (hermes-chat--buffer-name
               hermes-chat--profile hermes-instance)))
    (unless (hermes-chat--name-collision-variant-p name (buffer-name))
      (rename-buffer name t))))

(defvar hermes-chat--set-session-title-function nil
  "Function pushing a session title to the server, or nil for `session.title'.
`hermes-sessions' registers its REST-backed setter here, keeping this file
free of an upward dependency.  It receives CLIENT, SESSION-ID, TITLE, RESOLVE,
and REJECT; RESOLVE receives the result, REJECT the error message.")

(defvar hermes-chat--fetch-session-title-function nil
  "Function reading a session's stored title, or nil for `session.title'.
`hermes-sessions' registers its `session.info' fallback here.  It receives
CLIENT, SESSION-ID, and RESOLVE; RESOLVE receives the record, whose `title'
is applied.  Its rejections are dropped: a background read never errors.")

(defvar hermes-chat--store-session-title-function nil
  "Function storing a session title over REST, or nil for a direct PATCH.
`hermes-sessions' registers its REST setter here, keeping this file free of
an upward dependency.  It receives CLIENT, SESSION-ID, and TITLE and returns
a promise.  Clearing uses it to retitle the session it abandons after the
chat has released its socket.")

(defun hermes-chat--opening-user-message ()
  "Return this chat's first non-empty user message text, or nil."
  (cl-loop for entry in (hermes-chat--entries)
           for content = (plist-get entry :content)
           when (and (eq (plist-get entry :role) 'user)
                     (stringp content)
                     (not (string-empty-p (string-trim content))))
           return content))

(defun hermes-chat--placeholder-session-title-p (title)
  "Return non-nil when TITLE is this project's Emacs placeholder label."
  (and (stringp title)
       (let ((label (hermes-session-title-chat-display title)))
         (and (not (equal label title))
              (member label
                      (list (hermes-session-title-project-label
                             hermes-chat-dashboard-session-title)
                            hermes-chat-dashboard-session-title))))))

(defun hermes-chat--abandoned-session-title ()
  "Return the canonical title for the session this chat is about to clear.
Return nil when there is no live session, the user pinned a title, the stored
title is already meaningful, or the transcript has no user message."
  (when (and hermes-chat--dashboard-client
             hermes-chat--dashboard-active-session-id
             (not hermes-chat--title-manual-p)
             (or (null hermes-chat--title)
                 (hermes-chat--placeholder-session-title-p
                  hermes-chat--title)))
    (when-let* ((label (hermes-session-title-derived-label
                        (hermes-chat--opening-user-message))))
      (hermes-session-title-canonicalize label hermes-chat--title))))

(defun hermes-chat--retitle-abandoned-session ()
  "Give the session about to be cleared a transcript-derived title.
Best effort: the request finishes over REST after the chat releases its
socket, and a failure never blocks the clear."
  (when-let* ((title (hermes-chat--abandoned-session-title))
              (client hermes-chat--dashboard-client)
              (session hermes-chat--dashboard-active-session-id))
    (condition-case nil
        (let ((hermes-dashboard-transport--api-dispatch-guard nil)
              (promise
               (if hermes-chat--store-session-title-function
                   (funcall hermes-chat--store-session-title-function
                            client session title)
                 (hermes-dashboard-transport-api-request-async
                  "PATCH"
                  (concat "/api/sessions/" (url-hexify-string session))
                  :client client
                  :body `((title . ,title))))))
          (hermes--promise-then promise #'ignore #'ignore))
      (error nil))))

(defun hermes-chat--push-session-title (title)
  "Push TITLE to the server when a session is attached.
With no live session, keep the title as local session metadata."
  (if (and (hermes-chat--dashboard-session-attached-p)
           hermes-chat--dashboard-active-session-id)
      (let* ((buffer (current-buffer))
             (lifetime hermes-chat--lifecycle-generation)
             (on-resolve
              (lambda (result)
                (hermes-chat--in-lifetime buffer lifetime
                  (when (eq (hermes-transport--get result 'pending) t)
                    (message "Title queued; applies once the session is saved")))))
             (on-reject
              (lambda (message)
                (hermes-chat--in-lifetime buffer lifetime
                  (hermes-chat--command-error message)))))
        (if hermes-chat--set-session-title-function
            (funcall hermes-chat--set-session-title-function
                     hermes-chat--dashboard-client
                     hermes-chat--dashboard-active-session-id title
                     on-resolve on-reject)
          (hermes-dashboard-transport-session-title
           hermes-chat--dashboard-client
           :session-id hermes-chat--dashboard-active-session-id
           :title title
           :resolve on-resolve
           :reject on-reject)))
    (message "Session title saved locally; no live session to update")))

(defun hermes-chat--apply-session-title (title)
  "Record TITLE without updating the server or project-specific buffer name."
  (setq hermes-chat--title title)
  (force-mode-line-update))

(defun hermes-chat--should-apply-title-p (title current manual-p)
  "Return non-nil when TITLE should replace CURRENT session metadata.
TITLE applies only when it is a non-empty string, differs from CURRENT, and
MANUAL-P is nil (the user has not pinned a title)."
  (and (not manual-p)
       (stringp title)
       (not (string-empty-p title))
       (not (equal title current))))

(defun hermes-chat--apply-fetched-title (buffer lifetime result)
  "Apply RESULT's title when BUFFER still owns LIFETIME."
  (hermes-chat--in-lifetime buffer lifetime
    (let ((title (string-trim
                  (or (hermes-transport--scalar-string
                       (hermes-transport--get result 'title))
                      ""))))
      (when (hermes-chat--should-apply-title-p
             title hermes-chat--title hermes-chat--title-manual-p)
        (hermes-chat--apply-session-title title)))))

(defun hermes-chat--fetch-session-title (buffer lifetime)
  "Fetch BUFFER's title while it still owns LIFETIME.
Guards are re-checked here since this runs after the turn settles."
  (hermes-chat--in-lifetime buffer lifetime
    (when (and (hermes-chat--dashboard-session-attached-p)
               (not hermes-chat--title-manual-p))
      (let ((on-resolve
             (lambda (result)
               (hermes-chat--apply-fetched-title buffer lifetime result))))
        (if hermes-chat--fetch-session-title-function
            (funcall hermes-chat--fetch-session-title-function
                     hermes-chat--dashboard-client
                     hermes-chat--dashboard-active-session-id on-resolve)
          ;; A background title fetch must never surface as a chat error;
          ;; swallow failures rather than letting them reach the transport
          ;; callback.
          (hermes-dashboard-transport-session-title-fetch
           hermes-chat--dashboard-client
           :session-id hermes-chat--dashboard-active-session-id
           :resolve on-resolve
           :reject #'ignore))))))

(defun hermes-chat--maybe-refresh-session-title ()
  "Schedule a server session-title refresh for this buffer after a turn settles.
Deferred to the next idle moment so no network I/O runs inside the transport
event handler.  A no-op without a live dashboard session or with a manual title."
  (when (and (hermes-chat--dashboard-session-attached-p)
             (not hermes-chat--title-manual-p))
    (run-at-time 0 nil #'hermes-chat--fetch-session-title
                 (current-buffer) hermes-chat--lifecycle-generation)))

(defun hermes-chat--read-session-title ()
  "Read a title, refusing an answer whose chat owner has changed."
  (let* ((buffer (current-buffer))
         (client hermes-chat--dashboard-client)
         (generation hermes-chat--lifecycle-generation)
         (transport hermes-chat--transport-generation)
         (session hermes-chat--dashboard-active-session-id)
         ;; `read-string' can itself fail while restoring a deleted owner.
         (title (condition-case err
                    (read-string
                     "Hermes chat title: "
                     (or (and hermes-chat--title
                              (hermes-session-title-chat-display hermes-chat--title))
                         ""))
                  (error
                   (when (buffer-live-p buffer)
                     (signal (car err) (cdr err)))))))
    (unless (and (buffer-live-p buffer)
                 (eq buffer (current-buffer))
                 (hermes-chat--dashboard-context-current-p client generation)
                 (equal session hermes-chat--dashboard-active-session-id)
                 (= transport hermes-chat--transport-generation))
      (user-error "Hermes rename prompt is no longer current"))
    title))

(defun hermes-chat-rename (title)
  "Rename this chat session to TITLE.
When a live dashboard session is attached, update its server title via
`session.title'.  A manual title is kept against automatic title refreshes and
does not alter the project-specific buffer name."
  (interactive (list (hermes-chat--read-session-title)) hermes-chat-mode)
  (let ((title (string-trim title)))
    (when (string-empty-p title)
      (user-error "Title must not be empty"))
    (let ((canonical-title
           (hermes-session-title-canonicalize title hermes-chat--title)))
      (setq hermes-chat--title-manual-p t)
      (hermes-chat--apply-session-title canonical-title)
      (hermes-chat--push-session-title canonical-title))))

(defun hermes-chat-background (&optional prompt)
  "Run PROMPT as a Hermes background task, delivering its result to this chat.
With no PROMPT, use the input tail.  The task runs in its own session via
`prompt.background', so it does not block the current turn; its answer returns
later as a `background.complete' event rendered as a persistent [View Result]
entry."
  (interactive nil hermes-chat-mode)
  (hermes-chat--ensure-submit-allowed)
  (let ((content (string-trim (or prompt (hermes-chat-input-string))))
        (buffer (current-buffer)))
    (when (string-empty-p content)
      (user-error "No Hermes background prompt given"))
    (unless prompt
      (hermes-chat--delete-input-tail))
    (hermes-chat--background-submit content buffer)))

(defun hermes-chat--background-started (result prompt buffer)
  "Record RESULT for PROMPT, or enrich an already completed background entry.
BUFFER's client gains a result listener when no turn is streaming, so the
`background.complete' event is delivered even on an otherwise idle chat."
  (let ((task-id (hermes-transport--scalar-string
                  (hermes-transport--get result 'task_id)))
        (number (cl-incf hermes-chat--background-counter))
        (preview (hermes-chat--preview prompt)))
    (hermes-chat--ensure-idle-listener hermes-chat--dashboard-client buffer)
    (if-let* ((completed
               (and task-id
                    (seq-find
                     (lambda (entry)
                       (let ((metadata (plist-get entry :metadata)))
                         (and (eq (plist-get entry :role) 'background)
                              (equal task-id (plist-get metadata :task-id))
                              (eql hermes-chat--lifecycle-generation
                                   (plist-get metadata :lifetime)))))
                     (hermes-chat--entries)))))
        ;; Completion can beat the launch receipt.  Enrich its exact entry;
        ;; never reopen the task or guess a pending launch by arrival order.
        (hermes-chat--update-entry
         (plist-get completed :id)
         (lambda (entry)
           (hermes-chat--entry-with
            entry :metadata
            (plist-put (plist-put (copy-sequence (plist-get entry :metadata))
                                  :number number) :preview preview))))
      (when task-id
        (push (cons task-id (list :number number :preview preview))
              hermes-chat--background-tasks))
      (hermes-chat--insert-entry
       (hermes-chat--make-entry
        'status (format "Background #%d started: %s" number preview) 'running)
       (hermes-chat--pending-assistant-node)))))

(defun hermes-chat--recover-side-question (content)
  "Keep literal CONTENT in a non-dispatching document for manual recovery."
  (let ((recovery (generate-new-buffer "*Hermes side question*")))
    (with-current-buffer recovery
      (insert content)
      (goto-char (point-min)))
    (hermes-chat--insert-local-status
     (format "Side question delivery uncertain; inspect results before retrying /btw.  Text in %s (manual copying only)"
             (buffer-name recovery))
     'error)
    recovery))

(defun hermes-chat--background-submit (content buffer &optional btw)
  "Launch CONTENT for BUFFER's session, using side-question semantics if BTW."
  (hermes-chat--with-dashboard-session
   content buffer
   (lambda (client)
     (let ((lifetime hermes-chat--lifecycle-generation)
           (session hermes-chat--dashboard-active-session-id)
           (stored hermes-chat--session-id)
           (composer hermes-chat--input-marker)
           (connection (hermes-dashboard-transport-client-generation client))
           settled retirement cleanup)
       (cl-labels
           ((settle ()
              (setq settled t)
              (when retirement
                (hermes-dashboard-transport-unsubscribe client retirement))
              (when cleanup
                (remove-hook 'hermes-chat-lifecycle-invalidation-hook cleanup t)))
            (current-p ()
              (and (hermes-chat--dashboard-context-current-p client lifetime session)
                   (= connection (hermes-dashboard-transport-client-generation client))))
            (recovery-current-p ()
              ;; Retirement runs before closed status forgets the attachment.
              ;; This owner can recover after connection generation retirement;
              ;; it cannot admit work or write into a replaced composer.
              (and (hermes-chat--dashboard-context-current-p client lifetime session)
                   (eq composer hermes-chat--input-marker)
                   (equal stored hermes-chat--session-id)))
            (failed (message)
              (unless settled
                (hermes-chat--in-buffer buffer
                  (when (or btw
                            (hermes-chat--dashboard-context-current-p client lifetime session))
                    (settle)
                    (if btw
                        (when (recovery-current-p)
                          (hermes-chat--recover-side-question content))
                      (hermes-chat--command-error message)
                      (hermes-chat--preserve-control-content content)))))))
         (hermes-chat--ensure-idle-listener client buffer)
         (when btw
           (setq cleanup #'settle
                 retirement
                 (hermes-dashboard-transport-subscribe
                  client nil (lambda () (failed "Connection retired; launch uncertain"))))
           (add-hook 'hermes-chat-lifecycle-invalidation-hook cleanup nil t))
         (condition-case err
             (funcall (if btw #'hermes-dashboard-transport-prompt-btw
                        #'hermes-dashboard-transport-prompt-background)
                      client content :session-id session
                      :resolve (lambda (result)
                                 (hermes-chat--in-buffer buffer
                                   (unless settled
                                     (cond
                                      ((not (current-p)) (failed "Launch connection changed; result uncertain"))
                                      ((hermes-transport--non-empty-string
                                        (hermes-transport--get result 'task_id))
                                       (settle)
                                       (hermes-chat--background-started result content buffer))
                                      (t (failed "Missing task ID; launch uncertain, do not replay automatically"))))))
                      :reject #'failed)
           ((error quit) (failed (error-message-string err)))))))))

(defun hermes-chat--handle-background-complete (event)
  "Insert a persistent result entry for a `background' EVENT.
EVENT's `:task-id' is paired with the launching task's number and preview.  The
entry is inserted before any pending assistant reply -- nil before-node when the
chat is idle, so it simply lands last -- so a result arriving mid-turn keeps the
active turn's answer at the bottom.  The counter is owned by the launch path and
is not advanced here; an unrecorded result falls back to its current value.
Retain task and lifetime identity so a late launch receipt can enrich the entry."
  (let* ((task-id (plist-get event :task-id))
         (info (and task-id (cdr (assoc task-id hermes-chat--background-tasks))))
         (number (or (plist-get info :number) hermes-chat--background-counter))
         (preview (or (plist-get info :preview) ""))
         (content (or (plist-get event :content) "")))
    (when task-id
      (setq hermes-chat--background-tasks
            (assoc-delete-all task-id hermes-chat--background-tasks)))
    (hermes-chat--insert-entry
     (hermes-chat--make-entry
      'background content 'done nil
      (list :number number :preview preview :task-id task-id
            :lifetime hermes-chat--lifecycle-generation))
     (hermes-chat--pending-assistant-node))
    (hermes-notifications-notify
     'background "Hermes background task finished"
     (if (string-empty-p preview)
         (format "Background #%d finished" number)
       (format "Background #%d: %s" number preview))
     :buffer (current-buffer) :category "hermes.chat.background"
     :urgency 'normal)))

(hermes-chat-register-submit-inhibit-function
 #'hermes-chat--create-override-submit-inhibit-reason)
(hermes-chat-register-cleanup-function #'hermes-chat--clear-create-override-owner)

(provide 'hermes-chat-dashboard)
;;; hermes-chat-dashboard.el ends here
